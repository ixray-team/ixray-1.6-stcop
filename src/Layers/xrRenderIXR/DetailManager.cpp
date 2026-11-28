#include "stdafx.h"
#include "DetailManager.h"
#include "GrassThin.h"
#include "xrRender_console.h"
#include <numeric>

extern int ps_trample_enabled;
extern int ps_r__detail_radius;

u32 dm_size = 24;
u32 dm_slide_window_line = 12;
u32 dm_cache_line = 49;
u32 dm_cache_size = 2401;
float dm_fade = 47.5;
u32 dm_current_size = 24;
u32 dm_current_slide_window_line = 12;
u32 dm_current_cache_line = 49;
u32 dm_current_cache_size = 2401;
float dm_current_fade = 47.5;
float ps_current_detail_density = 0.6;
float ps_current_detail_scale = 1.f;

void SetDetailRadius(int Radius)
{
	dm_current_size = u32(Radius / 4) * 2;
	dm_current_slide_window_line = dm_current_size / 2;
	dm_current_cache_line = dm_current_size * 2 + 1;
	dm_current_cache_size = dm_current_cache_line * dm_current_cache_line;
	dm_current_fade = float(2 * dm_current_size) - 0.5f;
}

// Set by r__detail_* console changes while the level is loaded.
// Deferred so that a whole cfg_load (many commands in one frame) triggers a
// single cache_ReInitialize instead of one full slot rebuild per command.
// Set from the console thread, consumed on the render thread.
std::atomic<bool> g_details_need_rebuild = false;

void CDetailManager::RequestCacheRebuild()
{
	if (RImplementation.GraphMain.b_loaded)
	{
		g_details_need_rebuild.store(true);
	}
}

bool CDetailManager::ConsumeCacheRebuildRequest()
{
	if (!g_details_need_rebuild.load())
		return false;
	g_details_need_rebuild.store(false);
	return true;
}

void CDetailManager::cache_Alloc()
{
	dm_size = dm_current_size;
	dm_cache_line = dm_current_cache_line;
	dm_slide_window_line = dm_current_slide_window_line;
	dm_cache_size = dm_current_cache_size;
	dm_fade = dm_current_fade;
	ps_r__Detail_density = ps_current_detail_density;

	slide_window.resize(dm_slide_window_line, xr_vector<SlideSlot>(dm_slide_window_line));
	cache.resize(dm_cache_line, xr_vector<Slot*>(dm_cache_line));
	cache_pool.resize(dm_cache_size);
	unpacked_slots.reserve(1024);

	const auto Away = [Middle = float(dm_slide_window_line) * 0.5f - 0.5f](u32 Index)
	{
		return _sqr(float(Index / dm_slide_window_line) - Middle) + _sqr(float(Index % dm_slide_window_line) - Middle);
	};

	SlideOrder.resize(dm_slide_window_line * dm_slide_window_line);
	std::iota(SlideOrder.begin(), SlideOrder.end(), 0u);
	std::sort(SlideOrder.begin(), SlideOrder.end(), [&](u32 A, u32 B) { return Away(A) < Away(B); });
}

void CDetailManager::cache_Free()
{
	cache_pool.clear();
	cache_pool.shrink_to_fit();
	cache.clear();
	cache.shrink_to_fit();
	slide_window.clear();
	slide_window.shrink_to_fit();
	unpacked_slots.clear();
	unpacked_slots.shrink_to_fit();
	items_pool.clear();
	Store.Reset();
	StoredSlots.clear();
	IsStoreFullTold = false;

	for (CDetail* D : objects)
	{
		CDetail& Objectl = *D;
		for (u32 i = 0; i < 2; ++i)
		{
			for (u32 j = 0; j < 3; ++j)
			{
				Objectl.m_items[i][j].clear();
				Objectl.m_items[i][j].shrink_to_fit();
			}
		}
	}
}

void CDetailManager::Load()
{
	// Open file stream
	if (!FS.exist("$level$","level.details"))
	{
		dtFS = nullptr;
		return;
	}

	string_path fn;
	FS.update_path(fn,"$level$","level.details");
	dtFS = FS.r_open(fn);

	// Header
	dtFS->r_chunk_safe(0,&dtH,sizeof(dtH));
	R_ASSERT(dtH.version == DETAIL_VERSION);
	u32 m_count = dtH.object_count;

	// Models
	IReader* m_fs = dtFS->open_chunk(1);
	for (u32 m_id = 0; m_id < m_count; m_id++)
	{
		IReader* S = m_fs->open_chunk(m_id);
		CDetail& dt	= *objects.emplace_back(new CDetail());
		dt.Load(S);
		dt.LoadGeom();
		S->close();
	}
	m_fs->close();

	vanilla_grass_count = 0;
	for (u32 m_id = 0; m_id < m_count; m_id++)
	{
		if (vanilla_grass_count >= 64)
			break;
		if (objects[m_id]->number_vertices >= 8 && !objects[m_id]->m_Flags.is(DO_NO_WAVING))
		{
			vanilla_grass_indices[vanilla_grass_count++] = m_id;
		}
	}

	alt_models_start = (u32)objects.size();
	if (ps_r__detail_use_alternative_tree_assets)
	{
		FS_FileSet dm_files;
		FS.file_list(dm_files, "$level$", FS_ListFiles, "alternative_tree_dm\\*.dm");
		constexpr u32 kMaxObjects = u32(u8(-1));
		u32 obj_count = (u32)objects.size();
		for (const auto& dmf : dm_files)
		{
			if (obj_count >= kMaxObjects)
				break;
			string_path full_path;
			FS.update_path(full_path, "$level$", dmf.name.c_str());
			CDetail& dt = *objects.emplace_back(new CDetail());
			obj_count++;
			if (!dt.LoadFromDM(full_path))
			{
				xr_delete(objects.back());
				objects.pop_back();
				obj_count--;
				Msg("! CDetailManager::Load: alt model failed to load '%s'", full_path);
			}
		}
		alt_models_count = (u32)objects.size() - alt_models_start;
		if (alt_models_count == 0)
			Msg("* CDetailManager::Load: no alt DM files in alternative_tree_dm, using vanilla assets");
		else
			Msg("* CDetailManager::Load: loaded %d alt DM models (start index: %d)", alt_models_count, alt_models_start);
	}

	// Get pointer to database (slots)
	IReader* m_slots = dtFS->open_chunk(2);
	dtSlots = (DetailSlot*)m_slots->pointer();
	m_slots->close();

	// Initialize 'vis' and 'cache'
	SetDetailRadius(ps_r__detail_radius);
	m_detail_layers_baking = true; // allow persisting the freshly generated bake
	DetailLayers_LoadUserMasks(); // sparse user strokes from $level$\detail_layers\user_mask_*.bin
	cache_ReInitialize();
	m_detail_layers_baking = false;

	// Hardware specific optimizations
	hw_Load();

	// swing desc
	// normal
	swing_desc[0].amp1	= pSettings->r_float("details","swing_normal_amp1");
	swing_desc[0].amp2	= pSettings->r_float("details","swing_normal_amp2");
	swing_desc[0].rot1	= pSettings->r_float("details","swing_normal_rot1");
	swing_desc[0].rot2	= pSettings->r_float("details","swing_normal_rot2");
	swing_desc[0].speed	= pSettings->r_float("details","swing_normal_speed");
	// fast
	swing_desc[1].amp1	= pSettings->r_float("details","swing_fast_amp1");
	swing_desc[1].amp2	= pSettings->r_float("details","swing_fast_amp2");
	swing_desc[1].rot1	= pSettings->r_float("details","swing_fast_rot1");
	swing_desc[1].rot2	= pSettings->r_float("details","swing_fast_rot2");
	swing_desc[1].speed	= pSettings->r_float("details","swing_fast_speed");
}

void CDetailManager::Unload		()
{
	Worker.Wait();
	hw_Unload();

	for (CDetail* dt : objects)
	{
		dt->Unload();
		xr_delete(dt);
	}
	objects.clear();

	FS.r_close(dtFS);
}

#include "../../xrEngine/xr_ioc_cmd.h"
#if defined(_MSC_VER) && !defined(__clang__)
#include <xmmintrin.h>
#endif

namespace
{
// Asks for a slot's first lines a few slots ahead of the one the task works on
void SlotPrefetch(const void* At)
{
	for (u32 Line = 0; Line < 3; ++Line)
	{
#if defined(_MSC_VER) && !defined(__clang__)
		_mm_prefetch(static_cast<const char*>(At) + Line * 64, _MM_HINT_T0);
#else
		__builtin_prefetch(static_cast<const char*>(At) + Line * 64);
#endif
	}
}
} // namespace

// What a frame's views of the grass share, made by the first of them: the lists the worker has finished, the wind
bool CDetailManager::Prepare()
{
	if (PreparedFrame == RFrame.dwFrame)
	{
		return IsPrepared;
	}

	PreparedFrame = RFrame.dwFrame;
	IsPrepared = false;
	const bool EditorMode = Device.IsEditorMode();
	bool in_outdoor = true;
	if (!EditorMode)
	{
	if (!dtFS) return false;
	if (!psDeviceFlags.is(rsDetails)) return false;

	// Deferred rebuild: a whole cfg_load sets the flag for every r__detail_* command;
	// apply it here once per frame on the render thread (batched) instead of inside the
	// DetailsTask worker, where cache_Free/cache_Alloc would race hw_Render_dump's read
	// of m_items[render_key]. wait() keeps the worker idle while we rebuild.
	if (ConsumeCacheRebuildRequest())
	{
		Worker.Wait();
		cache_ReInitialize();
	}

	in_outdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && RImplementation.GraphMain.PortalTraverser.IsVisited(RImplementation.pOutdoorSector->index));
	}

	// The lists the task has handed over, then a task for the next ones once the thread is free and they are taken
	if (in_outdoor && ListsReady.load())
	{
		ListsReady.store(false);
		std::swap(render_key, calc_key);
	}

	if (in_outdoor && !ListsReady.load() && (EditorMode || Worker.Finish() || Worker.IsIdle()))
	{
		Fvector cam_pos = RFrame.vCameraPosition;

		// The grass ends where the fog or the far plane hides it when that comes before r_grass_distance: a bound of
		// what is unpacked and drawn, while the cache keeps the size of the setting
		const CEnvDescriptorMixer& Env = RFrame.Env();
		Reach = std::min({ dm_fade, Env.fog_distance, EditorMode ? dm_fade : Env.far_plane });

		// What a task stores is culled by frames a few after the eye it was made for: twice the view and by twice the turn
		// since the last task, from twice as far back as the eye has moved since, so that a fast turn or strafe finds the
		// slots stored at the edge it goes toward
		const float Turned = rad2deg(acosf(std::clamp(RFrame.vCameraDirection.dotproduct(ListLook), -1.0f, 1.0f)));
		const float Moved = std::min(cam_pos.distance_to(ListEye), 8.0f);
		ListEye = cam_pos;
		ListLook = RFrame.vCameraDirection;
		Fmatrix mProject, mFullTransform, mBack = RFrame.mView;
		mBack._43 += 2.0f * Moved;
		mProject.build_projection(deg2rad(std::min(RFrame.fFOV * 2.0f + 4.0f * Turned, 150.0f)), RFrame.fASPECT, RFrame.fViewportNear, Reach + 2.0f * Moved);
		mFullTransform.mul(mProject, mBack);
		CFrustum View; View.CreateFromMatrix(mFullTransform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR);

		auto UpdateTask = [=, this]()
			{
				if (!EditorMode)
				{
					if (!dtFS) return;
					if (!psDeviceFlags.is(rsDetails)) return;
				}
				PROF_EVENT("Details task");
				++StoreTask;
				cache_Update(cam_pos);

				if (EditorMode)
				{
				}
				else if (ps_trample_enabled)
				{
					TrampleProcessMarks();
					TrampleAnimateItems();
				}
				else if (!TrampleActiveSlots.empty())
				{
					TrampleAnimateItems();
				}

				const bool IsThinned = !EditorMode;
				// The frame culls the slots' stored blades on the GPU with its own camera: the task only settles what is stored
				const bool IsStored = IsThinned && RImplementation.Scene.HasForwardGrass();

				{
					PROF_EVENT("UpdateVisible");
					for (CDetail* D : objects)
					{
						CDetail& Objectl = *D;
						for (u32 i = 0; i < 3; ++i)
							Objectl.m_items[calc_key][i].clear();
					}
					CHOM& HOM = RImplementation.HOM;
					float fade_limit = dm_fade;	fade_limit = fade_limit * fade_limit;
					float fade_start = 1.f; fade_start = fade_start * fade_start;
					float fade_range = fade_limit - fade_start;
					extern RENDER_API float r_ssaDISCARD;
					float ssa_D = r_ssaDISCARD;
					float r_ssaCHEAP = 16 * ssa_D;

					bool IsStoreFull = false;
					u32 Wanted = 0; // the blades of the nearest slot the store had no place for
					size_t Missed = 0; // its place among the shown
					xr_vector<ShownSlot>& Shown = StoreShownSlots;
					Shown.clear();

					{
						PROF_EVENT("Slots");
						// Nearest first: when the store is full, the farthest slots wait
						for (size_t OrderIdx = 0; OrderIdx < SlideOrder.size(); ++OrderIdx)
						{
							// The window's cell eight ahead, and the slots of the one four ahead
							if (OrderIdx + 8 < SlideOrder.size())
							{
								const u32 Ahead = SlideOrder[OrderIdx + 8];
								SlotPrefetch(&slide_window[Ahead / dm_slide_window_line][Ahead % dm_slide_window_line]);
							}

							if (OrderIdx + 4 < SlideOrder.size())
							{
								const u32 Ahead = SlideOrder[OrderIdx + 4];
								const SlideSlot& Near = slide_window[Ahead / dm_slide_window_line][Ahead % dm_slide_window_line];

								for (u32 Each = 0; Each < dm_cache_count && !Near.empty; ++Each)
								{
									SlotPrefetch(*Near.slots[Each]);
								}
							}

							const u32 index = SlideOrder[OrderIdx];
							u32 _mz = index / dm_slide_window_line;
							u32 _mx = index % dm_slide_window_line;
							SlideSlot& MS = slide_window[_mz][_mx];
							if (MS.empty)
								continue;

							// The grass around the eye is stored whatever the view says, and so is what a turn can bring in soon.
							// Nothing is left out as hidden: the GPU culls the blades by this frame's camera and depth
							constexpr float AllAround = 40.0f;
							const bool IsAround = cam_pos.distance_to_sqr(MS.vis.sphere.P) < _sqr(MS.vis.sphere.R + AllAround);
							u32 mask = 0xff;
							u32 res = IsAround ? u32(fcvFully) : View.testSAABB(MS.vis.sphere.P, MS.vis.sphere.R, MS.vis.box.data(), mask);
							if (fcvNone == res)
								continue;
							for (u32 _i = 0; _i < dm_cache_count; _i++)
							{
								Slot** slots = MS.slots[_i];
								Slot* S = *slots;

								if (S->empty || S->type == stPending)
									continue;

								if (fcvPartial == res)
								{
									u32 _mask = mask;
									u32 _res = View.testSAABB(S->vis.sphere.P, S->vis.sphere.R, S->vis.box.data(), _mask);
									if (fcvNone == _res)
										continue;
								}
								float dist_sq = cam_pos.distance_to_sqr(S->vis.sphere.P);
								float alpha = (dist_sq < fade_start) ? 0.f : (dist_sq - fade_start) / fade_range;
								float dist_sq_rcp = 1.f / dist_sq;
								const float Near = std::max(_sqrt(dist_sq) - S->vis.sphere.R, 0.0f);
								const float KeptMost = IsThinned ? GrassKept(Near * Near) : 2.0f;

								float R = S->vis.sphere.R;
								float Rq_drcp = R * R * dist_sq_rcp;

								float scale = (R*0.8f)*(1.f - alpha);
								float ssa = scale * scale * Rq_drcp;

								// A game slot keeps its blades' wind at any distance: one that stopped swaying at once jumped
								u32 ssa_vis_id = 1;
								if (!IsThinned && (ssa <= r_ssaCHEAP || ssa < ssa_D))
								{
									ssa_vis_id = 0;
								}

								if (IsStored)
								{
									// Stored with room to come nearer; again when it has come nearer than that, or gone far enough to
									// give most of its place back. Past a slot the store had no place for, nothing is stored
									S->StoreShown = StoreTask;

									if (!IsStoreFull && (KeptMost > S->StoreKept || KeptMost < S->StoreKept * 0.25f))
									{
										StoreSlot(*S, std::min(KeptMost * 1.5f, 1.0f));

										if (S->StoreKept == 0.0f)
										{
											IsStoreFull = true;
											Wanted = S->StoreWanted;
											Missed = Shown.size();
										}
									}

									Shown.push_back({ S, KeptMost });
									continue;
								}

								for (int sp_id = 0; sp_id < dm_obj_in_slot; sp_id++)
								{
									SlotPart& sp = S->G[sp_id];

									if (sp.id >= objects.size())
									{
										continue;
									}
									CDetail& D = *objects[sp.id];
									auto& ditems = D.m_items[calc_key];
									auto& items = sp.items;
									for (u32 i = 0; i < 3; ++i)
									{
										auto& List = ditems[ssa_vis_id ? i : 0];

										for (CDetail::SlotItem* Item : items[i])
										{
											const float Lot = GrassLot(Item->pos);
											if (Lot >= KeptMost)
											{
												break;
											}

											if (!IsThinned || Lot < GrassKept(Item->pos.distance_to_sqr(cam_pos)))
											{
												List.push_back(*Item);
											}
										}
									}
								}
							}
						}

					}
					// The slots this task did not show give their place back, and the farthest it shows as many blades as
					// the nearest one that found none wants: the store keeps the grass nearest to the eye
					if (IsStoreFull)
					{
						PROF_EVENT("StoreFull");

						if (!IsStoreFullTold)
						{
							IsStoreFullTold = true;
							Msg("! [grass] the store of %u blades is full: the farthest slots in view draw no grass (lower r_grass_distance or r_grass_quality)", GrassSlotStore::Capacity);
						}

						for (size_t Each = 0; Each < StoredSlots.size();)
						{
							if (StoredSlots[Each]->StoreShown != StoreTask)
							{
								StoreRelease(*StoredSlots[Each]);
							}
							else
							{
								++Each;
							}
						}

						for (size_t Each = Shown.size() - 1; Each > Missed && Wanted; --Each)
						{
							Wanted -= std::min(Wanted, Shown[Each].S->StoreCount);
							StoreRelease(*Shown[Each].S);
						}
					}

				}

				for (CDetail* D : objects)
				{
					for (u32 i = 0; i < 3; ++i)
					{
						auto& List = D->m_items[calc_key][i];
						const auto Far = IsThinned && D->FarCount ? std::partition(List.begin(), List.end(), [&](const CDetail::SlotItem& Item) { return !GrassIsFar(Item.pos, cam_pos); }) : List.end();
						D->FarStart[calc_key][i] = u32(Far - List.begin());
					}
				}

				ListsReady.store(true);

				if (!EditorMode)
				{
					PROF_EVENT("UnpackPending");
					UnpackPending(cam_pos, Reach, View);
				}
			};

		// Editor slot unpacking picks scene geometry through the shared XRC collider, which the
		// primary thread also uses for picking. Keep the editor update on the primary thread.
		if (EditorMode)
		{
			UpdateTask();
		}
		else
		{
			Worker.Start();
			Worker.Begin(UpdateTask);
		}
	}

	float factor = 0.3f;
	if (!EditorMode)
	{
		float _factor = RFrame.WindStrength;
		static float smooth_factor = _factor;
		static float lastTime = 0.0f;
		float fTimeDelta = RFrame.fTimeDelta - lastTime; fTimeDelta *= 0.5f;
		smooth_factor += clampr(_factor - smooth_factor, -fTimeDelta, fTimeDelta);
		lastTime = RFrame.fTimeDelta;
		factor = smooth_factor;
	}
	swing_current.lerp(swing_desc[0], swing_desc[1], factor);

	float fDelta = RFrame.fTimeGlobal - m_global_time_old;

	if (fDelta < 0.0f || fDelta > 1.0f)
		fDelta = RFrame.fTimeDelta;

	wave_dir1.set(std::sin(m_time_rot_1), 0, std::cos(m_time_rot_1), 0).normalize().mul(swing_current.amp1);
	wave_dir2.set(std::sin(m_time_rot_2), 0, std::cos(m_time_rot_2), 0).normalize().mul(swing_current.amp2);

	m_global_time_old = RFrame.fTimeGlobal;

	m_time_rot_1 += (PI_MUL_2 * fDelta / swing_current.rot1);
	m_time_rot_2 += (PI_MUL_2 * fDelta / swing_current.rot2);
	m_time_pos += fDelta * swing_current.speed;

	IsPrepared = true;
	return true;
}

void CDetailManager::Render(GfxCmdList& Cmd)
{
	PROF_EVENT("Render details");

	if (!Prepare())
	{
		return;
	}

	hw_Render(Cmd);

	if (m_frame_render != RFrame.dwFrame) {
		m_time_pos_old = m_time_pos;

		wave_dir1_old.set(wave_dir1);
		wave_dir2_old.set(wave_dir2);

		m_frame_render = RFrame.dwFrame;
	}
}