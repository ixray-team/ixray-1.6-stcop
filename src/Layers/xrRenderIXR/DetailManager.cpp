#include "stdafx.h"
#include "DetailManager.h"
#include "xrRender_console.h"
#include "../../xrEngine/Nature/NatureWind.h"
#include <numeric>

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

// Set by grass setting changes while the level is loaded.
// Deferred so that many changes in one frame trigger a
// single cache_ReInitialize instead of one full slot rebuild per change.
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

	// The game grows its grass on the GPU from the level's tables: only the editors unpack slots
	if (!Device.IsEditorMode())
	{
		return;
	}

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

	// Get pointer to database (slots)
	IReader* m_slots = dtFS->open_chunk(2);
	dtSlots = (DetailSlot*)m_slots->pointer();
	m_slots->close();
	LoadField();

	// Initialize 'vis' and 'cache'
	SetDetailRadius(ps_r__detail_radius);
	cache_ReInitialize();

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
	hw_Unload();

	for (CDetail* dt : objects)
	{
		dt->Unload();
		xr_delete(dt);
	}
	objects.clear();

	FS.r_close(dtFS);
	OwnSlots.clear();
	Tables.Release();
	Wind.Release();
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

// What a frame's views of the grass share, made by the first of them: the editor's lists, the wind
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

	// Deferred rebuild: a series of grass setting changes sets the flag once; applied here once per frame
	if (ConsumeCacheRebuildRequest())
	{
		cache_ReInitialize();
	}

	in_outdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && RImplementation.GraphMain.PortalTraverser.IsVisited(RImplementation.pOutdoorSector->index));

	// The game grows its grass on the GPU from the level's tables every frame (GpuScene::GrassField): no slot is walked
	// or unpacked
	const CEnvDescriptorMixer& Env = RFrame.Env();
	Reach = std::min({ dm_fade, Env.fog_distance, Env.far_plane });
	}

	// The editor's lists: those the task has handed over, then a task for the next ones
	if (EditorMode && in_outdoor && ListsReady.load())
	{
		ListsReady.store(false);
		std::swap(render_key, calc_key);
	}

	if (EditorMode && in_outdoor && !ListsReady.load())
	{
		Fvector cam_pos = RFrame.vCameraPosition;

		// The grass ends where the fog hides it when that comes before r_grass_distance
		const CEnvDescriptorMixer& Env = RFrame.Env();
		Reach = std::min(dm_fade, Env.fog_distance);

		// What a task lists is drawn by frames a few after the eye it was made for: twice the view and by twice the turn
		// since the last task, from twice as far back as the eye has moved since, so that a fast turn or strafe finds the
		// slots listed at the edge it goes toward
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
				PROF_EVENT("Details task");
				cache_Update(cam_pos);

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

					{
						PROF_EVENT("Slots");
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

							// The grass around the eye is listed whatever the view says, and so is what a turn can bring in soon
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

								float R = S->vis.sphere.R;
								float Rq_drcp = R * R * dist_sq_rcp;

								float scale = (R*0.8f)*(1.f - alpha);
								float ssa = scale * scale * Rq_drcp;

								u32 ssa_vis_id = 1;
								if (ssa <= r_ssaCHEAP || ssa < ssa_D)
								{
									ssa_vis_id = 0;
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
											List.push_back(*Item);
										}
									}
								}
							}
						}

					}

				}

				for (CDetail* D : objects)
				{
					for (u32 i = 0; i < 3; ++i)
					{
						D->FarStart[calc_key][i] = u32(D->m_items[calc_key][i].size());
					}
				}

				ListsReady.store(true);
			};

		// Editor slot unpacking picks scene geometry through the shared XRC collider, which the
		// primary thread also uses for picking. Keep the editor update on the primary thread.
		UpdateTask();
	}

	float factor = 0.3f;
	if (!EditorMode)
	{
		float _factor = RFrame.WindStrength;
		static float smooth_factor = _factor;
		const float Step = 0.5f * std::min(RFrame.fTimeDelta, 0.25f);
		smooth_factor += clampr(_factor - smooth_factor, -Step, Step);
		factor = smooth_factor;
	}
	swing_current.lerp(swing_desc[0], swing_desc[1], factor);

	// The global wind: the level's override, else the weather's wind; the game's weathers leave wind_velocity at zero,
	// and without one the wind is a breeze whose heading wanders over minutes, stronger as the old sway got faster
	Nature::Wind& Air = Nature::LevelWind();
	const CEnvDescriptorMixer* Weather = RFrame.HasEnv() ? &RFrame.Env() : nullptr;
	float Heading = 1.3f * std::sin(RFrame.fTimeGlobal / 97.0f) + 0.9f * std::sin(RFrame.fTimeGlobal / 41.0f + 1.7f);
	float WindSpeed = 3.0f + 9.0f * factor;

	if (Air.Level.IsOverride)
	{
		Heading = Air.Level.Heading;
		WindSpeed = Air.Level.Speed;
	}
	else if (Weather && Weather->wind_velocity > 0.0f)
	{
		Heading = Weather->wind_direction;
		WindSpeed = Weather->wind_velocity;
	}

	// An authored heading wanders too, up to 16 degrees over a minute or two: no wind holds one way
	if (Air.Level.IsOverride || HasWeatherWind)
	{
		Heading += 0.18f * std::sin(RFrame.fTimeGlobal / 67.0f) + 0.1f * std::sin(RFrame.fTimeGlobal / 23.0f + 0.6f);
	}

	Wind.Storm = Air.Storm > 0.0f ? std::min(Air.Storm, 1.0f) : 0.0f;
	Wind.Gusts = std::clamp(Air.Level.Gusts * (Weather ? Weather->WindGusts : 1.0f), 0.0f, 2.0f);
	// The weather strengthens or calms whichever wind the level has, its own override included
	WindSpeed *= (Weather ? std::clamp(Weather->wind_intensity, 0.0f, 32.0f) : 1.0f) * (1.0f + 2.0f * Wind.Storm);

	float fDelta = RFrame.fTimeGlobal - m_global_time_old;

	if (fDelta < 0.0f || fDelta > 1.0f)
		fDelta = RFrame.fTimeDelta;

	// A heading turns as setHP turns it: a box's arrow and its wind point the same way. The wind follows a new weather,
	// storm or level setting critically damped over about a second and a half, never in a step
	const Fvector2 Target = { -std::sin(Heading) * WindSpeed, std::cos(Heading) * WindSpeed };

	if (!IsWindFollowed)
	{
		IsWindFollowed = true;
		Wind.Weather = Target;
		WindPace = {};
	}

	{
		constexpr float Omega = 2.0f / 1.5f;
		const float Ease = 1.0f / (1.0f + Omega * fDelta + 0.48f * _sqr(Omega * fDelta) + 0.235f * _sqr(Omega * fDelta) * Omega * fDelta);
		const Fvector2 Off = { Wind.Weather.x - Target.x, Wind.Weather.y - Target.y };
		const Fvector2 Pull = { (WindPace.x + Omega * Off.x) * fDelta, (WindPace.y + Omega * Off.y) * fDelta };
		WindPace.set((WindPace.x - Omega * Pull.x) * Ease, (WindPace.y - Omega * Pull.y) * Ease);
		Wind.Weather.set(Target.x + (Off.x + Pull.x) * Ease, Target.y + (Off.y + Pull.y) * Ease);
	}

	Air.Now = Wind.Weather;
	WindSpeed = Wind.Weather.magnitude();

	wave_dir1.set(std::sin(m_time_rot_1), 0, std::cos(m_time_rot_1), 0).normalize().mul(swing_current.amp1);
	wave_dir2.set(std::sin(m_time_rot_2), 0, std::cos(m_time_rot_2), 0).normalize().mul(swing_current.amp2);

	m_global_time_old = RFrame.fTimeGlobal;

	m_time_rot_1 = std::fmod(m_time_rot_1 + PI_MUL_2 * fDelta / swing_current.rot1, PI_MUL_2);
	m_time_rot_2 = std::fmod(m_time_rot_2 + PI_MUL_2 * fDelta / swing_current.rot2, PI_MUL_2);
	m_time_pos += fDelta * swing_current.speed;

	// The flutter's waves run downwind at 0.8 of the wind's speed, at 0.3 Hz and 0.06 Hz more a m/s of it: the config's
	// swing speed ran the other way, slower in a strong wind, and its waves ran one fixed way whatever the wind. A
	// variant has its own angle off the wind and its own tempo. The phase is carried so that it holds at the eye while
	// the wind turns or changes: far from the world's origin a new wave vector alone would throw the phase about
	const float Rate = 0.3f + 0.06f * std::min(WindSpeed, 40.0f);
	const float Carried = 0.8f * std::max(WindSpeed, 1.0f);
	const Fvector2 Along = WindSpeed > 0.01f ? Fvector2{ Wind.Weather.x / WindSpeed, Wind.Weather.y / WindSpeed } : Fvector2{ 0.0f, 1.0f };
	const Fvector& Eye = RFrame.vCameraPosition;

	for (u32 Variant = 0; Variant < 2; ++Variant)
	{
		constexpr float Turns[2] = { 0.26f, -0.35f }, Tempos[2] = { 1.0f, 1.3f };
		const float Sine = std::sin(Turns[Variant]), Cosine = std::cos(Turns[Variant]), Number = Rate * Tempos[Variant] / Carried;
		const Fvector4 Was = SwayWaves[Variant];
		Fvector4& Wave = SwayWaves[Variant];
		SwayWavesOld[Variant] = Was;
		Wave.set(-(Along.x * Cosine - Along.y * Sine) * Number, 1.0f / (7.0f * PI_MUL_2), -(Along.x * Sine + Along.y * Cosine) * Number, 0.0f);
		const float Phase = Was.w + Rate * Tempos[Variant] * fDelta + Eye.x * (Was.x - Wave.x) + Eye.z * (Was.z - Wave.z);
		Wave.w = Phase - std::floor(Phase);
	}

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