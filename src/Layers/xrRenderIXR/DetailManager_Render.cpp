#include "stdafx.h"
#include "DetailManager.h"
#include "SH_Atomic.h"
#include "../../xrEngine/xr_ioc_cmd.h"
#include "../../xrEngine/EngineAPI.h"
#include "../../xrEngine/Nature/NatureField.h"

void CDetailManager::hw_Load()
{
}

void CDetailManager::hw_Unload()
{
}

// Both wind variants of the frame's grass in one pass of the scene, which culls the instances on the GPU.
// False when the scene cannot draw them: the caller then draws each variant itself.
bool CDetailManager::hw_Render_batch(GfxCmdList& Cmd, u32 lod_id, const CFrustum& CullFrustum, const GpuDepthDraw& Batch, const Fvector4 (&Waves)[2][4])
{
	if (Device.IsEditorMode() || objects.empty())
	{
		return false;
	}

	GpuScene::GrassBin Bins[SCENE_GRASS_BINS];
	u32 BinCount = 0;
	const bool IsFrameFirst = FieldFrame != RFrame.dwFrame;
	FieldFrame = RFrame.dwFrame;

	if (IsFrameFirst)
	{
		Tables.Apply(Nature::Level(), objects);
	}

	// The game's grass grows on the GPU from the level's tables: a bin is a model and wind variant a cell within the
	// frame's reach grows
	if (!Tables.View(GrassTable::Cells))
	{
		return true;
	}

	const u32 KeyCount = u32(objects.size() * 3);
	const Fvector& Eye = RFrame.vCameraPosition;
	const float Side = float(GRASS_CELL_SIDE);
	const s32 FirstX = std::max(iFloor((Eye.x - Reach - Tables.Corner.x) / Side), 0), LastX = std::min(iFloor((Eye.x + Reach - Tables.Corner.x) / Side), s32(Tables.CellsWide) - 1);
	const s32 FirstZ = std::max(iFloor((Eye.z - Reach - Tables.Corner.y) / Side), 0), LastZ = std::min(iFloor((Eye.z + Reach - Tables.Corner.y) / Side), s32(Tables.CellsDeep) - 1);
	const s32 Square[4] = { FirstX, LastX, FirstZ, LastZ };

	if (IsFrameFirst && (FieldEdits != Tables.Edits || !std::equal(Square, Square + 4, FieldSquare)))
	{
		FieldEdits = Tables.Edits;
		std::copy(Square, Square + 4, FieldSquare);
		FieldKeys.assign(KeyCount, 0);

		for (s32 Z = FirstZ; Z <= LastZ; ++Z)
		{
			for (s32 X = FirstX; X <= LastX; ++X)
			{
				const u32 Blocks = Tables.Cells[u32(Z) * Tables.CellsWide + u32(X)].blocks;

				for (u32 Block = Blocks & 0xFFFFFF; Block < (Blocks & 0xFFFFFF) + (Blocks >> 24); ++Block)
				{
					const Hlsl::GrassSpecies& Kind = Tables.Species[Tables.Kinds[Block]];

					if (Kind.model < objects.size())
					{
						const bool IsStill = Kind.flags & GRASS_STILL;
						FieldKeys[Kind.model * 3] |= IsStill;
						FieldKeys[Kind.model * 3 + 1] |= !IsStill;
						FieldKeys[Kind.model * 3 + 2] |= !IsStill;
					}
				}
			}
		}
	}

	StoreKeyBins.assign(KeyCount, u32(-1));

	// The swaying variants first, the plain one after them, so the instances keep one order for the frame. A shadow
	// view takes the plain one too: a fir or a bush that stands still casts a shadow as the grass around it does
	for (u32 Order = 0; Order < 3u; ++Order)
	{
		const u32 var_id = (Order + 1) % 3;

		for (size_t Index = 0; Index < objects.size(); ++Index)
		{
			const CDetail& Object = *objects[Index];
			const u32 Count = FieldKeys[Index * 3 + var_id];
			if (!Count)
			{
				continue;
			}

			if (BinCount == SCENE_GRASS_BINS)
			{
				break;
			}

			// The model's sphere moved onto its up axis, so that a blade's turn is all the cull needs to place it
			const Fvector& Middle = Object.bv_sphere.P;
			const float OwnRadius = Object.bv_sphere.R + std::sqrt(Middle.x * Middle.x + Middle.z * Middle.z) + std::max(-Middle.y, 0.0f);
			StoreKeyBins[Index * 3 + var_id] = BinCount;
			Bins[BinCount++] = { Count, std::max(Middle.y, 0.0f) + OwnRadius, OwnRadius, Object.SceneCluster, Object.FarCount / 3, Object.number_indices / 3, Waves[var_id ? var_id - 1 : 1], var_id, Object.FarCover };
		}
	}

	const bool IsOutdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && RImplementation.GraphMain.PortalTraverser.IsVisited(RImplementation.pOutdoorSector->index));
	if (!BinCount || !IsOutdoor)
	{
		return true;
	}

	// The forward frame's blender has no shadow element: the scene draws the shadow with shaders of its own
	if (objects[0]->shader->E[lod_id])
	{
		Cmd.SetPass(objects[0]->shader->E[lod_id], 0);	
	}

	Cmd.Constants.Write<CBPass>().consts.set(1.f, 1.f, ps_r__Detail_l_aniso, ps_r__Detail_l_ambient);

	// The old placement made (d + 1)^2 candidates a slot of 2 m, d = ceil(2 / r__detail_density): a quarter of them a texel
	const u32 Spacing = u32(iCeil(dm_slot_size / ps_r__Detail_density));
	const GpuScene::GrassField Field = { &Tables, StoreKeyBins.data(), KeyCount, std::clamp(u32(float((Spacing + 1) * (Spacing + 1)) / 4.0f + 0.5f), 1u, 255u), &Wind };
	return RImplementation.Scene.DrawGrass(Cmd, RFrame.dwFrame, Bins, BinCount, CullFrustum, Batch, Reach, Field);
}

void CDetailManager::hw_Render(GfxCmdList& Cmd, Fmatrix* CullXform, const GpuDepthDraw* Batch)
{
	if (!psDeviceFlags.is(rsDetails)) return;
	PROF_EVENT("CDetailManager::hw_Render");

	// A shadow view can come before the main one in a frame
	if (Batch && !Prepare())
	{
		return;
	}

	Cmd.SetCullMode(ERHI_CULLMODE::NONE);
	Cmd.SetObjectTransform(Fidentity);

	CFrustum Frustum;
	const CFrustum* CullFrustum = CullXform ? &Frustum.CreateFromMatrix(*CullXform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR) : nullptr;
	Fvector4 wave, wave_old;

	auto LodHQ = RImplementation.phase == RImplementation.PHASE_NORMAL ? ShaderVariant::NormalHQ : SE_R2_DETAIL_SHADOW_HQ;
	auto LodLQ = RImplementation.phase == RImplementation.PHASE_NORMAL ? ShaderVariant::NormalLQ : SE_R2_DETAIL_SHADOW_LQ;

	// The forward frame's grass: culled by the scene once, drawn with its clusters
	const bool IsForward = !Batch && RImplementation.phase == CRender::PHASE_NORMAL && !Device.IsEditorMode() && RImplementation.Scene.HasForwardGrass();

	if (IsForward && RImplementation.ForwardPassOnly == 1 && RImplementation.Scene.IsForwardGrassReady())
	{
		Cmd.SetCullMode(ERHI_CULLMODE::BACK);
		return;
	}

	if (IsForward || (Batch && CullFrustum && RImplementation.phase == CRender::PHASE_SMAP))
	{
		const Fvector4 Waves[2][4] = { { SwayWaves[0], wave_dir1, SwayWavesOld[0], wave_dir1_old }, { SwayWaves[1], wave_dir2, SwayWavesOld[1], wave_dir2_old } };

		// The main view's grass is culled by the scene once and drawn with its clusters
		GpuDepthDraw Visibility = {};
		Visibility.IsForward = IsForward;
		hw_Render_batch(Cmd, LodHQ, IsForward ? RImplementation.ViewBase : *CullFrustum, IsForward ? Visibility : *Batch, Waves);

		// The game's grass is the scene's alone: a view the scene cannot draw has none
		if (!Device.IsEditorMode())
		{
			Cmd.SetCullMode(ERHI_CULLMODE::BACK);
			return;
		}

		Cmd.SetCullMode(ERHI_CULLMODE::NONE);
		Cmd.SetObjectTransform(Fidentity);
	}

	// Wave0
	{
		PROF_EVENT("Wave0")
		hw_Render_dump(Cmd, SwayWaves[0], wave_dir1, SwayWavesOld[0], wave_dir1_old, 1, LodHQ, CullFrustum);
	}

	// Wave1
	{
		PROF_EVENT("Wave1")
		hw_Render_dump(Cmd, SwayWaves[1], wave_dir2, SwayWavesOld[1], wave_dir2_old, 2, LodHQ, CullFrustum);
	}

	// Still
	if(RImplementation.phase != CRender::PHASE_SMAP)
	{
		PROF_EVENT("Still")
		hw_Render_dump(Cmd, wave, wave_dir2, wave_old, wave_dir2_old, 0, LodLQ, CullFrustum);
	}

	Cmd.SetCullMode(ERHI_CULLMODE::BACK);
}

void CDetailManager::hw_Render_dump(GfxCmdList& Cmd, const Fvector4& wave, const Fvector4& wind, const Fvector4& wave_old, const Fvector4& wind_old, u32 var_id, u32 lod_id, const CFrustum* CullFrustum)
{
	const bool EditorMode = Device.IsEditorMode();
	if (!EditorMode && !objects.empty())
	{
		//Render state, shaders & so on [only 1st pass]
		Cmd.SetPass(objects[0]->shader->E[lod_id], 0);
	}

	bool phase_shmap = RImplementation.phase == CRender::PHASE_SMAP;
	if(!phase_shmap)
		RImplementation.apply_lmaterial(Cmd); //Material ID

	Cmd.Constants.Write<CBPass>().consts.set(1.f, 1.f, ps_r__Detail_l_aniso, ps_r__Detail_l_ambient);

	if(var_id != 0)
	{
		Cmd.Constants.Write<CBPass>().wave = wave;
		Cmd.Constants.Write<CBPass>().wind = wind;

		Cmd.Constants.Write<CBPass>().wave_old = wave_old;
		Cmd.Constants.Write<CBPass>().wind_old = wind_old;
	}

	if (!EditorMode)
	{
		bool in_outdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && RImplementation.GraphMain.PortalTraverser.IsVisited(RImplementation.pOutdoorSector->index));
		if (!in_outdoor)
			return;
	}

	if (phase_shmap && CullFrustum)
	{
		for (CDetail* ObjectPtr : objects)
		{
			CDetail& Object = *ObjectPtr;
			auto& items = Object.m_items[render_key][var_id];
			u32 totalInstances = items.size();
			if (totalInstances == 0) continue;

			Cmd.SetPass(Object.shader->E[lod_id], 0);

			const GeometryAlloc& Block = Object.Alloc;
			Cmd.SetGeometry(Object.hw_Geom);

			const float ObjectRadius = Object.bv_sphere.P.magnitude() + Object.bv_sphere.R;
			xr_vector<CDetail::SlotItem> Seen;
			std::copy_if(items.begin(), items.end(), std::back_inserter(Seen), [&](const CDetail::SlotItem& Instance) { return CullFrustum->testSphere_dirty(Instance.pos, ObjectRadius * Instance.scale); });

			if (!Seen.empty())
			{
				Cmd.SetResource(ERHI_SHADER_TYPE::VS, ShaderBindings::Texture("detail_buffer"), RImplementation.NriPasses.StreamRecords(Seen.data(), u32(Seen.size() * sizeof(CDetail::SlotItem)), sizeof(CDetail::SlotItem)));
				Cmd.DrawIndexedInstanced(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Block.IndexCount, u32(Seen.size()), Block.IndexBase, Block.VertexBase);
			}
		}
	}
	else
	{
		for (u32 PassIdx = 0; PassIdx < SHADER_PASSES_MAX; ++PassIdx)
		{
			for (CDetail* ObjectPtr : objects)
			{
				CDetail& Object = *ObjectPtr;
				if (PassIdx >= Object.shader->E[lod_id]->passes.size() || (RImplementation.ForwardPassOnly != u32(-1) && PassIdx != RImplementation.ForwardPassOnly))
				{
					continue;
				}

				Cmd.SetPass(Object.shader->E[lod_id], PassIdx);
				auto& items = Object.m_items[render_key][var_id];
				u32 totalInstances = items.size();
				if (u32(0) == totalInstances) continue;

				Cmd.SetGeometry(Object.hw_Geom);
				const u32 Split = std::min(Object.FarStart[render_key][var_id], totalInstances);
				const u32 Ranges[2][3] = { { 0, Split, Object.number_indices }, { Split, totalInstances, Object.FarCount } };

				for (const auto& Range : Ranges)
				{
					if (Range[1] > Range[0])
					{
						Cmd.SetResource(ERHI_SHADER_TYPE::VS, ShaderBindings::Texture("detail_buffer"), RImplementation.NriPasses.StreamRecords(items.data() + Range[0], u32((Range[1] - Range[0]) * sizeof(CDetail::SlotItem)), sizeof(CDetail::SlotItem)));
						Cmd.DrawIndexedInstanced(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Range[2], Range[1] - Range[0], Object.Alloc.IndexBase, Object.Alloc.VertexBase);
					}
				}
			}
		}
	}
}
