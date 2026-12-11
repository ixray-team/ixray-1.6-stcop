#include "stdafx.h"
#include "../xrRender/DetailManager.h"
#include "../../xrEngine/xr_ioc_cmd.h"
#include <span>
void CDetailManager::hw_Load()
{
	//Prepare descs
	RHIBufferDesc bufferDesc{};
	bufferDesc.Usage = ERHI_USAGE::USAGE_DYNAMIC;
	bufferDesc.Type = ERHI_BUFFER_TYPE::STRUCTURED;
	bufferDesc.CPUAccessFlags = ERHI_CPU_ACCESS_FLAG::ERHI_CPU_ACCESS_FLAG_WRITE;
	bufferDesc.StructureByteStride = sizeof(CDetail::SlotItem);

	RHIShaderResourceViewDesc srvDesc{};
	srvDesc.Format = ERHI_FORMAT::UNKNOWN;

	const u32 bufferSizes[] = { 64, 128, 256, 512, 1024, 2048, 4096, 8192/*, 16384, 32768, 65536*/ };
	//Create the buffers & SRV
	for (int i = 0; i < std::size(bufferSizes); ++i)
	{
		u32 buff_size = bufferSizes[i];
		//Buffer
		bufferDesc.Size = buff_size * sizeof(CDetail::SlotItem);
		IRHIBuffer* buffer = GRHI->CreateBuffer(bufferDesc, nullptr);
		if (!buffer)
		{
			continue;
		}

		//SRV
		srvDesc.ElementWidth = buff_size;
		IRHIShaderResourceView* srv = GRHI->CreateShaderResourceView(buffer, &srvDesc);
		if (!srv)
		{
			buffer->Release();
			continue;
		}
		DetailInstanceBuffers[buff_size] = std::make_pair(buffer, srv);
	}
}

void CDetailManager::hw_Unload()
{
	for (auto& [_, it] : DetailInstanceBuffers)
	{
		_RELEASE(it.first);
		_RELEASE(it.second);
	}
}

void CDetailManager::hw_Render(light* Light, const CFrustum* ShadowView)
{
	PROF_EVENT("CDetailManager::hw_Render");
	const bool Outdoor = RImplementation.SectorsCount() <= 1 ||
		(RImplementation.pOutdoorSector && PortalTraverser.i_marker == RImplementation.pOutdoorSector->r_marker);
	if (!Outdoor)
	{
		return;
	}

#if RENDER == R_R4 && !defined(_EDITOR)
	const FogView CurrentFog = GetFogView();
	if (CurrentFog.Distance <= 0.f)
	{
		return;
	}
	const FogView* Fog = NeedsFogRecheck(CurrentFog) ? &CurrentFog : nullptr;
#else
	const FogView* Fog = nullptr;
#endif

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_xform_world(Fidentity);

	const bool ShadowPass = RImplementation.phase == CRender::PHASE_SMAP;
	const auto LodHQ = ShadowPass ? SE_R2_DETAIL_SHADOW_HQ : SE_R2_NORMAL_HQ;
	Fvector4 Wave, PreviousWave;
	{
		PROF_EVENT("Wave0");
		Wave.set(1.f / 5.f, 1.f / 7.f, 1.f / 3.f, m_time_pos);
		PreviousWave.set(1.f / 5.f, 1.f / 7.f, 1.f / 3.f, m_time_pos_old);
		hw_Render_dump(Wave.div(PI_MUL_2), wave_dir1, PreviousWave.div(PI_MUL_2), wave_dir1_old, 1, LodHQ, Light, ShadowView, Fog);
	}
	{
		PROF_EVENT("Wave1");
		Wave.set(1.f / 3.f, 1.f / 7.f, 1.f / 5.f, m_time_pos);
		PreviousWave.set(1.f / 3.f, 1.f / 7.f, 1.f / 5.f, m_time_pos_old);
		hw_Render_dump(Wave.div(PI_MUL_2), wave_dir2, PreviousWave.div(PI_MUL_2), wave_dir2_old, 2, LodHQ, Light, ShadowView, Fog);
	}
	if (!ShadowPass)
	{
		PROF_EVENT("Still");
		hw_Render_dump(Wave, wave_dir2, PreviousWave, wave_dir2_old, 0, SE_R2_NORMAL_LQ, nullptr, nullptr, Fog);
	}

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
}

void CDetailManager::hw_Render_dump(const Fvector4& Wave, const Fvector4& Wind, const Fvector4& PreviousWave,
	const Fvector4& PreviousWind, u32 Variant, u32 Lod, light* Light, const CFrustum* ShadowView, const FogView* Fog)
{
	const bool ShadowPass = RImplementation.phase == CRender::PHASE_SMAP;
	const bool FilterLight = ShadowPass && Light;
	const bool Prepared = !FilterLight && ps_r2_ls_flags.test(R2FLAG_FAST_DETAILS_UPDATE)
#if RENDER == R_R4 && !defined(_EDITOR)
		&& HasPreparedBuffers()
#endif
		;
	const SPass* BoundPass = nullptr;
#if RENDER == R_R4 && !defined(_EDITOR) && defined(IXRAY_PROFILER)
	u32 Candidates = 0;
	u32 Submitted = 0;
#endif

	for (auto& Model : objects)
	{
		const auto& Items = Model.m_items[render_key][Variant];
		const u32 Count = u32(Items.size());
		if (!Count)
		{
			continue;
		}
		auto* Element = Model.shader ? Model.shader->E[Lod]._get() : nullptr;
		if (!Element || Element->passes.empty() || !Element->passes[0])
		{
			continue;
		}

		bool Partial = false;
#if RENDER == R_R4 && !defined(_EDITOR)
#if defined(IXRAY_PROFILER)
		if (ShadowView)
		{
			Candidates += Count;
		}
#endif
		if (!FilterLight && (ShadowView || Fog))
		{
			const auto& Batches = Model.InstanceBatches[render_key][Variant];
			VisibleBatches.clear();
			for (u32 Index = 0; Index < Batches.size(); ++Index)
			{
				const auto& Batch = Batches[Index];
				const EFC_Visible FogVisibility = Fog ? Fog->Classify(Batch.Box) : fcvFully;
				if (FogVisibility == fcvNone)
				{
					continue;
				}
				if (ShadowView)
				{
					Fbox Bounds = Batch.Box;
					// The wind term in deffer_detail moves positions only along world X and Z.
					Bounds.grow(Fvector{EPS_L + std::abs(Wind.x) * Batch.WindScale, EPS_L,
						EPS_L + std::abs(Wind.z) * Batch.WindScale});
					u32 Planes = FRUSTUM_P_LRTB;
					if (ShadowView->testAABB(Bounds.data(), Planes) == fcvNone)
					{
						continue;
					}
				}
				const bool FilterFog = FogVisibility == fcvPartial;
				VisibleBatches.push_back({Index, FilterFog});
				Partial |= FilterFog;
			}
			if (VisibleBatches.empty())
			{
				continue;
			}
			Partial |= VisibleBatches.size() != Batches.size();
		}
#endif

		if (BoundPass != Element->passes[0]._get())
		{
			RCache.set_Element(Element);
			if (!ShadowPass)
			{
				RImplementation.apply_lmaterial();
			}
			if (Variant != 0)
			{
				RCache.set_c("wave", Wave);
				RCache.set_c("dir2D", Wind);
				RCache.set_c("wave_old", PreviousWave);
				RCache.set_c("dir2D_old", PreviousWind);
			}
			RCache.FlushConstants();
			BoundPass = Element->passes[0]._get();
		}
		RCache.set_Geometry(Model.hw_Geom);

		const auto Draw = [&](u32 Instances)
		{
			RCache.RenderInstancedIndexed(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 0, 0, Model.number_vertices,
				0, Model.number_indices / 3, Instances, 0, false);
#if RENDER == R_R4 && !defined(_EDITOR) && defined(IXRAY_PROFILER)
			if (ShadowView)
			{
				Submitted += Instances;
			}
#endif
		};
		if (Prepared && !Partial)
		{
			GRHI->ShaderResourceCache->SetVSResource(0, Model.DetailGPUBoundBuffers[render_key][Variant].second);
			Draw(Count);
			continue;
		}

		const auto FindBuffer = [&](u32 Required)
		{
			const auto Entry = DetailInstanceBuffers.lower_bound(Required);
			return Entry == DetailInstanceBuffers.end() ? std::prev(Entry) : Entry;
		};
		const auto DrawPooled = [&](std::span<const CDetail::SlotItem> Instances)
		{
			if (DetailInstanceBuffers.empty())
			{
				return;
			}
			const auto& [Capacity, BufferAndView] = *FindBuffer(u32(Instances.size()));
			const auto& [Buffer, View] = BufferAndView;
			GRHI->ShaderResourceCache->SetVSResource(0, View);
			while (!Instances.empty())
			{
				const auto Chunk = Instances.first(std::min(size_t(Capacity), Instances.size()));
				RHIMappedSubresource Mapped{};
				if (!Buffer->Map(ERHI_BUFFER_MAP::WRITE_DISCARD, 0, &Mapped))
				{
					break;
				}
				std::memcpy(Mapped.pData, Chunk.data(), Chunk.size_bytes());
				Buffer->Unmap();
				Draw(u32(Chunk.size()));
				Instances = Instances.subspan(Chunk.size());
			}
		};
		const auto DrawFiltered = [&](std::span<const CDetail::SlotItem> ItemsToTest, const auto& Accept)
		{
			if (DetailInstanceBuffers.empty())
			{
				return;
			}
			const auto& [Capacity, BufferAndView] = *FindBuffer(u32(ItemsToTest.size()));
			const auto& [Buffer, View] = BufferAndView;
			GRHI->ShaderResourceCache->SetVSResource(0, View);
			u32 Instances = 0;
			RHIMappedSubresource Mapped{};
			for (const auto& Item : ItemsToTest)
			{
				if (!Accept(Item.pos))
				{
					continue;
				}
				if (Instances == 0 && !Buffer->Map(ERHI_BUFFER_MAP::WRITE_DISCARD, 0, &Mapped))
				{
					break;
				}
				std::memcpy(static_cast<u8*>(Mapped.pData) + Instances * sizeof(Item), &Item, sizeof(Item));
				if (++Instances == Capacity)
				{
					Buffer->Unmap();
					Draw(Instances);
					Instances = 0;
				}
			}
			if (Instances != 0)
			{
				Buffer->Unmap();
				Draw(Instances);
			}
		};

#if RENDER == R_R4 && !defined(_EDITOR)
		if (Partial)
		{
			const auto& Views = Model.InstanceBatchViews[render_key][Variant];
			for (const auto& [Index, FilterFog] : VisibleBatches)
			{
				const u32 Start = Index * CDetail::InstanceBatchSize;
				const u32 BatchCount = std::min(CDetail::InstanceBatchSize, Count - Start);
				const auto Batch = std::span(Items).subspan(Start, BatchCount);
				if (FilterFog)
				{
					DrawFiltered(Batch, [&](const Fvector& Position) { return Fog->Contains(Position); });
				}
				else if (Prepared && Index < Views.size())
				{
					GRHI->ShaderResourceCache->SetVSResource(0, Views[Index].get());
					Draw(BatchCount);
				}
				else
				{
					DrawPooled(Batch);
				}
			}
			continue;
		}
#endif

		if (!FilterLight)
		{
			DrawPooled(Items);
			continue;
		}

		const auto& Sphere = Light->SpatialComponent->sphere;
		const float RangeSquared = _sqr(Sphere.R);
		DrawFiltered(Items, [&](const Fvector& Position)
		{
			return Sphere.P.distance_to_sqr(Position) < RangeSquared && (!Fog || Fog->Contains(Position));
		});
	}

#if RENDER == R_R4 && !defined(_EDITOR) && defined(IXRAY_PROFILER)
	if (ShadowView)
	{
		OPTICK_TAG("Grass candidate instances", Candidates);
		OPTICK_TAG("Grass shadow instances", Submitted);
	}
#endif
}

