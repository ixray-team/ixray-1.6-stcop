#include "stdafx.h"
#include "DetailManager.h"

#ifndef USE_DX11
const int quant = 16384;

static D3DVERTEXELEMENT9 dwDecl[] =
{
	{ 0, 0,  D3DDECLTYPE_FLOAT3,	D3DDECLMETHOD_DEFAULT, 	D3DDECLUSAGE_POSITION,	0 },	// pos
	{ 0, 12, D3DDECLTYPE_SHORT4,	D3DDECLMETHOD_DEFAULT, 	D3DDECLUSAGE_TEXCOORD,	0 },	// uv
	D3DDECL_END()
};

#pragma pack(push,1)
struct	vertHW
{
	float		x, y, z;
	short		u, v, t, mid;
};
#pragma pack(pop)

ICF short QC(float v)
{
	int t = iFloor(v * float(quant)); clamp(t, -32768, 32767);
	return short(t & 0xffff);
}

void CDetailManager::hw_Load()
{
	// Create shader to access constant storage
	ref_shader S; S.create("details\\set");
	R_constant_table& T0 = *(S->E[0]->passes[0]->constants);
	R_constant_table& T1 = *(S->E[1]->passes[0]->constants);
	hwc_consts = T0.get("consts");
	hwc_wave = T0.get("wave");
	hwc_wind = T0.get("dir2D");
	hwc_array = T0.get("array");
	hwc_s_consts = T1.get("consts");
	hwc_s_xform = T1.get("xform");
	hwc_s_array = T1.get("array");

	// Analyze batch-size
	hw_BatchSize = 50;

	// Pre-process objects
	u32			dwVerts		= 0;
	u32			dwIndices	= 0;
	for (u32 o=0; o<objects.size(); o++)
	{
#ifndef _EDITOR 
		const CDetail& D	=	objects[o];
#else
		const CDetail& D	=	*objects[o];
#endif
		dwVerts		+=	D.number_vertices*hw_BatchSize;
		dwIndices	+=	D.number_indices*hw_BatchSize;
	}
	u32			vSize		= sizeof(vertHW);
	Msg("* [DETAILS] %d v(%d), %d p",dwVerts,vSize,dwIndices/3);


	// Determine POOL & USAGE
	u32 dwUsage		=	D3DUSAGE_WRITEONLY;

	// Create VB/IB
	RHIBufferDesc vbDesc = {};
	vbDesc.Size = dwVerts * vSize;
	vbDesc.Type = ERHI_BUFFER_TYPE::VERTEX;
	vbDesc.Usage = ERHI_USAGE::USAGE_DEFAULT; // или USAGE_DYNAMIC по необходимости
	vbDesc.CPUAccessFlags = 0;

	RHIBufferDesc ibDesc = {};
	ibDesc.Size = dwIndices * 2;
	ibDesc.Type = ERHI_BUFFER_TYPE::INDEX;
	ibDesc.Usage = ERHI_USAGE::USAGE_DEFAULT; // или USAGE_DYNAMIC
	ibDesc.CPUAccessFlags = 0;

	// создаём буферы через RHI
	IRHIBuffer* hw_VB = GRHI->CreateBuffer(vbDesc, nullptr);
	IRHIBuffer* hw_IB = GRHI->CreateBuffer(ibDesc, nullptr);


	Msg("* [DETAILS] Batch(%d), VB(%dK), IB(%dK)", hw_BatchSize, (dwVerts * vSize) / 1024, (dwIndices * 2) / 1024);

	// Fill VB
	{
		vertHW* pV{};

		vertHW*			pVOriginal;
		pVOriginal	=	xr_alloc<vertHW>(dwVerts);
		pV = pVOriginal;

		for (u32 o=0; o<objects.size(); o++)
		{
#ifndef _EDITOR 
			const CDetail& D	=	objects[o];
#else
			const CDetail& D	=	*objects[o];
#endif
			for (u32 batch=0; batch<hw_BatchSize; batch++)
			{
				u32 mid	=	batch;
				for (u32 v=0; v<D.number_vertices; v++)
				{
					const Fvector&	vP = D.vertices[v].P;
					pV->x	=	vP.x;
					pV->y	=	vP.y;
					pV->z	=	vP.z;
					pV->u	=	QC(D.vertices[v].u);
					pV->v	=	QC(D.vertices[v].v);
					pV->t	=	QC(vP.y/(D.bv_bb.max.y-D.bv_bb.min.y));
					pV->mid	=	short(mid);
					pV++;
				}
			}
		}
		R_CHK(RHIUtils::CreateVertexBuffer(&hw_VB, pVOriginal, dwVerts*vSize));
		xr_free(pVOriginal);
	}

	// Fill IB
	{
		u16* pI{};

		u16* pIOriginal;
		pIOriginal = xr_alloc<u16>(dwIndices);
		pI	= pIOriginal;

		for (u32 o=0; o<objects.size(); o++)
		{
#ifndef _EDITOR 
			const CDetail& D	=	objects[o];
#else
			const CDetail& D	=	*objects[o];
#endif
			u16		offset	=	0;
			for (u32 batch=0; batch<hw_BatchSize; batch++)
			{
				for (u32 i=0; i<u32(D.number_indices); i++)
					*pI++	=	u16(u16(D.indices[i]) + u16(offset));
				offset		=	u16(offset+u16(D.number_vertices));
			}
		}

		R_ASSERT(RHIUtils::CreateIndexBuffer(&hw_IB, pIOriginal, dwIndices*2));
		xr_free(pIOriginal);
	}

	// Declare geometry
	hw_Geom.create		(dwDecl, hw_VB, hw_IB);
}


void CDetailManager::hw_Unload()
{
	// Destroy VS/VB/IB
	hw_Geom.destroy();
	_RELEASE(hw_IB);
	_RELEASE(hw_VB);
}

void CDetailManager::hw_Render(light*L)
{
	PROF_EVENT("CDetailManager::hw_Render");
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_xform_world	(Fidentity);
	// Setup geometry and DMA
	RCache.set_Geometry		(hw_Geom);

	float		scale			=	1.f/float(quant);
	Fvector4	wave;

	// Wave0
	{
		PROF_EVENT("Wave0")
		wave.set(1.f / 5.f, 1.f / 7.f, 1.f / 3.f, m_time_pos);
		RCache.set_c(&*hwc_consts, scale, scale, ps_r__Detail_l_aniso, ps_r__Detail_l_ambient);				// consts
		RCache.set_c(&*hwc_wave, wave.div(PI_MUL_2));	// wave
		RCache.set_c(&*hwc_wind, wave_dir1);																					// wind-dir
		if (CPU::ID().hasFeature(CPUFeature::AVX))
		{
			if(L)
				hw_Render_dump<__m256, true>(&*hwc_array, 1, 0, L);
			else
				hw_Render_dump<__m256, false>(&*hwc_array, 1, 0);
		}
		else
		{
			if (L)
				hw_Render_dump<CDetail::SlotItem, true>(&*hwc_array, 1, 0, L);
			else
				hw_Render_dump<CDetail::SlotItem, false>(&*hwc_array, 1, 0);
		}
	}

	// Wave1
	{
		PROF_EVENT("Wave1")
		wave.set(1.f / 3.f, 1.f / 7.f, 1.f / 5.f, m_time_pos);
		RCache.set_c(&*hwc_wave, wave.div(PI_MUL_2));	// wave
		RCache.set_c(&*hwc_wind, wave_dir2);																					// wind-dir
		if (CPU::ID().hasFeature(CPUFeature::AVX))
		{
			if (L)
				hw_Render_dump<__m256, true>(&*hwc_array, 2, 0, L);
			else
				hw_Render_dump<__m256, false>(&*hwc_array, 2, 0);
		}
		else
		{
			if (L)
				hw_Render_dump<CDetail::SlotItem, true>(&*hwc_array, 2, 0, L);
			else
				hw_Render_dump<CDetail::SlotItem, false>(&*hwc_array, 2, 0);
		}
	}

	// Still
	{
		PROF_EVENT("Still")
		RCache.set_c(&*hwc_s_consts, scale, scale, scale, 1.f);
		RCache.set_c(&*hwc_s_xform, SceneDepth::Reversed() ? RCache.xforms.m_vp : RDEVICE.mFullTransform);
		if (CPU::ID().hasFeature(CPUFeature::AVX))
		{
			if (L)
				hw_Render_dump<__m256, true>(&*hwc_s_array, 0, 1, L);
			else
				hw_Render_dump<__m256, false>(&*hwc_s_array, 0, 1);
		}
		else
		{
			if (L)
				hw_Render_dump<CDetail::SlotItem, true>(&*hwc_s_array, 0, 1, L);
			else
				hw_Render_dump<CDetail::SlotItem, false>(&*hwc_s_array, 0, 1);
		}
	}

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
}

template<typename T, bool light_phase>
void CDetailManager::hw_Render_dump(ref_constant x_array, u32 var_id, u32 lod_id, light*L)
{
#if RENDER==R_R2
	bool phase_shmap = RImplementation.phase == CRender::PHASE_SMAP;
	if (phase_shmap && var_id == 0)
		return;
#endif
#ifndef _EDITOR
	bool in_outdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && PortalTraverser.i_marker == RImplementation.pOutdoorSector->r_marker);
	if (!in_outdoor)
	{
		return;
	}
#endif 
	// Matrices and offsets
	u32 vOffset	= 0;
	u32 iOffset	= 0;

	// Iterate
#ifndef _EDITOR

#if RENDER == R_R1
	float Wind = 0.f;
	if constexpr (light_phase)
	{
		if (var_id != 0)
		{
			Wind = (var_id == 1 ? wave_dir1 : wave_dir2).magnitude();
		}
	}
#else
	Fvector l_spatial_pos = L ? L->SpatialComponent->sphere.P : zero_vel;
	float l_range_sqr = L ? _sqr(L->SpatialComponent->sphere.R) : EPS;
#endif

	for (CDetail& Object : objects)
	{
#else
	for (CDetail* D : objects)
	{
		CDetail& Object = *D;
#endif
		const u32 VertexOffset = vOffset;
		const u32 IndexOffset = iOffset;
		vOffset += hw_BatchSize * Object.number_vertices;
		iOffset += hw_BatchSize * Object.number_indices;

		auto& Items = Object.m_items[render_key][var_id];
		if (Items.empty())
		{
			continue;
		}
#if RENDER == R_R1 && !defined(_EDITOR)
		if constexpr (light_phase)
		{
			const auto Element = RImplementation.phase == CRender::PHASE_SPOT ? SE_R1_LSPOT : SE_R1_LPOINT;
			auto& Shader = Object.shader->E[Element];
			if (!Shader || Shader->passes.size() <= lod_id)
			{
				continue;
			}
			RCache.set_Element(Shader, lod_id);
		}
		else
#endif
		{
			RCache.set_Element(Object.shader->E[lod_id]);
		}
		RImplementation.apply_lmaterial();
		const u32 Base = x_array->vs.index;
		auto& Cache = RCache.get_ConstantCache_Vertex();
		auto* Storage = reinterpret_cast<T*>(Cache.get_array_f().access(Base));
		u32 Count = 0;
		auto Flush = [&]()
		{
			Cache.b_dirty = true;
			Cache.get_array_f().dirty(Base, Base + Count * 2);
			RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, VertexOffset, 0, Count * Object.number_vertices, IndexOffset, Count * Object.number_indices / 3);
			Count = 0;
		};
		auto Submit = [&](CDetail::SlotItem& Instance)
		{
			Storage[Count++] = reinterpret_cast<T&>(Instance);
			if (Count == hw_BatchSize)
			{
				Flush();
			}
		};

#if RENDER == R_R1 && !defined(_EDITOR)
		if constexpr (light_phase)
		{
			// Slot bounds use half extents, while the model origin may be at the roots.
			const auto& Sphere = L->SpatialComponent->sphere;
			const float Height = std::max(std::abs(Object.bv_bb.min.y), std::abs(Object.bv_bb.max.y));
			const float Padding = Object.bv_sphere.P.magnitude() + 2.f * Wind * Height;
			const float ModelRadius = Object.bv_sphere.R + Padding;
			const auto& Batches = Object.LightBatches[render_key][var_id];
			for (size_t Index = 0; Index < Batches.size(); ++Index)
			{
				const auto& Batch = Batches[Index];
				const float Range = Sphere.R + Padding * Batch.MaxScale;
				Fbox LightBox;
				LightBox.setb(Sphere.P, {Range, Range, Range});
				if (!LightBox.intersect(Batch.Box))
				{
					continue;
				}
				const size_t End = Index + 1 < Batches.size() ? Batches[Index + 1].Begin : Items.size();
				for (size_t Item = Batch.Begin; Item < End; ++Item)
				{
					const float Radius = std::abs(Items[Item].scale) * ModelRadius;
					if (Sphere.P.distance_to_sqr(Items[Item].pos) <= _sqr(Sphere.R + Radius))
					{
						Submit(Items[Item]);
					}
				}
			}
		}
		else
#endif
		{
			for (auto& Instance : Items)
			{
#if RENDER == R_R2 && !defined(_EDITOR)
				if constexpr (light_phase)
				{
					if (l_spatial_pos.distance_to_sqr(Instance.pos) >= l_range_sqr)
					{
						continue;
					}
				}
#endif
				Submit(Instance);
			}
		}
		if (Count)
		{
			Flush();
		}
	}
}

#endif