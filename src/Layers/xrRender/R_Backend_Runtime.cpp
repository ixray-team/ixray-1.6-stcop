#include "stdafx.h"
#include <DirectXMath.h>
using namespace DirectX;

#include "../../xrCore/Collision/Frustum.h"

#if defined(USE_DX11) && RENDER == R_R4
#include <utility>
#include "../../xrEngine/xr_object.h"
#include "FBasicVisual.h"
#include "r__dsgraph_types.h"
#endif

void CBackend::OnFrameEnd	()
{
	if (!g_dedicated_server)
	{
#ifdef USE_DX11
		Invalidate			();
#else //USE_DX11

		for (u32 Stage = 0; Stage < mtMaxPixelShaderTextures; ++Stage)
		{
			if (Stage < Caps.raster.dwStages || textures_ps[Stage])
			{
				CHK_DX(RDevice->SetTexture(Stage, nullptr));
			}
		}
		for (u32 Stage = 0; Stage < mtMaxVertexShaderTextures; ++Stage)
		{
			if (textures_vs[Stage])
			{
				CHK_DX(RDevice->SetTexture(RHI_VERTEX_TEXTURESAMPLER + Stage, nullptr));
			}
		}
		CHK_DX				(RDevice->SetStreamSource	(0,nullptr,0,0));
		CHK_DX				(RDevice->SetIndices			(nullptr));
		CHK_DX				(RDevice->SetVertexShader	(nullptr));
		CHK_DX				(RDevice->SetPixelShader		(nullptr));
		Invalidate			();
#endif
	}
//#endif
}

void CBackend::OnFrameBegin	()
{
	if (!g_dedicated_server)
	{
#ifdef USE_DX11
		Invalidate();
#if RENDER == R_R4 && defined(DEBUG_DRAW)
		InputLayoutMarkers.clear();
#endif
		//	DX9 sets base rt nd base zb by default
		RImplementation.rmNormal();
		set_RT				(RImplementation.Target->rt_BackbufferLUT->pRT);
#endif //USE_DX11
		Memory.mem_fill		(&stat,0,sizeof(stat));
		Vertex.Flush		();
		Index.Flush			();
		set_Stencil			(false);
	}
//#endif
}

#if defined(USE_DX11) && RENDER == R_R4
void CBackend::ReportInputLayoutFailure(HRESULT Result)
{
	const auto* Draw = InputLayoutDraw;
	if ((Draw || Result != E_INVALIDARG) && decl->MarkInputLayoutReported(*InputLayoutShader, Draw != nullptr))
	{
		if (Result != E_INVALIDARG)
		{
			decl->LogInputLayoutFailure(*InputLayoutShader, vb_stride, Result);
		}
		if (Draw)
		{
			const auto* Object = Draw->pObject ? Draw->pObject->dcast_CObject() : nullptr;
			const shared_str Name = Object ? Object->cName() : shared_str{};
			const shared_str Section = Object ? Object->cNameSect() : shared_str{};
			const shared_str Model = Object ? Object->cNameVisual() : shared_str{};
			const shared_str Visual = Draw->pVisual->getDebugName();
			Msg("! [input layout] object='%s' id=%d section='%s' model='%s' mesh='%s' type=%u position=(%.3f, %.3f, %.3f) VS='%s' declaration=%p",
				Name ? Name.c_str() : "-", Object ? int(Object->ID()) : -1, Section ? Section.c_str() : "-",
				Model ? Model.c_str() : "-", Visual ? Visual.c_str() : "-", Draw->pVisual->Type,
				Draw->Matrix.c.x, Draw->Matrix.c.y, Draw->Matrix.c.z, InputLayoutShader->cName.c_str(), static_cast<const void*>(decl));
		}
	}

#ifdef DEBUG_DRAW
	if (!g_InputLayoutMarkers || !Draw)
	{
		return;
	}
	if (g_InputLayoutMarkerId >= 0)
	{
		const auto* Object = Draw->pObject ? Draw->pObject->dcast_CObject() : nullptr;
		if (!Object || Object->ID() != g_InputLayoutMarkerId)
		{
			return;
		}
	}
	const void* Key = Draw->pObject ? static_cast<const void*>(Draw->pObject) : static_cast<const void*>(Draw->pVisual);
	if (InputLayoutMarkers.size() >= 64 || std::ranges::find(InputLayoutMarkers, Key) != InputLayoutMarkers.end())
	{
		return;
	}
	InputLayoutMarkers.push_back(Key);

	auto* Owner = Draw->pObject ? Draw->pObject->renderable.visual : nullptr;
	const auto& Box = Owner ? Owner->getVisData().box : Draw->pVisual->vis.box;
	const Fmatrix& World = Owner ? Draw->pObject->renderable.xform : Draw->Matrix;
	Fvector Center, HalfSize;
	Box.get_CD(Center, HalfSize);
	if (!_valid(Center) || !_valid(HalfSize) || HalfSize.x < 0.f || HalfSize.y < 0.f || HalfSize.z < 0.f)
	{
		return;
	}
	HalfSize.x = std::max(HalfSize.x, 0.08f);
	HalfSize.y = std::max(HalfSize.y, 0.08f);
	HalfSize.z = std::max(HalfSize.z, 0.08f);
	Fmatrix Marker = World;
	World.transform_tiny(Marker.c, Center);
	dbg_DrawOBB(Marker, HalfSize, bgr2rgb(color_xrgb(255, 48, 48)));
#endif
}
#endif

void CBackend::Invalidate	()
{
	if (GRHI != nullptr)
	{
		GRHI->InvalidateShaderBindings();
		GRHI->SetRenderTargetView(nullptr, 0);
		GRHI->SetRenderTargetView(nullptr, 1);
		GRHI->SetRenderTargetView(nullptr, 2);
		GRHI->SetRenderTargetView(nullptr, 3);
		GRHI->SetRenderTargetView(nullptr, 4);
		GRHI->SetRenderTargetView(nullptr, 5);
		GRHI->SetDepthStencilView(nullptr, true);
	}

	decl						= nullptr;
	vb							= nullptr;
	ib							= nullptr;
	vb_stride					= 0;

	state						= nullptr;
	ctable						= nullptr;

	T							= nullptr;
	M							= nullptr;
	C							= nullptr;

	//	Since constant buffers are unmapped (for DirecX 10)
	//	transform setting handlers should be unmapped too.
	xforms.unmap	();

#ifdef USE_DX11
	m_pInputLayout				= nullptr;
	m_PrimitiveTopology			= D3D_PRIMITIVE_TOPOLOGY_UNDEFINED;
	m_bChangedRTorZB			= false;
	InputLayoutShader = nullptr;
	InputLayoutCache.fill({});
	for (int i=0; i<MaxCBuffers; ++i)
	{
		m_aPixelConstants[i] = 0;
		m_aVertexConstants[i] = 0;
		m_aGeometryConstants[i] = 0;
		m_aHullConstants[i] = 0;
		m_aDomainConstants[i] = 0;
		m_aComputeConstants[i] = 0;
	}

	if (GRHI != nullptr)
	{
		GRHI->StateManager->Reset();
		//	Redundant call. Just no note that we need to unmap const
		//	if we create dedicated class.
		GRHI->StateManager->UnmapConstants();
	}

	SSManager.ResetDeviceState();

	if (GRHI && GRHI->ShaderResourceCache)
	{
		GRHI->ShaderResourceCache->ResetDeviceState();
	}

	for (u32 gs_it =0; gs_it < mtMaxGeometryShaderTextures;)	textures_gs	[gs_it++]	= 0;
	for (u32 hs_it =0; hs_it < mtMaxHullShaderTextures;)	textures_hs	[hs_it++]	= 0;
	for (u32 ds_it =0; ds_it < mtMaxDomainShaderTextures;)	textures_ds	[ds_it++]	= 0;
	for (u32 cs_it =0; cs_it < mtMaxComputeShaderTextures;)	textures_cs	[cs_it++]	= 0;
#if RENDER == R_R4
	TextureEnds.fill(0);
#endif
#endif //USE_DX11

	for (u32 ps_it =0; ps_it < mtMaxPixelShaderTextures;)	textures_ps	[ps_it++]	= nullptr;
	for (u32 vs_it =0; vs_it < mtMaxVertexShaderTextures;)	textures_vs	[vs_it++]	= nullptr;
#ifdef _EDITOR
	for (u32 m_it =0; m_it< 8;)		matrices	[m_it++]	= nullptr;
#endif
}

void CBackend::set_Textures(STextureList* _T)
{
	PROF_EVENT("set_Textures");
	if (T == _T)	return;
	T = _T;
	//	If resources weren't set at all we should clear from resource #0.
	int _last_ps = -1;
	int _last_vs = -1;
#ifdef USE_DX11
	int _last_gs = -1;
	int _last_hs = -1;
	int _last_ds = -1;
	int _last_cs = -1;
#endif //USE_DX11
	STextureList::iterator	_it = _T->begin();
	STextureList::iterator	_end = _T->end();

	for (; _it != _end; _it++)
	{
		std::pair<u32, ref_texture>& loader = *_it;
		u32			load_id = loader.first;
		CTexture* load_surf = loader.second ? &*loader.second : nullptr;
		//		if (load_id < 256)		{
		if (load_id < CTexture::rstVertex)
		{
			//	Set up pixel shader resources
			VERIFY(load_id < mtMaxPixelShaderTextures);
			// ordinary pixel surface
			if ((int)load_id > _last_ps)		_last_ps = load_id;
			if (textures_ps[load_id] != load_surf)
			{
				textures_ps[load_id] = load_surf;
				if (load_surf)
				{
					load_surf->bind(load_id);
				}
			}
		}
		else
#ifdef USE_DX11
			if (load_id < CTexture::rstGeometry)
#endif
			{
				//	Set up pixel shader resources
				//VERIFY(load_id < CTexture::rstVertex + mtMaxVertexShaderTextures);

				// vertex only //d-map or vertex	
				u32		load_id_remapped = load_id - CTexture::rstVertex;
				if ((int)load_id_remapped > _last_vs)	_last_vs = load_id_remapped;
				if (textures_vs[load_id_remapped] != load_surf)
				{
					textures_vs[load_id_remapped] = load_surf;
					if (load_surf)
					{
						load_surf->bind(load_id);
					}
				}
			}
#ifdef USE_DX11
			else if (load_id < CTexture::rstHull)
			{
				//	Set up pixel shader resources
				//VERIFY(load_id < CTexture::rstGeometry + mtMaxGeometryShaderTextures);

				// vertex only //d-map or vertex	
				u32		load_id_remapped = load_id - CTexture::rstGeometry;
				if ((int)load_id_remapped > _last_gs)	_last_gs = load_id_remapped;
				if (textures_gs[load_id_remapped] != load_surf)
				{
					textures_gs[load_id_remapped] = load_surf;
					if (load_surf)
					{
						load_surf->bind(load_id);
					}
				}
			}
			else if (load_id < CTexture::rstDomain)
			{
				//	Set up pixel shader resources
				//VERIFY(load_id < CTexture::rstHull + mtMaxHullShaderTextures);

				// vertex only //d-map or vertex	
				u32		load_id_remapped = load_id - CTexture::rstHull;
				if ((int)load_id_remapped > _last_hs)	_last_hs = load_id_remapped;
				if (textures_hs[load_id_remapped] != load_surf)
				{
					textures_hs[load_id_remapped] = load_surf;

					if (load_surf)
					{
						load_surf->bind(load_id);
					}
				}
			}
			else if (load_id < CTexture::rstCompute)
			{
				//	Set up pixel shader resources
				//VERIFY(load_id < CTexture::rstDomain + mtMaxDomainShaderTextures);

				// vertex only //d-map or vertex	
				u32		load_id_remapped = load_id - CTexture::rstDomain;
				if ((int)load_id_remapped > _last_ds)	_last_ds = load_id_remapped;
				if (textures_ds[load_id_remapped] != load_surf)
				{
					textures_ds[load_id_remapped] = load_surf;
					if (load_surf)
					{
						load_surf->bind(load_id);
					}
				}
			}
			else if (load_id < CTexture::rstInvalid)
			{
				//	Set up pixel shader resources
				//VERIFY(load_id < CTexture::rstCompute + mtMaxComputeShaderTextures);

				// vertex only //d-map or vertex	
				u32		load_id_remapped = load_id - CTexture::rstCompute;
				if ((int)load_id_remapped > _last_cs)	_last_cs = load_id_remapped;
				if (textures_cs[load_id_remapped] != load_surf)
				{
					textures_cs[load_id_remapped] = load_surf;
					if (load_surf)
					{
						load_surf->bind(load_id);
					}
				}
			}
			else VERIFY("Invalid enum");
#endif
	}

	// Slots above the previous list's high-water marks are already clear.
#if defined(USE_DX11) && RENDER == R_R4
	const auto PreviousEnds = std::exchange(TextureEnds, xr_array<int, 6>{
		_last_ps + 1, _last_vs + 1, _last_gs + 1, _last_hs + 1, _last_ds + 1, _last_cs + 1});
#else
	constexpr int PreviousEnds[] = {mtMaxPixelShaderTextures, mtMaxVertexShaderTextures
#ifdef USE_DX11
		, mtMaxGeometryShaderTextures, mtMaxHullShaderTextures, mtMaxDomainShaderTextures, mtMaxComputeShaderTextures
#endif
	};
#endif
	// clear remaining stages (PS)
	for (++_last_ps; _last_ps < PreviousEnds[0]; _last_ps++)
	{
		if (!textures_ps[_last_ps])
			continue;

		textures_ps[_last_ps] = nullptr;
		GRHI->ShaderResourceCache->SetPSResource(_last_ps, nullptr);
	}
	// clear remaining stages (VS)
	for (++_last_vs; _last_vs < PreviousEnds[1]; _last_vs++)
	{
		if (!textures_vs[_last_vs])
			continue;

		textures_vs[_last_vs] = nullptr;
		GRHI->ShaderResourceCache->SetVSResource(_last_vs, nullptr);
	}

#ifdef USE_DX11
	// clear remaining stages (VS)
	for (++_last_gs; _last_gs < PreviousEnds[2]; _last_gs++)
	{
		if (!textures_gs[_last_gs])
			continue;

		textures_gs[_last_gs] = 0;
		GRHI->ShaderResourceCache->SetGSResource(_last_gs, nullptr);
	}

	for (++_last_hs; _last_hs < PreviousEnds[3]; _last_hs++)
	{
		if (!textures_hs[_last_hs])
			continue;

		textures_hs[_last_hs] = 0;
		GRHI->ShaderResourceCache->SetHSResource(_last_hs, nullptr);
	}
	for (++_last_ds; _last_ds < PreviousEnds[4]; _last_ds++)
	{
		if (!textures_ds[_last_ds])
			continue;

		textures_ds[_last_ds] = 0;
		GRHI->ShaderResourceCache->SetDSResource(_last_ds, nullptr);
	}
	for (++_last_cs; _last_cs < PreviousEnds[5]; _last_cs++)
	{
		if (!textures_cs[_last_cs])
			continue;

		textures_cs[_last_cs] = 0;
		GRHI->ShaderResourceCache->SetCSResource(_last_cs, nullptr);
	}

#endif //USE_DX11
}
