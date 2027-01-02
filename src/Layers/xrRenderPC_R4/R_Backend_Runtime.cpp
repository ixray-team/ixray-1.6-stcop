#include "stdafx.h"
#include <DirectXMath.h>
using namespace DirectX;

#include "../../xrCore/Collision/Frustum.h"
#include "dx10FixedConstants.h"

void CBackend::OnFrameEnd	()
{
	if (!g_dedicated_server)
	{
		Invalidate			();
	}
//#endif
}

void CBackend::OnFrameBegin	()
{
	if (!g_dedicated_server)
	{
		if (!EditorMode)
		{
			RImplementation.SyncMotionVectors();
		}
		Invalidate();
		RImplementation.rmNormal();
		if (!EditorMode)
		{
			set_RT(RImplementation.Target->rt_BackbufferLUT->pRT);
		}
		FixedConstants::UpdateFrame();
		FixedConstants::UpdateView();
		Memory.mem_fill(&stat,0,sizeof(stat));
		Vertex.Flush();
		Index.Flush();
		set_Stencil(false);
	}
}

void CBackend::Invalidate	()
{
	if (GRHI != nullptr)
	{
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
	vb_offset					= 0;
	ib_offset					= 0;

	state						= nullptr;
	ctable						= nullptr;

	T							= nullptr;
	PixelTexture2DSlots = 0;
	BoundPixelTexture2DSlots = 0;
	PlaceholderTextureSlots = 0;
	M							= nullptr;
	C							= nullptr;

	//	Since constant buffers are unmapped (for DirecX 10)
	//	transform setting handlers should be unmapped too.
	xforms.unmap	();
	hemi.unmap	();

	constants.clear_dirty();

	m_pInputLayout				= nullptr;
	m_PrimitiveTopology			= D3D_PRIMITIVE_TOPOLOGY_UNDEFINED;
	m_bChangedRTorZB			= false;
	m_pInputSignature			= nullptr;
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

	for (u32 ps_it =0; ps_it < mtMaxPixelShaderTextures;)	textures_ps	[ps_it++]	= nullptr;
	for (u32 vs_it =0; vs_it < mtMaxVertexShaderTextures;)	textures_vs	[vs_it++]	= nullptr;
	for (u32 m_it =0; m_it< 8;)		matrices	[m_it++]	= nullptr;
}

void CBackend::set_Textures(STextureList* _T)
{
	PROF_EVENT("set_Textures");
	_T = RImplementation.resolve_scene_textures(_T);
	const u32 ChangedPixelTexture2DSlots = PixelTexture2DSlots ^ BoundPixelTexture2DSlots;
	if (T == _T && !PlaceholderTextureSlots && !ChangedPixelTexture2DSlots)
	{
		return;
	}
	T = _T;
	BoundPixelTexture2DSlots = PixelTexture2DSlots;
	//	If resources weren't set at all we should clear from resource #0.
	u32 UsedPixelTextures = 0;
	int _last_vs = -1;
	int _last_gs = -1;
	int _last_hs = -1;
	int _last_ds = -1;
	int _last_cs = -1;
	STextureList::iterator	_it = _T ? _T->begin() : STextureList::iterator();
	STextureList::iterator	_end = _T ? _T->end() : STextureList::iterator();

	for (; _it != _end; _it++)
	{
		std::pair<u32, ref_texture>& loader = *_it;
		u32			load_id = loader.first;
		CTexture* load_surf = loader.second ? &*loader.second : nullptr;
		//		if (load_id < 256)		{
		if (load_id < CTexture::rstVertex)
		{
			//	Set up pixel shader resources
			if (load_id >= mtMaxPixelShaderTextures)
			{
				VERIFY(!"Invalid pixel texture slot");
				continue;
			}
			const u32 Slot = 1u << load_id;
			UsedPixelTextures |= Slot;
			if (textures_ps[load_id] != load_surf || ((PlaceholderTextureSlots | ChangedPixelTexture2DSlots) & Slot))
			{
				textures_ps[load_id] = load_surf;
				PlaceholderTextureSlots &= ~Slot;
				if (!load_surf)
				{
					GRHI->ShaderResourceCache->SetPSResource(load_id, nullptr);
				}
				else if ((PixelTexture2DSlots & Slot) && load_surf->BindPlaceholder(load_id))
				{
					PlaceholderTextureSlots |= Slot;
				}
				else
				{
					load_surf->bind(load_id);
				}
			}
		}
		else
			if (load_id < CTexture::rstGeometry)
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
	}

	// Clear pixel slots omitted by the new list, including slots below its highest binding.
	PlaceholderTextureSlots &= UsedPixelTextures;
	for (u32 Slot = 0; Slot < mtMaxPixelShaderTextures; ++Slot)
	{
		if (!(UsedPixelTextures & (1u << Slot)) && textures_ps[Slot])
		{
			textures_ps[Slot] = nullptr;
			GRHI->ShaderResourceCache->SetPSResource(Slot, nullptr);
		}
	}
	// clear remaining stages (VS)
	for (++_last_vs; _last_vs < mtMaxVertexShaderTextures; _last_vs++)
	{
		if (!textures_vs[_last_vs])
			continue;

		textures_vs[_last_vs] = nullptr;
		GRHI->ShaderResourceCache->SetVSResource(_last_vs, nullptr);
	}

	// clear remaining stages (VS)
	for (++_last_gs; _last_gs < mtMaxGeometryShaderTextures; _last_gs++)
	{
		if (!textures_gs[_last_gs])
			continue;

		textures_gs[_last_gs] = 0;
		GRHI->ShaderResourceCache->SetGSResource(_last_gs, nullptr);
	}

	for (++_last_hs; _last_hs < mtMaxHullShaderTextures; _last_hs++)
	{
		if (!textures_hs[_last_hs])
			continue;

		textures_hs[_last_hs] = 0;
		GRHI->ShaderResourceCache->SetHSResource(_last_hs, nullptr);
	}
	for (++_last_ds; _last_ds < mtMaxDomainShaderTextures; _last_ds++)
	{
		if (!textures_ds[_last_ds])
			continue;

		textures_ds[_last_ds] = 0;
		GRHI->ShaderResourceCache->SetDSResource(_last_ds, nullptr);
	}
	for (++_last_cs; _last_cs < mtMaxComputeShaderTextures; _last_cs++)
	{
		if (!textures_cs[_last_cs])
			continue;

		textures_cs[_last_cs] = 0;
		GRHI->ShaderResourceCache->SetCSResource(_last_cs, nullptr);
	}

}