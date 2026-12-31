#include "stdafx.h"
#include "GrassTerrainTintMap.h"
#include "GrassTerrainTintMath.h"
#include "FBasicVisual.h"
#include "blenders/Blender.h"
#include "../../xrRHI/RHITextureInterfaces.h"

GrassTerrainTintSettings g_GrassTint;

namespace GrassTerrainTint
{
	class DebugBlender final : public IBlender
	{
	public:
		const char* getComment() override { return "Terrain color map preview"; }
		bool canBeLMAPped() override { return false; }
		void Compile(CBlender_Compile& C) override
		{
			IBlender::Compile(C);
			if (C.iElement != 0)
			{
				return;
			}
			C.r_Pass("stub_fullscreen_triangle", "grass_terrain_tint_debug", false, false, false);
			C.r_CullMode(D3DCULL_NONE);
			C.r_dx10Texture("s_grass_tint_color", "$user$grass_terrain_tint_color");
			C.r_dx10Sampler("smp_rtlinear");
			C.r_End();
		}
	};

	ShaderElement* CaptureElement(dxRender_Visual* Visual)
	{
		if (!Visual || (Visual->Type != MT_NORMAL && Visual->Type != MT_PROGRESSIVE) || !Visual->shader)
		{
			return nullptr;
		}
		const auto& Element = Visual->shader->E[SE_R2_TERRAIN_TINT];
		return Element && Element->flags.bLandscape && !Element->passes.empty() ? &*Element : nullptr;
	}

	u32 TextureResolution(CTexture& Texture)
	{
		// Use the original dimensions, independent of the current texture quality.
		for (const char* Alias : {"$level$", _game_textures_})
		{
			string_path Path;
			RHITextureMetadata Metadata{};
			if (FS.exist(Path, Alias, Texture.cName.c_str(), ".dds") && RImplementation.get_texture_metadata(Path, &Metadata))
			{
				return std::max(Metadata.width, Metadata.height);
			}
		}
		return std::max(Texture.get_Width(), Texture.get_Height());
	}

	u32 PrepareMaterial(ShaderElement& Element, xr_hash_map<CTexture*, u32>& Sizes)
	{
		const auto& Pass = Element.passes.front();
		if (!Pass->constants || !Pass->T)
		{
			return 0;
		}
		// A temporary streaming placeholder would be baked into the map until the next rebuild.
		for (const auto& Binding : *Pass->T)
		{
			if (Binding.second)
			{
				Binding.second->WaitForLoad();
			}
		}

		u32 Result = 0;
		// Only the two global textures define the map resolution. Detail layers repeat.
		for (const char* Name : {"s_base", "s_mask"})
		{
			const auto Constant = Pass->constants->get(Name);
			if (!Constant)
			{
				continue;
			}
			for (const auto& [Stage, Texture] : *Pass->T)
			{
				if (Stage == Constant->samp.index && Texture)
				{
					auto [It, Inserted] = Sizes.try_emplace(&*Texture, 0);
					if (Inserted)
					{
						It->second = TextureResolution(*Texture);
					}
					Result = std::max(Result, It->second);
					break;
				}
			}
		}
		return Result;
	}
} // namespace GrassTerrainTint

void GrassTerrainTintMap::Destroy()
{
	Ready = false;
	DebugShader.destroy();
	Color.destroy();
	Height.destroy();
	Bounds.set(0.0f, 0.0f, 0.0f, 0.0f);
	HeightRange.set(0.0f, 0.0f, 0.0f, 0.0f);
	Resolution = 0;
	SourceResolution = 0;
	RequestedResolution = -1;
	RequestedScale = 0.0f;
	RebuildPending.store(true);
}

void GrassTerrainTintMap::RequestRebuild()
{
	RebuildPending.store(true);
}

Fvector4 GrassTerrainTintMap::GetParameters() const
{
	const float Width = Bounds.z > 0.0f ? 1.0f / Bounds.z : 0.0f;
	const float Depth = Bounds.w > 0.0f ? 1.0f / Bounds.w : 0.0f;
	Fvector4 Result;
	Result.set(Ready && g_GrassTint.Enabled ? g_GrassTint.Strength : 0.0f, GrassTerrainTint::SmoothingMip(Width, Depth, Resolution, g_GrassTint.Radius), g_GrassTint.HeightLimit, float(g_GrassTint.Debug));
	return Result;
}

Fvector4 GrassTerrainTintMap::GetOptions() const
{
	Fvector4 Result;
	Result.set(g_GrassTint.GreenOnly ? 1.0f : 0.0f, Ready && g_GrassTint.Enabled ? 1.0f : 0.0f, g_GrassTint.Tips, float(g_GrassTint.Mode));
	return Result;
}

Fvector4 GrassTerrainTintMap::GetAdjustment() const
{
	Fvector4 Result;
	Result.set(g_GrassTint.Brightness, g_GrassTint.Saturation, g_GrassTint.Contrast, 0.0f);
	return Result;
}

void GrassTerrainTintMap::PrintInfo() const
{
	Msg("* Grass terrain tint: %s, mode=%d, strength=%.2f, brightness=%.2f, saturation=%.2f, contrast=%.2f, tips=%.2f, green_only=%d",
		!g_GrassTint.Enabled ? "off" : (Ready ? "ready" : "map not ready"), g_GrassTint.Mode, g_GrassTint.Strength, g_GrassTint.Brightness,
		g_GrassTint.Saturation, g_GrassTint.Contrast, g_GrassTint.Tips, int(g_GrassTint.GreenOnly));
	if (Resolution)
	{
		const float Width = Bounds.z > 0.0f ? 1.0f / Bounds.z : 0.0f;
		const float Depth = Bounds.w > 0.0f ? 1.0f / Bounds.w : 0.0f;
		Msg("* Grass terrain tint: map=%ux%u, original terrain texture/mask=%u, %s x%.2f, texel=%.3fx%.3f m, smoothing=%.2f m, persistent=%.1f MiB",
			Resolution, Resolution, SourceResolution, g_GrassTint.Resolution == 0 ? "auto" : "manual", g_GrassTint.ResolutionScale,
			Width / Resolution, Depth / Resolution, g_GrassTint.Radius, double(Resolution) * Resolution * (4.0 * 4.0 / 3.0 + 4.0) / (1024.0 * 1024.0));
	}
}

void GrassTerrainTintMap::Update(CRender& Renderer)
{
	if (!g_GrassTint.Enabled || !Renderer.HasLevelScene() || !Renderer.Details || Renderer.Details->objects.empty())
	{
		if (RequestedResolution >= 0)
		{
			RCache.set_Textures(nullptr);
			GRHI->ShaderResourceCache->Apply();
			Destroy();
		}
		return;
	}
	if (!RebuildPending.exchange(false) && RequestedResolution == g_GrassTint.Resolution && RequestedScale == g_GrassTint.ResolutionScale)
	{
		return;
	}
	CTimer Timer;
	Timer.Start();
	Ready = false;
	// Unbind shader views before releasing or replacing the named render targets.
	RCache.set_Textures(nullptr);
	GRHI->ShaderResourceCache->Apply();
	Color.destroy();
	Height.destroy();
	Resolution = 0;
	RequestedResolution = g_GrassTint.Resolution;
	RequestedScale = g_GrassTint.ResolutionScale;
	SourceResolution = 0;

	Fbox Box;
	Box.invalidate();
	xr_vector<dxRender_Visual*> Terrain;
	xr_hash_map<CTexture*, u32> TextureSizes;
	xr_hash_set<ShaderElement*> Materials;
	for (dxRender_Visual* Visual : Renderer.Visuals)
	{
		if (auto* Element = GrassTerrainTint::CaptureElement(Visual))
		{
			Terrain.push_back(Visual);
			Box.merge(Visual->vis.box);
			if (Materials.insert(Element).second)
			{
				SourceResolution = std::max(SourceResolution, GrassTerrainTint::PrepareMaterial(*Element, TextureSizes));
			}
		}
	}
	if (Terrain.empty())
	{
		Msg("! Grass terrain tint: no supported terrain surfaces; keeping original vegetation colors");
		return;
	}
	const float Width = Box.max.x - Box.min.x;
	const float Depth = Box.max.z - Box.min.z;
	const float Range = Box.max.y - Box.min.y + 2.0f;
	if (!std::isfinite(Width) || !std::isfinite(Depth) || !std::isfinite(Range) || Width <= EPS_L || Depth <= EPS_L || Range <= EPS_L)
	{
		Msg("! Grass terrain tint: invalid terrain bounds; keeping original vegetation colors");
		return;
	}
	Bounds.set(Box.min.x, Box.min.z, 1.0f / Width, 1.0f / Depth);
	HeightRange.set(Box.min.y - 1.0f, Range, Box.max.y + 1.0f, 1.0f / Range);
	Resolution = GrassTerrainTint::MapResolution(RequestedResolution, SourceResolution, RequestedScale);

	// Use four bytes per texel and keep more precision in dark colors.
	Color.create("$user$grass_terrain_tint_color", Resolution, Resolution, ERHI_FORMAT::R8G8B8A8_UNORM_SRGB, 1, CRT::AUTOGEN_MIP_MAPS);
	Height.create("$user$grass_terrain_tint_height", Resolution, Resolution, ERHI_FORMAT::R32_FLOAT);
	ref_rt DepthTarget;
	DepthTarget.create("$user$grass_terrain_tint_depth", Resolution, Resolution, ERHI_FORMAT::D32_FLOAT);
	if (!Color || !Height || !DepthTarget || !Color->valid() || !Height->valid() || !DepthTarget->valid() ||
		!Color->pRT || !Height->pRT || !DepthTarget->pZRT || !Color->pTexture || !Height->pTexture ||
		!Color->pTexture->get_SRView() || !Height->pTexture->get_SRView())
	{
		Color.destroy();
		Height.destroy();
		Resolution = 0;
		Msg("! Grass terrain tint: could not allocate capture targets; keeping original vegetation colors");
		return;
	}

	{
		auto* Previous0 = RCache.get_RT(0);
		auto* Previous1 = RCache.get_RT(1);
		auto* Previous2 = RCache.get_RT(2);
		auto* Previous3 = RCache.get_RT(3);
		auto* PreviousDepth = GRHI->GetDepthStencilView();
		const u32 PreviousWidth = Renderer.Target->get_width();
		const u32 PreviousHeight = Renderer.Target->get_height();
		const auto PreviousPhase = Renderer.phase;
		auto RestoreTargets = [&]
		{
			Renderer.Target->u_setrt(PreviousWidth, PreviousHeight, Previous0, Previous1, Previous2, Previous3, PreviousDepth);
			Renderer.rmNormal();
			Renderer.phase = PreviousPhase;
			RCache.set_Scissor(nullptr);
		};
		xr_scope_exit Restore(std::move(RestoreTargets));
		Renderer.phase = CRender::PHASE_NORMAL;
		Renderer.Target->u_setrt(Color, Height, DepthTarget->pZRT);
		// Binding render targets does not resize the viewport in this renderer.
		Renderer.rmNormal();
		GRHI->ClearTarget(Color->pRT, ERTColor::Transparent);
		GRHI->ClearTarget(Height->pRT, ERTColor::Transparent);
		GRHI->ClearDepthStencil(DepthTarget->pZRT, ERHI_CLEAR_TARGET::DEPTH, 1.0f, 0);
		RCache.set_Scissor(nullptr);

		// Every static terrain leaf is drawn directly, without the player's portal/HOM/LOD visibility.
		for (dxRender_Visual* Visual : Terrain)
		{
			RCache.set_Element(Visual->shader->E[SE_R2_TERRAIN_TINT]);
			Visual->Render(1.0f);
		}
	}
	// Commit the deferred RTV unbind before the color texture becomes a mip source.
	GRHI->ApplyRenderTargetChange();
	GRHI->GenerateMips(Color->pTexture->get_SRView());
	Ready = true;
	Msg("* Grass terrain tint: %ux%u, %zu terrain surfaces, XZ=(%.1f,%.1f)..(%.1f,%.1f), %.2f ms",
		Resolution,
		Resolution,
		Terrain.size(),
		Box.min.x,
		Box.min.z,
		Box.max.x,
		Box.max.z,
		Timer.GetElapsed_ms_f());
	PrintInfo();
}

void GrassTerrainTintMap::DrawDebug(CRender& Renderer)
{
	if (!Ready)
	{
		return;
	}
	if (!DebugShader)
	{
		GrassTerrainTint::DebugBlender Blender;
		DebugShader.create(&Blender, "grass_terrain_tint_debug");
	}
	Renderer.Target->u_setrt(Renderer.Target->rt_BackbufferLUT->dwWidth, Renderer.Target->rt_BackbufferLUT->dwHeight, Renderer.Target->rt_BackbufferLUT->pRT, nullptr, nullptr, nullptr, nullptr);
	Renderer.rmNormal();
	Renderer.Target->DrawPassSQ(DebugShader, 0);
}
