#include "stdafx.h"
#include "ScopePasses.h"
#include "ScopeCamera.h"
#include "r4_fullscreen_pass.h"
#include "blender_scope_ui.h"
#include "blender_scope_blur.h"

namespace ScopeBlurSettings
{
	constexpr float MinAmount = 0.01f;
	constexpr float TexelSpacing = 1.5f;
	constexpr int Iterations = 2;
}

void CScopePasses::CreateShaders()
{
	CreateEffectSQ<CBlender_scope_ui>(UIShader);
	CreateEffectSQ<CBlender_scope_blur>(BlurShader);
}

void CScopePasses::BeginFrame()
{
	ViewWritten = false;
	LensMaskWritten = false;
}

namespace
{
	void CopyScopeSurface(IRHISurface* Destination, IRHISurface* Source, const Irect* Rect)
	{
		if (!Rect || (Rect->x1 == 0 && Rect->y1 == 0 && u32(Rect->x2) == Source->GetWidth() && u32(Rect->y2) == Source->GetHeight()))
		{
			GRHI->CopySurface(Destination, Source);
			return;
		}

		const D3D11_BOX Box{u32(Rect->x1), u32(Rect->y1), 0, u32(Rect->x2), u32(Rect->y2), 1};
		RContext->CopySubresourceRegion(static_cast<ID3D11Resource*>(Destination->GetRawTexture()), 0, Box.left, Box.top, 0,
			static_cast<ID3D11Resource*>(Source->GetRawTexture()), 0, &Box);
	}
}

void CScopePasses::CopySceneColor(IRHISurface* Destination, IRHISurface* Source) const
{
	CopyScopeSurface(Destination, Source, ScissorActive ? &Scissor : nullptr);
}

void CScopePasses::StoreView(const CScopeCamera& Camera)
{
	CopyView(true, true, Camera.GetScissor());
	ViewWritten = true;
}

void CScopePasses::StoreMainViewIfMissing(bool Color, bool Velocity)
{
	if (!ViewWritten)
	{
		CopyView(Color, Velocity);
	}
}

void CScopePasses::PrepareLensColor(bool HasLens, bool LensOnly)
{
	if (!Device.ScopeView.IsSupported() && Device.ScopePostprocessActive)
	{
		Owner.phase_pp(&Device.ScopePostprocess);
		if (RImplementation.o.dx11_disable_motion_vectors)
		{
			Owner.u_setrt(Owner.rt_Generic_0, nullptr, RDepth);
		}
		else
		{
			Owner.u_setrt(Owner.rt_Generic_0, Owner.rt_Velocity, RDepth);
		}
		return;
	}

	const CScopeCamera& Camera = RImplementation.GetScopeView().GetCamera();
	if (!LensOnly && HasLens && ViewWritten && Camera.GetScissor())
	{
		GRHI->CopySurface(Owner.rt_Accumulator->pSurface, Owner.rt_Generic_0->pSurface);
	}
	if (HasLens && Device.ScopePostprocessActive)
	{
		StoreMainViewIfMissing(true, false);
		SetScissor(ViewWritten ? Camera.GetLensRect() : nullptr);
		Owner.phase_pp(&Device.ScopePostprocess);
		SetScissor(nullptr);
		return;
	}

	if (!HasLens || !ViewWritten)
	{
		GRHI->CopySurface(Owner.rt_Accumulator->pSurface, Owner.rt_Generic_0->pSurface);
	}
	else
	{
		CopyScopeSurface(Owner.rt_Accumulator->pSurface, View->pSurface, Camera.GetScissor());
	}
}

void CScopePasses::CopyView(bool Color, bool Velocity, const Irect* Rect)
{
	const ref_rt& Source = Owner.rt_Generic_0;
	if (Color)
	{
		if (!View)
		{
			View.create(r2_RT_scope_view, Source->dwWidth, Source->dwHeight, Source->fmt);
		}
		CopyScopeSurface(View->pSurface, Source->pSurface, Rect);
	}
	if (Velocity && !RImplementation.o.dx11_disable_motion_vectors)
	{
		if (!ViewVelocity)
		{
			ViewVelocity.create(r2_RT_scope_view_velocity, Source->dwWidth, Source->dwHeight, Owner.rt_Velocity->fmt);
		}
		CopyScopeSurface(ViewVelocity->pSurface, Owner.rt_Velocity->pSurface, Rect);
	}
}

void CScopePasses::SetFullscreenTarget(const ref_rt& Target)
{
	Owner.u_setrt(Target, nullptr, nullptr, nullptr);
	RImplementation.rmNormal();
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(FALSE);
}

void CScopePasses::BeginLensDraw()
{
	const ref_rt& Color = Owner.rt_Generic_0;
	if (!LensMask)
	{
		LensMask.create(r2_RT_scope_lens_mask, Color->dwWidth, Color->dwHeight, ERHI_FORMAT::R8G8B8A8_UNORM);
	}
	SetFullscreenTarget(LensMask);
	Owner.DrawPassSQ(UIShader, ScopeUIElement::ReactiveSeed);
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);

	IRHIRenderTargetView* Velocity = RImplementation.o.dx11_disable_motion_vectors ? nullptr : Owner.rt_Velocity->pRT;
	Owner.u_setrt(Color->dwWidth, Color->dwHeight, Color->pRT, Velocity, nullptr, LensMask->pRT, RDepth);

	LensMaskWritten = true;
}

const ref_rt& CScopePasses::GetReactiveMask() const
{
	return LensMaskWritten ? LensMask : Owner.ReactiveMask;
}

void CScopePasses::Composite()
{
	if (!LensMaskWritten)
	{
		return;
	}

	if (ViewWritten)
	{
		Blur();
	}
	DrawUI();
	LensMaskWritten = false;
}

void CScopePasses::Blur()
{
	const float Setting = ps_r4_scope_blur;
	const float Amount = std::clamp(Device.ScopeView.GetBlur(Device.dwFrame), 0.0f, 1.0f) * std::min(Setting, 1.0f);
	if (Amount < ScopeBlurSettings::MinAmount)
	{
		return;
	}

	if (!BlurHorizontal)
	{
		const u32 HalfWidth = std::max(Owner.get_target_width() / 2, 1u);
		const u32 HalfHeight = std::max(Owner.get_target_height() / 2, 1u);
		BlurHorizontal.create(r2_RT_scope_blur0, HalfWidth, HalfHeight, ERHI_FORMAT::R16G16B16A16_FLOAT);
		BlurVertical.create(r2_RT_scope_blur1, HalfWidth, HalfHeight, ERHI_FORMAT::R16G16B16A16_FLOAT);
	}

	const float Spacing = ScopeBlurSettings::TexelSpacing * std::max(Setting, 1.0f);
	const float StepX = Spacing / float(BlurHorizontal->dwWidth);
	const float StepY = Spacing / float(BlurHorizontal->dwHeight);

	SetFullscreenTarget(BlurHorizontal);
	Owner.DrawPassSQ(BlurShader, ScopeBlurElement::Downsample);

	for (int Iteration = 0; Iteration < ScopeBlurSettings::Iterations; ++Iteration)
	{
		SetFullscreenTarget(BlurVertical);
		Owner.DrawPassSQ(BlurShader, ScopeBlurElement::Horizontal, [StepX] { RCache.set_c("scope_blur_step", StepX, 0.0f, 0.0f, 0.0f); });

		SetFullscreenTarget(BlurHorizontal);
		Owner.DrawPassSQ(BlurShader, ScopeBlurElement::Vertical, [StepY] { RCache.set_c("scope_blur_step", 0.0f, StepY, 0.0f, 0.0f); });
	}

	SetFullscreenTarget(Owner.rt_Generic);
	Owner.DrawPassSQ(BlurShader, ScopeBlurElement::Composite, [Amount] { RCache.set_c("scope_blur_params", Amount, 0.0f, 0.0f, 0.0f); });
}

void CScopePasses::DrawUI()
{
	SetFullscreenTarget(Owner.rt_Generic);
	Owner.DrawPassSQ(UIShader, ScopeUIElement::Composite);
}

void CScopePasses::SetScissor(const Irect* Rect)
{
	ScissorActive = Rect != nullptr;
	if (ScissorActive)
	{
		Scissor = *Rect;
		ApplyScissor();
		return;
	}

	DisableScissor();
}

void CScopePasses::DisableScissor()
{
	GRHI->StateManager->OverrideScissoring(false);
	GRHI->SetScissorRect(nullptr);
}

void CScopePasses::ApplyScissor()
{
	if (!ScissorActive)
	{
		return;
	}

	const s64 RenderWidth = s64(RCache.get_width());
	const s64 RenderHeight = s64(RCache.get_height());
	const s64 TargetWidth = s64(Owner.dwWidth);
	const s64 TargetHeight = s64(Owner.dwHeight);
	const s64 AspectError = std::abs(TargetWidth * RenderHeight - TargetHeight * RenderWidth);

	if (TargetWidth == 0 || TargetHeight == 0 || AspectError > RenderWidth + RenderHeight)
	{
		DisableScissor();
		return;
	}

	Irect Rect;
	Rect.x1 = int((Scissor.x1 * TargetWidth) / RenderWidth);
	Rect.y1 = int((Scissor.y1 * TargetHeight) / RenderHeight);
	Rect.x2 = int((Scissor.x2 * TargetWidth + RenderWidth - 1) / RenderWidth);
	Rect.y2 = int((Scissor.y2 * TargetHeight + RenderHeight - 1) / RenderHeight);

	GRHI->SetScissorRect(&Rect);
	GRHI->StateManager->OverrideScissoring(true, true);
}
