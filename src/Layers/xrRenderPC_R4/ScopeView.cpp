#include "stdafx.h"
#include "ScopeView.h"

float CScopeResolution::Update(float TargetMs, float FrameMs)
{
	if (Target != TargetMs)
	{
		*this = {};
		Target = TargetMs;
	}
	if (Target <= 0.0f || !(FrameMs > 0.0f && FrameMs < 100.0f))
	{
		return Scale;
	}

	constexpr u32 Window = 24;
	Total += std::min(FrameMs, 2.0f * Target);
	if (++Samples == Window)
	{
		const float Average = Total / Window;
		if (Average > Target * 1.08f)
		{
			Scale = std::max(0.75f, Scale - 0.125f);
		}
		else if (Average < Target * 0.85f)
		{
			Scale = std::min(1.0f, Scale + 0.125f);
		}
		Total = 0.0f;
		Samples = 0;
	}
	return Scale;
}

bool CScopeView::Prepare()
{
	if (!Device.ScopeView.IsViewRequested(Device.dwFrame) || !psDeviceFlags.test(rsDrawDynamic))
	{
		return false;
	}

	const std::optional<SScopeLensRect> LensRect = Lens.Project();
	if (LensRect.has_value() && LensRect->IsEmpty())
	{
		return false;
	}

	const bool Continuous = HistoryValid && LastFrame + 1 == Device.dwFrame && !Device.IsCameraCut();
	const bool CanScale = LensRect && ps_r2_ls_flags_ext.test(R4FLAG_SCOPE_SCISSOR);
	const float Scale = Resolution.Update(Continuous && CanScale ? ps_r4_scope_target_ms : 0.0f, Device.fTimeDeltaContinual * 1000.0f);
	HistoryValid = Continuous && Scale == Camera.GetScale();
	Camera.Build(Device.ScopeView.GetFOV(), LensRect, Scale);
	Device.ScopeView.PublishViewProjection(Camera.GetViewProjection(), Device.dwFrame);
	return true;
}

void CScopeView::SetupHistoryRect(bool HasHistory)
{
	if (HasHistory)
	{
		HistoryRect = PreviousRect;
	}
	else
	{
		HistoryRect.set(2.0f, 2.0f, 3.0f, 3.0f);
	}

	if (const Irect* Scissor = Camera.GetScissor())
	{
		const float Width = RCache.get_width();
		const float Height = RCache.get_height();
		PreviousRect.set((Scissor->x1 + 0.5f) / Width, (Scissor->y1 + 0.5f) / Height,
			(Scissor->x2 - 0.5f) / Width, (Scissor->y2 - 0.5f) / Height);
	}
	else
	{
		PreviousRect.set(0.0f, 0.0f, 1.0f, 1.0f);
	}
}

void CScopeView::Render(CRender& Renderer)
{
	CScopePasses& Passes = Renderer.Target->ScopePasses;

	{
		const CScopeCameraOverride CameraOverride(Camera, HistoryValid ? ProjectOld : Camera.GetProject());
		SetupHistoryRect(HistoryValid);

		Rendering = true;
		Passes.SetScissor(Camera.GetScissor());
		Renderer.RenderScene(true);
		Passes.SetScissor(nullptr);
		Rendering = false;

		HistoryRect.set(0.0f, 0.0f, 0.0f, 0.0f);
		Passes.StoreView(Camera);
	}

	ProjectOld = Camera.GetProject();
	LastFrame = Device.dwFrame;
	HistoryValid = true;
}

void CScopeView::Reset()
{
	HistoryValid = false;
	Lens.Reset();
}
