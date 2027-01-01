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

static void ClipProject(Fmatrix& Project, const Fplane& Plane)
{
	Fmatrix Inverse;
	Inverse.invert44(Project);

	const Fvector4 Clip{Plane.n.x, Plane.n.y, Plane.n.z, Plane.d};
	const float ClipX = Inverse._11 * Clip.x + Inverse._12 * Clip.y + Inverse._13 * Clip.z + Inverse._14 * Clip.w;
	const float ClipY = Inverse._21 * Clip.x + Inverse._22 * Clip.y + Inverse._23 * Clip.z + Inverse._24 * Clip.w;

	const Fvector4 FarCorner{ClipX < 0.0f ? -1.0f : 1.0f, ClipY < 0.0f ? -1.0f : 1.0f, 1.0f, 1.0f};
	Fvector4 Corner;
	Inverse.transform(Corner, FarCorner);

	const float Scale = 1.0f / (Clip.x * Corner.x + Clip.y * Corner.y + Clip.z * Corner.z + Clip.w * Corner.w);
	Project._13 = Clip.x * Scale;
	Project._23 = Clip.y * Scale;
	Project._33 = Clip.z * Scale;
	Project._43 = Clip.w * Scale;
}

bool CScopeView::Prepare()
{
	if (!Device.ScopeView.IsViewRequested(Device.dwFrame) || !psDeviceFlags.test(rsDrawDynamic))
	{
		return false;
	}

	const xr_optional<SScopeLensRect> LensRect = Lens.Project();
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

	const float HudClip = Device.ScopeView.GetHudClip();
	if (HudClip <= 0.0f)
	{
		HudNear = 0.0f;
	}
	else if (float Depth; Lens.Depth(Depth))
	{
		HudNear = Depth + HudClip;
	}
	if (HudNear > 0.0f)
	{
		Fmatrix Project = Camera.GetProject();
		const float Near = -Project._43 / Project._33;
		const float Far = Project._33 * Near / (Project._33 - 1.0f);
		Project._33 = Far / (Far - HudNear);
		Project._43 = -HudNear * Project._33;

		const float Ratio = Device.mProject_hud._11 / Device.mProject._11;
		Fmatrix Scale;
		Scale.scale(Ratio, Ratio, 1.0f);
		HudProject.mul(Project, Scale);
		if (Fplane Plane; Lens.ClipPlane(HudClip, Plane) && Plane.d < 0.0f)
		{
			ClipProject(HudProject, Plane);
		}
		HudSortedProject.mul(Camera.GetProject(), Scale);
		HudInverseProject.invert44(HudProject);
	}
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
		ProjectOldUsed = HistoryValid ? ProjectOld : Camera.GetProject();
		const CScopeCameraOverride CameraOverride(Camera, ProjectOldUsed);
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

void CScopeView::RenderHud(CRender& Renderer)
{
	Renderer.r_dsgraph_render_scope_hud(Device.mView_hud, HudProject);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(Camera.GetProject());
	RCache.set_xform_view_old(Device.mView_old);
	RCache.set_xform_project_old(ProjectOldUsed);
}

void CScopeView::RenderSortedHud(CRender& Renderer)
{
	Renderer.r_dsgraph_render_scope_hud_sorted(Device.mView_hud, HudSortedProject);
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(Camera.GetProject());
	RCache.set_xform_view_old(Device.mView_old);
	RCache.set_xform_project_old(ProjectOldUsed);
}

void CScopeView::Reset()
{
	HistoryValid = false;
	Lens.Reset();
}
