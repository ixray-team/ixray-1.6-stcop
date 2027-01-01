#include "stdafx.h"
#include "ScopeCamera.h"

namespace ScopeCameraSettings
{
	constexpr float MinFOV = 0.5f;
	constexpr float MaxEyeShift = 0.045f;
	constexpr float CullMargin = 0.1f;
	constexpr float ScissorMargin = 0.06f;
	constexpr float ScissorPadding = 8.0f;
}

namespace ScopeCameraMath
{
	static Fmatrix ZoomProject(const Fmatrix& Source, float Zoom)
	{
		Fmatrix Result = Source;
		for (int Row = 0; Row < 4; ++Row)
		{
			Result.m[Row][0] *= Zoom;
			Result.m[Row][1] *= Zoom;
		}
		return Result;
	}
}

void CScopeCamera::Build(float RequestedFOV, const xr_optional<SScopeLensRect>& Lens, float RasterScale)
{
	const float MainFOV = Device.fFOV;
	FOV = std::clamp(RequestedFOV, ScopeCameraSettings::MinFOV, MainFOV);
	Scale = RasterScale;
	DetailFOV = std::min(FOV / (Scale * std::sqrt(ps_r4_scope_lod)), MainFOV);

	const float Zoom = std::tan(deg2rad(MainFOV) * 0.5f) / std::tan(deg2rad(FOV) * 0.5f);
	LensProject = ScopeCameraMath::ZoomProject(Device.mProject, Zoom);
	EyeShift.set(0.0f, 0.0f);
	if (Lens && ps_r4_scope_eye_box > 0.0f)
	{
		const float Width = std::max(Lens->Max.x - Lens->Min.x, EPS_L);
		const float Height = std::max(Lens->Max.y - Lens->Min.y, EPS_L);
		const float Offset = std::sqrt(_sqr(Lens->Center.x / Width) + _sqr(Lens->Center.y / Height));
		const float Weight = std::min(ps_r4_scope_eye_box, ScopeCameraSettings::MaxEyeShift / std::max(Offset, EPS_L));
		EyeShift.set(Lens->Center.x * Weight, Lens->Center.y * Weight);
	}

	if (Lens)
	{
		Fvector2 AimShift;
		AimShift.set(Lens->Center.x - Lens->Aim.x * Zoom, Lens->Center.y - Lens->Aim.y * Zoom);
		for (int Row = 0; Row < 4; ++Row)
		{
			LensProject.m[Row][0] += AimShift.x * LensProject.m[Row][3];
			LensProject.m[Row][1] += AimShift.y * LensProject.m[Row][3];
		}
	}

	Project = Scale == 1.0f ? LensProject : ScopeCameraMath::ZoomProject(LensProject, Scale);
	InverseProject.invert44(Project);
	ViewProjection.mul(LensProject, Device.mView);

	CullRemap.identity();
	UseScissor = Lens.has_value() && ps_r2_ls_flags_ext.test(R4FLAG_SCOPE_SCISSOR);
	if (Lens.has_value())
	{
		FitToLens(*Lens);
	}

	CullTransform.mul(CullRemap, ViewProjection);
}

void CScopeCamera::FitToLens(const SScopeLensRect& Lens)
{
	using namespace ScopeCameraSettings;

	const float HalfX = std::max((Lens.Max.x - Lens.Min.x) * 0.5f * (1.0f + CullMargin), EPS_L);
	const float HalfY = std::max((Lens.Max.y - Lens.Min.y) * 0.5f * (1.0f + CullMargin), EPS_L);
	CullRemap._11 = 1.0f / HalfX;
	CullRemap._22 = 1.0f / HalfY;
	CullRemap._41 = -(Lens.Max.x + Lens.Min.x) * 0.5f / HalfX;
	CullRemap._42 = -(Lens.Max.y + Lens.Min.y) * 0.5f / HalfY;

	const float Width = RCache.get_width();
	const float Height = RCache.get_height();
	const float Padding = ScissorPadding + ScissorMargin * std::max((Lens.Max.x - Lens.Min.x) * Width, (Lens.Max.y - Lens.Min.y) * Height) * 0.5f;

	Scissor.x1 = iFloor(std::max((Lens.Min.x * 0.5f + 0.5f) * Width - Padding, 0.0f));
	Scissor.x2 = iCeil(std::min((Lens.Max.x * 0.5f + 0.5f) * Width + Padding, Width));
	Scissor.y1 = iFloor(std::max((0.5f - Lens.Max.y * 0.5f) * Height - Padding, 0.0f));
	Scissor.y2 = iCeil(std::min((0.5f - Lens.Min.y * 0.5f) * Height + Padding, Height));
	LensRect = Scissor;
	if (Scale < 1.0f)
	{
		const float OffsetX = Width * 0.5f * (1.0f - Scale);
		const float OffsetY = Height * 0.5f * (1.0f - Scale);
		Scissor.x1 = iFloor(LensRect.x1 * Scale + OffsetX);
		Scissor.x2 = iCeil(LensRect.x2 * Scale + OffsetX);
		Scissor.y1 = iFloor(LensRect.y1 * Scale + OffsetY);
		Scissor.y2 = iCeil(LensRect.y2 * Scale + OffsetY);
	}
}

void CScopeCamera::NarrowZFillProject(Fmatrix& ZFillProject) const
{
	Fmatrix Narrowed = LensProject;
	Narrowed._33 = ZFillProject._33;
	Narrowed._43 = ZFillProject._43;
	ZFillProject.mul(CullRemap, Narrowed);
}

CScopeCameraOverride::CScopeCameraOverride(const CScopeCamera& Camera, const Fmatrix& ProjectOld)
{
	Jitter = ps_r_taa_jitter;
	ps_r_taa_jitter.x *= Camera.GetScale();
	ps_r_taa_jitter.y *= Camera.GetScale();

	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(Camera.GetProject());
	RCache.set_xform_view_old(Device.mView_old);
	RCache.set_xform_project_old(ProjectOld);
	CRender::UpdateSsaThresholds(Camera.GetDetailFOV());
}

CScopeCameraOverride::~CScopeCameraOverride()
{
	ps_r_taa_jitter = Jitter;
	RCache.set_xform_view(Device.mView);
	RCache.set_xform_project(Device.mProject);
	RCache.set_xform_view_old(Device.mView_old);
	RCache.set_xform_project_old(Device.mProject_old);
	CRender::UpdateSsaThresholds(Device.fFOV);
}
