#pragma once

#include "inventory_space.h"
#include "FlashlightBeam.h"

XREFLECT(Component)
struct THudLightTorch
{
public:
	XPROPERTY(Debug, Name="Light Section")
	const char* Section = {};
	ref_light RenderLight = nullptr;
	ref_light OmniLight = nullptr;
	XPROPERTY(Debug, Name="Is Render Light")
	bool IsRenderLight = false;
	XPROPERTY(Debug, Name="Light Bone")
	const char* LightBone = {};
	XPROPERTY(Debug, Name="Light Dir Bone Name")
	const char* LightDirBoneName = {};
	XPROPERTY(Debug, Name="Is Light Dir By Bone")
	bool IsLightDirByBone = false;
	XPROPERTY(Debug, Name="Light Offset")
	Fvector LightOffset;
	XPROPERTY(Debug, Name="Aim Offset")
	Fvector AimOffset;
	XPROPERTY(Debug, Name="Light World Offset")
	Fvector LightWorldOffset;
	XPROPERTY(Debug, Name="Omni Offset")
	Fvector OmniOffset;
	XPROPERTY(Debug, Name="Omni World Offset")
	Fvector OmniWorldOffset;
	XPROPERTY(Debug, Name="Light Color")
	Fcolor LightColor;
	XPROPERTY(Debug, Name="Omni Color")
	Fcolor OmniColor;
	XPROPERTY(Debug, Name="Is Installed")
	bool IsTorchInstalled = false;
	RStringVec ConeBones{};
	PIItem Owner = nullptr;
	Fvector2 PrevHP = { 0.0f, 0.0f };
	FlashlightBeam Beam;
	bool IsRenderShadow = true;

	XREFLECT(Debug)
	struct breaking_params
	{
		XPROPERTY(Debug, Name="Start Condition")
		float start_condition = 0.0f;     // при каком состоянии начнутся проблемы
		XPROPERTY(Debug, Name="End Condition")
		float end_condition = 0.0f;       // при каком состоянии отрубится вообще
		XPROPERTY(Debug, Name="Start Probability")
		float start_probability = 0.0f;   // вероятность проблем в стартовом состоянии
		XPROPERTY(Debug, Name="Levels Problem")
		float levels_problem = 0.0f;
	};

	XPROPERTY(Debug, Name="Breaking Params")
	breaking_params BreakingParams;

	virtual ~THudLightTorch() = default;

	virtual void BeginComponent(IComponentOwner* O);
	void EndComponent();

	virtual void NewTorchlight(const char* section);
	virtual void UpdateTorchFromObject();
	bool GetOwnerTransform(IKinematics*& kin, Fmatrix& xform) const;

	void SwitchTorchlight(bool isActive);
	IC void SetInstalled(bool install) { IsTorchInstalled = install; }

	IC bool GetTorchActive() const { return IsRenderLight; }
	IC bool GetTorchInstalled() const { return IsTorchInstalled; }

	void UpdateTorch(PIItem item, bool& saved_status);
	void SwitchTorch(bool& saved_status, bool status, bool forced = false);

private:
	XCOMPONENT_BODY(THudLightTorch)
};

XREFLECT(Component)
struct THudLightLaser final : public THudLightTorch
{
	XPROPERTY(Debug, Name="Laser Light Distance")
	float LaserLightDist = 15.0f;
	XPROPERTY(Debug, Name="Laser Work Distance")
	float LaserWorkDist = 7.5f;
	XPROPERTY(Debug, Name="Laser Max Distance")
	float LaserMaxDist = 15.0f;
	XPROPERTY(Debug, Name="Light Spot Angle")
	Fvector2 LightSpotAngle = { 2.0f, 5.0f };
public:
	virtual void BeginComponent(IComponentOwner* O) override;

	virtual void NewTorchlight(const char* section) override;
	virtual void UpdateTorchFromObject() override;

	void UpdateLaser(PIItem item, bool& saved_status);
	void SwitchLaser(bool& saved_status, bool status, bool forced = false);

private:
	XCOMPONENT_BODY(THudLightLaser)
};