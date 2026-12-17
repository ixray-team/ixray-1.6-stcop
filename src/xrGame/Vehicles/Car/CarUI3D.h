#pragma once

#include "Vehicles/Car/CarDashboard.h"

class CInifile;
class IKinematics;

enum class ECarUI3DTextType : u8
{
	None,
	Speed,
	Fuel,
	FuelLabel,
	Gear,
	Static,
};

struct SCarUI3DTextDef
{
	bool Enabled = false;
	u16 BoneId = BI_NONE;
	Fvector Pos = {};
	Fvector DirRad = {};
	Fvector2 Size = {1.f, 1.f};
	u32 Color = 0xffffffff;
	ECarUI3DTextType Type = ECarUI3DTextType::None;
	xr_string Text;
	xr_string Format;
	shared_str FontSection = "font_default";
	float ShowDistance = 30.f;
	u8 Priority = 0;
};

struct SCarUI3DVideoDef
{
	bool Enabled = false;
	u16 BoneId = BI_NONE;
	Fvector Pos = {};
	Fvector DirRad = {};
	Fvector2 HalfSize = {1.f, 1.f};
	u32 Color = 0xffffffff;
	shared_str Shader = "ui_3d_video";
	shared_str Texture;
	shared_str Sound;
	u32 TimeTotal = 0;
	float ShowDistance = 30.f;
	u8 Priority = 0;
};

struct SCarUI3DItem
{
	shared_str Section;
	SCarUI3DTextDef Text;
	SCarUI3DVideoDef Video;

	bool VideoTimerStarted = false;
	u32 VideoStartTime = 0;
	bool VideoExpired = false;
	ref_sound VideoSound;

	xr_string BuildText(const SCarTelemetry& Telemetry) const;
};

class CCarUI3D
{
public:
	CCarUI3D() = default;
	~CCarUI3D();
	CCarUI3D(const CCarUI3D&) = delete;
	CCarUI3D& operator=(const CCarUI3D&) = delete;

	void Load(CInifile* Ini, IKinematics* Kinematics, const char* CarSection);
	void Unload();

	bool Empty() const { return Items.empty(); }
	xr_vector<SCarUI3DItem>& GetItems() { return Items; }
	const xr_vector<SCarUI3DItem>& GetItems() const { return Items; }

private:
	xr_vector<SCarUI3DItem> Items;
};
