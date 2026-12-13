#pragma once

class CWeapon;
class IKinematics;

XREFLECT(Component)
struct TLiteAmmoBones final
{
private:
	struct
	{
		xr_hash_map<u32, shared_str> bullet_bones{};
		u32 bullet_cnt = 0;

	} m_ammo_bones_lite;

public:
	void BeginComponent(IComponentOwner* O);
	void UpdateLiteAmmoBones(CWeapon* pWeapon, u32 idx);

private:
#ifdef DEBUG_DRAW
	void DebugDraw() const
	{
		ImGui::Text("Bullet Count: %u", m_ammo_bones_lite.bullet_cnt);
	}
#endif
	XCOMPONENT_BODY(TLiteAmmoBones)
};

XREFLECT(Component)
struct TMagAmmoBones final
{
private:
	xr_hash_map<u8, RStringVec> m_mag_bone_type{};

public:
	void BeginComponent(IComponentOwner* O);
	void UpdateMagAmmoBones(CWeapon* pWeapon, u8 type);

private:
	XCOMPONENT_BODY(TMagAmmoBones)
};

XREFLECT(Component)
struct TGrenadeLauncherAmmoBones final
{
private:
	xr_hash_map<u8, RStringVec> m_grenade_launcher_bone_type{};

public:
	void BeginComponent(IComponentOwner* O);
	void UpdateGLAmmoBones(CWeapon* pWeapon, u8 type);

private:
	XCOMPONENT_BODY(TGrenadeLauncherAmmoBones)
};

XREFLECT(Component)
struct TShellBones final
{
private:
	xr_hash_map<u8, RStringVec> m_shell_bone_type{};

public:
	void BeginComponent(IComponentOwner* O);
	void UpdateShellBones(CWeapon* pWeapon, u8 type);

private:
	XCOMPONENT_BODY(TShellBones)
};

XREFLECT(Component)
struct TAmmoBones final
{
public:
	struct SAmmoBonesParams
	{
		u8 AmmoType = u8(-1);
		xr_hash_map<u32, std::pair<shared_str, RStringVec>> ConfigurationMap{};
		RStringVec AllBones{};

		SAmmoBonesParams() = default;
		SAmmoBonesParams(u32 type) : AmmoType(type) {}
		void Load(const shared_str& section, s32 base_node_count);
	};
private:
	xr_vector<SAmmoBonesParams> m_ammo_params{};
	XPROPERTY(Debug, Name="Current Section")
	shared_str m_current_section;
	XPROPERTY(Debug, Name="Params Count")
	u8 m_params_max_count = u8(-1);

public:
	void UpdateAmmoBones(CWeapon* pWeapon, u32 idx, u8 type);
	void Load(CWeapon* pWeapon, const shared_str& section);
	static void ApplyToModel(IKinematics* Model, xr_span<const SAmmoBonesParams> Parameters, u32 Count, u8 Type);
	static void ApplyDefaultIconBones(IKinematics& Model, LPCSTR SectionName, xr_span<const shared_str> InstalledSections);

private:
	XCOMPONENT_BODY(TAmmoBones)
};