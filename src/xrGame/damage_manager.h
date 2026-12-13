////////////////////////////////////////////////////////////////////////////
//	Module 		: damage_manager.h
//	Created 	: 02.10.2001
//  Modified 	: 19.11.2003
//	Author		: Dmitriy Iassenev
//	Description : Damage manager
////////////////////////////////////////////////////////////////////////////

#pragma once

XREFLECT(Component)
struct TDamageManager
{
	XPROPERTY(Debug, Name="Hit Factor")
	float m_default_hit_factor;
	XPROPERTY(Debug, Name="Wound Factor")
	float m_default_wound_factor;
	XPROPERTY(Debug, Name="Object")
	CObject* m_object;

	void reload(const char* section, CInifile const* ini);
	void reload(const char* section, const char* sub_section, CInifile const* ini);

	void HitScale(const int bone_num, float& hit_scale, float& wound_scale, bool aim_bullet = false);
	void SetupOwner(IComponentOwner* Owner);

private:
#ifdef DEBUG_DRAW
	void DebugDraw() const
	{
		ImGui::Text("Object Name: %s", m_object != nullptr ? m_object->cNameSect_str() : "(null)");
	}
#endif
	XCOMPONENT_BODY(TDamageManager)

	void load_section(const char* section, CInifile const* ini);
	void init_bones(const char* section, CInifile const* ini);
};