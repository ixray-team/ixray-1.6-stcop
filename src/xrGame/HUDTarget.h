#pragma once

#include "HUDCrosshair.h"
#include "WeaponAim.h"


class CHUDManager;
class CLAItem;

struct SPickParam
{
	collide::rq_result RQ;
	float				power;
	u32					pass;
};

class CHUDTarget 
{
	ui_shader				hShader;
	float					accumulatedTime;
	SPickParam				PP;

	Flags8					crosshair_params;
	bool					is_extended_inertia;
	Fvector					extended_inertia_target;

	bool					m_bShowCrosshair;
	CHUDCrosshair			HUDCrosshair;

	u32						colorEnemy;
	u32						colorFriend;
	u32						colorNeutral;
	u32						colorDefault;
	CGameFont*				targetFont;
	bool					bInitialized;

	CWeaponAimQuery AimQuery;
	float AimRange = 0.f;

public:
	static constexpr float NEAR_LIM = .5f;
	static constexpr float C_SIZE = .025f;
	static constexpr float PICKUP_DISTANCE = 2.5f;
	static constexpr float SHOW_INFO_SPEED = 1.5f;
	static constexpr float HIDE_INFO_SPEED = 10.f;

							CHUDTarget	();
							~CHUDTarget	();
	void					CursorOnFrame ();
	void					Render		();
	void					Load		();
	collide::rq_result&		GetRQ		() {return PP.RQ;};
	float GetWeaponAimRange() const { return AimRange; }
	float					GetRQVis	() {return PP.power;};
	CHUDCrosshair&			GetHUDCrosshair	() {return HUDCrosshair;}
	void					ShowCrosshair	(bool b);
	void					net_Relcase		(CObject* O);
#if defined(IXRAY_UNIT_TEST)
	u32 TestTextTarget = 0;
#endif
};
