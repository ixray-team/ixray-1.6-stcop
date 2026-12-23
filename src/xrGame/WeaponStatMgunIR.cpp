#include "StdAfx.h"
#include "WeaponStatMgun.h"
#include "Actor.h"
#include "../xrEngine/CameraBase.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/xr_input.h"

void CWeaponStatMgun::OnMouseMove(int dx, int dy)
{
	if (Remote())	
		return;

	float scale = psMouseSens * psMouseSensScale / 50.f;
	if (FreeLook())
	{
		auto* View = OwnerActor()->cam_Active();
		if (dx)
		{
			View->Move(dx < 0 ? kLEFT : kRIGHT, std::abs(dx) * scale);
		}
		if (dy)
		{
			const float Delta = (psMouseInvert ? -1.f : 1.f) * dy * scale * 0.75f;
			View->Move(Delta > 0.f ? kUP : kDOWN, std::abs(Delta));
		}
		return;
	}
	float h, p;
	m_destEnemyDir.getHP(h, p);

	if (dx) 
	{
		float d = float(dx) * scale;
		h -= d;
		SetDesiredDir(h, p);
	}

	if (dy) 
	{
		float d = (psMouseInvert ? -1 : 1) * float(dy) * scale * 3.f / 4.f;
		p -= d;
		SetDesiredDir(h, p);
	}
}

void CWeaponStatMgun::OnKeyboardPress(int dik)
{
	if (Remote())
		return;

	const auto Key = get_binded_action(dik);
	switch (Key)
	{
	case kCAM_1:
	case kCAM_2:
	case kCAM_3:
		if (Gunner.Model && OwnerActor())
		{
			if (Key == kCAM_3)
			{
				OwnerActor()->cam_Set(eacFreeLook);
			}
			else
			{
				OwnerActor()->cam_Set(Key == kCAM_2 && OwnerActor()->active_cam() != eacLookAt ? eacLookAt : eacFirstEye);
			}
		}
		break;
	case kWPN_FIRE:
		FireStart();
		break;
	};
}

void CWeaponStatMgun::OnKeyboardRelease(int dik)
{
	if (Remote())
		return;

	switch (get_binded_action(dik))
	{
	case kWPN_FIRE:
		FireEnd();
		break;
	};
}

void CWeaponStatMgun::OnKeyboardHold(int dik)
{
	if (Remote() || !Gunner.Model || !OwnerActor())
	{
		return;
	}
	const auto Key = get_binded_action(dik);
	if (Key == kCAM_ZOOM_IN || Key == kCAM_ZOOM_OUT)
	{
		OwnerActor()->cam_Active()->Move(Key);
		return;
	}
	if (Key != kLEFT && Key != kRIGHT && Key != kUP && Key != kDOWN)
	{
		return;
	}
	const float Step = Device.fTimeDelta;
	if (FreeLook())
	{
		OwnerActor()->cam_Active()->Move(Key, Step);
		return;
	}
	float Yaw, Pitch;
	m_destEnemyDir.getHP(Yaw, Pitch);
	Yaw += Key == kLEFT ? Step : Key == kRIGHT ? -Step : 0.f;
	Pitch += Key == kUP ? Step : Key == kDOWN ? -Step : 0.f;
	SetDesiredDir(Yaw, Pitch);
}

void CWeaponStatMgun::OnGamepadAxisMove(int id, Fvector2 value)
{
	if (Remote())
		return;

	// right stick
	if (id == 1)
	{
		float scale = psGamepadSens * Device.fTimeDelta * psMouseSensScale;
		if (FreeLook())
		{
			auto* View = OwnerActor()->cam_Active();
			if (value.x)
			{
				View->Move(value.x < 0.f ? kLEFT : kRIGHT, std::abs(value.x) * scale * 8.f);
			}
			if (value.y)
			{
				View->Move((psGamepadInvert ? -value.y : value.y) > 0.f ? kUP : kDOWN, std::abs(value.y) * scale * 6.f);
			}
			return;
		}
		float h, p;
		m_destEnemyDir.getHP(h, p);

		if (value.x)
		{
			float d = value.x * scale * 8;
			h -= d;
			SetDesiredDir(h, p);
		}

		if (value.y)
		{
			float d = (psGamepadInvert ? -1 : 1) * value.y * scale * 3.f / 4.f;
			d *= 8;
			p -= d;
			SetDesiredDir(h, p);
		}
	}
	// triggers
	else if (id == 2)
	{
		if (!fis_zero(value.y))
		{
			FireStart();
		}
		else if (pInput->GetControllerMode())
		{
			FireEnd();
		}
	}
}

void CWeaponStatMgun::OnGyroscopeMove(Fvector3 value)
{
	if (Remote())
		return;

	float scale = Device.fTimeDelta * psMouseSensScale;
	float h, p;
	m_destEnemyDir.getHP(h, p);

	if (value.y)
	{
		float d = (psGyroscopeInvertX ? -1 : 1) * -value.y * scale;
		h -= d;
		SetDesiredDir(h, p);
	}

	if (value.x)
	{
		float d = (psGyroscopeInvertY ? -1 : 1) * -value.x * scale;
		p -= d;
		SetDesiredDir(h, p);
	}
}
