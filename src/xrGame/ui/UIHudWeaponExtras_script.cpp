#include "StdAfx.h"
#include "pch_script.h"
#include "UIHudWeaponExtras.h"

#include "../ai_space.h"
#include "../../xrScripts/script_engine.h"

using namespace luabind;

namespace HudWeaponScript
{
	namespace
	{
		SState ScriptState;

		void SetVisible(bool IsVisible)
		{
			ScriptState.Visible = IsVisible;
		}

		bool IsVisible()
		{
			return ScriptState.Visible;
		}

		void Flash()
		{
			++ScriptState.FlashRequest;
		}

		void SetBadgeOverride(const char* Text)
		{
			ScriptState.BadgeOverride = Text ? Text : "";
		}

		void ClearBadgeOverride()
		{
			ScriptState.BadgeOverride = nullptr;
		}

		bool IsEvent(const char* Event, const char* Name)
		{
			string64 Prefixed;
			xr_sprintf(Prefixed, "on_hud_%s", Name);
			return xr_strcmp(Event, Name) == 0 || xr_strcmp(Event, Prefixed) == 0;
		}

		void SetCallback(const char* Event, const char* Function)
		{
			const shared_str Name = Function ? Function : "";
			if (!Event)
			{
				return;
			}
			if (IsEvent(Event, "ammo_low"))
			{
				ScriptState.OnAmmoLow = Name;
			}
			else if (IsEvent(Event, "fire_mode_changed"))
			{
				ScriptState.OnFireModeChanged = Name;
			}
			else
			{
				Msg("! hud_weapon.set_callback: unknown event [%s]", Event);
			}
		}

		void ClearCallback(const char* Event)
		{
			SetCallback(Event, "");
		}
	} // namespace

	SState& Get()
	{
		return ScriptState;
	}

	void FireAmmoLow(u16 ItemId, int Clip)
	{
		if (!ScriptState.OnAmmoLow.size())
		{
			return;
		}
		luabind::functor<void> Function;
		if (ai().script_engine().functor(ScriptState.OnAmmoLow.c_str(), Function))
		{
			Function(ItemId, Clip);
		}
	}

	void FireFireModeChanged(u16 ItemId, const char* Code)
	{
		if (!ScriptState.OnFireModeChanged.size())
		{
			return;
		}
		luabind::functor<void> Function;
		if (ai().script_engine().functor(ScriptState.OnFireModeChanged.c_str(), Function))
		{
			Function(ItemId, Code);
		}
	}

	void Register(lua_State* L)
	{
		module(L, "hud_weapon")
		[
			def("set_visible", &SetVisible),
			def("is_visible", &IsVisible),
			def("flash", &Flash),
			def("set_badge_override", &SetBadgeOverride),
			def("clear_badge_override", &ClearBadgeOverride),
			def("set_callback", &SetCallback),
			def("clear_callback", &ClearCallback)
		];
	}
} // namespace HudWeaponScript
