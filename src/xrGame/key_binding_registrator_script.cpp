#include "StdAfx.h"
#include "pch_script.h"
#include "key_binding_registrator.h"
#include "ui/UIGameCustom.h"
#include "../xrEngine/xr_level_controller.h"
#include "../xrEngine/xr_input.h"
#include "../xrEngine/GamepadService.h"

using namespace luabind;

namespace HotkeysScript
{
	const char* ActionAt(int Dik, const char* Context)
	{
		if (!Context || !Context[0])
		{
			Context = CurrentGameUI() && CurrentGameUI()->TopInputReceiver() ? "ui" : "game";
		}

		struct BindingContext
		{
			const char* Name;
			_action_group Group;
			_action_group Parent;
		};

		static constexpr BindingContext Contexts[] = {
			{"game", agDefault, agDefault},
			{"game.vehicle", agTransport, agDefault},
			{"game.aiming", agAiming, agDefault},
			{"ui", agUIGeneral, agUIGeneral},
			{"ui.radial", agUIRadialWeapon, agUIGeneral},
			{"pda", agUIGeneral, agUIGeneral},
			{"pda.map", agUITaskMenu, agUIGeneral},
			{"pda.logs", agUILogMenu, agUIGeneral},
			{"pda.journal", agUIGeneral, agUIGeneral},
			{"pda.records", agUIGeneral, agUIGeneral},
			{"pda.reference", agUIGeneral, agUIGeneral},
			{"pda.contacts", agUIGeneral, agUIGeneral},
		};

		for (const auto& Entry : Contexts)
		{
			if (xr_strcmp(Context, Entry.Name) != 0)
			{
				continue;
			}

			EGameActions Id = get_binded_action(Dik, Entry.Group);
			if (Id == kNOTBINDED && Entry.Group != Entry.Parent)
			{
				Id = get_binded_action(Dik, Entry.Parent);
			}
			return Id == kNOTBINDED ? "" : id_to_action_name(Id);
		}
		return "";
	}
}

int dik_to_bind(int dik, int ag)
{
	return get_binded_action(dik, (_action_group)ag);
}

void gamepad_feedback(float left, float right, float time)
{
	pInput->feedback(65535 * left, 65535 * right, time);
}

void gamepad_led(u8 r, u8 g, u8 b)
{
    if (!GGamepadService)
    {
		return;
    }
	GGamepadService->SetLED(r, g, b);
}

bool gyroscope_supported()
{
    if (!GGamepadService)
    {
		return false;
    }
    if (GGamepadService->GamePadDevice == nullptr)
    {
		return false;
    }
	return SDL_GamepadHasSensor(GGamepadService->GamePadDevice, SDL_SENSOR_GYRO);
}

void trigger_machine(bool RightTrigger, u8 StartZone, bool Behavior, u8 Force, u8 Amplitude, u8 Period, u8 Frequency, float Time)
{
    if (!GGamepadService)
    {
		return;
    }
	GGamepadService->MachineTriggerEffect(RightTrigger, StartZone, Behavior, Force, Amplitude, Period, Frequency, Time);
}

void trigger_shot(bool RightTrigger, float Time)
{
	if (!GGamepadService)
	{
		return;
	}
	GGamepadService->ShotTriggerEffect(RightTrigger, Time);
}

void trigger_resistance(bool RightTrigger, u8 StartPosition, u8 Force, float Time)
{
	if (!GGamepadService)
	{
		return;
	}
	GGamepadService->SetTriggerResistance(RightTrigger, StartPosition, Force, Time);
}

bool key_state(int key)
{
	return pInput->iGetAsyncKeyState(key);
}

#pragma optimize("s",on)
void key_binding_registrator::script_register(lua_State *L)
{
	module(L)
	[
        def("dik_to_keyname",   &dik_to_keyname),
		def("bind_to_dik",      &get_action_dik),
		def("key_state",        &key_state),
		def("hotkey_action_at", &HotkeysScript::ActionAt),
		def("dik_to_bind",		&dik_to_bind),
        def("dik_to_bind",      +[](int dik)
            {
                return dik_to_bind(dik, agAny);
            }),
        def("any_binded_key_for_action_pressed_c", &any_binded_key_for_action_pressed_c),
        def("gamepad_feedback", &gamepad_feedback),
        def("gamepad_led", &gamepad_led),
        def("gyroscope_supported", &gyroscope_supported),
		def("gamepad_trigger_machine", &trigger_machine),
    	def("gamepad_trigger_shot", &trigger_shot),
		def("gamepad_trigger_resistance", &trigger_resistance),

		class_<enum_exporter<EGameActions> >("key_bindings")
			.enum_("commands")
			[
				value("kFWD",						int(kFWD)),
				value("kBACK",						int(kBACK)),
				value("kL_STRAFE",					int(kL_STRAFE)),
				value("kR_STRAFE",					int(kR_STRAFE)),
				value("kL_LOOKOUT",					int(kL_LOOKOUT)),
				value("kR_LOOKOUT",					int(kR_LOOKOUT)),
				value("kLEFT",						int(kLEFT)),
				value("kRIGHT",						int(kRIGHT)),
				value("kUP",						int(kUP)),
				value("kDOWN",						int(kDOWN)),
				value("kJUMP",						int(kJUMP)),
				value("kCROUCH",					int(kCROUCH)),
				value("kACCEL",						int(kACCEL)),
				value("kCAM_1",						int(kCAM_1)),
				value("kCAM_2",						int(kCAM_2)),
				value("kCAM_3",						int(kCAM_3)),
				value("kCAM_ZOOM_IN",				int(kCAM_ZOOM_IN)),
				value("kCAM_ZOOM_OUT",				int(kCAM_ZOOM_OUT)),
                value("kQUICK_SAVE",				int(kQUICK_SAVE)),
				value("kQUICK_LOAD",				int(kQUICK_LOAD)),
				value("kCAM_AUTOAIM",				int(kCAM_AUTOAIM)),
				value("kCUSTOM1",					int(kCUSTOM1)),
				value("kCUSTOM2",					int(kCUSTOM2)),
				value("kCUSTOM3",					int(kCUSTOM3)),
				value("kCUSTOM4",					int(kCUSTOM4)),
				value("kCUSTOM5",					int(kCUSTOM5)),
				value("kCUSTOM6",					int(kCUSTOM6)),
				value("kCUSTOM7",					int(kCUSTOM7)),
				value("kCUSTOM8",					int(kCUSTOM8)),
				value("kCUSTOM9",					int(kCUSTOM9)),
				value("kCUSTOM10",					int(kCUSTOM10)),
				value("kCUSTOM11",					int(kCUSTOM11)),
				value("kCUSTOM12",					int(kCUSTOM12)),
				value("kCUSTOM13",					int(kCUSTOM13)),
				value("kCUSTOM14",					int(kCUSTOM14)),
				value("kCUSTOM15",					int(kCUSTOM15)),
				value("kTORCH",						int(kTORCH)),
				value("kNIGHT_VISION",				int(kNIGHT_VISION)),
				value("kWPN_1",						int(kWPN_1)),
				value("kWPN_2",						int(kWPN_2)),
				value("kWPN_3",						int(kWPN_3)),
				value("kWPN_4",						int(kWPN_4)),
				value("kWPN_5",						int(kWPN_5)),
				value("kWPN_6",						int(kWPN_6)),
				value("kWPN_7",						int(kWPN_7)),
				value("kWPN_NEXT",					int(kWPN_NEXT)),
				value("kARTEFACT",					int(kARTEFACT)),
				value("kWPN_FIRE",					int(kWPN_FIRE)),
				value("kWPN_RELOAD",				int(kWPN_RELOAD)),
				value("kWPN_ZOOM",					int(kWPN_ZOOM)),
				value("kWPN_ZOOM_INC",				int(kWPN_ZOOM_INC)),
				value("kWPN_ZOOM_DEC",				int(kWPN_ZOOM_DEC)),
				value("kWPN_FIREMODE_PREV",			int(kWPN_FIREMODE_PREV)),
				value("kWPN_FIREMODE_NEXT",			int(kWPN_FIREMODE_NEXT)),
				value("kWPN_FUNC",					int(kWPN_FUNC)),
				value("kUSE",						int(kUSE)),
				value("kDROP",						int(kDROP)),
				value("kSCORES",					int(kSCORES)),
				value("kCHAT",						int(kCHAT)),
				value("kCHAT_TEAM",					int(kCHAT_TEAM)),
				value("kVOICE_CHAT",				int(kVOICE_CHAT)),
				value("kVOICE_DISTANCE",			int(kVOICE_DISTANCE)),
				value("kSCREENSHOT",				int(kSCREENSHOT)),
				value("kQUIT",						int(kQUIT)),
				value("kCONSOLE",					int(kCONSOLE)),
				value("kINVENTORY",					int(kINVENTORY)),
				value("kBUY",						int(kBUY)),
				value("kSKIN",						int(kSKIN)),
				value("kTEAM",						int(kTEAM)),
				value("kACTIVE_JOBS",				int(kACTIVE_JOBS)),
				value("kQUICK_SAVE",				int(kQUICK_SAVE)),
				value("kQUICK_LOAD",				int(kQUICK_LOAD)),
				value("kPAUSE",				        int(kPAUSE)),
				value("kVOTE_BEGIN",				int(kVOTE_BEGIN)),
				value("kSHOW_ADMIN_MENU",			int(kSHOW_ADMIN_MENU)),
				value("kVOTE",				        int(kVOTE)),
				value("kVOTEYES",				    int(kVOTEYES)),
				value("kVOTENO",				    int(kVOTENO)),
				value("kNEXT_SLOT",				    int(kNEXT_SLOT)),
				value("kPREV_SLOT",				    int(kPREV_SLOT)),
				value("kSPEECH_MENU_0",			    int(kSPEECH_MENU_0)),
				value("kSPEECH_MENU_1",			    int(kSPEECH_MENU_1)),
				value("kQUICK_USE_1",			    int(kQUICK_USE_1)),
				value("kQUICK_USE_2",			    int(kQUICK_USE_2)),
				value("kQUICK_USE_3",			    int(kQUICK_USE_3)),
				value("kQUICK_USE_4",			    int(kQUICK_USE_4)),
				value("kALIFE_CMD",			        int(kALIFE_CMD)),
				value("kUSE_BANDAGE",	            int(kUSE_BANDAGE)),
				value("kUSE_MEDKIT",	            int(kUSE_MEDKIT)),
				value("kCLEARGASMASK",	            int(kCLEARGASMASK)),
				value("kTACTICALTORCH",	            int(kTACTICALTORCH)),
				value("kLASER",	                    int(kLASER)),
				value("kWPN_ZOOM_ALTER",	        int(kWPN_ZOOM_ALTER)),
				value("kSAFEMODE",				int(kSAFEMODE)),
				value("kBRIGHTNESS_PLUS",	        int(kBRIGHTNESS_PLUS)),
				value("kBRIGHTNESS_MINUS",	        int(kBRIGHTNESS_MINUS)),
				value("kQUICK_GRENADE",	            int(kQUICK_GRENADE)),
				value("kQUICK_KICK",	            int(kQUICK_KICK)),
				value("kMAG_CHECK",	                int(kMAG_CHECK)),
				value("kFIREMODE_CHECK",	        int(kFIREMODE_CHECK)),
				value("kSHOW_QUICK_SLOTS",	        int(kSHOW_QUICK_SLOTS)),
				value("kWPN_CHAMBER_LOAD",	        int(kWPN_CHAMBER_LOAD)),
				value("kWPN_CHAMBER_UNLOAD",        int(kWPN_CHAMBER_UNLOAD)),
				value("kWPN_CHAMBER_CHECK",	        int(kWPN_CHAMBER_CHECK)),
                
				value("kUI_TAB_LEFT",	            int(kUI_TAB_LEFT)),
				value("kUI_TAB_RIGHT",	            int(kUI_TAB_RIGHT)),
				value("kUI_TAB_SECONDARY_LEFT",	    int(kUI_TAB_SECONDARY_LEFT)),
				value("kUI_TAB_SECONDARY_RIGHT",	int(kUI_TAB_SECONDARY_RIGHT)),
				value("kUI_LEFT",	                int(kUI_LEFT)),
				value("kUI_RIGHT",	                int(kUI_RIGHT)),
				value("kUI_UP",	                    int(kUI_UP)),
				value("kUI_DOWN",	                int(kUI_DOWN)),
				value("kUI_SECONDARY_LEFT",	        int(kUI_SECONDARY_LEFT)),
				value("kUI_SECONDARY_RIGHT",        int(kUI_SECONDARY_RIGHT)),
				value("kUI_SECONDARY_UP",	        int(kUI_SECONDARY_UP)),
				value("kUI_SECONDARY_DOWN",	        int(kUI_SECONDARY_DOWN)),
				value("kUI_ACCEPT",	                int(kUI_ACCEPT)),
				value("kUI_BACK",	                int(kUI_BACK)),
				value("kUI_HINT",	                int(kUI_HINT)),
				value("kUI_ACTION_1",	            int(kUI_ACTION_1)),
				value("kUI_ACTION_2",	            int(kUI_ACTION_2)),
				value("kINV_SORT_PREV",	            int(kINV_SORT_PREV)),
				value("kINV_SORT_NEXT",	            int(kINV_SORT_NEXT)),
				value("kINV_SORT_CYCLE",	        int(kINV_SORT_CYCLE)),
				value("kINV_UNLOAD_RUCK",	        int(kINV_UNLOAD_RUCK)),

				value("kDETECTOR",				    int(kDETECTOR))
			],
		class_<enum_exporter<_action_group> >("action_groups")
			.enum_("actions")
			[
				value("agDefault",					int(agDefault)),
				value("agTransport",				int(agTransport)),
				value("agUIGeneral",				int(agUIGeneral)),
				value("agUIRadialWeapon",			int(agUIRadialWeapon)),
				value("agUILogMenu",			    int(agUILogMenu)),
				value("agUITaskMenu",			    int(agUITaskMenu)),
				value("agAiming",			        int(agAiming)),
				value("agAny",			            int(agAny))
			],
		class_<key_binding_registrator >("DIK_keys")
			.enum_("dik_keys")
			[
                value("DIK_A", int(SDL_SCANCODE_A)),
                value("DIK_B", int(SDL_SCANCODE_B)),
                value("DIK_C", int(SDL_SCANCODE_C)),
                value("DIK_D", int(SDL_SCANCODE_D)),
                value("DIK_E", int(SDL_SCANCODE_E)),
                value("DIK_F", int(SDL_SCANCODE_F)),
                value("DIK_G", int(SDL_SCANCODE_G)),
                value("DIK_H", int(SDL_SCANCODE_H)),
                value("DIK_I", int(SDL_SCANCODE_I)),
                value("DIK_J", int(SDL_SCANCODE_J)),
                value("DIK_K", int(SDL_SCANCODE_K)),
                value("DIK_L", int(SDL_SCANCODE_L)),
                value("DIK_M", int(SDL_SCANCODE_M)),
                value("DIK_N", int(SDL_SCANCODE_N)),
                value("DIK_O", int(SDL_SCANCODE_O)),
                value("DIK_P", int(SDL_SCANCODE_P)),
                value("DIK_Q", int(SDL_SCANCODE_Q)),
                value("DIK_R", int(SDL_SCANCODE_R)),
                value("DIK_S", int(SDL_SCANCODE_S)),
                value("DIK_T", int(SDL_SCANCODE_T)),
                value("DIK_U", int(SDL_SCANCODE_U)),
                value("DIK_V", int(SDL_SCANCODE_V)),
                value("DIK_W", int(SDL_SCANCODE_W)),
                value("DIK_X", int(SDL_SCANCODE_X)),
                value("DIK_Y", int(SDL_SCANCODE_Y)),
                value("DIK_Z", int(SDL_SCANCODE_Z)),

                value("DIK_1", int(SDL_SCANCODE_1)),
                value("DIK_2", int(SDL_SCANCODE_2)),
                value("DIK_3", int(SDL_SCANCODE_3)),
                value("DIK_4", int(SDL_SCANCODE_4)),
                value("DIK_5", int(SDL_SCANCODE_5)),
                value("DIK_6", int(SDL_SCANCODE_6)),
                value("DIK_7", int(SDL_SCANCODE_7)),
                value("DIK_8", int(SDL_SCANCODE_8)),
                value("DIK_9", int(SDL_SCANCODE_9)),
                value("DIK_0", int(SDL_SCANCODE_0)),

                value("DIK_RETURN", int(SDL_SCANCODE_RETURN)),
                value("DIK_ESCAPE", int(SDL_SCANCODE_ESCAPE)),
                value("DIK_BACK", int(SDL_SCANCODE_BACKSPACE)),
                value("DIK_TAB", int(SDL_SCANCODE_TAB)),
                value("DIK_SPACE", int(SDL_SCANCODE_SPACE)),

                value("DIK_MINUS", int(SDL_SCANCODE_MINUS)),
                value("DIK_EQUALS", int(SDL_SCANCODE_EQUALS)),
                value("DIK_LBRACKET", int(SDL_SCANCODE_LEFTBRACKET)),
                value("DIK_RBRACKET", int(SDL_SCANCODE_RIGHTBRACKET)),
                value("DIK_BACKSLASH", int(SDL_SCANCODE_BACKSLASH)),
                value("DIK_NONUSHASH", int(SDL_SCANCODE_NONUSHASH)),

                value("DIK_SEMICOLON", int(SDL_SCANCODE_SEMICOLON)),
                value("DIK_APOSTROPHE", int(SDL_SCANCODE_APOSTROPHE)),
                value("DIK_GRAVE", int(SDL_SCANCODE_GRAVE)),
                value("DIK_COMMA", int(SDL_SCANCODE_COMMA)),
                value("DIK_PERIOD", int(SDL_SCANCODE_PERIOD)),
                value("DIK_SLASH", int(SDL_SCANCODE_SLASH)),

                value("DIK_CAPITAL", int(SDL_SCANCODE_CAPSLOCK)),

                value("DIK_F1", int(SDL_SCANCODE_F1)),
                value("DIK_F2", int(SDL_SCANCODE_F2)),
                value("DIK_F3", int(SDL_SCANCODE_F3)),
                value("DIK_F4", int(SDL_SCANCODE_F4)),
                value("DIK_F5", int(SDL_SCANCODE_F5)),
                value("DIK_F6", int(SDL_SCANCODE_F6)),
                value("DIK_F7", int(SDL_SCANCODE_F7)),
                value("DIK_F8", int(SDL_SCANCODE_F8)),
                value("DIK_F9", int(SDL_SCANCODE_F9)),
                value("DIK_F10", int(SDL_SCANCODE_F10)),
                value("DIK_F11", int(SDL_SCANCODE_F11)),
                value("DIK_F12", int(SDL_SCANCODE_F12)),

                value("DIK_PRINTSCREEN", int(SDL_SCANCODE_PRINTSCREEN)),
                value("DIK_SCROLL", int(SDL_SCANCODE_SCROLLLOCK)),
                value("DIK_PAUSE", int(SDL_SCANCODE_PAUSE)),
                value("DIK_INSERT", int(SDL_SCANCODE_INSERT)),

                value("DIK_HOME", int(SDL_SCANCODE_HOME)),
                value("DIK_PGDN", int(SDL_SCANCODE_PAGEUP)),
                value("DIK_DELETE", int(SDL_SCANCODE_DELETE)),
                value("DIK_END", int(SDL_SCANCODE_END)),
                value("DIK_PGUP", int(SDL_SCANCODE_PAGEDOWN)),

                value("DIK_RIGHT", int(SDL_SCANCODE_RIGHT)),
                value("DIK_LEFT", int(SDL_SCANCODE_LEFT)),
                value("DIK_DOWN", int(SDL_SCANCODE_DOWN)),
                value("DIK_UP", int(SDL_SCANCODE_UP)),

                value("DIK_NUMLOCK", int(SDL_SCANCODE_NUMLOCKCLEAR)),

                value("DIK_DIVIDE", int(SDL_SCANCODE_KP_DIVIDE)),
                value("DIK_MULTIPLY", int(SDL_SCANCODE_KP_MULTIPLY)),
                value("DIK_SUBTRACT", int(SDL_SCANCODE_KP_MINUS)),
                value("DIK_ADD", int(SDL_SCANCODE_KP_PLUS)),
                value("DIK_NUMPADENTER", int(SDL_SCANCODE_KP_ENTER)),

                value("DIK_NUMPAD1", int(SDL_SCANCODE_KP_1)),
                value("DIK_NUMPAD2", int(SDL_SCANCODE_KP_2)),
                value("DIK_NUMPAD3", int(SDL_SCANCODE_KP_3)),
                value("DIK_NUMPAD4", int(SDL_SCANCODE_KP_4)),
                value("DIK_NUMPAD5", int(SDL_SCANCODE_KP_5)),
                value("DIK_NUMPAD6", int(SDL_SCANCODE_KP_6)),
                value("DIK_NUMPAD7", int(SDL_SCANCODE_KP_7)),
                value("DIK_NUMPAD8", int(SDL_SCANCODE_KP_8)),
                value("DIK_NUMPAD9", int(SDL_SCANCODE_KP_9)),
                value("DIK_NUMPAD0", int(SDL_SCANCODE_KP_0)),

                value("DIK_NUMPADPERIOD", int(SDL_SCANCODE_KP_PERIOD)),
                value("DIK_NONUSBACKSLASH", int(SDL_SCANCODE_NONUSBACKSLASH)),
                value("DIK_APPLICATION", int(SDL_SCANCODE_APPLICATION)),
                value("DIK_POWER", int(SDL_SCANCODE_POWER)),
                value("DIK_NUMPADEQUALS", int(SDL_SCANCODE_KP_EQUALS)),

                value("DIK_F13", int(SDL_SCANCODE_F13)),
                value("DIK_F14", int(SDL_SCANCODE_F14)),
                value("DIK_F15", int(SDL_SCANCODE_F15)),
                value("DIK_F16", int(SDL_SCANCODE_F16)),
                value("DIK_F17", int(SDL_SCANCODE_F17)),
                value("DIK_F18", int(SDL_SCANCODE_F18)),
                value("DIK_F19", int(SDL_SCANCODE_F19)),
                value("DIK_F20", int(SDL_SCANCODE_F20)),
                value("DIK_F21", int(SDL_SCANCODE_F21)),
                value("DIK_F22", int(SDL_SCANCODE_F22)),
                value("DIK_F23", int(SDL_SCANCODE_F23)),
                value("DIK_F24", int(SDL_SCANCODE_F24)),

                value("DIK_EXECUTE", int(SDL_SCANCODE_EXECUTE)),
                value("DIK_HELP", int(SDL_SCANCODE_HELP)),
                value("DIK_MENU", int(SDL_SCANCODE_MENU)),

                value("DIK_SELECT", int(SDL_SCANCODE_SELECT)),
                value("DIK_STOP", int(SDL_SCANCODE_STOP)),

                value("DIK_REDO", int(SDL_SCANCODE_AGAIN)),
                value("DIK_UNDO", int(SDL_SCANCODE_UNDO)),

                value("DIK_CUT", int(SDL_SCANCODE_CUT)),
                value("DIK_COPY", int(SDL_SCANCODE_COPY)),
                value("DIK_PASTE", int(SDL_SCANCODE_PASTE)),

                value("DIK_FIND", int(SDL_SCANCODE_FIND)),

                value("DIK_MUTE", int(SDL_SCANCODE_MUTE)),
                value("DIK_VOLUMEUP", int(SDL_SCANCODE_VOLUMEUP)),
                value("DIK_VOLUMEDOWN", int(SDL_SCANCODE_VOLUMEDOWN)),

                value("DIK_NUMPADCOMMA", int(SDL_SCANCODE_KP_COMMA)),
                value("DIK_NUMPADEQUALSAS400", int(SDL_SCANCODE_KP_EQUALSAS400)),

                value("DIK_INTERNATIONAL1", int(SDL_SCANCODE_INTERNATIONAL1)),
                value("DIK_INTERNATIONAL2", int(SDL_SCANCODE_INTERNATIONAL2)),
                value("DIK_YEN", int(SDL_SCANCODE_INTERNATIONAL3)),
                value("DIK_INTERNATIONAL4", int(SDL_SCANCODE_INTERNATIONAL4)),
                value("DIK_INTERNATIONAL5", int(SDL_SCANCODE_INTERNATIONAL5)),
                value("DIK_INTERNATIONAL6", int(SDL_SCANCODE_INTERNATIONAL6)),
                value("DIK_INTERNATIONAL7", int(SDL_SCANCODE_INTERNATIONAL7)),
                value("DIK_INTERNATIONAL8", int(SDL_SCANCODE_INTERNATIONAL8)),
                value("DIK_INTERNATIONAL9", int(SDL_SCANCODE_INTERNATIONAL9)),

                value("DIK_HANGUL", int(SDL_SCANCODE_LANG1)),
                value("DIK_HANJA", int(SDL_SCANCODE_LANG2)),
                value("DIK_KATAKANA", int(SDL_SCANCODE_LANG3)),
                value("DIK_HIRAGANA", int(SDL_SCANCODE_LANG4)),
                value("DIK_ZENHANKAKU", int(SDL_SCANCODE_LANG5)),
                value("DIK_LANG6", int(SDL_SCANCODE_LANG6)),
                value("DIK_LANG7", int(SDL_SCANCODE_LANG7)),
                value("DIK_LANG8", int(SDL_SCANCODE_LANG8)),
                value("DIK_LANG9", int(SDL_SCANCODE_LANG9)),

                value("DIK_ALTERASE", int(SDL_SCANCODE_ALTERASE)),
                value("DIK_CANCEL", int(SDL_SCANCODE_CANCEL)),
                value("DIK_CLEAR", int(SDL_SCANCODE_CLEAR)),
                value("DIK_PRIOR", int(SDL_SCANCODE_PRIOR)),
                value("DIK_RETURN2", int(SDL_SCANCODE_RETURN2)),
                value("DIK_SEPARATOR", int(SDL_SCANCODE_SEPARATOR)),
                value("DIK_OUT", int(SDL_SCANCODE_OUT)),
                value("DIK_OPER", int(SDL_SCANCODE_OPER)),
                value("DIK_CLEARAGAIN", int(SDL_SCANCODE_CLEARAGAIN)),
                value("DIK_CRSEL", int(SDL_SCANCODE_CRSEL)),
                value("DIK_EXSEL", int(SDL_SCANCODE_EXSEL)),

                value("DIK_NUMPAD_00", int(SDL_SCANCODE_KP_00)),
                value("DIK_NUMPAD_000", int(SDL_SCANCODE_KP_000)),
                value("DIK_THOUSANDSSEPARATOR", int(SDL_SCANCODE_THOUSANDSSEPARATOR)),
                value("DIK_DECIMALSEPARATOR", int(SDL_SCANCODE_DECIMALSEPARATOR)),
                value("DIK_CURRENCYUNIT", int(SDL_SCANCODE_CURRENCYUNIT)),
                value("DIK_CURRENCYSUBUNIT", int(SDL_SCANCODE_CURRENCYSUBUNIT)),

                value("DIK_NUMPAD_LEFTPAREN", int(SDL_SCANCODE_KP_LEFTPAREN)),
                value("DIK_NUMPAD_RIGHTPAREN", int(SDL_SCANCODE_KP_RIGHTPAREN)),
                value("DIK_NUMPAD_LEFTBRACE", int(SDL_SCANCODE_KP_LEFTBRACE)),
                value("DIK_NUMPAD_RIGHTBRACE", int(SDL_SCANCODE_KP_RIGHTBRACE)),
                value("DIK_NUMPAD_TAB", int(SDL_SCANCODE_KP_TAB)),
                value("DIK_NUMPAD_BACKSPACE", int(SDL_SCANCODE_KP_BACKSPACE)),

                value("DIK_NUMPAD_A", int(SDL_SCANCODE_KP_A)),
                value("DIK_NUMPAD_B", int(SDL_SCANCODE_KP_B)),
                value("DIK_NUMPAD_C", int(SDL_SCANCODE_KP_C)),
                value("DIK_NUMPAD_D", int(SDL_SCANCODE_KP_D)),
                value("DIK_NUMPAD_E", int(SDL_SCANCODE_KP_E)),
                value("DIK_NUMPAD_F", int(SDL_SCANCODE_KP_F)),

                value("DIK_NUMPAD_XOR", int(SDL_SCANCODE_KP_XOR)),

                value("DIK_NUMPAD_POWER", int(SDL_SCANCODE_KP_POWER)),
                value("DIK_NUMPAD_PERCENT", int(SDL_SCANCODE_KP_PERCENT)),

                value("DIK_NUMPAD_LESS", int(SDL_SCANCODE_KP_LESS)),
                value("DIK_NUMPAD_GREATER", int(SDL_SCANCODE_KP_GREATER)),

                value("DIK_NUMPAD_AMPERSAND", int(SDL_SCANCODE_KP_AMPERSAND)),
                value("DIK_NUMPAD_DBLAMPERSAND", int(SDL_SCANCODE_KP_DBLAMPERSAND)),

                value("DIK_NUMPAD_VERTICALBAR", int(SDL_SCANCODE_KP_VERTICALBAR)),
                value("DIK_NUMPAD_DBLVERTICALBAR", int(SDL_SCANCODE_KP_DBLVERTICALBAR)),

                value("DIK_NUMPAD_COLON", int(SDL_SCANCODE_KP_COLON)),
                value("DIK_NUMPAD_HASH", int(SDL_SCANCODE_KP_HASH)),
                value("DIK_NUMPAD_SPACE", int(SDL_SCANCODE_KP_SPACE)),
                value("DIK_NUMPAD_AT", int(SDL_SCANCODE_KP_AT)),
                value("DIK_NUMPAD_EXCLAM", int(SDL_SCANCODE_KP_EXCLAM)),

                value("DIK_NUMPAD_MEMSTORE", int(SDL_SCANCODE_KP_MEMSTORE)),
                value("DIK_NUMPAD_MEMRECALL", int(SDL_SCANCODE_KP_MEMRECALL)),
                value("DIK_NUMPAD_MEMCLEAR", int(SDL_SCANCODE_KP_MEMCLEAR)),
                value("DIK_NUMPAD_MEMADD", int(SDL_SCANCODE_KP_MEMADD)),
                value("DIK_NUMPAD_MEMSUBTRACT", int(SDL_SCANCODE_KP_MEMSUBTRACT)),
                value("DIK_NUMPAD_MEMMULTIPLY", int(SDL_SCANCODE_KP_MEMMULTIPLY)),
                value("DIK_NUMPAD_MEMDIVIDE", int(SDL_SCANCODE_KP_MEMDIVIDE)),

                value("DIK_NUMPAD_PLUSMINUS", int(SDL_SCANCODE_KP_PLUSMINUS)),
                value("DIK_NUMPAD_CLEAR", int(SDL_SCANCODE_KP_CLEAR)),
                value("DIK_NUMPAD_CLEARENTRY", int(SDL_SCANCODE_KP_CLEARENTRY)),
                value("DIK_NUMPAD_BINARY", int(SDL_SCANCODE_KP_BINARY)),
                value("DIK_NUMPAD_OCTAL", int(SDL_SCANCODE_KP_OCTAL)),
                value("DIK_NUMPAD_DECIMAL", int(SDL_SCANCODE_KP_DECIMAL)),
                value("DIK_NUMPAD_HEXADECIMAL", int(SDL_SCANCODE_KP_HEXADECIMAL)),

                value("DIK_LCONTROL", int(SDL_SCANCODE_LCTRL)),
                value("DIK_LSHIFT", int(SDL_SCANCODE_LSHIFT)),
                value("DIK_LMENU", int(SDL_SCANCODE_LALT)),
                value("DIK_LWIN", int(SDL_SCANCODE_LGUI)),
                value("DIK_RCONTROL", int(SDL_SCANCODE_RCTRL)),
                value("DIK_RSHIFT", int(SDL_SCANCODE_RSHIFT)),
                value("DIK_RMENU", int(SDL_SCANCODE_RALT)),
                value("DIK_RWIN", int(SDL_SCANCODE_RGUI)),

                value("DIK_MODE", int(SDL_SCANCODE_MODE)),

                value("DIK_AUDIONEXT", int(SDL_SCANCODE_MEDIA_NEXT_TRACK)),
                value("DIK_AUDIOPREV", int(SDL_SCANCODE_MEDIA_PREVIOUS_TRACK)),
                value("DIK_AUDIOSTOP", int(SDL_SCANCODE_MEDIA_STOP)),
                value("DIK_AUDIOPLAY", int(SDL_SCANCODE_MEDIA_PLAY)),
                value("DIK_AUDIOMUTE", int(SDL_SCANCODE_MUTE)),

                value("DIK_NUMPAD_MEDIASELECT", int(SDL_SCANCODE_MEDIA_SELECT)),
                value("DIK_NUMPAD_AC_SEARCH", int(SDL_SCANCODE_AC_SEARCH)),
                value("DIK_NUMPAD_AC_HOME", int(SDL_SCANCODE_AC_HOME)),
                value("DIK_NUMPAD_AC_BACK", int(SDL_SCANCODE_AC_BACK)),
                value("DIK_NUMPAD_AC_FORWARD", int(SDL_SCANCODE_AC_FORWARD)),
                value("DIK_NUMPAD_AC_STOP", int(SDL_SCANCODE_AC_STOP)),
                value("DIK_NUMPAD_AC_REFRESH", int(SDL_SCANCODE_AC_REFRESH)),
                value("DIK_NUMPAD_AC_BOOKMARKS", int(SDL_SCANCODE_AC_BOOKMARKS)),

                value("DIK_EJECT", int(SDL_SCANCODE_MEDIA_EJECT)),
                value("DIK_SLEEP", int(SDL_SCANCODE_SLEEP)),

                value("MOUSE_1", int(MOUSE_1)),
                value("MOUSE_2", int(MOUSE_2)),
                value("MOUSE_3", int(MOUSE_3)),
                value("MOUSE_4", int(MOUSE_4)),
                value("MOUSE_5", int(MOUSE_5)),
                
                value("DIK_MOUSE_1", int(MOUSE_1)),
                value("DIK_MOUSE_2", int(MOUSE_2)),
                value("DIK_MOUSE_3", int(MOUSE_3)),
                value("DIK_MOUSE_4", int(MOUSE_4)),
                value("DIK_MOUSE_5", int(MOUSE_5))
            ],
        class_<key_binding_registrator_gamepad >("gamepad_keys")
            .enum_("gamepad_keys")
			[
                value("BUTTON_A", int(SDL_GAMEPAD_BUTTON_SOUTH)),
                value("BUTTON_B", int(SDL_GAMEPAD_BUTTON_EAST)),
                value("BUTTON_X", int(SDL_GAMEPAD_BUTTON_WEST)),
                value("BUTTON_Y", int(SDL_GAMEPAD_BUTTON_NORTH)),
                value("BUTTON_BACK", int(SDL_GAMEPAD_BUTTON_BACK)),
                value("BUTTON_START", int(SDL_GAMEPAD_BUTTON_START)),
                value("BUTTON_LSTICK", int(SDL_GAMEPAD_BUTTON_LEFT_STICK)),
                value("BUTTON_RSTICK", int(SDL_GAMEPAD_BUTTON_RIGHT_STICK)),
                value("BUTTON_LSHOULDER", int(SDL_GAMEPAD_BUTTON_LEFT_SHOULDER)),
                value("BUTTON_RSHOULDER", int(SDL_GAMEPAD_BUTTON_RIGHT_SHOULDER)),
                value("BUTTON_DPAD_UP", int(SDL_GAMEPAD_BUTTON_DPAD_UP)),
                value("BUTTON_DPAD_DOWN", int(SDL_GAMEPAD_BUTTON_DPAD_DOWN)),
                value("BUTTON_DPAD_LEFT", int(SDL_GAMEPAD_BUTTON_DPAD_LEFT)),
                value("BUTTON_DPAD_RIGHT", int(SDL_GAMEPAD_BUTTON_DPAD_RIGHT)),

                value("BUTTON_LTRIGGER", int(DIK_LTRIGGER)),
                value("BUTTON_RTRIGGER", int(DIK_RTRIGGER)),

                value("BUTTON_LSTICK_UP", int(DIK_LSTICK_UP)),
                value("BUTTON_LSTICK_DOWN", int(DIK_LSTICK_DOWN)),
                value("BUTTON_LSTICK_LEFT", int(DIK_LSTICK_LEFT)),
                value("BUTTON_LSTICK_RIGHT", int(DIK_LSTICK_RIGHT)),

                value("BUTTON_RSTICK_UP", int(DIK_RSTICK_UP)),
                value("BUTTON_RSTICK_DOWN", int(DIK_RSTICK_DOWN)),
                value("BUTTON_RSTICK_LEFT", int(DIK_RSTICK_LEFT)),
                value("BUTTON_RSTICK_RIGHT", int(DIK_RSTICK_RIGHT))
            ]

	];
}
