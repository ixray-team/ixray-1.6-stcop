#include "StdAfx.h"
#include "../xrEngine/XR_IOConsole.h"
#include "entity_alive.h"
#include "game_sv_single.h"
#include "alife_simulator.h"
#include "alife_simulator_header.h"
#include "level_graph.h"
#include "FDemoRecord.h"
#include "Level.h"
#include "ScriptPlacement.h"
#include "../xrEngine/xr_level_controller.h"
#include "game_cl_base.h"
#include "stalker_movement_manager_smart_cover.h"
#include "Inventory.h"
#include "xrServer.h"
#include "autosave_manager.h"

#include "Actor.h"
#include "HudItem.h"
#include "UIGameCustom.h"
#include "../../xrUI/Widgets/UIDialogWnd.h"
#include "../xrEngine/xr_input.h"
#include "saved_game_wrapper.h"

#include "../Include/xrRender/DebugRender.h"
#include "../xrScripts/script_callback_ex.h"
#include "ui/UIPdaWnd.h"
#include "HotkeysScript.h"
#include "HudPdaAnimator.h"

//Alundaio
#include "pch_script.h"
#include "../../xrScripts/script_engine.h" 
using namespace luabind;
//-Alundaio

#ifdef DEBUG
#	include "ai/monsters/basemonster/base_monster.h"

// Lain: add
#   include "level_debug.h"
#endif

#ifdef DEBUG
	extern void try_change_current_entity();
	extern void restore_actor();
#endif

bool g_bDisableAllInput = false;
bool g_bDisableMouseMove = false;
extern	float	g_fTimeFactor;

#define CURRENT_ENTITY()	(game?((IsGameTypeSingle()) ? CurrentEntity() : CurrentControlEntity()):nullptr)

static bool UIForwardsInputToActor(int Dik, bool Press)
{
	CUIGameCustom* GameUI = CurrentGameUI();
	if (GameUI == nullptr || g_pGameLevel == nullptr)
	{
		return false;
	}

	CUIDialogWnd* InputReceiver = GameUI->TopInputReceiver();
	if (InputReceiver == nullptr || !InputReceiver->IR_process() || InputReceiver->StopAnyMove())
	{
		return false;
	}

	CObject* InputTarget = IsGameTypeSingle() ? g_pGameLevel->CurrentEntity() : g_pGameLevel->CurrentControlEntity();
	if (InputTarget == nullptr || g_pGameLevel->CurrentEntity() != InputTarget)
	{
		return false;
	}

	if (Press)
	{
		// CDialogHolder passes movement and quick-use keys through to the
		// level instead of forwarding them, so keep the final dispatch for them.
		switch (get_binded_action(Dik))
		{
		case kQUICK_USE_1:
		case kQUICK_USE_2:
		case kQUICK_USE_3:
		case kQUICK_USE_4:
		case kUSE_MEDKIT:
		case kUSE_BANDAGE:
		case kUP:
		case kDOWN:
		case kLEFT:
		case kRIGHT:
			return false;
		default:
			break;
		}
	}

	return true;
}

void CLevel::IR_OnMouseWheel( int direction )
{
	if (PlacementSession && bReady && !Device.dwPrecacheFrame && ScriptPlacement::Input(*this, ScriptPlacement::MouseWheel, 0, 0, direction))
	{
		return;
	}
	if(	g_bDisableAllInput || !bReady	) return;

	/* avo: script callback */
	if (g_actor) g_actor->callback(GameObject::eMouseWheel)(direction);
	/* avo: end */

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnMouseWheel(direction)) return;
	if( Device.Paused()
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP) 
#endif //DEBUG
		) return;

	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_OnMouseWheel(direction);
	}
}

static int mouse_button_2_key[] = { MOUSE_1,MOUSE_2,MOUSE_3, MOUSE_4 , MOUSE_5 };

void CLevel::IR_OnMousePress(int btn)
{	IR_OnKeyboardPress(mouse_button_2_key[btn]);}
void CLevel::IR_OnMouseRelease(int btn)
{	IR_OnKeyboardRelease(mouse_button_2_key[btn]);}
void CLevel::IR_OnMouseHold(int btn)
{	IR_OnKeyboardHold(mouse_button_2_key[btn]);}

void CLevel::IR_OnMouseMove( int dx, int dy )
{
	if (PlacementSession && bReady && !Device.dwPrecacheFrame && ScriptPlacement::Input(*this, ScriptPlacement::MouseMove, 0, 0, dx, dy))
	{
		return;
	}
	if((g_bDisableAllInput && g_bDisableMouseMove) || !bReady)							return;

	/* avo: script callback */
	if (g_actor) g_actor->callback(GameObject::eMouseMove)(dx, dy);
	/* avo: end */

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnMouseMove(dx,dy))		return;
	if (Device.Paused() && !IsDemoPlay() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP) 
#endif //DEBUG
		)	return;
	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_OnMouseMove					(dx,dy);
	}
}

void CLevel::IR_OnGyroscopeMove( Fvector3 value )
{
	if ((g_bDisableAllInput && g_bDisableMouseMove) || !bReady)
	{
		return;
	}

	/* avo: script callback */
	if (g_actor)
	{
		g_actor->callback(GameObject::eMouseMove)(value.x, value.y);
	}
	/* avo: end */

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnGyroscopeMove(value))
	{
		return;
	}
	if (Device.Paused() && !IsDemoPlay() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP) 
#endif //DEBUG
		)	return;
	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_OnGyroscopeMove					(value);
	}
}

void CLevel::IR_OnTouchpadMove( Fvector2 value )
{
	if ((g_bDisableAllInput && g_bDisableMouseMove) || !bReady)
	{
		return;
	}

	/* avo: script callback */
	if (g_actor)
	{
		g_actor->callback(GameObject::eMouseMove)(value.x, value.y);
	}
	/* avo: end */

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnTouchpadMove(value))
	{
		return;
	}
	if (Device.Paused() && !IsDemoPlay() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP) 
#endif //DEBUG
		)	return;
	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_OnTouchpadMove					(value);
	}
}

// Обработка нажатия клавиш
extern bool g_block_pause;

// Lain: added TEMP!!!
extern float g_separate_factor;
extern float g_separate_radius;

#include <luabind/functor.hpp>
#include "../xrScripts/script_engine.h"
#include "ai_space.h"
#include "../xrEngine/string_table.h"
#include "HUDManager.h"

bool CLevel::IR_WantKeyChords()
{
	return !CurrentGameUI() || !CurrentGameUI()->TopInputReceiver();
}

void CLevel::IR_OnKeyboardPress	(int key)
{
	auto _curr = get_binded_action(key, agAny);
	if (PlacementSession && bReady && !Device.dwPrecacheFrame && ScriptPlacement::Input(*this, ScriptPlacement::Press, key, int(_curr)))
	{
		return;
	}
	if (_curr != kNOTBINDED) {
		if (is_block_action(static_cast<int>(_curr))) {
			return;
		}
	}

	if (!bReady || Device.dwPrecacheFrame)
		return;

	bool b_ui_exist = (!!CurrentGameUI());
	const bool UIForwardsInput = UIForwardsInputToActor(key, true);

	if (_curr == kPAUSE && !EngineExternal()[EEngineExternalSystem::DisablePause])
	{
		if (!g_block_pause && (IsGameTypeSingle() || IsDemoPlay()))
		{
#ifdef DEBUG
			if(psActorFlags.test(AF_NO_CLIP))
				Device.Pause(!Device.Paused(), true, true, "li_pause_key_no_clip");
			else
#endif //DEBUG
				Device.Pause(!Device.Paused(), true, true, "li_pause_key");
		}
		return;
	}
	if (g_bDisableAllInput)
	{
		static bool enableMM = EngineExternal()[EEngineExternalGame::EnableMainMenuForDisabledControls];
		if (enableMM && _curr == kQUIT)
		{
			Console->Execute("main_menu");
		}
		else if (_curr == kSCREENSHOT)
		{
			m_screenshot_sound_event.play(nullptr, sm_2D);
			Render->Screenshot();
		}

		return;
	}
	else
	{
		if (_curr == kSCREENSHOT)
		{
			m_screenshot_sound_event.play(nullptr, sm_2D);
			Render->Screenshot();
			return;
		}
	}

	if (Hotkeys::LayersEnabled() ? Hotkeys::DispatchLayers(key) : HotkeysScript::Dispatch(key))
	{
		return;
	}

	if (g_actor)
		g_actor->callback(GameObject::eKeyPress)(key);

	switch ( _curr ) 
	{

	case kCONSOLE:
		{
			if (EngineExternal()[EEngineExternalSystem::DisableConsole])
				break;
		
			Console->Show();
		}
	break;

	case kQUIT: 
		{
			if(b_ui_exist && CurrentGameUI()->TopInputReceiver() )
			{
				if(Device.Paused())
				{
					// Снимаем паузу, через Esc
					Device.Pause(false, true, true, "kQUIT");
					return;
				}

				if(CurrentGameUI()->IR_UIOnKeyboardPress(key))	return;//special case for mp and main_menu
				CurrentGameUI()->TopInputReceiver()->HideDialog();
			}
			else
			{
				Console->Execute("main_menu");
			}
			return;
		}break;
	case kWPN_ZOOM_ALTER:
	{
		if (b_ui_exist && CurrentGameUI()->TopInputReceiver() == CurrentGameUI()->PdaMenu())
		{
			CObject* current_entity = CurrentEntity();
			if (CActor* pActor = current_entity != nullptr ? current_entity->cast_actor() : nullptr)
			{
				if (pActor->HudAnimator() != nullptr && pActor->HudAnimator()->PdaAnimator() != nullptr)
				{
					if (pActor->HudAnimator()->PdaAnimator()->InputKeyPress(kWPN_ZOOM_ALTER))
					{
						return;
					}
				}
			}
		}
		break;
	}
	case kWPN_ZOOM:
	{
		if (b_ui_exist && CurrentGameUI()->TopInputReceiver() == CurrentGameUI()->PdaMenu())
		{
			CObject* current_entity = CurrentEntity();
			if (CActor* pActor = current_entity != nullptr ? current_entity->cast_actor() : nullptr)
			{
				if (pActor->HudAnimator() != nullptr && pActor->HudAnimator()->PdaAnimator() != nullptr)
				{
					if (pActor->HudAnimator()->PdaAnimator()->InputKeyPress(kWPN_ZOOM))
					{
						return;
					}
				}
			}
		}
		break;
	}
	case kALIFE_CMD: {
		if (m_isStartAttack)
		{
		luabind::functor<void>	functor;
			R_ASSERT2(ai().script_engine().functor(m_onStartAttack, functor), "failed to get OnStartAttack functor");
		functor();
		}
	}break;
	};

	if ( !bReady || !b_ui_exist )			return;

	if ( b_ui_exist && CurrentGameUI()->IR_UIOnKeyboardPress(key)) return;

	if ( Device.Paused() && !IsDemoPlay() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP) 
#endif //DEBUG
		)	return;

	if ( game && game->OnKeyboardPress(get_binded_action(key)) )	return;

	if (m_isKeyPress)
	{
		luabind::functor<bool>	funct;
		R_ASSERT2(ai().script_engine().functor(m_onKeyPress, funct), "failed to get OnKeyPress functor");

		if (funct(key, _curr))
			return;
		
	}

	if(_curr == kQUICK_SAVE && IsGameTypeSingle())
	{
		Console->Execute			("save");
		return;
	}
	if(_curr == kQUICK_LOAD && IsGameTypeSingle())
	{
#ifdef DEBUG
		FS.get_path					(_game_config_)->m_Flags.set(FS_Path::flNeedRescan, true);
		FS.get_path					("$game_scripts$")->m_Flags.set(FS_Path::flNeedRescan, true);
		// FS.rescan_pathes();
		FS.IsAddonPhase = true;
		FS.get_path					("$arch_dir_addons$")->m_Flags.set(FS_Path::flNeedRescan, true);
		// FS.rescan_pathes();
		FS.IsAddonPhase = false;
#endif // DEBUG
		Console->Execute			("load_last_save");
		return;
	}

#ifndef MASTER_GOLD
	switch (key) {
	case SDL_SCANCODE_F7: {
		if (!IsGameTypeSingle()) return;
		NET_Packet					net_packet;
		net_packet.w_begin			(M_RELOAD_GAME);
		Send						(net_packet,net_flags(true));
		return;
	}
	case SDL_SCANCODE_KP_DIVIDE: {
		if (!Server)
			break;

		SetGameTimeFactor			(g_fTimeFactor);

#ifdef DEBUG
		if(!m_bEnvPaused)
			SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), g_fTimeFactor);
#else //DEBUG
		SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), g_fTimeFactor);
#endif //DEBUG
		
		break;	
	}
	case SDL_SCANCODE_KP_MULTIPLY: {
		if (!Server)
			break;

		SetGameTimeFactor			(1000.f);
#ifdef DEBUG
		if(!m_bEnvPaused)
			SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), 1000.f);
#else //DEBUG
		SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), 1000.f);
#endif //DEBUG
		
		break;
	}
#ifdef DEBUG
	case SDL_SCANCODE_KP_MINUS:{
		if (!Server)
			break;
		if(m_bEnvPaused)
			SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), g_fTimeFactor);
		else
			SetEnvironmentGameTimeFactor(GetEnvironmentGameTime(), 0.00001f);

		m_bEnvPaused = !m_bEnvPaused;
		break;
	}
#endif //DEBUG
	case SDL_SCANCODE_KP_5:
		{
			if (GameID()!=eGameIDSingle) 
			{
				Msg("For this game type Demo Record is disabled.");
///				return;
			};
			if(!pInput->iGetAsyncKeyState(SDL_SCANCODE_LSHIFT))
			{
				Console->Hide	();
				Console->Execute("demo_record 1");
			}
		}
		break;
	case SDL_SCANCODE_KP_0:
		{
			if (!Console->bVisible)
			{
				Console->Execute(psActorFlags.test(AF_NO_CLIP) ? "g_no_clip off" : "g_no_clip on");
			}
		}
		break;
#ifdef DEBUG_DRAW
	case SDL_SCANCODE_RETURN:
	{
		if (!Console->bVisible)
		{
			bDebug = !bDebug;
		}

		return;
	}
#endif

#ifdef DEBUG

	// Lain: added TEMP!!!
	case SDL_SCANCODE_UP:
	{
		g_separate_factor /= 0.9f;
		break;
	}
	case SDL_SCANCODE_DOWN:
	{
		g_separate_factor *= 0.9f;
		if ( g_separate_factor < 0.1f )
		{
			g_separate_factor = 0.1f;
		}
		break;
	}
	case SDL_SCANCODE_LEFT:
	{
		g_separate_radius *= 0.9f;
		if ( g_separate_radius < 0 )
		{
			g_separate_radius = 0;
		}
		break;
	}
	case SDL_SCANCODE_RIGHT:
	{
		g_separate_radius /= 0.9f;
		break;
	}
	case SDL_SCANCODE_BACKSPACE:
		if (IsGameTypeSingle())
			DRender->NextSceneMode();
			//HW.Caps.SceneMode			= (HW.Caps.SceneMode+1)%3;
		return;

	case SDL_SCANCODE_F4: {
		if (pInput->iGetAsyncKeyState(SDL_SCANCODE_LALT))
			break;

		if (pInput->iGetAsyncKeyState(SDL_SCANCODE_RALT))
			break;

		bool bOk = false;
		u32 i=0, j, n=Objects.o_count();
		if (pCurrentEntity)
			for ( ; i<n; ++i)
				if (Objects.o_get_by_iterator(i) == pCurrentEntity)
					break;
		if (i < n) {
			j = i;
			bOk = false;
			for (++i; i <n; ++i)
			{
				CObject* finded = Objects.o_get_by_iterator(i);
				CEntityAlive* tpEntityAlive = finded != nullptr ? finded->cast_entity_alive() : nullptr;
				if (tpEntityAlive)
				{
					bOk = true;
					break;
				}
			}
			if (!bOk)
				for (i = 0; i <j; ++i)
				{
					CObject* finded = Objects.o_get_by_iterator(i);
					CEntityAlive* tpEntityAlive = finded != nullptr ? finded->cast_entity_alive() : nullptr;
					if (tpEntityAlive)
					{
						bOk = true;
						break;
					}
				}
			if (bOk) {
				CObject *tpObject = CurrentEntity();
				CObject *__I = Objects.o_get_by_iterator(i);
				CObject **I = &__I;
				
				SetEntity(*I);
				if (tpObject != *I)
				{
					CActor* pActor = tpObject != nullptr ? tpObject->cast_actor() : nullptr;
					if (pActor != nullptr)
					{
						pActor->inventory().Items_SetCurrentEntityHud(false);
					}
				}
				if (tpObject)
				{
					Engine.Sheduler.Unregister	(tpObject);
					Engine.Sheduler.Register	(tpObject, true);
				};
				Engine.Sheduler.Unregister	(*I);
				Engine.Sheduler.Register	(*I, true);

				CActor* pActor = (*I) != nullptr ? (*I)->cast_actor() : nullptr;
				if (pActor)
				{
					pActor->inventory().Items_SetCurrentEntityHud(true);

					CHudItem* pHudItem = pActor->inventory().ActiveItem() != nullptr ? pActor->inventory().ActiveItem()->cast_hud_item() : nullptr;
					if (pHudItem) 
					{
						pHudItem->OnStateSwitch(pHudItem->GetState());
					}
				}
			}
		}
		return;
	}
	// Lain: added
	case SDL_SCANCODE_F5: 
	{
		if (CBaseMonster* pBM = CurrentEntity() != nullptr ? CurrentEntity()->cast_base_monster() : nullptr)
		{
			DBG().log_debug_info();			
		}
		break;
	}

	case MOUSE_1: {
		if (!IsGameTypeSingle())
			break;

		if (pInput->iGetAsyncKeyState(SDL_SCANCODE_LALT))
		{
			if (CurrentEntity() != nullptr && CurrentEntity()->cast_actor() != nullptr)
			{
				try_change_current_entity();
			}
			else
			{
				restore_actor();
			}
			return;
		}
		break;
	}
	/**/
#endif
#ifdef DEBUG
	case SDL_SCANCODE_F9:{
//		if (!ai().get_alife())
//			break;
//		const_cast<CALifeSimulatorHeader&>(ai().alife().header()).set_state(ALife::eZoneStateSurge);
		break;
	}
		return;
#endif // DEBUG
	}
#endif // MASTER_GOLD

	if (bindConsoleCmds.execute(key))
		return;

	if (!UIForwardsInput && CURRENT_ENTITY())
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_OnKeyboardPress(key);
	}


	#ifdef _DEBUG
		CObject *obj = Level().Objects.FindObjectByName("monster");
		if (obj)
		{
			CBaseMonster* monster = obj->cast_base_monster();
			if (monster) 
			{
				monster->debug_on_key(key);
			}
		}
	#endif
	
	if (g_hud && key == HUD().world_prims.zbuffer_key && HUD().world_prims.key_toggle_mode)
		HUD().world_prims.zbuffer_enable = !HUD().world_prims.zbuffer_enable;
	
	if (g_hud && key == HUD().world_prims.visible_currents_key && HUD().world_prims.key_toggle_mode)
		HUD().world_prims.visible_currents = !HUD().world_prims.visible_currents;
}

void CLevel::IR_OnKeyboardRelease(int key)
{
	auto bind = get_binded_action(key, agAny);
	if (PlacementSession && bReady && !Device.dwPrecacheFrame && ScriptPlacement::Input(*this, ScriptPlacement::Release, key, int(bind)))
	{
		return;
	}
	if (bind != kNOTBINDED) {
		if (is_block_action(static_cast<int>(bind))) {
			return;
		}
	}

	if (!bReady || g_bDisableAllInput	)								return;

	const bool UIForwardsInput = UIForwardsInputToActor(key, false);

	if ( CurrentGameUI() && CurrentGameUI()->IR_UIOnKeyboardRelease(key)) return;
	if (game && game->OnKeyboardRelease(get_binded_action(key)) )		return;
	if (Device.Paused() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP)
#endif //DEBUG
		)				return;

	if (g_actor)
		g_actor->callback(GameObject::eKeyRelease)(key);

	if (!UIForwardsInput && CURRENT_ENTITY())
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR != nullptr) {
			IR->IR_OnKeyboardRelease(key);
		}
	}
}

void CLevel::IR_OnKeyboardHold(int key)
{
	EGameActions bind = get_binded_action(key, agAny);
	if (PlacementSession && bReady && !Device.dwPrecacheFrame && ScriptPlacement::Input(*this, ScriptPlacement::Hold, key, int(bind)))
	{
		return;
	}
	if (bind != kNOTBINDED)
	{
		if (is_block_action(static_cast<int>(bind)))
		{
			return;
		}
	}

	if (!bReady || g_bDisableAllInput)
	{
		return;
	}

	if (g_actor)
	{
		g_actor->callback(GameObject::eKeyHold)(key);
	}

#ifdef DEBUG
	// Lain: added
	if ( key == SDL_SCANCODE_UP )
	{
		static u32 time = Device.dwTimeGlobal;
		if ( Device.dwTimeGlobal - time > 20 )
		{
			if (CBaseMonster* pBM = CurrentEntity() != nullptr ? CurrentEntity()->cast_base_monster() : nullptr)
			{
				DBG().debug_info_up();
				time = Device.dwTimeGlobal;
			}
		}
	}
	else if ( key == SDL_SCANCODE_DOWN )
	{
		static u32 time = Device.dwTimeGlobal;
		if ( Device.dwTimeGlobal - time > 20 )
		{
			if (CBaseMonster* pBM = CurrentEntity() != nullptr ? CurrentEntity()->cast_base_monster() : nullptr)
			{
				DBG().debug_info_down();
				time = Device.dwTimeGlobal;
			}
		}
	}

#endif // DEBUG

	const bool UIForwardsInput = UIForwardsInputToActor(key, false);

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnKeyboardHold(key)) return;
	if (Device.Paused() && !Level().IsDemoPlay() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP)
#endif //DEBUG
		) return;
	if (!UIForwardsInput && CURRENT_ENTITY())
	{
		IInputReceiver*	IR	= smart_cast<IInputReceiver*>(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR != nullptr)
		{
			IR->IR_OnKeyboardHold(key);
		}
	}
}

void CLevel::IR_OnMouseStop( int /**axis/**/, int /**value/**/)
{
}

void CLevel::IR_OnActivate()
{
	if(!pInput) return;
	int i;
	for (i = 0; i < CInput::COUNT_KB_BUTTONS; i++ )
	{
		if(IR_GetKeyState(i))
		{

			EGameActions action = get_binded_action(i);
			switch (action){
			case kFWD			:
			case kBACK			:
			case kL_STRAFE		:
			case kR_STRAFE		:
			case kLEFT			:
			case kRIGHT			:
			case kUP			:
			case kDOWN			:
			case kCROUCH		:
			case kACCEL			:
			case kL_LOOKOUT		:
			case kR_LOOKOUT		:	
			case kWPN_FIRE		:
				{
					IR_OnKeyboardPress	(i);
				}break;
			};
		};
	}
}

void CLevel::IR_GamepadUpdateStick(int id, Fvector2 value)
{
	if (g_bDisableAllInput)
		return;

	if (Device.Paused())
		return;

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnGamepadUpdateStick(id, value)) return;

	if (CURRENT_ENTITY())
	{
		IInputReceiver* IR = smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)
			IR->IR_GamepadUpdateStick(id, value);
	}
}

void CLevel::IR_GamepadKeyPress(int id)
{
	auto _curr = get_binded_action(id, agAny);
	if (_curr != kNOTBINDED) 
	{
		if (is_block_action(static_cast<int>(_curr))) 
		{
			return;
		}
	}

	if (Device.dwPrecacheFrame)
		return;

	bool b_ui_exist = (!!CurrentGameUI());

	if (g_bDisableAllInput)
	{
		static bool enableMM = EngineExternal()[EEngineExternalGame::EnableMainMenuForDisabledControls];
		if (enableMM && _curr == kQUIT)
		{
			Console->Execute("main_menu");
		}
		return;
	}

	if (Hotkeys::LayersEnabled() && Hotkeys::DispatchLayers(id))
	{
		return;
	}

	switch ( _curr ) 
	{
	case kQUIT: 
		{
			if(b_ui_exist && CurrentGameUI()->TopInputReceiver() )
			{
				if(Device.Paused())
				{
					// Снимаем паузу, через Esc
					Device.Pause(false, true, true, "kQUIT");
					return;
				}

				if(CurrentGameUI()->IR_UIOnGamepadKeyPress(id))	
					return;//special case for mp and main_menu

				CurrentGameUI()->TopInputReceiver()->HideDialog();
			}
			else
			{
				Console->Execute("main_menu");
			}
			return;
		}break;
	case kWPN_ZOOM:
	{
		if (b_ui_exist && CurrentGameUI()->TopInputReceiver() == CurrentGameUI()->PdaMenu())
		{
			CObject* current_entity = CurrentEntity();
			if (CActor* pActor = current_entity != nullptr ? current_entity->cast_actor() : nullptr)
			{
				if (pActor->HudAnimator() != nullptr && pActor->HudAnimator()->PdaAnimator() != nullptr)
				{
					if (pActor->HudAnimator()->PdaAnimator()->InputKeyPress(kWPN_ZOOM))
					{
						return;
					}
				}
			}
		}
		break;
	}
	};

	if ( !bReady || !b_ui_exist )			return;

	if (b_ui_exist && CurrentGameUI()->IR_UIOnGamepadKeyPress(id)) return;

	if (Device.Paused())
		return;

	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR)				IR->IR_GamepadKeyPress(id);
	}
}

void CLevel::IR_GamepadKeyHold(int id)
{
	EGameActions bind = get_binded_action(id, agAny);
	if (bind != kNOTBINDED)
	{
		if (is_block_action(static_cast<int>(bind)))
		{
			return;
		}
	}

	if (g_bDisableAllInput)
	{
		return;
	}

	if (CurrentGameUI() && CurrentGameUI()->IR_UIOnGamepadKeyHold(id)) return;

	if (Device.Paused() && !Level().IsDemoPlay()
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP)
#endif //DEBUG
		) return;
	if (CURRENT_ENTITY())
	{
		IInputReceiver* IR = smart_cast<IInputReceiver*>(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR != nullptr)
		{
			IR->IR_GamepadKeyHold(id);
		}
	}
}

void CLevel::IR_GamepadKeyRelease(int id)
{
	auto bind = get_binded_action(id, agAny);
	if (bind != kNOTBINDED) 
	{
		if (is_block_action(static_cast<int>(bind))) 
		{
			return;
		}
	}

	if (!bReady || g_bDisableAllInput	)								return;
//	if ( CurrentGameUI() && CurrentGameUI()->IR_GamepadKeyRelease(id)) return;
//	if (game && game->OnKeyboardRelease(get_binded_action(id)) )		return;
	if (Device.Paused() 
#ifdef DEBUG
		&& !psActorFlags.test(AF_NO_CLIP)
#endif //DEBUG
		)				return;

	if (CURRENT_ENTITY())		
	{
		IInputReceiver*		IR	= smart_cast<IInputReceiver*>	(smart_cast<CGameObject*>(CURRENT_ENTITY()));
		if (IR != nullptr) 
		{
			IR->IR_GamepadKeyRelease(id);
		}
	}
}

void CLevel::block_action(int cmd) {
	++blocked_bings[cmd];
}

void CLevel::unblock_action(int cmd) {
	--blocked_bings[cmd];
}

bool CLevel::is_block_action(int cmd) {
	return blocked_bings[cmd] > 0;
}

void CLevel::LockActorWithCameraRotation() {
	for (int i = kJUMP; i < kLASTACTION; ++i) {
		block_action(i);
	}
}

void CLevel::UnLockActor() {
	for (int i = 0; i < kLASTACTION; ++i) {
		unblock_action(i);
	}
}
