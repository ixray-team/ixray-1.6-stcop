#include "StdAfx.h"
#include "pch_script.h"
#include "LostAlphaLuaLayer.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "Actor.h"
#include "ActorCondition.h"
#include "Inventory.h"
#include "InventoryBox.h"
#include "InventoryOwner.h"
#include "inventory_item.h"
#include "eatable_item.h"
#include "Torch.h"
#include "Weapon.h"
#include "Level.h"
#include "map_manager.h"
#include "map_location.h"
#include "ui/UIGameCustom.h"
#include "../xrScripts/script_engine.h"
#include "script_game_object.h"
#include "patrol_path.h"
#include "patrol_path_storage.h"
#include "xr_time.h"
#include "ai_debug.h"
#include "Vehicles/Car/Car.h"
#include "ai/monsters/basemonster/base_monster.h"
#include "ai/monsters/anomaly_detector.h"
#include "../xrServerEntities/character_info.h"
#include "../xrServerEntities/xrServer_Objects_ALife_Monsters.h"
#include "../xrServerEntities/xrServer_Objects_ALife_Items.h"
#include "../xrServerEntities/xrServer_Objects_ALife.h"
#include "../xrEngine/CameraBase.h"
#include "../Include/xrRender/Kinematics.h"
#include "trade_parameters.h"
#include "../xrScripts/exports/script_ini_file.h"

namespace
{
	struct SSafeBox
	{
		bool Safe = false;
		xr_string Code;
		xr_string UnlockInfo;
	};

	struct SLostAlphaState
	{
		float HitImmunity = 1.0f;
		float Price = 1.0f;
		bool SaveAllowed = true;
		bool LegsVisible = false;
		u64 IconStates = 0;
		int LastPressedKey = 0;
		int LastReleasedKey = 0;
		ALife::_OBJECT_ID PendingSafe = ALife::_OBJECT_ID(-1);
		xr_hash_map<ALife::_OBJECT_ID, SSafeBox> SafeBoxes;
	};

	SLostAlphaState& State()
	{
		static SLostAlphaState Value;
		return Value;
	}

	CActor* AsActor(CScriptGameObject* Object)
	{
		return Object != nullptr ? Object->object().cast_actor() : nullptr;
	}

	CInventoryOwner* AsOwner(CScriptGameObject* Object)
	{
		return Object != nullptr ? Object->object().cast_inventory_owner() : nullptr;
	}

	CWeapon* AsWeapon(CScriptGameObject* Object)
	{
		return Object != nullptr ? Object->object().cast_weapon() : nullptr;
	}

	PIItem OwnedItem(CScriptGameObject* Owner, CScriptGameObject* Item)
	{
		CInventoryOwner* InventoryOwner = AsOwner(Owner);
		if (InventoryOwner == nullptr || Item == nullptr)
		{
			return nullptr;
		}
		return InventoryOwner->inventory().get_object_by_id(Item->ID());
	}

	CTorch* ActorTorch(CScriptGameObject* Object)
	{
		CActor* Actor = AsActor(Object);
		if (Actor == nullptr)
		{
			return nullptr;
		}
		PIItem Item = Actor->inventory().ItemFromSlot(TORCH_SLOT);
		return Item != nullptr ? smart_cast<CTorch*>(Item) : nullptr;
	}

	CGameObject* HolderObject(CActor* Actor)
	{
		return Actor != nullptr && Actor->Holder() != nullptr ? dynamic_cast<CGameObject*>(Actor->Holder()) : nullptr;
	}

	CCharacterInfo* CharacterInfoOf(CScriptGameObject* Object)
	{
		CInventoryOwner* Owner = AsOwner(Object);
		return Owner != nullptr ? &Owner->CharacterInfo() : nullptr;
	}

	bool MoveToRuck(CScriptGameObject* Owner, CScriptGameObject* Item)
	{
		PIItem InventoryItem = OwnedItem(Owner, Item);
		return InventoryItem != nullptr && AsOwner(Owner)->inventory().Ruck(InventoryItem);
	}

	bool MoveToSlot(CScriptGameObject* Owner, CScriptGameObject* Item, bool NotActivate)
	{
		PIItem InventoryItem = OwnedItem(Owner, Item);
		return InventoryItem != nullptr && AsOwner(Owner)->inventory().Slot(InventoryItem->BaseSlot(), InventoryItem, NotActivate);
	}

	void RemoveFromInventory(CScriptGameObject* Owner, u32 ItemID)
	{
		NET_Packet Packet;
		CGameObject::u_EventGen(Packet, GE_OWNERSHIP_REJECT, Owner->ID());
		Packet << ALife::_OBJECT_ID(ItemID);
		CGameObject::u_EventSend(Packet);
		CGameObject::u_EventGen(Packet, GE_DESTROY, ALife::_OBJECT_ID(ItemID));
		CGameObject::u_EventSend(Packet);
	}

	void DeactivateSlot(CScriptGameObject* Owner)
	{
		if (CInventoryOwner* InventoryOwner = AsOwner(Owner))
		{
			InventoryOwner->inventory().Activate(NO_ACTIVE_SLOT);
		}
	}

	bool IsWeaponHidden(CScriptGameObject* Owner)
	{
		CInventoryOwner* InventoryOwner = AsOwner(Owner);
		if (InventoryOwner == nullptr)
		{
			return true;
		}
		PIItem Active = InventoryOwner->inventory().ActiveItem();
		return Active == nullptr || InventoryOwner->inventory().IsSlotBlocked(Active);
	}

	void BlockSlotsAndInventory(CScriptGameObject* Owner, bool Block)
	{
		if (CInventoryOwner* InventoryOwner = AsOwner(Owner))
		{
			InventoryOwner->inventory().SetSlotsUseful(!Block);
		}
	}

	u32 BeltCount(CScriptGameObject* Owner)
	{
		CInventoryOwner* InventoryOwner = AsOwner(Owner);
		return InventoryOwner != nullptr ? u32(InventoryOwner->inventory().m_belt.size()) : 0;
	}

	CScriptGameObject* BeltItemByIndex(CScriptGameObject* Owner, int Index)
	{
		CInventoryOwner* InventoryOwner = AsOwner(Owner);
		if (InventoryOwner == nullptr || Index < 0 || u32(Index) >= InventoryOwner->inventory().m_belt.size())
		{
			return nullptr;
		}
		return InventoryOwner->inventory().m_belt[Index]->object().lua_game_object();
	}

	CScriptGameObject* BeltItemByName(CScriptGameObject* Owner, const char* Name)
	{
		CInventoryOwner* InventoryOwner = AsOwner(Owner);
		if (InventoryOwner == nullptr)
		{
			return nullptr;
		}
		for (PIItem Item : InventoryOwner->inventory().m_belt)
		{
			if (xr_strcmp(Item->object().cNameSect(), Name) == 0 || xr_strcmp(Item->object().cName(), Name) == 0)
			{
				return Item->object().lua_game_object();
			}
		}
		return nullptr;
	}

	void InventoryBoxForeach(CScriptGameObject* Box, const luabind::functor<void>& Functor)
	{
		CInventoryBox* InventoryBox = Box != nullptr ? Box->object().cast_inventory_box() : nullptr;
		if (InventoryBox == nullptr)
		{
			return;
		}
		const xr_vector<ALife::_OBJECT_ID> Items = InventoryBox->m_items;
		for (ALife::_OBJECT_ID ID : Items)
		{
			CObject* Object = Level().Objects.net_Find(ID);
			CGameObject* GameObject = Object != nullptr ? Object->cast_game_object() : nullptr;
			if (GameObject != nullptr)
			{
				Functor(GameObject->lua_game_object());
			}
		}
	}

	u32 GetPortionsNum(CScriptGameObject* Object)
	{
		CEatableItem* Item = Object != nullptr ? smart_cast<CEatableItem*>(&Object->object()) : nullptr;
		return Item != nullptr ? Item->GetRemainingUses() : 0;
	}

	void SetPortionsNum(CScriptGameObject* Object, u32 Count)
	{
		if (CEatableItem* Item = Object != nullptr ? smart_cast<CEatableItem*>(&Object->object()) : nullptr)
		{
			Item->SetRemainingUses(u8(std::min<u32>(Count, 255)));
		}
	}

	void SetTorchState(CScriptGameObject* Object, bool Enabled)
	{
		if (CTorch* Torch = ActorTorch(Object))
		{
			Torch->Switch(Enabled);
		}
	}

	bool GetTorchState(CScriptGameObject* Object)
	{
		CTorch* Torch = ActorTorch(Object);
		return Torch != nullptr && Torch->IsSwitched();
	}

	void SetTorchBatteryStatus(CScriptGameObject* Object, u32 Value)
	{
		CTorch* Torch = Object != nullptr ? smart_cast<CTorch*>(&Object->object()) : nullptr;
		if (Torch != nullptr && Value == 0)
		{
			Torch->Switch(false);
		}
	}

	bool GetIconState(CScriptGameObject*, u32 IconState)
	{
		return IconState < 64 && (State().IconStates & (u64(1) << IconState)) != 0;
	}

	void SetIconState(CScriptGameObject*, u32 IconState, bool Show)
	{
		if (IconState >= 64)
		{
			return;
		}
		if (Show)
		{
			State().IconStates |= u64(1) << IconState;
		}
		else
		{
			State().IconStates &= ~(u64(1) << IconState);
		}
	}

	void SetActorLegsVisible(CScriptGameObject*, bool Visible)
	{
		State().LegsVisible = Visible;
	}

	float SetActorWalkAccel(CScriptGameObject* Object, float Value)
	{
		CActor* Actor = AsActor(Object);
		if (Actor == nullptr)
		{
			return -1.0f;
		}
		const float Previous = Actor->m_fWalkAccel;
		Actor->m_fWalkAccel = Value;
		return Previous;
	}

	void SetActorLookAtPosition(CScriptGameObject* Object, Fvector Position, float)
	{
		CActor* Actor = AsActor(Object);
		if (Actor == nullptr)
		{
			return;
		}
		CCameraBase* Camera = Actor->cam_Active();
		Fvector CameraPosition;
		Fvector Direction;
		Fvector Normal;
		Camera->Get(CameraPosition, Direction, Normal);
		float Yaw = 0.0f;
		float Pitch = 0.0f;
		Fvector().sub(Position, CameraPosition).getHP(Yaw, Pitch);
		Direction.setHP(Yaw, Pitch);
		Camera->Set(CameraPosition, Direction, Normal);
	}

	void SetActorCamera(CScriptGameObject* Object, u32 Camera)
	{
		CActor* Actor = AsActor(Object);
		if (Actor == nullptr)
		{
			return;
		}
		switch (Camera)
		{
		case 1:
			Actor->cam_Set(eacFirstEye);
			break;
		case 2:
			Actor->cam_Set(eacLookAt);
			break;
		case 3:
			Actor->cam_Set(eacFreeLook);
			break;
		default:
			break;
		}
	}

	bool IsFirstEye(CScriptGameObject* Object)
	{
		CActor* Actor = AsActor(Object);
		return Actor != nullptr && Actor->active_cam() == eacFirstEye;
	}

	u16 GetCurrentHolderID(CScriptGameObject* Object)
	{
		CGameObject* Holder = HolderObject(AsActor(Object));
		return Holder != nullptr ? Holder->ID() : u16(-1);
	}

	CScriptGameObject* GetActorCar(CScriptGameObject* Object)
	{
		CActor* Actor = AsActor(Object);
		CCar* Car = Actor != nullptr && Actor->Holder() != nullptr ? dynamic_cast<CCar*>(Actor->Holder()) : nullptr;
		return Car != nullptr ? Car->lua_game_object() : nullptr;
	}

	void SetActorWalkWeight(CScriptGameObject* Object, float Value)
	{
		if (AsActor(Object) != nullptr)
		{
			Object->SetActorMaxWalkWeight(Value);
		}
	}

	void SetActorSprintFactor(CScriptGameObject* Object, float Value)
	{
		if (AsActor(Object) != nullptr)
		{
			Object->SetActorSprintKoef(Value);
		}
	}

	void SetActorHitImmunityFactor(CScriptGameObject*, float Value)
	{
		State().HitImmunity = Value;
	}

	void SetActorPriceFactor(CScriptGameObject*, float Value)
	{
		State().Price = Value;
	}

	void SetActorDispersionFactor(CScriptGameObject* Object, float Value)
	{
		if (CActor* Actor = AsActor(Object))
		{
			Actor->SetWeaponModifier(WeaponModifiers::eRecoilCoeff, Value);
		}
	}

	void SetActorZoomInertFactor(CScriptGameObject* Object, float Value)
	{
		if (CActor* Actor = AsActor(Object))
		{
			Actor->SetWeaponModifier(WeaponModifiers::eCrosshairInertionCoeff, Value);
		}
	}

	void AttachAddon(CScriptGameObject* Object, u32 AddonID)
	{
		CObject* Addon = Level().Objects.net_Find(u16(AddonID));
		CGameObject* AddonObject = Addon != nullptr ? Addon->cast_game_object() : nullptr;
		if (AsWeapon(Object) != nullptr && AddonObject != nullptr)
		{
			Object->Weapon_AddonAttach(AddonObject->lua_game_object());
		}
	}

	bool HasSilencerInstalled(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		return Weapon != nullptr && Weapon->IsSilencerAttached() && Weapon->IsSilencerAttachable();
	}

	bool HasScopeInstalled(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		return Weapon != nullptr && Weapon->IsScopeAttached() && Weapon->IsScopeAttachable();
	}

	bool HasGrenadeLauncherInstalled(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		return Weapon != nullptr && Weapon->IsGrenadeLauncherAttached() && Weapon->IsGrenadeLauncherAttachable();
	}

	const char* InstalledScopeName(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		if (Weapon == nullptr || !Weapon->IsScopeAttached())
		{
			return "";
		}
		static shared_str Name;
		Name = Weapon->GetScopeName();
		return Name.c_str() != nullptr ? Name.c_str() : "";
	}

	const char* GetAmmoSection(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		if (Weapon == nullptr || Weapon->GetAmmoType() >= Weapon->m_ammoTypes.size())
		{
			return "";
		}
		return Weapon->m_ammoTypes[Weapon->GetAmmoType()].c_str();
	}

	int GetAmmoMagSize(CScriptGameObject* Object)
	{
		CWeapon* Weapon = AsWeapon(Object);
		return Weapon != nullptr ? Weapon->GetAmmoMagSize() : 0;
	}

	void SetVisual(CScriptGameObject* Object, const char* Visual)
	{
		Object->object().cNameVisual_set(Visual);
	}

	const char* GetVisual(CScriptGameObject* Object)
	{
		return Object->object().cNameVisual().c_str();
	}

	bool BoneExist(CScriptGameObject* Object, const char* Bone)
	{
		IKinematics* Kinematics = Object->object().Visual() != nullptr ? Object->object().Visual()->dcast_PKinematics() : nullptr;
		return Kinematics != nullptr && Kinematics->LL_BoneID(Bone) != BI_NONE;
	}

	bool DefaultInvulnerable(CScriptGameObject* Object)
	{
		const shared_str& Section = Object->object().cNameSect();
		return pSettings->line_exist(Section, "invulnerable") && pSettings->r_bool(Section, "invulnerable");
	}

	const char* CharacterBio(CScriptGameObject* Object)
	{
		CCharacterInfo* Info = CharacterInfoOf(Object);
		if (Info == nullptr)
		{
			return "";
		}
		static shared_str Bio;
		Bio = Info->Bio();
		return Bio.c_str() != nullptr ? Bio.c_str() : "";
	}

	const char* GetIcon(CScriptGameObject* Object)
	{
		if (smart_cast<CBaseMonster*>(&Object->object()) != nullptr)
		{
			return pSettings->r_string(Object->object().cNameSect(), "icon");
		}
		CCharacterInfo* Info = CharacterInfoOf(Object);
		return Info != nullptr ? Info->IconName().c_str() : "";
	}

	void AnomalyDetectorEnable(CScriptGameObject* Object, bool Enabled)
	{
		if (CBaseMonster* Monster = smart_cast<CBaseMonster*>(&Object->object()))
		{
			if (Enabled)
			{
				Monster->anomaly_detector().activate();
			}
			else
			{
				Monster->anomaly_detector().deactivate();
			}
		}
	}

	CScriptGameObject* CurrentDetector(CScriptGameObject* Object)
	{
		return Object->active_detector();
	}

	SSafeBox& SafeBox(CScriptGameObject* Object)
	{
		return State().SafeBoxes[Object->ID()];
	}

	void SetStashAsSafe(CScriptGameObject* Object, bool Safe)
	{
		SafeBox(Object).Safe = Safe;
	}

	void SetSafeCode(CScriptGameObject* Object, const char* Code)
	{
		SafeBox(Object).Code = Code != nullptr ? Code : "";
	}

	void SetUnlockInfo(CScriptGameObject* Object, const char* Info)
	{
		SafeBox(Object).UnlockInfo = Info != nullptr ? Info : "";
	}

	const char* GetUnlockInfo(CScriptGameObject* Object)
	{
		auto It = State().SafeBoxes.find(Object->ID());
		return It != State().SafeBoxes.end() ? It->second.UnlockInfo.c_str() : "";
	}

	void OpenSafeBox(CScriptGameObject* Object)
	{
		CActor* Actor = AsActor(Object);
		CObject* Box = State().PendingSafe != ALife::_OBJECT_ID(-1) ? Level().Objects.net_Find(State().PendingSafe) : nullptr;
		CInventoryBox* InventoryBox = Box != nullptr ? Box->cast_inventory_box() : nullptr;
		State().PendingSafe = ALife::_OBJECT_ID(-1);
		if (Actor != nullptr && InventoryBox != nullptr && CurrentGameUI() != nullptr)
		{
			CurrentGameUI()->StartCarBody(Actor, InventoryBox);
		}
	}

	void TeleportEntityByID(CALifeSimulator* Simulator, ALife::_OBJECT_ID ID, Fvector& Position, u32 LevelVertexID, GameGraph::_GRAPH_ID GameVertexID)
	{
		Simulator->teleport_object(ID, GameVertexID, LevelVertexID, Position);
	}

	void TeleportEntity(CALifeSimulator* Simulator, CSE_Abstract* Object, Fvector& Position, u32 LevelVertexID, GameGraph::_GRAPH_ID GameVertexID)
	{
		if (Object != nullptr)
		{
			Simulator->teleport_object(Object->ID, GameVertexID, LevelVertexID, Position);
		}
	}

	void SetCustomData(CSE_Abstract* Object, const char* Data)
	{
		Object->m_ini_string = Data != nullptr ? Data : "";
		xr_delete(Object->m_ini_file);
	}

	void SetStartupAnimation(CSE_Abstract* Object, const char* Animation)
	{
		if (CSE_Visual* Visual = Object->visual())
		{
			Visual->startup_animation = Animation;
		}
	}

	u8 CreatureTeam(CSE_ALifeCreatureAbstract* Object)
	{
		return Object->s_team;
	}

	u8 CreatureSquad(CSE_ALifeCreatureAbstract* Object)
	{
		return Object->s_squad;
	}

	u8 CreatureGroup(CSE_ALifeCreatureAbstract* Object)
	{
		return Object->s_group;
	}

	bool CanUseSmartTerrain(CSE_ALifeMonsterAbstract*)
	{
		return true;
	}

	int ServerAmmoMagSize(CSE_ALifeItemWeapon* Object)
	{
		return pSettings->line_exist(Object->s_name, "ammo_mag_size") ? pSettings->r_s32(Object->s_name, "ammo_mag_size") : 0;
	}

	u8 GetSpaceRestrictorType(CSE_ALifeSpaceRestrictor* Object)
	{
		return Object->m_space_restrictor_type;
	}

	void SetSpaceRestrictorType(CSE_ALifeSpaceRestrictor* Object, u8 Type)
	{
		Object->m_space_restrictor_type = Type;
	}

	void SetEngineSound(CSE_ALifeHelicopter* Object, const char* Sound)
	{
		Object->engine_sound = Sound;
	}

	void SaveAllowed(bool Allowed)
	{
		State().SaveAllowed = Allowed;
	}

	void AiIgnoreActor(bool Ignore)
	{
#ifndef MASTER_GOLD
		psAI_Flags.set(aiIgnoreActor, Ignore);
#else
		(void)Ignore;
#endif
	}

	void MapHighlightSpot(u16 ID, const char* SpotType, bool Highlight)
	{
		if (CMapLocation* Location = Level().MapManager().GetMapLocation(SpotType, ID))
		{
			Location->HighlightSpot(Highlight, Fcolor().set(1.0f, 1.0f, 0.0f, 1.0f));
		}
	}

	const char* MapGetSpotHint(u16 ID, const char* SpotType)
	{
		CMapLocation* Location = Level().MapManager().GetMapLocation(SpotType, ID);
		return Location != nullptr ? Location->GetHint() : "";
	}

	u16 MapAddPositionSpotSer(Fvector Position, const char* LevelName, const char* SpotType, const char* Text)
	{
		CMapLocation* Location = Level().MapManager().AddUserLocation(SpotType, LevelName, Position);
		if (Location == nullptr)
		{
			return 0;
		}
		if (Text != nullptr && Text[0] != 0)
		{
			Location->SetHint(Text);
		}
		Location->SetSerializable(true);
		return Location->ObjectID();
	}

	xr_string LuaValueToString(const luabind::object& Value)
	{
		if (Value.type() == LUA_TNUMBER)
		{
			string64 Buffer;
			xr_sprintf(Buffer, "%f", luabind::object_cast<float>(Value));
			return Buffer;
		}
		if (Value.type() == LUA_TSTRING)
		{
			return luabind::object_cast<const char*>(Value);
		}
		return "";
	}

	template <typename Action>
	void ApplyTradeTable(CScriptGameObject* Object, Action Type, const luabind::object& Table)
	{
		CInventoryOwner* Owner = AsOwner(Object);
		if (Owner == nullptr)
		{
			return;
		}
		xr_string Text = "[lost_alpha_trade]\r\n";
		for (luabind::object::iterator It = Table.begin(); It != Table.end(); ++It)
		{
			luabind::object Key = It.key();
			if (Key.type() != LUA_TSTRING)
			{
				continue;
			}
			Text += luabind::object_cast<const char*>(Key);
			Text += " = ";
			Text += LuaValueToString(*It);
			Text += "\r\n";
		}
		IReader Reader(Text.data(), Text.size());
		CInifile Ini(&Reader);
		Owner->trade_parameters().process(Type, Ini, "lost_alpha_trade");
	}

	template <typename Action>
	void ApplyTradeFactors(CScriptGameObject* Object, Action Type, float FriendFactor, float EnemyFactor)
	{
		if (CInventoryOwner* Owner = AsOwner(Object))
		{
			Owner->trade_parameters().default_factors(Type, CTradeFactors(FriendFactor, EnemyFactor));
		}
	}

	template <typename Action>
	void TradeConditionOne(CScriptGameObject* Object, Action Type, const luabind::object& Table)
	{
		if (Table.type() == LUA_TTABLE)
		{
			ApplyTradeTable(Object, Type, Table);
		}
	}

	template <typename Action>
	void TradeConditionTwo(CScriptGameObject* Object, Action Type, const luabind::object& First, const luabind::object& Second)
	{
		CInventoryOwner* Owner = AsOwner(Object);
		if (Owner == nullptr)
		{
			return;
		}
		if (First.type() == LUA_TNUMBER && Second.type() == LUA_TNUMBER)
		{
			ApplyTradeFactors(Object, Type, luabind::object_cast<float>(First), luabind::object_cast<float>(Second));
			return;
		}
		if (First.type() == LUA_TUSERDATA && Second.type() == LUA_TSTRING)
		{
			CScriptIniFile* Ini = luabind::object_cast<CScriptIniFile*>(First);
			if (Ini != nullptr)
			{
				Owner->trade_parameters().process(Type, *Ini, luabind::object_cast<const char*>(Second));
			}
		}
	}

	void BuyConditionOne(CScriptGameObject* Object, const luabind::object& Table)
	{
		TradeConditionOne(Object, CTradeParameters::action_buy(0), Table);
	}

	void BuyConditionTwo(CScriptGameObject* Object, const luabind::object& First, const luabind::object& Second)
	{
		TradeConditionTwo(Object, CTradeParameters::action_buy(0), First, Second);
	}

	void SellConditionOne(CScriptGameObject* Object, const luabind::object& Table)
	{
		TradeConditionOne(Object, CTradeParameters::action_sell(0), Table);
	}

	void SellConditionTwo(CScriptGameObject* Object, const luabind::object& First, const luabind::object& Second)
	{
		TradeConditionTwo(Object, CTradeParameters::action_sell(0), First, Second);
	}

	u32 MapObjectSpotCount(u16 ID, const char* SpotType)
	{
		return Level().MapManager().HasMapLocation(SpotType, ID) ? 1 : 0;
	}

	void IgnoreBool(bool)
	{
	}

	const char* UserName()
	{
		return Core.UserName;
	}

	bool DeveloperMode()
	{
		return false;
	}

	bool IsInfoPortionValid(const char*)
	{
		return true;
	}

	xrTime ConvertTime(u32 Milliseconds)
	{
		return xrTime(ALife::_TIME_ID(Milliseconds));
	}

	int GetPressedKey()
	{
		return State().LastPressedKey;
	}

	int GetReleasedKey()
	{
		return State().LastReleasedKey;
	}

	float CarAddFuel(CCar* Car, float Amount)
	{
		return Car->AddFuelAmount(Amount);
	}

	void CarRemoveDamageParticles(CCar*)
	{
	}

	struct SDynamicPatrolPoint
	{
		shared_str Name;
		Fvector Position = {};
		u32 Flags = 0;
		u32 LevelVertexID = u32(-1);
		u32 GameVertexID = u32(-1);

		void SetName(const char* Value)
		{
			Name = Value;
		}

		void SetPosition(const Fvector& Value)
		{
			Position = Value;
		}

		void SetFlags(u32 Value)
		{
			Flags = Value;
		}

		void SetLevelVertexID(u32 Value)
		{
			LevelVertexID = Value;
		}

		void SetGameVertexID(u32 Value)
		{
			GameVertexID = Value;
		}
	};

	struct SDynamicPatrolPath
	{
		shared_str Name;
		xr_vector<SDynamicPatrolPoint> Points;
		xr_vector<std::pair<u32, u32>> Links;
		xr_vector<const SDynamicPatrolPoint*> Sources;

		SDynamicPatrolPath(const char* PathName) : Name(PathName)
		{
		}

		void AddPoint(const SDynamicPatrolPoint* Point)
		{
			Points.push_back(*Point);
			Sources.push_back(Point);
		}

		void AddLink(const SDynamicPatrolPoint* From, const SDynamicPatrolPoint* To)
		{
			auto Find = [this](const SDynamicPatrolPoint* Point)
			{
				for (u32 Index = 0; Index < Sources.size(); ++Index)
				{
					if (Sources[Index] == Point)
					{
						return Index;
					}
				}
				return u32(-1);
			};
			const u32 FromIndex = Find(From);
			const u32 ToIndex = Find(To);
			if (FromIndex != u32(-1) && ToIndex != u32(-1))
			{
				Links.emplace_back(FromIndex, ToIndex);
			}
		}
	};

	void AddPatrol(SDynamicPatrolPath* Path)
	{
		if (Path == nullptr || Path->Points.empty() || ai().get_level_graph() == nullptr)
		{
			return;
		}
		CPatrolPath* Patrol = new CPatrolPath(Path->Name);
		for (u32 Index = 0; Index < Path->Points.size(); ++Index)
		{
			const SDynamicPatrolPoint& Point = Path->Points[Index];
			Patrol->add_vertex(CPatrolPoint(ai().get_level_graph(), ai().get_cross_table(), ai().get_game_graph(), Patrol, Point.Position, Point.LevelVertexID, Point.Flags, Point.Name), Index);
		}
		for (const auto& Link : Path->Links)
		{
			Patrol->add_edge(Link.first, Link.second, 1.0f);
		}
		ai().patrol_paths_raw().add_path(Path->Name, Patrol);
	}

	bool IsNil(const luabind::object& Value)
	{
		return !Value.is_valid() || Value.type() == LUA_TNIL;
	}

	void AttachFromTable(lua_State* L, const char* Table, std::initializer_list<const char*> Classes, std::initializer_list<const char*> Names)
	{
		luabind::object Functions = luabind::get_globals(L)[Table];
		if (IsNil(Functions))
		{
			return;
		}
		for (const char* ClassName : Classes)
		{
			luabind::object Class = luabind::get_globals(L)[ClassName];
			if (IsNil(Class))
			{
				continue;
			}
			for (const char* Name : Names)
			{
				luabind::object Function = Functions[Name];
				Class[Name] = Function;
			}
		}
	}

	void AttachToServerClasses(lua_State* L, const char* Table, std::initializer_list<const char*> Names)
	{
		luabind::object Functions = luabind::get_globals(L)[Table];
		luabind::object Globals = luabind::get_globals(L);
		xr_vector<luabind::object> Classes;
		for (luabind::object::iterator It = Globals.begin(); It != Globals.end(); ++It)
		{
			luabind::object Key = It.key();
			if (Key.type() != LUA_TSTRING)
			{
				continue;
			}
			const xr_string ClassName = luabind::object_cast<const char*>(Key);
			if (ClassName.rfind("cse_", 0) != 0)
			{
				continue;
			}
			luabind::object Class = *It;
			if (Class.type() == LUA_TUSERDATA)
			{
				Classes.push_back(Class);
			}
		}
		for (luabind::object& Class : Classes)
		{
			for (const char* Name : Names)
			{
				luabind::object Function = Functions[Name];
				Class[Name] = Function;
			}
		}
	}
}

namespace LostAlpha
{
	float HitImmunityFactor()
	{
		return State().HitImmunity;
	}

	float PriceFactor()
	{
		return State().Price;
	}

	bool IsSaveAllowed()
	{
		return State().SaveAllowed;
	}

	bool TryOpenSafe(CInventoryBox* Box)
	{
		if (Box == nullptr)
		{
			return false;
		}
		auto It = State().SafeBoxes.find(Box->ID());
		if (It == State().SafeBoxes.end() || !It->second.Safe)
		{
			return false;
		}
		luabind::functor<void> StartLock;
		if (!ai().script_engine().functor("ui_lock.start_lock_ui", StartLock))
		{
			return false;
		}
		State().PendingSafe = Box->ID();
		StartLock(It->second.Code.c_str(), Box->lua_game_object());
		return true;
	}

	void OnKeyPressed(int Key)
	{
		State().LastPressedKey = Key;
	}

	void OnKeyReleased(int Key)
	{
		State().LastReleasedKey = Key;
	}
}

void ExportLostAlphaLayer(lua_State* L)
{
	using namespace luabind;

	State() = SLostAlphaState();

	module(L, "lost_alpha_game_object")
	[
		def("move_to_ruck", &MoveToRuck),
		def("move_to_slot", &MoveToSlot),
		def("remove_from_inventory", &RemoveFromInventory),
		def("deactivate_slot", &DeactivateSlot),
		def("is_weapon_hidden", &IsWeaponHidden),
		def("block_slots_and_inventory", &BlockSlotsAndInventory),
		def("object_on_belt_count", &BeltCount),
		def("object_on_belt", &BeltItemByIndex),
		def("object_on_belt", &BeltItemByName),
		def("inventory_box_foreach", &InventoryBoxForeach),
		def("get_portions_num", &GetPortionsNum),
		def("set_portions_num", &SetPortionsNum),
		def("set_torch_state", &SetTorchState),
		def("get_torch_state", &GetTorchState),
		def("set_torch_battery_status", &SetTorchBatteryStatus),
		def("get_icon_state", &GetIconState),
		def("set_icon_state", &SetIconState),
		def("set_actor_legs_visible", &SetActorLegsVisible),
		def("set_actor_walk_accel", &SetActorWalkAccel),
		def("set_actor_look_at_position", &SetActorLookAtPosition),
		def("set_actor_camera", &SetActorCamera),
		def("is_first_eye", &IsFirstEye),
		def("get_current_holder_id", &GetCurrentHolderID),
		def("get_actor_car", &GetActorCar),
		def("set_actor_walk_weight", &SetActorWalkWeight),
		def("set_actor_sprint_factor", &SetActorSprintFactor),
		def("set_actor_hit_immunity_factor", &SetActorHitImmunityFactor),
		def("set_actor_price_factor", &SetActorPriceFactor),
		def("set_actor_dispersion_factor", &SetActorDispersionFactor),
		def("set_actor_zoom_inert_factor", &SetActorZoomInertFactor),
		def("attach_addon", &AttachAddon),
		def("has_silencer_installed", &HasSilencerInstalled),
		def("has_scope_installed", &HasScopeInstalled),
		def("has_grenade_launcher_installed", &HasGrenadeLauncherInstalled),
		def("installed_scope_name", &InstalledScopeName),
		def("get_ammo_section", &GetAmmoSection),
		def("get_ammo_magsize", &GetAmmoMagSize),
		def("set_visual", &SetVisual),
		def("get_visual", &GetVisual),
		def("bone_exist", &BoneExist),
		def("default_invulnerable", &DefaultInvulnerable),
		def("character_bio", &CharacterBio),
		def("get_icon", &GetIcon),
		def("anomaly_detector_enable", &AnomalyDetectorEnable),
		def("current_detector", &CurrentDetector),
		def("set_stash_as_safe", &SetStashAsSafe),
		def("set_safe_code", &SetSafeCode),
		def("set_unlock_info", &SetUnlockInfo),
		def("get_unlock_info", &GetUnlockInfo),
		def("open_safe_box", &OpenSafeBox)
	];

	module(L, "lost_alpha_server_object")
	[
		def("set_custom_data", &SetCustomData),
		def("set_startup_animation", &SetStartupAnimation),
		def("g_team", &CreatureTeam),
		def("g_squad", &CreatureSquad),
		def("g_group", &CreatureGroup),
		def("can_use_smart_terrain", &CanUseSmartTerrain),
		def("get_ammo_magsize", &ServerAmmoMagSize),
		def("get_space_restrictor_type", &GetSpaceRestrictorType),
		def("set_space_restrictor_type", &SetSpaceRestrictorType),
		def("set_engine_sound", &SetEngineSound),
		def("teleport_entity", &TeleportEntityByID),
		def("teleport_entity", &TeleportEntity)
	];

	module(L, "lost_alpha_car")
	[
		def("AddFuel", &CarAddFuel),
		def("RemoveDamageParticles", &CarRemoveDamageParticles)
	];

	module(L)
	[
		class_<SDynamicPatrolPoint>("DynamicPatrolPoint")
			.def(constructor<>())
			.def("set_name", &SDynamicPatrolPoint::SetName)
			.def("set_position", &SDynamicPatrolPoint::SetPosition)
			.def("set_flags", &SDynamicPatrolPoint::SetFlags)
			.def("set_level_vertex_id", &SDynamicPatrolPoint::SetLevelVertexID)
			.def("set_game_vertex_id", &SDynamicPatrolPoint::SetGameVertexID),

		class_<SDynamicPatrolPath>("DynamicPatrolPath")
			.def(constructor<const char*>())
			.def("add_point", &SDynamicPatrolPath::AddPoint)
			.def("add_link", &SDynamicPatrolPath::AddLink),

		def("user_name", &UserName)
	];

	module(L, "level")
	[
		def("save_allowed", &SaveAllowed),
		def("ai_ignore_actor", &AiIgnoreActor),
		def("set_level_sound_enabled", &IgnoreBool),
		def("map_highlight_spot", &MapHighlightSpot),
		def("map_get_spot_hint", &MapGetSpotHint),
		def("map_add_position_spot_ser", &MapAddPositionSpotSer),
		def("enable_pda_downloads", &IgnoreBool),
		def("enable_pda_skills", &IgnoreBool),
		def("animation_holster", &IgnoreBool),
		def("animation_draw", &IgnoreBool),
		def("add_patrol", &AddPatrol)
	];

	if (pSettings->line_exist("lost_alpha_compat", "numeric_map_spot_count") && pSettings->r_bool("lost_alpha_compat", "numeric_map_spot_count"))
	{
		module(L, "lost_alpha_level")
		[
			def("map_has_object_spot", &MapObjectSpotCount)
		];
		luabind::object Source = get_globals(L)["lost_alpha_level"];
		luabind::object Target = get_globals(L)["level"];
		luabind::object Replacement = Source["map_has_object_spot"];
		Target["map_has_object_spot"] = Replacement;
	}

	if (pSettings->line_exist("lost_alpha_compat", "table_trade_conditions") && pSettings->r_bool("lost_alpha_compat", "table_trade_conditions"))
	{
		module(L, "lost_alpha_trade")
		[
			def("buy_condition", &BuyConditionOne),
			def("buy_condition", &BuyConditionTwo),
			def("sell_condition", &SellConditionOne),
			def("sell_condition", &SellConditionTwo)
		];
		AttachFromTable(L, "lost_alpha_trade", { "game_object" }, { "buy_condition", "sell_condition" });
	}

	module(L, "game")
	[
		def("developer_mode", &DeveloperMode),
		def("is_infoportion_valid", &IsInfoPortionValid),
		def("convert_time", &ConvertTime)
	];

	module(L, "keyboard")
	[
		def("get_pressed_key", &GetPressedKey),
		def("get_released_key", &GetReleasedKey)
	];

	luabind::object LevelTable = get_globals(L)["level"];
	if (!IsNil(LevelTable))
	{
		const std::pair<const char*, const char*> Aliases[] =
		{
			{ "get_past_wdesc", "get_past_weather" },
			{ "get_next_wdesc", "get_next_weather" },
			{ "set_past_wdesc", "set_past_weather" },
			{ "set_next_wdesc", "set_next_weather" },
			{ "enable_keyboard_input", "enable_input" },
			{ "disable_keyboard_input", "disable_input" }
		};
		for (const auto& [Alias, Source] : Aliases)
		{
			luabind::object Existing = LevelTable[Alias];
			if (IsNil(Existing))
			{
				luabind::object Function = LevelTable[Source];
				LevelTable[Alias] = Function;
			}
		}
	}

	AttachFromTable(L, "lost_alpha_game_object", { "game_object" },
	{
		"move_to_ruck", "move_to_slot", "remove_from_inventory", "deactivate_slot", "is_weapon_hidden", "block_slots_and_inventory",
		"object_on_belt_count", "object_on_belt", "inventory_box_foreach", "get_portions_num", "set_portions_num", "set_torch_state",
		"get_torch_state", "set_torch_battery_status", "get_icon_state", "set_icon_state", "set_actor_legs_visible", "set_actor_walk_accel",
		"set_actor_look_at_position", "set_actor_camera", "is_first_eye", "get_current_holder_id", "get_actor_car", "set_actor_walk_weight",
		"set_actor_sprint_factor", "set_actor_hit_immunity_factor", "set_actor_price_factor", "set_actor_dispersion_factor",
		"set_actor_zoom_inert_factor", "attach_addon", "has_silencer_installed", "has_scope_installed", "has_grenade_launcher_installed",
		"installed_scope_name", "get_ammo_section", "get_ammo_magsize", "set_visual", "get_visual", "bone_exist", "default_invulnerable",
		"character_bio", "get_icon", "anomaly_detector_enable", "current_detector", "set_stash_as_safe", "set_safe_code", "set_unlock_info",
		"get_unlock_info", "open_safe_box"
	});

	AttachToServerClasses(L, "lost_alpha_server_object",
	{
		"set_custom_data", "set_startup_animation", "g_team", "g_squad", "g_group", "can_use_smart_terrain", "get_ammo_magsize",
		"get_space_restrictor_type", "set_space_restrictor_type", "set_engine_sound"
	});

	AttachFromTable(L, "lost_alpha_server_object", { "alife_simulator" }, { "teleport_entity" });
	AttachFromTable(L, "lost_alpha_car", { "CCar" }, { "AddFuel", "RemoveDamageParticles" });

	luabind::object TaskTable = get_globals(L)["task"];
	if (!IsNil(TaskTable))
	{
		luabind::object Skipped = TaskTable["skipped"];
		if (IsNil(Skipped))
		{
			TaskTable["skipped"] = 3;
		}
	}

	luabind::object Callback = get_globals(L)["callback"];
	if (!IsNil(Callback))
	{
		const std::pair<const char*, int> Callbacks[] =
		{
			{ "on_move_to_slot", int(GameObject::eItemToSlot) },
			{ "on_move_to_belt", int(GameObject::eItemToBelt) },
			{ "on_move_to_ruck", int(GameObject::eItemToRuck) },
			{ "on_button_press", int(GameObject::eLostAlphaButtonPress) },
			{ "on_button_release", int(GameObject::eLostAlphaButtonRelease) },
			{ "on_button_hold", int(GameObject::eLostAlphaButtonHold) },
			{ "actor_hud_anim_ends", int(GameObject::eActorHudAnimationEnd) },
			{ "actor_hud_anim_starts", int(GameObject::eDummy) },
			{ "actor_sleep", int(GameObject::eDummy) }
		};
		for (const auto& [Name, Value] : Callbacks)
		{
			Callback[Name] = Value;
		}
	}
}
