////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_switch_manager.cpp
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator switch manager
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include <atomic>
#include "alife_switch_manager.h"
#include "xrServer_Objects_ALife.h"
#include "alife_graph_registry.h"
#include "alife_object_registry.h"
#include "alife_schedule_registry.h"
#include "../game_level_cross_table.h"
#include "xrServer.h"
#include "ai_space.h"
#include "level_graph.h"
#include "../xrScripts/script_engine.h"

#include "Level.h"
#include "../xrNetServer/NET_Shared.h"
#include "../xrCore/xrAddons.h"
#include <cstring>

using namespace ALife;

struct remove_non_savable_predicate {
	xrServer			*m_server;

	IC		 remove_non_savable_predicate(xrServer *server)
	{
		VERIFY			(server);
		m_server		= server;
	}

	IC	bool operator()	(const ALife::_OBJECT_ID &id) const
	{
		CSE_Abstract	*object = m_server->game->get_entity_from_eid(id);
		VERIFY			(object);
		CSE_ALifeObject	*alife_object = object->cast_alife_object();
		VERIFY			(alife_object);
		return			(!alife_object->can_save());
	}
};

CALifeSwitchManager::~CALifeSwitchManager	()
{
}

void CALifeSwitchManager::add_online(CSE_ALifeDynamicObject *object, bool update_registries, ALife::_OBJECT_ID SquadHint)
{
	PROF_EVENT("ALife/add_online")
	if (IsAwaitingOfflineRemoval(object->ID))
	{
		// Direct callers can request online while the previous client instance still exists.
		const auto* Member = object->cast_monster_abstract();
		const auto GroupId = SquadHint != ALife::INVALID_OBJECT_ID ? SquadHint :
			(Member ? Member->m_group_id : ALife::INVALID_OBJECT_ID);
		object->m_bOnline = false;
		objects().QueueDeferredOnline(object->ID, GroupId);
		return;
	}
#ifdef IXRAY_PROFILER_TRACY
	if (object->s_name.size() != 0)
	{
		ZoneText(*object->s_name, object->s_name.size());
	}
#endif
	VERIFY							((ai().game_graph().vertex(object->m_tGraphID)->level_id() == graph().level().level_id()));

	// Group registration may know the squad before m_group_id is assigned.
	if (ObserveSquadClientSpawns && SquadHint == ALife::INVALID_OBJECT_ID)
	{
		if (const auto* Member = object->cast_monster_abstract())
		{
			SquadHint = Member->m_group_id;
		}
	}
	const auto PreviousEmitter = EmittingSquadMember;
	EmittingSquadMember = ALife::INVALID_OBJECT_ID;
	const xr_scope_exit SealPackage([this, PreviousEmitter]
	{
		SealSquadClientSpawn(EmittingSquadMember);
		EmittingSquadMember = PreviousEmitter;
	});
	if (ObserveSquadClientSpawns && SquadHint != ALife::INVALID_OBJECT_ID)
	{
		EmittingSquadMember = object->ID;
		BeginSquadClientSpawn(SquadHint, EmittingSquadMember);
	}

	object->m_bOnline				= true;

	NET_Packet						tNetPacket;
	CSE_Abstract					*l_tpAbstract = smart_cast<CSE_Abstract*>(object);
	server().entity_Destroy			(l_tpAbstract);
	object->s_flags.bor				(M_SPAWN_UPDATE);
	ClientID						clientID;
	clientID.set					(server().GetServerClient() ? server().GetServerClient()->ID.value() : 0);
	server().Process_spawn			(tNetPacket,clientID,false,l_tpAbstract);
#ifdef IXRAY_PROFILER_TRACY
	ZoneValue(object->ID);
#endif
	object->s_flags.band				(u16(-1) ^ M_SPAWN_UPDATE);
	//R_ASSERT3						(!object->used_ai_locations() || ai().level_graph().valid_vertex_id(object->m_tNodeID),"Invalid vertex for object ",object->name_replace());

#ifdef DEBUG
	if (psAI_Flags.test(aiALife))
		Msg							("[LSS] Spawning object [%s][%s][%d]",object->name_replace(),*object->s_name,object->ID);
#endif

	object->add_online				(update_registries);
}

void CALifeSwitchManager::remove_online(CSE_ALifeDynamicObject *object, bool update_registries)
{
	PROF_EVENT("ALife/remove_online");
#ifdef IXRAY_PROFILER_TRACY
	if (object->s_name.size() != 0)
	{
		ZoneText(*object->s_name, object->s_name.size());
	}
	ZoneValue(object->ID);
#endif
	SquadClientSpawns.erase(object->ID);
	FailedSquadClientSpawns.erase(object->ID);
	SquadMembersAwaitingPacketDrain.erase(object->ID);
	object->m_bOnline			= false;
	
	m_saved_chidren				= object->children;
	CSE_ALifeTraderAbstract		*inventory_owner = object->cast_trader_abstract();
	if (inventory_owner) {
		m_saved_chidren.erase	(
			std::remove_if(
				m_saved_chidren.begin(),
				m_saved_chidren.end(),
				remove_non_savable_predicate(&server())
			),
			m_saved_chidren.end()
		);
	}

	server().Perform_destroy	(object,net_flags(true,true));
	VERIFY						(object->children.empty());

	_OBJECT_ID					object_id = object->ID;
	object->ID					= server().PerformIDgen(object_id);

#ifdef DEBUG
	if (psAI_Flags.test(aiALife))
		Msg						("[LSS] Destroying object [%s][%s][%d]",object->name_replace(),*object->s_name,object->ID);
#endif

	object->add_offline			(m_saved_chidren,update_registries);
}

static bool ShouldPaceOnlineTransition(CSE_ALifeDynamicObject& Object)
{
	if (!IsGameTypeSingle() || !psNET_direct_connect || !g_pGameLevel || !g_pGameLevel->bReady ||
		!Level().game_configured || Device.IsEditorMode() || Level().IsDemoPlay() ||
		Device.dwPrecacheFrame || !g_loading_events.empty() || load_screen_renderer.IsActive() ||
		Object.ID_Parent != ALife::INVALID_OBJECT_ID)
	{
		return false;
	}

	if (Object.cast_online_offline_group() || Object.cast_group_abstract())
	{
		return true;
	}

	const auto* Creature = Object.cast_monster_abstract();
	return Creature && Creature->m_group_id == ALife::INVALID_OBJECT_ID;
}

static bool HasScriptedSquadValue(const char* Section, const char* Key)
{
	const char* Value = READ_IF_EXISTS(pSettings, r_string, Section, Key, nullptr);
	return Value && *Value && xr_strcmp(Value, "nil") != 0 && xr_strcmp(Value, "none") != 0;
}

static bool SupportsQuestSquadStaging()
{
	if (!GAddonsManager || !IsGameTypeSingle() || !psNET_direct_connect)
	{
		return false;
	}

	bool HasSgm = false;
	for (const auto& Addon : GAddonsManager->Addons)
	{
		const char* Name = Addon.AddonName.c_str();
		if (xr_strcmp(Name, "sgm") == 0)
		{
			HasSgm = true;
		}
		else if (xr_strcmp(Name, "stcop") != 0 && xr_strcmp(Name, "ixr-backpack") != 0 &&
			xr_strcmp(Name, "paradox") != 0 && xr_strcmp(Name, "anomaly-levels") != 0 &&
			xr_strcmp(Name, "cgim2") != 0)
		{
			return false;
		}
	}
	return HasSgm;
}

bool CALifeSwitchManager::SetQuestSquadStagingEnabled(bool Enabled)
{
	QuestSquadStagingEnabled = Enabled && SupportsQuestSquadStaging();
	QuestSquadOfflineStagingEnabled &= QuestSquadStagingEnabled;
	ObserveSquadClientSpawns |= QuestSquadStagingEnabled;
	return QuestSquadStagingEnabled;
}

bool CALifeSwitchManager::ShouldDeferGroupMembers(CSE_ALifeDynamicObject& Group) const
{
	return Group.ID == DeferredOnlinePermit && CanStageQuestSquad(Group);
}

bool CALifeSwitchManager::CanStageQuestSquad(CSE_ALifeDynamicObject& Group) const
{
	if (Group.m_story_id != INVALID_STORY_ID ||
		Group.m_spawn_story_id != INVALID_SPAWN_STORY_ID ||
		(Group.m_ini_string.size() && Group.spawn_ini().section_exist("story_object")))
	{
		return false;
	}

	const char* Section = *Group.s_name;
	const char* Target = READ_IF_EXISTS(pSettings, r_string, Section, "target_smart", nullptr);
	const bool SupportsQuestReadiness = QuestSquadStagingEnabled && Group.cast_online_offline_group();
	const bool ScriptedRoute = Target && std::strpbrk(Target, SupportsQuestReadiness ? "{%" : "{%:");
	return (SupportsQuestReadiness || !HasScriptedSquadValue(Section, "story_id")) && !ScriptedRoute &&
		!HasScriptedSquadValue(Section, "on_death") &&
		!HasScriptedSquadValue(Section, "on_member_death");
}

bool CALifeSwitchManager::SetQuestSquadOfflineStagingEnabled(bool Enabled)
{
	QuestSquadOfflineStagingEnabled = Enabled && QuestSquadStagingEnabled &&
		std::strstr(Core.Params, "-noalifeofflinepacing") == nullptr;
	return QuestSquadOfflineStagingEnabled;
}

CALifeSwitchManager::SquadOfflineDecision CALifeSwitchManager::GetSquadOfflineDecision(
	CSE_ALifeOnlineOfflineGroup& Squad)
{
	if (Squad.squad_members().empty() || !Squad.can_switch_offline())
	{
		return SquadOfflineDecision::StayOnline;
	}
	if (!Squad.can_switch_online())
	{
		return SquadOfflineDecision::Immediate;
	}

	const auto& ActorPosition = graph().actor()->o_Position;
	for (const auto& Entry : Squad.squad_members())
	{
		const auto* Member = Entry.second;
		VERIFY3(Member->g_Alive(), "Dead member in online squad", Member->name_replace());
		VERIFY3(Member->can_switch_offline() && Member->can_switch_online(),
			"Incompatible switch flags on squad member", Member->name_replace());
		if (ActorPosition.distance_to(Member->o_Position) <= offline_distance())
		{
			return SquadOfflineDecision::StayOnline;
		}
	}
	return SquadOfflineDecision::Distance;
}

void CALifeSwitchManager::ConsiderSquadOffline(CSE_ALifeOnlineOfflineGroup& Squad)
{
	const auto Decision = GetSquadOfflineDecision(Squad);
	if (Decision == SquadOfflineDecision::StayOnline)
	{
		CancelDeferredOffline(Squad.ID, true);
		return;
	}

	if (Decision == SquadOfflineDecision::Immediate || !QuestSquadOfflineStagingEnabled ||
		!ShouldPaceOnlineTransition(Squad) || !CanStageQuestSquad(Squad))
	{
		switch_offline(&Squad);
		return;
	}

	if (!DeferredOfflineById.contains(Squad.ID))
	{
		OBJECT_VECTOR OnlineMembers;
		const auto Roster = CheckOfflineRoster(Squad, OnlineMembers);
		if (Roster == OfflineRosterState::Changed)
		{
			return;
		}
		if (Roster == OfflineRosterState::Protected || OnlineMembers.empty())
		{
			switch_offline(&Squad);
			return;
		}
		const auto Position = DeferredOfflineSquads.insert(DeferredOfflineSquads.end(), {Squad.ID, &Squad, {}});
		DeferredOfflineById.emplace(Squad.ID, Position);
	}
}

CALifeSwitchManager::OfflineRosterState CALifeSwitchManager::CheckOfflineRoster(
	CSE_ALifeOnlineOfflineGroup& Squad, OBJECT_VECTOR& OnlineMembers) const
{
	const auto Id = Squad.ID;
	OnlineMembers.reserve(Squad.squad_members().size());
	bool AwaitingSpawn = false;
	for (const auto& [MemberId, Member] : Squad.squad_members())
	{
		if (!Member->m_bOnline)
		{
			continue;
		}
		if (!Member->g_Alive() || Member->ID_Parent != ALife::INVALID_OBJECT_ID)
		{
			return OfflineRosterState::Protected;
		}
		OnlineMembers.push_back(MemberId);
		if (SquadClientSpawns.contains(MemberId) || SquadMembersAwaitingPacketDrain.contains(MemberId))
		{
			AwaitingSpawn = true;
			continue;
		}
		if (GetMemberClientMaterialization(Id, *Member) != ESquadClientState::Ready)
		{
			return OfflineRosterState::Protected;
		}
	}
	if (AwaitingSpawn || OnlineMembers.empty())
	{
		return AwaitingSpawn ? OfflineRosterState::AwaitingSpawn : OfflineRosterState::Ready;
	}

	luabind::functor<void> SendEvent;
	auto& Script = ai().script_engine();
	if (!Script.functor("SendScriptCallback", SendEvent))
	{
		return OfflineRosterState::Protected;
	}
	auto Members = luabind::newtable(Script.lua());
	for (size_t Index = 0; Index < OnlineMembers.size(); ++Index)
	{
		Members[Index + 1] = OnlineMembers[Index];
	}
	auto Policy = luabind::newtable(Script.lua());
	Policy["allowed"] = false;
	SendEvent("squad_can_stage_offline", Members, Policy);

	// Script callbacks are synchronous. Resolve the squad and recheck membership before using the snapshot.
	const auto* Current = objects().object(Id, true);
	if (Current != &Squad || !Current->m_bOnline)
	{
		return OfflineRosterState::Changed;
	}
	auto Expected = OnlineMembers.begin();
	for (const auto& [MemberId, Member] : Squad.squad_members())
	{
		if (Member->m_bOnline)
		{
			if (Expected == OnlineMembers.end() || *Expected++ != MemberId || !Member->g_Alive() ||
				Member->ID_Parent != ALife::INVALID_OBJECT_ID)
			{
				return OfflineRosterState::Changed;
			}
		}
	}
	if (Expected != OnlineMembers.end())
	{
		return OfflineRosterState::Changed;
	}
	const luabind::object Allowed = Policy["allowed"];
	return luabind::object_cast_nothrow<bool>(Allowed).value_or(false) ?
		OfflineRosterState::Ready : OfflineRosterState::Protected;
}

void CALifeSwitchManager::CancelDeferredOffline(ALife::_OBJECT_ID SquadId, bool RestoreOnlineMembers)
{
	const auto Entry = DeferredOfflineById.find(SquadId);
	if (Entry == DeferredOfflineById.end())
	{
		return;
	}

	const auto Position = Entry->second;
	auto* SquadObject = RestoreOnlineMembers && !Position->RetiredMembers.empty() ?
		objects().object(SquadId, true) : nullptr;
	auto* Squad = SquadObject ? SquadObject->cast_online_offline_group() : nullptr;
	if (Squad && Squad == Position->Instance && Squad->m_bOnline)
	{
		for (const auto Id : Position->RetiredMembers)
		{
			const auto* Member = Squad->member(Id, true);
			if (Member && Member->g_Alive() && Member->m_group_id == SquadId && !Member->m_bOnline)
			{
				objects().QueueDeferredOnline(Id, SquadId);
			}
		}
	}
	DeferredOfflineById.erase(Entry);
	DeferredOfflineSquads.erase(Position);
}

void CALifeSwitchManager::OnOfflineSquadMemberUnregistered(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId)
{
	if (const auto Entry = DeferredOfflineById.find(SquadId); Entry != DeferredOfflineById.end())
	{
		std::erase(Entry->second->RetiredMembers, MemberId);
	}
}

void CALifeSwitchManager::CollectOfflineClientObjects(ALife::_OBJECT_ID ObjectId, OBJECT_VECTOR& Result) const
{
	const auto* Object = server().ID_to_entity(ObjectId);
	if (!Object)
	{
		return;
	}
	Result.push_back(ObjectId);
	for (const auto Child : Object->children)
	{
		CollectOfflineClientObjects(Child, Result);
	}
}

bool CALifeSwitchManager::IsAwaitingOfflineRemoval(ALife::_OBJECT_ID ObjectId) const
{
	return HasDeferredOfflineClientRemoval() && server().HasOfflineRemovalId(ObjectId);
}

bool CALifeSwitchManager::HasDeferredOfflineClientRemoval() const
{
	return !PendingOfflineRemoval.Objects.empty();
}

void CALifeSwitchManager::CompleteDeferredOfflineClientRemoval()
{
	if (!HasDeferredOfflineClientRemoval() || Device.dwFrame == PendingOfflineRemoval.Frame ||
		std::any_of(PendingOfflineRemoval.Objects.begin(), PendingOfflineRemoval.Objects.end(),
			[](const auto Id) { return Level().Objects.net_Find(Id) != nullptr; }))
	{
		return;
	}

	PROF_EVENT("ALife/CompleteDeferredOffline");
#ifdef IXRAY_PROFILER_TRACY
	string128 Details;
	xr_sprintf(Details, "squad=%u member=%u objects=%u dispatch=%u", u32(PendingOfflineRemoval.SquadId),
		u32(PendingOfflineRemoval.MemberId), u32(PendingOfflineRemoval.Objects.size()), PendingOfflineRemoval.Frame);
	ZoneText(Details, xr_strlen(Details));
	ZoneValue(PendingOfflineRemoval.MemberId);
#endif
	server().ReleaseOfflineRemovalIds();
	PendingOfflineRemoval.Objects.clear();
	PendingOfflineRemoval.SquadId = ALife::INVALID_OBJECT_ID;
	PendingOfflineRemoval.MemberId = ALife::INVALID_OBJECT_ID;
}

void CALifeSwitchManager::ResetDeferredOfflineTransitions()
{
	DeferredOfflineById.clear();
	DeferredOfflineSquads.clear();
	if (HasDeferredOfflineClientRemoval())
	{
		server().ReleaseOfflineRemovalIds();
	}
	PendingOfflineRemoval = {};
	LastDeferredOfflineFrame = u32(-1);
	EmittingSquadMember = ALife::INVALID_OBJECT_ID;
	ObserveSquadClientSpawns = false;
	ConnectingSquadClientSpawns = false;
	ConnectingSquadMembers.clear();
	ConnectingSquadPartOwners.clear();
	ConnectingLegacySquads.clear();
	SquadClientSpawns.clear();
	SquadClientSpawnPackets.clear();
	SquadMembersAwaitingPacketDrain.clear();
	FailedSquadClientSpawns.clear();
}

void CALifeSwitchManager::DrainDeferredOffline()
{
	if (HasDeferredOfflineClientRemoval() || LastDeferredOfflineFrame == Device.dwFrame)
	{
		return;
	}

	OBJECT_VECTOR OnlineMembers;
	// Bound the pass even when every queued squad is waiting for client construction.
	for (size_t Remaining = DeferredOfflineSquads.size(); Remaining && !DeferredOfflineSquads.empty(); --Remaining)
	{
		const auto Position = DeferredOfflineSquads.begin();
		const auto Id = Position->Id;
		DeferredOfflineSquads.splice(DeferredOfflineSquads.end(), DeferredOfflineSquads, Position);
		auto* Object = objects().object(Id, true);
		auto* Squad = Object ? Object->cast_online_offline_group() : nullptr;
		if (!Squad || Squad != Position->Instance || !Squad->m_bOnline ||
			graph().level().object(Id, true) != Object || !synchronize_location(Object))
		{
			CancelDeferredOffline(Id, true);
			continue;
		}

		const auto Decision = GetSquadOfflineDecision(*Squad);
		if (Decision == SquadOfflineDecision::StayOnline)
		{
			CancelDeferredOffline(Id, true);
			continue;
		}
		if (Decision == SquadOfflineDecision::Immediate || !QuestSquadOfflineStagingEnabled ||
			!ShouldPaceOnlineTransition(*Squad) || !CanStageQuestSquad(*Squad))
		{
			switch_offline(Squad);
			return;
		}

		OnlineMembers.clear();
		const auto Roster = CheckOfflineRoster(*Squad, OnlineMembers);
		const auto Job = DeferredOfflineById.find(Id);
		if (Roster == OfflineRosterState::Changed || Roster == OfflineRosterState::AwaitingSpawn ||
			Job == DeferredOfflineById.end() || Job->second->Instance != Squad)
		{
			continue;
		}
		if (Roster == OfflineRosterState::Protected || OnlineMembers.empty())
		{
			switch_offline(Squad);
			return;
		}

		// Keep the first online member as the squad's location anchor.
		const auto MemberId = OnlineMembers.back();
		auto* Member = Squad->member(MemberId, false);
		PendingOfflineRemoval.SquadId = Id;
		PendingOfflineRemoval.MemberId = MemberId;
		PendingOfflineRemoval.Frame = Device.dwFrame;
		CollectOfflineClientObjects(MemberId, PendingOfflineRemoval.Objects);
		if (PendingOfflineRemoval.Objects.empty())
		{
			PendingOfflineRemoval = {};
			switch_offline(Squad);
			return;
		}
		for (const auto OfflineId : PendingOfflineRemoval.Objects)
		{
			server().HoldOfflineRemovalId(OfflineId);
		}
		LastDeferredOfflineFrame = Device.dwFrame;

		PROF_EVENT("ALife/DrainDeferredOffline");
#ifdef IXRAY_PROFILER_TRACY
		string128 Details;
		xr_sprintf(Details, "squad=%u member=%u objects=%u", u32(Id), u32(MemberId), u32(PendingOfflineRemoval.Objects.size()));
		ZoneText(Details, xr_strlen(Details));
		ZoneValue(MemberId);
#endif
		if (OnlineMembers.size() == 1)
		{
			switch_offline(Squad);
		}
		else
		{
			Job->second->RetiredMembers.push_back(MemberId);
			Member->clear_client_data();
			remove_online(Member, false);
		}
		return;
	}
}

static u64 NextSquadClientSpawnToken()
{
	// A level can still hold an old packet when the ALife simulator is recreated.
	static std::atomic<u64> Serial = 0;
	return Serial.fetch_add(1, std::memory_order_relaxed) + 1;
}

void CALifeSwitchManager::BeginSquadClientSpawn(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId)
{
	FailedSquadClientSpawns.erase(MemberId);
	SquadMembersAwaitingPacketDrain.erase(MemberId);
	SquadClientSpawns.insert_or_assign(MemberId, SquadClientSpawn{SquadId, NextSquadClientSpawnToken()});
}

void CALifeSwitchManager::SealSquadClientSpawn(ALife::_OBJECT_ID MemberId)
{
	if (MemberId == ALife::INVALID_OBJECT_ID)
	{
		return;
	}
	if (const auto Entry = SquadClientSpawns.find(MemberId); Entry != SquadClientSpawns.end())
	{
		Entry->second.Sealed = true;
		FinishSquadClientSpawn(MemberId);
	}
}

void CALifeSwitchManager::FinishSquadClientSpawn(ALife::_OBJECT_ID MemberId)
{
	const auto Entry = SquadClientSpawns.find(MemberId);
	if (Entry == SquadClientSpawns.end() || !Entry->second.Sealed || Entry->second.PacketCount)
	{
		return;
	}
	const auto Spawn = Entry->second;
	SquadClientSpawns.erase(Entry);
	if (Spawn.Failed || !Spawn.HasOwner)
	{
		FailedSquadClientSpawns.insert_or_assign(MemberId, Spawn.SquadId);
		if (!Spawn.HasOwner && !Spawn.Failed)
		{
			Msg("! Squad client spawn missing owner emission: squad %u, member %u", u32(Spawn.SquadId), u32(MemberId));
		}
		return;
	}
	SquadMembersAwaitingPacketDrain.insert_or_assign(MemberId, Spawn.SquadId);
}

void CALifeSwitchManager::PrepareSquadClientSpawnTracking()
{
	ObserveSquadClientSpawns = SupportsQuestSquadStaging();
}

void CALifeSwitchManager::BeginConnectedSquadClientSpawns()
{
	ConnectingSquadClientSpawns = ObserveSquadClientSpawns;
	if (ConnectingSquadClientSpawns)
	{
		// Legacy groups keep membership only on the group, not on each creature.
		for (const auto& [Id, Object] : graph().level().objects())
		{
			if (const auto* Legacy = Object->cast_group_abstract(); Legacy && Object->m_bOnline)
			{
				for (const auto MemberId : Legacy->m_tpMembers)
				{
					ConnectingLegacySquads.try_emplace(MemberId, Id);
				}
			}
		}
	}
}

void CALifeSwitchManager::EndConnectedSquadClientSpawns()
{
	ConnectingSquadClientSpawns = false;
	for (const auto MemberId : ConnectingSquadMembers)
	{
		SealSquadClientSpawn(MemberId);
	}
	ConnectingSquadMembers.clear();
	ConnectingSquadPartOwners.clear();
	ConnectingLegacySquads.clear();
}

u64 CALifeSwitchManager::RecordSquadClientSpawnPacket(CSE_Abstract& Object)
{
	const bool IsOwner = Object.ID_Parent == ALife::INVALID_OBJECT_ID;
	auto MemberId = EmittingSquadMember;
	if (MemberId == ALife::INVALID_OBJECT_ID)
	{
		if (!ConnectingSquadClientSpawns)
		{
			return 0;
		}
		// Connection replication already sends ancestors before descendants.
		if (IsOwner)
		{
			auto SquadId = ALife::INVALID_OBJECT_ID;
			if (auto* Member = smart_cast<CSE_ALifeMonsterAbstract*>(&Object);
				Member && Member->m_group_id != ALife::INVALID_OBJECT_ID)
			{
				auto* Group = objects().object(Member->m_group_id, true);
				auto* Squad = Group ? Group->cast_online_offline_group() : nullptr;
				if (Squad && Squad->member(Member->ID, true) == Member)
				{
					SquadId = Squad->ID;
				}
			}
			else if (const auto Legacy = ConnectingLegacySquads.find(Object.ID); Legacy != ConnectingLegacySquads.end())
			{
				SquadId = Legacy->second;
			}
			if (SquadId == ALife::INVALID_OBJECT_ID)
			{
				return 0;
			}
			MemberId = Object.ID;
			BeginSquadClientSpawn(SquadId, MemberId);
			ConnectingSquadMembers.push_back(MemberId);
		}
		else
		{
			const auto Parent = ConnectingSquadPartOwners.find(Object.ID_Parent);
			if (Parent == ConnectingSquadPartOwners.end())
			{
				return 0;
			}
			MemberId = Parent->second;
		}
		ConnectingSquadPartOwners.insert_or_assign(Object.ID, MemberId);
	}
	else if ((IsOwner ? Object.ID : Object.ID_Parent) != MemberId)
	{
		return 0;
	}

	const auto Spawn = SquadClientSpawns.find(MemberId);
	if (Spawn == SquadClientSpawns.end())
	{
		return 0;
	}
	Spawn->second.HasOwner |= IsOwner;
	return AddSquadClientSpawnPacket(Spawn->second, MemberId, Object);
}

u64 CALifeSwitchManager::AddSquadClientSpawnPacket(SquadClientSpawn& Batch, ALife::_OBJECT_ID MemberId,
	const CSE_Abstract& Object)
{
	++Batch.PacketCount;
	const auto Token = NextSquadClientSpawnToken();
	SquadClientSpawnPackets.emplace(Token, SquadClientSpawnPacket{Batch.Generation, MemberId, Object.ID, Object.ID_Parent});
	return Token;
}

u64 CALifeSwitchManager::RecordSquadClientSpawnChild(u64 ParentToken, const CSE_Abstract& Object)
{
	const auto Packet = SquadClientSpawnPackets.find(ParentToken);
	if (Packet == SquadClientSpawnPackets.end() || Packet->second.ObjectId != Object.ID_Parent)
	{
		return 0;
	}
	const auto MemberId = Packet->second.MemberId;
	const auto Spawn = SquadClientSpawns.find(MemberId);
	if (Spawn == SquadClientSpawns.end() || Spawn->second.Generation != Packet->second.Generation)
	{
		return 0;
	}
	return AddSquadClientSpawnPacket(Spawn->second, MemberId, Object);
}

bool CALifeSwitchManager::IsCurrentSquadClientSpawnPacket(u64 Token) const
{
	const auto Packet = SquadClientSpawnPackets.find(Token);
	if (Packet == SquadClientSpawnPackets.end())
	{
		return false;
	}
	const auto Spawn = SquadClientSpawns.find(Packet->second.MemberId);
	return Spawn != SquadClientSpawns.end() && Spawn->second.Generation == Packet->second.Generation;
}

void CALifeSwitchManager::AdoptSquadClientSpawn(ALife::_OBJECT_ID MemberId, ALife::_OBJECT_ID SquadId)
{
	if (!ObserveSquadClientSpawns)
	{
		return;
	}
	if (const auto Entry = SquadClientSpawns.find(MemberId); Entry != SquadClientSpawns.end())
	{
		Entry->second.SquadId = SquadId;
	}
	if (const auto Entry = FailedSquadClientSpawns.find(MemberId); Entry != FailedSquadClientSpawns.end())
	{
		Entry->second = SquadId;
	}
	if (const auto Entry = SquadMembersAwaitingPacketDrain.find(MemberId); Entry != SquadMembersAwaitingPacketDrain.end())
	{
		Entry->second = SquadId;
	}
}

ESquadClientState CALifeSwitchManager::GetMemberClientMaterialization(ALife::_OBJECT_ID SquadId, const CSE_ALifeDynamicObject& Member) const
{
	if (PendingOfflineRemoval.MemberId == Member.ID)
	{
		return ESquadClientState::Pending;
	}
	const auto Failure = FailedSquadClientSpawns.find(Member.ID);
	if (objects().HasDeferredOnline(Member.ID) || SquadClientSpawns.contains(Member.ID) ||
		SquadMembersAwaitingPacketDrain.contains(Member.ID) ||
		(Member.m_bOnline && Failure != FailedSquadClientSpawns.end() && Failure->second == SquadId))
	{
		return ESquadClientState::Pending;
	}

	const auto* Client = Level().Objects.net_Find(Member.ID);
	return Member.m_bOnline && Client && !Client->getDestroy()
		? ESquadClientState::Ready : ESquadClientState::Offline;
}

ESquadClientState CALifeSwitchManager::GetSquadClientState(ALife::_OBJECT_ID SquadId) const
{
	if (!initialized() || SquadId == ALife::INVALID_OBJECT_ID)
	{
		return ESquadClientState::Missing;
	}

	auto* Group = objects().object(SquadId, true);
	auto* Squad = Group ? Group->cast_online_offline_group() : nullptr;
	auto* Legacy = Group ? Group->cast_group_abstract() : nullptr;
	if (!Squad && !Legacy)
	{
		return ESquadClientState::Missing;
	}

	if (!g_pGameLevel || !g_pGameLevel->bReady || !Level().game_configured ||
		graph().level().object(SquadId, true) != Group)
	{
		return ESquadClientState::Offline;
	}

	const auto Departure = DeferredOfflineById.find(SquadId);
	if (objects().HasDeferredOnline(SquadId) || PendingOfflineRemoval.SquadId == SquadId ||
		(Departure != DeferredOfflineById.end() && !Departure->second->RetiredMembers.empty()))
	{
		return ESquadClientState::Pending;
	}

	if (!Group->m_bOnline)
	{
		return ESquadClientState::Offline;
	}

	bool HasLivingMembers = false;
	bool AllLivingMembersReady = true;
	const auto HasPendingClient = [&](const CSE_ALifeDynamicObject& Member)
	{
		HasLivingMembers = true;
		const auto State = GetMemberClientMaterialization(SquadId, Member);
		AllLivingMembersReady &= State == ESquadClientState::Ready;
		return State == ESquadClientState::Pending;
	};

	if (Squad)
	{
		for (const auto& Member : Squad->squad_members())
		{
			if (Member.second->g_Alive() && HasPendingClient(*Member.second))
			{
				return ESquadClientState::Pending;
			}
		}
	}
	else
	{
		for (const auto Id : Legacy->m_tpMembers)
		{
			auto* Member = objects().object(Id, true);
			const auto* Creature = Member ? Member->cast_creature_abstract() : nullptr;
			if (Creature && Creature->g_Alive() && HasPendingClient(*Member))
			{
				return ESquadClientState::Pending;
			}
		}
	}

	return HasLivingMembers && AllLivingMembersReady ? ESquadClientState::Ready : ESquadClientState::Offline;
}

ESquadClientState CALifeSwitchManager::GetSquadClientMemberState(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId) const
{
	if (!initialized() || SquadId == ALife::INVALID_OBJECT_ID || MemberId == ALife::INVALID_OBJECT_ID)
	{
		return ESquadClientState::Missing;
	}

	auto* Group = objects().object(SquadId, true);
	if (!Group)
	{
		return ESquadClientState::Missing;
	}

	const CSE_ALifeCreatureAbstract* Member = nullptr;
	if (auto* Squad = Group->cast_online_offline_group())
	{
		const auto* SquadMember = Squad->member(MemberId, true);
		if (SquadMember && SquadMember->m_group_id == SquadId)
		{
			Member = SquadMember;
		}
	}
	else if (auto* Legacy = Group->cast_group_abstract(); Legacy &&
		std::find(Legacy->m_tpMembers.begin(), Legacy->m_tpMembers.end(), MemberId) != Legacy->m_tpMembers.end())
	{
		if (auto* Object = objects().object(MemberId, true))
		{
			Member = Object->cast_creature_abstract();
		}
	}

	if (!Member)
	{
		return ESquadClientState::Missing;
	}
	if (!Member->g_Alive() || !g_pGameLevel || !g_pGameLevel->bReady || !Level().game_configured ||
		graph().level().object(SquadId, true) != Group)
	{
		return ESquadClientState::Offline;
	}
	if (objects().HasDeferredOnline(SquadId))
	{
		return ESquadClientState::Pending;
	}
	if (!Group->m_bOnline && PendingOfflineRemoval.MemberId != MemberId)
	{
		return ESquadClientState::Offline;
	}
	return GetMemberClientMaterialization(SquadId, *Member);
}

void CALifeSwitchManager::OnSquadClientSpawnPacket(u64 Token, ESquadClientSpawnResult Result)
{
	const auto Entry = SquadClientSpawnPackets.find(Token);
	if (Entry == SquadClientSpawnPackets.end())
	{
		return;
	}
	const auto Packet = Entry->second;
	SquadClientSpawnPackets.erase(Entry);
	const auto Spawn = SquadClientSpawns.find(Packet.MemberId);
	if (Spawn == SquadClientSpawns.end() || Spawn->second.Generation != Packet.Generation)
	{
		return;
	}
	auto& Batch = Spawn->second;
	--Batch.PacketCount;
	if (!Batch.Failed && Result != ESquadClientSpawnResult::Success)
	{
		const char* Reason = "packet discarded";
		switch (Result)
		{
		case ESquadClientSpawnResult::ConfigurationRejected: Reason = "configuration rejected"; break;
		case ESquadClientSpawnResult::SpawnFailed: Reason = "client spawn failed"; break;
		case ESquadClientSpawnResult::AttachmentRejected: Reason = "attachment rejected"; break;
		default: break;
		}
		Msg("! Squad client package failed: squad %u, member %u, object %u, parent %u (%s)",
			u32(Batch.SquadId), u32(Packet.MemberId), u32(Packet.ObjectId), u32(Packet.ParentId), Reason);
		Batch.Failed = true;
	}
	FinishSquadClientSpawn(Packet.MemberId);
}

void CALifeSwitchManager::CompleteSquadClientPacketDrain()
{
	if (SquadMembersAwaitingPacketDrain.empty())
	{
		return;
	}

	xr_hash_map<ALife::_OBJECT_ID, ALife::_OBJECT_ID> Members;
	Members.swap(SquadMembersAwaitingPacketDrain);
	luabind::functor<void> SendEvent;
	if (!QuestSquadStagingEnabled || !ai().script_engine().functor("SendScriptCallback", SendEvent))
	{
		return;
	}

	xr_set<ALife::_OBJECT_ID> Squads;
	for (const auto& Entry : Members)
	{
		if (GetSquadClientMemberState(Entry.second, Entry.first) == ESquadClientState::Ready)
		{
			Squads.insert(Entry.second);
		}
	}
	for (const auto SquadId : Squads)
	{
		SendEvent("squad_client_progress", SquadId);
		if (GetSquadClientState(SquadId) == ESquadClientState::Ready)
		{
			SendEvent("squad_client_ready", SquadId);
		}
	}
}

void CALifeSwitchManager::OnFinalSquadObjectRelease(CSE_ALifeDynamicObject& Object)
{
	const bool IsSquad = Object.cast_online_offline_group() || Object.cast_group_abstract();
	if (!IsSquad && Object.cast_monster_abstract())
	{
		for (auto& Job : DeferredOfflineSquads)
		{
			std::erase(Job.RetiredMembers, Object.ID);
		}
	}
	FailedSquadClientSpawns.erase(Object.ID);
	SquadMembersAwaitingPacketDrain.erase(Object.ID);
	if (IsSquad)
	{
		CancelDeferredOffline(Object.ID, false);
		if (PendingOfflineRemoval.SquadId == Object.ID)
		{
			PendingOfflineRemoval.SquadId = ALife::INVALID_OBJECT_ID;
		}
		std::erase_if(SquadMembersAwaitingPacketDrain, [&](const auto& Entry) { return Entry.second == Object.ID; });
		std::erase_if(FailedSquadClientSpawns, [&](const auto& Entry) { return Entry.second == Object.ID; });
		std::erase_if(SquadClientSpawns, [&](const auto& Entry) { return Entry.second.SquadId == Object.ID; });
	}

	SquadClientSpawns.erase(Object.ID);

	luabind::functor<void> SendEvent;
	if (QuestSquadStagingEnabled && (IsSquad || Object.cast_creature_abstract()) &&
		ai().script_engine().functor("SendScriptCallback", SendEvent))
	{
		SendEvent("alife_object_final_release", Object.ID);
	}
}

void CALifeSwitchManager::SwitchDeferredGroupMember(const DeferredOnlineTransition& Entry)
{
	auto* Group = objects().object(Entry.GroupId, true);
	if (!Group || !Group->m_bOnline || graph().level().object(Entry.GroupId, true) != Group)
	{
		return;
	}

	// Use the same offline distance and script conditions as an ordinary ALife scan.
	try_switch_offline(Group);
	Group = objects().object(Entry.GroupId, true);
	auto* Object = objects().object(Entry.ObjectId, true);
	if (!Group || !Group->m_bOnline || !Object || Object->m_bOnline)
	{
		return;
	}

	if (auto* Squad = Group->cast_online_offline_group())
	{
		const auto* Member = Squad->member(Entry.ObjectId, true);
		if (!Member || Member != Object || Member->m_group_id != Entry.GroupId || !Member->g_Alive())
		{
			return;
		}
	}
	else if (auto* Squad = Group->cast_group_abstract())
	{
		if (std::find(Squad->m_tpMembers.begin(), Squad->m_tpMembers.end(), Entry.ObjectId) == Squad->m_tpMembers.end())
		{
			return;
		}
	}
	else
	{
		return;
	}

	if (DeferredOfflineById.contains(Entry.GroupId) || IsAwaitingOfflineRemoval(Entry.ObjectId))
	{
		objects().QueueDeferredOnline(Entry.ObjectId, Entry.GroupId);
		return;
	}

	if (Object->ID_Parent != ALife::INVALID_OBJECT_ID ||
		!ai().game_graph().valid_vertex_id(Object->m_tGraphID) ||
		ai().game_graph().vertex(Object->m_tGraphID)->level_id() != graph().level().level_id())
	{
		if (Group->can_switch_offline())
		{
			switch_offline(Group);
		}
		else
		{
			objects().QueueDeferredOnline(Entry.ObjectId, Entry.GroupId);
		}
		return;
	}

	add_online(Object, false, Entry.GroupId);
}

void CALifeSwitchManager::DrainDeferredOnline()
{
	if (LastDeferredOnlineFrame == Device.dwFrame)
	{
		return;
	}

	const auto Entry = objects().TakeDeferredOnline([this](const DeferredOnlineTransition& Pending)
	{
		return IsAwaitingOfflineRemoval(Pending.ObjectId) || Pending.ObjectId == PendingOfflineRemoval.SquadId ||
			DeferredOfflineById.contains(Pending.GroupId);
	});
	const auto Id = Entry.ObjectId;
	if (Id == ALife::INVALID_OBJECT_ID)
	{
		return;
	}

	LastDeferredOnlineFrame = Device.dwFrame;
	PROF_EVENT("ALife/DrainDeferredOnline");
#ifdef IXRAY_PROFILER_TRACY
	ZoneValue(Id);
#endif

	if (Entry.GroupId != ALife::INVALID_OBJECT_ID)
	{
		SwitchDeferredGroupMember(Entry);
		return;
	}

	auto* Object = objects().object(Id, true);
	if (!Object || Object->m_bOnline || graph().level().object(Id, true) != Object ||
		!ai().game_graph().valid_vertex_id(Object->m_tGraphID) ||
		ai().game_graph().vertex(Object->m_tGraphID)->level_id() != graph().level().level_id() ||
		!ShouldPaceOnlineTransition(*Object))
	{
		return;
	}

	// Native eligibility is evaluated again before granting a creature or a squad.
	DeferredOnlinePermit = Id;
	const xr_scope_exit ResetPermit([this] { DeferredOnlinePermit = ALife::INVALID_OBJECT_ID; });
	switch_object(Object);

	const auto FirstMember = objects().TakeDeferredGroupMember(Id);
	if (FirstMember.ObjectId != ALife::INVALID_OBJECT_ID)
	{
		SwitchDeferredGroupMember(FirstMember);
	}
}

void CALifeSwitchManager::switch_online(CSE_ALifeDynamicObject *object, bool Immediate)
{
	if (IsAwaitingOfflineRemoval(object->ID) || PendingOfflineRemoval.SquadId == object->ID)
	{
		objects().QueueDeferredOnline(object->ID);
		return;
	}
	if (Immediate && object->ID == DeferredOnlinePermit)
	{
		DeferredOnlinePermit = ALife::INVALID_OBJECT_ID;
	}
	if (!Immediate && ShouldPaceOnlineTransition(*object) && object->ID != DeferredOnlinePermit)
	{
		objects().QueueDeferredOnline(object->ID);
		return;
	}

	PROF_EVENT("ALife/switch_online");
#ifdef IXRAY_PROFILER_TRACY
	if (ZoneIsActive && object->cast_online_offline_group())
	{
		ZoneValue(object->ID);
	}
#endif
#ifdef DEBUG
	Msg("[LSS][%d] Going online [%d][%s][%d] ([%f][%f][%f] : [%f][%f][%f]), on '%s'",Device.dwFrame,Device.dwTimeGlobal,object->name_replace(), object->ID,VPUSH(graph().actor()->o_Position),VPUSH(object->o_Position), "*SERVER*");
#endif
	object->switch_online		();
}

void CALifeSwitchManager::switch_offline(CSE_ALifeDynamicObject *object)
{
	PROF_EVENT("ALife/switch_offline");
	if (!DeferredOfflineById.empty())
	{
		CancelDeferredOffline(object->ID, false);
	}
#ifdef IXRAY_PROFILER_TRACY
	if (ZoneIsActive && object->cast_online_offline_group())
	{
		ZoneValue(object->ID);
	}
#endif
#ifdef DEBUG
		Msg("[LSS][%d] Going offline [%d][%s][%d] ([%f][%f][%f] : [%f][%f][%f]), on '%s'",Device.dwFrame,Device.dwTimeGlobal,object->name_replace(), object->ID,VPUSH(graph().actor()->o_Position),VPUSH(object->o_Position), "*SERVER*");
#endif
	CSE_ALifeMonsterAbstract* monster = smart_cast<CSE_ALifeMonsterAbstract*>(object);
	if (monster && monster->m_group_id != ALife::INVALID_OBJECT_ID)
	{
		g_pScriptEngine->print_stack();
		VERIFY2(false, make_string<const char*>("[%s][%u] switches offline separately from group [%u]", object->name_replace(), object->ID, monster->m_group_id));
	}
	object->switch_offline			();
}

bool CALifeSwitchManager::synchronize_location(CSE_ALifeDynamicObject *I)
{
	PROF_EVENT("ALife/synchronize_location");
#ifdef DEBUG
	VERIFY3					(ai().level_graph().level_id() == ai().game_graph().vertex(I->m_tGraphID)->level_id(),*I->s_name,I->name_replace());
	if (!I->children.empty()) {
		u32					size = (u32)I->children.size();
		ALife::_OBJECT_ID	*test = (ALife::_OBJECT_ID*)_alloca(size*sizeof(ALife::_OBJECT_ID));
		Memory.mem_copy		(test,&*I->children.begin(),size*sizeof(ALife::_OBJECT_ID));
		std::sort			(test,test + size);
		for (u32 i=1; i<size; ++i) {
			VERIFY3			(test[i - 1] != test[i],"Child is registered twice in the child list",(*I).name_replace());
		}
	}
#endif // DEBUG

	// check if we do not use ai locations
	if (!I->used_ai_locations())
		return				(true);

	// check if we are not attached
	if (0xffff != I->ID_Parent)
		return				(true);

	// check if we are not online and have an invalid level vertex id
	if	(!I->m_bOnline && !ai().level_graph().valid_vertex_id(I->m_tNodeID))
		return				(true);

	return					((*I).synchronize_location());
}

void CALifeSwitchManager::try_switch_online	(CSE_ALifeDynamicObject	*I)
{
	if (IsAwaitingOfflineRemoval(I->ID) || PendingOfflineRemoval.SquadId == I->ID)
	{
		return;
	}
	// so, the object is offline
	// checking if the object is not attached
	if (0xffff != I->ID_Parent) {
		// so, object is attached
		// checking if parent is offline too
		return;
	}
	PROF_EVENT("ALife/try_switch_online");

	VERIFY2						(
		(
			ai().game_graph().vertex(I->m_tGraphID)->level_id()
			!=
			ai().level_graph().level_id()
		) ||
		!Level().Objects.net_Find(I->ID) ||
		Level().Objects.dump_all_objects(),
		make_string<const char*>("frame [%d] time [%d] object [%s] with id [%d] is offline, but is on the level",Device.dwFrame,Device.dwTimeGlobal,I->name_replace(),I->ID)
	);

	I->try_switch_online		();

	// A queued transition is still eligible even though it has not been materialized.
	if (!I->m_bOnline && !objects().HasDeferredOnline(I->ID) && !I->keep_saved_data_anyway())
		I->clear_client_data();
}

void CALifeSwitchManager::try_switch_offline(CSE_ALifeDynamicObject* I)
{
	PROF_EVENT("ALife/try_switch_offline");
	// checking if the object is not attached
	if (0xffff != I->ID_Parent)
	{
		return;
	}

	I->try_switch_offline();
}

void CALifeSwitchManager::switch_object	(CSE_ALifeDynamicObject	*I)
{
	if (I->redundant())
	{
		release				(I);
		return;
	}

	if (!synchronize_location(I))
		return;

	if (I->m_bOnline)
		try_switch_offline	(I);
	else
		try_switch_online	(I);

	if (I->redundant())
		release				(I);
}
