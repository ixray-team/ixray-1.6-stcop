////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_switch_manager.h
//	Created 	: 25.12.2002
//  Modified 	: 12.05.2004
//	Author		: Dmitriy Iassenev
//	Description : ALife Simulator switch manager
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "alife_simulator_base.h"

struct DeferredOnlineTransition;
class CSE_ALifeOnlineOfflineGroup;

enum class ESquadClientSpawnResult
{
	Success,
	Discarded,
	ConfigurationRejected,
	SpawnFailed,
	AttachmentRejected,
};

enum class ESquadClientState
{
	Missing,
	Offline,
	Pending,
	Ready,
};

class CALifeSwitchManager : public virtual CALifeSimulatorBase, CRandom {
protected:
	typedef CALifeSimulatorBase				inherited;
	typedef ALife::OBJECT_VECTOR			OBJECT_VECTOR;

protected:
	float			m_switch_distance;
	float			m_switch_factor;
	float			m_online_distance;
	float			m_offline_distance;

private:
	OBJECT_VECTOR	m_saved_chidren;
	ALife::_OBJECT_ID DeferredOnlinePermit = ALife::INVALID_OBJECT_ID;
	u32 LastDeferredOnlineFrame = u32(-1);

	struct SquadClientSpawn
	{
		ALife::_OBJECT_ID SquadId;
		u64 Generation;
		u32 PacketCount = 0;
		bool HasOwner = false;
		bool Sealed = false;
		bool Failed = false;
	};

	struct SquadClientSpawnPacket
	{
		u64 Generation;
		ALife::_OBJECT_ID MemberId;
		ALife::_OBJECT_ID ObjectId;
		ALife::_OBJECT_ID ParentId;
	};

	bool QuestSquadStagingEnabled = false;
	bool ObserveSquadClientSpawns = false;
	bool ConnectingSquadClientSpawns = false;
	ALife::_OBJECT_ID EmittingSquadMember = ALife::INVALID_OBJECT_ID;
	xr_hash_map<ALife::_OBJECT_ID, SquadClientSpawn> SquadClientSpawns;
	xr_hash_map<u64, SquadClientSpawnPacket> SquadClientSpawnPackets;
	xr_hash_map<ALife::_OBJECT_ID, ALife::_OBJECT_ID> ConnectingSquadPartOwners;
	xr_hash_map<ALife::_OBJECT_ID, ALife::_OBJECT_ID> ConnectingLegacySquads;
	OBJECT_VECTOR ConnectingSquadMembers;
	xr_hash_map<ALife::_OBJECT_ID, ALife::_OBJECT_ID> SquadMembersAwaitingPacketDrain;
	xr_hash_map<ALife::_OBJECT_ID, ALife::_OBJECT_ID> FailedSquadClientSpawns;

	enum class SquadOfflineDecision { StayOnline, Distance, Immediate };
	enum class OfflineRosterState { Ready, AwaitingSpawn, Protected, Changed };

	struct DeferredOfflineSquad
	{
		ALife::_OBJECT_ID Id;
		const CSE_ALifeOnlineOfflineGroup* Instance;
		OBJECT_VECTOR RetiredMembers;
	};

	struct OfflineClientRemoval
	{
		ALife::_OBJECT_ID SquadId = ALife::INVALID_OBJECT_ID;
		ALife::_OBJECT_ID MemberId = ALife::INVALID_OBJECT_ID;
		u32 Frame = 0;
		OBJECT_VECTOR Objects;
	};

	using OfflineSquadQueue = xr_list<DeferredOfflineSquad>;
	OfflineSquadQueue DeferredOfflineSquads;
	xr_hash_map<ALife::_OBJECT_ID, OfflineSquadQueue::iterator> DeferredOfflineById;
	OfflineClientRemoval PendingOfflineRemoval;
	u32 LastDeferredOfflineFrame = u32(-1);
	bool QuestSquadOfflineStagingEnabled = false;

	SquadOfflineDecision GetSquadOfflineDecision(CSE_ALifeOnlineOfflineGroup& Squad);
	bool CanStageQuestSquad(CSE_ALifeDynamicObject& Group) const;
	OfflineRosterState CheckOfflineRoster(CSE_ALifeOnlineOfflineGroup& Squad, OBJECT_VECTOR& OnlineMembers) const;
	void CancelDeferredOffline(ALife::_OBJECT_ID SquadId, bool RestoreOnlineMembers);
	void CollectOfflineClientObjects(ALife::_OBJECT_ID ObjectId, OBJECT_VECTOR& Result) const;

	void BeginSquadClientSpawn(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId);
	void SealSquadClientSpawn(ALife::_OBJECT_ID MemberId);
	void FinishSquadClientSpawn(ALife::_OBJECT_ID MemberId);
	u64 AddSquadClientSpawnPacket(SquadClientSpawn& Batch, ALife::_OBJECT_ID MemberId, const CSE_Abstract& Object);
	ESquadClientState GetMemberClientMaterialization(ALife::_OBJECT_ID SquadId, const CSE_ALifeDynamicObject& Member) const;
	void SwitchDeferredGroupMember(const DeferredOnlineTransition& Entry);

protected:
	void DrainDeferredOnline();
	void DrainDeferredOffline();
			bool	synchronize_location	(CSE_ALifeDynamicObject	*object);

public:
			void	try_switch_online		(CSE_ALifeDynamicObject	*object);
			void	try_switch_offline		(CSE_ALifeDynamicObject	*object);
			void	switch_online			(CSE_ALifeDynamicObject	*object, bool Immediate = false);
			void	switch_offline			(CSE_ALifeDynamicObject	*object);
			void	remove_online			(CSE_ALifeDynamicObject	*object, bool update_registries = true);
			void	add_online				(CSE_ALifeDynamicObject	*object, bool update_registries = true,
				ALife::_OBJECT_ID SquadHint = ALife::INVALID_OBJECT_ID);
	bool ShouldDeferGroupMembers(CSE_ALifeDynamicObject& Group) const;
	bool SetQuestSquadStagingEnabled(bool Enabled);
	bool SetQuestSquadOfflineStagingEnabled(bool Enabled);
	void ConsiderSquadOffline(CSE_ALifeOnlineOfflineGroup& Squad);
	bool HasDeferredOfflineClientRemoval() const;
	bool IsAwaitingOfflineRemoval(ALife::_OBJECT_ID ObjectId) const;
	void OnOfflineSquadMemberUnregistered(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId);
	void CompleteDeferredOfflineClientRemoval();
	void ResetDeferredOfflineTransitions();
	ESquadClientState GetSquadClientState(ALife::_OBJECT_ID SquadId) const;
	ESquadClientState GetSquadClientMemberState(ALife::_OBJECT_ID SquadId, ALife::_OBJECT_ID MemberId) const;
	void PrepareSquadClientSpawnTracking();
	void BeginConnectedSquadClientSpawns();
	void EndConnectedSquadClientSpawns();
	u64 RecordSquadClientSpawnPacket(CSE_Abstract& Object);
	u64 RecordSquadClientSpawnChild(u64 ParentToken, const CSE_Abstract& Object);
	bool IsCurrentSquadClientSpawnPacket(u64 Token) const;
	void OnSquadClientSpawnPacket(u64 Token, ESquadClientSpawnResult Result);
	void AdoptSquadClientSpawn(ALife::_OBJECT_ID MemberId, ALife::_OBJECT_ID SquadId);
	void CompleteSquadClientPacketDrain();
	void OnFinalSquadObjectRelease(CSE_ALifeDynamicObject& Object);

public:
	IC				CALifeSwitchManager		(xrServer *server, const char* section);
	virtual			~CALifeSwitchManager	();
			void	switch_object			(CSE_ALifeDynamicObject	*object);
	IC		float	online_distance			() const;
	IC		float	offline_distance		() const;
	IC		float	switch_distance			() const;
	IC		void	set_switch_distance		(float switch_distance);
	IC		void	set_switch_factor		(float switch_factor);
};

#include "alife_switch_manager_inline.h"