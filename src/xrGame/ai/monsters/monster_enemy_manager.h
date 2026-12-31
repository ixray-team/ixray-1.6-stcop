#pragma once
#include <cstddef>
#include "ai_monster_defs.h"
#include "../../../xrEngine/AI/alife_space.h"

class CBaseMonster;

class CMonsterEnemyManager {
	class CObjectReference
	{
	public:
		ALife::_OBJECT_ID Id = ALife::INVALID_OBJECT_ID;
		CMonsterEnemyManager* Owner = nullptr;

		const CEntityAlive* Resolve() const;
		CObjectReference& operator=(const CEntityAlive* Object);
		bool operator==(const CObject* Object) const;
		bool operator!=(const CObject* Object) const;
		bool operator==(const CEntityAlive* Object) const { return Resolve() == Object; }
		bool operator!=(const CEntityAlive* Object) const { return Resolve() != Object; }
		bool operator==(std::nullptr_t) const { return Resolve() == nullptr; }
		bool operator!=(std::nullptr_t) const { return Resolve() != nullptr; }
		operator const CEntityAlive*() const;
		const CEntityAlive* operator->() const;
	};

	CBaseMonster		*monster;

	CObjectReference enemy;
	
	Fvector				position;
	Fvector				CarAwarePosition;
	Fvector				CarAwareVertexPosition;
	u32					CarAwareVertex;
	u32					CarAwareVertexTime;
	u32					vertex;
	u32					time_last_seen;

	Flags32				flags;
	bool				forced;

	bool				expediency;

	ALife::_OBJECT_ID PreviousEnemyId = ALife::INVALID_OBJECT_ID;
	bool PreviousEnemyDied = false;
	Fvector				prev_enemy_position;

	bool				enemy_see_me;

	EDangerType			danger_type;

	// node, where monster saw enemy last time
	u32					my_vertex_enemy_last_seen;
	// node, of enemy (its always valid unlike vertex)
	u32					enemy_vertex_enemy_last_seen;

	u32					m_time_updated;
	u32 PlayerExposureTargetID = u32(-1);
	float PlayerExposureConsumed = 0.f;
	float PlayerExposureAccumulated = 0.f;
	bool PlayerVisualAcquired = false;
	u32 PlayerExposureLastVisibleTime = 0;
	u32 OwnVisionFrame = u32(-1);
	xr_vector<CObject*> OwnVisibleObjects;
	ALife::_OBJECT_ID PendingBroadcastID = ALife::INVALID_OBJECT_ID;
	u32 NextSharingUpdate = 0;
	u32 NextSharingReceive = 0;
	u32 SharingPeerCursor = 0;
	const CEntityAlive* SharingTargetCursor = nullptr;
	const CEntityAlive* DamageFocus = nullptr;
	u32 DamageFocusUntil = 0;
	const CEntityAlive* AssignedEnemy = nullptr;
	u32 AssignmentUntil = 0;
	u32 NextDistributionUpdate = 0;
	u32 NextCallSoundTime = 0;
	u32 NavigationTargetID = u32(-1), NavigationCheckTime = 0, NavigationVertex = u32(-1);
	Fvector NavigationPosition = {0.f, 0.f, 0.f}, NavigationObservedPosition = {0.f, 0.f, 0.f};
	xr_vector<ALife::_OBJECT_ID> CalledEnemyIds;
	u32					m_time_start_see_enemy;

public:
						CMonsterEnemyManager		(); 
						~CMonsterEnemyManager		();
	void				init_external				(CBaseMonster *M);
	void				reinit						();

	void				update						();

	void				force_enemy					(const CEntityAlive *enemy);
	void				unforce_enemy				();

	const CEntityAlive *get_enemy					() {return enemy;}
	EDangerType			get_danger_type				() {return danger_type;}
	const Fvector		&get_enemy_position			();
	u32					get_enemy_vertex			() {return vertex;}
	TTime				get_enemy_time_last_seen	() {return time_last_seen;}

	Flags32				&get_flags					() {return flags;}
	
	bool				see_enemy_now				();
	bool                see_enemy_now               (const CEntityAlive* enemy);
	bool				see_enemy_recently			();
	bool				see_enemy_recently			(const CEntityAlive* enemy);
	bool				enemy_see_me_now			();

	// вернуть количество врагов
	u32					get_enemies_count			();

	void				add_enemy					(const CEntityAlive *);
	bool				is_faced					(const CEntityAlive *object0, const CEntityAlive *object1);
	
	bool				is_enemy					(const CEntityAlive *obj);

	// обновить врага в соответствии с врагом у monster
	void				transfer_enemy				(CBaseMonster *friend_monster, bool ParentLink = false);
	void ResetEnemySharingState(bool ResetSelection = false);
	void FocusDamageAttacker(const CEntityAlive* Attacker);
	bool HasDamageFocus(const CEntityAlive* Target) const;
	bool ReceiveSharedEnemy(CBaseMonster* Source, const CEntityAlive* Target, bool ValidatedSource = false, bool Immediate = false);
	bool ReceiveKnownEnemies(CBaseMonster* Source, bool Immediate = false);
	void FinishEnemySharing(CBaseMonster* Source, const xr_vector<const CEntityAlive*>& Accepted);
	const CEntityAlive* GetAssignedEnemy();
	void DistributeEnemies(xr_vector<CBaseMonster*>& Members);
	bool EmitEnemyCall(const xr_vector<const CEntityAlive*>& Targets);
	const Fvector& GetTrackingPosition();
	const Fvector& GetKnownEnemyPosition(const CEntityAlive* Target);
	u32 GetTrackingVertex();
	const Fvector& GetNavigationPosition();
	u32 GetNavigationVertex();
	bool CanHearEnemySharing(CBaseMonster* Source);
	bool CanAcceptEnemySharing(bool Immediate = false) const;
	bool CanReceiveFrom(CBaseMonster* Source) const;
	bool HasDirectEnemyEvidence(const CEntityAlive* Target);
	void ResetPlayerVisualAcquisition(const CEntityAlive* Target = nullptr);
	void UpdateEnemySharing(const CEntityAlive* BroadcastTarget = nullptr, bool Immediate = false);

	u32					get_my_vertex_enemy_last_seen		() {return my_vertex_enemy_last_seen;}
	u32					get_enemy_vertex_enemy_last_seen	() {return enemy_vertex_enemy_last_seen;}

	u32					see_enemy_duration			();

private:
	CObjectReference m_script_enemy;
	void UpdateEnemyFlags();

public:
	const CEntityAlive *get_script_enemy			() {return m_script_enemy;}
	void				script_enemy				();
	void				script_enemy				(const CEntityAlive &enemy);
	void				remove_links				(CObject* O);
#if defined(IXRAY_UNIT_TEST)
	bool ValidatePreviousEnemyRemovalForTest(CEntityAlive& RemovedEnemy);
#endif
};

