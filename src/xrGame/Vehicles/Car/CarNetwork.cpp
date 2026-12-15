#include "StdAfx.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "Level.h"
#include "xrServer.h"
#include "xrMessages.h"
#include "xrServer_Objects_ALife_Items.h"
#include "PHSynchronize.h"

bool CCar::IsMyCar() const
{
	if (!Actor())
		return false;

	return Actor()->Holder() == this;
}

void CCar::net_Save(NET_Packet& P)
{
	inherited::net_Save(P);
	SaveNetState(P);
	P.w_float(m_fuel);
}

bool CCar::net_SaveRelevant()
{
	return TRUE;
}

void CCar::SaveNetState(NET_Packet& P)
{
	CPHSkeleton::SaveNetState	   (P);
	P.w_vec3(Position());
	Fvector Angle;
	XFORM().getXYZ(Angle);
	P.w_vec3(Angle);
	{
		P.w_u16(u16(m_doors.size()));
		for (auto& Door : m_doors)
		{
			Door.second.SaveNetState(P);
			// Matches CSE_ALifeCar::data_load: the client-save packet carries
			// the maximum after every state so the server entity stores it.
			if (g_SpawnWriteVersion >= SPAWN_VERSION_CAR_PART_MAX_HEALTH)
				P.w_float(Door.second.GetMaxHealth());
		}
	}

	{
		P.w_u16(u16(m_wheels_map.size()));
		for (auto& Wheel : m_wheels_map)
		{
			Wheel.second.SaveNetState(P);
			if (g_SpawnWriteVersion >= SPAWN_VERSION_CAR_PART_MAX_HEALTH)
				P.w_float(Wheel.second.GetMaxHealth());
		}
	}
	P.w_float(GetfHealth());
}

void CCar::RestoreNetState(CSE_PHSkeleton* po)
{
	if (!po->_flags.test(CSE_PHSkeleton::flSavedData))
	{
		return;
	}

	const bool SavedEnabled = po->_flags.test(CSE_PHSkeleton::flActive);

	const bool SavedShellApplied = po->saved_bones.bones.size() == size_t(PHGetSyncItemsNumber());

	const Fvector SavedMin = po->saved_bones.get_min();
	const Fvector SavedMax = po->saved_bones.get_max();
	Fvector SavedRange;
	SavedRange.sub(SavedMax, SavedMin);
	constexpr float MaxSaneSavedRange = 25.f;
	const bool SavedRangeSane =
		SavedRange.x <= MaxSaneSavedRange &&
		SavedRange.y <= MaxSaneSavedRange &&
		SavedRange.z <= MaxSaneSavedRange;
	if (!SavedRangeSane)
	{
		Msg("! [car-load] %s: degraded saved element range (%.1f, %.1f, %.1f); wheels reset, re-save the game",
			cName().c_str(),
			SavedRange.x,
			SavedRange.y,
			SavedRange.z);
	}

	CPHSkeleton::RestoreNetState(po);

	CSE_ALifeCar* co = smart_cast<CSE_ALifeCar*>(po);
	if (co != nullptr)
	{
		size_t DoorIndex = 0;
		for (auto& Door : m_doors)
		{
			if (DoorIndex >= co->door_states.size())
			{
				break;
			}
			Door.second.RestoreNetState(co->door_states[DoorIndex++], true);
		}

		size_t WheelIndex = 0;
		for (auto& Wheel : m_wheels_map)
		{
			if (WheelIndex >= co->wheel_states.size())
			{
				break;
			}
			Wheel.second.RestoreNetState(co->wheel_states[WheelIndex++], true);
		}
	}

	Fmatrix RestoredForm;
	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	const bool SavedWheelsTrusted = RestoreAllElementSpawnLocalTransforms(RestoredForm, SavedRangeSane && !ForceSpawnWheelPose);
	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	if (!SavedShellApplied || !SavedWheelsTrusted)
	{
		ResolveLoadPenetration();
	}

	if (SavedEnabled)
	{
		PPhysicsShell()->Enable();
	}
	else
	{
		PPhysicsShell()->Disable();
	}

	if (co != nullptr)
	{
		RestoreServerPose(co);
	}

	PPhysicsShell()->GetGlobalTransformDynamic(&RestoredForm);
	XFORM().set(RestoredForm);

	const bool EngineOn = m_has_saved_runtime_state ? m_saved_engine_on : b_engine_on;
	for (SEngineDoor& Door : engine_door)
	{
		Door.ApplyEngineDoorState(EngineOn);
	}

	for (auto& Door : m_doors)
	{
		// A pinned no_deactivate leaf may have been moved by the restore; put
		// it back at the closed pose instead of rebuilding an open leaf.
		if (Door.second.IsLatched())
		{
			Door.second.SnapLatchedPose();
			continue;
		}

		if (Door.second.state != SDoor::closed && Door.second.state != SDoor::broken)
		{
			Door.second.RebuildFromSavedOrientation();
		}
	}

	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);

	PKinematics(Visual())->CalculateBones_Invalidate();
	PKinematics(Visual())->CalculateBones(TRUE);
}

void CCar::SetDefaultNetState(CSE_PHSkeleton* po)
{
	if(po->_flags.test(CSE_PHSkeleton::flSavedData))return;
	for (auto& i : m_doors)
	{
		i.second.SetDefaultNetState();
	}
}

float CCar::InterpolateStates(u32 element, SCarNetUpdate const& first, SCarNetUpdate const& last, SPHNetState& current)
{
	u32 CurTime = Device.dwTimeGlobal;

	const u32 denom = last.TimeStamp - first.TimeStamp;
	if (denom == 0)
	{
		const Fvector& pos2 = last.StateVec[element].position;
		current.position = pos2;
		current.quaternion = last.StateVec[element].quaternion;
		return 1.f;
	}

	float factor = float(CurTime - first.TimeStamp) / float(denom);
	float result = factor;
	clamp(factor, 0.f, 1.f);

	const Fvector& pos1 = first.StateVec[element].position;
	const Fvector& pos2 = last.StateVec[element].position;

	current.position.x = pos1.x + (factor * (pos2.x - pos1.x));
	current.position.y = pos1.y + (factor * (pos2.y - pos1.y));
	current.position.z = pos1.z + (factor * (pos2.z - pos1.z));

	current.quaternion.slerp(first.StateVec[element].quaternion, last.StateVec[element].quaternion, factor);
	return result;
}

void CCar::Interpolate()
{
	if (!getVisible() || !m_pPhysicsShell || m_CarNetUpdates.empty())
		return;

	if (m_CarNetUpdates.size() >= 2)
	{
		auto& first = m_CarNetUpdates.front();
		auto& last = m_CarNetUpdates.back();
		u32 elementsCnt = first.StateVec.size();

		for (u32 i = 0; i < elementsCnt; i++)
		{
			SPHNetState newState = m_CarNetUpdates.back().StateVec[i];
			float f = InterpolateStates(i, first, last, newState);

			if (f == 0)
				return;

			CPHSynchronize* pSyncObj = this->PHGetSyncItem(i);
			SPHNetState oldState;
			pSyncObj->get_State(oldState);

			newState.previous_position = oldState.position;
			newState.previous_quaternion = oldState.quaternion;
			pSyncObj->set_State(newState);
		}
	}

	m_pPhysicsShell->InterpolateGlobalTransform(&XFORM());
}

void CCar::SyncRead(NET_Packet& P)
{
	u8 flags = P.r_u8();
	std::bitset<8> BitsIn(flags);

	u8 engine = BitsIn.test(0);
	u8 light = BitsIn.test(1);

	ALife::_OBJECT_ID owner;
	P >> owner;
	m_current_transmission_num = P.r_u32();

	const s16 RemoteSeat = s16(P.r_u8()) - 1;
	const u8 RemoteTurret = P.r_u8();

	// State published by CCar::SyncWrite(). The values are read on every
	// client to keep the packet aligned, but only a remote car applies them:
	// the occupying client keeps its own simulation.
	const float RemoteHealth = P.r_float();
	const float RemoteFuel = P.r_float();

	u16 RemoteDoorCount = P.r_u16();
	xr_vector<CSE_ALifeCar::SDoorState> RemoteDoors;
	RemoteDoors.reserve(RemoteDoorCount);
	for (u16 i = 0; i < RemoteDoorCount; i++)
	{
		CSE_ALifeCar::SDoorState State;
		State.open_state = P.r_u8();
		State.health = P.r_float();
		RemoteDoors.push_back(State);
	}

	u16 RemoteWheelCount = P.r_u16();
	xr_vector<CSE_ALifeCar::SWheelState> RemoteWheels;
	RemoteWheels.reserve(RemoteWheelCount);
	for (u16 i = 0; i < RemoteWheelCount; i++)
	{
		CSE_ALifeCar::SWheelState State;
		State.health = P.r_float();
		RemoteWheels.push_back(State);
	}

	if (owner != ALife::INVALID_OBJECT_ID)
	{
		if (!IsMyCar())
		{
			CObject* finded_object = Level().Objects.net_Find(owner);
			if (CActor* act = finded_object != nullptr ? finded_object->cast_actor() : nullptr)
			{
				// A new owner must not inherit the previous remote actor's
				// holder link. Detach through the actor so both sides are
				// cleared; the car-side detach alone left the old actor
				// pointing at a car that no longer owned it.
				if (CActor* OldOwner = OwnerActor(); OldOwner != nullptr && OldOwner != act)
					OldOwner->detach_Vehicle();

				// Recover a holder left behind by an older build or a lost
				// owner packet: the actor thinks it is in this car while the
				// car has already released it.
				if (act->GetCar() == this && OwnerActor() != act)
					act->detach_Vehicle();

				if (act->GetCar() != this)
				{
					// attach_Actor() consumes m_pending_seat and validates it
					// against the parsed passenger list, so the seat has to be
					// set before the actor is attached.
					m_pending_seat = RemoteSeat;
					act->attach_Vehicle(this);
				}
				else if (RemoteSeat != m_current_seat)
				{
					ApplySeat(RemoteSeat);
				}
			}
		}
	}
	else if (!IsMyCar())
	{
		if (CActor* OldOwner = OwnerActor())
		{
			OldOwner->detach_Vehicle();
		}
		else
		{
			m_current_seat = DriverSeat;
			m_pending_seat = DriverSeat;
		}
	}

	if (!IsMyCar())
	{
		ApplyRemoteTurret(RemoteTurret);

		bool e = !!engine;

		if (e != b_engine_on)
			SwitchEngine();

		bool l = !!light;

		if (l != m_lights.IsOn())
			ToggleLights();

		if (std::abs(GetfHealth() - RemoteHealth) > 0.001f)
			SetfHealth(RemoteHealth);

		m_fuel = RemoteFuel;

		// RestoreNetState() rebuilds joints and damage effects, so apply it
		// only when the broadcast value actually changed. A size mismatch
		// means the model has a different door/wheel set; leave it alone.
		if (RemoteDoors.size() == m_doors.size())
		{
			size_t Index = 0;
			for (auto& Door : m_doors)
			{
				const CSE_ALifeCar::SDoorState& State = RemoteDoors[Index++];
				if (u8(Door.second.state) != State.open_state || std::abs(Door.second.GetHealth() - State.health) > 0.001f)
					Door.second.RestoreNetState(State, false);
			}
		}

		if (RemoteWheels.size() == m_wheels_map.size())
		{
			size_t Index = 0;
			for (auto& Wheel : m_wheels_map)
			{
				const CSE_ALifeCar::SWheelState& State = RemoteWheels[Index++];
				if (std::abs(Wheel.second.GetHealth() - State.health) > 0.001f)
					Wheel.second.RestoreNetState(State, false);
			}
		}
	}

	u16 cnt;
	P.r_u16(cnt);

	SCarNetUpdate update;
	update.TimeStamp = Device.dwTimeGlobal;

	for (int i = 0; i < cnt; i++)
	{
		SPHNetState state;

		P.r_vec3(state.position);
		P.r_float_q8(state.quaternion.x, -1.0, 1.0);
		P.r_float_q8(state.quaternion.y, -1.0, 1.0);
		P.r_float_q8(state.quaternion.z, -1.0, 1.0);
		P.r_float_q8(state.quaternion.w, -1.0, 1.0);

		update.StateVec.push_back(state);
	}

	if (!IsMyCar())
		m_CarNetUpdates.push_back(update);

	while (m_CarNetUpdates.size() > 2)
		m_CarNetUpdates.pop_front();
}

void CCar::SyncWrite(NET_Packet& P)
{
	std::bitset<8> BitsOut;
	BitsOut.set(0, b_engine_on);
	BitsOut.set(1, m_lights.IsOn());

	P.w_u8(static_cast<u8>(BitsOut.to_ulong()));

	if (OwnerActor())
		P << OwnerActor()->ID();
	else
		P << m_net_owner;

	P.w_u32((u32)m_current_transmission_num);

	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;
	P.w_u8(u8(WireSeat + 1));

	// Keep this block byte-for-byte aligned with CCar::SyncRead(). The
	// runtime packet used to omit these fields even though the reader already
	// expected them, which shifted the physics count and produced BEER.
	P.w_u8(IsMyCar() ? ActiveTurretWire() : m_net_turret);

	// A server runtime car owned by a remote client does not simulate damage,
	// so its own health/fuel/doors stay at the spawn values. Publish the last
	// report instead; a car that has never been reported falls back to the
	// live values, which are exactly its spawn state.
	const bool Reported = !IsMyCar() && m_net_state_valid;

	P.w_float(Reported ? m_net_state.Health : GetfHealth());
	P.w_float(Reported ? m_net_state.Fuel : m_fuel);

	if (Reported)
	{
		P.w_u16(u16(m_net_state.Doors.size()));
		for (const CSE_ALifeCar::SDoorState& Door : m_net_state.Doors)
		{
			P.w_u8(Door.open_state);
			P.w_float(Door.health);
		}

		P.w_u16(u16(m_net_state.Wheels.size()));
		for (const CSE_ALifeCar::SWheelState& Wheel : m_net_state.Wheels)
		{
			P.w_float(Wheel.health);
		}
	}
	else
	{
		P.w_u16(u16(m_doors.size()));
		for (auto& Door : m_doors)
		{
			P.w_u8(u8(Door.second.state));
			P.w_float(Door.second.GetHealth());
		}

		P.w_u16(u16(m_wheels_map.size()));
		for (auto& Wheel : m_wheels_map)
		{
			P.w_float(Wheel.second.GetHealth());
		}
	}

	if (OnClient() || m_CarNetUpdates.empty())
	{
		P.w_u16(PHGetSyncItemsNumber());

		for (int i = 0; i < PHGetSyncItemsNumber(); i++)
		{
			auto item = PHGetSyncItem(i);

			SPHNetState State;
			item->get_State(State);

			P.w_vec3(State.position);
			P.w_float_q8(State.quaternion.x, -1.0, 1.0);
			P.w_float_q8(State.quaternion.y, -1.0, 1.0);
			P.w_float_q8(State.quaternion.z, -1.0, 1.0);
			P.w_float_q8(State.quaternion.w, -1.0, 1.0);
		}
	}
	else
	{
		auto& vec = m_CarNetUpdates.back().StateVec;
		P.w_u16(vec.size());

		for (int i = 0; i < vec.size(); i++)
		{
			SPHNetState State = vec[i];

			P.w_vec3(State.position);
			P.w_float_q8(State.quaternion.x, -1.0, 1.0);
			P.w_float_q8(State.quaternion.y, -1.0, 1.0);
			P.w_float_q8(State.quaternion.z, -1.0, 1.0);
			P.w_float_q8(State.quaternion.w, -1.0, 1.0);
		}
	}
}

void	CCar::net_Export			(NET_Packet& P)
{
	inherited::net_Export(P);
}

void	CCar::net_Import			(NET_Packet& P)
{
	inherited::net_Import(P);
}

void CCar::NotifyServerSeat()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_SEAT);
	P << ID();
	P.w_u8(u8(WireSeat + 1));
	CGameObject::u_EventSend(P);
}

void CCar::NotifyServerExit()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_SEAT);
	P << ID();
	P.w_u8(0xFF);
	CGameObject::u_EventSend(P);
}

void CCar::ReportServerState()
{
	if (!OnClient() || !IsMyCar() || Owner() == nullptr)
		return;

	if (Device.dwTimeGlobal < m_next_mp_state_time)
		return;

	m_next_mp_state_time = Device.dwTimeGlobal + 200;

	NET_Packet P;
	CGameObject::u_EventGen(P, GE_GAME_EVENT, Owner()->ID());
	P.w_u16(GAME_EVENT_MP_CAR_STATE);
	P << ID();

	const s16 WireSeat = m_current_seat >= DriverSeat ? m_current_seat : DriverSeat;
	P.w_u8(u8(WireSeat + 1));
	P.w_u8(ActiveTurretWire());
	P.w_u8(b_engine_on ? 1 : 0);
	P.w_u8(m_lights.IsOn() ? 1 : 0);
	P.w_u32(u32(m_current_transmission_num));
	P.w_float(GetfHealth());
	P.w_float(m_fuel);

	P.w_u16(u16(m_doors.size()));
	for (auto& Door : m_doors)
	{
		P.w_u8(u8(Door.second.state));
		P.w_float(Door.second.GetHealth());
	}

	P.w_u16(u16(m_wheels_map.size()));
	for (auto& Wheel : m_wheels_map)
	{
		P.w_float(Wheel.second.GetHealth());
	}

	CGameObject::u_EventSend(P);
}

void CCar::ApplyReportedSeat(u8 WireSeat, ALife::_OBJECT_ID Owner)
{
	m_net_owner = Owner;
	// A seat report starts a new occupancy (or ends the old one). The turret
	// belongs to the previous occupant and must not stay active for the next
	// owner or for an empty car.
	m_net_turret = 0;

	// The server has no passenger bone list of its own, so the index is stored
	// as reported and only the wire range is checked. Every client validates
	// it against its own parsed seats in SyncRead()/ApplySeat().
	if (WireSeat == 0xFF)
	{
		m_current_seat = DriverSeat;
		m_pending_seat = DriverSeat;
	}
	else
	{
		if (WireSeat > CSE_ALifeCar::MaxSeatIndex)
			WireSeat = 0;

		m_current_seat = s16(WireSeat) - 1;
		m_pending_seat = m_current_seat;
	}

	if (Level().Server != nullptr)
	{
		if (CSE_Abstract* Entity = Level().Server->ID_to_entity(ID()))
		{
			if (CSE_ALifeCar* CarEntity = smart_cast<CSE_ALifeCar*>(Entity))
			{
				CarEntity->Owner = Owner;
				CarEntity->Seat = WireSeat == 0xFF ? 0 : WireSeat;
				CarEntity->Turret = 0;
			}
		}
	}
}

void CCar::ApplyReportedState(ALife::_OBJECT_ID Owner, const SCarMpState& State)
{
	m_net_owner = Owner;

	if (Level().Server == nullptr)
		return;

	CSE_Abstract* Entity = Level().Server->ID_to_entity(ID());
	CSE_ALifeCar* CarEntity = Entity != nullptr ? smart_cast<CSE_ALifeCar*>(Entity) : nullptr;
	if (CarEntity == nullptr)
		return;

	CarEntity->Owner = Owner;
	CarEntity->Engine = State.Engine ? 1 : 0;
	CarEntity->Light = State.Light ? 1 : 0;
	CarEntity->Transmission = State.Transmission;
	CarEntity->health = State.Health;
	CarEntity->fuel = State.Fuel;
	CarEntity->Seat = State.Seat > CSE_ALifeCar::MaxSeatIndex ? 0 : State.Seat;
	CarEntity->Turret = State.Turret;
	CarEntity->door_states = State.Doors;
	CarEntity->wheel_states = State.Wheels;

	m_net_turret = State.Turret;
	// SyncWrite() publishes this report because the runtime car itself does not
	// simulate damage while a remote client owns it.
	m_net_state = State;
	m_net_state_valid = true;

	// Keep the server runtime in step with the entity. The next shedule_Update()
	// only writes the owner for a remote car, so the stored seat has to be
	// copied here as well.
	m_current_seat = s16(CarEntity->Seat) - 1;
	m_pending_seat = m_current_seat;
}

void CCar::SyncServerRuntimeState()
{
	if (!IsGameTypeSingle() || Level().Server == nullptr)
		return;

	if (CSE_Abstract* DC = Level().Server->ID_to_entity(ID()))
	{
		if (CSE_ALifeCar* Secar = smart_cast<CSE_ALifeCar*>(DC))
		{
			Secar->Engine = b_engine_on ? 1 : 0;
			Secar->Light = m_lights.IsOn() ? 1 : 0;
			Secar->Exploded = b_exploded ? 1 : 0;
			const bool ExplosionPending = m_zero_health_explosion_timer && CDelayedActionFuse::isActive();
			Secar->ExplosionPending = ExplosionPending ? 1 : 0;
			Secar->ExplosionTime = ExplosionPending ? CDelayedActionFuse::Time() : 0.f;
		}
	}
}
