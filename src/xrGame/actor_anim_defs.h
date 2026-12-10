#pragma once

#include "../Include/xrRender/animation_motion.h"

class IKinematicsAnimated;

struct SAnimState
{
	MotionID	legs_fwd;
	MotionID	legs_back;
	MotionID	legs_ls;
	MotionID	legs_rs;
	void		Create								(IKinematicsAnimated* K, const char* base0, const char* base1);
};

struct STorsoWpn{
	enum eMovingState{eIdle, eWalk, eRun, eSprint, eTotal};
	MotionID	moving[eTotal];
	MotionID	moving_safemode[eTotal];

	MotionID	zoom;
	MotionID	holster;
	MotionID	draw;
	MotionID	drop;
	MotionID	reload;
	MotionID	reload_1;
	MotionID	reload_2;
	MotionID	attack;
	MotionID	attack_zoom;
	MotionID	fire_idle;
	MotionID	fire_end;

	//анимации для атаки для всего тела (когда мы стоим на месте)
	MotionID	all_attack_0;
	MotionID	all_attack_1;
	MotionID	all_attack_2;
	void		Create								(IKinematicsAnimated* K, const char* base0, const char* base1);
};

#define _total_anim_slots_ 14

struct SActorState
{

	MotionID		legs_idle;
	MotionID		jump_begin;
	MotionID		jump_idle;
	MotionID		landing[2];
	MotionID		legs_turn;
	MotionID		death;
	SAnimState		m_walk;
	SAnimState		m_run;
	STorsoWpn		m_torso[_total_anim_slots_];
	MotionID		m_torso_idle;
	MotionID		m_head_idle;

	MotionID		m_damage[DAMAGE_FX_COUNT];
	void			Create							(IKinematicsAnimated* K, const char* base);
	void			CreateClimb						(IKinematicsAnimated* K);
};

struct SActorSprintState 
{
	//leg anims
	MotionID		legs_fwd;
	MotionID		legs_ls;
	MotionID		legs_rs;
	
	MotionID		legs_jump_fwd;
	MotionID		legs_jump_ls;
	MotionID		legs_jump_rs;

	void Create		(IKinematicsAnimated* K);
};

struct SActorMotions
{
	MotionID			m_dead_stop;
	SActorState			m_normal;
	SActorState			m_crouch;
	SActorState			m_climb;
	SActorSprintState	m_sprint;
	void				Create(IKinematicsAnimated* K);
};

//vehicle anims
struct	SVehicleAnimCollection
{
	static const u16 MAX_IDLES = 3;
	u16				idles_num;
	u16				idle_layers;
	MotionID		idles[MAX_IDLES];
	MotionID		steer_left;
	MotionID		steer_right;
					SVehicleAnimCollection	();
	void			Create				(IKinematicsAnimated* K,u16 num,bool old);
	bool			PlayIdles			(IKinematicsAnimated* K,bool mix_in) const;
};
struct SActorVehicleAnims
{
	static const int TYPES_NUMBER=4;
	// Passenger torso idles are picked by passenger_animation_type: "N" is the
	// actor cycle norm_torso_<N>_idle_0 and "N, V" is norm_torso_<N>_idle_<V>.
	// They live in the actor animation set, not in the car OMF, so they are
	// resolved once per visual.
	static const u16 PASSENGER_TYPES_NUMBER = 14;
	static const u16 PASSENGER_VARIANTS_NUMBER = 2;
	SVehicleAnimCollection m_vehicles_type_collections	[TYPES_NUMBER];
	SVehicleAnimCollection m_vehicles_old_type_collections[TYPES_NUMBER];
	MotionID			m_passenger_torso_idle			[PASSENGER_TYPES_NUMBER][PASSENGER_VARIANTS_NUMBER];
						SActorVehicleAnims				();
	void				Create							(IKinematicsAnimated* K);
	const SVehicleAnimCollection& GetCollection(u16 Type, bool Old, bool Passenger = false) const
	{
		const auto& Layers = m_vehicles_type_collections[Type];
		const auto& FullBody = m_vehicles_old_type_collections[Type];
		// Passenger torsos come from the actor, so only the seated legs and
		// head are required from the layered set for that seat.
		const bool LayersReady = Passenger ? Layers.idles[1].valid() && Layers.idles[2].valid() : Layers.idles_num == Layers.idle_layers;
		return FullBody.idles[0].valid() && (Old || !LayersReady) ? FullBody : Layers;
	}
	MotionID			GetPassengerTorsoIdle			(u16 type,u16 variant) const
	{
		return type < PASSENGER_TYPES_NUMBER && variant < PASSENGER_VARIANTS_NUMBER ?
			m_passenger_torso_idle[type][variant] : MotionID();
	}
};


