#pragma once
#ifndef CPHMOVEMENT_CONTROL_H
#define CPHMOVEMENT_CONTROL_H

//#include "../xrPhysics/IPHCharacter.h"
//#include "../xrPhysics/MathUtils.h"
#include "../xrPhysics/PhysicsExternalCommon.h"
#include "../xrPhysics/MathUtils.h"
#include "../xrPhysics/MovementBoxDynamicActivate.h"
#include "../xrPhysics/RagdollImpact.h"
namespace ALife {
	enum EHitType;
};

namespace DetailPathManager {
	struct STravelPathPoint;
};

class CPHAICharacter;
class CPHSimpleCharacter;
//class CPHCapture;
class CPHSynchronize;
class ICollisionDamageInfo;
class IElevatorState;
struct CPHCaptureBoneCallback;
class CPhysicsShellHolder;
class IPhysicsShellHolder;
class CPHCapture;
class IPHCapture;
class IPHCharacter;
class IPhysicsElement;



class CPHMovementControl :
	public IPHMovementControl
{
	collide::rq_results		storage;

static const int path_few_point=10;

public:
CObject					*ParentObject		(){ return pObject; }
IElevatorState			*ElevatorState		();
void 					in_shedule_Update	( u32 DT );
void					PHCaptureObject 	( CPhysicsShellHolder* object, CPHCaptureBoneCallback* cb =0 );
void					PHCaptureObject 	( CPhysicsShellHolder* object, u16 element );
IPHCapture*				PHCapture			( );
IPHCharacter*			PHCharacter			( ){ return m_character; }
const IPHCharacter*		PHCharacter			( )const{ return m_character; }
const IPhysicsElement*	IElement			( )const;
void					PHReleaseObject		( );
Fvector					PHCaptureGetNearestElemPos( const CPhysicsShellHolder* object );
Fmatrix					PHCaptureGetNearestElemTransform( CPhysicsShellHolder* object );
void					SetMaterial( u16 material );
void					SetAirControlParam( float param ){ fAirControlParam=param; }
void					SetActorRestrictorRadius( ERestrictionType rt, float r );
void					SetRestrictionType( ERestrictionType rt);
void					SetActorMovable( bool v );
void					SetForcedPhysicsControl( bool v );
bool					ForcedPhysicsControl( );
	// Car contact constraint. It is refreshed while the character touches a
	// car and lets the movement manager decide every frame whether the car
	// pushes the character away or the character is allowed to push the car
	// only slowly.
	struct SCarContactParams
	{
		Fvector			normal;
		Fvector			car_velocity;
		Fvector			slide_axis;
		float			separation_bias;
		float			ram_scale;
		float			mutant_push_speed;
		float			min_car_speed;
		float			max_push_speed;
		float			slide_scale;
		float			min_slide_speed;
		float			side_bias;
		float			start_push_speed;
		float			slide_lock_ms;
		float			slide_flip;
		float			slide_confirm_ms;
		float			slide_memory_ms;
		bool			body_contact;
		u32				duration_ms;
		shared_str		car_name;
		bool			car_owned_by_actor;
		float			depth;
		u16				geom_bone;
		bool			near_end;
		bool			has_parent_collision;
	};

	struct SCarContactTelemetry
	{
		bool			body_contact;
		Fvector			normal;
		Fvector			slide_axis;
		Fvector			car_velocity;
		Fvector			slide_direction;
		float			slide_tangent;
		float			min_slide_speed;
		float			side_bias;
		float			canonical_side;
		u32				remaining_ms;
		shared_str		car_name;
		bool			car_owned_by_actor;
		float			depth;
		u16				geom_bone;
		bool			near_end;
		bool			has_parent_collision;
		bool			escaping;
		float			stall_time;
	};

	void					SetCarContact(const SCarContactParams& params);
	void					DumpCarContact();
	bool					GetCarContactTelemetry(SCarContactTelemetry& telemetry) const;
	void					UpdateCarContact();
	void					ValidateCarContact();
	bool					IsCarContactActive() const;
	bool					RamPushScaleResolved() const { return m_ram_push_scale_resolved; }
	void					ResolveRamPushScale(const char* type);
	float					RamPushScaleOverride() const { return m_ram_push_scale_override; }
	Fvector					ApplyCarContact( const Fvector& path_velocity, float desired_speed );
void					UpdateObjectBox( IPHCharacter *ach );
void					VirtualMoveTo		( const Fvector	&in_pos, Fvector &out_pos );
void					BlockDamageSet		( u64 steps_num );
enum					JumpType 
{
						jtStrait, //end point before uppermost point
						jtCurved, //end point after uppermost point
						jtHigh	  //end point is uppermost point
};
void					JumpV( const Fvector &jump_velocity );
void					Jump( const Fvector &start_point, const Fvector &end_point, float time );
void					Jump( const Fvector &end_point, float time );
float					Jump( const Fvector &end_point );
bool					JumpState( );
///
bool					PhysicsOnlyMode( );
void					GetJumpMinVelParam( Fvector &min_vel, float &time, JumpType &type, const Fvector &end_point );	//returns vector of velocity of jump with minimal start speed
																													//in min_vel and correspondent jump time in time
float					JumpMinVelTime( const Fvector &end_point ); // return time of jump with min start speed
// input: end_point and time; return velocity and type of jump
void					GetJumpParam( Fvector &velocity, JumpType &type, const Fvector &end_point, float time );
bool					b_exect_position;
int						in_dead_area_count;
public:

	enum EEnvironment
	{
		peOnGround,
		peAtWall,
		peInAir
	};
	enum CharacterType
	{
		actor,
		ai
	};
	bool				isOutBorder			( ){ return in_dead_area_count>0; }
	void				setOutBorder		( ){ in_dead_area_count=1; }
private:
	void				ResetCarSlideDirection	( );
	void				TraceBorder			( const Fvector &previous_position );
	void				CheckEnvironment	( const Fvector& V );

	CharacterType		eCharacterType;
	IPHCharacter*		m_character;
	IPHCapture  *		m_capture;

	float				m_fGroundDelayFactor;
	bool				bIsAffectedByGravity;
	//------------------------------
	CObject*			pObject;
	EEnvironment		eOldEnvironment;
	EEnvironment		eEnvironment;
	Fbox				aabb;
	Fbox				boxes	[4];

	u32					trying_times[4];
	Fvector				trying_poses[4];
	u64					block_damage_step_end;
	DWORD				m_dwCurBox;

	float				fMass;
	float				fMinCrashSpeed;
	float				fMaxCrashSpeed;
	float				m_effective_crash_min;
	float				m_effective_crash_max;
	float				fCollisionDamageFactor;
	float				fAirControlParam;

	Fvector				vVelocity;
	Fvector				vPosition;

	struct SCarContact
	{
		Fvector			normal;
		Fvector			car_velocity;
		Fvector			slide_axis;
		float			separation_bias;
		float			ram_scale;
		float			mutant_push_speed;
		float			min_car_speed;
		float			max_push_speed;
		float			slide_scale;
		float			min_slide_speed;
		float			slide_lock_ms;
		float			slide_flip;
		float			slide_confirm_ms;
		float			slide_memory_ms;
		float			side_bias;
		float			start_push_speed;
		bool			body_contact;
		shared_str		car_name;
		bool			car_owned_by_actor;
		float			depth;
		u16				geom_bone;
		bool			near_end;
		bool			has_parent_collision;
	};

	SCarContact			m_car_contact;
	u32					m_car_contact_end;
	u64					m_car_contact_step;
	bool				m_car_contact_active;
	float				m_ram_push_scale_override;
	bool				m_ram_push_scale_resolved;
	const char*			m_car_damage_debug_last_reason;
	u32					m_car_damage_debug_last_time;
	u32					m_car_body_contact_time;
	float				m_car_slide_speed;
	float				m_car_slide_tangent;
	bool				m_car_slide_tangent_valid;
	Fvector				m_car_slide_direction;
	bool				m_car_slide_direction_valid;
	u32					m_car_slide_direction_time;
	u32					m_car_slide_direction_expire;
	u32					m_car_slide_opposite_time;
	u32					m_car_face_switch_time;
	u32					m_car_slide_debug_time;
	float				m_car_slide_progress_side;
	u32					m_car_slide_progress_time;
	bool				m_car_slide_progress_valid;
	float				m_car_slide_stall_time;
	u32					m_car_slide_escape_until;

	Fvector				vPathPoint;
	Fvector				_vPathDir;
	int					m_path_size;
	int					m_start_index;


	float				m_path_distance;
	u16					m_material;

	float				fLastMotionMag;

	float				fActualVelocity;
	float				fContactSpeed;
	SRagdollImpact ContactRagdollImpact;
	float				fLastUpdateTime;
	u32					m_lastSpeedCrashDamageTime;

	
public:
	Fvector				vExternalImpulse;
	bool				bExernalImpulse;
	bool				bSleep;
	bool				bNonInteractiveMode;
	bool				gcontact_Was;			// Приземление
	float				gcontact_Power;			// Насколько сильно ударились
	float				gcontact_HealthLost;	// Скоко здоровья потеряли

public:
	void				AllocateCharacterObject			(CharacterType type)									;
	void				DeleteCharacterObject			()														;
	void				CreateCharacter					()														;		
	void				DestroyCharacter				()														;
	void				Load							(const char* section)										;
#ifdef DEBUG_DRAW
	void				dbg_Draw						();
#endif

	void				SetPLastMaterialIDX			(u16* p);
	const Fvector&		GetVelocity					( )		{ return vVelocity;	}
	const Fvector&		GetPathDir					( )		{ return _vPathDir;	}
	void				SetPathDir					( const Fvector& v);


	void				GetCharacterVelocity		(Fvector& velocity )		;
	float				GetVelocityMagnitude		()		{ return vVelocity.magnitude();	}
	float				GetVelocityActual			()		{ return fActualVelocity;	}
	float				GetXZVelocityActual			()		{ return dXZMag(vVelocity);}
	float				GetActVelProj				(const Fvector & dir){return vVelocity.dotproduct(dir);}
	float				GetActVelInGoingDir			(){float r= GetActVelProj(GetPathDir());return r>0.f ? r : 0.f;}
	float				GetXZActVelInGoingDir		(){
															float r= dXZDot(GetPathDir(),vVelocity);
															return r>EPS_L ? r : 0.f;
														}
	void				GetSmoothedVelocity			(Fvector& v);
	float				GetContactSpeed				()		{ return fContactSpeed; }
	const SRagdollImpact& GetContactRagdollImpact() const { return ContactRagdollImpact; }
	float				GetMinCrashSpeed			() const { return fMinCrashSpeed; }
	float				GetMaxCrashSpeed			() const { return fMaxCrashSpeed; }
	float				GetEffectiveCrashMin		() const { return m_effective_crash_min; }
	float				GetEffectiveCrashMax		() const { return m_effective_crash_max; }
	float				GetCollisionDamageFactor	() const { return fCollisionDamageFactor; }
	void				GroundNormal				(Fvector &norm)					;
	CPHSynchronize*		GetSyncItem					()								;
	void				Freeze						()								;
	void				UnFreeze					()								;
	void				SetVelocity					(float x, float y, float z)	{SetVelocity(Fvector().set(x,y,z));}
	void				SetVelocity					(const Fvector& v)	{vVelocity.set(v);SetCharacterVelocity(v);}
	void				SetCharacterVelocity		(const Fvector& v)					;									
	void				SetPhysicsRefObject			(CPhysicsShellHolder* ref_object)	;
	IPhysicsShellHolder*PhysicsRefObject			();
	void				SetNonInteractive			(bool v);
	void				CalcMaximumVelocity			(Fvector& /**dest/**/, Fvector& /**accel/**/, float /**friction/**/){};
	void				CalcMaximumVelocity			(float& /**dest/**/, float /**accel/**/, float /**friction/**/){};
	void				ActivateBox					(DWORD id, bool Check = false);
	bool				ActivateBoxDynamic			(DWORD id,int num_it=9,int num_steps=5,float resolve_depth=0.01f);
	virtual void				InterpolateBox				(DWORD id,float k) override;
	EEnvironment		Environment					( )			{ return eEnvironment; }
	EEnvironment		OldEnvironment				( )			{ return eOldEnvironment; }
	virtual const Fbox&			Box							( ) override { return aabb; }
	DWORD				BoxID						( )const	{ return m_dwCurBox;}
	virtual const Fbox*			Boxes						( ) override {return boxes;}
	float				FootRadius					( )			;
	void				CollisionEnable 			(bool enable);
	void				CollisionDynamicEnable(bool enable);
	void				SetBox						(DWORD id, const Fbox &BB)	{ boxes[id].set(BB); aabb.set(BB); }
	void				SetMass						(float M);	

	float				GetMass					()						{ return fMass;	}
	void				SetCrashSpeeds			(float min, float max)  {	fMinCrashSpeed	= min; 	fMaxCrashSpeed	= max; 	}

	void				SetPosition				(const Fvector &P);
	void				GetPosition				(Fvector &P);
	void				GetCharacterPosition	(Fvector &P);
	void				InterpolatePosition		(Fvector	&P);
	bool				TryPosition				(Fvector& pos);
	bool				IsCharacterEnabled		();
	void				DisableCharacter		();
	void				Calculate				(Fvector& vAccel,const Fvector& camDir, float ang_speed, float jump, float dt, bool bLight);
	void				Calculate				(const xr_vector<DetailPathManager::STravelPathPoint>& path, //in path
												float speed,						 //in speed
												u32& travel_point,					 //in- travel start, out - current trev point
												float& precesition					 //in- tolerance, out - precesition
												);
	void				AddControlVel			(const Fvector& vel);
	void				SetVelocityLimit		(float val);
	float				VelocityLimit			();
	void				PathNearestPoint		(const xr_vector<DetailPathManager::STravelPathPoint>	&path,		//in path
												 const Fvector					&new_position,  //in position
												 int							&index,			//out nearest
												 bool							&type          //out type
												);	//return nearest point
	void				PathNearestPointFindUp(const xr_vector<DetailPathManager::STravelPathPoint>		&path,			//in path
											   const Fvector					&new_position,  //in position
											   int								&index,			//out nearest
											   float							radius,			//in exit radius
											   bool								&near_line      //out type
											   );
	void				PathNearestPointFindDown(const xr_vector<DetailPathManager::STravelPathPoint>	&path,			//in path
												 const Fvector					&new_position,  //in position
												 int							&index,			//out nearest
												 float							radius,			//in exit radius
												 bool							&near_line      //out type
												 );

	void				PathDIrPoint			(const xr_vector<DetailPathManager::STravelPathPoint>				&path,		//in path
															 int							index,			//in index
															 float							distance,	//in distance
															 float							precesition,//in precesition
															 Fvector						&dir        //out dir
															 );
	void				PathDIrLine				(const xr_vector<DetailPathManager::STravelPathPoint>	&path,		//in path
												int								index,		//in point
												float							distance,	//in distance
												float							precesition,//in precesition
												Fvector							&dir        //out dir
												);
	void				CorrectPathDir			(const Fvector &real_path_dir,const xr_vector<DetailPathManager::STravelPathPoint> & path,int index,Fvector &corrected_path_dir);

	//	void				Move					(Fvector& Dest, Fvector& Motion, bool bDynamic=false){};
	void				SetApplyGravity			(bool flag)																;
	void				GetDeathPosition		(Fvector& pos)															;
	void				SetEnvironment			( int enviroment,int old_enviroment);
	void				SetFrictionFactor		(float f);
	float				GetFrictionFactor		();
	void				MulFrictionFactor		(float f);
	void				ApplyImpulse			(const Fvector& dir,const float P)										;
	void				ApplyHit				(const Fvector& dir,const float P,ALife::EHitType hit_type)				;
	void				SetJumpUpVelocity		(float velocity)														;
	void				EnableCharacter			()																		;
	void				SetOjectContactCallback (ObjectContactCallbackFun* callback)									;
	void				SetFootCallBack			(ObjectContactCallbackFun* callback)									;
	static bool			BorderTraceCallback(const collide::rq_result& result, LPVOID params);
	ObjectContactCallbackFun* ObjectContactCallback()			;
	u16					ContactBone				()				;
	const ICollisionDamageInfo	*CollisionDamageInfo ()const	;
		ICollisionDamageInfo	*CollisionDamageInfo ();
	void				GetDesiredPos			(Fvector& dpos)	;
	bool				CharacterExist			() const		;	
	void				update_last_material	()				;
	u16					injurious_material_idx	()				;
	CPHMovementControl(CObject* parent);
	virtual ~CPHMovementControl(void) override;

	virtual IPHCharacter		*character				() override {		return m_character; };
	void				NetRelcase				( CObject* O );
private:
	virtual void				actor_calculate			(Fvector& vAccel,const Fvector& camDir, float ang_speed, float jump, float dt, bool bLight) override;
	void				UpdateCollisionDamage	( );
	bool				MakeJumpPath			(xr_vector<DetailPathManager::STravelPathPoint> & out_path, 
												 u32 & travel_point,
												 Fvector & dist_to_enemy);
};

#endif