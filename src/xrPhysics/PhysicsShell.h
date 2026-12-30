#ifndef PhysicsShellH
#define PhysicsShellH
#pragma once

class CPHContact;

#include "PHDefs.h"
#include "PhysicsCommon.h"
#include "ICollideValidator.h"
#include "../xrEngine/AI/alife_space.h"
//#include "script_export_space.h"
#include "../xrEngine/IPhysicsShell.h"
#include "../xrEngine/VisMask.h"
#include "iphysics_scripted.h"
#include "../../3rd-party/ode/include/ode/common.h"

class CPhysicsJoint;
class CPhysicsElement;
class CPhysicsShell;
class CPHFracture;
class CPHJointDestroyInfo;
class CODEGeom;
class CPHSynchronize;
class IPhysicsShellHolder;
class CGameObject;
class NET_Packet;
struct SBoneShape;
struct NearestToPointCallback;
class  CPHShellSplitterHolder;
class IKinematics;
typedef u32	CLClassBits;
typedef u32	CLBits;



enum motion_history_state
{
	mh_clear = 0,
	mh_unspecified,
	mh_not_clear,
};

struct physicsBone
{
	CPhysicsJoint* joint;
	CPhysicsElement* element;
	physicsBone()
	{
		joint=NULL;
		element=NULL;
	}
};

using BONE_P_MAP = xr_map<u16, physicsBone>;
using BONE_P_PAIR_IT = BONE_P_MAP::iterator;
using BONE_P_PAIR_CIT = const BONE_P_MAP::iterator;

// ABSTRACT:
class	CPhysicsBase	;
extern	XRPHYSICS_API void	get_box( const CPhysicsBase*	shell, const	Fmatrix& form,	Fvector&	sz, Fvector&	c );

class	XRPHYSICS_API	CPhysicsBase:
	public iphysics_scripted_class
{

public:
	Fmatrix						mXFORM																																							;					// In parent space
public:
	virtual		void			Activate								(const Fmatrix& m0, float dt01, const Fmatrix& m2,bool disable=false)													= 0;
	virtual		void			Activate								(const Fmatrix &transform,const Fvector& lin_vel,const Fvector& ang_vel,bool disable=false)								= 0;
	virtual		void			Activate								(bool disable=false, bool not_set_bone_callbacks = false)																= 0;
	virtual		void			Activate								(const Fmatrix& form,bool disable=false)																				= 0;
	virtual	const	Fmatrix		&XFORM									()const																													{ return mXFORM; }
	virtual		void			get_xform								( Fmatrix& form ) const	{ form.set( XFORM() ); }
	virtual		void	_BCL	InterpolateGlobalTransform				(Fmatrix* m)																											= 0;
//	virtual		void			GetGlobalTransformDynamic				(Fmatrix* m) const																										= 0;
	virtual		void			InterpolateGlobalPosition				(Fvector* v)																											= 0;

	virtual		void			net_Import								(NET_Packet& P)																											= 0;
	virtual		void			net_Export								(NET_Packet& P)																											= 0;
	virtual		void			GetGlobalPositionDynamic				(Fvector* v)																											= 0;
	virtual		bool			isBreakable								()																														= 0;
	virtual		bool			isEnabled								() const																												= 0;
	virtual		bool			isActive								() const																												= 0;
	virtual		bool			isFullActive							() const																														= 0;
	virtual		void			Deactivate								()																														= 0;
	virtual		void			Enable									()																														= 0;
	virtual		void			ResetInterpolation						()																														{}
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void			setMass									(float M)																												= 0;
	virtual		void			setDensity								(float M)																												= 0;
	virtual		float			getMass									()																														= 0;
	virtual		float			getDensity								()																														= 0;
	virtual		float			getVolume								()																														= 0;
	virtual		void			get_Extensions							( const Fvector& axis, float center_prg, float& lo_ext, float& hi_ext )	const											= 0;
	virtual		void			get_Box									( Fvector&	sz, Fvector&	c )const																					{ get_box( this, mXFORM, sz, c ); }
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void			applyForce								(const Fvector& dir, float val)																							= 0;
	virtual		void			applyForce								(float x,float y,float z)																								= 0;
	virtual		void			applyImpulse							(const Fvector& dir, float val)																							= 0;
	virtual		void			setTorque								(const Fvector& torque)																									= 0;
	virtual		void			setTorqueNoWake							(const Fvector& torque)																									{ setTorque(torque); }
	virtual		void			setForce								(const Fvector& force)																									= 0;
	virtual		void	_BCL	applyGravityAccel						(const Fvector& accel)																									= 0;
	virtual		void			SetAirResistance						(float linear=default_k_l, float angular=default_k_w)																	= 0;
	virtual		void			GetAirResistance						(float	&linear, float &angular)																						= 0;
	virtual		void			set_DynamicLimits						(float l_limit=default_l_limit,float w_limit=default_w_limit)															= 0;
	virtual		void			set_DynamicScales						(float l_scale=default_l_scale,float w_scale=default_w_scale)															= 0;
	virtual		void			set_ContactCallback						(ContactCallbackFun* callback)																							= 0;
	virtual		void			set_ObjectContactCallback				(ObjectContactCallbackFun* callback)																					= 0;
	virtual		void			SetAnimated								( bool v )																												= 0;
	virtual		void			add_ObjectContactCallback				(ObjectContactCallbackFun* callback)																					= 0;
	virtual		void			remove_ObjectContactCallback			(ObjectContactCallbackFun* callback)																					= 0;
	virtual		void			set_CallbackData						(void * cd)																												= 0;
	virtual		void			*get_CallbackData						()																														= 0;
	virtual		void			set_PhysicsRefObject					(IPhysicsShellHolder* ref_object)																						= 0;
//	virtual		void			get_LinearVel							(Fvector& velocity) const																								= 0;
//	virtual		void			get_AngularVel							(Fvector& velocity)	const																								= 0;
	virtual		void			set_LinearVel							(const Fvector& velocity)																								= 0;
	virtual		void			set_AngularVel							(const Fvector& velocity)																								= 0;
	virtual		void			TransformPosition						(const Fmatrix &form, motion_history_state history_state)																									= 0;
	virtual		void			set_ApplyByGravity						(bool flag)																												= 0;
	virtual		bool			get_ApplyByGravity						()																														= 0;

	virtual		void			SetMaterial								(u16 m)																													= 0;
	virtual		void			SetMaterial								(const char* m)																												= 0;
	virtual		void			set_DisableParams						(const SAllDDOParams& params)																							= 0;
	virtual		void			SetTransform							(const Fmatrix& m0, motion_history_state history_state )																= 0;
#ifdef		DEBUG
	virtual		void			dbg_draw_velocity						( float scale, u32 color )																								= 0;
	virtual		void			dbg_draw_force							( float scale, u32 color )																								= 0;
	virtual		void			dbg_draw_geometry						( float scale, u32 color, Flags32 flags = Flags32().assign( 0 ) ) const													= 0;
#endif
	virtual	~CPhysicsBase							() override {};
};

// ABSTRACT:
// Element is fully Rigid and consists of one or more forms, such as sphere, box, cylinder, etc.
class	XRPHYSICS_API	CPhysicsElement	: 
	public CPhysicsBase,
	public IPhysicsElement
{

public:
				u16								m_SelfID																						;
	// Initial condition for a released body. Normal per-step velocity limits still apply.
	virtual void SetLaunchVelocity(const Fvector& Velocity) = 0;
	virtual		CPhysicsShell					*PhysicsShell							()																													= 0;
	virtual	void							set_ContactCallback						(ContactCallbackFun	*callback) override = 0;
	virtual		IPhysicsShellHolder				*PhysicsRefObject						()																													= 0;
	virtual		void							add_Sphere								(const Fsphere&		V)																								= 0;
	virtual		void							add_Box									(const Fobb&		V)																								= 0;
	virtual		void							add_Cylinder							(const Fcylinder&	V)																								= 0;
	virtual		void							add_Shape								(const SBoneShape& shape)																							= 0;
	virtual		void							add_Shape								(const SBoneShape& shape,const Fmatrix& offset)																		= 0;
	virtual		CODEGeom						*last_geom								()																													= 0;
	virtual		CODEGeom*						geometry								( u16 i )																											= 0;
	virtual		void							add_geom								( CODEGeom* g )																										= 0;
	virtual		void							remove_geom								( CODEGeom* g )																										= 0;
	virtual	const IPhysicsGeometry*				geometry								( u16 i )const override = 0;
#ifdef	DEBUG
	virtual		CPhysicsElement*				parent_element							()																													= 0;
#endif
	virtual		bool							has_geoms								()																													= 0;
	virtual		void							add_Mass								(const SBoneShape& shape,const Fmatrix& offset,const Fvector& mass_center,float mass,CPHFracture* fracture=NULL)	= 0;
	virtual		void							set_ParentElement						(CPhysicsElement* p)																								= 0;
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void							set_BoxMass								(const Fobb& box, float mass)																						= 0;	
	virtual		void							setMassMC								(float M,const Fvector& mass_center)																				= 0;
	virtual		void							applyImpulseVsMC						(const Fvector& pos,const Fvector& dir, float val)																	= 0;
	virtual		void							applyImpulseVsGF						(const Fvector& pos,const Fvector& dir, float val)																	= 0;
	virtual		void							applyImpulseTrace						(const Fvector& pos, const Fvector& dir, float val,const u16 id)													= 0;
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void							setDensityMC							(float M,const Fvector& mass_center)																				= 0;
	virtual		void							set_local_mass_center					(const Fvector &mc )																								= 0;
	virtual		void							setQuaternion							(const Fquaternion& quaternion)																						= 0;
	virtual		u16								setGeomFracturable						(CPHFracture &fracture)																								= 0;
	virtual		CPHFracture						&Fracture								(u16 num)																											= 0;
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual	u16								numberOfGeoms							()const override = 0;
	virtual				dBodyID					get_body								()																													{ return nullptr; }
	virtual	const	Fvector					&mass_Center							()const override = 0;
	virtual		const	Fvector					&local_mass_Center						()																													= 0;
	virtual		float							getRadius								()																													= 0;
	virtual		void							SetCollisionRadius						(float radius)																											{}
	virtual		void							GetGlobalTransformDynamic				(Fmatrix* m) const																									= 0;
	virtual		void							get_MaxAreaDir							(Fvector& dir)																										= 0;
	virtual		ObjectContactCallbackFun		*get_ObjectContactCallback				()																													= 0;
	virtual		void							Fix										()																													= 0;
	virtual		void							ReleaseFixed							()																													= 0;
	virtual		bool							isFixed									()																													= 0;
////////////////////////////////////////////////////////////////IPhysicsElement////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual	const	Fmatrix						&XFORM									()							const override { return CPhysicsBase::XFORM(); }
	//virtual		void		_BCL				CalculateBoneTransform					( Fmatrix &bone_transform )const																= 0;
	virtual		void							GetPointVel								( Fvector	 &res_vel, const Fvector & point ) const																= 0;
	// Raw body access for per-step vehicle code: no velocity limits, no enabled checks and no
	// shell wake-up, unlike set_LinearVel, get_AngularVel or Enable.
	virtual		bool							HasBody									() const																											= 0;
	virtual		void							WakeBody								()																													= 0;
	// Velocities in the body frame.
	virtual		void							GetBodyLocalVelocity					(Fvector& Linear, Fvector& Angular) const																			= 0;
	virtual		void							SetBodyLocalLinearVel					(const Fvector& Linear)																								= 0;
	virtual		void							SetBodyLocalAngularVel					(const Fvector& Angular)																							= 0;
	// World-space angular velocity change for an angular impulse. Does not modify the body.
	virtual Fvector AngularImpulseResponse(const Fvector& Impulse) const = 0;
	// Turns the body about a global axis through its origin without changing its velocity.
	virtual		void							RotateBody								(const Fvector& Axis, float Angle)																					= 0;
//	virtual			void						get_LinearVel							( Fvector& velocity )		const																					{ get_LinearVel( velocity ); }
//	virtual			void						get_AngularVel							( Fvector& velocity )		const																					{ get_AngularVel( velocity ); }
	virtual	void						get_Box									( Fvector&	sz, Fvector& c )const override { return	CPhysicsBase::get_Box( sz, c ); }
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual	~CPhysicsElement						() override {};
//	DECLARE_SCRIPT_REGISTER_FUNCTION
};

//ABSTRACT:
// Joint between two elements 

class	XRPHYSICS_API CPhysicsJoint:
	public	iphysics_scripted_class
{

public:
	bool bActive ;
	//coordinate system 
	enum eVs : u8
	{								
		vs_first	,			//in first local
		vs_second	,			//in second local 
		vs_global				//in global		
	};

	//joint type
	enum enumType
	{										
		ball			,					// ball-socket
		hinge			,					// standart hinge 1 - axis
		hinge2			,					// for car wheels 2-axes 
		full_control	,					// 3 - axes control (eiler - angles)
		slider			
	};
//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
				enumType				eType																										;          //type of the joint
public:
	virtual	~CPhysicsJoint										() override {};
	virtual		u16					 	BoneID						()																				=0;
	virtual		void					SetBoneID					(u16 bone_id)																	=0;
	virtual		CPhysicsElement*		PFirst_element				()																				=0;
	virtual		CPhysicsElement*		PSecond_element				()																				=0;
	virtual		u16						GetAxesNumber				()																				=0;
	virtual		void 					Activate					()																				=0;
	virtual		void 					Create						()																				=0;
	virtual		void 					RunSimulation				()																				=0;
	virtual		void 					Deactivate					()																				=0;
	virtual		void 					SetBackRef					(CPhysicsJoint** j)																=0;
	virtual		void 					SetAnchor					(const Fvector& position)														=0;
	virtual		void 					SetAxisSDfactors			(float spring_factor,float damping_factor,int axis_num)							=0;
	virtual		void 					SetJointSDfactors			(float spring_factor,float damping_factor)										=0;
	virtual		void					SetJointFudgefactorActive	( float factor )																=0;
	virtual		void 					SetAnchorVsFirstElement		(const Fvector& position)														=0;
	virtual		void 					SetAnchorVsSecondElement	(const Fvector& position)														=0;
//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void					SetAxisDir					(const Fvector& orientation,const int axis_num)									=0;
	virtual		void 					SetAxisDirVsFirstElement	(const Fvector& orientation,const int axis_num)									=0;
	virtual		void 					SetAxisDirVsSecondElement	(const Fvector& orientation,const int axis_num)									=0;
	
//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void 					SetAnchor					(const float x,const float y,const float z)										=0;
	virtual		void 					SetAnchorVsFirstElement		(const float x,const float y,const float z)										=0;
	virtual		void 					SetAnchorVsSecondElement	(const float x,const float y,const float z)										=0;
//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void 					SetAxisDir					(const float x,const float y,const float z,const int axis_num)					=0;
	virtual		void 					SetAxisDirVsFirstElement	(const float x,const float y,const float z,const int axis_num)					=0;
	virtual		void 					SetAxisDirVsSecondElement	(const float x,const float y,const float z,const int axis_num)					=0;

//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void 					SetLimits					(const float low,const float high,const int axis_num)							=0;
	virtual		void 					SetLimitsVsFirstElement		(const float low,const float high,const int axis_num)							=0;
	virtual		void 					SetLimitsVsSecondElement	(const float low,const float high,const int axis_num)							=0;
	virtual		void					SetHiLimitDynamic			(int axis_num, float limit )													=0;
	virtual		void					SetLoLimitDynamic			(int axis_num, float limit )													=0;
//////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual		void 					SetBreakable				(float force, float torque)										  				=0;
	virtual		CPHJointDestroyInfo		*JointDestroyInfo			()																  				=0;
	virtual		bool					isBreakable					()																  				=0;
	virtual		void					SetForceAndVelocity			(const float force,const float velocity=0.f,const int axis_num=-1)				=0;
	virtual		void					GetMaxForceAndVelocity		(float &force,float &velocity,int axis_num)						  				=0;
	virtual		float					GetAxisAngle				(int axis_num)													  				=0;
	virtual		float					GetAxisAngleRate			(int axis_num)																	=0;
	virtual		dJointID				GetDJoint					()																  				{ return nullptr; }
	virtual		void 					GetAxisSDfactors			(float& spring_factor,float& damping_factor,int axis_num)		  				=0;
	virtual		void 					GetJointSDfactors			(float& spring_factor,float& damping_factor)					  				=0;
	virtual		void 					GetLimits					(float& lo_limit,float& hi_limit,int axis_num)					  				=0;
	virtual		void 					GetAxisDir					(int num,Fvector& axis,eVs& vs)									  				=0;
	virtual		void 					GetAxisDirDynamic			(int num,Fvector& axis)											  				=0;
	virtual		void 					GetAnchorDynamic			(Fvector& anchor)												  				=0;
	virtual		bool					IsWheelJoint				()																				=0;
	virtual		bool					IsHingeJoint				()																				=0;
	virtual		void 					SetForce					(const float force,const int axis_num=-1)										=0;
	virtual		void 					SetVelocity					(const float velocity=0.f,const int axis_num=-1)								=0;
	// Signed metres along wheel axis 1. Return false for unsupported joints/backends.
	virtual bool SetSuspensionFreeDroop(float) { return false; }
	virtual bool SetSuspensionBumpLimit(float) { return false; }
	virtual bool GetSuspensionTravel(float&) const { return false; }

	// Parameters of the live native joint, as the ODE dParam* values: axis 0 is the hinge axis or
	// the hinge2 steering axis, axis 1 the hinge2 spin axis. Unlike SetForce, SetVelocity and
	// SetLimits they leave the stored joint description alone and never wake the bodies.
	enum class EParam : u8
	{
		LoStop,
		HiStop,
		Velocity,
		MaxForce,
		FudgeFactor,
		CFM
	};
	virtual		bool					HasNativeJoint				() const																		=0;
	virtual		float					GetNativeParam				(EParam Param, int AxisNum)														=0;
	virtual		void					SetNativeParam				(EParam Param, int AxisNum, float Value)										=0;
	// Re-aims a live hinge along a global axis; the current pose becomes the zero angle.
	virtual		void					SetHingeAxisDynamic			(const Fvector& Axis)															=0;
	// Free play of the hinge2 spin axis in radians; 0 keeps the wheel axes perpendicular.
	virtual		void					SetWheelAxisPlay			(float Play)																	=0;
	virtual		CPhysicsShell*			JointShell					()																				=0;
//	DECLARE_SCRIPT_REGISTER_FUNCTION
};

// ABSTRACT:
class CPHIsland;
class CPhysicsShellAnimator;

// A run-time weld made by CPhysicsShell::CreateWeld; destroying it removes the link.
class XRPHYSICS_API IPHWeld
{
public:
	virtual ~IPHWeld() = default;
};

class	XRPHYSICS_API CPhysicsShell			:
	public CPhysicsBase,
	public IPhysicsShell
{
protected:
					IKinematics					*m_pKinematics																															;
public:
#ifdef DEBUG
					IPhysicsShellHolder			*dbg_obj																																;
#endif
public:
IC					IKinematics					*PKinematics								()																{return m_pKinematics		;}
////////////////////////////////////////////////////IPhysicsShell///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual	const		Fmatrix						&XFORM										()const override { return CPhysicsBase::XFORM(); }
	virtual	const		IPhysicsElement				&Element									( u16 index ) const override { return *get_ElementByStoreOrder( index );	};
virtual				void						GetGlobalTransformDynamic					(Fmatrix* m) 																				= 0;
//virtual			u16							get_ElementsNumber							( )																const	= 0;

///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual			CPhysicsShellAnimator*		PPhysicsShellAnimator						()																							= 0;
					void						set_Kinematics								(IKinematics* p)														{m_pKinematics=p	;}
	virtual			void						set_JointResistance							(float force)																				= 0;
	virtual			void						add_Element									(CPhysicsElement* E)																		= 0;
	virtual			void						add_Joint									(CPhysicsJoint* E)																			= 0;
	virtual			CPHIsland					*PIsland									()																							= 0;
////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////	///////////
	virtual	const	CGID						&GetCLGroup								()const																							= 0;
	virtual			void						RegisterToCLGroup							(CGID g)																					= 0;
	virtual			bool						IsGroupObject								()																							= 0;
	virtual			void						SetIgnoreStatic								()																							= 0;
	virtual			void						SetIgnoreDynamic							()																							= 0;
	virtual			void						SetRagDoll									()																							= 0;
	virtual			void						SetIgnoreRagDoll							()																							= 0;
	virtual			void						SetSelfCollision							(bool Enabled)																				= 0;
	virtual			bool						IsSelfCollision								() const																					= 0;
	virtual			u32							LastSelfCollisionContacts					() const																					= 0;
	virtual		const CLBits&					collide_bits								()const 																					= 0;
	virtual		const _flags<CLClassBits>&		collide_class_bits 							()const 																					= 0;
	virtual			void						CreateShellAnimator							( CInifile const * ini, const char* section )															= 0;
	virtual			void						SetIgnoreAnimated							()																							= 0;
//	virtual			bool						Animated									()																							= 0;
	virtual			void						AnimatorOnFrame								(bool calculate_bones = true)																= 0;
	virtual			void						SetSmall									()																							= 0;
	virtual			void						SetIgnoreSmall								()																							= 0;
	virtual			bool						isFractured									()																							= 0;
	virtual			CPHShellSplitterHolder		*SplitterHolder								()																							= 0;
	virtual			void						SplitterHolderActivate						()																							= 0;
	virtual			void						SplitterHolderDeactivate					()																							= 0;
	virtual			void						SplitProcess								(PHSHELL_PAIR_VECTOR &out_shels)															= 0;
	virtual			void						BlockBreaking								()																							= 0;
	virtual			void						UnblockBreaking								()																							= 0;
	virtual			bool						IsBreakingBlocked							()																							= 0;
	virtual			void						applyImpulseTrace							(const Fvector& pos, const Fvector& dir, float val)											= 0;
	virtual			void						applyImpulseTrace							(const Fvector& pos, const Fvector& dir, float val,const u16 id)							= 0;
	virtual			void						applyHit									(const Fvector& pos, const Fvector& dir, float val,const u16 id,ALife::EHitType hit_type)	= 0;
	virtual			BoneCallbackFun*			GetBonesCallback							()																							= 0;
	virtual			BoneCallbackFun*			GetStaticObjectBonesCallback				()																							= 0;
	virtual			void						Update										()																							= 0;
/////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual			void						get_LinearVel								(Fvector& velocity) const																								= 0;
	virtual			void						get_AngularVel								(Fvector& velocity)	const																								= 0;
///////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	virtual			void						setMass1									(float M)																					= 0;
	virtual			void						SmoothElementsInertia						(float k)																					= 0;
	virtual			void						MassAddBox									( float mass, const Fvector &full_size )													= 0;
	virtual			ELEMENT_STORAGE				&Elements									()																							= 0;
	virtual			CPhysicsElement				*get_Element								(u16 bone_id)																				= 0;
	virtual			CPhysicsElement				*get_Element								(const shared_str & bone_name)																= 0;
	virtual			CPhysicsElement				*get_Element								(const char* bone_name)																			= 0;
	virtual			CPhysicsElement				*get_ElementByStoreOrder					(u16 num)																					= 0;
	virtual	const CPhysicsElement				*get_ElementByStoreOrder					(u16 num) const																				= 0;
	virtual			CPhysicsElement				*get_PhysicsParrentElement					( u16 bone_id )																				= 0;
	virtual	u16							get_ElementsNumber							()const override = 0;
	virtual			CPHSynchronize				*get_ElementSync							(u16 element)																				= 0;
	virtual			CPhysicsJoint				*get_Joint									(u16 bone_id)																				= 0;
	virtual			CPhysicsJoint				*get_Joint									(const shared_str & bone_name)																= 0;
	virtual			CPhysicsJoint				*get_Joint									(const char* bone_name)																			= 0;
	virtual			CPhysicsJoint				*get_JointByStoreOrder						(u16 num)																					= 0;
	virtual			u16							get_JointsNumber							()																							= 0;
	virtual			CODEGeom					*get_GeomByID								(u16 bone_id)																				= 0;
	virtual			void						Freeze										()																							= 0;
	virtual			void						UnFreeze									()																							= 0;
	virtual			void						NetInterpolationModeON						()																							= 0;
	virtual			void						NetInterpolationModeOFF						()																							= 0;
	virtual			void						Disable										()																							= 0;
	virtual			void						DisableCollision							()																							= 0;
	virtual			void						EnableCollision								()																							= 0;
	virtual			bool						IsCollisionDisabled							() const																					= 0;
	virtual			void						SetRemoveCharacterCollLADisable				()																							= 0;
	virtual			void						DisableCharacterCollision					()																							= 0;
	virtual			void						PureStep									(float step = fixed_step)																	= 0;
	virtual			void						SetGlTransformDynamic						(const Fmatrix &form)																		= 0;
	virtual			void						CollideAll									()																							= 0;
	virtual			CPhysicsElement				*NearestToPoint								(const Fvector& point, NearestToPointCallback *cb = 0 )										= 0;
	virtual			void						build_FromKinematics						(IKinematics* K,BONE_P_MAP* p_geting_map=NULL)												= 0;
	virtual			void						preBuild_FromKinematics						(IKinematics* K,BONE_P_MAP* p_geting_map=NULL)												= 0;
	virtual			void						Build										(bool disable=false)																		= 0;
	virtual			void		_BCL			ActivatingBonePoses							(IKinematics &K)																			= 0;
	virtual			void						SetMaxAABBRadius							(float size)																				 {};

	virtual			void						AddTracedGeom								(u16 element=0,u16 geom=0)																	= 0;
	virtual			void						SetAllGeomTraced							()																							= 0;
	virtual			void						ClearTracedGeoms							()																							= 0;
	virtual			void						DisableGeomTrace							()																							= 0;
	virtual			void						EnableGeomTrace								()																							= 0;
	virtual			bool						HasTracedGeoms								()																							= 0;

	virtual			void						RunSimulation								(bool place_current_forms=true)																= 0;
	virtual			void						UpdateRoot									()																							= 0;
	virtual			void            		    ZeroCallbacks								() = 0;
	virtual			void						ResetCallbacks								(u16 id, VisMask& mask) = 0;
	virtual			void						SetCallbacks								( )																							= 0;
	virtual			void						EnabledCallbacks							(bool val)																					= 0;
	virtual			void						ToAnimBonesPositions						( motion_history_state history_state )																							= 0;
	virtual			bool						AnimToVelocityState							(float dt, float l_limit, float a_limit )													= 0;
	virtual 		void						SetBonesCallbacksOverwrite					(bool v)																					= 0;
	virtual			Fmatrix						&ObjectInRoot								()																							= 0;
	virtual			void						ObjectToRootForm							(const Fmatrix& form)							    										= 0;
	virtual			void						SetPrefereExactIntegration					()																							= 0;
	virtual			void						UnSetPrefereExactIntegration				()																							= 0;
	virtual			bool						IsPrefereExactIntegration					() const																						= 0;
	virtual			void						vis_update_activate							()																							= 0;

	// A rigid link between two elements of this shell added at run time (a latched car door).
	// Pending: the elements cannot be linked yet; Impossible: they never can in their current state.
	enum class EWeldState : u8
	{
		Ready,
		Pending,
		Impossible
	};
	virtual			EWeldState					GetWeldState								(CPhysicsElement* Parent, CPhysicsElement* Child)											= 0;
	// Returns null unless GetWeldState is Ready. Delete the weld (xr_delete) outside a physics step.
	virtual			IPHWeld*					CreateWeld									(CPhysicsElement* Parent, CPhysicsElement* Child)											= 0;
	virtual	~CPhysicsShell								() override;
	//build_FromKinematics		in returns elements  & joint pointers according bone IDs;
//	DECLARE_SCRIPT_REGISTER_FUNCTION
	};


class CPHContact;
struct SGameMtl;
XRPHYSICS_API void	StaticEnvironmentCB ( bool& do_colide, bool bo1, CPHContact& contact, SGameMtl* material_1, SGameMtl* material_2 );

// Immutable world-space shape at contact time. Cylinder axis is local Y.
struct SPhysicsImpactShape
{
	enum class Kind : u8 { Box, Sphere, Cylinder };
	Kind Type = Kind::Box;
	Fmatrix Form;
	Fvector HalfSize; // Sphere/cylinder radius in X, cylinder half length in Y.
};
XRPHYSICS_API bool PHGeomGetImpactShape(const CODEGeom* Geom, SPhysicsImpactShape& Shape);

// Operations on an opaque geom handle (CPhysicsElement::geometry, CPhysicsShell::get_GeomByID).
XRPHYSICS_API void	PHGeomGetXform					(const CODEGeom* Geom, Fmatrix& Form);
XRPHYSICS_API void	PHGeomSetBoneId					(CODEGeom* Geom, u16 BoneId);
XRPHYSICS_API void	PHGeomDestroy					(CODEGeom*& Geom);
XRPHYSICS_API void	PHGeomAddObjectContactCallback	(CODEGeom* Geom, ObjectContactCallbackFun* Callback);
#ifdef DEBUG
XRPHYSICS_API void	PHGeomDbgDraw					(const CODEGeom* Geom, float Scale, u32 Color);
#endif

// Implementation creator
XRPHYSICS_API	CPhysicsJoint*				P_create_Joint				(CPhysicsJoint::enumType type ,CPhysicsElement* first,CPhysicsElement* second)								;
XRPHYSICS_API	CPhysicsElement*			P_create_Element			()																											;
XRPHYSICS_API	CPhysicsShell*				P_create_Shell				()																											;
XRPHYSICS_API	CPhysicsShell*				P_create_splited_Shell		()																											;
XRPHYSICS_API	CPhysicsShell*				P_build_Shell				(IPhysicsShellHolder* obj,bool not_active_state,const char*	fixed_bones)												;
XRPHYSICS_API	CPhysicsShell*				P_build_Shell				(IPhysicsShellHolder* obj,bool not_active_state,U16Vec& fixed_bones)												;
XRPHYSICS_API	CPhysicsShell*				P_build_Shell				(IPhysicsShellHolder* obj,bool not_active_state,BONE_P_MAP* bone_map, const char* fixed_bones)							;

extern "C" XRPHYSICS_API	CPhysicsShell*				P_build_Shell				(IPhysicsShellHolder* obj,bool not_active_state,BONE_P_MAP* bone_map = 0, bool not_set_bone_callbacks = false)		;

XRPHYSICS_API	CPhysicsShell*				P_build_SimpleShell			(IPhysicsShellHolder* obj,float mass,bool not_active_state)															;
XRPHYSICS_API	void						ApplySpawnIniToPhysicShell	(CInifile const * ini,CPhysicsShell* physics_shell,bool fixed)														;
				void						fix_bones					(const char*	fixed_bones,CPhysicsShell* shell )																	;

extern "C" XRPHYSICS_API	void				destroy_physics_shell		(CPhysicsShell* &p)																							;

extern "C" XRPHYSICS_API	bool				can_create_phys_shell( string1024 &reason, IPhysicsShellHolder& O );				

struct	NearestToPointCallback
{
	virtual	bool operator() ( CPhysicsElement* e )	=	0;
};
					bool				shape_is_physic					( const SBoneShape& shape );
					bool				has_physics_collision_shapes	( IKinematics& K );
XRPHYSICS_API		void				phys_shell_verify_object_model	( IPhysicsShellHolder& O );



					void				phys_shell_verify_model			( IKinematics& K );
#endif // PhysicsShellH