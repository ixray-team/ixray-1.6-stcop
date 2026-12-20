#pragma once

namespace PAPI
{
	enum PActionEnum
	{
		PAAvoidID,			// Avoid entering the domain of space.
		PABounceID,			// Bounce particles off a domain of space.
		PACallActionListID_obsolette,	// 
		PACopyVertexBID,	// Set the secondary position from current position.
		PADampingID,		// Dampen particle velocities.
		PAExplosionID,		// An Explosion.
		PAFollowID,			// Accelerate toward the previous particle in the effect.
		PAGravitateID,		// Accelerate each particle toward each other particle.
		PAGravityID,		// Acceleration in the given direction.
		PAJetID,			// 
		PAKillOldID,		// 
		PAMatchVelocityID,	// 
		PAMoveID,			// 
		PAOrbitLineID,		// 
		PAOrbitPointID,		// 
		PARandomAccelID,	// 
		PARandomDisplaceID,	// 
		PARandomVelocityID,	// 
		PARestoreID,		// 
		PASinkID,			// 
		PASinkVelocityID,	// 
		PASourceID,			// 
		PASpeedLimitID,		// 
		PATargetColorID,	// 
		PATargetSizeID,		// 
		PATargetRotateID,	// 
		PATargetRotateDID,	// 
		PATargetVelocityID,	// 
		PATargetVelocityDID,// 
		PAVortexID,			// 
        PATurbulenceID,     //
        PAScatterID, 	    //
		// Binders
		PABindVelocityValueID,
		PABindRotationValueID,
		PABindSizeValueID,
		PABindColorValueID,
		PABindColorAlphaID,
		// Animators
		PAColorAnimatorID,
		PASizeAnimatorID,
		PAVelocityAnimatorID,
		PAVelocityRotationAnimatorID,
		action_enum_force_dword = u32(-1)
	};

	IC bool IsValidAction(PActionEnum action)
	{
		return action != PActionEnum::PACallActionListID_obsolette;
	}

	struct ParticleAction;
}

class IGame_Level;
class ISpatial_DB;

struct SParticleLevelContext
{
	IGame_Level* Level = nullptr;
	ISpatial_DB* Spatial = nullptr;
};

class IParticleCustom
{
public:
	virtual ~IParticleCustom() {;}

	virtual void	UpdateParent		(const Fmatrix& m, const Fvector& velocity, bool bXFORM)=0;
	virtual void	OnFrame				(u32 dt)=0;

	virtual void	UpdateCache			() {;}

	virtual void	Play				()=0;
	virtual void	Stop				(bool bDefferedStop=true)=0;
	virtual bool	IsPlaying			()=0;

	virtual u32		SpriteCount			()=0;

	virtual float	GetTimeLimit		()=0;
	virtual bool	IsLooped			(){return GetTimeLimit()<0.f;}
	
	virtual const shared_str	Name		()=0;
	virtual void	SetHudMode			(bool b)=0;
	virtual bool	GetHudMode			()=0;
	// Uniform size multiplier relative to the authored PE size domains.
	virtual void SetScale(float Scale) = 0;
	virtual void SetOpacity(float Opacity) = 0;
	// Overrides the authored PASource parent_motion multiplied into the parent velocity.
	// Negative restores the authored per-source value.
	virtual void SetParentMotionOverride(float Value) = 0;
	virtual float GetScale() = 0;

	virtual void	SetLiveUpdate		(bool b)=0;
	virtual bool	GetLiveUpdate		()=0;

	virtual PAPI::ParticleAction* FindPA(shared_str PEName, PAPI::PActionEnum Action) = 0;
	virtual void SetLevelContext(const SParticleLevelContext&) {}
	virtual const SParticleLevelContext* GetLevelContext() const { return nullptr; }

	virtual IParticleCustom* dcast_ParticleCustom() { return this; }
};
