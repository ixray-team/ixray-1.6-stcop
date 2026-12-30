#pragma once

class CPHContact;

class ICollisionDamageReceiver
{
public:

	virtual		void	CollisionHit( ALife::_OBJECT_ID source_id, u16 bone_id, float power, const Fvector &dir, Fvector &pos )	=0;
	// Optional local motion sample for cosmetic vehicle deformation only.
	virtual bool WantsPointImpact(u16 Bone) const { return false; }
	virtual void CollisionHitWithPointPower(ALife::_OBJECT_ID Source, u16 Bone, float Power, const Fvector& Direction, Fvector& Position, float PointPower, const CPHContact* /*Contact*/, bool /*First*/)
	{
		CollisionHit(Source, Bone, Power, Direction, Position);
	}
protected:
	virtual				~ICollisionDamageReceiver()	{};
};

#if defined(IXRAY_UNIT_TEST) && !defined(IXRAY_PHYSICS_BOX3D)
XRPHYSICS_API bool ValidatePointImpactForTest();
#endif

struct SGameMtl;
XRPHYSICS_API void 	DamageReceiverCollisionCallback	(bool& do_colide,bool bo1,CPHContact& contact,SGameMtl* material_1,SGameMtl* material_2);
XRPHYSICS_API void 	BreakableObjectCollisionCallback(bool& do_colide,bool bo1,CPHContact& contact,SGameMtl* material_1,SGameMtl* material_2);