#include "StdAfx.h"

#include "alife_space.h"
#include "icollisiondamagereceiver.h"
#include "IPhysicsShellHolder.h"

#include "ExtendedGeom.h"
#include "MathUtilsOde.h"
#ifdef IXRAY_UNIT_TEST
#include "../../3rd-party/ode/ode/src/objects.h"
#endif

#include "../../xrEngine/GameMtlLib.h"



namespace
{
	float PointImpactEnergy(dBodyID First, dBodyID Second, const dContactGeom& Contact)
	{
		// Match E_NL's reduced mass and normal convention, but sample both
		// velocities at the shared world point, including angular motion.
		const auto Speed = [&](dBodyID Body)
		{
			if (!Body)
			{
				return 0.f;
			}
			dVector3 Velocity;
			dBodyGetPointVel(Body, Contact.pos[0], Contact.pos[1], Contact.pos[2], Velocity);
			return float(dDOT(Velocity, Contact.normal));
		};
		const float Approach = Speed(Second) - Speed(First);
		if (!(Approach > 0.f))
		{
			return 0.f;
		}
		dMass Mass;
		dBodyGetMass(First ? First : Second, &Mass);
		float Reduced = Mass.mass;
		if (First && Second)
		{
			dBodyGetMass(Second, &Mass);
			Reduced *= Mass.mass / (Reduced + Mass.mass);
		}
		return 0.5f * Reduced * Approach * Approach;
	}
}

#ifdef IXRAY_UNIT_TEST
XRPHYSICS_API bool ValidatePointImpactForTest()
{
	dxBody Body{};
	Body.mass.mass = 2.f;
	Body.lvel[1] = -2.f;
	dContactGeom Contact{};
	Contact.normal[1] = 1.f;
	Contact.pos[0] = 2.f;
	if (!fsimilar(PointImpactEnergy(&Body, nullptr, Contact), E_NL(&Body, nullptr, Contact.normal)))
	{
		return false;
	}
	// The centre is rising but the end of the vehicle is striking the ground.
	Body.lvel[1] = 1.f;
	Body.avel[2] = -3.f;
	if (E_NL(&Body, nullptr, Contact.normal) != 0.f || !fsimilar(PointImpactEnergy(&Body, nullptr, Contact), 25.f))
	{
		return false;
	}
	Contact.normal[1] = -1.f;
	if (!fsimilar(PointImpactEnergy(nullptr, &Body, Contact), 25.f))
	{
		return false;
	}
	dxBody Other{};
	Other.mass.mass = 2.f;
	Other.avel[2] = -1.f;
	if (!fsimilar(PointImpactEnergy(&Other, &Body, Contact), 4.5f))
	{
		return false;
	}
	Contact.pos[0] = -2.f;
	return PointImpactEnergy(nullptr, &Body, Contact) == 0.f;
}
#endif

void DamageReceiverCollisionCallback(bool& do_colide,bool bo1,CPHContact& contact,SGameMtl* material_1,SGameMtl* material_2)
{
	dContact& c = contact.Native();
	if(material_1->Flags.test(SGameMtl::flPassable)||material_2->Flags.test(SGameMtl::flPassable))return;
	dBodyID						b1					=	dGeomGetBody(c.geom.g1)	;
	dBodyID						b2					=	dGeomGetBody(c.geom.g2) ;
	dxGeomUserData				*ud_self			=	bo1 ? retrieveGeomUserData(c.geom.g1):retrieveGeomUserData(c.geom.g2);
	dxGeomUserData				*ud_damager			=	bo1 ? retrieveGeomUserData(c.geom.g2):retrieveGeomUserData(c.geom.g1);
	
	SGameMtl					*material_self		=	bo1 ? material_1:material_2;
	SGameMtl					*material_damager	=	bo1 ? material_2:material_1;
	VERIFY						(ud_self);
	IPhysicsShellHolder			*o_self			=	ud_self->ph_ref_object;
	IPhysicsShellHolder			*o_damager		=	nullptr;if(ud_damager)o_damager=ud_damager->ph_ref_object;
	auto							source_id		=	o_damager ? o_damager->ObjectID():ALife::INVALID_OBJECT_ID;

	//CPHCollisionDamageReceiver	*dr	= static_cast<CPhysicsShellHolder*>( o_self )->PHCollisionDamageReceiver();
	ICollisionDamageReceiver	*dr	= ( o_self )->ObjectPhCollisionDamageReceiver();
	VERIFY2(dr,"wrong callback");
	
	float damager_material_factor = material_damager->fBounceDamageFactor;

	if( ud_damager&&ud_damager->ph_object&&
		ud_damager->ph_object->CastType() == CPHObject::tpCharacter )
		o_damager->BonceDamagerCallback( damager_material_factor );

		//CCharacterPhysicsSupport* phs=static_cast<CPhysicsShellHolder*>(o_damager)->character_physics_support();
		//if(phs->IsSpecificDamager())damager_material_factor=phs->BonceDamageFactor();


	float dfs=(material_self->fBounceDamageFactor+damager_material_factor);
	if(fis_zero(dfs)) return;
	Fvector dir;dir.set(*(Fvector*)c.geom.normal);
	Fvector pos;
	pos.sub(*(Fvector*)c.geom.pos,*(Fvector*)dGeomGetPosition(bo1 ? c.geom.g1:c.geom.g2));//it is not true pos in bone space

	const float Power = E_NL(b1, b2, c.geom.normal) * damager_material_factor / dfs;
	if (dr->WantsPointImpact(ud_self->bone_id))
	{
		const float PointPower = PointImpactEnergy(b1, b2, c.geom) * damager_material_factor / dfs;
		dr->CollisionHitWithPointPower(source_id, ud_self->bone_id, Power, dir, pos, PointPower, &contact, bo1);
	}
	else
	{
		dr->CollisionHit(source_id, ud_self->bone_id, Power, dir, pos);
	}
	
}


void BreakableObjectCollisionCallback(bool&/**do_colide/**/,bool bo1,CPHContact& contact,SGameMtl * /*material_1*/,SGameMtl * /*material_2*/)
{
	dContact& c = contact.Native();
	dxGeomUserData* usr_data_1= retrieveGeomUserData(c.geom.g1);
	dxGeomUserData* usr_data_2=retrieveGeomUserData(c.geom.g2);
	VERIFY( usr_data_1 );
	VERIFY( usr_data_2 );
	//CBreakableObject* this_object	= 0;
	ICollisionDamageReceiver* damag_receiver	= 0;
	

	

	dBodyID	body	= 0;
	float norm_sign = 0;
	
	if(bo1)
	{
		VERIFY( usr_data_1->ph_ref_object );
		damag_receiver	= usr_data_1->ph_ref_object->ObjectPhCollisionDamageReceiver();
		body = dGeomGetBody( c.geom.g2 );
		norm_sign=-1.f;
	} 
	else
	{
		VERIFY( usr_data_2->ph_ref_object );
		damag_receiver	= usr_data_2->ph_ref_object->ObjectPhCollisionDamageReceiver();
		body = dGeomGetBody( c.geom.g1 );
		norm_sign=1.f;
	}
	VERIFY( damag_receiver );
	
/*

	CBreakableObject* this_object1	= 0;
	CBreakableObject* this_object2	= 0;
	VERIFY( usr_data_1 );
	VERIFY( usr_data_2 );
	this_object1 = smart_cast<CBreakableObject*>( usr_data_1->ph_ref_object );
	this_object2 = smart_cast<CBreakableObject*>( usr_data_2->ph_ref_object );
	if(
		usr_data_1&&
		usr_data_1->ph_ref_object&&
		this_object1
		)
	{
			body=dGeomGetBody(c.geom.g2);
			if(!body) return;
			this_object = this_object1;
			norm_sign=-1.f;
	}
	else if(
		usr_data_2&&
		usr_data_2->ph_ref_object&&
		this_object2
		)
	{
			body=dGeomGetBody(c.geom.g1);
			if(!body) return;
			this_object = this_object2;
			norm_sign=1.f;
	}
	else return;

	*/
	//if(!this_object->m_pUnbrokenObject) return;

	float c_damage=E_NlS(body,c.geom.normal,norm_sign);
	Fvector dir	= Fvector().set(-c.geom.normal[0]*norm_sign,-c.geom.normal[1]*norm_sign,-c.geom.normal[2]*norm_sign);
	Fvector pos	= Fvector().set(c.geom.pos[0],c.geom.pos[1],c.geom.pos[2]);

	damag_receiver->CollisionHit( ALife::INVALID_OBJECT_ID, u16(-1), c_damage, dir, pos );
	
	//VERIFY( this_object->m_pUnbrokenObject );



	//if(this_object->m_damage_threshold<c_damage&&
	//	this_object->m_max_frame_damage<c_damage
	//	){
	//		this_object->b_resived_damage=true;
	//		this_object->m_max_frame_damage=c_damage;
	//		//this_object->m_contact_damage_pos.set(c.geom.pos[0],c.geom.pos[1],c.geom.pos[2]);
	//		this_object->m_contact_damage_pos.set( pos );
	//		//this_object->m_contact_damage_dir.set(-c.geom.normal[0]*norm_sign,-c.geom.normal[1]*norm_sign,-c.geom.normal[2]*norm_sign);
	//		this_object->m_contact_damage_dir.set( dir );
	//	}
}

