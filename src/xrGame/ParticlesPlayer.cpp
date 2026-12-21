///////////////////////////////////////////////////////////////
// ParticlesPlayer.cpp
// интерфейс для проигрывания партиклов на объекте
///////////////////////////////////////////////////////////////
#include "StdAfx.h"
#include "ParticlesPlayer.h"
#include "GameObject.h"
#include "../Include/xrRender/Kinematics.h"
#include "ParticlesObject.h"
//-------------------------------------------------------------------------------------
namespace
{
	// Looped effects have no natural end. Let the source emit for a short
	// burst, then silence it while the spawned particles finish.
	constexpr u32 LoopedOneShotBurstMs = 2000;
}
static void generate_orthonormal_basis(const Fvector& dir,Fmatrix &result)
{
	result.identity		();
	result.k.normalize	(dir);
	Fvector::generate_orthonormal_basis(result.k, result.j, result.i);
}
TParticlesPlayer::SParticlesInfo* TParticlesPlayer::SBoneInfo::FindParticles(const shared_str& ps_name)
{
	for(ParticlesInfoListIt it = particles.begin(); it != particles.end(); it++) {
		if(it->ps && it->ps->Name() == ps_name) {
			return &(*it);
		}
	}
	return 0;
}
TParticlesPlayer::SParticlesInfo* TParticlesPlayer::SBoneInfo::AppendParticles(CObject* object, const shared_str& ps_name)
{
	SParticlesInfo* pi	= FindParticles(ps_name);
	if (pi)				return pi;
	particles.push_back	(SParticlesInfo());
	pi					= &particles.back();
	pi->ps				= Particles::Details::Create(*ps_name,false);
	return pi;
}
void TParticlesPlayer::SBoneInfo::StopParticles(const shared_str& ps_name, bool bDestroy)
{
	SParticlesInfo* pi	= FindParticles(ps_name);
	if (pi){
		if(!bDestroy)
			pi->ps->Stop();
		else
			Particles::Details::Destroy(pi->ps);
	}
}

void TParticlesPlayer::SBoneInfo::StopParticles(ALife::_OBJECT_ID sender_id, bool bDestroy)
{
	for (ParticlesInfoListIt it=particles.begin(); it!=particles.end(); it++)
		if (it->sender_id==sender_id && it->ps){
			if(!bDestroy)
			{
				// A deferred stop only silences the source and keeps the object
				// alive until its particles age out. Damage loops must really
				// end, so clear the emitter and cancel the global deadline.
				it->ps->Stop(false);
				it->ps->CancelStopAfter();
			}
			else
				Particles::Details::Destroy(it->ps);
		}
}
//-------------------------------------------------------------------------------------

TParticlesPlayer::TParticlesPlayer() : m_bActiveBones(false)
{
	AppendBone(0);
	SetParentVel(zero_vel);
}

void TParticlesPlayer::InitializeParticleParent(CParticlesObject& Effect, const Fmatrix& Transform) const
{
	// Cars supply velocity from the first emission even with authored parent motion.
	// Other owners start at rest and supply velocity during UpdateParticles.
	if (ApplyVelocityOnStart)
	{
		Effect.SetParentMotionOverride(ParentMotionOverride);
	}
	Effect.UpdateParent(Transform, ApplyVelocityOnStart ? parent_vel : zero_vel);
}

void TParticlesPlayer::SetParentMotionOverride(float Value)
{
	ParentMotionOverride = Value >= 0.0f ? Value : -1.0f;
	for (SBoneInfo& BoneInfo : m_Bones)
	{
		for (SParticlesInfo& ParticleInfo : BoneInfo.particles)
		{
			if (ParticleInfo.ps)
			{
				ParticleInfo.ps->SetParentMotionOverride(ParentMotionOverride);
			}
		}
	}
}

void TParticlesPlayer::EndComponent()
{
	for (BoneInfoVecIt b_it = m_Bones.begin(); b_it != m_Bones.end(); b_it++)
	{
		SBoneInfo& b_info = *b_it;

		for (ParticlesInfoListIt p_it = b_info.particles.begin(); p_it != b_info.particles.end(); p_it++)
		{
			SParticlesInfo& p_info = *p_it;
			Particles::Details::Destroy(p_info.ps);
		}
		b_info.particles.clear();
	}
}

void TParticlesPlayer::LoadParticles(IKinematics* K)
{
	VERIFY(K);
	m_Bones.clear();
	// A repeated load (for example after ReloadUserData) must not keep bone
	// bits from the previous [particle_bones] section.
	bone_mask.zero();

	//считать список косточек и соответствующих
	//офсетов  куда можно вешать партиклы
	CInifile* ini = K->LL_UserData();
	if (ini && ini->section_exist("particle_bones"))
	{
		CInifile::Sect& data = ini->r_section("particle_bones");
		for (CInifile::SectCIt I = data.Data.begin(); I != data.Data.end(); I++) {
			const CInifile::Item& item = *I;
			u16 index = K->LL_BoneID(*item.first);
			R_ASSERT3(index != BI_NONE, "Particles bone not found", *item.first);
			Fvector					offs;
			sscanf(*item.second, "%f,%f,%f", &offs.x, &offs.y, &offs.z);
			AppendBone(index, offs);
		}
	}

	if (m_Bones.empty())
		AppendBone(K->LL_GetBoneRoot());
}

void TParticlesPlayer::LoadParticles(const char* section, IKinematics* K)
{
	VERIFY				(K);

	if(pSettings->section_exist(section))
	{
		CInifile::Sect& data		= pSettings->r_section(section);
		for (CInifile::SectCIt I=data.Data.begin(); I!=data.Data.end(); I++){
			const CInifile::Item& item	= *I;
			u16 index				= K->LL_BoneID(*item.first); 
			R_ASSERT3(index != BI_NONE, "Particles bone not found", *item.first);
			Fvector					offs;
			sscanf					(*item.second,"%f,%f,%f",&offs.x,&offs.y,&offs.z);
			AppendBone(index, offs);
		}
	}
}

void TParticlesPlayer::LoadParticles(const char* section, const char* line, IKinematics* K)
{
	VERIFY				(K);

	const char* line_items = pSettings->r_string(section, line);

	int count = _GetItemCount(line_items);
	string64 S1;
	for (int i = 0; i < count; ++i)
	{
		_GetItem(line_items, i, S1);
		u16 bone_id = K->LL_BoneID(S1);
		R_ASSERT3(bone_id != BI_NONE, "Particles bone not found", K->LL_BoneName_dbg(bone_id));
		AppendBone(bone_id);
	}
}

void TParticlesPlayer::AppendBone(u16 bone_id, Fvector offs)
{
	if(get_bone_info(bone_id))
		return;

	bone_mask.set(bone_id, true);
	m_Bones.push_back	(SBoneInfo(bone_id,offs));
}

TParticlesPlayer::SBoneInfo* TParticlesPlayer::get_nearest_bone_info(IKinematics* K, u16 bone_index)
{
	// Also called from the regular StartParticles path, where the owner may
	// already be gone. A missing skeleton or an out-of-range bone must resolve
	// to "no bone" instead of walking parent IDs through a null table.
	if (K == nullptr || bone_index == BI_NONE || bone_index >= K->LL_BoneCount())
		return nullptr;

	u16 play_bone = bone_index;
	while ((BI_NONE != play_bone) && !bone_mask.is(play_bone))
	{
		play_bone = K->LL_GetData(play_bone).GetParentID();
	}
	return get_bone_info(play_bone);
}

TParticlesPlayer::SBoneInfo* TParticlesPlayer::get_bone_info_or_nearest(u16 bone_index)
{
	SBoneInfo* info = get_bone_info(bone_index);
	if (info != nullptr)
		return info;

	CGameObject* owner = GetComponentOwner();
	if (owner == nullptr)
		return nullptr;

	IKinematics* K = PKinematics(owner->Visual());
	if (K == nullptr)
		return nullptr;

	return get_nearest_bone_info(K, bone_index);
}

void TParticlesPlayer::StartParticles(const shared_str& particles_name, u16 bone_num, const Fvector& dir, ALife::_OBJECT_ID sender_id, int life_time, bool auto_stop)
{
	Fmatrix xform;
	generate_orthonormal_basis(dir,xform);
	StartParticles(particles_name,bone_num,xform,sender_id,life_time,auto_stop);
}

void TParticlesPlayer::StartParticles(const shared_str& particles_name, u16 bone_num, const Fmatrix& xform, ALife::_OBJECT_ID sender_id, int life_time, bool auto_stop)
{
	VERIFY(fis_zero(xform.c.magnitude()));
	R_ASSERT(*particles_name);

	// The component can outlive its owner while an object is being destroyed.
	// Resolve the owner once and degrade to "nothing to play" instead of
	// dereferencing a missing game object or visual.
	CGameObject* Owner = GetComponentOwner();
	if (Owner == nullptr)
		return;

	SBoneInfo* pBoneInfo = get_nearest_bone_info(PKinematics(Owner->Visual()), bone_num);
	if (!pBoneInfo)
	{
		return;
	}

	SParticlesInfo* pParticlesInfo = pBoneInfo->AppendParticles(Owner, particles_name);
	if (pParticlesInfo == nullptr || !pParticlesInfo->ps)
		return;

	SParticlesInfo& particles_info = *pParticlesInfo;
	particles_info.sender_id = sender_id;

	particles_info.life_time = auto_stop ? life_time : u32(-1);
	xform.getHPB(particles_info.angles);

	Fmatrix m; m.setHPB(particles_info.angles.x, particles_info.angles.y, particles_info.angles.z);
	GetBonePos(Owner, pBoneInfo->index, pBoneInfo->offset, m.c);
	InitializeParticleParent(*particles_info.ps, m);
	if (!particles_info.ps->IsPlaying())
		particles_info.ps->Play(false);

	m_bActiveBones = true;
}

void TParticlesPlayer::StartParticles(const shared_str& ps_name, const Fmatrix& xform, ALife::_OBJECT_ID sender_id, int life_time, bool auto_stop)
{
	// Same lifetime hazard as the bone overload: the owner is optional while
	// the object is being destroyed. Without it there is no transform to emit
	// from, so leave the existing effects untouched.
	CGameObject* Owner = GetComponentOwner();
	if (Owner == nullptr)
		return;

	for (BoneInfoVecIt it = m_Bones.begin(); it != m_Bones.end(); it++)
	{
		SParticlesInfo* pParticlesInfo = it->AppendParticles(Owner, ps_name);
		if (pParticlesInfo == nullptr || !pParticlesInfo->ps)
			continue;

		SParticlesInfo& particles_info = *pParticlesInfo;
		particles_info.sender_id = sender_id;

		particles_info.life_time = auto_stop ? life_time : u32(-1);
		xform.getHPB(particles_info.angles);
		//начать играть партиклы

		Fmatrix m; m.set(xform);
		GetBonePos(Owner, it->index, it->offset, m.c);
		InitializeParticleParent(*particles_info.ps, m);
		if (!particles_info.ps->IsPlaying())
		{
			particles_info.ps->Play(false);
		}
	}

	m_bActiveBones = true;
}

void TParticlesPlayer::StartParticles(const shared_str& ps_name, const Fvector& dir, ALife::_OBJECT_ID sender_id, int life_time, bool auto_stop)
{
	Fmatrix xform;
	generate_orthonormal_basis(dir,xform);
	StartParticles(ps_name,xform,sender_id,life_time,auto_stop);
}

void TParticlesPlayer::StartParticlesOneShot(const shared_str& ps_name, u16 bone_num, const Fvector& dir, ALife::_OBJECT_ID sender_id, bool follow_bone)
{
	if (!*ps_name || bone_num == BI_NONE)
		return;

	CGameObject* owner = GetComponentOwner();
	if (owner == nullptr)
		return;

	SBoneInfo* bone_info = get_bone_info(bone_num);
	if (bone_info == nullptr)
	{
		// Wheel damage must originate from the wheel itself, even when the
		// car's [particle_bones] section does not list wheel bones.
		AppendBone(bone_num);
		bone_info = get_bone_info(bone_num);
	}
	if (bone_info == nullptr)
		return;

	SParticlesInfo* particles_info = bone_info->AppendParticles(owner, ps_name);
	if (particles_info == nullptr || !particles_info->ps)
		return;

	particles_info->sender_id = sender_id;
	particles_info->life_time = u32(-1);
	particles_info->follow_bone = follow_bone;

	// Looped systems have no natural end. The deadline is stored on the
	// particle object, so the burst is silenced by the global particle update
	// even if the owner (car) goes inactive before it expires.
	if (particles_info->ps->IsLooped())
		particles_info->ps->StopAfter(LoopedOneShotBurstMs);

	Fmatrix xform;
	generate_orthonormal_basis(dir, xform);
	xform.getHPB(particles_info->angles);

	if (follow_bone)
	{
		// Keep the direction in the bone's local frame. UpdateParticles will
		// transform it by the current bone orientation every frame, so the
		// effect turns with the wheel instead of using a fixed world axis.
		IKinematics* K = PKinematics(owner->Visual());
		const bool BoneValid = K != nullptr && bone_info->index != BI_NONE && bone_info->index < K->LL_BoneCount();
		if (BoneValid)
		{
			Fmatrix BoneWorld;
			BoneWorld.mul_43(owner->XFORM(), K->LL_GetBoneInstance(bone_info->index).mTransform);

			Fmatrix InvBoneWorld;
			InvBoneWorld.invert(BoneWorld);
			InvBoneWorld.transform_dir(particles_info->bone_dir, dir);
			particles_info->bone_dir.normalize_safe();
		}
		else
		{
			// No bone to follow: keep the fixed direction so the effect still
			// plays once at the resolved position instead of dereferencing
			// missing kinematics.
			particles_info->follow_bone = false;
		}
	}

	Fmatrix m;
	m.setHPB(particles_info->angles.x, particles_info->angles.y, particles_info->angles.z);
	GetBonePos(owner, bone_info->index, bone_info->offset, m.c);

	InitializeParticleParent(*particles_info->ps, m);
	if (!particles_info->ps->IsPlaying())
		particles_info->ps->Play(false);

	m_bActiveBones = true;
}


void TParticlesPlayer::StopParticles(ALife::_OBJECT_ID sender_id, u16 bone_id, bool bDestroy)
{
	if (BI_NONE==bone_id){
		for(BoneInfoVecIt it=m_Bones.begin(); it!=m_Bones.end(); it++)
			it->StopParticles	(sender_id, bDestroy);
	}else{
		// One-shot effects are attached to the exact bone. Do not walk up to a
		// parent here: stopping a wheel must never touch the root/car effects.
		SBoneInfo* bi = get_bone_info(bone_id);
		if (bi != nullptr)
			bi->StopParticles(sender_id, bDestroy);
	}
	UpdateParticles();
}

void TParticlesPlayer::StopParticles(const shared_str& ps_name, u16 bone_id, bool bDestroy)
{
	if (BI_NONE==bone_id){
		for(BoneInfoVecIt it=m_Bones.begin(); it!=m_Bones.end(); it++)
			it->StopParticles	(ps_name, bDestroy);
	}else{
		SBoneInfo* bi = get_bone_info_or_nearest(bone_id);
		if (bi != nullptr)
			bi->StopParticles(ps_name, bDestroy);
	}
	UpdateParticles();
}

//остановка партиклов, по истечении их времени жизни
void TParticlesPlayer::AutoStopParticles(const shared_str& ps_name, u16 bone_id,u32 life_time)
{
	if (BI_NONE==bone_id){
		for(BoneInfoVecIt it=m_Bones.begin(); it!=m_Bones.end(); it++)
		{
			SParticlesInfo* pInfo = it->FindParticles	(ps_name);
			if(pInfo) pInfo->life_time = life_time;
		}
	}else{
		SBoneInfo* bi = get_bone_info_or_nearest(bone_id);
		if (bi != nullptr)
		{
			SParticlesInfo* pInfo = bi->FindParticles(ps_name);
			if(pInfo) pInfo->life_time = life_time;
		}
	}
}
struct SRP
{
	bool operator	() (TParticlesPlayer::SParticlesInfo& pi)
	{
		return ! pi.ps;
	}
};
void TParticlesPlayer::UpdateParticles()
{
	if (!m_bActiveBones)	return;
	m_bActiveBones = false;

	// The component can outlive its owner while an object is being destroyed.
	// Effects still need lifetime handling below, but bone transforms must not
	// dereference a missing owner, visual or kinematics.
	CGameObject* Owner = GetComponentOwner();
	IKinematics* K = Owner != nullptr ? PKinematics(Owner->Visual()) : nullptr;

	for (SBoneInfo& b_info : m_Bones)
	{
		const bool BoneValid = K != nullptr && b_info.index != BI_NONE && b_info.index < K->LL_BoneCount();

		for (SParticlesInfo& p_info : b_info.particles)
		{
			if (!p_info.ps)
				continue;

			//обновить позицию партиклов
			Fmatrix xform;
			if (p_info.follow_bone && BoneValid)
			{
				// Rebuild the basis from the bone's current orientation so the
				// emitter direction turns together with the wheel. Particles
				// already in flight keep their own velocity.
				Fmatrix BoneWorld;
				BoneWorld.mul_43(Owner->XFORM(), K->LL_GetBoneInstance(b_info.index).mTransform);

				Fvector Dir;
				BoneWorld.transform_dir(Dir, p_info.bone_dir);
				if (Dir.square_magnitude() > EPS_L)
					generate_orthonormal_basis(Dir, xform);
				else
					xform.setHPB(p_info.angles.x, p_info.angles.y, p_info.angles.z);
			}
			else
			{
				xform.setHPB(p_info.angles.x, p_info.angles.y, p_info.angles.z);
			}
			GetBonePos(Owner, b_info.index, b_info.offset, xform.c);
			p_info.ps->UpdateParent(xform, parent_vel);

			//обновить время существования
			if (p_info.life_time != u32(-1))
			{
				if (p_info.life_time > Device.dwTimeDelta)	p_info.life_time -= Device.dwTimeDelta;
				else
				{
					p_info.ps->Stop();
					p_info.life_time = u32(-1);
				}
			}

			if (!p_info.ps->IsPlaying())
			{
				Particles::Details::Destroy(p_info.ps);
			}
			else
			{
				m_bActiveBones = true;
			}
		}

		const auto RI = std::remove_if(b_info.particles.begin(), b_info.particles.end(), [](const SParticlesInfo& pi)
		{
			return pi.ps == nullptr;
		});

		b_info.particles.erase(RI, b_info.particles.end());
	}
}

void TParticlesPlayer::GetBonePos(CObject* pObject, u16 bone_id, const Fvector& offset, Fvector& result)
{
	// The offset is always valid; the owner transform and the bone are optional.
	// VERIFY is stripped outside Debug, so a missing owner, visual, kinematics
	// or bone must degrade to the raw offset instead of dereferencing null.
	result = offset;
	if (pObject == nullptr)
		return;

	IKinematics* pKinematics = PKinematics(pObject->Visual());
	if (pKinematics == nullptr || bone_id == BI_NONE || bone_id >= pKinematics->LL_BoneCount())
		return;

	CBoneInstance& l_tBoneInstance = pKinematics->LL_GetBoneInstance(bone_id);
	l_tBoneInstance.mTransform.transform_tiny(result);
	pObject->XFORM().transform_tiny(result);
}

void TParticlesPlayer::MakeXFORM	(CObject* pObject, u16 bone_id, const Fvector& dir, const Fvector& offset, Fmatrix& result)
{
	generate_orthonormal_basis(dir,result);
	GetBonePos(pObject, bone_id, offset, result.c);
}

u16 TParticlesPlayer::GetNearestBone	(IKinematics* K, u16 bone_id)
{
	u16 play_bone	= bone_id;

	while((BI_NONE!=play_bone)&&!bone_mask.is(play_bone))
	{
		play_bone	= K->LL_GetData(play_bone).GetParentID();
	}
	return play_bone;
}

void TParticlesPlayer::SetupOwner(IComponentOwner* Owner)
{
	ComponentOwner = smart_cast<CGameObject*>(Owner);
	VERIFY(ComponentOwner);
}

CGameObject* TParticlesPlayer::GetComponentOwner() const
{
	return ComponentOwner;
}
