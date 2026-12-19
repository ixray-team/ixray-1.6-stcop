///////////////////////////////////////////////////////////////
// ParticlesPlayer.h
// интерфейс для проигрывания партиклов на объекте
///////////////////////////////////////////////////////////////
#pragma once
#include "../xrEngine/bone.h"
#include "../xrEngine/VisMask.h"

#include "ParticlesObject.h"

class CParticlesObject;
using PARTICLES_PTR_VECTOR = xr_vector<CParticlesObject*>;
using PARTICLES_PTR_VECTOR_IT = PARTICLES_PTR_VECTOR::iterator;

class CObject;
class IKinematics;

XREFLECT(Component)
class TParticlesPlayer 
{
public:
	//структура с внутренней информацией о партикле
	struct SParticlesInfo
	{
		xr_shared_ptr<CParticlesObject>	ps;
		Fvector				angles;
		ALife::_OBJECT_ID	sender_id;	//id - объекта, который запустил партиклы
		u32					life_time;	//время жизни партикла (-1) - бесконечно
		// Wheel-like effects must turn together with their bone. The spawn
		// direction is stored in bone space and re-applied every frame.
		bool				follow_bone = false;
		Fvector				bone_dir;
	};

	using ParticlesInfoList = xr_vector<SParticlesInfo>;
	using ParticlesInfoListIt = ParticlesInfoList::iterator;

	//структура для косточки с списком запущенных партиклов
	struct SBoneInfo
	{
		u16					index;
		Fvector				offset;
		ParticlesInfoList	particles;
		SParticlesInfo*		FindParticles			(const shared_str& ps_name);
	public:
							SBoneInfo				(u16 idx, const Fvector& offs):index(idx),offset(offs){;}
		SParticlesInfo*		AppendParticles			(CObject* object, const shared_str& ps_name);
		void				StopParticles			(const shared_str& ps_name, bool bDestroy);
		void				StopParticles			(ALife::_OBJECT_ID sender_id, bool bDestroy);
	};

	using BoneInfoVec = xr_vector<SBoneInfo>;
	using BoneInfoVecIt = BoneInfoVec::iterator;

	// список костей
	VisMask					bone_mask; // используемые кости
	BoneInfoVec				m_Bones;

protected :
	bool					m_bActiveBones;	//есть ли косточки на которых играются партиклы

public:
	IC SBoneInfo*			get_bone_info			(u16 bone_index)
	{
		if (BI_NONE==bone_index) return 0;
		for (BoneInfoVecIt it=m_Bones.begin(); it!=m_Bones.end(); it++)
			if (it->index==bone_index) return &(*it);
		return 0;
	}
	SBoneInfo*				get_bone_info_or_nearest(u16 bone_index);
	SBoneInfo*				get_nearest_bone_info	(IKinematics* K, u16 bone_index);
	Fvector					parent_vel;
public:
	TParticlesPlayer();
	void SetupOwner(IComponentOwner* Owner);

	void EndComponent();

	void LoadParticles(IKinematics* K);

	void					LoadParticles			(const char* section, IKinematics* K);
	void					LoadParticles			(const char* section, const char* line, IKinematics* K);
	void					AppendBone				(u16 bone_id, Fvector offs = zero_vel);

	void					net_DestroyParticles	();
	
	void					UpdateParticles			();

	void					StartParticles			(const shared_str& ps_name, u16 bone_num,  const Fvector& dir, ALife::_OBJECT_ID sender_id, int life_time = -1, bool auto_stop = true);
	void					StartParticles			(const shared_str& ps_name, const Fvector& dir, ALife::_OBJECT_ID sender_id, int life_time = -1, bool auto_stop = true);

	void					StartParticles			(const shared_str& ps_name, u16 bone_num,  const Fmatrix& dir, ALife::_OBJECT_ID sender_id, int life_time = -1, bool auto_stop = true);
	void					StartParticles			(const shared_str& ps_name, const Fmatrix& dir, ALife::_OBJECT_ID sender_id, int life_time = -1, bool auto_stop = true);

	// Exact wheel/part bone, one burst: looped systems are silenced after the
	// first emission so the effect cannot loop forever. With follow_bone the
	// emitter basis is rebuilt from the current bone orientation every frame.
	void					StartParticlesOneShot	(const shared_str& ps_name, u16 bone_num, const Fvector& dir, ALife::_OBJECT_ID sender_id, bool follow_bone = false);


	void					StopParticles			(ALife::_OBJECT_ID sender_ID, u16 bone_id, bool bDestroy);
	void					StopParticles			(const shared_str& particles_name, u16 bone_id, bool bDestroy);
	void					AutoStopParticles		(const shared_str& ps_name, u16 bone_id,u32 life_time);

	static void				MakeXFORM				(CObject* pObject, u16 bone_id, const Fvector& dir, const Fvector& offset, Fmatrix& result);
	static void				GetBonePos				(CObject* pObject, u16 bone_id, const Fvector& offset, Fvector& result);
	u16						GetNearestBone			(IKinematics* K, u16 bone_id);
	IC u16					GetRandomBone			(){ u16 l_PBCount=u16(m_Bones.size()); if(l_PBCount) return m_Bones[(u16)Random.randI(l_PBCount)].index; else return BI_NONE;}

	void SetParentVel(const Fvector& Velocity, bool ApplyOnStart = false)
	{
		parent_vel = Velocity;
		ApplyVelocityOnStart = ApplyOnStart;
	}
	void					SetParentMotionOverride	(float Value);
	float					GetParentMotionOverride	() const { return ParentMotionOverride; }
	
	bool					IsPlaying				() {return m_bActiveBones;}

private:
	void InitializeParticleParent(CParticlesObject& Effect, const Fmatrix& Transform) const;
	bool ApplyVelocityOnStart = false;
	CGameObject* GetComponentOwner() const;
	CGameObject* ComponentOwner = nullptr;
	float ParentMotionOverride = -1.0f;

#ifdef DEBUG_DRAW
	void DebugDraw() const
	{
		for (const SBoneInfo& Bone : m_Bones)
		{
			for (const SParticlesInfo& Particle : Bone.particles)
			{
				if (Particle.ps)
				{
					ImGui::Text("Particle: %s", Particle.ps->Name().c_str());
				}
			}
		}
	}
#endif
	XCOMPONENT_BODY(TParticlesPlayer)
};
