//---------------------------------------------------------------------------
#include "stdafx.h"

#include "SkeletonAnimated.h"
#include "AnimationKeyCalculate.h"
#include "SkeletonX.h"
#include "ModelPool.h"
#include "../../xrCore/BackgroundLoad.h"

#include "../../xrEngine/Fmesh.h"
#include "../../xrCore/AnimNotify/AnimNotify.h"

extern int psSkeletonUpdate;
using namespace animation;
//////////////////////////////////////////////////////////////////////////
// BoneInstance methods
void CBlendInstance::construct()
{
	// Instances are constructed by new[]; only the blend list is reset here, the lock stays valid.
	Blend.clear();
}

void CBlendInstance::blend_add(CBlend* H)
{
	xrSRWLockGuard guard(&blend_lock, false);
	if (Blend.size() == MAX_BLENDED)
	{
		if (H->fall_at_end)
		{
			return;
		}
		BlendSVecIt _d = Blend.begin();
		for (BlendSVecIt it = Blend.begin() + 1; it != Blend.end(); it++)
		{
			if ((*it)->blendAmount < (*_d)->blendAmount)
			{
				_d = it;
			}
		}
		Blend.erase(_d);
	}
	VERIFY(Blend.size() < MAX_BLENDED);
	Blend.push_back(H);
}

void CBlendInstance::blend_remove(CBlend* H)
{
	xrSRWLockGuard guard(&blend_lock, false);
	CBlend** I = std::find(Blend.begin(), Blend.end(), H);
	if (I != Blend.end())
	{
		Blend.erase(I);
	}
}

// Motion control
void	CKinematicsAnimated::Bone_Motion_Start		(CBoneData* bd, CBlend* handle) 
{
	LL_GetBlendInstance	(bd->GetSelfID()).blend_add	(handle);
	for (vecBonesIt I=bd->children.begin(); I!=bd->children.end(); I++)                        
		Bone_Motion_Start	(*I,handle);
}
void	CKinematicsAnimated::Bone_Motion_Stop		(CBoneData* bd, CBlend* handle) 
{
	LL_GetBlendInstance	(bd->GetSelfID()).blend_remove	(handle);
	for (vecBonesIt I=bd->children.begin(); I!=bd->children.end(); I++)
		Bone_Motion_Stop	(*I,handle);
}
void	CKinematicsAnimated::Bone_Motion_Start_IM	(CBoneData* bd,  CBlend* handle) 
{
	LL_GetBlendInstance	(bd->GetSelfID()).blend_add		(handle);
}
void	CKinematicsAnimated::Bone_Motion_Stop_IM	(CBoneData* bd, CBlend* handle) 
{
	LL_GetBlendInstance	(bd->GetSelfID()).blend_remove	(handle);
}

#ifdef DEBUG
std::pair<const char*,const char*> CKinematicsAnimated::LL_MotionDefName_dbg	(MotionID ID)
{
	shared_motions& s_mots	= m_Motions[ID.slot].motions;
	accel_map::iterator _I, _E=s_mots.motion_map()->end();
	for (_I	= s_mots.motion_map()->begin(); _I!=_E; ++_I)	if (_I->second==ID.idx) return std::make_pair(*_I->first,*s_mots.id());
	return std::make_pair((const char*)nullptr,(const char*)nullptr);
}
#endif

static const char* name_bool( bool v )
{
	static  xr_token token_bool[] = { { "false", 0 }, { "true", 1 } };
	return get_token_name( token_bool, v );
}

static const char* name_blend_type( CBlend::ECurvature blend )
{
	static xr_token token_blend[] = 
	{
		{"eFREE_SLOT"		, CBlend::eFREE_SLOT	},
		{"eAccrue"			, CBlend::eAccrue		},
		{"eFalloff"			, CBlend::eFalloff		},
		{"eFORCEDWORD"		, CBlend::eFORCEDWORD	}
	};
	return get_token_name( token_blend, blend );
}

static void dump_blend(CKinematicsAnimated* K, CBlend& B, u32 index)
{
	VERIFY(K);
	Msg("----------------------------------------------------------");
	Msg("blend index: %d, poiter: %p ", index, &B);
	Msg("time total: %f, speed: %f , power: %f ", B.timeTotal, B.speed, B.blendPower);
	Msg("ammount: %f, time current: %f, frame %d ", B.blendAmount, B.timeCurrent, B.dwFrame);
	Msg("accrue: %f, fallof: %f ", B.blendAccrue, B.blendFalloff);

	Msg("bonepart: %d, channel: %d, stop_at_end: %s, fall_at_end: %s ", B.bone_or_part, B.channel, name_bool(B.stop_at_end), name_bool(B.fall_at_end));
	Msg("state: %s, playing: %s, stop_at_end_callback: %s ", name_blend_type(B.blend_state()), name_bool(B.playing), name_bool(B.stop_at_end_callback));
	Msg("callback: %p callback param: %p", B.Callback, B.CallbackParam);

#ifdef DEBUG
	if (B.blend_state() != CBlend::eFREE_SLOT)
	{
		Msg("motion : name %s, set: %s ", K->LL_MotionDefName_dbg(B.motionID).first, K->LL_MotionDefName_dbg(B.motionID).second);
	}
#endif
	Msg("----------------------------------------------------------");
}

#ifdef DEBUG
void	CKinematicsAnimated::LL_DumpBlends_dbg	( )
{
	Msg( "==================dump blends=================================================" );
	CBlend *I=blend_pool.begin(), *E=blend_pool.end();
	for (; I!=E; I++)
		dump_blend( this, *I, u32(I - blend_pool.begin()) );
}
#endif

u32	CKinematicsAnimated::LL_PartBlendsCount	( u32 bone_part_id )
{
	return blend_cycle(bone_part_id).size();
}

CBlend*	CKinematicsAnimated::LL_PartBlend	( u32 bone_part_id, u32 n  )
{
	if( LL_PartBlendsCount(bone_part_id)<=n )
		return nullptr;
	return blend_cycle(bone_part_id)[ n ];
}

void	CKinematicsAnimated::LL_IterateBlends( IterateBlendsCallback &callback )
{
	CBlend *I=blend_pool.begin(), *E=blend_pool.end();
	for (; I!=E; I++)
		if (I->blend_state() != CBlend::eFREE_SLOT) callback(*I);
}


//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////
MotionID CKinematicsAnimated::LL_MotionID	(const char* B)
{
	MotionID motion_ID;
	for (int k=int(m_Motions.size())-1; k>=0; --k){
    	shared_motions* s_mots	= &m_Motions[k].motions;
		accel_map::iterator I 	= s_mots->motion_map()->find(LPSTR(B));
    	if (I!=s_mots->motion_map()->end())	{ motion_ID.set(u16(k),I->second); break; }
    }
    return motion_ID;
}
u16 CKinematicsAnimated::LL_PartID		(const char* B)
{
	if (nullptr==m_Partition)	return BI_NONE;
	for (u16 id=0; id<MAX_PARTS; id++) {
		CPartDef&	P = (*m_Partition)[id];
		if (nullptr ==P.Name)	continue;
		if (0==_stricmp(B,*P.Name)) return id;
	}
	return BI_NONE;
}

// cycles
MotionID CKinematicsAnimated::ID_Cycle_Safe(const char*  N)
{
	MotionID motion_ID;
	for (int k=int(m_Motions.size())-1; k>=0; --k){
    	shared_motions* s_mots			= &m_Motions[k].motions;
		accel_map::const_iterator I 	= s_mots->cycle()->find(LPSTR(N));
		if (I!=s_mots->cycle()->end())	{	motion_ID.set(u16(k),I->second); break;}
    }
    return motion_ID;
}
MotionID CKinematicsAnimated::ID_Cycle	(shared_str  N)
{
	MotionID motion_ID		= ID_Cycle_Safe	(N);
	R_ASSERT2(motion_ID.valid(), 
		make_string<const char*>("! MODEL [%s]: can't find cycle: [%s]", 
		dbg_name.c_str(), N.c_str()));
    return motion_ID;
}
MotionID CKinematicsAnimated::ID_Cycle_Safe(shared_str  N)
{
	MotionID motion_ID;
	for (int k=int(m_Motions.size())-1; k>=0; --k){
		shared_motions* s_mots			= &m_Motions[k].motions;
		accel_map::const_iterator I 	= s_mots->cycle()->find(N);
		if (I!=s_mots->cycle()->end())	{	motion_ID.set(u16(k),I->second); break;}
	}
	return motion_ID;
}
MotionID CKinematicsAnimated::ID_Cycle	(const char*  N)
{
	MotionID motion_ID		= ID_Cycle_Safe	(N);
	R_ASSERT2(motion_ID.valid(), make_string<const char*>("! MODEL [%s]: can't find cycle: [%s]", dbg_name.c_str(), N));
	return motion_ID;
}
void	CKinematicsAnimated::LL_FadeCycle(u16 part, float falloff, u8 mask_channel /*= (1<<0)*/)
{
	BlendSVec&	Blend		= blend_cycles[part];
	
	for (u32 I=0; I<Blend.size(); I++)
	{
		CBlend& B			= *Blend[I];
		if(!(mask_channel&(1<<B.channel)))
			continue;
		//B.blend				= CBlend::eFalloff;
		B.set_falloff_state();
		B.blendFalloff		= falloff;
		//B.blendAccrue		= B.timeCurrent;
		if (B.stop_at_end)  B.stop_at_end_callback = false;		// callback не должен приходить!
	}
}
void	CKinematicsAnimated::LL_CloseCycle(u16 part, u8 mask_channel /*= (1<<0)*/)
{
	if (BI_NONE==part)		return;
	if (part>=MAX_PARTS)	return;

	// destroy cycle(s)
	BlendSVecIt	I = blend_cycles[part].begin(), E = blend_cycles[part].end();
	for (; I!=E; I++){
		CBlend& B = *(*I);
		if(!(mask_channel&(1<<B.channel)))
					continue;
		//B.blend = CBlend::eFREE_SLOT;
		B.set_free_state();
		
		CPartDef& P	= (*m_Partition)[B.bone_or_part];
		for (u32 i=0; i<P.bones.size(); i++)
			Bone_Motion_Stop_IM	((*bones)[P.bones[i]],*I);

		blend_cycles[part].erase(I);// ?
		E				= blend_cycles[part].end(); I--; 
	}
	//blend_cycles[part].clear	(); // ?
}

float CKinematicsAnimated::get_animation_length (MotionID motion_ID)
{
	VERIFY							( motion_ID.slot<m_Motions.size() );

	SMotionsSlot& slot			=	m_Motions[motion_ID.slot];

	VERIFY							( LL_GetBoneRoot() < slot.bone_motions.size() );

	MotionVec*	bone_motions	=	slot.bone_motions[LL_GetBoneRoot()];

	VERIFY							(motion_ID.idx < bone_motions->size());

    CMotionDef* const m_def		=	slot.motions.motion_def(motion_ID.idx);
	
	float const	anim_speed		=	m_def ? m_def->Speed() : 1.f;

	return							bone_motions->at(motion_ID.idx).GetLength() / anim_speed;
}

void CKinematicsAnimated::IBlendSetup(CBlend& B,u16 part,u8 channel, MotionID motion_ID, bool  bMixing, float blendAccrue, float blendFalloff, float Speed, bool noloop, PlayCallback Callback, LPVOID CallbackParam)
{
	VERIFY(B.channel<MAX_CHANNELS);
	// Setup blend params
	if (bMixing)	{
		//B.blend		= CBlend::eAccrue;
		B.set_accrue_state();
		B.blendAmount	= EPS_S;
	} else {
		//B.blend		= CBlend::eFixed;
		//B.blend		= CBlend::eAccrue;
		B.set_accrue_state();
		B.blendAmount	= 1;
	}
	B.blendAccrue	= blendAccrue;
	B.blendFalloff	= 0; // blendFalloff used for previous cycles
	B.blendPower	= 1;
	B.speed			= Speed;
	B.motionID		= motion_ID;
	B.timeCurrent	= 0;
	B.timeTotal		= m_Motions[B.motionID.slot].bone_motions[LL_GetBoneRoot()]->at(motion_ID.idx).GetLength();
	B.bone_or_part	= part;
	B.stop_at_end	= noloop;
	B.playing		= true;
	B.stop_at_end_callback = true;
	B.update_callback = false;
	B.Callback		= Callback;
	B.CallbackParam = CallbackParam;

	B.channel		= channel;
	B.additive_ref.invalidate();
	B.AdditiveSkipStatic = false;
	B.SmoothWeight	= SmoothBlend;
	B.fall_at_end	= B.stop_at_end && (channel > 1);
}
void CKinematicsAnimated::IFXBlendSetup(CBlend &B, MotionID motion_ID, float blendAccrue, float blendFalloff,float Power ,float Speed,u16 bone)
{
	//B.blend			= CBlend::eAccrue;
	B.set_accrue_state();
	B.blendAmount	= EPS_S;
	B.blendAccrue	= blendAccrue;
	B.blendFalloff	= blendFalloff;
	B.blendPower	= Power;
	B.speed			= Speed;
	B.SmoothWeight	= SmoothBlend;
	B.motionID		= motion_ID;
	B.timeCurrent	= 0;
	B.timeTotal		= m_Motions[B.motionID.slot].bone_motions[bone]->at(motion_ID.idx).GetLength();
	B.bone_or_part	= bone;

	B.playing		= true;
	B.stop_at_end_callback = true;
	B.stop_at_end	= false;
	B.update_callback = false;
	//
	B.Callback		= nullptr;
	B.CallbackParam = nullptr;

	B.channel		= 0;
	B.fall_at_end	= false;	
}
CBlend*	CKinematicsAnimated::LL_PlayCycle(u16 part, MotionID motion_ID, bool  bMixing, float blendAccrue, float blendFalloff, float Speed, bool noloop, PlayCallback Callback, LPVOID CallbackParam,u8 channel/*=0*/ )
{
	// validate and unroll
	if (!motion_ID.valid())	return nullptr;
	if (BI_NONE==part)		{
		for (u16 i=0; i<MAX_PARTS; i++)
			LL_PlayCycle(i,motion_ID,bMixing,blendAccrue,blendFalloff,Speed,noloop,Callback,CallbackParam,channel);
		return nullptr;
	}
	if (part>=MAX_PARTS)	return nullptr;
	if (nullptr ==m_Partition->part(part).Name)	return nullptr;

//	shared_motions* s_mots	= &m_Motions[motion.slot];
//	CMotionDef* m_def		= s_mots->motion_def(motion.idx);
    
	if (channel == 0 && m_InertialTime > 0.f && !InertialBypass)
	{
		if (!InertialAddRestart(part, motion_ID))
		{
			InertialMarkPart(part);
		}
		bMixing = false;
	}

	// Process old cycles and create _new_
	if( channel == 0 )
	{
		if (bMixing)	LL_FadeCycle	(part,blendFalloff,1<<channel);
		else			LL_CloseCycle	(part,1<<channel);
	}
	CPartDef& P	=	(*m_Partition)[part];
	CBlend*	B	=	IBlend_Create	();
	if (B == nullptr)
	{
		return nullptr;
	}

	IBlendSetup(*B, part,channel, motion_ID, bMixing, blendAccrue, blendFalloff, Speed, noloop, Callback, CallbackParam );
	for (u32 i = 0; i < P.bones.size(); i++)
	{
		if (!(*bones)[P.bones[i]])
		{
			Debug.fatal(DEBUG_INFO, "! MODEL: missing bone/wrong armature? : %s", *getDebugName());
		}
		Bone_Motion_Start_IM((*bones)[P.bones[i]], B);

		const anim_notify_prefetched* Notify = m_Motions[motion_ID.slot].motions.motion_notify(motion_ID.idx, (*bones)[P.bones[i]]->GetSelfID());
		if (Notify != nullptr && !Notify->data.empty())
		{
			auto& BoneNotifySlot = B->notifies[(*bones)[P.bones[i]]->GetSelfID()];
			BoneNotifySlot.keyframes.resize(Notify->order.size());
			BoneNotifySlot.current_notify_index = B->speed > 0 ? 0 : Notify->order.size()-1;
			for (u32 i = 0; i < Notify->order.size(); ++i)
			{
				auto& notify = BoneNotifySlot.keyframes[i];
				notify.key = Notify->order[i];
				auto Data = Notify->data.find(notify.key);
				if (Data != Notify->data.end())
				{
					notify.assigned = Data->second;
				}
			}
		}
	}

	constexpr size_t MAX_CYCLES_IN_PART = MAX_BLENDED * MAX_CHANNELS;
	if (MAX_CYCLES_IN_PART > blend_cycles[part].size())
	{
		blend_cycles[part].push_back(B);
	}
	else
	{
		Msg("! Not found free slot in cycles!");
	}
	return B;
}
CBlend*	CKinematicsAnimated::LL_PlayCycle		(u16 part, MotionID motion_ID, bool bMixIn, PlayCallback Callback, LPVOID CallbackParam, u8 channel /*=0*/)
{
	VERIFY					(motion_ID.valid()); 
	if (motion_ID.slot >= m_Motions.size())
	{
		return nullptr;
	}
    CMotionDef* m_def		= m_Motions[motion_ID.slot].motions.motion_def(motion_ID.idx);
    VERIFY					(m_def);
	if (m_def == nullptr)
	{
		return nullptr;
	}

	return LL_PlayCycle		(part,motion_ID,bMixIn, 
    						 m_def->Accrue(),m_def->Falloff(),m_def->Speed(),m_def->StopAtEnd(), 
                             Callback,CallbackParam,channel);
}
CBlend*	CKinematicsAnimated::PlayCycle		(const char*  N, bool bMixIn, PlayCallback Callback, LPVOID CallbackParam,u8 channel  /*= 0*/)
{
	MotionID motion_ID		= ID_Cycle(N);
	if (motion_ID.valid())
	{
		return PlayCycle(motion_ID,bMixIn,Callback,CallbackParam,channel);
	}
	else
	{ 
		Debug.fatal(DEBUG_INFO, "! MODEL [%s]: can't find cycle: [%s]", dbg_name.c_str(), N);
		return nullptr;
	}
}
CBlend*	CKinematicsAnimated::PlayCycle		(MotionID motion_ID,  bool bMixIn, PlayCallback Callback, LPVOID CallbackParam,u8 channel /*= 0*/)
{	
	VERIFY					(motion_ID.valid());
	if (!motion_ID.valid())
	{	
		return nullptr;
	}
	if (motion_ID.slot >= m_Motions.size())
	{
		return nullptr;
	}
    CMotionDef* m_def		= m_Motions[motion_ID.slot].motions.motion_def(motion_ID.idx);
    VERIFY					(m_def);
	if (m_def == nullptr)
	{
		return nullptr;
	}

	return LL_PlayCycle		(m_def->bone_or_part,motion_ID,bMixIn, 
    						 m_def->Accrue(),m_def->Falloff(),m_def->Speed(),m_def->StopAtEnd(), 
                             Callback,CallbackParam,channel);
}

CBlend*	CKinematicsAnimated::PlayCycle		(u16 partition, MotionID motion_ID,  bool bMixIn, PlayCallback Callback, LPVOID CallbackParam,u8 channel /*= 0*/)
{	
	VERIFY					(motion_ID.valid()); 
	if (motion_ID.slot >= m_Motions.size())
	{
		return nullptr;
	}
    CMotionDef* m_def		= m_Motions[motion_ID.slot].motions.motion_def(motion_ID.idx);
    VERIFY					(m_def);
	if (m_def == nullptr)
	{
		return nullptr;
	}

	return LL_PlayCycle		(partition, motion_ID,bMixIn, 
    						 m_def->Accrue(),m_def->Falloff(),m_def->Speed(),m_def->StopAtEnd(), 
                             Callback,CallbackParam,channel);
}

// fx'es
MotionID CKinematicsAnimated::ID_FX_Safe		(const char*  N)
{
	MotionID motion_ID;
	for (int k=int(m_Motions.size())-1; k>=0; --k){
    	shared_motions* s_mots	= &m_Motions[k].motions;
		accel_map::iterator I 	= s_mots->fx()->find(LPSTR(N));
		if (I!=s_mots->fx()->end())	{	motion_ID.set(u16(k),I->second); break;}
    }
    return motion_ID;
}
MotionID CKinematicsAnimated::ID_FX			(const char*  N)
{
	MotionID motion_ID		= ID_FX_Safe(N);R_ASSERT3(motion_ID.valid(),"! MODEL: can't find FX: ", N);
    return motion_ID;
}
CBlend*	CKinematicsAnimated::PlayFX			(MotionID motion_ID, float power_scale)
{
	VERIFY					(motion_ID.valid()); 
    CMotionDef* m_def		= m_Motions[motion_ID.slot].motions.motion_def(motion_ID.idx);
    VERIFY					(m_def);
	if (m_def == nullptr)
	{
		return nullptr;
	}
	return LL_PlayFX		(m_def->bone_or_part,motion_ID,
    						 m_def->Accrue(),m_def->Falloff(),
                             m_def->Speed(),m_def->Power()*power_scale);
}
CBlend*	CKinematicsAnimated::PlayFX			(const char*  N, float power_scale)
{
	MotionID motion_ID		= ID_FX(N);
    return PlayFX 			(motion_ID,power_scale);
}
//u16 part,u8 channel, MotionID motion_ID, bool  bMixing, float blendAccrue, float blendFalloff, float Speed, bool noloop, PlayCallback callback(), LPVOID CallbackParam)

CBlend*	CKinematicsAnimated::LL_PlayFX		(u16 bone, MotionID motion_ID, float blendAccrue, float blendFalloff, float Speed, float Power)
{
	if (!motion_ID.valid())	return nullptr;
	if (blend_fx.size()>=MAX_BLENDED) return nullptr;
	if (BI_NONE==bone)		bone = iRoot;
	
	CBlend*	B		= IBlend_Create();
	if (B == nullptr)
	{
		return nullptr;
	}

	IFXBlendSetup(*B,motion_ID,blendAccrue,blendFalloff,Power,Speed,bone);
	Bone_Motion_Start	((*bones)[bone],B);
	
	blend_fx.push_back(B);
	return			B;
}

void	CKinematicsAnimated::DestroyCycle	(CBlend &B)
{
	if( GetBlendDestroyCallback	( ) )
			GetBlendDestroyCallback	( )->BlendDestroy( B );
	//B.blend 		= CBlend::eFREE_SLOT;
	B.set_free_state( );
	const CPartDef& P		= m_Partition->part( B.bone_or_part );
	for ( u32 i=0; i<P.bones.size(); i++ )
		Bone_Motion_Stop_IM( (*bones)[P.bones[i]], &B );
}


//returns true if play time out

void CKinematicsAnimated::LL_UpdateTracks( float dt, bool b_force, bool leave_blends )
{
	PROF_EVENT("CKinematicsAnimated::LL_UpdateTracks")
	BlendSVecIt I,E;
	// Cycles
	for (u16 part=0; part<MAX_PARTS; part++)
	{
		if (nullptr==m_Partition->part(part).Name)
			continue;
		I = blend_cycles[part].begin(); E = blend_cycles[part].end();
		for (; I!=E; I++)
		{
			CBlend& B = *(*I);
			if ( !b_force && B.dwFrame == RDEVICE.dwFrame )
					continue;
			B.dwFrame =	RDEVICE.dwFrame;
			const float TimeBefore = B.timeCurrent;
			const bool Finished = B.update( dt, B.Callback );
			const bool Wrapped = !B.stop_at_end && B.blendAmount > EPS_L && (B.speed >= 0.f ? B.timeCurrent < TimeBefore : B.timeCurrent > TimeBefore);
			if (Wrapped && m_InertialTime > 0.f)
			{
				InertialAddSeam(part, B);
			}

			if( Finished && !leave_blends )
			{
				DestroyCycle( B );
				blend_cycles[part].erase( I );
				E = blend_cycles[part].end(); I--; 
			}

			for (auto& BoneNotify : B.notifies)
			{
				CBlend::NotifyKeyframes& notify = BoneNotify.second;
				auto& keyframes = notify.keyframes;
				if (keyframes.empty())
					continue;

				if (B.speed < 0)
				{
					for (s64 i = notify.current_notify_index; i >= 0; --i)
					{
						if (B.timeCurrent < keyframes[i].key)
						{
							for (auto& elem : keyframes[i].assigned)
							{
								Msg("AnimNotify: external ref %s", elem->ExternalRef.c_str());
								IAnimNotifyHandler::Get().TriggerNotify({ elem->ExternalRef, this, BoneNotify.first });
							}
							--notify.current_notify_index;
						} else break;
					}
				} else
				{
					size_t keyframes_size = keyframes.size();
					for (; notify.current_notify_index < keyframes_size; ++notify.current_notify_index)
					{
						if (B.timeCurrent > keyframes[notify.current_notify_index].key)
						{
							for (auto& elem : keyframes[notify.current_notify_index].assigned)
							{
								Msg("AnimNotify: external ref %s", elem->ExternalRef.c_str());
								IAnimNotifyHandler::Get().TriggerNotify({ elem->ExternalRef, this, BoneNotify.first });
							}
						} else break;
					}
				}
			}
		}
	}
	
	LL_UpdateFxTracks(dt);
}
void	CKinematicsAnimated::LL_UpdateFxTracks( float dt )
{
	PROF_EVENT("CKinematicsAnimated::LL_UpdateFxTracks")
		// FX
	BlendSVecIt I,E;
	I = blend_fx.begin(); E = blend_fx.end();
	for (; I!=E; I++)
	{
		CBlend& B = *(*I);
		if ( !B.stop_at_end_callback )
		{
			B.playing =false;
			continue;
		}
		//B.timeCurrent += dt*B.speed;
		B.update_time( dt );
		switch (B.blend_state()) 
		{
		case CBlend::eFREE_SLOT: 
			NODEFAULT;
			break;
		case CBlend::eAccrue:
            B.blendAmount 	+= dt*B.blendAccrue*B.blendPower*B.speed;
			if (B.blendAmount>=B.blendPower) {
				// switch to fixed
				B.blendAmount	= B.blendPower;
				//B.blend			= CBlend::eFalloff;//CBlend::eFixed;
				B.set_falloff_state();
			}
			break;
		case CBlend::eFalloff:
			B.blendAmount 	-= dt*B.blendFalloff*B.blendPower*B.speed;
			if (B.blendAmount<=0) {
				// destroy fx
				//B.blend = CBlend::eFREE_SLOT;
				B.set_free_state();
				Bone_Motion_Stop((*bones)[B.bone_or_part],*I);
				blend_fx.erase(I); 
				E=blend_fx.end(); I--; 
			}
			break;
		default: NODEFAULT;
		}
	}
}
void CKinematicsAnimated::UpdateTracks	()
{
	if (Update_LastTime==RDEVICE.dwTimeGlobal)
		return;

	PROF_EVENT("Update Tracks");

	u32 DT	= RDEVICE.dwTimeGlobal-Update_LastTime;
	if (DT>66) DT=66;
	float dt = float(DT)/1000.f;
	
	if( GetUpdateTracksCalback()  )
	{
		if( ( *GetUpdateTracksCalback() )( float(RDEVICE.dwTimeGlobal-Update_LastTime)/1000.f, *this ) )
					Update_LastTime = RDEVICE.dwTimeGlobal;
		return;
	}
	Update_LastTime 	= RDEVICE.dwTimeGlobal;
	LL_UpdateTracks	( dt, false, false );
}

void CKinematicsAnimated::Release()
{
    inherited::Release	();
}

CKinematicsAnimated::~CKinematicsAnimated	()
{
	IBoneInstances_Destroy	();
}
CKinematicsAnimated::CKinematicsAnimated(): 
	CKinematics(), 
	IKinematicsAnimated(),
	blend_instances	( nullptr) ,
    m_Partition	( nullptr ),
	m_blend_destroy_callback( nullptr ),
	m_update_tracks_callback( nullptr ),
	Update_LastTime ( 0 )
{
	
}

void	CKinematicsAnimated::IBoneInstances_Create()
{
    inherited::IBoneInstances_Create();
	u32				size	= (u32)bones->size();
	blend_instances			= new CBlendInstance[size];
	for (u32 i=0; i<size; i++)
		blend_instances[i].construct();
}

void	CKinematicsAnimated::IBoneInstances_Destroy()
{
    inherited::IBoneInstances_Destroy();
	if (blend_instances) {
		delete[] blend_instances;
		blend_instances = nullptr;
	}
}

#define PCOPY(a)	a = pFrom->a
void CKinematicsAnimated::Copy(dxRender_Visual *P) 
{
	inherited::Copy	(P);

	CKinematicsAnimated* pFrom = (CKinematicsAnimated*)P;
	PCOPY			(m_Motions);
    PCOPY			(m_Partition);

	IBlend_Startup			();
}

void CKinematicsAnimated::Spawn	()
{
	inherited::Spawn		();

	IBlend_Startup			();

	for (u32 i=0; i<bones->size(); i++)
		blend_instances[i].construct();
	m_update_tracks_callback = nullptr;
	channels.init();

}
void CKinematicsAnimated::ChannelFactorsStartup()
{
	channels.init();
}
void	CKinematicsAnimated::LL_SetChannelFactor (u16	channel,float factor)
{
	channels.set_factor( channel, factor );
}
void CKinematicsAnimated::IBlend_Startup	()
{
	CBlend B;

	B.set_free_state();

#ifdef	DEBUG
	B.set_falloff_state();
#endif

	blend_pool.clear	();
	for (u32 i=0; i<MAX_BLENDED_POOL; i++)
	{
		blend_pool.push_back(B);
#ifdef	DEBUG
		blend_pool.back().set_free_state();
#endif
	}
	// cycles+fx clear
	for (u32 i=0; i<MAX_PARTS; i++)
		blend_cycles[i].clear();
	blend_fx.clear		();
	ChannelFactorsStartup();

	if (blend_instances)
	{
		for (u32 i = 0; i < bones->size(); i++)
			blend_instances[i].construct();
	}
}

CBlend* CKinematicsAnimated::IBlend_Create()
{
	UpdateTracks();

	CBlend* I = blend_pool.begin(), * E = blend_pool.end();
	for (; I != E; I++)
	{
		if (I->blend_state() == CBlend::eFREE_SLOT)
			return I;
	}

	return nullptr;
}

bool CKinematicsAnimated::LoadOmfSlot(const char* path, const char* name, SMotionsSlot& Slot)
{
	PROF_EVENT("CKinematicsAnimated::LoadOmf");
	string_path fn = {};
	if (!FS.exist(fn, "$level$", path))
	{
		if (!FS.exist(fn, _game_meshes_, path))
		{
			if (Device.IsEditorMode())
			{
				Msg("!Can't find motion file '%s'.", path);
				return false;
			}
			Debug.fatal(DEBUG_INFO, "Can't find motion file '%s'.", path);
		}
	}

	if (!Slot.motions.create_from_file(path, fn, bones, MotionsOwner))
	{
		Msg("! error in model [%s]. Unable to load motion file '%s'.", name, path);
		return false;
	}
	return true;
}

void CKinematicsAnimated::LoadOmfFiles(const xr_vector<xr_string>& Files, const char* nameOgf)
{
	const size_t First = m_Motions.size();
	m_Motions.resize(First + Files.size());
	xr_vector<u8> IsLoaded(Files.size(), 0);

	const auto LoadFile = [&](size_t Index)
	{
		IsLoaded[Index] = LoadOmfSlot(Files[Index].c_str(), nameOgf, m_Motions[First + Index]) ? 1 : 0;
	};

	if (Files.size() > 1 && CModelPool::IsAsyncLoadEnabled() && !BackgroundLoad::IsWorker())
	{
		xr_parallel_for(size_t(0), Files.size(), [&](size_t Index)
		{
			LoadFile(Index);
		});
	}
	else
	{
		for (size_t Index = 0; Index < Files.size(); ++Index)
			LoadFile(Index);
	}

	for (size_t Index = Files.size(); Index-- > 0;)
	{
		if (!IsLoaded[Index])
			m_Motions.erase(m_Motions.begin() + (First + Index));
	}
}

void CKinematicsAnimated::LoadOmf(const char* path, const char* name)
{
	LoadOmfFiles({ xr_string(path) }, name);
}

void CKinematicsAnimated::CollectOmfFiles(const char* pathOmf, xr_vector<xr_string>& Files)
{
	if (strstr(pathOmf, "\\*.omf"))
	{
		FS_FileSet fset;
		FS.file_list(fset, _game_meshes_, FS_ListFiles, pathOmf);
		FS.file_list(fset, "$level$", FS_ListFiles, pathOmf);

		for (auto& it : fset)
		{
			Files.emplace_back(it.name.c_str());
		}
	}
	else
	{
		string_path nm = {};
		xr_strconcat(nm, pathOmf, ".omf");
		Files.emplace_back(nm);
	}
}

void CKinematicsAnimated::ProcessOmfFiles(const char* pathOmf, const char* nameOgf) {
	PROF_EVENT(__FUNCTION__);
	xr_vector<xr_string> Files;
	CollectOmfFiles(pathOmf, Files);
	LoadOmfFiles(Files, nameOgf);
}

void CKinematicsAnimated::Load(const char* N, IReader* data, u32 dwFlags) {
	PROF_EVENT(__FUNCTION__);
	inherited::Load(N, data, dwFlags);

	// Globals
	blend_instances = nullptr;
	m_Partition = nullptr;
	Update_LastTime = 0;

	// Load animation
	if (data->find_chunk(OGF_S_MOTION_REFS))
	{
		string_path items_nm = {};
		data->r_stringZ(items_nm, sizeof(items_nm));
		u32 set_cnt = _GetItemCount(items_nm);
		R_ASSERT(set_cnt < MAX_ANIM_SLOT);
		xr_vector<xr_string> Files;
		string_path nm = {};
		for (u32 k = 0; k < set_cnt; ++k)
		{
			_GetItem(items_nm, k, nm);
			CollectOmfFiles(nm, Files);
		}
		LoadOmfFiles(Files, N);
	}
	else if (data->find_chunk(OGF_S_MOTION_REFS2))
	{
		u32 set_cnt = data->r_u32();
		xr_vector<xr_string> Files;
		string_path nm = {};
		for (u32 k = 0; k < set_cnt; ++k)
		{
			data->r_stringZ(nm, sizeof(nm));
			CollectOmfFiles(nm, Files);
		}
		LoadOmfFiles(Files, N);
	}
	else
	{
		string_path nm = {};
		xr_strconcat(nm, N, ".ogf");
		m_Motions.push_back(SMotionsSlot());
		m_Motions.back().motions.create(nm, data, bones, MotionsOwner);
	}

	R_ASSERT(m_Motions.size());

	OwnPartition = xr_make_unique<CPartition>(*m_Motions[0].motions.partition());
	OwnPartition->load(this, N);
	m_Partition = OwnPartition.get();

	// initialize motions
	for (SMotionsSlot& MS : m_Motions)
	{
		PROF_EVENT("CKinematicsAnimated::Load: bone motions");
		MS.bone_motions.clear();
		MS.bone_motions.reserve(bones->size());
		
		for (CBoneData* bone : *bones)
		{
			MS.bone_motions.push_back(MS.motions.bone_motions(bone->name));
		}
	}

	// Init blend pool
	{
		PROF_EVENT("CKinematicsAnimated::IBlend_Startup");
		IBlend_Startup();
	}
}

void CKinematicsAnimated::append_motion_from_path(const char* nameOgf, const char* pathOmf)
{
	ProcessOmfFiles(pathOmf, nameOgf);

	// Reinitialize motions
	for (SMotionsSlot& MS : m_Motions)
	{
		MS.bone_motions.clear();
		MS.bone_motions.reserve(bones->size());

		for (CBoneData* bone : *bones)
		{
			MS.bone_motions.push_back(MS.motions.bone_motions(bone->name));
		}
	}

	// Reinit blend pool
	IBlend_Startup	();
}

void CKinematicsAnimated::LL_BuldBoneMatrixDequatize(const CBoneData* bd, u8 channel_mask, SKeyTable& keys)
{
		u16							SelfID				= bd->GetSelfID();
		CBlendInstance				&BLEND_INST			= LL_GetBlendInstance(SelfID);
		xrSRWLockGuard guard(&BLEND_INST.blend_lock, true);
const	CBlendInstance::BlendSVec	&Blend				= BLEND_INST.blend_vector();
		CKey						BK[MAX_CHANNELS][MAX_BLENDED];	//base keys
		BlendSVecCIt				BI;
		for (CBlend* BI : Blend)
		{
			CBlend* B = BI;
			if (B->blend_state() == CBlend::eFREE_SLOT)
				continue;
			if (LL_GetMotion(B->motionID, SelfID)->get_count() == 0)
				continue;
			int& b_count = keys.chanel_blend_conts[B->channel];
			CKey* D = &keys.keys[B->channel][b_count];

			if (!(channel_mask & (1 << B->channel)))
				continue;

			u8	channel = B->channel;
			//keys.blend_factors[channel][b_count]	=  B->blendAmount;
			keys.blends[channel][b_count] = B;
			CMotion& M = *LL_GetMotion(B->motionID, SelfID);
			Dequantize(*D, *B, M, CubicInterpolation);

			const bool SkipStatic = B->AdditiveSkipStatic && SelfID < m_InertialBones.size() && !m_InertialBones[SelfID].Enabled && M.test_flag(flRKeyAbsent) && !M.test_flag(flTKeyPresent);
			const bool has_ref = !SkipStatic && B->additive_ref.valid() && B->additive_ref.slot < m_Motions.size() && LL_GetMotion(B->additive_ref, SelfID)->get_count() != 0;
			CMotion& R = has_ref ? *LL_GetMotion(B->additive_ref, SelfID) : M;

			if (R.test_flag(flTKeyFFT_Bit))
				QuatL(R._keysR32[0], BK[channel][b_count].Q);
			else
				QR2Quat(R._keysR[0], BK[channel][b_count].Q);

			if (R.test_flag(flTKeyPresent))
			{
				if (R.test_flag(flTKeyFFT_Bit))
				{
					QT_FFT_l(R._keysT32[0], BK[channel][b_count].T);
				}
				else if (R.test_flag(flTKey16IsBit))
				{
					QT16_2T(R._keysT16[0], R, BK[channel][b_count].T);
				}
				else
				{
					QT8_2T(R._keysT8[0], R, BK[channel][b_count].T);
				}
			}
			else
				BK[channel][b_count].T.set(R._initT);
			++b_count;
		}
		for(u16 j= 0;MAX_CHANNELS>j;++j)
		{
			if( channels.rule(j).extern_ == animation::add )
				keys_substruct( keys.keys[j], BK[j], keys.chanel_blend_conts[j] );
			else if (channels.rule(j).extern_ == animation::add_local)
				keys_substruct_local(keys.keys[j], BK[j], keys.chanel_blend_conts[j]);
		}
}

void CKinematicsAnimated::LL_BoneMatrixBuild(CBoneInstance& bi, const Fmatrix* parent, const SKeyTable& keys)
{
	CKey Result;
	LL_BlendKeys(Result, keys);

	Fmatrix RES;
	RES.mk_xform(Result.Q, Result.T);
	bi.mTransform.mul_43(*parent, RES);
}

void CKinematicsAnimated::InertialSnapKeys(SKeyTable& keys)
{
	const int Count = keys.chanel_blend_conts[0];
	if (Count <= 0)
	{
		return;
	}

	int Pick = -1;
	for (int i = Count - 1; i >= 0; --i)
	{
		if (keys.blends[0][i]->blend_state() != CBlend::eFalloff)
		{
			Pick = i;
			break;
		}
	}

	if (Pick < 0)
	{
		Pick = 0;
		for (int i = 1; i < Count; ++i)
		{
			if (keys.blends[0][i]->blendAmount > keys.blends[0][Pick]->blendAmount)
			{
				Pick = i;
			}
		}
	}

	keys.keys[0][0] = keys.keys[0][Pick];
	keys.blends[0][0] = keys.blends[0][Pick];
	keys.chanel_blend_conts[0] = 1;
}

void CKinematicsAnimated::LL_BlendKeys(CKey& Result, const SKeyTable& keys)
{
	// Blend them together
	CKey channel_keys[MAX_CHANNELS];
	animation::channel_def BC[MAX_CHANNELS];
	u16 ch_count = 0;

	for (u16 j = 0; MAX_CHANNELS > j; ++j)
	{
		if (j != 0 && keys.chanel_blend_conts[j] == 0)
		{
			continue;
		}

		// data for channel mix cycle based on ch_count
		channels.get_def(j, BC[ch_count]);
		process_single_channel(channel_keys[ch_count], BC[ch_count], keys.keys[j], keys.blends[j], keys.chanel_blend_conts[j]);

		if (BC[ch_count].rule.extern_ == animation::add_local)
		{
			float weight = 0.f;
			for (int i = 0; i < keys.chanel_blend_conts[j]; ++i)
			{
				weight += j == LAYER_ADDITIVE_CHANNEL ? keys.blends[j][i]->blendAmount : keys.blends[j][i]->Weight();
			}

			weight = std::clamp(weight, 0.f, 1.f);
			if (j == LAYER_ADDITIVE_CHANNEL)
			{
				weight = weight * weight * (3.f - 2.f * weight);
			}

			key_weight(channel_keys[ch_count], weight);
		}

		++ch_count;
	}
	// Mix channels
	MixChannels(Result, channel_keys, BC, ch_count);
}

void CKinematicsAnimated::BuildBoneMatrix(const CBoneData* bd, CBoneInstance& bi, const Fmatrix* parent, u8 channel_mask /*= (1<<0)*/)
{
	SKeyTable	keys;
	LL_BuldBoneMatrixDequatize(bd, channel_mask, keys);

	if (std::all_of(std::begin(keys.chanel_blend_conts), std::end(keys.chanel_blend_conts), [](int Count) { return Count == 0; }))
	{
		bi.mTransform.mul_43(*parent, bd->bind_transform);
		return;
	}

	if (m_InertialTime <= 0.f || m_InertialBones.empty())
	{
		LL_BoneMatrixBuild(bi, parent, keys);
		return;
	}

	const u16 SelfID = bd->GetSelfID();
	if (SelfID < m_InertialBones.size() && !m_InertialBones[SelfID].Enabled)
	{
		InertialSnapKeys(keys);
	}

	CKey Result;
	LL_BlendKeys(Result, keys);

	InertialApply(SelfID, Result, &bi == &bone_instances[SelfID], channel_mask);

	Fmatrix RES;
	RES.mk_xform(Result.Q, Result.T);
	bi.mTransform.mul_43(*parent, RES);
}

void CKinematicsAnimated::OnCalculateBones()
{
	InertialAdvance();
	UpdateTracks();
}

namespace Inertialization
{
	static Fvector QuatLog(Fquaternion Q)
	{
		if (Q.w < 0.f)
		{
			Q.set(-Q.w, -Q.x, -Q.y, -Q.z);
		}

		const float Sin = _sqrt(Q.x * Q.x + Q.y * Q.y + Q.z * Q.z);
		const float Scale = Sin < EPS_S ? 2.f : 2.f * atan2f(Sin, Q.w) / Sin;
		return { Q.x * Scale, Q.y * Scale, Q.z * Scale };
	}

	static Fquaternion QuatExp(const Fvector& V)
	{
		const float Angle = V.magnitude();
		Fquaternion Q;
		if (Angle < EPS_S)
		{
			Q.set(1.f, V.x * 0.5f, V.y * 0.5f, V.z * 0.5f);
			Q.normalize();
			return Q;
		}

		const float Sin = sinf(Angle * 0.5f) / Angle;
		Q.set(cosf(Angle * 0.5f), V.x * Sin, V.y * Sin, V.z * Sin);
		return Q;
	}

	static Fquaternion QuatInverse(const Fquaternion& Q)
	{
		Fquaternion R;
		R.set(Q.w, -Q.x, -Q.y, -Q.z);
		return R;
	}

	// Critically damped spring towards 0 (exact step), from Daniel Holden's spring-it-on
	static void Decay(Fvector& X, Fvector& V, float HalfLife, float Dt)
	{
		const float Y = 2.f * 0.69314718f / (HalfLife + 1e-5f);
		const Fvector J1 = Fvector().mad(V, X, Y);
		const float Exp = expf(-Y * Dt);
		X.mad(J1, Dt).mul(Exp);
		V.mad(J1, -Y * Dt).mul(Exp);
	}
}

void CKinematicsAnimated::LL_SetInertialization(float time)
{
	m_InertialTime = std::max(time, 0.f);
	if (m_InertialTime <= 0.f)
	{
		m_InertialBones.clear();
		return;
	}

	if (m_InertialBones.size() != LL_BoneCount())
	{
		m_InertialBones.assign(LL_BoneCount(), SInertialBone());
		for (SInertialBone& S : m_InertialBones)
		{
			S.LastQ.identity();
			S.PrevQ.identity();
		}

		m_InertialStamp = -1.f;
	}
}

bool CKinematicsAnimated::LL_GetMotionBoneTransform(MotionID motion, float time, u16 bone, Fmatrix& result)
{
	if (!motion.valid() || bone >= LL_BoneCount() || motion.slot >= m_Motions.size())
	{
		return false;
	}

	xr_vector<u16> chain;
	for (u16 id = bone; id != BI_NONE; id = LL_GetData(id).GetParentID())
	{
		chain.push_back(id);
	}

	CBlend sample;
	sample.timeCurrent = std::max(time, 0.f);
	sample.stop_at_end = true;

	result.identity();
	for (auto it = chain.rbegin(); it != chain.rend(); ++it)
	{
		CBoneInstance& instance = bone_instances[*it];
		if (instance.callback_overwrite())
		{
			result.set(instance.mTransform);
			continue;
		}

		CMotion& BoneMotion = *LL_GetMotion(motion, *it);
		if (BoneMotion.get_count() == 0)
		{
			result.mulB_43((*bones)[*it]->bind_transform);
			continue;
		}

		CKey key;
		Dequantize(key, sample, BoneMotion);

		Fmatrix local;
		local.mk_xform(key.Q, key.T);
		result.mulB_43(local);
	}

	return true;
}

void CKinematicsAnimated::LL_SetInertializationBone(u16 bone, bool enabled)
{
	if (bone < m_InertialBones.size())
	{
		SInertialBone& S = m_InertialBones[bone];
		S.Enabled = enabled;
		S.Base.Clear();
		S.Layer.Clear();
	}
}

void CKinematicsAnimated::LL_SetCyclePower(u8 channel, MotionID motion, float power)
{
	for (u16 Part = 0; Part < MAX_PARTS; ++Part)
	{
		for (CBlend* B : blend_cycles[Part])
		{
			if (B->channel == channel && B->motionID == motion && B->blend_state() == CBlend::eAccrue)
			{
				const float Fraction = B->blendPower > EPS ? B->blendAmount / B->blendPower : 1.f;
				B->blendPower = power;
				B->blendAmount = Fraction * power;
			}
		}
	}
}

bool CKinematicsAnimated::LL_GetBoneTransformMasked(u16 bone, u8 channel_mask, Fmatrix& result)
{
	if (bone >= LL_BoneCount())
	{
		return false;
	}

	CBoneInstance instance = bone_instances[bone];
	BoneChain_Calculate(&LL_GetData(bone), instance, channel_mask, true);
	result.set(instance.mTransform);
	return true;
}

void CKinematicsAnimated::LL_ResetInertialization()
{
	for (SInertialBone& S : m_InertialBones)
	{
		S.Valid = false;
		S.Base.Clear();
		S.Layer.Clear();
		S.SourceVelocityR.set(0.f, 0.f, 0.f);
		S.SourceVelocityT.set(0.f, 0.f, 0.f);
	}
}

void CKinematicsAnimated::InertialAdvance()
{
	if (m_InertialBones.empty())
	{
		return;
	}

	const float Now = RDEVICE.fTimeGlobal;
	if (m_InertialStamp == Now)
	{
		return;
	}

	const float Gap = m_InertialStamp < 0.f ? 1.f : Now - m_InertialStamp;
	if (Gap > 0.25f)
	{
		LL_ResetInertialization();
	}

	const float Dt = std::min(Gap, 0.1f);
	for (SInertialBone& S : m_InertialBones)
	{
		if (S.Valid && m_InertialDelta > EPS_S && Gap <= 0.1f)
		{
			S.SourceVelocityT.sub(S.LastT, S.PrevT).div(m_InertialDelta);
			S.SourceVelocityR = Inertialization::QuatLog(Fquaternion().mul(S.LastQ, Inertialization::QuatInverse(S.PrevQ))).div(m_InertialDelta);

			constexpr float MaxVelocityT = 3.f;
			constexpr float MaxVelocityR = 15.f;
			if (S.SourceVelocityT.magnitude() > MaxVelocityT)
			{
				S.SourceVelocityT.set_length(MaxVelocityT);
			}

			if (S.SourceVelocityR.magnitude() > MaxVelocityR)
			{
				S.SourceVelocityR.set_length(MaxVelocityR);
			}
		}
		else
		{
			S.SourceVelocityT.set(0.f, 0.f, 0.f);
			S.SourceVelocityR.set(0.f, 0.f, 0.f);
		}

		S.PrevQ = S.LastQ;
		S.PrevT = S.LastT;
		for (SInertialOffset* Offset : { &S.Base, &S.Layer })
		{
			const float HalfLife = (Offset->Time > 0.f ? Offset->Time : m_InertialTime) / 3.f;
			Inertialization::Decay(Offset->OffsetT, Offset->VelocityT, HalfLife, Dt);
			Inertialization::Decay(Offset->OffsetR, Offset->VelocityR, HalfLife, Dt);
		}
	}

	m_InertialStamp = Now;
	m_InertialDelta = Dt;
}

void CKinematicsAnimated::InertialMarkPart(u16 part, float time, u8 channel)
{
	if (m_InertialBones.empty() || part >= MAX_PARTS)
	{
		return;
	}

	for (u16 Bone : (*m_Partition)[part].bones)
	{
		if (Bone < m_InertialBones.size())
		{
			SInertialBone& S = m_InertialBones[Bone];
			SInertialOffset& Offset = channel == 0 ? S.Base : S.Layer;
			Offset.Pending = true;
			Offset.Time = time;
			if (channel != 0)
			{
				S.LayerChannel = channel;
			}
		}
	}
}

void CKinematicsAnimated::InertialAddJump(u16 part, const CBlend& blend, float FromTime, float ToTime, float Weight)
{
	CBlend FromSample;
	FromSample.timeCurrent = FromTime;
	FromSample.stop_at_end = true;

	CBlend ToSample;
	ToSample.timeCurrent = ToTime;
	ToSample.stop_at_end = true;

	for (u16 Bone : (*m_Partition)[part].bones)
	{
		if (Bone >= m_InertialBones.size() || !m_InertialBones[Bone].Enabled)
		{
			continue;
		}

		const CMotion& Motion = *LL_GetMotion(blend.motionID, Bone);
		if (Motion.get_count() == 0)
		{
			continue;
		}

		CKey From, To;
		Dequantize(From, FromSample, Motion);
		Dequantize(To, ToSample, Motion);

		SInertialBone& S = m_InertialBones[Bone];
		SInertialOffset& Offset = blend.channel != 0 && blend.channel == S.LayerChannel ? S.Layer : S.Base;
		Offset.OffsetT.mad(Fvector().sub(From.T, To.T), Weight);
		Offset.OffsetR.mad(Inertialization::QuatLog(Fquaternion().mul(From.Q, Inertialization::QuatInverse(To.Q))), Weight);
	}
}

void CKinematicsAnimated::InertialAddSeam(u16 part, const CBlend& blend)
{
	if (m_InertialBones.empty() || part >= MAX_PARTS || blend.timeTotal <= END_EPS)
	{
		return;
	}

	const float End = blend.timeTotal - END_EPS;
	const bool Forward = blend.speed >= 0.f;
	InertialAddJump(part, blend, Forward ? End : 0.f, Forward ? 0.f : End, std::clamp(blend.Weight(), 0.f, 1.f));
}

bool CKinematicsAnimated::InertialAddRestart(u16 part, MotionID motion)
{
	if (m_InertialBones.empty() || part >= MAX_PARTS)
	{
		return false;
	}

	const CBlend* Restart = nullptr;
	for (const CBlend* B : blend_cycles[part])
	{
		if (B->channel != 0 || B->blend_state() == CBlend::eFREE_SLOT)
		{
			continue;
		}

		if (Restart != nullptr || !(B->motionID == motion) || B->blend_state() != CBlend::eAccrue || !B->stop_at_end)
		{
			return false;
		}

		Restart = B;
	}

	if (Restart == nullptr || Restart->timeTotal - END_EPS - Restart->timeCurrent > std::abs(Restart->speed) * RDEVICE.fTimeDelta)
	{
		return false;
	}

	InertialAddJump(part, *Restart, Restart->timeCurrent, 0.f, 1.f);
	return true;
}

void CKinematicsAnimated::InertialApply(u16 bone, CKey& key, bool update, u8 channel_mask)
{
	if (bone >= m_InertialBones.size())
	{
		return;
	}

	SInertialBone& S = m_InertialBones[bone];
	if (update)
	{
		const auto Capture = [&](SInertialOffset& Offset, const SInertialOffset& Other, bool OtherOuter)
		{
			if (!Offset.Pending)
			{
				return;
			}

			Offset.Pending = false;
			if (!S.Valid || !S.Enabled)
			{
				return;
			}

			const Fquaternion OtherQ = Inertialization::QuatExp(Other.OffsetR);
			Fquaternion Rest = OtherOuter ? Fquaternion().mul(Inertialization::QuatInverse(OtherQ), S.LastQ) : Fquaternion(S.LastQ);
			const Fquaternion Inner = OtherOuter ? Fquaternion(key.Q) : Fquaternion().mul(OtherQ, key.Q);
			Rest.normalize();

			Offset.OffsetT.sub(S.LastT, key.T).sub(Other.OffsetT);
			Offset.VelocityT.sub(S.SourceVelocityT, Other.VelocityT);
			Offset.OffsetR = Inertialization::QuatLog(Fquaternion().mul(Rest, Inertialization::QuatInverse(Inner)));
			Offset.VelocityR.sub(S.SourceVelocityR, Other.VelocityR);
		};

		Capture(S.Base, S.Layer, true);
		Capture(S.Layer, S.Base, false);
	}

	key.T.add(S.Base.OffsetT);
	key.Q.mul(Inertialization::QuatExp(S.Base.OffsetR), Fquaternion(key.Q));

	if (update || S.LayerChannel == 0 || (channel_mask & (1 << S.LayerChannel)) != 0)
	{
		key.T.add(S.Layer.OffsetT);
		key.Q.mul(Inertialization::QuatExp(S.Layer.OffsetR), Fquaternion(key.Q));
	}

	key.Q.normalize();

	if (update)
	{
		S.LastQ = key.Q;
		S.LastT = key.T;
		S.Valid = true;
	}
}

IBlendDestroyCallback* CKinematicsAnimated::GetBlendDestroyCallback()
{
	return m_blend_destroy_callback;
}

void CKinematicsAnimated::SetUpdateTracksCalback(IUpdateTracksCallback* callback)
{
	m_update_tracks_callback = callback;
}

void CKinematicsAnimated::SetBlendDestroyCallback(IBlendDestroyCallback* cb)
{
	m_blend_destroy_callback = cb;
}

MotionID CKinematicsAnimated::ID_Motion(const char*  N, u16 slot)
{
	MotionID 				motion_ID;
    if (slot<MAX_ANIM_SLOT){
        shared_motions* s_mots	= &m_Motions[slot].motions;
        // find in cycles
        accel_map::iterator I 	= s_mots->cycle()->find(LPSTR(N));
        if (I!=s_mots->cycle()->end())	motion_ID.set(slot,I->second);
        if (!motion_ID.valid()){
            // find in fx's
            accel_map::iterator I 	= s_mots->fx()->find(LPSTR(N));
            if (I!=s_mots->fx()->end())	motion_ID.set(slot,I->second);
        }
    }
    return motion_ID;
}

CBlend* CKinematicsAnimated::PlayFX_Safe(const char* N, float power_scale)
{
	MotionID motion_ID = ID_FX_Safe(N);
	if (motion_ID.valid())
		return PlayFX(motion_ID, power_scale);
	return nullptr;
}
