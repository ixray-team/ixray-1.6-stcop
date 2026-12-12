//---------------------------------------------------------------------------
#include 	"stdafx.h"


#include 	"SkeletonCustom.h"
#include <algorithm>
#include <utility>
#if RENDER == R_R4
#include "SkeletonX.h"
#endif

extern int	psSkeletonUpdate;

#ifdef DEBUG
void check_kinematics(CKinematics* _k, const char* s);
#endif

#if RENDER == R_R4
extern ENGINE_API xr_atomic_bool g_bRendering;

thread_local bool CKinematics::ReadWorldRenderPose = false;
thread_local CKinematics::PoseUsage CKinematics::WorldPoseUsage{};

void CKinematics::CaptureWorldRenderPose(u8 Index)
{
	auto& Storage = RenderPoses[Index];
	if (!Storage || Storage.use_count() != 1)
	{
		Storage = xr_make_shared<RenderPose>();
	}
	auto& Pose = *Storage;
	Pose.Frame = Device.dwFrame;
	Pose.Bounds = vis;
	Pose.Visibility = visimask;
	const u16 Count = LL_BoneCount();
	Pose.Instances.assign(bone_instances, bone_instances + Count);
	Pose.Skin.resize(Count);
	for (u16 Bone = 0; Bone < Count; ++Bone)
	{
		Pose.Skin[Bone] = bone_instances[Bone].mRenderTransform;
	}
	Pose.Children.clear();
	Pose.ChildVisibility.assign(children.size() + children_invisible.size(), 0);
	for (auto* Child : children)
	{
		auto* Mesh = static_cast<CSkeletonX*>(Child);
		if (Mesh->get_simple_visible())
		{
			Pose.Children.push_back(Mesh);
			Pose.ChildVisibility[Mesh->get_child_id()] = 1;
		}
	}
}

bool CKinematics::QueueWorldRenderPose()
{
	if (WorldPoseFrame == Device.dwFrame)
	{
		return false;
	}
	if (WorldPoseReady.exchange(false, std::memory_order_acquire))
	{
		PreviousWorldPose = 1 - PreviousWorldPose;
	}
	const bool Resume = Device.dwFrame - WorldPoseFrame > 1;
	WorldPoseFrame = Device.dwFrame;
	if (Resume || !RenderPoses[PreviousWorldPose])
	{
		// Seed from live bones after a visibility gap or a mode switch.
		const bool ReadPose = std::exchange(ReadWorldRenderPose, false);
		xr_scope_exit RestoreReadPose([ReadPose] { ReadWorldRenderPose = ReadPose; });
		xrCriticalSectionGuard Guard(UCalc_Mutex);
		CalculateBones(true);
		CaptureWorldRenderPose(PreviousWorldPose);
		// The read bank already holds this frame. Keep it selected next frame
		// instead of scheduling a second calculation and copy into the other bank.
		return false;
	}
	return true;
}

void CKinematics::PublishWorldRenderPose()
{
	if (WorldPoseFrame != Device.dwFrame)
	{
		return;
	}

	// The read bank is fixed for this frame. Publish into the other bank for the next frame.
	const bool ReadPose = std::exchange(ReadWorldRenderPose, false);
	xr_scope_exit RestoreReadPose([ReadPose] { ReadWorldRenderPose = ReadPose; });
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	CalculateBones(true);
	CaptureWorldRenderPose(1 - PreviousWorldPose);
	WorldPoseReady.store(true, std::memory_order_release);
}

void CKinematics::PrepareWorldRenderPose()
{
	if (QueueWorldRenderPose())
	{
		PublishWorldRenderPose();
	}
}

CKinematics::RenderPose* CKinematics::GetWorldRenderPose() const
{
	if (!ReadWorldRenderPose || !g_bRendering.load(std::memory_order_relaxed) || Device.dwFrame - WorldPoseFrame > 1)
	{
		return nullptr;
	}

	// Shadow playback can encounter a skeleton before it is queued for this frame.
	const bool PublishedEarlier = WorldPoseFrame != Device.dwFrame && WorldPoseReady.load(std::memory_order_acquire);
	auto* Pose = RenderPoses[PublishedEarlier ? 1 - PreviousWorldPose : PreviousWorldPose].get();
	if (Pose && WorldPoseProfileFrame != Device.dwFrame)
	{
		WorldPoseProfileFrame = Device.dwFrame;
		if (Device.dwFrame - Pose->Frame == 1)
		{
			++WorldPoseUsage.PreviousFrame;
		}
		else if (Pose->Frame != Device.dwFrame)
		{
			++WorldPoseUsage.Reused;
		}
	}
	return Pose;
}

xr_shared_ptr<const xr_vector<Fmatrix>> CKinematics::ShareWorldRenderPalette() const
{
	if (const auto* Pose = GetWorldRenderPose())
	{
		const auto& Owner = RenderPoses[Pose == RenderPoses[PreviousWorldPose].get() ? PreviousWorldPose : 1 - PreviousWorldPose];
		return {Owner, &Pose->Skin};
	}
	return {};
}

bool CKinematics::HasCurrentPose()
{
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	return UCalc_Time == RDEVICE.dwTimeGlobal;
}
#endif

void CKinematics::CalculateBones(bool bForceExact)
{
	PROF_EVENT("CKinematics::CalculateBones");
#if RENDER == R_R4
	if (GetWorldRenderPose())
	{
		return;
	}
	xrCriticalSectionGuard guard(&UCalc_Mutex);
#endif
	// early out.
	// check if the info is still relevant
	// skip all the computations - assume nothing changes in a small period of time :)
	if (RDEVICE.dwTimeGlobal == UCalc_Time)
		return;	// early out for "fast" update

#if RENDER != R_R4
	xrCriticalSectionGuard guard(&UCalc_Mutex);
#endif
	OnCalculateBones();

	if (!bForceExact && (RDEVICE.dwTimeGlobal < (UCalc_Time + UCalc_Interval)))	
		return;	// early out for "slow" update

	if (Update_Visibility)
		Visibility_Update();


	// here we have either:
	//	1:	timeout elapsed
	//	2:	exact computation required
	UCalc_Time = RDEVICE.dwTimeGlobal;

	// exact computation
	// Calculate bones
#ifdef DEBUG
	const bool CountRenderAnimation = !RDEVICE.IsRenderPreparationThread();
	if (CountRenderAnimation)
	{
		RDEVICE.Statistic->Animation.Begin();
	}
#endif

	Bone_Calculate(bones->at(iRoot),&Fidentity);
#ifdef DEBUG
	check_kinematics				(this, dbg_name.c_str() );
	if (CountRenderAnimation)
	{
		RDEVICE.Statistic->Animation.End();
	}
#endif
	VERIFY( LL_GetBonesVisible()._visimask.flags !=0 );
	// Calculate BOXes/Spheres if needed
	UCalc_Visibox++; 
	if (UCalc_Visibox>=psSkeletonUpdate) 
	{
		// mark
#if RENDER == R_R4
		UCalc_Visibox = RDEVICE.IsRenderPreparationThread()
			? -static_cast<s32>((RDEVICE.dwFrame + iRoot) % std::max(1, psSkeletonUpdate - 1))
			: -(::Random.randI(psSkeletonUpdate - 1));
#else
		UCalc_Visibox = -(::Random.randI(psSkeletonUpdate-1));
#endif

		CalculateBBox();

#ifdef DEBUG
		// Validate
		VERIFY3	(_valid(vis.box.min)&&_valid(vis.box.max),	"Invalid bones-xform in model", dbg_name.c_str());
		if(vis.sphere.R>1000.f)
		{
			for(u16 ii=0; ii<LL_BoneCount();++ii){
				Fmatrix tr;
				tr = LL_GetTransform(ii);
				Msg("bone %s",LL_BoneName_dbg(ii));
				Log("bone_matrix",tr);
			}
			Log("end-------");
		}
		VERIFY3	(vis.sphere.R<1000.f,						"Invalid bones-xform in model", dbg_name.c_str());
#endif
	}

	//
	if (Update_Callback)
		Update_Callback(this);
}

#ifdef DEBUG
void check_kinematics(CKinematics* _k, const char* s)
{
	CKinematics* K = _k;
	Fmatrix&	MrootBone		= K->LL_GetBoneInstance(K->LL_GetBoneRoot()).mTransform;
	if(MrootBone.c.y >10000)
	{	
		Msg("all bones transform:--------[%s]",s);
		
		for(u16 ii=0; ii<K->LL_BoneCount();++ii){
			Fmatrix tr;

			tr = K->LL_GetTransform(ii);
			Msg("bone %s",K->LL_BoneName_dbg(ii));
			Log("bone_matrix",tr);
		}
		Log("end-------");
		VERIFY3(0,"check_kinematics failed for ", s);
	}
}
#endif

void CKinematics::BuildBoneMatrix( const CBoneData* bd, CBoneInstance &bi, const Fmatrix *parent, u8 channel_mask/* = (1<<0)*/ )
{
	bi.mTransform.mul_43(*parent,bd->bind_transform);
}

void CKinematics::CLBone( const CBoneData* bd, CBoneInstance &bi, const Fmatrix *parent, u8 channel_mask /*= (1<<0)*/)
{
	u16 SelfID = bd->GetSelfID();

	if (LL_GetBoneVisible(SelfID))
	{
		if (bi.callback_overwrite())
		{
			if (bi.callback())
				bi.callback()(&bi);
		}
		else
		{
			BuildBoneMatrix( bd, bi, parent, channel_mask );
#ifndef MASTER_GOLD
			R_ASSERT2( _valid( bi.mTransform ), "anim kils bone matrix" ); 
#endif // #ifndef MASTER_GOLD
			if (bi.callback())
			{
				bi.callback()(&bi);
#ifndef MASTER_GOLD
				R_ASSERT2( _valid( bi.mTransform ), make_string<const char*>( "callback kils bone matrix bone: %s " , bd->name.c_str() ) );
#endif // #ifndef MASTER_GOLD
			}
		}
		bi.mRenderTransform.mul_43(bi.mTransform,bd->m2b_transform);
	}
	else
	{
		// Collapse a hidden bone into its parent. A zero matrix pulls skinned vertices to the model origin.
		bi.mTransform.scale(0.f, 0.f, 0.f);
		bi.mTransform.c = parent->c;
		bi.mRenderTransform.mul_43(bi.mTransform, bd->m2b_transform);
	}
}

void CKinematics::Bone_GetAnimPos(Fmatrix& pos,u16 id,u8 mask_channel, bool ignore_callbacks)
{
#if RENDER == R_R4
	if (mask_channel == u8(-1) && !ignore_callbacks)
	{
		if (const auto* Pose = GetWorldRenderPose())
		{
			R_ASSERT(id < Pose->Instances.size());
			pos.set(Pose->Instances[id].mTransform);
			return;
		}
	}
#endif
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	R_ASSERT(id<LL_BoneCount());
	CBoneInstance bi = bone_instances[id];
	Fvector last_c = bi.mTransform.c;
	BoneChain_Calculate(&LL_GetData(id),bi,mask_channel,ignore_callbacks);
#ifndef MASTER_GOLD
	R_ASSERT( _valid( bi.mTransform ) );
#endif
	pos.set( bi.mTransform );
	pos.c.set(last_c);
}

void CKinematics::Bone_Calculate(CBoneData* bd, Fmatrix *parent)
{
	xrCriticalSectionGuard guard(&UCalc_Mutex2);
	u16 SelfID = bd->GetSelfID();
	CBoneInstance &BONE_INST = bone_instances[SelfID];
	CLBone( bd, BONE_INST, parent, u8(-1) );
	// Calculate children
	for (CBoneData* BD : bd->children)
		Bone_Calculate(BD, &BONE_INST.mTransform);

}

void CKinematics::BoneChain_Calculate(const CBoneData* bd, CBoneInstance &bi, u8 mask_channel, bool ignore_callbacks)
{
	u16 SelfID = bd->GetSelfID();

	//ignore callbacks
	BoneCallback bc = bi.callback();
	bool ow = bi.callback_overwrite();
	if(ignore_callbacks)
		bi.set_callback( bi.callback_type(), nullptr, bi.callback_param(), false );

	if(SelfID==LL_GetBoneRoot())
	{
		CLBone( bd, bi, &Fidentity, mask_channel );
		//restore callback	
		bi.set_callback( bi.callback_type(), bc, bi.callback_param(), ow );
		return;
	}
	u16 ParentID = bd->GetParentID();
	R_ASSERT( ParentID != BI_NONE );
	CBoneData* ParrentDT = &LL_GetData(ParentID);
	CBoneInstance parrent_bi = bone_instances[ParentID];
	BoneChain_Calculate(ParrentDT, parrent_bi, mask_channel, ignore_callbacks);
	CLBone( bd, bi, &parrent_bi.mTransform, mask_channel );
	//restore callback
	bi.set_callback( bi.callback_type(), bc, bi.callback_param(), ow );

}
