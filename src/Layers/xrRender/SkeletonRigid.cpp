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

void CKinematics::RenderPose::BuildPalette()
{
	Skin.resize(Instances.size());
	for (size_t Bone = 0; Bone < Instances.size(); ++Bone)
	{
		Skin[Bone] = Instances[Bone].mRenderTransform;
	}
}

void CKinematics::CaptureWorldRenderPose()
{
	if (!NextWorldPose || NextWorldPose.use_count() != 1)
	{
		NextWorldPose = xr_make_shared<RenderPose>();
	}
	auto& Pose = *NextWorldPose;
	Pose.Frame = Device.dwFrame;
	Pose.Bounds = vis;
	Pose.Visibility = visimask;
	const u16 Count = LL_BoneCount();
	Pose.Instances.assign(bone_instances, bone_instances + Count);
	// Pack the frozen instances alongside game updates in SubmitCasters.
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
	WorldPoseFrame = Device.dwFrame;
	// A new or reactivated visual has no front buffer. Seed the back
	// buffer without mutating the live skeleton while the camera reads it.
	if (!WorldPose || WorldPose->Frame + 1 != Device.dwFrame)
	{
		CaptureWorldRenderPose();
	}
	return true;
}

bool CKinematics::HasPoseCallbacks() const
{
	// Attachment and action callbacks run in FinishWorldRenderPose after the batch.
	if (Update_Callback && (Update_Callback != PoseCallbacks.Full || PoseCallbacks.Pose))
	{
		return true;
	}
	for (u16 Index = 0; Index < LL_BoneCount(); ++Index)
	{
		if (bone_instances[Index].callback())
		{
			return true;
		}
	}
	return false;
}

bool CKinematics::BeginPoseMatrices()
{
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	if (UCalc_Time == RDEVICE.dwTimeGlobal)
	{
		return true;
	}
	if (Type == MT_SKELETON_RIGID)
	{
		return !HasPoseCallbacks();
	}
	if (Type != MT_SKELETON_ANIM)
	{
		return false;
	}
	// Advancing tracks can dispatch game callbacks. Keep this on the producer.
	OnCalculateBones();
	return UCalc_Time != RDEVICE.dwTimeGlobal;
}

bool CKinematics::PreparePoseMatrices()
{
	PROF_EVENT("Render.WorldBones.LocalMatrices");
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	// Other track callbacks may have changed the hook list since BeginPoseMatrices.
	if (UCalc_Time == RDEVICE.dwTimeGlobal || !HasPoseCallbacks())
	{
		const bool ReadPose = std::exchange(ReadWorldRenderPose, false);
		xr_scope_exit Restore([ReadPose] { ReadWorldRenderPose = ReadPose; });
		PrimaryPending = false;
		CalculateBonesImpl(true, true, nullptr, true);
		CaptureWorldRenderPose();
		return true;
	}
	LocalMatrices.resize(LL_BoneCount());
	for (u16 Index = 0; Index < LL_BoneCount(); ++Index)
	{
		CBoneInstance Instance = bone_instances[Index];
		BuildBoneMatrix(bones->at(Index), Instance, &Fidentity, u8(-1));
		LocalMatrices[Index] = Instance.mTransform;
	}
	return false;
}

void CKinematics::PublishWorldRenderPose(bool MatricesReady)
{
	const bool ReadPose = std::exchange(ReadWorldRenderPose, false);
	xr_scope_exit Restore([ReadPose] { ReadWorldRenderPose = ReadPose; });
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	PrimaryPending = false;
	CalculateBonesImpl(true, true, MatricesReady ? LocalMatrices.data() : nullptr);
	CaptureWorldRenderPose();
}

void CKinematics::FinishWorldRenderPose()
{
	// Keep the owner and its callback list stable through dispatch. Changing
	// the binding cancels work scheduled for the previous registration.
	xrCriticalSectionGuard Guard(UCalc_Mutex);
	if (std::exchange(PrimaryPending, false) && Update_Callback && Update_Callback == PoseCallbacks.Full && PoseCallbacks.Primary)
	{
		PROF_EVENT("Render.WorldBones.PostPoseCallbacks");
		PoseCallbacks.Primary(this);
	}
}

void CKinematics::CommitWorldRenderPose()
{
	if (NextWorldPose && NextWorldPose->Frame == Device.dwFrame)
	{
		WorldPose.swap(NextWorldPose);
	}
}

CKinematics::RenderPose* CKinematics::GetWorldRenderPose() const
{
	if (!ReadWorldRenderPose)
	{
		return nullptr;
	}
	if (Device.IsRenderPreparationThread())
	{
		return NextWorldPose && NextWorldPose->Frame == Device.dwFrame ? NextWorldPose.get() : nullptr;
	}
	return g_bRendering.load(std::memory_order_relaxed) && WorldPose && WorldPose->Frame + 1 == Device.dwFrame
		? WorldPose.get() : nullptr;
}

xr_shared_ptr<const xr_vector<Fmatrix>> CKinematics::ShareWorldRenderPalette() const
{
	if (const auto* Pose = GetWorldRenderPose())
	{
		return {Device.IsRenderPreparationThread() ? NextWorldPose : WorldPose, &Pose->Skin};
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
	CalculateBonesImpl(bForceExact, false);
}

void CKinematics::CalculateBonesImpl(bool bForceExact, [[maybe_unused]] bool PublishingPose, const Fmatrix* Local, bool TracksReady)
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
	if (!Local && !TracksReady)
	{
		OnCalculateBones();
	}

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
	const bool CountRenderAnimation = !TracksReady && !RDEVICE.IsRenderPreparationThread();
	if (CountRenderAnimation)
	{
		RDEVICE.Statistic->Animation.Begin();
	}
#endif

	{
		xrCriticalSectionGuard HierarchyGuard(UCalc_Mutex2);
		CalculateHierarchy(bones->at(iRoot), &Fidentity, Local);
	}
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
		UCalc_Visibox = TracksReady || RDEVICE.IsRenderPreparationThread()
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
	auto Callback = Update_Callback;
#if RENDER == R_R4
	if (PublishingPose && Callback && Callback == PoseCallbacks.Full)
	{
		PrimaryPending = PoseCallbacks.Primary != nullptr;
		Callback = PoseCallbacks.Pose;
	}
	else
	{
		// A full recalculation supersedes the pending post-pose update.
		PrimaryPending = false;
	}
#endif
	if (Callback)
	{
		Callback(this);
	}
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

void CKinematics::CLBone( const CBoneData* bd, CBoneInstance &bi, const Fmatrix *parent, u8 channel_mask, const Fmatrix* Local)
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
			if (Local)
			{
				bi.mTransform.mul_43(*parent, Local[SelfID]);
			}
			else
			{
				BuildBoneMatrix(bd, bi, parent, channel_mask);
			}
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
	BoneChain_Calculate(&LL_GetData(id),bi,mask_channel,ignore_callbacks);
#ifndef MASTER_GOLD
	R_ASSERT( _valid( bi.mTransform ) );
#endif
	pos.set( bi.mTransform );
	// An isolated animation channel supplies its own translation as well as rotation.
	if (mask_channel & 1)
	{
		pos.c.set(bone_instances[id].mTransform.c);
	}
}

void CKinematics::Bone_Calculate(CBoneData* bd, Fmatrix* parent)
{
	xrCriticalSectionGuard Guard(UCalc_Mutex2);
	CalculateHierarchy(bd, parent, nullptr);
}

void CKinematics::CalculateHierarchy(CBoneData* bd, Fmatrix* parent, const Fmatrix* Local)
{
	u16 SelfID = bd->GetSelfID();
	CBoneInstance &BONE_INST = bone_instances[SelfID];
	CLBone(bd, BONE_INST, parent, u8(-1), Local);
	// Calculate children
	for (CBoneData* BD : bd->children)
		CalculateHierarchy(BD, &BONE_INST.mTransform, Local);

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
