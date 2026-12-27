#ifndef	Kinematics_included
#define	Kinematics_included
#pragma once

#include "../../xrEngine/VisMask.h"
#include "RenderVisual.h"
#include "../../xrEngine/AI/alife_space.h"	

typedef void (* UpdateCallback)		(IKinematics*	P);

class CBoneData;
class IBoneData;
class IKinematicsAnimated;
class IRenderVisual;
class CBoneInstance;
struct	SEnumVerticesCallback;

// 10 fps
#define UCalc_Interval		(u32(100))

class IKinematics
{
public:
	ALife::_OBJECT_ID parent_object_id = ALife::_OBJECT_ID(-1);
	typedef xr_vector<std::pair<shared_str,u16> >	accel;
	struct	pick_result
	{
		Fvector	normal;
		float	dist;
		Fvector	tri[3];
	};

	ALife::_OBJECT_ID GetParentObjectId() { return parent_object_id; }
	void SetParentObjectId(ALife::_OBJECT_ID id) { parent_object_id = id; }

	virtual		void					Bone_Calculate		(CBoneData* bd, Fmatrix* parent) = 0;
	virtual		void					Bone_GetAnimPos(Fmatrix& pos,u16 id, u8 channel_mask, bool ignore_callbacks) = 0;

	virtual		bool					PickBone			(const Fmatrix &parent_xform, pick_result &r, float dist, const Fvector& start, const Fvector& dir, u16 bone_id) = 0;
	virtual		void					EnumBoneVertices	(SEnumVerticesCallback &C, u16 bone_id = u16(-1)) = 0;
	virtual		void					EnumBoneVertices	(xr_vector<Fvector>& m_vec, u16 bone_id = u16(-1)) {};
	virtual		void					EnumBoneVertices	(buffer_vector<Fvector>& m_vec, u16 bone_id = u16(-1)) {};

	virtual		u32						GetFacesCount(u16 bone_id = u16(-1)) { return 0; }
	// Low level interface
	virtual u16					_BCL	LL_BoneID(const char*  B) = 0;
	virtual u16					_BCL	LL_BoneID(const shared_str& B) = 0;
	virtual const char*				_BCL	LL_BoneName_dbg(u16 ID) = 0;

	virtual CInifile*			_BCL	LL_UserData() = 0;
	virtual accel*						LL_Bones() = 0;

	virtual ICF CBoneInstance&	_BCL	LL_GetBoneInstance(u16 bone_id) = 0;

	virtual CBoneData&			_BCL	LL_GetData(u16 bone_id) = 0;

virtual	const IBoneData&		_BCL	GetBoneData(u16 bone_id) const = 0;

	virtual u16					_BCL	LL_BoneCount()const = 0;
	virtual u16							LL_VisibleBoneCount() = 0;

	virtual ICF			Fmatrix& _BCL	LL_GetTransform(u16 bone_id) = 0;
	virtual ICF const	Fmatrix& _BCL	LL_GetTransform(u16 bone_id) const = 0;

	virtual ICF			void	 _BCL	LL_GetBoneLocalPosition(u16 bone_id, Fvector& result) {};
	virtual ICF			void	 _BCL	LL_GetBoneLocalTransform(u16 bone_id, Fmatrix& result) {};
	virtual ICF			void	 _BCL	LL_GetBoneWorldPosition(u16 bone_id, const Fmatrix& xform, Fvector& result) {};
	virtual ICF			void	 _BCL	LL_GetBoneWorldTransform(u16 bone_id, const Fmatrix& xform, Fmatrix& result) {};
	virtual ICF			void	 _BCL	CalculateBBox(bool bforce = true) {};

	virtual ICF Fmatrix&				LL_GetTransform_R(u16 bone_id) = 0;
	virtual Fobb&						LL_GetBox(u16 bone_id) = 0;
	virtual const Fbox&			_BCL	GetBox()const = 0;
	virtual void						LL_GetBindTransform(xr_vector<Fmatrix>& matrices) = 0;
	virtual void						LL_GetBindTransform(buffer_vector<Fmatrix>& matrices) {};
	virtual int 						LL_GetBoneGroups(xr_vector<xr_vector<u16> >& groups) = 0;

	virtual u16					_BCL	LL_GetBoneRoot() = 0;
	virtual void						LL_SetBoneRoot(u16 bone_id) = 0;

	virtual bool				_BCL	LL_GetBoneVisible(u16 bone_id) = 0;
	virtual void						LL_SetBoneVisible(u16 bone_id, bool val, bool bRecursive) = 0;
	virtual VisMask				_BCL	LL_GetBonesVisible() = 0;
	virtual void						LL_SetBonesVisible(VisMask mask) = 0;
	virtual void						LL_SetBonesVisibleAll() = 0;

	virtual void						LL_SetSimpleBoneVisible(u16 bone_id, bool val){};
	virtual bool						LL_GetSimpleBoneVisible(u16 bone_id){return false;};

	virtual void						BonesHistory_Invalidate() = 0;

	virtual void						LL_SetShader(LPCSTR sh_name) {};
	virtual void						LL_RestoreShader() {};
	virtual void						LL_SetShader(u16 bone_id, LPCSTR sh_name) {};
	virtual void						LL_RestoreShader(u16 bone_id) {};

	virtual void						LL_SetTexture(LPCSTR tex_name) {};
	virtual void						LL_RestoreTexture() {};
	virtual void						LL_SetTexture(u16 bone_id, LPCSTR tex_name) {};
	virtual void						LL_RestoreTexture(u16 bone_id) {};
	virtual void						LL_SetTexture(const shared_str& source_name, LPCSTR tex_name) {};

	virtual xr_vector<IRenderVisual*>& LL_GetChilds() { static xr_vector<IRenderVisual*>  childs; return childs; };
	// Main functionality
	virtual void						CalculateBones(bool bForceExact	= false) = 0; // Recalculate skeleton
	virtual void						CalculateBones_Invalidate() = 0;
	virtual void						Callback(UpdateCallback C, void* Param) = 0;

	//	Callback: data manipulation
	virtual void						SetUpdateCallback(UpdateCallback pCallback) = 0;
	virtual void						SetUpdateCallbackParam(void* pCallbackParam) = 0;

	virtual UpdateCallback				GetUpdateCallback() = 0;
	virtual void*						GetUpdateCallbackParam() = 0;
	//UpdateCallback						Update_Callback;
	//void*								Update_Callback_Param;
	virtual IRenderVisual*		_BCL 	dcast_RenderVisual() = 0;
	virtual IKinematicsAnimated*		dcast_PKinematicsAnimated() = 0;
	virtual void ReloadUserData() {};
	// debug
#ifdef DEBUG_DRAW
	virtual void						DebugRender			(Fmatrix& XFORM) = 0;
#endif

	virtual shared_str					getDebugName		() = 0;
	// Model-space transform for drawing one bone and its descendants this frame.
	// BI_NONE clears it. The animation, collision and bone queries keep their original pose.
	virtual bool SetRenderSubtreeTransform(u16 Root, const Fmatrix& Transform) { return false; }

	enum class ShaderSwitchResult
	{
		Bound,
		NoSurface,
		MissingSource,
		MissingTarget,
		Unsupported
	};
	// One optional material switch per skeleton instance. A pooled visual always returns to its source shader.
	// EmissiveScale multiplies the linear emissive output of the matched surfaces while the target shader is enabled.
	virtual ShaderSwitchResult BindSurfaceShaderSwitch(const shared_str& Source, const shared_str& Target, float EmissiveScale = 1.0f) { return ShaderSwitchResult::Unsupported; }
	virtual void SetSurfaceShaderSwitch(bool Enabled) {}
	virtual void ClearSurfaceShaderSwitch() {}

	// Tire geometry is in the model's bind pose.
	struct TireShape
	{
		Fvector Center;
		Fvector Axis;
		float HalfWidth;
		float RimRadius;
		float BulgeFactor;
	};
	// World planes point into the tread. dot(Normal, P) = PlaneOffset.
	// An unused plane has a zero normal. Publish both in one physics step.
	struct TirePlane
	{
		Fvector Normal{};
		float PlaneOffset = 0.f;
	};
	struct TireContacts
	{
		u32 Generation = 0;
		TirePlane Planes[2]{};
	};
	// A successful binding exposes a renderer-owned counter valid for the
	// lifetime of the model. Zero suspends collection, including on parked cars.
	virtual const xr_atomic_u32* BindTire(u16 Bone, const TireShape& Shape) { return nullptr; }
	virtual void SetTireContacts(u16 Bone, const TireContacts& Contacts) {}
};

IC IKinematics* PKinematics (IRenderVisual* V) { return V?V->dcast_PKinematics():0;}

#endif	//	Kinematics_included
