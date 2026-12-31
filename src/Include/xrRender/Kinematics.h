#ifndef	Kinematics_included
#define	Kinematics_included
#pragma once

#include "../../xrEngine/VisMask.h"
#include "RenderVisual.h"
#include "SkeletonBullet.h"
#include "../../xrEngine/AI/alife_space.h"	

typedef void (* UpdateCallback)		(IKinematics*	P);

class IWallMarkArray;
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

	// Opt-in CPU geometry. Backends without a mesh keep the normal collision form.
	virtual bool BindBulletMesh() { return false; }
	// Stable pane order for this model. Damage is a fraction of each pane's durability.
	virtual u32 BindBulletGlass(u32& LayoutId) { return 0; }
	virtual void SetBulletGlassDamage(const xr_vector<float>& Damage) {}
	virtual bool TraceBullet(const Fmatrix& World, const Fvector& Start, const Fvector& Direction, float Range, u32 PreviousPane, bool Continuing, SkeletonBulletHit& Hit) { return false; }
	virtual void AddBulletMark(const Fmatrix* World, IWallMarkArray* Marks, const SkeletonBulletHit& Hit, float Size) {}

	// Permanent offsets in the undeformed model's bind pose, shared by all surfaces.
	struct BodyDentSpan
	{
		// Distances on either side of the primary hit along a unit segment axis.
		Fvector Axis{};
		float Back = 0.f;
		float Front = 0.f;
		float BackWeight = 1.f;
		float FrontWeight = 1.f;
	};
	// Finite obstacle footprint in bind space. One normalized displacement
	// per sample, with a zero border outside the lattice.
	struct BodyDentPatch
	{
		static constexpr int Columns = 21;
		static constexpr int Rows = 15;
		static constexpr int Count = Columns * Rows;
		Fvector Right{};
		float StepX = 0.f;
		float StepY = 0.f;
		u8 Depth[Count]{};
		// Finite wall constraint in millimetres along the inward axis from
		// the patch origin. Zero means no constraint, including at holes.
		// Preserve fractional millimetres across incremental repairs.
		// DNT5 still stores a packed array of u16 millimetres.
		float Stop[Count]{};

		bool HasStop() const
		{
			for (float Value : Stop)
			{
				if (Value > 0.f)
				{
					return true;
				}
			}
			return false;
		}
	};
	struct BodyDent
	{
		BodyDentSpan Span;
		xr_shared_ptr<const BodyDentPatch> Patch;
		Fvector Center{};
		Fvector Offset{};
		float Radius = 0.f;
		u32 Seed = 0; // Zero preserves the original, unseeded fold pattern.
	};
	struct BodyDentSettings
	{
		static constexpr float MaxRandomness = 12.f;
		static constexpr float MaxBulge = 6.f;
		static constexpr float MaxSpread = 6.f;
		float MaxOffset = 0.f;
		float RadiusFactor = 1.f;
		float Randomness = 0.f;
		float Bulge = 0.f;
		float Spread = 0.f;
		float GlassLimit = 0.f;
	};
	// Frontmost point on the deformable mesh, relative to the contact plane.
	struct BodyDentProfile
	{
		float Rest[BodyDentPatch::Count];
		float Current[BodyDentPatch::Count];
	};
	virtual bool GetBodyDentProfile(const BodyDent& Impact, const BodyDentPatch& Patch, const xr_vector<BodyDent>& Previous, BodyDentProfile& Profile) const { return false; }
	struct BodyDentWheel
	{
		u16 Bone;
		Fvector Center;
		bool Fixed;

		// The axle can move horizontally but never follow a crushed roof or
		// change height when the chassis pitches. Up is world up in model space.
		static Fvector HorizontalShift(Fvector Shift, const Fvector& Up)
		{
			Shift.y = 0.f;
			Shift.mad(Up, -Shift.dotproduct(Up));
			return Shift;
		}
	};
	virtual void BindBodyDents(const BodyDentSettings& Settings, const xr_vector<BodyDentWheel>& Wheels, const xr_vector<u16>& Controls) {}
	struct BodyDentHinge
	{
		u16 Bone;
		u16 Parent;
		Fvector Anchor;
		Fvector Shift{};

		Fvector Correction(const Fmatrix& ParentSkin, const Fmatrix& LeafSkin) const
		{
			// The panel vertices already contain the dent in bind space.
			// Keep its anchor on the parent instead of rotating the dent twice.
			Fvector Fixed, Rotated;
			ParentSkin.transform_dir(Fixed, Shift);
			LeafSkin.transform_dir(Rotated, Shift);
			Fixed.sub(Rotated);
			return Fixed;
		}
	};
	// Light centers are in the same bind space as the dent field. Return
	// their displacements synchronously, including for parked or hidden cars.
	struct BodyDentLight
	{
		u16 Bone;
		Fvector Center;
		float Limit;
		Fvector Shift{};
		u8 Group = 0;
		bool LocalOnly = false;
		static constexpr float DefaultRadius = 0.35f;
		float Radius = 0.f; // Inherit the vehicle setting until the fixture is bound.

		bool Broken() const
		{
			return Limit > 0.f && Shift.square_magnitude() >= Limit * Limit;
		}

		static bool Hidden(const xr_vector<BodyDentLight>& Lights, u16 BoneId, const Fvector& Point)
		{
			float Best = 0.f;
			bool SharedBone = false;
			const BodyDentLight* Nearest = nullptr;
			for (const auto& Lamp : Lights)
			{
				if (Lamp.Bone != BoneId)
				{
					continue;
				}
				// Projector bones can carry distant instrument lighting. Dedicated
				// cabin lamps can have wide diffusers far from the light origin.
				SharedBone |= Lamp.LocalOnly;
				const float Distance = Point.distance_to_sqr(Lamp.Center);
				if (!Nearest || Distance < Best)
				{
					Best = Distance;
					Nearest = &Lamp;
				}
			}
			if (!Nearest)
			{
				return false;
			}
			if (SharedBone)
			{
				const float Reach = Nearest->Radius > 0.f ? Nearest->Radius : DefaultRadius;
				return Best <= Reach * Reach && Nearest->Broken();
			}
			// Some vehicles skin both rear overlays to the left lamp bone.
			// Only reassign a distant overlay to a close lamp on the same switch.
			if (Best > DefaultRadius * DefaultRadius)
			{
				constexpr float MountedRadius = 0.15f;
				float Closest = MountedRadius * MountedRadius;
				for (const auto& Lamp : Lights)
				{
					if (Lamp.Group == Nearest->Group)
					{
						const float Distance = Point.distance_to_sqr(Lamp.Center);
						if (Distance <= Closest)
						{
							Closest = Distance;
							Nearest = &Lamp;
						}
					}
				}
			}
			return Nearest->Broken();
		}
	};
	// One bind-space impact per newly broken pane. Gameplay chooses the effects.
	struct BodyDentGlassBreak
	{
		u32 Pane = u32(-1);
		Fvector Position{};
		u16 Bone = u16(-1);
		float DisplacementSquared = 0.f;

		// Keep the strongest displacement on this pane, ignoring old failures.
		bool CheckPoint(const Fvector& Point, u16 PointBone, const Fvector& Shift, float LimitSquared, bool WasBroken)
		{
			const float Distance = Shift.square_magnitude();
			if (!(LimitSquared > 0.f && Distance >= LimitSquared))
			{
				return false;
			}
			if (!WasBroken && Distance > DisplacementSquared)
			{
				DisplacementSquared = Distance;
				Position.add(Point, Shift);
				Bone = PointBone;
			}
			return true;
		}
	};
	virtual xr_vector<BodyDentGlassBreak> SetBodyDents(const xr_vector<BodyDent>& Dents, xr_vector<BodyDentLight>& Lights, xr_vector<BodyDentHinge>& Hinges, xr_vector<u8>* CrushedPanes = nullptr) { return {}; }
	virtual bool GetGlassPaneSize(u32 Pane, Fvector& Size) const { return false; }
	// Bind-space pane center with body deformation, before bone/world transforms.
	virtual bool GetGlassPaneCenter(u32 Pane, Fvector& Center, u16& Bone) const { return false; }
#if defined(IXRAY_UNIT_TEST)
	struct TireTestStats
	{
		u32 BoundWheels = 0;
		u32 ContactWheels = 0;
		u32 DeformedWheels = 0;
		u32 DryGlassSurfaces = 0;
		u32 PhysicsContactWheels = 0;
		u32 PhysicsGeneration = 0;
		u32 RenderGeneration = 0;
		u32 CurrentGeneration = 0;
		u32 PoseFrame = u32(-1);
		u32 WindowSurfaces = 0;
		u32 GaugeSurfaces = 0;
	};
	virtual void ReadTireTestStats(TireTestStats& Stats) const {}
#endif
};

IC IKinematics* PKinematics (IRenderVisual* V) { return V?V->dcast_PKinematics():0;}

#endif	//	Kinematics_included
