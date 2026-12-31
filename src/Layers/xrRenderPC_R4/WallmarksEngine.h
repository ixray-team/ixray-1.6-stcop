// WallmarksEngine.h: interface for the CWallmarksEngine class.
//
//////////////////////////////////////////////////////////////////////
#pragma once
#include "../../xrEngine/WallmarkHandle.h"

namespace WallmarksEngine {
	struct wm_slot;
}

class CSkeletonWallmark;
class CKinematics;

struct SkeletonBulletHit;
class CWallmarksEngine
{
public:
	typedef WallmarksEngine::wm_slot	wm_slot;

public:
	struct static_wallmark 
	{
		Fsphere				bounds;
		xr_vector<FVF::LIT>	verts;
		Flags8				flags;
		float				ttl;
		float				LifeTime; // ttl at the start
		xr_shared_ptr<StaticWallmarkHandle::CWallmarkHandle> handler;
	};

	using StaticWMVec = xr_vector<static_wallmark*>;
	using StaticWMVecIt = StaticWMVec::iterator;

	using WMSlotVec = xr_vector<wm_slot*>;
	using WMSlotVecIt = WMSlotVec::iterator;

private:
	StaticWMVec			static_pool;
	WMSlotVec			marks;
	ref_geom			hGeom;

	Fvector				sml_normal;
	CFrustum			sml_clipper;
	sPoly				sml_poly_dest;
	sPoly				sml_poly_src;

	CDB::COLLIDER		xrc;
	CDB::Collector		sml_collector;
	xr_vector<u32>		sml_adjacency;

	xrCriticalSection	lock;

	class IMatrixBuilder
	{
	protected:
		Fvector contact_point;
	public:
		virtual void CreateMatrix(Fmatrix& out, const Fvector& FaceNormal) = 0;
		virtual void FindBoxCenterAndDim(Fvector& bc, Fvector& bd) = 0;
	};

	class CMatrixBuilder_SizeCam : public IMatrixBuilder
	{
		float sz;
		bool UseCameraDirection;
	public:
		CMatrixBuilder_SizeCam(const Fvector& contact_point, float sz, bool UseCameraDirection)
			: sz(sz), UseCameraDirection(UseCameraDirection) { this->contact_point = contact_point; }

		virtual void CreateMatrix(Fmatrix& out, const Fvector& FaceNormal) override;
		virtual void FindBoxCenterAndDim(Fvector& bc, Fvector& bd) override;
	};

	class CMatrixBuilder_Oriented : public IMatrixBuilder
	{
		float halfWidth;
		float halfLength;
		Fvector direction;
	public:
		CMatrixBuilder_Oriented(const Fvector& contact_point, float halfWidth, float halfLength, const Fvector& direction)
			: halfWidth(halfWidth), halfLength(halfLength), direction(direction) { this->contact_point = contact_point; }

		virtual void CreateMatrix(Fmatrix& out, const Fvector& FaceNormal) override;
		virtual void FindBoxCenterAndDim(Fvector& bc, Fvector& bd) override;
	};

	class CMatrixBuilder_WHR : public IMatrixBuilder
	{
		float w, h, r;
	public:
		CMatrixBuilder_WHR(Fvector contact_point, float w, float h, float r)
			: w(w), h(h), r(r) { this->contact_point = contact_point; }

		virtual void CreateMatrix(Fmatrix& out, const Fvector& FaceNormal) override;
		virtual void FindBoxCenterAndDim(Fvector& bc, Fvector& bd) override;
	};
private:
	wm_slot*			FindSlot				(ref_shader shader);
	wm_slot*			AppendSlot				(ref_shader shader);
private:
	void				BuildMatrix				(Fmatrix &dest, float invsz, const Fvector& from);
	void				RecurseTri				(u32 T,	Fmatrix &mView, static_wallmark	&W);
	static_wallmark*	AddWallmark_internal	(const Fvector& Normal, ref_shader hTexture, IMatrixBuilder& matrix_builder, Flags8 WMFlags, float Simil, bool ReplaceSimilar, const Fvector* SourceFace = nullptr);

	static_wallmark*	static_wm_allocate		();
	void				LimitTimedMarks			(ref_shader Shader, const static_wallmark* Newest);
	void				static_wm_render		(static_wallmark*	W, FVF::LIT* &V);
	void				static_wm_destroy		(static_wallmark*	W	);

	void				skeleton_wm_render		(intrusive_ptr<CSkeletonWallmark>, FVF::LIT* &V);
public:
						CWallmarksEngine		();
						~CWallmarksEngine		();
	// edit wallmarks
	// Simil is the per-axis distance below which a new static wallmark is
	// considered similar to an existing one. ReplaceSimilar selects whether
	// that mark is refreshed or the new one is skipped. Tire trails skip so
	// their reference point does not move with the contact point every frame.
	static_wallmark*	AddStaticWallmark		(const Fvector& Normal, const Fvector &contact_point, ref_shader hTexture, float sz, Flags8 flags, bool UseCameraDirection = false, float Simil = 0.02f, bool ReplaceSimilar = true);
	// Oriented marks cover a rectangular footprint: halfWidth across and
	// halfLength along direction in the plane of Normal. Used by tire trails
	// to span the distance travelled between physics steps. Marks with a LifeTime of
	// their own (footprints) are limited in number, the oldest one gives way.
	static_wallmark*	AddOrientedStaticWallmark	(const Fvector& Normal, const Fvector &contact_point, ref_shader hTexture, float halfWidth, float halfLength, const Fvector& direction, const Fvector* SourceFace, Flags8 flags, float Simil = 0.02f, bool ReplaceSimilar = true, float LifeTime = 0.0f);
	static_wallmark*	AddStaticWallmark		(const Fvector& Normal, const Fvector &contact_point, ref_shader hTexture, float w, float h, float r, Flags8 flags);
	void				AddSkeletonWallmark		(intrusive_ptr<CSkeletonWallmark> wm);
	void				AddSkeletonWallmark		(const Fmatrix* xf, CKinematics* obj, ref_shader& sh, const Fvector& start, const Fvector& dir, float size, const SkeletonBulletHit* Hit = nullptr);

	// render
	void				Render					(bool UpdateLifetime = true);

	void				clear					();
};
