// Portal.h: interface for the CPortal class.
//
//////////////////////////////////////////////////////////////////////
#pragma once

class CPortal;
class CSector;
class CPortalTraverser;
namespace R_dsgraph { struct StaticGraphCapture; }

struct _scissor :
	public Fbox2
{
	float	depth;
};

// Connector
class CPortal :
	public IRender_Portal
#ifdef DEBUG_DRAW
	, public pureRender
#endif
{
private:
	FixedVector<Fvector,8>				poly;
	CSector							*pFace,*pBack;
public:
	Fplane							P;
	Fsphere							S;
	u32								marker;
	u32								FadeMarker;
	u32								Visits;			// crossings during the traversal with marker
	bool							OnPath;			// crossed by the current traversal path

	void							Setup								(Fvector* V, int vcnt, CSector* face, CSector* back);

	FixedVector<Fvector,8>&				getPoly()							{ return poly;		}
	CSector*						Back()								{ return pBack;		}
	CSector*						Front()								{ return pFace;		}
	CSector*						getSector		(CSector* pFrom)	{ return pFrom==pFace?pBack:pFace; }
	CSector*						getSectorFacing	(const Fvector& V)	{ if (P.classify(V)>0) return pFace; else return pBack; }
	CSector*						getSectorBack	(const Fvector& V)	{ if (P.classify(V)>0) return pBack; else return pFace;	}
	float							distance		(const Fvector &V)	{ return std::abs(P.classify(V)); }

									CPortal			();
	virtual							~CPortal		();

#ifdef DEBUG_DRAW
	virtual void					OnRender		();
#endif
};

class dxRender_Visual;

// Main 'Sector' class
class CSector :
	public IRender_Sector
{
protected:
	dxRender_Visual*					m_root;			// whole geometry of that sector
	xr_vector<CPortal*>				m_portals;
public:
	xr_vector<CFrustum>				r_frustums;
	xr_vector<_scissor>				r_scissors;
	_scissor						r_scissor_merged;
	u32								r_marker;
public:
	// Main interface
	dxRender_Visual*					root			()				{ return m_root; }
	void							traverse		(CFrustum& F, _scissor& R, CPortalTraverser& Traverser);
	void							load			(IReader& fs);

	CSector							()				{ m_root = NULL;	}
	virtual							~CSector		( );
};

class	CPortalTraverser
{
public:
	enum
	{
		VQ_HOM		= (1<<0),
		VQ_SSA		= (1<<1),
		VQ_SCISSOR	= (1<<2),
		VQ_FADE		= (1<<3),				// requires SSA to work
	};
public:
	static constexpr u32					MaxPortalVisits = 8;

	u32										i_marker;		// input
	u32										i_options;		// input:	culling options
	Fvector									i_vBase;		// input:	"view" point
	float									NearDistance;	// portals closer to the view point are crossed without narrowing
	Fmatrix									i_mXFORM;		// input:	4x4 xform
	Fmatrix									i_mXFORM_01;	// 
	CSector*								i_start;		// input:	starting point
	xr_vector<IRender_Sector*>				r_sectors;		// result
	xr_vector<std::pair<CPortal*, float> >	f_portals;		// 
	ref_shader								f_shader;
	ref_geom								f_geom;
public:
									CPortalTraverser	();
	void							initialize			();
	void							destroy				();
	void							traverse			(IRender_Sector* start, CFrustum& F, Fvector& vBase, Fmatrix& mXFORM, u32 options, bool RecordPortals = false);
	void							fade_portal			(CPortal* _p, float ssa);
	void							fade_render			();
	bool							IsNearPortal		(const CPortal& Portal) const;

	struct StaticRoot
	{
		CSector* Sector;
		CFrustum Frustum;
	};

	void TraverseStatic(CSector* Sector, CFrustum& Frustum, Fmatrix& Transform, float NearPlane, bool DrawPortals,
		const R_dsgraph::StaticGraphCapture& Graph, const Fvector& Origin, u32 Options, bool RecordPortals = false);
	void AdoptSubspace(CSector* Sector, const Fmatrix& Transform, const Fvector& Origin, const xr_vector<StaticRoot>& Roots);
	xr_vector<StaticRoot> StaticRoots;
	xr_vector<CPortal*> DebugPortals;
	xr_vector<const CPortal*> CrossedPortals;

private:
	friend class CSector;
	void BeginTraversal(CSector* Sector, const Fmatrix& Transform, const Fvector& Origin, u32 Options);
	void AddSectorFrustum(CSector* Sector, const CFrustum& Frustum, const _scissor& Scissor);
	struct PortalVisit
	{
		u32 Visits = 0;
		bool OnPath = false;
	};
	xr_hash_map<const CPortal*, PortalVisit> StaticVisits;
	const R_dsgraph::StaticGraphCapture* Capture = nullptr;
	bool DrawStaticPortals = false;
	bool RecordCrossedPortals = false;
};

extern	CPortalTraverser PortalTraverser	;
