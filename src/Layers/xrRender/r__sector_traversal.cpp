#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "FVF.h"

CPortalTraverser	PortalTraverser;

CPortalTraverser::CPortalTraverser	()
{
	i_marker			=	0xffffffff;
}

#ifdef DEBUG
xr_vector<IRender_Sector*>				dbg_sectors;
#endif

void CPortalTraverser::BeginTraversal(CSector* Sector, const Fmatrix& Transform, const Fvector& Origin, u32 Options)
{
	Fmatrix			m_viewport_01	= {
		1.f/2.f,			0.0f,				0.0f,		0.0f,
		0.0f,				-1.f/2.f,			0.0f,		0.0f,
		0.0f,				0.0f,				1.0f,		0.0f,
		1.f/2.f + 0 + 0,	1.f/2.f + 0 + 0,	0.0f,		1.0f
	};

	if (Options & VQ_FADE)			{
		f_portals.clear		();
		f_portals.reserve	(16);
	}

	VERIFY				(Sector);
	i_marker			++;
	i_options			= Options;
	i_vBase				= Origin;
	i_mXFORM			= Transform;
	i_mXFORM_01.mul		(m_viewport_01,Transform);
	i_start				= Sector;
	NearDistance		= Device.fViewportNear + EPS_L;
	r_sectors.clear		();
}

void CPortalTraverser::AddSectorFrustum(CSector* Sector, const CFrustum& Frustum, const _scissor& Scissor)
{
	if (Sector->r_marker != i_marker)
	{
		Sector->r_marker = i_marker;
		r_sectors.push_back(Sector);
		Sector->r_frustums.clear();
		Sector->r_scissors.clear();
	}
	Sector->r_frustums.push_back(Frustum);
	Sector->r_scissors.push_back(Scissor);
}

void CPortalTraverser::traverse			(IRender_Sector* start, CFrustum& F, Fvector& vBase, Fmatrix& mXFORM, u32 options, bool RecordPortals)
{
	PROF_EVENT("CPortalTraverser::traverse")
	BeginTraversal(static_cast<CSector*>(start), mXFORM, vBase, options);
	_scissor			scissor;
	scissor.set			(0,0,1,1);
	scissor.depth		= 0;
	RecordCrossedPortals = RecordPortals;
	CrossedPortals.clear();
	i_start->traverse	(F,scissor,*this);
	RecordCrossedPortals = false;

	if (options & VQ_SCISSOR)		{
		// dbg_sectors					= r_sectors;
		// merge scissor info
		for (u32 s=0; s<r_sectors.size(); s++)
		{
			CSector*	S		= (CSector*)r_sectors[s];
			S->r_scissor_merged.invalidate	();
			S->r_scissor_merged.depth		= flt_max;
			for (u32 it=0; it<S->r_scissors.size(); it++)
			{
				S->r_scissor_merged.merge(S->r_scissors[it]);
				if (S->r_scissors[it].depth < S->r_scissor_merged.depth)
					S->r_scissor_merged.depth = S->r_scissors[it].depth;
			}
		}
	}
}

void CPortalTraverser::AdoptSubspace(CSector* Sector, const Fmatrix& Transform, const Fvector& Origin,
	const xr_vector<StaticRoot>& Roots)
{
	PROF_EVENT("Render.Subspace.AdoptPortals");
	BeginTraversal(Sector, Transform, Origin, 0);
	_scissor Scissor;
	Scissor.set(0, 0, 1, 1);
	Scissor.depth = 0;
	for (const auto& Root : Roots)
	{
		AddSectorFrustum(Root.Sector, Root.Frustum, Scissor);
	}
}

void CPortalTraverser::TraverseStatic(CSector* Sector, CFrustum& Frustum, Fmatrix& Transform, float NearPlane,
	bool DrawPortals, const R_dsgraph::StaticGraphCapture& Graph, const Fvector& Origin, u32 Options, bool RecordPortals)
{
	PROF_EVENT("Render.StaticScene.TraversePortals");
	Capture = &Graph;
	DrawStaticPortals = DrawPortals;
	i_options = Options;
	i_vBase = Origin;
	i_mXFORM = Transform;
	i_start = Sector;
	NearDistance = NearPlane + EPS_L;
	StaticRoots.clear();
	DebugPortals.clear();
	StaticVisits.clear();
	RecordCrossedPortals = RecordPortals;
	CrossedPortals.clear();
	_scissor Scissor{};
	Sector->traverse(Frustum, Scissor, *this);
	RecordCrossedPortals = false;
	Capture = nullptr;
}

bool CPortalTraverser::IsNearPortal(const CPortal& Portal) const
{
	if (std::abs(Portal.P.classify(i_vBase)) > NearDistance)
	{
		return false;
	}
	return i_vBase.distance_to_sqr(Portal.S.P) <= _sqr(Portal.S.R + NearDistance);
}

void CPortalTraverser::fade_portal	(CPortal* _p, float ssa)
{
	// The portal may be reached by several traversal paths
	if (_p->FadeMarker == i_marker)
		return;
	_p->FadeMarker = i_marker;

	if(RImplementation.HOM.visible(_p->S) || psGameFlags.test(rsDrawPortals))
		f_portals.push_back				(std::make_pair(_p,ssa));
}
void CPortalTraverser::initialize	()
{
	f_shader.create					("portal");
	f_geom.create					(FVF::F_L, RCache.Vertex.Buffer(), 0);
}
void CPortalTraverser::destroy		()
{
	f_geom.destroy					();
	f_shader.destroy				();
}
ICF		bool	psort_pred			(const std::pair<CPortal*, float>& _1, const std::pair<CPortal*, float>& _2)
{
	float		d1		= PortalTraverser.i_vBase.distance_to_sqr(_1.first->S.P);
	float		d2		= PortalTraverser.i_vBase.distance_to_sqr(_2.first->S.P);
	return		d2>d1;	// descending, back to front
}
extern float r_ssaDISCARD			;
extern float r_ssaLOD_A, r_ssaLOD_B ;
void CPortalTraverser::fade_render	()
{
	if (f_portals.empty())
		return;

	u32 _offset = 0;
	// re-sort, back to front
	if (!psGameFlags.test(rsDrawPortals))
		std::sort(f_portals.begin(), f_portals.end(), psort_pred);

	// calc poly-count
	u32 poly_per_portal = 0;
	for (auto& pair : f_portals)
		poly_per_portal += pair.first->getPoly().size()-2;
	struct LF
	{
		FVF::L buff[3];
	};
	
	LF* _v = (LF*)RCache.Vertex.Lock(poly_per_portal*3,f_geom.stride(),_offset);
	float ssaRange = r_ssaLOD_A - r_ssaLOD_B;
	Fvector _ambient_f = g_pGamePersistent->Environment().CurrentEnv->ambient;
	u32 _ambient = psGameFlags.test(rsDrawPortals) ? u32(-1) : color_rgba_f(_ambient_f.x,_ambient_f.y,_ambient_f.z,0.f);
	for (std::pair<CPortal*, float>& fp : f_portals)
	{
		u32 _clr = u32(-1);
		if(psGameFlags.test(rsDrawPortals))
			_clr = color_rgba(0,255,100,255);
		else
			_clr = subst_alpha(_ambient,u32(clampr(iFloor((1-fp.second-r_ssaLOD_B/ssaRange)*255.5f),0,255)));

		// fill polys
		CPortal* _P = fp.first;
		u32 _polys = _P->getPoly().size()-2;
		for (u32 _pit = 0; _pit < _polys; _pit++)
		{
			*_v =
			{
				FVF::L{_P->getPoly()[0], _clr},
				FVF::L{_P->getPoly()[_pit + 1],_clr},
				FVF::L{_P->getPoly()[_pit + 2],_clr},
			};
			_v++;
		}
	}
	RCache.Vertex.Unlock(poly_per_portal*3,f_geom.stride());

	// render
	RCache.set_xform_world(Fidentity);
	RCache.set_Shader(f_shader);
	RCache.set_Geometry(f_geom);

	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST,_offset, poly_per_portal);
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);

	// cleanup
	f_portals.clear();
}
