// Portal.cpp: implementation of the CPortal class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"
#include "r__sector.h"
#include "../../xrEngine/xrLevel.h"
#include "../../xrEngine/xr_object.h"
#include "FBasicVisual.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "dxRenderDeviceRender.h"

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////
CPortal::CPortal		()
{
#ifdef DEBUG
	Device.seqRender.Add(this,REG_PRIORITY_LOW-1000);
#endif
}

CPortal::~CPortal		()
{
#ifdef DEBUG
	Device.seqRender.Remove(this);
#endif
}

#ifdef DEBUG_DRAW
#include "dxDebugRender.h"

void CPortal::OnRender	()
{

}
#endif
//
void CPortal::Setup(Fvector* V, int vcnt, CSector* face, CSector* back)
{
	// calc sphere
	Fbox BB;
	BB.invalidate();
	for (int v = 0; v < vcnt; v++)
		BB.modify(V[v]);
	BB.getsphere(S.P, S.R);

	// 
	poly.assign(V, vcnt);
	pFace = face;
	pBack = back;
	marker = 0xffffffff;
	FadeMarker = 0xffffffff;
	Visits = 0;
	OnPath = false;

	Fvector N, T;

	u32	_cnt = 0;
	for (int i = 2; i < vcnt; i++)
	{
		T.mknormal_non_normalized(poly[0], poly[i - 1], poly[i]);
		float m = T.magnitude();
		if (m > EPS_S)
		{
			N.add(T.div(m));
			_cnt++;
		}
	}

	R_ASSERT2(_cnt, "Invalid portal detected");
	N.div(float(_cnt));
	P.build(poly[0], N);
}

//
CSector::~CSector()
{
}

//
extern float r_ssaDISCARD			;
extern float r_ssaLOD_A, r_ssaLOD_B ;

void CSector::traverse(CFrustum& F, _scissor& R_scissor, CPortalTraverser& Traverser)
{
	const auto* Capture = Traverser.Capture;
	if (Capture)
	{
		if (Capture->Cancelled())
		{
			return;
		}
		Traverser.StaticRoots.push_back({this, F});
	}
	else
	{
		Traverser.AddSectorFrustum(this, F, R_scissor);
	}

	const bool DrawPortals = Capture ? Traverser.DrawStaticPortals : psGameFlags.test(rsDrawPortals) != 0;
	auto VisiblePortal = [&](sPoly& Polygon)
	{
		return Capture ? Capture->Occlusion.Visible(Polygon) : RImplementation.HOM.visible(Polygon);
	};

	// Search visible portals and go through them
	sPoly	S,D;
	for	(u32 I=0; I<m_portals.size(); I++)
	{
		CPortal* PORTAL = m_portals[I];

		// A portal may be crossed through several openings of one traversal: a sector reached by
		// two paths needs both frustums. It is never crossed twice on one path, and the visit
		// limit keeps traversal of dense portal graphs bounded.
		u32* Visits = &PORTAL->Visits;
		bool* OnPath = &PORTAL->OnPath;
		if (Capture)
		{
			auto& State = Traverser.StaticVisits[PORTAL];
			Visits = &State.Visits;
			OnPath = &State.OnPath;
		}
		else if (PORTAL->marker != Traverser.i_marker)
		{
			PORTAL->marker = Traverser.i_marker;
			*Visits = 0;
			*OnPath = false;
		}
		if (*OnPath || *Visits >= CPortalTraverser::MaxPortalVisits)
		{
			continue;
		}

		// A frustum built from a portal the view point lies on is degenerate, so such portals
		// lead in both directions and keep the current frustum
		const bool NearPortal = Traverser.IsNearPortal(*PORTAL);

		// Select sector (allow intersecting portals to be finely classified)
		CSector* pSector;
		if (NearPortal) {
			pSector = PORTAL->getSector						(this);
		} else {
			pSector = PORTAL->getSectorBack					(Traverser.i_vBase);
		}
		if (pSector==this)								continue;
		if (pSector==nullptr)							continue;
		if (pSector==Traverser.i_start)			continue;	// already has the whole view frustum

		// Early-out sphere
		if (!F.testSphere_dirty(PORTAL->S.P,PORTAL->S.R))	continue;

		const auto CrossPortal = [&](CFrustum& Frustum, _scissor& Scissor)
		{
			if (Traverser.RecordCrossedPortals)
			{
				Traverser.CrossedPortals.push_back(PORTAL);
			}
			++*Visits;
			*OnPath = true;
			pSector->traverse(Frustum, Scissor, Traverser);
			*OnPath = false;
		};
		if (NearPortal)
		{
			CrossPortal(F, R_scissor);
			continue;
		}

		if (DrawPortals)
		{
			if (Capture)
			{
				Traverser.DebugPortals.push_back(PORTAL);
			}
			else
			{
				Traverser.fade_portal(PORTAL, 1.f);
			}
		}
		else
		{
			// SSA	(if required)
			if (Traverser.i_options&CPortalTraverser::VQ_SSA)
			{
				Fvector				dir2portal;
				dir2portal.sub		(PORTAL->S.P,	Traverser.i_vBase);
				float R				=	PORTAL->S.R	;
				float distSQ		=	dir2portal.square_magnitude();
				float ssa			=	R*R/distSQ;
				dir2portal.div		(_sqrt(distSQ));
				ssa					*= std::abs(PORTAL->P.n.dotproduct(dir2portal));
				if (ssa < (Capture ? Capture->Options.Discard : r_ssaDISCARD))	continue;

				if (Traverser.i_options&CPortalTraverser::VQ_FADE)	{
					if (!Capture && ssa < r_ssaLOD_A)	Traverser.fade_portal(PORTAL, ssa);
					if (ssa < (Capture ? Capture->Options.LodB : r_ssaLOD_B))	continue;
				}
			}
		}

		// Clip by frustum
		FixedVector<Fvector,8>&	POLY = PORTAL->getPoly();
		S.assign			(&*POLY.begin(),POLY.size()); D.clear();
		sPoly* P			= F.ClipPoly(S,D);
		if (0==P)			continue;

		// Scissor and optimized HOM-testing
		_scissor			scissor	;
		if (Traverser.i_options&CPortalTraverser::VQ_SCISSOR)
		{
			// Build scissor rectangle in projection-space
			Fbox2	bb;	bb.invalidate(); float depth = flt_max;
			sPoly&	p	= *P;
			for		(u32 vit=0; vit<p.size(); vit++)	{
				Fvector4	t;	
				Fmatrix&	M	= Traverser.i_mXFORM_01;
				Fvector&	v	= p[vit];

				t.x = v.x*M._11 + v.y*M._21 + v.z*M._31 + M._41;
				t.y = v.x*M._12 + v.y*M._22 + v.z*M._32 + M._42;
				t.z = v.x*M._13 + v.y*M._23 + v.z*M._33 + M._43;
				t.w = v.x*M._14 + v.y*M._24 + v.z*M._34 + M._44;
				t.mul	(1.f/t.w);

				if (t.x < bb.min.x)	bb.min.x	= t.x; 
				if (t.x > bb.max.x) bb.max.x	= t.x;
				if (t.y < bb.min.y)	bb.min.y	= t.y; 
				if (t.y > bb.max.y) bb.max.y	= t.y;
				if (t.z < depth)	depth		= t.z;
			}
			if (depth<EPS)	{
				scissor	= R_scissor;

				// Cull by HOM (slower algo)
				if  (
					(Traverser.i_options&CPortalTraverser::VQ_HOM) &&
					(!VisiblePortal(*P))
					)	continue;
			} else {
				// perform intersection (this is just to be sure, it is probably clipped in 3D already)
				if (bb.min.x > R_scissor.min.x)	scissor.min.x = bb.min.x; else scissor.min.x = R_scissor.min.x;
				if (bb.min.y > R_scissor.min.y)	scissor.min.y = bb.min.y; else scissor.min.y = R_scissor.min.y;
				if (bb.max.x < R_scissor.max.x) scissor.max.x = bb.max.x; else scissor.max.x = R_scissor.max.x;
				if (bb.max.y < R_scissor.max.y) scissor.max.y = bb.max.y; else scissor.max.y = R_scissor.max.y;
				scissor.depth	= depth;

				// Msg	("scissor: (%f,%f)-(%f,%f)", scissor.min.x, scissor.min.y, scissor.max.x, scissor.max.y);
				// Check if box is non-empty
				if (scissor.min.x >= scissor.max.x)	continue;
				if (scissor.min.y >= scissor.max.y)	continue;

				// Cull by HOM (faster algo)
				if  (
					(Traverser.i_options&CPortalTraverser::VQ_HOM) &&
					(!RImplementation.HOM.visible(scissor,depth))
					)	continue;
			}
		} else {
			scissor	= R_scissor;

			// Cull by HOM (slower algo)
			if  (
				(Traverser.i_options&CPortalTraverser::VQ_HOM) &&
				(!VisiblePortal(*P))
				)	continue;
		}

		// Create _new_ frustum and recurse
		CFrustum				Clip;
		Clip.CreateFromPortal(P, PORTAL->P.n, Traverser.i_vBase, Traverser.i_mXFORM);
		CrossPortal(Clip, scissor);
	}
}

void CSector::load		(IReader& fs)
{
	// Assign portal polygons
	u32 size			= fs.find_chunk(fsP_Portals); R_ASSERT(0==(size&1));
	u32 count			= size/2;
	m_portals.reserve	(count);
	while (count) {
		u16 ID		= fs.r_u16();
		CPortal* P	= (CPortal*)RImplementation.getPortal	(ID);
		m_portals.push_back(P);
		count--;
	}

	if	(g_dedicated_server)	m_root	= 0;
	else {
		// Assign visual
		size	= fs.find_chunk(fsP_Root);	R_ASSERT(size==4);
		m_root	= (dxRender_Visual*)RImplementation.getVisual	(fs.r_u32());
	}
}
