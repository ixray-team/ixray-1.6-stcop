// HOM.cpp: implementation of the CHOM class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"
#include "HOM.h"

#include "../../xrEngine/GameFont.h"

#include "dxRenderDeviceRender.h"
#include <cstring>
 
float	psOSSR		= .001f;

void CHOM::MT_RENDER()
{
	PROF_EVENT("Render HOM");
	xrCriticalSectionGuard Guard(&RasterLock);

	bool b_main_menu_is_active = (g_pGamePersistent->m_pMainMenu && g_pGamePersistent->m_pMainMenu->IsActive());
	if (MT_frame_rendered != Device.dwFrame && !b_main_menu_is_active)
	{
		CFrustum ViewBase;
		ViewBase.CreateFromMatrix(Device.mFullTransform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR);
		bEnabled = m_pModel != nullptr;
		RenderLocked(ViewBase);
	}
}

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CHOM::CHOM()
{
	bEnabled		= false;
	m_pModel		= 0;
#ifdef DEBUG_DRAW
	Device.seqRender.Add(this,REG_PRIORITY_LOW-1000);
#endif
}

CHOM::~CHOM()
{
#ifdef DEBUG_DRAW
	Device.seqRender.Remove(this);
#endif
}

#pragma pack(push,4)
struct HOM_poly			
{
	Fvector	v1,v2,v3;
	u32		flags;
};
#pragma pack(pop)

void CHOM::Load()
{
	// Find and open file
	string_path		fName;
	FS.update_path(fName, "$level$", "level.hom");
	if (!FS.exist(fName))
	{
		Msg(" WARNING: Occlusion map '%s' not found.", fName);
		return;
	}
	Msg("* Loading HOM: %s", fName);

	IReader* fs = FS.r_open(fName);
	IReader* S = fs->open_chunk(1);

	u32 crc = crc32(fs->pointer(), fs->length());

	u32 tris_size_euristic = S->length() / sizeof(HOM_poly);
	CL.reserve(tris_size_euristic);

	// Load tris and merge them
	HOM_poly* poly_data = (HOM_poly*)S->pointer();
	for(u32 i=0; i<tris_size_euristic; i++)
	{
		HOM_poly& P = poly_data[i];
		CL.add_face_packed_D(P.v1, P.v2, P.v3, P.flags, 0.01f);
	}

	// Determine adjacency
	CL.calc_adjacency(adjacency);

	// Create RASTER-triangles
	CDB::TRI* tris = CL.getT();
	Fvector* verts = CL.getV();
	size_t tris_size = CL.getTS();
	m_pTris.resize(tris_size);
#if RENDER == R_R4
	CaptureTriangles.resize(tris_size);
#endif
	occTri* data = m_pTris.data();
	for (size_t it = 0; it < tris_size; it++)
	{
		CDB::TRI& clT = tris[it];
		auto& vidxs = clT.verts;
		occTri& rT = m_pTris[it];

		Fvector& v0 = verts[vidxs[0]];
		Fvector& v1 = verts[vidxs[1]];
		Fvector& v2 = verts[vidxs[2]];

		rT.adjacent[0] = (0xffffffff == adjacency[3 * it + 0]) ? ((occTri*)(-1)) : (data + adjacency[3 * it + 0]);
		rT.adjacent[1] = (0xffffffff == adjacency[3 * it + 1]) ? ((occTri*)(-1)) : (data + adjacency[3 * it + 1]);
		rT.adjacent[2] = (0xffffffff == adjacency[3 * it + 2]) ? ((occTri*)(-1)) : (data + adjacency[3 * it + 2]);
		rT.flags = clT.dummy;

		float e1 = v0.distance_to(v1);
		float e2 = v0.distance_to(v2);
		float e3 = v1.distance_to(v2);
		
		float p = (e1+e2+e3)*0.5f;
		rT.area = _sqrt(p*(p-e1)*(p-e2)*(p-e3));

		if (rT.area < EPS_L) 
		{
			Msg("! Invalid HOM triangle (%f,%f,%f)-(%f,%f,%f)-(%f,%f,%f)", VPUSH(v0), VPUSH(v1), VPUSH(v2));
			invaltids.push_back(it);
		}

		rT.plane.build(v0, v1, v2);
		rT.skip = 0;
		rT.center.set(v0 + v1 + v2).div(3.f);
#if RENDER == R_R4
		auto& CaptureTriangle = CaptureTriangles[it];
		CaptureTriangle.flags = rT.flags;
		CaptureTriangle.area = rT.area;
		CaptureTriangle.plane = rT.plane;
		CaptureTriangle.center = rT.center;
		for (u32 Edge = 0; Edge < 3; ++Edge)
		{
			const u32 Neighbor = adjacency[3 * it + Edge];
			CaptureTriangle.adjacent[Edge] = Neighbor == u32(-1) ? rT.adjacent[Edge] : &CaptureTriangles[Neighbor];
		}
#endif
	}

	// Make cache
	string_path LevelName;
	xr_strconcat(LevelName, "level_cache\\", FS.get_path("$level$")->m_Add, "HOM.cache");
	IReader* pReaderCache = CDB::GetModelCache(LevelName, crc);

	// Create AABB-tree
	m_pModel = new CDB::MODEL();

	if (pReaderCache != nullptr)
	{
		m_pModel->build(CL.getV(), CL.getVS(), CL.getT(), CL.getTS(), nullptr, nullptr, pReaderCache, true);
	}
	else
	{
		IWriter* pWriterCache = FS.w_open("$app_data_root$", LevelName);
		pWriterCache->w_u32(CDB::CDB_MODEL_CACHE_VERSION);
		pWriterCache->w_u32(crc);
		m_pModel->build(CL.getV(), CL.getVS(), CL.getT(), CL.getTS(), nullptr, nullptr, pWriterCache, false);
	}

	bEnabled = true;

	S->close();
	FS.r_close(fs);

#if RENDER != R_R4
	if (ps_r2_ls_flags.test(R2FLAG_EXP_MT_CALC))
	{
		// MT-details (@front)
		//Device.seqParallelRender.push_back(fastdelegate::FastDelegate0<>(Details, &CDetailManager::MT_CALC));

		// MT-HOM (@front)
		Device.seqParallelRender.push_back(xr_make_delegate(this, &CHOM::MT_RENDER));
	}
#endif
}

void CHOM::Unload()
{
	xrCriticalSectionGuard Guard(&RasterLock);
	xr_delete(m_pModel);
	CL.clear();
	adjacency.clear();
	m_pTris.clear();
	invaltids.clear();
	bEnabled = false;
	MT_frame_rendered = u32(-1);
#if RENDER == R_R4
	CaptureTriangles.clear();
#endif

	auto I = std::find(Device.seqParallelRender.begin(), Device.seqParallelRender.end(), xr_make_delegate(this, &CHOM::MT_RENDER));

	if (I != Device.seqParallelRender.end())
		Device.seqParallelRender.erase(I);
}

class	pred_fb	{
public:
	xr_vector<occTri>&		m_pTris	;
	Fvector		camera	;
public:
	pred_fb(xr_vector<occTri>& _t, const Fvector& _c) : m_pTris(_t), camera(_c) {}
	ICF bool	operator()		(const CDB::RESULT& _1, const CDB::RESULT& _2) const {
		occTri&	t0	= m_pTris	[_1.id];
		occTri&	t1	= m_pTris	[_2.id];
		return	camera.distance_to_sqr(t0.center) < camera.distance_to_sqr(t1.center);
	}
};

void CHOM::Render_DB(CFrustum& Base, Fmatrix& Transform, const Fvector& Camera, u32 Frame,
	occRasterizer& Buffer, Fmatrix& Projection, CDB::COLLIDER& Collider, xr_vector<occTri>& Triangles, bool TrackHistory)
{
	//Update projection matrices on every frame to ensure valid HOM culling
	float			view_dim	= occ_dim_0;
	Fmatrix			m_viewport		= {
		view_dim/2.f,			0.0f,					0.0f,		0.0f,
		0.0f,					-view_dim/2.f,			0.0f,		0.0f,
		0.0f,					0.0f,					1.0f,		0.0f,
		view_dim/2.f + 0 + 0,	view_dim/2.f + 0 + 0,	0.0f,		1.0f
	};
	Fmatrix			m_viewport_01	= {
		1.f/2.f,			0.0f,				0.0f,		0.0f,
		0.0f,				-1.f/2.f,			0.0f,		0.0f,
		0.0f,				0.0f,				1.0f,		0.0f,
		1.f/2.f + 0 + 0,	1.f/2.f + 0 + 0,	0.0f,		1.0f
	};
	Fmatrix RasterProjection;
	RasterProjection.mul(m_viewport, Transform);
	Projection.mul(m_viewport_01, Transform);

	// Query DB
	Collider.frustum_options(0);
	Collider.frustum_query(m_pModel, Base);
	if (Collider.r_count() == 0)
	{
		return;
	}

	// Prepare
	CDB::RESULT* it = Collider.r_begin();
	CDB::RESULT* end = Collider.r_end();
	
	if (TrackHistory)
	{
		end = std::remove_if(it, end, [&](const CDB::RESULT& Result) { return Triangles[Result.id].skip > Frame; });
	}
	std::sort(it, end, pred_fb(Triangles, Camera));

	// Build frustum with near plane only
	CFrustum					clip;
	clip.CreateFromMatrix		(Transform,FRUSTUM_P_NEAR);
	sPoly						src,dst;
#ifdef DEBUG
	if (TrackHistory)
	{
		tris_in_frame = Collider.r_count();
		tris_in_frame_visible = 0;
	}
#endif

	// Perfrom selection, sorting, culling
	for (; it!=end; it++)
	{
		// Control skipping
		occTri& T = Triangles[it->id];
		const u32 Next = TrackHistory ? Frame + ::Random.randI(3, 10) : 0;

		// Test for good occluder - should be improved :)
		if (!(T.flags || T.plane.classify(Camera) > 0))
		{
			if (TrackHistory)
			{
				T.skip = Next;
			}
			continue;
		}

		// Access to triangle vertices
		const CDB::TRI& t = m_pModel->get_tris()[it->id];
		const auto& v = m_pModel->get_verts();
		src.clear		();	dst.clear	();
		src.push_back	(v[t.verts[0]]);
		src.push_back	(v[t.verts[1]]);
		src.push_back	(v[t.verts[2]]);
		sPoly* P =		clip.ClipPoly	(src,dst);
		if (!P)
		{
			if (TrackHistory)
			{
				T.skip = Next;
			}
			continue;
		}

		// XForm and Rasterize
#ifdef DEBUG
		if (TrackHistory)
		{
			++tris_in_frame_visible;
		}
#endif
		u32		pixels			= 0;
		int		limit			= int(P->size())-1;
		for (int v_=1; v_<limit; v_++)	{
			RasterProjection.transform(T.raster[0], (*P)[0]);
			RasterProjection.transform(T.raster[1], (*P)[v_]);
			RasterProjection.transform(T.raster[2], (*P)[v_ + 1]);
			pixels += Buffer.rasterize(&T);
		}
		if (TrackHistory && pixels == 0)
		{
			T.skip = Next;
		}
	}
}

void CHOM::Render(CFrustum& base)
{
	xrCriticalSectionGuard Guard(&RasterLock);
	RenderLocked(base);
}

void CHOM::RenderLocked(CFrustum& Base)
{
	if (!bEnabled)
	{
		return;
	}

	Device.Statistic->RenderCALC_HOM.Begin();
	Raster.clear();
	RasterTransform = Device.mFullTransform;
	Render_DB(Base, RasterTransform, Device.vCameraPosition, Device.dwFrame, Raster, m_xform_01, xrc, m_pTris, true);
	Raster.propagade();
	MT_frame_rendered = Device.dwFrame;
	Device.Statistic->RenderCALC_HOM.End();
}

#if RENDER == R_R4
void CHOM::PrepareStaticView(CFrustum& Base, const StaticView* ReadyView)
{
	xrCriticalSectionGuard Guard(&RasterLock);
	bEnabled = m_pModel != nullptr;
	if (!bEnabled || (MT_frame_rendered == Device.dwFrame &&
		std::memcmp(&RasterTransform, &Device.mFullTransform, sizeof(Fmatrix)) == 0))
	{
		return;
	}
	if (ReadyView && ReadyView->Enabled)
	{
		m_xform_01 = ReadyView->Projection;
		std::memcpy(Raster.get_depth_level(0), ReadyView->Depth, sizeof(ReadyView->Depth));
		RasterTransform = Device.mFullTransform;
		MT_frame_rendered = Device.dwFrame;
		return;
	}
	RenderLocked(Base);
}

#endif

void CHOM::CopyStaticView(StaticView& View)
{
	xrCriticalSectionGuard Guard(&RasterLock);
	View.Enabled = bEnabled;
	if (View.Enabled)
	{
		View.Projection = m_xform_01;
		std::memcpy(View.Depth, Raster.get_depth_level(0), sizeof(View.Depth));
	}
}

#if RENDER == R_R4
void CHOM::CaptureStaticView(StaticView& View, CFrustum& Base, Fmatrix& Transform, const Fvector& Camera, u32 Frame)
{
	View.Enabled = m_pModel != nullptr;
	if (!View.Enabled)
	{
		return;
	}

	// Render and capture share the model; projected triangles and query results belong to each thread.
	occRasterizer SnapshotRaster;
	SnapshotRaster.clear();
	Render_DB(Base, Transform, Camera, Frame, SnapshotRaster, View.Projection, CaptureCollider, CaptureTriangles, false);
	SnapshotRaster.propagade();
	std::memcpy(View.Depth, SnapshotRaster.get_depth_level(0), sizeof(View.Depth));
}
#endif

void CHOM::Disable()
{
	xrCriticalSectionGuard Guard(&RasterLock);
	bEnabled = false;
}

void CHOM::Enable()
{
	xrCriticalSectionGuard Guard(&RasterLock);
	bEnabled = m_pModel != nullptr;
}

#ifdef DEBUG_DRAW
#include "dxDebugRender.h"

void CHOM::OnRender()
{
	Raster.on_dbg_render();

	if (psDeviceFlags.is(rsOcclusionDraw))
	{
		if (m_pModel)
		{
			xr_vector<CDB::TRI>& tris = m_pModel->get_tris();
			size_t tris_size = tris.size();
			xr_vector<u32> pairs(tris_size * 6);			
			for (size_t i = 0; i < tris_size; i++)
			{
				auto& indices = tris[i].verts;
				pairs[(i * 6) + 0] = indices[0];
				pairs[(i * 6) + 1] = indices[1];
				pairs[(i * 6) + 2] = indices[1];
				pairs[(i * 6) + 3] = indices[2];
				pairs[(i * 6) + 4] = indices[2];
				pairs[(i * 6) + 5] = indices[0];
			}

			DebugRenderImpl.add_lines
			(
				m_pModel->get_verts().data(), m_pModel->get_verts().size(),
				pairs.data(), (u32)pairs.size() / 2, 0xFFFFFFFF
			);
		}
	}
}
#endif

#ifdef DEBUG
void CHOM::stats()
{
	if (m_pModel)
	{
		CGameFont& F = *Device.Statistic->Font();
		F.OutNext(" **** HOM-occ ****");
		F.OutNext("  visible:  %2d", tris_in_frame_visible);
		F.OutNext("  frustum:  %2d", tris_in_frame);
		F.OutNext("    total:  %2d", m_pModel->get_tris().size());
	}
}
#endif
