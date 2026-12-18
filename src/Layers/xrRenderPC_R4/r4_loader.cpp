#include "stdafx.h"
#include "r4.h"
#include "r1_GlowManager.h"
#include "ResourceManager.h"
#include "FBasicVisual.h"
#include "../../xrEngine/Fmesh.h"
#include "../../xrEngine/xrLevel.h"
#include "../../xrEngine/x_ray.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrCore/stream_reader.h"

#include "dxRenderDeviceRender.h"

#include "dx10BufferUtils.h"
#include "3DFluid/dx103DFluidVolume.h"

#include "FHierrarhyVisual.h"

#pragma warning(push)
#pragma warning(disable:4995)
#include <malloc.h>

#include "../../xrCore/FVFLegacy.h"

#include "../../xrCore/FormatParsers/LevelGeom/GeomIO.h"
using namespace FVF;

#pragma warning(pop)

void CRender::level_Load(IReader* fs)
{
	PROF_EVENT(__FUNCTION__);
	PROF_MEM_TAG("Render: level");
	ResetSunShadowCache();

	if (Target)
	{
		Target->InvalidateSpotShadowCache();
		Target->ClearSpotShadowCache();
	}
	if (fs == nullptr || b_loaded)
	{
		Msg("! CRender::level_Load: no scene stream is available or another compiled scene is still loaded");
		return;
	}
	if (!FS.exist("$level$", "level.geom") || (LightingModeIsDynamicRender() && !FS.exist("$level$", "level.geomx")))
	{
		Msg("! CRender::level_Load: compiled geometry is missing; continuing without a compiled scene");
		return;
	}
	R_ASSERT(nullptr != g_pGameLevel);

	GrassTerrainTint.Destroy();

	// A compiled level always replaces any runtime terrain scene (procedural
	// sandbox) still held from a previous, sectorless level.
	DestroyRuntimeTerrainScene		();

	// Begin
	if (!g_pGameLevel->IsParallel())
		pApp->LoadBegin					();
	dxRenderDeviceRender::Instance().Resources->DeferredLoad(ps_r__common_flags.test(RFLAG_DD_TEX_LOAD));
	IReader*						chunk;

	o.dx11_disable_motion_vectors = MotionVectorsDisabled();
	UpdateRainPuddleMode();
	UpdateDefaultShaderOptions();
	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build(&g_pGameLevel->ObjectSpace);
	}
	else
	{
		RainPuddleWater.Destroy();
	}
	Target->CreateRainShaders();

	// ShadersLevel
	g_pGamePersistent->SetLoadStageTitle("st_loading_shaders");
	g_pGamePersistent->LoadTitle		();
	{
		chunk = fs->open_chunk		(fsL_SHADERS);
		R_ASSERT2					(chunk,"Level doesn't builded correctly.");
		u32 count = chunk->r_u32	();
		ShadersLevel.resize				(count);

		xr_vector<std::pair<xr_string, xr_string>> Names(count);
		for(u32 i=0; i<count; i++)
		{
			const char*			n		= (const char*)(chunk->pointer());
			chunk->skip_stringZ		();
			if (0==n[0])			continue;
			const char*			delim	= strchr(n,'/');
			Names[i].first.assign	(n, size_t(delim - n));
			Names[i].second			= delim + 1;
		}
		chunk->close();

		xr_parallel_for(size_t(0), size_t(count), [this, &Names](size_t i)
		{
			if (Names[i].first.empty())
			{
				return;
			}

			ShadersLevel[i] = dxRenderDeviceRender::Instance().Resources->Create(Names[i].first.c_str(), Names[i].second.c_str());
		});
	}

	// Components
	if (LightingModeIsStaticRender())
	{
		L_Projector = new CLightProjector();
		L_Shadows = new CLightShadows();
		L_Glows = new CGlowManager();
	}
	Wallmarks					= new CWallmarksEngine	();
	Details						= new CDetailManager	();

	if	(!g_dedicated_server)	{
		// VB,IB,SWI
		g_pGamePersistent->SetLoadStageTitle("st_loading_geometry");
		g_pGamePersistent->LoadTitle();
		
		{
			auto Geom = XRay::Geom::Read("$level$","level", ".geom");
			if (!I_ASSERT(Geom))
			{
				FATAL("Unable to load geometry file");
			}
		
			dxRenderDeviceRender::Instance().Resources->Evict();
			if (Geom->HasVBData())
			{
				LoadVertexBuffers(Geom->GetVBData(), false);
			}
			if (Geom->HasIBData())
			{
				LoadIndexBuffers(Geom->GetIBData(), false);
			}
			if (Geom->HasSWIData())
			{
				LoadSWIs(Geom->GetSWIData());
			}
		}
		
		//...and alternate/fast geometry
		if (LightingModeIsDynamicRender())
		{
			auto Geom = XRay::Geom::Read("$level$","level", ".geomx");
			if (!I_ASSERT(Geom))
			{
				FATAL("Unable to load geometry file");
			}
		
			dxRenderDeviceRender::Instance().Resources->Evict();
			if (Geom->HasVBData())
			{
				LoadVertexBuffers(Geom->GetVBData(), true);
			}
			if (Geom->HasIBData())
			{
				LoadIndexBuffers(Geom->GetIBData(), true);
			}
		}

		// Visuals
		g_pGamePersistent->SetLoadStageTitle("st_loading_spatial_db");
		g_pGamePersistent->LoadTitle();
		chunk						= fs->open_chunk(fsL_VISUALS);
		{
			PROF_EVENT("CRender::level_Load: visuals");
			LoadVisuals					(chunk);
		}
		chunk->close				();

		// Details
		g_pGamePersistent->SetLoadStageTitle("st_loading_details");
		g_pGamePersistent->LoadTitle();
		{
			PROF_EVENT("CRender::level_Load: details");
			Details->Load				();
		}
	}

	// Sectors
	g_pGamePersistent->SetLoadStageTitle("st_loading_sectors_portals");
	g_pGamePersistent->LoadTitle();
	{
		PROF_EVENT("CRender::level_Load: sectors");
		LoadSectors					(fs);
	}

	// 3D Fluid
	Load3DFluid					();

	// HOM
	{
		PROF_EVENT("CRender::level_Load: HOM");
		HOM.Load					();
	}

	if (L_Glows)
	{
		IReader* glow_data = fs->open_chunk(fsL_GLOWS);
		if (glow_data)
		{
			if (glow_data->length()) L_Glows->Load(glow_data);
			glow_data->close();
		}
	}

	// Lights
	// pApp->LoadTitle			("Loading lights...");
	LoadLights					(fs);
	if (LightingModeIsDynamicRender())
	{
		LoadPuddles();
		LoadPlanars();
	}

	// End
	if (!g_pGameLevel->IsParallel())
		pApp->LoadEnd				();

	// sanity-clear
	lstLODs.clear				();
	lstLODgroups.clear			();
	mapLOD.clear				();

	// signal loaded
	b_loaded = true;
}

void CRender::LoadPuddles()
{
	if (g_pGameLevel->pLevel->section_exist("level_map"))
	{
		Fvector4 res2d = g_pGameLevel->pLevel->line_exist("level_map", "bound_rect") 
			? g_pGameLevel->pLevel->r_fvector4("level_map", "bound_rect") 
			: pGameIni->r_fvector4(g_pGameLevel->name(), "bound_rect");

		m_puddles_level_bound.lt.x = res2d.x;
		m_puddles_level_bound.lt.y = res2d.y;

		m_puddles_level_bound.rb.x = res2d.z;
		m_puddles_level_bound.rb.y = res2d.w;
	}
	else
	{
		Fbox puddles_level_bound = g_pGameLevel->ObjectSpace.GetBoundingVolume();

		m_puddles_level_bound.lt.x = puddles_level_bound.min.x;
		m_puddles_level_bound.lt.y = puddles_level_bound.min.z;

		m_puddles_level_bound.rb.x = puddles_level_bound.max.x;
		m_puddles_level_bound.rb.y = puddles_level_bound.max.z;
	}

	m_puddles_level_bound.rb.sub(m_puddles_level_bound.lt);

	m_puddles_level_bound.rb.x = m_puddles_level_bound.rb.x > 0.0f ? 1.0f / m_puddles_level_bound.rb.x : 0.0f;
	m_puddles_level_bound.rb.y = m_puddles_level_bound.rb.y > 0.0f ? -1.0f / m_puddles_level_bound.rb.y : 0.0f;

	m_puddles_level_bound.lt.mul(m_puddles_level_bound.rb);

	m_levels_puddles.resize(0);

	string_path ini_file;

	if(!FS.exist(ini_file, "$level$", "level.puddles"))
	{
		return;
	}

	CInifile ini(ini_file);
	CInifile::Root& sections = ini.sections();
	for(CInifile::Sect& sect : sections)
	{
		shared_str& sect_name = sect.Name;
		PuddleBase& m_puddle = m_levels_puddles.emplace_back();

		Fvector position = ini.r_fvector3(sect_name, "position");
		float max_height = ini.r_float(sect_name, "max_height");

		Fvector2 size_xz = ini.r_fvector2(sect_name, "size_xz");

		float rotX, rotY, rotZ = 0.0f;
		int rotArg = sscanf(ini.r_string(sect_name, "rotation"), "%0.3f, %0.3f, %0.3f", &rotX, &rotY, &rotZ);
		if (rotArg == 3)
		{
			m_puddle.m_world.rotateX(-rotX);
			m_puddle.m_world.rotateY(-rotY);
			m_puddle.m_world.rotateZ(-rotZ);
		}
		else
		{
			m_puddle.m_world.rotateY(rotX); // actually Y, just named X because it's the first one
		}

		m_puddle.m_world.mulB_43(Fmatrix().scale(size_xz.x, 1.0f, size_xz.y));

		m_puddle.m_world.translate_over(position);

		m_puddle.m_height = max_height;
		m_puddle.m_radius = size_xz.magnitude();
	}
}

void CRender::LoadPlanars()
{
	m_levels_planars.resize(0);

	string_path ini_file;

	if (!FS.exist(ini_file, "$level$", "level.planars"))
		return;

	CInifile ini(ini_file);
	CInifile::Root& sections = ini.sections();
	for (CInifile::Sect& sect : sections)
	{
		shared_str& sect_name = sect.Name;
		PlanarBase& planar = m_levels_planars.emplace_back();

		Fvector position = ini.r_fvector3(sect_name, "position");
		float influence = ini.r_float(sect_name, "influence");
		Fvector2 size_xz = ini.r_fvector2(sect_name, "size_xz");

		float rotX = 0.0f, rotY = 0.0f, rotZ = 0.0f;
		int rotArg = sscanf(ini.r_string(sect_name, "rotation"), "%0.3f, %0.3f, %0.3f", &rotX, &rotY, &rotZ);
		if (rotArg == 3)
		{
			planar.m_world.rotateX(-rotX);
			planar.m_world.rotateY(-rotY);
			planar.m_world.rotateZ(-rotZ);
		}
		else
		{
			planar.m_world.rotateY(rotX);
		}

		planar.m_world.mulB_43(Fmatrix().scale(size_xz.x, std::max(influence, EPS), size_xz.y));
		planar.m_world.translate_over(position);

		planar.m_influence = influence;
		planar.m_stiffness = ini.line_exist(sect_name, "stiffness") ? ini.r_float(sect_name, "stiffness") : 1.f;
		clamp(planar.m_stiffness, 0.f, 1.f);
		planar.m_radius = _sqrt(size_xz.x * size_xz.x + influence * influence + size_xz.y * size_xz.y);
	}
}

void CRender::level_Unload()
{
	ResetSunShadowCache();
	if (nullptr==g_pGameLevel)		return;
	if (!b_loaded)				return;
	if (Target)
	{
		Target->InvalidateSpotShadowCache();
		Target->ClearSpotShadowCache();
	}
	if (o.ProceduralRainPuddles)
	{
		RainPuddleWater.Build();
	}

	u32 I;

	// HOM
	HOM.Unload				();

	//*** Details
	GrassTerrainTint.Destroy();
	Details->Unload			();

	//*** Sectors
	// 1.
	xr_delete				(rmPortals);
	pLastSector				= nullptr;
	pOutdoorSector			= nullptr;
	vLastCameraPos.set		(0,0,0);
	// 2.
	for (I=0; I<Sectors.size(); I++)	xr_delete(Sectors[I]);
	Sectors.clear			();
	// 3.
	for (I=0; I<Portals.size(); I++)	xr_delete(Portals[I]);
	Portals.clear			();

	//*** Lights
	// Glows.Unload			();
	Lights.Unload			();

	//*** Visuals
	for (I=0; I<Visuals.size(); I++)
	{
		Visuals[I]->Release();
		xr_delete(Visuals[I]);
	}
	Visuals.clear			();

	//*** SWI
	for (I=0; I<SWIs.size();I++)xr_free	(SWIs[I].sw);
	SWIs.clear				();

	//*** VB/IB
	for (I=0; I<nVB.size(); I++)	_RELEASE(nVB[I]);
	for (I=0; I<xVB.size(); I++)	_RELEASE(xVB[I]);
	nVB.clear(); xVB.clear();
	for (I=0; I<nIB.size(); I++)	_RELEASE(nIB[I]);
	for (I=0; I<xIB.size(); I++)	_RELEASE(xIB[I]);
	nIB.clear(); xIB.clear();
	nDC.clear(); xDC.clear();
	nVBBase.clear(); xVBBase.clear(); nIBBase.clear(); xIBBase.clear();

	//*** Components
	xr_delete(L_Projector);
	xr_delete(L_Shadows);
	if (L_Glows) L_Glows->Unload();
	xr_delete(L_Glows);
	xr_delete					(Details);
	xr_delete					(Wallmarks);

	m_levels_puddles.resize(0);
	m_levels_planars.resize(0);

	//*** ShadersLevel
	ShadersLevel.clear();
	ShadersShared.clear();
	b_loaded					= false;
}

void CRender::LoadVertexBuffers(IReaderBase& fs, bool _alternative)
{
	xr_vector<VertexDeclarator> &_DC	= _alternative?xDC:nDC;
	xr_vector<IRHIBuffer*>		&_VB	= _alternative?xVB:nVB;
	
	// Vertex buffers
	u32 count = fs.r_u32();
	_DC.resize(count);
	_VB.resize(count);

	ReadVBChunk(_VB, _DC, count, fs, _alternative ? &xVBBase : &nVBBase);
}

void CRender::LoadIndexBuffers(IReaderBase& fs, bool _alternative)
{
	xr_vector<IRHIBuffer*>& _IB	= _alternative?xIB:nIB;
	xr_vector<u32>& _Base		= _alternative?xIBBase:nIBBase;

	// Index buffers
	u32 count = fs.r_u32();
	_IB.resize(count);
	_Base.resize(count);

	const intptr_t Start = fs.tell();
	xr_vector<u32> PoolIndices, PoolOf(count);
	for (u32 i=0; i<count; i++)
	{
		u32 iCount = fs.r_u32();
		fs.advance(intptr_t(iCount)*2);
		if (PoolIndices.empty() || u64(PoolIndices.back()) + iCount > (64ull << 20))
			PoolIndices.push_back(0);
		PoolOf[i] = u32(PoolIndices.size()) - 1;
		_Base[i] = PoolIndices.back();
		PoolIndices.back() += iCount;
	}
	fs.advance(Start - fs.tell());

	u32 i = 0;
	for (u32 p = 0; p < PoolIndices.size(); p++)
	{
		xr_vector<u16> Data(PoolIndices[p]);
		const u32 First = i;
		for (; i<count && PoolOf[i]==p; i++)
		{
			u32 iCount = fs.r_u32();
			fs.r(Data.data() + _Base[i], iCount*2);
		}
		RHIUtils::CreateIndexBuffer(&_IB[First], Data.data(), PoolIndices[p]*2);
		for (u32 j=First+1; j<i; j++)
		{
			_IB[j] = _IB[First];
			_IB[j]->AddRef();
		}
	}
}

void CRender::LoadVisuals(IReader *fs)
{
	IReader*		chunk	= nullptr;
	u32			index	= 0;
	dxRender_Visual*		V		= nullptr;
	ogf_header		H;

	while ((chunk=fs->open_chunk(index))!=nullptr)
	{
		chunk->r_chunk_safe			(OGF_HEADER,&H,sizeof(H));
		V = Models->Instance_Create	(H.type);
		xr_stack_string256 debug_name;
		if (auto data = chunk->open_chunk(OGF_DEBUG_DATA); data)
		{
			data->r_stringZ(debug_name);
			data->close();
		}
		V->Load(debug_name.empty() ? nullptr : debug_name.c_str(), chunk, 0);
		Visuals.push_back(V);

		chunk->close();
		index++;
	}
}

void CRender::LoadLights(IReader *fs)
{
	// lights
	Lights.Load	(fs);
	Lights.LoadHemi();
}

struct b_portal
{
	u16				sector_front;
	u16				sector_back;
	FixedVector<Fvector,6>	vertices;
};

void CRender::LoadSectors(IReader* fs)
{
	// allocate memory for portals
	u32 size = fs->find_chunk(fsL_PORTALS);
	R_ASSERT(0 == size % sizeof(b_portal));
	u32 count = size / sizeof(b_portal);
	Portals.resize(count);

	for (u32 c = 0; c < count; c++)
		Portals[c] = new CPortal();

	// load sectors
	IReader* S = fs->open_chunk(fsL_SECTORS);
	u32 crc = crc32(S->pointer(), S->length());

	for (u32 i = 0; ; i++)
	{
		IReader* P = S->open_chunk(i);
		if (nullptr == P) break;

		CSector* __S = new CSector();
		__S->load(*P);
		Sectors.push_back(__S);

		P->close();
	}
	S->close();

	// load portals
	if (count)
	{
		static CDB::Collector CL;
		CL.clear();
		CL.reserve(count * 4);
		fs->find_chunk(fsL_PORTALS);
		for (u32 i = 0; i < count; i++)
		{
			b_portal P;
			fs->r(&P, sizeof(P));
			CPortal* __P = (CPortal*)Portals[i];

			__P->Setup
			(
				P.vertices.begin(), P.vertices.size(),
				(CSector*)getSector(P.sector_front),
				(CSector*)getSector(P.sector_back)
			);

			for (u32 j = 2; j < P.vertices.size(); j++)
			{
				CL.add_face_packed_D(P.vertices[0], P.vertices[j - 1], P.vertices[j], u32(i));
			}
		}

		if (CL.getTS() < 2)
		{
			Fvector					v1, v2, v3;
			v1.set(-20000.f, -20000.f, -20000.f);
			v2.set(-20001.f, -20001.f, -20001.f);
			v3.set(-20002.f, -20002.f, -20002.f);
			CL.add_face_packed_D(v1, v2, v3, 0);
		}

		// build portal model
		rmPortals = new CDB::MODEL();
		rmPortals->verts = CL.verts;
		rmPortals->tris = CL.faces;
		rmPortals->build_simple();
	}
	else
	{
		rmPortals = nullptr;
	}

	pLastSector = nullptr;

	// Search for default sector - assume "default" or "outdoor" sector is the largest one
	//. hack: need to know real outdoor sector
	CSector* largest_sector = nullptr;
	float largest_sector_vol = 0;
	for (u32 s = 0; s < Sectors.size(); s++)
	{
		CSector* S = (CSector*)Sectors[s];
		dxRender_Visual* V = S->root();
		float vol = V->vis.box.getvolume();
		if (vol > largest_sector_vol)
		{
			largest_sector_vol = vol;
			largest_sector = S;
		}
	}
	pOutdoorSector = largest_sector;
}

void CRender::LoadSWIs(IReaderBase& fs)
{
	// allocate memory for portals
	u32 item_count = fs.r_u32();
	for (auto& elem : SWIs)
	{
		xr_free(elem.sw);
	}
	SWIs.clear();
	SWIs.resize(item_count);
	for (auto& swi : SWIs){
		swi.reserved[0]	= fs.r_u32();	
		swi.reserved[1]	= fs.r_u32();	
		swi.reserved[2]	= fs.r_u32();	
		swi.reserved[3]	= fs.r_u32();	
		swi.count = fs.r_u32();
		VERIFY(nullptr==swi.sw);
		swi.sw = xr_alloc<FSlideWindow> (swi.count);
		fs.r(swi.sw,sizeof(FSlideWindow)*swi.count);
	}
}

void CRender::Load3DFluid()
{
	if (!RImplementation.o.volumetricfog)
		return;

	string_path fn_game;
	if ( FS.exist( fn_game, "$level$", "level.fog_vol" ) )
	{
		IReader *F	= FS.r_open( fn_game );
		u16 version	= F->r_u16();

		if(version == 3)
		{
			u32 cnt = F->r_u32();
			for(u32 i=0; i<cnt; ++i)
			{
				dx103DFluidVolume *pVolume = new dx103DFluidVolume();
				pVolume->Load("", F, 0);

				//	Attach to sector's static geometry
				CSector *pSector = (CSector*)detectSector(pVolume->getVisData().sphere.P);
				//	3DFluid volume must be in render sector
				VERIFY(pSector);

				dxRender_Visual* pRoot = pSector->root();
				//	Sector must have root
				VERIFY(pRoot);
				VERIFY(pRoot->getType() == MT_HIERRARHY);
				
				((FHierrarhyVisual*)pRoot)->children.push_back(pVolume);
			}
		}

		FS.r_close(F);
	}
}
