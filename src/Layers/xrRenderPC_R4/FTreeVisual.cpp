#include "stdafx.h"
#include "../../xrEngine/EngineAPI.h"


#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/FmeshRender.h"

#include "../xrRender/IRender_Mesh.h"
#include "FTreeVisual.h"

shared_str					m_xform		;
shared_str					m_xform_v	;
shared_str					c_consts	;
shared_str					c_wave		;
shared_str					c_wind		;
shared_str					c_c_bias	;
shared_str					c_c_scale	;
shared_str					c_c_sun		;

FTreeVisual::FTreeVisual	(void)
{
}

FTreeVisual::~FTreeVisual	(void)
{
}

void FTreeVisual::Release	()
{
	dxRender_Visual::Release();
}

void FTreeVisual::Load(const char* N, IReader* data, u32 dwFlags)
{
	dxRender_Visual::Load(N, data, dwFlags);

	RHIInputElementDesc* vFormat	= nullptr;
	size_t FormatSize = 0;

	// read vertices
	bool FoundedChunk = !!data->find_chunk(OGF_GCONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_GCONTAINER");

	{
		// verts
		u32 ID				= data->r_u32				();
		const u32 VertexBufferID = ID;
		vBase				= data->r_u32				();
		vCount				= data->r_u32				();
		vFormat				= RImplementation.getVB_Format	(ID, &FormatSize);
		
		VERIFY				(nullptr==p_rm_Vertices);

		p_rm_Vertices		= RImplementation.getVB			(ID);

		// indices
		dwPrimitives		= 0;
		ID					= data->r_u32				();
		iBase				= data->r_u32				();
		iCount				= data->r_u32				();
		dwPrimitives		= iCount/3;
		
		VERIFY				(nullptr==p_rm_Indices);
		p_rm_Indices			= RImplementation.getIB		(ID);
		if (p_rm_Vertices == nullptr || p_rm_Indices == nullptr || vFormat == nullptr)
		{
			dwPrimitives = 0;
			return;
		}
		p_rm_Vertices->AddRef();
		p_rm_Indices->AddRef	();
		RImplementation.ResolveMeshBufferBases(VertexBufferID, ID, vBase, iBase);
	}

	// load tree-def
	FoundedChunk = !!data->find_chunk(OGF_TREEDEF2);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_TREEDEF2");

	{
		data->r			(&xform,	sizeof(xform));
		data->r			(&c_scale,	sizeof(c_scale));	c_scale.rgb.mul	(.5f);	c_scale.hemi*=.5f;	c_scale.sun	*=.5f;
		data->r			(&c_bias,	sizeof(c_bias));	c_bias.rgb.mul	(.5f);	c_bias.hemi	*=.5f;	c_bias.sun	*=.5f;
		//Msg				("hemi[%f / %f], sun[%f / %f]",c_scale.hemi,c_bias.hemi,c_scale.sun,c_bias.sun);
	}

	// Geom
	rm_geom.create			(vFormat, FormatSize, p_rm_Vertices,p_rm_Indices);

	// Get constants
	m_xform				= "m_xform";
	m_xform_v			= "m_xform_v";
	c_consts			= "consts";
	c_wave				= "wave";
	c_wind				= "wind";
	c_c_bias			= "c_bias";
	c_c_scale			= "c_scale";
	c_c_sun				= "c_sun";
}

struct	FTreeVisual_setup
{
	u32			dwFrame;
	float		scale;
	Fvector4	wave;
	Fvector4	wind;

	FTreeVisual_setup() 
	{
		dwFrame	= 0;
	}

	void		calculate	()
	{
		dwFrame					= Device.dwFrame;

		auto& currentEnv = g_pGamePersistent->Environment().CurrentEnv;

		// Calc wind-vector3, scale
		float	tm_rot			= PI_MUL_2 * Device.fTimeGlobal / currentEnv->trees_rotation;
		wind.set				(std::sin(tm_rot),0, std::cos(tm_rot),0);	wind.normalize	();	wind.mul(currentEnv->trees_amplitude);	// dir1*amplitude
		scale					= 1.f/float(FTreeVisual_quant);

		// setup constants
		wave.set				(currentEnv->trees_wave.x, currentEnv->trees_wave.y, currentEnv->trees_wave.z, Device.fTimeGlobal * currentEnv->trees_speed);			// wave
		wave.div				(PI_MUL_2);
	}
};

void FTreeVisual::Render	(float LOD)
{
	//PROF_EVENT("FTreeVisual::Render");
	static FTreeVisual_setup tvs, tvs_old;
	if (tvs.dwFrame != Device.dwFrame) {
		tvs_old = tvs;
		tvs.calculate();
	}

	// setup constants
	Fmatrix xform_v;
	xform_v.mul_43(RCache.get_xform_view(), xform);
	RCache.tree.set_m_xform_v (xform_v);

	float s = ps_r__Tree_SBC;
	RCache.tree.set_m_xform	(xform);

	RCache.tree.set_consts	(tvs.scale, tvs.scale, 0, 0);
	RCache.tree.set_wave	(tvs.wave);
	RCache.tree.set_wind	(tvs.wind);

	RCache.tree.set_consts_old(tvs_old.scale, tvs_old.scale, 0, 0);
	RCache.tree.set_wave_old(tvs_old.wave);
	RCache.tree.set_wind_old(tvs_old.wind);

	if (LightingModeIsStaticRender())
	{
		CEnvDescriptor& desc = *g_pGamePersistent->Environment().CurrentEnv;
		RCache.tree.set_c_scale(s * c_scale.rgb.x, s * c_scale.rgb.y, s * c_scale.rgb.z, s * c_scale.hemi);
		RCache.tree.set_c_bias(s * c_bias.rgb.x + desc.ambient.x, s * c_bias.rgb.y + desc.ambient.y, s * c_bias.rgb.z + desc.ambient.z, s * c_bias.hemi);
	}
	else
	{
		s *= 1.3333f;
		RCache.tree.set_c_scale(s * c_scale.rgb.x, s * c_scale.rgb.y, s * c_scale.rgb.z, s * c_scale.hemi);
		RCache.tree.set_c_bias(s * c_bias.rgb.x, s * c_bias.rgb.y, s * c_bias.rgb.z, s * c_bias.hemi);
	}

	RCache.tree.set_c_sun(s * c_scale.sun, s * c_bias.sun, 0, 0);
}

#define PCOPY(a)	a = pFrom->a
void	FTreeVisual::Copy	(dxRender_Visual *pSrc)
{
	dxRender_Visual::Copy	(pSrc);

	FTreeVisual	*pFrom		= dynamic_cast<FTreeVisual*> (pSrc);

	PCOPY(rm_geom);

	PCOPY(p_rm_Vertices);	if (p_rm_Vertices) p_rm_Vertices->AddRef();

	PCOPY(vBase);
	PCOPY(vCount);

	PCOPY(p_rm_Indices);	if (p_rm_Indices) p_rm_Indices->AddRef();

	PCOPY(iBase);
	PCOPY(iCount);
	PCOPY(dwPrimitives);

	PCOPY(xform);
	PCOPY(c_scale);
	PCOPY(c_bias);
}

//-----------------------------------------------------------------------------------
// Stripified Tree
//-----------------------------------------------------------------------------------
FTreeVisual_ST::FTreeVisual_ST	(void)
{
}
FTreeVisual_ST::~FTreeVisual_ST	(void)
{
}
void FTreeVisual_ST::Release	()
{
	inherited::Release			();
	Device.m_trees_poses_st.clear();
}
void FTreeVisual_ST::Load		(const char* N, IReader *data, u32 dwFlags)
{
	inherited::Load				(N,data,dwFlags);
	if (!rm_geom)
		return;
	Device.m_trees_poses_st.push_back(&xform);
}
void FTreeVisual_ST::Render		(float LOD)
{
	if (!rm_geom)
		return;
	inherited::Render			(LOD);
	RCache.set_Geometry			(rm_geom);
	RCache.Render				(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST,vBase,0,vCount,iBase,dwPrimitives);
	RCache.stat.r.s_flora.add	(vCount);
}
void FTreeVisual_ST::Copy		(dxRender_Visual *pSrc)
{
	inherited::Copy				(pSrc);
}

//-----------------------------------------------------------------------------------
// Progressive Tree
//-----------------------------------------------------------------------------------
FTreeVisual_PM::FTreeVisual_PM(void)
{
	pSWI						= 0;
	last_lod					= 0;
}
FTreeVisual_PM::~FTreeVisual_PM(void)
{
}

void FTreeVisual_PM::Release	()
{
	inherited::Release			();
	Device.m_trees_poses_pm.clear();
}

void FTreeVisual_PM::Load		(const char* N, IReader *data, u32 dwFlags)
{
	inherited::Load				(N,data,dwFlags);
	if (!rm_geom)
		return;

	bool FoundedChunk = !!data->find_chunk(OGF_SWICONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_SWICONTAINER");

	{
		u32 ID					= data->r_u32				();
		pSWI					= RImplementation.getSWI	(ID);
	}

	Device.m_trees_poses_pm.push_back(&xform);
}

void FTreeVisual_PM::Render		(float LOD)
{
	if (pSWI == nullptr || pSWI->count == 0 || pSWI->sw == nullptr || !rm_geom)
		return;
	inherited::Render			(LOD);
	int lod_id					= last_lod;
	if (LOD>=0.f) {
		lod_id					= iFloor((1.f-LOD)*float(pSWI->count-1)+0.5f);
		if (!RImplementation.IsScopeViewPass())
		{
			last_lod = lod_id;
		}
	}
	VERIFY						(lod_id>=0 && lod_id<int(pSWI->count));
	FSlideWindow& SW			= pSWI->sw[lod_id];
	RCache.set_Geometry			(rm_geom);
	RCache.Render				(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST,vBase,0,SW.num_verts,iBase+SW.offset,SW.num_tris);
	RCache.stat.r.s_flora.add	(SW.num_verts);
}

void FTreeVisual_PM::Copy		(dxRender_Visual *pSrc)
{
	inherited::Copy				(pSrc);
	FTreeVisual_PM	*pFrom		= dynamic_cast<FTreeVisual_PM*> (pSrc);
	PCOPY						(pSWI);
}

