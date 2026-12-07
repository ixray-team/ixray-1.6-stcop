#include "stdafx.h"
#include "../../xrEngine/EngineAPI.h"


#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/Fmesh.h"
#include "../../xrEngine/Nature/NatureWind.h"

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

	bool FoundedChunk = !!data->find_chunk(OGF_GCONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_GCONTAINER");

	{
		const u32 VertexBuffer = data->r_u32();
		const u32 VertexBase = data->r_u32();
		vCount = data->r_u32();
		const u32 IndexBuffer = data->r_u32();
		const u32 IndexBase = data->r_u32();
		iCount = data->r_u32();
		dwPrimitives = iCount / 3;
		LevelMesh = RImplementation.RegisterLevelMesh(VertexBuffer, VertexBase, vCount, IndexBuffer, IndexBase, iCount);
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

// The trees' rotation and wave phase, carried a frame at a time and kept within a turn: time times a rate the weathers
// blend would jump by the whole time played at every change of rate, faster the longer the game runs. Culls ask from
// the task pool
namespace
{
struct TreeClock
{
	xrCriticalSection Guard;
	u32 Frame = u32(-1);
	float Time = 0.0f;
	float Rotation = 0.0f; // radians
	float Phase = 0.0f; // cycles

	void Tick(const CEnvDescriptorMixer& Env, float& OutRotation, float& OutPhase)
	{
		xrCriticalSectionGuard Lock(Guard);

		if (Frame != RFrame.dwFrame)
		{
			const float Step = Frame == u32(-1) ? 0.0f : std::clamp(RFrame.fTimeGlobal - Time, 0.0f, 0.25f);
			Frame = RFrame.dwFrame;
			Time = RFrame.fTimeGlobal;
			Rotation = std::fmod(Rotation + PI_MUL_2 * Step / std::max(Env.trees_rotation, 1e-3f), PI_MUL_2);
			const float Turned = Phase + Step * Env.trees_speed / PI_MUL_2;
			Phase = Turned - std::floor(Turned);
		}

		OutRotation = Rotation;
		OutPhase = Phase;
	}
} g_TreeClock;
} // namespace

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
		dwFrame					= RFrame.dwFrame;

		const CEnvDescriptorMixer* currentEnv = &RFrame.Env();

		// Calc wind-vector3, scale
		float	tm_rot, phase;
		g_TreeClock.Tick		(*currentEnv, tm_rot, phase);
		wind.set				(std::sin(tm_rot),0, std::cos(tm_rot),0);	wind.normalize	();	wind.mul(currentEnv->trees_amplitude);	// dir1*amplitude
		// Only tree_place reads y. The old sway still reads xz.
		wind.y = std::clamp(Nature::LevelWind().Level.Sway * currentEnv->WindTreeSway, 0.0f, 2.0f);
		scale					= 1.f/float(FTreeVisual_quant);

		// setup constants: xyz across the world in cycles a metre, w the phase in cycles
		wave.set				(currentEnv->trees_wave.x / PI_MUL_2, currentEnv->trees_wave.y / PI_MUL_2, currentEnv->trees_wave.z / PI_MUL_2, phase);
	}
};

void GetTreeWave(Fvector4& Wave, Fvector4& Wind, float& Scale)
{
	FTreeVisual_setup Setup;
	Setup.calculate();
	Wave = Setup.wave;
	Wind = Setup.wind;
	Scale = Setup.scale;
}

void FTreeVisual::Render	(GfxCmdList& Cmd, float LOD)
{
	//PROF_EVENT("FTreeVisual::Render");
	static FTreeVisual_setup tvs, tvs_old;
	if (tvs.dwFrame != RFrame.dwFrame) {
		tvs_old = tvs;
		tvs.calculate();
	}

	// setup constants
	Fmatrix xform_v;
	xform_v.mul_43(Cmd.GetView().View, xform);
	CBPass& Pass = Cmd.Constants.Write<CBPass>();
	Pass.m_xform_v = xform_v;

	const float s = ps_r__Tree_SBC;
	Pass.m_xform = xform;

	Pass.consts.set(tvs.scale, tvs.scale, 0, 0);
	Pass.wave = tvs.wave;
	Pass.wind = tvs.wind;

	Pass.consts_old.set(tvs_old.scale, tvs_old.scale, 0, 0);
	Pass.wave_old = tvs_old.wave;
	Pass.wind_old = tvs_old.wind;

	const CEnvDescriptor& desc = RFrame.Env();
	Pass.c_scale.set(s * c_scale.rgb.x, s * c_scale.rgb.y, s * c_scale.rgb.z, s * c_scale.hemi);
	Pass.c_bias.set(s * c_bias.rgb.x + desc.ambient.x, s * c_bias.rgb.y + desc.ambient.y, s * c_bias.rgb.z + desc.ambient.z, s * c_bias.hemi);

	Pass.c_sun.set(s * c_scale.sun, s * c_bias.sun, 0, 0);
}

#define PCOPY(a)	a = pFrom->a
void	FTreeVisual::Copy	(dxRender_Visual *pSrc)
{
	dxRender_Visual::Copy	(pSrc);

	FTreeVisual	*pFrom		= dynamic_cast<FTreeVisual*> (pSrc);

	PCOPY(rm_geom);


	PCOPY(vBase);
	PCOPY(vCount);


	PCOPY(iBase);
	PCOPY(iCount);
	PCOPY(dwPrimitives);
	PCOPY(Alloc);
	PCOPY(LevelMesh);
	RImplementation.Geometry.Retain(Alloc);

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
	Device.m_trees_poses_st.push_back(&xform);
}
void FTreeVisual_ST::Render		(GfxCmdList& Cmd, float LOD)
{
	inherited::Render			(Cmd, LOD);
	Cmd.SetGeometry			(rm_geom);
	Cmd.DrawIndexed(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, dwPrimitives * 3, iBase, vBase);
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

	bool FoundedChunk = !!data->find_chunk(OGF_SWICONTAINER);
	R_ASSERT2(FoundedChunk, "Not found chunk OGF_SWICONTAINER");

	{
		u32 ID					= data->r_u32				();
		pSWI					= RImplementation.getSWI	(ID);
	}

	Device.m_trees_poses_pm.push_back(&xform);
}

void FTreeVisual_PM::Render		(GfxCmdList& Cmd, float LOD)
{
	inherited::Render			(Cmd, LOD);
	int lod_id					= last_lod;
	if (LOD>=0.f) {
		lod_id					= iFloor((1.f-LOD)*float(pSWI->count-1)+0.5f);
		last_lod				= lod_id;
	}
	VERIFY						(lod_id>=0 && lod_id<int(pSWI->count));
	FSlideWindow& SW			= pSWI->sw[lod_id];
	Cmd.SetGeometry			(rm_geom);
	Cmd.DrawIndexed(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, SW.num_tris * 3, iBase+SW.offset, vBase);
}

void FTreeVisual_PM::Copy		(dxRender_Visual *pSrc)
{
	inherited::Copy				(pSrc);
	FTreeVisual_PM	*pFrom		= dynamic_cast<FTreeVisual_PM*> (pSrc);
	PCOPY						(pSWI);
}

