// Blender_Vertex_aref.cpp: implementation of the CBlender_Tree class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"


#include "Blender_tree.h"
#include "uber_deffer.h"

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CBlender_Tree::CBlender_Tree()
{
	description.CLS		= B_TREE;
	description.version	= 1;
	oBlend.value		= false;
	oNotAnTree.value	= false;
}

CBlender_Tree::~CBlender_Tree()
{

}

void	CBlender_Tree::Save		(IWriter& fs )
{
	IBlender::Save		(fs);
	xrPWRITE_PROP		(fs,"Alpha-blend",	xrPID_BOOL,		oBlend);
	xrPWRITE_PROP		(fs,"Object LOD",	xrPID_BOOL,		oNotAnTree);
}

void	CBlender_Tree::Load		(IReader& fs, u16 version )
{
	IBlender::Load		(fs,version);
	xrPREAD_PROP		(fs,xrPID_BOOL,		oBlend);
	if (version>=1)		{
		xrPREAD_PROP		(fs,xrPID_BOOL,		oNotAnTree);
	}
}

#if RENDER == R_R1 || RENDER == R_R2
#ifdef _EDITOR
static constexpr bool EnableMuInstancing()
{
	return false;
}
#else
extern int g_MuInstancing;

static bool EnableMuInstancing()
{
	if (!g_MuInstancing)
	{
		return false;
	}
	D3DCAPS9 Caps{};
	if (FAILED(RDevice->GetDeviceCaps(&Caps)) || Caps.VertexShaderVersion < D3DVS_VERSION(3, 0) ||
		!(Caps.DevCaps2 & D3DDEVCAPS2_STREAMOFFSET) || Caps.MaxStreams < 2 || Caps.MaxStreamStride < 96)
	{
		return false;
	}
	RImplementation.addShaderOption("MU_INSTANCING", "1");
	return true;
}
#endif
#endif

#if RENDER==R_R1
//////////////////////////////////////////////////////////////////////////
// R1
//////////////////////////////////////////////////////////////////////////
void	CBlender_Tree::Compile	(CBlender_Compile& C)
{
	IBlender::Compile	(C);
	
	if (C.bEditor)
	{
		//C.PassBegin		();
		//{
		//	C.PassSET_ZB		(true,true);
		//	if (oBlend.value)	C.PassSET_Blend_BLEND	(true, 200);
		//	else				C.PassSET_Blend_SET		(true, 200);
		//	C.PassSET_LightFog	(true,true);
		//	
		//	// Stage1 - Base texture
		//	C.StageBegin		();
		//	C.StageSET_Color	(D3DTA_TEXTURE,	  D3DTOP_MODULATE,	D3DTA_DIFFUSE);
		//	C.StageSET_Alpha	(D3DTA_TEXTURE,	  D3DTOP_MODULATE,	D3DTA_DIFFUSE);
		//	C.StageSET_TMC		(oT_Name,"$null","$null",0);
		//	C.StageEnd			();
		//}
		//C.PassEnd			();
		uber_deffer(C, true, "deffer_base", "deffer_base", oBlend.value, nullptr, true);
		C.r_End();
	} else {
		const bool Instanced = (C.iElement == SE_R1_NORMAL_HQ || C.iElement == SE_R1_NORMAL_LQ) && EnableMuInstancing();
		u32							tree_aref		= 200;
		if (oNotAnTree.value)		tree_aref		= 0;

		if (C.iElement <= SE_R1_LSPOT)
		{
			ApplyR1DXT1Correction(C);
		}

		switch (C.iElement)
		{
		case SE_R1_NORMAL_HQ:
			if (oNotAnTree.value)	{
				// Level view
				const char* tsv	= "tree_s", *tsp="vert";
				if (C.bDetail_Diffuse)	{ tsv="tree_s_dt"; tsp="vert_dt";}
				if (oBlend.value)	C.r_Pass	(tsv,	tsp,	true,true,true,true,D3DBLEND_SRCALPHA,	D3DBLEND_INVSRCALPHA,	true,tree_aref);
				else				C.r_Pass	(tsv,	tsp,	true,true,true,true,D3DBLEND_ONE,		D3DBLEND_ZERO,			true,tree_aref);
				C.r_Sampler			("s_base",	C.L_textures[0]);
				C.r_Sampler			("s_detail",C.detail_texture);
				C.r_End				();
			} else {
				// Level view
				if (C.bDetail_Diffuse)
				{
					if (oBlend.value)	C.r_Pass	("tree_w_dt","vert_dt",	true,true,true,true,D3DBLEND_SRCALPHA,	D3DBLEND_INVSRCALPHA,	true,tree_aref);
					else				C.r_Pass	("tree_w_dt","vert_dt",	true,true,true,true,D3DBLEND_ONE,		D3DBLEND_ZERO,			true,tree_aref);
					C.r_Sampler			("s_base",	C.L_textures[0]);
					C.r_Sampler			("s_detail",C.detail_texture);
					C.r_End				();
				} else {
					if (oBlend.value)	C.r_Pass	("tree_w",	"vert",		true,true,true,true,D3DBLEND_SRCALPHA,	D3DBLEND_INVSRCALPHA,	true,tree_aref);
					else				C.r_Pass	("tree_w",	"vert",		true,true,true,true,D3DBLEND_ONE,		D3DBLEND_ZERO,			true,tree_aref);
					C.r_Sampler			("s_base",	C.L_textures[0]);
					C.r_Sampler			("s_detail",C.detail_texture);
					C.r_End				();
				}
			}
			break;
		case SE_R1_NORMAL_LQ:
			// Level view
			if (oBlend.value)	C.r_Pass	("tree_s",	"vert",		true,true,true,true,D3DBLEND_SRCALPHA,	D3DBLEND_INVSRCALPHA,	true,tree_aref);
			else				C.r_Pass	("tree_s",	"vert",		true,true,true,true,D3DBLEND_ONE,		D3DBLEND_ZERO,			true,tree_aref);
			C.r_Sampler			("s_base",	C.L_textures[0]);
			C.r_End				();
			break;
		case SE_R1_LPOINT:
			C.r_Pass		((oNotAnTree.value)?"tree_s_point":"tree_w_point",	"add_point",false,true,false,true,D3DBLEND_ONE,D3DBLEND_ONE,true,0);
			C.r_Sampler		("s_base",	C.L_textures[0]);
			C.r_Sampler_clf	("s_lmap",	TEX_POINT_ATT	);
			C.r_Sampler_clf	("s_att",	TEX_POINT_ATT	);
			C.r_End			();
			break;
		case SE_R1_LSPOT:
			C.r_Pass		((oNotAnTree.value)?"tree_s_spot":"tree_w_spot",	"add_spot",	false,true,false,true,D3DBLEND_ONE,D3DBLEND_ONE,true,0);
			C.r_Sampler		("s_base",	C.L_textures[0]);
			C.r_Sampler_clf	("s_lmap",	"internal\\internal_light_att",		true);
			C.r_Sampler_clf	("s_att",	TEX_SPOT_ATT	);
			C.r_End			();
			break;
		case SE_R1_LMODELS:
			/*	Don't use lighting from flora - strange visual results
			//	Lighting only
			C.r_Pass		("tree_wave","vert_l",false);
			C.r_Sampler		("s_base",C.L_textures[0]);
			C.r_End			();
			*/
			break;
		}
		if (Instanced)
		{
			RImplementation.clearAllShaderOptions();
		}
	}
}
#elif RENDER==R_R2
//////////////////////////////////////////////////////////////////////////
// R2
//////////////////////////////////////////////////////////////////////////
void	CBlender_Tree::Compile	(CBlender_Compile& C)
{
	IBlender::Compile(C);
	if (C.iElement == SE_R2_SHADOW)
	{
		EnableMuInstancing();
	}

	if(!oNotAnTree.value) {
		RImplementation.addShaderOption("USE_TREEWAVE", "1");
	}

	switch(C.iElement) {
		case SE_R2_NORMAL_HQ:
		uber_deffer(C, true, "deffer_lod", "deffer_base", oBlend.value, 0, true);
		C.r_End();

		break;
		case SE_R2_NORMAL_LQ:
		uber_deffer(C, false, "deffer_lod", "deffer_base", oBlend.value, 0, true);
		C.r_End();

		break;
		case SE_R2_SHADOW:
		if(oBlend.value) {
			RImplementation.addShaderOption("USE_AREF", "1");
		}

		C.r_Pass("shadow_lod", "shadow_base", false);
		C.r_Sampler("s_base", C.L_textures[0]);
		C.r_End();

		break;
	}
	RImplementation.clearAllShaderOptions();
}
#else
//////////////////////////////////////////////////////////////////////////
// R3
//////////////////////////////////////////////////////////////////////////
void	CBlender_Tree::Compile	(CBlender_Compile& C)
{
	IBlender::Compile	(C);

	if (!oNotAnTree.value) {
		RImplementation.addShaderOption("USE_TREEWAVE", "1");
	}

	switch (C.iElement)	{
		case SE_R2_NORMAL_HQ:
			uber_deffer(C, true, "deffer_lod", "deffer_base", oBlend.value, 0, true);
			C.r_Stencil(true, D3DCMP_ALWAYS, 0xff, 0x7f, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE, D3DSTENCILOP_KEEP);
			C.r_StencilRef(0x01);
			C.r_End();
		
		break;
		case SE_R2_NORMAL_LQ:
			uber_deffer(C, false, "deffer_lod", "deffer_base", oBlend.value, 0, true);
			C.r_Stencil(true, D3DCMP_ALWAYS, 0xff, 0x7f, D3DSTENCILOP_KEEP, D3DSTENCILOP_REPLACE, D3DSTENCILOP_KEEP);
			C.r_StencilRef(0x01);
			C.r_End();

		break;
		case SE_R2_SHADOW:
		{
			if (oBlend.value)
			{
				RImplementation.addShaderOption("USE_AREF", "1");
			}

			C.r_Pass("shadow_lod", "shadow_base", false);

			C.r_dx10Texture("s_base", C.L_textures[0]);
			C.r_dx10Sampler("smp_base");
			C.r_dx10Sampler("smp_linear");

			C.r_ColorWriteEnable(false, false, false, false);
			C.r_End();
		}
		break;
		case SE_R2_REFLECTIONS:
		{
			RImplementation.addShaderOption("USE_LENGTH_BUFFER", "1");
			RImplementation.addShaderOption("DISABLE_MOTION_VECTORS", "1");
			uber_forward(C, false, "deffer_lod", "forward_base", oBlend.value, false, 0);
		}
		break;
	}
	RImplementation.clearAllShaderOptions();
}
#endif
