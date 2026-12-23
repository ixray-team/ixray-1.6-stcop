// Blender_Vertex_aref.cpp: implementation of the CBlender_Vertex_aref class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"


#include "Blender_Vertex_aref.h"
#include "../xrRender/uber_deffer.h"

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CBlender_Vertex_aref::CBlender_Vertex_aref()
{
	description.CLS		= B_VERT_AREF;
	description.version	= 1;
	oAREF.value			= 32;
	oAREF.min			= 0;
	oAREF.max			= 255;
	oBlend.value		= false;
}

CBlender_Vertex_aref::~CBlender_Vertex_aref()
{

}

void	CBlender_Vertex_aref::Save(	IWriter& fs )
{
	IBlender::Save		(fs);
	xrPWRITE_PROP		(fs,"Alpha ref",	xrPID_INTEGER,	oAREF);
	xrPWRITE_PROP		(fs,"Alpha-blend",	xrPID_BOOL,		oBlend);
}

void	CBlender_Vertex_aref::Load(	IReader& fs, u16 version )
{
	IBlender::Load		(fs,version);

	switch (version)	
	{
	case 0: 
		xrPREAD_PROP	(fs,xrPID_INTEGER,	oAREF);
		oBlend.value	= false;
		break;
	case 1:
	default:
		xrPREAD_PROP	(fs,xrPID_INTEGER,	oAREF);
		xrPREAD_PROP	(fs,xrPID_BOOL,		oBlend);
		break;
	}
}

void	CBlender_Vertex_aref::Compile(CBlender_Compile& C)
{
	IBlender::Compile		(C);
	
	if (C.bEditor)
	{
		//C.PassBegin		();
		//{
		//	C.PassSET_ZB		(true,true);
		//	if (oBlend.value)	C.PassSET_Blend			(true, D3DBLEND_SRCALPHA,D3DBLEND_INVSRCALPHA,	true,oAREF.value);
		//	else				C.PassSET_Blend			(true, D3DBLEND_ONE, D3DBLEND_ZERO,				true,oAREF.value);
		//	C.PassSET_LightFog	(true,true);
		//	
		//	// Stage1 - Base texture
		//	C.StageBegin		();
		//	C.StageSET_Color	(D3DTA_TEXTURE,	  D3DTOP_MODULATE,	D3DTA_DIFFUSE);
		//	C.StageSET_Alpha	(D3DTA_TEXTURE,	  D3DTOP_MODULATE,	D3DTA_DIFFUSE);
		//	C.Stage_Texture		(oT_Name);
		//	C.Stage_Matrix		(oT_xform,	0);
		//	C.Stage_Constant	("$null");
		//	C.StageEnd			();
		//}
		//C.PassEnd			();

		if (!!oBlend.value) {
			RImplementation.addShaderOption("FORWARD_ONLY", "1");
		}
		uber_deffer(C, true, "deffer_base", "deffer_base", !oBlend.value, nullptr, true);
		
		if(!!oBlend.value) 
		{
			C.PassSET_Blend(true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA, true, 0);
		}

		C.r_End();
	} 
	else 
	{
		if (C.iElement <= SE_R1_LSPOT)
		{
			ApplyR1DXT1Correction(C);
		}

		switch (C.iElement)
		{
		case SE_R1_NORMAL_HQ:
			// Level view
			{
				const char*					sname	= "vert";
				if (C.bDetail_Diffuse)	sname	= "vert_dt";
				if (oBlend.value)	C.r_Pass(sname, sname, true, true, false, true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA, true, oAREF.value);
				else				C.r_Pass(sname, sname, true, true, true, true, D3DBLEND_ONE, D3DBLEND_ZERO, true, oAREF.value);
				C.r_Sampler		("s_base",	C.L_textures[0]);
				C.r_Sampler		("s_detail",C.detail_texture);
				C.r_End			();
			}
			break;
		case SE_R1_NORMAL_LQ:
			// Level view
			{
				const char*				sname		= "vert";
				if (oBlend.value)	C.r_Pass(sname, sname, true, true, false, true, D3DBLEND_SRCALPHA, D3DBLEND_INVSRCALPHA, true, oAREF.value);
				else				C.r_Pass(sname, sname, true, true, true, true, D3DBLEND_ONE, D3DBLEND_ZERO, true, oAREF.value);
				C.r_Sampler		("s_base",	C.L_textures[0]);
				C.r_End			();
			}
			break;
		case SE_R1_LPOINT:
			C.r_Pass		("vert_point","add_point",false,true,false,true,D3DBLEND_ONE,D3DBLEND_ONE,true,oAREF.value);
			C.r_Sampler		("s_base",	C.L_textures[0]);
			C.r_Sampler_clf	("s_lmap",	TEX_POINT_ATT		);
			C.r_Sampler_clf	("s_att",	TEX_POINT_ATT		);
			C.r_End			();
			break;
		case SE_R1_LSPOT:
			C.r_Pass		("vert_spot","add_spot",false,true,false,true,D3DBLEND_ONE,D3DBLEND_ONE,true,oAREF.value);
			C.r_Sampler		("s_base",	C.L_textures[0]);
			C.r_Sampler_clf	("s_lmap",	"internal\\internal_light_att",		true);
			C.r_Sampler_clf	("s_att",	TEX_SPOT_ATT		);
			C.r_End			();
			break;
		case SE_R1_LMODELS:
			// Lighting only
			C.r_Pass		("vert_l","vert_l",false);
			C.r_Sampler		("s_base",C.L_textures[0]);
			C.r_End			();
			break;
		}
	}
}
