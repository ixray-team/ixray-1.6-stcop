#include "StdAfx.h"
#include "../Build/Build.h"
#include "OGF_Face.h"

#include "../../../../xrEngine/Fmesh.h"
#include "../Light/xrOcclusion.h"

using namespace std;

void set_status(char* N, int id, int f, int v)
{
	string1024 status_str;

	xr_sprintf	(status_str,"Model #%4d [F:%5d, V:%5d]: %s...",id,f,v,N);
	Status	(status_str);
	clMsg	(status_str);
}

bool OGF_Vertex::similar(OGF* ogf, OGF_Vertex& V)
{
	const float ntb		= std::cos	(deg2rad(5.f));
	if (!P.similar(V.P)) 		return false;
	if (!N.similar(V.N)) 		return false;
	if (!T.similar(V.T)) 		return false;
	if (!B.similar(V.B)) 		return false;
	
	R_ASSERT(UV.size()==V.UV.size());
	for (u32 i=0; i<V.UV.size(); i++) {
		OGF_Texture *T = &*ogf->textures.begin()+i;
		b_texture	*B = T->pBuildSurface;
		float		eu = 1.f/float(B->dwWidth );
		float		ev = 1.f/float(B->dwHeight);
		if (!UV[i].similar(V.UV[i],eu,ev)) return false;
	}
	return true;
}
void OGF_Vertex::dump	(u32 id)
{
//	Msg	("%d: ");
}
bool x_vertex::similar	(OGF* ogf, x_vertex& V)
{
	return P.similar(V.P);
}
u16 OGF::x_BuildVertex	(x_vertex&& V1)
{
	for (itXV it=fast_path_data.vertices.begin(); it!=fast_path_data.vertices.end(); it++)
		if (it->similar(this,V1)) return u16(it-fast_path_data.vertices.begin());
	fast_path_data.vertices.push_back	(V1);
	return (unsigned short) fast_path_data.vertices.size()-1;
}
u16 OGF::_BuildVertex	(OGF_Vertex& V1)
{
	try {
		for (itOGF_V it=data.vertices.begin(); it!=data.vertices.end(); it++)
		{
			if (it->similar(this,V1)) return u16(it-data.vertices.begin());
		}
	} catch (...) { clMsg("* ERROR: OGF::_BuildVertex");	}

	data.vertices.push_back	(V1);
	return (unsigned short) data.vertices.size()-1;
}
void OGF::x_BuildFace	(OGF_Vertex& V1, OGF_Vertex& V2, OGF_Vertex& V3, bool _tc_)
{
	if (_tc_)	return	;	// make empty-list for stuff that has relevant TCs
	x_face	F;
	u32		VertCount	= (u32)fast_path_data.vertices.size();
	F.v[0]	= x_BuildVertex(x_vertex(V1));
	F.v[1]	= x_BuildVertex(x_vertex(V2));
	F.v[2]	= x_BuildVertex(x_vertex(V3));
	if (!F.Degenerate()) {
		fast_path_data.faces.push_back(F);
	} else {
		if (fast_path_data.vertices.size()>VertCount) 
			fast_path_data.vertices.erase(fast_path_data.vertices.begin()+VertCount,fast_path_data.vertices.end());
	}
}
void OGF::_BuildFace	(OGF_Vertex& V1, OGF_Vertex& V2, OGF_Vertex& V3, bool _tc_)
{
	OGF_Face			F;
	u32		VertCount	= (u32)data.vertices.size();
	F.v[0]	= _BuildVertex(V1);
	F.v[1]	= _BuildVertex(V2);
	F.v[2]	= _BuildVertex(V3);
	if (!F.Degenerate()) {
		for (itOGF_F I=data.faces.begin(); I!=data.faces.end(); I++)		if (I->Equal(F)) return;
		data.faces.push_back	(F);
		x_BuildFace		(V1,V2,V3,_tc_);
	} else {
		if (data.vertices.size()>VertCount) 
				data.vertices.erase(data.vertices.begin()+VertCount,data.vertices.end());
	}
}
bool OGF::dbg_SphereContainsVertex(Fvector& c, float R)
{
	Fsphere	S;	S.set(c,R);
	for (u32 it=0; it<data.vertices.size(); it++)
		if (S.contains(data.vertices[it].P))	return	true;
	return false	;
}

void OGF::adjacent_select	(xr_vector<u32>& dest, xr_vector<bool>& vmark, xr_vector<bool>& fmark)
{
	// 0. Search for the group
	for (u32 fit=0; fit<data.faces.size(); fit++)	{
		OGF_Face&	F		= data.faces	[fit];
		if (fmark[fit])		continue;			// already registered

		// new face - if empty - just put it in, else check connectivity
		if (dest.empty())	{
			fmark[fit]		= true	;
			dest.push_back	(F.v[0]);	vmark[F.v[0]]=true;
			dest.push_back	(F.v[1]);	vmark[F.v[1]]=true;
			dest.push_back	(F.v[2]);	vmark[F.v[2]]=true;
		} else {
			// check connectivity
			bool	bConnected	=	false;
			for (u32 vid=0; vid<3; vid++)	{
				u32		id = F.v	[vid];	// search in already registered verts
				for (u32 sid=0; sid<dest.size(); sid++)
				{
					if (id==dest[sid])	{
						bConnected	= true;	// this face shares at least one vertex with already selected faces
						break;
					}
				}
				if (bConnected)	break;
			}
			if (bConnected)		{
				// add this face's vertices
				fmark[fit]	= true	;
				if (!vmark[F.v[0]])	{ dest.push_back	(F.v[0]);	vmark[F.v[0]]=true; }
				if (!vmark[F.v[1]])	{ dest.push_back	(F.v[1]);	vmark[F.v[1]]=true; }
				if (!vmark[F.v[2]])	{ dest.push_back	(F.v[2]);	vmark[F.v[2]]=true; }
			}
		}
	}
}

void OGF::Optimize()
{
	if (data.vertices.size() == 0)
	{
		//Msg("* ERROR Optimize OGF: %d Verts: data.vertices.size() == 0");
		return;
	}

	//////////////////////////////////////////////////////////////////////////
	// Detect relevant number of UV pairs
	try {
		R_ASSERT			(data.vertices.size());
		dwRelevantUV		= data.vertices.front().UV.size();
		const Shader_xrLC*	SH	= pBuild->shaders().Get(pBuild->materials()[material].reserved);
		if (!SH->flags.bOptimizeUV)		return;
	} 
	catch(...) {
		Msg	("* ERROR: optimize: std-geom : find relevant UV");
	}

	// Optimize texture coordinates
	xr_vector<bool>	vmarker;	vmarker.assign	(data.vertices.size(),false);
	xr_vector<bool>	fmarker;	fmarker.assign	(data.faces.size(),false);

	for (;;)
	{
		// 0. Search for the group
		xr_vector<u32>	selection		;
		for (;;)	{
			u32		_old	= (u32)selection.size();
			adjacent_select	(selection,vmarker,fmarker);
			u32		_new	= (u32)selection.size();
			if (_old==_new)	break;		// group selected !
		}
		if (selection.empty())		break;

		// 1. Calc bounds
		Fvector2 Tdelta;
		try {
			Fvector2 Tmin,Tmax;
			Tmin.set(flt_max,flt_max);
			Tmax.set(flt_min,flt_min);
			for (u32 j=0; j<selection.size(); j++)
			{
				OGF_Vertex& V = data.vertices[selection[j]];
				Tmin.min(V.UV[0]);
				Tmax.max(V.UV[0]);
			}
			Tdelta.x = floorf((Tmax.x-Tmin.x)/2+Tmin.x);
			Tdelta.y = floorf((Tmax.y-Tmin.y)/2+Tmin.y);
		} catch(...) {
			Msg	("* ERROR: optimize: std-geom : delta UV");
		}

		// 2. Recalc UV mapping
		try 
		{
			for (u32 i=0; i<selection.size(); i++)
				data.vertices[selection[i]].UV[0].sub(Tdelta);
		} catch(...) {
			Msg	("* ERROR: optimize: std-geom : recalc UV");
		}
		selection.clear	();
	}
}

void OGF_Base::Save	(IWriter &fs)
{
}

// Represent a node as HierrarhyVisual
void OGF_Node::Save	(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk		(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_HIERRARHY;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk		();

	// Children
	fs.open_chunk		(OGF_CHILDREN_L);
	fs.w_u32			((u32)chields.size());
	fs.w				(&*chields.begin(),(u32)chields.size()*sizeof(u32));
	fs.close_chunk		();
}

extern u16	RegisterShader	(const char* T);

//LOD0
void OGF_LOD::Save		(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	ogf_header			H;
	string1024			sid;
	xr_strconcat(sid,
		pBuild->shader_render[pBuild->materials()[lod_Material].shader].name,
		"/",
		pBuild->textures()[pBuild->materials()[lod_Material].surfidx].name
		);
	fs.open_chunk		(OGF_HEADER);
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD;
	H.shader_id			= RegisterShader(sid);
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk		();

	// Chields
	fs.open_chunk		(OGF_CHILDREN_L);
	fs.w_u32			((u32)chields.size());
	fs.w				(&*chields.begin(),(u32)chields.size()*sizeof(u32));
	fs.close_chunk		();

	// Lod-def
	fs.open_chunk		(OGF_LODDEF2);
	fs.w				(lod_faces,sizeof(lod_faces));
	fs.close_chunk		();
}

void OGF_MESH_LODS::Save(IWriter& fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_MESH_LODS;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}

void OGF_LOD_MU0::Save(IWriter& fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD0;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}

//LOD1
void OGF_LOD_MU1::Save	(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD1;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}

//LOD2
void OGF_LOD_MU2::Save	(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD2;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}

//LOD3
void OGF_LOD_MU3::Save	(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD3;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}

//LOD4
void OGF_LOD_MU4::Save	(IWriter &fs)
{
	OGF_Base::Save		(fs);

	// Header
	fs.open_chunk(OGF_HEADER);
	ogf_header H;
	H.format_version	= xrOGF_FormatVersion;
	H.type				= MT_LOD4;
	H.shader_id			= 0;
	H.bb.min			= bbox.min;
	H.bb.max			= bbox.max;
	H.bs.c				= C;
	H.bs.r				= R;
	fs.w				(&H,sizeof(H));
	fs.close_chunk();

	// Children
	fs.open_chunk(OGF_CHILDREN_L);
	fs.w_u32(chields.size());
	fs.w(chields.data(),chields.size()*sizeof(u32));
	fs.close_chunk();
}
