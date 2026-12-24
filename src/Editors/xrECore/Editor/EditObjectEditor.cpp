#include "stdafx.h"


#include "EditObject.h"
#include "EditMesh.h"
#include "../../xrEngine/motion.h"
#include "../../xrEngine/bone.h"
#include "ExportSkeleton.h"
#include "ExportObjectOGF.h"
#include "D3DUtils.h"
#include "ui_main.h"
#include "render.h"
#include "../Public/PropertiesListHelper.h"
#include "../../Layers/xrRender/ResourceManager.h"
#include "../../../Layers/xrRenderPC_R1/Blender_Vertex_aref.h"
#include "../../../Layers/xrRender/Blender_BmmD.h"
#include "../../../Layers/xrRenderPC_R1/Blender_LaEmB.h"
#include "ImageManager.h"

const float tex_w	= LOD_SAMPLE_COUNT*LOD_IMAGE_SIZE;
const float tex_h	= 1*LOD_IMAGE_SIZE;
const float half_p_x= 0.5f*(1.f/tex_w);
const float half_p_y= 0.5f*(1.f/tex_h);
const float offs_x 	= 1.f/tex_w;
const float offs_y 	= 1.f/tex_h;

static Fvector LOD_pos[4] =
{
	{-1.0f + offs_x, 1.0f - offs_y, 0.0f},
	{ 1.0f - offs_x, 1.0f - offs_y, 0.0f},
	{ 1.0f - offs_x,-1.0f + offs_y, 0.0f},
	{-1.0f + offs_x,-1.0f + offs_y, 0.0f}
};

static FVF::LIT LOD[6] =
{
	{{-1.0f, 1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 0
	{{ 1.0f, 1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 1
	{{ 1.0f,-1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 2

	{{-1.0f, 1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 0
	{{ 1.0f,-1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 2
	{{-1.0f,-1.0f, 0.0f},  0xFFFFFFFF, {0.0f,0.0f}}, // F 3
};

bool CEditableObject::Reload()
{
	ClearGeometry();
	return Load(m_LoadName.c_str());
}

bool CEditableObject::RayPick(float& dist, const Fvector& S, const Fvector& D, const Fmatrix& inv_parent, SRayPickInfo* pinf)
{
	bool picked = false;
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		if( (*m)->RayPick( dist, S, D, inv_parent, pinf ) )
			picked = true;
	return picked;
}

void CEditableObject::RayQuery(SPickQuery& pinf)
{
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		(*m)->RayQuery(pinf);
}

void CEditableObject::RayQuery(const Fmatrix& parent, const Fmatrix& inv_parent, SPickQuery& pinf)
{
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		(*m)->RayQuery(parent, inv_parent, pinf);
}

void CEditableObject::BoxQuery(const Fmatrix& parent, const Fmatrix& inv_parent, SPickQuery& pinf)
{
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		(*m)->BoxQuery(parent, inv_parent, pinf);
}

#if 1
bool CEditableObject::FrustumPick(const CFrustum& frustum, const Fmatrix& parent){
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		if((*m)->FrustumPick(frustum, parent))	return true;
	return false;
}

bool CEditableObject::BoxPick(CCustomObject* obj, const Fbox& box, const Fmatrix& inv_parent, SBoxPickInfoVec& pinf){
	bool picked = false;
	for(EditMeshIt m = m_Meshes.begin();m!=m_Meshes.end();m++)
		if ((*m)->BoxPick(box, inv_parent, pinf)){
			pinf.back().s_obj = obj;
			picked = true;
		}
	return picked;
}
#endif

extern float 	ssaLIMIT;
extern float	g_fSCREEN;
static const float ssaLim = 64.f*64.f/(640*480);
void CEditableObject::Render(const Fmatrix& parent, int priority, bool strictB2F, SurfaceVec* surfaces)
{
	if (!(m_LoadState.is(LS_RBUFFERS)))
		DefferedLoadRP();
	Fvector v;
	float r;
	Fbox bb;
	bb.xform(m_BBox, parent);
	bb.getsphere(v, r);

	if (EPrefs->object_flags.is(epoDrawLOD) && (m_objectFlags.is(eoUsingLOD) && (CalcSSA(v, r) < ssaLim)))
	{
		if ((1 == priority) && (true == strictB2F))
			RenderLOD(parent);
	}
	else {
		RCache.set_xform_world(parent);
		if (m_objectFlags.is(eoHOM))
		{
			if ((1 == priority) && (false == strictB2F))
				RenderEdge(parent, nullptr, nullptr, 0x40B64646);

			if ((2 == priority) && (true == strictB2F))
				RenderSelection(parent, nullptr, nullptr, 0xA0FFFFFF);

		}
		else if (m_objectFlags.is(eoSoundOccluder))
		{
			if ((1 == priority) && (false == strictB2F))
				RenderEdge(parent, nullptr, nullptr, 0xFF000000);

			if ((2 == priority) && (true == strictB2F))
				RenderSelection(parent, nullptr, nullptr, 0xA00000FF);
		}
		else 
		{
			if (psDeviceFlags.is(rsEdgedFaces) && (1 == priority) && (false == strictB2F))
				RenderEdge(parent);

			if (IsSkeleton())
				Engine.External.SetSkinningMode(4);

			size_t s_id = 0;
			for (SurfaceIt s_it = m_Surfaces.begin(); s_it != m_Surfaces.end(); s_it++)
			{
				int pr = (*s_it)->_Priority();
				bool strict = (*s_it)->_StrictB2F();

				if ((priority == pr) && (strictB2F == strict))
				{
					// FX: Панда написал систему инстансов для объектов, 
					// однако, если мы релоадим объекты и в новом объекте
					// полей больше, чем в старом, то получам выход за 
					// пределы. Поэтому просто регаем дефолтный материал.

					if (surfaces != nullptr && surfaces->size() > s_id)
					{
						EDevice->SetShader((*surfaces)[s_id]->_Shader());
					}
					else
					{
						EDevice->SetShader((*s_it)->_Shader());
					}

					for (EditMeshIt _M = m_Meshes.begin(); _M != m_Meshes.end(); _M++)
					{
						if (IsSkeleton())
							(*_M)->RenderSkeleton(parent, *s_it);
						else
							(*_M)->Render(parent, *s_it);
					}
				}
				s_id++;
			}

			Engine.External.SetSkinningMode();
		}
	}
}

void CEditableObject::RenderSingle(const Fmatrix& parent)
{
	for (int i=0; i<4; i++){
		Render(parent, i, false);
		Render(parent, i, true);
	}
}

void CEditableObject::RenderAnimation(const Fmatrix&){
}

void CEditableObject::RenderEdge(const Fmatrix& parent, CEditableMesh* mesh, CSurface* surf, u32 color)
{
	if (!(m_LoadState.is(LS_RBUFFERS))) DefferedLoadRP();

	EDevice->SetShader(EDevice->m_WireShader);
	if(mesh) mesh->RenderEdge(parent, surf, color);
	else for(EditMeshIt _M = m_Meshes.begin();_M!=m_Meshes.end();_M++)
			(*_M)->RenderEdge(parent, surf, color);
}

void CEditableObject::RenderSelection(const Fmatrix& parent, CEditableMesh* mesh, CSurface* surf, u32 color)
{
	if (!(m_LoadState.is(LS_RBUFFERS))) DefferedLoadRP();

	RCache.set_xform_world(parent);
	EDevice->SetShader(EDevice->m_SelectionShader);
	EDevice->RenderNearer(0.0005);
	if(mesh) mesh->RenderSelection(parent, surf, color);
	else for(EditMeshIt _M = m_Meshes.begin();_M!=m_Meshes.end();_M++)
			(*_M)->RenderSelection(parent, surf, color);
	EDevice->ResetNearer();
}

IC static void CalculateLODTC(int frame, int w_cnt, int h_cnt, Fvector2& lt, Fvector2& rb)
{
	Fvector2	ts;
	ts.set		(1.f/(float)w_cnt,1.f/(float)h_cnt);
	lt.x        = (frame%w_cnt+0)*ts.x+half_p_x;
	lt.y        = (frame/w_cnt+0)*ts.y+half_p_y;
	rb.x        = (frame%w_cnt+1)*ts.x-half_p_x;
	rb.y        = (frame/w_cnt+1)*ts.y-half_p_y;
}

void CEditableObject::GetLODFrame(int frame, Fvector p[4], Fvector2 t[4], const Fmatrix* parent)
{
	R_ASSERT(m_objectFlags.is(eoUsingLOD));
	Fvector P,S;
	m_BBox.get_CD	(P,S);
	float r 		= std::max(S.x,S.z);//sqrtf(S.x*S.x+S.z*S.z);
	Fmatrix T,matrix,rot;
	T.scale			(r,S.y,r);
	T.translate_over(P);
	if (parent) 
		T.mulA_43(*parent);

	float angle 	= frame*(PI_MUL_2/float(LOD_SAMPLE_COUNT));
	rot.rotateY(-angle);
	matrix.mul(T,rot);
	Fvector2 lt, rb;
	CalculateLODTC(frame,LOD_SAMPLE_COUNT,1,lt,rb);
	t[0].set(lt);
	t[1].set(rb.x,lt.y);
	t[2].set(rb);
	t[3].set(lt.x,rb.y);
	matrix.transform_tiny(p[0],LOD_pos[0]);
	matrix.transform_tiny(p[1],LOD_pos[1]);
	matrix.transform_tiny(p[2],LOD_pos[2]);
	matrix.transform_tiny(p[3],LOD_pos[3]);
}

void CEditableObject::RenderLOD(const Fmatrix& parent)
{
	Fvector C;
	C.sub(parent.c, UI->CurrentView().m_Camera.GetPosition()); C.y = 0;
	float m = C.magnitude();
	if (m < EPS)
	{
		return;
	}
	
	C.div(m);
	int max_frame;
	float max_dot = 0;
	Fvector HPB;
	parent.getHPB(HPB);

	for (int frame = 0; frame < LOD_SAMPLE_COUNT; frame++)
	{
		float angle = angle_normalize(frame * (PI_MUL_2 / float(LOD_SAMPLE_COUNT)) + HPB.x);

		Fvector D;
		D.setHP(angle, 0);
		float dot = C.dotproduct(D);
		if (dot < 0.7072f) continue;

		if (dot > max_dot)
		{
			max_dot = dot;
			max_frame = frame;
		}
	}

	Fvector p[4];
	Fvector2 t[4];
	GetLODFrame(max_frame, p, t);

	LOD[0].p.set(p[0]); LOD[0].t.set(t[0]); LOD[0].color = 0xFFFFFFFF;
	LOD[1].p.set(p[1]); LOD[1].t.set(t[1]); LOD[1].color = 0xFFFFFFFF;
	LOD[2].p.set(p[2]); LOD[2].t.set(t[2]); LOD[2].color = 0xFFFFFFFF;

	LOD[3].p.set(p[0]); LOD[3].t.set(t[0]); LOD[3].color = 0xFFFFFFFF;
	LOD[4].p.set(p[2]); LOD[4].t.set(t[2]); LOD[4].color = 0xFFFFFFFF;
	LOD[5].p.set(p[3]); LOD[5].t.set(t[3]); LOD[5].color = 0xFFFFFFFF;

	RCache.set_xform_world(parent);
	EDevice->SetShader(m_LODShader ? m_LODShader : EDevice->m_WireShader);
	DU_impl.DrawPrimitiveLIT(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 2, LOD, 6, true, false);
}

xr_string CEditableObject::GetLODTextureName()
{
	string512 nm; 	strcpy	(nm,m_LibName.c_str()); _ChangeSymbol(nm,'\\','_');
	xr_string 	l_name;
	l_name 			= xr_string("lod_")+nm;
	return ImageLib.UpdateFileName(l_name);
}

namespace
{
	// The SDK preview modulates the mesh texture with the material's transformed
	// detail map. Level masks and lightmaps belong to compiled terrain.
	class TerrainPreview final : public CBlender_BmmD
	{
	public:
		explicit TerrainPreview(const CBlender_BmmD& Source) : CBlender_BmmD(Source) {}

		void Compile(CBlender_Compile& Context) override
		{
			IBlender::Compile(Context);
			Context.PassBegin();
			Context.PassSET_ZB(true, true);
			Context.PassSET_Blend_SET();
			Context.PassSET_LightFog(true, true);

			Context.StageBegin();
			Context.StageSET_Color(D3DTA_TEXTURE, D3DTOP_MODULATE, D3DTA_DIFFUSE);
			Context.StageSET_Alpha(D3DTA_TEXTURE, D3DTOP_MODULATE, D3DTA_DIFFUSE);
			Context.StageSET_TMC(oT_Name, oT_xform, "$null", 0);
			Context.StageEnd();

			if (oT2_Name[0] && xr_strcmp(oT2_Name, "$null"))
			{
				Context.StageBegin();
				Context.StageSET_Color(D3DTA_TEXTURE, D3DTOP_MODULATE2X, D3DTA_CURRENT);
				Context.StageSET_Alpha(D3DTA_TEXTURE, D3DTOP_SELECTARG2, D3DTA_CURRENT);
				Context.StageSET_TMC(oT2_Name, oT2_xform, "$null", 0);
				Context.StageEnd();
			}
			Context.PassEnd();
		}
	};

	void CreateMeshPreview(ref_shader& Shader, IBlender& Material, const char* Texture)
	{
		// Shader Editor exposes $base0 through $base7 on single-texture primitives.
		xr_string Textures = Texture;
		for (u32 Slot = 1; Slot < 8; ++Slot)
		{
			Textures += ",";
			Textures += Texture;
		}
		if (Material.getDescription().CLS == B_BmmD)
		{
			TerrainPreview Preview(static_cast<CBlender_BmmD&>(Material));
			Shader.create(&Preview, Material.getName(), Textures.c_str());
			return;
		}
		if (Material.getDescription().CLS == B_LaEmB)
		{
			CBlender_LaEmB Preview = static_cast<CBlender_LaEmB&>(Material);
			if (!xr_strcmp(Preview.oT2_Name, "$null"))
			{
				xr_strcpy(Preview.oT2_Name, "$base1");
			}
			Shader.create(&Preview, Material.getName(), Textures.c_str());
			return;
		}
		Shader.create(Material.getName(), Textures.c_str());
	}
}

void CSurface::OnDeviceCreate()
{
	R_ASSERT(!m_RTFlags.is(rtValidShader));

	if (!Validate())
	{
		m_Shader.create("editor\\wire");
	}
	else if (IBlender* Blender = EDevice->Resources->_FindBlender(*m_ShaderName); Blender && Blender->getDescription().CLS == B_DETAIL)
	{
		// Editable meshes use editor vertices and have no detail instance transforms.
		CBlender_Vertex_aref MeshBlender;
		m_Shader.create(&MeshBlender, *m_ShaderName, *m_Texture);
	}
	else if (IsShaderPreview() && Blender)
	{
		CreateMeshPreview(m_Shader, *Blender, *m_Texture);
	}
	else
	{
		m_Shader.create(*m_ShaderName, *m_Texture);
	}

	m_RTFlags.set(rtValidShader, true);
}

void CEditableObject::OnDeviceCreate()
{
}

void CEditableObject::OnDeviceDestroy()
{
	DefferedUnloadRP();
}

static RHIInputElementDesc dwDecl_4W[] =
{
	{ "POSITION",  0, ERHI_FORMAT::R32G32B32A32_FLOAT, 0, 0,  ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
	{ "NORMAL",    0, ERHI_FORMAT::R32G32B32A32_FLOAT, 0, 16, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
	{ "TANGENT",   0, ERHI_FORMAT::R32G32B32A32_FLOAT, 0, 32, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
	{ "BINORMAL",  0, ERHI_FORMAT::R32G32B32A32_FLOAT, 0, 48, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
	{ "TEXCOORD",  0, ERHI_FORMAT::R32G32_FLOAT,       0, 64, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
	{ "TEXCOORD",  1, ERHI_FORMAT::B8G8R8A8_UNORM,     0, 72, ERHI_INPUT_CLASSIFICATION::VERTEX_DATA, 0 },
};

void CEditableObject::DefferedLoadRP()
{
	if (m_LoadState.is(LS_RBUFFERS)) return;

	// skeleton
	if (IsSkeleton())
	{
		vs_SkeletonGeom.create(dwDecl_4W, std::size(dwDecl_4W), RCache.Vertex.Buffer(), RCache.Index.Buffer());
	}

	// создать LOD shader
	xr_string l_name = GetLODTextureName();
	xr_string fname = xr_string(l_name)+xr_string(".dds");
	m_LODShader.destroy();

	if (m_objectFlags.is(eoUsingLOD))
		m_LODShader.create(GetLODShaderName(),l_name.c_str());

	m_LoadState.set(LS_RBUFFERS,true);
}
void CEditableObject::DefferedUnloadRP()
{
	if (!(m_LoadState.is(LS_RBUFFERS))) return;
	// skeleton
	vs_SkeletonGeom.destroy();
	// удалить буфера
	for (EditMeshIt _M=m_Meshes.begin(); _M!=m_Meshes.end(); _M++)
		if (*_M) (*_M)->GenerateRenderBuffers();
	// удалить shaders
	for(SurfaceIt s_it=m_Surfaces.begin(); s_it!=m_Surfaces.end(); s_it++)
		(*s_it)->OnDeviceDestroy();
	// LOD
	m_LODShader.destroy();
	m_LoadState.set(LS_RBUFFERS,false);
}
void CEditableObject::EvictObject()
{
	EditMeshIt m 				= m_Meshes.begin();
	for(;m!=m_Meshes.end();m++){
		(*m)->UnloadCForm		();
		(*m)->UnloadVNormals	(true);
		(*m)->UnloadSVertices	(true);
		(*m)->UnloadFNormals	(true);
	}
	DefferedUnloadRP			();
}

void  CEditableObject::OnChangeTransform(PropValue*)
{
	UI->RedrawScene();
}

IC bool BE(bool A, bool B)
{
	bool a = !!A;
	bool b = !!B;
	return a == b;
}

bool CEditableObject::CheckShaderCompatible()
{
	bool bRes 			= true;
	for(SurfaceIt s_it=m_Surfaces.begin(); s_it!=m_Surfaces.end(); s_it++)
	{
		IBlender* 		B = EDevice->Resources->_FindBlender(*(*s_it)->m_ShaderName);
		Shader_xrLC* 	C = EDevice->ShaderXRLC.Get(*(*s_it)->m_ShaderXRLCName);
		if (!B||!C){
			ELog.Msg	(mtError,"Object '%s': invalid or missing shader [E:'%s', C:'%s']",GetName(),(*s_it)->_ShaderName(),(*s_it)->_ShaderXRLCName());
			bRes 		= false;
		}else{
			if (!BE(B->canBeLMAPped(),!C->flags.bLIGHT_Vertex)){
				ELog.Msg	(mtError,"Object '%s', material '%s': engine shader '%s' non compatible with compiler shader '%s'", GetName(),
					(*s_it)->_Name(), (*s_it)->_ShaderName(), (*s_it)->_ShaderXRLCName());
				
				bRes 		= false;
			}
		}
	}
	return bRes;
}

void CEditableObject::CreateBone(shared_str Name)
{
	if (!m_BoneParts.empty() || m_objectFlags.test(eoDynamic))
		return;
	
	m_LoadState.set(LS_RBUFFERS, false);

	CBone* B = new CBone();
	B->SetName(Name.c_str());
	B->SetWMap("");
	B->SetRestParams(0.01f, Fvector().set(0, 0, 0), Fvector().set(0, 0, 0));

	B->ResetData();
	B->Reset();

	B->SetParentName("");
	B->parent = nullptr;
   
	SBonePart& BP = m_BoneParts.emplace_back(SBonePart());
	BP.alias = "default";

	m_objectFlags.set(eoDynamic, true);

	BP.bones.push_back(B->Name());
	m_Bones.push_back(B);
	PrepareBones();

	for (CEditableMesh* _M : m_Meshes)
	{
		_M->UnloadSVertices();
	}

	AssignBoneName = Name;
}

void CEditableObject::AddBone(CBone* parent_bone)
{
	CBone* B 			= new CBone();

	string256			new_name;
	u32 i				= 0;

	do{
		sprintf				(new_name,"bone%.3d", i++);
	}while(    FindBoneByName(new_name) );

	B->SetName			(new_name);
	B->SetWMap			("");
	B->SetRestParams	(0.01f, Fvector().set(0,0,0), Fvector().set(0,0,0) );

	B->ResetData		();
	B->Reset			();

	if(parent_bone)
	{
		B->SetParentName(parent_bone->Name().c_str());
	}else
	{
		int	bid = 		GetRootBoneID	();
		GetBone(bid)->SetParentName		(B->Name().c_str());
		B->SetParentName				("");
	}

	m_BoneParts[0].bones.push_back(B->Name());
	m_Bones.push_back	(B);
	PrepareBones		();

	for (EditMeshIt _M=m_Meshes.begin(); _M!=m_Meshes.end(); _M++)
	{
		(*_M)->UnloadSVertices();
	}
}

CBone* 	bone_to_delete = nullptr;
u32 	bone_to_delete_frame = 0;

void CEditableObject::DeleteBone(CBone* bone)
{
	CBone* PB = bone->Parent();

	for (BoneIt b_it=m_Bones.begin(); b_it!=m_Bones.end(); ++b_it)
	{
		CBone* B = *b_it;
		if(B->Parent()==bone)
			B->SetParentName(PB?PB->Name().c_str():"");
	}
	BoneIt bit 		= std::find(m_Bones.begin(), m_Bones.end(), bone);
	if(bit==m_Bones.end())
		Msg("! bone not found -((");
	else
		m_Bones.erase	(bit);

	BPIt bpit 			= BonePart(bone);
	RStringVec::iterator iit 	= (*bpit).bones.begin();
	RStringVec::iterator iit_e 	= (*bpit).bones.end();
	for( ;iit!=iit_e; ++iit)
	{
		if(*iit==bone->Name())
		{
			(*bpit).bones.erase(iit);
			break;
		}
	}


	bone_to_delete = bone;
	bone_to_delete_frame = EDevice->dwFrame;
	PrepareBones	();

	for (EditMeshIt _M=m_Meshes.begin(); _M!=m_Meshes.end(); _M++)
	{
		(*_M)->UnloadSVertices();
	}
}

BPIt CEditableObject::BonePart(CBone* B)
{
	BPIt it 		= FirstBonePart();
	BPIt it_e 		= LastBonePart();
	for( ;it!=it_e; ++it)
	{
		RStringVec::iterator iit 	= (*it).bones.begin();
		RStringVec::iterator iit_e 	= (*it).bones.end();
		for( ;iit!=iit_e; ++iit)
		{
			if(*iit==B->Name())
				return it;
		}
	}
	return it_e;
}

void CEditableObject::RenameBone(CBone* bone, const char* new_name)
{
	BPIt bpit = BonePart(bone);
	RStringVec::iterator iit = (*bpit).bones.begin();
	RStringVec::iterator iit_e = (*bpit).bones.end();

	for (; iit != iit_e; ++iit)
	{
		if (*iit == bone->Name())
		{
			*iit = new_name;
			break;
		}
	}

	for (BoneIt b_it = m_Bones.begin(); b_it != m_Bones.end(); ++b_it)
	{
		CBone* B = *b_it;
		if (B->ParentName() == bone->Name())
		{
			B->SetParentName(new_name);
		}
	}

	for (SMotionIt s_it = m_SMotions.begin(); s_it != m_SMotions.end(); ++s_it)
	{
		CSMotion* M = *s_it;
		for (BoneMotionIt bm_it = M->BoneMotions().begin(); bm_it != M->BoneMotions().end(); ++bm_it)
		{
			if (bm_it->name == bone->Name())
			{
				bm_it->name = new_name;
			}
		}
	}

	Modified();
}
