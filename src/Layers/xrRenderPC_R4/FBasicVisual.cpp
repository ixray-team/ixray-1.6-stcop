// dxRender_Visual.cpp: implementation of the dxRender_Visual class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"


#include "../../xrEngine/Render.h"
#include "../../xrCore/SharedMaterialLibrary.h"

#include "FBasicVisual.h"
#include "../../xrEngine/Fmesh.h"
#include "SkeletonX.h"
#include "Shader.h"
//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

shared_str dxRender_Visual::getCompiledShaderName()
{
	if (shader_name.size() != 0)
		return shader_name;
	if (shader && shader->src_shader.size() != 0)
		return shader->src_shader;
	return orig_shader_name;
}

IRender_Mesh::~IRender_Mesh()		
{ 
	_RELEASE(p_rm_Vertices); 
	_RELEASE(p_rm_Indices);		
}

dxRender_Visual::dxRender_Visual		()
{
	Type				= 0;
	shader				= nullptr;
	vis.clear			();
}

dxRender_Visual::~dxRender_Visual		()
{
	if (IsSpotShadowCacheReferenced.load(std::memory_order_relaxed) && RImplementation.Target)
	{
		// ModelPool defers destruction until rendering ends. Clear snapshots at the next light boundary.
		RImplementation.Target->InvalidateSpotShadowCache();
	}
}

void dxRender_Visual::Release		()
{
	if (IsSpotShadowCacheReferenced.load(std::memory_order_relaxed) && RImplementation.Target)
	{
		RImplementation.Target->InvalidateSpotShadowCache();
	}
}

//CStatTimer						tscreate;

void dxRender_Visual::Load		(const char* N, IReader *data, u32 )
{
	dbg_name = N;

	// header
	VERIFY		(data);
	ogf_header	hdr;
	if (data->r_chunk_safe(OGF_HEADER,&hdr,sizeof(hdr)))
	{
		R_ASSERT2			(hdr.format_version==xrOGF_FormatVersion, "Invalid visual version");
		Type				= hdr.type;
		//if (hdr.shader_id)	shader	= ::Render->getShader	(hdr.shader_id);
		if (hdr.shader_id)
		{
			shader	= RImplementation.getShader	(hdr.shader_id);
		}
		vis.box.set			(hdr.bb.min,hdr.bb.max	);
		vis.sphere.set		(hdr.bs.c,	hdr.bs.r	);
	} else {
		FATAL				("Invalid visual");
	}

	// Shader
	bool SharedMat = false;
	if (data->find_chunk(OGF_SHARED_MATERIAL_SETTINGS))
	{
		SharedMat = data->r_u8();
	}
	if (SharedMat)
	{
		string128 Name;
		data->r_stringZ(Name, sizeof(Name));
		auto MatData = CSharedMaterialLibrary::Instance().GetData(Name);
		xr_string ShaderDescr = MatData->m_ShaderName.c_str();
		auto ShaderEndPos = ShaderDescr.size();
		ShaderDescr.append("/");
		ShaderDescr.append(MatData->m_Texture.c_str());
		xr_stack_string512 lmap_tex;
		data->r_stringZ(lmap_tex.data(), lmap_tex.Length);
		ShaderDescr.append(lmap_tex.c_str());
		shader = RImplementation.getShaderShared(ShaderDescr.c_str());
		ShaderDescr[ShaderEndPos] = '\0';
		
		shader.create(ShaderDescr.c_str(),ShaderDescr.c_str()+ShaderEndPos+1);
	}
	else if (data->find_chunk(OGF_TEXTURE)) {
		string256		fnT,fnS;
		data->r_stringZ	(fnT,sizeof(fnT));
		data->r_stringZ	(fnS,sizeof(fnS));

		texture_name = fnT;
		orig_texture_name = fnT;

		shader_name = fnS;
		orig_shader_name = fnS;

		{
			PROF_EVENT("dxRender_Visual::Load: shader");
			shader.create(fnS, fnT);
		}
	}

    // desc
    if (Device.IsEditorMode() && data->find_chunk(OGF_S_DESC))
    {
	    desc.Load(*data);
    }
}

ICF int RenderMode_to_SkinningMode(const CSkeletonX& Mesh)
{
	if (Mesh.RenderMode == CSkeletonX::RM_SKINNING_SOFT)
	{
		return -1;
	}
	return (int(Mesh.RenderMode) - 1) | (Mesh.TireSkinning ? CKinematics::TireSkinningFlag : 0);
}

void dxRender_Visual::set_texture(shared_str tex_name)
{
	texture_name = tex_name;
	TextureSlots.assign(1, tex_name);
}

void dxRender_Visual::set_texture_slots(const xr_vector<shared_str>& textures)
{
	TextureSlots = textures;
	texture_name = TextureSlots.empty() ? shared_str() : TextureSlots.front();
}

bool dxRender_Visual::ApplyMaterial(shared_str shaderName, const xr_vector<shared_str>& textures)
{
	const shared_str previousTexture = texture_name;
	const xr_vector<shared_str> previousSlots = TextureSlots;
	set_texture_slots(textures);
	ref_shader compiled = CompileSurfaceShader(shaderName);
	if (compiled._get() == nullptr || !IsShaderCompatible(compiled))
	{
		if (compiled._get() != nullptr)
			Msg("! visual [%s]: shader [%s] is incompatible with the model vertex layout", dbg_name.c_str(), shaderName.c_str());
		texture_name = previousTexture;
		TextureSlots = previousSlots;
		return false;
	}
	UseSurfaceShader(shaderName, compiled);
	return true;
}

static void ApplySkinningMode(dxRender_Visual* Visual)
{
	if (CSkeletonX* Skeleton = smart_cast<CSkeletonX*>(Visual))
	{
		Engine.External.SetSkinningMode(RenderMode_to_SkinningMode(*Skeleton));
	}
	else if (Visual->dcast_SoftBody())
	{
		// Vertex layout of models without bones.
		Engine.External.SetSkinningMode(0);
	}
}

ref_shader dxRender_Visual::CompileSurfaceShader(const shared_str& Name)
{
	const int OldMode = Engine.External.GetSkinningMode();
	ApplySkinningMode(this);
	ref_shader Compiled;
	xr_string textureList;
	if (!TextureSlots.empty())
	{
		for (const shared_str& texture : TextureSlots)
		{
			if (!textureList.empty())
				textureList += ',';
			textureList += texture.c_str();
		}
	}
	Compiled.create(*Name, TextureSlots.empty() ? texture_name.c_str() : textureList.c_str());
	Engine.External.SetSkinningMode(OldMode);
	return Compiled;
}

void dxRender_Visual::UseSurfaceShader(const shared_str& Name, const ref_shader& Compiled)
{
	shader_name = Name;
	shader = Compiled;
	if (IsSpotShadowCacheReferenced.load(std::memory_order_relaxed) && RImplementation.Target)
	{
		RImplementation.Target->InvalidateSpotShadowCache();
	}
}

void dxRender_Visual::reload_shader()
{
	UseSurfaceShader(shader_name, CompileSurfaceShader(shader_name));
}

void dxRender_Visual::restore_shader()
{
	int old_mode = Engine.External.GetSkinningMode();
	ApplySkinningMode(this);
	const char* ShaderName = orig_shader_name.size() != 0 ? *orig_shader_name : shader_name.size() != 0 ? *shader_name : dcast_PKinematics() != nullptr ? "deffer_model" : "def_shaders\\def_vertex";
	const char* TextureName = texture_name.size() != 0 ? *texture_name : orig_texture_name.size() != 0 ? *orig_texture_name : "ed\\ed_not_existing_texture";
	shader.create(ShaderName, TextureName);
	shader_name = ShaderName;
	texture_name = TextureName;
	TextureSlots.assign(1, shared_str(TextureName));
	Engine.External.SetSkinningMode(old_mode);
	if (IsSpotShadowCacheReferenced.load(std::memory_order_relaxed) && RImplementation.Target)
	{
		RImplementation.Target->InvalidateSpotShadowCache();
	}
}
void dxRender_Visual::restore_texture()
{
	int old_mode = Engine.External.GetSkinningMode();
	ApplySkinningMode(this);
	const char* ShaderName = shader_name.size() != 0 ? *shader_name : orig_shader_name.size() != 0 ? *orig_shader_name : dcast_PKinematics() != nullptr ? "deffer_model" : "def_shaders\\def_vertex";
	const char* TextureName = orig_texture_name.size() != 0 ? *orig_texture_name : texture_name.size() != 0 ? *texture_name : "ed\\ed_not_existing_texture";
	shader.create(ShaderName, TextureName);
	shader_name = ShaderName;
	texture_name = TextureName;
	TextureSlots.assign(1, shared_str(TextureName));
	Engine.External.SetSkinningMode(old_mode);
	if (IsSpotShadowCacheReferenced.load(std::memory_order_relaxed) && RImplementation.Target)
	{
		RImplementation.Target->InvalidateSpotShadowCache();
	}
}

#define PCOPY(a)	a = pFrom->a
void	dxRender_Visual::Copy(dxRender_Visual *pFrom)
{
	PCOPY(Type);
	PCOPY(orig_texture_name);
	PCOPY(texture_name);
	PCOPY(TextureSlots);
	PCOPY(orig_shader_name);
	PCOPY(shader_name);
	PCOPY(shader);
	PCOPY(vis);
	PCOPY(desc);
	PCOPY(dbg_name);
}
