#include "stdafx.h"
#include "dxEnvironmentRender.h"

#include "dxRenderDeviceRender.h"
#include "r4.h"

#include "../../xrEngine/Environment.h"
#include "ResourceManager.h"
#include "ViewerFallbackTextures.h"

#include "../../xrEngine/xr_efflensflare.h"
#include "r__types.h"

namespace
{
	class CameraCenteredView
	{
	public:
		CameraCenteredView()
		{
			SavedView = RCache.xforms.m_v;
			SavedViewOld = RCache.xforms.m_v_old;

			Fmatrix View = SavedView;
			View.c.set(0.f, 0.f, 0.f);
			Fmatrix ViewOld = SavedViewOld;
			ViewOld.c.set(0.f, 0.f, 0.f);

			RCache.set_xform_view(View);
			RCache.set_xform_view_old(ViewOld);
		}

		~CameraCenteredView()
		{
			RCache.set_xform_view(SavedView);
			RCache.set_xform_view_old(SavedViewOld);
		}

		CameraCenteredView(const CameraCenteredView&) = delete;
		CameraCenteredView& operator=(const CameraCenteredView&) = delete;

	private:
		Fmatrix SavedView;
		Fmatrix SavedViewOld;
	};
}


//////////////////////////////////////////////////////////////////////////
// half box def
static	Fvector3	hbox_verts[24] =
{
	{-1.f,	-1.f,	-1.f}, {-1.f,	-1.01f,	-1.f},	// down
	{ 1.f,	-1.f,	-1.f}, { 1.f,	-1.01f,	-1.f},	// down
	{-1.f,	-1.f,	 1.f}, {-1.f,	-1.01f,	 1.f},	// down
	{ 1.f,	-1.f,	 1.f}, { 1.f,	-1.01f,	 1.f},	// down
	{-1.f,	 1.f,	-1.f}, {-1.f,	 1.f,	-1.f},
	{ 1.f,	 1.f,	-1.f}, { 1.f,	 1.f,	-1.f},
	{-1.f,	 1.f,	 1.f}, {-1.f,	 1.f,	 1.f},
	{ 1.f,	 1.f,	 1.f}, { 1.f,	 1.f,	 1.f},
	{-1.f,	 0.f,	-1.f}, {-1.f,	-1.f,	-1.f},	// half
	{ 1.f,	 0.f,	-1.f}, { 1.f,	-1.f,	-1.f},	// half
	{ 1.f,	 0.f,	 1.f}, { 1.f,	-1.f,	 1.f},	// half
	{-1.f,	 0.f,	 1.f}, {-1.f,	-1.f,	 1.f}	// half
};
static	u16			hbox_faces[20 * 3] =
{
	0,	 2,	 3,
	3,	 1,	 0,
	4,	 5,	 7,
	7,	 6,	 4,
	0,	 1,	 9,
	9,	 8,	 0,
	8,	 9,	 5,
	5,	 4,	 8,
	1,	 3,	10,
	10,	 9,	 1,
	9,	10,	 7,
	7,	 5,	 9,
	3,	 2,	11,
	11,	10,	 3,
	10,	11,	 6,
	6,	 7,	10,
	2,	 0,	 8,
	8,	11,	 2,
	11,	 8,	 4,
	4,	 6,	11
};

#pragma pack(push,1)
struct v_skybox {
	Fvector3	p;
	u32			color;
	Fvector3	uv[2];

	void		set(Fvector3& _p, u32 _c, Fvector3& _tc) {
		p = _p;
		color = _c;
		uv[0] = _tc;
		uv[1] = _tc;
	}
};
const	u32 v_skybox_fvf = D3DFVF_XYZ | D3DFVF_DIFFUSE | D3DFVF_TEX2 | D3DFVF_TEXCOORDSIZE3(0) | D3DFVF_TEXCOORDSIZE3(1);
struct v_clouds {
	Fvector3	p;
	u32			color;
	u32			intensity;
	void		set(Fvector3& _p, u32 _c, u32 _i) {
		p = _p;
		color = _c;
		intensity = _i;
	}
};
const	u32 v_clouds_fvf = D3DFVF_XYZ | D3DFVF_DIFFUSE | D3DFVF_SPECULAR;
#pragma pack(pop)

void dxEnvDescriptorRender::Copy(IEnvDescriptorRender& _in) {
	*this = *(dxEnvDescriptorRender*)&_in;
}

void dxEnvDescriptorMixerRender::Copy(IEnvDescriptorMixerRender& _in) {
	dxEnvDescriptorMixerRender* other = (dxEnvDescriptorMixerRender*)&_in;
	clouds_r_textures.assign(other->clouds_r_textures.begin(), other->clouds_r_textures.end());
	clouds_r_textures.dwReference++;

	sky_r_textures.assign(other->sky_r_textures.begin(), other->sky_r_textures.end());
	sky_r_textures.dwReference++;

	sky_r_textures_env.assign(other->sky_r_textures_env.begin(), other->sky_r_textures_env.end());
	sky_r_textures_env.dwReference++;
}

void dxEnvironmentRender::Copy(IEnvironmentRender& _in) {
	*this = *(dxEnvironmentRender*)&_in;
}

void CRender::set_fallback_sky(CEnvironment& env)
{
	if (!IsSecondaryScene || env.CurrentEnv == nullptr || env.CurrentEnv->m_pDescriptorMixer == nullptr)
		return;
	auto& mixer = *(dxEnvDescriptorMixerRender*)&*env.CurrentEnv->m_pDescriptorMixer;
	const auto usableCube = [](const ref_texture& texture)
	{
		if (texture == nullptr)
			return false;
		IRHISurface* surface = texture->surface_get();
		const bool usable = surface != nullptr && (surface->GetMiscFlags() & u32(ERHI_RESOURCE_MISC_FLAG::TEXTURECUBE)) != 0;
		_RELEASE(surface);
		return usable;
	};
	if (mixer.sky_r_textures.size() >= 2 && mixer.sky_r_textures_env.size() >= 2 &&
		usableCube(mixer.sky_r_textures[0].second) && usableCube(mixer.sky_r_textures[1].second) &&
		usableCube(mixer.sky_r_textures_env[0].second) && usableCube(mixer.sky_r_textures_env[1].second))
		return;

	ref_texture texture;
	constexpr const char* candidates[] =
	{
		"sky\\sky_13_cube",
		"sky\\sky_11_cube",
		"sky\\sky_9_cube",
		"sky\\sky_5_cube",
	};
	for (const char* candidate : candidates)
	{
		string_path path;
		if (FS.exist(path, _game_textures_, candidate, ".dds"))
		{
			texture.create(candidate);
			break;
		}
	}
	if (texture == nullptr)
	{
		texture.create("$memory$viewer_sky");
		ViewerFallbackTextures::EnsureSkyTexture();
	}
	mixer.sky_r_textures.clear();
	mixer.sky_r_textures.push_back(std::make_pair(0, texture));
	mixer.sky_r_textures.push_back(std::make_pair(1, texture));
	mixer.sky_r_textures_env.clear();
	mixer.sky_r_textures_env.push_back(std::make_pair(0, texture));
	mixer.sky_r_textures_env.push_back(std::make_pair(1, texture));
}

particles_systems::library_interface const& dxEnvironmentRender::particles_systems_library() {
	return	(RImplementation.PSLibrary);
}

void dxEnvDescriptorMixerRender::Destroy() {
	sky_r_textures.clear();
	sky_r_textures_env.clear();
	clouds_r_textures.clear();
}

void dxEnvDescriptorMixerRender::Clear() {
	std::pair<u32, ref_texture>	zero = std::make_pair(u32(0), ref_texture(nullptr));
	sky_r_textures.clear();
	sky_r_textures.push_back(zero);
	sky_r_textures.push_back(zero);
	sky_r_textures.push_back(zero);

	sky_r_textures_env.clear();
	sky_r_textures_env.push_back(zero);
	sky_r_textures_env.push_back(zero);
	sky_r_textures_env.push_back(zero);

	clouds_r_textures.clear();
	clouds_r_textures.push_back(zero);
	clouds_r_textures.push_back(zero);
	clouds_r_textures.push_back(zero);
}

void dxEnvDescriptorMixerRender::lerp(IEnvDescriptorRender* inA, IEnvDescriptorRender* inB) {
	dxEnvDescriptorRender* pA = (dxEnvDescriptorRender*)inA;
	dxEnvDescriptorRender* pB = (dxEnvDescriptorRender*)inB;

	sky_r_textures.clear();
	sky_r_textures.push_back(std::make_pair(0, pA->sky_texture));
	sky_r_textures.push_back(std::make_pair(1, pB->sky_texture));

	sky_r_textures_env.clear();

	sky_r_textures_env.push_back(std::make_pair(0, pA->sky_texture_env));
	sky_r_textures_env.push_back(std::make_pair(1, pB->sky_texture_env));

	clouds_r_textures.clear();
	clouds_r_textures.push_back(std::make_pair(0, pA->clouds_texture));
	clouds_r_textures.push_back(std::make_pair(1, pB->clouds_texture));
}

void dxEnvDescriptorRender::OnDeviceCreate(CEnvDescriptor& owner) {
	if (owner.sky_texture_name.size())
		sky_texture.create(owner.sky_texture_name.c_str());
	else
	{
		sky_texture.create("$memory$viewer_sky");
		ViewerFallbackTextures::EnsureSkyTexture();
	}

	if (owner.sky_texture_env_name.size())
		sky_texture_env.create(owner.sky_texture_env_name.c_str());
	else
	{
		sky_texture_env.create("$memory$viewer_sky");
		ViewerFallbackTextures::EnsureSkyTexture();
	}

	if (owner.clouds_texture_name.size())
		clouds_texture.create(owner.clouds_texture_name.c_str());
}

void dxEnvDescriptorRender::OnDeviceDestroy() 
{
	sky_texture.destroy();
	sky_texture_env.destroy();
	clouds_texture.destroy();
}

dxEnvironmentRender::dxEnvironmentRender() 
{
	tsky0 = DEV->_CreateTexture(RImplementation.scene_resource_name(r2_T_sky0).c_str());
	tsky1 = DEV->_CreateTexture(RImplementation.scene_resource_name(r2_T_sky1).c_str());
}

void dxEnvironmentRender::OnFrame(CEnvironment& env) {
	PROF_EVENT("EnvironmentRender::OnFrame");
	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*env.CurrentEnv->m_pDescriptorMixer;

	//. Setup skybox textures, somewhat ugly

	if (!mixRen.sky_r_textures.empty())
	{
		IRHISurface* E0 = mixRen.sky_r_textures[0].second->surface_get();
		tsky0->surface_set(E0);
		_RELEASE(E0);
	}

	if (mixRen.sky_r_textures.size() >= 2)
	{
		IRHISurface* E1 = mixRen.sky_r_textures[1].second->surface_get();
		tsky1->surface_set(E1);
		_RELEASE(E1);
	}
	// ******************** Environment params (setting)
	//	TODO: DX10: Implement environment parameters setting for DX10 (if necessary)
}

void dxEnvironmentRender::OnLoad()
{
}

void dxEnvironmentRender::OnUnload() 
{
}

void dxEnvironmentRender::RenderSky(CEnvironment& env) 
{
	PROF_EVENT("EnvironmentRender::RenderSky");

	if(env.bNeed_re_create_env)
	{
		OnDeviceDestroy();
		OnDeviceCreate();

		OnFrame(env);

		env.bNeed_re_create_env = false;
	}

	::Render->rmFar();

	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*env.CurrentEnv->m_pDescriptorMixer;

	if (sh_2geom._get() == nullptr || sh_2geom->vb == nullptr || sh_2geom->ib == nullptr || sh_2sky._get() == nullptr)
		OnDeviceCreate();

	// draw sky box
	static Fmatrix mSky = Fidentity;
	Fmatrix mSkyOld = mSky;

	mSky.rotateY(env.CurrentEnv->sky_rotation);

	u32 i_offset, v_offset;
	u32 C = color_rgba(iFloor(env.CurrentEnv->sky_color.x * 255.f), iFloor(env.CurrentEnv->sky_color.y * 255.f), iFloor(env.CurrentEnv->sky_color.z * 255.f), iFloor(env.CurrentEnv->weight * 255.f));

	// Fill index buffer
	u16* pib = RCache.Index.Lock(20 * 3, i_offset);
	CopyMemory(pib, hbox_faces, 20 * 3 * 2);
	RCache.Index.Unlock(20 * 3);

	// Fill vertex buffer
	v_skybox* pv = (v_skybox*)RCache.Vertex.Lock(12, sh_2geom->vb_stride, v_offset);

	for(u32 v = 0; v < 12; v++) 
	{
		pv[v].set(hbox_verts[v * 2], C, hbox_verts[v * 2 + 1]);
	}

	RCache.Vertex.Unlock(12, sh_2geom->vb_stride);

	// Render
	{
		CameraCenteredView View;

		RCache.set_xform_world(mSky);

		RCache.set_xform_world_old(mSkyOld);

		RCache.set_Geometry(sh_2geom);
		RCache.set_Shader(sh_2sky);

		RCache.set_Textures(&mixRen.sky_r_textures_env);
		RCache.set_Textures(&mixRen.sky_r_textures);

		RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, v_offset, 0, 12, i_offset, 20);
	}

	env.eff_LensFlare->Render(true, false, false);

	// Sun
	::Render->rmNormal();
}

void dxEnvironmentRender::RenderClouds(CEnvironment& env)
{
	PROF_EVENT("EnvironmentRender::RenderClouds");
	::Render->rmFar();

	Fmatrix mXFORM, mScale;
	mScale.scale(10, 0.4f, 10);
	mXFORM.rotateY(env.CurrentEnv->sky_rotation);
	mXFORM.mulB_43(mScale);

	Fvector wd0, wd1;
	Fvector4 wind_dir;
	wd0.setHP(PI_DIV_4, 0);
	wd1.setHP(PI_DIV_4 + PI_DIV_8, 0);
	wind_dir.set(wd0.x, wd0.z, wd1.x, wd1.z).mul(0.5f).add(0.5f).mul(255.f);
	u32 i_offset, v_offset;
	u32 C0 = color_rgba(iFloor(wind_dir.x), iFloor(wind_dir.y), iFloor(wind_dir.w), iFloor(wind_dir.z));
	u32 C1 = color_rgba(iFloor(env.CurrentEnv->clouds_color.x * 255.f), iFloor(env.CurrentEnv->clouds_color.y * 255.f), iFloor(env.CurrentEnv->clouds_color.z * 255.f), iFloor(env.CurrentEnv->clouds_color.w * 255.f));

	// Fill index buffer
	u16* pib = RCache.Index.Lock((u32)env.CloudsIndices.size(), i_offset);
	CopyMemory(pib, &env.CloudsIndices.front(), env.CloudsIndices.size() * sizeof(u16));
	RCache.Index.Unlock((u32)env.CloudsIndices.size());

	// Fill vertex buffer
	v_clouds* pv = (v_clouds*)RCache.Vertex.Lock((u32)env.CloudsVerts.size(), clouds_geom.stride(), v_offset);
	for(FvectorIt it = env.CloudsVerts.begin(); it != env.CloudsVerts.end(); it++, pv++) {
		pv->set(*it, C0, C1);
	}
	RCache.Vertex.Unlock((u32)env.CloudsVerts.size(), clouds_geom.stride());

	// Render
	CameraCenteredView View;

	RCache.set_xform_world(mXFORM);

	RCache.set_Geometry(clouds_geom);
	RCache.set_Shader(clouds_sh);
	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*env.CurrentEnv->m_pDescriptorMixer;
	RCache.set_Textures(&mixRen.clouds_r_textures);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, v_offset, 0, (u32)env.CloudsVerts.size(), i_offset, (u32)env.CloudsIndices.size() / 3);

	::Render->rmNormal();
}

void dxEnvironmentRender::OnDeviceCreate() {
	sh_2sky.create(&m_b_skybox, "skybox_2t");
	sh_2geom.create(v_skybox_fvf, RCache.Vertex.Buffer(), RCache.Index.Buffer());

	clouds_sh.create("clouds", "null");
	clouds_geom.create(v_clouds_fvf, RCache.Vertex.Buffer(), RCache.Index.Buffer());
}

void dxEnvironmentRender::OnDeviceDestroy() {
	tsky0->surface_set(nullptr);
	tsky1->surface_set(nullptr);

	sh_2sky.destroy();
	sh_2geom.destroy();
	clouds_sh.destroy();
	clouds_geom.destroy();
}