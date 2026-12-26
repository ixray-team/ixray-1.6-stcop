#include "stdafx.h"
#include "ixr.h"
#include "dxEnvironmentRender.h"
#include "AmbientCubeLevel.h"

#include "dxRenderDeviceRender.h"

#include "../../xrEngine/Environment.h"
#include "ResourceManager.h"

#include "../../xrEngine/xr_efflensflare.h"
#include "dxLensFlareRender.h"
#include "r__types.h"
#include "ShaderBindings.h"

namespace
{
	class CameraCenteredView
	{
	public:
		CameraCenteredView(GfxCmdList& Cmd) : Cmd(Cmd), Saved(Cmd.GetView())
		{
			GfxView View = Saved;
			View.View.c.set(0.f, 0.f, 0.f);
			View.ViewOld.c.set(0.f, 0.f, 0.f);

			Cmd.SetView(View);
		}

		~CameraCenteredView()
		{
			Cmd.SetView(Saved);
		}

		CameraCenteredView(const CameraCenteredView&) = delete;
		CameraCenteredView& operator=(const CameraCenteredView&) = delete;

	private:
		GfxCmdList& Cmd;
		GfxView Saved;
	};
}


//////////////////////////////////////////////////////////////////////////
// half box def
static	Fvector3	hbox_verts[12] =
{
	{-1.f,	-1.f,	-1.f},	// down
	{ 1.f,	-1.f,	-1.f},	// down
	{-1.f,	-1.f,	 1.f},	// down
	{ 1.f,	-1.f,	 1.f},	// down
	{-1.f,	 1.f,	-1.f},
	{ 1.f,	 1.f,	-1.f},
	{-1.f,	 1.f,	 1.f},
	{ 1.f,	 1.f,	 1.f},
	{-1.f,	 0.f,	-1.f},	// half
	{ 1.f,	 0.f,	-1.f},	// half
	{ 1.f,	 0.f,	 1.f},	// half
	{-1.f,	 0.f,	 1.f}	// half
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
	sky_r_textures.push_back(std::make_pair(ShaderBindings::Texture("s_sky0"), pA->sky_texture));
	sky_r_textures.push_back(std::make_pair(ShaderBindings::Texture("s_sky1"), pB->sky_texture));

	sky_r_textures_env.clear();

	sky_r_textures_env.push_back(std::make_pair(0, pA->sky_texture_env));
	sky_r_textures_env.push_back(std::make_pair(1, pB->sky_texture_env));

	clouds_r_textures.clear();
	clouds_r_textures.push_back(std::make_pair(ShaderBindings::Texture("s_clouds0"), pA->clouds_texture));
	clouds_r_textures.push_back(std::make_pair(ShaderBindings::Texture("s_clouds1"), pB->clouds_texture));
}

void dxEnvDescriptorRender::OnDeviceCreate(CEnvDescriptor& owner) {
	if(owner.sky_texture_name.size())
		sky_texture.create(owner.sky_texture_name.c_str());

	if(owner.sky_texture_env_name.size())
	{
		sky_texture_env.create(owner.sky_texture_env_name.c_str());
		AmbientLevel = AmbientCubeLevel(owner.sky_texture_env_name.c_str());
		AmbientColour = AmbientCubeColour(owner.sky_texture_env_name.c_str());
	}

	if(owner.clouds_texture_name.size())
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
	tsky0 = DEV->_CreateTexture(r2_T_sky0);
	tsky1 = DEV->_CreateTexture(r2_T_sky1);
}

static bool IsSkySync = false;

void dxEnvironmentRender::Sync()
{
	if (g_pGamePersistent && g_pGamePersistent->pEnvironment && RFrame.HasEnv())
	{
		IsSkySync = true;
		g_pGamePersistent->pEnvironment->m_pRender->OnFrame(*g_pGamePersistent->pEnvironment);
		IsSkySync = false;
	}
}

void dxEnvironmentRender::OnFrame(CEnvironment& env) {
	// The game's frame calls this while the frame before is drawn with the textures it would swap
	if (RenderThread::IsPipelined() && g_AppInfo.IsPrimaryThread() && !IsSkySync)
	{
		return;
	}

	AliasSky();
}

void dxEnvironmentRender::AliasSky()
{
	PROF_EVENT("EnvironmentRender::AliasSky");

	if (!g_pGamePersistent || !g_pGamePersistent->pEnvironment || !RFrame.HasEnv() || !RImplementation.Target)
	{
		return;
	}

	dxEnvironmentRender& Own = *static_cast<dxEnvironmentRender*>(&*g_pGamePersistent->pEnvironment->m_pRender);
	CTexture* const StandIn = RImplementation.Sky.StandIn();
	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*RFrame.Env().m_pDescriptorMixer;

	// The two skies of the current blend and their ambient cubes, for every pass of either frame that names them. Nothing
	// stands for the ambient cubes: they are blurred, and what they light is as bright as the weather's hemi has it
	CTexture* const Aliases[2][2] = { { Own.tsky0._get(), Own.tsky1._get() }, { RImplementation.Target->t_envmap_0._get(), RImplementation.Target->t_envmap_1._get() } };
	STextureList* const Lists[2] = { &mixRen.sky_r_textures, &mixRen.sky_r_textures_env };

	for (u32 List = 0; List < 2; ++List)
	{
		for (u32 Index = 0; Index < 2 && Index < Lists[List]->size(); ++Index)
		{
			const ref_texture& Source = (*Lists[List])[Index].second;
			Aliases[List][Index]->Alias(StandIn && List == 0 ? StandIn : Source._get());
		}
	}
}

void dxEnvironmentRender::OnLoad()
{
}

void dxEnvironmentRender::OnUnload() 
{
}

namespace
{
// The sky's box in the frame's stream, its vertices one after another: the stream draws no index buffer
u32 StreamSkyBox(u32 Colour)
{
	u32 Offset = 0;
	DynamicGeometry& Stream = RImplementation.Dynamic;
	PackedVertex* Vertices = (PackedVertex*)Stream.Lock(20 * 3, EVertexFormat::Packed, Offset);

	for (u32 Index = 0; Index < 20 * 3; ++Index)
	{
		Vertices[Index] = { hbox_verts[hbox_faces[Index]], 0, 0, 0, Colour, 0 };
	}

	Stream.Unlock(20 * 3);
	return Offset;
}
} // namespace

void dxEnvironmentRender::RenderSky(CEnvironment& env) 
{
	PROF_EVENT("EnvironmentRender::RenderSky");
	GfxCmdList& Cmd = RImplementation.Imm();

	if(env.bNeed_re_create_env)
	{
		OnDeviceDestroy();
		OnDeviceCreate();

		OnFrame(env);

		env.bNeed_re_create_env = false;
	}

	::Render->rmFar();

	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*RFrame.Env().m_pDescriptorMixer;

	// draw sky box
	static Fmatrix mSky = Fidentity;
	Fmatrix mSkyOld = mSky;
	const ProceduralSky& Sky = RImplementation.Sky;
	const bool IsProcedural = Sky.IsActive() && ProceduralShader;

	mSky.rotateY(RFrame.Env().sky_rotation);

	u32 C = color_rgba(iFloor(RFrame.Env().sky_color.x * 255.f), iFloor(RFrame.Env().sky_color.y * 255.f), iFloor(RFrame.Env().sky_color.z * 255.f), iFloor(RFrame.Env().weight * 255.f));

	DynamicGeometry& Stream = RImplementation.Dynamic;
	const u32 v_offset = StreamSkyBox(C);

	const auto DrawBox = [&]()
	{
		CameraCenteredView View(Cmd);

		// The procedural sky's box stands as the world does: the weather's turn is in its shader
		IsProcedural ? Cmd.SetObjectTransform(Fidentity, Fidentity) : Cmd.SetObjectTransform(mSky, mSkyOld);

		Cmd.SetGeometry(sh_2geom);
		Cmd.SetPass(IsProcedural ? ProceduralShader : sh_2sky);

		Cmd.SetTextures(&mixRen.sky_r_textures);

		if (IsProcedural)
		{
			Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_sky_view"), Sky.View());
		}

		Stream.Draw(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 20 * 3, v_offset);
	};

	if (IsProcedural)
	{
		GPU_EVENT(SkyProcedural);
		DrawBox();
	}
	else
	{
		GPU_EVENT(SkyTextures);
		DrawBox();
	}

	{
		GPU_EVENT(SunSprite);
		dxLensFlareRender::Draw(true, false, false);
	}

	// Sun
	::Render->rmNormal();
}

void dxEnvironmentRender::RenderClouds(CEnvironment& env)
{
	GPU_EVENT(SkyClouds);
	GfxCmdList& Cmd = RImplementation.Imm();
	::Render->rmFar();

	Fmatrix mXFORM, mScale;
	mScale.scale(10, 0.4f, 10);
	mXFORM.rotateY(RFrame.Env().sky_rotation);
	mXFORM.mulB_43(mScale);

	Fvector wd0, wd1;
	Fvector4 wind_dir;
	wd0.setHP(PI_DIV_4, 0);
	wd1.setHP(PI_DIV_4 + PI_DIV_8, 0);
	wind_dir.set(wd0.x, wd0.z, wd1.x, wd1.z).mul(0.5f).add(0.5f).mul(255.f);
	u32 v_offset;
	u32 C0 = color_rgba(iFloor(wind_dir.x), iFloor(wind_dir.y), iFloor(wind_dir.w), iFloor(wind_dir.z));
	u32 C1 = color_rgba(iFloor(RFrame.Env().clouds_color.x * 255.f), iFloor(RFrame.Env().clouds_color.y * 255.f), iFloor(RFrame.Env().clouds_color.z * 255.f), iFloor(RFrame.Env().clouds_color.w * 255.f));

	// The triangles' vertices one after another: the stream draws no index buffer
	DynamicGeometry& Stream = RImplementation.Dynamic;
	const u32 Count = u32(env.CloudsIndices.size());
	PackedVertex* pv = (PackedVertex*)Stream.Lock(Count, EVertexFormat::Packed, v_offset);

	for (u32 Index = 0; Index < Count; ++Index)
	{
		pv[Index] = { env.CloudsVerts[env.CloudsIndices[Index]], 0, 0, 0, C0, C1 };
	}

	Stream.Unlock(Count);

	// Render
	CameraCenteredView View(Cmd);

	Cmd.SetObjectTransform(mXFORM);

	Cmd.SetGeometry(clouds_geom);
	Cmd.SetPass(clouds_sh);
	dxEnvDescriptorMixerRender& mixRen = *(dxEnvDescriptorMixerRender*)&*RFrame.Env().m_pDescriptorMixer;
	Cmd.SetTextures(&mixRen.clouds_r_textures);
	Stream.Draw(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, Count, v_offset);

	::Render->rmNormal();
}

void dxEnvironmentRender::RenderCloudWisps()
{
	const CloudWisps& Wisps = RImplementation.Wisps;

	if (!Wisps.IsActive() || !CloudWispsShader)
	{
		return;
	}

	GPU_EVENT(SkyCloudWisps);
	GfxCmdList& Cmd = RImplementation.Imm();
	::Render->rmFar();
	const u32 Offset = StreamSkyBox(0);

	{
		CameraCenteredView View(Cmd);
		Cmd.SetObjectTransform(Fidentity, Fidentity);
		Cmd.SetGeometry(sh_2geom);
		Cmd.SetPass(CloudWispsShader);
		Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_cloud_wisps"), Wisps.Picture());
		RImplementation.Dynamic.Draw(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 20 * 3, Offset);
	}

	::Render->rmNormal();
}

void dxEnvironmentRender::RenderCloudLayer()
{
	const CloudLayer& Clouds = RImplementation.Clouds;
	CTexture* const Older = Clouds.Dome(0);
	CTexture* const Newer = Clouds.Dome(1);

	if (!Older || !Newer || !CloudLayerShader)
	{
		return;
	}

	GPU_EVENT(SkyCloudLayer);
	GfxCmdList& Cmd = RImplementation.Imm();
	::Render->rmFar();
	const u32 Offset = StreamSkyBox(0);

	{
		CameraCenteredView View(Cmd);
		Cmd.SetObjectTransform(Fidentity, Fidentity);
		Cmd.SetGeometry(sh_2geom);
		Cmd.SetPass(CloudLayerShader);
		Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_cloud_dome0"), Older);
		Cmd.SetTexture(ERHI_SHADER_TYPE::PS, ShaderBindings::Texture("s_cloud_dome1"), Newer);
		RImplementation.Dynamic.Draw(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 20 * 3, Offset);
	}

	::Render->rmNormal();
}

void dxEnvironmentRender::RenderSunDisc()
{
	const ProceduralSky& Sky = RImplementation.Sky;

	if (!Sky.HasDisc() || !SunDiscShader)
	{
		return;
	}

	GPU_EVENT(SunDisc);
	GfxCmdList& Cmd = RImplementation.Imm();
	::Render->rmFar();

	// A square across the way to the sun, wide enough for the clouds' glow round it if there are any
	const Fvector3 Way = { Sky.Sun.x, Sky.Sun.y, Sky.Sun.z };
	const float Half = RImplementation.Clouds.Taken(1) ? std::max(Sky.DiscLow.w, Sky.DiscHigh.w * 1.2f) : Sky.DiscHigh.w * 1.2f;
	Fvector3 Right = { Way.z, 0.0f, -Way.x };

	if (Right.square_magnitude() < 1e-6f)
	{
		Right.set(1.0f, 0.0f, 0.0f);
	}

	Right.normalize();
	Fvector3 Up;
	Up.crossproduct(Way, Right);
	static constexpr float Corners[6][2] = { { -1.0f, -1.0f }, { -1.0f, 1.0f }, { 1.0f, 1.0f }, { -1.0f, -1.0f }, { 1.0f, 1.0f }, { 1.0f, -1.0f } };
	u32 Offset = 0;
	DynamicGeometry& Stream = RImplementation.Dynamic;
	PackedVertex* Vertices = (PackedVertex*)Stream.Lock(u32(std::size(Corners)), EVertexFormat::Packed, Offset);

	for (u32 Index = 0; Index < std::size(Corners); ++Index)
	{
		Fvector3 At = Way;
		At.mad(Right, Corners[Index][0] * Half);
		At.mad(Up, Corners[Index][1] * Half);
		Vertices[Index] = { At, 0, 0, 0, 0, 0 };
	}

	Stream.Unlock(u32(std::size(Corners)));

	{
		CameraCenteredView View(Cmd);
		Cmd.SetObjectTransform(Fidentity, Fidentity);
		Cmd.SetGeometry(sh_2geom);
		Cmd.SetPass(SunDiscShader);
		BindCloudTaken(Cmd);
		Stream.Draw(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, u32(std::size(Corners)), Offset);
	}

	::Render->rmNormal();
}

void dxEnvironmentRender::BindCloudTaken(GfxCmdList& Cmd)
{
	CTexture* const Maps[2] = { RImplementation.Clouds.Taken(0), RImplementation.Clouds.Taken(1) };
	const u32 Slots[2] = { ShaderBindings::Texture("s_cloud_taken0"), ShaderBindings::Texture("s_cloud_taken1") };

	for (u32 Index = 0; Index < 2; ++Index)
	{
		Maps[Index] ? Cmd.SetTexture(ERHI_SHADER_TYPE::PS, Slots[Index], Maps[Index]) : Cmd.SetResource(ERHI_SHADER_TYPE::PS, Slots[Index]);
	}
}

void dxEnvironmentRender::OnDeviceCreate() {
	sh_2sky.create(&m_b_skybox, "skybox_2t");
	ProceduralShader.create(&ProceduralBlender, "skybox_procedural");
	sh_2geom.create(EGeomSource::Ring);

	clouds_sh.create("clouds", "null");
	clouds_geom.create(EGeomSource::Ring);
	CloudLayerShader.create("cloud_sky", "null");
	CloudWispsShader.create("cloud_wisps", "null");
	SunDiscShader.create("sun_disc", "null");
}

void dxEnvironmentRender::OnDeviceDestroy() {
	tsky0->surface_set(nullptr);
	tsky1->surface_set(nullptr);

	sh_2sky.destroy();
	ProceduralShader.destroy();
	sh_2geom.destroy();
	clouds_sh.destroy();
	clouds_geom.destroy();
	CloudLayerShader.destroy();
	CloudWispsShader.destroy();
	SunDiscShader.destroy();
}