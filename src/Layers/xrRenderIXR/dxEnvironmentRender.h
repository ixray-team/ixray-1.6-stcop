#ifndef dxEnvironmentRender_included
#define dxEnvironmentRender_included
#pragma once

#include "../../Include/xrRender/EnvironmentRender.h"

#include "blenders/Blender.h"
#include "../../xrEngine/EngineAPI.h"

class GfxCmdList;

class CBlender_skybox		: public IBlender  
{
public:
	explicit CBlender_skybox(const char* Shader = "sky") : Shader(Shader) {}

	virtual const char*		getComment() override { return "INTERNAL: combiner";	}
	virtual bool		canBeDetailed() override { return false;	}
	virtual bool		canBeLMAPped() override { return false;	}

	virtual void		Compile			(CBlender_Compile& C) override
	{
		C.r_Pass(Shader, Shader, false, true, false);

		C.r_dx10Texture("s_sky0", "$null");
		C.r_dx10Texture("s_sky1", "$null");


		C.PassSET_ZB(true, false);
		C.r_End ();
	}

private:
	const char* Shader;
};

class dxEnvDescriptorRender : public IEnvDescriptorRender
{
	friend class dxEnvDescriptorMixerRender;
public:
	virtual void OnDeviceCreate(CEnvDescriptor &owner) override;
	virtual void OnDeviceDestroy() override;

	virtual void Copy(IEnvDescriptorRender &_in) override;
private:
	ref_texture			sky_texture		;
	ref_texture			sky_texture_env	;
	ref_texture			clouds_texture	;
public:
	float AmbientLevel = 0.54f; // AmbientCubeLevel of sky_texture_env
	Fvector3 AmbientColour = { 0.54f, 0.54f, 0.54f }; // AmbientCubeColour of sky_texture_env
};

class dxEnvDescriptorMixerRender : public IEnvDescriptorMixerRender
{
public:
	virtual void Copy(IEnvDescriptorMixerRender &_in) override;

	virtual void Destroy() override;
	virtual void Clear() override;
	virtual void lerp(IEnvDescriptorRender *inA, IEnvDescriptorRender *inB) override;
//private:
public:
	STextureList		sky_r_textures;		
	STextureList		sky_r_textures_env;	
	STextureList		clouds_r_textures;	
};

class dxEnvironmentRender : public IEnvironmentRender
{
public:
	dxEnvironmentRender();
	virtual void Copy(IEnvironmentRender &_in) override;

	virtual void OnFrame(CEnvironment &env) override;
	// With the frames one behind the game: OnFrame for the frame that begins, in place of the game's frame's call
	static void Sync();
	// The sky's cubes under the names the passes read them by, for the frame that is drawn: the weather's or what stands
	// for them (ProceduralSky)
	static void AliasSky();
	virtual void OnLoad() override;
	virtual void OnUnload() override;
	virtual void RenderSky(CEnvironment &env) override;
	virtual void RenderClouds(CEnvironment &env) override;
	// The high clouds (CloudWisps), over the sky and behind those of r_clouds
	void RenderCloudWisps();
	// The clouds of r_clouds (CloudLayer), in place of the weather's
	void RenderCloudLayer();
	// The disc of the procedural sky's sun (ProceduralSky), over the sky and the clouds of r_clouds
	void RenderSunDisc();
	// What the clouds take of the sun, for the pass set last; nothing without them
	static void BindCloudTaken(GfxCmdList& Cmd);
	virtual void OnDeviceCreate() override;
	virtual void OnDeviceDestroy() override;
	virtual particles_systems::library_interface const& particles_systems_library	() override;

private:
	CBlender_skybox			m_b_skybox;

	CBlender_skybox			ProceduralBlender{ "sky_procedural" };
	ref_shader				ProceduralShader;

	ref_shader				sh_2sky;
	ref_geom				sh_2geom;

	ref_shader				clouds_sh;
	ref_geom				clouds_geom;
	ref_shader				CloudLayerShader;
	ref_shader				CloudWispsShader;
	ref_shader				SunDiscShader;

	ref_texture				tsky0,tsky1;
};

#endif	//	EnvironmentRender_included