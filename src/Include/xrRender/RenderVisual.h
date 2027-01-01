#ifndef	RenderVisual_included
#define	RenderVisual_included
#pragma once

class IKinematics;
class IKinematicsAnimated;
class IParticleCustom;
class ISoftBodyVisual;
struct vis_data;

class IRenderVisual
{
public:
	IRenderVisual() = default;
	virtual ~IRenderVisual() {;}

	virtual vis_data&	_BCL	getVisData() = 0;
	virtual u32					getType() = 0;

	bool IsIgnoreOptimize = false;


	virtual shared_str getDebugName() = 0;
	virtual shared_str getShaderName() { return shared_str(""); }
	virtual shared_str getTextureName() { return shared_str(""); }
	virtual shared_str getOrigShaderName() { return shared_str(""); }
	virtual shared_str getCompiledShaderName() { return getShaderName(); }
	virtual shared_str getOrigTextureName() { return shared_str(""); }

	virtual void set_shader(shared_str sh_name) { ; }
	virtual void set_texture(shared_str tex_name) { ; }
	virtual void set_texture_slots(const xr_vector<shared_str>& textures)
	{
		if (!textures.empty())
			set_texture(textures.front());
	}

	virtual void reload_shader() { ; }
	virtual void restore_shader() { ; }
	virtual void restore_texture() { ; }
	virtual bool IsShaderValid() const { return true; }
	virtual bool ApplyMaterial(shared_str shaderName, const xr_vector<shared_str>& textures)
	{
		set_shader(shaderName);
		set_texture_slots(textures);
		reload_shader();
		return IsShaderValid();
	}

	virtual	IKinematics*	_BCL	dcast_PKinematics			()				{ return 0;	}
	virtual	IKinematicsAnimated*	dcast_PKinematicsAnimated	()				{ return 0;	}
	virtual IParticleCustom*		dcast_ParticleCustom		()				{ return 0;	}
	virtual ISoftBodyVisual*		dcast_SoftBody				()				{ return nullptr; }
};

#endif	//	RenderVisual_included