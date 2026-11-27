#pragma once

#include "blender_actor_state_fx.h"
#include "../../xrEngine/ScreenEffectParams.h"

class CActorStateFxShaders
{
public:
	const ref_shader* Get(const ScreenEffectPass& Pass)
	{
		for (const Entry& Cached : Entries)
		{
			if (Cached.Name == Pass.Name)
			{
				return Cached.Valid ? &Cached.Shader : nullptr;
			}
		}

		Entry& Created = Entries.emplace_back();
		Created.Name = Pass.Name;

		string_path FileName;
		string_path Path;
		xr_strconcat(FileName, Pass.Shader.c_str(), ".ps.hlsl");
		if (!FS.exist(Path, "$game_shaders$", ::Render->getShaderPath(), FileName))
		{
			Msg("! [ActorStateEffects] Shader [%s%s] for pass [%s] is missing, the pass is disabled", ::Render->getShaderPath(), FileName, Pass.Name.c_str());
			return nullptr;
		}

		CBlender_ActorStateFx Blender(Pass.Shader.c_str(), Pass.Textures.c_str());
		Created.Shader.create(&Blender);
		Created.Valid = Created.Shader._get() && Created.Shader->E[0]._get();
		return Created.Valid ? &Created.Shader : nullptr;
	}

	static void SetConstants(const ScreenEffectPass& Pass, u32 PassIndex)
	{
		RCache.set_c("actor_fx", Pass.Intensity, float(PassIndex), Pass.Pulse, Pass.Flash);

		const u32 ParamCount = std::min(Pass.ParamCount, ScreenEffectPass::MaxParams);
		for (u32 ParamIndex = 0; ParamIndex < ParamCount; ++ParamIndex)
		{
			RCache.set_ca("actor_fx_params", ParamIndex, Pass.Params[ParamIndex]);
		}
	}

private:
	struct Entry
	{
		shared_str Name;
		ref_shader Shader;
		bool Valid = false;
	};

	xr_vector<Entry> Entries;
};
