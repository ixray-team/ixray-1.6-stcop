#pragma once

struct ScreenEffectPass
{
	static constexpr u32 MaxParams = 12;

	shared_str Name;
	shared_str Shader;
	shared_str Textures;
	float Intensity = 0.f;
	float Pulse = 0.f;
	float Flash = 0.f;
	u32 ParamCount = 0;
	Fvector4 Params[MaxParams]{};
};

struct ScreenEffectParams
{
	static constexpr u32 MaxPasses = 8;

	ScreenEffectPass Passes[MaxPasses]{};
	u32 PassCount = 0;
};

extern ENGINE_API ScreenEffectParams g_ScreenEffects;
