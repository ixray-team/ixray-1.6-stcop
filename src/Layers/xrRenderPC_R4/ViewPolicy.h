#pragma once

struct SViewPolicy
{
	bool DrawsHud = true;
	bool AdvancesFrameState = true;
	bool UsesOcclusionCulling = true;
	bool AllowsSceneSplit = true;
	bool DrawsScreenSpaceReflections = true;
	bool DrawsPuddles = true;
	bool AppliesPostProcess = true;
	bool DrawsRainWetness = true;
	bool DrawsWinterMask = true;
	bool DrawsShadowedLights = true;
	bool DrawsVolumetric = true;
};

namespace ViewPolicies
{
	inline constexpr SViewPolicy Main{};

	inline constexpr SViewPolicy Lens{
		.DrawsHud = false,
		.AdvancesFrameState = false,
		.UsesOcclusionCulling = false,
		.AllowsSceneSplit = false,
		.DrawsScreenSpaceReflections = false,
		.DrawsPuddles = false,
		.AppliesPostProcess = false,
		.DrawsRainWetness = false,
		.DrawsWinterMask = false,
		.DrawsShadowedLights = false,
		.DrawsVolumetric = false,
	};
}
