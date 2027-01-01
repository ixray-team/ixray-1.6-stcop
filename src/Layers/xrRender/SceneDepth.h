#pragma once

namespace SceneDepth
{
	inline bool Reversed()
	{
#if defined(USE_DX11) && defined(RENDER) && RENDER == R_R4 && !defined(_EDITOR)
		return GRHI && GRHI->DevicePtr && GRHI->DevicePtr->ReversedSceneDepth;
#else
		return false;
#endif
	}

	// Match the viewport split in scene_depth.hlsli.
	constexpr float HudBoundary = 0.98f;

	inline float FarDepth()
	{
		return Reversed() ? 0.f : 1.f;
	}

	inline Fmatrix Projection(const Fmatrix& Camera)
	{
		Fmatrix Result = Camera;
		if (Reversed())
		{
			// Reverse clip Z before multiplying by view/world. Preserve the actual finite
			// camera planes, jitter and decal offsets without changing CPU frustum or HOM.
			Result._13 = Camera._14 - Camera._13;
			Result._23 = Camera._24 - Camera._23;
			Result._33 = Camera._34 - Camera._33;
			Result._43 = Camera._44 - Camera._43;
		}
		return Result;
	}
}
