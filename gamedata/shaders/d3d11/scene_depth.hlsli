#ifndef IXR_SCENE_DEPTH_H
#define IXR_SCENE_DEPTH_H

// Raw s_position values include the viewport transform. Keep the world and
// HUD ranges in sync with SceneDepth.h and CRender::rmNear/rmNormal.
#ifdef IXR_REVERSED_Z
static const float SceneFarDepth = 0.0f;
static const float SceneHudBoundary = 0.98f;
#else
static const float SceneFarDepth = 1.0f;
static const float SceneHudBoundary = 0.02f;
#endif

static const float SceneNearDepth = 1.0f - SceneFarDepth;

bool SceneIsSky(float Depth)
{
#ifdef IXR_REVERSED_Z
	// A small positive depth can still be distant geometry.
	return Depth == SceneFarDepth;
#else
	return Depth > 0.9999f;
#endif
}

bool SceneCloser(float A, float B)
{
#ifdef IXR_REVERSED_Z
	return A > B;
#else
	return A < B;
#endif
}

bool SceneIsHud(float Depth)
{
	return SceneCloser(Depth, SceneHudBoundary);
}

float WorldProjectionDepth(float Depth)
{
#ifdef IXR_REVERSED_Z
	return saturate(Depth / SceneHudBoundary);
#else
	return Depth;
#endif
}

float WorldViewportDepth(float Depth)
{
#ifdef IXR_REVERSED_Z
	return Depth * SceneHudBoundary;
#else
	return Depth;
#endif
}

float HudProjectionDepth(float Depth)
{
#ifdef IXR_REVERSED_Z
	return saturate((Depth - SceneHudBoundary) / (1.0f - SceneHudBoundary));
#else
	return Depth * 50.0f;
#endif
}

float HudViewportDepth(float Depth)
{
#ifdef IXR_REVERSED_Z
	return mad(Depth, 1.0f - SceneHudBoundary, SceneHudBoundary);
#else
	return Depth * SceneHudBoundary;
#endif
}

// The R16F depth history always stores zero at the far plane.
// This transform is its own inverse.
float SceneHistoryDepth(float Depth)
{
#ifdef IXR_REVERSED_Z
	return Depth;
#else
	return 1.0f - Depth;
#endif
}

#endif
