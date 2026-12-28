#ifndef LIGHT_VOLUME_HLSLI
#define LIGHT_VOLUME_HLSLI

// HUD pixels are tested against the light volume at the near plane, where the cone of a headlamp is still narrow:
// its edge cut the hands with a straight line. The cone of a spotlight held at the eye starts farther behind it.
float4 LightVolumePosition(float4 P)
{
	const float EyeDistance = 1.0f;
	const float PullBack = 0.6f;

	float3 Origin = mul(m_WV, float4(0.0f, 0.0f, 0.0f, 1.0f)).xyz;
	float3 Axis = mul(m_WV, float4(0.0f, 0.0f, 1.0f, 0.0f)).xyz;
	float Range = max(length(Axis), 1e-3f);
	float Width = length(mul(m_WV, float4(1.0f, 0.0f, 0.0f, 0.0f)).xyz);

	bool IsSpot = abs(Width / Range - 1.0f) > 1e-3f; // point lights and their parts are scaled uniformly
	bool IsAtEye = length(Origin) < EyeDistance && Origin.z < 0.2f && Axis.z > 0.5f * Range;
	if (IsSpot && IsAtEye)
	{
		P.z -= PullBack / Range;
	}
	return P;
}

#endif
