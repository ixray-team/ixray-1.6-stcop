#pragma once

namespace LightTrackDetail
{
inline bool BuildLightTrace(const Fvector& source, const Fvector& sample, Fvector& origin, Fvector& direction, float& distance)
{
	origin = source;
	distance = direction.sub(sample, source).magnitude();
	if (!_valid(direction) || !_valid(distance) || distance <= EPS_L)
	{
		direction.set(0.f, 1.f, 0.f);
		distance = 0.f;
		return false;
	}
	direction.div(distance);
	origin.mad(direction, std::min(distance, 0.2f));
	return true;
}
} // namespace LightTrackDetail
