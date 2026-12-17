#pragma once

namespace ProgressiveGeometry
{
// Built once before the parallel conversion of static visuals.
class SplitPositions
{
	xr_hash_map<u64, u32> Owners;

public:
	void Collect();
	bool IsShared(const Fvector& Position) const;
};
} // namespace ProgressiveGeometry
