#pragma once

#include <optional>

struct SScopeLensRect
{
	Fvector2 Min;
	Fvector2 Max;
	Fvector2 Center;

	bool IsEmpty() const { return Max.x <= Min.x || Max.y <= Min.y; }
};

class CScopeLens final
{
public:
	void Capture(R_dsgraph::mapHUD_T& LensNodes);
	std::optional<SScopeLensRect> Project() const;
	std::optional<float> Depth() const;
	void Reset() { CaptureFrame = 0; }

private:
	Fbox Bounds{};
	u32 CaptureFrame = 0;
};
