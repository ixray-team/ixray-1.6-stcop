#pragma once

struct SScopeLensRect
{
	Fvector2 Min;
	Fvector2 Max;
	Fvector2 Center;
	Fvector2 Aim;

	bool IsEmpty() const { return Max.x <= Min.x || Max.y <= Min.y; }
};

class CScopeLens final
{
public:
	void Capture(R_dsgraph::mapHUD_T& LensNodes);
	xr_optional<SScopeLensRect> Project() const;
	bool Depth(float& Result) const;
	bool ClipPlane(float Offset, Fplane& Plane) const;
	void Reset() { CaptureFrame = 0; }

private:
	Fbox Bounds{};
	u32 CaptureFrame = 0;
};
