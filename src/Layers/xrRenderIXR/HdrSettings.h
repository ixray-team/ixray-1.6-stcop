#pragma once

struct HdrLocalSettings
{
	float Shadows = 1.0f;
	float Highlights = 1.0f;
	float Detail = 1.12f;
	float Blend = 0.493696988f;

	bool Active() const
	{
		return Shadows != 1.0f || Highlights != 1.0f || Detail != 1.0f;
	}
};

// Parameters of the SDR LUT, independent of the exposure and grading histories.
struct HdrToneSettings
{
	float Gamma = 2.4f;
	float Surround = 0.9811f;
	float Black = 0.02f;
	float White = 48.0f;
	float Glow = 1.0f;
	float Red = 1.0f;
	float Gamut = 1.0f;
	float Luma = 0.0f;
	float RenderSaturation = 0.96f;
	float OutputSaturation = 0.9296875f;
	float Mid = 4.79999828f;
	float HighSlope = 0.04f;

	bool operator==(const HdrToneSettings&) const = default;
};
