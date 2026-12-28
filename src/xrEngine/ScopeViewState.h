#pragma once

class CScopeViewState final
{
public:
	bool Enabled = true;

	void SetSupported(bool Value)
	{
		Supported = Value;
		if (!Value)
		{
			FOV = 0.0f;
			HudFrame = NeverFrame;
			ViewProjectionFrame = NeverFrame;
		}
	}
	bool IsSupported() const { return Supported; }
	bool IsAvailable() const { return Enabled && Supported; }

	void RequestView(float ViewFOV, float Visibility, float ViewHudClip, u32 Frame)
	{
		FOV = ViewFOV;
		VisibilityFactor = Visibility;
		HudClip = ViewHudClip;
		RequestFrame = Frame;
	}

	bool IsViewRequested(u32 Frame) const { return IsAvailable() && FOV > 0.0f && VisibilityFactor > 0.0f && RequestFrame == Frame; }
	float GetFOV() const { return FOV; }
	float GetHudClip() const { return HudClip; }
	float GetBlur(u32 Frame) const { return IsViewRequested(Frame) ? VisibilityFactor : 0.0f; }

	void SetHudTransform(const Fmatrix& Transform, u32 Frame)
	{
		HudTransform = Transform;
		HudFrame = Frame;
	}

	const Fmatrix* GetHudTransform(u32 Frame) const { return IsViewRequested(Frame) && HudFrame == Frame ? &HudTransform : nullptr; }

	void PublishViewProjection(const Fmatrix& Transform, u32 Frame)
	{
		ViewProjection = Transform;
		ViewProjectionFrame = Frame;
	}

	const Fmatrix* GetViewProjection(u32 Frame) const { return IsViewRequested(Frame) && ViewProjectionFrame == Frame ? &ViewProjection : nullptr; }

private:
	static constexpr u32 NeverFrame = u32(-16);

	bool Supported = false;
	float FOV = 0.0f;
	float VisibilityFactor = 0.0f;
	float HudClip = 0.0f;
	u32 RequestFrame = NeverFrame;
	u32 HudFrame = NeverFrame;
	u32 ViewProjectionFrame = NeverFrame;
	Fmatrix HudTransform{};
	Fmatrix ViewProjection{};
};
