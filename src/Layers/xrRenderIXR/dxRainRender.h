#pragma once

#include "../../Include/xrRender/RainRender.h"
#include "../../xrEngine/Rain.h"

class dxRainRender : public IRainRender
{
public:
	dxRainRender();
	~dxRainRender() override;
	void Copy(IRainRender& Source) override;
	void Render(CEffect_Rain& Owner) override;
	const Fsphere& GetDropBounds() const override;

	// What a frame draws of the rain, taken from the game's with the frame's collect, after the view's frustum is made
	// (the drops are culled by it); Draw reads nothing else
	static void Take(CEffect_Rain& Owner);
	static void Draw();

private:
	struct FrameState
	{
		xr_vector<CEffect_Rain::RainInstance> RainInstances;
		xr_vector<CEffect_Rain::ImpactInstance> ImpactInstances;
		Fvector RainColor;
		float RainLength, RainWidth, RainDropsOpacity;
	};

	void DrawState();

	static dxRainRender* Frame;
	FrameState State;
	ref_shader AirShader;
	ref_shader ImpactShader;
	ref_geom Geometry;
	Fsphere DropBounds;
};
