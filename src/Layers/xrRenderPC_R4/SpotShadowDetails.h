#pragma once

#include <memory>

class CRender;

class SpotShadowDetails
{
public:
	struct View
	{
		D3D11_VIEWPORT Viewport;
		Fmatrix ViewProjection;
		Fvector Position;
		float RangeSquared;
	};

	struct DrawStats
	{
		u32 Calls = 0;
		u32 Vertices = 0;
		u32 Primitives = 0;
	};

	SpotShadowDetails();
	~SpotShadowDetails();

	bool Capture(CRender& Renderer);
	bool Record(ID3D11DeviceContext* Context, const View& Input, DrawStats& Stats);

private:
	class Frame;
	struct FrameDeleter
	{
		void operator()(Frame* Value) const noexcept;
	};
	std::unique_ptr<Frame, FrameDeleter> Data;
};
