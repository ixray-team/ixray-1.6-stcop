#pragma once

#include "../xrRender/r__dsgraph_types.h"
#include <memory>

class CRender;
class light;
class light_Package;

class SpotShadowRecording
{
public:
	struct TilePlayback
	{
		R_dsgraph::RecordedDrawGroups Groups;
		u32 DeferredMatrixTile = u32(-1);

		bool HasDeferredMatrix() const { return DeferredMatrixTile != u32(-1); }
	};
	using PagePlayback = xr_hash_map<const light*, TilePlayback>;

	SpotShadowRecording();
	~SpotShadowRecording();

	static void DescribePixelShader(ID3D11PixelShader& Shader, ID3D11ShaderReflection& Reflection);

	void Prepare(CRender& Renderer, const light_Package& Lights, int Mode, bool DetailsPrepared);
	bool IsLayoutReady() const;
	bool TryApplyLayout(xr_vector<light*>& Lights);
	const PagePlayback* TryExecute(u32 PageIndex);
	bool TryExecuteMatrix(const TilePlayback& Playback);
	bool TryExecuteDetails(const light& Light);

private:
	class Frame;
	struct FrameDeleter
	{
		void operator()(Frame* Value) const noexcept;
	};
	std::unique_ptr<Frame, FrameDeleter> Data;
};
