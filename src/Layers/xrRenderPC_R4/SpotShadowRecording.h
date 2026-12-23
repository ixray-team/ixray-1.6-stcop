#pragma once

#include "../xrRender/r__dsgraph_types.h"
#include "StaticSceneCapture.h"
#include <memory>
#include <span>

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

	enum class Kind
	{
		Spot,
		Sun,
		Rain
	};

	explicit SpotShadowRecording(Kind Type = Kind::Spot);
	~SpotShadowRecording();

	static void DescribePixelShader(ID3D11PixelShader& Shader, ID3D11ShaderReflection& Reflection);

	void Prepare(CRender& Renderer, const light_Package& Lights, int Mode, bool DetailsPrepared);
	void PrepareDirectional(CRender& Renderer, std::span<SubspaceCapture::Graph* const> Graphs, u32 UpdateMask = u32(-1), u32 MatrixMask = 0);
	void TryExecuteDirectional(std::span<const R_dsgraph::RecordedDrawGroups*> Recorded);
	const R_dsgraph::RecordedDrawGroups* TryExecuteSunMatrix(u32 Cascade);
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
	using Recorder = std::unique_ptr<Frame, FrameDeleter>;
	Recorder Data;
	Recorder ExtraCascades[2];
	bool ParallelSun = false;
};
