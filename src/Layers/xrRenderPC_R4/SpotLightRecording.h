#pragma once

#include <memory>
#include <optional>
#include <span>

class CRender;
class light;
namespace R_dsgraph { struct CameraStaticDraws; }

class SpotLightRecording
{
public:
	struct PagePlan
	{
		u32 Job;
		u32 ShadowOffset;
		u32 LeadingLights;
	};

	SpotLightRecording();
	~SpotLightRecording();

	static void DescribeShader(ID3D11DeviceChild& Shader, ID3D11ShaderReflection& Reflection);

	bool Begin(CRender& Renderer);
	std::optional<PagePlan> AddPage(CRender& Renderer, std::span<light* const> Page, u32 FirstMarker, std::span<light* const> Leading);
	void Submit();
	u32 TryExecute(CRender& Renderer, const PagePlan& Plan, std::span<light* const> Lights, std::span<light* const> Leading);

private:
	class Frame;
	struct FrameDeleter
	{
		void operator()(Frame* Value) const noexcept;
	};
	std::unique_ptr<Frame, FrameDeleter> Data;
};

class CameraStaticRecording
{
public:
	struct Range
	{
		u32 First;
		u32 End;
	};

	CameraStaticRecording();
	~CameraStaticRecording();
	void Prepare(const CRender& Renderer, const R_dsgraph::CameraStaticDraws& Draws);
	std::optional<Range> GetReadyRange(const CRender& Renderer, const R_dsgraph::CameraStaticDraws& Draws) const;
	void Execute(CRender& Renderer);

private:
	class Frame;
	std::unique_ptr<Frame> Data;
};
