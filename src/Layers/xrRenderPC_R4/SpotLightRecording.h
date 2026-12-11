#pragma once

#include <memory>
#include <optional>
#include <span>

class CRender;
class light;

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

	bool Begin(CRender& Renderer, bool AllowDetails);
	std::optional<PagePlan> AddPage(CRender& Renderer, std::span<light* const> Page, u32 FirstMarker, std::span<light* const> Leading);
	void Submit();
	u32 TryExecute(CRender& Renderer, const PagePlan& Plan, std::span<light* const> Lights, std::span<light* const> Leading);
	std::span<const light* const> ReadyDetailLights(const PagePlan& Plan) const;
	void ExecuteDetails(const PagePlan& Plan);

private:
	class Frame;
	struct FrameDeleter
	{
		void operator()(Frame* Value) const noexcept;
	};
	std::unique_ptr<Frame, FrameDeleter> Data;
};
