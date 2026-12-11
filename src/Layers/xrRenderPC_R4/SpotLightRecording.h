#pragma once

#include <memory>
#include <optional>
#include <span>

class CRender;
class light;

class SpotLightRecording
{
public:
	SpotLightRecording();
	~SpotLightRecording();

	static void DescribeShader(ID3D11DeviceChild& Shader, ID3D11ShaderReflection& Reflection);

	std::optional<u32> Prepare(CRender& Renderer, std::span<light* const> Page, u32 FirstMarker);
	u32 TryExecute(CRender& Renderer, std::span<light* const> Lights);

private:
	class Frame;
	struct FrameDeleter
	{
		void operator()(Frame* Value) const noexcept;
	};
	std::unique_ptr<Frame, FrameDeleter> Data;
};
