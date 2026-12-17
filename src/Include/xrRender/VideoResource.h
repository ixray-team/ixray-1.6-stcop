#pragma once

// Backend-agnostic texture/video resource used by world-space 3D UI.
// .ogm textures are decoded with Theora; other textures are drawn as a static quad.
class IVideoResource
{
public:
	virtual ~IVideoResource() = default;

	virtual bool Initialize(const char* shader, const char* texture) = 0;
	virtual void Play(bool looped, u32 startTime = 0xFFFFFFFF) = 0;
	virtual void Stop() = 0;
	virtual void Sync(u32 time) = 0;
	virtual void Reset() = 0;
	virtual bool IsPlaying() const = 0;
	virtual bool IsValid() const = 0;
	virtual u32 GetWidth() const = 0;
	virtual u32 GetHeight() const = 0;
	virtual void OnRender(const Fmatrix& world, const Fvector2& halfSize, u32 color) = 0;
};
