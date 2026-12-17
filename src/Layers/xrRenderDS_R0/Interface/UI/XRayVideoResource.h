#pragma once

#include "../../../../Include/xrRender/VideoResource.h"

class CDS0_VideoResource : public IVideoResource
{
public:
	CDS0_VideoResource();
	virtual ~CDS0_VideoResource() override;

	virtual bool Initialize(const char* shader, const char* texture) override;
	virtual void Play(bool looped, u32 startTime = 0xFFFFFFFF) override;
	virtual void Stop() override;
	virtual void Sync(u32 time) override;
	virtual void Reset() override;
	virtual bool IsPlaying() const override;
	virtual bool IsValid() const override;
	virtual u32 GetWidth() const override;
	virtual u32 GetHeight() const override;
	virtual void OnRender(const Fmatrix& world, const Fvector2& halfSize, u32 color) override;
};
