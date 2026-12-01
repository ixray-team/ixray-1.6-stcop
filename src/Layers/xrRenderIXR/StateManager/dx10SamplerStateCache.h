#pragma once
#include "../RenderAPI.h"

class RENDER_API dx10SamplerStateCache
{
public:
	void Create();
	void Destroy();
	void SetMaxAnisotropy(u32 MaxAniso);
	void SetMipLodBias(float Bias);
	const RHISampleDesc& GetDesc(u32 Register) const { return Descs[Register]; }

private:
	void Describe();

	RHISampleDesc Descs[16] = {};
	u32 MaxAnisotropy = 1;
	bool IsCreated = false;
	float MipLodBias = 0.0f;
};

extern RENDER_API dx10SamplerStateCache SSManager;
