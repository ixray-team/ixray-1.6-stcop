#include "stdafx.h"
#include "dxUIShader.h"

void dxUIShader::Copy(IUIShader&_in)
{
	*this = *((dxUIShader*)&_in);
}

void dxUIShader::create(const char* sh, const char* tex)
{
	hShader.create(sh,tex);
}

void dxUIShader::destroy()
{
	hShader.destroy();
}

CTexture* dxUIShader::FindVideoTexture() const
{
	if (hShader._get() == nullptr)
		return nullptr;
	const ShaderElement* element = hShader->E[0]._get();
	if (element == nullptr)
		return nullptr;
	for (const ref_pass& pass : element->passes)
	{
		if (pass._get() == nullptr || pass->T._get() == nullptr)
			continue;
		for (const auto& [stage, texture] : *pass->T)
		{
			if (texture._get() != nullptr && texture->pTheora != nullptr)
				return texture._get();
		}
	}
	return nullptr;
}

bool dxUIShader::IsVideoPlaying()
{
	CTexture* texture = FindVideoTexture();
	return texture != nullptr && texture->video_IsPlaying();
}

void dxUIShader::SetVideoPaused(bool paused)
{
	if (CTexture* texture = FindVideoTexture(); texture != nullptr)
		texture->video_Pause(paused);
}
