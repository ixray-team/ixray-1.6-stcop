#include "stdafx.h"
#include "ColorMapManager.h"

#include "dxRenderDeviceRender.h"


ColorMapManager::ColorMapManager(const char* First, const char* Second)
{
	m_CMap[0]	= dxRenderDeviceRender::Instance().Resources->_CreateTexture(First);
	m_CMap[1]	= dxRenderDeviceRender::Instance().Resources->_CreateTexture(Second);
}

void ColorMapManager::SetTextures(const shared_str &tex0, const shared_str &tex1)
{ 
	UpdateTexture(tex0, 0); 
	UpdateTexture(tex1, 1);
}


void ColorMapManager::UpdateTexture(const shared_str &strTexName, int iTex)
{
	if ( strTexName==m_strCMap[iTex] ) return;

	m_strCMap[iTex] = strTexName;
	// The frame in flight binds the map this replaces
	RenderThread::WaitIdle();

	ref_texture Map;

	if (strTexName.size())
	{
		ref_texture& Known = m_TexCache[strTexName];

		if (!Known)
		{
			Known.create(strTexName.c_str());
		}

		Map = Known;
	}

	m_CMap[iTex]->Alias(Map._get());
}
