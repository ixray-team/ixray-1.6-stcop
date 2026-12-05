#include "stdafx.h"

#if !defined(IXR_WINDOWS)

void CRenderTarget::init_fsr()
{
}

bool CRenderTarget::phase_fsr()
{
	return false;
}

void CRenderTarget::init_dlss()
{
}

bool CRenderTarget::phase_dlss()
{
	return false;
}
#endif
