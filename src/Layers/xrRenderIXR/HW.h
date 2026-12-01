// HW.h: interface for the CHW class.
//
//////////////////////////////////////////////////////////////////////
#pragma once

#include "HWCaps.h"

#ifndef _MAYA_EXPORT
#include "stats_manager.h"
#endif

struct SDL_Window;


#define RDepth (GRHI->RenderDSV)
#define RSwapchainTarget (GRHI->SwapChainRTV)

#if defined(DEBUG_DRAW) && defined(IXR_WINDOWS)
#define RTarget (GRHI->RenderRTV)
#else
#define RTarget (GRHI->SwapChainRTV)
#endif