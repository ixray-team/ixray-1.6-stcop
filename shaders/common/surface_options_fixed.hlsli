/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Shaders
***************************************************************************************
* Anyone may use, copy, modify and distribute this shader file, changed or
* unchanged, as part of the IX-Ray engine, its games and their modifications.
* It may not be sold on its own.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of this file.
**************************************************************************************/
// The settings of surface_options.hlsli as the defines say, for a pass that is compiled for each of them
#ifndef SURFACE_OPTIONS_FIXED
#ifdef USE_SURFACE_DYNAMIC
#define SURFACE_FIXED_DYNAMIC SURFACE_OPTION_DYNAMIC
#else
#define SURFACE_FIXED_DYNAMIC 0u
#endif
#ifdef SURFACE_SINGLE_CASCADE
#define SURFACE_FIXED_SINGLE_CASCADE SURFACE_OPTION_SINGLE_CASCADE
#else
#define SURFACE_FIXED_SINGLE_CASCADE 0u
#endif
#define SURFACE_OPTIONS_FIXED (SURFACE_FIXED_DYNAMIC | SURFACE_FIXED_SINGLE_CASCADE)
#endif
