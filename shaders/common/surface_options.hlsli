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
// The settings of the surfaces that are read as a shader runs: a change of one compiles nothing. The passes that shade
// the screen take them as defines (surface_options_fixed.hlsli): they are few, and each is compiled for its settings
// alone. Low shading quality has none of them. How the sun's shadow is filtered and the clouds' shadow stay defines
// (SURFACE_SHADOW_QUALITY, USE_SURFACE_SUNMASK): all the filters in one shader cost it 8 to 16 registers
#ifndef SURFACE_OPTIONS_HLSLI
#define SURFACE_OPTIONS_HLSLI

#define SURFACE_OPTION_DYNAMIC 1u           // nothing of the lightmaps: the sun wherever no cascade hides it
#define SURFACE_OPTION_SINGLE_CASCADE 2u    // the widest cascade alone
#define SURFACE_OPTION_HUD_SHADOWS 4u
#define SURFACE_OPTION_OCCLUSION 8u

#ifndef __cplusplus
#if defined(USE_SURFACE_CLASSIC)
#define surface_option(bit) false
#elif defined(SURFACE_OPTIONS_FIXED)
#define surface_option(bit) ((SURFACE_OPTIONS_FIXED & (bit)) != 0u)
#else
#define surface_option(bit) ((surface_options & (bit)) != 0u)
#endif
#endif

#endif
