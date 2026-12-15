/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#pragma once

// How bright a weather's ambient cube is: the mean of its texels, the side that faces the ground left out. The frame
// that shades a pixel once multiplies the sky's light by the cube; the forward frame has no cube in its shaders and
// scales the light by this
float AmbientCubeLevel(const char* Name);

// What the forward frame took every cube for before it measured them, and what an unreadable one counts as
constexpr float AmbientCubeUnknown = 0.54f;

// The colour of a weather's ambient cube, as it is stored (gamma): the mean of its texels by channel, the side that
// faces the ground left out. The froxel fog takes the sky's light around a point of the air from it (VolumetricFog)
Fvector3 AmbientCubeColour(const char* Name);
