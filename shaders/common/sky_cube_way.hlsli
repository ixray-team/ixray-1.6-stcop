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
// The clear sky seen from the ground, for a sun that lights the air by sky_air.y: across, from the sun's side of the
// world to the side away from it, down the rows from the horizon to straight up, half of them in the lowest quarter. No
// disc of the sun in it. Atmosphere::Integrate is the same march
#ifndef SKY_CUBE_WAY_HLSLI
#define SKY_CUBE_WAY_HLSLI

// returns where the weather's sky cubes, and the procedural sky's that stands for them, hold what a way of the world sees:
// their side faces are the sky from the horizon at the bottom edge to 45 degrees up, as effects\sky.hlsl lays them. Under
// the horizon it stays the horizon's: what is there in the weather's cubes is no ground. Texel: a texel of the level read as a
// share of a face, by which it keeps off the lower face
float3 sky_cube_way(float3 way, float texel)
{
    way.y = max(way.y, 0.0f);
    way /= max(max(abs(way.x), abs(way.z)), max(way.y, 1e-6f));
    return float3(way.x, max(way.y * 2.0f, texel) - 1.0f, way.z);
}
#endif
