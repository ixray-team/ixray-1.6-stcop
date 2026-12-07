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
// The leaves and the dust the wind carries around the eye (GpuSceneDebris.cpp): a pool of 4096 pieces scene_wind_debris moves
// and effects_wind_debris draws. Its first quarter are leaves, the rest dust motes. The constants are GpuSceneDebris.cpp's
#ifndef WIND_DEBRIS_HLSLI
#define WIND_DEBRIS_HLSLI

#define DEBRIS_LEAVES 1024u
#define DEBRIS_HALF 48.0f // the half side of the box around the eye a piece lives in
#define DEBRIS_UP 20.0f // how far above and below the eye
#define DEBRIS_EDGE 8.0f // what a piece fades out over at the box's edge

struct debris_piece
{
    float3 position;
    float age; // seconds since its birth, below 0 dead
    float2 drift; // its horizontal velocity, m/s
    float spin; // a leaf's tumble, radians
    uint seed; // drawn at its birth
};

// returns a hash of bits in [0, 1)
float debris_hash(uint bits)
{
    bits ^= bits >> 16;
    bits *= 0x7FEB352Du;
    bits ^= bits >> 15;
    bits *= 0x846CA68Bu;
    bits ^= bits >> 16;
    return float(bits >> 8) * (1.0f / 16777216.0f);
}

// returns how many seconds a piece lives: a leaf 6 to 12, a mote 4 to 8
float debris_life(uint index, uint seed)
{
    float share = debris_hash(seed ^ 0x51ED270Bu);
    return index < DEBRIS_LEAVES ? lerp(6.0f, 12.0f, share) : lerp(4.0f, 8.0f, share);
}

#endif
