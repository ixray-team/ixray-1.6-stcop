#ifndef CAR_GLASS_RAINDROPS_HLSLI
#define CAR_GLASS_RAINDROPS_HLSLI

// Procedural drops on vehicle glass: the visor drop layers (r2_rain_drops_mode procedural)
// projected onto the glass in model space, flowing down along the model's Y axis.
#include "hud_raindrops.hlsli"
#include "shared\VisorDrops.hlsli"

// Glass metres to drop-layer units: lower values give larger drops and trails.
static const float kCarGlassProceduralScale = 2.5f;
// Drop-layer time per unit of the glass rain time (the visor uses 0.4 per second).
static const float kCarGlassProceduralSpeed = 0.15f;

// Flat model-space frame of the face: V points up the slope, so trails run downhill on a
// raked windshield as well as on vertical side windows. Uses the bind pose, so drops stay
// on an opened door. weight fades almost horizontal glass, which has no downhill.
void CarGlassRain_Frame(float3 position, out float3 axisU, out float3 axisV, out float2 uv, out float weight)
{
    float3 normal = normalize(cross(ddx(position), ddy(position)));
    float3 up = float3(0.0f, 1.0f, 0.0f) - normal * normal.y;
    float upLength = length(up);
    weight = smoothstep(0.05f, 0.3f, upLength);
    axisV = upLength > 1e-4f ? up / upLength : float3(0.0f, 0.0f, 1.0f);
    axisU = cross(axisV, normal);
    uv = float2(dot(position, axisU), dot(position, axisV));
}

// Texture drops (r2_rain_drops_mode texture). The weapon variant projects on a model axis and
// fades raked faces with pow(axis, 5), which hides drops on a sloped windshield.
HudRainDrops CarGlassRain_EvaluateTexture(float3 position, float upFacing, float amount, float time, float uvScale)
{
    HudRainDrops result = (HudRainDrops)0;

    float facing = saturate(upFacing);
    if (amount <= 0.0f || facing <= 0.0f)
        return result;

    float3 axisU, axisV;
    float2 uv;
    float weight;
    CarGlassRain_Frame(position, axisU, axisV, uv, weight);
    uv *= uvScale;

    float2 coarseUv = uv * 15.0f;
    float2 fineUv = (uv + float2(0.23f, 0.46f)) * 8.0f;
    float4 coarse = s_hud_rain.Sample(smp_base, coarseUv);
    float4 fine = s_hud_rain.Sample(smp_base, fineUv);

    float3 drops = HudRain_Layer(coarse, 0.2f, 1.0f, time) + HudRain_Layer(fine, 0.1f, 1.0f, time);
    // The weapon texture mask peaks well below 1: lift it so a drop reads on transparent glass.
    drops.z = saturate(drops.z * 3.0f);
    drops.xy = clamp(drops.xy * 2.0f, -1.0f, 1.0f);
    drops *= facing * lerp(0.5f, 1.0f, weight) * saturate(amount * 2.0f);

    result.tangent = drops.xy;
    result.tilt = mul((float3x3)m_WV, axisU * drops.x + axisV * drops.y);
    result.coverage = drops.z;
    return result;
}

HudRainDrops CarGlassRain_EvaluateProcedural(float3 position, float upFacing, float amount, float time)
{
    HudRainDrops result = (HudRainDrops)0;

    float facing = saturate(upFacing);
    if (amount <= 0.0f || facing <= 0.0f)
        return result;

    float3 axisU, axisV;
    float2 uv;
    float weight;
    CarGlassRain_Frame(position, axisU, axisV, uv, weight);
    uv *= kCarGlassProceduralScale;

    float staticDrops = smoothstep(0.0f, 1.0f, amount) * 2.0f;
    float layer1 = smoothstep(0.25f, 0.75f, amount);
    float layer2 = smoothstep(0.0f, 0.5f, amount);
    float t = time * kCarGlassProceduralSpeed;
    float2 e = float2(0.002f, 0.0f);

    float c = Drops(uv, t, staticDrops, layer1, layer2).x;
    float cx = Drops(uv + e, t, staticDrops, layer1, layer2).x;
    float cy = Drops(uv + e.yx, t, staticDrops, layer1, layer2).x;

    float fade = facing * lerp(0.5f, 1.0f, weight);
    float2 slope = clamp(float2(cx - c, cy - c) * 20.0f, -1.0f, 1.0f) * fade;

    result.tangent = slope;
    result.tilt = mul((float3x3)m_WV, axisU * slope.x + axisV * slope.y);
    result.coverage = saturate(c) * fade;
    return result;
}

#endif
