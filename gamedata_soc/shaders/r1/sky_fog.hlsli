float3 SkyWithFog(float3 sky0, float3 sky1, float4 factor, float elevation)
{
#ifdef USE_BGRA_SKYCOLOR
    factor.rgb = factor.bgr;
#endif
    float3 sky = factor.rgb * lerp(sky0, sky1, factor.w);
    return lerp(fog_color.rgb, sky, smoothstep(0.04f, 0.22f, elevation));
}

#ifdef R1_TREE_FOG
uniform samplerCUBE s_tree_sky0;
uniform samplerCUBE s_tree_sky1;
uniform float4 L_sky_color;
uniform float4 tree_fog_params; // cos, sin, inverse visibility range, sky blend

float3 FadeTreeIntoSky(float3 color, float3 viewRay)
{
    const float fadeStart = 0.85f;
    float viewDistance = length(viewRay);
    float relativeDistance = viewDistance * tree_fog_params.z;
    [branch]
    if (relativeDistance <= fadeStart)
    {
        return color;
    }

    // Match the skybox behind the canopy before the far plane cuts its triangles.
    float3 background = fog_color.rgb;
    float elevation = viewRay.y / viewDistance;
    [branch]
    if (elevation > 0.04f)
    {
        // Undo sky rotation and map the upper half-box as in dxEnvironmentRender.
        float2 rotation = tree_fog_params.xy;
        float3 tc = viewRay;
        tc.xz = float2(dot(viewRay.xz, rotation * float2(1, -1)), dot(viewRay.xz, rotation.yx));
        tc.y = 2.0f * tc.y - max(abs(tc.x), max(tc.y, abs(tc.z)));
        float3 sky0 = texCUBElod(s_tree_sky0, float4(tc, 0)).rgb;
        float3 sky1 = texCUBElod(s_tree_sky1, float4(tc, 0)).rgb;
        float4 factor = floor(float4(L_sky_color.rgb, tree_fog_params.w) * 255.0f) / 255.0f;
        background = SkyWithFog(sky0, sky1, factor, elevation);
    }
    return lerp(color, background, smoothstep(fadeStart, 1.0f, relativeDistance));
}
#endif
