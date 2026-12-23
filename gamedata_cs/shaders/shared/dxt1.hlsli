// BC1 transparent texels are black. Undo their contribution to filtered RGB.
float4 CorrectDXT1Alpha(float4 color)
{
#ifdef USE_DXT1_HACK
    color.rgb *= color.a > 0.0f ? rcp(color.a) : 0.0f;
#endif
    return color;
}
