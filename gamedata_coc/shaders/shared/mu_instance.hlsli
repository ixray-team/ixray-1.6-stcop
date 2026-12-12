uniform float4 MuQuant;
struct MuInstance
{
    float4 Row0 : TEXCOORD2;
    float4 Row1 : TEXCOORD3;
    float4 Row2 : TEXCOORD4;
    float4 Scale : TEXCOORD5;
    float4 Bias : TEXCOORD6;
    float2 Sun : TEXCOORD7;
};
