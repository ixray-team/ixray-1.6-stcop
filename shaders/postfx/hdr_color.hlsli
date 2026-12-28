float3 EncodeHdr(float3 RGB)
{
	return log2(max(RGB + .00310505205, 1e-10)) / 14 + .595086694;
}

float3 DecodeHdr(float3 Code)
{
	return .18 * exp2(14 * (Code - .41837731)) - .00310495216;
}

float3 Center33(float3 Code)
{
	return (32 * saturate(Code) + .5) / 33;
}

float GradeY(float3 RGB)
{
	return dot(RGB, float3(.2126, .7152, .0722));
}
