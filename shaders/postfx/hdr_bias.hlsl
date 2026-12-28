RWTexture2D<float> Bias : register(u0);

float Bezier(float4 P, float T)
{
	float S = 1 - T;
	return dot(P, float4(S*S*S, 3*S*S*T, 3*S*T*T, T*T*T));
}

[numthreads(128, 1, 1)]
void cs_main(uint3 Id : SV_DispatchThreadID)
{
	float EV = lerp(-15.014689, 6.989032, Id.x / 4095.0);
	bool Left = EV < -.012895;
	float4 X = Left ? float4(-15.014689, -13.969386, -5.190607, -.012895) : float4(-.012895, 3.460933, 3.964050, 6.989032);
	float4 Y = Left ? float4(2.497559, .070329, -.213144, -1.018959) : float4(-1.018959, -1.559596, -4.475746, -4.996974);
	float A = 0;
	float B = 1;
	[loop]
	for (uint I = 0; I < 24; ++I)
	{
		float T = (A + B) * .5;
		if (Bezier(X, T) < EV)
		{
			A = T;
		}
		else
		{
			B = T;
		}
	}
	Bias[Id.xy] = Bezier(Y, (A + B) * .5);
}
