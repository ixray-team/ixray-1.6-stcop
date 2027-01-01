// Procedural visor droplets.
#ifndef VISOR_DROPS_HLSLI
#define VISOR_DROPS_HLSLI

#define _FixedDroplet 0.5
#define _DropletSize 0.5
#define _DropletDensity 1.85
#define _Speed .4

float3 N13(float p)
{
	float3 p3 = frac(float3(p,p,p) * float3(.1031,.11369,.13787));
	p3 += dot(p3, p3.yzx + 19.19);
	return frac(float3((p3.x + p3.y)*p3.z, (p3.x+p3.z)*p3.y, (p3.y+p3.z)*p3.x));
}

float N(float t)
{
	return frac(sin(t*12345.564)*7658.76);
}

float Saw(float b, float t)
{
	return smoothstep(0.0f, b, t) * smoothstep(1.0f, b, t);
}

float DropLayer2(float2 uv, float t)
{
    float2 UV = uv;

    uv.y += t * 0.75;
    float2 a = float2(6, 1);
    float2 grid = a * 2.;
    float2 id = floor(uv * grid);

    float colShift = N(id.x);
    uv.y += colShift;

    id = floor(uv * grid);
    float3 n = N13(id.x * 35.2 + id.y * 2376.1);
    float2 st = frac(uv * grid) - float2(0.5, 0);

    float x = n.x - 0.5;

    float y = UV.y * 20;
    float wiggle = sin(y + sin(y));
    x += wiggle * (0.5 - abs(x)) * (n.z - 0.5);
    x *= _FixedDroplet;

    float radius = max(1e-5, 0.5 - abs(x));

    // Main droplet radius
    float mainRadius = min(_DropletSize, radius);
    float radiusY = mainRadius / a.x;

    // Limit vertical movement
    float ti = frac(t + n.z);
    y = lerp(radiusY, 1.0 - radiusY, saturate(Saw(0.85, ti)));

    float2 p = float2(x, y);

    float d = length((st - p) * a.yx);
    float mainDrop = smoothstep(mainRadius, 0, d);

    // Small droplets
    float r = sqrt(smoothstep(1, y, st.y));
    float trailFront = smoothstep(-0.02, 0.02, st.y - y);

    y = frac(UV.y * 10.) + (st.y - .5);
    float dd = length(st - float2(x, y));
    float droplets = smoothstep(min(0.3, radius), 0, dd);

    float m = lerp(droplets * r * trailFront, 1.0f, mainDrop);

    return m;
}

float StaticDrops(float2 uv, float t)
{
	uv *= 40.0f;
	
	float2 id = floor(uv);
	uv = frac(uv)-.5;
	float3 n = N13(id.x * 107.45 + id.y * 3543.654);
	float2 p = (n.xy-.5)*.7;
	float d = length(uv-p);
	
	float2 r1 = 0.5 - abs(p);
	float r = min(r1.x, r1.y);
	r = min(0.3f, max(EPS, r * 0.999f));
	
	float fade = Saw(.025, frac(t+n.z));
	float c = smoothstep(r, 0., d)*frac(n.z*10.)*fade;
	
	return c;
}

float Drops(float2 uv, float t, float l0, float l1, float l2)
{
	float s = StaticDrops(uv, t) * l0; 
	float2 m1 = DropLayer2(uv, t) * l1;
	float2 m2 = DropLayer2(uv * _DropletDensity, t) * l2;

	float c = lerp(lerp(s.x, 1.0f, m1.x), 1.0f, m2.x);
	c = smoothstep(0.3f, 1.0f, c);

	return c;
}

float2 DistortUV(float2 tc, float rainAmount, float Time, float2 Aspect)
{
	float2 uv = (tc.xy - 0.5) * Aspect + 0.5;
	float staticDrops = smoothstep(.0, 1., rainAmount) * 2.;
	float layer1 = smoothstep(.25, .75, rainAmount);
	float layer2 = smoothstep(.0, .5, rainAmount);

	float t = Time * _Speed; float2 e = float2(0.001, 0.);
	
	float c = Drops(uv, t, staticDrops, layer1, layer2);
	float cx = Drops(uv + e, t, staticDrops, layer1, layer2);
	float cy = Drops(uv + e.yx, t, staticDrops, layer1, layer2);

	return float2(cx - c.x, cy - c.x) * 0.25f;
}
// Shader Model 3 needs one height evaluation to stay within its instruction limit.
float2 DistortUVSM3(float2 tc, float rainAmount, float Time, float2 Aspect, float2 Resolution)
{
	float2 uv = (tc - 0.5f) * Aspect + 0.5f;
	float staticDrops = smoothstep(0.f, 1.f, rainAmount) * 2.f;
	float layer1 = smoothstep(0.25f, 0.75f, rainAmount);
	float layer2 = smoothstep(0.f, 0.5f, rainAmount);
	float height = Drops(uv, Time * _Speed, staticDrops, layer1, layer2).x;
	return float2(ddx(height), ddy(height)) * Resolution / Aspect * 0.00025f;
}

#endif

