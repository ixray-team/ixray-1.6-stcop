#include "StdAfx.h"
#include "../Build/Build.h"
#include "OGF_Face.h"
#pragma warning(disable:4995)
#include "../../../../3rd-party/MagicSoftware/FreeMagic/Include/MgcCont3DMinSphere.h"

Fsphere CalculateSphere(xr_vector<Fvector>& V, Fbox &bbox)
{
	Fsphere S2;
	bbox.invalidate();
	for (auto& I : V)
		bbox.modify(I);

	bbox.grow(EPS_L);
	bbox.getsphere(S2.P, S2.R);

	S2.R = -1;
	for (auto& I : V)
	{
		float d = S2.P.distance_to_sqr(I);
		if (d > S2.R)
			S2.R = d;
	}

	S2.R = _sqrt(std::abs(S2.R));
	return S2;
}

Fsphere CalculateMagic(xr_vector<Fvector>& V)
{
	Mgc::Sphere _S3 = Mgc::MinSphere( (u32) V.size(), (const Mgc::Vector3*)&*V.begin());

	Fsphere	S3;
	S3.P.set(_S3.Center().x, _S3.Center().y, _S3.Center().z);
	S3.R = _S3.Radius();
	return S3;
}
 
static bool ContainsGeometry(const xr_vector<Fvector>& Points, const Fsphere& Sphere)
{
	if (!_valid(Sphere.R) || Sphere.R < 0.f || !_valid(Sphere.P))
	{
		return false;
	}

	const float MaxDistanceSquared = _sqr(Sphere.R + EPS_L);
	for (const Fvector& Point : Points)
	{
		if (Point.distance_to_sqr(Sphere.P) > MaxDistanceSquared)
		{
			return false;
		}
	}
	return true;
}

void OGF_Base::CalcBounds(bool useProgressBar)
{
	thread_local xr_vector<Fvector> Points;
	Points.clear();
	Points.reserve(4096);
	GetGeometry(Points);

	if (Points.empty())
	{
		return;
	}

	// Even Miniball can underestimate the radius on nearly degenerate input.
	const Fsphere Base = CalculateSphere(Points, bbox);
	Fsphere Candidate = CalculateMagic(Points);
	if (Candidate.R <= Base.R && ContainsGeometry(Points, Candidate))
	{
		C.set(Candidate.P);
		R = Candidate.R;
		return;
	}

	Fsphere_compute(Candidate, Points.data(), static_cast<int>(Points.size()));
	const Fsphere& Result = Candidate.R < Base.R && ContainsGeometry(Points, Candidate) ? Candidate : Base;
	C.set(Result.P);
	R = Result.R;
}
