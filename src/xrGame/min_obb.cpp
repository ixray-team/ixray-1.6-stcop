#include "StdAfx.h"
#include "magic_box3.h"
#include "magic_minimize_nd.h"

#if defined(_M_X64) || defined(__SSE__)
#include <xmmintrin.h>
#endif

class PointArray
{
public:
    PointArray (int iQuantity, const Fvector* akPoint)
        :
        m_akPoint(akPoint)
    {
        m_iQuantity = iQuantity;
    }

    int m_iQuantity;
    const Fvector* m_akPoint;
};

static void FromAxisAngle(Fmatrix &self, const Fvector& rkAxis, float fRadians)
{
    float fCos = std::cos(fRadians);
    float fSin = std::sin(fRadians);
    float fOneMinusCos = 1.0f-fCos;
    float fX2 = rkAxis.x*rkAxis.x;
    float fY2 = rkAxis.y*rkAxis.y;
    float fZ2 = rkAxis.z*rkAxis.z;
    float fXYM = rkAxis.x*rkAxis.y*fOneMinusCos;
    float fXZM = rkAxis.x*rkAxis.z*fOneMinusCos;
    float fYZM = rkAxis.y*rkAxis.z*fOneMinusCos;
    float fXSin = rkAxis.x*fSin;
    float fYSin = rkAxis.y*fSin;
    float fZSin = rkAxis.z*fSin;
    
	self.identity	();
    self._11 = fX2*fOneMinusCos+fCos;
    self._12 = fXYM-fZSin;
    self._13 = fXZM+fYSin;
    self._21 = fXYM+fZSin;
    self._22 = fY2*fOneMinusCos+fCos;
    self._23 = fYZM-fXSin;
    self._31 = fXZM-fYSin;
    self._32 = fYZM+fXSin;
    self._33 = fZ2*fOneMinusCos+fCos;
}

static Fvector GetColumn(Fmatrix &self, const u32 &index)
{
	switch (index) {
		case 0 : return(Fvector().set(self._11,self._21,self._31));
		case 1 : return(Fvector().set(self._12,self._22,self._32));
		case 2 : return(Fvector().set(self._13,self._23,self._33));
		default : NODEFAULT;
	}
#ifdef DEBUG
	return	(Fvector().set(flt_max,flt_max,flt_max));
#endif // DEBUG
}

//----------------------------------------------------------------------------
namespace
{
	void RotatedBounds(const Fmatrix& Rotation, const Fvector* Points, int Count, Fvector& Minimum, Fvector& Maximum)
	{
#if defined(_M_X64) || defined(__SSE__)
		// Evaluate all three axes together. Rotation has no translation.
		const __m128 X = _mm_loadu_ps(Rotation.m[0]);
		const __m128 Y = _mm_loadu_ps(Rotation.m[1]);
		const __m128 Z = _mm_loadu_ps(Rotation.m[2]);
		__m128 Lower = _mm_set1_ps(flt_max);
		__m128 Upper = _mm_set1_ps(-flt_max);
		for (int Index = 0; Index < Count; ++Index)
		{
			const Fvector& Point = Points[Index];
			const __m128 XY = _mm_add_ps(_mm_mul_ps(X, _mm_set1_ps(Point.x)), _mm_mul_ps(Y, _mm_set1_ps(Point.y)));
			const __m128 Value = _mm_add_ps(XY, _mm_mul_ps(Z, _mm_set1_ps(Point.z)));
			Lower = _mm_min_ps(Value, Lower);
			Upper = _mm_max_ps(Value, Upper);
		}

		float Values[4];
		_mm_storeu_ps(Values, Lower);
		Minimum.set(Values[0], Values[1], Values[2]);
		_mm_storeu_ps(Values, Upper);
		Maximum.set(Values[0], Values[1], Values[2]);
#else
		Rotation.transform_tiny(Minimum, Points[0]);
		Maximum = Minimum;
		for (int Index = 1; Index < Count; ++Index)
		{
			Fvector Value;
			Rotation.transform_tiny(Value, Points[Index]);
			Minimum.min(Value);
			Maximum.max(Value);
		}
#endif
	}
}

static float Volume (const float* afAngle, void* pvUserData)
{
    int iQuantity = ((PointArray*)pvUserData)->m_iQuantity;
    const Fvector* akPoint = ((PointArray*)pvUserData)->m_akPoint;

    float fCos0 = std::cos(afAngle[0]);
    float fSin0 = std::sin(afAngle[0]);
    float fCos1 = std::cos(afAngle[1]);
    float fSin1 = std::sin(afAngle[1]);
    Fvector kAxis = Fvector().set(fCos0*fSin1,fSin0*fSin1,fCos1);
    Fmatrix kRot;
    FromAxisAngle(kRot,kAxis,afAngle[2]);

	Fvector kMin, kMax;
	RotatedBounds(kRot, akPoint, iQuantity, kMin, kMax);

    float fVolume = (kMax.x-kMin.x)*(kMax.y-kMin.y)*(kMax.z-kMin.z);
    return fVolume;
}
//----------------------------------------------------------------------------
static void MinimalBoxForAngles (int iQuantity, const Fvector* akPoint,
    float afAngle[3], MagicBox3& rkBox)
{
    float		fCos0 = std::cos(afAngle[0]);
    float		fSin0 = std::sin(afAngle[0]);
    float		fCos1 = std::cos(afAngle[1]);
    float		fSin1 = std::sin(afAngle[1]);
    Fvector		kAxis = Fvector().set(fCos0*fSin1,fSin0*fSin1,fCos1);
    Fmatrix		kRot;
    FromAxisAngle(kRot,kAxis,afAngle[2]);

	Fvector kMin, kMax;
	RotatedBounds(kRot, akPoint, iQuantity, kMin, kMax);

    Fvector kMid = Fvector().add(kMax,kMin).mul(0.5f);
    Fvector kRng = Fvector().sub(kMax,kMin).mul(0.5f);
	
	kRot.transform_tiny(rkBox.Center(),kMid);
    rkBox.Axis(0) = GetColumn(kRot,0);
    rkBox.Axis(1) = GetColumn(kRot,1);
    rkBox.Axis(2) = GetColumn(kRot,2);
    rkBox.Extent(0) = kRng.x;
    rkBox.Extent(1) = kRng.y;
    rkBox.Extent(2) = kRng.z;
}
//----------------------------------------------------------------------------
MagicBox3 MagicMinBox (int iQuantity, const Fvector* akPoint)
{
    int iMaxLevel = 8;
    int iMaxBracket = 8;
    int iMaxIterations = 32;
    PointArray kPA(iQuantity,akPoint);
    MinimizeND<3> kMinimizer(Volume,iMaxLevel,iMaxBracket,iMaxIterations,&kPA);

    float afA0[3] =
    {
        0.0f,
        0.0f,
        0.0f
    };

    float afA1[3] =
    {
        PI,
        PI_DIV_2,
        PI
    };

    // compute some samples to narrow down the search region
    float fMinVolume = flt_max;
    float afAngle[3], afAInitial[3];
    const int iMax = 3;
    for (int i0 = 0; i0 <= iMax; i0++)
    {
        afAngle[0] = afA0[0] + i0*(afA1[0] - afA0[0])/iMax;
        for (int i1 = 0; i1 <= iMax; i1++)
        {
            afAngle[1] = afA0[1] + i1*(afA1[1] - afA0[1])/iMax;
            for (int i2 = 0; i2 <= iMax; i2++)
            {
                afAngle[2] = afA0[2] + i2*(afA1[2] - afA0[2])/iMax;
                float fVolume = Volume(afAngle,&kPA);
                if ( fVolume < fMinVolume )
                {
                    fMinVolume = fVolume;
                    afAInitial[0] = afAngle[0];
                    afAInitial[1] = afAngle[1];
                    afAInitial[2] = afAngle[2];
                }
            }
        }
    }

    float afAMin[3], fVMin;
    kMinimizer.GetMinimum(afA0,afA1,afAInitial,afAMin,fVMin);

    MagicBox3 kBox;
    MinimalBoxForAngles(iQuantity,akPoint,afAMin,kBox);
    return kBox;
}
//----------------------------------------------------------------------------