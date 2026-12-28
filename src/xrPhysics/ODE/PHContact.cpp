#include "StdAfx.h"
#include "PHContact.h"
#include "ExtendedGeom.h"
#include "PHCharacter.h"
#include "CalculateTriangle.h"
#include "Physics.h"
#include "Geometry.h"
#include "dcylinder/dCylinder.h"
#include "../PhysicsShell.h"
#include "../IPhysicsShellHolder.h"
#include <cmath>
#ifdef DEBUG_DRAW
#include <limits>
#endif

static dxGeomUserData* GetUserData(const dContact& Contact, bool First)
{
	return retrieveGeomUserData(First ? Contact.geom.g1 : Contact.geom.g2);
}

CPHContact::CPHContact(dContact& Contact) :
	Contact(Contact)
{
}

bool CPHContact::HasUserData(bool First) const
{
	return GetUserData(Contact, First) != nullptr;
}

IPhysicsShellHolder* CPHContact::GetObject(bool First) const
{
	dxGeomUserData* Data = GetUserData(Contact, First);
	return Data ? Data->ph_ref_object : nullptr;
}

void* CPHContact::GetCallbackData(bool First) const
{
	dxGeomUserData* Data = GetUserData(Contact, First);
	return Data ? Data->callback_data : nullptr;
}

IPHCharacter* CPHContact::GetCharacter(bool First) const
{
	dxGeomUserData* Data = GetUserData(Contact, First);
	if (Data == nullptr || Data->ph_object == nullptr || Data->ph_object->CastType() != CPHObject::tpCharacter)
	{
		return nullptr;
	}

	return static_cast<CPHCharacter*>(Data->ph_object);
}

bool CPHContact::HasObjectCallback(bool First, ObjectContactCallbackFun* Callback) const
{
	dxGeomUserData* Data = GetUserData(Contact, First);
	return Data && Data->object_callbacks && Data->object_callbacks->HasCallback(Callback);
}

bool CPHContact::GetLastPosition(bool First, Fvector& Position) const
{
	dxGeomUserData* Data = GetUserData(Contact, First);
	if (Data == nullptr || Data->last_pos[0] == -dInfinity)
	{
		return false;
	}

	Position.set(cast_fv(Data->last_pos));
	return true;
}

bool CPHContact::GetPushingNegTriangle(bool First, Fvector& Normal, float& Dist) const
{
	dGeomID Geom = First ? Contact.geom.g1 : Contact.geom.g2;
	dxGeomUserData* Data = retrieveGeomUserData(Geom);
	if (Data == nullptr || !Data->pushing_neg)
	{
		return false;
	}

	Triangle NegTri;
	CalculateTriangle(Data->neg_tri, Geom, NegTri);
	Normal.set(cast_fv(NegTri.norm));
	Dist = NegTri.dist;
	return true;
}

bool CPHContact::GetGeometryBox(bool First, Fmatrix& Form, Fvector& Size, u16* BoneId, const CODEGeom** OutGeom) const
{
	const dGeomID ContactGeom = First ? Contact.geom.g1 : Contact.geom.g2;
	dxGeomUserData* Data = retrieveGeomUserData(ContactGeom);
	if (Data == nullptr || Data->ph_ref_object == nullptr)
	{
		return false;
	}

	CPhysicsShell* Shell = Data->ph_ref_object->ObjectPPhysicsShell();
	if (Shell == nullptr)
	{
		return false;
	}

	// ODE geom user data stores the geom index inside its element, but the
	// bone id can be assigned after CODEGeom::init(), so it is not reliable
	// here. Match the actual contact geom against the shell geoms instead.
	const dGeomID Target = retrieveGeom(ContactGeom);
	for (u16 ElementIndex = 0; ElementIndex < Shell->get_ElementsNumber(); ++ElementIndex)
	{
		CPhysicsElement* Element = Shell->get_ElementByStoreOrder(ElementIndex);
		if (Element == nullptr)
		{
			continue;
		}

		for (u16 GeomIndex = 0; GeomIndex < Element->numberOfGeoms(); ++GeomIndex)
		{
			CODEGeom* Geom = Element->geometry(GeomIndex);
			if (Geom == nullptr)
			{
				continue;
			}

			if (Geom->geometry() != Target && Geom->geometry_transform() != ContactGeom)
			{
				continue;
			}

			Geom->get_Box(Form, Size);
			if (BoneId)
			{
				*BoneId = Geom->bone_id();
			}
			if (OutGeom)
			{
				*OutGeom = Geom;
			}
			return true;
		}
	}

	return false;
}

const Fvector& CPHContact::GetPosition() const
{
	return cast_fv(Contact.geom.pos);
}

const Fvector& CPHContact::GetNormal() const
{
	return cast_fv(Contact.geom.normal);
}

float CPHContact::GetDepth() const
{
	return Contact.geom.depth;
}

#ifdef DEBUG_DRAW
uintptr_t CPHContact::DebugKey(bool First) const
{
	return reinterpret_cast<uintptr_t>(GetUserData(Contact, First));
}

const char* CPHContact::DebugShape(bool First) const
{
	const auto Shape = retrieveGeom(First ? Contact.geom.g1 : Contact.geom.g2);
	const int Type = dGeomGetClass(Shape);
	return Type == dCylinderClassUser ? "cylinder" : Type == dBoxClass ? "box" : Type == dSphereClass ? "sphere" : "other";
}

namespace BoxCover
{
	constexpr float Tolerance = 0.001f;

	inline float Interior(const Fmatrix& Form, const Fvector& Half, const Fvector& Point)
	{
		const Fvector Delta = Point - Form.c;
		return std::min({Half.x - std::abs(Delta.dotproduct(Form.i)), Half.y - std::abs(Delta.dotproduct(Form.j)),
			Half.z - std::abs(Delta.dotproduct(Form.k))});
	}

	inline bool SurfacePoint(const Fmatrix& Form, const Fvector& Size, const Fvector& Point, const Fvector& Outward, Fvector& Surface)
	{
		const Fvector Offset = Point - Form.c;
		float Exit = std::numeric_limits<float>::max();
		const Fvector* Axes[] = {&Form.i, &Form.j, &Form.k};
		for (int I = 0; I < 3; ++I)
		{
			const float X = Offset.dotproduct(*Axes[I]);
			const float Half = Size[I] * 0.5f;
			if (!(Half > 0.f && std::abs(X) <= Half + Tolerance))
			{
				return false;
			}
			const float D = Outward.dotproduct(*Axes[I]);
			if (std::abs(D) > EPS_S)
			{
				Exit = std::min(Exit, (std::copysign(Half, D) - X) / D);
			}
		}
		if (!(Exit < std::numeric_limits<float>::max() && Exit >= -Tolerance))
		{
			return false;
		}
		Surface.mad(Point, Outward, std::max(Exit, 0.f));
		return true;
	}
}

bool CPHContact::DebugBoxCover(bool First, const Fmatrix& Form, const Fvector& Size, u16& CoverBone, float& Margin) const
{
	const auto Source = First ? Contact.geom.g1 : Contact.geom.g2;
	const auto Body = dGeomGetBody(Source);
	const auto Target = retrieveGeom(Source);
	const auto* Data = GetUserData(Contact, First);
	auto* Shell = Data && Data->ph_ref_object ? Data->ph_ref_object->ObjectPPhysicsShell() : nullptr;
	if (!Body || !Shell || dGeomGetClass(Target) != dBoxClass)
	{
		return false;
	}

	// A triangle witness may be deep inside both boxes. Follow the outward
	// ray to the source surface before checking coverage by a sibling.
	Fvector Outward, Surface;
	Outward.mul(GetNormal(), First ? -1.f : 1.f);
	if (!BoxCover::SurfacePoint(Form, Size, GetPosition(), Outward, Surface))
	{
		return false;
	}
	for (u16 I = 0; I < Shell->get_ElementsNumber(); ++I)
	{
		auto* Element = Shell->get_ElementByStoreOrder(I);
		if (!Element)
		{
			continue;
		}
		for (u16 J = 0; J < Element->numberOfGeoms(); ++J)
		{
			auto* Geom = Element->geometry(J);
			if (!Geom || !Geom->geometry_transform() || dGeomGetBody(Geom->geometry_transform()) != Body ||
				Geom->geometry() == Target || dGeomGetClass(Geom->geometry()) != dBoxClass)
			{
				continue;
			}
			Fmatrix Other;
			Geom->get_xform(Other);
			dVector3 Lengths;
			dGeomBoxGetLengths(Geom->geometry(), Lengths);
			Fvector Half;
			Half.mul(cast_fv(Lengths), 0.5f);
			const float Inside = BoxCover::Interior(Other, Half, Surface);
			if (Inside > BoxCover::Tolerance && Inside > Margin)
			{
				Margin = Inside;
				CoverBone = Geom->bone_id();
			}
		}
	}
	return true;
}
#endif

bool CPHContact::IsCylinder() const
{
#ifdef DEBUG
	return IsCyliderContact(Contact);
#else
	return false;
#endif
}

float CPHContact::GetFriction() const
{
	return Contact.surface.mu;
}

void CPHContact::SetFriction(float Mu)
{
	Contact.surface.mu = Mu;
}

void CPHContact::SetFlotation(bool First, SGameMtl* Material, float Factor)
{
	dGeomID Geom = First ? Contact.geom.g1 : Contact.geom.g2;
	dBodyID Body = dGeomGetBody(Geom);
	if (!Body || !Material)
		return;

	::SetContactBodyFlotation(Body, Contact, Material, Factor);
}

void CPHContact::SetBounce(float Bounce, float BounceVel)
{
	Contact.surface.bounce = Bounce;
	Contact.surface.bounce_vel = BounceVel;
	Contact.surface.mode |= dContactBounce;
}

void CPHContact::ScaleSpringDamping(float Spring, float Damping)
{
	auto& Surface = Contact.surface;
	// ERP and CFM share the denominator h * stiffness + damping.
	// Keep both material values if the requested pair is degenerate.
	const float SpringTerm = Spring * Surface.soft_erp;
	const float Denominator = SpringTerm + Damping * (1.f - Surface.soft_erp);
	if (Spring < 0.f || Damping < 0.f || !(Denominator > 0.f) || !std::isfinite(Denominator))
	{
		return;
	}

	const float NewCfm = Surface.soft_cfm / Denominator;
	const float NewErp = SpringTerm / Denominator;
	if (NewCfm > 0.f && std::isfinite(NewCfm) && NewErp >= 0.f && NewErp <= 1.f)
	{
		Surface.soft_cfm = NewCfm;
		Surface.soft_erp = NewErp;
	}
}

void CPHContact::SetDirectionalFriction(const Fvector& Dir, float Mu, float Mu2)
{
	Contact.surface.mode |= dContactFDir1 | dContactMu2;
	Contact.fdir1[0] = Dir.x;
	Contact.fdir1[1] = Dir.y;
	Contact.fdir1[2] = Dir.z;
	Contact.surface.mu = Mu;
	Contact.surface.mu2 = Mu2;
}
