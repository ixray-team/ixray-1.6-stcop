#pragma once

#include "PhysicsExternalCommon.h"

class IPhysicsShellHolder;
class IPHCharacter;
class CODEGeom;
struct dContact;

#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
struct SContactOrigin
{
	const char* Feature = "unknown";
	Fvector TriangleNormal{};
	bool Recovery = false;
};
#endif

// Backend-neutral view of one contact, valid only inside a contact callback.
// "First" selects the first geom of the contact pair (the "bo1" side).
class XRPHYSICS_API CPHContact
{
public:
	explicit CPHContact(dContact& Contact);

	bool HasUserData(bool First) const;
	IPhysicsShellHolder* GetObject(bool First) const;
	void* GetCallbackData(bool First) const;
	IPHCharacter* GetCharacter(bool First) const;
	bool HasObjectCallback(bool First, ObjectContactCallbackFun* Callback) const;
	bool GetLastPosition(bool First, Fvector& Position) const;
	bool GetPushingNegTriangle(bool First, Fvector& Normal, float& Dist) const;
	bool GetGeometryBox(bool First, Fmatrix& Form, Fvector& Size, u16* BoneId = nullptr, const CODEGeom** Geom = nullptr) const;

	const Fvector& GetPosition() const;
	const Fvector& GetNormal() const;
	float GetDepth() const;
	bool IsCylinder() const;
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
	// Observers run after filtering and the contact limit, while both geoms are still valid.
	using Observer = void (*)(const CPHContact&, bool, const SContactOrigin&, bool);
	Observer Observers[2]{};
	const char* DebugShape(bool First) const;
#endif

	float GetFriction() const;
	void SetFriction(float Mu);
	// Absolute friction Mu along the contact tangent Dir and Mu2 across it (car tires).
	void SetDirectionalFriction(const Fvector& Dir, float Mu, float Mu2);
	// Overrides the flotation drag of the dynamic body on this contact side.
	// Used by vehicles to apply per-surface values from vehicles.ltx.
	void SetFlotation(bool First, SGameMtl* Material, float Factor);
	void SetBounce(float Bounce, float BounceVel);
	void ScaleSpringDamping(float Spring, float Damping);

	// Backend access for xrPhysics internals only.
	dContact& Native() const
	{
		return Contact;
	}

private:
	dContact& Contact;
};
