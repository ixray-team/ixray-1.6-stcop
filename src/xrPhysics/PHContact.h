#pragma once

#include "PhysicsExternalCommon.h"

class IPhysicsShellHolder;
class IPHCharacter;
class CODEGeom;
struct dContact;

#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
struct SSeamTrace
{
	bool BudgetExhausted = false;
	bool NeighborFound = false;
	bool AngleRejected = false;
	bool Internal = false;
	bool Fallback = false;
	const char* Reason = "-";
	u32 NeighborId = u32(-1);
	Fvector NeighborNormal{};
	Fvector Dots{};
};

struct SContactImpulse
{
	float Normal = 0.f, Tangent = 0.f;
	const char* Solver = "unavailable";
};

struct SRecoveryTrace
{
	uintptr_t Key = 0;
	u16 Bone = u16(-1);
	u32 Saved = u32(-1), Triangle = u32(-1), Blocker = u32(-1);
	Fvector Last{};
	float Distance = -1.f, Stall = 0.f;
	int Crosses = -1, Blocked = -1;
	bool Trajectory = false, Retained = false, Back = false;
	const char* Reason = "new";
	bool Tether = false;
	bool NearTether = false;
	float ExitGap = 0.f;
	const char* TetherCheck = "-";
};

struct SContactOrigin
{
	const char* Feature = "unknown";
	Fvector TriangleNormal{};
	bool Recovery = false;
	bool Pushing = false;
	float Friction = 0.f;
	float OriginalErp = 0.f;
	float EffectiveErp = 0.f;
	float CorrectionSpeed = 0.f;
	u32 TriangleId = u32(-1);
	float PlaneDepth = 0.f, FiniteDepth = 0.f;
	bool FlatPatch = false;
	SSeamTrace Seam{};
	float RelativeNormalSpeed = 0.f;
	u32 Body = 0, Geometry = 0, OtherBody = 0, SolveSlot = 0;
	const char* Decision = "unknown";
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
	static SContactImpulse DebugImpulse(u32 Slot);
	uintptr_t DebugKey(bool First) const;
	static void DebugRecovery(const IPhysicsShellHolder* Owner, xr_vector<SRecoveryTrace>& Output);
	static u32 DebugEnabledBodies(class CPhysicsShell& Shell);
	bool DebugBoxCover(bool First, const Fmatrix& Form, const Fvector& Size, u16& CoverBone, float& Margin) const;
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
