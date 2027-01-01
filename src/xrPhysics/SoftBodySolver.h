#pragma once

// XPBD soft body on a tetrahedral mesh. Knows nothing about ODE or the level:
// the caller supplies nearby triangles and rigid contacts for every step.

struct STetMesh
{
	struct STet
	{
		u32 Vertices[4];
	};

	xr_vector<Fvector> Vertices;
	xr_vector<STet> Tetrahedra;
};

struct SSoftBodyParams
{
	float Density = 300.f;			// kg/m^3
	float EdgeCompliance = 1.e-4f;	// m/N, 0 is rigid
	float VolumeCompliance = 0.f;	// 0 keeps the volume
	float Damping = 0.5f;			// 1/s
	float Friction = 0.6f;
	float Radius = 0.04f;			// contact radius of a surface particle, m
	float Skin = 0.005f;			// half of the gap between two soft bodies, m
	u32 Substeps = 4;				// raised for fast bodies, see Step
};

// Rigid body seen by the solver for one step. Positions share the solver's local space.
struct SSoftBodyRigid
{
	Fvector Center;
	Fvector Linear;
	Fvector Angular;
	Fvector InvInertia[3];	// rows of the world space inverse inertia tensor
	float InvMass = 0.f;	// 0 is immovable, the velocity is still respected

	Fvector PointVelocity(const Fvector& Point) const;
	float InvMassAt(const Fvector& Point, const Fvector& Direction) const;
	void ApplyImpulse(const Fvector& Point, const Fvector& Impulse);
};

struct SSoftBodyRigidContact
{
	Fvector Surface;	// point of the rigid surface at the start of the step
	Fvector Normal;		// from the rigid body to the particle
	u32 Particle;
	u32 Rigid;
};

class CSoftBodyPair;

class CSoftBodySolver final
{
	friend class CSoftBodyPair;

public:
	struct STriangle
	{
		Fvector Vertices[3];
	};

	void Create(const STetMesh& Mesh, const Fvector& Position, const SSoftBodyParams& NewParams);

	// Advances bodies that may touch each other together, substep by substep. They must share the origin.
	static void Step(float DeltaTime, const Fvector& Gravity, const xr_vector<CSoftBodySolver*>& Solvers, xr_vector<CSoftBodyPair>& Pairs, xr_vector<SSoftBodyRigid>& Rigids);

	// Keeps local coordinates small: substep velocities need sub-micron positions,
	// which float world coordinates cannot provide hundreds of meters from zero.
	void Rebase();
	void SetOrigin(const Fvector& NewOrigin);

	// How far any particle can get from its current position in one step, radius included.
	float Reach(float DeltaTime, const Fvector& Gravity) const;
	// The same for two bodies: only the motion relative to a common velocity brings them together.
	Fvector GetMeanVelocity() const;
	float GetRelativeMove(float DeltaTime, const Fvector& Reference) const;
	float GetMass() const;
	Fbox GetBounds() const;
	bool IsInside(const Fvector& Point) const;
	bool IsValid() const;
	float GetPeakSpeed() const { return PeakSpeed; }

	const Fvector& GetOrigin() const { return Origin; }
	const xr_vector<Fvector>& GetPositions() const { return Positions; }
	const xr_vector<Fvector>& GetVelocities() const { return Velocities; }
	const xr_vector<u32>& GetSurfaceParticles() const { return SurfaceParticles; }

	// Surroundings of the body, filled by the caller before every step.
	xr_vector<STriangle> Triangles;
	xr_vector<SSoftBodyRigidContact> RigidContacts;

private:
	// Edge (2 vertices, length) or tetrahedron (4 vertices, volume).
	template <size_t Count>
	struct TConstraint
	{
		u32 Vertices[Count];
		float Rest;
	};

	// Four constraints without common vertices, solved at once with SIMD.
	template <size_t Count>
	struct TBatch
	{
		u32 Vertices[Count][4];
		float InvMasses[Count][4];
		float Rest[4];
	};

	struct STriangleContact
	{
		u32 Particle;
		u32 Triangle;
	};

	struct SFace
	{
		u32 Vertices[3];	// the normal looks outside
	};

	u32 GetSubsteps(float DeltaTime, const Fvector& Gravity) const;
	void CollectLevelContacts(float Range);
	void Predict(float DeltaTime, const Fvector& Gravity);
	void LimitMoves();
	void SolveRigids(xr_vector<SSoftBodyRigid>& Rigids, float DeltaTime);
	void MoveSurfaces(const xr_vector<SSoftBodyRigid>& Rigids, float DeltaTime);
	void SolveLevel(float DeltaTime);
	void UpdateVelocities(float DeltaTime);

	// Full batches are moved to the front of the list, the rest stays at the end for the scalar code.
	template <size_t Count>
	static void MakeBatches(xr_vector<TConstraint<Count>>& Constraints, const xr_vector<float>& InvMasses, xr_vector<TBatch<Count>>& Batches);

	void SolveEdges(float Compliance);
	void SolveVolumes(float Compliance);
	void SolveTriangle(const STriangleContact& Contact, const STriangle& Triangle, float DeltaTime);
	void SolveRigid(const SSoftBodyRigidContact& Contact, const Fvector& Surface, SSoftBodyRigid& Rigid, float DeltaTime);

	SSoftBodyParams Params;
	Fvector Origin;
	float PeakSpeed = 0.f;
	xr_vector<Fvector> Positions;
	xr_vector<Fvector> Previous;
	xr_vector<Fvector> Velocities;
	xr_vector<float> InvMasses;
	xr_vector<TConstraint<2>> Edges;
	xr_vector<TConstraint<4>> Tets;
	xr_vector<TBatch<2>> EdgeBatches;
	xr_vector<TBatch<4>> TetBatches;
	xr_vector<u32> SurfaceParticles;
	xr_vector<SFace> SurfaceFaces;
	xr_vector<STriangleContact> TriangleContacts;
	xr_vector<Fvector> ContactSurfaces;
};

// Contacts between two soft bodies: particles of each one against surface triangles of the other.
class CSoftBodyPair final
{
public:
	CSoftBodyPair(CSoftBodySolver& First, CSoftBodySolver& Second);

	void Collect(float DeltaTime);
	void Solve(float DeltaTime);

private:
	struct SContact
	{
		u32 Particle;
		u32 Face;
	};

	// Particles of one body near the other one.
	struct SSide
	{
		CSoftBodySolver* Owner;
		CSoftBodySolver* Other;
		xr_vector<SContact> Contacts;
		xr_vector<u32> Inside;	// already in the other body at the start of the step
		Fvector EscapeVelocity;
	};

	static void CollectSide(SSide& Side, float Gap, float Move);
	static u32 FindTouching(const SSide& Side, const SContact* Contacts);
	static void SolveContact(const SSide& Side, const SContact& Contact, float DeltaTime);
	static void PushOut(const SSide& Side, float DeltaTime);
	void ResolveOverlap();

	SSide Sides[2];
};
