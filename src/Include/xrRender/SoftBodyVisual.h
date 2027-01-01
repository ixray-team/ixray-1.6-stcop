#pragma once

// Model with a tetrahedral mesh inside. The simulation moves the vertices of the tetrahedra,
// the renderer bends the visible surface after them.
class ISoftBodyVisual
{
public:
	virtual ~ISoftBodyVisual() = default;

	// Rest shape in the model space.
	virtual const xr_vector<Fvector>& GetTetVertices() const = 0;
	// Four indices per tetrahedron.
	virtual const xr_vector<u32>& GetTetIndices() const = 0;

	// Current vertices of the tetrahedra relative to Transform, which the object is drawn with.
	// Call once per frame and only when something moved: a skipped frame means standing still.
	virtual void SetPose(const xr_vector<Fvector>& Positions, const Fmatrix& Transform) = 0;
};
