#pragma once

#include "ScopeLens.h"

class CScopeCamera final
{
public:
	void Build(float RequestedFOV, const std::optional<SScopeLensRect>& Lens, float RasterScale);
	void NarrowZFillProject(Fmatrix& ZFillProject) const;

	float GetScale() const { return Scale; }
	const Fvector2& GetEyeShift() const { return EyeShift; }
	const Irect* GetLensRect() const { return UseScissor ? &LensRect : nullptr; }
	float GetFOV() const { return FOV; }
	float GetDetailFOV() const { return DetailFOV; }
	const Fmatrix& GetProject() const { return Project; }
	const Fmatrix& GetInverseProject() const { return InverseProject; }
	const Fmatrix& GetViewProjection() const { return ViewProjection; }
	const Fmatrix& GetCullTransform() const { return CullTransform; }
	const Irect* GetScissor() const { return UseScissor ? &Scissor : nullptr; }

private:
	void FitToLens(const SScopeLensRect& Lens);

	Fvector2 EyeShift{};
	Fmatrix LensProject{};
	Fmatrix Project{};
	Fmatrix InverseProject{};
	Fmatrix ViewProjection{};
	Fmatrix CullRemap{};
	Fmatrix CullTransform{};
	Irect Scissor{};
	Irect LensRect{};
	float Scale = 1.0f;
	float FOV = 0.0f;
	float DetailFOV = 0.0f;
	bool UseScissor = false;
};

class CScopeCameraOverride final
{
public:
	CScopeCameraOverride(const CScopeCamera& Camera, const Fmatrix& ProjectOld);
	~CScopeCameraOverride();

	CScopeCameraOverride(const CScopeCameraOverride&) = delete;
	CScopeCameraOverride& operator=(const CScopeCameraOverride&) = delete;

private:
	Fvector Jitter;
};
