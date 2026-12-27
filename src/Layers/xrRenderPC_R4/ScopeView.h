#pragma once

#include "ScopeLens.h"
#include "ScopeCamera.h"

class CRender;

class CScopeResolution final
{
public:
	float Update(float TargetMs, float FrameMs);

private:
	float Target = 0.0f;
	float Scale = 1.0f;
	float Total = 0.0f;
	u32 Samples = 0;
};

class CScopeView final
{
public:
	void CaptureLens(R_dsgraph::mapHUD_T& LensNodes) { Lens.Capture(LensNodes); }

	bool Prepare();
	void Render(CRender& Renderer);
	void RenderHud(CRender& Renderer);
	void RenderSortedHud(CRender& Renderer);

	void DropHistory() { HistoryValid = false; }
	void Reset();

	bool IsRendering() const { return Rendering; }
	bool DrawsHud() const { return Rendering && HudNear > 0.0f; }
	const Fmatrix& GetHudInverseProject() const { return HudInverseProject; }
	const CScopeCamera& GetCamera() const { return Camera; }
	const Fvector4& GetHistoryRect() const { return HistoryRect; }

private:
	void SetupHistoryRect(bool HasHistory);

	CScopeLens Lens;
	CScopeCamera Camera;
	CScopeResolution Resolution;
	Fmatrix ProjectOld{};
	Fmatrix ProjectOldUsed{};
	Fmatrix HudProject{};
	Fmatrix HudSortedProject{};
	Fmatrix HudInverseProject{};
	float HudNear = 0.0f;
	Fvector4 HistoryRect{};
	Fvector4 PreviousRect{};
	u32 LastFrame = 0;
	bool HistoryValid = false;
	bool Rendering = false;
};
