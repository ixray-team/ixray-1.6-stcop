#pragma once

class CRenderTarget;
class CScopeCamera;

class CScopePasses final
{
public:
	explicit CScopePasses(CRenderTarget& Owner) : Owner(Owner) {}

	void CreateShaders();

	void BeginFrame();

	void StoreView(const CScopeCamera& Camera);
	void PrepareLensColor(bool HasLens, bool LensOnly);
	void StoreMainViewIfMissing(bool Color, bool Velocity);
	bool HasView() const { return ViewWritten; }

	bool HasLensMask() const { return LensMaskWritten; }
	void BeginLensDraw();
	void Composite();
	const ref_rt& GetReactiveMask() const;

	void CopySceneColor(IRHISurface* Destination, IRHISurface* Source) const;
	void SetScissor(const Irect* Rect);
	void ApplyScissor();

	ref_rt LensMask;
	ref_rt View;
	ref_rt ViewVelocity;

private:
	void CopyView(bool Color, bool Velocity, const Irect* Rect = nullptr);
	void Blur();
	void DrawUI();
	void SetFullscreenTarget(const ref_rt& Target);
	static void DisableScissor();

	CRenderTarget& Owner;
	ref_rt BlurHorizontal;
	ref_rt BlurVertical;
	ref_shader UIShader;
	ref_shader BlurShader;
	Irect Scissor{};
	bool ScissorActive = false;
	bool ViewWritten = false;
	bool LensMaskWritten = false;
};
