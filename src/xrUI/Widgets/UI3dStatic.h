#pragma once
#include "UIStatic.h"
#include "../../xrEngine/VisMask.h"

class IRenderVisual;
class IKinematics;

class UI_API CUI3dStatic : 
    public CUIStatic
{
	typedef CUIStatic inherited;

public:

					CUI3dStatic		();
	virtual			~CUI3dStatic	();

	IC void			SetXYZ			(Fvector& _xyz) { mRotate.setXYZ(_xyz); }
	IC void			SetXYZ			(float x, float y, float z) { mRotate.setXYZ(x, y, z); }
	
	IC void			SetHPB			(Fvector& _hpb) { mRotate.setHPB(_hpb.x, _hpb.y, _hpb.z); }
	IC void			SetHPB			(float h, float p, float b) { mRotate.setHPB(h, p, b); }

	Fvector			GetXYZ			() const;
	Fvector			GetHPB			() const;

			void	SetVisual		(IRenderVisual* pVisual);
			void	SetVisual		(const shared_str& cVisualName);
	void SetIconVisual(const shared_str& Name);
	void CaptureIconBones();

	void Draw() override;

	void SetScaleFactor(float fScale) { fScaleFactor = fScale; }
	void SetIconOffset(const Fvector2& Offset) { IconOffset = Offset; }
	void SetIconAlignLeft(bool Enabled) { AlignIconLeft = Enabled; }
	void SetIconUseGeometryBounds(bool Enabled) { UseGeometryBounds = Enabled; }
	void SetViewportAspect(float Aspect)
	{
		fViewportAspect = Aspect;
		mProject.build_projection(fViewportFOV, fViewportAspect, fViewportNear, 20.0f);
	}
	const Fvector2& GetIconOffset() const { return IconOffset; }
	float GetScaleFactor() { return fScaleFactor; }
	void SetCaptMoving(bool bMoving) { m_bCaptMoving = bMoving; }
	bool IsCaptMoving() { return m_bCaptMoving; }

	IRenderVisual* GetVisual();
	void SetBonesVisible(IKinematics* pVisual);

protected:
	static Fbox GetModelBounds(IRenderVisual& Visual, const Fmatrix& Rotation, bool IncludeBonesWithoutShapes = false);
	Fvector2 GetIconViewportSize(const Fvector2& Size) const;

	IRenderVisual* pCurrentVisual = nullptr;
	bool IsCachedIcon = false;
	VisMask IconBones;
	void ReleaseVisual();
	void ApplyIconBones();

	float fViewportNear, fViewportDist, fViewportAspect;
	float fViewportFOV, fViewportSize;
	bool m_bCaptMoving;

	Fmatrix mView, mInvView, mProject, mRotate;
	float fScaleFactor;
	Fvector2 IconOffset{};
	bool AlignIconLeft = false;
	bool UseGeometryBounds = false;
};
