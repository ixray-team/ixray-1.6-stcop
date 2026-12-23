#pragma once

#include "HudAnimatorManager.h"
#include "player_hud.h"
#include "InertionData.h"
#include "../xrUI/Widgets/UIMessages.h"

class CHudPdaAnimator final : public CHudStateAnimator
{
public:
	CHudPdaAnimator(CHudAnimatorManager* manager, const shared_str& pda_section);
	~CHudPdaAnimator() override;
	IRenderVisual* WorldVisual(Fmatrix& Transform) const;

	enum EPdaStates : u8
	{
		eBlowout = eLastAnimatorState + 1,
		eAimStart,
		eAimEnd,
	};

	virtual void Load() override;
	virtual void Update();
	virtual void StopAnimator() override;
	virtual float GetHudFov() const override;
	virtual void SwitchAnimator() override;
	bool SwitchZoom();
	virtual bool CanSprint() const override { return m_bCanSprint && !m_bIsZoomed && (GetState() == eIdle || GetState() == eSprintStart); }
	bool IsZoomed() const { return m_bIsZoomed; }

	virtual bool InputKeyPress(int cmd) override;

	virtual EHudOffsetType GetCurrentHudOffsetIdx() const;
	virtual void UpdateHudAdditonal(Fmatrix&) override;

	virtual CHudPdaAnimator* cast_pda_animator() { return this; }
	static float GetPDAScreen_kx();
	static float GetPDAFontScale();
	static const char* GetConfiguredSection();
	static void SelectMode();
	static bool Is3DMode() { return Selected3DMode; }

private:
	void PlayWorldMotion(u8 State);
	IRenderVisual* WorldModel = nullptr;
	shared_str WorldBone;
	Fmatrix WorldOffset;

	static inline bool Selected3DMode = false;
	static inline float SelectedScreenKx = 1.0f;

protected:
	//void OnMotionMark(const motion_marks& mark);
	virtual void OnAnimationEnd(u8 state) override;
	virtual void OnStateSwitch(u8 state) override;
	virtual void PlayAnimIdle() override;
	virtual bool TryPlayAnimIdle() override;

	virtual shared_str SetCurrentStateAnimation(const shared_str& anim_name) override;

	float m_fBlowoutLevel = 1000.0f;
	float m_fZoomRotateTime = 0.25f;
	float m_fZoomRotationFactor = 0.0f;
	float m_fHudFovZoomFactor = 1.0f;

	bool m_bNeedBlowoutAnim = false;
	bool m_bIsZoomed = false;
	bool m_bIsEnabled = false;
	bool m_bZoomPending = false;

	InertionData m_base_inertion;
	InertionData m_zoom_inertion;

	float m_thumb_rot[2]{};
	shared_str m_joystick_bone;
	u16 m_joystick = BI_NONE;

private:
	bool LeftButtonDown = false;
	bool RightButtonDown = false;
	Fvector2 CursorDelta;
	Fvector2 FilteredInput;
	Fvector2 JoystickTilt;
	float ButtonPress = 0.f;

	void UpdateJoystick(bool AcceptInput);
	static void JoystickCallback(CBoneInstance* B);

public:
	void OnMouseAction(EUIMessages MouseAction);
};
