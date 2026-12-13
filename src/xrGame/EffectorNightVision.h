#pragma once

#include "HudSound.h"
#include "PostprocessAnimator.h"

class CActor;
class CUIGameCustom;

extern int g_NightVisionProcedural;

class CNightVisionEffector
{
	CActor*					m_pActor = nullptr;
	HUD_SOUND_COLLECTION	m_sounds;
	RStringVec				m_disabled_maps = {};
	bool					m_bNightVisionOn = false;
	bool ShaderNightVision = false;
	u16 TargetIds[8]{};
	u32 TargetsFrame = 0;
	void UpdateTargets(bool Enabled);
	// Sections with procedural_nvg_postprocessing can switch between it and the stock effect.
	Fvector4 StockPostprocess{};
	Fvector4 ProceduralPostprocess{};
	bool HasProcedural = false;
	bool IsProcedural() const;
	void ApplyPostprocess() const;
public:

	enum EPlaySounds
	{
		eStartSound = 0,
		eStopSound,
		eIdleSound,
		eBrokeSound
	};

			CNightVisionEffector(CActor* actor);
			~CNightVisionEffector();
	void	Start(const shared_str& sect, bool play_sound, const Fcolor& color);
	void	Stop(const float factor, bool play_sound = true);
	bool	IsActive();
	void	PlaySounds(EPlaySounds which);
	void	SwitchNightVision();
	void	SwitchNightVision(bool vision_on, bool use_sounds = true);
	bool	GetStatus() const { return m_bNightVisionOn; }
	void UpdateMask(CUIGameCustom& GameUI);
};

XREFLECT(Component)
struct TWeaponNightVision
{
private:
	bool m_bNightVisionOn = false;
	XPROPERTY(Debug, Name="NightVision Section")
	shared_str m_section;
	xr_unique_ptr<CPostprocessAnimator> ScopeAnimator;

public:
	void EndComponent();

	void Load(const shared_str& sect);
	void UpdateScopePostprocess(float Factor);
	void SwitchNightVision(bool vision_on);
	bool IsActive();
	bool GetStatus() const { return m_bNightVisionOn; }

private:
	XCOMPONENT_BODY(TWeaponNightVision)
};