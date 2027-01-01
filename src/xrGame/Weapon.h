#pragma once

#include "../xrPhysics/PhysicsShell.h"
#include "WeaponAmmo.h"

#include "ShootingObject.h"
#include "hud_item_object.h"
#include "Actor_Flags.h"
#include "../Include/xrRender/KinematicsAnimated.h"
#include "firedeps.h"
#include "game_cl_single.h"
#include "first_bullet_controller.h"

#include "CameraRecoil.h"
#include "Actor.h"
#include "script_game_object.h"
#include "Scope.h"
#include "Descs/WeaponDesc.h"
#include "CameraRig.h"

#include "../xrScripts/script_export_space.h"

struct TScopeLensZoom;

class CEntity;
class ENGINE_API CMotionDef;
class CSE_ALifeItemWeapon;
class CSE_ALifeItemWeaponAmmo;
class CWeaponMagazined;
class CWeaponMagazinedWGrenade;
class CWeaponBinoculars;
class CWeaponKnife;
class CWeaponBM16;
class CWeaponRPG7;
class CWeaponRG6;
class CWeaponPistol;
class CParticlesObject;
class CSilencer;
class CGrenadeLauncher;
class CUIStatic;
class CFlamethrower;
struct TAmmoBones;
struct THudCartridges;
class CTacticalFlashLaser;

constexpr bool IsJamReload(xr_string_view Animation)
{
	return Animation.starts_with("anm_reload_jammed") || Animation.starts_with("anm_reload_misfire");
}

constexpr bool IsShotCasing(xr_string_view Animation)
{
	return Animation == "anm_shoot" || Animation.starts_with("anm_shoot_");
}

class CWeapon : public CHudItemObject,
				public CShootingObject
{
	using inherited = CHudItemObject;
	CEntityAlive* WeaponOwner = nullptr;

protected:
	friend struct TAmmoBones;
	friend struct THudCartridges;

public:
	CWeapon();
	virtual ~CWeapon () override;
	ICF CEntityAlive* Owner() const { return WeaponOwner; }

	// Generic
	virtual void			Load				(const char* section) override;

	virtual bool			net_Spawn			(CSE_Abstract* DC) override;
	virtual void			net_Destroy			() override;
	virtual void			net_Export			(NET_Packet& P) override;
	virtual void			net_Import			(NET_Packet& P) override;
	virtual void			net_Relcase			(CObject* object) override;

	virtual bool			AlwaysTheCrow       () override;
	virtual CWeapon			*cast_weapon			() override {return this;}
	virtual CWeaponBinoculars* cast_weapon_binoculars() override { return nullptr; }
	virtual CWeaponKnife* cast_weapon_knife() override { return nullptr; }
	virtual CWeaponMagazined* cast_weapon_magazined() override { return nullptr; }
	virtual CWeaponMagazinedWGrenade* cast_weapon_magazined_w_grenade() override { return nullptr; }
	virtual CWeaponBM16* cast_weapon_bm16() override { return nullptr; }
	virtual CWeaponRPG7* cast_weapon_rpg7() override { return nullptr; }
	virtual CWeaponRG6* cast_weapon_rg6() override { return nullptr; }
	virtual CWeaponShotgun* cast_weapon_shotgun() override { return nullptr; }
	virtual CFlamethrower* cast_flamethrower() override { return nullptr; }


	// serialization
	virtual void ReloadConfig();
	virtual void save(NET_Packet& output_packet) override;
	virtual void			load				(IReader &input_packet) override;
	virtual void Serialize(ISaveObject& Object) override;
	virtual bool			net_SaveRelevant	()	override							{return inherited::net_SaveRelevant();}

	virtual void			UpdateCL			() override;
	virtual void			shedule_Update		(u32 dt) override;
	virtual bool			register_schedule() const override {return false;};
	virtual void			renderable_Render() override;
	virtual void			OnAttachmentInc(PIItem item) override;
	virtual void			OnAttachmentDec(PIItem item) override;

	PIItem					m_muzzle = nullptr;
	PIItem					m_grenade_launcher = nullptr;
	bool					RemovesGrenadeLauncher(PIItem item) const;
	xr_vector<PIItem>		m_sights;
	u32						m_sight_idx = 0;
	xr_vector<CTacticalFlashLaser*> m_flash_lasers = {};
	bool					SwitchFlashLasers(bool Torch);
	PIItem ActiveSightAttachment() const;
	PIItem m_magnifier = nullptr;
	bool CanUseMagnifier() const;
	PIItem ActiveMagnifier() const;
	void UpdateSight(PIItem PreviousSight);
	void RefreshSightZoom();
	void					UpdateBoneAiming(Fvector& HudOffset);
	PIItem					AimBone(attachable_hud_item* Item, Fmatrix& Local);
	static xr_optional<float> SightAimBoneZOffset(PIItem Sight);
	bool					SightLocal(attachable_hud_item* Item, PIItem Sight, Fmatrix& Local);
	bool					CanSwitchSight() const;
	bool					IsAlterZoomBlocked() const;
	void					UpdateAimRestMotion(attachable_hud_item* Item);
	float					AimLayerProgress(const shared_str& Name, const Fmatrix& Layer) const;
	bool					AimLayer(const shared_str& Name) const;
	bool					AimLayered() const;
	void					AimLayerPath(const shared_str& Name, float Scale, Fmatrix& Layer) const;
	SHudAimAlign			AimAlign;

	virtual void			render_hud_mode		() override;
	virtual bool			need_renderable		() override;

	virtual void			render_item_ui		() override;
	virtual bool			render_item_ui_query() override;
	bool ScopeEffectQuery();
	bool ScopeUIQuery();
	void RenderScopeUI();

	virtual void			OnH_B_Chield		() override;
	virtual void			OnH_A_Chield		() override;
	virtual void			OnH_B_Independent	(bool just_before_destroy) override;
	virtual void			OnH_A_Independent	() override;
	virtual void			OnEvent				(NET_Packet& P, u16 type) override;// {inherited::OnEvent(P,type);}

	virtual void			OnMoveToRuck		(const SInvItemPlace& prev) override;

	virtual void			reinit				() override;
	virtual void			reload				(const char* section) override;
	virtual void			create_physic_shell	() override;
	virtual void			activate_physic_shell() override;
	virtual void			setup_physic_shell	() override;

	virtual void			OnActiveItem		() override;
	virtual void			OnHiddenItem		() override;
	virtual bool			SendDeactivateItem	(bool Force) override;

	virtual bool			can_kill			() const override;
	virtual CInventoryItem	*can_kill			(CInventory *inventory) const override;
	virtual const CInventoryItem *can_kill		(const xr_vector<const CGameObject*> &items) const override;
	virtual bool			ready_to_kill		() const override;
	virtual bool			NeedToDestroyObject	() const override;
	virtual ALife::_TIME_ID	TimePassedAfterIndependant() const override;
	virtual float GetHudFov() override;

	const CameraRecoil& getCameraRecoil(void) const;
	const CameraRecoil& getCameraZoomRecoil(void) const;
	CameraRecoil& getCameraRecoil() { return cam_recoil; }
	CameraRecoil& getCameraZoomRecoil() { return zoom_cam_recoil; }
	bool IsUIForceHiding();
	bool IsCollimatorInstalled() const;
	bool IsHudModelForceUnhide() const;
	bool IsUIForceUnhiding() const;
	bool ScopeFit(CScope*) const;

	virtual void on_a_hud_attach() override;
	
	SBlendParams m_sAimBlendParams[3], m_sGLAimBlendParams[3], m_sSafemodeBlendParams[3], m_sFakeShootBlendParams, m_sTacticalSwitchBlendParams;

	virtual void OnBlendEnd(u8 state) override;
	virtual void OnBlendStart(u8 state) override;

protected:
	//время удаления оружия
	ALife::_TIME_ID			m_dwWeaponRemoveTime;
	ALife::_TIME_ID			m_dwWeaponIndependencyTime;
	float m_fHudFovZoomFactor;
	float m_fHudFovGLZoomFactor;
	float m_HudFovZoom;
	virtual bool			IsHudModeNow		() override;
	bool m_Allow3DScope = false;
	bool ScopePictureInPicture = false;
public:
	void					signal_HideComplete	();
	virtual bool			Action(u16 cmd, u32 flags) override;

	enum EWeaponStates : u8
	{
		eFire = eLastBaseState + 1,
		eFire2,
		eReload,
		eMisfire,
		eSwitch,
		eSwitchMode,
		eEmptyClick,
		eDevice,
		eLightMis,
		eKick,
		eMagCheck,
		eFiremodeCheck,
		eLoadChamber,
		eUnloadChamber,
		eChamberCheck,
		ePump,
		eSafemodeSwitch,
		eSuicide,
		eSuicideStop,
	};

	enum EWeaponSubStates : u8
	{
		eSubstateReloadBegin = 0,
		eSubstateReloadInProcess,
		eSubstateReloadEnd,
	};

	enum { undefined_ammo_type = u8(-1) };

	IC bool					IsValid				()	const		{	return AmmoElapsed.MagazineElapsed;						}
	// Does weapon need's update?
	bool					IsUpdating			();


	virtual bool			IsMisfire			() const;
	bool					CheckForMisfire		();


	bool					AutoSpawnAmmo		() const		{ return m_bAutoSpawnAmmo; };
	bool					IsTriStateReload	() const		{ return m_bTriStateReload;}
	EWeaponSubStates		GetReloadState		() const		{ return (EWeaponSubStates)m_sub_state;}
	u8						m_sub_state = eSubstateReloadBegin;
protected:
	bool					m_bTriStateReload = false;
	// a misfire happens, you'll need to rearm weapon
	bool					bMisfire = false;

	bool					m_bAutoSpawnAmmo;
public:
	ICF bool IsGrenadeLauncherAttached() const
	{
		return m_grenade_launcher || (ALife::eAddonAttachable == m_eGrenadeLauncherStatus &&
				0 != (m_flagsAddOnState & CSE_ALifeItemWeapon::eWeaponAddonGrenadeLauncher)) ||
			   ALife::eAddonPermanent == m_eGrenadeLauncherStatus;
	}

	ICF bool IsScopeAttached() const
	{
		return !m_sights.empty() || (ALife::eAddonAttachable == m_eScopeStatus &&
				0 != (m_flagsAddOnState & CSE_ALifeItemWeapon::eWeaponAddonScope)) ||
			   ALife::eAddonPermanent == m_eScopeStatus;
	}
			
	ICF bool IsSilencerAttached() const
	{
		return m_muzzle && m_muzzle->ItemDesc().m_silencer || (ALife::eAddonAttachable == m_eSilencerStatus &&
				0 != (m_flagsAddOnState & CSE_ALifeItemWeapon::eWeaponAddonSilencer)) ||
			   ALife::eAddonPermanent == m_eSilencerStatus;
	}

	ICF bool IsGrenadeLauncherAttachable() const
	{
		return (ALife::eAddonAttachable == m_eGrenadeLauncherStatus);
	}
	ICF bool IsScopeAttachable() const
	{
		return (ALife::eAddonAttachable == m_eScopeStatus);
	}
	ICF bool IsSilencerAttachable() const
	{
		return (ALife::eAddonAttachable == m_eSilencerStatus);
	}

	ICF bool IsGrenadeLauncherPermanent() const
	{
		return (ALife::eAddonPermanent == m_eGrenadeLauncherStatus);
	}
	ICF bool IsScopePermanent() const
	{
		return (ALife::eAddonPermanent == m_eScopeStatus);
	}
	ICF bool IsSilencerPermanent() const
	{
		return (ALife::eAddonPermanent == m_eSilencerStatus);
	}

			
	ICF ALife::EWeaponAddonStatus	get_GrenadeLauncherStatus	() const { return m_eGrenadeLauncherStatus; }
	ICF ALife::EWeaponAddonStatus	get_ScopeStatus				() const { return m_eScopeStatus; }
	ICF ALife::EWeaponAddonStatus	get_SilencerStatus			() const { return m_eSilencerStatus; }

	virtual bool NeedMovementBlend() const override;
	bool AllowSafemode() const;

	bool Allow3DScopes() const;
	bool UseScopePictureInPicture() const;
	virtual bool UseScopeTexture();

		struct SRecoilPoint {
			float x; 
			float y; 
		};

		struct SRecoilPattern
		{
			shared_str name;
			xr_vector<SRecoilPoint> bullet_patterns;
			u32 current_bullet;

			SRecoilPattern() : current_bullet(0) {}
		};

		// Данные паттернов
		SRecoilPattern m_hipfire_pattern;
		SRecoilPattern* m_current_pattern = nullptr;

		void LoadRecoilPatterns(const char* section);
		void LoadShootingParams(const char* section);
		void LoadVfxScales(const char* section);
		void ApplyPattern();
		void StopPattern();
		// для доступа к паттерну отдачи
		bool GetCurrentRecoilPattern(float& out_x, float& out_y);

		float GetAddonRecoil() const;
		float m_fGrenadeAttachedRecoil = 1.0f;

		struct scope_recoil_params
		{
			float           m_fScopeAttachedRecoil = 1.0f;
			float           m_fScopeAttachedRecoilReduction = 1.0f;
		} m_scope_recoil;

protected:
	// Вспомогательные методы
	void LoadBulletPattern(const char* section, const char* line, SRecoilPattern& pattern);
	void StartRecoilPattern();
	SRecoilPattern* GetPatternByName(const shared_str& name);

	struct ReloadShellBinding
	{
		shared_str Animation;
		shared_str Mark;
		shared_str Bone;
		shared_str ShellSection;
#ifdef DEBUG_DRAW
		shared_str Parameters;
		bool Edited = false;
#endif
		Fvector Direction = zero_vel;
		xr_optional<float> Speed;
		float Dispersion = 0.f;
		Fvector WorldDirection(CWeapon& Weapon, const Fmatrix& Pose, const Fvector& Linear) const;
	};

	xr_vector<ReloadShellBinding> ReloadShellBindings;
	shared_str ReloadShellHudSection;
	bool ReloadShellMarksAvailable = false;
	static bool ValidShellSection(const shared_str& Section);
	void LoadReloadShellBindings();
	bool HasReloadCasingMark(attachable_hud_item& Hud) const;
	shared_str CasingSection(bool Fired);
	const ReloadShellBinding* ShotCasing(const attachable_hud_item& Hud, const shared_str& Alias, const CMotionDef& Def, float Duration, float& Time) const;
	bool ScheduleShotCasing(const shared_str& Section);
	
	void SpawnAnimatedShell(const shared_str& Section, const Fmatrix& Pose, const Fvector& Linear, const Fvector& Angular,
		const ReloadShellBinding* Binding = nullptr);

	Fvector ParentLinearVelocity()
	{
		Fvector velocity = zero_vel;
		if (auto* parent = H_Parent())
		{
			if (auto* holder = parent->cast_physics_shell_holder())
				holder->PHGetLinearVell(velocity);
		}
		return velocity;
	}

public:
	void EjectReloadShells(const motion_marks& Mark, float Time);
#ifdef DEBUG_DRAW
	const auto& GetShellBindings() const { return ReloadShellBindings; }
	void DrawShellTuner(attachable_hud_item& Hud);
	void SaveShellSettings(CInifile& File) const;
	void PreviewShells(const CMotionDef& Def);
private:
	void DrawShellSelection(attachable_hud_item& Hud);
	void TestShell(const shared_str& Section, const ReloadShellBinding* Binding, float Time);
public:
#endif
	//обновление видимости для косточек аддонов
	void UpdateAddonsVisibility();
	void UpdateHUDAddonsVisibility();
	void ProcessScope();
	void UpdateScopePosition();
	virtual void UpdateBonePartAnimations() {}
	//инициализация свойств присоединенных аддонов
	virtual void InitAddons();

	//для отоброажения иконок апгрейдов в интерфейсе
	void LoadScopeXY();
	void LoadSilencerXY();
	void LoadGrenadeLauncherXY();

	ICF int GetScopeX() {return m_iScopeX;}
	ICF int GetScopeY() {return m_iScopeY;}
	ICF int	GetSilencerX() {return m_iSilencerX;}
	ICF int	GetSilencerY() {return m_iSilencerY;}
	ICF int	GetGrenadeLauncherX() {return m_iGrenadeLauncherX;}
	ICF int	GetGrenadeLauncherY() {return m_iGrenadeLauncherY;}
	ICF void SetScopeX(int value) {m_iScopeX = value;}
	ICF void SetScopeY(int value) {m_iScopeY = value;}
	ICF void SetSilencerX(int value) { m_iSilencerX = value; }
	ICF void SetSilencerY(int value) { m_iSilencerY = value; }
	ICF void SetGrenadeLauncherX(int value) { m_iGrenadeLauncherX = value; }
	ICF void SetGrenadeLauncherY(int value) { m_iGrenadeLauncherY = value; }



	const shared_str GetGrenadeLauncherName() const;
	const shared_str GetScopeName() const;
	const shared_str GetSilencerName() const;
	void UpdateAltScope();
	shared_str GetNameWithAttachmentScope();
	bool bReloadSectionScope(const char* section);
	bool bLoadAltScopesParams(const char* section);
	void LoadOriginalScopesParams(const char* section);
	void LoadCurrentScopeParams(const char* section);
	void CreateScopeUI(const shared_str& scope_tex_name);
	void LoadScopeEffects(const char* Section);
	void RefreshScopeDetector();
	void RefreshScopeNightVision();
	bool InstallScopeEffectsUpgrade(const char* Section, bool IsTest);


	IC void	ForceUpdateAmmo						()		{ m_BriefInfo_CalcFrame = 0; }

	u8		GetAddonsState						()		const		{return m_flagsAddOnState;};
	void	SetAddonsState						(u8 st)	{m_flagsAddOnState=st;}//dont use!!! for buy menu only!!!

	bool	NeedBlockSprint						() const;

	virtual void OnMotionMark(u8 state, const motion_marks&) override;

	bool IsJamProhibited();
	bool OnWeaponJam();
	bool CheckForMisfire_validate_NoMisfire();

	bool IsActionProcessing() const;
	bool CanAimNow();
	bool CanLeaveAimNow();

	struct light_misfire_params
	{
		float startcond = 1.0f;
		float endcond = 0.0f;
		float startprob = 1.0f;
		float endprob = 0.0f;
	} light_misfire;

	float ScopeAberration = 0.0f;


	struct fast_kick_params
	{
		shared_str material = "objects\\knife";
		int cnt = 1;
		float hp = 0.0f;
		float imp = 0.0f;
		ALife::EHitType htype = ALife::EHitType::eHitTypeWound;
		float hdist = 0.0f;
		float disp_hor = 0.0f;
		float disp_ver = 0.0f;
		float ap = EPS_L;
		float wallmark_size = 0.05f;
		bool bBlockQK = false;
		bool bBlockQKSil = false;
		bool bBlockQKScp = false;
		bool bBlockQKGL = false;
		bool bBlockQKGLM = false;
	} m_fast_kick_params;

	template <typename T>
	T* ScopeComponent() const
	{
		if constexpr (std::is_same_v<T, TScopeLensZoom>)
		{
			if (const PIItem Magnifier = ActiveMagnifier())
			{
				return Magnifier->object().GetComponent<T>();
			}

			if (m_magnifier != nullptr && ActiveSightAttachment() == m_magnifier)
			{
				return nullptr;
			}
		}

		const PIItem Sight = ActiveSightAttachment();
		const CInventoryItem* Self = this;
		return Sight && Sight != Self ? Sight->object().GetComponent<T>() : const_cast<CWeapon*>(this)->GetComponent<T>();
	}

	bool IsLensedScopeInstalled() const;
	bool DoesLensFrameAffectSensitivity() const;
	float GetLensFOV() const;
	float GetLensHudClip() const;
	void UpdateZoomCrosshairUI();
	void MakeWeaponKick(Fvector& pos, Fvector& dir);


	float m_fMisfireAfterProblemsLevel = 10.0f;
	float m_fRechargeTime = 0.0f;
	float m_fLastRechargeTime = 0.0f;
	float m_fSafeModeRotationFactor = 0.0f;
	float m_fSafeModeRotateTime = 0.25f;
	SHudSafemode Safemode;
	float AimReloadFovOut = 0.f;
	float AimReloadFovAdd = 0.f;
	float AimReloadLensOut = 0.f;



	bool bUpdateHUDBonesVisibility = false;
	u32 _last_update_time;
	u32 m_iLastShotTime = 0;

	xr_vector<std::pair<u8, u32>> m_mags_capacity{};

	bool bStopReloadSignal = false;
	bool m_bUseSilHud = false;
	bool m_bUseScopeHud = false;
	bool m_bUseGLHud = false;
	bool m_bIsAimStarted = false;
	bool m_bRestGlSil = false;
	bool m_bTacticalTorchStatus = false;
	bool m_bTacticalLaserStatus = false;
	bool m_bJustAfterReload = false;
	bool m_bIsPreloaded = false;
	bool m_bAddCartridgeInOpen = false;
	bool m_bBlockReload = false;
	bool m_bJamNotShot = true;
	bool m_bUseLightMis = false;
	bool m_bDisableLightMisDet = false;
	bool m_bNoJamFirstShot = false;
	bool m_bActorCanShoot = true;
	bool m_bIsAimAnimationPlaying = false;
	bool m_bBlockFiremodeinGLM = false;
	bool m_bNeedPumpReloadEnd = false;
	bool m_bGaussScheme = false;
	bool m_bGaussScreen = false;
	bool m_bUseRevolverScheme = false;
	bool m_bUseMosinScheme = false;
	bool m_AlterZoomAllowed = false;
	bool m_bAllowSafemode = false;
	bool m_bAimActions = false;
	bool NeedMisfireAmmo = false;
	bool DisableLastAmmoMisfire = false;
	bool DisableEmptyFiremode = false;
	bool DisableGrenadeChange = false;

	bool m_bHaveShell = false;
	bool m_bNeedPumpState = false;
	bool m_bIsPumpEnabled = false;

	s32	m_iAutoAimTime = 0;
	bool m_bAutoAimOnlyAlive = false;
	bool m_bAutoAimIgnoreDead = false;
	bool m_bAutoAimShotAfterKeyReleased = false;
	bool m_bAutoAimNeedReleaseShot = false;
	bool m_bAutoAimNeedAutoShot = false;
	bool m_bAutoAimShooted = false;
	s32 m_iAutoAimValidTime = 0;
	bool m_bAutoAimAutoShot = false;

	bool	IsAutoAimHaveTarget();
	s32		GetAutoAimPeriod() const;
	void	SetAutoAimStartTime(int cnt) { m_iAutoAimValidTime = cnt; }
	IC s32	GetAutoAimStartTime() const { return m_iAutoAimValidTime; }

	shared_str hud_silencer;
	shared_str hud_scope;
	shared_str hud_gl;
	RStringVec m_safemode_cams[2] = {};

	RStringVec m_aim_cams[2] = {};

	RStringVec m_shot_cams[2] = {};
	float CamShotVariation = 0.f;
	float CamShotSpeedVariation = 0.f;
	bool CamShotMirror = false;

	void LoadCamShotParams();

protected:
	bool m_bBlockUpdateAmmoBonesShooting = false;
	bool m_bUseLastAmmoType = false;
	bool m_bUseChamberInUpdateBones = false;

	//состояние подключенных аддонов
	u8 m_flagsAddOnState = 0;

	//возможность подключения различных аддонов
	ALife::EWeaponAddonStatus m_eScopeStatus = ALife::eAddonDisabled;
	ALife::EWeaponAddonStatus m_eSilencerStatus = ALife::eAddonDisabled;
	ALife::EWeaponAddonStatus m_eGrenadeLauncherStatus = ALife::eAddonDisabled;

	//названия секций подключаемых аддонов
	shared_str		m_sScopeName;
	shared_str		m_sSilencerName;
	shared_str		m_sGrenadeLauncherName;

	//смещение иконов апгрейдов в инвентаре
	int	m_iScopeX, m_iScopeY;
	int	m_iSilencerX, m_iSilencerY;
	int	m_iGrenadeLauncherX, m_iGrenadeLauncherY;

	struct SZoomParams
	{
		bool			m_bZoomEnabled;			//разрешение режима приближения
		bool			m_bHideCrosshairInZoom;

		bool			m_bIsZoomModeNow = false;		//когда режим приближения включен
		bool			m_bIsAltZoomModeNow = false;		//когда режим приближения включен
		float			m_fCurrentZoomFactor = g_fov;	//текущий фактор приближения
		float			m_fZoomRotateTime;		//время приближения
	
		float			m_fIronSightZoomFactor;	//коэффициент увеличения прицеливания
		float			m_fScopeZoomFactor;		//коэффициент увеличения прицела

		float			m_fZoomRotationFactor = 0.0f;
		float			m_fZoomRotationFactor2 = 0.0f;
		float			m_fLensFactor = 0.0f;
		
		bool			m_bUseDynamicZoom;
		shared_str		m_sUseZoomPostprocess;
		shared_str		m_sUseBinocularVision;

	} m_zoom_params;
	
		float			m_fRTZoomFactor; //run-time zoom factor
		CUIStatic*		m_UIScope = nullptr;

	InertionData	m_zoom_inertion;
	bool m_bIAmWeaponRPG7 = false;

protected:

	u8 m_LastShotAmmoType = 0;

	RStringVec m_bDefHideBones {}, m_bDefShowBones {}, m_bHideBonesOverride {}, m_bDefHideBonesGLAttached {},
		m_bHideBonesGLAttached {}, m_bHideBonesSilAttached {}, m_bHideBonesScopeAttached {},
		m_bHideBonesUpgrade {}, m_bScopeShowBones{}, m_bScopeHideBones{}, m_bShowBonesUpgToHide{}, m_bShowBonesUpgToShow{},
		m_bDefHideBonesSilencerAttached{}, m_bDefHideBonesScopeAttached{};

	bool m_bDisableFireModeAim = false;
	bool m_bIsReloaded = false;

	void HideOneUpgradeLevel(const char* section);
	void LoadUpgradeBonesToHide(const char* section, const char* line);
	u32 FakeReload();

public:
	virtual bool IsGrenadeMode() const { return false; }
	virtual void ForceUpdateHUD();

	bool SwitchZoom(u32 flags);
#if defined(IXRAY_UNIT_TEST)
	static bool ValidShellSectionForTest(const shared_str& section) { return ValidShellSection(section); }
	void SpawnShellForTest(const shared_str& section, const Fvector& position, const Fvector& velocity)
	{
		Fmatrix pose = Fidentity;
		pose.c = position;
		SpawnShell(section, { .Pose = pose, .LinearVelocity = velocity, .RefreshPoint = false });
	}
#endif

	IC bool					IsZoomEnabled		()	const		{return m_zoom_params.m_bZoomEnabled;}
	virtual	void			ZoomInc				();
	virtual	void			ZoomDec				();
	virtual void			OnZoomIn			();
	virtual void			OnZoomOut			();
	void					OnSafemodeOut		();
	void					ToggleSafemode		(CActor* pActor);
	bool					SafemodeFeedbackDeferred();
	bool					SprintEndsInSafemode() const;
	void					OnSprintToSafemode	();
	void					PlaySafemodeFeedback(bool entering);
	void					UpdateSafemodeFeedback(CActor* pActor);
	void					StartCamEffector	(const RStringVec& cams, bool hud_affect = true, int type_min = 32000, int type_max = 32999);
	IC virtual bool IsZoomed() const final { return m_zoom_params.m_bIsZoomModeNow; }
	IC		bool			IsAltZoomed			()	const		{return m_zoom_params.m_bIsAltZoomModeNow;}
	CUIStatic*				ZoomTexture			();	

	IC bool ZoomHideCrosshair() {
		CActor* pA = H_Parent() ? H_Parent()->cast_actor() : NULL;
		if (pA && pA->IsThirdPersonAimView() && !ZoomTexture())
			return false;
		return m_zoom_params.m_bHideCrosshairInZoom || ZoomTexture();
	}

	IC float				GetZoomFactor		() const		{return m_zoom_params.m_fCurrentZoomFactor;}
	IC float				GetRTZoomFactor		() const		{return m_fRTZoomFactor;}

	IC void					SetZoomFactor		(float f) 		{m_zoom_params.m_fCurrentZoomFactor = f;}

	virtual	float			CurrentZoomFactor	();
	//показывает, что оружие находится в соостоянии поворота для приближенного прицеливания
			bool			IsRotatingToZoom	() const		{	return (m_zoom_params.m_fZoomRotationFactor<1.f);}

	virtual EHudOffsetType GetCurrentHudOffsetIdx() const final;

	virtual float				Weight			() const override;
	virtual u32					Cost			() const override;

	virtual EHandDependence		HandDependence		()	const override {	return eHandDependence;}
			void				SetMisfireStatus	(bool b)		{ bMisfire = b; }
			THudLightLaser*		GetLightLaser		();

protected:
	u16 m_strap_bone0_id = BI_NONE;
	u16 m_strap_bone1_id = BI_NONE;

	bool m_strapped_mode_rifle = false;
	bool m_strapped_mode = false;

	bool m_can_be_strapped = false;
	bool m_can_be_strapped_rifle = false;

	const char* m_strap_bone0 = nullptr;
	const char* m_strap_bone1 = nullptr;

	// 0-используется без участия рук, 1-одна рука, 2-две руки
	EHandDependence eHandDependence = EHandDependence::hdNone;

public:
	struct SStrapParams
	{
		Fvector StrapPosition = zero_vel;
		Fvector StrapRotation = zero_vel;

		Fmatrix GetXFORM() const
		{
			Fmatrix Result;
			Result.setHPB(VPUSH(Fvector(StrapRotation).mul(PI / 180.0f)));
			Result.translate_over(StrapPosition);
			return Result;
		}

	} m_StrapOffset, m_StrapOffsetAlt, m_ActiveOffset;

	IC const char* strap_bone0() const { return m_strap_bone0; }
	IC const char* strap_bone1() const { return m_strap_bone1; }
	IC void strapped_mode(bool value) { m_strapped_mode = value; }
	IC bool strapped_mode() const { return m_strapped_mode; }
	IC bool strapped_mode_rifle() const { return m_strapped_mode_rifle; }

	void FirePoint(const Fmatrix& xform, const shared_str& bone_name, const Fvector& point, Fvector& result) const;

	const SWeaponDesc& WeaponDesc() const
	{
		VERIFY(CurrentWeaponDesc);
		return *CurrentWeaponDesc;
	}

private:
	firedeps				m_current_firedeps;

	struct AdditionalShell
	{
		shared_str PointKey;
		shared_str Section;
		Fvector WorldPoint;
		Fvector Direction;
		float Speed;
		float Dispersion;
		bool HasWorldPoint;
	};
	xr_vector<AdditionalShell> AdditionalShells;
	const AdditionalShell* FindAdditionalShell(const shared_str& Section) const;
	Fvector GetAdditionalShellEjectionPoint(const AdditionalShell& Shell, bool Invalidate = false);
	void LoadShellEjectionSettings(const char* section);
	void LoadAdditionalShells(const char* Section);

protected:
	void EjectAdditionalShells();
	void UpdateFireDependencies_internal(bool need_invalidate);
	virtual void UpdatePosition(const Fmatrix& transform);
	virtual void UpdatePosition_alt(const Fmatrix& transform);
	virtual void UpdateXForm() override;

	virtual void UpdateHudAdditonal(Fmatrix&) override;

	ICF void UpdateFireDependencies(bool need_invalidate)
	{
		UpdateFireDependencies_internal(need_invalidate);
	}

	virtual void LoadFireParams(const char* section) override;

	const SWeaponDesc* CurrentWeaponDesc = nullptr;

public:
	ICF const Fvector& get_LastFP(bool need_invalidate = false)
	{
		UpdateFireDependencies_internal(need_invalidate);
		return m_current_firedeps.vLastFP;
	}

	ICF const Fvector& get_LastFP2(bool need_invalidate = false)
	{
		UpdateFireDependencies_internal(need_invalidate);
		return m_current_firedeps.vLastFP2;
	}

	ICF const Fvector& get_LastFD(bool need_invalidate = false)
	{
		UpdateFireDependencies_internal(need_invalidate);
		return m_current_firedeps.vLastFD;
	}

	ICF const Fvector& get_LastSP(bool need_invalidate = false)
	{
		UpdateFireDependencies_internal(need_invalidate);
		return m_current_firedeps.vLastSP;
	}

	virtual const Fvector& get_CurrentFirePoint(bool need_invalidate = false) override
	{
		return get_LastFP(need_invalidate);
	}

	virtual const Fvector& get_CurrentFirePoint2(bool need_invalidate = false) override
	{
		return get_LastFP2(need_invalidate);
	}

	virtual const Fvector& get_CurrentShellPoint(bool need_invalidate = false) override
	{
		return get_LastSP(need_invalidate);
	}

	Fvector GetShellEjectionPoint(bool Invalidate = false) override
	{
		Fvector Point = get_CurrentShellPoint(Invalidate);
		if (GetHUDmode() && HudItemData())
		{
			Device.transform_hud2world(Point);
		}
		return Point;
	}

	Fvector GetShellEjectionPoint(const shared_str& ShellSection, bool Invalidate);
	const auto& GetAdditionalShells() const { return AdditionalShells; }

	virtual const Fmatrix& get_ParticlesXFORM(bool need_invalidate = false) override
	{
		UpdateFireDependencies(need_invalidate);
		return m_current_firedeps.m_FireParticlesXForm;
	}

	virtual void debug_draw_firedeps() override;

protected:
	virtual void			SetDefaults				();

	virtual bool			MovingAnimAllowedNow	() override;
	virtual void			OnStateSwitch			(u8 S) override;
	virtual bool			OverlayAllowed			(u8 Base, u8 Host) const override;

	virtual void			switch2_Suicide();
	virtual void			switch2_SuicideStop();

	//трассирование полета пули
	virtual	void			FireTrace			(const Fvector& P, const Fvector& D);
	virtual	void			FireTraceChamber			(const Fvector& P, const Fvector& D);
	virtual float			GetWeaponDeterioration	();

	virtual void			FireStart			() override {CShootingObject::FireStart();}
	virtual void			FireEnd				() override;

	virtual void			Reload				();
    

	// обработка визуализации выстрела
	virtual void			OnShot				(){};
	virtual void			AddShotEffector		();
	virtual void			RemoveShotEffector	();
	virtual	void			ClearShotEffector	();
	virtual	void			StopShotEffector	();

public:
	float					GetBaseDispersion	(float cartridge_k);
	float					GetFireDispersion	(bool with_cartridge, bool for_crosshair = false);
	float getFireDispersionConditionFactor(void) const;
	void setFireDispersionConditionFactor(float value);

	virtual float			GetFireDispersion	(float cartridge_k, bool for_crosshair = false);
	virtual	int				ShotsFired			() { return 0; }
	virtual	int				GetCurrentFireMode	() { return 1; }

	//параметы оружия в зависимоти от его состояния исправности
	float					GetConditionDispersionFactor	() const;
	float					GetConditionMisfireProbability	() const;
	virtual float			GetConditionToShow				() const override;

	IC virtual void SetNextState(u8 v) final;

	CameraRecoil			cam_recoil;			// simple mode (walk, run)
	CameraRecoil			zoom_cam_recoil;	// using zoom =(ironsight or scope)

	float SuicideDelay = 0.1f;
	float ControllerShootGLMinDist = 10.0f;
	float ControllerShootExplMinDist = 10.0f;

	bool ControllerCanSwitchGL = false;
	bool ControllerCanShootGL = false;
	bool SuicideByAnimation = false;

	virtual void StopShooting();

protected:
	bool					useLegacyMisfire = false;
	//фактор увеличения дисперсии при максимальной изношености 
	//(на сколько процентов увеличится дисперсия)
	float					fireDispersionConditionFactor;
	//вероятность осечки при максимальной изношености

	// CS System
	float					misfireProbability;
	float					misfireConditionK;
	// CoP system
	float misfireStartCondition;			//изношенность, при которой появляется шанс осечки
	float misfireEndCondition;				//изношеность при которой шанс осечки становится константным
	float misfireStartProbability;			//шанс осечки при изношености больше чем misfireStartCondition
	float misfireEndProbability;			//шанс осечки при изношености больше чем misfireEndCondition
	float conditionDecreasePerQueueShot;	//увеличение изношености при выстреле очередью
	float conditionDecreasePerShot;			//увеличение изношености при одиночном выстреле

public:
	float GetMisfireStartCondition	() const {return misfireStartCondition;};
	float GetMisfireEndCondition	() const {return misfireEndCondition;};

protected:
	struct SPDM
	{
		float					m_fPDM_disp_base			;
		float					m_fPDM_disp_vel_factor		;
		float					m_fPDM_disp_accel_factor	;
		float					m_fPDM_disp_crouch			;
		float					m_fPDM_disp_crouch_no_acc	;
	};
	SPDM					m_pdm;
	
	float					m_crosshair_inertion = 0.0f;
	first_bullet_controller	m_first_bullet_controller;

	//для отдачи оружия
	Fvector					m_vRecoilDeltaAngle;

public:
	int						GetAmmoCount_forType(shared_str const& ammo_type) const;

protected:
	int						GetAmmoCount		(u8 ammo_type) const;

public:
	IC int					GetAmmoElapsed		()	const		{ return AmmoElapsed.MagazineElapsed; }
	virtual int				GetCurrentElapsed	(bool for_grenade_mode = false)	const { return AmmoElapsed.MagazineElapsed; }
	int						GetAmmoChamberElapsed()	const		{ return iAmmoChamberElapsed; }
	IC int					GetAmmoMagSize		()	const		{ return iMagazineSize; }
	bool					IsChamber			()  const		{ return m_bAmmoInChamber; }
	bool					IsChangeAmmoType	()	const		{ return (m_set_next_ammoType_on_reload != undefined_ammo_type || AmmoType.MagazineType == m_set_next_ammoType_on_reload); }

	virtual u8				GetTargetAmmoType(bool for_grenade_mode = false) const { return m_set_next_ammoType_on_reload != undefined_ammo_type ? m_set_next_ammoType_on_reload : GetAmmoType(for_grenade_mode); }
	virtual u8				GetAmmoType(bool for_grenade_mode = false) const { return AmmoType.MagazineType; }
	u8						GetSetNextAmmoType() const { return m_set_next_ammoType_on_reload; }

	void SetAmmoMagSize(int size);
	int						GetSuitableAmmoTotal(bool use_item_to_spawn = false) const;

	void					SetAmmoElapsed		(int ammo_count);
	void					SetChamberAmmoElapsed(int ammo_count);

	virtual void			OnMagazineEmpty		();
			void			SpawnAmmo			(u32 boxCurr = 0xffffffff, 
													const char* ammoSect = NULL, 
													ALife::_OBJECT_ID ParentID = ALife::INVALID_OBJECT_ID);
			void			ReturnAmmoToInventory(xr_map<shared_str, u16>& ammo,
													xr_map<ALife::_OBJECT_ID, u16>* ammos_to_sync = nullptr);
	bool					SwitchAmmoType		(u32 flags);

	virtual	float			Get_PDM_Base		()	const	{ return m_pdm.m_fPDM_disp_base			; };
	void Set_PDM_Base(float value);
	virtual	float			Get_PDM_Vel_F		()	const	{ return m_pdm.m_fPDM_disp_vel_factor		; };
	void Set_PDM_Vel_F(float value);
	virtual	float			Get_PDM_Accel_F		()	const	{ return m_pdm.m_fPDM_disp_accel_factor	; };
	void Set_PDM_Accel_F(float value);
	virtual	float			Get_PDM_Crouch		()	const	{ return m_pdm.m_fPDM_disp_crouch			; };
	void Set_PDM_Crouch(float value);
	virtual	float			Get_PDM_Crouch_NA	()	const	{ return m_pdm.m_fPDM_disp_crouch_no_acc	; };
	void Set_PDM_Crouch_NA(float value);
	virtual float GetCrosshairInertion() const;
	void setCrosshairInertion(float value);
			float			GetFirstBulletDisp	()	const	{ return m_first_bullet_controller.get_fire_dispertion(); };

	virtual void			UnloadChamber(bool spawn_ammo = true);
	virtual void			LoadChamber();

	virtual void OnChangeVisual() final;

protected:
	int						iMagazineSize = 0;		// size (in bullets) of magazine

	int						iAmmoChamberElapsed = 0;
	int						iChamberSize = 1;

	bool					m_bAmmoInChamber;

	//для подсчета в GetSuitableAmmoTotal
	mutable int				m_iAmmoCurrentTotal = 0;
	mutable u32				m_BriefInfo_CalcFrame = 0;	//кадр на котором просчитали кол-во патронов
	bool					m_bAmmoWasSpawned;

	virtual bool			IsNecessaryItem	    (const shared_str& item_sect) override;

	virtual void			GiveAmmoFromMagToChamber();
	virtual void			DeleteAmmoInChamber();
	virtual int				GetMagCapacity();

public:
	virtual const xr_vector<shared_str>& getAmmoTypes(bool for_grenade_mode = false) const { return m_ammoTypes; }
	xr_vector<shared_str>	m_ammoTypes;

	using SCOPES_VECTOR = xr_vector<shared_str>;
	using SCOPES_VECTOR_IT = SCOPES_VECTOR::iterator;

	SCOPES_VECTOR			m_scopes = {};
	u8						m_cur_scope = 0;

	struct AmmoElapsedType
	{
		union
		{
			u16 data = 0;

			struct
			{
				u16 MagazineElapsed : 8;
				u16 GrenadeElapsed : 8;
			};
		};
	} AmmoElapsed;

	struct AmmoTypesType
	{
		union
		{
			u8 data = 0;

			struct
			{
				u8 MagazineType : 4;
				u8 GrenadeType : 4;
			};
		};
	} AmmoType;

	CWeaponAmmo*			m_pCurrentAmmo = nullptr;
	u8						m_ChamberAmmoType = 0;
//-	shared_str				m_ammoName; <== deleted
	bool					m_bHasTracers;
	u8						m_u8TracerColorID;
	u8						m_set_next_ammoType_on_reload = undefined_ammo_type;
	// Multitype ammo support
	xr_vector<CCartridge>	m_magazine;
	xr_vector<CCartridge>	m_chamber;
	CCartridge				m_DefaultCartridge;
	CCartridge				m_DefaultCartridgeInChamber;
	float					m_fCurrentCartirdgeDisp = 1.0f;

		bool				unlimited_ammo				();
		bool				infinite_fire();
	IC	bool				can_be_strapped				() const {return m_can_be_strapped;};

protected:
	u32						m_ef_main_weapon_type = u32(-1);
	u32						m_ef_weapon_type = u32(-1);

public:
	virtual u32				ef_main_weapon_type	() const override;
	virtual u32				ef_weapon_type		() const override;
	
	virtual void			set_ef_main_weapon_type(u32 type){ m_ef_main_weapon_type = type; };
	virtual void			set_ef_weapon_type(u32 type){ m_ef_weapon_type = type; };
	virtual void			SetAmmoType(u8 type) { AmmoType.MagazineType = type; };
	u8						GetAmmoType() { return AmmoType.MagazineType; };

protected:
	// This is because when scope is attached we can't ask scope for these params
	// therefore we should hold them by ourself :-((
	float					m_addon_holder_range_modifier;
	float					m_addon_holder_fov_modifier;

public:
	virtual void			modify_holder_params		(float &range, float &fov) const override;
	virtual bool			use_crosshair				() const;
			bool			show_crosshair				();
			bool			show_indicators				();
	virtual bool			ParentMayHaveAimBullet		() override;
	virtual bool			ParentIsActor				() override;
	
private:
	virtual	bool			install_upgrade_ammo_class	( const char* section, bool test );
			bool			install_upgrade_disp		( const char* section, bool test );
			bool			install_upgrade_hit			( const char* section, bool test );
			bool			install_upgrade_addon		( const char* section, bool test );
			
			bool			install_upgrade_hud_sect(const char* section, bool test);
			bool			install_upgrade_hud_sect_silencer(const char* section, bool test);
			bool			install_upgrade_hud_sect_scope(const char* section, bool test);
			bool			install_upgrade_hud_sect_gl(const char* section, bool test);

			bool			install_upgrade_bones		( const char* section, bool test );
			bool			install_upgrade_ammo_bones	( const char* section, bool test );

			bool			install_upgrade_torch_laser	( const char* section, bool test );
			bool			install_upgrade_scope_zoom( const char* section, bool test );

			bool			install_upgrade_fast_knife ( const char* section, bool test );
protected:
	virtual bool			install_upgrade_impl		( const char* section, bool test ) override;

private:
	float					m_hit_probability[egdCount];

public:
	const float				&hit_probability			() const;

	//bool					m_bRememberActorNVisnStatus; //оно тут в омп висело но я не знаю где используется. оставил что бы не запутаться

	virtual void				DumpActiveParams			(shared_str const & section_name, CInifile & dst_ini) const override;
	virtual shared_str const	GetAnticheatSectionName		() const override { return cNameSect(); };

	bool bUseAltScope{};
	bool bScopeIsHasTexture{};

	virtual float GetAimFactor() const final { return m_zoom_params.m_fZoomRotationFactor; }
	float GetAltAimFactor() const { return m_zoom_params.m_fZoomRotationFactor2; }
	float GetLensFactor() const { return m_zoom_params.m_fLensFactor; }
	bool GetScopeBack();

	//UIWpnParams stuff
	float GetRPM() const;
	float GetDamage() const;
	float GetDamageMP() const;
	float GetHandling() const;
	float GetAccuracy() const;
};
