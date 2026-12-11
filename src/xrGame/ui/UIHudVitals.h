#pragma once

class CUIXml;
class CUIWindow;
class CUIStatic;
class CUIProgressBar;

class CUIHudVitalsUtils final
{
public:
	static u32 ScaleAlpha(u32 Color, float Alpha);
	static void ReadColor(CUIXml& Xml, const char* Path, const char* Child, u32& OutColor);
	static float Approach(float From, float To, float Speed);
};

class CUIHudBarSteps final
{
public:
	void Load(CUIXml& Xml, const char* Path);
	float Pos(CUIProgressBar& Bar, float Value) const;

private:
	u32 Steps = 0;
};

class CUIHudHealthTrail final
{
public:
	void Load(CUIXml& Xml, const char* Path, CUIWindow* Parent);
	void Update(float Health, const CUIHudBarSteps& Steps);
	void ApplyAlpha(float Alpha);
	void Restore();
	bool IsLoaded() const { return Bar != nullptr; }

private:
	CUIProgressBar* Bar = nullptr;
	u32 ProgressColor = 0xffffffff;
	u32 BackgroundColor = 0xffffffff;
	float Value = -1.f;
	float LastHealth = -1.f;
	float HoldUntil = 0.f;
	float Delay = 0.6f;
	float Speed = 0.5f;
};

class CUIHudStaminaVisibility final
{
public:
	void Load(CUIXml& Xml, const char* Path);
	float Update(float Stamina);
	bool IsEnabled() const { return IsHideWhenFull; }

private:
	bool IsHideWhenFull = false;
	float FullDelay = 1.f;
	float ShowSpeed = 6.f;
	float HideSpeed = 3.f;
	float FullSince = -1.f;
	float Alpha = 0.f;
};

class CUIHudThreatLadder final
{
public:
	void Load(CUIXml& Xml, const char* Path, CUIWindow* Parent);
	void SetDanger(float Danger, bool IsCritical);
	void ApplyAlpha(float Alpha);
	bool IsLoaded() const { return Root != nullptr; }

private:
	CUIWindow* Root = nullptr;
	xr_vector<CUIStatic*> Rungs;
	u32 OffColor = color_rgba(255, 255, 255, 18);
	u32 WarningColor = color_rgba(232, 163, 61, 255);
	u32 CriticalColor = color_rgba(226, 86, 72, 255);
	u32 CriticalFrom = 3;
	u32 Level = 0;
	bool IsCriticalState = false;
};

enum class EHudCaptionPriority : u8
{
	Info,
	Warning,
	Critical,
};

enum class EHudCaptionEvent : u8
{
	Bleeding,
	HealthLow,
	AmmoLow,
	AmmoEmpty,
	Misfire,
	FireMode,
	Radiation,
	Fire,
	Acid,
	Psi,
	Count,
};

class CUIHudEventCaption final
{
public:
	void Load(CUIXml& Xml, const char* Path, CUIWindow* Parent);
	bool Push(EHudCaptionEvent Event, EHudCaptionPriority Priority, const char* Text = nullptr);
	void Update();
	bool IsLoaded() const { return Wnd != nullptr; }
	float GetHealthLow() const { return HealthLow; }

private:
	struct SCaption final
	{
		xr_string Text;
		EHudCaptionPriority Priority = EHudCaptionPriority::Info;
		float Start = -1.f;
	};

	void Activate(const SCaption& Caption);
	u32 PickColor(EHudCaptionPriority Priority) const;

	CUIStatic* Wnd = nullptr;
	shared_str Messages[u32(EHudCaptionEvent::Count)];
	bool IsFireModeEnabled = false;
	u32 Colors[3] = {0xffffffff, 0xffffffff, 0xffffffff};
	float Duration = 1.5f;
	float Fade = 0.3f;
	float HealthLow = 0.25f;
	SCaption Active;
	SCaption Pending;
};
