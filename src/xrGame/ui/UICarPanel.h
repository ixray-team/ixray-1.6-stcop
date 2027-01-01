#pragma once

#include "../../xrUI/Widgets/UIStatic.h"
#include "../../xrUI/Widgets/UIProgressBar.h"

class CUICarPanel final : public CUIWindow
{
private:
    typedef CUIWindow inherited;

    CUIStatic* UIStaticCarHealth;
    CUIProgressBar* UICarHealthBar;
    CUIProgressBar* UICarFuelBar;

    CUIStatic* UIEngineSpeedMode;
    CUIStatic* UIEngineLamp;
    CUIStatic* UIEngineLampOff;
	u32 EngineLampColor = 0;
	u32 EngineLampNitroColor = 0;

    CUIStatic* UILightLamp;
    CUIStatic* UILightLampOff;
	CUIStatic* UIHandbrakeLamp = nullptr;
	CUIStatic* UIHandbrakeLampOff = nullptr;
	CUIStatic* UIBatteryLamp = nullptr;
	CUIStatic* UIBatteryLampCritical = nullptr;
	CUIStatic* UIBatteryLampOff = nullptr;
	u32 BatteryLampBlinkStartTime = 0;
	bool BatteryLampBlinking = false;
	CUIStatic* UIWheelsLampPartial = nullptr;
	CUIStatic* UIWheelsLampAll = nullptr;
	CUIStatic* UIWheelsLampOff = nullptr;
	CUIStatic* UIDetectorLamp = nullptr;
	CUIStatic* UIDetectorLampOff = nullptr;
	float QuickSlotsOffsetY = 0.0f;
	float MotionIconOffsetY = 0.0f;

public:
    // Установить
    virtual ~CUICarPanel() override;

    void SetCarHealth(float value);
    void SetCarFuel(float value);
    void SetFuel(float value) { SetCarFuel(value); }
    void SetGear(const char* value) { SetSpeedMode(value); }
    void ShowPanel(bool value);
    void SetSpeed(float speed);
    void SetRPM(float rmp);
    void SetSpeedMode(const xr_string& Mode);
    void Init();
	void SetEngineLamp(bool On, bool IsNitroActive = false);
    void SetLightLamp(bool On);
	void SetHandbrakeLamp(bool On);
	void SetBatteryLamp(bool Low, bool CannotStart = false, bool Blink = false);
	void SetWheelsLamp(size_t BrokenWheelCount, size_t WheelCount);
	void SetDetectorLamp(bool Installed, bool Detected);
	float GetQuickSlotsOffsetY();
	float GetMotionIconOffsetY();
    virtual void Draw() override;

    virtual CUIWindow* ui_cast_window() override { return this; }
};
