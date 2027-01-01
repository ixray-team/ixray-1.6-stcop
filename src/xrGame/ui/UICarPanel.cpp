#include "StdAfx.h"
#include "UIMainIngameWnd.h"
#include "UICarPanel.h"
#include "../../xrEngine/device.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/UIHelper.h"

constexpr const char* CAR_PANEL_XML = "car_panel.xml";
constexpr const char* POINTER_ARROW_TEX = "ui\\hud_map_arrow";

namespace
{
	CUIStatic* CreateOptionalCarLamp(CUIXml& Xml, const char* Path, CUIWindow* Parent)
	{
		if (!Xml.NavigateToNode(Path, 0))
		{
			return nullptr;
		}

		CUIStatic* Lamp = UIHelper::CreateStatic(Xml, Path, Parent);
		Lamp->SetAutoDelete(true);
		return Lamp;
	}

	void ShowCarLamp(CUIStatic* Lamp, bool Visible)
	{
		if (Lamp)
		{
			Lamp->Show(Visible);
		}
	}
}

void CUICarPanel::Init()
{
    CUIXml uiXml;
    uiXml.Load(CONFIG_PATH, UI_PATH, CAR_PANEL_XML);

    CUIXmlInit xml_init;
    xml_init.InitWindow(uiXml, "car_panel", 0, this);
	QuickSlotsOffsetY = uiXml.ReadAttribFlt("car_panel", 0, "quick_slots_offset_y", 0.0f);
	MotionIconOffsetY = uiXml.ReadAttribFlt("car_panel", 0, "motion_icon_offset_y", 0.0f);
    ////////////////////////////////////////////////////////////////////
    UIStaticCarHealth = UIHelper::CreateStatic(uiXml, "car_panel:car_static", this);
    UIStaticCarHealth->SetAutoDelete(true);

    UIEngineSpeedMode = UIHelper::CreateStatic(uiXml, "car_panel:car_speed_mode", UIStaticCarHealth);
    UIEngineSpeedMode->SetAutoDelete(true);

	UIEngineLamp = UIHelper::CreateStatic(uiXml, "car_panel:car_engine_lamp:on", UIStaticCarHealth);
	UIEngineLamp->SetAutoDelete(true);
	EngineLampColor = UIEngineLamp->GetTextureColor();
	EngineLampNitroColor = color_rgba(255, 0, 0, 255);
	if (uiXml.NavigateToNode("car_panel:car_engine_lamp:nitro_color", 0))
	{
		EngineLampNitroColor = CUIXmlInit::GetColor(uiXml, "car_panel:car_engine_lamp:nitro_color", 0, EngineLampNitroColor);
	}
    
    UIEngineLampOff = UIHelper::CreateStatic(uiXml, "car_panel:car_engine_lamp:off", UIStaticCarHealth);
    UIEngineLampOff->SetAutoDelete(true);

    UILightLamp = UIHelper::CreateStatic(uiXml, "car_panel:car_light_lamp:on", UIStaticCarHealth);
    UILightLamp->SetAutoDelete(true);
    
    UILightLampOff = UIHelper::CreateStatic(uiXml, "car_panel:car_light_lamp:off", UIStaticCarHealth);
    UILightLampOff->SetAutoDelete(true);
	UIHandbrakeLamp = CreateOptionalCarLamp(uiXml, "car_panel:car_handbrake_lamp:on", UIStaticCarHealth);
	UIHandbrakeLampOff = CreateOptionalCarLamp(uiXml, "car_panel:car_handbrake_lamp:off", UIStaticCarHealth);
	UIBatteryLamp = CreateOptionalCarLamp(uiXml, "car_panel:car_battery_lamp:on", UIStaticCarHealth);
	UIBatteryLampCritical = CreateOptionalCarLamp(uiXml, "car_panel:car_battery_lamp:critical", UIStaticCarHealth);
	UIBatteryLampOff = CreateOptionalCarLamp(uiXml, "car_panel:car_battery_lamp:off", UIStaticCarHealth);
	UIWheelsLampPartial = CreateOptionalCarLamp(uiXml, "car_panel:car_wheels_lamp:partial", UIStaticCarHealth);
	UIWheelsLampAll = CreateOptionalCarLamp(uiXml, "car_panel:car_wheels_lamp:all", UIStaticCarHealth);
	UIWheelsLampOff = CreateOptionalCarLamp(uiXml, "car_panel:car_wheels_lamp:off", UIStaticCarHealth);
	UIDetectorLamp = CreateOptionalCarLamp(uiXml, "car_panel:car_detector_lamp:on", UIStaticCarHealth);
	UIDetectorLampOff = CreateOptionalCarLamp(uiXml, "car_panel:car_detector_lamp:off", UIStaticCarHealth);

    UICarHealthBar = UIHelper::CreateProgressBar(uiXml, "car_panel:car_health_progress_bar", UIStaticCarHealth);
    UICarHealthBar->SetAutoDelete(true);
    
    UICarFuelBar = UIHelper::CreateProgressBar(uiXml, "car_panel:car_fuel_progress_bar", UIStaticCarHealth);
    UICarFuelBar->SetAutoDelete(true);

    SetEngineLamp(false);
    SetLightLamp(false);
	SetHandbrakeLamp(false);
	SetBatteryLamp(false);
	SetWheelsLamp(0, 0);
	SetDetectorLamp(false, false);

    Show(false);
}

void CUICarPanel::ShowPanel(bool value)
{
    // The compact ixray HUD has no separate speedometer/tachometer sub-panel:
    // the whole static carries the bars, lamps and gear readout. LA's
    // firsteye_panel flag hides that content from the first-person camera.
    UIStaticCarHealth->Show(value);
}

float CUICarPanel::GetQuickSlotsOffsetY()
{
	return IsShown() && UIStaticCarHealth->IsShown() ? QuickSlotsOffsetY : 0.0f;
}

float CUICarPanel::GetMotionIconOffsetY()
{
	return IsShown() && UIStaticCarHealth->IsShown() ? MotionIconOffsetY : 0.0f;
}

void CUICarPanel::SetEngineLamp(bool On, bool IsNitroActive)
{
	if (On)
	{
		UIEngineLamp->SetTextureColor(IsNitroActive ? EngineLampNitroColor : EngineLampColor);
		UIEngineLamp->Show(true);
		UIEngineLampOff->Show(false);
	}
	else
	{
		UIEngineLamp->Show(false);
		UIEngineLampOff->Show(true);
	}
}

void CUICarPanel::SetLightLamp(bool On)
{
    if (On)
    {
        UILightLamp->Show(true);
        UILightLampOff->Show(false);
    }
    else
    {
        UILightLamp->Show(false);
        UILightLampOff->Show(true);
    }
}

void CUICarPanel::SetHandbrakeLamp(bool On)
{
	ShowCarLamp(UIHandbrakeLamp, On);
	ShowCarLamp(UIHandbrakeLampOff, !On);
}

void CUICarPanel::SetBatteryLamp(bool Low, bool CannotStart, bool Blink)
{
	constexpr u32 BlinkIntervalMs = 500;
	const bool ShouldBlink = Blink && Low && !CannotStart && UIBatteryLamp != nullptr && UIBatteryLampCritical != nullptr;
	if (ShouldBlink && !BatteryLampBlinking)
	{
		BatteryLampBlinkStartTime = Device.dwTimeGlobal;
	}
	BatteryLampBlinking = ShouldBlink;
	const bool BlinkCritical = ShouldBlink && ((Device.dwTimeGlobal - BatteryLampBlinkStartTime) / BlinkIntervalMs) % 2 != 0;
	const bool Critical = (CannotStart || BlinkCritical) && UIBatteryLampCritical != nullptr;
	ShowCarLamp(UIBatteryLamp, (Low || CannotStart) && !Critical);
	ShowCarLamp(UIBatteryLampCritical, Critical);
	ShowCarLamp(UIBatteryLampOff, !Low && !CannotStart);
}

void CUICarPanel::SetWheelsLamp(size_t BrokenWheelCount, size_t WheelCount)
{
	const bool HasBrokenWheels = WheelCount > 0 && BrokenWheelCount > 0;
	const bool AllBroken = HasBrokenWheels && BrokenWheelCount == WheelCount;
	ShowCarLamp(UIWheelsLampPartial, HasBrokenWheels && !AllBroken);
	ShowCarLamp(UIWheelsLampAll, AllBroken);
	ShowCarLamp(UIWheelsLampOff, !HasBrokenWheels);
}

void CUICarPanel::SetDetectorLamp(bool Installed, bool Detected)
{
	ShowCarLamp(UIDetectorLamp, Installed && Detected);
	ShowCarLamp(UIDetectorLampOff, Installed && !Detected);
}

void CUICarPanel::Draw()
{
    inherited::Draw();
}

//////////////////////////////////////////////////////////////////////////

CUICarPanel::~CUICarPanel()
{
}

void CUICarPanel::SetCarHealth(float value)
{
    float pos = value;
    clamp(pos, 0.0f, 100.0f);
    UICarHealthBar->SetProgressPos(pos);
}

void CUICarPanel::SetCarFuel(float value)
{
    float pos = value;
    clamp(pos, 0.0f, 100.0f);
    UICarFuelBar->SetProgressPos(pos);
}

//////////////////////////////////////////////////////////////////////////

void CUICarPanel::SetSpeed(float speed)
{
    //	clamp(speed,0.f,1.f);
    //	UISpeedometer.SetValue(speed);
}

//////////////////////////////////////////////////////////////////////////

void CUICarPanel::SetRPM(float rpm)
{
    //	clamp(rpm,0.f,1.f);
    //	UITachometer.SetValue(rpm);
}

void CUICarPanel::SetSpeedMode(const xr_string& Mode)
{
    UIEngineSpeedMode->SetText(Mode.c_str());
}
