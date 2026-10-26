#pragma once

#include "../../xrUI/Widgets/UIWindow.h"
#include "../../xrUI/Widgets/UIDoubleProgressBar.h"

class CUIXml;
class CUI3dStatic;
class CInventoryItem;

#include "../../xrScripts/script_export_space.h"

struct SLuaWpnParams;

class CUIWpnParams final : 
	public CUIWindow 
{
public:
	CUIWpnParams();
	virtual ~CUIWpnParams() override = default;

	void 					InitFromXml			(CUIXml& xml_doc);
	void					SetInfo				(CInventoryItem* slot_wpn, CInventoryItem& cur_wpn);
	bool 					Check				(CInventoryItem& wpn_section);

	virtual CUIWindow* ui_cast_window() override { return this; }

protected:
	CUIDoubleProgressBar	m_progressAccuracy; // red or green
	CUIDoubleProgressBar	m_progressHandling;
	CUIDoubleProgressBar	m_progressDamage;
	CUIDoubleProgressBar	m_progressRPM;

	CUIStatic* m_icon_acc = nullptr;
	CUIStatic* m_icon_dam = nullptr;
	CUIStatic* m_icon_han = nullptr;
	CUIStatic* m_icon_rpm = nullptr;

	CUIStatic* m_stAmmo = nullptr;
	CUIStatic				m_textAccuracy;
	CUIStatic				m_textHandling;
	CUIStatic				m_textDamage;
	CUIStatic				m_textRPM;
	CUIStatic* m_textAmmoTypes = nullptr;
	CUIStatic* m_textAmmoUsedType = nullptr;
	CUIStatic* m_textAmmoCount = nullptr;
	CUIStatic* m_textAmmoCount2 = nullptr;
	CUI3dStatic* m_stAmmoType1 = nullptr;
	CUI3dStatic* m_stAmmoType2 = nullptr;
	CUI3dStatic* m_stAmmoType3 = nullptr;
	CUIStatic* m_Prop_line = nullptr;
};

// -------------------------------------------------------------------------------------------------

class CUIConditionParams : public CUIWindow 
{
public:
							CUIConditionParams	();
	virtual ~CUIConditionParams	() override;

	void 					InitFromXml			(CUIXml& xml_doc);
	void					SetInfo				(CInventoryItem const* slot_wpn, CInventoryItem const& cur_wpn);

	virtual CUIWindow* ui_cast_window() override { return this; }

protected:
	CUIDoubleProgressBar	m_progress; // red or green
	CUIStatic				m_text;
};
