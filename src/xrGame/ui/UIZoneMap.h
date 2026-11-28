#pragma once
#include "../../xrUI/Widgets/UIStatic.h"

class CActor;
class CUIMiniMap;
class CUIXml;

class CUIMiniMapCompass final : public CUIStatic
{
	using inherited = CUIStatic;

public:
	void InitStrip(CUIXml& Xml, const char* Path);
	void SetCompassHeading(float Angle);
	void Draw() override;

private:
	void DrawStrip();

	Frect StripRect = {};
	float StripFov = PI_DIV_2;
	float StripBias = PI;
	float StripHeading = 0.f;
	bool Strip = false;
};


class CUIZoneMap final
{
public:
	bool						visible;
	bool						disabled;

private:
	CUIMiniMap*					m_activeMap;

	CUIStatic					m_background;
	CUIStatic*					m_clock_wnd;
	CUIStatic					m_center;
	CUIMiniMapCompass			m_compass;
	CUIStatic*					m_pointerDistanceText;
	CUIWindow					m_clipFrame;
	CUIStatic*					m_Counter;
	CUIStatic*					m_Counter_text;
	u8							m_current_map_idx;
	bool						legacyMapMode;
	u32							m_mapTextureColor;

public:
								CUIZoneMap		();
	virtual						~CUIZoneMap		();

	void						Init			();

	void						Render			();
	void						Update			();

	bool						ZoomIn			();
	bool						ZoomOut			();

	CUIStatic&					Background		()									{return m_background;};
	CUIWindow&					MapFrame		()									{return m_clipFrame;};
	void						SetupCurrentMap	();
	void						OnSectorChanged	(int sector);
	void						Counter_ResetClrAnimation();

private:
	void						SetHeading		(float angle);
	void						UpdateRadar		(Fvector pos);

};
