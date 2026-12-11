#include "StdAfx.h"
#include "UIArtefactPanel.h"
#include "UIInventoryUtilities.h"
#include "../../xrUI/UIXmlInit.h"

#include "../Artefact.h"
#include "Actor_Flags.h"
#include "object_broker.h"

using namespace InventoryUtilities;

bool g_artefacts_on_hud = true;

CUIArtefactPanel::CUIArtefactPanel()
{		
}

CUIArtefactPanel::~CUIArtefactPanel()
{
	delete_data(m_statics);
}

void CUIArtefactPanel::InitFromXML	(CUIXml& xml, const char* path, int index)
{
	CUIXmlInit::InitWindow		(xml, path, index, this);
	m_cell_size.x				= xml.ReadAttribFlt(path, index, "cell_width");
	m_cell_size.y				= xml.ReadAttribFlt(path, index, "cell_height");
	m_fScale					= xml.ReadAttribFlt(path, index, "scale");
}

void CUIArtefactPanel::InitIcons(const xr_vector<const CArtefact*>& artefacts)
{
	delete_data(m_statics);
	m_statics.reserve(artefacts.size());

	const float AspectCorrection = m_cell_size.x / m_cell_size.y;
	static const bool Enable3DIcons = EngineExternal()[EEngineExternalGame::Enable3DIcons];
	for (const CArtefact* Artefact : artefacts)
	{
		CUI3dStatic* Icon = new CUI3dStatic();
		m_statics.push_back(Icon);
		Icon->SetShader(GetEquipmentIconsShader(Artefact->IconsTexture.c_str()));
		if (Enable3DIcons)
		{
			const InventoryIconParams IconParams = GetInventoryIconParams(Artefact->cNameSect().c_str());
			Icon->SetIconVisual(IconParams._3d_static_visual);
			const Fvector& Rotation = IconParams._3d_static_rotate;
			Icon->SetXYZ(Rotation.x, Rotation.y, Rotation.z);
			Icon->SetScaleFactor(IconParams._3d_static_scale);
			Icon->SetIconOffset(IconParams.IconOffset);
		}

		const Irect Grid = Artefact->GetInvGridRect();
		const float AtlasCellWidth = INV_GRID_WIDTH(Artefact->ScaleIcon);
		const float AtlasCellHeight = INV_GRID_HEIGHT(Artefact->ScaleIcon);
		Frect TextureRect;
		TextureRect.lt.set(Grid.x1 * AtlasCellWidth, Grid.y1 * AtlasCellHeight);
		TextureRect.rb.set(TextureRect.left + Grid.x2 * AtlasCellWidth, TextureRect.top + Grid.y2 * AtlasCellHeight);
		Icon->SetTextureRect(TextureRect);
		Icon->SetStretchTexture(true);

		const float Width = Grid.x2 * INV_GRID_WIDTH(1.0f) * AspectCorrection * m_fScale;
		const float Height = Grid.y2 * INV_GRID_HEIGHT(1.0f) * m_fScale;
		Icon->SetWndSize(Fvector2().set(Width, Height));
	}
}

void CUIArtefactPanel::Draw()
{
	if (!g_artefacts_on_hud)
	{
		return;
	}

	constexpr float Indent = 1.0f;
	Frect Rect;
	GetAbsoluteRect(Rect);
	float X = Rect.left;
	for (CUI3dStatic* Icon : m_statics)
	{
		Icon->SetWndPos(Fvector2().set(X, Rect.top));
		Icon->Draw();
		X += Icon->GetWidth() + Indent;
	}

	CUIWindow::Draw();
}
