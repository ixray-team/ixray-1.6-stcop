#pragma once
#include "UIListBoxItem.h"

class CUIListBoxItemEx : public CUIListBoxItem
{
	using inherited = CUIListBoxItem;

public:
	CUIListBoxItemEx() : CUIListBoxItem(0.0f)
	{
	}

	virtual void SetSelected(bool Selected) override
	{
		inherited::SetSelected(Selected);
	}

	void SetSelectionColor(u32 Color)
	{
		SelectionColor = Color;
	}

	virtual CUIWindow* ui_cast_window() override { return this; }
	virtual CUIListBoxItem* ui_cast_list_box_item() override { return this; }

private:
	u32 SelectionColor = color_argb(200, 95, 82, 74);
};
