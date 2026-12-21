#pragma once
#include "UICellItem.h"
#include "../Weapon.h"


class CUIInventoryCellItem :public CUICellItem
{
	void UpdateIconMode();
	bool Uses3DIcon = false;

	typedef  CUICellItem	inherited;
public:
								CUIInventoryCellItem		(CInventoryItem* itm);
	virtual		bool			EqualTo						(CUICellItem* itm);
	virtual		void			UpdateItemText				();
				CUIDragItem*	CreateDragItem				();
	virtual		bool			IsHelper					();
	virtual		void			SetIsHelper					(bool is_helper);
				bool			IsHelperOrHasHelperChild	();
				void			Update						();
				CInventoryItem* object						() {return (CInventoryItem*)m_pData;}

	virtual CUIWindow* ui_cast_window() { return this; }
	virtual CUIStatic* ui_cast_static() { return this; }
	virtual CUICellItem* ui_cast_cell_item() { return this; }
};

class CUIAmmoCellItem final :public CUIInventoryCellItem
{
	typedef  CUIInventoryCellItem	inherited;
protected:
	virtual		void			 UpdateItemText				();
public:
								 CUIAmmoCellItem			(CWeaponAmmo* itm);

				u32				 CalculateAmmoCount			();
	virtual		bool			 EqualTo						(CUICellItem* itm);
	virtual		CUIDragItem*	 CreateDragItem				();
				CWeaponAmmo*	 object						() {return (CWeaponAmmo*)m_pData;}

	virtual CUIWindow* ui_cast_window() { return this; }
	virtual CUIStatic* ui_cast_static() { return this; }
	virtual CUICellItem* ui_cast_cell_item() { return this; }
};

class CUIWeaponCellItem final :public CUIInventoryCellItem
{
	typedef  CUIInventoryCellItem	inherited;
	shared_str SizedVisual;
	VisMask SizedBones;
	Fvector SizedRotation{};
	Fvector2 BaseIconSize{};
	Fvector2 IconSize{};
	void UpdateIconGridWidth(const shared_str& VisualName);

public:
	enum eAddonType{	eSilencer=0, eScope, eLauncher, eMaxAddon};
protected:
	CUIStatic*					m_addons					[eMaxAddon];
	Fvector2					m_addon_offset				[eMaxAddon];
	bool mScopeBack = false;
	void						CreateIcon					(eAddonType);
	void						DestroyIcon					(eAddonType);
	void						RefreshOffset				();
	CUIStatic*					GetIcon						(eAddonType);
	void						InitAddon					(CUIStatic* s, const char* section, Fvector2 offset, bool use_heading);
	bool						is_scope					();
	bool						is_silencer					();
	bool						is_launcher					();
public:
								CUIWeaponCellItem			(CWeapon* itm);
				virtual			~CUIWeaponCellItem			();
	virtual		void			Update						();
	virtual		void			Draw						();
	virtual		void			SetTextureColor				(u32 color);

				CWeapon*		object						() {return (CWeapon*)m_pData;}
	virtual		void			OnAfterChild				(CUIDragDropListEx* parent_list);
	virtual		CUIDragItem*	CreateDragItem				();
	virtual		bool			EqualTo						(CUICellItem* itm);
	CUIStatic*					get_addon_static			(u32 idx)				{return m_addons[idx];}

	virtual CUIWindow* ui_cast_window() { return this; }
	virtual CUIStatic* ui_cast_static() { return this; }
	virtual CUICellItem* ui_cast_cell_item() { return this; }
};

class CBuyItemCustomDrawCell final :public ICustomDrawCellItem
{
	CGameFont*			m_pFont;
	string16			m_string;
public:
						CBuyItemCustomDrawCell	(const char* str, CGameFont* pFont);
	virtual void		OnDraw					(CUICellItem* cell);

};
