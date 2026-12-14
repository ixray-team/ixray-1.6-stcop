#pragma once

#include "../../xrUI/Widgets/UIWindow.h"
#include "../../xrUI/Widgets/UIWndCallback.h"
#include "../../xrUI/ui_defs.h"

bool IsInventoryGridDisabled();
void SetInventoryGridDisabledScript(bool disabled);

class CUICellContainer;
class CUIScrollBar;
class CUIStatic;
class CUICellItem;
class CUIDragItem;
class CUIFrameWindow;
class CUIOutfitDragDropList;
class CInventoryItem;

struct CUICell{
							CUICell					()						{m_item=NULL; Clear();}

		CUICellItem*		m_item;
		bool				m_bMainItem;

		void				SetItem					(CUICellItem* itm, bool bMain)		{m_item = itm; VERIFY(m_item);m_bMainItem = bMain;}
		bool				Empty					()						{return m_item == NULL;}
		bool				MainItem				()						{return m_bMainItem;}
		void				Clear					();
		bool				operator ==				(const CUICell& C) const{return (m_item == C.m_item);}
};

typedef xr_vector<CUICell>			UI_CELLS_VEC;
typedef UI_CELLS_VEC::iterator		UI_CELLS_VEC_IT;

class CUIDragDropListEx :public CUIWindow, public CUIWndCallback
{
private:
	typedef CUIWindow inherited;

	enum{	
		flGroupSimilar		=	(1<<0),
		flAutoGrow			=	(1<<1),
		flCustomPlacement	=	(1<<2),
		flVerticalPlacement	=	(1<<3),
		flAlwaysShowScroll	=	(1<<4),
		flVirtualCells		=	(1<<5),
		GroupAcrossSlots = (1 << 6),
	};
	Flags8					m_flags;
	Ivector2				m_orig_cell_capacity;
	Ivector2				m_virtual_cells_alignment;
	bool					m_bConditionProgBarVisible;
	u32						m_contentGeneration = 1;
	bool TryResizeItem(CUICellItem* Item, const Ivector2& Size, bool ResizeIcon);
	void RepackItems(int ScrollPosition);
	bool IconLayoutDirty = false;
protected:
	CUICellItem*			m_selected_item;
	CUICellContainer*		m_container;
	CUIScrollBar*			m_vScrollBar;
	CUIFrameWindow*			m_selectorFrame = nullptr;
	bool					m_selector_shown = false;

	virtual void			OnScrollV				(CUIWindow* w, void* pData);
	virtual void			OnItemStartDragging		(CUIWindow* w, void* pData);
	virtual void			OnItemDrop				(CUIWindow* w, void* pData);
	virtual void			OnItemSelected			(CUIWindow* w, void* pData);
	virtual void			OnItemLButtonClick		(CUIWindow* w, void* pData);
	virtual void			OnItemRButtonClick		(CUIWindow* w, void* pData);
	virtual void			OnItemDBClick			(CUIWindow* w, void* pData);
	virtual void			OnItemFocusReceived		(CUIWindow* w, void* pData);
	virtual void			OnItemFocusLost			(CUIWindow* w, void* pData);
	virtual void			OnItemFocusedUpdate		(CUIWindow* w, void* pData);
	
public:
	static CUIDragItem*		m_drag_item;
							CUIDragDropListEx	();
	virtual					~CUIDragDropListEx	();
				void		InitDragDropList		(Fvector2 pos, Fvector2 size);

	typedef					xr_delegate<bool(CUICellItem*)>			DRAG_CELL_EVENT;
	typedef					xr_delegate<void(CUIDragItem*, bool)>	DRAG_ITEM_EVENT;
	typedef					xr_delegate<void(CUIDragDropListEx*)>	CONTENT_RESET_EVENT;

	DRAG_CELL_EVENT			m_f_item_drop;
	DRAG_CELL_EVENT			m_f_item_start_drag;
	DRAG_CELL_EVENT			m_f_item_db_click;
	DRAG_CELL_EVENT			m_f_item_selected;
	DRAG_CELL_EVENT			m_f_item_lbutton_click;
	DRAG_CELL_EVENT			m_f_item_rbutton_click;
	DRAG_CELL_EVENT			m_f_item_focus_received;
	DRAG_CELL_EVENT			m_f_item_focus_lost;
	DRAG_CELL_EVENT			m_f_item_focused_update;
	DRAG_ITEM_EVENT			m_f_drag_event;
	CONTENT_RESET_EVENT		m_f_content_reset;

	u32						back_color;

			bool			HasCells			() const;
	bool TryResizeItem(CUICellItem* Item, const Ivector2& Size);
	void UpdateItemIconWidth(CUICellItem* Item, float WidthInCells);
	const	Ivector2&		CellsCapacity		();
			void			SetCellsCapacity	(const Ivector2 c);
			void			SetStartCellsCapacity(const Ivector2 c){m_orig_cell_capacity=c;SetCellsCapacity(c);};
			void			ResetCellsCapacity	(){VERIFY(ItemsCount()==0);SetCellsCapacity(m_orig_cell_capacity);};
	 const	Ivector2&		CellSize			();
			void			SetCellSize			(const Ivector2 new_sz);
	const	Ivector2&		CellsSpacing		();
			void			SetCellsSpacing		(const Ivector2& new_sz);
			void			SetCellsVertAlignment(xr_string alignment);
			void			SetCellsHorizAlignment(xr_string alignment);

	const	Ivector2		GetVirtualCellsAlignment() {return m_virtual_cells_alignment;};

			int				ScrollPos			();
			void			ReinitScroll		();
			void			GetClientArea		(Frect& r);
			Fvector2		GetDragItemPosition	();

			void			SetAutoGrow			(bool b);
			bool			IsAutoGrow			();
			void			SetGrouping			(bool b);
			bool			IsGrouping			();
			void			SetGroupAcrossSlots(bool Enabled) { m_flags.set(GroupAcrossSlots, Enabled); }
			bool			GetGroupAcrossSlots() const { return m_flags.test(GroupAcrossSlots); }
			void			SetCustomPlacement	(bool b);
			bool			GetCustomPlacement	();
			void			SetVerticalPlacement(bool b);
			bool			GetVerticalPlacement();
			void			SetAlwaysShowScroll	(bool b);
			bool			GetVirtualCells		();
			void			SetVirtualCells		(bool b);
			void			SetStrictOrder		(bool b)								{StrictOrder = b;}

			bool			GetConditionProgBarVisibility() {return m_bConditionProgBarVisible;};
			void			SetConditionProgBarVisibility(bool b) {m_bConditionProgBarVisible = b;};
public:
			// items management
			virtual void	SetItem				(CUICellItem* itm); //auto
			virtual bool	SetItem				(CUICellItem* itm, Fvector2 abs_pos);  // start at cursor pos
			virtual void	SetItem				(CUICellItem* itm, Ivector2 cell_pos); // start at cell
					bool	CanSetItem			(CUICellItem* itm);
			
			u32				ItemsCount			();
			CUICellItem*	GetItemAtPos		(Fvector2 abs_pos);
			CUICellItem*	GetItemIdx			(u32 idx);
	virtual CUICellItem*	RemoveItem			(CUICellItem* itm, bool force_root);
			void			CreateDragItem		(CUICellItem* itm);

			void			DestroyDragItem		();
			static void		EndDragSession		();
			static void		FlushPendingDragItemDestroy();
			void			ClearAll(bool bDestroy, xr_vector<u16> IgnoredItemsIds = {}); // FFx0001
			void			Compact				();
			bool			IsOwner				(CUICellItem* itm);
			void			clear_select_armament();
			Ivector2		PickCell			(const Fvector2& abs_pos);
			CUICell&		GetCellAt			(const Ivector2& pos);
			CUICellContainer* GetContainer		() { return m_container; }; //Alundaio
			CUICellItem*	GetSelectedItem		(){ return m_selected_item; }
			void			ClearSelectedItem	() { m_selected_item = nullptr; }
			void			DeselectSelected	();

			u32				ContentGeneration	() const { return m_contentGeneration; }
			void			BumpContentGeneration();

public:
	//UIWindow overriding
	virtual		void		Draw				();
	virtual		void		Update				();
	virtual		bool		OnMouseAction		(float x, float y, EUIMessages mouse_action);
	virtual		void		SendMessage			(CUIWindow* pWnd, s16 msg, void* pData = NULL);

				void		OnDragEvent			(CUIDragItem* drag_item, bool b_receive);
				
	// Controller UI
				bool		MoveSelector		(eUIDirection4 dir);
				bool		MoveSelectorToItem	(CUICellItem* pItem);
				void		InitSelector		(const char* texture_name);
				void		SetControllerFocusIn(Irect selectorPos);
				void		SetControllerFocusOut();
				void		UpdateSelector		();
	virtual CUIWindow* ui_cast_window() { return this; }
	virtual CUIOutfitDragDropList* ui_cast_outfit_dragdrop_list() { return nullptr; }

private:
	bool						StrictOrder = false;
	Ivector2					OrderCursor = {};
};

class CUICellContainer final :public CUIWindow
{
	friend class CUIDragDropListEx;
	friend class CUIDragDropReferenceList;

private:
	typedef CUIWindow inherited;
	ui_shader					hShader;
	UI_CELLS_VEC				m_cells_to_draw;
protected:
	CUIDragDropListEx*			m_pParentDragDropList;
	bool						m_isInventoryGridDisabled;

	// Selector for controller
	Irect						m_selectorArea; // Selector can occupy 1 or several cells

	Ivector2					m_cellsCapacity;			//count		(col,	row)
	Ivector2					m_cellSize;					//pixels	(width, height)
	Ivector2					m_cellSpacing;				//pixels	(width, height)

	// Owns CUICellItem widgets placed via PlaceItemAtPos. Cells are never AutoDelete:
	// lifetime ends only through ClearAll / RemoveItem + UIInventoryInvalidation::DestroyCell
	UI_CELLS_VEC				m_cells;

	void						GetTexUVLT			(Fvector2& uv, u32 col, u32 row, u8 select_mode);
	void						ReinitSize			();
	void PlaceItemInCells(CUICellItem* Item, const Ivector2& Position);
	void UpdateItemBounds(CUICellItem* Item, const Ivector2& Position);
	u32							GetCellsInRange		(const Irect& rect, UI_CELLS_VEC& res);

public:							
								CUICellContainer	(CUIDragDropListEx* parent);
	virtual						~CUICellContainer	();
	
	// ovorontsov: beware cellcontainer could have no cells at all
				bool			HasCells			() const { return m_cells.size() > 0; }
				void			ResetSelector		();
				void			TrySetSelector		(const Irect& selector);
				bool			MoveSelector		(eUIDirection4 dir);
				const Irect&	GetSelectorArea		() const { R_ASSERT(HasCells());  return m_selectorArea; }

	IC const	Ivector2&		CellsCapacity		()								{return m_cellsCapacity;};	

				CUICell&		GetCellAt			(const Ivector2& pos);
				Ivector2		PickCell			(const Fvector2& abs_pos);
				bool			ValidCell			(const Ivector2& pos) const;

	virtual CUIWindow* ui_cast_window() { return this; }

protected:
	virtual		void			Draw				();

				void			SetCellsCapacity	(const Ivector2& c);
	IC const	Ivector2&		CellSize			()								{return m_cellSize;};	
				void			SetCellSize			(const Ivector2& new_sz);
	IC const	Ivector2&		CellsSpacing		()								{return m_cellSpacing;};	
				void			SetCellsSpacing		(const Ivector2& new_sz);
				Ivector2		TopVisibleCell		();
				Ivector2		GetItemPos			(CUICellItem* itm);
				Ivector2		FindFreeCell		(const Ivector2& size);
				Ivector2		FindFreeCellFrom	(const Ivector2& size, const Ivector2& start);
				bool			HasFreeSpace		(const Ivector2& size);
	bool TryFindFreeCell(const Ivector2& Size, Ivector2& Position, const CUICellItem* IgnoredItem = nullptr);
	bool IsRoomFree(const Ivector2& Position, const Ivector2& Size, const CUICellItem* IgnoredItem = nullptr);
				
				bool			AddSimilar			(CUICellItem* itm);
				CUICellItem*	FindSimilar			(CUICellItem* itm, const CInventoryItem& Item);

				void			PlaceItemAtPos		(CUICellItem* itm, Ivector2& cell_pos);
				CUICellItem*	RemoveItem			(CUICellItem* itm, bool force_root);

				void			Grow				();
				void			Shrink				();
				void			ClearAll			(bool bDestroy, xr_vector<u16> IgnoredItemsIds = {}); // FFx0001
				void			clear_select_armament();

				void			ValidateSelector	();
};
