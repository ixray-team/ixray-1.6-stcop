#pragma once

#include "UIStatic.h"
#include "UIOptionsItem.h"

struct _action;
struct _keyboard;
class CUIColorAnimatorWrapper;

class UI_API CUIEditKeyBind :
	public CUIStatic, 
	public CUIOptionsItem 
{
	bool			m_bPrimary;
	_action*		m_action;
	_keyboard*		m_keyboard;
	_keyboard*		m_opt_backup_value;

public:
					CUIEditKeyBind			(bool bPrim);
	virtual			~CUIEditKeyBind			() = default;

	// options item
	virtual void	AssignProps				(const shared_str& entry, const shared_str& group);

	virtual void	SetCurrentOptValue		();	// opt->current
	virtual void	SaveBackUpOptValue		();	// current->backup
	virtual void	SaveOptValue			();	// current->opt
	virtual void	UndoOptValue			();	// backup->current
	virtual bool	IsChangedOptValue		() const;	// backup!=current
	
			void	SetValue				();
	virtual	void	OnMessage				(const char* message);

	// CUIWindow methods
			void	InitKeyBind				(Fvector2 pos, Fvector2 size);
	virtual void	Update					();
	virtual bool	OnMouseDown				(int mouse_btn);
	virtual void	OnFocusLost				();
	virtual bool	OnKeyboardAction				(int dik, EUIMessages keyboard_action);

	virtual void	SetText					(const char* text);
			void	SetEditMode				(bool b);

	virtual CUIWindow* ui_cast_window() { return this; }
	virtual CUIStatic* ui_cast_static() { return this; }

protected:
	void			BindAction2Key			();
	void			CaptureUpdate			();
	void			Commit					(const xr_string& Name);
	xr_string		ChordName				(bool Local, bool Hold) const;

	bool			m_bIsEditMode;
	int				m_confirmDik = 0;
	u32				m_seenRevision = 0;

	xr_vector<int>	m_ignored;
	xr_vector<int>	m_pressed;
	u32				m_pressTime = 0;
	xr_string		m_pending;
	u32				m_pendingTime = 0;
	int				m_pendingMain = 0;
};