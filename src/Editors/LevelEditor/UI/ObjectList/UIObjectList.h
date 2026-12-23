#pragma once
#include "UIListNavigation.h"
class CCustomObject;
class UIObjectList:
	public IEditorWnd
{
	friend class UIObjectListItem;
public:
	UIObjectList();
	virtual ~UIObjectList();
	virtual void Draw();
	static void Update();
	static void Show();
	static void Close();
	static IC bool IsOpen()  { return Form; }
	static void Refresh();
	static size_t SelectedVisibleCount();

private:
	void DrawObjects();

private:
	enum EMode
	{
		M_All,
		M_Visible,
		M_Inbvisible
	};

	ObjClassID m_cur_cls;
	EMode m_Mode;
	string_path m_Filter;
	UIObjectListItem m_Root;
	UIObjectListItem* m_LastSelected = nullptr;
	UIListNavigation::Rows<UIObjectListItem*> Navigation;
	xrCriticalSection LoaderCS;

	static UIObjectList* Form;
};
