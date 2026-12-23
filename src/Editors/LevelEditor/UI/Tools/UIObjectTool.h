#pragma once
#include <future>

class ESceneObjectTool;

class UIObjectTool :
	public UIToolCustom
{
public:
	UIObjectTool();
	virtual ~UIObjectTool();
	virtual void Draw();

	void GenerateGarbage();

	void DrawRandomAppend();

	void DrawObjectsList();

	void RefreshList();
	size_t FinishRefresh();
	IC const char* Current() { return m_Current; }
	virtual void OnDrawUI();
	ESceneObjectTool* ParentTools;

private:
	void OnItemFocused(ListItem*item);
	void SelByRefObject(bool flag);
	void MultiSelByRefObject(bool flag);
	void ClearSurface(bool selected);
	void HandleDragDrop();
	void LoadFromFile(xr_string& Outfile);

private:
	xr_unique_ptr<UIItemListForm> m_ObjectList;
	std::future<xr_unique_ptr<UIItemListForm>> RefreshTask;
	UIPropertiesForm* m_Props;

	bool m_MultiAppend;
	bool m_PropRandom;
	bool m_RandomAppend;
	bool m_Selection;
	bool bDrawList = true;

	float m_selPercent;

	const char* m_Current;

	xr_string RAIFile;

	ref_texture m_TextureNull;
	ref_texture m_RealTexture;
	ref_texture m_RemoveTexture;
	UIPropertiesForm PropsRandomAppend;
};
