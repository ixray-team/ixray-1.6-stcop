#pragma once

class UIBoneForm : 
    public IEditorWnd
{
public:
    explicit UIBoneForm(CEditableObject& Object);
    virtual ~UIBoneForm();
    virtual void Draw();

public:
    static void Update();
    static void Show();

private:
    static UIBoneForm* Form;

private:
    BPVec* m_BoneParts;

private:
    struct ItemList
    {
        ItemList(shared_str Name) : name(Name), select(false) {}
        ItemList() : select(false) {}
        shared_str name;
        bool       select;
    };

    xr_vector<ItemList> m_List[4];
    string_path         m_Name[4];
    CEditableObject* m_EditObject;

private:
	void DrawBoneList(int Part);
    void Move(int to);
    void FillBoneParts();

public:
	bool Apply();
	void SaveTo(xr_string File = {});
	void LoadFrom(xr_string File = {});
	void ToDefault();

private:
    void Clear(int to);
    void DragDropSource(int list, int n);
    void DragDropTarget(int list);
};
