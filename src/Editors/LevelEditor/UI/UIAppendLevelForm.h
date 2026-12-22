#pragma once

// File > Append Level...
// Loads another .level on top of the open scene and places it next to it.
class UIAppendLevelForm :
	public IEditorWnd
{
public:
	UIAppendLevelForm();
	virtual void Draw() override;

private:
	void AppendFromFile();

	struct SRowState
	{
		int Side = 0;
		float Gap = 0.f;
		Fvector Offset = { 0.f, 0.f, 0.f };
	};
	xr_vector<SRowState> m_Rows;
};
