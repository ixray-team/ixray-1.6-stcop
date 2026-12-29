#pragma once

#include "../xrECore/Editor/EThumbnail.h"

class CUIThmProperties:
	public IEditorWnd
{
public:
	CUIThmProperties();

	void Load(const xr_path& File);
	void Show();

	virtual void Draw() override;

private:
	static void OnPropChange(PropValue* prop);

private:
	xr_unique_ptr<ECustomThumbnail> ThmPtr;
	UIPropertiesForm mProps;

	xr_string FileName;
};
