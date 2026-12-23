#pragma once

class CLevelPreferences : 
	public CCustomPreferences
{
	using inherited = CCustomPreferences;

	void OnEnabledChange(PropValue* prop);
	void OnReadonlyChange(PropValue* prop);

protected:
	virtual void Load();
	virtual void Save();

public:
	virtual void FillProp(PropItemVec& items);

public:

	bool PIEArtSpawnPos = false;
	bool OpenObjectList = true;
	bool OpenProperties = true;
	bool OpenWorldProperties = false;
	bool OpenSnapList = false;
	bool OpenLightAnim = false;
	bool PreviewRenderLibrary = false;
};
