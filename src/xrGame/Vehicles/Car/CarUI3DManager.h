#pragma once

#include "Vehicles/Car/CarUI3D.h"
#include "../xrEngine/pure.h"

class CCar;
class CGameFont;
class IVideoResource;

class CCarUI3DManager final : public pureDeviceReset
{
public:
	CCarUI3DManager();
	virtual ~CCarUI3DManager();

	void RegisterCar(CCar* Car);
	void UnregisterCar(CCar* Car);
	void OnRender();

	virtual void OnDeviceReset() override;

private:
	CGameFont* GetFont(const shared_str& Section);
	IVideoResource* GetOrCreateVideoResource(const SCarUI3DVideoDef& Def);
	IVideoResource* FindVideoResource(const SCarUI3DVideoDef& Def) const;
	void StopItemVideo(SCarUI3DItem& Item, bool bResetTimer);
	void ClearResources();
	void AddFrameFont(CGameFont* Font);
	static bool IsWithinDistance(const Fvector& Position, float Distance);
	static bool IsVisible(const Fvector& Center, float Radius);
	static xr_string MakeVideoKey(const SCarUI3DVideoDef& Def);

	bool Empty() const { return Cars.empty(); }

	xr_vector<CCar*> Cars;
	xr_map<shared_str, CGameFont*> Fonts;
	xr_map<xr_string, IVideoResource*> VideoResources;
	xr_vector<CGameFont*> FrameFonts;
};
