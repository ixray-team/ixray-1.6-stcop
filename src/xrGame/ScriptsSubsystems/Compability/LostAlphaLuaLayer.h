#pragma once

struct lua_State;
class CInventoryBox;

void ExportLostAlphaLayer(lua_State* L);

namespace LostAlpha
{
	float HitImmunityFactor();
	float PriceFactor();
	bool IsSaveAllowed();
	bool TryOpenSafe(CInventoryBox* Box);
	void OnKeyPressed(int Key);
	void OnKeyReleased(int Key);
}
