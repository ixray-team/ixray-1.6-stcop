#pragma once

#ifdef DEBUG_DRAW
#include "../../xrEngine/pure.h"

class CWeapon;
class CShell;
struct attachable_hud_item;

struct HudShellTuner final : pureFrame
{
	void OnFrame() override;
	static bool Begin(CWeapon& Weapon, CShell& Shell, const Fvector& Position, const Fvector& Linear, const Fvector& Angular);
	static bool Sample(CShell& Shell, bool InHud);
};

void HudAdjustSaveShellPoints(attachable_hud_item* Item, CInifile& File);
#endif
