///////////////////////////////////////////////////////////////
// Scope.h
// Scope - апгрейд оружия снайперский прицел
///////////////////////////////////////////////////////////////

#pragma once

#include "inventory_item_object.h"
#include "../xrScripts/script_export_space.h"

XREFLECT(LuaExport, Bases="CGameObject", Constructible)
class CScope final : 
	public CInventoryItemObject 
{
private:
	typedef CInventoryItemObject inherited;
public:
			CScope ();
	virtual ~CScope() override;

	virtual void Load(const char* section) override;
	virtual bool net_Spawn(CSE_Abstract* DC) override;
	virtual void save(NET_Packet& output_packet) override;
	virtual void load(IReader& input_packet) override;
	virtual void Serialize(ISaveObject& Object) override;

	virtual CScope* cast_addon_scope() override {return this;}

	void SetMark(int Index);
	void SetMagnifier(bool Up);
	virtual shared_str HudMotionFor(const shared_str& Name) const override;

	xr_vector<shared_str> MarkTextures;
	int MarkIndex = 0;

	bool Magnifier = false;
	bool MagnifierUp = false;
	shared_str MagnifierIdleUp;
	shared_str MagnifierIdleDown;
	
};