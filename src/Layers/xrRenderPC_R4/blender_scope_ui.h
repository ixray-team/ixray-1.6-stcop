#pragma once

namespace ScopeUIElement
{
	constexpr u32 Composite = 0;
	constexpr u32 ReactiveSeed = 1;
}

class CBlender_scope_ui : public IBlender
{
public:
	virtual const char* getComment() { return "INTERNAL: scope ui composite"; }
	virtual bool canBeDetailed() { return false; }
	virtual bool canBeLMAPped() { return false; }

	virtual void Compile(CBlender_Compile& C);

	CBlender_scope_ui();
	virtual ~CBlender_scope_ui();
};
