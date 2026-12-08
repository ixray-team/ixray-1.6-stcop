#pragma once

namespace ScopeBlurElement
{
	constexpr u32 Downsample = 0;
	constexpr u32 Horizontal = 1;
	constexpr u32 Vertical = 2;
	constexpr u32 Composite = 3;
}

class CBlender_scope_blur : public IBlender
{
public:
	virtual const char* getComment() { return "INTERNAL: scope defocus blur"; }
	virtual bool canBeDetailed() { return false; }
	virtual bool canBeLMAPped() { return false; }

	virtual void Compile(CBlender_Compile& C);

	CBlender_scope_blur();
	virtual ~CBlender_scope_blur();
};
