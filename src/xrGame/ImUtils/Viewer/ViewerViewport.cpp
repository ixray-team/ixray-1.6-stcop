#include "StdAfx.h"
#include "ViewerViewport.h"
#include "../../../xrUI/ui_defs.h"

namespace ImUtils::Viewer::ViewerViewport
{
	bool Contains(const Frect& bounds, const Fvector2& point)
	{
		return bounds.width() > 0.f && bounds.height() > 0.f && point.x >= bounds.left && point.x < bounds.right && point.y >= bounds.top && point.y < bounds.bottom;
	}

	Fvector2 ViewportToClient(const Fvector2& point, const Frect& bounds)
	{
		if (bounds.width() <= 0.f || bounds.height() <= 0.f)
			return { 0.5f * UI_BASE_WIDTH, 0.5f * UI_BASE_HEIGHT };
		return { (point.x - bounds.left) * UI_BASE_WIDTH / bounds.width(), (point.y - bounds.top) * UI_BASE_HEIGHT / bounds.height() };
	}

	Fvector2 ClientToViewport(const Fvector2& point, const Frect& bounds)
	{
		if (bounds.width() <= 0.f || bounds.height() <= 0.f)
			return { 0.f, 0.f };
		return { bounds.left + point.x * bounds.width() / UI_BASE_WIDTH, bounds.top + point.y * bounds.height() / UI_BASE_HEIGHT };
	}
}
