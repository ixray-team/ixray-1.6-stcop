#pragma once

namespace ImUtils::Viewer::ViewerViewport
{
	bool Contains(const Frect& bounds, const Fvector2& point);
	Fvector2 ViewportToClient(const Fvector2& point, const Frect& bounds);
	Fvector2 ClientToViewport(const Fvector2& point, const Frect& bounds);
}
