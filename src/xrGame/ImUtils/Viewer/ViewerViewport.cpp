#include "StdAfx.h"
#include "ViewerViewport.h"

namespace ImUtils::Viewer::ViewerViewport
{
SViewportFit FitWithin(float SourceWidthValue, float SourceHeightValue, float DestinationWidthValue, float DestinationHeightValue)
{
	const float SourceWidth = std::max(SourceWidthValue, 1.f);
	const float SourceHeight = std::max(SourceHeightValue, 1.f);
	const float DestinationWidth = std::max(DestinationWidthValue, 1.f);
	const float DestinationHeight = std::max(DestinationHeightValue, 1.f);
	const float Scale = std::min(DestinationWidth / SourceWidth, DestinationHeight / SourceHeight);
	const Fvector2 Size = { SourceWidth * Scale, SourceHeight * Scale };
	return { { (DestinationWidth - Size.x) * 0.5f, (DestinationHeight - Size.y) * 0.5f }, Size };
}

Fvector2 FitToSquare(const Fvector2& point, float sourceWidth, float sourceHeight)
{
	if (sourceWidth <= 0.f || sourceHeight <= 0.f)
	{
		return point;
	}
	const Fvector2 Fit = { std::min(1.f, sourceWidth / sourceHeight), std::min(1.f, sourceHeight / sourceWidth) };
	return { (point.x - 0.5f) * Fit.x + 0.5f, (point.y - 0.5f) * Fit.y + 0.5f };
}

}
