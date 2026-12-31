#pragma once

namespace ImUtils::Viewer::ViewerViewport
{
	struct SViewportFit
	{
		Fvector2 Offset;
		Fvector2 Size;
	};

	SViewportFit FitWithin(float SourceWidthValue, float SourceHeightValue, float DestinationWidthValue, float DestinationHeightValue);
	Fvector2 FitToSquare(const Fvector2& point, float sourceWidth, float sourceHeight);
}
