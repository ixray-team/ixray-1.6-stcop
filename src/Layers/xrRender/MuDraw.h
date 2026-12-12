#pragma once

class FTreeVisual;

struct MuDrawRange
{
	u32 FirstIndex;
	u32 PrimitiveCount;
	u32 VertexCount;
	u32 LodIndex = 0;
};

struct MuItem
{
	FTreeVisual* Tree;
	MuDrawRange Range;
	u32 Run = 1;
	u32 Offset = 0;
};
