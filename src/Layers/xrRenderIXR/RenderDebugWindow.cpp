/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include <magic_enum/magic_enum.hpp>
#include "xrRender_console.h"
#include "ImGuiNri.h"
#include "../../../shaders/common/debug_view.hlsli"

namespace
{
struct TargetView
{
	bool IsShown = false;
	bool Channels[3] = { true, true, true };
	float Brightness = 1.0f;
};

xr_map<xr_string, TargetView> TargetViews;
bool IsTiled = false;
int TileColumns = 2;

constexpr float IconSize = 28.0f;
using IconDraw = void (*)(ImDrawList& List, const ImVec2& At, ImU32 Colour);

ImVec2 IconPoint(const ImVec2& At, float X, float Y)
{
	return ImVec2(At.x + X * IconSize, At.y + Y * IconSize);
}

void IconOverdrawRaster(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	for (float Step = 0.0f; Step < 3.0f; ++Step)
	{
		List.AddRect(IconPoint(At, 0.15f + Step * 0.15f, 0.15f + Step * 0.15f), IconPoint(At, 0.55f + Step * 0.15f, 0.55f + Step * 0.15f), Colour, 0.0f, 0, 1.5f);
	}
}

void IconOverdrawShaded(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddRect(IconPoint(At, 0.15f, 0.15f), IconPoint(At, 0.55f, 0.55f), Colour, 0.0f, 0, 1.5f);
	List.AddRectFilled(IconPoint(At, 0.4f, 0.4f), IconPoint(At, 0.85f, 0.85f), Colour);
}

void IconClusters(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddRectFilled(IconPoint(At, 0.18f, 0.18f), IconPoint(At, 0.46f, 0.46f), Colour);
	List.AddRect(IconPoint(At, 0.54f, 0.18f), IconPoint(At, 0.82f, 0.46f), Colour, 0.0f, 0, 1.5f);
	List.AddRect(IconPoint(At, 0.18f, 0.54f), IconPoint(At, 0.46f, 0.82f), Colour, 0.0f, 0, 1.5f);
	List.AddRectFilled(IconPoint(At, 0.54f, 0.54f), IconPoint(At, 0.82f, 0.82f), Colour);
}

void IconTriangles(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddTriangle(IconPoint(At, 0.5f, 0.18f), IconPoint(At, 0.84f, 0.8f), IconPoint(At, 0.16f, 0.8f), Colour, 2.0f);
}

void IconInstances(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddRect(IconPoint(At, 0.18f, 0.34f), IconPoint(At, 0.66f, 0.82f), Colour, 0.0f, 0, 1.5f);
	List.AddLine(IconPoint(At, 0.18f, 0.34f), IconPoint(At, 0.36f, 0.18f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.66f, 0.34f), IconPoint(At, 0.84f, 0.18f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.66f, 0.82f), IconPoint(At, 0.84f, 0.66f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.36f, 0.18f), IconPoint(At, 0.84f, 0.18f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.84f, 0.18f), IconPoint(At, 0.84f, 0.66f), Colour, 1.5f);
}

void IconMaterials(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircle(IconPoint(At, 0.5f, 0.5f), 9.0f, Colour, 20, 1.5f);
	List.PathArcTo(IconPoint(At, 0.5f, 0.5f), 9.0f, 1.5708f, 4.7124f, 12);
	List.PathFillConvex(Colour);
}

void IconLights(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircleFilled(IconPoint(At, 0.5f, 0.5f), 4.0f, Colour, 12);

	for (u32 Ray = 0; Ray < 8; ++Ray)
	{
		const float Angle = float(Ray) * 0.7853982f;
		List.AddLine(ImVec2(At.x + 14.0f + std::cos(Angle) * 7.0f, At.y + 14.0f + std::sin(Angle) * 7.0f), ImVec2(At.x + 14.0f + std::cos(Angle) * 10.5f, At.y + 14.0f + std::sin(Angle) * 10.5f), Colour, 1.5f);
	}
}

void IconBase(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircleFilled(IconPoint(At, 0.5f, 0.5f), 9.0f, Colour, 20);
}

void IconNormal(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddLine(IconPoint(At, 0.15f, 0.8f), IconPoint(At, 0.85f, 0.8f), Colour, 2.0f);
	List.AddLine(IconPoint(At, 0.5f, 0.8f), IconPoint(At, 0.5f, 0.25f), Colour, 2.0f);
	List.AddTriangleFilled(IconPoint(At, 0.5f, 0.12f), IconPoint(At, 0.64f, 0.34f), IconPoint(At, 0.36f, 0.34f), Colour);
}

void IconRoughness(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	ImVec2 Points[8];

	for (u32 Point = 0; Point < 8; ++Point)
	{
		Points[Point] = IconPoint(At, 0.15f + float(Point) * 0.1f, Point & 1 ? 0.35f : 0.65f);
	}

	List.AddPolyline(Points, 8, Colour, 0, 2.0f);
}

void IconHemi(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.PathArcTo(IconPoint(At, 0.5f, 0.7f), 10.0f, 3.1416f, 6.2832f, 16);
	List.PathStroke(Colour, 0, 2.0f);
	List.AddLine(IconPoint(At, 0.12f, 0.7f), IconPoint(At, 0.88f, 0.7f), Colour, 2.0f);
}

void IconLmap(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddRect(IconPoint(At, 0.18f, 0.18f), IconPoint(At, 0.82f, 0.82f), Colour, 0.0f, 0, 1.5f);
	List.AddLine(IconPoint(At, 0.5f, 0.18f), IconPoint(At, 0.5f, 0.82f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.18f, 0.5f), IconPoint(At, 0.82f, 0.5f), Colour, 1.5f);
	List.AddRectFilled(IconPoint(At, 0.5f, 0.18f), IconPoint(At, 0.82f, 0.5f), Colour);
}

void IconStreaming(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddLine(IconPoint(At, 0.5f, 0.15f), IconPoint(At, 0.5f, 0.6f), Colour, 2.0f);
	List.AddTriangleFilled(IconPoint(At, 0.3f, 0.5f), IconPoint(At, 0.7f, 0.5f), IconPoint(At, 0.5f, 0.74f), Colour);
	List.AddLine(IconPoint(At, 0.18f, 0.84f), IconPoint(At, 0.82f, 0.84f), Colour, 2.0f);
}

void IconLit(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircle(IconPoint(At, 0.5f, 0.5f), 8.0f, Colour, 16, 1.5f);
	List.PathArcTo(IconPoint(At, 0.5f, 0.5f), 8.0f, -1.5708f, 1.5708f, 12);
	List.PathFillConvex(Colour);
}

void IconHighlight(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircle(IconPoint(At, 0.5f, 0.5f), 9.0f, Colour, 16, 1.5f);
	List.AddCircleFilled(IconPoint(At, 0.38f, 0.38f), 3.0f, Colour, 10);
}

void IconMirror(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddLine(IconPoint(At, 0.12f, 0.5f), IconPoint(At, 0.88f, 0.5f), Colour, 1.5f);
	List.AddTriangleFilled(IconPoint(At, 0.5f, 0.14f), IconPoint(At, 0.72f, 0.44f), IconPoint(At, 0.28f, 0.44f), Colour);
	List.AddTriangle(IconPoint(At, 0.5f, 0.86f), IconPoint(At, 0.72f, 0.56f), IconPoint(At, 0.28f, 0.56f), Colour, 1.5f);
}

void IconHeightfield(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	const ImVec2 Ridge[] = { IconPoint(At, 0.12f, 0.82f), IconPoint(At, 0.42f, 0.42f), IconPoint(At, 0.58f, 0.6f), IconPoint(At, 0.88f, 0.82f) };
	List.AddPolyline(Ridge, 4, Colour, 0, 2.0f);
	List.AddTriangleFilled(IconPoint(At, 0.42f, 0.42f), IconPoint(At, 0.88f, 0.82f), IconPoint(At, 0.42f, 0.82f), Colour);
	List.AddCircleFilled(IconPoint(At, 0.2f, 0.24f), 3.5f, Colour, 10);
}

void IconVelocity(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddLine(IconPoint(At, 0.12f, 0.5f), IconPoint(At, 0.66f, 0.5f), Colour, 2.0f);
	List.AddLine(IconPoint(At, 0.2f, 0.28f), IconPoint(At, 0.5f, 0.28f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.2f, 0.72f), IconPoint(At, 0.5f, 0.72f), Colour, 1.5f);
	List.AddTriangleFilled(IconPoint(At, 0.88f, 0.5f), IconPoint(At, 0.6f, 0.3f), IconPoint(At, 0.6f, 0.7f), Colour);
}

void IconMetalness(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddNgon(IconPoint(At, 0.5f, 0.5f), 9.0f, Colour, 6, 2.0f);
	List.AddCircle(IconPoint(At, 0.5f, 0.5f), 3.5f, Colour, 10, 1.5f);
}

void IconWind(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	for (u32 Line = 0; Line < 3; ++Line)
	{
		const float Y = 0.3f + 0.2f * float(Line);
		List.AddBezierCubic(IconPoint(At, 0.12f, Y), IconPoint(At, 0.4f, Y - 0.12f), IconPoint(At, 0.6f, Y + 0.12f), IconPoint(At, 0.88f - 0.12f * float(Line & 1), Y), Colour, 1.5f);
	}
}

void IconVFogTransmittance(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	for (u32 Line = 0; Line < 3; ++Line)
	{
		const float Y = 0.3f + 0.2f * float(Line);
		List.AddLine(IconPoint(At, 0.12f + 0.12f * float(Line), Y), IconPoint(At, 0.88f - 0.12f * float(Line), Y), Colour, 1.5f + float(Line));
	}
}

void IconVFogSlice(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddTriangle(IconPoint(At, 0.12f, 0.5f), IconPoint(At, 0.88f, 0.15f), IconPoint(At, 0.88f, 0.85f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.4f, 0.37f), IconPoint(At, 0.4f, 0.63f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.62f, 0.27f), IconPoint(At, 0.62f, 0.73f), Colour, 1.5f);
}

void IconDirect(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddCircleFilled(IconPoint(At, 0.25f, 0.25f), 4.0f, Colour, 12);
	List.AddLine(IconPoint(At, 0.4f, 0.4f), IconPoint(At, 0.76f, 0.76f), Colour, 2.0f);
	List.AddTriangleFilled(IconPoint(At, 0.82f, 0.82f), IconPoint(At, 0.55f, 0.76f), IconPoint(At, 0.76f, 0.55f), Colour);
}

void IconSkylight(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	IconHemi(List, At, Colour);
	for (float X : { 0.32f, 0.5f, 0.68f })
	{
		List.AddLine(IconPoint(At, X, 0.46f), IconPoint(At, X, 0.6f), Colour, 1.5f);
	}
}

void IconIndirect(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddLine(IconPoint(At, 0.1f, 0.8f), IconPoint(At, 0.9f, 0.8f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.12f, 0.35f), IconPoint(At, 0.5f, 0.73f), Colour, 1.5f);
	List.AddLine(IconPoint(At, 0.5f, 0.73f), IconPoint(At, 0.8f, 0.23f), Colour, 1.5f);
	List.AddTriangleFilled(IconPoint(At, 0.85f, 0.15f), IconPoint(At, 0.62f, 0.27f), IconPoint(At, 0.81f, 0.39f), Colour);
}

void IconIndirectAO(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	IconIndirect(List, At, Colour);
	List.AddRectFilled(IconPoint(At, 0.25f, 0.85f), IconPoint(At, 0.75f, 0.94f), Colour);
}

void IconTiles(ImDrawList& List, const ImVec2& At, ImU32 Colour)
{
	List.AddRect(IconPoint(At, 0.15f, 0.2f), IconPoint(At, 0.47f, 0.47f), Colour, 0.0f, 0, 1.5f);
	List.AddRect(IconPoint(At, 0.53f, 0.2f), IconPoint(At, 0.85f, 0.47f), Colour, 0.0f, 0, 1.5f);
	List.AddRect(IconPoint(At, 0.15f, 0.53f), IconPoint(At, 0.47f, 0.8f), Colour, 0.0f, 0, 1.5f);
	List.AddRect(IconPoint(At, 0.53f, 0.53f), IconPoint(At, 0.85f, 0.8f), Colour, 0.0f, 0, 1.5f);
}

// The views past DebugView_None, in their order
constexpr IconDraw ViewIcons[] = { IconOverdrawRaster, IconOverdrawShaded, IconClusters, IconTriangles, IconInstances, IconMaterials, IconLights, IconBase, IconNormal, IconRoughness, IconHemi, IconLmap, IconStreaming, IconLit, IconHighlight, IconMirror, IconHeightfield, IconVelocity, IconMetalness, IconWind, IconVFogTransmittance, IconVFogSlice,
	IconDirect, IconSkylight, IconIndirect, IconIndirectAO };
static_assert(std::size(ViewIcons) == DebugView_Count - 1);

bool IconButton(const char* Id, IconDraw Draw, bool IsActive, const char* Tooltip)
{
	static const ImGuiCol Backgrounds[] = { ImGuiCol_Button, ImGuiCol_ButtonHovered, ImGuiCol_ButtonActive, ImGuiCol_ButtonActive };
	const ImVec2 At = ImGui::GetCursorScreenPos();
	const bool IsPressed = ImGui::InvisibleButton(Id, ImVec2(IconSize, IconSize));
	const bool IsHovered = ImGui::IsItemHovered();
	ImDrawList& List = *ImGui::GetWindowDrawList();
	List.AddRectFilled(At, ImVec2(At.x + IconSize, At.y + IconSize), ImGui::GetColorU32(Backgrounds[IsHovered + 2 * IsActive]), 4.0f);
	Draw(List, At, ImGui::GetColorU32(ImGuiCol_Text));

	if (IsHovered)
	{
		ImGui::SetTooltip("%s", Tooltip);
	}

	return IsPressed;
}

// The targets hold what they hold in alpha: they are drawn with no blending
void DrawTarget(ImDrawList& List, CTexture& Texture, const TargetView& View, const ImVec2& Min, const ImVec2& Max, const ImVec2& UvMin = ImVec2(0.0f, 0.0f), const ImVec2& UvMax = ImVec2(1.0f, 1.0f))
{
	const ImVec4 Tint(View.Channels[0] * View.Brightness, View.Channels[1] * View.Brightness, View.Channels[2] * View.Brightness, 1.0f);
	List.AddCallback(ImGuiNri::OpaqueCallback, nullptr);
	List.AddImage(Texture.GetImage(), Min, Max, UvMin, UvMax, ImGui::GetColorU32(Tint));
	List.AddCallback(ImDrawCallback_ResetRenderState, nullptr);
}
} // namespace

#ifdef DEBUG_DRAW
Fvector4 HdrPost::PlotBin(const Plot& Data, u32 I) const
{
	if (PlotAxis == 2)
	{
		return Data.Bins[I];
	}
	const auto& Pair = Data.Shared[I];
	const float U = float(I) / 255.0f;
	Fvector4 Bin;
	if (PlotAxis == 0)
	{
		Bin.set(Pair.x, Pair.y, U, 0.0f);
	}
	else
	{
		Bin.set(Pair.z, Pair.w, std::exp2(16.0f * U - 12.0f), 0.0f);
	}
	return Bin;
}

float HdrPost::PlotPeak(const Plot& Data) const
{
	float Peak = 0.0f;
	for (u32 I = 0; I < 256; ++I)
	{
		const auto& Pair = PlotAxis == 2 ? Data.Bins[I] : Data.Shared[I];
		const float Value = PlotAxis == 1 ? (Weighted ? Pair.w : Pair.z) : (Weighted ? Pair.y : Pair.x);
		Peak = std::max(Peak, Value);
	}
	return Peak;
}

void HdrPost::DrawPlot(const char* Name, const Plot& Data, float Peak) const
{
	const auto& Levels = Data.Levels;
	const auto& Means = Data.Means;
	const auto& Compare = Data.Comparison;
	ImGui::Separator();
	ImGui::Text("%s    %.0f cells    mean %.5g    Y >= 1  %.2f%%", Name, Means.w, Levels.x,
		100.0f * Data.Shared[255].x / std::max(1.0f, Means.w));
	if (Means.w <= 0)
	{
		ImGui::TextDisabled(Shown.View ? "No surface samples in the centre." : "Empty centre. The meter falls back to the full frame.");
		return;
	}

	const auto Value = [this](const Fvector4& Bin) { return Weighted ? Bin.y : Bin.x; };
	float Retained = 0.0f;
	float NearBlack = 0.0f;
	for (const auto& Bin : Data.Bins)
	{
		Retained += Bin.w;
		if (Bin.z < 0.001f && Bin.x > 0)
		{
			NearBlack += Bin.y * Bin.w / Bin.x;
		}
	}

	const ImVec2 Min = ImGui::GetCursorScreenPos();
	const ImVec2 Size(std::max(1.0f, ImGui::GetContentRegionAvail().x), 4.5f * ImGui::GetFontSize());
	const ImVec2 Max(Min.x + Size.x, Min.y + Size.y);
	ImGui::Dummy(Size);
	ImDrawList& List = *ImGui::GetWindowDrawList();
	List.AddRectFilled(Min, Max, IM_COL32(17, 22, 30, 255));
	for (int I = 1; I < 4; ++I)
	{
		const float Y = Min.y + I * Size.y * 0.25f;
		List.AddLine(ImVec2(Min.x, Y), ImVec2(Max.x, Y), IM_COL32(66, 75, 89, 160));
	}
	const float Step = Size.x / 256.0f;
	const bool Hovered = ImGui::IsItemHovered();
	const float Mouse = ImGui::GetMousePos().x;
	const u32 Cursor = Hovered ? u32(std::clamp((Mouse - Min.x) / Step, 0.0f, 255.0f)) : 0;
	float Start = 0.0f;
	Fvector4 Selected = {};
	float Mass = 0.0f;
	for (u32 I = 0; I < 256; ++I)
	{
		auto Bin = PlotBin(Data, I);
		if (PlotAxis != 2)
		{
			// Cut the same sample ranks even where a display bin straddles a tail.
			const float End = Start + Bin.x;
			Bin.w = std::max(0.0f, std::min(End, Compare.w + Retained) - std::max(Start, Compare.w));
			Start = End;
		}
		if (I == Cursor)
		{
			Selected = Bin;
		}
		if (Bin.x > 0 && Peak > 0)
		{
			Mass += Bin.y * Bin.w / Bin.x;
			const float X = Min.x + Step * I;
			const float H = Size.y * Value(Bin) / Peak;
			const float Kept = H * Bin.w / Bin.x;
			const float Right = std::min(Max.x, X + std::max(1.0f, Step));
			List.AddRectFilled(ImVec2(X, Max.y - H), ImVec2(Right, Max.y), IM_COL32(103, 114, 135, 255));
			if (Kept > 0)
			{
				List.AddRectFilled(ImVec2(X, Max.y - Kept), ImVec2(Right, Max.y), IM_COL32(58, 190, 208, 255));
			}
		}
	}
	const float Low = PlotBin(Data, 0).z;
	const float High = PlotBin(Data, 255).z;
	const float Span = PlotAxis == 0 ? 1.0f : std::log2(High / Low);
	const float Position = PlotAxis == 0 ? Compare.x : (Span > 0 ? std::log2(Compare.x / Low) / Span : 0.0f);
	const float Marker = Min.x + Step * (0.5f + 255.0f * std::clamp(Position, 0.0f, 1.0f));
	List.AddLine(ImVec2(Marker, Min.y), ImVec2(Marker, Max.y), IM_COL32(255, 191, 78, 255), 2.0f);

	if (Hovered)
	{
		List.AddLine(ImVec2(Mouse, Min.y), ImVec2(Mouse, Max.y), IM_COL32_WHITE);
		ImGui::BeginTooltip();
		if (PlotAxis != 2 && Cursor == 255)
		{
			ImGui::Text("Bin 255    Y >= %.6g", High);
		}
		else
		{
			const float Left = PlotAxis == 1 && Cursor == 0 ? 0.0f : Selected.z;
			ImGui::Text("Bin %u    Y %.6g .. %.6g", Cursor, Left, PlotBin(Data, std::min(Cursor + 1, 255u)).z);
		}
		ImGui::Text("%.0f cells (%.2f%%)    retained %.0f", Selected.x, 100.0f * Selected.x / Means.w, Selected.w);
		ImGui::Text("Weight %.4g    retained mass %.2f%%", Selected.y, 100.0f * Selected.y * Selected.w / std::max(1e-10f, Selected.x * Mass));
		ImGui::EndTooltip();
	}
	if (PlotAxis != 2)
	{
		const char* Linear[] = { "0", "0.25", "0.5", "0.75", "1+" };
		const char* Stops[] = { "-12", "-8", "-4", "0", "+4 EV" };
		for (u32 I = 0; I < 5; ++I)
		{
			const char* Label = PlotAxis == 0 ? Linear[I] : Stops[I];
			const float X = Min.x + Size.x * (I * 0.25f);
			List.AddLine(ImVec2(X, Min.y), ImVec2(X, Max.y), IM_COL32(160, 180, 210, 75));
			List.AddText(ImVec2(X - ImGui::CalcTextSize(Label).x * (I * 0.25f), Max.y), ImGui::GetColorU32(ImGuiCol_TextDisabled), Label);
		}
		ImGui::Dummy(ImVec2(0, ImGui::GetFontSize()));
	}
	ImGui::Text("Data %.5g .. %.5g    peak scale %.4g    low / mid / high %.4g / %.4g / %.4g",
		Levels.y, Levels.z, Peak, Means.x, Means.y, Means.z);
	ImGui::Text("Weighted G %.6g    equal weights %.6g    depth shift %+.2f stops",
		Compare.x, Compare.y, std::log2(Compare.y / Compare.x));
	ImGui::TextDisabled("Retained weight below Y 0.001 (bin edges)    %.1f%%", 100.0f * NearBlack / std::max(1e-10f, Compare.z));
}

void HdrPost::DrawPixels() const
{
	const float Power = Shown.Camera.x == 0 ? 2.2f : Shown.Curve.Gamma;
	ImGui::Separator();
	ImGui::Text("Pixel (%u, %u)   %s   |   gamma %.3g   brightness %.3g   contrast %.3g", Shown.X, Shown.Y,
		Freeze ? "frozen" : Shown.Hovered ? "cursor" : "held", Shown.Controls.x, Shown.Controls.y, Shown.Controls.z);
	if (ImGui::BeginTable("##hdr_pixels", 6, ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersInnerV | ImGuiTableFlags_SizingFixedFit | ImGuiTableFlags_ScrollX,
		ImVec2(0.0f, ImGui::GetTextLineHeightWithSpacing() * 5.0f + ImGui::GetStyle().ScrollbarSize)))
	{
		ImGui::TableSetupColumn("Stage");
		ImGui::TableSetupColumn("RGB / source");
		ImGui::TableSetupColumn("RGB / linear");
		ImGui::TableSetupColumn("Y");
		ImGui::TableSetupColumn("EV (1)");
		ImGui::TableSetupColumn("EV (0.18)");
		ImGui::TableHeadersRow();
		const char* Scene = Shown.View ? debug_view_token[Shown.View].name : "Scene";
		const char* Names[] = { Capture.Pixels[0].w > 0 ? Scene : "Sky background", "SDR", "Gamma" };
		for (u32 I = 0; I < 3; ++I)
		{
			const auto& Raw = Capture.Pixels[I];
			const auto Linear = [I, Power](float C) { return I == 0 ? C : std::pow(C, Power); };
			const float R = Linear(Raw.x);
			const float G = Linear(Raw.y);
			const float B = Linear(Raw.z);
			// Same weights as HdrY, without the histogram's spatial filter or depth mask.
			const float Y = 0.2125f * R + 0.7154f * G + 0.0721f * B;
			ImGui::TableNextRow();
			ImGui::TableNextColumn();
			ImGui::TextUnformatted(Names[I]);
			ImGui::TableNextColumn();
			ImGui::Text("%.4g  %.4g  %.4g", Raw.x, Raw.y, Raw.z);
			ImGui::TableNextColumn();
			ImGui::Text("%.4g  %.4g  %.4g", R, G, B);
			ImGui::TableNextColumn();
			ImGui::Text("%.5g", Y);
			for (const float Reference : { 1.0f, 0.18f })
			{
				ImGui::TableNextColumn();
				if (Y > 0.0f && std::isfinite(Y))
				{
					ImGui::Text("%+.2f", std::log2(Y / Reference));
				}
				else
				{
					ImGui::TextUnformatted(Y == 0.0f ? "-inf" : "n/a");
				}
			}
		}
		ImGui::EndTable();
	}
	ImGui::TextDisabled("Hover the game picture. EV = log2(linear Y / reference). Both SDR rows use %.5g.", Power);
}

void HdrPost::DrawCameraControls()
{
	const auto Slider = [](const char* Name, float& Value, float Low, float High)
	{
		ImGui::SliderFloat(Name, &Value, Low, High, "%.6f", ImGuiSliderFlags_AlwaysClamp | ImGuiSliderFlags_NoRoundToFormat);
	};
	const auto& Used = Shown.Local;
	ImGui::Text("Local %s   shadows %.4g   highlights %.4g   detail %.6g   broad %.6g   gray %.4g",
		Shown.Camera.z > 0 ? "on" : "off", Used.Shadows, Used.Highlights, Used.Detail, Used.Blend, Shown.Exposure.x);
	if (ImGui::TreeNode("Local contrast"))
	{
		ImGui::BeginDisabled(Freeze);
		if (Shown.Camera.x == 1)
		{
			bool Enabled = Freeze ? Shown.FixedLocal : g_HdrFixedLocal != 0;
			if (ImGui::Checkbox("Enable with fixed exposure", &Enabled))
			{
				g_HdrFixedLocal = Enabled ? 1 : 0;
			}
		}
		auto& Params = Freeze ? Shown.Local : g_HdrLocal;
		Slider("Shadows", Params.Shadows, 0, 2);
		Slider("Highlights", Params.Highlights, 0, 2);
		Slider("Detail", Params.Detail, 0, 2);
		Slider("Broad mix", Params.Blend, 0, 1);
		if (ImGui::Button("Neutral"))
		{
			Params.Shadows = Params.Highlights = Params.Detail = 1.0f;
		}
		ImGui::SameLine();
		if (ImGui::Button("NFRT local"))
		{
			Params = { 1.0f, 1.0f, 1.34054506f, 0.493696988f };
		}
		ImGui::SameLine();
		if (ImGui::Button("Reset local"))
		{
			Params = {};
		}
		ImGui::EndDisabled();
		ImGui::TreePop();
	}
	if (ImGui::TreeNode("SDR tonemapper"))
	{
		ImGui::BeginDisabled(Freeze);
		auto& Tone = Freeze ? Shown.Curve : g_HdrTone;
		Slider("Middle input", Tone.Mid, 0.1f, 48);
		Slider("High slope", Tone.HighSlope, 0, 1);
		Slider("Black", Tone.Black, 0, 1);
		Slider("White", Tone.White, 2, 200);
		Slider("Surround", Tone.Surround, 0.5f, 1.5f);
		Slider("SDR gamma", Tone.Gamma, 1, 3);
		Slider("RRT saturation", Tone.RenderSaturation, 0, 2);
		Slider("ODT saturation", Tone.OutputSaturation, 0, 2);
		Slider("Luminance mix", Tone.Luma, 0, 1);
		Slider("Gamut compression", Tone.Gamut, 0, 1);
		Slider("Glow", Tone.Glow, 0, 2);
		Slider("Red modifier", Tone.Red, 0, 2);
		if (ImGui::Button("Reset tonemapper"))
		{
			Tone = {};
		}
		ImGui::EndDisabled();
		ImGui::TreePop();
	}
}

void HdrPost::DrawHistograms()
{
	if (!ShowHistograms)
	{
		Freeze = false;
		return;
	}

	const float Unit = ImGui::GetFontSize();
	const ImVec2 Room = ImGui::GetMainViewport()->WorkSize;
	ImGui::SetNextWindowSize(ImVec2(std::min(55.0f * Unit, Room.x * 0.95f), std::min(57.0f * Unit, Room.y * 0.95f)), ImGuiCond_FirstUseEver);
	if (!ImGui::Begin("HDR histograms", &ShowHistograms))
	{
		ImGui::End();
		return;
	}

	RequestedFrame = DevicePtr->dwFrame;
	const auto& Manager = CImGuiManager::Instance();
	const bool Pick = !Freeze && Manager.IsGameViewHovered();
	const bool Pin = Pick && ImGui::GetIO().KeyCtrl && ImGui::IsMouseClicked(ImGuiMouseButton_Left);
	HoveredPicture = Pick && !LockPixel;
	if (HoveredPicture || Pin)
	{
		const ImVec2 At = Manager.GetGameViewMouse();
		Probe.set(At.x, At.y);
	}
	if (Pin)
	{
		LockPixel = true;
		HoveredPicture = false;
	}

	ImGui::BeginDisabled(Freeze);
	ImGui::SetNextItemWidth(12.0f * Unit);
	if (ImGui::BeginCombo("##light_view", debug_view_token[ps_r_debug_view].name))
	{
		for (const u32 View : { DebugView_None, DebugView_Direct, DebugView_Skylight, DebugView_Indirect, DebugView_IndirectAO, DebugView_Lit })
		{
			if (ImGui::Selectable(debug_view_token[View].name, ps_r_debug_view == View))
			{
				ps_r_debug_view = View;
			}
		}
		ImGui::EndCombo();
	}
	ImGui::SameLine();
	ImGui::Checkbox("Lock pixel", &LockPixel);
	ImGui::SameLine();
	ImGui::TextDisabled("Ctrl + click the game picture to pin or move the probe.");
	ImGui::EndDisabled();
	ImGui::SetNextItemWidth(17.0f * Unit);
	ImGui::Combo("##axis", &PlotAxis, "Shared linear 0..1\0Shared log2 -12..+4 EV\0Meter log2 (individual)\0");
	ImGui::SameLine();
	ImGui::BeginDisabled(Freeze);
	ImGui::Checkbox("Decode SDR", &Decode);
	ImGui::EndDisabled();
	ImGui::SameLine();
	ImGui::Checkbox("Plot weights", &Weighted);
	if (Ready)
	{
		ImGui::SameLine();
		ImGui::Checkbox("Freeze", &Freeze);
		ImGui::Text("Frame %u    %.0fx%.0f    field %.0fx%.0f", Shown.Frame, Shown.Size.x, Shown.Size.y, Shown.Size.z, Shown.Size.w);
	}
	if (Failed || !Ready || (!Freeze && Shown.View != ps_r_debug_view))
	{
		ImGui::TextWrapped("%s", Failed ? "Histogram capture failed. Check the renderer log." :
			"Waiting for a level frame. Use medium or higher shading quality and select off, direct, skylight, indirect, indirect_ao or lit.");
		ImGui::End();
		return;
	}

	const auto& Camera = Shown.Camera;
	const auto& State = Capture.State;
	const auto& Extra = Capture.Extra;
	const auto& Exposure = Shown.Exposure;
	const auto& Time = Shown.Time;
	if (Shown.View)
	{
		ImGui::Text("Light / %s    sun %.3g    hemi %.3g    ambient %.3g    screen AO %s", debug_view_token[Shown.View].name,
			Shown.SunScale, Shown.HemiScale, Shown.AmbientScale, Shown.Occlusion ? "on" : "off");
		if (Shown.SkyDiffuse.x > 0.0f)
		{
			ImGui::Text("SH9 %.1f%%    sky brightness %.3g    light scale %.3g    ground albedo %.3g",
				Shown.SkyDiffuse.x * 100.0f, Shown.SkyDiffuse.w, Shown.SkyDiffuse.y, Shown.SkyDiffuse.z);
		}
		ImGui::TextDisabled("Linear light before albedo. Plots exclude sky and HUD. Fixed classic display on 50%% grey.");
	}
	else if (Camera.x == 2)
	{
		const float Request = State.w + Extra.z + Time.w;
		const bool Held = Capture.Before.Levels.w <= 0 || Capture.Before.Levels.z <= 1e-6f;
		const char* Status = Held ? "empty / black" : Request > Exposure.z ? "MAX limit" : Request < Exposure.y ? "MIN limit" : "in range";
		ImGui::Text("Auto 2    EV %+.3f    gain %.4gx    target %+.3f    %s", State.y, State.x, State.z, Status);
		ImGui::Text("Base %+.3f    curve %+.3f    bias %+.3f    requested %+.3f EV", State.w, Extra.z, Time.w, Request);
		ImGui::Text("Gray %.3f    limits [%+.2f, %+.2f]    curve mix %.2f    response %.2f",
			Exposure.x, Exposure.y, Exposure.z, Exposure.w, Time.z);
		ImGui::Text("G x gain %.5g    Cinema %+.2f EV    dt %.1f ms    %s", Capture.Before.Comparison.x * State.x,
			Shown.Bloom.w, Time.x * 1000.0f, Time.y > 0 ? "history" : "reset");
		ImGui::Text("WB %.2f (%.0f -> %.0f K)    pull %.2f    mired %+.1f    tint %.2f",
			Shown.White.x, Extra.x, Extra.y, Shown.White.y, Shown.White.z, Shown.White.w);
		ImGui::Text("Field %.2f    procedural / grade / mask %.0f / %.0f / %.0f",
			Camera.w, Shown.Looks.x, Shown.Looks.y, Shown.Looks.z);
	}
	else if (Camera.x == 1)
	{
		ImGui::Text("Fixed 1    EV %+.3f    gain %.4gx", Camera.y, std::exp2(Camera.y));
	}
	else
	{
		ImGui::Text("Classic 0    adapted input %.5g    bias %+.2f    Cinema %+.2f EV", Extra.w, Shown.Tone.w, Shown.Bloom.w);
		ImGui::Text("Compression %.3g    desaturation %.3g    white %.3g", Shown.Tone.x, Shown.Tone.y, Shown.Tone.z);
	}
	ImGui::Text("Sky %s    bloom %.3g    fog scatter %.3g", Shown.Sky ? "procedural" : "textures", Shown.Bloom.x, Shown.Scatter.x);
	if (Camera.x != 1)
	{
		ImGui::SameLine();
		ImGui::Text("   saturation %.3g    vignette %s", Shown.Display.x, Shown.Display.y > 0 ? "on" : "off");
	}
	if (Camera.x != 0)
	{
		DrawCameraControls();
	}
	DrawPixels();
	const float BeforePeak = PlotPeak(Capture.Before);
	const float AfterPeak = PlotPeak(Capture.After);
	const float OutputPeak = PlotPeak(Capture.Output);
	const float SharedPeak = std::max({ BeforePeak, AfterPeak, OutputPeak });
	const char* After = Shown.Decode ? (Camera.x == 0 ? "SDR / linear estimate (2.2)" : "SDR / linear") : "SDR / encoded RGB";
	DrawPlot(Shown.View ? "Surface light / linear HDR" : "Scene / linear HDR", Capture.Before, PlotAxis == 2 ? BeforePeak : SharedPeak);
	DrawPlot(After, Capture.After, PlotAxis == 2 ? AfterPeak : SharedPeak);
	const char* Output = Shown.Decode ? "Gamma / linear estimate" : "Gamma / encoded RGB";
	DrawPlot(Output, Capture.Output, PlotAxis == 2 ? OutputPeak : SharedPeak);
	ImGui::TextDisabled("Centre 50%% x 50%%    cyan = retained    grey = tails    gold = weighted G");
	ImGui::End();
}
#endif

void CRenderTarget::DrawDebugWindow()
{
	// A view an icon on the top bar, the one that is on lit; pressing it again returns the frame
	if (Engine.External.EditorStates[static_cast<u8>(EditorUI::Helpers_DebugViews)] && CImGuiManager::Instance().BeginBarStrip("##RenderDebug", IconSize))
	{
		for (u32 Mode = 1; Mode < DebugView_Count; ++Mode)
		{
			ImGui::PushID(int(Mode));

			if (IconButton("##view", ViewIcons[Mode - 1], ps_r_debug_view == Mode, debug_view_token[Mode].name))
			{
				ps_r_debug_view = ps_r_debug_view == Mode ? u32(DebugView_None) : Mode;
			}

			ImGui::PopID();

			if (Mode + 1 < DebugView_Count)
			{
				ImGui::SameLine(0.0f, Mode == DebugView_OverdrawShaded || Mode == DebugView_Materials ? 16.0f : 4.0f);
			}
		}

		CImGuiManager::Instance().EndBarStrip();
	}

	bool& IsOpen = Engine.External.EditorStates[static_cast<u8>(EditorUI::Shaders)];

	if (!IsOpen)
	{
		return;
	}

#ifdef DEBUG_DRAW
	CameraPost.DrawHistograms();
#endif

	if (!ImGui::Begin("GraphicDebug", &IsOpen, ImGuiWindowFlags_NoTitleBar | ImGuiWindowFlags_NoCollapse))
	{
		ImGui::End();
		return;
	}

	if (IconButton("##tiles", IconTiles, IsTiled, "Tiles on screen"))
	{
		IsTiled = !IsTiled;
	}

	if (IsTiled)
	{
		ImGui::SameLine(0.0f, 8.0f);
		ImGui::SetNextItemWidth(120.0f);
		ImGui::SliderInt("##columns", &TileColumns, 1, 4, "%d columns");
	}

#ifdef DEBUG_DRAW
	ImGui::Checkbox("HDR histograms", &CameraPost.ShowHistograms);
#endif
	ImGui::Separator();

	CTexture* Tiles[64];
	const TargetView* TileViews[64];
	u32 TileCount = 0;

	const auto Show = [&](const ref_texture& Handle)
	{
		if (!Handle || !Handle->GetSurface())
		{
			return;
		}

		CTexture& Texture = *Handle;
		TargetView& View = TargetViews[Texture.cName.c_str()];
		ImGui::PushID(&Texture);
		ImGui::Checkbox("##show", &View.IsShown);
		ImGui::SameLine();
		ImGui::Text("%s  %s  %ux%u", Texture.cName.c_str(), magic_enum::enum_name(Texture.get_Format()).data(), u32(Texture.get_Width()), u32(Texture.get_Height()));

		if (View.IsShown)
		{
			ImGui::Checkbox("R", &View.Channels[0]);
			ImGui::SameLine();
			ImGui::Checkbox("G", &View.Channels[1]);
			ImGui::SameLine();
			ImGui::Checkbox("B", &View.Channels[2]);
			ImGui::SameLine();
			ImGui::SetNextItemWidth(160.0f);
			ImGui::SliderFloat("Brightness", &View.Brightness, 0.0f, 1.0f);

			if (IsTiled && TileCount < 64)
			{
				Tiles[TileCount] = &Texture;
				TileViews[TileCount++] = &View;
			}
			else if (!IsTiled)
			{
				const float Width = ImGui::GetContentRegionAvail().x;
				const ImVec2 Size(Width, Width * float(Texture.get_Height()) / float(Texture.get_Width()));
				const ImVec2 Min = ImGui::GetCursorScreenPos();
				ImGui::Dummy(Size);
				DrawTarget(*ImGui::GetWindowDrawList(), Texture, View, Min, ImVec2(Min.x + Size.x, Min.y + Size.y));

				// Under the cursor: 32 texels of the target, eight times as large
				if (ImGui::IsItemHovered())
				{
					const ImVec2 Mouse = ImGui::GetMousePos();
					const ImVec2 At((Mouse.x - Min.x) / Size.x, (Mouse.y - Min.y) / Size.y);
					const ImVec2 Half(16.0f / float(Texture.get_Width()), 16.0f / float(Texture.get_Height()));
					ImGui::BeginTooltip();
					ImGui::Text("%u, %u", u32(At.x * float(Texture.get_Width())), u32(At.y * float(Texture.get_Height())));
					const ImVec2 ZoomMin = ImGui::GetCursorScreenPos();
					ImGui::Dummy(ImVec2(256.0f, 256.0f));
					DrawTarget(*ImGui::GetWindowDrawList(), Texture, View, ZoomMin, ImVec2(ZoomMin.x + 256.0f, ZoomMin.y + 256.0f), ImVec2(At.x - Half.x, At.y - Half.y), ImVec2(At.x + Half.x, At.y + Half.y));
					ImGui::EndTooltip();
				}
			}
		}

		ImGui::PopID();
	};

	for (const ref_rt& Each : { rt_Generic_0, rt_Thin, rt_Ids, rt_Surface, rt_Velocity, rt_Accumulator, rt_Revealage, rt_Forward, rt_Position, rt_Back_Buffer_AA, rt_Back_Buffer, rt_BackbufferLUT, rt_Generic, rt_Generic_1,
			 rt_Generic_2, rt_upscaled_depth, rt_sslr, rt_sslr_temp, rt_sslr_data, rt_ssao_temp, rt_GtaoCurrent, rt_ui_pda, rt_Bloom_A, rt_Bloom_A2, rt_LUM_A, rt_LUM_B, rt_LUM_C, rt_LUM_D, rt_Reflection_forward })
	{
		Show(Each ? Each->pTexture : ref_texture());
	}

	Show(rt_smap_depth);
	Show(rt_smap_depth_sun);
	// A layer of the froxel fog while r_vfog_debug_slice picks one
	Show(RImplementation.VFog.DebugSlice());

	// The shown targets over the game's picture, a grid of them in a window of their own behind the others
	const CImGuiManager::GameViewRect Picture = CImGuiManager::Instance().GetGameViewRect();
	const ImVec2 Screen = Picture.Size;
	const ImVec2 Origin = Picture.Pos;

	// With nothing shown the window is not begun: a place set for it would go to the next window of the frame
	if (TileCount)
	{
		ImGui::SetNextWindowViewport(CImGuiManager::Instance().GetGameViewport()->ID);
		ImGui::SetNextWindowPos(Origin);
		ImGui::SetNextWindowSize(Screen);
	}

	constexpr ImGuiWindowFlags TileFlags = ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoInputs | ImGuiWindowFlags_NoBackground | ImGuiWindowFlags_NoSavedSettings | ImGuiWindowFlags_NoDocking | ImGuiWindowFlags_NoFocusOnAppearing |
		ImGuiWindowFlags_NoBringToFrontOnFocus | ImGuiWindowFlags_NoNav;

	if (TileCount && ImGui::Begin("##GraphicDebugTiles", nullptr, TileFlags))
	{
		ImDrawList& List = *ImGui::GetWindowDrawList();
		const u32 Columns = std::min(u32(TileColumns), TileCount);
		const u32 Rows = (TileCount + Columns - 1) / Columns;
		const ImVec2 Cell(Screen.x / float(Columns), Screen.y / float(Rows));

		for (u32 Tile = 0; Tile < TileCount; ++Tile)
		{
			CTexture& Texture = *Tiles[Tile];
			const float Fit = std::min(Cell.x / float(Texture.get_Width()), Cell.y / float(Texture.get_Height()));
			const ImVec2 Size(float(Texture.get_Width()) * Fit, float(Texture.get_Height()) * Fit);
			const ImVec2 Min(Origin.x + Cell.x * float(Tile % Columns) + (Cell.x - Size.x) * 0.5f, Origin.y + Cell.y * float(Tile / Columns) + (Cell.y - Size.y) * 0.5f);
			DrawTarget(List, Texture, *TileViews[Tile], Min, ImVec2(Min.x + Size.x, Min.y + Size.y));
			List.AddText(ImVec2(Min.x + 6.0f, Min.y + 4.0f), IM_COL32(255, 255, 0, 255), Texture.cName.c_str());
		}
	}

	if (TileCount)
	{
		ImGui::End();
	}

	ImGui::Separator();
	static int StackLevels = 0;
	ImGui::SliderInt("Stack Levels", &StackLevels, 0, 8);

	const auto& Stats = NriEvents::Results();

	for (size_t Index = 0; Index < Stats.count; ++Index)
	{
		const auto& Event = Stats.events[Index];

		if (Event.stack < StackLevels)
		{
			ImGui::Text("%*s%s: %.3fms", Event.stack * 2, " ", Event.name.c_str(), float((Event.end - Event.begin) / (Event.freq / 1000000)) * 0.001f);
		}
	}

	ImGui::End();
}
