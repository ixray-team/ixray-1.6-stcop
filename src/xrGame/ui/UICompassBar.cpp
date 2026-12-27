#include "StdAfx.h"
#include "UICompassBar.h"
#include "../Level.h"
#include "../map_location.h"
#include "../map_manager.h"
#include "../../xrEngine/xr_object.h"
#include "../../xrEngine/device.h"
#include "../../xrEngine/GameFont.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../xrUI/Widgets/UILines.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include <algorithm>
#include <cmath>
#include <array>
#include <tuple>
#include <utility>

static constexpr float CompassMinDistanceSq = 0.01f;
static constexpr u32 CompassWhite = 0xFFFFFFFF;

static u32 FadeCompassColor(u32 color, float factor)
{
	const int alpha = clampr(iFloor(static_cast<float>(color_get_A(color)) * factor), 0, 255);
	return subst_alpha(color, static_cast<u32>(alpha));
}

static void ApplyCompassShadow(CUIStatic& window, const SUITextureShadowParams& shadow)
{
	window.SetTextureShadow(shadow.enabled ? shadow : SUIShadowParams{});
}

static SUITextureShadowParams ResolveCompassShadow(const CMapLocation& location, const SUITextureShadowParams& fallback)
{
	const SUITextureShadowParams& shadow = location.GetCompassTextureShadow();
	return shadow.enabled || location.HasCompassShadowOverride() ? shadow : fallback;
}

static float GetCompassTextBottom(const CUIWindow& host, CUIStatic& text)
{
	CUILines& lines = *text.TextItemControl();
	CGameFont* font = lines.GetFont();
	const float textHeight = font ? font->CurrentHeight_() : text.GetHeight();
	const float hostHeight = host.GetHeight();

	switch (lines.GetVTextAlignment())
	{
	case valTop:
		return textHeight + lines.m_TextOffset.y;
	case valBotton:
		return hostHeight - lines.m_TextOffset.y;
	default:
		return (hostHeight + textHeight) * 0.5f + lines.m_TextOffset.y;
	}
}

static float GetCompassTextCenter(const CUIWindow& host, CUIStatic& text)
{
	CUILines& lines = *text.TextItemControl();
	const float hostWidth = host.GetWidth();
	CGameFont* font = lines.GetFont();
	if (!font)
	{
		return hostWidth * 0.5f;
	}

	float textWidth = 0.0f;
	if (const char* caption = lines.GetText(); caption && *caption)
	{
		textWidth = font->SizeOf_(caption);
		UI().ClientToScreenScaledWidth(textWidth);
	}

	const float offset = lines.m_TextOffset.x;
	switch (lines.GetTextAlignment())
	{
	case CGameFont::alLeft:
	case CGameFont::alJustify:
		return offset + textWidth * 0.5f;
	case CGameFont::alRight:
		return offset + hostWidth - textWidth * 0.5f;
	default:
		return offset + hostWidth * 0.5f;
	}
}

void CUICompassClipWindow::Draw()
{
	Frect clipRect;
	GetAbsoluteRect(clipRect);
	UI().PushScissor(clipRect);
	inherited::Draw();
	UI().PopScissor();
}

CUIStatic& CUICompassBar::Background()
{
	R_ASSERT(BackgroundStatic);
	return *BackgroundStatic;
}

void CUICompassBar::SetHudVisible(bool status)
{
	HudVisible = status;
	inherited::Show(status);
}

void CUICompassBar::Show(bool status)
{
	SetHudVisible(status);
}

void CUICompassBar::MotionEffect::Update(float Input)
{
	if (!Shader->inited())
	{
		return;
	}

	const float TargetLevel = clampr(Input * Intensity, 0.0f, 1.0f);
	const float Speed = TargetLevel > Level ? Attack : Release;
	Level += (TargetLevel - Level) * (1.0f - std::exp(-Speed * Device.fTimeDelta));
}

void CUICompassBar::UpdateMotion(float NoiseLevel, float VisibilityLevel)
{
	Noise.Update(NoiseLevel);
	Visibility.Update(VisibilityLevel);
}

void CUICompassBar::MotionEffect::Draw(const Frect& Bar) const
{
	const u32 Tint = FadeCompassColor(Color, Level);
	if (!Shader->inited() || (!DrawIdle && !color_get_A(Tint)))
	{
		return;
	}

	const float Left = UI().ClientToScreenScaledX(Bar.left + Bar.width() * (0.5f - Width * 0.5f)) - 0.5f;
	const float Right = Left + UI().ClientToScreenScaledX(Bar.width() * Width);
	const float Upper = UI().ClientToScreenScaledY(Bar.top + Bar.height() * Top) - 0.5f;
	const float Lower = Upper + UI().ClientToScreenScaledY(Bar.height() * Height);

	UIRender->SetShader(*Shader);
	UIRender->StartPrimitive(4, IUIRender::ptTriStrip, UI().m_currentPointType);
	UIRender->PushPoint(Left, Upper, 0.0f, Tint, -1.0f, 0.0f);
	UIRender->PushPoint(Right, Upper, 0.0f, Tint, 1.0f, 0.0f);
	UIRender->PushPoint(Left, Lower, 0.0f, Tint, -1.0f, 1.0f);
	UIRender->PushPoint(Right, Lower, 0.0f, Tint, 1.0f, 1.0f);
	UIRender->FlushPrimitive();
}

void CUICompassBar::Draw()
{
	if (HudVisible)
	{
		inherited::Draw();
		if (Noise.DrawIdle || Visibility.DrawIdle || Noise.Level > 0.0f || Visibility.Level > 0.0f)
		{
			Frect Bar;
			GetAbsoluteRect(Bar);
			Noise.Draw(Bar);
			Visibility.Draw(Bar);
		}
		if (Foreground && Foreground->GetCustomDraw() && Foreground->IsShown())
		{
			Foreground->Draw();
		}
	}
}

void CUICompassBar::SetActiveTarget(CMapLocation* location)
{
	if (ActiveLocation == location)
	{
		return;
	}

	ActiveLocation = location;
	CollectTimer = 0.0f;
}

void CUICompassBar::Reset()
{
	Noise.Level = 0.0f;
	Visibility.Level = 0.0f;
	ActiveLocation = nullptr;
	PreviousLocation = nullptr;
	ShownDistance.reset();
	TargetX = 0.0f;
	CollectTimer = 0.0f;
	UpdatedFrame = u32(-1);
	Spots.clear();

	for (SpotSlot& slot : Slots)
	{
		slot.Owner = nullptr;
	}
}

void CUICompassBar::ApplyLayout()
{
	const float kx = UI().get_current_kx();
	SetWndSize(Fvector2().set(BarPlacement.Size.x * UI_BASE_WIDTH * kx, BarPlacement.Size.y * UI_BASE_HEIGHT));
	SetWndPos(Fvector2().set(BarPlacement.Position.x * UI_BASE_WIDTH, BarPlacement.Position.y * UI_BASE_HEIGHT));

	const Fvector2 barSize = GetWndSize();
	const auto applyRelative = [&barSize](CUIWindow& window, const Placement& placement)
	{
		window.SetWndSize(Fvector2().set(placement.Size.x * barSize.x, placement.Size.y * barSize.y));
		window.SetWndPos(Fvector2().set(placement.Position.x * barSize.x, placement.Position.y * barSize.y));
	};

	if (BackgroundStatic)
	{
		if (BackgroundCentered)
		{
			BackgroundStatic->SetAlignment(waCenter);
		}
		applyRelative(*BackgroundStatic, BackgroundPlacement);
	}

	if (Foreground)
	{
		Foreground->SetWndSize(barSize);
		Foreground->SetWndPos(Fvector2().set(0.0f, 0.0f));
	}

	if (StripContainer)
	{
		applyRelative(*StripContainer, StripPlacement);
		ApplyStripLayout(Dial);
		ApplyStripLayout(Scale);

		const float width = StripContainer->GetWidth();
		const float height = StripContainer->GetHeight();
		for (const Mark& mark : Marks)
		{
			const Fvector2 size = Fvector2().set(mark.Width * width, mark.Height * height);
			mark.Host->SetWndPos(Fvector2().set(0.0f, mark.Top * height));
			mark.Host->SetWndSize(size);
			mark.Text->SetWndPos(Fvector2().set(0.0f, 0.0f));
			mark.Text->SetWndSize(size);
			ApplyMarkerLayout(mark);
		}
	}

	ApplyTargetLayout();
}

void CUICompassBar::ApplyStripLayout(LoopStrip& strip) const
{
	if (!strip.Head)
	{
		return;
	}

	const float width = StripContainer->GetWidth();
	const float height = StripContainer->GetHeight();
	const Fvector2 base = strip.Stretch ? Fvector2().set(width, height) : strip.NativeSize;

	strip.DrawSize.set(base.x * strip.Scale.x, base.y * strip.Scale.y);
	strip.DrawPosition.set(
		(width - strip.DrawSize.x) * 0.5f + strip.OffsetX.Resolve(width),
		(height - strip.DrawSize.y) * 0.5f + strip.OffsetY.Resolve(height));

	for (CUIStatic* piece : {strip.Head, strip.Tail})
	{
		if (piece)
		{
			piece->SetWndPos(strip.DrawPosition);
			piece->SetWndSize(strip.DrawSize);
		}
	}

	if (strip.Tail)
	{
		strip.Tail->Show(false);
	}
}

void CUICompassBar::ApplyMarkerLayout(const Mark& mark)
{
	if (!mark.Marker)
	{
		return;
	}

	const float hostHeight = mark.Host->GetHeight();
	float width = mark.Style.Width.Resolve(mark.Host->GetWidth());
	float height = mark.Style.Height.Resolve(hostHeight);
	const Frect& nativeRect = mark.Marker->GetTextureRect();

	if (width <= 0.0f)
	{
		width = nativeRect.width();
	}
	if (height <= 0.0f)
	{
		height = nativeRect.height();
	}

	mark.Marker->SetWndSize(Fvector2().set(width, height));
	mark.Marker->SetWndPos(Fvector2().set(
		GetCompassTextCenter(*mark.Host, *mark.Text) - width * 0.5f,
		GetCompassTextBottom(*mark.Host, *mark.Text) + mark.Style.OffsetY.Resolve(hostHeight)));
}

void CUICompassBar::ApplyTargetLayout()
{
	if (!Target.Container)
	{
		return;
	}

	if (const WidgetLayout& layout = Target.ContainerLayout; layout.Present)
	{
		Target.Container->SetWndSize(Fvector2().set(
			std::max(layout.Width.Resolve(GetWidth()), 1.0f),
			std::max(layout.Height.Resolve(GetHeight()), 1.0f)));
	}

	const auto place = [](CUIStatic* widget, const WidgetLayout& layout, float widthScale)
	{
		if (!widget)
		{
			return;
		}

		if (layout.Present)
		{
			widget->SetWndPos(Fvector2().set(layout.X.Resolve(UI_BASE_WIDTH), layout.Y.Resolve(UI_BASE_HEIGHT)));
			const Fvector2 size = Fvector2().set(layout.Width.Resolve(UI_BASE_WIDTH), layout.Height.Resolve(UI_BASE_HEIGHT));
			if (size.x > 0.0f && size.y > 0.0f)
			{
				widget->SetWndSize(size);
			}
		}

		widget->SetWndSize(Fvector2().set(widget->GetWidth() * widthScale, widget->GetHeight()));
	};

	const float kx = UI().get_current_kx();
	const float iconScale = kx > 0.0f ? kx : 1.0f;
	place(Target.Marker, Target.MarkerLayout, iconScale);
	place(Target.Distance, Target.DistanceLayout, 1.0f);
	place(Target.Arrow, Target.ArrowLayout, iconScale);
}

std::optional<float> CUICompassBar::ProjectAngle(float angle, float heading, bool clampToEdges) const
{
	const float width = StripContainer->GetWidth();
	if (Config.Fov <= 0.0f || width <= 0.0f)
	{
		return std::nullopt;
	}

	const float halfFov = Config.Fov * 0.5f;
	float delta = angle_normalize_signed(angle - heading);
	if (clampToEdges)
	{
		delta = std::clamp(delta, -halfFov, halfFov);
	}
	else if (std::abs(delta) > halfFov)
	{
		return std::nullopt;
	}

	return -(delta / halfFov) * width * 0.5f;
}

std::optional<float> CUICompassBar::ProjectPosition(const Fvector& target, const Fvector& origin, float heading, bool clampToEdges) const
{
	Fvector2 direction;
	direction.set(target.x - origin.x, target.z - origin.z);
	if (direction.square_magnitude() < CompassMinDistanceSq)
	{
		return 0.0f;
	}

	return ProjectAngle(direction.getH(), heading, clampToEdges);
}

float CUICompassBar::EdgeFade(float x) const
{
	const float width = StripContainer->GetWidth();
	if (width <= 0.0f)
	{
		return 1.0f;
	}

	const float position = x / width + 0.5f;
	if (position <= Config.FadeEdgeLow || position >= Config.FadeEdgeHigh)
	{
		return 0.0f;
	}

	const auto squaredRamp = [](float distance, float range)
	{
		const float ratio = range > 0.0f ? distance / range : 1.0f;
		return ratio * ratio;
	};

	if (position < Config.FadeInner)
	{
		return squaredRamp(position - Config.FadeEdgeLow, Config.FadeInner - Config.FadeEdgeLow);
	}
	if (position > Config.FadeOuter)
	{
		return squaredRamp(Config.FadeEdgeHigh - position, Config.FadeEdgeHigh - Config.FadeOuter);
	}
	return 1.0f;
}

float CUICompassBar::StepFade(float alpha, bool isVisible) const
{
	const float speed = std::max(isVisible ? Config.FadeInSpeed : Config.FadeOutSpeed, 1.0f);
	const float remaining = 1.0f - std::clamp(Device.fTimeDelta * speed, 0.0f, 1.0f);
	const float step = 1.0f - remaining * remaining;
	const float target = isVisible ? 1.0f : 0.0f;
	return std::clamp(alpha + (target - alpha) * step, 0.0f, 1.0f);
}

void CUICompassBar::ScrollStrip(const LoopStrip& strip, float heading) const
{
	if (!strip.Head)
	{
		return;
	}

	const float circumference = strip.NativeSize.x;
	const float viewWidth = StripContainer->GetWidth();
	const float kx = UI().get_current_kx();
	if (circumference <= 0.0f || viewWidth <= 0.0f || kx <= 0.0f || strip.DrawSize.x <= 0.0f || strip.DrawSize.y <= 0.0f)
	{
		return;
	}

	const float window = strip.MatchesFov
		? circumference * (Config.Fov / PI_MUL_2) * (strip.DrawSize.x / viewWidth)
		: viewWidth / kx * (circumference / strip.Circumference);
	if (window <= 0.0f)
	{
		return;
	}

	const float center = (strip.HeadingBias - heading + PI) / PI_MUL_2;
	float start = center * circumference - window * 0.5f;
	if (strip.Loop)
	{
		start = fmodf(start, circumference);
		if (start < 0.0f)
		{
			start += circumference;
		}
	}
	else
	{
		start = clampr(start, 0.0f, circumference - window);
	}

	const auto showPiece = [&strip](CUIStatic& piece, float sourceStart, float sourceWidth, float screenOffset, float screenWidth)
	{
		Frect rect = strip.SourceRect;
		rect.x1 = strip.SourceRect.x1 + sourceStart;
		rect.x2 = rect.x1 + sourceWidth;
		piece.SetTextureRect(rect);
		piece.SetWndPos(Fvector2().set(strip.DrawPosition.x + screenOffset, strip.DrawPosition.y));
		piece.SetWndSize(Fvector2().set(screenWidth, strip.DrawSize.y));
		piece.Show(true);
	};

	const bool wraps = strip.Tail && start + window > circumference + 0.001f;
	if (!wraps)
	{
		showPiece(*strip.Head, start, window, 0.0f, strip.DrawSize.x);
		if (strip.Tail)
		{
			strip.Tail->Show(false);
		}
		return;
	}

	const float headWidth = circumference - start;
	const float headScreenWidth = strip.DrawSize.x * (headWidth / window);
	showPiece(*strip.Head, start, headWidth, 0.0f, headScreenWidth);
	showPiece(*strip.Tail, 0.0f, window - headWidth, headScreenWidth, strip.DrawSize.x - headScreenWidth);
}

void CUICompassBar::UpdateMarks(float heading)
{
	const float center = StripContainer->GetWidth() * 0.5f;

	for (Mark& mark : Marks)
	{
		const std::optional<float> x = ProjectAngle(mark.Angle, heading, false);
		mark.Alpha = StepFade(mark.Alpha, x.has_value());

		const float alpha = x ? mark.Alpha * EdgeFade(*x) : 0.0f;
		const bool isVisible = alpha > Config.MinVisibleAlpha;
		mark.Host->Show(isVisible);
		if (!isVisible)
		{
			continue;
		}

		mark.Host->SetWndPos(Fvector2().set(center + *x - mark.Host->GetWidth() * 0.5f, mark.Host->GetWndPos().y));
		mark.Text->SetTextColor(FadeCompassColor(mark.TextColor, alpha));
		if (mark.Marker)
		{
			mark.Marker->SetTextureColor(FadeCompassColor(mark.MarkerColor, alpha));
		}
	}
}

void CUICompassBar::CollectSpots(const Fvector& origin, const shared_str& levelName)
{
	Spots.clear();
	if (!Config.ShowSpots)
	{
		return;
	}

	CMapManager& manager = Level().MapManager();
	LocationScratch.clear();
	{
		xrCriticalSectionGuard guard(manager.UpdateCS);
		for (const SLocationKey& key : manager.Locations())
		{
			if (key.location)
			{
				LocationScratch.push_back(key.location);
			}
		}
	}

	const Fvector2 parentSize = StripContainer->GetWndSize();
	const Fvector2 defaultSize = Fvector2().set(Config.SpotWidth.Resolve(parentSize.x), Config.SpotHeight.Resolve(parentSize.y));

	for (CMapLocation* location : LocationScratch)
	{
		const bool isCandidate = location != ActiveLocation &&
			(location->ShowOnCompass() || location->HasCompassConfig()) &&
			location->SpotEnabled() && location->Update() &&
			location->GetLevelName() == levelName && location->GetCompassTexture().size() > 0;
		if (!isCandidate)
		{
			continue;
		}

		const Fvector position = location->GetLastPosition();
		const float distance = origin.distance_to(position);
		if (const float maxDistance = location->GetCompassMaxDist(); maxDistance > 0.0f && distance > maxDistance)
		{
			continue;
		}

		const u32 locationColor = location->GetCompassColor();
		const Fvector2 locationSize = location->GetCompassSize();

		Spot& spot = Spots.emplace_back();
		spot.Owner = location;
		spot.Position = position;
		spot.Offset.set(location->GetCompassOffsetX(), location->GetCompassOffsetY());
		spot.Size = locationSize.x > 0.0f && locationSize.y > 0.0f ? locationSize : defaultSize;
		spot.Texture = location->GetCompassTexture();
		spot.Shadow = ResolveCompassShadow(*location, Config.SpotShadow);
		spot.Align = location->GetCompassVertAlign();
		spot.Distance = distance;
		spot.Color = locationColor ? locationColor : Config.SpotColor ? Config.SpotColor : CompassWhite;
		spot.Kind = static_cast<u8>(std::to_underlying(location->GetCompassSpotKind()));
	}

	std::ranges::sort(Spots, [](const Spot& left, const Spot& right)
	{
		return std::tie(right.Distance, left.Kind) < std::tie(left.Distance, right.Kind);
	});
}

CUICompassBar::SpotSlot* CUICompassBar::AcquireSlot(const CMapLocation* owner)
{
	if (const auto owned = std::ranges::find(Slots, owner, &SpotSlot::Owner); owned != Slots.end())
	{
		return &*owned;
	}

	const auto isFree = [this](const SpotSlot& slot)
	{
		return !slot.Owner || (!slot.Used && slot.Alpha <= Config.MinVisibleAlpha);
	};
	if (const auto available = std::ranges::find_if(Slots, isFree); available != Slots.end())
	{
		available->Owner = owner;
		available->Alpha = 0.0f;
		return &*available;
	}

	if (Slots.size() >= MaxSpots)
	{
		return nullptr;
	}

	SpotSlot& slot = Slots.emplace_back();
	slot.Owner = owner;
	slot.Window = new CUIStatic();
	slot.Window->SetAutoDelete(true);
	slot.Window->SetStretchTexture(true);
	Foreground->AttachChild(slot.Window);
	return &slot;
}

void CUICompassBar::PlaceSpot(SpotSlot& slot, const Spot& spot, float projectedX)
{
	const Fvector2 parentSize = StripContainer->GetWndSize();
	const float kx = UI().get_current_kx();
	const float alignFactor = Config.SpotAlign == alRight ? 1.0f : Config.SpotAlign == alCenter ? 0.5f : 0.0f;
	const float relativeX = projectedX + Config.SpotOffsetX.Resolve(parentSize.x) + spot.Offset.x - spot.Size.x * alignFactor;
	const float aspectOffset = kx > 0.0f ? spot.Size.x * alignFactor * (1.0f - kx) : 0.0f;
	const float offsetY = spot.Offset.y + Config.SpotOffsetY.Resolve(parentSize.y);

	float y = 0.0f;
	switch (spot.Align)
	{
	case valTop:
		y = offsetY;
		break;
	case valBotton:
		y = GetHeight() + offsetY - spot.Size.y;
		break;
	default:
		y = (GetHeight() - spot.Size.y) * 0.5f + offsetY;
		break;
	}

	CUIStatic& window = *slot.Window;
	window.SetWndSize(Fvector2().set(spot.Size.x * kx, spot.Size.y));
	if (slot.Texture != spot.Texture)
	{
		CUITextureMaster::InitSizedTexture(spot.Texture, &window.GetUIStaticItem(), window.GetWidth(), window.GetHeight());
		slot.Texture = spot.Texture;
	}
	ApplyCompassShadow(window, spot.Shadow);
	window.SetWndPos(Fvector2().set(StripContainer->GetWndRect().left + parentSize.x * 0.5f + relativeX + aspectOffset, y));

	slot.Used = true;
	slot.Color = spot.Color;
	slot.Alpha = StepFade(slot.Alpha, true);

	const float alpha = slot.Alpha * EdgeFade(relativeX);
	window.SetTextureColor(FadeCompassColor(slot.Color, alpha));
	window.Show(alpha > Config.MinVisibleAlpha);
}

void CUICompassBar::FadeUnusedSlots()
{
	const Frect stripRect = StripContainer->GetWndRect();

	for (SpotSlot& slot : Slots)
	{
		if (slot.Used)
		{
			continue;
		}

		slot.Alpha = StepFade(slot.Alpha, false);
		const float x = slot.Window->GetWndPos().x;
		const bool isVisible = slot.Alpha > Config.MinVisibleAlpha && x >= stripRect.left && x <= stripRect.right;
		slot.Window->Show(isVisible);

		if (isVisible)
		{
			slot.Window->SetTextureColor(FadeCompassColor(slot.Color, slot.Alpha));
		}
		else
		{
			slot.Owner = nullptr;
		}
	}
}

void CUICompassBar::UpdateSpots(float heading, const Fvector& origin)
{
	for (SpotSlot& slot : Slots)
	{
		slot.Used = false;
	}

	for (const Spot& spot : Spots)
	{
		const std::optional<float> x = ProjectPosition(spot.Position, origin, heading, false);
		if (!x)
		{
			continue;
		}

		if (SpotSlot* slot = AcquireSlot(spot.Owner))
		{
			PlaceSpot(*slot, spot, *x);
		}
	}

	FadeUnusedSlots();
}

void CUICompassBar::UpdateActiveTarget(float heading, const Fvector& origin, const shared_str& levelName)
{
	if (!Target.Container)
	{
		return;
	}

	Target.Container->Show(false);
	if (!SingleCompatible || (!Target.Marker && !Target.Distance))
	{
		return;
	}

	if (!ActiveLocation)
	{
		PreviousLocation = nullptr;
		return;
	}
	if (!ActiveLocation->Update())
	{
		return;
	}
	if (ActiveLocation->GetLevelName() != levelName)
	{
		PreviousLocation = nullptr;
		return;
	}

	const Fvector position = ActiveLocation->GetLastPosition();
	const float distance = origin.distance_to(position);
	const float width = StripContainer->GetWidth();
	const float padding = Config.TargetPadding.Resolve(width);
	const std::optional<float> projected = ProjectPosition(position, origin, heading, true);
	const float x = projected ? clampr(width * 0.5f + *projected, padding, width - padding) : 0.0f;
	if (x <= 0.0f && distance > CompassMinDistanceSq)
	{
		return;
	}

	if (PreviousLocation != ActiveLocation)
	{
		PreviousLocation = ActiveLocation;
		TargetX = x;
	}
	else
	{
		TargetX += (x - TargetX) * std::min(Device.fTimeDelta * Config.TargetSmoothing, 1.0f);
	}

	const Frect stripRect = StripContainer->GetWndRect();
	const float offsetY = Config.TargetOffsetY.Resolve(GetHeight());
	Target.Container->SetWndPos(Fvector2().set(
		stripRect.left + TargetX - Target.Container->GetWidth() * 0.5f,
		stripRect.top + (StripContainer->GetHeight() - Target.Container->GetHeight()) * 0.5f + offsetY));
	Target.Container->Show(true);

	UpdateTargetMarker(*ActiveLocation);
	UpdateTargetDistance(*ActiveLocation, distance);
	UpdateAltitudeArrow(position.y - origin.y);
}

void CUICompassBar::UpdateTargetMarker(const CMapLocation& location)
{
	if (!Target.Marker)
	{
		return;
	}

	const shared_str& locationTexture = location.GetCompassTexture();
	const shared_str& texture = locationTexture.size() ? locationTexture : Target.FallbackTexture;
	if (Target.MarkerTexture != texture)
	{
		CUITextureMaster::InitSizedTexture(texture, &Target.Marker->GetUIStaticItem(), Target.Marker->GetWidth(), Target.Marker->GetHeight());
		Target.MarkerTexture = texture;
	}

	const u32 color = location.GetCompassColor();
	Target.Marker->SetTextureColor(color ? color : CompassWhite);
	ApplyCompassShadow(*Target.Marker, ResolveCompassShadow(location, Config.SpotShadow));
	Target.Marker->Show(true);
}

void CUICompassBar::UpdateTargetDistance(const CMapLocation& location, float distance)
{
	if (!Target.Distance)
	{
		return;
	}

	if (Target.DistanceFollowsMarkerColor)
	{
		const u32 color = location.GetCompassColor();
		Target.Distance->SetTextColor(color ? color : CompassWhite);
	}

	if (ShownDistance != distance)
	{
		string64 buffer;
		xr_sprintf(buffer, sizeof(buffer), Target.DistanceFormat.c_str(), distance);
		Target.Distance->SetText(buffer);
		ShownDistance = distance;
	}
	Target.Distance->Show(true);
}

void CUICompassBar::UpdateAltitudeArrow(float heightDelta)
{
	if (!Target.Arrow)
	{
		return;
	}

	const bool hasTextures = Target.ArrowUpTexture.size() && Target.ArrowDownTexture.size();
	const bool isShifted = hasTextures && std::abs(heightDelta) > Config.AltitudeDeadzone;
	Target.Arrow->Show(isShifted);
	if (!isShifted)
	{
		return;
	}

	const shared_str& texture = heightDelta < 0.0f ? Target.ArrowUpTexture : Target.ArrowDownTexture;
	if (Target.ArrowTexture != texture)
	{
		CUITextureMaster::InitTexture(texture, &Target.Arrow->GetUIStaticItem());
		Target.ArrowTexture = texture;
	}
}

void CUICompassBar::Update()
{
	if (UpdatedFrame == Device.dwFrame || !HudVisible || !g_pGameLevel)
	{
		return;
	}
	UpdatedFrame = Device.dwFrame;

	CObject* viewEntity = Level().CurrentViewEntity();
	if (viewEntity && StripContainer)
	{
		const Fvector origin = viewEntity->Position();
		const float heading = Device.vCameraDirection.getH();
		const shared_str levelName = Level().name();

		ScrollStrip(Dial, heading);
		ScrollStrip(Scale, heading);
		UpdateMarks(heading);

		CollectTimer -= Device.fTimeDelta;
		if (CollectTimer <= 0.0f)
		{
			CollectTimer = Config.SpotCollectInterval;
			CollectSpots(origin, levelName);
		}

		UpdateSpots(heading, origin);
		UpdateActiveTarget(heading, origin, levelName);
	}

	inherited::Update();
}
