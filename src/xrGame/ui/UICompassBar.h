#pragma once

#include "../../xrUI/Widgets/UIWindow.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/uiabstract.h"
#include "../../xrUI/ui_defs.h"
#include <optional>

class CUIStatic;
class CMapLocation;

class CUICompassClipWindow final :
	public CUIWindow
{
	using inherited = CUIWindow;

public:
	void Draw() override;
};

class CUICompassBar final :
	public CUIWindow
{
	using inherited = CUIWindow;

public:
	struct LayoutValue
	{
		float Value = 0.0f;
		bool Absolute = false;

		[[nodiscard]] static constexpr LayoutValue Pixels(float value)
		{
			return {value, true};
		}

		[[nodiscard]] static constexpr LayoutValue Auto(float value)
		{
			return {value, value > 1.0f || value < -1.0f};
		}

		[[nodiscard]] constexpr float Resolve(float parentLength) const
		{
			return Absolute || parentLength <= 0.0f ? Value : Value * parentLength;
		}
	};

	void Init();
	void Draw() override;
	void Update() override;
	void Show(bool status) override;

	[[nodiscard]] bool IsInitialized() const { return StripContainer != nullptr; }

	CUIStatic& Background();
	CUIWindow* GetFrame() { return this; }

	void SetActiveTarget(CMapLocation* location);
	void Reset();
	void UpdateMotion(float NoiseLevel, float VisibilityLevel);
	[[nodiscard]] bool HasMotion() const { return Noise.Shader->inited() || Visibility.Shader->inited(); }

	[[nodiscard]] bool GetHudVisible() const { return HudVisible; }
	void SetHudVisible(bool status);

private:
	static constexpr size_t MaxMarks = 64;
	static constexpr size_t MaxSpots = 64;

	struct MotionEffect
	{
		ui_shader Shader;
		float Width = 0.0f;
		float Height = 0.0f;
		float Top = 0.0f;
		float Attack = 0.0f;
		float Release = 0.0f;
		float Intensity = 0.0f;
		float Level = 0.0f;
		bool DrawIdle = false;
		u32 Color = 0;

		void Load(CUIXml& Xml, const char* Path);
		void Update(float Input);
		void Draw(const Frect& Bar) const;
	};

	MotionEffect Noise;
	MotionEffect Visibility;

	struct Settings
	{
		float Fov = deg2rad(45.0f);
		float FadeInSpeed = 6.0f;
		float FadeOutSpeed = 5.0f;
		float MinVisibleAlpha = 0.01f;
		float FadeEdgeLow = 0.05f;
		float FadeInner = 0.30f;
		float FadeOuter = 0.70f;
		float FadeEdgeHigh = 0.95f;

		bool ShowSpots = true;
		EUIItemAlign SpotAlign = alCenter;
		LayoutValue SpotOffsetX;
		LayoutValue SpotOffsetY;
		LayoutValue SpotWidth;
		LayoutValue SpotHeight;
		float SpotCollectInterval = 0.1f;
		u32 SpotColor = 0;
		SUITextureShadowParams SpotShadow;

		LayoutValue TargetPadding = LayoutValue::Pixels(8.0f);
		LayoutValue TargetOffsetY;
		float TargetSmoothing = 10.0f;
		float AltitudeDeadzone = 1.8f;
	};

	struct Placement
	{
		Fvector2 Position = Fvector2().set(0.0f, 0.0f);
		Fvector2 Size = Fvector2().set(1.0f, 1.0f);
	};

	struct LoopStrip
	{
		CUIStatic* Head = nullptr;
		CUIStatic* Tail = nullptr;
		Frect SourceRect = {};
		Fvector2 NativeSize = Fvector2().set(0.0f, 0.0f);
		Fvector2 Scale = Fvector2().set(1.0f, 1.0f);
		Fvector2 DrawPosition = Fvector2().set(0.0f, 0.0f);
		Fvector2 DrawSize = Fvector2().set(0.0f, 0.0f);
		LayoutValue OffsetX;
		LayoutValue OffsetY;
		float Circumference = 1024.0f;
		float HeadingBias = 0.0f;
		bool Stretch = true;
		bool Loop = true;
		bool MatchesFov = false;
	};

	struct MarkerStyle
	{
		shared_str Texture;
		LayoutValue Width;
		LayoutValue Height;
		LayoutValue OffsetY = LayoutValue::Pixels(1.0f);
		bool Stretch = true;
	};

	struct Mark
	{
		CUIWindow* Host = nullptr;
		CUIStatic* Text = nullptr;
		CUIStatic* Marker = nullptr;
		MarkerStyle Style;
		float Top = 0.0f;
		float Width = 0.0f;
		float Height = 0.0f;
		float Angle = 0.0f;
		float Alpha = 1.0f;
		u32 TextColor = 0;
		u32 MarkerColor = 0;
	};

	struct MarkSource
	{
		float Angle = 0.0f;
		float Top = 0.0f;
		float Width = 0.0f;
		float Height = 0.0f;
		xr_string TextStyle;
		xr_string GroupTextStyle;
		xr_string Caption;
		xr_string MarkerColorPath;
		XML_NODE* Node = nullptr;
		MarkerStyle Marker;
		bool ApplyAttributes = true;
		bool CenterByDefault = false;
		bool AllowMarker = true;
		bool AllowNodeMarker = true;
	};

	struct MarkDefaults
	{
		xr_string Path;
		xr_string MarkerColorPath;
		MarkerStyle Marker;
		float Top = 0.0f;
		float Width = 16.0f;
		float Height = 14.0f;
	};

	struct LabelSettings
	{
		bool Cardinal = true;
		bool Intermediate = false;
		bool Degrees = false;
		u32 DegreeStep = 30;
	};

	struct Spot
	{
		const CMapLocation* Owner = nullptr;
		Fvector Position = {};
		Fvector2 Offset = {};
		Fvector2 Size = {};
		shared_str Texture;
		SUITextureShadowParams Shadow;
		EVTextAlignment Align = valCenter;
		float Distance = 0.0f;
		u32 Color = 0;
		u8 Kind = 0;
	};

	struct SpotSlot
	{
		CUIStatic* Window = nullptr;
		const CMapLocation* Owner = nullptr;
		shared_str Texture;
		float Alpha = 0.0f;
		u32 Color = 0;
		bool Used = false;
	};

	struct WidgetLayout
	{
		LayoutValue X;
		LayoutValue Y;
		LayoutValue Width;
		LayoutValue Height;
		bool Present = false;
	};

	struct TargetWidgets
	{
		CUIWindow* Container = nullptr;
		CUIStatic* Marker = nullptr;
		CUIStatic* Distance = nullptr;
		CUIStatic* Arrow = nullptr;
		WidgetLayout ContainerLayout;
		WidgetLayout MarkerLayout;
		WidgetLayout DistanceLayout;
		WidgetLayout ArrowLayout;
		shared_str FallbackTexture;
		shared_str MarkerTexture;
		shared_str ArrowUpTexture;
		shared_str ArrowDownTexture;
		shared_str ArrowTexture;
		shared_str DistanceFormat = "%.0f m";
		bool DistanceFollowsMarkerColor = true;
	};

	Settings Config;
	Placement BarPlacement;
	Placement BackgroundPlacement;
	Placement StripPlacement;
	bool BackgroundCentered = false;

	CUIStatic* BackgroundStatic = nullptr;
	CUICompassClipWindow* StripContainer = nullptr;
	CUIWindow* Foreground = nullptr;
	LoopStrip Dial;
	LoopStrip Scale;
	TargetWidgets Target;

	xr_vector<Mark> Marks;
	xr_vector<Spot> Spots;
	xr_vector<SpotSlot> Slots;
	xr_vector<CMapLocation*> LocationScratch;

	CMapLocation* ActiveLocation = nullptr;
	const CMapLocation* PreviousLocation = nullptr;
	std::optional<float> ShownDistance;
	float TargetX = 0.0f;
	float CollectTimer = 0.0f;
	u32 UpdatedFrame = u32(-1);
	bool SingleCompatible = false;
	bool HudVisible = true;

	void ResetWidgets();
	void LoadBarSettings(CUIXml& xml);
	void LoadSpotSettings(CUIXml& xml, const SUITextureShadowParams& styleShadow);
	void LoadBackground(CUIXml& xml);
	void LoadStrips(CUIXml& xml);
	bool LoadStrip(CUIXml& xml, const char* path, const char* fallbackTexture, bool matchesFov, LoopStrip& strip) const;
	void AttachStrip(const LoopStrip& strip);
	void LoadMarks(CUIXml& xml, const char* stripPath);
	static std::optional<LabelSettings> ReadLabelSettings(CUIXml& xml, const char* marksPath);
	void LoadGeneratedMarks(CUIXml& xml, const MarkDefaults& defaults, const LabelSettings& labels);
	bool LoadPointMarks(CUIXml& xml, const MarkDefaults& defaults);
	void LoadNamedMarks(CUIXml& xml, const MarkDefaults& defaults);
	static void ReadMarkerStyle(CUIXml& xml, const char* path, MarkerStyle& style);
	void CreateMark(CUIXml& xml, const MarkSource& source);
	void LoadActiveTarget(CUIXml& xml);
	void LoadAltitudeArrow(CUIXml& xml);
	void LoadDistanceText(CUIXml& xml);
	void LoadTargetMarker(CUIXml& xml);

	void ApplyLayout();
	void ApplyStripLayout(LoopStrip& strip) const;
	static void ApplyMarkerLayout(const Mark& mark);
	void ApplyTargetLayout();

	[[nodiscard]] std::optional<float> ProjectAngle(float angle, float heading, bool clampToEdges) const;
	[[nodiscard]] std::optional<float> ProjectPosition(const Fvector& target, const Fvector& origin, float heading, bool clampToEdges) const;
	[[nodiscard]] float EdgeFade(float x) const;
	[[nodiscard]] float StepFade(float alpha, bool isVisible) const;

	void ScrollStrip(const LoopStrip& strip, float heading) const;
	void UpdateMarks(float heading);
	void CollectSpots(const Fvector& origin, const shared_str& levelName);
	void UpdateSpots(float heading, const Fvector& origin);
	SpotSlot* AcquireSlot(const CMapLocation* owner);
	void PlaceSpot(SpotSlot& slot, const Spot& spot, float projectedX);
	void UpdateSpotFades();
	void UpdateActiveTarget(float heading, const Fvector& origin, const shared_str& levelName);
	void UpdateTargetMarker(const CMapLocation& location);
	void UpdateTargetDistance(const CMapLocation& location, float distance);
	void UpdateAltitudeArrow(float heightDelta);
};
