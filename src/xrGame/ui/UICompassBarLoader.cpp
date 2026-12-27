#include "StdAfx.h"
#include "UICompassBar.h"
#include "../Level.h"
#include "../../xrEngine/GameFont.h"
#include "../../xrEngine/string_table.h"
#include "../../xrUI/UIHelper.h"
#include "../../xrUI/UITextureMaster.h"
#include "../../xrUI/Widgets/UILines.h"
#include "../../xrUI/Widgets/UIStatic.h"
#include <algorithm>
#include <array>
#include <initializer_list>

struct CompassDirection
{
	float NavDegrees;
	const char* Id;
	const char* Caption;
	bool Intermediate;
};

static constexpr auto CompassDirections = std::to_array<CompassDirection>({
	{0.0f, "n", "N", false},
	{90.0f, "e", "E", false},
	{180.0f, "s", "S", false},
	{270.0f, "w", "W", false},
	{45.0f, "ne", "NE", true},
	{135.0f, "se", "SE", true},
	{225.0f, "sw", "SW", true},
	{315.0f, "nw", "NW", true},
});

static constexpr auto CompassDegreeSteps = std::to_array<u32>({1, 2, 3, 4, 5, 6, 10, 12, 15, 18, 20, 30, 36, 45, 60, 90, 120, 180});
static constexpr float CompassDegreeRowOffset = 0.15f;
static constexpr u32 CompassDefaultColor = 0xFFFFFFFF;
static constexpr const char* CompassBarPath = "compass_bar";
static constexpr const char* CompassTargetPath = "compass_bar:active_target";
static constexpr const char* CompassDefaultDialTexture = "ui_inGame2_compass_dial";
static constexpr const char* CompassDefaultTargetTexture = "ui_inGame2_hint_wnd_main_window";

struct CompassAttribute
{
	const char* Name;
	bool Pixels;
};

static xr_string JoinCompassPath(const char* parent, const char* child)
{
	string_path path;
	xr_strconcat(path, parent, ":", child);
	return path;
}

static const char* FindCompassNode(CUIXml& xml, std::initializer_list<const char*> paths)
{
	const auto found = std::ranges::find_if(paths, [&xml](const char* path) { return xml.NavigateToNode(path, 0) != nullptr; });
	return found != paths.end() ? *found : nullptr;
}

static bool HasCompassAttribute(CUIXml& xml, const char* path, const char* name)
{
	return xml.ReadAttrib(path, 0, name, nullptr) != nullptr;
}

static const char* FindCompassAttribute(CUIXml& xml, const char* path, std::initializer_list<const char*> names)
{
	const auto found = std::ranges::find_if(names, [&](const char* name) { return HasCompassAttribute(xml, path, name); });
	return found != names.end() ? *found : nullptr;
}

static float ReadCompassFloat(CUIXml& xml, const char* path, std::initializer_list<const char*> names, float fallback)
{
	const char* name = FindCompassAttribute(xml, path, names);
	return name ? xml.ReadAttribFlt(path, 0, name, fallback) : fallback;
}

static CUICompassBar::LayoutValue ReadCompassLayout(
	CUIXml& xml, const char* path, std::initializer_list<CompassAttribute> attributes, CUICompassBar::LayoutValue fallback)
{
	for (const auto& [name, isPixels] : attributes)
	{
		if (HasCompassAttribute(xml, path, name))
		{
			const float value = xml.ReadAttribFlt(path, 0, name, fallback.Value);
			return isPixels ? CUICompassBar::LayoutValue::Pixels(value) : CUICompassBar::LayoutValue::Auto(value);
		}
	}
	return fallback;
}

static CUICompassBar::LayoutValue ReadCompassAxis(CUIXml& xml, const char* path, const char* name, float fallback)
{
	return ReadCompassLayout(xml, path, {{name, false}}, CUICompassBar::LayoutValue::Auto(fallback));
}

static bool ParseCompassBool(const char* value, bool fallback)
{
	if (!value || !*value)
	{
		return fallback;
	}
	if (!_stricmp(value, "true") || !_stricmp(value, "on") || !_stricmp(value, "yes"))
	{
		return true;
	}
	if (!_stricmp(value, "false") || !_stricmp(value, "off") || !_stricmp(value, "no"))
	{
		return false;
	}
	return atoi(value) != 0;
}

static bool TryReadCompassBool(CUIXml& xml, const char* path, const char* name, bool& value)
{
	if (!HasCompassAttribute(xml, path, name))
	{
		return false;
	}
	value = ParseCompassBool(xml.ReadAttrib(path, 0, name, nullptr), value);
	return true;
}

static bool IsCompassNodeShown(CUIXml& xml, const char* path)
{
	return xml.NavigateToNode(path, 0) && ParseCompassBool(xml.ReadAttrib(path, 0, "show", nullptr), true);
}

static bool ReadCompassSizePair(CUIXml& xml, const char* path, CUICompassBar::LayoutValue& width, CUICompassBar::LayoutValue& height)
{
	const auto parse = [&](const char* name, bool isPixels)
	{
		const char* text = xml.ReadAttrib(path, 0, name, nullptr);
		float x = 0.0f;
		float y = 0.0f;
		const int count = text ? sscanf(text, "%f %f", &x, &y) : 0;
		if (count < 1)
		{
			return false;
		}
		if (count == 1)
		{
			y = x;
		}
		width = isPixels ? CUICompassBar::LayoutValue::Pixels(x) : CUICompassBar::LayoutValue::Auto(x);
		height = isPixels ? CUICompassBar::LayoutValue::Pixels(y) : CUICompassBar::LayoutValue::Auto(y);
		return true;
	};

	return parse("size_px", true) || parse("size", false);
}

static shared_str TrimCompassTextureName(const char* rawName)
{
	if (!rawName)
	{
		return shared_str();
	}

	constexpr xr_string_view Blank = " \t\r\n";
	xr_string_view name = rawName;
	name = name.substr(0, name.find('<'));

	const size_t first = name.find_first_not_of(Blank);
	if (first == xr_string_view::npos)
	{
		return shared_str();
	}

	const size_t last = name.find_last_not_of(Blank);
	const xr_string result(name.data() + first, static_cast<u32>(last - first + 1));
	return shared_str(result.c_str());
}

static shared_str ReadCompassTextureName(CUIXml& xml, const char* path, const char* fallback)
{
	if (const char* attribute = xml.ReadAttrib(path, 0, "texture", nullptr); attribute && *attribute)
	{
		return TrimCompassTextureName(attribute);
	}

	const xr_string childPath = JoinCompassPath(path, "texture");
	for (const char* source : {childPath.c_str(), path})
	{
		if (!xml.NavigateToNode(source, 0))
		{
			continue;
		}
		if (shared_str name = TrimCompassTextureName(xml.Read(source, 0, nullptr)); name.size())
		{
			return name;
		}
	}

	return TrimCompassTextureName(fallback);
}

static xr_string ResolveCompassChild(CUIXml& xml, const char* path, std::initializer_list<const char*> children)
{
	for (const char* child : children)
	{
		const xr_string childPath = JoinCompassPath(path, child);
		if (xml.NavigateToNode(childPath.c_str(), 0))
		{
			return childPath;
		}
	}
	return path;
}

static u32 FindCompassNamedColor(const char* name, u32 fallback)
{
	const CUIXmlInit::ColorDefs& colors = *CUIXmlInit::GetColorDefs();
	const auto found = colors.find(name);
	return found != colors.end() ? found->second : fallback;
}

static void ApplyCompassTextAttributes(CUIXml& xml, XML_NODE* node, CUIStatic& text, bool centerByDefault)
{
	const char* colorName = node ? xml.ReadAttrib(node, "color", nullptr) : nullptr;
	if (colorName)
	{
		text.SetTextColor(FindCompassNamedColor(colorName, CompassDefaultColor));
	}
	else if (node && xml.ReadAttrib(node, "r", nullptr))
	{
		const int r = xml.ReadAttribInt(node, "r", 255);
		const int g = xml.ReadAttribInt(node, "g", 255);
		const int b = xml.ReadAttribInt(node, "b", 255);
		const int a = xml.ReadAttribInt(node, "a", 255);
		text.SetTextColor(color_argb(a, r, g, b));
	}

	const char* align = node ? xml.ReadAttrib(node, "align", nullptr) : nullptr;
	if (!align && !centerByDefault)
	{
		return;
	}

	CGameFont::EAligment alignment = CGameFont::alCenter;
	switch (align ? tolower(static_cast<unsigned char>(*align)) : 'c')
	{
	case 'l':
		alignment = CGameFont::alLeft;
		break;
	case 'r':
		alignment = CGameFont::alRight;
		break;
	case 'j':
		alignment = CGameFont::alJustify;
		break;
	default:
		break;
	}
	text.TextItemControl()->SetTextAlignment(alignment);
}

static u32 SanitizeCompassDegreeStep(u32 step)
{
	if (!step)
	{
		return 30;
	}

	return *std::ranges::min_element(CompassDegreeSteps, {}, [step](u32 candidate)
	{
		return candidate > step ? candidate - step : step - candidate;
	});
}

static SUITextureShadowParams ReadCompassStyleShadow(CUIXml& xml)
{
	SUITextureShadowParams shadow;
	const char* stylePath = FindCompassNode(xml, {"compass_bar:style_sheet", "style_sheet"});
	if (!stylePath)
	{
		return shadow;
	}

	CUIXmlInit::ReadShadowsNode(xml, stylePath, 0, shadow);
	const xr_string path = JoinCompassPath(stylePath, "shadow");
	if (!shadow.enabled && xml.NavigateToNode(path.c_str(), 0))
	{
		shadow.thickness = xml.ReadAttribFlt(path.c_str(), 0, "thickness", 1.0f);
		const int r = xml.ReadAttribInt(path.c_str(), 0, "r", 0);
		const int g = xml.ReadAttribInt(path.c_str(), 0, "g", 0);
		const int b = xml.ReadAttribInt(path.c_str(), 0, "b", 0);
		const int a = xml.ReadAttribInt(path.c_str(), 0, "a", 160);
		shadow.color = color_argb(a, r, g, b);
		shadow.enabled = shadow.thickness > 0.0f && color_get_A(shadow.color) > 0;
	}
	return shadow;
}

void CUICompassBar::MotionEffect::Load(CUIXml& Xml, const char* Path)
{
	if (!Xml.NavigateToNode(Path, 0))
	{
		return;
	}

	const char* Name = Xml.ReadAttrib(Path, 0, "shader", nullptr);
	Width = Xml.ReadAttribFlt(Path, 0, "width", 0.0f);
	Height = Xml.ReadAttribFlt(Path, 0, "height", 0.0f);
	if (!Name || !*Name || Width <= 0.0f || Height <= 0.0f)
	{
		return;
	}

	DrawIdle = Xml.ReadAttribInt(Path, 0, "draw_idle", 0) != 0;
	Top = Xml.ReadAttribFlt(Path, 0, "y", 1.0f);
	Attack = std::max(0.1f, Xml.ReadAttribFlt(Path, 0, "attack", 12.0f));
	Release = std::max(0.1f, Xml.ReadAttribFlt(Path, 0, "release", 5.0f));
	Intensity = std::max(0.0f, Xml.ReadAttribFlt(Path, 0, "intensity", 1.0f));
	Color = CUIXmlInit::GetColor(Xml, Path, 0, 0xFFFFFFFF);
	Shader->create(Name);
}

void CUICompassBar::Init()
{
	ResetWidgets();

	CUIXml xml;
	if (!xml.Load(CONFIG_PATH, UI_PATH, "compass_bar.xml"))
	{
		Msg("! Unable to load \"compass_bar.xml\"");
		return;
	}
	if (!xml.NavigateToNode(CompassBarPath, 0))
	{
		Msg("! CUICompassBar::Init: node 'compass_bar' not found in %s", xml.m_xml_file_name);
		return;
	}

	CUIXmlInit::InitWindow(xml, CompassBarPath, 0, this);
	LoadBackground(xml);
	LoadBarSettings(xml);
	Noise.Load(xml, "compass_bar:motion:noise");
	Visibility.Load(xml, "compass_bar:motion:visibility");
	LoadStrips(xml);

	Foreground = new CUIWindow();
	Foreground->SetAutoDelete(true);
	Foreground->SetCustomDraw(HasMotion());
	AttachChild(Foreground);
	LoadActiveTarget(xml);

	SingleCompatible = IsGameTypeSingleCompatible();
	ApplyLayout();
}

void CUICompassBar::ResetWidgets()
{
	Reset();
	DetachAll();

	Noise.DrawIdle = false;
	Visibility.DrawIdle = false;
	Noise.Shader->destroy();
	Visibility.Shader->destroy();
	Config = {};
	BarPlacement = {};
	BackgroundPlacement = {};
	StripPlacement = {};
	BackgroundCentered = false;
	BackgroundStatic = nullptr;
	StripContainer = nullptr;
	Foreground = nullptr;
	Dial = {};
	Scale = {};
	Target = {};
	Marks.clear();
	Slots.clear();
}

void CUICompassBar::LoadBarSettings(CUIXml& xml)
{
	const auto read = [&xml](const char* name, float fallback)
	{
		return xml.ReadAttribFlt(CompassBarPath, 0, name, fallback);
	};

	BarPlacement.Position.set(read("x", 0.0f), read("y", 0.0f));
	BarPlacement.Size.set(read("width", 1.0f), read("height", 1.0f));

	if (const float fov = read("fov_angle", 45.0f); fov > 0.0f)
	{
		Config.Fov = deg2rad(fov);
	}
	Config.FadeInSpeed = std::max(read("fade_in_speed", Config.FadeInSpeed), 0.1f);
	Config.FadeOutSpeed = std::max(read("fade_out_speed", Config.FadeOutSpeed), 0.1f);
	Config.MinVisibleAlpha = std::clamp(read("min_visible_alpha", Config.MinVisibleAlpha), 0.0f, 1.0f);
	Config.FadeEdgeLow = read("fov_fade_edge_lo", Config.FadeEdgeLow);
	Config.FadeInner = read("fov_fade_inner", Config.FadeInner);
	Config.FadeOuter = read("fov_fade_outer", Config.FadeOuter);
	Config.FadeEdgeHigh = read("fov_fade_edge_hi", Config.FadeEdgeHigh);

	LoadSpotSettings(xml, ReadCompassStyleShadow(xml));

	if (!xml.NavigateToNode(CompassTargetPath, 0))
	{
		return;
	}

	Config.TargetPadding = ReadCompassLayout(xml, CompassTargetPath,
		{{"padding_px", true}, {"padding", false}, {"active_target_padding", true}}, Config.TargetPadding);
	Config.TargetOffsetY = ReadCompassLayout(xml, CompassTargetPath,
		{{"offset_y_px", true}, {"offset_y", false}, {"active_offset_y", true}, {"y", false}}, Config.TargetOffsetY);
	Config.TargetSmoothing = ReadCompassFloat(xml, CompassTargetPath, {"smoothing", "smoothing_speed"}, Config.TargetSmoothing);
	Config.AltitudeDeadzone = xml.ReadAttribFlt(CompassTargetPath, 0, "altitude_deadzone", Config.AltitudeDeadzone);
}

void CUICompassBar::LoadSpotSettings(CUIXml& xml, const SUITextureShadowParams& styleShadow)
{
	constexpr const char* Path = "compass_bar:spots";
	if (!xml.NavigateToNode(Path, 0))
	{
		return;
	}

	Config.ShowSpots = xml.ReadAttribInt(Path, 0, "show", 1) != 0;
	Config.SpotOffsetX = ReadCompassAxis(xml, Path, "x", 0.0f);
	Config.SpotOffsetY = ReadCompassAxis(xml, Path, "y", 0.0f);
	Config.SpotCollectInterval = std::max(xml.ReadAttribFlt(Path, 0, "collect_interval", Config.SpotCollectInterval), 0.01f);

	const int align = tolower(static_cast<unsigned char>(*xml.ReadAttrib(Path, 0, "align", "c")));
	Config.SpotAlign = align == 'l' ? alLeft : align == 'r' ? alRight : alCenter;
	Config.SpotColor = FindCompassNamedColor(xml.ReadAttrib(Path, 0, "color", "ui_1"), CompassDefaultColor);

	if (const char* sizePath = FindCompassNode(xml, {"compass_bar:spots:defaults", "compass_bar:spots:spot_template"}))
	{
		if (!ReadCompassSizePair(xml, sizePath, Config.SpotWidth, Config.SpotHeight))
		{
			Config.SpotWidth = ReadCompassAxis(xml, sizePath, "width", 0.0f);
			Config.SpotHeight = ReadCompassAxis(xml, sizePath, "height", 0.0f);
		}
		CUIXmlInit::ReadShadowsNode(xml, sizePath, 0, Config.SpotShadow);
	}

	if (!Config.SpotShadow.enabled && styleShadow.enabled)
	{
		Config.SpotShadow = styleShadow;
	}
}

void CUICompassBar::LoadBackground(CUIXml& xml)
{
	constexpr const char* Path = "compass_bar:background";
	BackgroundPlacement.Position.set(xml.ReadAttribFlt(Path, 0, "x", 0.0f), xml.ReadAttribFlt(Path, 0, "y", 0.0f));
	BackgroundPlacement.Size.set(xml.ReadAttribFlt(Path, 0, "width", 1.0f), xml.ReadAttribFlt(Path, 0, "height", 1.0f));

	const char* fit = xml.ReadAttrib(Path, 0, "fit", nullptr);
	if (fit && (!_stricmp(fit, "parent") || !_stricmp(fit, "bar")))
	{
		BackgroundPlacement = {};
	}

	BackgroundStatic = UIHelper::CreateStatic(xml, Path, this, false);
	if (!BackgroundStatic)
	{
		BackgroundStatic = new CUIStatic();
		BackgroundStatic->SetAutoDelete(true);
		AttachChild(BackgroundStatic);
	}

	const xr_string drawPath = JoinCompassPath(Path, "draw:texture");
	const xr_string texturePath = xml.NavigateToNode(drawPath.c_str(), 0) ? drawPath : JoinCompassPath(Path, "texture");

	shared_str texture = ReadCompassTextureName(xml, texturePath.c_str(), nullptr);
	if (!texture.size())
	{
		texture = ReadCompassTextureName(xml, Path, nullptr);
	}
	if (texture.size())
	{
		BackgroundStatic->InitTexture(texture.c_str(), false);
	}

	if (xml.NavigateToNode(texturePath.c_str(), 0))
	{
		BackgroundStatic->SetTextureColor(CUIXmlInit::GetColor(xml, texturePath.c_str(), 0, CompassDefaultColor));
		BackgroundStatic->SetStretchTexture(xml.ReadAttribInt(texturePath.c_str(), 0, "stretch", 1) != 0);
	}

	const char* align = xml.ReadAttrib(Path, 0, "alignment", xml.ReadAttrib(Path, 0, "align", "l"));
	BackgroundCentered = align && tolower(static_cast<unsigned char>(*align)) == 'c';
}

void CUICompassBar::LoadStrips(CUIXml& xml)
{
	const char* stripPath = "compass_bar:strip";
	if (xml.NavigateToNode("compass_bar:dial", 0))
	{
		stripPath = "compass_bar:dial";
	}
	else if (xml.NavigateToNode("compass_bar:compass_dial", 0))
	{
		stripPath = "compass_bar:compass_dial:strip";
	}
	if (!xml.NavigateToNode(stripPath, 0))
	{
		return;
	}

	StripPlacement.Position.set(xml.ReadAttribFlt(stripPath, 0, "x", 0.0f), xml.ReadAttribFlt(stripPath, 0, "y", 0.0f));
	StripPlacement.Size.set(xml.ReadAttribFlt(stripPath, 0, "width", 1.0f), xml.ReadAttribFlt(stripPath, 0, "height", 1.0f));

	StripContainer = new CUICompassClipWindow();
	StripContainer->SetAutoDelete(true);
	CUIXmlInit::InitWindow(xml, stripPath, 0, StripContainer);
	AttachChild(StripContainer);

	const xr_string scalePath = JoinCompassPath(stripPath, "scale_texture");
	const bool wantsScale = IsCompassNodeShown(xml, scalePath.c_str());
	const bool hasScale = wantsScale && LoadStrip(xml, scalePath.c_str(), nullptr, true, Scale);
	if (wantsScale && !hasScale)
	{
		Msg("! CUICompassBar: [%s] needs a texture declared in textures_descr", scalePath.c_str());
	}

	if (LoadStrip(xml, stripPath, hasScale ? nullptr : CompassDefaultDialTexture, false, Dial))
	{
		if (Dial.NativeSize.x > 0.0f)
		{
			const float ratio = Dial.Circumference / Dial.NativeSize.x;
			if (ratio < 0.5f || ratio > 2.0f)
			{
				Msg("! CUICompassBar: tex_width (%.0f) differs strongly from atlas width (%.0f)", Dial.Circumference, Dial.NativeSize.x);
			}
		}
		AttachStrip(Dial);
	}

	if (hasScale)
	{
		AttachStrip(Scale);
	}
	else
	{
		LoadMarks(xml, stripPath);
	}
}

bool CUICompassBar::LoadStrip(CUIXml& xml, const char* path, const char* fallbackTexture, bool matchesFov, LoopStrip& strip) const
{
	const xr_string drawPath = ResolveCompassChild(xml, path, {"draw:texture", "draw", "texture"});
	const char* draw = drawPath.c_str();

	shared_str texture = ReadCompassTextureName(xml, draw, nullptr);
	if (!texture.size())
	{
		texture = ReadCompassTextureName(xml, path, nullptr);
	}

	strip = {};
	if (const float circumference = ReadCompassFloat(xml, path, {"circumference_px", "tex_width"}, strip.Circumference); circumference > 0.0f)
	{
		strip.Circumference = circumference;
	}
	strip.MatchesFov = matchesFov;
	strip.Loop = matchesFov || ReadCompassFloat(xml, path, {"loop", "tex_loop"}, 1.0f) != 0.0f;
	strip.HeadingBias = deg2rad(ReadCompassFloat(xml, path, {"heading_bias_deg", "phase_deg", "heading_bias"}, 0.0f));
	strip.Scale.set(
		ReadCompassFloat(xml, draw, {"width", "scale_x", "scale", "draw_scale_x", "draw_scale"}, 1.0f),
		ReadCompassFloat(xml, draw, {"height", "scale_y", "scale", "draw_scale_y", "draw_scale"}, 1.0f));
	strip.OffsetX = ReadCompassLayout(xml, draw,
		{{"offset_x_px", true}, {"draw_offset_x", true}, {"offset_x", false}, {"x", false}}, {});
	strip.OffsetY = ReadCompassLayout(xml, draw,
		{{"offset_y_px", true}, {"draw_offset_y", true}, {"offset_y", false}, {"y", false}}, {});
	strip.Stretch = matchesFov || xml.ReadAttribInt(draw, 0, "stretch", 1) != 0;

	auto piece = xr_make_unique<CUIStatic>();
	bool isLoaded = texture.size() && piece->InitTexture(texture.c_str(), false);
	if (!isLoaded && fallbackTexture)
	{
		if (texture.size())
		{
			Msg("! CUICompassBar: dial texture [%s] is missing, using [%s]", texture.c_str(), fallbackTexture);
		}
		texture = fallbackTexture;
		isLoaded = piece->InitTexture(texture.c_str(), false);
	}
	if (!isLoaded)
	{
		return false;
	}

	const u32 color = CUIXmlInit::GetColor(xml, draw, 0, CompassDefaultColor);
	strip.SourceRect = piece->GetTextureRect();
	strip.NativeSize.set(strip.SourceRect.width(), strip.SourceRect.height());
	if (matchesFov && strip.NativeSize.x <= 0.0f)
	{
		return false;
	}

	if (!strip.Stretch)
	{
		if (strip.Scale.x > 0.0f)
		{
			strip.SourceRect.x2 = strip.SourceRect.x1 + strip.NativeSize.x * strip.Scale.x;
		}
		if (strip.Scale.y > 0.0f)
		{
			strip.SourceRect.y2 = strip.SourceRect.y1 + strip.NativeSize.y * strip.Scale.y;
		}
	}

	const auto prepare = [&](CUIStatic& window)
	{
		window.SetAutoDelete(true);
		window.SetStretchTexture(strip.Stretch);
		window.SetTextureColor(color);
		window.SetTextureRect(strip.SourceRect);
	};

	prepare(*piece);
	strip.Head = piece.release();

	if (strip.Loop)
	{
		auto tail = xr_make_unique<CUIStatic>();
		tail->InitTexture(texture.c_str(), false);
		prepare(*tail);
		tail->Show(false);
		strip.Tail = tail.release();
	}
	return true;
}

void CUICompassBar::AttachStrip(const LoopStrip& strip)
{
	for (CUIStatic* piece : {strip.Head, strip.Tail})
	{
		if (piece)
		{
			StripContainer->AttachChild(piece);
		}
	}
}

std::optional<CUICompassBar::LabelSettings> CUICompassBar::ReadLabelSettings(CUIXml& xml, const char* marksPath)
{
	LabelSettings labels;
	bool isConfigured = false;

	constexpr const char* Section = "compass";
	if (pSettings && pSettings->section_exist(Section))
	{
		const auto readFlag = [&](const char* key, bool& value)
		{
			if (pSettings->line_exist(Section, key))
			{
				value = ParseCompassBool(pSettings->r_string(Section, key), value);
				isConfigured = true;
			}
		};
		readFlag("show_cardinal", labels.Cardinal);
		readFlag("show_degrees", labels.Degrees);
		readFlag("show_intermediate_cardinal", labels.Intermediate);
		if (pSettings->line_exist(Section, "degree_step"))
		{
			labels.DegreeStep = pSettings->r_u32(Section, "degree_step");
			isConfigured = true;
		}
	}

	const auto readStep = [&](const char* path, const char* name)
	{
		labels.DegreeStep = static_cast<u32>(xml.ReadAttribInt(path, 0, name, static_cast<int>(labels.DegreeStep)));
	};

	for (const char* path : {CompassBarPath, marksPath})
	{
		if (!xml.NavigateToNode(path, 0))
		{
			continue;
		}
		isConfigured |= TryReadCompassBool(xml, path, "show_cardinal", labels.Cardinal);
		isConfigured |= TryReadCompassBool(xml, path, "show_degrees", labels.Degrees);
		isConfigured |= TryReadCompassBool(xml, path, "show_intermediate_cardinal", labels.Intermediate);
		if (HasCompassAttribute(xml, path, "degree_step"))
		{
			readStep(path, "degree_step");
			isConfigured = true;
		}
	}

	const auto readGroup = [&](const char* name, bool& value)
	{
		const xr_string path = JoinCompassPath(marksPath, name);
		if (!xml.NavigateToNode(path.c_str(), 0))
		{
			return;
		}
		isConfigured = true;
		value = true;
		TryReadCompassBool(xml, path.c_str(), "show", value);
	};
	readGroup("main", labels.Cardinal);
	readGroup("intermediate", labels.Intermediate);
	readGroup("degrees", labels.Degrees);

	const xr_string degreesPath = JoinCompassPath(marksPath, "degrees");
	if (xml.NavigateToNode(degreesPath.c_str(), 0))
	{
		if (const char* name = FindCompassAttribute(xml, degreesPath.c_str(), {"step", "degree_step"}))
		{
			readStep(degreesPath.c_str(), name);
		}
	}

	if (!isConfigured)
	{
		return std::nullopt;
	}

	labels.DegreeStep = SanitizeCompassDegreeStep(labels.DegreeStep);
	return labels;
}

void CUICompassBar::LoadMarks(CUIXml& xml, const char* stripPath)
{
	const xr_string nestedPath = JoinCompassPath(stripPath, "cardinal_points");
	const char* found = FindCompassNode(xml, {"compass_bar:cardinals", nestedPath.c_str(), "compass_bar:cardinal_points"});

	MarkDefaults defaults;
	defaults.Path = found ? found : nestedPath.c_str();
	const char* path = defaults.Path.c_str();
	defaults.Top = xml.ReadAttribFlt(path, 0, "y", defaults.Top);
	defaults.Width = xml.ReadAttribFlt(path, 0, "width", defaults.Width);
	defaults.Height = xml.ReadAttribFlt(path, 0, "height", defaults.Height);
	const xr_string tickPath = JoinCompassPath(path, "tick");
	const xr_string markerPath = JoinCompassPath(path, "marker");
	defaults.MarkerColorPath = xml.NavigateToNode(tickPath.c_str(), 0) ? tickPath : markerPath;
	ReadMarkerStyle(xml, (xml.NavigateToNode(markerPath.c_str(), 0) ? markerPath : tickPath).c_str(), defaults.Marker);

	Marks.reserve(MaxMarks);

	if (const std::optional<LabelSettings> labels = ReadLabelSettings(xml, path))
	{
		LoadGeneratedMarks(xml, defaults, *labels);
	}
	else if (!LoadPointMarks(xml, defaults))
	{
		LoadNamedMarks(xml, defaults);
	}
}

void CUICompassBar::LoadGeneratedMarks(CUIXml& xml, const MarkDefaults& defaults, const LabelSettings& labels)
{
	const char* root = defaults.Path.c_str();
	const xr_string defaultText = JoinCompassPath(root, "text");

	const auto makeSource = [&](const char* group, float fallbackTop)
	{
		const xr_string groupPath = JoinCompassPath(root, group);
		const xr_string groupText = JoinCompassPath(groupPath.c_str(), "text");

		MarkSource source;
		source.Top = xml.ReadAttribFlt(groupPath.c_str(), 0, "y", fallbackTop);
		source.Width = defaults.Width;
		source.Height = defaults.Height;
		source.TextStyle = xml.NavigateToNode(groupText.c_str(), 0) ? groupText : defaultText;
		source.MarkerColorPath = defaults.MarkerColorPath;
		source.Marker = defaults.Marker;
		source.CenterByDefault = true;
		source.AllowNodeMarker = false;
		return source;
	};

	const auto findPoint = [&](const char* id) -> XML_NODE*
	{
		const xr_string mainPath = JoinCompassPath(root, "main");
		const xr_string intermediatePath = JoinCompassPath(root, "intermediate");
		for (const char* parentPath : {mainPath.c_str(), intermediatePath.c_str(), root})
		{
			XML_NODE* parent = xml.NavigateToNode(parentPath, 0);
			const int count = parent ? xml.GetNodesNum(parent, "point") : 0;
			for (int index = 0; index < count; ++index)
			{
				XML_NODE* point = xml.NavigateToNode(parent, "point", index);
				const char* pointId = point ? xml.ReadAttrib(point, "id", nullptr) : nullptr;
				if (pointId && !xr_strcmp(pointId, id))
				{
					return point;
				}
			}
		}
		return nullptr;
	};

	for (const CompassDirection& direction : CompassDirections)
	{
		if (direction.Intermediate ? !labels.Intermediate : !labels.Cardinal)
		{
			continue;
		}

		MarkSource source = makeSource(direction.Intermediate ? "intermediate" : "main", defaults.Top);
		source.Angle = deg2rad(-direction.NavDegrees);
		source.Node = findPoint(direction.Id);

		const char* caption = source.Node ? xml.ReadAttrib(source.Node, "text", nullptr) : nullptr;
		source.Caption = caption && *caption ? caption : direction.Caption;
		CreateMark(xml, source);
	}

	if (!labels.Degrees)
	{
		return;
	}

	MarkSource degreeSource = makeSource("degrees", defaults.Top + CompassDegreeRowOffset);
	degreeSource.AllowMarker = false;

	for (u32 degrees = 0; degrees < 360; degrees += labels.DegreeStep)
	{
		if (labels.Cardinal && degrees % 90 == 0)
		{
			continue;
		}

		string32 caption;
		xr_sprintf(caption, "%u°", degrees);
		degreeSource.Angle = deg2rad(-static_cast<float>(degrees));
		degreeSource.Caption = caption;
		CreateMark(xml, degreeSource);
	}
}

bool CUICompassBar::LoadPointMarks(CUIXml& xml, const MarkDefaults& defaults)
{
	XML_NODE* parent = xml.NavigateToNode(defaults.Path.c_str(), 0);
	const int count = parent ? xml.GetNodesNum(parent, "point") : 0;

	for (int index = 0; index < count; ++index)
	{
		XML_NODE* point = xml.NavigateToNode(parent, "point", index);
		if (!point)
		{
			continue;
		}

		MarkSource source;
		if (xml.ReadAttrib(point, "angle_deg", nullptr))
		{
			source.Angle = deg2rad(xml.ReadAttribFlt(point, "angle_deg", 0.0f));
		}
		else if (xml.ReadAttrib(point, "angle", nullptr))
		{
			source.Angle = deg2rad(xml.ReadAttribFlt(point, "angle", 0.0f));
		}
		else
		{
			const xr_string_view id = xml.ReadAttrib(point, "id", "");
			const auto direction = std::ranges::find_if(CompassDirections, [id](const CompassDirection& item) { return id == item.Id; });
			if (direction == CompassDirections.end())
			{
				continue;
			}
			source.Angle = deg2rad(-direction->NavDegrees);
		}

		source.Top = xml.ReadAttribFlt(point, "y", defaults.Top);
		source.Width = xml.ReadAttribFlt(point, "width", defaults.Width);
		source.Height = xml.ReadAttribFlt(point, "height", defaults.Height);
		source.TextStyle = JoinCompassPath(defaults.Path.c_str(), "text");
		source.MarkerColorPath = defaults.MarkerColorPath;
		source.Marker = defaults.Marker;
		source.Node = point;

		const char* caption = xml.ReadAttrib(point, "text", nullptr);
		if (!caption || !*caption)
		{
			caption = xml.Read(point, nullptr);
		}
		source.Caption = caption ? caption : "";
		CreateMark(xml, source);
	}

	return count > 0;
}

void CUICompassBar::LoadNamedMarks(CUIXml& xml, const MarkDefaults& defaults)
{
	const char* root = defaults.Path.c_str();

	for (const CompassDirection& direction : CompassDirections)
	{
		const xr_string groupPath = JoinCompassPath(root, direction.Intermediate ? "inter_cardinals" : "main_cardinals");
		const xr_string path = JoinCompassPath(groupPath.c_str(), direction.Id);
		XML_NODE* node = xml.NavigateToNode(path.c_str(), 0);
		if (!node)
		{
			continue;
		}

		const bool hasOwnStyle = xml.NavigateToNode(JoinCompassPath(path.c_str(), "text").c_str(), 0) != nullptr;
		const char* caption = hasOwnStyle ? nullptr : xml.Read(node, nullptr);

		MarkSource source;
		source.Angle = deg2rad(-direction.NavDegrees);
		source.Top = xml.ReadAttribFlt(node, "y", defaults.Top);
		source.Width = xml.ReadAttribFlt(node, "width", defaults.Width);
		source.Height = xml.ReadAttribFlt(node, "height", defaults.Height);
		source.TextStyle = JoinCompassPath(root, "text");
		source.GroupTextStyle = JoinCompassPath(groupPath.c_str(), "text");
		source.Caption = caption ? caption : "";
		source.MarkerColorPath = JoinCompassPath(root, "marker");
		source.Marker = defaults.Marker;
		source.Node = node;
		source.ApplyAttributes = !hasOwnStyle;
		CreateMark(xml, source);
	}
}

void CUICompassBar::ReadMarkerStyle(CUIXml& xml, const char* path, MarkerStyle& style)
{
	if (!xml.NavigateToNode(path, 0))
	{
		return;
	}

	if (!ReadCompassSizePair(xml, path, style.Width, style.Height) &&
		FindCompassAttribute(xml, path, {"width", "height"}))
	{
		style.Width = ReadCompassAxis(xml, path, "width", style.Width.Value);
		style.Height = ReadCompassAxis(xml, path, "height", style.Height.Value);
	}
	style.OffsetY = ReadCompassLayout(xml, path, {{"offset_y_px", true}, {"offset_y", false}}, style.OffsetY);
	style.Stretch = xml.ReadAttribInt(path, 0, "stretch", style.Stretch ? 1 : 0) != 0;

	if (const shared_str texture = ReadCompassTextureName(xml, path, nullptr); texture.size())
	{
		style.Texture = texture;
	}
}

void CUICompassBar::CreateMark(CUIXml& xml, const MarkSource& source)
{
	if (Marks.size() >= MaxMarks)
	{
		return;
	}

	XML_NODE* const previousRoot = xml.GetLocalRoot();
	xml.SetLocalRoot(nullptr);

	Mark mark;
	mark.Angle = source.Angle;
	mark.Top = source.Top;
	mark.Width = source.Width;
	mark.Height = source.Height;
	mark.Style = source.Marker;

	mark.Host = new CUIWindow();
	mark.Host->SetAutoDelete(true);
	mark.Host->SetWndSize(Fvector2().set(source.Width, source.Height));

	mark.Text = new CUIStatic();
	mark.Text->SetAutoDelete(true);
	mark.Text->SetWndSize(Fvector2().set(source.Width, source.Height));
	mark.Host->AttachChild(mark.Text);

	for (const xr_string* style : {&source.TextStyle, &source.GroupTextStyle})
	{
		if (!style->empty())
		{
			CUIXmlInit::InitText(xml, style->c_str(), 0, mark.Text);
		}
	}

	if (source.Node)
	{
		xml.SetLocalRoot(source.Node);
		CUIXmlInit::InitText(xml, "text", 0, mark.Text);
	}
	if (!source.Caption.empty())
	{
		mark.Text->SetText(source.Caption.c_str());
	}
	if (source.ApplyAttributes)
	{
		ApplyCompassTextAttributes(xml, source.Node, *mark.Text, source.CenterByDefault);
	}

	if (source.AllowMarker)
	{
		bool hasOwnMarker = false;
		if (source.Node && source.AllowNodeMarker)
		{
			hasOwnMarker = xml.NavigateToNode("marker", 0) != nullptr;
			if (hasOwnMarker)
			{
				ReadMarkerStyle(xml, "marker", mark.Style);
			}
			if (const shared_str texture = TrimCompassTextureName(xml.ReadAttrib(source.Node, "marker_texture", nullptr)); texture.size())
			{
				mark.Style.Texture = texture;
			}
		}

		if (!hasOwnMarker)
		{
			xml.SetLocalRoot(nullptr);
		}

		auto marker = xr_make_unique<CUIStatic>();
		if (mark.Style.Texture.size() && marker->InitTexture(mark.Style.Texture.c_str(), false))
		{
			const char* colorPath = hasOwnMarker ? "marker" : source.MarkerColorPath.c_str();
			marker->SetAutoDelete(true);
			marker->SetStretchTexture(mark.Style.Stretch);
			marker->SetTextureColor(CUIXmlInit::GetColor(xml, colorPath, 0, CompassDefaultColor));
			mark.Marker = marker.release();
			mark.Host->AttachChild(mark.Marker);
		}
	}

	xml.SetLocalRoot(previousRoot);

	mark.TextColor = mark.Text->GetTextColor();
	mark.MarkerColor = mark.Marker ? mark.Marker->GetTextureColor() : 0;
	StripContainer->AttachChild(mark.Host);
	Marks.push_back(mark);
}

void CUICompassBar::LoadActiveTarget(CUIXml& xml)
{
	if (!IsCompassNodeShown(xml, CompassTargetPath))
	{
		return;
	}

	const auto readLayout = [&xml](const char* path, float defaultWidth, float defaultHeight, WidgetLayout& layout)
	{
		layout.Present = true;
		layout.X = ReadCompassAxis(xml, path, "x", 0.0f);
		layout.Y = ReadCompassAxis(xml, path, "y", 0.0f);
		layout.Width = ReadCompassAxis(xml, path, "width", defaultWidth);
		layout.Height = ReadCompassAxis(xml, path, "height", defaultHeight);
	};

	readLayout(CompassTargetPath, 100.0f, 24.0f, Target.ContainerLayout);
	readLayout("compass_bar:active_target:marker", 15.0f, 18.0f, Target.MarkerLayout);
	readLayout("compass_bar:active_target:distance_text", 80.0f, 14.0f, Target.DistanceLayout);
	readLayout("compass_bar:active_target:altitude_arrow", 12.0f, 12.0f, Target.ArrowLayout);

	Target.Container = new CUIWindow();
	Target.Container->SetAutoDelete(true);
	CUIXmlInit::InitWindow(xml, CompassTargetPath, 0, Target.Container);
	Foreground->AttachChild(Target.Container);

	LoadAltitudeArrow(xml);
	LoadDistanceText(xml);
	LoadTargetMarker(xml);
}

void CUICompassBar::LoadAltitudeArrow(CUIXml& xml)
{
	constexpr const char* Path = "compass_bar:active_target:altitude_arrow";
	if (!IsCompassNodeShown(xml, Path))
	{
		return;
	}

	const xr_string drawPath = ResolveCompassChild(xml, Path, {"draw"});
	const char* draw = drawPath.c_str();

	Target.ArrowUpTexture = xml.ReadAttrib(draw, 0, "texture_up",
		xml.ReadAttrib(Path, 0, "texture_up", "ui_inGame2_compass_altitude_up"));
	Target.ArrowDownTexture = xml.ReadAttrib(draw, 0, "texture_down",
		xml.ReadAttrib(Path, 0, "texture_down", "ui_inGame2_compass_altitude_down"));

	if (const float deadzone = xml.ReadAttribFlt(Path, 0, "altitude_deadzone", Config.AltitudeDeadzone); deadzone > 0.0f)
	{
		Config.AltitudeDeadzone = deadzone;
	}

	Target.Arrow = new CUIStatic();
	Target.Arrow->SetAutoDelete(true);
	CUIXmlInit::InitWindow(xml, Path, 0, Target.Arrow);
	Target.Arrow->InitTexture(Target.ArrowUpTexture.c_str(), false);
	Target.Arrow->SetStretchTexture(xml.ReadAttribInt(draw, 0, "stretch", xml.ReadAttribInt(Path, 0, "stretch", 1)) != 0);
	CUIXmlInit::ApplyShadowsToStatic(xml, draw, 0, Target.Arrow);
	Target.Container->AttachChild(Target.Arrow);
}

void CUICompassBar::LoadDistanceText(CUIXml& xml)
{
	constexpr const char* Path = "compass_bar:active_target:distance_text";
	const bool hasNode = xml.NavigateToNode(Path, 0) != nullptr;
	if (hasNode && !IsCompassNodeShown(xml, Path))
	{
		return;
	}

	if (!hasNode)
	{
		Target.Distance = new CUIStatic();
		Target.Distance->SetAutoDelete(true);
		if (CGameFont* font = UI().Font().GetFont("ui_font_letterica18"))
		{
			Target.Distance->SetFont(font);
		}
		Target.Distance->TextItemControl()->SetTextAlignment(CGameFont::alCenter);
		Target.Distance->TextItemControl()->SetVTextAlignment(valCenter);
		Target.Container->AttachChild(Target.Distance);
		return;
	}

	const char* localized = xml.ReadAttrib(Path, 0, "st_format", nullptr);
	if (localized && *localized && g_pStringTable)
	{
		Target.DistanceFormat = g_pStringTable->translate(localized);
	}
	else
	{
		const char* format = xml.ReadAttrib(Path, 0, "text_format", nullptr);
		if (!format || !*format)
		{
			format = xml.ReadAttrib(Path, 0, "format", "%.0f m");
		}
		Target.DistanceFormat = format;
	}

	Target.Distance = UIHelper::CreateStatic(xml, Path, Target.Container, false);

	const xr_string drawTextPath = JoinCompassPath(Path, "draw:text");
	const xr_string textPath = xml.NavigateToNode(drawTextPath.c_str(), 0) ? drawTextPath : JoinCompassPath(Path, "text");
	const auto hasColor = [&xml](const char* path)
	{
		return xml.NavigateToNode(path, 0) && FindCompassAttribute(xml, path, {"color", "r", "g", "b"});
	};
	Target.DistanceFollowsMarkerColor = !hasColor(Path) && !hasColor(textPath.c_str());
}

void CUICompassBar::LoadTargetMarker(CUIXml& xml)
{
	constexpr const char* Path = "compass_bar:active_target:marker";
	const xr_string texturePath = ResolveCompassChild(xml, Path, {"draw:texture", "texture", "draw"});
	const char* texture = texturePath.c_str();
	Target.FallbackTexture = ReadCompassTextureName(xml, texture, CompassDefaultTargetTexture);

	const bool hasNode = xml.NavigateToNode(Path, 0) != nullptr;
	if (hasNode && !IsCompassNodeShown(xml, Path))
	{
		return;
	}

	if (!hasNode)
	{
		Target.Marker = new CUIStatic();
		Target.Marker->SetAutoDelete(true);
		Target.Marker->SetStretchTexture(true);
		Target.Marker->InitTexture(Target.FallbackTexture.c_str(), false);
		Target.Container->AttachChild(Target.Marker);
		return;
	}

	Target.Marker = UIHelper::CreateStatic(xml, Path, Target.Container, false);
	if (!Target.Marker)
	{
		return;
	}

	CUITextureMaster::InitSizedTexture(Target.FallbackTexture, &Target.Marker->GetUIStaticItem(), Target.Marker->GetWidth(), Target.Marker->GetHeight());
	Target.Marker->SetStretchTexture(xml.ReadAttribInt(texture, 0, "stretch", xml.ReadAttribInt(Path, 0, "stretch", 1)) != 0);
	CUIXmlInit::ApplyShadowsToStatic(xml, ResolveCompassChild(xml, Path, {"draw"}).c_str(), 0, Target.Marker);
	if (xml.NavigateToNode(texture, 0))
	{
		Target.Marker->SetTextureColor(CUIXmlInit::GetColor(xml, texture, 0, CompassDefaultColor));
	}
}
