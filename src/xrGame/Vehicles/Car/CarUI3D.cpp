#include "StdAfx.h"
#include "Vehicles/Car/CarUI3D.h"
#include "../Include/xrRender/Kinematics.h"

#include <cmath>
#include <utility>

namespace
{
	xr_string Trim(const char* Text)
	{
		if (!Text)
		{
			return {};
		}

		const char* Begin = Text;
		while (*Begin == ' ' || *Begin == '\t' || *Begin == '\r' || *Begin == '\n')
		{
			++Begin;
		}

		const char* End = Begin + xr_strlen(Begin);
		while (End > Begin && (End[-1] == ' ' || End[-1] == '\t' || End[-1] == '\r' || End[-1] == '\n'))
		{
			--End;
		}

		return xr_string(Begin, u32(End - Begin));
	}

	xr_string NormalizeToken(const char* Text)
	{
		xr_string Result = Trim(Text);
		for (char& Ch : Result)
		{
			if (Ch == '/')
			{
				Ch = '\\';
			}
			else if (Ch >= 'A' && Ch <= 'Z')
			{
				Ch = char(Ch - 'A' + 'a');
			}
		}
		return Result;
	}

	bool IsFontSection(const xr_string& Section)
	{
		return pSettings && !Section.empty() &&
			pSettings->section_exist(Section.c_str()) &&
			pSettings->line_exist(Section.c_str(), "name") &&
			pSettings->line_exist(Section.c_str(), "shader");
	}

	xr_string StripFontSuffix(xr_string Value)
	{
		const size_t Underscore = Value.find_last_of('_');
		if (Underscore == xr_string::npos || Underscore + 1 >= Value.size())
		{
			return {};
		}

		for (size_t Index = Underscore + 1; Index < Value.size(); ++Index)
		{
			if (Value[Index] < '0' || Value[Index] > '9')
			{
				return {};
			}
		}

		return Value.substr(0, Underscore);
	}

	shared_str ResolveLegacyFontSection(const xr_string& TextureName)
	{
		xr_vector<xr_string> Candidates;
		const xr_string Normalized = NormalizeToken(TextureName.c_str());
		if (!Normalized.empty())
		{
			Candidates.push_back(Normalized);

			xr_string Base = Normalized;
			const size_t Slash = Base.find_last_of('\\');
			if (Slash != xr_string::npos)
			{
				Base = Base.substr(Slash + 1);
			}

			const size_t Dot = Base.find_last_of('.');
			if (Dot != xr_string::npos)
			{
				Base = Base.substr(0, Dot);
			}

			Candidates.push_back(Base);
			for (int Depth = 0; Depth < 3; ++Depth)
			{
				const xr_string WithoutSuffix = StripFontSuffix(Base);
				if (WithoutSuffix.empty())
				{
					break;
				}
				Base = WithoutSuffix;
				Candidates.push_back(Base);
			}
		}

		Candidates.push_back("ui_font_console");
		Candidates.push_back("font_default");

		for (const xr_string& Candidate : Candidates)
		{
			if (IsFontSection(Candidate))
			{
				return shared_str(Candidate.c_str());
			}
		}

		return shared_str("font_default");
	}

	shared_str ResolveFontSection(const CInifile* Ini, const char* Section, const char* CarSection, bool& bLegacy)
	{
		bLegacy = false;

		if (Ini->line_exist(Section, "3d_ui_text_font"))
		{
			const xr_string Requested = Trim(Ini->r_string_nullable(Section, "3d_ui_text_font"));
			if (!Requested.empty())
			{
				if (IsFontSection(Requested))
				{
					return shared_str(Requested.c_str());
				}

				const xr_string Lower = NormalizeToken(Requested.c_str());
				if (IsFontSection(Lower))
				{
					return shared_str(Lower.c_str());
				}

				Msg("! [%s] UI_3D section [%s]: 3d_ui_text_font = '%s' not found in fonts.ltx, using font_default", CarSection, Section, Requested.c_str());
				return shared_str("font_default");
			}
		}

		const bool bHasLegacyShader = Ini->line_exist(Section, "3d_ui_text_shader");
		const bool bHasLegacyTexture = Ini->line_exist(Section, "3d_ui_text_texture");
		if (bHasLegacyShader || bHasLegacyTexture)
		{
			bLegacy = true;
			const char* RawTexture = bHasLegacyTexture ? Ini->r_string_nullable(Section, "3d_ui_text_texture") : nullptr;
			const char* RawShader = bHasLegacyShader ? Ini->r_string_nullable(Section, "3d_ui_text_shader") : nullptr;
			const shared_str Resolved = ResolveLegacyFontSection(Trim(RawTexture));
			Msg("! [%s] UI_3D section [%s]: legacy keys (shader '%s', texture '%s') mapped to font section [%s]; use ui_type and 3d_ui_text_font",
				CarSection, Section, RawShader ? RawShader : "", RawTexture ? RawTexture : "", Resolved.c_str());
			return Resolved;
		}

		return shared_str("font_default");
	}

	u32 ReadColor(const CInifile* Ini, const char* Section, const char* Key, u32 DefaultColor)
	{
		Ivector4 Value = {255, 255, 255, 255};
		if (!Ini->r_ivector4_nullable(Section, Key, Value))
		{
			return DefaultColor;
		}

		s32 R = Value.x;
		s32 G = Value.y;
		s32 B = Value.z;
		s32 A = Value.w;
		clamp(R, 0, 255);
		clamp(G, 0, 255);
		clamp(B, 0, 255);
		clamp(A, 0, 255);
		return color_rgba(u32(R), u32(G), u32(B), u32(A));
	}

	u8 ReadPriority(const CInifile* Ini, const char* Section)
	{
		s32 Priority = Ini->read_if_exists<s32>(Section, "3d_ui_render_priority", 0);
		clamp(Priority, 0, 255);
		return u8(Priority);
	}

	float ReadShowDistance(const CInifile* Ini, const char* Section)
	{
		float Distance = Ini->read_if_exists<float>(Section, "3d_ui_show_distance", 30.f);
		if (!std::isfinite(Distance) || Distance < 0.f)
		{
			Distance = 30.f;
		}
		return Distance;
	}

	ECarUI3DTextType ParseTextType(const char* Value)
	{
		const xr_string Type = NormalizeToken(Value);
		if (Type == "fuel_label" || Type == "fuel_text" || Type.find("fuel_text") != xr_string::npos || Type.find("fuel_label") != xr_string::npos)
		{
			return ECarUI3DTextType::FuelLabel;
		}
		if (Type == "speed" || Type == "speedometer" || Type.find("speed") != xr_string::npos)
		{
			return ECarUI3DTextType::Speed;
		}
		if (Type == "fuel" || Type == "fuel_ratio" || Type.find("fuel") != xr_string::npos)
		{
			return ECarUI3DTextType::Fuel;
		}
		if (Type == "gear" || Type == "transmission" || Type.find("gear") != xr_string::npos)
		{
			return ECarUI3DTextType::Gear;
		}
		if (Type == "text" || Type == "static" || Type == "label")
		{
			return ECarUI3DTextType::Static;
		}
		return ECarUI3DTextType::None;
	}

	ECarUI3DTextType InferTextTypeFromSection(const char* Section)
	{
		if (strstr(Section, "fuel_text_ui_3d"))
		{
			return ECarUI3DTextType::FuelLabel;
		}
		if (strstr(Section, "speed_ui_3d"))
		{
			return ECarUI3DTextType::Speed;
		}
		if (strstr(Section, "fuel_ui_3d"))
		{
			return ECarUI3DTextType::Fuel;
		}
		if (strstr(Section, "gear_ui_3d"))
		{
			return ECarUI3DTextType::Gear;
		}
		return ECarUI3DTextType::None;
	}

	bool FormatHasFloatConversion(const char* Format)
	{
		if (!Format)
		{
			return false;
		}

		for (const char* Cursor = Format; *Cursor; ++Cursor)
		{
			if (*Cursor != '%')
			{
				continue;
			}

			++Cursor;
			if (*Cursor == '%')
			{
				continue;
			}

			while (*Cursor && strchr("-+ #0", *Cursor))
			{
				++Cursor;
			}
			while (*Cursor >= '0' && *Cursor <= '9')
			{
				++Cursor;
			}
			if (*Cursor == '.')
			{
				++Cursor;
				while (*Cursor >= '0' && *Cursor <= '9')
				{
					++Cursor;
				}
			}
			while (*Cursor && strchr("hljztL", *Cursor))
			{
				++Cursor;
			}

			if (*Cursor && strchr("fFeEgGaA", *Cursor))
			{
				return true;
			}
			if (!*Cursor)
			{
				break;
			}
		}

		return false;
	}

	xr_string FormatValue(const xr_string& Format, const char* DefaultFormat, double FloatValue, int IntValue)
	{
		const char* UsedFormat = Format.empty() ? DefaultFormat : Format.c_str();
		char Buffer[256] = {};
		if (FormatHasFloatConversion(UsedFormat))
		{
			xr_sprintf(Buffer, sizeof(Buffer), UsedFormat, FloatValue);
		}
		else
		{
			xr_sprintf(Buffer, sizeof(Buffer), UsedFormat, IntValue);
		}
		Buffer[sizeof(Buffer) - 1] = 0;
		return xr_string(Buffer);
	}

	xr_string ReadStringOrEmpty(const CInifile* Ini, const char* Section, const char* Key)
	{
		const char* Value = Ini->r_string_nullable(Section, Key);
		return Value ? xr_string(Value) : xr_string();
	}

	void NormalizeVideoShader(xr_string& Shader)
	{
		Shader = NormalizeToken(Shader.c_str());
		if (Shader.empty() || Shader == "stub_default_ogm")
		{
			Shader = "ui_3d_video_yuv";
		}
		else if (Shader == "stub_default_linear" || Shader == "stub_default")
		{
			Shader = "ui_3d_video";
		}
	}
}

xr_string SCarUI3DItem::BuildText(const SCarTelemetry& Telemetry) const
{
	switch (Text.Type)
	{
		case ECarUI3DTextType::Speed:
			return FormatValue(Text.Format, "%d", double(Telemetry.SpeedKmh), int(Telemetry.SpeedKmh));

		case ECarUI3DTextType::Fuel:
		{
			float Ratio = Telemetry.FuelRatio;
			clamp(Ratio, 0.f, 1.f);
			const float Percent = Ratio * 100.f;
			return FormatValue(Text.Format, "%d", double(Percent), int(Percent));
		}

		case ECarUI3DTextType::FuelLabel:
			return Text.Text;

		case ECarUI3DTextType::Gear:
			if (Telemetry.Gear == 0)
			{
				return Text.Text.empty() ? xr_string("R") : Text.Text;
			}
			return FormatValue(Text.Format, "%u", double(Telemetry.Gear), int(Telemetry.Gear));

		case ECarUI3DTextType::Static:
			return Text.Text;

		default:
			return {};
	}
}

CCarUI3D::~CCarUI3D()
{
	Unload();
}

void CCarUI3D::Unload()
{
	for (SCarUI3DItem& Item : Items)
	{
		if (Item.VideoSound._p)
		{
			if (Item.VideoSound.is_playing())
			{
				Item.VideoSound.stop();
			}
			Item.VideoSound.destroy();
		}
	}
	Items.clear();
}

void CCarUI3D::Load(CInifile* Ini, IKinematics* Kinematics, const char* CarSection)
{
	Unload();

	if (g_dedicated_server || !Ini || !Kinematics)
	{
		return;
	}

	if (!Ini->line_exist("car_definition", "UI_3D"))
	{
		return;
	}

	const char* List = Ini->r_string_nullable("car_definition", "UI_3D");
	if (!List || !List[0])
	{
		return;
	}

	const int Count = _GetItemCount(List);
	for (int Index = 0; Index < Count; ++Index)
	{
		string256 RawSection = {};
		_GetItem(List, Index, RawSection);
		const xr_string Section = Trim(RawSection);
		if (Section.empty())
		{
			continue;
		}

		if (!Ini->section_exist(Section.c_str()))
		{
			Msg("! [%s] UI_3D section [%s] does not exist", CarSection, Section.c_str());
			continue;
		}

		SCarUI3DItem Item;
		Item.Section = Section.c_str();
		const char* SectionName = Section.c_str();

		// Text part.
		const char* TextBoneName = Ini->r_string_nullable(SectionName, "3d_ui_text_bone");
		if (TextBoneName && TextBoneName[0])
		{
			const xr_string BoneName = Trim(TextBoneName);
			if (!BoneName.empty() && xr_stricmp(BoneName.c_str(), "BI_NONE") != 0 && xr_stricmp(BoneName.c_str(), "none") != 0)
			{
				const u16 BoneId = Kinematics->LL_BoneID(BoneName.c_str());
				if (BoneId == BI_NONE)
				{
					Msg("! [%s] UI_3D section [%s]: text bone '%s' not found", CarSection, SectionName, BoneName.c_str());
				}
				else
				{
					SCarUI3DTextDef& Text = Item.Text;
					Text.BoneId = BoneId;
					Text.Pos = Ini->read_if_exists<Fvector3>(SectionName, "3d_ui_text_pos", Fvector().set(0.f, 0.f, 0.f));
					const Fvector Dir = Ini->read_if_exists<Fvector3>(SectionName, "3d_ui_text_dir", Fvector().set(0.f, 0.f, 0.f));
					Text.DirRad.set(deg2rad(Dir.x), deg2rad(Dir.y), deg2rad(Dir.z));
					Text.Size = Ini->read_if_exists<Fvector2>(SectionName, "3d_ui_text_size", Fvector2().set(1.f, 1.f));
					Text.Color = ReadColor(Ini, SectionName, "3d_ui_text_color", color_rgba(255, 255, 255, 255));
					Text.ShowDistance = ReadShowDistance(Ini, SectionName);
					Text.Priority = ReadPriority(Ini, SectionName);
					Text.Text = ReadStringOrEmpty(Ini, SectionName, "text");
					Text.Format = ReadStringOrEmpty(Ini, SectionName, "format");

					const char* ExplicitType = Ini->r_string_nullable(SectionName, "ui_type");
					if (ExplicitType && ExplicitType[0])
					{
						Text.Type = ParseTextType(ExplicitType);
						if (Text.Type == ECarUI3DTextType::None)
						{
							Msg("! [%s] UI_3D section [%s]: unknown ui_type '%s', inferring from section name", CarSection, SectionName, ExplicitType);
						}
					}
					if (Text.Type == ECarUI3DTextType::None)
					{
						Text.Type = InferTextTypeFromSection(SectionName);
					}
					if (Text.Type == ECarUI3DTextType::None && !Text.Text.empty())
					{
						Text.Type = ECarUI3DTextType::Static;
					}

					if (Text.Type == ECarUI3DTextType::FuelLabel && !Ini->line_exist(SectionName, "text"))
					{
						Text.Text = "FUEL";
					}

					if (Text.Type != ECarUI3DTextType::None)
					{
						bool bLegacy = false;
						Text.FontSection = ResolveFontSection(Ini, SectionName, CarSection, bLegacy);
						Text.Enabled = true;
					}
				}
			}
		}

		// Video part.
		const char* VideoBoneName = Ini->r_string_nullable(SectionName, "3d_ui_video_bone");
		const char* VideoTextureName = Ini->r_string_nullable(SectionName, "3d_ui_video_texture");
		if (VideoBoneName && VideoBoneName[0] && VideoTextureName && VideoTextureName[0])
		{
			const xr_string BoneName = Trim(VideoBoneName);
			const xr_string TextureName = Trim(VideoTextureName);
			if (!BoneName.empty() && !TextureName.empty() && xr_stricmp(BoneName.c_str(), "BI_NONE") != 0 && xr_stricmp(BoneName.c_str(), "none") != 0)
			{
				const u16 BoneId = Kinematics->LL_BoneID(BoneName.c_str());
				if (BoneId == BI_NONE)
				{
					Msg("! [%s] UI_3D section [%s]: video bone '%s' not found", CarSection, SectionName, BoneName.c_str());
				}
				else
				{
					SCarUI3DVideoDef& Video = Item.Video;
					Video.BoneId = BoneId;
					Video.Pos = Ini->read_if_exists<Fvector3>(SectionName, "3d_ui_video_pos", Fvector().set(0.f, 0.f, 0.f));
					const Fvector Dir = Ini->read_if_exists<Fvector3>(SectionName, "3d_ui_video_dir", Fvector().set(0.f, 0.f, 0.f));
					Video.DirRad.set(deg2rad(Dir.x), deg2rad(Dir.y), deg2rad(Dir.z));
					Video.HalfSize = Ini->read_if_exists<Fvector2>(SectionName, "3d_ui_video_size", Fvector2().set(1.f, 1.f));
					Video.Color = ReadColor(Ini, SectionName, "3d_ui_video_color", color_rgba(255, 255, 255, 255));
					Video.ShowDistance = ReadShowDistance(Ini, SectionName);
					Video.Priority = ReadPriority(Ini, SectionName);
					Video.TimeTotal = Ini->read_if_exists<u32>(SectionName, "3d_ui_video_ttotal", 0);
					Video.Texture = TextureName.c_str();

					xr_string Shader = Ini->read_if_exists<str_c>(SectionName, "3d_ui_video_shader", "ui_3d_video");
					NormalizeVideoShader(Shader);
					Video.Shader = Shader.c_str();

					const xr_string SoundName = ReadStringOrEmpty(Ini, SectionName, "3d_ui_video_sound");
					if (!SoundName.empty())
					{
						Video.Sound = SoundName.c_str();
						if (::Sound)
						{
							Item.VideoSound.create(Video.Sound.c_str(), st_Effect, sg_SourceType);
						}
					}

					Video.Enabled = true;
				}
			}
		}

		if (Item.Text.Enabled || Item.Video.Enabled)
		{
			Items.push_back(std::move(Item));
		}
		else if (Item.VideoSound._p)
		{
			Item.VideoSound.destroy();
		}
	}
}
