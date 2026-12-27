#include "stdafx.h"

#include "EngineExternal.h"

XRCORE_API CEngineExternal* g_pEngineExternal = nullptr;

namespace
{
	const char* ReadPlatformName(const CInifile* Options)
	{
		const char* Name = READ_IF_EXISTS(Options, r_string, "general", "Platform", nullptr);
		return Name && *Name ? Name : kPlatformNameCOP;
	}
}

CEngineExternal::CEngineExternal() : 
	m_platform_type(EEngineExternalPlatform::Unknown),
	pOptions(nullptr)
{
	string_path fname;
	FS.update_path(fname, _game_config_, "engine_external.ltx");
	pOptions = new CInifile(fname);

	if (pOptions->section_exist("shaders_options"))
	{
		for (auto& Line : pOptions->r_section("shaders_options").Data)
		{
			const char* Value = Line.second.c_str();
			if (!Value || !*Value)
			{
				Msg("! Ignoring shader option without a value: %s", *Line.first);
				continue;
			}

			if (xr_strcmp(Value, "0") != 0)
			{
				Msg("Enable shader option: %s", *Line.first);
				ShadersOptions[*Line.first] = Value;
			}
			else
			{
				Msg("Disabled shader option: %s", *Line.first);
			}
		}
	}

	InitPlatform(GetCurrentPlatformName());

	if (!ClearSkyMode() && !CallOfPripyatMode() && !ShadowOfChernobylMode())
	{
		R_ASSERT2(false, "Unknown platform mode specified. Please check your engine_external.ltx.");
	}

	LoadSettings();
}

void CEngineExternal::LoadSettings()
{
	UIFlags = ReadFlags<EEngineExternalUI>(pOptions, "ui");
	PhysicalFlags = ReadFlags<EEngineExternalPhysical>(pOptions, "physics");
	GameFlags = ReadFlags<EEngineExternalGame>(pOptions, "gameplay");
	SpawnSuppliesFlags = ReadFlags<EEngineExternalSpawnSupplies>(pOptions, "spawn_supplies");
	RenderFlags = ReadFlags<EEngineExternalRender>(pOptions, "render");
	EnvironmentFlags = ReadFlags<EEngineExternalEnvironment>(pOptions, "environment");
	SoundFlags = ReadFlags<EEngineExternalSound>(pOptions, "sound");
	SystemFlags = ReadFlags<EEngineExternalSystem>(pOptions, "system");

	const char* BalanceName = READ_IF_EXISTS(pOptions, r_string, "gameplay", "BalanceMode", "auto");
	BalanceMode = EngineBalance::Parse(BalanceName);
	if (BalanceMode == EEngineExternalBalance::Unknown)
	{
		Msg("! Unknown gameplay BalanceMode '%s'; using auto", BalanceName ? BalanceName : "<empty>");
		BalanceMode = EEngineExternalBalance::Auto;
	}

	gamesaveSize = READ_IF_EXISTS(pOptions, r_ivector2, "general", "SaveImageSize", Ivector2().set(128, 128));
}

CEngineExternal::~CEngineExternal() 
{
	xr_delete(pOptions);
}

bool CEngineExternal::Reload()
{
	string_path FileName;
	FS.update_path(FileName, _game_config_, "engine_external.ltx");

	CInifile* NewOptions = new CInifile(FileName);
	if (NewOptions->sections().empty())
	{
		Msg("! Cannot reload %s: no sections found", FileName);
		xr_delete(NewOptions);
		return false;
	}

	const char* NewPlatform = ReadPlatformName(NewOptions);
	if (xr_strcmp(NewPlatform, GetCurrentPlatformName()) != 0)
	{
		Msg("! engine_external.ltx: Platform change to '%s' requires a restart", NewPlatform);
	}

	CInifile::Retire(pOptions);
	pOptions = NewOptions;
	LoadSettings();

	Msg("engine_external.ltx was reloaded. Shader options, platform and values cached at load time need a restart.");
	return true;
}

xr_string CEngineExternal::GetTitle() const
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "general", "title", "IX-Ray Platform").c_str();
}

const char* CEngineExternal::GetPlayerHudOmfAdditional() const
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "player_hud", "PlayerHudOmfAdditional", "").c_str();
}

const char* CEngineExternal::GetPreferredFallbackLanguage() const
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "localization", "PreferedFallbackLanguage", "eng").c_str();
}

const xr_vector<shared_str> CEngineExternal::StepWallmarksMaterials() const
{
	xr_vector<shared_str> TempVector;
	xr_string Items = READ_IF_EXISTS(pOptions, r_string_wb, "step_wallmark", "materials", "").c_str();

	size_t MaterialsCount = _GetItemCount(Items.c_str());
	TempVector.resize(MaterialsCount);

	size_t Iter = 0;
	for (shared_str& Item : TempVector)
	{
		xr_string _temp;
		Item = _GetItem(Items.c_str(), (int)Iter, _temp);
		Iter++;
	}

	return TempVector;
}

const xr_string CEngineExternal::WallmarkLeft() const
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "step_wallmark", "left_mark", "").c_str();
}

const xr_string CEngineExternal::WallmarkRight() const
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "step_wallmark", "right_mark", "").c_str();
}

void CEngineExternal::InitPlatform(const char* pPlatformName)
{
	if (!pPlatformName)
		return;

	for (unsigned char i = 0; i < static_cast<unsigned char>(EEngineExternalPlatform::EnumSize); ++i)
	{
		if (!xr_strcmp(pPlatformName, g_PlatformNames[i]))
		{
			m_platform_type = g_Platforms[i];
			break;
		}
	}
}

const char* Translate_EEngineExternalPlatform(EEngineExternalPlatform platform)
{
	switch (platform)
	{
	case EEngineExternalPlatform::ShadowOfChernobyl:
	{
		return "Shadow Of Chernobyl";
	}
	case EEngineExternalPlatform::ClearSky:
	{
		return "Clear Sky";
	}
	case EEngineExternalPlatform::CallOfPripyat:
	{
		return "Call Of Pripyat";
	}
	default:
	{
		R_ASSERT(false && "unknown platform");
		return "EENGINEXTERNALPLATFORM_UNKNOWN";
	}
	}
}

const char* CEngineExternal::GetCurrentPlatformFullName()
{
	return Translate_EEngineExternalPlatform(m_platform_type);
}

const char* CEngineExternal::GetCurrentPlatformName()
{
	return PlatformMode();
}

EEngineExternalPlatform CEngineExternal::GetCurrentPlatform()
{
	return m_platform_type;
}

XRCORE_API CEngineExternal& EngineExternal()
{
	if (g_pEngineExternal == nullptr) {
		g_pEngineExternal = new CEngineExternal;
	}
	return *g_pEngineExternal;
}

float CEngineExternal::GetViewportNear() const
{
	const float Value = READ_IF_EXISTS(pOptions, r_float, "render", "ViewportNear", 0.2f);
	return Value >= 0.05f && Value <= 0.2f ? Value : 0.2f;
}

float CEngineExternal::GetHudViewportNear() const
{
	const float Value = READ_IF_EXISTS(pOptions, r_float, "render", "HudViewportNear", 0.2f);
	return Value >= 0.001f && Value <= 0.2f ? Value : 0.2f;
}

u32 CEngineExternal::GetFontAltasSize() const
{
	return READ_IF_EXISTS(pOptions, r_u32, "render", "FontAtlasSize", 4096);
}

float CEngineExternal::GetWeaponIconScaling() const
{
	return READ_IF_EXISTS(pOptions, r_float, "ui", "WeaponIconScale", 0.8f);
}

const char* CEngineExternal::PlatformMode() const
{
	return ReadPlatformName(pOptions);
}

bool CEngineExternal::ClearSkyMode() const
{
	return m_platform_type == EEngineExternalPlatform::ClearSky;
}

bool CEngineExternal::CallOfPripyatMode() const
{
	return m_platform_type == EEngineExternalPlatform::CallOfPripyat;
}

bool CEngineExternal::ShadowOfChernobylMode() const
{
	return m_platform_type == EEngineExternalPlatform::ShadowOfChernobyl;
}

EEngineExternalBalance CEngineExternal::GetBalanceMode() const
{
	return BalanceMode;
}

EEngineExternalBalance CEngineExternal::GetEffectiveBalanceMode() const
{
	EEngineExternalBalance PlatformBalance = EEngineExternalBalance::CallOfPripyat;
	switch (m_platform_type)
	{
	case EEngineExternalPlatform::ShadowOfChernobyl:
		PlatformBalance = EEngineExternalBalance::ShadowOfChernobyl;
		break;
	case EEngineExternalPlatform::ClearSky:
		PlatformBalance = EEngineExternalBalance::ClearSky;
		break;
	default:
		break;
	}
	return EngineBalance::Resolve(BalanceMode, PlatformBalance);
}

Fvector4 CEngineExternal::GetTalkDof() const
{
	return READ_IF_EXISTS(pOptions, r_fvector4, "gameplay", "TalkDof", Fvector4().set(0.0f, 0.5f, 5.0f, 0.0f));
}

float CEngineExternal::GetTalkFovScale() const
{
	return READ_IF_EXISTS(pOptions, r_float, "gameplay", "DialogFovScale", 0.7f);
}

float CEngineExternal::GetSprintFovFactor() const
{
	return READ_IF_EXISTS(pOptions, r_float, "gameplay", "SprintFovFactor", 7.0f);
}

shared_str CEngineExternal::GetInventoryItemCountPrefix()
{
	return READ_IF_EXISTS(pOptions, r_string_wb, "ui", "InventoryItemCountPrefix", "x");
}

CInifile* CEngineExternal::GetIniFile()
{
	return pOptions;
}
