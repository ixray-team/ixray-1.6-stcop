#include "StdAfx.h"
#include "InventoryItemDesc.h"
#include "../inventory_item.h"

#include <nlohmann/json.hpp>

static Fmatrix ReadAttachPlacement(const nlohmann::json& Json)
{
	const auto ReadVector = [&Json](const char* Key, const Fvector& Default)
	{
		if (!Json.contains(Key))
		{
			return Default;
		}

		const nlohmann::json& Value = Json[Key];
		return Fvector().set(Value[0].get<float>(), Value[1].get<float>(), Value[2].get<float>());
	};

	const Fvector Rotation = ReadVector("rotation", {0.f, 0.f, 0.f});
	const Fvector Scale = ReadVector("scale", {1.f, 1.f, 1.f});

	Fmatrix Result;
	Result.setXYZ(deg2rad(Rotation.x), deg2rad(Rotation.y), deg2rad(Rotation.z));
	Result.i.mul(Scale.x);
	Result.j.mul(Scale.y);
	Result.k.mul(Scale.z);
	Result.translate_over(ReadVector("position", {0.f, 0.f, 0.f}));
	return Result;
}

template <typename Json = nlohmann::json>
static Json ReadAttachmentPlacements(const char* Path)
{
	if (!FS.exist(Path))
	{
		return Json::object();
	}

	const auto Reader = FS.rg_open(Path);
	if (Reader && Reader->length())
	{
		const char* Begin = static_cast<const char*>(Reader->pointer());
		auto Placements = Json::parse(Begin, Begin + Reader->length(), nullptr, false);
		if (Placements.is_object())
		{
			return Placements;
		}
	}

	Msg("! Invalid attachment placement file: %s", Path);
	return nullptr;
}

void SInventoryItemDesc::Load(const shared_str& Section)
{
	if (pSettings->line_exist(Section, "parse_spawn_items") && pSettings->line_exist(Section, "parse_spawn_chances"))
	{
		shared_str SpawnList = pSettings->r_string(Section, "parse_spawn_items");
		shared_str ChanceList = pSettings->r_string(Section, "parse_spawn_chances");

		int Count = _GetItemCount(SpawnList.c_str());
		int Count2 = _GetItemCount(ChanceList.c_str());

		string256 sItem = {};

		for (int i = 0; i < Count; ++i)
		{
			m_parse_params.m_items.emplace_back(_GetItem(SpawnList.c_str(), i, sItem));
		}

		for (int i = 0; i < Count2; ++i)
		{
			m_parse_params.m_chances.push_back(atof(_GetItem(ChanceList.c_str(), i, sItem)));
		}
	}

	const static bool isLegacyUpgrade = EngineExternal()[EEngineExternalGame::EnableLegacyUpgradeSystem];
	m_legacy_upgrade_mode = isLegacyUpgrade;

	XReflect::ReadIni(*this, Section);

	AimBoneZOffset.reset();
	float Z = 0.f;
	if (AimBoneZPosing && pSettings->r_float_nullable(Section, "aim_bone_z_offset", Z) && _valid(Z))
	{
		AimBoneZOffset = Z;
	}

	m_custom_text_anchor = CInventoryItem::ParseInvCellAnchor(pSettings->read_if_exists<str_c>(Section, "item_custom_text_anchor", "bottom_right"));
	m_custom_mark_anchor = CInventoryItem::ParseInvCellAnchor(pSettings->read_if_exists<str_c>(Section, "item_custom_mark_anchor", "bottom_right"));

	if (pSettings->line_exist(Section, "attach_hud_mirror"))
	{
		for (const auto& Pair : xr_string(pSettings->r_string(Section, "attach_hud_mirror")).RemoveWhitespaces().Split(','))
		{
			const auto Bones = Pair.Split(':');
			if (Bones.size() == 2)
			{
				m_attach_hud_mirrors[Bones[0].c_str()].push_back(Bones[1].c_str());
			}
		}
	}

	if (pSettings->line_exist(Section, "conflicts"))
	{
		for (const auto& Conflict : xr_string(pSettings->r_string(Section, "conflicts")).RemoveWhitespaces().Split(','))
		{
			m_conflicts.push_back(Conflict.c_str());
		}
	}

	if (!pSettings->line_exist(Section, "customize_bones"))
	{
		return;
	}

	for (const auto& Bone : xr_string(pSettings->r_string(Section, "customize_bones")).RemoveWhitespaces().Split(','))
	{
		if (!pSettings->line_exist(Section, Bone.c_str()))
		{
			continue;
		}

		auto& Attachments = m_customize_bones[Bone.c_str()];
		for (const auto& Attachment : xr_string(pSettings->r_string(Section, Bone.c_str())).RemoveWhitespaces().Split(','))
		{
			Attachments.push_back(Attachment.c_str());
		}
	}

	string_path Path;
	string_path FileName = {};
	xr_strconcat(FileName, "attachments\\", Section.c_str(), ".json");
	FS.update_path(Path, "$game_config$", FileName);

	const auto Json = ReadAttachmentPlacements(Path);
	if (Json.is_null())
	{
		return;
	}

	const auto ReadPlacements = [this](const auto& Self, const nlohmann::json& Node, const xr_string& Prefix) -> void
	{
		for (const auto& [Name, Value] : Node.items())
		{
			if (!Value.is_object() || Name == "world" || Name == "hud")
			{
				continue;
			}

			const xr_string Path = Prefix + Name.c_str();
			SAttachPlacement& Placement = m_attach_placements[Path.c_str()];
			if (Value.contains("world"))
			{
				Placement.m_world = ReadAttachPlacement(Value["world"]);
			}
			if (Value.contains("hud"))
			{
				const auto& Hud = Value["hud"];
				Placement.m_hud = ReadAttachPlacement(Hud);
				if (const auto Offset = Hud.find("aim_bone_z_offset"); Offset != Hud.end() && Offset->is_number())
				{
					const float Depth = Offset->get<float>();
					if (_valid(Depth))
					{
						Placement.AimBoneZOffset = Depth;
					}
				}
			}
			Self(Self, Value, Path + "/");
		}
	};
	ReadPlacements(ReadPlacements, Json, "");
}

xr_optional<float> SInventoryItemDesc::AttachAimBoneZOffset(const shared_str& Section) const
{
	if (const auto Edit = HudAimZEdits.find(Section); Edit != HudAimZEdits.end() && Edit->second)
	{
		return Edit->second;
	}

	const auto Placement = m_attach_placements.find(Section);
	return Placement != m_attach_placements.end() ? Placement->second.AimBoneZOffset : xr_optional<float>{};
}

static bool UpdateAttachmentAimZ(nlohmann::ordered_json& Json, const char* Path, const char* Sight, xr_optional<float> Offset)
{
	const nlohmann::ordered_json::json_pointer Pointer(std::string("/") + Sight);
	if (!Offset && !Json.contains(Pointer))
	{
		return true;
	}

	auto& Placement = Json[Pointer];
	if ((!Placement.is_null() && !Placement.is_object()) || (Placement.contains("hud") && !Placement["hud"].is_object()))
	{
		Msg("! Invalid attachment placement in %s: %s", Path, Sight);
		return false;
	}

	if (Offset)
	{
		Placement["hud"]["aim_bone_z_offset"] = *Offset;
	}
	else if (Placement.contains("hud"))
	{
		Placement["hud"].erase("aim_bone_z_offset");
	}
	return true;
}

static bool WriteAttachmentPlacements(const char* Path, const nlohmann::ordered_json& Json)
{
	const auto Data = Json.dump(2) + '\n';
	auto Writer = FS.wg_open(Path);
	if (!Writer || !Writer->valid())
	{
		Msg("! Cannot save HUD aim Z offsets: %s", Path);
		return false;
	}
	Writer->w(Data.data(), static_cast<u32>(Data.size()));
	return true;
}

bool SInventoryItemDesc::SaveHudAimZOffset(const shared_str& Section, const shared_str& Sight, float Offset)
{
	string_path Name, Path;
	xr_strconcat(Name, "attachments\\", Section.c_str(), ".json");
	FS.update_path(Path, "$game_config$", Name);

	const auto* File = FS.exist(Path);
	if (!File || File->vfs != 0xffffffff)
	{
		Msg("! Cannot save Offset Z without a loose attachment JSON: %s", Path);
		return false;
	}

	const shared_str Output = File->wrap ? File->wrap : Path;
	auto Json = ReadAttachmentPlacements<nlohmann::ordered_json>(Path);
	if (!_valid(Offset) || Json.is_null() || !UpdateAttachmentAimZ(Json, Output.c_str(), Sight.c_str(), Offset) ||
		!WriteAttachmentPlacements(Output.c_str(), Json))
	{
		return false;
	}

	m_attach_placements[Sight].AimBoneZOffset = Offset;
	HudAimZEdits.erase(Sight);
	return true;
}

bool SInventoryItemDesc::ExportHudAimZOffsets(const shared_str& Section) const
{
	if (HudAimZEdits.empty())
	{
		return true;
	}

	string_path Name, Source, Output;
	xr_strconcat(Name, "attachments\\", Section.c_str(), ".json");
	FS.update_path(Source, "$game_config$", Name);
	xr_strconcat(Output, "hud_adjust\\", Name);
	FS.update_path(Output, "$app_data_root$", Output);

	auto Json = ReadAttachmentPlacements<nlohmann::ordered_json>(FS.exist(Output) ? Output : Source);
	if (Json.is_null())
	{
		return false;
	}

	for (const auto& Edit : HudAimZEdits)
	{
		if (!UpdateAttachmentAimZ(Json, Output, Edit.first.c_str(), AttachAimBoneZOffset(Edit.first)))
		{
			return false;
		}
	}
	return WriteAttachmentPlacements(Output, Json);
}
