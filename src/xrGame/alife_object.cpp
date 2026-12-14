////////////////////////////////////////////////////////////////////////////
//	Module 		: alife_object.cpp
//	Created 	: 27.10.2005
//  Modified 	: 27.10.2005
//	Author		: Dmitriy Iassenev
//	Description : ALife object class
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "../xrServerEntities/xrServer_Objects_ALife.h"
#include "alife_simulator.h"
#include "../xrServerEntities/xrServer_Objects_ALife_Items.h"

#include <cstdlib>
#include <cstring>

void CSE_ALifeObject::spawn_supplies()
{
    spawn_supplies(*m_ini_string);
}


float CSE_ALifeObject::parseFloatParameterValue(const char* spawnArgs, const char* parameterName, float defaultValue)
{
    float value = defaultValue;

    if (spawnArgs == nullptr || !xr_strlen(spawnArgs) || !xr_strlen(parameterName)) {
        return value;
    }

    if (nullptr != strstr(spawnArgs, parameterName)) {
        value = (float)atof(strstr(spawnArgs, parameterName) + xr_strlen(parameterName));
    }

    return value;
}

int CSE_ALifeObject::parseIntParameterValue(const char* spawnArgs, const char* parameterName, int defaultValue)
{
    int value = defaultValue;

    if (spawnArgs == nullptr || !xr_strlen(spawnArgs) || !xr_strlen(parameterName)) {
        return value;
    }

    if (nullptr != strstr(spawnArgs, parameterName)) {
        value = (int)atoi(strstr(spawnArgs, parameterName) + xr_strlen(parameterName));
    }

    return value;
}

bool CSE_ALifeObject::parseBoolParameterValue(const char* spawnArgs, const char* parameterName)
{
    if (spawnArgs == nullptr || !xr_strlen(spawnArgs) || !xr_strlen(parameterName)) {
        return false;
    }

    return (nullptr != strstr(spawnArgs, parameterName));
}

u32 CSE_ALifeObject::getCountValueToSpawn(const char* spawnArgs)
{
    int spawn_count = 1;

    if (spawnArgs == nullptr || !xr_strlen(spawnArgs)) {
        return spawn_count;
    }

    if (spawnArgs && xr_strlen(spawnArgs))
    {
        if (_GetItemCount(spawnArgs) > 0) {
            string64 tmp;
            spawn_count = atoi(_GetItem(spawnArgs, 0, tmp));
            if (!spawn_count)
            {
                spawn_count = 1;
            }
        }
    }

    return spawn_count;
}

CSE_Abstract* CSE_ALifeObject::setAddonFlagsIsWeapon(CSE_Abstract* E, const char* spawnArgs)
{
    if (E == nullptr) {
        return E;
    }

    CSE_ALifeItemWeapon* ALIWeapon = smart_cast<CSE_ALifeItemWeapon*>(E);

    if (ALIWeapon == nullptr)
    {
        return E;
    }

    bool bScope = parseBoolParameterValue(spawnArgs, "scope");
    int scope_index = parseIntParameterValue(spawnArgs, "scope=", 0);
    float fScopeProb = parseFloatParameterValue(spawnArgs, "scope_prob=", 0.0f);
    if ( bScope && (fScopeProb > 0.0f) && (fScopeProb < 1.0f) && (randF(1.f) >= fScopeProb) ) {
        bScope = false;
    }

    bool bSilencer = parseBoolParameterValue(spawnArgs, "silencer");
    float fSilencerProb = parseFloatParameterValue(spawnArgs, "silencer_prob=", 0.0f);
    if (bSilencer && (fSilencerProb > 0.0f) && (fSilencerProb < 1.0f) && (randF(1.f) >= fSilencerProb)) {
        bSilencer = false;
    }

    bool bLauncher = parseBoolParameterValue(spawnArgs, "launcher");
    float fLauncherProb = parseFloatParameterValue(spawnArgs, "launcher_prob=", 0.0f);
    if (bLauncher && (fLauncherProb > 0.0f) && (fLauncherProb < 1.0f) && (randF(1.f) >= fLauncherProb)) {
        bLauncher = false;
    }

    if (ALIWeapon->m_scope_status == ALife::eAddonAttachable)
    {
        ALIWeapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonScope, bScope);
        ALIWeapon->cur_scope = scope_index;
    }

    if (ALIWeapon->m_silencer_status == ALife::eAddonAttachable)
    {
        ALIWeapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonSilencer, bSilencer);
    }

    if (ALIWeapon->m_grenade_launcher_status == ALife::eAddonAttachable)
    {
        ALIWeapon->m_addon_flags.set(CSE_ALifeItemWeapon::eWeaponAddonGrenadeLauncher, bLauncher);
    }

    return E;
}

void CSE_ALifeObject::SpawnLoadoutItem(const char* ItemSection, const char* SpawnArgs)
{
	WeaponSpawnOptions Options;
	string128 AmmoSection = {};
	if (const char* AmmoClasses = READ_IF_EXISTS(pSettings, r_string, ItemSection, "ammo_class", nullptr))
	{
		constexpr char AmmoTypeKey[] = "ammo_type=";
		const char* AmmoTypeArgument = SpawnArgs ? std::strstr(SpawnArgs, AmmoTypeKey) : nullptr;
		long RequestedType = 0;
		if (AmmoTypeArgument)
		{
			const char* Value = AmmoTypeArgument + sizeof(AmmoTypeKey) - 1;
			char* End = nullptr;
			RequestedType = std::strtol(Value, &End, 10);
			const char* Next = End + std::strspn(End, " \t");
			if (End == Value || (*Next && *Next != ','))
			{
				RequestedType = -1;
			}
		}

		// CWeapon::Load omits missing ammo sections when it builds its ammo type list.
		constexpr int MaxMagazineAmmoType = 15;
		const int AmmoClassCount = _GetItemCount(AmmoClasses);
		int MagazineAmmoType = 0;
		bool FoundRequestedType = false;
		for (int Index = 0; Index < AmmoClassCount && MagazineAmmoType <= MaxMagazineAmmoType; ++Index)
		{
			string128 Candidate;
			_GetItem(AmmoClasses, Index, Candidate);
			if (!pSettings->section_exist(Candidate))
			{
				continue;
			}

			FoundRequestedType = Index == RequestedType;
			if (MagazineAmmoType == 0 || FoundRequestedType)
			{
				xr_strcpy(AmmoSection, Candidate);
				Options.MagazineAmmoType = static_cast<u8>(MagazineAmmoType);
			}
			if (FoundRequestedType)
			{
				break;
			}
			++MagazineAmmoType;
		}

		if (AmmoTypeArgument && !FoundRequestedType)
		{
			Msg("! Invalid ammo_type in loadout for weapon [%s], NPC [%s]: %s", ItemSection, name(), SpawnArgs);
		}
	}

	CSE_Abstract* Item = setAddonFlagsIsWeapon(
		alife().spawn_item(ItemSection, o_Position, m_tNodeID, m_tGraphID, ID, true, Options), SpawnArgs);
	if (Item && Item->cast_item_weapon() && Options.MagazineAmmoType)
	{
		const u32 AmmoBoxCount = getCountValueToSpawn(SpawnArgs);
		for (u32 Index = 0; Index < AmmoBoxCount; ++Index)
		{
			alife().spawn_item(AmmoSection, o_Position, m_tNodeID, m_tGraphID, ID);
		}
	}
	setItemCondition(Item, parseFloatParameterValue(SpawnArgs, "cond=", 1.0f));
}

void CSE_ALifeObject::setItemCondition(CSE_Abstract* E, float condition)
{
    if (E == nullptr)
    {
        return;
    }

    if (CSE_ALifeInventoryItem* IItem = smart_cast<CSE_ALifeInventoryItem*>(E)) {
        IItem->m_fCondition = condition;
    }
}


void CSE_ALifeObject::spawn_supplies(const char* ini_string)
{
    if (!ini_string)
        return;

    if (!xr_strlen(ini_string))
        return;

#pragma warning(push)
#pragma warning(disable:4238)
    IReader temp(
        (void*)(ini_string),
        xr_strlen(ini_string)
    );

    CInifile ini(&temp,
        FS.get_path(_game_config_)->m_Path
    );
#pragma warning(pop)

    processingVanillaSpawn(ini);

    if (EngineExternal()[EEngineExternalSpawnSupplies::EnableLoadoutsSupplies]) {

        if (EngineExternal()[EEngineExternalSpawnSupplies::EnableSpawnFullRandomLoadout]) {
            processingSpawnFullRandomLoadout(ini);
            return;
        }

        if (EngineExternal()[EEngineExternalSpawnSupplies::EnableSpawnOnceRandomItemPerEachLoadouts]) {
            processingSpawnOnceRandomItemPerEachLoadouts(ini);
            return;
        }

        if (EngineExternal()[EEngineExternalSpawnSupplies::EnableSpawnOnceRandomitemByRandomLoadout]) {
            processingSpawnOnceRandomitemByRandomLoadout(ini);
            return;
        }
    }
}

xr_vector <CInifile::Sect*> m_loadouts;
void CSE_ALifeObject::parseLoadouts(CInifile& ini, xr_vector <CInifile::Sect*>& m_loadouts)
{
    m_loadouts.clear();
    CInifile::Root& sections = ini.sections();
    m_loadouts.reserve(sections.size());
    for (CInifile::Sect& sect : sections)
    {
        if (nullptr != strstr(sect.Name.c_str(), "spawn_loadout"))
            m_loadouts.push_back(&sect);
    }
}

// ������� ���� ������ ������ ����� ��������� � ������ ������� � ������� ��� � ������� supplies
void CSE_ALifeObject::processingSpawnFullRandomLoadout(CInifile& ini)
{
    parseLoadouts(ini, m_loadouts);
    const char* itemSection = "";
    const char* spawnArgs = "";

    if (m_loadouts.empty()) {
        return;
    }

    CInifile::Sect* randomLoadout = m_loadouts[::Random.randI(0, m_loadouts.size())];

    for (size_t i = 0; i < randomLoadout->Data.size(); i++) {
        itemSection = randomLoadout->Data[i].first.c_str();
        spawnArgs = randomLoadout->Data[i].second.c_str();

        if (!pSettings->section_exist(itemSection))
        {
            Msg("! ERROR missing loadout spawn section:[%s] for npc:[%s]", itemSection, name());
            continue;
        }

        float spawnItemChance = parseFloatParameterValue(spawnArgs, "prob=", 1.0f);
        if (spawnItemChance > 0.0f && spawnItemChance < 1.0f) {
            if (randF(1.f) >= spawnItemChance)
            {
                continue;
            }
        }

        SpawnLoadoutItem(itemSection, spawnArgs);
    }
}

// ������� ���� ��������� ������� ����� �������� ���������� ������� � ������ ������� � ������� ��� � ������� supplies
void CSE_ALifeObject::processingSpawnOnceRandomitemByRandomLoadout(CInifile& ini)
{
    parseLoadouts(ini, m_loadouts);
    if (m_loadouts.empty()) {
        return;
    }

    CInifile::Sect* randomLoadout = m_loadouts[::Random.randI(0, m_loadouts.size())];
    size_t randomLoadoutItemIndex = ::Random.randI(0, randomLoadout->Data.size());
    const char* itemSection = randomLoadout->Data[randomLoadoutItemIndex].first.c_str();
    const char* spawnArgs = randomLoadout->Data[randomLoadoutItemIndex].second.c_str();

    if (!pSettings->section_exist(itemSection))
    {
        Msg("! ERROR missing loadout spawn section:[%s] for npc:[%s]", itemSection, name());
        return;
    }

    SpawnLoadoutItem(itemSection, spawnArgs);
}

// ������� �� ������ ���������� �������� �� ������� ������� ��������������� � ��� � ������� � ������ 1 ����� �������
void CSE_ALifeObject::processingSpawnOnceRandomItemPerEachLoadouts(CInifile& ini)
{
    parseLoadouts(ini, m_loadouts);
    const char* itemSection = "";
    const char* spawnArgs = "";
    size_t randomLoadoutItemIndex = 0;
    size_t l_size = 0;

    if (m_loadouts.empty()) {
        return;
    }

    for (size_t il = 0; il < m_loadouts.size(); il++) {
        l_size = m_loadouts[il]->Data.size();
        if (l_size <= 0) {
            continue;
        }

        randomLoadoutItemIndex = ::Random.randI(0, l_size);
        itemSection = m_loadouts[il]->Data[randomLoadoutItemIndex].first.c_str();
        spawnArgs = m_loadouts[il]->Data[randomLoadoutItemIndex].second.c_str();


        if (pSettings->section_exist(itemSection))
        {
            SpawnLoadoutItem(itemSection, spawnArgs);
        }
    }
}

// ��������� �����
void CSE_ALifeObject::processingVanillaSpawn(CInifile& ini)
{
    const char* itemSection = "";
    const char* spawnArgs = "";

    if (ini.section_exist("spawn"))
    {
        CInifile::Sect spawnChunk = ini.r_section("spawn");

        for (size_t i = 0; i < spawnChunk.Data.size(); i++) {
            itemSection = spawnChunk.Data[i].first.c_str();
            spawnArgs = spawnChunk.Data[i].second.c_str();

            if (!pSettings->section_exist(itemSection))
            {
                Msg("! ERROR missing spawn section:[%s] for npc:[%s]", itemSection, name());
                continue;
            }

            if (pSettings->section_exist(itemSection))
            {
                float f_cond = parseFloatParameterValue(spawnArgs, "cond=", 1.0f);
                int countToSpawn = getCountValueToSpawn(spawnArgs);
                float spawnChance = parseFloatParameterValue(spawnArgs, "prob=", 1.0f);

                for (u32 i = 0; i < countToSpawn; ++i)
                {
                    if (randF(1.f) < spawnChance)
                    {
                        CSE_Abstract* CSEItem = alife().spawn_item(itemSection, o_Position, m_tNodeID, m_tGraphID, ID);
                        setAddonFlagsIsWeapon(CSEItem, spawnArgs);
                        setItemCondition(CSEItem, f_cond);
                    }
                }
            }
        }
    }
}

bool CSE_ALifeObject::keep_saved_data_anyway() const
{
    return (false);
}