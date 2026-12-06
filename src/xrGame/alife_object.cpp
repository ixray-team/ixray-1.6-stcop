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
#include "alife_object_registry.h"
#include "ai_space.h"

extern CSE_Abstract* CALifeSimulator__spawn_item_build(CALifeSimulator* self_, const char* section, const Fvector& position, u32 level_vertex_id, GameGraph::_GRAPH_ID game_vertex_id, ALife::_OBJECT_ID id_parent, const char* build, const char* attach_bone);

void CSE_ALifeObject::spawn_supplies()
{
    spawn_supplies(*m_ini_string);

    if (ai().get_alife()->objects().object(ID, true))
    {
        spawn_build();
    }
}

void CSE_ALifeObject::spawn_build(const char* build)
{
    if (!build)
    {
        build = m_spawn_build.size() ? m_spawn_build.c_str() : pSettings->read_if_exists<str_c>(s_name, "default_build", nullptr);
    }

    if (!build)
    {
        return;
    }

    if (!pSettings->section_exist(build))
    {
        Msg("! [%s] build [%s] not found", s_name.c_str(), build);
        return;
    }

    if (ID_Parent != ALife::_OBJECT_ID(-1) && smart_cast<CSE_ALifeInventoryItem*>(ai().get_alife()->objects().object(ID_Parent, true)))
    {
        return;
    }

    xr_hash_map<shared_str, ALife::_OBJECT_ID> spawned;
    for (const CInifile::Item& item : pSettings->r_section(build).Data)
    {
        const shared_str& path = item.first;
        const char* slash = strrchr(path.c_str(), '/');
        ALife::_OBJECT_ID parent = ID;
        if (slash)
        {
            const auto it = spawned.find(shared_str(xr_string(path.c_str(), slash - path.c_str()).c_str()));
            if (it == spawned.end())
            {
                Msg("! [%s] build [%s]: parent of [%s] not spawned", s_name.c_str(), build, path.c_str());
                continue;
            }
            parent = it->second;
        }

        if (CSE_Abstract* spawned_item = CALifeSimulator__spawn_item_build(ai().get_alife(), item.second.c_str(), o_Position, m_tNodeID, m_tGraphID, parent, nullptr, slash ? slash + 1 : path.c_str()))
        {
            spawned[path] = spawned_item->ID;
        }
    }
}

shared_str CSE_ALifeObject::parseStringParameterValue(const char* spawnArgs, const char* parameterName)
{
    if (spawnArgs == nullptr || !xr_strlen(spawnArgs) || !xr_strlen(parameterName)) {
        return nullptr;
    }

    for (const xr_string& arg : xr_string(spawnArgs).RemoveWhitespaces().Split(','))
    {
        const auto pair = arg.Split('=');
        if (pair.size() == 2 && pair[0] == parameterName)
        {
            return pair[1].c_str();
        }
    }

    return nullptr;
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

void CSE_ALifeObject::spawnAmmoForWeapon(const char* wpnSection, CSE_Abstract* E, int i_ammo_type, u32 countAmmoBoxesToSpawn)
{
    if (wpnSection == nullptr || !xr_strlen(wpnSection)) {
        return;
    }

    if (smart_cast<CSE_ALifeItemWeapon*>(E) != nullptr)
    {
        if (pSettings->line_exist(wpnSection, "ammo_class"))
        {
            const char* ammoSec = "";
            const char* ammo_class = pSettings->r_string(wpnSection, "ammo_class");

            for (int i = 0, n = _GetItemCount(ammo_class); i < n; ++i)
            {
                string128 tmp;
                ammoSec = _GetItem(ammo_class, i, tmp);

                if (i == i_ammo_type) 
                {
                    break;
                }
            }

            if (xr_strlen(ammoSec) && pSettings->section_exist(ammoSec))
            {
                for (u32 i = 1; i <= countAmmoBoxesToSpawn; ++i)
                {
                    alife().spawn_item(ammoSec, o_Position, m_tNodeID, m_tGraphID, ID);
                }
            }
        }
    }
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

        CSE_Abstract* CSEItem = alife().spawn_item(itemSection, o_Position, m_tNodeID, m_tGraphID, ID, true, *parseStringParameterValue(spawnArgs, "build"));
        setAddonFlagsIsWeapon(CSEItem, spawnArgs);

        spawnAmmoForWeapon(
            itemSection,
            CSEItem,
            parseIntParameterValue(spawnArgs, "ammo_type=", 0),
            getCountValueToSpawn(spawnArgs)
        );

        setItemCondition(
            CSEItem,
            parseFloatParameterValue(spawnArgs, "cond=", 1.0f)
        );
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

    CSE_Abstract* CSEItem = alife().spawn_item(itemSection, o_Position, m_tNodeID, m_tGraphID, ID, true, *parseStringParameterValue(spawnArgs, "build"));
    setAddonFlagsIsWeapon(CSEItem, spawnArgs);

    spawnAmmoForWeapon(
        itemSection,
        CSEItem,
        parseIntParameterValue(spawnArgs, "ammo_type=", 0),
        getCountValueToSpawn(spawnArgs)
    );

    setItemCondition(
        CSEItem,
        parseFloatParameterValue(spawnArgs, "cond=", 1.0f)
    );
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
            CSE_Abstract* CSEItem = alife().spawn_item(itemSection, o_Position, m_tNodeID, m_tGraphID, ID, true, *parseStringParameterValue(spawnArgs, "build"));
            setAddonFlagsIsWeapon(CSEItem, spawnArgs);

            spawnAmmoForWeapon(
                itemSection,
                CSEItem,
                parseIntParameterValue(spawnArgs, "ammo_type=", 0),
                getCountValueToSpawn(spawnArgs)
            );

            setItemCondition(
                CSEItem,
                parseFloatParameterValue(spawnArgs, "cond=", 1.0f)
            );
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
                        CSE_Abstract* CSEItem = alife().spawn_item(itemSection, o_Position, m_tNodeID, m_tGraphID, ID, true, *parseStringParameterValue(spawnArgs, "build"));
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