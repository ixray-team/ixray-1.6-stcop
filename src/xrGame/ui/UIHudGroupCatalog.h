#pragma once

#include "../../xrCore/_stl_extensions.h"
#include "../../xrCore/xrstring.h"

struct SHudGroupDesc final
{
    shared_str _shortLabel;
    shared_str _iconTexture;
    shared_str IconSvg;
    u32 Tint = 0xffffffff;
};

struct SHudSectionDesc final
{
    u32 _groupIndex = 0;
    shared_str _label;
};

struct SHudItemBadge final
{
    const SHudGroupDesc* Group = nullptr;
    shared_str Label;
};

class CUIHudGroupCatalog final
{
public:
    CUIHudGroupCatalog();
    ~CUIHudGroupCatalog();

    CUIHudGroupCatalog(const CUIHudGroupCatalog&) = delete;
    CUIHudGroupCatalog& operator=(const CUIHudGroupCatalog&) = delete;

    bool Load(const char* fileName);
    bool IsLoaded() const { return _isLoaded; }
    bool IsUsable() const { return _isLoaded || UseSettings; }

    bool Resolve(const shared_str& sectionName, SHudItemBadge& outBadge) const;
    bool FindSectionLabel(const shared_str& sectionName, shared_str& outLabel) const;

private:
    bool ResolveFromSettings(const shared_str& sectionName, SHudItemBadge& outBadge) const;
    const SHudGroupDesc* FindSettingsGroup(const char* classSection) const;

    xr_vector<SHudGroupDesc> _groups;
    xr_map<shared_str, SHudSectionDesc> _sectionToDesc;
    mutable xr_map<shared_str, SHudGroupDesc> SettingsGroups;
    bool _isLoaded = false;
    bool UseSettings = false;
};
