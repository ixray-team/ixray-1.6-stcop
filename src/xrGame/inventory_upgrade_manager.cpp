////////////////////////////////////////////////////////////////////////////
//	Module 		: inventory_upgrade_manager.cpp
//	Created 	: 19.10.2007
//	Author		: Dmitriy Iassenev, Evgeniy Sokolov
//	Description : inventory upgrade manager class implementation
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "pch_script.h"

#include "inventory_upgrade_manager.h"
#include "inventory_upgrade_base.h"
#include "inventory_upgrade.h"
#include "inventory_upgrade_root.h"
#include "inventory_upgrade_group.h"
#include "inventory_upgrade_property.h"

int g_upgrades_log = 0;

using namespace inventory::upgrade;

namespace
{
struct SelfMechanicState
{
	const Manager* Owner = nullptr;
	CInventoryItem* Item = nullptr;
};

SelfMechanicState g_SelfMechanic;
}

void Manager::SetSelfMechanic(bool Enabled)
{
	if (Enabled)
	{
		g_SelfMechanic.Owner = this;
		g_SelfMechanic.Item = nullptr;
	}
	else if (g_SelfMechanic.Owner == this)
	{
		g_SelfMechanic = {};
	}
}

bool Manager::IsSelfMechanic() const
{
	return g_SelfMechanic.Owner == this;
}

void Manager::SetSelfMechanicItem(CInventoryItem* Item)
{
	if (IsSelfMechanic())
	{
		g_SelfMechanic.Item = Item;
	}
}

bool Manager::IsSelfMechanicItem(const CInventoryItem& Item) const
{
	return IsSelfMechanic() && g_SelfMechanic.Item == &Item;
}

Manager::Manager()
{
	load_all_properties();
	load_all_inventory();
}

Manager::~Manager()
{
	SetSelfMechanic(false);
	delete_data(m_roots);
	delete_data(m_groups);
	delete_data(m_upgrades);
	delete_data(m_properties);
	m_roots.clear();
	m_groups.clear();
	m_upgrades.clear();
	m_properties.clear();
}

Root* Manager::get_root(shared_str const& root_id)
{
	Roots_type::const_iterator i = m_roots.find(root_id);
	if (i != m_roots.end())
	{
		return ((*i).second);
	}

	return (nullptr);
}

Upgrade* Manager::get_upgrade(shared_str const& upgrade_id)
{
	Upgrades_type::const_iterator i = m_upgrades.find(upgrade_id);
	if (i != m_upgrades.end())
	{
		return ((*i).second);
	}

	return (nullptr);
}

Group* Manager::get_group(shared_str const& group_id)
{
	Groups_type::const_iterator i = m_groups.find(group_id);
	if (i != m_groups.end())
	{
		return ((*i).second);
	}

	return (nullptr);
}

Property* Manager::get_property(shared_str const& property_id)
{
	Properties_type::const_iterator i = m_properties.find(property_id);
	if (i != m_properties.end())
	{
		return ((*i).second);
	}

	return (nullptr);
}

// -----------------------------------------------------------------------

Root* Manager::add_root(shared_str const& root_id)
{
	if (get_root(root_id))
	{
		VERIFY2(0, make_string<const char*>("Try add the existent upgrade_root for inventory item <%s>!", root_id.c_str()));
	}

	Root* new_root = new Root();
	m_roots.insert(std::make_pair(root_id, new_root));
	new_root->construct(root_id, *this);
	return (new_root);
}

Upgrade* Manager::add_upgrade(shared_str const& upgrade_id, Group& parent_group)
{
	if (get_upgrade(upgrade_id))
	{
		VERIFY2(0, make_string<const char*>("Try add the existent upgrade (%s), in group <%s>. Such upgrade is in group <%s> already!", upgrade_id.c_str(), parent_group.id_str(), get_upgrade(upgrade_id)->parent_group_id().c_str()));
	}

	Upgrade* new_upgrade = new Upgrade();
	m_upgrades.insert(std::make_pair(upgrade_id, new_upgrade));
	new_upgrade->construct(upgrade_id, parent_group, *this);
	return (new_upgrade);
}

Group* Manager::add_group(shared_str const& group_id, UpgradeBase& parent_upgrade)
{
	Group* new_group = get_group(group_id);
	if (!new_group)
	{
		new_group = new Group();
		m_groups.insert(std::make_pair(group_id, new_group));
		new_group->construct(group_id, parent_upgrade, *this);
		return (new_group);
	}

	new_group->add_parent_upgrade(parent_upgrade);
	return (new_group);
}

Property* Manager::add_property(shared_str const& property_id)
{
	if (get_property(property_id))
	{
		VERIFY2(0, make_string<const char*>("Try add the existent upgrade property <%s>!", property_id.c_str()));
	}

	Property* new_property = new Property();
	m_properties.insert(std::make_pair(property_id, new_property));
	new_property->construct(property_id, *this);
	return (new_property);
}

// -------------------------------------------------------------------------------------------
void Manager::load_all_inventory()
{
	CInifile::Root& sections = pSettings->sections();
	for (CInifile::Sect& section : sections)
	{
		shared_str& sect_name = section.Name;
		if (!pSettings->line_exist(sect_name, "upgrades") || !pSettings->r_string(sect_name, "upgrades"))
		{
			continue;
		}

		if (!pSettings->line_exist(sect_name, "upgrade_scheme") || !pSettings->r_string(sect_name, "upgrade_scheme"))
		{
			continue;
		}

		add_root(sect_name);
	}
}

void Manager::load_all_properties()
{
	const char* properties_section = "upgrades_properties";
	if (!pSettings->section_exist(properties_section))
		return;

	CInifile::Sect& inv_section = pSettings->r_section(properties_section);

	for (const auto& section_data : inv_section.Data)
	{
		shared_str property_id(section_data.first);
		add_property(property_id);
	}

	if (g_upgrades_log == 1)
	{
		Msg("# Upgrades properties of inventory itmes loaded.");
	}
}

//---------------------------------------------------------------------------------------

#ifdef DEBUG

void Manager::log_hierarchy()
{
	{ // roots
		Msg("# inventory upgrades roots: [%d] ", m_roots.size());
		for (const auto& root : m_roots)
		{
			Msg("   %s", root.first.c_str());
		}
	}

	{ // groups
		Msg("# inventory upgrades groups: [%d] ", m_groups.size());
		for (const auto& group : m_groups)
		{
			Msg("   %s", group.first.c_str());
		}
	}

	{ // upgrades
		Msg("# inventory upgrades: [%d] ", m_upgrades.size());
		for (const auto& upgrade : m_upgrades)
		{
			Msg("   %s", upgrade.first.c_str());
		}
	}

	{ // properties
		Msg("# inventory upgrade properties: [%d] ", m_properties.size());
		for (const auto& property : m_properties)
		{
			Msg("   %s", property.first.c_str());
		}
	}

	Msg("- ----- ----- ----- inventory upgrades hierarchy: begin ----- ----- -----");

	for (const auto& root : m_roots)
	{
		root.second->log_hierarchy("");
	}

	Msg("- ----- ----- ----- inventory upgrades hierarchy: end   ----- ----- -----");
}

void Manager::test_all_upgrades(CInventoryItem& item)
{
	Root* root_p = get_root(item.m_section_id);
	VERIFY2(root_p, make_string<const char*>("Upgrades for item <%s> (id = %d) does not exist!", item.m_section_id.c_str(), item.object_id()));
	root_p->test_all_upgrades(item);

	if (g_upgrades_log == 1)
	{
		Msg("- Checking all upgrades of item <%s> (id = %d) is successful.", root_p->id_str(), item.object_id());
	}
}

#endif // DEBUG

Upgrade* Manager::upgrade_verify(shared_str const& item_section, shared_str const& upgrade_id)
{
	Root* root_p = get_root(item_section);
	VERIFY2(root_p, make_string<const char*>("Upgrades of item <%s> don`t exist!", item_section.c_str()));

	Upgrade* upgrade_p = get_upgrade(upgrade_id);
	VERIFY2(upgrade_p, make_string<const char*>("Upgrade <%s> in item <%s> does not exist!", upgrade_id.c_str(), item_section.c_str()));

	VERIFY2(root_p->contain_upgrade(upgrade_id), make_string<const char*>("Inventory item <%s> not contain upgrade <%s> !", item_section.c_str(), upgrade_id.c_str()));

	return (upgrade_p);
}

bool Manager::make_known_upgrade(CInventoryItem& item, shared_str const& upgrade_id)
{
	return (upgrade_verify(item.m_section_id, upgrade_id)->make_known());
}

bool Manager::make_known_upgrade(const shared_str& upgrade_id)
{
	Upgrade* upgrade_p = get_upgrade(upgrade_id);
	VERIFY2(upgrade_p, make_string<const char*>("Upgrade <%s> does not exist!", upgrade_id.c_str()));

	return (upgrade_p->make_known());
}

bool Manager::is_known_upgrade(CInventoryItem& item, shared_str const& upgrade_id)
{
	return (upgrade_verify(item.m_section_id, upgrade_id)->is_known());
}

bool Manager::is_known_upgrade(shared_str const& upgrade_id)
{
	Upgrade* upgrade_p = get_upgrade(upgrade_id);
	VERIFY2(upgrade_p, make_string<const char*>("Upgrade <%s> does not exist!", upgrade_id.c_str()));

	return (upgrade_p->is_known());
}

bool Manager::upgrade_install(CInventoryItem& item, shared_str const& upgrade_id, bool loading)
{
	Upgrade* upgrade = upgrade_verify(item.m_section_id, upgrade_id);
	if (upgrade == nullptr)
	{
		return false;
	}

	UpgradeStateResult res = upgrade->can_install(item, loading);

	if (res == result_ok)
	{
		if (!loading)
		{
			item.pre_install_upgrade();
		}

		if (item.install_upgrade(upgrade->section()))
		{
			upgrade->run_effects(loading, !loading && IsSelfMechanicItem(item));
			item.add_upgrade(upgrade_id, loading);

			if (g_upgrades_log == 1)
			{
				Msg("# Upgrade <%s> of inventory item [%s] (id = %d) is installed.", upgrade_id.c_str(), item.m_section_id.c_str(), item.object_id());
			}
			return true;
		}
		else
		{
			FATAL(make_string<const char*>("! Upgrade <%s> of item [%s] (id = %d) is EMPTY or FAILED !", upgrade_id.c_str(), item.m_section_id.c_str(), item.object_id()));
		}
	}

	if (g_upgrades_log == 1)
	{
		Msg("- Upgrade <%s> of inventory item [%s] (id = %d) can`t be installed. Error = %d", upgrade_id.c_str(), item.m_section_id.c_str(), item.object_id(), res);
	}
	return false;
}

bool Manager::InstallFromScript(CInventoryItem& Item, const shared_str& UpgradeId)
{
	Upgrade* Target = get_upgrade(UpgradeId);
	if (Target == nullptr || Item.has_upgrade(UpgradeId))
	{
		return false;
	}

	// Saved upgrade that breaks these rules stops the game on next load.
	const UpgradeStateResult Rules = Target->CheckGroupRules(Item);
	if (Rules != result_ok)
	{
		Msg("! Script cannot install upgrade <%s> of inventory item [%s] (id = %d). Error = %d", UpgradeId.c_str(), Item.m_section_id.c_str(), Item.object_id(), Rules);
		return false;
	}

	Item.pre_install_upgrade();

	// Scripts install upgrades without payment and mechanic conditions, same as loading does.
	if (!upgrade_install(Item, UpgradeId, true))
	{
		return false;
	}

	Item.SendUpgradeToServer(UpgradeId);
	return true;
}

void Manager::init_install(CInventoryItem& item)
{
	if (!get_root(item.m_section_id))
	{
		return;
	}

#ifdef DEBUG
	test_all_upgrades(item);
#endif // DEBUG

	if (pSettings->line_exist(item.m_section_id, "installed_upgrades"))
	{
		// installed_upgrades by default
		const char* installed_upgrades_str = pSettings->r_string(item.m_section_id, "installed_upgrades");
		if (installed_upgrades_str)
		{
			string512 temp = {};

			int n = _GetItemCount(installed_upgrades_str);
			for (int i = 0; i < n; ++i)
			{
				_GetItem(installed_upgrades_str, i, temp, sizeof(temp));
				upgrade_install(item, temp, true);
			}
		}
	}
}

const char* Manager::get_item_scheme(CInventoryItem& item)
{
	Root* root_p = get_root(item.m_section_id);
	if (!root_p)
	{
		return nullptr;
	}

	return root_p->scheme();
}

const char* Manager::get_upgrade_by_index(CInventoryItem& item, Ivector2 const& index)
{
	Upgrade* upgrade = nullptr;

	Root* root_p = get_root(item.m_section_id);
	if (root_p)
	{
		upgrade = root_p->get_upgrade_by_index(index);
		if (upgrade)
		{
			return upgrade->id_str();
		}
	}

	R_ASSERT2(upgrade, make_string<const char*>("! Upgrade with index <%d,%d> in inventory item [%s] does not exist!", index.x, index.y, item.m_section_id.c_str()));
	return nullptr;
}

// -------------------------------------------------------------------------------------------------

bool Manager::compute_range(const char* parameter, float& low, float& high)
{
	low = flt_max;
	high = flt_min;

	for (const auto& root : m_roots)
	{
		compute_range_section(root.second->id_str(), parameter, low, high);
	}

	for (const auto& upgrade : m_upgrades)
	{
		compute_range_section(upgrade.second->section(), parameter, low, high);
	}

	return (low != flt_max) && (high != flt_min);
}

void Manager::compute_range_section(const char* section, const char* parameter, float& low, float& high)
{
	if (!pSettings->line_exist(section, parameter) || !*pSettings->r_string(section, parameter))
	{
		return;
	}

	float cur = pSettings->r_float(section, parameter);
	if (cur < low)
	{
		low = cur;
	}

	if (cur > high)
	{
		high = cur;
	}
}

// -----------------------------------------------------------------------------

void Manager::highlight_hierarchy(CInventoryItem& item, shared_str const& upgrade_id)
{
	Root* root_p = get_root(item.m_section_id);
	if (root_p)
	{
		root_p->highlight_hierarchy(upgrade_id, item.m_legacy_upgrade_mode);
	}
}

void Manager::reset_highlight(CInventoryItem& item)
{
	Root* root_p = get_root(item.m_section_id);
	if (root_p)
	{
		root_p->reset_highlight();
		return;
	}
}

void Manager::RefreshTranslations()
{
	for (const auto& upgrade : m_upgrades)
	{
		upgrade.second->RefreshTranslations();
	}

}