#pragma once

#include "inventory_space.h"
#include <array>
#include <optional>

class CInventoryItem;
class CInventory;

enum class EInventorySortCategory : u8
{
	All = 0,
	Weapons,
	Ammo,
	Armor,
	Devices,
	Consumables,
	Artefacts,
	Attachments,
	CustomStart = 8
};

enum class EInventorySortSystem : u8
{
	Categories,
	Ordering
};

enum class EInventoryOrderMode : u8
{
	General,
	ByType,
	ByWeight,
	ByCondition,
	ByCost,
	ByImportance,
	ByNovelty,
	Count
};

struct SInventorySortInfo
{
	shared_str Id;
	shared_str Name;
	shared_str Hint;
	bool ShowText = true;
};

struct SInventorySortCategoryInfo : SInventorySortInfo
{
	xr_set<shared_str> ItemSections;
	bool IsCustom = false;
};

struct SInventoryOrderOptions
{
	bool WeightDescending = true;
	bool ConditionDescending = true;
	bool CostDescending = true;
	bool NoveltyDescending = true;
	u8 TypeCycle = 0;

	[[nodiscard]] bool* FindDirection(EInventoryOrderMode mode);
};

class CInventorySorter final
{
public:
	CInventorySorter();

	[[nodiscard]] EInventorySortSystem GetSystem() const { return System; }
	void SetSystem(EInventorySortSystem system) { System = system; }
	[[nodiscard]] const SInventoryOrderOptions& GetDefaultOptions() const { return DefaultOptions; }

	[[nodiscard]] std::optional<EInventorySortCategory> FindCategory(const shared_str& id) const;
	[[nodiscard]] std::optional<EInventoryOrderMode> FindOrderMode(const shared_str& id) const;
	[[nodiscard]] const SInventorySortCategoryInfo* GetCategoryInfo(EInventorySortCategory category) const;
	[[nodiscard]] const SInventorySortInfo& GetOrderModeInfo(EInventoryOrderMode mode) const;

	[[nodiscard]] u8 GetTypeCycleCount() const { return static_cast<u8>(Categories.size()); }
	[[nodiscard]] EInventorySortCategory GetTypeCycleCategory(u8 cycleIndex) const;

	void FilterByCategory(TIItemContainer& items, EInventorySortCategory category) const;
	void ApplyOrder(TIItemContainer& items, EInventoryOrderMode mode, const SInventoryOrderOptions& options) const;

private:
	static constexpr size_t OrderModeCount = static_cast<size_t>(EInventoryOrderMode::Count);

	EInventorySortSystem System = EInventorySortSystem::Categories;
	SInventoryOrderOptions DefaultOptions;
	xr_map<EInventorySortCategory, SInventorySortCategoryInfo> Categories;
	std::array<SInventorySortInfo, OrderModeCount> OrderModes;

	void LoadSettings();
	void LoadCategories();
	void LoadCustomCategories();
	void LoadOrderModes();

	[[nodiscard]] bool MatchesCategory(PIItem item, EInventorySortCategory category) const;
	[[nodiscard]] EInventorySortCategory GetItemCategory(PIItem item) const;
};
