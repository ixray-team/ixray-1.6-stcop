#include "stdafx.h"
#include "DetailManager.h"
#include "../../xrEngine/Nature/NatureField.h"
#include "../../xrEngine/Nature/NatureWind.h"
#include "../../xrEngine/IGame_Level.h"

static_assert(sizeof(DetailSlot) == Nature::SlotBytes);

bool CDetailManager::TakeSlots()
{
	const Nature::Field& Field = Nature::Level();
	if (!dtSlots || !Field.IsOpen() || Field.SlotsWide() != dtH.size_x || Field.SlotsDeep() != dtH.size_z || Field.SlotOffsetX() != dtH.offs_x || Field.SlotOffsetZ() != dtH.offs_z)
	{
		return false;
	}

	if (OwnSlots.empty())
	{
		OwnSlots.assign(dtSlots, dtSlots + size_t(dtH.size_x) * dtH.size_z);
		dtSlots = OwnSlots.data();
	}

	return true;
}

// A level whose grass was edited shows the saved field, not its own file
void CDetailManager::LoadField()
{
	string_path Path;
	if (!g_pGameLevel || !FS.exist(Path, "$level$", "level.nature") || !Nature::Level().Open(g_pGameLevel->name()) || !TakeSlots())
	{
		return;
	}

	xr_vector<u8> Slots;
	Nature::Level().ToSlots(Slots);
	std::memcpy(OwnSlots.data(), Slots.data(), std::min(Slots.size(), OwnSlots.size() * sizeof(DetailSlot)));
}

// After the sectors: the ground is baked with the old grass's rejection of indoor sectors
void CDetailManager::LoadTables()
{
	Nature::Field& Field = Nature::Level();
	if (Device.IsEditorMode() || !dtFS || objects.empty() || !g_pGameLevel)
	{
		return;
	}

	if (!Field.IsOpen() || Field.LevelName() != g_pGameLevel->name())
	{
		if (Field.IsDirty())
		{
			Msg("! [grass] the unsaved field of %s stays open: %s has no grass tables", Field.LevelName().c_str(), g_pGameLevel->name().c_str());
			return;
		}

		CTimer Timer;
		Timer.Start();
		Field.Open(g_pGameLevel->name());
		Msg("* [grass] the nature field of %s opened in %u ms", g_pGameLevel->name().c_str(), Timer.GetElapsed_ms());
	}

	// After the field, whose grid its painted flow takes; an unsaved flow of another level stays open, as the field does
	Nature::Wind& Air = Nature::LevelWind();
	if (Air.LevelName() != g_pGameLevel->name() && !Air.IsFlowDirty())
	{
		Air.Open(g_pGameLevel->name());
	}

	if (Field.IsOpen() && Field.BlockCount())
	{
		Tables.Build(Field, objects);
	}

	if (Tables.View(GrassTable::Cells))
	{
		Wind.Build(Tables);
	}
}

void CDetailManager::Repaint(float MinX, float MinZ, float MaxX, float MaxZ)
{
	const s32 FirstX = std::max(iFloor(MinX / dm_slot_size) + dtH.offs_x, 0), LastX = std::min(iFloor(MaxX / dm_slot_size) + dtH.offs_x, s32(dtH.size_x) - 1);
	const s32 FirstZ = std::max(iFloor(MinZ / dm_slot_size) + dtH.offs_z, 0), LastZ = std::min(iFloor(MaxZ / dm_slot_size) + dtH.offs_z, s32(dtH.size_z) - 1);
	if (!TakeSlots() || FirstX > LastX || FirstZ > LastZ)
	{
		return;
	}

	const u32 Wide = u32(LastX - FirstX + 1), Deep = u32(LastZ - FirstZ + 1);
	xr_vector<DetailSlot> Fresh(size_t(Wide) * Deep);
	Nature::Level().SlotsOf(u32(FirstX), u32(FirstZ), Wide, Deep, reinterpret_cast<u8*>(Fresh.data()));

	for (u32 Row = 0; Row < Deep; ++Row)
	{
		std::copy_n(&Fresh[size_t(Row) * Wide], Wide, &OwnSlots[size_t(FirstZ + Row) * dtH.size_x + FirstX]);
	}

	// hw_Render_batch applies them: a level without details draws no grass and takes none
	if (!Device.IsEditorMode() && !objects.empty() && g_pGameLevel)
	{
		Tables.Repaint(Nature::Level(), MinX, MinZ, MaxX, MaxZ);
	}

	m_brush_rebuild_empty = true;
	RequestRebuildAround({ (MinX + MaxX) * 0.5f, 0.0f, (MinZ + MaxZ) * 0.5f }, std::hypot(MaxX - MinX, MaxZ - MinZ) * 0.5f + dm_slot_size);
}
