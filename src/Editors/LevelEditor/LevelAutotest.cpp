#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "Editor/Terrain/HeightmapUtils.h"

namespace EditorAutotest
{
	static bool LoadScene()
	{
		string_path Path;
		FS.update_path(Path, _maps_, "l01_escape.level");
		return FS.exist(Path) && ExecCommand(COMMAND_LOAD, xr_string(Path)) &&
			Scene->ObjCount(OBJCLASS_SCENEOBJECT) > 1 && LTools->CurrentClassID() == OBJCLASS_SCENEOBJECT;
	}

	static bool CheckSelection(ObjClassID Class)
	{
		if (!ExecCommand(COMMAND_CHANGE_TARGET, Class))
		{
			return false;
		}
		// Target changes are applied on the next editor frame.
		LTools->OnFrame();
		if (LTools->CurrentClassID() != Class)
		{
			return false;
		}
		auto* Tool = Scene->GetOTool(Class);
		const auto& Objects = Tool->GetObjects();
		const CCustomObject* Last = nullptr;
		int Visible = 0;
		for (auto* Object : Objects)
		{
			if (Object->Visible())
			{
				++Visible;
				Last = Object;
			}
		}

		Msg("[EditorAutotest] %s visible=%d", Tool->ClassName(), Visible);
		for (int Repeat = 0; Repeat < 25; ++Repeat)
		{
			if (!ExecCommand(COMMAND_DESELECT_ALL) || Tool->SelectionCount(true) != 0 ||
				!ExecCommand(COMMAND_SELECT_ALL) || Tool->SelectionCount(true) != Visible || Tool->LastSelected() != Last)
			{
				return false;
			}

			for (auto* Object : Objects)
			{
				if (Object->Visible() && !Object->Selected())
				{
					Msg("Missing selection: %s", Object->GetName());
					return false;
				}
			}
		}
		UIObjectList::Refresh();
		if (!Visible || UIObjectList::SelectedVisibleCount() != Visible || !ExecCommand(COMMAND_DESELECT_ALL))
		{
			return false;
		}
		UIObjectList::Refresh();
		return Tool->SelectionCount(true) == 0 && UIObjectList::SelectedVisibleCount() == 0;
	}

	static bool SelectAll()
	{
		UIObjectList::Show();
		xr_scope_exit Close([]() { UIObjectList::Close(); });
		return CheckSelection(OBJCLASS_WAY) && CheckSelection(OBJCLASS_SCENEOBJECT);
	}

	static bool FindObject()
	{
		auto* Tool = Scene->GetOTool(OBJCLASS_SCENEOBJECT);
		const auto& Objects = Tool->GetObjects();
		auto* First = Objects.front();
		auto* Last = Objects.back();
		const shared_str Saved = Last->GetName();
		xr_scope_exit Restore([&]() { Last->SetName(*Saved); });
		Last->SetName(First->GetName());
		for (int Repeat = 0; Repeat < 1000; ++Repeat)
		{
			if (Tool->FindObjectByName(First->GetName()) != First || Tool->FindObjectByName(First->GetName(), First) != Last)
			{
				return false;
			}
		}
		return !Tool->FindObjectByName("autotest_missing_object");
	}

	static bool BatchError()
	{
		// Keep the real batch error flag intact, including any unexpected errors.
		CLog Log;
		Log.BatchMode = true;
		xr_parallel_for(0, 64, [&](int Index)
		{
			Log.Msg(mtError, "[EditorAutotest] Expected error %d", Index);
		});
		return Log.BatchError.load();
	}

	static bool Progress()
	{
		xr_atomic_bool Done = false;
		xr_task_group Work;
		Work.run([&]()
		{
			for (int Repeat = 0; Repeat < 120; ++Repeat)
			{
				UI->BeginEState(esBuildLevel);
				UI->SetProgressStatus("working");
				auto* Outer = UI->ProgressStart(100, "outer");
				for (int Step = 0; Step < 100; ++Step)
				{
					Outer->Inc();
				}
				auto* Inner = UI->ProgressStart(2, "inner");
				Inner->Inc();
				UI->ProgressEnd(Inner);
				UI->ProgressEnd(Outer);
				UI->EndEState(esBuildLevel);
			}
			Done = true;
		});

		float Percent = 0.f;
		xr_string Status;
		bool Valid = true;
		do
		{
			const auto State = UI->GetEState();
			Valid &= State == esBuildLevel || State == esEditScene;
			UI->ProgressDraw();
			if (UI->GetProgress(Percent, Status))
			{
				Valid &= Percent >= 0.f && Percent <= 100.f && Status == "working";
			}
		}
		while (!Done);
		Work.wait();
		if (!Valid || UI->GetEState() != esEditScene || UI->GetProgress(Percent, Status))
		{
			return false;
		}

		auto* Shared = UI->ProgressStart(20000, "shared");
		xr_parallel_for(0, 20000, [&](int) { Shared->Inc(); });
		Valid = UI->GetProgress(Percent, Status) && Percent == 100.f;
		UI->ProgressEnd(Shared);
		return Valid && !UI->GetProgress(Percent, Status);
	}

	static bool RefreshObjectList()
	{
		UIObjectTool Form;
		const auto Count = Form.FinishRefresh();
		for (int Repeat = 0; Repeat < 4; ++Repeat)
		{
			Form.RefreshList();
			Form.RefreshList();
			if (!Count || Form.FinishRefresh() != Count)
			{
				return false;
			}
			// Construction starts another refresh. Destroy the form without polling it.
			UIObjectTool Pending;
		}
		return true;
	}

	static bool TerrainHoles()
	{
		using namespace XRay::Editor::HeightmapUtils;
		SHeightMap Map;
		Map.Width = Map.Height = 65;
		Map.Data = xr_alloc<float>(Map.Width * Map.Height);
		for (u32 Index = 0; Index < Map.Width * Map.Height; ++Index)
		{
			const u32 Column = Index % Map.Width;
			Map.Data[Index] = Column == 0 || Column == Map.Width - 1 || Index % 11 == 0 ? 0.f : 1.f;
		}

		u32 Faces = 0;
		for (u32 Row = 0; Row + 1 < Map.Height; ++Row)
		{
			for (u32 Column = 0; Column + 1 < Map.Width; ++Column)
			{
				const u32 Index = Row * Map.Width + Column;
				if (Map.Data[Index] && Map.Data[Index + 1] && Map.Data[Index + Map.Width] && Map.Data[Index + Map.Width + 1])
				{
					Faces += 2;
				}
			}
		}

		for (int Repeat = 0; Repeat < 10; ++Repeat)
		{
			CEditableObject Mesh("autotest_terrain");
			GenerateMeshByHeightmap(Map, &Mesh, 5);
			if (Mesh.MeshCount() != 1 || Mesh.Meshes().front()->GetFCount() != Faces)
			{
				return false;
			}
		}
		return true;
	}

	static bool ClearDetails()
	{
		auto* Details = smart_cast<EDetailManager*>(Scene->GetTool(OBJCLASS_DO));
		if (!Details || !Details->dtSlots || Details->objects.empty())
		{
			return false;
		}

		Device.details_task.wait();
		// Check the data observed by the reader. Waiting only after freeing
		// the slots can still make the task look finished when Clear returns.
		const auto* Slots = Details->dtSlots;
		const auto Count = Details->objects.size();
		bool SlotsKept = false;
		Device.details_task.run([&]()
		{
			std::this_thread::sleep_for(std::chrono::milliseconds(20));
			SlotsKept = Details->dtSlots == Slots;
		});
		Details->ClearSlots();
		Device.details_task.wait();
		if (!SlotsKept || Details->dtSlots)
		{
			return false;
		}

		bool ObjectsKept = false;
		Device.details_task.run([&]()
		{
			std::this_thread::sleep_for(std::chrono::milliseconds(20));
			ObjectsKept = Details->objects.size() == Count;
		});
		Details->Clear(false);
		Device.details_task.wait();
		return ObjectsKept && Details->objects.empty();
	}

	static bool ArtefactSpawn()
	{
		auto* Preferences = static_cast<CLevelPreferences*>(EPrefs);
		const bool Saved = Preferences->PIEArtSpawnPos;
		xr_scope_exit Restore([&]() { Preferences->PIEArtSpawnPos = Saved; });
		Preferences->PIEArtSpawnPos = true;

		u32 Previous = 0;
		for (int Repeat = 0; Repeat < 2; ++Repeat)
		{
			if (!Scene->BuildSpawn())
			{
				return false;
			}
			xr_unique_ptr<IReader> Spawn(Scene->LoadSpawn());
			// Chunk 2 stores the generated artefact positions.
			if (!Spawn || Spawn->find_chunk(2) < sizeof(u32))
			{
				return false;
			}
			const u32 Count = Spawn->r_u32();
			Msg("[EditorAutotest] Artefact positions=%u", Count);
			if (!Count || (Repeat && Count != Previous))
			{
				return false;
			}
			Previous = Count;
		}
		return true;
	}

	static bool RecalculatePortals()
	{
		const int Count = UISectorTool::RecalculatePortals();
		return Count > 0 && Scene->ObjCount(OBJCLASS_PORTAL) == Count &&
			UISectorTool::RecalculatePortals() == Count && Scene->ObjCount(OBJCLASS_PORTAL) == Count;
	}

	static bool ModifiedScene()
	{
		// Leave the modified scene loaded. Shutdown must release environment
		// modifiers before destroying the persistent game object.
		if (!Scene->IsUnsaved())
		{
			return false;
		}
		for (auto* Object : Scene->GetOTool(OBJCLASS_SPAWNPOINT)->GetObjects())
		{
			auto* Point = smart_cast<CSpawnPoint*>(Object);
			if (Point && Point->m_Type == ptEnvMod && Point->m_EM_Ptr)
			{
				return true;
			}
		}
		return false;
	}

	bool Run(Mode Tests)
	{
		if (!Check("Level.Load", LoadScene) || !Check("Level.SelectAll", SelectAll))
		{
			return false;
		}

		return Tests == Mode::Smoke || (
			Check("Level.FindObject", FindObject) &&
			Check("Level.BatchError", BatchError) &&
			Check("Level.Progress", Progress) &&
			Check("Level.RefreshObjectList", RefreshObjectList) &&
			Check("Level.TerrainHoles", TerrainHoles) &&
			Check("Level.ClearDetails", ClearDetails) &&
			Check("Level.ArtefactSpawn", ArtefactSpawn) &&
			Check("Level.RecalculatePortals", RecalculatePortals) &&
			Check("Level.ModifiedScene", ModifiedScene));
	}
}
