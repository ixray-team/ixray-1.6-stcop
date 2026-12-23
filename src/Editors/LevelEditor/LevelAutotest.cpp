#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../xrECore/Editor/EditorStress.h"
#include "Editor/Entry/Terrain/Terrain.h"
#include <array>

namespace EditorAutotest
{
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
		if (UIObjectList::IsOpen() && !ExecCommand(COMMAND_SHOW_OBJECTLIST))
		{
			return false;
		}
		if (!ExecCommand(COMMAND_SHOW_OBJECTLIST) || !UIObjectList::IsOpen())
		{
			return false;
		}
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
		CMemoryWriter Raw;
		if (!Map.SaveSteam(&Raw))
		{
			return false;
		}
		IReader Reader(Raw.pointer(), Raw.size());
		auto* Tool = Scene->GetOTool(OBJCLASS_TERRAIN);
		xr_unique_ptr<CTerrain> Terrain(static_cast<CTerrain*>(Tool->CreateObject(nullptr, "autotest_heightmap")));
		return Terrain->LoadStream(Reader) && Terrain->GetReference()->MeshCount() == 1 &&
			Terrain->GetReference()->Meshes().front()->GetFCount() == Faces;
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

	static bool Target(ObjClassID Class)
	{
		if (!ExecCommand(COMMAND_CHANGE_TARGET, Class))
		{
			return false;
		}
		LTools->OnFrame();
		return LTools->CurrentClassID() == Class && !ELog.BatchError;
	}

	static bool LoadMap(const char* Name)
	{
		string_path Path;
		FS.update_path(Path, _maps_, Name);
		Msg("[LevelTest] Loading %s", Path);
		return FS.exist(Path) && ExecCommand(COMMAND_LOAD, xr_string(Path)) &&
			Scene->ObjCount(OBJCLASS_SCENEOBJECT) > 1 && Target(OBJCLASS_SCENEOBJECT);
	}

	static bool LoadScene()
	{
		return LoadMap(FS.exist(_maps_, "zaton.level") ? "zaton.level" : "l01_escape.level");
	}

	static bool RoundTrip(CCustomObject* Object)
	{
		CMemoryWriter Data;
		Object->SaveStream(Data);
		if (!Data.size())
		{
			return false;
		}
		IReader Reader(Data.pointer(), Data.size());
		auto* Tool = Scene->GetOTool(Object->FClassID);
		xr_unique_ptr<CCustomObject> Copy(Tool->CreateObject(nullptr, "copy"));
		return Copy && Copy->LoadStream(Reader) && Copy->FClassID == Object->FClassID &&
			xr_strcmp(Copy->GetName(), Object->GetName()) == 0 &&
			Copy->GetPosition().similar(Object->GetPosition());
	}

	static CEditShape* NewShape(const char* Name, bool Box)
	{
		auto* Shape = static_cast<CEditShape*>(Scene->GetOTool(OBJCLASS_SHAPE)->CreateObject(nullptr, Name));
		if (Box)
		{
			Fmatrix Matrix;
			Matrix.identity();
			Shape->add_box(Matrix);
		}
		else
		{
			Fsphere Sphere;
			Sphere.identity();
			Shape->add_sphere(Sphere);
		}
		Scene->AppendObject(Shape, false);
		return Shape;
	}

	static bool EditHistory()
	{
		// Exercise undo on a small, disposable scene before loading the SDK level.
		if (!Target(OBJCLASS_SHAPE) || Scene->ObjCount(OBJCLASS_SHAPE))
		{
			return false;
		}
		auto* Box = NewShape("test_box", true);
		Box->SetPosition(Fvector(1.f, 2.f, 3.f));
		if (!RoundTrip(Box))
		{
			return false;
		}
		Scene->UndoSave();
		auto* Sphere = NewShape("test_sphere", false);
		Sphere->Select(true);
		if (!RoundTrip(Sphere) || !ExecCommand(COMMAND_LOCK_SEL, 1) || !Sphere->Locked() || Box->Locked() ||
			!ExecCommand(COMMAND_LOCK_UNSEL, 1) || !Box->Locked() ||
			!ExecCommand(COMMAND_LOCK_ALL, 0) || Box->Locked() || Sphere->Locked() ||
			!ExecCommand(COMMAND_HIDE_UNSEL) || Box->Visible() || !Sphere->Visible() ||
			!ExecCommand(COMMAND_HIDE_ALL, 1) || !Box->Visible() ||
			!ExecCommand(COMMAND_HIDE_SEL, 0) || Sphere->Visible() ||
			!ExecCommand(COMMAND_HIDE_ALL, 1) || !Sphere->Visible())
		{
			return false;
		}

		Scene->SelectObjects(false, OBJCLASS_SHAPE);
		Sphere->Select(true);
		if (!ExecCommand(COMMAND_DELETE_SELECTION) || Scene->ObjCount(OBJCLASS_SHAPE) != 1 || !ExecCommand(COMMAND_UNDO) ||
			Scene->ObjCount(OBJCLASS_SHAPE) != 2 || !ExecCommand(COMMAND_REDO) ||
			Scene->ObjCount(OBJCLASS_SHAPE) != 1 || !Scene->GetOTool(OBJCLASS_SHAPE)->FindObjectByName("test_box"))
		{
			return false;
		}
		// Check the on-disk fragment format as well as in-memory duplication.
		string_path File;
		FS.update_path(File, _temp_, "level_autotest_selection.tmp");
		if (FS.TryLoad(File))
		{
			return false;
		}
		Scene->SelectObjects(true, OBJCLASS_SHAPE);
		Scene->SaveSelection(OBJCLASS_SHAPE, File);
		if (!FS.TryLoad(File))
		{
			return false;
		}
		xr_scope_exit Remove([&]() { FS.file_delete(File); });
		if (!Scene->LoadSelection(File) || Scene->ObjCount(OBJCLASS_SHAPE) != 2 ||
			Scene->SelectionCount(true, OBJCLASS_SHAPE) != 1)
		{
			return false;
		}
		Scene->Reset();
		Scene->UndoClear();
		return !Scene->IsUnsaved() && !Scene->ObjCount(OBJCLASS_SHAPE);
	}

	static bool SnapList()
	{
		auto* Object = Scene->ListObj(OBJCLASS_SCENEOBJECT).front();
		if (!ExecCommand(COMMAND_CLEAR_SNAP_OBJECTS) || !ExecCommand(COMMAND_DESELECT_ALL))
		{
			return false;
		}
		Object->Select(true);
		return ExecCommand(COMMAND_SET_SNAP_OBJECTS) && Scene->FindObjectInSnapList(Object) &&
			ExecCommand(COMMAND_DESELECT_ALL) && ExecCommand(COMMAND_SELECT_SNAP_OBJECTS) && Object->Selected() &&
			ExecCommand(COMMAND_DEL_SEL_SNAP_OBJECTS) && !Scene->FindObjectInSnapList(Object) &&
			ExecCommand(COMMAND_ADD_SEL_SNAP_OBJECTS) && Scene->FindObjectInSnapList(Object) &&
			ExecCommand(COMMAND_CLEAR_SNAP_OBJECTS) && !Scene->FindObjectInSnapList(Object) &&
			ExecCommand(COMMAND_DESELECT_ALL);
	}

	static bool WayLinks()
	{
		xr_unique_ptr<CWayObject> Way(static_cast<CWayObject*>(Scene->GetOTool(OBJCLASS_WAY)->CreateObject(nullptr, "test_path")));
		auto* From = Way->AppendWayPoint();
		auto* To = Way->AppendWayPoint();
		To->MoveTo(Fvector(4.f, 5.f, 6.f));
		return From->AddDoubleLink(To) && From->RemoveLink(To) && From->AddSingleLink(To) && RoundTrip(Way.get());
	}

	static bool ToolData(ObjClassID Class, CCustomObject* First)
	{
		switch (Class)
		{
		case OBJCLASS_SCENEOBJECT:
			return static_cast<CSceneObject*>(First)->GetReference() && RoundTrip(First);
		case OBJCLASS_WAY:
			return WayLinks();
		case OBJCLASS_GROUP:
		{
			ObjectList Members;
			return static_cast<CGroupObject*>(First)->GetObjects(Members) > 0 && !Members.empty();
		}
		case OBJCLASS_SECTOR:
		{
			int Objects = 0, Meshes = 0, Faces = 0;
			static_cast<CSector*>(First)->GetCounts(&Objects, &Meshes, &Faces);
			return Objects > 0 && Meshes > 0 && Faces > 0;
		}
		case OBJCLASS_PORTAL:
			return static_cast<CPortal*>(First)->Vertices().size() >= 3;
		case OBJCLASS_PS:
			return static_cast<EParticlesObject*>(First)->GetParticles() && RoundTrip(First);
		case OBJCLASS_SPAWNPOINT:
			return First->Valid() && RoundTrip(First);
		case OBJCLASS_PUDDLES:
		case OBJCLASS_SHAPE:
			return !static_cast<CEditShape*>(First)->GetShapes().empty() && RoundTrip(First);
		case OBJCLASS_LIGHT:
		case OBJCLASS_SOUND_SRC:
		case OBJCLASS_SOUND_ENV:
		case OBJCLASS_GLOW:
		case OBJCLASS_FOG_VOL:
			return RoundTrip(First);
		default:
			return false;
		}
	}

	static bool ObjectTool(ObjClassID Class)
	{
		auto* Tool = Scene->GetOTool(Class);
		if (!Tool || !Tool->IsEditable())
		{
			return false;
		}
		// Some map parts have no instances. Create a temporary object through the real factory.
		CCustomObject* Temporary = nullptr;
		if (Tool->GetObjects().empty())
		{
			Temporary = Tool->CreateObject(nullptr, "autotest_fixture");
			if (!Temporary)
			{
				return false;
			}
			Temporary->SetPosition(Fvector(5.f, 2.f, -3.f));
			Scene->AppendObject(Temporary, false);
		}
		xr_scope_exit Remove([&]()
		{
			if (Temporary)
			{
				Scene->RemoveObject(Temporary, false, true);
				xr_delete(Temporary);
			}
		});

		auto* First = Tool->GetObjects().front();
		if (!ToolData(Class, First))
		{
			Msg("[LevelTest] Data check failed for %s", Tool->ClassName());
			return false;
		}
		const int Visible = Tool->SelectionCount(false) + Tool->SelectionCount(true);
		return Visible > 0 && ExecCommand(COMMAND_SELECT_ALL) && Tool->SelectionCount(true) == Visible &&
			ExecCommand(COMMAND_INVERT_SELECTION_ALL) && !Tool->SelectionCount(true) &&
			ExecCommand(COMMAND_DESELECT_ALL) && !First->Selected();
	}

	static bool ToolCheck(ObjClassID Class, ESceneToolBase* Tool)
	{
		if (!Target(Class))
		{
			return false;
		}
		const bool Shown = Tool->IsVisible();
		if (!ExecCommand(COMMAND_SHOW_TARGET, Class, !Shown) || Tool->IsVisible() == Shown ||
			!ExecCommand(COMMAND_SHOW_TARGET, Class, Shown) || Tool->IsVisible() != Shown)
		{
			return false;
		}
		if (Class == OBJCLASS_TERRAIN)
		{
			return Check("Level.TerrainHoles", TerrainHoles);
		}
		if (Class == OBJCLASS_DO)
		{
			return Check("Level.ClearDetails", ClearDetails);
		}
		if (Class == OBJCLASS_AIMAP || Class == OBJCLASS_WM)
		{
			if (Class == OBJCLASS_WM)
			{
				auto* Marks = static_cast<ESceneWallmarkTool*>(Tool);
				Marks->m_Flags.set(ESceneWallmarkTool::flDrawWallmark, true);
			}
			const int Total = Tool->SelectionCount(true) + Tool->SelectionCount(false);
			return Total > 0 && ExecCommand(COMMAND_DESELECT_ALL) && !Tool->SelectionCount(true) &&
				ExecCommand(COMMAND_SELECT_ALL) && Tool->SelectionCount(true) == Total &&
				ExecCommand(COMMAND_INVERT_SELECTION_ALL) && !Tool->SelectionCount(true);
		}
		return ObjectTool(Class);
	}

	static bool AllTools()
	{
		u32 Checked = 0;
		for (auto It = Scene->FirstTool(); It != Scene->LastTool(); ++It)
		{
			if (It->first == OBJCLASS_DUMMY)
			{
				continue;
			}
			auto* Tool = It->second;
			Msg("[LevelTest] Testing %s", Tool->ClassName());
			xrLogger::FlushLog();
			if (!ToolCheck(It->first, Tool) || ELog.BatchError)
			{
				Msg("[EditorAutotest] FAIL Level.Tool.%s", Tool->ClassName());
				return false;
			}
			Msg("[EditorAutotest] COVER %s", Tool->ClassName());
			++Checked;
		}
		return Checked == OBJCLASS_COUNT && Target(OBJCLASS_SCENEOBJECT);
	}
	static bool AddModel()
	{
		auto* Tool = Scene->GetOTool(OBJCLASS_SCENEOBJECT);
		auto* Object = static_cast<CSceneObject*>(Tool->CreateObject(nullptr, "test_model"));
		if (!Object->SetReference("detail\\det_list_01"))
		{
			xr_delete(Object);
			return false;
		}
		Scene->AppendObject(Object, false);
		return true;
	}

	static bool Monkey()
	{
		const u32 Seed = Option("-level_seed ", 184729);
		const u32 Steps = Option("-level_steps ", 250);
		if (!Seed || !Steps || Steps > 1000000 || !Target(OBJCLASS_SCENEOBJECT) || !AddModel() || !SnapList())
		{
			return false;
		}
		Msg("[EditorAutotest] MONKEY seed=%u steps=%u", Seed, Steps);
		CRandom Generator(Seed);
		constexpr const char* Actions[] = {"add", "delete", "select", "visible", "lock", "move", "rotate", "scale",
			"invert", "all", "stream", "axis", "action", "target", "snap", "links"};
		constexpr ETAction ToolsList[] = {etaSelect, etaMove, etaRotate, etaScale};
		constexpr auto Axes = std::array{etAxisX, etAxisY, etAxisZ, etAxisZX};
		constexpr ObjClassID Targets[] = {OBJCLASS_SCENEOBJECT, OBJCLASS_WAY, OBJCLASS_SHAPE, OBJCLASS_LIGHT, OBJCLASS_GLOW};
		auto* Tool = Scene->GetOTool(OBJCLASS_SHAPE);
		xr_vector<CEditShape*> Shapes;
		if (!Target(OBJCLASS_SHAPE))
		{
			return false;
		}
		Shapes.push_back(NewShape("initial_box", true));
		for (u32 Step = 1; Step <= Steps; ++Step)
		{
			const int Action = Generator.randI(std::size(Actions));
			const int Value = Generator.randI();
			const auto Index = Value % Shapes.size();
			auto* Shape = Shapes[Index];
			Msg("[LevelMonkey] step=%u action=%s value=%d", Step, Actions[Action], Value);
			xrLogger::FlushLog();
			switch (Action)
			{
			case 0:
			case 1:
				if (Shapes.size() == 1 || (Action == 0 && Shapes.size() < 32))
				{
					string64 Name;
					xr_sprintf(Name, "shape_%u", Step);
					Shapes.push_back(NewShape(Name, Value % 2));
				}
				else
				{
					Scene->RemoveObject(Shape, false, true);
					Shapes.erase(Shapes.begin() + Index);
					xr_delete(Shape);
				}
				break;
			case 2:
			{
				const bool Before = Shape->Selected();
				Shape->Select(-1);
				if (Shape->Selected() != (Shape->Visible() && !Before))
				{
					return false;
				}
				break;
			}
			case 3:
			{
				const bool Visible = !Shape->Visible();
				Shape->Show(Visible);
				if (Shape->Visible() != Visible)
				{
					return false;
				}
				break;
			}
			case 4:
			{
				const bool Locked = !Shape->Locked();
				Shape->Lock(Locked);
				if (Shape->Locked() != Locked)
				{
					return false;
				}
				break;
			}
			case 5:
			{
				const Fvector Position(float(Value % 100), 2.f, -4.f);
				Shape->SetPosition(Position);
				if (!Shape->GetPosition().similar(Position))
				{
					return false;
				}
				break;
			}
			case 6:
			{
				const Fvector Rotation(0.f, float(Value % 360) * PI / 180.f, 0.f);
				Shape->SetRotation(Rotation);
				if (!Shape->GetRotation().similar(Rotation))
				{
					return false;
				}
				break;
			}
			case 7:
			{
				const float Scale = 1.f + float(Value % 50) / 10.f;
				Shape->NumSetScale(Fvector(Scale, Scale, Scale));
				if (!Shape->GetScale().similar(Fvector(Scale, Scale, Scale)))
				{
					return false;
				}
				break;
			}
			case 8:
			{
				const int Before = Tool->SelectionCount(false);
				if (!ExecCommand(COMMAND_INVERT_SELECTION_ALL) || Tool->SelectionCount(true) != Before)
				{
					return false;
				}
				break;
			}
			case 9:
				if (!ExecCommand(Value % 2 ? COMMAND_SELECT_ALL : COMMAND_DESELECT_ALL) || Tool->SelectionCount(!(Value % 2)))
				{
					return false;
				}
				break;
			case 10:
				if (!RoundTrip(Shape))
				{
					return false;
				}
				break;
			case 11:
			{
				const auto Axis = Axes[Value % Axes.size()];
				if (!ExecCommand(COMMAND_CHANGE_AXIS, Axis) || LTools->GetAxis() != Axis)
				{
					return false;
				}
				break;
			}
			case 12:
			{
				const auto ActionType = ToolsList[Value % std::size(ToolsList)];
				if (!ExecCommand(COMMAND_CHANGE_ACTION, ActionType))
				{
					return false;
				}
				LTools->OnFrame();
				if (LTools->GetAction() != ActionType)
				{
					return false;
				}
				break;
			}
			case 13:
				if (!Target(Targets[Value % std::size(Targets)]) || !Target(OBJCLASS_SHAPE))
				{
					return false;
				}
				break;
			case 14:
				if (!Target(OBJCLASS_SCENEOBJECT) || !SnapList() || !Target(OBJCLASS_SHAPE))
				{
					return false;
				}
				break;
			case 15:
				if (!WayLinks())
				{
					return false;
				}
				break;
			}

			if (ELog.BatchError || Tool->GetObjects().size() != Shapes.size() || LTools->CurrentClassID() != OBJCLASS_SHAPE)
			{
				return false;
			}
			for (auto* Item : Shapes)
			{
				if (Tool->FindObjectByName(Item->GetName()) != Item || (!Item->Visible() && Item->Selected()) ||
					!_valid(Item->GetPosition()) || !_valid(Item->GetScale()) || !_valid(Item->GetRotation()))
				{
					return false;
				}
			}
		}
		ExecCommand(COMMAND_CHANGE_ACTION, etaSelect);
		Scene->Reset();
		Scene->UndoClear();
		return Target(OBJCLASS_SHAPE) && Tool->GetObjects().empty();
	}

	static bool MemoryCycle()
	{
		if (!AddModel() || !WayLinks())
		{
			return false;
		}
		auto* Shape = NewShape("cycle_box", true);
		NewShape("cycle_sphere", false);
		if (!RoundTrip(Shape) || !ExecCommand(COMMAND_SELECT_ALL) || !ExecCommand(COMMAND_DUPLICATE) ||
			Scene->ObjCount(OBJCLASS_SHAPE) != 4 || Shape->Selected() || Scene->SelectionCount(true, OBJCLASS_SHAPE) != 2)
		{
			return false;
		}
		UIObjectList::Show();
		UIObjectList::Refresh();
		const auto Selected = UIObjectList::SelectedVisibleCount();
		UIObjectList::Close();
		Scene->Reset();
		Scene->UndoClear();
		LTools->OnFrame();
		return Selected == 2 && Scene->GetUndoCount() == 0 && !Scene->ObjCount(OBJCLASS_SHAPE) &&
			!Scene->ObjCount(OBJCLASS_SCENEOBJECT) && !ELog.BatchError;
	}

	static bool MemoryGrowth()
	{
		return MeasureGrowth("Level", Option("-level_cycles ", 24), Option("-level_budget ", 16), MemoryCycle);
	}

	static bool ModifiedScene()
	{
		// CoP levels need not contain environment modifiers. Keep one live through shutdown.
		char Section[] = ENVMOD_CHOOSE_NAME;
		auto* Point = static_cast<CSpawnPoint*>(Scene->GetOTool(OBJCLASS_SPAWNPOINT)->CreateObject(Section, "test_environment"));
		Scene->AppendObject(Point, false);
		Point->OnFrame();
		Scene->Modified();
		return Scene->IsUnsaved() && Point->m_Type == ptEnvMod && Point->m_EM_Ptr;
	}

	static bool PortalFixture()
	{
		if (!LoadMap("labx8.level"))
		{
			return false;
		}
		// The stock labx8 sectors touch along a single edge. Merge them in memory
		// so every remaining boundary can be validated as a polygon.
		auto* Sectors = Scene->GetOTool(OBJCLASS_SECTOR);
		auto* Source = Sectors->FindObjectByName("sector_0031");
		auto* Destination = static_cast<CSector*>(Sectors->FindObjectByName("sector_0030"));
		if (!Source || !Destination)
		{
			return false;
		}
		PortalUtils.RemoveAllPortals();
		Scene->RemoveObject(Source, false, true);
		xr_delete(Source);
		Destination->CaptureAllUnusedMeshes();
		return RecalculatePortals();
	}

	bool Run(Mode Tests)
	{
		const bool Cop = FS.exist(_maps_, "zaton.level");
		if (Tests == Mode::Smoke)
		{
			return Check("Level.Load", LoadScene) && Check("Level.SelectAll", SelectAll);
		}
		if (!Check("Level.EditHistory", EditHistory) || !Check("Level.Monkey", Monkey) || !Check("Level.Memory", MemoryGrowth))
		{
			return false;
		}
		if (strstr(Core.Params, "-level_monkey"))
		{
			return Check("Level.ModifiedScene", ModifiedScene);
		}
		if (Cop)
		{
			if (!Check("Level.RecalculatePortals", PortalFixture))
			{
				return false;
			}
			Scene->Reset();
			Scene->UndoClear();
		}

		return Check("Level.Load", LoadScene) &&
			Check("Level.SelectAll", SelectAll) &&
			Check("Level.FindObject", FindObject) &&
			Check("Level.BatchError", BatchError) &&
			Check("Level.Progress", Progress) &&
			Check("Level.RefreshObjectList", RefreshObjectList) &&
			Check("Level.Tools", AllTools) &&
			Check("Level.ArtefactSpawn", ArtefactSpawn) &&
			(Cop || Check("Level.RecalculatePortals", RecalculatePortals)) &&
			Check("Level.ModifiedScene", ModifiedScene);
	}
}
