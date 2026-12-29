#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../xrECore/Editor/EditorStress.h"
#include "Editor/Entry/Terrain/Terrain.h"
#include <array>
#include "Editor/Utils/Gizmo/IM_Manipulator.h"

#include "UI/UIEditLibrary.h"
#include "../xrECore/Editor/UIEditLightAnim.h"
#include "Editor/Utils/ContentView.h"
#include "Editor/Utils/ClipMaker.h"
#include "Editor/Tools/AIMap/ESceneAIMapTools_Export.h"

extern bool ai_map_shown;

namespace EditorAutotest
{
	static bool Invoke(const char* Name, u32 Id, CCommandVar First = {}, CCommandVar Second = {})
	{
		static std::array<bool, COMMAND_LE_END> Seen = {};
		if (Id >= Seen.size() || !ExecCommand(Id, First, Second))
		{
			Msg("[LevelTest] Command failed: %s", Name);
			return false;
		}
		if (!Seen[Id])
		{
			Msg("[EditorAutotest] COMMAND %.*s", int(strcspn(Name, ",")), Name);
			Seen[Id] = true;
		}
		return true;
	}

#define LEVEL_COMMAND(...) Invoke(#__VA_ARGS__, __VA_ARGS__)

	static bool CheckSelection(ObjClassID Class)
	{
		if (!LEVEL_COMMAND(COMMAND_CHANGE_TARGET, Class))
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
			if (!LEVEL_COMMAND(COMMAND_DESELECT_ALL) || Tool->SelectionCount(true) != 0 ||
				!LEVEL_COMMAND(COMMAND_SELECT_ALL) || Tool->SelectionCount(true) != Visible || Tool->LastSelected() != Last)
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
		if (!Visible || UIObjectList::SelectedVisibleCount() != Visible || !LEVEL_COMMAND(COMMAND_DESELECT_ALL))
		{
			return false;
		}
		UIObjectList::Refresh();
		return Tool->SelectionCount(true) == 0 && UIObjectList::SelectedVisibleCount() == 0;
	}

	static bool SelectAll()
	{
		if (UIObjectList::IsOpen() && !LEVEL_COMMAND(COMMAND_SHOW_OBJECTLIST))
		{
			return false;
		}
		if (!LEVEL_COMMAND(COMMAND_SHOW_OBJECTLIST) || !UIObjectList::IsOpen())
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

			Map.PrecacheRenderData(Mesh);
			u32 PreviewFaces = 0;
			for (const auto& Chunk : Map.RenderData.Chunks)
			{
				PreviewFaces += u32(Chunk.Faces.size());
				if (!Chunk.Faces.empty() && !Chunk.BBox.is_valid())
				{
					return false;
				}
			}
			if (PreviewFaces != Faces)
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
		return Terrain->LoadHeightMap(Reader) && Terrain->GetReference()->MeshCount() == 1 &&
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
		if (!LEVEL_COMMAND(COMMAND_CHANGE_TARGET, Class))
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
		return FS.exist(Path) && LEVEL_COMMAND(COMMAND_LOAD, xr_string(Path)) &&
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
		if (!RoundTrip(Sphere) || !LEVEL_COMMAND(COMMAND_LOCK_SEL, 1) || !Sphere->Locked() || Box->Locked() ||
			!LEVEL_COMMAND(COMMAND_LOCK_UNSEL, 1) || !Box->Locked() ||
			!LEVEL_COMMAND(COMMAND_LOCK_ALL, 0) || Box->Locked() || Sphere->Locked() ||
			!LEVEL_COMMAND(COMMAND_HIDE_UNSEL) || Box->Visible() || !Sphere->Visible() ||
			!LEVEL_COMMAND(COMMAND_HIDE_ALL, 1) || !Box->Visible() ||
			!LEVEL_COMMAND(COMMAND_HIDE_SEL, 0) || Sphere->Visible() ||
			!LEVEL_COMMAND(COMMAND_HIDE_ALL, 1) || !Sphere->Visible())
		{
			return false;
		}

		Scene->SelectObjects(false, OBJCLASS_SHAPE);
		Sphere->Select(true);
		if (!LEVEL_COMMAND(COMMAND_DELETE_SELECTION) || Scene->ObjCount(OBJCLASS_SHAPE) != 1 || !LEVEL_COMMAND(COMMAND_UNDO) ||
			Scene->ObjCount(OBJCLASS_SHAPE) != 2 || !LEVEL_COMMAND(COMMAND_REDO) ||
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
		if (!LEVEL_COMMAND(COMMAND_SAVE_SELECTION, xr_string(File)) || !FS.TryLoad(File))
		{
			return false;
		}
		xr_scope_exit Remove([&]() { FS.file_delete(File); });
		if (!LEVEL_COMMAND(COMMAND_LOAD_SELECTION, xr_string(File)) || Scene->ObjCount(OBJCLASS_SHAPE) != 2 ||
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
		if (!LEVEL_COMMAND(COMMAND_CLEAR_SNAP_OBJECTS) || !LEVEL_COMMAND(COMMAND_DESELECT_ALL))
		{
			return false;
		}
		Object->Select(true);
		return LEVEL_COMMAND(COMMAND_SET_SNAP_OBJECTS) && Scene->FindObjectInSnapList(Object) &&
			LEVEL_COMMAND(COMMAND_DESELECT_ALL) && LEVEL_COMMAND(COMMAND_SELECT_SNAP_OBJECTS) && Object->Selected() &&
			LEVEL_COMMAND(COMMAND_DEL_SEL_SNAP_OBJECTS) && !Scene->FindObjectInSnapList(Object) &&
			LEVEL_COMMAND(COMMAND_ADD_SEL_SNAP_OBJECTS) && Scene->FindObjectInSnapList(Object) &&
			LEVEL_COMMAND(COMMAND_CLEAR_SNAP_OBJECTS) && !Scene->FindObjectInSnapList(Object) &&
			LEVEL_COMMAND(COMMAND_DESELECT_ALL);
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
		return Visible > 0 && LEVEL_COMMAND(COMMAND_SELECT_ALL) && Tool->SelectionCount(true) == Visible &&
			LEVEL_COMMAND(COMMAND_INVERT_SELECTION_ALL) && !Tool->SelectionCount(true) &&
			LEVEL_COMMAND(COMMAND_DESELECT_ALL) && !First->Selected();
	}

	static bool ToolCheck(ObjClassID Class, ESceneToolBase* Tool)
	{
		if (!Target(Class))
		{
			return false;
		}
		const bool Shown = Tool->IsVisible();
		if (!LEVEL_COMMAND(COMMAND_SHOW_TARGET, Class, !Shown) || Tool->IsVisible() == Shown ||
			!LEVEL_COMMAND(COMMAND_SHOW_TARGET, Class, Shown) || Tool->IsVisible() != Shown)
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
			return Total > 0 && LEVEL_COMMAND(COMMAND_DESELECT_ALL) && !Tool->SelectionCount(true) &&
				LEVEL_COMMAND(COMMAND_SELECT_ALL) && Tool->SelectionCount(true) == Total &&
				LEVEL_COMMAND(COMMAND_INVERT_SELECTION_ALL) && !Tool->SelectionCount(true);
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
				if (!LEVEL_COMMAND(COMMAND_INVERT_SELECTION_ALL) || Tool->SelectionCount(true) != Before)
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
		if (!RoundTrip(Shape) || !LEVEL_COMMAND(COMMAND_SELECT_ALL) || !LEVEL_COMMAND(COMMAND_DUPLICATE) ||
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

	static bool SceneFiles()
	{
		if (!Target(OBJCLASS_SHAPE))
		{
			return false;
		}
		UI->m_ContextRStart.set(1.f, 10.f, 2.f);
		UI->m_ContextRDir.set(0.f, -1.f, 0.f);
		auto* Tool = Scene->GetOTool(OBJCLASS_SHAPE);
		auto HasShape = [&](u8 Type)
		{
			auto* Object = static_cast<CEditShape*>(Tool->GetObjects().back());
			const auto& Shapes = Object->GetShapes();
			return Shapes.size() == 1 && Shapes.front().type == Type;
		};
		if (!LEVEL_COMMAND(COMMAND_CREATE_SHAPE_BOX) || Scene->ObjCount(OBJCLASS_SHAPE) != 1 || !HasShape(CShapeData::cfBox) ||
			!LEVEL_COMMAND(COMMAND_CREATE_SHAPE_SPHERE) || Scene->ObjCount(OBJCLASS_SHAPE) != 2 || !HasShape(CShapeData::cfSphere))
		{
			return false;
		}
		if (!LEVEL_COMMAND(COMMAND_SELECT_ALL) || !LEVEL_COMMAND(COMMAND_COPY) || !LEVEL_COMMAND(COMMAND_PASTE) ||
			Scene->ObjCount(OBJCLASS_SHAPE) != 4 || !LEVEL_COMMAND(COMMAND_CUT) || Scene->ObjCount(OBJCLASS_SHAPE) != 2 ||
			!LEVEL_COMMAND(COMMAND_PASTE) || Scene->ObjCount(OBJCLASS_SHAPE) != 4)
		{
			return false;
		}
		NewShape("rename_me", true)->Select(true);
		if (!LEVEL_COMMAND(COMMAND_MULTI_RENAME_OBJECTS, 0, 1) || Tool->FindObjectByName("rename_me"))
		{
			return false;
		}
		string_path File;
		FS.update_path(File, _temp_, "command_test.level");
		if (!LEVEL_COMMAND(COMMAND_SAVE, xr_string(File), 66) || !FS.TryLoad(File) ||
			!LEVEL_COMMAND(COMMAND_UNLOAD_LEVEL_PART, OBJCLASS_SHAPE) || Scene->ObjCount(OBJCLASS_SHAPE) ||
			!LEVEL_COMMAND(COMMAND_LOAD_LEVEL_PART, OBJCLASS_SHAPE) || Scene->ObjCount(OBJCLASS_SHAPE) != 5)
		{
			return false;
		}
		if (!LEVEL_COMMAND(COMMAND_READONLY_TARGET, OBJCLASS_SHAPE, 1) || !Tool->IsForceReadonly() ||
			!LEVEL_COMMAND(COMMAND_READONLY_TARGET, OBJCLASS_SHAPE, 0) || Tool->IsForceReadonly() ||
			!LEVEL_COMMAND(COMMAND_ENABLE_TARGET, OBJCLASS_SHAPE, 0) || Tool->IsEnabled() || Scene->ObjCount(OBJCLASS_SHAPE) ||
			!LEVEL_COMMAND(COMMAND_ENABLE_TARGET, OBJCLASS_SHAPE, 1) || !Tool->IsEnabled() || Scene->ObjCount(OBJCLASS_SHAPE) != 5)
		{
			return false;
		}
		NewShape("backup_only", false);
		return LEVEL_COMMAND(COMMAND_SAVE_BACKUP) && LEVEL_COMMAND(COMMAND_CLEAR) && !Scene->ObjCount(OBJCLASS_SHAPE) &&
			LEVEL_COMMAND(COMMAND_LOAD_FIRSTRECENT) && Scene->ObjCount(OBJCLASS_SHAPE) == 6 && Tool->FindObjectByName("backup_only") &&
			LEVEL_COMMAND(COMMAND_CLEAR);
	}

	static bool Diagnostics()
	{
		auto& Draw = Tools->m_DebugDraw;
		const Fvector A(1.f, 2.f, 3.f), B(4.f, 0.f, 0.f), C(0.f, 5.f, 0.f);
		const char* Description = "Compiler point with long description";
		Draw.AppendPoint(A, 0xff123456, false, true, Description);
		Draw.AppendLine(A, B);
		Draw.AppendWireFace(A, B, C);
		string_path File;
		FS.update_path(File, _temp_, "compiler.err");
		if (!LEVEL_COMMAND(COMMAND_EXPORT_COMPILER_ERROR, xr_string(File)) || !FS.TryLoad(File) ||
			!LEVEL_COMMAND(COMMAND_CLEAR_DEBUG_DRAW) || !Draw.m_Points.empty() || !Draw.m_Lines.empty() || !Draw.m_WireFaces.empty() ||
			!LEVEL_COMMAND(COMMAND_IMPORT_COMPILER_ERROR, xr_string(File)) || Draw.m_Points.size() != 1 ||
			Draw.m_Points.front().descr != Description || !Draw.m_Points.front().p[0].similar(A) || Draw.m_Points.front().i ||
			!Draw.m_Points.front().m || Draw.m_Points.front().c != 0xff123456 ||
			Draw.m_Lines.size() != 1 || !Draw.m_Lines.front().p[1].similar(B) ||
			Draw.m_WireFaces.size() != 1 || !Draw.m_WireFaces.front().p[2].similar(C))
		{
			return false;
		}
		FS.update_path(File, _temp_, "compiler_ai.txt");
		CMemoryWriter Log;
		Log.w_string("Vertex [1][2][3]");
		return Log.save_to(File) && LEVEL_COMMAND(COMMAND_IMPORT_AICOMPILER_ERROR, xr_string(File)) &&
			Draw.m_Lines.empty() && Draw.m_WireFaces.empty() && Draw.m_Points.size() == 1 &&
			Draw.m_Points.front().p[0].similar(A) && LEVEL_COMMAND(COMMAND_CLEAR_DEBUG_DRAW);
	}

	static bool Summary()
	{
		if (!AddModel() || !LEVEL_COMMAND(COMMAND_RELOAD_OBJECTS) || !Lib.ObjectCount() ||
			!LEVEL_COMMAND(COMMAND_COLLECT_SCENE_SUMMARY) || !LEVEL_COMMAND(COMMAND_SHOW_SCENE_SUMMARY))
		{
			return false;
		}
		auto Export = [](const char* Name, bool ExpectModel)
		{
			string_path File;
			FS.update_path(File, _temp_, Name);
			if (!LEVEL_COMMAND(COMMAND_EXPORT_SCENE_SUMMARY, xr_string(File)))
			{
				return false;
			}
			auto Data = FS.rg_open(File);
			return Data && (xr_string_view((const char*)Data->pointer(), Data->length()).find("det_list_01") != xr_string_view::npos) == ExpectModel;
		};
		return Export("full.txt", true) && LEVEL_COMMAND(COMMAND_CLEAR_SCENE_SUMMARY) && Export("empty.txt", false) &&
			LEVEL_COMMAND(COMMAND_CLEAR) && LEVEL_COMMAND(COMMAND_CLEAN_LIBRARY) && !Lib.ObjectCount();
	}

	static bool ExportLevel(const char* Name, u32 Id, const char* Output, u16 Version = 0)
	{
		// Each export gets a separate directory, so earlier commands cannot satisfy its check.
		string_path Directory;
		xr_sprintf(Directory, "test_%llu_%s", (unsigned long long)CPU::QPC(), Name);
		Scene->m_LevelOp.m_FNLevelPath = Directory;
		Msg("[LevelTest] Export %s", Name);
		xrLogger::FlushLog();
		if (!Invoke(Name, Id, 0, 1))
		{
			return false;
		}
		LUI->LoaderEvent.wait();
		string_path File;
		FS.update_path(File, _game_levels_, (xr_string(Directory) + "\\" + Output).c_str());
		auto Data = FS.rg_open(File);
		if (ELog.BatchError || !Data || !Data->length() || UI->ContainEState(esBuildLevel))
		{
			Msg("[LevelTest] Invalid export: %s", File);
			return false;
		}
		if (Version)
		{
			return Data->find_chunk(E_AIMAP_CHUNK_VERSION) && Data->r_u16() == Version;
		}
		if (Id == COMMAND_MAKE_SOM || Id == COMMAND_MAKE_HOM)
		{
			return Data->find_chunk(1) > 0;
		}
		return true;
	}

#define LEVEL_EXPORT(Id, ...) ExportLevel(#Id, Id, __VA_ARGS__)

	static bool BuildCommands()
	{
		if (!LoadMap(FS.exist(_maps_, "labx8.level") ? "labx8.level" : "l01_escape.level") || !LEVEL_COMMAND(COMMAND_VALIDATE_SCENE))
		{
			return false;
		}
		if (!LEVEL_EXPORT(COMMAND_BUILD, "build.prj") || !LEVEL_EXPORT(COMMAND_MAKE_GAME, "level.spawn") ||
			!LEVEL_EXPORT(COMMAND_MAKE_AIMAP, "build.aimap", E_AIMAP_VERSION) ||
			!LEVEL_EXPORT(COMMAND_MAKE_AIMAP_LEGACY, "build.aimap", 1))
		{
			return false;
		}
		auto* Tool = Scene->GetOTool(OBJCLASS_PUDDLES);
		auto* Puddle = Tool->CreateObject(nullptr, "test_puddle");
		Scene->AppendObject(Puddle, false);
		if (!LEVEL_EXPORT(COMMAND_MAKE_PUDDLES, "level.puddles"))
		{
			return false;
		}
		if (!AddModel())
		{
			return false;
		}
		auto* Object = static_cast<CSceneObject*>(Scene->FindObjectByName("test_model", OBJCLASS_SCENEOBJECT));
		if (!Object || !Object->GetReference())
		{
			return false;
		}
		auto* Model = Object->GetReference();
		const auto Flags = Model->m_objectFlags;
		xr_scope_exit Restore([&]() { Model->m_objectFlags = Flags; });
		Model->m_objectFlags.set(CEditableObject::eoHOM | CEditableObject::eoSoundOccluder, true);
		return LEVEL_EXPORT(COMMAND_MAKE_HOM, "level.hom") && LEVEL_EXPORT(COMMAND_MAKE_SOM, "level.som");
	}

	static bool Details()
	{
		return LEVEL_EXPORT(COMMAND_MAKE_DETAILS, "build.details");
	}

	static bool Windows()
	{
		auto* Sound = LSndLib;
		if (!Sound || !LEVEL_COMMAND(COMMAND_CREATE_SOUND_LIB) || LSndLib != Sound ||
			!LEVEL_COMMAND(COMMAND_REFRESH_SOUND_ENV_GEOMETRY) || !Sound->IsRefreshPending())
		{
			return false;
		}
		Sound->OnFrame();
		const bool Visible = ai_map_shown;
		if (Sound->IsRefreshPending() || !LEVEL_COMMAND(COMMAND_TOGGLE_AIMAP_VISIBILITY) || ai_map_shown == Visible ||
			!LEVEL_COMMAND(COMMAND_TOGGLE_AIMAP_VISIBILITY) || ai_map_shown != Visible ||
			!LEVEL_COMMAND(COMMAND_FILE_MENU) || !LUI->FileMenuRequested ||
			!LEVEL_COMMAND(COMMAND_SHOWCONTEXTMENU, OBJCLASS_SCENEOBJECT) || !LUI->ContextMenuRequested)
		{
			return false;
		}
		LUI->FileMenuRequested = false;
		LUI->ContextMenuRequested = false;
		const xr_string Name = "autotest_icon";
		EPrefs->custom_icons[Name.c_str()] = "Folder";
		xr_scope_exit Remove([&]() { EPrefs->custom_icons.erase(Name.c_str()); });
		if (!LEVEL_COMMAND(COMMAND_ICON_LOAD) || !GContentView->HasIcon(Name) ||
			!LEVEL_COMMAND(COMMAND_ICON_REMOVE, Name) || GContentView->HasIcon(Name))
		{
			return false;
		}
		MainForm->GetPropertiesForm()->Close();
		if (!LEVEL_COMMAND(COMMAND_OPTIONS) || MainForm->GetPropertiesForm()->IsClosed() ||
			!LEVEL_COMMAND(COMMAND_LIBRARY_EDITOR) || !UI->ContainEState(esEditLibrary))
		{
			return false;
		}
		UIEditLibrary::Close();
		if (UI->ContainEState(esEditLibrary) || !LEVEL_COMMAND(COMMAND_LANIM_EDITOR) || !UIEditLightAnim::IsOpen())
		{
			return false;
		}
		Scene->SelectObjects(false, OBJCLASS_SPAWNPOINT);
		for (auto* Object : Scene->GetOTool(OBJCLASS_SPAWNPOINT)->GetObjects())
		{
			auto* Point = static_cast<CSpawnPoint*>(Object);
			auto* Visual = Point->m_SpawnData.m_Visual;
			if (Visual && Visual->visual && PKinematicsAnimated(Visual->visual))
			{
				Point->Select(true);
				break;
			}
		}
		if (!LEVEL_COMMAND(COMMAND_SHOW_CLIP_EDITOR) || !g_clip_maker || g_clip_maker->IsClosed())
		{
			return false;
		}
		static_assert(std::extent_v<decltype(TClipMaker::bp_names)> == MAX_PARTS);
		for (const auto& Name : g_clip_maker->bp_names)
		{
			if (Name.empty())
			{
				return false;
			}
		}
		return LEVEL_COMMAND(COMMAND_SCENE_HIGHLIGHT_TEXTURE) && UIChooseForm::IsActive();
	}

	static bool TransformChecks()
	{
		bool Passed = true;
		auto Verify = [&](const char* Name, bool Ok)
		{
			Msg("[Transform] %s %s", Ok ? "PASS" : "FAIL", Name);
			xrLogger::FlushLog();
			Passed &= Ok;
		};
		auto Create = [](ObjClassID Id, const char* Name)
		{
			return xr_unique_ptr<CCustomObject>(Scene->GetOTool(Id)->CreateObject(nullptr, Name));
		};
		const Fvector Pos(4.f, 6.f, 8.f);
		Fvector Axis(0.f, 1.f, 0.f);
		auto Fog = Create(OBJCLASS_FOG_VOL, "test_fog");
		Fog->OnFrame();
		Fog->RotateParent(Axis, 0.5f);
		Fog->OnFrame();
		Verify("RotateParent", !Fog->FTransform.i.similar(Fidentity.i) && fsimilar(Fog->GetRotation().y, 0.5f));

		const Fvector InitialRotation(0.2f, -0.3f, 0.4f);
		Fog->SetRotation(InitialRotation);
		Fog->SetScale(Fvector(9.f, 2.f, 1.4f));
		Fog->OnFrame();
		Fvector LocalAxis(0.f, 0.f, 1.f);
		Fog->FITransformRP.transform_dir(LocalAxis);
		Fog->RotateLocal(LocalAxis, 0.5f);
		Fog->OnFrame();
		const Fmatrix LocalRotation = Fog->FTransformR;
		Fog->SetRotation(InitialRotation);
		Fog->OnFrame();
		Fvector WorldAxis(0.f, 0.f, 1.f);
		Fog->RotateParent(WorldAxis, 0.5f);
		Fog->OnFrame();
		Verify("Rotation.ConstraintDirection", Fog->FTransformR.i.similar(LocalRotation.i, EPS_L) &&
			Fog->FTransformR.j.similar(LocalRotation.j, EPS_L) && Fog->FTransformR.k.similar(LocalRotation.k, EPS_L));

		auto Source = Create(OBJCLASS_SOUND_SRC, "test_source");
		Source->OnFrame();
		Source->NumSetPosition(Pos);
		Source->OnFrame();
		Verify("Sound.Position", Source->FTransform.c.similar(Pos));

		auto Way = Create(OBJCLASS_WAY, "test_way");
		Way->OnFrame();
		Way->MoveTo(Pos, Axis);
		Way->OnFrame();
		Verify("Way.MoveTo", Way->GetPosition().similar(Pos) && Way->FTransform.c.similar(Pos));
		Way->Move(Axis);
		Way->OnFrame();
		Verify("Way.Move", Way->FTransform.c.similar(Fvector(4.f, 7.f, 8.f)));

		LTools->SetTarget(OBJCLASS_WAY, estWayModePoint);
		LTools->OnFrame();
		PropItemVec PointProperties;
		Way->FillProp("", PointProperties);
		bool Moved = false;
		for (auto* Item : PointProperties)
		{
			if (xr_strcmp(Item->Key(), "Way Point\\Transform\\Position") == 0)
			{
				Moved = Item->ApplyValue<VectorValue>(Pos);
			}
			xr_delete(Item);
		}
		Way->OnFrame();
		Verify("Way.PositionProperty", Moved && Way->FTransform.c.similar(Pos));
		LTools->SetTarget(OBJCLASS_SCENEOBJECT, estDefault);
		LTools->OnFrame();

		auto Box = Create(OBJCLASS_SHAPE, "test_child");
		static_cast<CEditShape*>(Box.get())->add_box(Fidentity);
		Box->SetScale(Fvector(0.5f, 0.5f, 0.5f));
		auto Group = Create(OBJCLASS_GROUP, "test_group");
		auto* Parent = static_cast<CGroupObject*>(Group.get());
		ObjectList Children;
		Children.push_back(Box.get());
		Parent->GroupObjects(Children);
		Parent->NumSetScale(Fvector(0.5f, 0.5f, 0.5f));
		Verify("Group.NumericScale", Box->GetScale().similar(Fvector(0.25f, 0.25f, 0.25f)));
		Box->SetScale(Fvector(1.f, 1.f, 1.f));
		Box->SetPosition(Pos);
		Parent->OnFrame();
		IM_Manipulator::ApplyScale(*Parent, Fvector(2.f, 2.f, 2.f));
		Parent->OnFrame();
		Verify("Group.GizmoScale", Box->GetScale().similar(Fvector(2.f, 2.f, 2.f)) && Box->GetPosition().similar(Fvector(8.f, 12.f, 16.f)));
		Parent->NumSetScale(Fvector(2.f, 2.f, 2.f));
		Parent->OnFrame();
		const float Radius = Box->GetPosition().distance_to(Parent->GetPosition());
		Parent->RotateParent(Axis, 0.5f);
		Parent->OnFrame();
		Verify("Group.RotationRadius", fsimilar(Radius, Box->GetPosition().distance_to(Parent->GetPosition()), EPS_L));
		Parent->RotateLocal(Axis, 0.3f);
		Parent->OnFrame();
		Verify("Group.LocalRotationRadius", fsimilar(Radius, Box->GetPosition().distance_to(Parent->GetPosition()), EPS_L));
		Parent->UngroupObjects();

		CEditableObject Model("preview_transform");
		auto Preview = Create(OBJCLASS_SCENEOBJECT, "test_preview");
		Preview->OnFrame();
		Model.t_vPosition = Pos;
		Model.t_vRotate = Fvector(0.f, 0.5f, 0.f);
		Model.t_vScale = Fvector(2.f, 2.f, 2.f);
		UIEditLibrary::SyncPreviewTransform(*Preview, Model);
		Preview->OnFrame();
		Verify("Library.Preview", Preview->FTransform.c.similar(Pos) && fsimilar(Preview->FTransform.i.magnitude(), 2.f));

		auto Land = Create(OBJCLASS_TERRAIN, "test_terrain");
		auto* Terrain = static_cast<CTerrain*>(Land.get());
		xr_vector<u16> Data(65 * 65, 65535);
		Data[0] = 32768;
		IReader Raw(Data.data(), Data.size() * sizeof(u16));
		if (!Terrain->LoadHeightMap(Raw))
		{
			return false;
		}
		Land->SetPosition(Pos);
		Land->OnFrame();
		Verify("Terrain.History", RoundTrip(Land.get()));
		Fbox Original;
		Land->GetBox(Original);
		int Height = 90;
		PropItemVec Properties;
		Terrain->FillProp("", Properties);
		bool Edited = false;
		for (auto* Item : Properties)
		{
			if (xr_strcmp(Item->Key(), "Height Map\\Multiply Y") == 0)
			{
				Edited = Item->AfterEdit<S32Value>(Height) && Item->ApplyValue<S32Value>(Height);
			}
			xr_delete(Item);
		}
		Land->OnFrame();
		Fbox Bounds;
		Fbox Expected = Terrain->GetReference()->GetBox();
		Expected.xform(Land->_Transform());
		Verify("Terrain.Bounds", Edited && Land->GetBox(Bounds) && !fsimilar(Original.max.y, Expected.max.y) &&
			Bounds.min.similar(Expected.min) && Bounds.max.similar(Expected.max));

		LTools->SetTarget(OBJCLASS_TERRAIN, estDefault);
		LTools->OnFrame();
		Land->SetLoadedState();
		Land->SetPosition(Fvector(400.f, 6.f, 8.f));
		Land->SetScale(Fvector(2.f, 1.f, 2.f));
		Land->OnFrame();
		float Distance = 500.f;
		SRayPickInfo Hit;
		Verify("Terrain.RayPick", Land->RayPick(Distance, Fvector(403.f, 150.f, 11.f), Fvector(0.f, -1.f, 0.f), &Hit) &&
			Hit.s_obj == Terrain && fsimilar(Hit.pt.y, Expected.max.y, EPS_L));
		Land->SetScale(Fvector(1.f, 1.f, 1.f));
		Land->SetPosition(Pos);
		Land->OnFrame();

		Scene->AppendObject(Land.release(), false);
		Scene->UndoSave();
		Terrain->SetPosition(Axis);
		Terrain->OnFrame();
		Scene->UndoSave();
		auto Restored = [&](const Fvector& Position)
		{
			auto* Item = Scene->GetOTool(OBJCLASS_TERRAIN)->FindObjectByName("test_terrain");
			if (!Item)
			{
				return false;
			}
			Item->OnFrame();
			Fbox BoxAfterLoad;
			return Item->FTransform.c.similar(Position) && Item->GetBox(BoxAfterLoad) &&
				fsimilar(BoxAfterLoad.max.y - Position.y, Expected.max.y - Pos.y, EPS_L);
		};
		Verify("Terrain.Undo", Scene->Undo() && Restored(Pos));
		Verify("Terrain.Redo", Scene->Redo() && Restored(Axis));
		Scene->Reset();
		Scene->UndoClear();
		return Passed;
	}

	bool Run(Mode Tests)
	{
		if (strstr(Core.Params, "-level_transforms"))
		{
			return Check("Level.EditHistory", EditHistory) && Check("Level.TerrainHoles", TerrainHoles) &&
				Check("Level.Transforms", TransformChecks);
		}
		const bool Cop = FS.exist(_maps_, "zaton.level");
		if (Tests == Mode::Smoke)
		{
			return Check("Level.Load", LoadScene) && Check("Level.SelectAll", SelectAll);
		}
		if (!Check("Level.EditHistory", EditHistory) || !Check("Level.Transforms", TransformChecks) ||
			!Check("Level.Monkey", Monkey) || !Check("Level.Memory", MemoryGrowth))
		{
			return false;
		}
		if (strstr(Core.Params, "-level_monkey"))
		{
			return Check("Level.ModifiedScene", ModifiedScene);
		}
		if (!Check("Level.Diagnostics", Diagnostics) || !Check("Level.Files", SceneFiles) ||
			!Check("Level.Summary", Summary) || !Check("Level.Build", BuildCommands))
		{
			return false;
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
			Check("Level.Details", Details) &&
			Check("Level.Tools", AllTools) &&
			Check("Level.ArtefactSpawn", ArtefactSpawn) &&
			(Cop || Check("Level.RecalculatePortals", RecalculatePortals)) &&
			Check("Level.Windows", Windows) &&
			Check("Level.ModifiedScene", ModifiedScene);
	}
}
