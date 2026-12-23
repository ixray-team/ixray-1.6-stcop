#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../xrEProps/UIBoneView.h"
#include "../../xrEngine/Envelope.h"
#include "Platform/Windows/ProcessMetrics.h"
#include <array>
#include <charconv>

extern ECORE_API bool g_force16BitTransformQuant;
extern ECORE_API bool g_force32BitTransformQuant;

namespace EditorAutotest
{
	constexpr const char* Model = "fixture\\static.object";
	constexpr const char* Detail = "detail\\det_list_01.object";
	constexpr const char* Rig = "fixture\\rig.object";

	static xr_string Path(const char* Root, const char* Name)
	{
		string_path Result;
		FS.update_path(Result, Root, Name);
		return Result;
	}

	static bool Written(const xr_string& File)
	{
		FS.TryLoad(File);
		return FS.exist(File.c_str()) && FS.file_length(File.c_str()) > 0;
	}

	static bool Command(u32 Id, CCommandVar First = {}, CCommandVar Second = {})
	{
		const auto& Commands = GetEditorCommands();
		if (Id >= Commands.size() || !Commands[Id] || !ExecCommand(Id, First, Second) || ELog.BatchError)
		{
			Msg("[ActorTest] Failed command %u", Id);
			return false;
		}
		Msg("[EditorAutotest] %s %s", Id == COMMAND_SHOW_CLIPMAKER ? "STUB" : "COVER", Commands[Id]->Name());
		return true;
	}

	static bool ValidModel()
	{
		auto* Object = ATools->CurrentObject();
		return Object && Object->MeshCount() > 0 && Object->GetVertexCount() > 0 &&
			Object->GetFaceCount() > 0 && Object->SurfaceCount() > 0;
	}

	static bool Load(const char* File)
	{
		const xr_string Name = Path(_objects_, File);
		return FS.exist(Name.c_str()) && Command(COMMAND_LOAD, Name) && ValidModel();
	}

	static bool LoadModel()
	{
		return Load(FS.exist(Path(_objects_, Model).c_str()) ? Model : Detail);
	}

	static bool FileHistory()
	{
		const auto File = Path(_objects_, "edited.object");
		const auto Backup = Path(_objects_, (xr_string(Core.UserName) + "_backup.object").c_str());
		const int Faces = ATools->CurrentObject()->GetFaceCount();
		const int Vertices = ATools->CurrentObject()->GetVertexCount();
		const auto Original = ATools->CurrentObject()->GetClassScript();
		ATools->CurrentObject()->GetClassScript() = "actor_autotest";
		ATools->Modified();
		ATools->UndoSave();
		if (!Command(COMMAND_UNDO) || !ValidModel() || ATools->CurrentObject()->GetClassScript() != Original ||
			!Command(COMMAND_REDO) || !ValidModel() || ATools->CurrentObject()->GetClassScript() != "actor_autotest")
		{
			return false;
		}
		if (!Command(COMMAND_SAVE, File, 1) || !Written(File) || !Command(COMMAND_SAVE) || ATools->IsModified() ||
			!Command(COMMAND_SAVE_BACKUP) || !Written(Backup) || !Command(COMMAND_CLEAR) || ATools->CurrentObject() ||
			!Command(COMMAND_LOAD_FIRSTRECENT) || !ValidModel())
		{
			return false;
		}
		auto* Object = ATools->CurrentObject();
		return Faces == Object->GetFaceCount() && Vertices == Object->GetVertexCount() &&
			Object->GetClassScript() == "actor_autotest";
	}

	static bool Import()
	{
		const auto Output = Path(_objects_, "imported.object");
		return Command(COMMAND_IMPORT, Path(_import_, "fixture.object"), Output) &&
			Written(Output) && Load("imported.object") && ATools->CurrentObject()->IsDynamic();
	}

	static bool Export(u32 Id, const char* Name)
	{
		const auto File = Path(_import_, Name);
		return Command(Id, File) && Written(File);
	}

	static bool StaticExports()
	{
		return Load(Detail) && Export(COMMAND_EXPORT_OBJ, "model.obj") &&
			Export(COMMAND_EXPORT_CPP, "model.cpp") && Export(COMMAND_EXPORT_DM, "model.dm");
	}

	static bool MakeDynamic()
	{
		if (!Load(Model) || ATools->CurrentObject()->IsSkeleton())
		{
			return false;
		}
		MainForm->GetLeftBarForm()->MakeDynamic();
		auto* Object = ATools->CurrentObject();
		return Object->IsDynamic() && Object->BoneCount() == 1 && Object->VerifyBoneParts() &&
			Command(COMMAND_SAVE, Path(_objects_, "dynamic.object")) && Load("dynamic.object") &&
			ATools->CurrentObject()->BoneCount() == 1 && ATools->CurrentObject()->VerifyBoneParts();
	}

	static bool Preview()
	{
		auto& Preview = ATools->m_PreviewObject;
		if (!Command(COMMAND_SELECT_PREVIEW_OBJ, xr_string("detail\\det_list_01")) || !Preview.m_pObject ||
			!Command(COMMAND_PREVIEW_OBJ_PREF) || !Preview.HasPreferences())
		{
			return false;
		}
		Preview.Update();
		return Command(COMMAND_SELECT_PREVIEW_OBJ, 1) && !Preview.m_pObject;
	}

	static bool Thumbnail()
	{
		if (!Load(Model) || !Command(COMMAND_MAKE_THUMBNAIL))
		{
			return false;
		}
		ATools->OnFrame();
		return Written(Path(_objects_, "fixture\\static.thm"));
	}

	static bool GenerateLOD()
	{
		for (bool High : {false, true})
		{
			if (!Load(High ? Detail : Model))
			{
				return false;
			}
			auto* Object = ATools->CurrentObject();
			Object->m_objectFlags.set(CEditableObject::eoDynamic, false);
			Object->m_objectFlags.set(CEditableObject::eoMultipleUsage, true);
			Object->m_objectFlags.set(CEditableObject::eoUsingLOD, true);
			if (Object->Version() != FS.get_file_age(Path(_objects_, High ? Detail : Model).c_str()))
			{
				return false;
			}
			ATools->RealGenerateLOD(High);
			const xr_string Base = Path(_textures_, High ? "lod\\lod_detail_det_list_01" : "lod\\lod_fixture_static");
			if (!Object->m_objectFlags.is(CEditableObject::eoUsingLOD) || !Written(Base + ".tga") || !Written(Base + "_nm.tga"))
			{
				return false;
			}
		}
		return true;
	}

	static bool CreateMotion()
	{
		if (!Load(Rig))
		{
			return false;
		}
		auto* Object = ATools->CurrentObject();
		if (!Object->IsSkeleton() || !Object->VerifyBoneParts())
		{
			return false;
		}
		Object->m_objectFlags.set(CEditableObject::eoDynamic, true);
		Object->m_objectFlags.set(CEditableObject::eoProgressive, false);
		CSMotion Motion;
		Motion.SetName("test_move");
		Motion.SetParam(0, 30, 30.f);
		for (auto* Bone : Object->Bones())
		{
			Motion.add_empty_motion(Bone->Name());
			auto& Track = Motion.BoneMotions().back();
			Track.m_Flags.zero();
			const auto& T = Bone->_RestOffset();
			const auto& R = Bone->_RestRotate();
			const float Pose[] = {T.x, T.y, T.z, R.y, R.x, R.z};
			for (int Channel = 0; Channel < ctMaxChannel; ++Channel)
			{
				auto* Curve = Track.envs[Channel];
				Curve->InsertKey(0.f, Pose[Channel]);
				Curve->InsertKey(1.f, Pose[Channel] + (Channel == ctPositionX ? 0.25f : 0.f));
			}
		}
		const auto File = Path(_import_, "test_move.skl");
		Motion.SaveMotion(File.c_str());
		if (!Written(File) || !ATools->AppendMotion(File.c_str()) || Object->SMotionCount() != 1)
		{
			return false;
		}
		ATools->UpdateProperties(true);
		return ATools->FindMotion("test_move") && Object->CheckBoneCompliance(ATools->FindMotion("test_move"));
	}

	static bool Properties()
	{
		auto* Object = ATools->CurrentObject();
		for (auto Prefix : {OBJECT_PREFIX, SURFACES_PREFIX, BONES_PREFIX, MOTIONS_PREFIX})
		{
			if (!Command(COMMAND_CHANGE_TARGET, xr_string(Prefix)))
			{
				return false;
			}
			bool Selected = false;
			for (auto* Item : ATools->m_ObjectItems->GetItems())
			{
				if (xr_string_view(Item->Key()).starts_with(Prefix) && (xr_string_view(Prefix) == OBJECT_PREFIX || xr_strlen(Item->Key()) > xr_strlen(Prefix)))
				{
					ATools->m_ObjectItems->SelectItem(Item->Key(), true);
					Selected = !ATools->m_Props->Empty();
					break;
				}
			}
			if (!Selected)
			{
				Msg("Missing properties: %s", Prefix);
				return false;
			}
		}
		return Object->GetActiveSMotion() && Object->GetActiveSMotion() == ATools->GetCurrentMotion();
	}

	static bool MotionTools()
	{
		auto* Object = ATools->CurrentObject();
		ATools->SetCurrentMotion("test_move", 0);
		ATools->PlayMotion();
		if (!Object->m_SMParam.bPlay || Object->m_SMParam.max_t <= 0.f)
		{
			return false;
		}
		ATools->PauseMotion();
		if (Object->m_SMParam.bPlay)
		{
			return false;
		}
		ATools->StopMotion();
		if (Object->m_SMParam.bPlay || Object->m_SMParam.t_current != Object->m_SMParam.min_t)
		{
			return false;
		}

		ATools->AddMarksChannel(true);
		ATools->AddMarksChannel(false);
		auto* Motion = ATools->GetCurrentMotion();
		if (!Motion || Motion->marks.size() != 4)
		{
			return false;
		}

		for (int Channel = 0; Channel < 4; ++Channel)
		{
			auto& Intervals = Motion->marks[Channel].intervals;
			Object->m_SMParam.t_current = 0.25f;
			MainForm->GetKeyForm()->SetMark(Channel, 1);
			Object->m_SMParam.t_current = 0.75f;
			MainForm->GetKeyForm()->SetMark(Channel, 2);
			if (Intervals.size() != 1 || Intervals.front().first != 0.25f || Intervals.front().second != 0.75f)
			{
				return false;
			}
			Object->m_SMParam.t_current = 0.5f;
			MainForm->GetKeyForm()->SetMark(Channel, 3);
			if (!Intervals.empty())
			{
				return false;
			}
		}
		ATools->RemoveMarksChannel(false);
		if (Motion->marks.size() != 2)
		{
			return false;
		}
		ATools->RemoveMarksChannel(true);
		ATools->WorldMotionRotate(Fvector(0.f, 0.1f, 0.f));
		const shared_str BoneName = Object->Bones().front()->Name();
		Motion->notify.NotifyTracks[BoneName].emplace_back().Notifies[0.5f].ExternalRef = "test_event";
		const auto File = Path(_import_, "motions.skls");
		if (!Motion->marks.empty() || !Command(COMMAND_OPTIMIZE_MOTIONS) || !ATools->SaveMotions(File.c_str(), false) || !Written(File))
		{
			return false;
		}
		ATools->SetCurrentMotion("", 0);
		Object->SetActiveSMotion(nullptr);
		if (!ATools->RenameMotion("test_move", "renamed") || !ATools->FindMotion("renamed") ||
			!ATools->RemoveMotion("renamed") || Object->SMotionCount() || !ATools->AppendMotion(File.c_str()))
		{
			return false;
		}
		ATools->UpdateProperties(true);
		if (Object->SMotionCount() != 1 || !ATools->FindMotion("test_move") ||
			!Command(COMMAND_SAVE, Path(_objects_, "animated.object")) || !Load("animated.object"))
		{
			return false;
		}
		Motion = ATools->FindMotion("test_move");
		if (!Motion || !Motion->notify.NotifyTracks.contains(BoneName))
		{
			return false;
		}
		const auto& Tracks = Motion->notify.NotifyTracks.at(BoneName);
		return Tracks.size() == 1 && Tracks.front().Notifies.contains(0.5f) &&
			Tracks.front().Notifies.at(0.5f).ExternalRef == "test_event";
	}

	static bool Bones()
	{
		auto* Object = ATools->CurrentObject();
		Object->SelectBones(true);
		BoneVec Selected;
		if (Object->GetSelectedBones(Selected) != Object->BoneCount() || !Command(COMMAND_ZOOM_EXTENTS, 1))
		{
			return false;
		}
		Object->SelectBones(false);
		Selected.clear();
		if (Object->GetSelectedBones(Selected) || !Object->VerifyBoneParts())
		{
			return false;
		}
		CMemoryWriter Data;
		Object->SaveBoneData(Data);
		IReader Reader(Data.pointer(), Data.size());
		const auto Parts = Object->BonePartCount();
		if (!Object->LoadBoneData(Reader) || Object->BonePartCount() != Parts || !Object->VerifyBoneParts())
		{
			return false;
		}

		ATools->BoneView->FillBones(Object->Bones());
		ATools->BoneView->Show(true);
		MainForm->Frame();
		ATools->BoneView->Show(false);
		return true;
	}

	static bool BoneParts()
	{
		auto* Object = ATools->CurrentObject();
		const auto File = Path(_import_, "parts.ltx");
		UIBoneForm Form(*Object);
		Form.ToDefault();
		Form.SaveTo(File);
		if (!Written(File))
		{
			return false;
		}
		Object->BoneParts().clear();
		UIBoneForm Restored(*Object);
		Restored.LoadFrom(File);
		return Restored.Apply() && Object->BonePartCount() == 1 && Object->VerifyBoneParts() &&
			Object->BoneParts().front().alias == "default" && Command(COMMAND_SAVE);
	}

	static bool Transform()
	{
		auto* Object = ATools->CurrentObject();
		const auto Position = Object->a_vPosition;
		const auto Rotation = Object->a_vRotate;
		const auto Scale = Object->t_vScale;
		Object->a_vPosition.set(1.f, -2.f, 3.f);
		Object->a_vRotate.set(0.f, PI_DIV_2, 0.f);
		Object->t_vScale.set(2.f, 3.f, 4.f);
		ATools->OnFrame();
		Fmatrix Matrix;
		const bool Valid = ATools->GetSelectionPosition(Matrix) && Matrix.c.similar(Object->a_vPosition) &&
			fsimilar(Matrix.i.magnitude(), 2.f) && fsimilar(Matrix.j.magnitude(), 3.f) &&
			fsimilar(Matrix.k.magnitude(), 4.f) && fis_zero(Matrix.i.x, EPS_L);
		if (!Valid)
		{
			Msg("[ActorTest] matrix pos=%f,%f,%f scale=%f,%f,%f rotation=%f", Matrix.c.x, Matrix.c.y, Matrix.c.z,
				Matrix.i.magnitude(), Matrix.j.magnitude(), Matrix.k.magnitude(), Matrix.i.x);
		}
		Object->a_vPosition = Position;
		Object->a_vRotate = Rotation;
		Object->t_vScale = Scale;
		ATools->OnFrame();
		return Valid;
	}

	static bool Viewport()
	{
		for (const auto Action : {etaMove, etaRotate, etaScale, etaSelect})
		{
			if (!Command(COMMAND_CHANGE_ACTION, Action) || ATools->GetAction() != Action)
			{
				return false;
			}
		}
		for (const auto Axis : {etAxisX, etAxisY, etAxisZ, etAxisZX})
		{
			if (!Command(COMMAND_CHANGE_AXIS, Axis) || ATools->GetAxis() != Axis)
			{
				return false;
			}
		}
		return Command(COMMAND_ZOOM_EXTENTS) && Transform();
	}

	static bool Physics()
	{
		ATools->PhysicsSimulate();
		if (!ATools->IsPhysics())
		{
			return false;
		}
		ATools->OnFrame();
		ATools->PhysicsStopSimulate();
		return !ATools->IsPhysics();
	}

	static bool EnginePreview()
	{
		if (!Command(COMMAND_MAKE_PREVIEW) || !ATools->IsVisualPresent())
		{
			return false;
		}
		auto* Bar = MainForm->GetLeftBarForm();
		Bar->SetRenderMode(true);
		ATools->SetCurrentMotion("test_move", 0);
		ATools->PlayMotion();
		const bool Animated = ATools->IsEngineMode() && ATools->m_RenderObject.m_pBlend;
		ATools->PauseMotion();
		ATools->StopMotion();
		Bar->SetRenderMode(false);
		return Animated && !ATools->IsEngineMode();
	}

	static bool AnimatedExports()
	{
		auto* Bar = MainForm->GetLeftBarForm();
		const auto Smooth = EPrefs->SmoothGroup;
		const auto Bits = g_force32BitTransformQuant ? UILeftBarForm::e32bit : g_force16BitTransformQuant ? UILeftBarForm::e16bit : UILeftBarForm::e8bit;
		xr_scope_exit Restore([&]()
		{
			Bar->SetAnim(Bits);
			Bar->SetSmooth(Smooth);
		});
		for (auto Group : {ESmoothGroup::Edges, ESmoothGroup::Normals, ESmoothGroup::Other})
		{
			Bar->SetSmooth(Group);
			if (EPrefs->SmoothGroup != Group)
			{
				return false;
			}
		}
		for (auto Format : {UILeftBarForm::e8bit, UILeftBarForm::e16bit, UILeftBarForm::e32bit})
		{
			Bar->SetAnim(Format);
			if (g_force16BitTransformQuant != (Format == UILeftBarForm::e16bit) ||
				g_force32BitTransformQuant != (Format == UILeftBarForm::e32bit) ||
				!Export(COMMAND_EXPORT_OMF, Format == UILeftBarForm::e8bit ? "anim8.omf" : Format == UILeftBarForm::e16bit ? "anim16.omf" : "anim32.omf"))
			{
				return false;
			}
		}
		return Export(COMMAND_EXPORT_OGF, "animated.ogf");
	}

	static bool BatchConvert()
	{
		return Command(COMMAND_BATCH_CONVERT, Path(_import_, "actor_autotest.ltx")) &&
			Written(Path(_game_meshes_, "batch_static.ogf")) && Written(Path(_game_meshes_, "batch_motion.omf"));
	}

	static bool ClipMaker()
	{
		// The registered command currently has an empty handler.
		return Command(COMMAND_SHOW_CLIPMAKER);
	}
	static u32 Option(const char* Name, u32 Default)
	{
		const xr_string_view Args(Core.Params);
		const auto Index = Args.find(Name);
		if (Index == xr_string_view::npos)
		{
			return Default;
		}
		const auto Value = Args.substr(Index + xr_strlen(Name));
		u32 Result = 0;
		const auto Parsed = std::from_chars(Value.data(), Value.data() + Value.size(), Result);
		return Parsed.ec == std::errc() ? Result : 0;
	}

	static bool Monkey()
	{
		const u32 Seed = Option("-actor_seed ", 184729);
		const u32 Steps = Option("-actor_steps ", 250);
		if (!Seed || !Steps || Steps > 1000000 || !Load("animated.object"))
		{
			return false;
		}
		Msg("[EditorAutotest] MONKEY seed=%u steps=%u", Seed, Steps);
		CRandom Generator(Seed);
		constexpr const char* Actions[] = {"load", "clear-recent", "properties", "zoom", "action", "axis", "undo-redo", "bones", "playback", "transform", "physics", "preview"};
		constexpr const char* Models[] = {Detail, Model, "animated.object"};
		constexpr auto ToolsList = std::array{etaSelect, etaMove, etaRotate, etaScale};
		constexpr auto Axes = std::array{etAxisX, etAxisY, etAxisZ, etAxisZX};
		const auto Scratch = Path(_objects_, "monkey.object");
		for (u32 Step = 1; Step <= Steps; ++Step)
		{
			const int Action = Generator.randI(std::size(Actions));
			const int Value = Generator.randI();
			Msg("[ActorMonkey] step=%u action=%s value=%d", Step, Actions[Action], Value);
			xrLogger::FlushLog();
			auto* Object = ATools->CurrentObject();
			const int Faces = Object->GetFaceCount();
			switch (Action)
			{
			case 0:
				if (!ExecCommand(COMMAND_LOAD, Path(_objects_, Models[Value % std::size(Models)])))
				{
					return false;
				}
				break;
			case 1:
				if (!ExecCommand(COMMAND_CLEAR) || ATools->CurrentObject() || !ExecCommand(COMMAND_LOAD_FIRSTRECENT) ||
					!ValidModel() || ATools->CurrentObject()->GetFaceCount() != Faces)
				{
					return false;
				}
				break;
			case 2:
				ATools->UpdateProperties(true);
				if (ATools->m_ObjectItems->GetItems().empty())
				{
					return false;
				}
				break;
			case 3:
				if (!ExecCommand(COMMAND_ZOOM_EXTENTS, Value % 2))
				{
					return false;
				}
				break;
			case 4:
			{
				const auto Tool = ToolsList[Value % ToolsList.size()];
				if (!ExecCommand(COMMAND_CHANGE_ACTION, Tool) || ATools->GetAction() != Tool)
				{
					return false;
				}
				break;
			}
			case 5:
			{
				const auto Axis = Axes[Value % Axes.size()];
				if (!ExecCommand(COMMAND_CHANGE_AXIS, Axis) || ATools->GetAxis() != Axis)
				{
					return false;
				}
				break;
			}
			case 6:
			{
				const auto Script = Object->GetClassScript();
				const auto Edit = Script == "monkey" ? "edited" : "monkey";
				Object->GetClassScript() = Edit;
				ATools->Modified();
				ATools->UndoSave();
				if (!ExecCommand(COMMAND_UNDO) || !ValidModel() || ATools->CurrentObject()->GetClassScript() != Script ||
					!ExecCommand(COMMAND_REDO) || !ValidModel() || ATools->CurrentObject()->GetClassScript() != Edit ||
					!ExecCommand(COMMAND_SAVE, Scratch))
				{
					return false;
				}
				break;
			}
			case 7:
				if (Object->IsSkeleton())
				{
					Object->SelectBones(Value % 2);
					BoneVec Selected;
					if (Object->GetSelectedBones(Selected) != (Value % 2 ? Object->BoneCount() : 0))
					{
						return false;
					}
				}
				else if (!ExecCommand(COMMAND_LOAD, Path(_objects_, "animated.object")))
				{
					return false;
				}
				break;
			case 8:
				if (Object->SMotionCount())
				{
					ATools->SetCurrentMotion("test_move", 0);
					ATools->PlayMotion();
					if (!ATools->GetCurrentMotion() || !Object->m_SMParam.bPlay)
					{
						return false;
					}
					ATools->StopMotion();
				}
				else if (!ExecCommand(COMMAND_CHANGE_TARGET, xr_string(OBJECT_PREFIX)))
				{
					return false;
				}
				break;
			case 9:
				if (!Transform())
				{
					return false;
				}
				break;
			case 10:
				if (!Object->IsSkeleton() && !ExecCommand(COMMAND_LOAD, Path(_objects_, "animated.object")))
				{
					return false;
				}
				if (!Physics())
				{
					return false;
				}
				break;
			case 11:
				if (!ExecCommand(COMMAND_SELECT_PREVIEW_OBJ, xr_string("detail\\det_list_01")) || !ATools->m_PreviewObject.m_pObject)
				{
					return false;
				}
				ATools->OnFrame();
				if (!ExecCommand(COMMAND_SELECT_PREVIEW_OBJ, 1) || ATools->m_PreviewObject.m_pObject)
				{
					return false;
				}
				break;
			}
			ATools->OnFrame();
			if (ELog.BatchError || !ValidModel() || ATools->IsModified())
			{
				return false;
			}
		}
		return true;
	}

	static bool MemoryCycle()
	{
		if (!ExecCommand(COMMAND_LOAD, Path(_objects_, "animated.object")) || !ValidModel() ||
			!ATools->FindMotion("test_move"))
		{
			return false;
		}
		ATools->UpdateProperties(true);
		ATools->SetCurrentMotion("test_move", 0);
		ATools->OnFrame();
		ATools->StopMotion();
		if (!Physics() || !ExecCommand(COMMAND_BATCH_CONVERT, Path(_import_, "actor_autotest.ltx")) || !ExecCommand(COMMAND_CLEAR))
		{
			return false;
		}
		ATools->OnFrame();
		return !ATools->CurrentObject() && !ELog.BatchError;
	}

	static constexpr s64 Median(s64 A, s64 B, s64 C)
	{
		return A + B + C - std::min({A, B, C}) - std::max({A, B, C});
	}

	static constexpr bool WithinBudget(s64 Bytes, s64 Handles, u32 Budget)
	{
		return Bytes <= s64(Budget) * 1024 * 1024 && Handles <= 4;
	}

	static_assert(Median(100, 10000, 101) == 101);
	static_assert(WithinBudget(1048576, 4, 1));
	static_assert(!WithinBudget(1048577, 0, 1));
	static_assert(!WithinBudget(0, 5, 1));

	static bool MemoryGrowth()
	{
		const u32 Cycles = Option("-actor_cycles ", 24);
		const u32 Budget = Option("-actor_budget ", 16);
		if (Cycles < 6 || Cycles > 10000 || !Budget || Budget > 4096)
		{
			return false;
		}
		for (int I = 0; I < 6; ++I)
		{
			if (!MemoryCycle())
			{
				return false;
			}
		}
		// Compare equal idle states. Median windows tolerate a single transient spike.
		Platform::ProcessMetrics First[3], Last[3];
		for (u32 I = 0; I < Cycles; ++I)
		{
			Platform::ProcessMetrics Sample;
			if (!MemoryCycle() || !Sample.Sample())
			{
				return false;
			}
			if (I < 3)
			{
				First[I] = Sample;
			}
			Last[I % 3] = Sample;
			Msg("[ActorMemory] cycle=%u private=%llu handles=%lu", I + 1, Sample.PrivateBytes, Sample.Handles);
		}
		const s64 Bytes = Median(Last[0].PrivateBytes, Last[1].PrivateBytes, Last[2].PrivateBytes) -
			Median(First[0].PrivateBytes, First[1].PrivateBytes, First[2].PrivateBytes);
		const s64 Handles = Median(Last[0].Handles, Last[1].Handles, Last[2].Handles) -
			Median(First[0].Handles, First[1].Handles, First[2].Handles);
		Msg("[EditorAutotest] MEMORY cycles=%u privateDelta=%lld handleDelta=%lld limitMiB=%u", Cycles, Bytes, Handles, Budget);
		return WithinBudget(Bytes, Handles, Budget);
	}

	bool Run(Mode Tests)
	{
		if (!Check("Actor.Load", LoadModel))
		{
			return false;
		}
		if (Tests == Mode::Smoke)
		{
			return true;
		}
		if (!FS.exist("import\\actor_autotest.ltx"))
		{
			Msg("Run util/test-editors.ps1 to stage the Actor Editor fixtures.");
			return false;
		}
		if (strstr(Core.Params, "-actor_monkey"))
		{
			return Check("Actor.CreateMotion", CreateMotion) &&
				Command(COMMAND_SAVE, Path(_objects_, "animated.object")) &&
				Check("Actor.Monkey", Monkey) && Check("Actor.Memory", MemoryGrowth);
		}
		return Check("Actor.FileHistory", FileHistory) &&
			Check("Actor.Import", Import) &&
			Check("Actor.StaticExports", StaticExports) &&
			Check("Actor.MakeDynamic", MakeDynamic) &&
			Check("Actor.Preview", Preview) &&
			Check("Actor.Thumbnail", Thumbnail) &&
			Check("Actor.LOD", GenerateLOD) &&
			Check("Actor.CreateMotion", CreateMotion) &&
			Check("Actor.Properties", Properties) &&
			Check("Actor.MotionTools", MotionTools) &&
			Check("Actor.Bones", Bones) &&
			Check("Actor.BoneParts", BoneParts) &&
			Check("Actor.Viewport", Viewport) &&
			Check("Actor.AnimatedExports", AnimatedExports) &&
			Check("Actor.BatchConvert", BatchConvert) &&
			Check("Actor.Physics", Physics) &&
			Check("Actor.EnginePreview", EnginePreview) &&
			Check("Actor.ClipMakerDispatch", ClipMaker) &&
			Check("Actor.Monkey", Monkey) &&
			Check("Actor.Memory", MemoryGrowth);
	}
}
