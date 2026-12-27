#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../xrECore/Editor/ParticleEffectActions.h"

#include "../xrECore/Editor/EditorStress.h"
#include "../../Layers/xrRender/ParticleAnimCurve.h"

namespace EditorAutotest
{
	static bool CheckSources()
	{
		auto& Library = RImplementation.PSLibrary;
		return Library.FirstPED() != Library.LastPED() && Library.FirstPGD() != Library.LastPGD() && PTools->Validate(true);
	}

	static bool ReloadSources()
	{
		auto& Library = RImplementation.PSLibrary;
		const auto Effects = std::distance(Library.FirstPED(), Library.LastPED());
		const auto Groups = std::distance(Library.FirstPGD(), Library.LastPGD());
		PTools->SetCurrentPE(*Library.FirstPED());
		PTools->PlayCurrent();
		PTools->StopCurrent(false);
		return ExecCommand(COMMAND_LOAD) && CheckSources() &&
			std::distance(Library.FirstPED(), Library.LastPED()) == Effects &&
			std::distance(Library.FirstPGD(), Library.LastPGD()) == Groups;
	}

	static bool TargetColorLayout()
	{
		for (const bool Legacy : {true, false})
		{
			CMemoryWriter Data;
			Data.w_u32(Legacy ? 0 : 1);
			Data.w_stringZ("targetcolor");
			Data.w_u32(1);
			Data.w_float(0.5f);
			Data.w_float(2.f);
			if (!Legacy)
			{
				Data.w_float(0.25f);
				Data.w_float(0.75f);
			}
			Data.w_fvector3(Fvector(1.f, 0.f, 0.5f));
			const u32 NextAction = Data.tell();
			Data.w_u32(PAPI::PAMoveID);
			Data.w_u32(0);

			IReader Reader(Data.pointer(), Data.size());
			EPATargetColor Action;
			Action.Load(Reader);
			if (Reader.tell() != NextAction || Action._float("TimeFrom").val != (Legacy ? 0.f : 0.25f) ||
				Action._float("TimeTo").val != (Legacy ? 1.f : 0.75f) || Action._vector("Color").val.z != 0.5f)
			{
				return false;
			}
		}
		return true;
	}

	static bool ImportPackedLibrary()
	{
		// Import the original SDK archive after exercising the editable sources.
		auto& Library = RImplementation.PSLibrary;
		string_path Path;
		FS.update_path(Path, _game_data_, "particles.xr");
		if (!ExecCommand(COMMAND_LOAD_XR, xr_string(Path)))
		{
			return false;
		}
		const auto Effects = std::distance(Library.FirstPED(), Library.LastPED());
		const auto Groups = std::distance(Library.FirstPGD(), Library.LastPGD());
		Msg("[EditorAutotest] Imported effects=%td groups=%td", Effects, Groups);
		// Report content issues in user-supplied archives separately from
		// importer failures. The checked-in editable fixtures must validate.
		for (auto It = Library.FirstPGD(); It != Library.LastPGD(); ++It)
		{
			if (!(*It)->Validate(true))
			{
				Msg("[EditorAutotest] WARN InvalidGroup.%s", (*It)->m_Name.c_str());
			}
		}
		return Effects > 0 && Groups > 0;
	}

	static constexpr const char* PreviewModel = "detail\\det_list_01";
	static constexpr const char* EffectName = "explosions\\effects\\expl_glow";
	static constexpr const char* GroupName = "explosions\\explosion_01";

	static bool Preview()
	{
		return PTools->SetPreviewObject(PreviewModel) && PTools->PreviewObject() &&
			ExecCommand(COMMAND_CLEAR) && !PTools->PreviewObject();
	}

	static bool Action(const xr_token2& Token)
	{
		const auto Type = static_cast<PAPI::PActionEnum>(Token.id);
		xr_unique_ptr<EParticleAction> Original(pCreateEAction(Type));
		xr_unique_ptr<EParticleAction> Copy(pCreateEAction(Type));
		if (!Original || !Copy || Original->type != Type)
		{
			return false;
		}
		Original->actionName = Token.name;
		Original->flags.set(EParticleAction::flDraw, true);
		CMemoryWriter Data, Result, Compiled;
		Original->Save(Data);
		IReader Reader(Data.pointer(), Data.size());
		Copy->Load(Reader);
		Copy->Save(Result);
		Copy->Compile(Compiled);
		IReader Runtime(Compiled.pointer(), Compiled.size());
		return Copy->type == Type && Runtime.length() >= sizeof(u32) * 3 && Runtime.r_u32() == u32(Type) &&
			Result.size() == Data.size() &&
			!memcmp(Result.pointer(), Data.pointer(), Data.size());
	}

	static bool Actions()
	{
		for (auto* Token = actions_token; Token->name; ++Token)
		{
			if (!Action(*Token))
			{
				Msg("[ParticleTest] Failed action %s", Token->name);
				return false;
			}
			Msg("[EditorAutotest] COVER Action.%s", Token->name);
		}
		return true;
	}

	static bool MemoryCycle()
	{
		auto* Effect = PTools->FindPE(EffectName);
		auto* Group = PTools->FindPG(GroupName);
		if (!Effect || !Group || !PTools->SetPreviewObject(PreviewModel))
		{
			return false;
		}
		PTools->SetCurrentPE(Effect);
		PTools->PlayCurrent();
		PTools->Effect().OnFrame(66);
		PTools->SetCurrentPG(Group);
		PTools->PlayCurrent();
		PTools->Group().OnFrame(66);
		PTools->ResetCurrent();
		PTools->ResetPreviewObject();
		// Process the model disposal queue that normally drains between frames.
		RImplementation.Models->DeleteQueuedDeffer();
		return !PTools->Effect().IsPlaying() && !PTools->Group().IsPlaying() &&
			!PTools->PreviewObject() && !ELog.BatchError;
	}

	static bool MemoryGrowth()
	{
		return MeasureGrowth("Particles", Option("-particles_cycles ", 24), Option("-particles_budget ", 16), MemoryCycle);
	}

	static bool Monkey()
	{
		const u32 Seed = Option("-particles_seed ", 184729);
		const u32 Steps = Option("-particles_steps ", 250);
		auto* Effect = PTools->FindPE(EffectName);
		auto* Group = PTools->FindPG(GroupName);
		if (!Seed || !Steps || Steps > 1000000 || !Effect || Effect->m_EActionList.size() < 2 ||
			!Group || Group->m_Effects.empty())
		{
			return false;
		}
		Msg("[EditorAutotest] MONKEY seed=%u steps=%u", Seed, Steps);
		CRandom Generator(Seed);
		xr_scope_exit Restore([]()
		{
			PTools->ResetCurrent();
			PTools->ResetPreviewObject();
			RImplementation.Models->DeleteQueuedDeffer();
		});
		for (u32 Step = 0; Step < Steps; ++Step)
		{
			const u32 Op = Generator.randI(14);
			const u32 Index = Generator.randI(static_cast<int>(Group->m_Effects.size()));
			const u32 ActionIndex = Generator.randI(static_cast<int>(Effect->m_EActionList.size()));
			Msg("[ParticleMonkey] step=%u op=%u slot=%u action=%u", Step, Op, Index, ActionIndex);
			switch (Op)
			{
			case 0:
				PTools->SetCurrentPE(Effect);
				if (PTools->Effect().GetDefinition() != Effect || PTools->m_EditMode != emEffect)
				{
					return false;
				}
				break;
			case 1:
				PTools->SetCurrentPG(Group);
				if (PTools->Group().GetDefinition() != Group || PTools->m_EditMode != emGroup)
				{
					return false;
				}
				break;
			case 2:
				PTools->SetCurrentPE(Effect, Effect->m_EActionList[ActionIndex]);
				if (PTools->m_EditMode != emAction || !ExecCommand(COMMAND_PLAY_CURRENT) || !PTools->Effect().IsPlaying())
				{
					return false;
				}
				break;
			case 3:
				PTools->SetCurrentPG(Group, Group->m_Effects[Index]);
				PTools->PlayCurrent();
				if (!PTools->Effect().IsPlaying() || PTools->Effect().GetDefinition() != PTools->FindPE(Group->m_Effects[Index]->m_EffectName.c_str()))
				{
					return false;
				}
				break;
			case 4:
				if (!ExecCommand(COMMAND_PLAY_CURRENT))
				{
					return false;
				}
				break;
			case 5:
			case 6:
				if (!ExecCommand(COMMAND_STOP_CURRENT, Op == 6) || (Op == 5 && (PTools->Group().IsPlaying() || PTools->Effect().IsPlaying())))
				{
					return false;
				}
				break;
			case 7:
				PTools->ResetCurrent();
				if (PTools->m_EditMode != emNone || PTools->Group().GetDefinition() || PTools->Effect().GetDefinition())
				{
					return false;
				}
				break;
			case 8:
				if (!PTools->SetPreviewObject(PreviewModel))
				{
					return false;
				}
				break;
			case 9:
				if (!ExecCommand(COMMAND_CLEAR) || PTools->PreviewObject())
				{
					return false;
				}
				break;
			case 10:
			{
				PS::CPEDef Copy;
				Copy.Copy(*Effect);
				auto* First = Copy.m_EActionList.front();
				if (!Copy.MoveDownAction(First) || Copy.m_EActionList[1] != First ||
					!Copy.MoveUpAction(First) || Copy.m_EActionList.front() != First || !Copy.Equal(Effect))
				{
					return false;
				}
				break;
			}
			case 11:
				PTools->SetCurrentPG(Group);
				PTools->PlayCurrent(Index);
				if (!PTools->Effect().IsPlaying() || PTools->Group().IsPlaying())
				{
					return false;
				}
				break;
			case 12:
				PTools->m_PreviewType = CParticleTool::PreviewTypes::Transform;
				PTools->OnFrame();
				PTools->m_PreviewType = CParticleTool::PreviewTypes::Object;
				break;
			case 13:
				PTools->Effect().OnFrame(33);
				PTools->Group().OnFrame(33);
				break;
			}
			RImplementation.Models->DeleteQueuedDeffer();
			if (ELog.BatchError || (PTools->Effect().IsPlaying() && PTools->Group().IsPlaying()) ||
				PTools->FindPE(EffectName) != Effect || PTools->FindPG(GroupName) != Group)
			{
				return false;
			}
		}
		return true;
	}

	static bool LibraryEdits()
	{
		string_path Path;
		FS.update_path(Path, "$game_particles$", "explosions\\effects\\expl_glow.pe");
		auto* Imported = PTools->ImportPE(Path);
		if (!Imported || !Imported->Equal(PTools->FindPE(EffectName)))
		{
			return false;
		}
		auto* Items = PTools->GetCurrentList();
		if (Items->m_SelectedItems.size() != 1 || Items->m_SelectedItems.front()->m_Object != Imported)
		{
			return false;
		}
		UIItemListForm::Node Node;
		Node.Object = Items->m_SelectedItems.front();
		PTools->Rename(Node, Imported->Name(), "autotest\\renamed");
		if (PTools->FindPE("autotest\\renamed") != Imported)
		{
			return false;
		}
		PTools->Remove(Node);
		PTools->UpdateProperties(true);
		if (PTools->FindPE("autotest\\renamed"))
		{
			return false;
		}
		PTools->m_SelectedTypes = PEd::ListTypeBase(PEd::LisType::All);
		auto* Group = PTools->FindPG(GroupName);
		PTools->GetCurrentList()->SelectItem(GroupName);
		PTools->CloneCurrent();
		auto* Clone = PTools->FindPG("explosions\\explosion_01_clone");
		return Clone && Clone->m_Effects.size() == Group->m_Effects.size() && !Clone->m_Effects.empty() &&
			Clone->m_Effects.front() != Group->m_Effects.front() && Clone->m_Effects.front()->parent == Clone &&
			Clone->Validate(false);
	}

	static bool Playback()
	{
		auto* Effect = PTools->FindPE(EffectName);
		auto* Group = PTools->FindPG(GroupName);
		if (!Effect || !Group || Group->m_Effects.empty())
		{
			return false;
		}
		PTools->GetCurrentList()->SelectItem(EffectName);
		if (PTools->Effect().GetDefinition() != Effect || !ExecCommand(COMMAND_PLAY_CURRENT))
		{
			return false;
		}
		PTools->Effect().OnFrame(66);
		if (!PTools->Effect().IsPlaying() || !PTools->Effect().SpriteCount() ||
			!ExecCommand(COMMAND_STOP_CURRENT, 1) || !ExecCommand(COMMAND_STOP_CURRENT, 0) ||
			PTools->Effect().IsPlaying())
		{
			return false;
		}
		PTools->SetCurrentPG(Group);
		if (!ExecCommand(COMMAND_PLAY_CURRENT) || !PTools->Group().IsPlaying())
		{
			return false;
		}
		PTools->Group().OnFrame(66);
		if (!PTools->Group().SpriteCount() || !ExecCommand(COMMAND_STOP_CURRENT) || PTools->Group().IsPlaying())
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_PLAY_CURRENT");
		Msg("[EditorAutotest] COVER COMMAND_STOP_CURRENT");
		return true;
	}

	static bool EditTools()
	{
		auto* Source = PTools->FindPE(EffectName);
		auto* Copy = PTools->AppendPE(Source, "autotest\\copy");
		if (!Copy || !Copy->Equal(Source) || Copy->m_EActionList.empty() || Copy->m_EActionList.front()->parent != Copy)
		{
			return false;
		}
		auto& List = Copy->m_EActionList;
		const auto Count = List.size();
		auto* Move = pCreateEAction(PAPI::PAMoveID);
		Move->actionName = "test_move";
		Move->parent = Copy;
		List.push_back(Move);
		if (!Copy->MoveUpAction(Move) || List[Count - 1] != Move || !Copy->MoveDownAction(Move) || List.back() != Move)
		{
			return false;
		}
		PTools->SetCurrentPE(Copy, Move);
		PTools->RemoveAction(static_cast<u32>(Count), true);
		if (List.size() != Count || PTools->m_EditMode != emEffect || !Copy->Equal(Source))
		{
			return false;
		}
		if (!ExecCommand(COMMAND_CREATE_GROUP_FROM_SELECTED))
		{
			return false;
		}
		auto* Group = PTools->FindPG("autotest\\copy_group");
		if (!Group || PTools->Group().GetDefinition() != Group || Group->m_Effects.size() != 1 ||
			Group->m_Effects.front()->m_EffectName != Copy->m_Name || !Group->Validate(false))
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_CREATE_GROUP_FROM_SELECTED");
		if (!ExecCommand(COMMAND_JUMP_TO_ITEM) || PTools->Effect().GetDefinition() != Copy ||
			!ExecCommand(COMMAND_JUMP_TO_ITEM) || PTools->Group().GetDefinition() != Group)
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_JUMP_TO_ITEM");
		if (!ExecCommand(COMMAND_COMPACT_PARTICLES) ||
			Group->m_Effects.front()->m_EffectName != "autotest\\effects\\copy" ||
			!PTools->FindPE("autotest\\effects\\copy") || !Group->Validate(false))
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_COMPACT_PARTICLES");
		auto* Curve = PTools->AppendPAC(nullptr, "autotest\\curve");
		const xr_vector<float> Rising = {0.f, 1.f};
		const xr_vector<float> Falling = {1.f, 0.f};
		Curve->UpdateCurveFromKeys(Rising, Falling, Rising, Falling, Rising);
		const auto Value = Curve->GetValueOnTime(0.25f);
		if (!Curve->Validate(false) || !fsimilar(Value.x, 0.25f) || !fsimilar(Value.y, 0.75f))
		{
			return false;
		}
		for (const auto Type : {PEd::LisType::Effects, PEd::LisType::Groups, PEd::LisType::AnimCurve, PEd::LisType::All})
		{
			PTools->m_SelectedTypes = PEd::ListTypeBase(Type);
			auto* Items = PTools->GetCurrentList();
			if (!Items)
			{
				return false;
			}
			const bool Effects = Type == PEd::LisType::Effects;
			const bool Groups = Type == PEd::LisType::Groups;
			Items->SelectItem(Effects ? EffectName : Groups ? GroupName : Curve->getName());
			if (PTools->m_EditMode != (Effects ? emEffect : Groups ? emGroup : emAnimCurve))
			{
				return false;
			}
		}
		return true;
	}

	static bool SavedLibrary()
	{
		auto* Group = PTools->FindPG("autotest\\copy_group");
		auto* Curve = PTools->FindPAC("autotest\\curve");
		return PS::CPACLibraryWrapper::GetInstance().GetPACLibrary() == &RImplementation.PSLibrary &&
			Group && Group->m_Effects.size() == 1 && Group->Validate(false) &&
			PTools->FindPE("autotest\\effects\\copy") && Curve && fsimilar(Curve->GetMaxTime(), 1.f) &&
			fsimilar(Curve->GetValueOnTime(0.25f).y, 0.75f) && CheckSources();
	}

	static bool Files()
	{
		if (!ExecCommand(COMMAND_VALIDATE) || !ExecCommand(COMMAND_SAVE) || PTools->IsModified() ||
			!ExecCommand(COMMAND_SAVE_BACKUP) || !ExecCommand(COMMAND_LOAD) || !SavedLibrary())
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_VALIDATE");
		Msg("[EditorAutotest] COVER COMMAND_SAVE");
		Msg("[EditorAutotest] COVER COMMAND_SAVE_BACKUP");
		Msg("[EditorAutotest] COVER COMMAND_LOAD");
		string_path Path;
		FS.update_path(Path, _game_data_, "autotest.xr");
		if (!ExecCommand(COMMAND_SAVE_XR, xr_string(Path)) || !ExecCommand(COMMAND_LOAD_XR, xr_string(Path)) || !SavedLibrary())
		{
			return false;
		}
		Msg("[EditorAutotest] COVER COMMAND_SAVE_XR");
		Msg("[EditorAutotest] COVER COMMAND_LOAD_XR");
		return true;
	}

	bool Run(Mode Tests)
	{
		if (!Check("Particles.ValidateSources", CheckSources) || !Check("Particles.Preview", Preview))
		{
			return false;
		}
		if (Tests == Mode::Smoke)
		{
			return true;
		}
		Msg("[EditorAutotest] COVER COMMAND_CLEAR");
		if (!Check("Particles.Monkey", Monkey) || !Check("Particles.Memory", MemoryGrowth))
		{
			return false;
		}
		if (strstr(Core.Params, "-particles_monkey"))
		{
			return true;
		}
		return Check("Particles.Actions", Actions) &&
			Check("Particles.TargetColorLayout", TargetColorLayout) &&
			Check("Particles.PlayStopReload", ReloadSources) &&
			Check("Particles.Playback", Playback) &&
			Check("Particles.LibraryEdits", LibraryEdits) &&
			Check("Particles.EditTools", EditTools) &&
			Check("Particles.Files", Files) &&
			Check("Particles.ImportPackedLibrary", ImportPackedLibrary);
	}
}
