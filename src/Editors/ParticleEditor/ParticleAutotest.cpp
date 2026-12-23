#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"
#include "../xrECore/Editor/ParticleEffectActions.h"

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
		PTools->ResetCurrent();
		Library.OnDestroy();
		if (!Library.Load(Path))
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

	bool Run(Mode Tests)
	{
		return Check("Particles.ValidateSources", CheckSources) && (Tests == Mode::Smoke || (
			Check("Particles.PlayStopReload", ReloadSources) &&
			Check("Particles.TargetColorLayout", TargetColorLayout) &&
			Check("Particles.ImportPackedLibrary", ImportPackedLibrary)));
	}
}
