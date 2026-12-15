/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "ixr.h"
#include "ShaderArchive.h"
#include "ShaderCompiler.h"
#include "ShaderFold.h"
#include "ShaderSources.h"
#include "ShaderResourceTraits.h"
#include "../../xrCore/git_version.h"

namespace
{
	constexpr u32 ShaderFlags = RHI_SHADER_PACK_MATRIX_ROW_MAJOR | RHI_SHADER_OPTIMIZATION_LEVEL3;
	constexpr u64 CacheVersion = 1;

	struct ShaderSlots
	{
		u64 Reads = 0;
		u64 Flat = 0;
		u64 Buffers = 0;
		u32 Writes = 0;
		u32 Storage = 0;
		// Among Storage, the volumes
		u32 VolumeStorage = 0;
		ESlotKind Kinds[64] = {};
	};

	// A code, and what it says of itself
	struct MadeShader
	{
		StageCode Code;
		ShaderSlots Slots;
		EVertexInput Input = EVertexInput::None;
		u32 InstanceSlot = u32(-1);
		u32 EditorInstanceSlot = u32(-1);
		u32 RainInstanceSlot = u32(-1);
	};

	xrCriticalSection MadeGuard;
	xr_hash_map<u64, MadeShader> MadeShaders;

	// The codes that are compiled now, by fold key: whoever needs the same one waits for it
	xrCriticalSection CompilingGuard;
	xr_hash_set<u64> Compiling;
	std::atomic<u32> CompiledCount{ 0 };
	// What did not compile is not tried again: its key changes with its text
	xr_hash_set<u64> FailedKeys;

	// What making shaders took since the last report, summed over the threads that made them
	std::atomic<u32> ShaderLoads{ 0 };
	std::atomic<u32> ShaderCompiles{ 0 };
	std::atomic<u32> ShaderFolds{ 0 };
	std::atomic<u64> ShaderLoadUs{ 0 };
	std::atomic<u64> ShaderFoldUs{ 0 };
	std::atomic<u64> ShaderCreateUs{ 0 };
	std::atomic<u64> ShaderCompileUs{ 0 };

	u64 TakeUs(CTimer& Timer)
	{
		const u64 Us = u64(Timer.GetElapsed_ms_f() * 1000.f);
		Timer.Start();
		return Us;
	}

	bool HasDebugInfo()
	{
		return Core.ParamsData.test(ECoreParams::debug_shaders) || Core.ParamsData.test(ECoreParams::renderdoc);
	}

	xrCriticalSection ArchiveGuard;
	std::atomic<bool> IsArchiveOpen{ false };

	void OpenArchive()
	{
		if (IsArchiveOpen.load(std::memory_order_acquire))
		{
			return;
		}

		xrCriticalSectionGuard Guard(ArchiveGuard);

		if (!IsArchiveOpen.load(std::memory_order_relaxed))
		{
			string64 Kind;
			xr_strconcat(Kind, ShaderCompiler::UsesDXIL() ? "dxil" : "dxbc", HasDebugInfo() ? "_debug" : "");
			ShaderArchive::Open(Kind, ps_r__common_flags.test(RFLAG_USE_CACHE) ? ShaderArchive::EMode::Player : ShaderArchive::EMode::Memory);
			IsArchiveOpen.store(true, std::memory_order_release);
		}
	}

	// Held while a code of the key is compiled; the one who waited for another finds it in the archive
	class CompileTurn
	{
	public:
		explicit CompileTurn(u64 Key) : Key(Key)
		{
			for (;;)
			{
				const u32 Count = CompiledCount.load(std::memory_order_acquire);
				{
					xrCriticalSectionGuard Guard(CompilingGuard);

					if (Compiling.insert(Key).second)
					{
						return;
					}
				}

				CompiledCount.wait(Count, std::memory_order_acquire);
			}
		}

		~CompileTurn()
		{
			{
				xrCriticalSectionGuard Guard(CompilingGuard);
				Compiling.erase(Key);
			}

			CompiledCount.fetch_add(1, std::memory_order_release);
			CompiledCount.notify_all();
		}

		CompileTurn(const CompileTurn&) = delete;
		CompileTurn& operator=(const CompileTurn&) = delete;

	private:
		u64 Key;
	};

	ShaderSlots ReflectSlots(const RHIShaderReflection& Reflection)
	{
		using EType = ERHI_SHADER_RESOURCE_TYPE;
		using enum ESlotKind;
		// By ERHI_SRV_DIMENSION
		static constexpr ESlotKind TextureKinds[] = { Other, Other, Other, Other, Flat, Array, Other, Other, Volume, Cube, CubeArray, Other };
		ShaderSlots Slots;

		for (const RHIShaderResourceDesc& Resource : Reflection.Resources)
		{
			const EType Type = Resource.Type;
			const bool IsBuffer = Type == EType::STRUCTURED || Type == EType::BYTEADDRESS;
			const bool IsRead = IsBuffer || Type == EType::TEXTURE || Type == EType::TBUFFER;
			const bool IsWrite = Type == EType::UAV_RWTYPED || Type == EType::UAV_RWSTRUCTURED || Type == EType::UAV_RWBYTEADDRESS;
			const bool IsFlat = Type == EType::TEXTURE && Resource.Dimension == ERHI_SRV_DIMENSION::TEXTURE2D;
			const bool IsVolumeStorage = Type == EType::UAV_RWTYPED && Resource.Dimension == ERHI_SRV_DIMENSION::TEXTURE3D;
			const bool IsStorage = IsVolumeStorage || (Type == EType::UAV_RWTYPED && (Resource.Dimension == ERHI_SRV_DIMENSION::TEXTURE2D || Resource.Dimension == ERHI_SRV_DIMENSION::TEXTURE2DARRAY));
			const u32 Dimension = u32(Resource.Dimension);
			const ESlotKind Kind = Type == EType::STRUCTURED ? Structured : Type == EType::TEXTURE && Dimension < std::size(TextureKinds) ? TextureKinds[Dimension] : Other;

			for (u32 Slot = Resource.BindPoint; Slot < Resource.BindPoint + Resource.BindCount && Slot < 64; ++Slot)
			{
				const u64 Bit = 1ull << Slot;
				Slots.Kinds[Slot] = IsRead ? Kind : Slots.Kinds[Slot];
				Slots.Reads |= IsRead ? Bit : 0;
				Slots.Flat |= IsFlat ? Bit : 0;
				Slots.Buffers |= IsBuffer ? Bit : 0;
				Slots.Writes |= IsWrite ? u32(Bit) : 0;
				Slots.Storage |= IsStorage ? u32(Bit) : 0;
				Slots.VolumeStorage |= IsVolumeStorage ? u32(Bit) : 0;
			}
		}

		return Slots;
	}

	void ReflectVertex(const RHIShaderReflection& Reflection, MadeShader& Made)
	{
		for (const RHIShaderInputDesc& Input : Reflection.Inputs)
		{
			if (!Input.SystemValueType)
			{
				Made.Input = !xr_strcmp(Input.SemanticName, "DRAWID") ? EVertexInput::Pulled : EVertexInput::Legacy;
				break;
			}
		}

		// Rain binds its instance buffer in the game. Only the editors bind the other structured instance buffers
		for (const RHIShaderResourceDesc& Resource : Reflection.Resources)
		{
			if (Resource.Type != ERHI_SHADER_RESOURCE_TYPE::STRUCTURED)
			{
				continue;
			}

			if (!xr_strcmp(Resource.Name, "RainInstances"))
			{
				Made.RainInstanceSlot = Resource.BindPoint;
			}
			else if (Device.IsEditorMode() && !xr_strcmp(Resource.Name, "detail_buffer"))
			{
				Made.InstanceSlot = Resource.BindPoint;
			}
			else if (Device.IsEditorMode() && !xr_strcmp(Resource.Name, "editor_instances"))
			{
				Made.EditorInstanceSlot = Resource.BindPoint;
			}
		}
	}

	void Disassemble(const xr_vector<u8>& Code, const char* Label, char Stage)
	{
		xr_string Text;
		string_path Path;
		xr_sprintf(Path, "disasm\\%s.%cs", Label, Stage);
		IWriter* Writer = ShaderCompiler::Disassemble(Code, Text) ? FS.w_open("$logs$", Path) : nullptr;

		if (Writer)
		{
			Writer->w(Text.data(), u32(Text.size()));
			FS.w_close(Writer);
		}
	}

	const MadeShader* FindMade(u64 Hash)
	{
		xrCriticalSectionGuard Guard(MadeGuard);
		const auto Found = MadeShaders.find(Hash);
		return Found == MadeShaders.end() ? nullptr : &Found->second;
	}

	// An item of a hash map stays where it is as others are added
	const MadeShader* Make(char Stage, u64 Hash, xr_vector<u8>&& Code)
	{
		if (const MadeShader* Found = FindMade(Hash))
		{
			return Found;
		}

		MadeShader Made;
		RHIShaderReflection Reflection;

		if (ShaderCompiler::Reflect(Code, Reflection))
		{
			Made.Slots = ReflectSlots(Reflection);

			if (Stage == 'v')
			{
				ReflectVertex(Reflection, Made);
			}
		}

		Made.Code.Bytes = std::move(Code);
		xrCriticalSectionGuard Guard(MadeGuard);
		return &MadeShaders.emplace(Hash, std::move(Made)).first->second;
	}

	// The code of a stage made ready in the archive: there, as a permutation that compiles to the same, or compiled
	bool FindCode(u64 Key, const char* Label, const char* Data, size_t Size, const char* Entry, const char* Target, const ShaderExternalMap& Relevant, u64& Hash)
	{
		CTimer Timer;
		Timer.Start();
		xr_vector<RHIShaderMacro> Macros;
		Macros.reserve(Relevant.size() + 1);

		for (const auto& [Name, Value] : Relevant)
		{
			Macros.push_back({ Name.c_str(), Value.c_str() });
		}

		Macros.push_back({ nullptr, nullptr });
		const u64 Reached = ShaderFold::Key(Data, Size, Label, Macros.data(), Entry, ShaderCompiler::UsesDXIL(Target[0]));
		const u64 Stage[] = { CacheVersion, ShaderFlags, u64(Target[0]), Reached };
		const u64 FoldKey = Reached ? ShaderSources::HashBytes(Entry, xr_strlen(Entry), ShaderSources::HashBytes(Stage, sizeof(Stage))) : Key;
		ShaderFoldUs += TakeUs(Timer);
		const CompileTurn Turn(FoldKey);
		Timer.Start();

		if (ShaderArchive::Find(Key, Hash) || (FoldKey != Key && ShaderArchive::Alias(Key, FoldKey) && ShaderArchive::Find(Key, Hash)))
		{
			++ShaderFolds;
			return true;
		}

		PROF_EVENT("CRender::CompileShader");
		PROF_EVENT_DYNAMIC(Label);
		++ShaderCompiles;
		xr_vector<u8> Made;
		xr_string Text;
		const u32 Flags = ShaderFlags | (HasDebugInfo() ? RHI_SHADER_DEBUG | RHI_SHADER_DEBUG_NAME_FOR_SOURCE : 0);
		const bool IsMade = ShaderCompiler::Compile(Data, Size, Label, Macros.data(), Entry, Target, Flags, Made, Text);

		if (!Text.empty())
		{
			Msg("%s: %s\n%s", IsMade ? "~ warnings" : "! error", Label, Text.c_str());
		}

		if (IsMade)
		{
			Hash = ShaderArchive::Store(Key, Made.data(), Made.size());

			if (FoldKey != Key)
			{
				ShaderArchive::Alias(FoldKey, Key);
			}
		}
		else if (Text.empty())
		{
			Msg("! Can't compile shader [%s]", Label);
		}

		ShaderCompileUs += TakeUs(Timer);
		return IsMade;
	}

	// The code of a stage under the thread's settings; a stage whose file is missing takes the stub's. False: it has no
	// file or does not compile
	bool FindStage(const char* Source, const char* Extension, const char* Target, const ShaderExternalMap& Defines, u64& Hash)
	{
		OpenArchive();
		const ShaderExternalMap Relevant = ShaderSources::Relevant(Source, Extension, RImplementation.GetShaderDefines(Defines));
		const u64 Key = RImplementation.ShaderKey(Source, Extension, Relevant);

		if (ShaderArchive::Find(Key, Hash))
		{
			return true;
		}

		{
			xrCriticalSectionGuard Guard(CompilingGuard);

			if (FailedKeys.contains(Key))
			{
				return false;
			}
		}

		string_path Path;
		string16 Entry;
		IReader* File = RImplementation.OpenShader(Path, Source, Extension, Entry);

		if (!File)
		{
			Msg("! %s%s is missing. Replaced with stub_default", Source, Extension);
			File = RImplementation.OpenShader(Path, "stub_default", Extension, Entry);
		}

		if (!File)
		{
			return false;
		}

		const bool IsFound = FindCode(Key, Source, static_cast<const char*>(File->pointer()), File->length(), Entry, Target, Relevant, Hash);
		FS.r_close(File);

		if (!IsFound)
		{
			xrCriticalSectionGuard Guard(CompilingGuard);
			FailedKeys.insert(Key);
		}

		return IsFound;
	}

	bool FindStage(const char* Source, const char* Extension, const ShaderExternalMap& Defines, u64& Hash)
	{
		string16 Target;
		xr_sprintf(Target, "%cs_5_0", Extension[1]);
		return FindStage(Source, Extension, Target, Defines, Hash);
	}
}

// Addons made for the layout before shaders left d3d11\ keep their files there: such a file wins over the root's
void CRender::ShaderPath(string_path& Out, const char* Name, const char* Extension)
{
	xr_strconcat(Out, "d3d11\\", Name, Extension);

	if (!FS.exist(_game_shaders_, Out))
	{
		xr_strconcat(Out, Name, Extension);
	}
}

u64 CRender::ShaderKey(const char* Source, const char* Extension, const ShaderExternalMap& Relevant) const
{
	const u64 Head[] = { CacheVersion, ShaderFlags, u64(Extension[1]), ShaderSources::Checksum(Source, Extension) };
	return ShaderSources::HashDefines(Relevant, ShaderSources::HashBytes(Head, sizeof(Head)));
}

xr_string CRender::GetShaderLabel(const char* Source, const char* Extension, const ShaderExternalMap& Defines) const
{
	if (!_stricmp(Source, "null"))
	{
		return Source;
	}

	u64 Hash = 0;
	FindStage(Source, Extension, Defines, Hash);
	string32 Suffix;
	xr_sprintf(Suffix, "_%016llx", ShaderSources::HashDefines(ShaderSources::Relevant(Source, Extension, Defines), ShaderSources::HashBytes(&Hash, sizeof(Hash))));
	return xr_string(Source) + Suffix;
}

void CRender::LogShaderTimes(const char* Stage)
{
	Msg("* shaders at %s: %u made, %u folded, %u compiled; summed over threads: archive %llu ms, fold %llu ms, create %llu ms, compile %llu ms", Stage, ShaderLoads.exchange(0), ShaderFolds.exchange(0), ShaderCompiles.exchange(0),
		ShaderLoadUs.exchange(0) / 1000, ShaderFoldUs.exchange(0) / 1000, ShaderCreateUs.exchange(0) / 1000, ShaderCompileUs.exchange(0) / 1000);
	ShaderArchive::Log();
}

bool CRender::MakeStage(xr_resource_uniq& Stage, const char* Source, const char* Extension, const ShaderExternalMap& Defines)
{
	PROF_EVENT("CRender::MakeStage");
	PROF_EVENT_DYNAMIC(*Stage.cName);
	++ShaderLoads;
	u64 Hash = 0;

	if (!FindStage(Source, Extension, Defines, Hash))
	{
		return false;
	}

	CTimer Timer;
	Timer.Start();
	const MadeShader* Made = FindMade(Hash);

	if (!Made || o.disasm)
	{
		xr_vector<u8> Code;

		if (!ShaderArchive::Load(Hash, Code))
		{
			return false;
		}

		ShaderLoadUs += TakeUs(Timer);

		if (o.disasm)
		{
			Disassemble(Code, *Stage.cName, Extension[1]);
		}

		Made = Make(Extension[1], Hash, std::move(Code));
		ShaderCreateUs += TakeUs(Timer);
	}

	Stage.set_crc(u32(Hash), u32(Hash >> 32));

	switch (Extension[1])
	{
	case 'v':
	{
		SVS& Vertex = static_cast<SVS&>(Stage);
		Vertex.vs = &Made->Code;
		Vertex.ReadSlots = Made->Slots.Reads;
		Vertex.BufferSlots = Made->Slots.Buffers;
		Vertex.Input = Made->Input;
		Vertex.instance_buffer_slot = Made->InstanceSlot;
		Vertex.editor_instance_slot = Made->EditorInstanceSlot;
		Vertex.RainInstanceSlot = Made->RainInstanceSlot;
		std::copy(std::begin(Made->Slots.Kinds), std::end(Made->Slots.Kinds), Vertex.Kinds);

		break;
	}
	case 'p':
	{
		SPS& Pixel = static_cast<SPS&>(Stage);
		Pixel.ps = &Made->Code;
		Pixel.Texture2DSlots = Made->Slots.Flat;
		Pixel.ReadSlots = Made->Slots.Reads;
		std::copy(std::begin(Made->Slots.Kinds), std::end(Made->Slots.Kinds), Pixel.Kinds);
		break;
	}
	case 'g':
		static_cast<SGS&>(Stage).gs = &Made->Code;
		break;
	case 'h':
		static_cast<SHS&>(Stage).sh = &Made->Code;
		break;
	case 'd':
		static_cast<SDS&>(Stage).sh = &Made->Code;
		break;
	default:
	{
		SCS& Compute = static_cast<SCS&>(Stage);
		Compute.sh = &Made->Code;
		Compute.Texture2DSlots = Made->Slots.Flat;
		Compute.ReadSlots = Made->Slots.Reads;
		Compute.BufferSlots = Made->Slots.Buffers;
		Compute.WriteSlots = Made->Slots.Writes;
		Compute.StorageSlots = Made->Slots.Storage;
		Compute.VolumeStorageSlots = Made->Slots.VolumeStorage;
		std::copy(std::begin(Made->Slots.Kinds), std::end(Made->Slots.Kinds), Compute.Kinds);
		break;
	}
	}

	return true;
}

bool CRender::HasStage(char Stage, const char* Source)
{
	string16 Extension, Entry;
	string_path Path;
	xr_sprintf(Extension, ".%cs.hlsl", Stage);
	IReader* File = _stricmp(Source, "null") ? OpenShader(Path, Source, Extension, Entry) : nullptr;

	if (!File)
	{
		return false;
	}

	FS.r_close(File);
	return true;
}

bool CRender::WarmStage(char Stage, const char* Source, const ShaderExternalMap& Defines)
{
	string16 Extension;
	xr_sprintf(Extension, ".%cs.hlsl", Stage);
	u64 Hash = 0;
	return HasStage(Stage, Source) && FindStage(Source, Extension, Defines, Hash);
}

// The archive a build is shipped with ($game_shaders$\cache), without a device: the code of every listed stage for
// every API and whatever the settings can make of it
bool CRender::CompileShaders()
{
	ShaderManifest Manifest;
	xr_vector<ShaderManifest::Record> Stages = Manifest.GetStages();
	ShaderSettings Base;
	Base.SmapSize = ps_r2_smapsize;
	Base.Dof = true;
	const xr_vector<ShaderSettings> Settings = ShaderSettings::All(Base);
	GRHI = new CRHI;
	IsArchiveOpen.store(true, std::memory_order_release);
	std::atomic<u32> Failed{ 0 };

	for (const ERHI_API_LAYER Api : { ERHI_API_LAYER::D3D12, ERHI_API_LAYER::D3D11 })
	{
		GRHI->APILevel = Api;
		const bool IsDXIL = ShaderCompiler::UsesDXIL();

		if (Api == ERHI_API_LAYER::D3D12 && !IsDXIL)
		{
			continue;
		}

		CTimer Timer;
		Timer.Start();
		ShaderArchive::Open(IsDXIL ? "dxil" : "dxbc", ShaderArchive::EMode::Shipping);

		xr_parallel_for(size_t(0), Stages.size(), [&](size_t Index)
		{
			const ShaderManifest::Record& Stage = Stages[Index];

			for (const ShaderSettings& Item : Settings)
			{
				const ShaderSettingsScope Scope(Item);

				const bool Is = WarmStage(Stage.Stage, Stage.Name.c_str(), Stage.Defines);
				Failed += !Is;
			}
		});

		Msg("* shader archive %s: %u stages, %u settings in %u s", IsDXIL ? "dxil" : "dxbc", u32(Stages.size()), u32(Settings.size()), Timer.GetElapsed_ms() / 1000);
		ShaderArchive::Finish(ShaderSources::HashDefines(EngineExternal().ShadersOptions, 0));
		LogShaderTimes("the end of the archive");
	}

	// A stage of a shader that is gone leaves the list. One that does not compile stays: the options of another game may
	std::erase_if(Stages, [this](const ShaderManifest::Record& Stage) { return !HasStage(Stage.Stage, Stage.Name.c_str()); });
	Manifest.WriteList(Stages);
	Msg("* shader archive: %u permutations failed", Failed.load());
	return !Stages.empty();
}

bool CRender::CompileStage(const char* Name, const char* Extension, const char* Target, xr_vector<u8>& Code)
{
	u64 Hash = 0;
	return FindStage(Name, Extension, Target, {}, Hash) && ShaderArchive::Load(Hash, Code);
}

void CRender::ReleaseMadeShaders()
{
	xrCriticalSectionGuard Guard(MadeGuard);

	MadeShaders.clear();
}
