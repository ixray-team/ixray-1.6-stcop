#include "xrCore.h"
#include "Symbolizer.h"

#include <cstdio>
#include <filesystem>
#include <iterator>
#include <algorithm>
#include <chrono>

#ifdef IXR_WINDOWS
#	include <dbghelp.h>
#endif

namespace Insights
{
	namespace
	{
		// Frames of the engine allocator, the recorder and the containers that call it: an allocation is
		// attributed to the first frame below them.
		bool IsAllocatorFunction(const xr_string& Name)
		{
			static const char* const Prefixes[] = {
				"xrMemory::", "CTraceRecorder::", "`anonymous namespace'::DefineStack", "Platform::CaptureStackTrace",
				"operator new", "operator delete", "xalloc<", "xr_alloc", "xr_malloc", "xr_realloc", "xr_new", "xr_allocator",
				"luabind_allocator", "std::", "malloc", "realloc", "_malloc", "mi_", "RtlCaptureStackBackTrace",
			};
			for (const char* Prefix : Prefixes)
			{
				if (Name.compare(0, strlen(Prefix), Prefix) == 0)
				{
					return true;
				}
			}
			return Name.find("anonymous namespace'::DefineStack") != xr_string::npos;
		}

		xr_string FileName(const xr_string& Path)
		{
			const size_t Slash = Path.find_last_of("/\\");
			return Slash == xr_string::npos ? Path.c_str() : Path.substr(Slash + 1);
		}

#ifndef IXR_WINDOWS
		// Runs a symbol tool and returns its first output lines.
		xr_vector<xr_string> RunTool(const xr_string& Command)
		{
			xr_vector<xr_string> Lines;
			FILE* Pipe = popen(Command.c_str(), "r");
			if (Pipe == nullptr)
			{
				return Lines;
			}

			char Line[1024];
			while (Lines.size() < 4 && std::fgets(Line, sizeof(Line), Pipe) != nullptr)
			{
				size_t Length = strlen(Line);
				while (Length > 0 && (Line[Length - 1] == '\n' || Line[Length - 1] == '\r'))
				{
					Line[--Length] = '\0';
				}
				Lines.push_back(Line);
			}
			pclose(Pipe);
			return Lines;
		}
#endif
	}

	namespace
	{
		// Symbol lookup on the worker thread. DbgHelp is not thread-safe, so only the worker touches it.
		class LookupSession
		{
		public:
			~LookupSession()
			{
				Close();
			}

			void Open()
			{
				Close();
#ifdef IXR_WINDOWS
				// DbgHelp sessions are keyed by an arbitrary handle; nothing is read from a live process.
				Handle = this;
				SymSetOptions(SYMOPT_UNDNAME | SYMOPT_DEFERRED_LOADS | SYMOPT_LOAD_LINES | SYMOPT_FAIL_CRITICAL_ERRORS | SYMOPT_NO_PROMPTS);
				if (!SymInitialize(HANDLE(Handle), nullptr, FALSE))
				{
					Handle = nullptr;
				}
#endif
			}

			void Close()
			{
#ifdef IXR_WINDOWS
				if (Handle != nullptr)
				{
					SymCleanup(HANDLE(Handle));
					Handle = nullptr;
				}
#endif
				Loaded.clear();
			}

			void Lookup(u64 Address, u64 Base, u64 Size, const xr_string& Path, Symbolizer::Symbol& Result)
			{
				// A return address points after the call; look one byte back to land inside the calling line.
				const u64 Query = Address - 1;
#ifdef IXR_WINDOWS
				if (Handle == nullptr)
				{
					return;
				}
				if (std::find(Loaded.begin(), Loaded.end(), Base) == Loaded.end())
				{
					Loaded.push_back(Base);
					// PDBs are looked up next to the module, then on the default DbgHelp path.
					const std::filesystem::path File(std::u8string(reinterpret_cast<const char8_t*>(Path.c_str())));
					const std::wstring Folder = File.parent_path().wstring();
					wchar_t SearchPath[4096] = {};
					SymGetSearchPathW(HANDLE(Handle), SearchPath, DWORD(std::size(SearchPath)));
					if (wcsstr(SearchPath, Folder.c_str()) == nullptr)
					{
						const std::wstring Combined = std::wstring(SearchPath) + (SearchPath[0] != 0 ? L";" : L"") + Folder;
						SymSetSearchPathW(HANDLE(Handle), Combined.c_str());
					}
					SymLoadModuleExW(HANDLE(Handle), nullptr, File.wstring().c_str(), nullptr, Base, DWORD(Size), nullptr, 0);
				}

				alignas(SYMBOL_INFO) u8 Storage[sizeof(SYMBOL_INFO) + 1024] = {};
				SYMBOL_INFO* Info = reinterpret_cast<SYMBOL_INFO*>(Storage);
				Info->SizeOfStruct = sizeof(SYMBOL_INFO);
				Info->MaxNameLen = 1024;
				DWORD64 Displacement = 0;
				if (SymFromAddr(HANDLE(Handle), Query, &Displacement, Info))
				{
					Result.Function.assign(Info->Name, Info->NameLen);
				}

				IMAGEHLP_LINE64 Line = {};
				Line.SizeOfStruct = sizeof(Line);
				DWORD LineDisplacement = 0;
				if (SymGetLineFromAddr64(HANDLE(Handle), Query, &LineDisplacement, &Line) && Line.FileName != nullptr)
				{
					string_path Location;
					xr_sprintf(Location, "%s:%u", FileName(Line.FileName).c_str(), u32(Line.LineNumber));
					Result.Location = Location;
				}
#elif defined(IXR_APPLE_SERIES)
				(void)Size;
				string_path Command;
				xr_sprintf(Command, "atos -o '%s' -l 0x%llx 0x%llx 2>/dev/null", Path.c_str(), (unsigned long long)Base, (unsigned long long)Query);
				const xr_vector<xr_string> Lines = RunTool(Command);
				if (!Lines.empty() && Lines[0].rfind("0x", 0) != 0)
				{
					// "function (in module) (file:line)"
					const size_t In = Lines[0].find(" (in ");
					Result.Function = Lines[0].substr(0, In);
					const size_t Open = Lines[0].rfind('(');
					if (In != xr_string::npos && Open != xr_string::npos && Open > In + 4)
					{
						Result.Location = Lines[0].substr(Open + 1, Lines[0].size() - Open - 2);
					}
				}
#else
				(void)Size;
				// The module's load bias was recorded as its base, so the offset is a file address.
				string_path Command;
				xr_sprintf(Command, "addr2line -f -C -e '%s' 0x%llx 2>/dev/null", Path.c_str(), (unsigned long long)(Query - Base));
				const xr_vector<xr_string> Lines = RunTool(Command);
				if (Lines.size() >= 1 && Lines[0] != "??")
				{
					Result.Function = Lines[0];
				}
				if (Lines.size() >= 2 && Lines[1].rfind("??", 0) != 0)
				{
					Result.Location = FileName(Lines[1]);
				}
#endif
			}

		private:
			void* Handle = nullptr;
			xr_vector<u64> Loaded;
		};
	}

	Symbolizer::Symbolizer()
	{
		Running.store(true);
		Worker = std::thread([this]() { WorkerLoop(); });
	}

	Symbolizer::~Symbolizer()
	{
		Running.store(false);
		if (Worker.joinable())
		{
			Worker.join();
		}
	}

	void Symbolizer::WorkerLoop()
	{
		LookupSession Session;
		u32 SessionGeneration = 0;
		xr_vector<Request> Batch;
		while (Running.load())
		{
			{
				xrCriticalSectionGuard Guard(Lock);
				Batch.swap(Queue);
			}
			if (Batch.empty())
			{
				std::this_thread::sleep_for(std::chrono::milliseconds(5));
				continue;
			}

			for (const Request& Item : Batch)
			{
				// A Reset since the request: drop it, and start a fresh session for the new capture.
				const u32 Current = WorkerGeneration.load();
				if (Item.Generation != Current || !Running.load())
				{
					continue;
				}
				if (SessionGeneration != Current)
				{
					Session.Open();
					SessionGeneration = Current;
				}

				Symbol Value;
				Value.Module = FileName(Item.Path);
				string128 Fallback;
				xr_sprintf(Fallback, "%s+0x%llx", Value.Module.c_str(), (unsigned long long)(Item.Address - Item.Base));
				Value.Function = Fallback;
				Session.Lookup(Item.Address, Item.Base, Item.Size, Item.Path, Value);
				Value.Allocator = IsAllocatorFunction(Value.Function);

				xrCriticalSectionGuard Guard(Lock);
				Done.push_back({ Item.Address, std::move(Value), Item.Generation });
			}
			Batch.clear();
		}
	}

	void Symbolizer::Reset(const TraceData& Source)
	{
		Data = &Source;
		Cache.clear();
		Waiting = 0;
		Generation++;
		WorkerGeneration.store(Generation);
		xrCriticalSectionGuard Guard(Lock);
		Queue.clear();
		Done.clear();
	}

	const Symbolizer::Symbol& Symbolizer::Resolve(u64 Address)
	{
		auto It = Cache.find(Address);
		if (It != Cache.end())
		{
			return It->second;
		}

		Symbol Value;
		const u32 Module = Data != nullptr ? Data->FindModule(Address) : None;
		if (Module == None)
		{
			string64 Text;
			xr_sprintf(Text, "0x%016llx", (unsigned long long)Address);
			Value.Function = Text;
			return Cache.emplace(Address, std::move(Value)).first->second;
		}

		const ModuleInfo& Info = Data->Modules[Module];
		Value.Module = FileName(Info.Path);
		string128 Fallback;
		xr_sprintf(Fallback, "%s+0x%llx", Value.Module.c_str(), (unsigned long long)(Address - Info.Base));
		Value.Function = Fallback;
		Value.Pending = true;
		{
			xrCriticalSectionGuard Guard(Lock);
			Queue.push_back({ Address, Info.Base, Info.Size, Info.Path, Generation });
		}
		Waiting++;
		return Cache.emplace(Address, std::move(Value)).first->second;
	}

	bool Symbolizer::Update()
	{
		xr_vector<Result> Finished;
		{
			xrCriticalSectionGuard Guard(Lock);
			Finished.swap(Done);
		}

		bool Changed = false;
		for (Result& Item : Finished)
		{
			if (Item.Generation != Generation)
			{
				continue;
			}
			auto It = Cache.find(Item.Address);
			if (It != Cache.end() && It->second.Pending)
			{
				It->second = std::move(Item.Value);
				Waiting = Waiting > 0 ? Waiting - 1 : 0;
				Changed = true;
			}
		}
		return Changed;
	}

	u32 Symbolizer::PendingCount() const
	{
		return Waiting;
	}

	void Symbolizer::CallPath(u32 Stack, bool HideAllocator, xr_vector<u64>& Out)
	{
		Out.clear();
		if (Data == nullptr || Stack >= Data->Stacks.size())
		{
			return;
		}

		const CallStack& Item = Data->Stacks[Stack];
		const u64* Frames = Data->StackFrames.data() + Item.First;
		u32 Innermost = 0;
		// Only the allocator frames on top of the stack are dropped; the same functions deeper down are real callers.
		while (HideAllocator && Innermost + 1 < Item.Count && Resolve(Frames[Innermost]).Allocator)
		{
			Innermost++;
		}

		for (u32 Frame = Item.Count; Frame-- > Innermost;)
		{
			Out.push_back(Frames[Frame]);
		}
	}
}
