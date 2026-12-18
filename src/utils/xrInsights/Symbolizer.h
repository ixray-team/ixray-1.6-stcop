#pragma once

#include "TraceData.h"

#include <thread>

namespace Insights
{
	// Turns recorded return addresses into function names, using the modules listed in the capture.
	// Windows reads the PDBs next to the module files (DbgHelp); Linux uses addr2line and macOS atos.
	// The binaries must be the ones that were recorded. Results are cached; call from the UI thread only.
	class Symbolizer
	{
	public:
		struct Symbol
		{
			xr_string Function; // demangled name, or module+0xoffset when unknown or not resolved yet
			xr_string Location; // file:line, or empty
			xr_string Module;	// file name of the module
			bool Allocator = false; // an allocator or profiler frame, hidden from call paths by default
			bool Pending = false;	// still being looked up in the background
		};

		Symbolizer();
		~Symbolizer();
		Symbolizer(const Symbolizer&) = delete;
		Symbolizer& operator=(const Symbolizer&) = delete;

		void Reset(const TraceData& Data);

		// Never blocks: an address seen for the first time returns module+0xoffset and is queued for a
		// background lookup (loading a PDB can take seconds). References stay valid until Update or Reset.
		const Symbol& Resolve(u64 Address);

		// Takes the finished lookups. Returns true when names changed: views must drop what they built from
		// earlier results (including pointers into Symbol strings).
		bool Update();
		u32 PendingCount() const;

		// Frames of a stack from the outermost caller to the allocation, without allocator frames when HideAllocator.
		void CallPath(u32 Stack, bool HideAllocator, xr_vector<u64>& Out);

	private:
		struct Request
		{
			u64 Address;
			u64 Base;
			u64 Size;
			xr_string Path; // empty: no module
			u32 Generation;
		};
		struct Result
		{
			u64 Address;
			Symbol Value;
			u32 Generation;
		};

		const TraceData* Data = nullptr;
		xr_hash_map<u64, Symbol> Cache;
		u32 Generation = 1;
		u32 Waiting = 0;

		// Shared with the worker under Lock.
		mutable xrCriticalSection Lock;
		xr_vector<Request> Queue;
		xr_vector<Result> Done;
		xr_atomic_u32 WorkerGeneration = 1;
		xr_atomic_bool Running = false;
		std::thread Worker;

		void WorkerLoop();
	};
}
