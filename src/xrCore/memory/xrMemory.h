#pragma once
#include <new>
#include "xrMemory_pso.h"

class IMemoryAllocator
{
public:
	virtual void* alloc(size_t size) = 0;
	virtual void* realloc(void* p, size_t size) = 0;
	virtual void free(void* p) = 0;
};

class XRCORE_API xrMemory {
public:
	xrMemory			();
	void				_initialize		();
	void				_destroy		();

	u32					stat_calls = 0;
	s32					stat_counter = 0;
public:

	u32					mem_usage		(u32* pBlocksUsed= nullptr, u32* pBlocksFree= nullptr);
	void				mem_compact		();
	void				mem_counter_set	(u32 _val)	{ stat_counter = _val;	}
	u32					mem_counter_get	()			{ return stat_counter;	}

	// Category names the allocator in memory traces (a string literal, such as "Containers");
	// an explicit PROF_MEM_TAG around the call takes precedence.
	void*				mem_alloc		(size_t	size, const char* Category = nullptr);
	void*				mem_realloc		(void*	p, size_t size, const char* Category = nullptr);

	void				mem_free		(void*	p					);

	pso_MemCopy*		mem_copy;
	pso_MemFill*		mem_fill;
	pso_MemFill32*		mem_fill32;
};

extern XRCORE_API xrMemory Memory;

// Memory-trace category of the allocations a module makes through the inline allocators below (new, xr_alloc,
// containers). A module defines IXR_MODULE_MEMORY_CATEGORY (e.g. "Sound") to group everything it allocates;
// otherwise the allocator's own category is used (Default, or none). An explicit PROF_MEM_TAG still wins.
#ifdef IXR_MODULE_MEMORY_CATEGORY
#	define IXR_MEMORY_CATEGORY(Default) IXR_MODULE_MEMORY_CATEGORY
#else
#	define IXR_MEMORY_CATEGORY(Default) Default
#endif

// delete
#include "xrMemory_subst_msvc.h"

// generic "C"-like allocations/deallocations
template <class T>
IC T*		xr_alloc	(size_t count)			{	return  (T*)Memory.mem_alloc(count*sizeof(T), IXR_MEMORY_CATEGORY(nullptr));	}
template <class T>
IC void		xr_free		(T* &P)					{	if (P) { Memory.mem_free((void*)P); P=NULL;	};	}
IC void*	xr_malloc	(size_t size)			{	return	Memory.mem_alloc(size, IXR_MEMORY_CATEGORY(nullptr));		}
IC void*	xr_realloc	(void* P, size_t size)	{	return Memory.mem_realloc(P, size, IXR_MEMORY_CATEGORY(nullptr));	}

XRCORE_API	char* 	xr_strdup	(const char* string);
XRCORE_API	wchar_t* 	xr_strdup	(const wchar_t* string);

IC void*	operator new		(size_t size)		{	return Memory.mem_alloc(size?size:1, IXR_MEMORY_CATEGORY(nullptr));	}
IC void		operator delete		(void *p)			{	xr_free(p);											}
IC void*	operator new[]		(size_t size)		{	return Memory.mem_alloc(size?size:1, IXR_MEMORY_CATEGORY(nullptr));	}
IC void		operator delete[]	(void* p)			{	xr_free(p);											}

IC void operator delete(void* P, size_t) noexcept { Memory.mem_free(P); }
IC void operator delete[](void* P, size_t) noexcept { Memory.mem_free(P); }
IC void* operator new(size_t Size, const std::nothrow_t&) noexcept { return Memory.mem_alloc(Size ? Size : 1, IXR_MEMORY_CATEGORY(nullptr)); }
IC void* operator new[](size_t Size, const std::nothrow_t&) noexcept { return Memory.mem_alloc(Size ? Size : 1, IXR_MEMORY_CATEGORY(nullptr)); }
IC void operator delete(void* P, const std::nothrow_t&) noexcept { Memory.mem_free(P); }
IC void operator delete[](void* P, const std::nothrow_t&) noexcept { Memory.mem_free(P); }


// POOL-ing
const		u32			mem_pools_count			=	54;
const		u32			mem_pools_ebase			=	16;
const		u32			mem_generic				=	mem_pools_count+1;
extern		bool		mem_initialized;

XRCORE_API void vminfo			(size_t *_free, size_t *reserved, size_t *committed);
XRCORE_API void log_vminfo		();
XRCORE_API u32	mem_usage_impl(void* heap_handle, u32* pBlocksUsed, u32* pBlocksFree);
