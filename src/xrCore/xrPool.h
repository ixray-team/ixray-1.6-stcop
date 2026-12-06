#ifndef xrPoolH
#define xrPoolH
#pragma once
#include <new>
#include <cstddef>

template <class T, int granularity>
class	poolSS
{
private:
	T*					list;
	xr_vector<T*>		blocks;
private:
	T** access(T* P) { return (T**)((void*)P); }
	// over-aligned T (alignas(32) AVX data): xr_alloc/malloc guarantee only 16 bytes
	static T* block_alloc()
	{
		if constexpr (alignof(T) > alignof(std::max_align_t))
		{
			return static_cast<T*>(::operator new(sizeof(T) * granularity, std::align_val_t(alignof(T))));
		}
		else
		{
			return xr_alloc<T>(granularity);
		}
	}
	static void block_free(T* P)
	{
		if constexpr (alignof(T) > alignof(std::max_align_t))
		{
			::operator delete(P, std::align_val_t(alignof(T)));
		}
		else
		{
			xr_free(P);
		}
	}
	void				block_create	()
	{
		// Allocate
		VERIFY				(0==list);
		list = block_alloc();
		blocks.push_back	(list);

		// Partition
		for (int it=0; it<(granularity-1); it++)
		{
			T*		E			= list+it;
			*access(E)			= E+1;
		}
		*access(list+granularity-1)	= nullptr;
	}
public:
	poolSS()
	{
		list				= 0;
	}
	~poolSS()
	{
		for (u32 b=0; b<blocks.size(); b++)
			block_free(blocks[b]);
	}
	T*					create			()
	{
		if (nullptr==list)	block_create();

		T* E			= list;
		list			= *access(list);
		return			new (E) T();
	}
	void				destroy			(T* &P)
	{
		P->~T			();
		*access(P)		= list;
		list			= P;
		P				= nullptr;
	}
    void				clear			()
    {
    	list			= 0;
		for (u32 b=0; b<blocks.size(); b++)
			block_free(blocks[b]);
        blocks.clear	();
    }
};
#endif
