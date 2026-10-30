#pragma once
#include <vector>
#include <new>
#include <cstddef>

#include "_stl_extensions_nonalloc.h"

using std::swap;

#ifdef _M_AMD64
#	define M_DONTDEFERCLEAR_EXT
#endif

template <class T>
class	xalloc	{
public:
	typedef	size_t		size_type;
	typedef ptrdiff_t	difference_type;
	typedef T*			pointer;
	typedef const T*	const_pointer;
	typedef T&			reference;
	typedef const T&	const_reference;
	typedef T			value_type;

public:
	template<class _Other>	
	struct rebind			{	typedef xalloc<_Other> other;	};
public:
							pointer					address			(reference _Val) const					{	return (&_Val);	}
							const_pointer			address			(const_reference _Val) const			{	return (&_Val);	}
													xalloc			() = default;
	xalloc			(const xalloc<T>&) = default;
	template<class _Other>							xalloc			(const xalloc<_Other>&)					{	}
	template<class _Other>	xalloc<T>&				operator=		(const xalloc<_Other>&)					{	return (*this);	}
	pointer allocate(size_type n, const void* p = nullptr) const
	{
		// over-aligned types (alignas(32) AVX data): malloc/xr_alloc guarantee only 16 bytes
		if constexpr (alignof(T) > alignof(std::max_align_t))
		{
			return static_cast<pointer>(::operator new(n * sizeof(T), std::align_val_t(alignof(T))));
		}
		else
		{
			return xr_alloc<T>((u32)n);
		}
	}
							char*					_charalloc		(size_type n)							{	return (char*)allocate(n); }
							void deallocate(pointer p, size_type n) const
							{
								if constexpr (alignof(T) > alignof(std::max_align_t))
								{
									::operator delete(p, std::align_val_t(alignof(T)));
								}
								else
								{
									xr_free(p);
								}
							}
							void deallocate(void* p, size_type n) const { deallocate(static_cast<pointer>(p), n); }
							//void					construct		(pointer p, const T& _Val)				{	::new(p) T(_Val);	}
							
							template <typename... Args>
							static void construct(pointer* ptr, Args&&... args)
							{
								new (ptr) T(std::forward<Args>(args)...);
							}

							void					destroy			(pointer p)								{	p->~T();			}
							size_type				max_size		() const								{	size_type _Count = (size_type)(-1) / sizeof (T);	return _Count;	}
};

struct xr_allocator {
	template <typename T>
	struct helper {
		typedef xalloc<T>	result;
	};

	static	void	*alloc		(const u32 n)	{	return xr_malloc((u32)n);	}
	template <typename T>
	static	void	dealloc		(T *&p)			{	xr_free(p);					}
};

template<class _Ty,	class _Other>	inline	bool operator==(const xalloc<_Ty>&, const xalloc<_Other>&)		{	return (true);							}
template<class _Ty, class _Other>	inline	bool operator!=(const xalloc<_Ty>&, const xalloc<_Other>&)		{	return (false);							}

namespace std
{
	template<class _Tp1, class _Tp2>	inline	xalloc<_Tp2>&	__stl_alloc_rebind(xalloc<_Tp1>& __a, const _Tp2*)	{	return (xalloc<_Tp2>&)(__a);	}
	template<class _Tp1, class _Tp2>	inline	xalloc<_Tp2>	__stl_alloc_create(xalloc<_Tp1>&, const _Tp2*)		{	return xalloc<_Tp2>();			}
};

// vector
template <typename T, typename allocator = xalloc<T> >
using xr_vector = std::vector<T, allocator>;

template <typename T>
ICF T& fast_erase(xr_vector<T>& vec, typename xr_vector<T>::iterator it)
{
	T& moved = *it = std::move(vec.back());
	vec.pop_back();
	return moved;
}

template <typename T>
ICF T& fast_erase(xr_vector<T>& vec, size_t idx)
{
	T& moved = vec[idx] = std::move(vec.back());
	vec.pop_back();
	return moved;
}

// deque
template <typename T, typename allocator = xalloc<T>>
using xr_deque = std::deque<T, allocator>;

// queue
template <typename T, typename container = xr_deque<T>>
using xr_queue = std::queue<T, container>;

// stack
template <typename T, class C = xr_deque<T> >
using xr_stack = std::stack<T, C>;

template <typename T, typename allocator = xalloc<T> >							
using xr_list = std::list<T, allocator>;

template <typename K, class P = std::less<K>, typename allocator = xalloc<K> >				
using xr_set = std::set<K, P, allocator>;

template <typename K, class P = std::less<K>, typename allocator = xalloc<K> >			
using xr_multiset = std::multiset<K, P, allocator>;

template <typename K, class V, class P = std::less<K>, typename allocator = xalloc<std::pair<const K,V> > >	
using xr_map = std::map<K, V, P, allocator>;

template <typename K, class V, class P=std::less<K>, typename allocator = xalloc<std::pair<const K,V> > >	
using xr_multimap = std::multimap<K, V, P, allocator>;

template <typename K, class V, class _Traits = std::equal_to<K>, typename allocator = xalloc<std::pair<const K,V> > >	
using xr_hash_map = std::unordered_map<K, V, std::hash<K>, _Traits, allocator>;

template <typename K, typename H = std::hash<K>, class _Traits = std::equal_to<K>, typename allocator = xalloc<K> >
using xr_hash_set = std::unordered_set<K, H, _Traits, allocator>;

//#if __cplusplus > 202002L
//#include <scope>
//using xr_scope_exit = std::scope_exit;
//#else
template<typename T>
requires requires(T a) { {a()} -> std::convertible_to<void>; }
struct xr_scope_exit
{
	T Func;
	bool IsActive = true;
	xr_scope_exit(T &&t) : Func(t) {}
	~xr_scope_exit(){ if (IsActive) { Func(); }}
	void release() { IsActive = false; }

	xr_scope_exit(const xr_scope_exit&) = delete;
	xr_scope_exit& operator=(const xr_scope_exit&) = delete;
	xr_scope_exit(xr_scope_exit&&) noexcept = default;
	xr_scope_exit& operator=(xr_scope_exit&&) noexcept = default;
};
//#endif

struct pred_str {
	IC bool operator()(const char* x, const char* y) const				{	return xr_strcmp(x,y)<0;	}
};
struct pred_stri {
	IC bool operator()(const char* x, const char* y) const				{	return _stricmp(x,y)<0;	}
};

// STL extensions
#include "Containers/buffer_vector.h"

// auxilary definition
using FvectorVec = xr_vector<Fvector>;	 
using FvectorIt = FvectorVec::iterator;

using LPSTRVec = xr_vector<LPSTR>;		 
using LPSTRIt = LPSTRVec::iterator;

using LPCSTRVec = xr_vector<const char*>;	 
using LPCSTRIt = LPCSTRVec::iterator;

using U16Vec = xr_vector<u16>;			 
using U16It = U16Vec::iterator;

using U32Vec = xr_vector<u32>;			 
using U32It = U32Vec::iterator;

using FloatVec = xr_vector<float>;		 
using FloatIt = FloatVec::iterator;

using IntVec = xr_vector<int>;			 
using IntIt = IntVec::iterator;

using BOOLVec = xr_vector<bool>;
using BOOLIt = BOOLVec::iterator;

using LPBOOLVec = xr_vector<bool*>;
using LPBOOLIt = LPBOOLVec::iterator;

using FrectVec = xr_vector<Frect>;
using FrectIt = FrectVec::iterator;

using IrectVec = xr_vector<Irect>;
using IrectIt = IrectVec::iterator;

using LPFvectorVec = xr_vector<Fvector*>;
using LPFvectorIt = LPFvectorVec::iterator;

using FcolorVec = xr_vector<Fcolor>;
using FcolorIt = FcolorVec::iterator;

using LPFcolorVec = xr_vector<Fcolor*>;
using LPFcolorIt = LPFcolorVec::iterator;

using string64Vec = xr_vector<string64>;
using string64It = string64Vec::iterator;

using S8Vec = xr_vector<s8>;
using S8It = S8Vec::iterator;

using LPS8Vec = xr_vector<s8*>;
using LPS8It = LPS8Vec::iterator;

using S16Vec = xr_vector<s16>;
using S16It = S16Vec::iterator;

using LPS16Vec = xr_vector<s16*>;
using LPS16It = LPS16Vec::iterator;

using S32Vec = xr_vector<s32>;
using S32It = S32Vec::iterator;

using LPS32Vec = xr_vector<s32*>;
using LPS32It = LPS32Vec::iterator;

using LPU8Vec = xr_vector<u8*>;
using LPU8It = LPU8Vec::iterator;

using LPU16Vec = xr_vector<u16*>;
using LPU16It = LPU16Vec::iterator;

using LPFloatVec = xr_vector<float*>;
using LPFloatIt = LPFloatVec::iterator;

using LPIntVec = xr_vector<int*>;
using LPIntIt = LPIntVec::iterator;


using boolVec = xr_vector<bool>;
using boolIt = boolVec::iterator;

using PlaneVec = xr_vector<Fplane>;
using PlaneIt = PlaneVec::iterator;

using Fvector2Vec = xr_vector<Fvector2>;
using Fvector2It = Fvector2Vec::iterator;

using U8Vec = xr_vector<u8>;
using U8It = U8Vec::iterator;

using LPU32Vec = xr_vector<u32*>;
using LPU32It = LPU32Vec::iterator;

template<class RandomIt>
void random_shuffle(RandomIt first, RandomIt last)
{
	typedef typename std::iterator_traits<RandomIt>::difference_type diff_t;

	for (diff_t i = last - first - 1; i > 0; --i)
	{
		using std::swap;
		swap(first[i], first[std::rand() % (i + 1)]);
		// rand() % (i + 1) is not actually correct, because the generated number is
		// not uniformly distributed for most values of i. The correct code would be
		// a variation of the C++11 std::uniform_int_distribution implementation.
	}
}