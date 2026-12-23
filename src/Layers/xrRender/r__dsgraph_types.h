#pragma once

#include "../../xrCore/Containers/FixedMap.h"

//#define USE_DOUG_LEA_ALLOCATOR_FOR_RENDER

#ifdef USE_DOUG_LEA_ALLOCATOR_FOR_RENDER
#	include	"../../xrCore/doug_lea_allocator.h"
	extern doug_lea_allocator	g_render_lua_allocator;

	template <class T>
	class doug_lea_alloc {
	public:
		using size_type = size_t;
		using difference_type = ptrdiff_t;
		using pointer = T*;
		using const_pointer = const T*;
		using reference = T&;
		using const_reference = const T&;
		using value_type = T;

	public:
		template<class _Other>	
		struct rebind			{ using other = doug_lea_alloc<_Other>;	};
	public:
								pointer					address			(reference _Val) const					{	return (&_Val);	}
								const_pointer			address			(const_reference _Val) const			{	return (&_Val);	}
														doug_lea_alloc	()										{	}
														doug_lea_alloc	(const doug_lea_alloc<T>&)				{	}
		template<class _Other>							doug_lea_alloc	(const doug_lea_alloc<_Other>&)			{	}
		template<class _Other>	doug_lea_alloc<T>&		operator=		(const doug_lea_alloc<_Other>&)			{	return (*this);	}
								pointer					allocate		(size_type n, const void* p=0) const	{	return (T*)g_render_lua_allocator.malloc_impl(sizeof(T)*(u32)n);	}
								void					deallocate		(pointer p, size_type n) const			{	g_render_lua_allocator.free_impl	((void*&)p);				}
								void					deallocate		(void* p, size_type n) const			{	g_render_lua_allocator.free_impl	(p);				}
								char*					__charalloc		(size_type n)							{	return (char*)allocate(n); }
								void					construct		(pointer p, const T& _Val)				{	::new(p) T(_Val);	}
								void					destroy			(pointer p)								{	p->~T();			}
								size_type				max_size		() const								{	size_type _Count = (size_type)(-1) / sizeof (T);	return (0 < _Count ? _Count : 1);	}
	};

	template<class _Ty,	class _Other>	inline	bool operator==(const doug_lea_alloc<_Ty>&, const doug_lea_alloc<_Other>&)		{	return (true);							}
	template<class _Ty, class _Other>	inline	bool operator!=(const doug_lea_alloc<_Ty>&, const doug_lea_alloc<_Other>&)		{	return (false);							}

	struct doug_lea_allocator_wrapper {
		template <typename T>
		struct helper {
			using result = doug_lea_alloc<T>;
		};

		static	void	*alloc		(const u32 &n)	{	return g_render_lua_allocator.malloc_impl((u32)n);	}
		template <typename T>
		static	void	dealloc		(T *&p)			{	g_render_lua_allocator.free_impl((void*&)p);	}
	};

#	define render_alloc				doug_lea_alloc
	using render_allocator = doug_lea_allocator_wrapper;

#else // USE_DOUG_LEA_ALLOCATOR_FOR_RENDER
#	define render_alloc				xalloc
	using render_allocator = xr_allocator;
#endif // USE_DOUG_LEA_ALLOCATOR_FOR_RENDER

#include "MuDraw.h"

class dxRender_Visual;

namespace R_dsgraph
{
	// Elementary types
	// geom==nullptr selects the virtual Render() path; MT_NORMAL visuals resolve their draw
	// parameters at insert time so the render walk never dereferences the visual at all.
	struct _NormalItem
	{
		float ssa;
		float R;
		dxRender_Visual* pVisual;
		SGeometry* geom;
		u32 vBase, vCount, iBase, pCount;
	};

	struct _MatrixItem
	{
		float ssa;
		IRenderable* pObject;
		dxRender_Visual* pVisual;
		Fmatrix Matrix;				// matrix (copy)
	};

	struct _MatrixItemS	: public _MatrixItem
	{
		ShaderElement* se;
	};

	struct _LodItem
	{
		float ssa;
		dxRender_Visual* pVisual;
	};

#ifdef USE_DX11	//	DX10 needs shader signature to propperly bind deometry to shader
	using vs_type = SVS*;
	using gs_type = ID3DGeometryShader*;
	using hs_type = ID3D11HullShader*;
	using ds_type = ID3D11DomainShader*;
#else //USE_DX11
	using vs_type = ID3DVertexShader*;
#endif
	using ps_type = ID3DPixelShader*;

	// NORMAL
	using mapNormalDirect = xr_vector<_NormalItem,render_allocator::helper<_NormalItem>::result>;
#if RENDER == R_R1 || RENDER == R_R2
	struct mapNormalItems : mapNormalDirect
	{
		xr_vector<MuItem> MuDraws;

		void clear()
		{
			MuDraws.clear();
			mapNormalDirect::clear();
		}
	};
#else
	using mapNormalItems = mapNormalDirect;
#endif
	using mapNormalTextures = FixedMAP<STextureList*,mapNormalItems,render_allocator>;
	using mapNormalStates = FixedMAP<ID3DState*,mapNormalTextures,render_allocator>;
	using mapNormalCS = FixedMAP<R_constant_table*,mapNormalStates,render_allocator>;
#ifdef USE_DX11
	struct	mapNormalAdvStages
	{
		hs_type		hs;
		ds_type		ds;
		mapNormalCS	mapCS;
	};
	using mapNormalPS = FixedMAP<ps_type, mapNormalAdvStages,render_allocator>;
#else
	using mapNormalPS = FixedMAP<ps_type, mapNormalCS,render_allocator>;
#endif
#ifdef USE_DX11
	using mapNormalGS = FixedMAP<gs_type, mapNormalPS,render_allocator>;
	using mapNormalVS = FixedMAP<vs_type, mapNormalGS,render_allocator>;
#else //USE_DX11
	using mapNormalVS = FixedMAP<vs_type, mapNormalPS,render_allocator>;
#endif
	using mapNormal_T = mapNormalVS;
	using mapNormalPasses_T = mapNormal_T[SHADER_PASSES_MAX];



	// MATRIX
	using mapMatrixDirect = xr_vector<_MatrixItem,render_allocator::helper<_MatrixItem>::result>;
	struct mapMatrixItems
	{
		mapMatrixDirect visuals;
		xr_vector<dxRender_Visual*, render_allocator::helper<dxRender_Visual*>::result> particles;
	};
	using mapMatrixTextures = FixedMAP<STextureList*,mapMatrixItems,render_allocator>;
	using mapMatrixStates = FixedMAP<ID3DState*,mapMatrixTextures,render_allocator>;
	using mapMatrixCS = FixedMAP<R_constant_table*,mapMatrixStates,render_allocator>;
#ifdef USE_DX11
	struct	mapMatrixAdvStages
	{
		hs_type		hs;
		ds_type		ds;
		mapMatrixCS	mapCS;
	};
	using mapMatrixPS = FixedMAP<ps_type, mapMatrixAdvStages,render_allocator>;
#else
	using mapMatrixPS = FixedMAP<ps_type, mapMatrixCS,render_allocator>;
#endif
#ifdef USE_DX11
	using mapMatrixGS = FixedMAP<gs_type, mapMatrixPS,render_allocator>;
	using mapMatrixVS = FixedMAP<vs_type, mapMatrixGS,render_allocator>;
#else //USE_DX11
	using mapMatrixVS = FixedMAP<vs_type, mapMatrixPS,render_allocator>;
#endif
	using mapMatrix_T = mapMatrixVS;
	using mapMatrixPasses_T = mapMatrix_T[SHADER_PASSES_MAX];
	struct RecordedDrawGroups
	{
		xr_hash_set<const mapNormalItems*> Static;
		xr_hash_set<const mapMatrixItems*> Matrix;
		bool StaticComplete = false;
		bool MatrixComplete = false;
	};

	void InsertMatrixPasses(mapMatrixPasses_T (&Passes)[2], ShaderElement& Element, const bool* Mask, const _MatrixItem& Item);

	// Top level
	using mapSorted_T = FixedMAP<float,_MatrixItemS,render_allocator>;
	using mapSorted_Node = mapSorted_T::TNode;

	using mapHUD_T = FixedMAP<float, _MatrixItemS, render_allocator>;
	using mapHUD_Node = mapHUD_T::TNode;

	using mapLOD_T = FixedMAP<float,_LodItem,render_allocator>;
	using mapLOD_Node = mapLOD_T::TNode;

	struct StaticGraphOptions
	{
		Fvector Camera;
		float Fov;
		float FarPlane;
		float FogDistance;
		float FullDetailScale;
		float Discard;
		float LodA;
		float LodB;
		float DetailRange;
		u32 Phase;
		int OptimizationLevel;
		bool OptimizeShadows;
		bool Distortion;
		bool ClearBB;
		bool PassMask[3];

		bool operator==(const StaticGraphOptions&) const = default;
	};

#if RENDER == R_R4
	bool IsDynamicShadowVisualValuable(const Fsphere& Sphere, const Fvector& Center, const StaticGraphOptions& Options,
		int Optimization, bool IgnoreOptimization);
#endif

	struct StaticGraphQueues
	{
		mapNormalPasses_T mapNormalPasses[2];
#if RENDER == R_R1 || RENDER == R_R2
		void PrepareMuBatches(float Start, float End);
#endif
		mapSorted_T mapSorted;
		mapLOD_T mapLOD;
		mapSorted_T mapDistort;
#if RENDER != R_R1
		mapSorted_T mapWmark;
		mapSorted_T mapEmissive;
#endif
	};
};
