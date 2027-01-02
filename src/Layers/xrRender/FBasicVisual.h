#ifndef FBasicVisualH
#define FBasicVisualH
#pragma once

#include "../../xrEngine/vis_common.h"
#include "../../xrEngine/Fmesh.h"
#include "../../Include/xrRender/RenderVisual.h"

#define VLOAD_NOVERTICES		(1<<0)

// The class itself
class					CKinematicsAnimated;
class					CKinematics;
class					IParticleCustom;

struct IRender_Mesh	
{
	// format
	ref_geom					rm_geom;

	// verts
	IRHIBuffer* p_rm_Vertices;
	u32							vBase;
	u32							vCount;

	// indices
	IRHIBuffer* p_rm_Indices;
	u32							iBase;
	u32							iCount;
	u32							dwPrimitives;

	IRender_Mesh				()				{ p_rm_Vertices=nullptr; p_rm_Indices=nullptr;						}
	virtual ~IRender_Mesh		();
private:
	IRender_Mesh				(const IRender_Mesh& other);
	void	operator=			( const IRender_Mesh& other);
};

// The class itself
class ECORE_API dxRender_Visual :
	public IRenderVisual
{
public:
#ifdef _EDITOR
    ogf_desc					desc		;
#endif

	u32 LevelShaderId = 0;
	shared_str					dbg_name	;
	virtual shared_str	_BCL	getDebugName() { return dbg_name; }

public:
	// Common data for rendering
	u32							Type		;				// visual's type
	vis_data					vis			;				// visibility-data
	ref_shader					shader		;				// pipe state, shared

#if RENDER == R_R4
	// Conservative maximum world units per UV repeat for static level meshes.
	float UnitsPerUV = 0.f;
	xr_shared_ptr<u8> GetShadowLifetime()
	{
		auto Lifetime = ShadowLifetime.load(std::memory_order_acquire);
		if (!Lifetime)
		{
			auto NewLifetime = xr_make_shared<u8>(0);
			if (ShadowLifetime.compare_exchange_strong(Lifetime, NewLifetime))
			{
				Lifetime = std::move(NewLifetime);
			}
		}
		return Lifetime.get() == &InvalidShadowLifetime ? xr_shared_ptr<u8>{} : Lifetime;
	}
	void InvalidateShadowLifetime()
	{
		// Keep a pending deletion from acquiring a new lifetime during scene collection.
		ShadowLifetime.store(xr_shared_ptr<u8>(xr_shared_ptr<u8>{}, &InvalidShadowLifetime), std::memory_order_release);
	}
	void RestoreShadowLifetime() { ShadowLifetime.store({}, std::memory_order_release); }

private:
	static inline u8 InvalidShadowLifetime = 0;
	std::atomic<xr_shared_ptr<u8>> ShadowLifetime;

public:
#endif
	virtual void				Render						(float LOD)		{};		// LOD - Level Of Detail  [0..1], Ignored
	virtual void				Load						(const char* N, IReader *data, u32 dwFlags);
	virtual void				Release						();						// Shared memory release
	virtual void				Copy						(dxRender_Visual* from);
	virtual void				Spawn						()				{};
	virtual void				Depart						()				{};

	virtual vis_data&	_BCL	getVisData() { return vis;}
	virtual u32					getType()	 { return Type;}

	dxRender_Visual				();
	virtual ~dxRender_Visual		();
};

#endif // !FBasicVisualH
