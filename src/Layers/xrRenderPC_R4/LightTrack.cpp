// LightTrack.cpp: implementation of the CROS_impl class.
//
//////////////////////////////////////////////////////////////////////

#include "stdafx.h"
#include "LightTrack.h"
#include "../../Include/xrRender/LightTrace.h"
#include "../../xrEngine/EngineAPI.h"
#include "../../Include/xrRender/RenderVisual.h"
#include "../../xrEngine/xr_object.h"
#include "../../xrEngine/GameMtlLib.h"
#include "../../xrCore/Collision/xrCDB.h"
#include "../../xrCore/Collision/xr_collide_defs.h"

#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"

namespace
{
	struct SNoFoliageQuery
	{
		bool IgnoreFoliage;
		bool Hit;
	};

	bool NoFoliageRayCallback(const collide::rq_result& Result, void* Params)
	{
		SNoFoliageQuery* Query = static_cast<SNoFoliageQuery*>(Params);

		if (Query->IgnoreFoliage && Result.IsStatic() && Result.element >= 0)
		{
			const CDB::TRI& Triangle = Result.GetStatic()->tris[Result.element];
			const SGameMtl* Material = GMLib.GetMaterialByIdx(Triangle.material);
			if (Material != nullptr && (Material->Flags.test(SGameMtl::flPassable) || Material->Flags.test(SGameMtl::flActorObstacle)))
			{
				const char* Name = Material->m_Name.c_str();
				if (Name != nullptr && (!xr_strcmp(Name, "materials\\bush") || !xr_strcmp(Name, "materials\\bush_sux") ||
					!xr_strcmp(Name, "materials\\leaves") || !xr_strcmp(Name, "materials\\foliage")))
				{
					return true;
				}
			}
		}

		Query->Hit = true;
		return false;
	}
}

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////
CROS_impl::CROS_impl	()
{
	approximate.set		( 0,0,0 );
	dwFrame				= u32(-1);
	dwFrameSmooth = u32(-1);
	shadow_gen_frame = u32(-1);
	shadow_recv_frame	= u32(-1);
	shadow_recv_slot	= -1;

	result_count		= 0;
	result_iterator		= 0;
	result_frame		= u32(-1);
	result_sun			= 0;
	hemi_value			= 0.5f;
	hemi_smooth			= 0.5f;
	sun_value			= 0.2f;
	sun_smooth			= 0.2f;

	for (int Iter = 0; Iter < 6; Iter++)
	{
		hemi_cube[Iter]			= 1.0f;
		hemi_cube_smooth[Iter]	= 1.0f;
	}

	last_position.set( 0.0f, 0.0f, 0.0f );
	ticks_to_update		= 0;
	sky_rays_uptodate	= 0;
	smooth_avg_dir = avg_dir = smooth_avg_color = avg_color = last_position;

	MODE = IRender_ObjectSpecific::TRACE_ALL;
}

void CROS_impl::add(light* source)
{
	for (auto& I : track)
	{
		if (source == I.source)
		{
			I.frame_touched = Device.dwFrame;
			return;
		}
	}

	track.push_back(Item());
	Item& L = track.back();

	L.frame_touched = Device.dwFrame;
	L.source = source;

	L.cache.verts[0].set(0, 0, 0);
	L.cache.verts[1].set(0, 0, 0);
	L.cache.verts[2].set(0, 0, 0);

	L.test = 0.f;
	L.energy = 0.f;
}

IC bool pred_energy(const CROS_impl::Light& L1, const CROS_impl::Light& L2)
{
	if (L1.source->flags.bStatic > L2.source->flags.bStatic)
	{
		return true;
	}
	else if (L1.source->flags.bStatic < L2.source->flags.bStatic) 
	{
		return false;
	}

	return L1.energy > L2.energy;
}

#pragma warning(push)
#pragma warning(disable:4305)

// const float		hdir		[lt_hemisamples][3] = 
// {
// 	{0.00000,	1.00000,	0.00000	},
// 	{0.52573,	0.85065,	0.00000	},
// 	{0.16246,	0.85065,	0.50000	},
// 	{-0.42533,	0.85065,	0.30902	},
// 	{-0.42533,	0.85065,	-0.30902},
// 	{0.16246,	0.85065,	-0.50000},
// 	{0.89443,	0.44721,	0.00000	},
// 	{0.27639,	0.44721,	0.85065	},
// 	{-0.72361,	0.44721,	0.52573	},
// 	{-0.72361,	0.44721,	-0.52573},
// 	{0.27639,	0.44721,	-0.85065},
// 	{0.68819,	0.52573,	0.50000	},
// 	{-0.26287,	0.52573,	0.80902	},
// 	{-0.85065,	0.52573,	-0.00000},
// 	{-0.26287,	0.52573,	-0.80902},
// 	{0.68819,	0.52573,	-0.50000},
// 	{0.95106,	0.00000,	0.30902	},
// 	{0.58779,	0.00000,	0.80902	},
// 	{-0.00000,	0.00000,	1.00000	},
// 	{-0.58779,	0.00000,	0.80902	},
// 	{-0.95106,	0.00000,	0.30902	},
// 	{-0.95106,	0.00000,	-0.30902},
// 	{-0.58779,	0.00000,	-0.80902},
// 	{0.00000,	0.00000,	-1.00000},
// 	{0.58779,	0.00000,	-0.80902},
// 	{0.95106,	0.00000,	-0.30902}
// };

const float		hdir		[lt_hemisamples][3] = 
{
	{-0.26287,	0.52573,	0.80902	},
	{0.27639,	0.44721,	0.85065	},
	{-0.95106,	0.00000,	0.30902	},
	{-0.95106,	0.00000,	-0.30902},
	{0.58779,	0.00000,	-0.80902},
	{0.58779,	0.00000,	0.80902	},

	{-0.00000,	0.00000,	1.00000	},
	{0.52573,	0.85065,	0.00000	},
	{-0.26287,	0.52573,	-0.80902},
	{-0.42533,	0.85065,	0.30902	},
	{0.95106,	0.00000,	0.30902	},
	{0.95106,	0.00000,	-0.30902},
	

	{0.00000,	1.00000,	0.00000	},
	{-0.58779,	0.00000,	0.80902	},
	{-0.72361,	0.44721,	0.52573	},
	{-0.72361,	0.44721,	-0.52573},
	{-0.58779,	0.00000,	-0.80902},
	{0.16246,	0.85065,	-0.50000},

	{0.89443,	0.44721,	0.00000	},
	{-0.85065,	0.52573,	-0.00000},
	{0.16246,	0.85065,	0.50000	},
	{0.68819,	0.52573,	-0.50000},
	{0.27639,	0.44721,	-0.85065},
	{0.00000,	0.00000,	-1.00000},

	{-0.42533,	0.85065,	-0.30902},
	{0.68819,	0.52573,	0.50000	},
};
#pragma warning(pop)

//inline CROS_impl::CubeFaces CROS_impl::get_cube_face(Fvector3& dir)
//{
//	float x2 = dir.x*dir.x;
//	float y2 = dir.y*dir.y;
//	float z2 = dir.z*dir.z;
//
//	if (x2 >= y2 + z2)
//	{
//		return (dir.x > 0) ? CUBE_FACE_POS_X : CUBE_FACE_NEG_X;
//	}
//	else if (y2 >= z2 + x2)
//	{
//		return (dir.y > 0) ? CUBE_FACE_POS_Y : CUBE_FACE_NEG_Y;
//	}
//	/*else*/
//	return (dir.z > 0) ? CUBE_FACE_POS_Z : CUBE_FACE_NEG_Z;
//}

inline void CROS_impl::accum_hemi(float* hemi_cube, Fvector3& dir, float scale)
{
	if (dir.x>0)
		hemi_cube[CUBE_FACE_POS_X] +=  dir.x * scale;
	else
		hemi_cube[CUBE_FACE_NEG_X] -=  dir.x * scale;	//	dir.x <= 0

	if (dir.y>0)
		hemi_cube[CUBE_FACE_POS_Y] +=  dir.y * scale;
	else
		hemi_cube[CUBE_FACE_NEG_Y] -=  dir.y * scale;	//	dir.y <= 0

	if (dir.z>0)
		hemi_cube[CUBE_FACE_POS_Z] +=  dir.z * scale;
	else
		hemi_cube[CUBE_FACE_NEG_Z] -=  dir.z * scale;	//	dir.z <= 0
}

//////////////////////////////////////////////////////////////////////////
void	CROS_impl::update	(IRenderable* O)
{
	// clip & verify
	CObject* Object = dynamic_cast<CObject*>(O);
	CRender& Scene = Object != nullptr && Object->OwningLevel().Services.Renderer != nullptr ? *static_cast<CRender*>(Object->OwningLevel().Services.Renderer) : RImplementation;
	const u32 Revision = Scene.Lights.Revision.load(std::memory_order_acquire);
	if					(dwFrame==Device.dwFrame && LightsRevision == Revision)			return;
	dwFrame				= Device.dwFrame;
	LightsRevision = Revision;
	if					(0==O)								return;
	if					(0==O->renderable.visual)			{ lights.clear(); track.clear(); return; }
	VERIFY				(dynamic_cast<CROS_impl*>			(O->renderable_ROS()));
	//float	dt			=	Device.fTimeDelta;

	CObject*	_object	= dynamic_cast<CObject*>	(O);
	if (_object != nullptr && _object->getDestroy())
		return;

	// select sample, randomize position inside object
	vis_data &vis = O->renderable.visual->getVisData();

	Fvector	position; O->renderable.xform.transform_tiny(position, vis.sphere.P);
	position.y += .3f * vis.sphere.R;

	Fvector	direction;	direction.random_dir();
//.			position.mad(direction,0.25f*radius);
//.			position.mad(direction,0.025f*radius);

	//function call order is important at least for r1
	for (size_t i = 0; i < NUM_FACES; ++i)
	{
		hemi_cube[i] = 0;
	}

	bool	bFirstTime	=	(0==result_count);
	calc_sun_value			(position, _object)	;
	calc_sky_hemi_value		(position, _object)	;

	prepare_lights			(position, O)	;

	// Process ambient lighting and approximate average lighting
	// Process our lights to find average luminescences
	CEnvDescriptor*	descP	=	_object != nullptr && _object->OwningLevel().Services.Environment != nullptr ? _object->OwningLevel().Services.Environment->CurrentEnv : g_pGamePersistent->Environment().CurrentEnv;
	if (descP == nullptr)
		return; // no environment loaded (degraded/sandbox level)
	CEnvDescriptor&	desc	=	*descP;

	Fvector accum = {
		desc.ambient.x,
		desc.ambient.y,
		desc.ambient.z 
	};

	Fvector hemi = { 
		desc.hemi_color.x, 
		desc.hemi_color.y, 
		desc.hemi_color.z 
	};

	Fvector sun_ = {
		desc.sun_color.x,
		desc.sun_color.y,
		desc.sun_color.z
	};

	hemi.mul(MODE & IRender_ObjectSpecific::TRACE_HEMI ? hemi_smooth : .2f);
	sun_.mul(MODE & IRender_ObjectSpecific::TRACE_SUN ? sun_smooth : .2f);

	accum.add(hemi);
	accum.add(sun_);

	float avg_weingh = EPS_L;

	avg_dir = Fidentity.c;
	avg_color = Fidentity.c;

	avg_dir.mad(smooth_avg_dir, avg_weingh);

	if (MODE & IRender_ObjectSpecific::TRACE_LIGHTS)
	{
		Fvector lacc = { 0,0,0 };

		float hemi_cube_light[NUM_FACES] = {0,0,0,0,0,0};

		for (const auto& lit : lights)
		{
			light* L = lit.source;

			float d = L->position.distance_to(position);

			if (LightingModeIsDynamicRender() && !L->flags.bStatic)
			{
				if (L->flags.bActive)
				{
					avg_weingh += lit.energy;

					avg_color.mad
					(
						{ 
							L->color.r, 
							L->color.g,
							L->color.b
						},
						lit.energy
					);

					avg_dir.mad(L->position, lit.energy);
				}

				continue;
			}

			float a = LightingModeIsStaticRender() ?
				clampr(1.f - d / (L->range + EPS), 0.f, 1.f) * (L->flags.bStatic ? 1.f : 2.f) :
				(1 / (L->attenuation0 + L->attenuation1 * d + L->attenuation2 * d * d) - d * L->falloff) * (L->flags.bStatic ? 1.f : 2.f);
			a = (a > 0) ? a : 0.0f;

			Fvector3 dir { };
			dir.sub(L->position, position);
			dir.normalize_safe();

			//multiply intensity on attenuation and accumulate result in hemi cube face
			float koef = (lit.color.r + lit.color.g + lit.color.b) / 3.0f * a
				* ps_r2_dhemi_light_scale;

			accum_hemi(hemi_cube_light, dir, koef);
			lacc.x += lit.color.r * a;
			lacc.y += lit.color.g * a;
			lacc.z += lit.color.b * a;
		}

		if (LightingModeIsDynamicRender())
		{
		const float	minHemiValue = 1 / 255.f;
		float hemi_light = (lacc.x + lacc.y + lacc.z) / 3.0f * ps_r2_dhemi_light_scale;

		hemi_value += hemi_light;
		hemi_value = std::max(hemi_value, minHemiValue);

		for (size_t i = 0; i < NUM_FACES; ++i)
		{
			hemi_cube[i] += hemi_cube_light[i]*(1-ps_r2_dhemi_light_flow) + ps_r2_dhemi_light_flow*hemi_cube_light[(i+NUM_FACES/2)%NUM_FACES];
			hemi_cube[i] = std::max(hemi_cube[i], minHemiValue);
		}
		}


		accum.add(lacc);
	}
	else
	{
		accum.set(.1f, .1f, .1f);
	}

	//avg_color.div(std::max(EPS_L, avg_weingh));
	avg_dir.div(std::max(EPS_L, avg_weingh));

	if (bFirstTime)
	{
		hemi_smooth = hemi_value;
		CopyMemory(hemi_cube_smooth, hemi_cube, NUM_FACES * sizeof(float));
		smooth_avg_color = avg_color;
		smooth_avg_dir = avg_dir;
	}

	update_smooth();
	approximate = accum;
}


//	Update ticks settings
static const s32 s_iUTFirstTimeMin = 1;
static const s32 s_iUTFirstTimeMax = 1;
static const s32 s_iUTPosChangedMin = 3;
static const s32 s_iUTPosChangedMax = 6;
static const s32 s_iUTIdleMin = 10;
static const s32 s_iUTIdleMax = 20;

void CROS_impl::smart_update(IRenderable* O)
{
	if (!O) return;
	if (0 == O->renderable.visual) return;

	--ticks_to_update;

	Fvector	position;
	VERIFY(dynamic_cast<CROS_impl*>	(O->renderable_ROS()));

	vis_data& vis = O->renderable.visual->getVisData();
	O->renderable.xform.transform_tiny(position, vis.sphere.P);

	float tickScale = position.distance_to_sqr(Device.vCameraPosition) - 100.0f;
	tickScale = clampr(tickScale / 3.0f, 0.0f, 100.0f);

	if (ticks_to_update <= 0)
	{
		update(O);
		last_position = position;

		if (result_count < lt_hemisamples)
		{
			ticks_to_update = ::Random.randI(s_iUTFirstTimeMin, s_iUTFirstTimeMax + 1);
		}
		else if (sky_rays_uptodate < lt_hemisamples)
		{
			ticks_to_update = ::Random.randI(s_iUTPosChangedMin, s_iUTPosChangedMax + 1);
		}
		else
		{
			ticks_to_update = s32(::Random.randF(s_iUTIdleMin, s_iUTIdleMax) * tickScale) + 1;
		}
	}
	else
	{
		if (!last_position.similar(position, 0.15))
		{
			sky_rays_uptodate = 0;
			update(O);

			last_position = position;

			if (result_count < lt_hemisamples)
			{
				ticks_to_update = ::Random.randI(s_iUTFirstTimeMin, s_iUTFirstTimeMax + 1);
			}
			else
			{
				ticks_to_update = ::Random.randI(s_iUTPosChangedMin, s_iUTPosChangedMax + 1);
			}
		}
	}
}


extern float ps_r2_lt_smooth;

// hemi & sun: update and smooth
void CROS_impl::update_smooth(IRenderable* O)
{
	CObject* Object = dynamic_cast<CObject*>(O);
	CRender& Scene = Object != nullptr && Object->OwningLevel().Services.Renderer != nullptr ? *static_cast<CRender*>(Object->OwningLevel().Services.Renderer) : RImplementation;
	const u32 Revision = Scene.Lights.Revision.load(std::memory_order_acquire);
	if (dwFrameSmooth == Device.dwFrame && Revision == LightsRevision)
	{
		return;
	}

	dwFrameSmooth = Device.dwFrame;

	if (LightingModeIsStaticRender())
	{
		if (O && (!result_count || Revision != LightsRevision)) update(O);
		else if (!O && Revision != LightsRevision)
		{
			track.clear();
			lights.clear();
		}
		LightsRevision = Revision;
	}
	else
		smart_update(O);

	float l_f = clampr(Device.fTimeDelta * ps_r2_lt_smooth, 0.f, 1.f);

	hemi_smooth += (hemi_value - hemi_smooth) * l_f;
	sun_smooth += (sun_value - sun_smooth) * l_f;

	for (size_t i = 0; i < NUM_FACES; ++i)
	{
		hemi_cube_smooth[i] += (hemi_cube[i] - hemi_cube_smooth[i]) * l_f;
	}

	l_f = std::min(1.0f, Device.fTimeDelta * 10.0f);
	
	if (smooth_avg_color.square_magnitude() < EPS)
	{
		smooth_avg_dir = avg_dir;
	}

	smooth_avg_color = smooth_avg_color.lerp(smooth_avg_color, avg_color, l_f);
	smooth_avg_dir = smooth_avg_dir.lerp(smooth_avg_dir, avg_dir, l_f);
}

void CROS_impl::calc_sun_value(Fvector& position, CObject* _object)
{

	CRender& Scene = _object != nullptr && _object->OwningLevel().Services.Renderer != nullptr ? *static_cast<CRender*>(_object->OwningLevel().Services.Renderer) : RImplementation;
	light* sun = (light*)Scene.Lights.sun_adapted._get();
	if (sun == nullptr)
	{
		// Scenes without a sun light (e.g. procedural sandbox levels): treat as
		// fully sunlit instead of dereferencing a null light.
		sun_value = 1.f;
		return;
	}
	if (MODE & IRender_ObjectSpecific::TRACE_SUN) 
	{
		if (--result_sun < 0)
		{
			result_sun += ::Random.randI(lt_hemisamples / 4, lt_hemisamples / 2);
			Fvector	direction; direction.set(sun->direction).invert().normalize();
			CObjectSpace& collision = _object != nullptr ? _object->OwningLevel().ObjectSpace : g_pGameLevel->ObjectSpace;

			if (_object != nullptr && _object->renderable.pROS_IgnoreFoliage)
			{
				SNoFoliageQuery Query = { true, false };
				collide::rq_results RQR;
				collide::ray_defs RD(position, direction, 500.f, CDB::OPT_CULL, collide::rqtBoth);
				collision.RayQuery(RQR, RD, NoFoliageRayCallback, &Query, nullptr, _object);
				sun_value = Query.Hit ? 0.f : 1.f;
			}
			else
			{
				sun_value = !(collision.RayTest(position, direction, 500.f, collide::rqtBoth, &cache_sun, _object)) ? 1.f : 0.f;
			}
		}
	}
}

void CROS_impl::calc_sky_hemi_value(Fvector& position, CObject* _object)
{
	// hemi-tracing
	if	(MODE & IRender_ObjectSpecific::TRACE_HEMI)	
	{
	
		sky_rays_uptodate	+= ps_r2_dhemi_count;
		sky_rays_uptodate	= std::min(sky_rays_uptodate, lt_hemisamples);
		CObjectSpace& collision = _object != nullptr ? _object->OwningLevel().ObjectSpace : g_pGameLevel->ObjectSpace;

		for (u32 it=0; it<(u32)ps_r2_dhemi_count;	it++)		{	// five samples per one frame
			u32	sample		=	0				;
			if	(result_count<lt_hemisamples)	{ sample=result_count; result_count++;							}
			else								{ sample=(result_iterator%lt_hemisamples); result_iterator++;	}

			// take sample
			Fvector	direction;	direction.set	(hdir[sample][0],hdir[sample][1],hdir[sample][2]).normalize	();
			if (_object != nullptr && _object->renderable.pROS_IgnoreFoliage)
			{
				SNoFoliageQuery Query = { true, false };
				collide::rq_results RQR;
				collide::ray_defs RD(position, direction, 50.f, CDB::OPT_CULL, collide::rqtStatic);
				collision.RayQuery(RQR, RD, NoFoliageRayCallback, &Query, nullptr, _object);
				result[sample] = !Query.Hit;
			}
			else
			{
				result[sample]	=	!collision.RayTest(position,direction,50.f,collide::rqtStatic,&cache[sample],_object);
			}
			//	Msg				("%d:-- %s",sample,result[sample]?"true":"false");
		}
	}
	// hemi & sun: update and smooth
	//	float	l_f				=	dt*lt_smooth;
	//	float	l_i				=	1.f-l_f;
	int		_pass			=	0;
	for (int it=0; it<result_count; it++)	if (result[it])	_pass	++;
	hemi_value				=	float	(_pass)/float(result_count?result_count:1);
	// R1 uses the raw sky visibility: the sky scale is tuned for the dynamic hemi
	if (LightingModeIsDynamicRender())
	{
		hemi_value *= ps_r2_dhemi_sky_scale;
	}
	else
	{
		hemi_value *= 2;
	}

	for (int it=0; it<result_count; it++)
	{
		if (result[it])
		{
			accum_hemi(hemi_cube, Fvector3().set(hdir[it][0], hdir[it][1], hdir[it][2]), ps_r2_dhemi_sky_scale);
		}
	}
}

void CROS_impl::prepare_lights(Fvector& _p, IRenderable* O)
{
	CObject* _object = dynamic_cast<CObject*>(O);
	CRender& Scene = _object != nullptr && _object->OwningLevel().Services.Renderer != nullptr ? *static_cast<CRender*>(_object->OwningLevel().Services.Renderer) : RImplementation;
	float dt = Device.fTimeDelta * 5.0f;

	vis_data &vis = O->renderable.visual->getVisData();
	float radius; radius = vis.sphere.R;

	Fvector position; _object->Center(position);

	// light-tracing
	BOOL bTraceLights = MODE & IRender_ObjectSpecific::TRACE_LIGHTS;

	if ((!O->renderable_ShadowGenerate()) && (!O->renderable_ShadowReceive()))
	{
		bTraceLights = FALSE;
	}

	ESPATIAL_TYPE FindMask = bTraceLights ? (LightingModeIsStaticRender() ? ESPATIAL_TYPE::LIGHTSOURCE : ESPATIAL_TYPE::LIGHTSOURCEHEMI) : ESPATIAL_TYPE::NONE;

	if (position.distance_to_sqr(Device.vCameraPosition_saved) < 400)
	{
		FindMask |= ESPATIAL_TYPE::LIGHTSOURCE;
	}

	if (FindMask != ESPATIAL_TYPE::NONE)
	{
		Fvector bb_size = { radius,radius,radius };

		_object->OwningLevel().ObjectSpace.GetSpatialDatabase()->q_box(Scene.lstSpatial, 0, FindMask, position, bb_size);

		for (const auto& o_it : Scene.lstSpatial)
		{
			ISpatial* spatial = o_it.get();
			light* source = (light*)(spatial->dcast_Light());

			float R = radius + source->range;

			if (position.distance_to(source->position) < R)
			{
				if (LightingModeIsStaticRender() || (spatial->type & ESPATIAL_TYPE::LIGHTSOURCEHEMI) == ESPATIAL_TYPE::LIGHTSOURCEHEMI || !source->flags.bStatic)
				{
					add(source);
				}
			}
		}

		// Trace visibility
		lights.clear();

		float traceR = radius * .5f;

		for (s32 id = 0; id < s32(track.size()); id++)
		{
			auto I = track.begin() + id;

			if (I->frame_touched != Device.dwFrame)
			{ 
				track.erase(I);
				id--;

				continue; 
			}

			// Trace visibility
			Fvector P, D;
			float amount = 1.0f;

			light* xrL = I->source;
			Fvector LP = xrL->position;

			if (LightingModeIsStaticRender())
			{
				P.sub(LP, position);
				if (P.square_magnitude() > EPS_L)
				{
					P.normalize();
					Fvector R;
					R.setHP(Random.randF(PI_MUL_2), Random.randF(PI_MUL_2));
					if (P.dotproduct(R) < 0.0f)
						R.mul(-1.0f);
					P.mad(position, R, traceR);
				}
				else
				{
					P = LP;
				}
			}
			else
			{
				_object->Center(P);
			}

			// point/spot
			float f;
			const bool validTrace = LightTrackDetail::BuildLightTrace(LP, P, LP, D, f);

			if (validTrace && !xrL->flags.bStatic && xrL->flags.type == xrL->SPOT && D.dotproduct(xrL->direction) < cos(xrL->cone * 0.5f))
			{
				amount = -1.0f;
			}
			else if (validTrace && f > 0.2f && (xrL->flags.bStatic || xrL->flags.bShadow))
			{
				if (_object->OwningLevel().ObjectSpace.RayTest(LP, D, f - 0.2f, collide::rqtStatic, &I->cache, _object))
				{
					amount = -Device.fTimeDelta;
				}
			}

			I->test += amount;
			clamp(I->test, 0.0f, 1.f);

			amount = I->test > 0.0f ? clampr(1.0f - f / (xrL->range + radius), 0.0f, 1.0f) : 0.0f;
			I->energy += clampr(amount - I->energy, -dt, dt);

			float E = I->energy * xrL->color.intensity();

			if (E > EPS) 
			{
				lights.push_back(CROS_impl::Light());
				CROS_impl::Light*  L = &lights.back();

				L->source = xrL;

				//if (!xrL->flags.bStatic) 
				//{
				//	L->energy = I->energy * 0.75f;
				//}
				//else
				{
					L->energy = clampr(I->energy, 0.0f, 1.f);
				}

				L->color.mul_rgb(xrL->color, L->energy);
			}
		}

		if (LightingModeIsStaticRender())
		{
		light* sun = (light*)Scene.Lights.sun_adapted._get();
		if (sun != nullptr)
		{
			// Sun
			float E = sun_smooth * sun->color.intensity();
			if (E > EPS)
			{
				// Select light
				lights.push_back(CROS_impl::Light());
				CROS_impl::Light& L = lights.back();
				L.source = sun;
				L.color.mul_rgb(sun->color, sun_smooth / 2);
				L.energy = sun_smooth;
			}
		}
		}
		// Sort lights by importance - important for R1-shadows
		std::sort(lights.begin(), lights.end(), pred_energy);
	}
}
