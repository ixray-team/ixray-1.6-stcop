#include "stdafx.h"
#include "../../xrEngine/_d3d_extensions.h"
#include "../../xrEngine/xrLevel.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../utils/xrLevelBuilder/xrLC/Light/R_light.h"
#include "Light_DB.h"
#include "../xrRenderPC_R4/r1_LightPPA.h"

CLight_DB::CLight_DB()
{
}

CLight_DB::~CLight_DB()
{
}

void CLight_DB::Load			(IReader *fs) 
{
	IReader* F	= 0;

	// Lights itself
	sun_original		= nullptr;
	sun_adapted			= nullptr;

	rain_light			= new light;
	rain_light->LightOwner = this;
	rain_light->set_type(IRender_Light::DIRECT);

	{
		F				= fs->open_chunk		(fsL_LIGHT_DYNAMIC);

		u32 size		= F->length();
		u32 element		= sizeof(Flight)+4;
		u32 count		= size/element;
		VERIFY			(count*element == size);
		v_static.reserve(count);
		for (u32 i=0; i<count; i++) 
		{
			Flight		Ldata;
			light*		L				= Create	();
			L->flags.bStatic			= true;
			L->set_type					(IRender_Light::POINT);

			L->set_shadow(LightingModeIsDynamicRender());
			u32 controller				= 0;
			F->r						(&controller,4);
			F->r						(&Ldata,sizeof(Flight));
			if (Ldata.type==D3DLIGHT_DIRECTIONAL)	{
				Fvector tmp_R;		tmp_R.set(1,0,0);

				// directional (base)
				sun_original		= L;
				L->set_type			(IRender_Light::DIRECT);
				L->set_shadow		(true);
				L->direction.set(Ldata.direction);
				L->right.set(tmp_R);
				// copy to env-sun
				sun_adapted			=	L		= Create();
				L->flags.bStatic	=	true;
				L->set_type			(IRender_Light::DIRECT);
				L->set_shadow		(true);
				L->direction.set(Ldata.direction);
				L->right.set(tmp_R);
			}
			else
			{
				Fvector tmp_D,tmp_R;
				tmp_D.set			(0,0,-1);	// forward
				tmp_R.set			(1,0,0);	// right

				// point
				v_static.push_back	(L);
				L->position.set(Ldata.position);
				L->direction.set(tmp_D);
				L->right.set(tmp_R);
				L->range = Ldata.range;
				L->color.set(Ldata.diffuse);
				L->set_active(true);
			}
		}

		F->close			();
	}
	R_ASSERT2(sun_original && sun_adapted,"Where is sun?");

	// fake spot
	/*
	if (0)
	{
		Fvector	P;			P.set(-5.58f,	-0.00f + 2, -3.63f);
		Fvector	D;			D.set(0,-1,0);
		light*	fake		= Create();
		fake->set_type		(IRender_Light::SPOT);
		fake->set_color		(1,1,1);
		fake->set_cone		(deg2rad(60.f));
		fake->set_direction	(D);
		fake->set_position	(P);
		fake->set_range		(3.f);
		fake->set_active	(true);
	}
	*/
}

void	CLight_DB::LoadHemi	()
{
	if (LightingModeIsStaticRender()) return;

	string_path fn_game;
	if ( FS.exist( fn_game, "$level$", "build.lights" ) )
	{
		IReader *F	= FS.r_open( fn_game );

		{
			IReader* chunk = F->open_chunk(1);//Hemispheric light chunk
			
			if (chunk)
			{
				u32 size		= chunk->length();
				u32 element		= sizeof(R_Light);
				u32 count		= size/element;
				VERIFY			(count*element == size);
				v_hemi.reserve(count);
				for (u32 i=0; i<count; i++) 
				{
					R_Light		Ldata;

					chunk->r(&Ldata, sizeof(R_Light));

					if (Ldata.type == D3DLIGHT_POINT)
					//if (Ldata.type!=0)
					{
						light*		L				= Create	();
						L->SpatialComponent->type = ESPATIAL_TYPE::LIGHTSOURCEHEMI;
						L->flags.bStatic			= true;
						L->set_type					(IRender_Light::POINT);

						Fvector tmp_D,tmp_R;
						tmp_D.set			(0,0,-1);	// forward
						tmp_R.set			(1,0,0);	// right

						// point
						v_hemi.push_back(L);
						L->position.set(Ldata.position);
						L->direction.set(tmp_D);
						L->right.set(tmp_R);
						L->range = Ldata.range;
						L->color.set(Ldata.diffuse.x, Ldata.diffuse.y, Ldata.diffuse.z, 1.f);
						L->set_active(true);
						L->set_attenuation_params(Ldata.attenuation0, Ldata.attenuation1, Ldata.attenuation2, Ldata.falloff);
					}
				}

				chunk->close			();
			}
		}

		FS.r_close(F);
	}
	Revision.fetch_add(1, std::memory_order_release);
}

void CLight_DB::LoadEditor()
{
	xr_delete(rain_light);
	rain_light = new light;
	rain_light->LightOwner = this;
	rain_light->set_type(IRender_Light::DIRECT);

	const Fvector Right = { 1.f, 0.f, 0.f };
	const Fvector Down = { 0.f, -1.f, 0.f };

	light* L = Create();
	L->flags.bStatic = true;
	L->set_type(IRender_Light::DIRECT);
	L->set_shadow(true);
	L->direction.set(Down);
	L->right.set(Right);
	sun_original = L;

	L = Create();
	L->flags.bStatic = true;
	L->set_type(IRender_Light::DIRECT);
	L->set_shadow(true);
	L->direction.set(Down);
	L->right.set(Right);
	sun_adapted = L;
	Revision.fetch_add(1, std::memory_order_release);
}

void			CLight_DB::Unload	()
{
	v_static.clear			();
	v_hemi.clear			();
	sun_original.destroy	();
	sun_adapted.destroy		();

	if (rain_light)
	{
		rain_light->destroy(false);
		rain_light = nullptr;
	}
	Revision.fetch_add(1, std::memory_order_release);
}

light*			CLight_DB::Create	()
{
	light*	L			= new light	();
	L->flags.bStatic	= false;
	L->flags.bActive	= false;
	L->flags.bShadow	= true;
	L->LightOwner = this;
	Revision.fetch_add(1, std::memory_order_release);
	return				L;
}


void CLight_DB::add_light(light* L)
{
	if (!RImplementation.IsScopeViewPass())
	{
		if (Device.dwFrame == L->frame_render)
		{
			return;
		}
		L->frame_render = Device.dwFrame;
	}
	else
	{
		if (L->flags.bHudMode)
		{
			return;
		}

		if (L->flags.type == IRender_Light::SPOT && L->flags.HasBeamParams && L->ignore_object &&
			g_pGameLevel && L->ignore_object == g_pGameLevel->CurrentViewEntity())
		{
			L->xform_calc();
			package.v_spot.push_back(L);
			return;
		}

		if (L->flags.bShadow && !RImplementation.o.noshadows)
		{
			return;
		}
	}
	if (LightingModeIsStaticRender())
	{
		CSector* S = (CSector*)L->SpatialComponent->sector;
		if (L->flags.bStatic || !ps_r1_flags.test(R1FLAG_DLIGHTS) || !S)
			return;
		if (RImplementation.SectorsCount() > 1)
		{
			if (PortalTraverser.i_marker != S->r_marker)
				return;
			const Fsphere& sphere = L->SpatialComponent->sphere;
			if (std::none_of(S->r_frustums.begin(), S->r_frustums.end(), [&](CFrustum& F) { return F.testSphere_dirty(sphere.P, sphere.R); }))
				return;
		}
		RImplementation.L_Dynamic->add(L);
		return;
	}
	if (RImplementation.o.noshadows)
	{
		L->flags.bShadow = false;
	}

	if (L->flags.bStatic && !ps_r2_ls_flags.test(R2FLAG_R1LIGHTS))
	{
		return;
	}

	if (Device.vCameraPosition.distance_to_sqr(L->SpatialComponent->sphere.P) > _sqr(g_pGamePersistent->Environment().CurrentEnv->fog_distance))
	{
		return;
	}

	if (!L->has_light_visible_from_sectors())
	{
		return;
	}

	L->export_(package);
}

void			CLight_DB::Update			()
{
	// set sun params
	if (sun_original && sun_adapted)
	{
		light*	_sun_original		= (light*) sun_original._get();
		light*	_sun_adapted		= (light*) sun_adapted._get();
		CEnvDescriptorMixer* pCurEnv	= g_pGamePersistent->Environment().CurrentEnv;
		// A procedural level can run frames where no environment descriptor has been
		// mixed yet, or a bad weather frame yields a degenerate sun direction - use a
		// safe straight-down sun instead of dereferencing a null/NaN one.
		if (pCurEnv == nullptr || !_valid(pCurEnv->sun_dir) || pCurEnv->sun_dir.square_magnitude() < 1e-6f)
		{
			Fvector safeSun = { 0.f, -1.f, 0.f };
			Fvector safePosition;
			safePosition.mad(Device.vCameraPosition, safeSun, -500.f);
			_sun_original->set_rotation(safeSun, _sun_original->right);
			_sun_original->set_position(safePosition);
			_sun_adapted->set_rotation(safeSun, _sun_adapted->right);
			_sun_adapted->set_position(safePosition);
			return;
		}
		CEnvDescriptor&	E			= *pCurEnv;
		VERIFY						(_valid(E.sun_dir));
#ifdef DEBUG
		if(E.sun_dir.y>=0)
		{
//			Log("sect_name", E.sect_name.c_str());
			Log("E.sun_dir", E.sun_dir);
			Msg("E.wind_direction %f",E.wind_direction);
			Msg("E.wind_velocity %f",E.wind_velocity);
			Log("E.sun_color",E.sun_color);
			Log("E.rain_color",E.rain_color);
			Msg("E.rain_density %f",E.rain_density);
			Msg("E.fog_distance %f",E.fog_distance);
			Msg("E.fog_density %f",E.fog_density);
			Log("E.fog_color",E.fog_color);
			Msg("E.far_plane %f",E.far_plane);
			Msg("E.sky_rotation %f",E.sky_rotation);
			Log("E.sky_color",E.sky_color);
		}
#endif

		VERIFY2						(E.sun_dir.y<0,"Invalid sun direction settings in evironment-config");
		Fvector						OD,OP,AD,AP;
		OD.set						(E.sun_dir).normalize			();
		OP.mad						(Device.vCameraPosition,OD,-500.f);
		AD.set(0,-.75f,0).add		(E.sun_dir);

		// for some reason E.sun_dir can point-up
		int		counter = 0;
		while	(AD.magnitude()<0.001 && counter<10)	{
			AD.add(E.sun_dir); counter++;
		}
		AD.normalize				();
		AP.mad						(Device.vCameraPosition,AD,-500.f);
		sun_original->set_rotation	(OD,_sun_original->right	);
		sun_original->set_position	(OP);
		sun_original->set_color		(E.sun_color.x,E.sun_color.y,E.sun_color.z);
		sun_original->set_range		(600.f);
		sun_adapted->set_rotation	(AD, _sun_adapted->right	);
		sun_adapted->set_position	(AP		);
		sun_adapted->set_color		(E.sun_color.x*ps_r2_sun_lumscale,E.sun_color.y*ps_r2_sun_lumscale,E.sun_color.z*ps_r2_sun_lumscale);
		sun_adapted->set_range		(600.f	);
		
		if (!::Render->is_sun_static() && !EngineExternal().ShadowOfChernobylMode())
		{
			sun_adapted->set_rotation(OD, _sun_original->right);
			sun_adapted->set_position (OP);
		}
	}

	// Clear selection
	package.clear	();
}
