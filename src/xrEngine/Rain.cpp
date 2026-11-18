#include "stdafx.h"

#include "Rain.h"
#include "IGame_Persistent.h"
#include "Environment.h"
#include "Editor/XrEditorSceneInterface.h"

#include "Render.h"
#include "IGame_Level.h"
#include "../xrCore/Collision/xr_area.h"
#include "xr_object.h"

ENGINE_API bool bIsRaindropCollision = false;
ENGINE_API bool bIsSndOnRoof = false;

namespace
{
	constexpr float RainFadeDuration = 5.f;
	constexpr float LightRainDensity = 0.25f;

	float RainFade(float Density)
	{
		return clampr(Density / LightRainDensity, 0.f, 1.f);
	}
}

CEffect_Rain::CEffect_Rain()
{
	snd_Ambient.create("ambient\\rain", st_Effect, sg_Undefined);

	string_path RainSounds = {};
	FS.update_path(RainSounds, _game_sounds_, "ambient\\rain_drops_roof.ogg");

	if (FS.exist(RainSounds))
	{
		snd_RoofDroplets.create("ambient\\rain_drops_roof", st_Effect, sg_Undefined);
		snd_RoofDropletsHard.create("ambient\\thunder_drops_roof", st_Effect, sg_Undefined);
	}

	p_create();
	Rain_ROS = ::Render->ros_create(nullptr);
	Rain_ROS->force_mode(IRender_ObjectSpecific::TRACE_HEMI | IRender_ObjectSpecific::TRACE_SUN);
}

CEffect_Rain::~CEffect_Rain()
{
	rainCollideObjects.clear();
	snd_Ambient.destroy();
	snd_RoofDroplets.destroy();
	snd_RoofDropletsHard.destroy();

	// Cleanup
	p_destroy();
	::Render->ros_destroy(Rain_ROS);
}

void CEffect_Rain::AddRainCollidableObject(CObject* obj)
{
	rainCollideObjects.push_back(obj);
}

void CEffect_Rain::RemoveRainCollidableObject(CObject* obj)
{
	auto iter = std::find(rainCollideObjects.begin(), rainCollideObjects.end(), obj);
	if (iter != rainCollideObjects.end())
	{
		rainCollideObjects.erase(iter);
	}
}

ICF bool RayPick(const Fvector& s, const Fvector& d, float& range, collide::rq_target tgt)
{
	if (Device.IsEditorMode())
	{
		if (bIsRaindropCollision)
		{
			EditorScene->SetPlayInEditorRayPickCall(true);
			bool value = EditorScene->RayPick(s, d, range);
			EditorScene->SetPlayInEditorRayPickCall(false);
			return value;
		}

		return false;
	}
	else
	{
		if (!g_pGameLevel || !g_pGameLevel->bReady)
			return false;
	}

	float rangeFirstTrace = 0.f;
	bool bRes = false;
	collide::rq_result RQ;

	bRes = !!g_pGameLevel->ObjectSpace.RayPick(s, d, range, tgt, RQ, g_pGameLevel->CurrentViewEntity());
	if (bRes)
	{
		range = RQ.range;
		rangeFirstTrace = RQ.range;

		if (g_pGamePersistent->Environment().eff_Rain->rainCollideObjects.empty())
		{
			return bRes;
		}

		Fvector scanPosition;
		Fvector contactPosition;

		for (CObject* obj : g_pGamePersistent->Environment().eff_Rain->rainCollideObjects)
		{
			scanPosition.mad(s, d, rangeFirstTrace - (obj->Radius() / 3));

			if (obj->XFORM().c.distance_to(scanPosition) <= obj->Radius())
			{
				contactPosition.mad(obj->XFORM().c, scanPosition.sub(obj->XFORM().c).normalize(), obj->Radius());
				obj->OnRainCollide(contactPosition);
				break;
			}
		}
	}

	return bRes;
}

ICF void RenewItem(CEffect_Rain::Item& dest, float height, bool bHit, u32 time_global, u32 dt)
{
	dest.uv_set = Random.randI(2);
	if (bHit)
	{
		dest.dwTime_Life= time_global + iFloor(1000.f*height/dest.fSpeed) - dt;
		dest.dwTime_Hit	= time_global + iFloor(1000.f*height/dest.fSpeed) - dt;
		dest.Phit.mad	(dest.P,dest.D,height);
	}
	else
	{
		dest.dwTime_Life= time_global + iFloor(1000.f*height/dest.fSpeed) - dt;
		dest.dwTime_Hit	= time_global + iFloor(2*1000.f*height/dest.fSpeed)-dt;
		dest.Phit.set	(dest.P);
	}
}

// Born
ICF void computeDirection(CEffect_Rain::Item& item, float variation, CEnvironment& env)
{
	Fvector axis = {};
	axis.set(0.f, -1.f, 0.f);
	float k = env.CurrentEnv->rain_angle / env.drop_max_wind_vel;
	float pitch = env.drop_max_angle * k - PI_DIV_2;

	axis.setHP(env.CurrentEnv->rain_angle_rotation, pitch);

	item.D.random_dir(axis, deg2rad(::Random.randF(0.f, variation)));
}

ICF void Born(CEffect_Rain::Item& dest)
{
	static shared_str st_drizzle = "drizzle";
	static shared_str st_dense = "dense";
	static shared_str st_spherical = "spherical";
	CEnvironment& env = g_pGamePersistent->Environment();

	const Fvector& view = Device.vCameraPosition_saved;
	float radius = env.source_rain_radius_render + env.add_const_dist_coefficient_render;
	shared_str& rainType = env.CurrentEnv->rain_type;
	float source_offset = env.source_offset;
	float rain_speed_max = env.CurrentEnv->rain_speed_max;
	float angle = ::Random.randF(0.f, PI_MUL_2);
	if (rainType.equal(st_drizzle))
	{
		float dist = _sqrt(::Random.randF()) * radius;
		float x = dist * std::cos(angle);
		float z = dist * std::sin(angle);

		computeDirection(dest, 10.f, env);

		dest.P.set(x + view.x - dest.D.x * source_offset,
			source_offset + view.y,
			z + view.z - dest.D.z * source_offset);

		dest.fSpeed = ::Random.randF(env.CurrentEnv->rain_speed_min * 0.5f, rain_speed_max * 0.7f);
	}
	else if (rainType.equal(st_dense))
	{
		float dist = _sqrt(::Random.randF()) * (radius * 0.5f);
		float x = dist * std::cos(angle);
		float z = dist * std::sin(angle);

		computeDirection(dest, 5.f, env);

		dest.P.set(x + view.x - dest.D.x * source_offset,
			source_offset + view.y,
			z + view.z - dest.D.z * source_offset);

		dest.fSpeed = ::Random.randF(env.CurrentEnv->rain_speed_min, rain_speed_max);
	}
	else if (rainType.equal(st_spherical))
	{
		float phi = ::Random.randF(0.f, PI_DIV_2);
		float r = ::Random.randF() * radius;

		float x = r * sinf(phi) * cosf(angle);
		float y = r * cosf(phi);
		float z = r * sinf(phi) * sinf(angle);

		computeDirection(dest, 15.f, env);

		dest.P.set(x + view.x, y + view.y, z + view.z);
		dest.fSpeed = ::Random.randF(env.CurrentEnv->rain_speed_min, rain_speed_max);
	}
	else//default
	{
		float dist = _sqrt(::Random.randF()) * radius;
		float x = dist * std::cos(angle);
		float z = dist * std::sin(angle);

		computeDirection(dest, 10.f, env);

		dest.P.set(x + view.x - dest.D.x * source_offset,
			source_offset + view.y,
			z + view.z - dest.D.z * source_offset);

		dest.fSpeed = ::Random.randF(env.CurrentEnv->rain_speed_min, rain_speed_max);
	}

	float height = env.max_distance + env.add_const_dist_coefficient;

	// RayPick shortens height to the hit range: call it before height is passed on (the order of the
	// arguments is unspecified, clang reads height first and the drop flew the full height through roofs)
	const bool bHit = RayPick(dest.P, dest.D, height, collide::rqtBoth);
	RenewItem(dest, height, bHit, Device.dwTimeGlobal, Device.dwTimeDelta);
}

void CEffect_Rain::Enable(bool status)
{
	IsEnabled = status;
}

void CEffect_Rain::OnFrame()
{
	PROF_EVENT("CEffect_Rain::OnFrame");

	if (!g_pGameLevel && !Device.IsEditorMode())
	{
		return;
	}

	if (g_dedicated_server)
	{
		return;
	}
	CEnvironment& env = g_pGamePersistent->Environment();
	// Limit how quickly the effect can disappear when the weather jumps to a drier keyframe.
	const float PreviousDensity = GetDensity();
	const float TargetDensity = env.CurrentEnv->rain_density;
	const float FadeStep = std::max(Device.fTimeDelta, 0.f) / RainFadeDuration;
	const float Factor = IsEnabled ? std::max(TargetDensity, PreviousDensity - FadeStep) : 0.f;
	Density.store(Factor >= EPS_L ? Factor : 0.f, std::memory_order_relaxed);
	if (Factor < EPS_L)
	{
		if (PreviousDensity > 0.f)
		{
			snd_Ambient.stop();
			snd_RoofDroplets.stop();
			snd_RoofDropletsHard.stop();
			RainVolume.store(0.f, std::memory_order_relaxed);
		}
		if (Device.IsEditorMode())
		{
			UpdateItems();
		}
		return;
	}

	static float hemi_factor = 0.f;
	CObject *E = g_pGameLevel ? g_pGameLevel->CurrentViewEntity() : nullptr;
	if (E && !Device.IsEditorMode())
	{
		Rain_ROS->update_smooth(E);
		float* hemi_cube = Rain_ROS->get_luminocity_hemi_cube();
		float hemi_val = std::max(hemi_cube[0], hemi_cube[1]);
		hemi_val = std::max(hemi_val, hemi_cube[2]);
		hemi_val = std::max(hemi_val, hemi_cube[3]);
		hemi_val = std::max(hemi_val, hemi_cube[5]);

		//		float f					= 0.9f*hemi_factor + 0.1f*hemi_val;
		float f = hemi_val;
		float t = Device.fTimeDelta;
		clamp(t, 0.001f, 1.0f);
		hemi_factor = hemi_factor * (1.0f - t) + f * t;
	}
	else if (Device.IsEditorMode())
	{
		float Distance = 35.f;
		const Fvector Direction(0, 1, 0);
		Fvector Position = Device.vCameraPosition;
		hemi_factor = !RayPick(Position, Direction, Distance, collide::rqtBoth);
	}

	const float Fade = RainFade(Factor);
	if (snd_Ambient.handle())
	{
		if (!snd_Ambient.is_playing())
		{
			snd_Ambient.play(nullptr, sm_2D | sm_Looped);
			snd_Ambient.set_position(Fvector().set(0, 0, 0));
			snd_Ambient.set_range(env.source_offset, env.source_offset * 2.f);
		}

		const float Volume = 0.5f * (1.f + Factor) * Fade * hemi_factor;
		snd_Ambient.set_volume(Volume);
		RainVolume.store(Volume, std::memory_order_relaxed);
	}

	Fvector RoofPosition = Device.vCameraPosition;
	float RoofVolume = 0.f;
	if ((!Device.IsEditorMode() || bIsSndOnRoof) && (snd_RoofDroplets.handle() || snd_RoofDropletsHard.handle()))
	{
		float Distance = 35.f;
		const Fvector Direction(0, 1, 0);
		if (RayPick(RoofPosition, Direction, Distance, collide::rqtBoth))
		{
			RoofPosition.mad(Direction, Distance);
			RoofVolume = Fade;
		}
	}

	float HeavyRain = clampr((Factor - 0.6f) / 0.2f, 0.f, 1.f);
	if (!snd_RoofDropletsHard.handle())
	{
		HeavyRain = 0.f;
	}
	else if (!snd_RoofDroplets.handle())
	{
		HeavyRain = 1.f;
	}

	const auto UpdateRoofSound = [&RoofPosition](ref_sound& Sound, float Volume)
	{
		if (Volume > 0.f)
		{
			if (!Sound.is_playing())
			{
				Sound.play_at_pos(nullptr, RoofPosition, sm_Looped);
			}
			Sound.set_position(RoofPosition);
			Sound.set_volume(Volume);
		}
		else if (Sound.is_playing())
		{
			// Keep the loop playing when the listener steps out from under the roof.
			Sound.set_volume(0.f);
		}
	};
	UpdateRoofSound(snd_RoofDroplets, RoofVolume * (1.f - HeavyRain));
	UpdateRoofSound(snd_RoofDropletsHard, RoofVolume * HeavyRain);

	if (Device.IsEditorMode())
	{
		UpdateItems();
	}
}

CEffect_Rain::Item::Item()
{
	Born(*this);
}

void CEffect_Rain::UpdateItems()
{
	PROF_EVENT("CEffect_Rain::UpdateItems");
	if (g_dedicated_server)
	{
		return;
	}

	CEnvironment& env = g_pGamePersistent->Environment();
	const float Factor = GetDensity();
	if (Factor == 0.f)
	{
		if (RenderedFade > 0.f)
		{
			xrCriticalSectionGuard Guard(&rainCS);
			ClearItems();
		}
		return;
	}

	float dt = Device.fTimeDelta;
	u32 udt = Device.dwTimeDelta;
	u32 time_global = Device.dwTimeGlobal;
	const Fvector& vEye = Device.vCameraPosition_saved;

	float radius = env.source_rain_radius_render + env.add_const_dist_coefficient_render;
	float b_radius_wrap_sqr = _sqr(((radius)+0.5f));
	float sink_offset = env.sink_offset;
	float max_distance = env.max_distance;
	float rain_length = env.CurrentEnv->rain_length;
	float rain_width = env.CurrentEnv->rain_width;
	const float Fade = RainFade(Factor);
	const float DensityScale = 0.5f * (1.f + Factor);
	const float LengthScale = (psDeviceFlags.test(rsR4) || psDeviceFlags.test(rsR2)) ? DensityScale * 0.8f : DensityScale;
	const Fvector RainColor = env.CurrentEnv->rain_color;
	const u32 RainVertexColor = color_rgba_f(RainColor.x, RainColor.y, RainColor.z, DensityScale * Fade);

	Fvector2 Sprite_UV[2][4]
	{
		{{0.f,1.f},{0.f,0.f},{1.f,1.f},{1.f,0.f}},
		{{1.f,0.f},{1.f,1.f},{0.f,0.f},{0.f,1.f}}
	};

	const u32 DesiredItems = iFloor(DensityScale * Fade * float(env.max_desired_items));
	items.resize(DesiredItems);
	SpritesBuffer.clear();
	SpritesBuffer.reserve(items.size());

	// build source plane
	Fplane src_plane;
	Fvector norm = { 0.f,-1.f,0.f };
	Fvector upper; 	upper.set(vEye.x, vEye.y + env.source_offset, vEye.z);
	src_plane.build(upper, norm);

	for (CEffect_Rain::Item& one : items)
	{
		Fvector& pos_head = one.P;
		if (one.dwTime_Hit < time_global)
		{
			if (0 == ::Random.randI(2))
			{
				xrCriticalSectionGuard guard(&rainCS);
				if(CEffect_Rain::Particle* P = p_allocate())
				{
					const Fsphere& bv_sphere = m_pRender->GetDropBounds();

					P->time = g_pGamePersistent->Environment().particles_time;
					P->mXForm.rotateY(::Random.randF(PI_MUL_2));
					P->mXForm.translate_over(one.Phit);
					P->mXForm.transform_tiny(P->bounds.P, bv_sphere.P);
					P->bounds.R = bv_sphere.R;
				}
			}
		}

		if (one.dwTime_Life < time_global)
			Born(one);

		pos_head.mad(one.D, one.fSpeed * dt);

		Fvector	wdir; wdir.set(pos_head.x - vEye.x, 0, pos_head.z - vEye.z);
		float wlen = wdir.square_magnitude();
		if (wlen > b_radius_wrap_sqr)
		{
			wlen = _sqrt(wlen);
			if ((pos_head.y - vEye.y) < sink_offset)
				one.dwTime_Life = 0;
			else
			{
				Fvector inv_dir, src_p;
				inv_dir.invert(one.D);
				wdir.div(wlen);

				pos_head.mad(pos_head, wdir, -(wlen + radius));

				if (src_plane.intersectRayPoint(pos_head, inv_dir, src_p))
				{
					float dist_sqr = pos_head.distance_to_sqr(src_p);
					if (RayPick(src_p, one.D, max_distance, collide::rqtBoth))
					{
						if (_sqr(max_distance) <= dist_sqr)
							one.dwTime_Life = 0;
						else
							RenewItem(one, max_distance - _sqrt(dist_sqr), true, time_global, udt);
					}
					else
						RenewItem(one, max_distance - _sqrt(dist_sqr), false, time_global, udt);
				}
				else
					one.dwTime_Life = 0;
			}
		}
		
		Fvector pos_trail; pos_trail.mad(pos_head, one.D, -rain_length * LengthScale);

		// Culling
		Fvector sC, lineD;
		float sR;
		sC.sub(pos_head, pos_trail);
		lineD.normalize(sC);
		sC.mul(.5f);
		sR = sC.magnitude();
		sC.add(pos_trail);

		if (!::Render->ViewBase.testSphere_dirty(sC, sR))
			continue;

		Fvector	P, lineTop, camDir;
		camDir.sub(sC, vEye);
		camDir.normalize();
		lineTop.crossproduct(camDir, lineD);
		u32 s = one.uv_set;
		SpritesBuffer.push_back(
			{
				Fvector().mad(pos_trail,lineTop,-rain_width),RainVertexColor,Sprite_UV[s][0].x,Sprite_UV[s][0].y,
				Fvector().mad(pos_trail,lineTop,rain_width)	,RainVertexColor,Sprite_UV[s][1].x,Sprite_UV[s][1].y,
				Fvector().mad(pos_head,lineTop,-rain_width)	,RainVertexColor,Sprite_UV[s][2].x,Sprite_UV[s][2].y,
				Fvector().mad(pos_head,lineTop,rain_width)	,RainVertexColor,Sprite_UV[s][3].x,Sprite_UV[s][3].y
			});
	}

	xrCriticalSectionGuard Guard(&rainCS);
	m_sprites.swap(SpritesBuffer);
	RenderedFade = Fade;
	RenderedColor = RainVertexColor;
}

void CEffect_Rain::ClearItems()
{
	items.clear();
	m_sprites.clear();
	SpritesBuffer.clear();
	while (particle_active)
	{
		p_free(particle_active);
	}
	RenderedFade = 0.f;
}

void CEffect_Rain::Reset()
{
	snd_Ambient.stop();
	snd_RoofDroplets.stop();
	snd_RoofDropletsHard.stop();
	RainVolume.store(0.f, std::memory_order_relaxed);
	Density.store(0.f, std::memory_order_relaxed);

	xrCriticalSectionGuard Guard(&rainCS);
	ClearItems();
}

void CEffect_Rain::Render()
{
	PROF_EVENT("CEffect_Rain::Render")
	if (!g_pGameLevel && !Device.IsEditorMode())
		return;

	if (IsEnabled)
	{
		xrCriticalSectionGuard guard(&rainCS);
		m_pRender->Render(*this);
	}
}

// initialize particles pool
void CEffect_Rain::p_create()
{
	// pool
	particle_pool.resize(g_pGamePersistent->Environment().max_particles);
	for (u32 it=0; it<particle_pool.size(); it++)
	{
		Particle&	P	= particle_pool[it];
		P.prev			= it?(&particle_pool[it-1]):0;
		P.next			= (it<(particle_pool.size()-1))?(&particle_pool[it+1]):0;
	}
	
	// active and idle lists
	particle_active	= 0;
	particle_idle	= &particle_pool.front();
}

// destroy particles pool
void CEffect_Rain::p_destroy()
{
	// active and idle lists
	particle_active	= 0;
	particle_idle	= 0;
	
	// pool
	particle_pool.clear();
}

// _delete_ node from _list_
void CEffect_Rain::p_remove(Particle* P, Particle* &LST)
{
	VERIFY		(P);
	Particle*	prev		= P->prev;	P->prev = nullptr;
	Particle*	next		= P->next;	P->next	= nullptr;
	if (prev) prev->next	= next;
	if (next) next->prev	= prev;
	if (LST==P)	LST			= next;
}

// insert node at the top of the head
void CEffect_Rain::p_insert(Particle* P, Particle* &LST)
{
	VERIFY		(P);
	P->prev					= 0;
	P->next					= LST;
	if (LST)	LST->prev	= P;
	LST						= P;
}

// determine size of _list_
int CEffect_Rain::p_size(Particle* P)
{
	if (0==P)	return 0;
	int cnt = 0;
	while (P)	{
		P	=	P->next;
		cnt +=	1;
	}
	return cnt;
}

// alloc node
CEffect_Rain::Particle*	CEffect_Rain::p_allocate()
{
	Particle*	P			= particle_idle;
	if (0==P)				return nullptr;
	p_remove	(P,particle_idle);
	p_insert	(P,particle_active);
	return		P;
}

// xr_free node
void CEffect_Rain::p_free(Particle* P)
{
	p_remove	(P,particle_active);
	p_insert	(P,particle_idle);
}
