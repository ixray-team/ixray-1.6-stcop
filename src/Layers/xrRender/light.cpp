#include "stdafx.h"
#include "light.h"
#if RENDER == R_R4
#include "du_cone.h"
#endif

static const float	SQRT2		=	1.4142135623730950488016887242097f;
static const float	RSQRTDIV2	=	0.70710678118654752440084436210485f;

#if RENDER == R_R4
bool light::IsBeamEnabled() const
{
	return Beam.Enabled && flags.type == SPOT && ps_r2_ls_flags_ext.test(R4FLAG_FLASHLIGHT_BEAM);
}
#endif

light::light()
{
	ISpatialOwner::spatial_create(g_SpatialSpace, this, ESPATIAL_TYPE::LIGHTSOURCE);
	flags.type		= POINT;
	flags.bStatic	= false;
	flags.bActive	= false;
	flags.bShadow	= false;
	flags.bVolumetric = false;
	flags.bHudMode	= false;
	flags.bOccq		= true;
	flags.bShadowScreenLod = true;

	position.set	(0,-1000,0);
	direction.set	(0,-1,0);
	right.set		(0,0,0);
	range			= 8.f;
	virtual_size	= 0.1f;
	cone			= deg2rad(60.f);
	color.set		(1,1,1,1);

	m_volumetric_quality	= 1;
	//m_volumetric_quality	= 0.5;
	m_volumetric_intensity	= 1;
	m_volumetric_distance	= 1;

	frame_render	= 0;

	ignore_object	= nullptr;
	for (int f=0; f<6; f++)decor_object[f] = nullptr;

#if (RENDER==R_R2) || (RENDER==R_R4)
	ZeroMemory		(omnipart,sizeof(omnipart));
	s_spot			= nullptr;
	s_point			= nullptr;
	vis.frame2test	= 0;	// xffffffff;
	vis.query_id	= 0;
	vis.query_order	= 0;
	vis.visible		= true;
	vis.pending		= false;
	m_sectors = {};
	X.S.posX	= 0;
	X.S.posY	= 0;
	X.S.size	= SMAP_adapt_max;
	X.S.CachedQuality = 0.0f;
#endif // (RENDER==R_R2) || (RENDER==R_R4)
}

light::~light	()
{
#if (RENDER==R_R2) || (RENDER==R_R4)
	for (int f=0; f<6; f++)	xr_delete(omnipart[f]);
#endif // (RENDER==R_R2) || (RENDER==R_R4)
	set_active		(false);

	// remove from Lights_LastFrame
#if (RENDER==R_R2) || (RENDER==R_R4)
	for (u32 it=0; it<RImplementation.Lights_LastFrame.size(); it++)
		if (this==RImplementation.Lights_LastFrame[it])	RImplementation.Lights_LastFrame[it]=0;
	m_sectors.clear();
#endif // (RENDER==R_R2) || (RENDER==R_R4)
	ignore_object	= nullptr;
	for (int f=0; f<6; f++)decor_object[f] = nullptr;
}


void light::destroy(bool deffered)
{

	set_active(false);
	if(deffered)
	{
		xrCriticalSectionGuard guard(&RImplementation.LightsDequeLock);
		if(std::find(RImplementation.v_all_lights_dque.begin(),RImplementation.v_all_lights_dque.end(), this)==RImplementation.v_all_lights_dque.end())
			RImplementation.v_all_lights_dque.push_back(this);
	}
	else
		xr_delete(this);

}


void light::set_texture(const char* name)
{
#if (RENDER==R_R2) || (RENDER==R_R4)
	if ((0 == name) || (0 == name[0]))
	{
		// default shaders
		s_spot.destroy();
		s_point.destroy();
		s_volumetric.destroy();
		return;
	}

#pragma todo("Only shadowed spot implements projective texture")
	string256 temp;

	xr_strconcat(temp, "r2\\accum_spot_", name);
	s_spot.create(RImplementation.Target->b_accum_spot, temp, name);

	s_volumetric.create("accum_volumetric", name);
#endif
}

void light::set_shadow(bool b)						
{ 
	flags.bShadow=b;
#if RENDER!=R_R1
	if (flags.type==IRender_Light::POINT)
	{
		if(flags.bShadow)
		{
			// tough: create 6 shadowed lights
			if (0==omnipart[0])
			{
				for (int f=0; f<6; f++)
					omnipart[f] = new light ();
			}
		}
		else
		{
			// tough: delete 6 shadowed lights
			if (0!=omnipart[0])
			{
				for (int f=0; f<6; f++)
				{
					omnipart[f]->destroy(true);
					omnipart[f] = nullptr;
				}
			}
		}
	}
#endif
}

void light::set_active(bool a)
{
	if (a)
	{
		if (flags.bActive)
			return;

		flags.bActive = true;
		spatial_register();
		spatial_move();

#ifdef DEBUG
		Fvector	zero = { 0,-1000,0 };
		if (position.similar(zero)) {
			Msg("- Uninitialized light position.");
		}
#endif // DEBUG
	}
	else
	{
		if (!flags.bActive)
			return;

		flags.bActive = false;
		spatial_unregister();
	}
}

void light::set_position(const Fvector& P)
{
	float	eps = EPS;	//_max	(range*0.001f,EPS_L);
	if (position.similar(P, eps))return;
	position.set(P);
	spatial_move();
}

void light::set_range(float R)
{
	float	eps = std::max(range * 0.1f, EPS);
	if (fsimilar(range, R, eps))	return;
	range = R;
	spatial_move();
};

void light::set_cone(float angle)
{
	if (fsimilar(cone, angle))
		return;

	VERIFY(cone < deg2rad(121.f));	// 120 is hard limit for lights
	cone = angle;
	spatial_move();
}
void light::set_rotation(const Fvector& D, const Fvector& R)
{
	Fvector	old_D = direction;
	direction.normalize(D);
	right.normalize(R);
	if (!fsimilar(1.f, old_D.dotproduct(D), EPS_S))	spatial_move();
}

#if RENDER!=R_R1
void light::get_sectors()
{
	if(RImplementation.SectorsCount()<=1 || SpatialComponent.get() == nullptr) return;
	xrCriticalSectionGuard guard(&sectors_lc);
	if(0== SpatialComponent->sector)
		SpatialComponent->spatial_updatesector();

	CSector* sector = (CSector*)SpatialComponent->sector;
	if(0==sector) return;

	if(flags.type == IRender_Light::SPOT || flags.type == IRender_Light::OMNIPART)
	{
		CFrustum temp;
		temp.CreateFromMatrix(X.S.combine, FRUSTUM_P_ALL);

		RImplementation.detectSectors_frustum(sector, m_sectors, &temp);
	}
	else if(flags.type == IRender_Light::POINT)
	{
		RImplementation.detectSectors_sphere(sector, m_sectors, { position, range });
	}
}

bool light::has_light_visible_from_sectors()
{
	if (RImplementation.SectorsCount() <= 1) return true;
	xrCriticalSectionGuard guard(&sectors_lc);
	for (IRender_Sector* IRsector : m_sectors)
	{
		if (IRsector == nullptr)
			continue;

		CSector* sector_ = (CSector*)IRsector;
		if (sector_ != nullptr && PortalTraverser.i_marker == sector_->r_marker)
		{
			return true;
		}
	}
	return false;
}
#endif

void light::spatial_move()
{
	switch(flags.type)
	{
	case IRender_Light::REFLECTED	:	
	case IRender_Light::POINT		:	
		{
		SpatialComponent->sphere.set		(position, range);
		} 
		break;
	case IRender_Light::SPOT		:	
		{
			// minimal enclosing sphere around cone
			VERIFY2						(cone < deg2rad(121.f), "Too large light-cone angle. Maybe you have passed it in 'degrees'?");
			if (cone>=PI_DIV_2)			{
				// obtused-angled
				SpatialComponent->sphere.P.mad	(position,direction,range);
				SpatialComponent->sphere.R		= range * tanf(cone/2.f);
			} else {
				// acute-angled
				SpatialComponent->sphere.R		= range / (2.f * _sqr(std::cos(cone/2.f)));
				SpatialComponent->sphere.P.mad	(position,direction, SpatialComponent->sphere.R);
			}
		}
		break;
	case IRender_Light::OMNIPART	:
		{
			// is it optimal? seems to be...
			//sphere.P.mad		(position,direction,range);
			//sphere.R			= range;
			// This is optimal.
			const float fSphereR		= range*RSQRTDIV2;
			SpatialComponent->sphere.P.mad		(position,direction,fSphereR);
			SpatialComponent->sphere.R			= fSphereR;
		}
		break;
	}

	// update spatial DB
	ISpatialOwner::spatial_move();

#if (RENDER==R_R2) || (RENDER==R_R4)
	svis.invalidate();
	if((SpatialComponent->type&ESPATIAL_TYPE::LIGHTSOURCE)!=ESPATIAL_TYPE::NONE)
		get_sectors();
#endif // (RENDER==R_R2) || (RENDER==R_R4)
}

void light::spatial_updatesector_internal()
{
	SpatialComponent->spatial_updatesector_internal();
}

vis_data& light::get_homdata()
{
	// commit vis-data
	hom.sphere.set	(SpatialComponent->sphere.P, SpatialComponent->sphere.R);
	hom.box.set		(SpatialComponent->sphere.P, SpatialComponent->sphere.P);
	hom.box.grow	(SpatialComponent->sphere.R);
	return			hom;
};

Fvector	light::spatial_sector_point()	
{ 
	return position; 
}

//////////////////////////////////////////////////////////////////////////
#if (RENDER==R_R2) || (RENDER==R_R4)
// Xforms
static Fmatrix LightBasis(const Fvector& position, const Fvector& direction, const Fvector& right)
{
	// build final rotation / translation
	Fvector					L_dir,L_up,L_right;

	// dir
	L_dir.set				(direction);
	float l_dir_m			= L_dir.magnitude();
	if (_valid(l_dir_m) && l_dir_m>EPS_S)	L_dir.div(l_dir_m);
	else									L_dir.set(0,0,1);

	// R&N
	if (right.square_magnitude()>EPS)				{
		// use specified 'up' and 'right', just enshure ortho-normalization
		L_right.set					(right);				L_right.normalize	();
		L_up.crossproduct			(L_dir,L_right);		L_up.normalize		();
		L_right.crossproduct		(L_up,L_dir);			L_right.normalize	();
	} else {
		// auto find 'up' and 'right' vectors
		L_up.set					(0,1,0);				if (std::abs(L_up.dotproduct(L_dir))>.99f)	L_up.set(0,0,1);
		L_right.crossproduct		(L_up,L_dir);			L_right.normalize	();
		L_up.crossproduct			(L_dir,L_right);		L_up.normalize		();
	}

	// matrix
	Fmatrix					mR;
	mR.i					= L_right;	mR._14	= 0;
	mR.j					= L_up;		mR._24	= 0;
	mR.k					= L_dir;	mR._34	= 0;
	mR.c					= position;	mR._44	= 1;
	return mR;
}

static void ShadowMatrices(const Fmatrix& Basis, float Cone, float Near, float Range, Fmatrix& View, Fmatrix& Projection)
{
	View.build_camera_dir(Basis.c, Basis.k, Basis.j);

	// Short lights can have a range smaller than their requested near plane.
	constexpr float MaxNearPlaneRatio = 0.9f;
	const float FarPlane = std::max(Range + EPS_S, 2.f * EPS);
	const float NearPlane = std::clamp(Near, EPS, FarPlane * MaxNearPlaneRatio);
	Projection.build_projection(std::min(Cone + deg2rad(5.f), PI * 0.98f), 1.f, NearPlane, FarPlane);
}

void light::xform_calc()
{
	if (Device.dwFrame == m_xform_frame)
	{
		return;
	}
	m_xform_frame = Device.dwFrame;
	const Fmatrix mR = LightBasis(position, direction, right);

	// switch
	switch(flags.type)	{
	case IRender_Light::REFLECTED	:
	case IRender_Light::POINT		:
		{
			// scale of identity sphere
			float		L_R			= range;
			Fmatrix		mScale;		mScale.scale	(L_R,L_R,L_R);
			m_xform.mul_43			(mR,mScale);
		}
		break;
	case IRender_Light::SPOT		:
		{
			// scale to account range and angle
			float		s			= 2.f*range*tanf(cone/2.f);	
			Fmatrix		mScale;		mScale.scale(s,s,range);	// make range and radius
			m_xform.mul_43			(mR,mScale);
		}
		break;
	case IRender_Light::OMNIPART	:
		{
			float		L_R			= 2*range;		// volume is half-radius
			Fmatrix		mScale;		mScale.scale	(L_R,L_R,L_R);
			m_xform.mul_43			(mR,mScale);
		}
		break;
	default:
		m_xform.identity	();
		break;
	}

	if(flags.type==IRender_Light::SPOT||flags.type==IRender_Light::OMNIPART)
	{
		ShadowMatrices(mR, cone, virtual_size, range, X.S.view, X.S.project);
		X.S.combine.mul(X.S.project,X.S.view);
	}
}

static u32 quantize_smap_size_nearest(u32 raw, u32 atlas_size, u32 min_size)
{
	static const u32 buckets[] =
	{
		32, 64, 128, 256, 512, 1024, 2048
	};

	u32 max_size = atlas_size / 2;
	if (max_size < min_size)
		max_size = min_size;

	raw = clampr(raw, min_size, max_size);

	u32 result = min_size;
	u32 best_diff = u32(-1);

	for (u32 i = 0; i < sizeof(buckets) / sizeof(buckets[0]); ++i)
	{
		u32 b = buckets[i];
		if (b < min_size)
			continue;
		if (b > max_size)
			break;

		u32 diff = (raw > b) ? (raw - b) : (b - raw);
		if (diff < best_diff)
		{
			best_diff = diff;
			result = b;
		}
	}

	return result;
}

static u32 ShadowTileSize(u32 Type, const Fsphere& Bounds, const Fvector& direction, float range, float cone, u32 PreviousSize, float PreviousQuality)
{
	const float Quality = ps_r2_ls_squality;
	// Hysteresis filters camera movement. A new quality setting starts in its own bucket.
	const u32 cached_size = PreviousQuality == Quality ? PreviousSize : 0;

	// Compute approximate screen area (treating it as an point light) - R*R/dist_sq
	// Note: we clamp screen space area to ONE, although it is not correct at all

	float dist = Device.vCameraPosition.distance_to(Bounds.P) - Bounds.R;

	if (dist < 0)	
	{
		dist = 0;
	}

	float ssa = clampr(range * range / (1.f + dist * dist), 0.f, 1.f);

	// compute how large the light is - give more texels to larger lights, assume 8m as being optimal radius
	float sizefactor = range / 8.f; // 4m = .5, 8m=1.f, 16m=2.f, 32m=4.f

	// compute how wide the light frustum is - assume 90deg as being optimal
	float widefactor = cone / PI_DIV_2;

	// factors
	float factor0 = powf(ssa, 1.f / 2.f); // ssa is quadratic
	float factor1 = powf(sizefactor, 1.f / 4.f); // this shouldn't make much difference
	float factor2 = powf(widefactor, 1.f / 2.f); // make it linear ???

	if (Type == IRender_Light::SPOT)
	{
		float duel_dot = 1.f - 0.5f * Device.vCameraDirection.dotproduct(direction);
		factor0 *= powf(duel_dot, 1.f / 4.f);
	}

	float factor = Quality * factor0 * factor1 * factor2;

	u32 raw_size = iFloor(factor * SMAP_adapt_optimal);
	raw_size = clampr(raw_size, (u32)SMAP_adapt_min, (u32)SMAP_adapt_max);

	const u32 atlas_size = RImplementation.o.smapsize;

	// important: do not let one light consume too much atlas
	u32 atlas_max = atlas_size / 2;
	if (atlas_max < (u32)SMAP_adapt_min)
		atlas_max = SMAP_adapt_min;

	raw_size = std::min(raw_size, atlas_max);

	// quantize to allocator-friendly buckets
	u32 new_size = quantize_smap_size_nearest(raw_size, atlas_size, SMAP_adapt_min);

	// bucket-based hysteresis
	if (cached_size != 0)
	{
		// keep previous bucket unless raw size clearly exceeds it
		if (new_size < cached_size)
		{
			if (raw_size > cached_size * 3 / 4)
				new_size = cached_size;
		}
		else if (new_size > cached_size)
		{
			if (raw_size < new_size)
				new_size = cached_size;
		}
	}

	return new_size;
}

#if RENDER == R_R4
static float SpotScreenDiameter(const Fvector& Position, const Fvector& Direction, const Fvector& Right,
	float Range, float Cone, float Width, float Height)
{
	Fmatrix ConeToView;
	ConeToView.mul_43(Device.mView, LightBasis(Position, Direction, Right));
	const Fvector Apex = ConeToView.c;
	Fvector Base;
	Base.mad(Apex, ConeToView.k, Range);
	const float Diameter = 2.f * Range * std::tan(Cone * .5f);

	const auto& Projection = Device.mProject;
	const float Near = Device.fViewportNear;
	Fvector2 Minimum{1.f, 1.f};
	Fvector2 Maximum{-1.f, -1.f};
	const auto Include = [&](const Fvector& Point)
	{
		const float InverseDepth = 1.f / Point.z;
		const float X = std::clamp(Point.x * InverseDepth * Projection._11 + Projection._31, -1.f, 1.f);
		const float Y = std::clamp(Point.y * InverseDepth * Projection._22 + Projection._32, -1.f, 1.f);
		Minimum.x = std::min(Minimum.x, X);
		Minimum.y = std::min(Minimum.y, Y);
		Maximum.x = std::max(Maximum.x, X);
		Maximum.y = std::max(Maximum.y, Y);
	};
	const auto IncludeNearIntersection = [&](const Fvector& First, const Fvector& Second)
	{
		if ((First.z < Near) != (Second.z < Near))
		{
			Fvector Intersection;
			Intersection.lerp(First, Second, (Near - First.z) / (Second.z - First.z));
			Intersection.z = Near;
			Include(Intersection);
		}
	};
	if (Apex.z >= Near)
	{
		Include(Apex);
	}

	// The stencil cone stores the apex, the base ring, and the base center in that order.
	const auto BaseVertex = [&](u32 Index)
	{
		Fvector Vertex;
		Vertex.mad(Base, ConeToView.i, du_cone_vertices[Index].x * Diameter);
		Vertex.mad(ConeToView.j, du_cone_vertices[Index].y * Diameter);
		return Vertex;
	};
	Fvector Previous = BaseVertex(DU_CONE_NUMVERTEX - 2);
	for (u32 Index = 1; Index < DU_CONE_NUMVERTEX - 1; ++Index)
	{
		const Fvector Vertex = BaseVertex(Index);
		if (Vertex.z >= Near)
		{
			Include(Vertex);
		}
		IncludeNearIntersection(Apex, Vertex);
		IncludeNearIntersection(Previous, Vertex);
		Previous = Vertex;
	}

	const float SpanX = std::max(0.f, Maximum.x - Minimum.x) * Width * .5f;
	const float SpanY = std::max(0.f, Maximum.y - Minimum.y) * Height * .5f;
	return std::sqrt(SpanX * SpanY);
}

static u32 SpotScreenTileSize(float Pixels, u32 AtlasLimit, u32 PreviousSize)
{
	constexpr u32 Sizes[]{64, 128, 256, 512};
	constexpr float Boundaries[]{96.f, 192.f, 384.f};
	constexpr float Hysteresis = .15f;
	const auto* Last = std::upper_bound(std::begin(Sizes), std::end(Sizes), AtlasLimit) - 1;
	const auto* Current = std::lower_bound(Sizes, Last + 1, PreviousSize);
	Current = std::min(Current, Last);
	const float Margin = PreviousSize ? Hysteresis : 0.f;
	while (Current < Last && Pixels >= Boundaries[Current - Sizes] * (1.f + Margin))
	{
		++Current;
	}
	while (Current > Sizes && Pixels < Boundaries[Current - Sizes - 1] * (1.f - Margin))
	{
		--Current;
	}
	return *Current;
}
#endif

u32 light::GetShadowMapSize() const
{
#if RENDER == R_R4
	const u32 AtlasLimit = RImplementation.o.smapsize / 2;
	if (g_SpotShadowScreenLod && flags.type == SPOT && flags.bShadowScreenLod && !flags.bHudMode && AtlasLimit >= 64)
	{
		// Keep the LOD history independent of the atlas layout being replayed.
		if (ShadowScreenFrame != Device.dwFrame || !ShadowScreenTile)
		{
			const u32 Previous = ShadowScreenTile;
			const float Pixels = SpotScreenDiameter(position, direction, right, range, cone,
				float(RImplementation.Target->get_width()), float(RImplementation.Target->get_height()));
			ShadowScreenTile = SpotScreenTileSize(Pixels, AtlasLimit, Previous);
			ShadowScreenFrame = Device.dwFrame;
#if defined(IXRAY_PROFILER)
			static const bool TraceLod = std::strstr(Core.Params, "-optick_spot_lod") != nullptr;
			if (TraceLod && Optick::IsActive(Optick::Mode::TAGS))
			{
				PROF_EVENT("Render.SpotShadow.ScreenLod");
				OPTICK_TAG("Spot LOD light", u64(reinterpret_cast<std::uintptr_t>(this)));
				OPTICK_TAG("Spot LOD pixels", Pixels);
				OPTICK_TAG("Spot LOD previous tile", Previous);
				OPTICK_TAG("Spot LOD tile", ShadowScreenTile);
			}
#endif
		}
		return ShadowScreenTile;
	}
	const u32 PreviousSize = ShadowScreenTile ? 0 : X.S.size;
	ShadowScreenTile = 0;
#else
	const u32 PreviousSize = X.S.size;
#endif
	return ShadowTileSize(flags.type, SpatialComponent->sphere, direction, range, cone, PreviousSize, X.S.CachedQuality);
}

void light::optimize_smap_size()
{
	SetShadowMapSize(GetShadowMapSize());
}

void light::SetShadowMapSize(u32 Size)
{
	X.S.size = Size;
	X.S.CachedQuality = ps_r2_ls_squality;
	X.S.posX = 0;
	X.S.posY = 0;
	X.S.transluent = false;
}


//void light::optimize_smap_size()
//{
//	int _cached_size = X.S.size;
//
//	X.S.posX = 0;
//	X.S.posY = 0;
//
//	X.S.size = SMAP_adapt_max;
//	X.S.transluent = false;
//
//	// Compute approximate screen area (treating it as an point light) - R*R/dist_sq
//	// Note: we clamp screen space area to ONE, although it is not correct at all
//
//	float dist = Device.vCameraPosition.distance_to(SpatialComponent->sphere.P) - SpatialComponent->sphere.R;
//
//	if (dist < 0)	
//	{
//		dist = 0;
//	}
//
//	float ssa = clampr(range * range / (1.f + dist * dist), 0.f, 1.f);
//
//	// compute how large the light is - give more texels to larger lights, assume 8m as being optimal radius
//	float sizefactor = range / 8.f; // 4m = .5, 8m=1.f, 16m=2.f, 32m=4.f
//
//	// compute how wide the light frustum is - assume 90deg as being optimal
//	float widefactor = cone / PI_DIV_2;
//
//	// factors
//	float factor0 = powf(ssa, 1.f / 2.f); // ssa is quadratic
//	float factor1 = powf(sizefactor, 1.f / 4.f); // this shouldn't make much difference
//	float factor2 = powf(widefactor, 1.f / 2.f); // make it linear ???
//
//	if (flags.type == IRender_Light::SPOT)
//	{
//		float duel_dot = 1.f - 0.5f * Device.vCameraDirection.dotproduct(direction);
//		factor0 *= powf(duel_dot, 1.f / 4.f);
//	}
//
//	float factor = ps_r2_ls_squality * factor0 * factor1 * factor2;
//
//	// final size calc
//	u32 _size = iFloor(factor * SMAP_adapt_optimal);
//	if (_size < SMAP_adapt_min)	_size = SMAP_adapt_min;
//	if (_size > SMAP_adapt_max)	_size = SMAP_adapt_max;
//	int _epsilon = iCeil(float(_size) * 0.01f);
//	int _diff = std::abs(int(_size) - int(_cached_size));
//	X.S.size = (_diff >= _epsilon) ? _size : _cached_size;
//}

//								+X,				-X,				+Y,				-Y,			+Z,				-Z
static	Fvector cmNorm[6]	= {{0.f,1.f,0.f}, {0.f,1.f,0.f}, {0.f,0.f,-1.f},{0.f,0.f,1.f}, {0.f,1.f,0.f}, {0.f,1.f,0.f}};
static	Fvector cmDir[6]	= {{1.f,0.f,0.f}, {-1.f,0.f,0.f},{0.f,1.f,0.f}, {0.f,-1.f,0.f},{0.f,0.f,1.f}, {0.f,0.f,-1.f}};

void light::export_(light_Package& package)
{
	xform_calc();
	if (flags.bShadow)
	{
		switch (flags.type)
		{
			case IRender_Light::POINT:
			{
				// tough: update 6 shadowed lights
				for (int f=0; f<6; f++)	{
					light*	L			= omnipart[f];
					Fvector				R;
					R.crossproduct		(cmNorm[f],cmDir[f]);
					L->set_type			(IRender_Light::OMNIPART);
					L->set_shadow		(true);
					L->set_position		(position);
					L->set_rotation		(cmDir[f],	R);
					L->set_cone			(PI_DIV_2);
					L->set_range		(range);
					L->set_virtual_size(virtual_size);
					L->set_color		(color);
					L->SpatialComponent->sector	= SpatialComponent->sector;	//. dangerous?
					L->s_spot			= s_spot	;
					L->s_point			= s_point	;

					//	Igor: add volumetric support
					L->set_volumetric(flags.bVolumetric);
					L->set_volumetric_quality(m_volumetric_quality);
					L->set_volumetric_intensity(m_volumetric_intensity);
					L->set_volumetric_distance(m_volumetric_distance);

					L->set_ignore_object(ignore_object);
					for (int f=0; f<6; f++)L->set_decor_object(decor_object[f],f);
					
					
					L->set_hud_mode(flags.bHudMode);
					L->set_occq_mode(flags.bOccq);
					L->xform_calc();
					package.v_shadowed.push_back(L);
				}
			}
			break;
			case IRender_Light::SPOT:
				package.v_shadowed.push_back			(this);
			break;
		}
	}	
	else	
	{
		switch (flags.type)
		{
			case IRender_Light::POINT:		package.v_point.push_back	(this);	break;
			case IRender_Light::SPOT:		package.v_spot.push_back	(this);	break;
		}
	}
}

void light::set_attenuation_params	(float a0, float a1, float a2, float fo)
{
	attenuation0 = a0;
	attenuation1 = a1;
	attenuation2 = a2;
	falloff      = fo;
}

#endif

float	light::get_LOD					()
{
#ifndef _EDITOR
	if	(!flags.bShadow)	return 1;
	extern float r_ssaGLOD_start, r_ssaGLOD_end;
	extern float ps_r2_slight_fade;
	float	distSQ = Device.vCameraPosition.distance_to_sqr(SpatialComponent->sphere.P) + EPS;
	float	ssa = ps_r2_slight_fade * SpatialComponent->sphere.R/distSQ;
	float	lod = _sqrt(clampr((ssa - r_ssaGLOD_end)/(r_ssaGLOD_start-r_ssaGLOD_end),0.f,1.f));
	return lod;
#else
	return 1.0f;
#endif
}

