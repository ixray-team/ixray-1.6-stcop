#include "stdafx.h"
#include "WindowLighting.h"
#include "SkeletonX.h"
#include <tuple>
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include "../../xrEngine/Rain.h"

namespace WindowLighting
{
static float PeakAttenuation(const light& Source, float InvRangeSquared, float CosOuter, std::span<const Fbox> Bounds)
{
	float Best = 0.f;
	for (const Fbox& Box : Bounds)
	{
		const Fvector& P = Source.position;
		const Fvector Nearest = {std::clamp(P.x, Box.min.x, Box.max.x), std::clamp(P.y, Box.min.y, Box.max.y), std::clamp(P.z, Box.min.z, Box.max.z)};
		const float DistanceSquared = P.distance_to_sqr(Nearest);
		const float Factor = DistanceSquared * InvRangeSquared;
		if (Factor >= 1.f)
		{
			continue;
		}

		float Angular = 1.f;
		if (Source.flags.type == IRender_Light::SPOT)
		{
			const Fvector& D = Source.direction;
			const Fvector Far = {D.x >= 0.f ? Box.max.x : Box.min.x, D.y >= 0.f ? Box.max.y : Box.min.y, D.z >= 0.f ? Box.max.z : Box.min.z};
			// Upper bound on dot(axis, ray) anywhere on this part, including its edges.
			const float MaxAxial = (Far - P).dotproduct(D);
			if (MaxAxial <= 0.f || MaxAxial * MaxAxial <= DistanceSquared * CosOuter * CosOuter)
			{
				continue;
			}
			if (DistanceSquared > 0.f)
			{
				const float MaxCos = MaxAxial / std::sqrt(DistanceSquared);
				Angular = std::clamp((MaxCos - CosOuter) / std::max(0.2f * (1.f - CosOuter), 1e-5f), 0.f, 1.f);
			}
		}
		Best = std::max(Best, Angular * _sqr(1.f - Factor) / (1.f + 2.f * Factor));
	}
	return Best;
}

void LightList::Select(std::span<const Fbox> Bounds)
{
	PROF_EVENT("WindowLighting::Select");
	if (!g_SpatialSpace || Bounds.empty())
	{
		Count = 0;
		return;
	}
	Fbox QueryBox = Bounds.front();
	for (const Fbox& Box : Bounds.subspan(1))
	{
		QueryBox.merge(Box);
	}

	struct Candidate
	{
		light* Lamp;
		float Score, InvRangeSquared, CosOuter, Lod;
	};
	Candidate Best[MaxLights];
	u32 Size = 0;
	// Query logical lights, before shadowed points are split into six draw calls.
	static thread_local xr_vector<ISpatialShared> Candidates;
	g_SpatialSpace->q_box(Candidates, 0, ESPATIAL_TYPE::LIGHTSOURCE, QueryBox);
	for (const auto& Spatial : Candidates)
	{
		auto* Lamp = static_cast<light*>(Spatial->dcast_Light());
		if (!Lamp || !Lamp->flags.bActive || Lamp->flags.bStatic || Lamp->flags.bHudMode || Lamp->range <= EPS_S ||
			(Lamp->flags.type != IRender_Light::POINT && Lamp->flags.type != IRender_Light::SPOT))
		{
			continue;
		}
		const float Lod = Lamp->get_LOD();
		const float Intensity = Lamp->color.intensity() * Lod;
		if (Intensity <= 0.f)
		{
			continue;
		}
		const float InvRangeSquared = 1.f / _sqr(Lamp->range);
		const float CosOuter = Lamp->flags.type == IRender_Light::SPOT ? std::cos(0.5f * Lamp->cone) : -1.f;
		float Score = Intensity * PeakAttenuation(*Lamp, InvRangeSquared, CosOuter, Bounds);
		if (!(Score > 0.f))
		{
			continue;
		}
		// Avoid swapping the fourth slot every frame when contributions are nearly equal.
		for (u32 I = 0; I < Count; ++I)
		{
			if (Lights[I].Id == Lamp->SpotShadowCacheId)
			{
				Score *= 1.05f;
				break;
			}
		}
		u32 At = 0;
		while (At < Size && (Best[At].Score > Score || (Best[At].Score == Score && Best[At].Lamp->SpotShadowCacheId < Lamp->SpotShadowCacheId)))
		{
			++At;
		}
		if (At < MaxLights)
		{
			Size = std::min(Size + 1, MaxLights);
			std::move_backward(Best + At, Best + Size - 1, Best + Size);
			Best[At] = {Lamp, Score, InvRangeSquared, CosOuter, Lod};
		}
	}
	Count = Size;
	for (u32 I = 0; I < Count; ++I)
	{
		const Candidate& Pick = Best[I];
		const light& Lamp = *Pick.Lamp;
		const Fvector Color = {Lamp.color.r * Pick.Lod, Lamp.color.g * Pick.Lod, Lamp.color.b * Pick.Lod};
		Lights[I] = {Lamp.SpotShadowCacheId, Lamp.position, Pick.InvRangeSquared, Lamp.direction, Pick.CosOuter, {Color.x, Color.y, Color.z, u_diffuse2s(Color.x, Color.y, Color.z)}};
	}
	Candidates.clear(); // Retain scratch capacity, never a reference into a level or viewer.
}

static float GlobalRainDensity()
{
	if (!UseCarGlassRainDrops || !g_pGamePersistent)
	{
		return 0.f;
	}
	const CEnvironment& Environment = g_pGamePersistent->Environment();
	if (!Environment.CurrentEnv || !Environment.eff_Rain || !Environment.eff_Rain->IsEnabled)
	{
		return 0.f;
	}

	return clampr(Environment.CurrentEnv->rain_density, 0.f, 1.f);
}

void GlassRain::Update(const Fbox& WorldBox)
{
	if (LastFrame == RDEVICE.dwFrame)
	{
		return;
	}
	LastFrame = RDEVICE.dwFrame;

	// Weather blends rain out gradually; a trace of density is not rain on the glass.
	const float Density = GlobalRainDensity();
	const bool IsRaining = Density > 0.05f && g_pGameLevel;
	if (IsRaining)
	{
		// Start the probe just above the whole model, so the vehicle's own roof does not count as cover.
		Fvector Probe;
		WorldBox.getcenter(Probe);
		Probe.y = WorldBox.max.y + 0.05f;
		if (!HasRayPick || RDEVICE.dwTimeGlobal - LastRayPickTime >= 1000 || Probe.distance_to_sqr(LastProbe) > 1.f)
		{
			collide::rq_result Result;
			IsUnderCover = g_pGameLevel->ObjectSpace.RayPick(Probe, Fvector().set(0.f, 1.f, 0.f), 50.f, collide::rqtStatic, Result, nullptr);
			LastRayPickTime = RDEVICE.dwTimeGlobal;
			LastProbe = Probe;
			HasRayPick = true;
		}
	}
	else
	{
		HasRayPick = false;
	}

	if (RDEVICE.Paused())
	{
		return;
	}
	const float Delta = clampr(RDEVICE.fTimeDelta, 0.f, 1.f);
	const bool IsWetting = IsRaining && !IsUnderCover;
	if (IsWetting && Amount < Density)
	{
		Amount = std::min(Amount + 0.1f * Delta, Density);
	}
	else if (!IsWetting || Amount > Density)
	{
		// Without fresh rain the drops stay where they are and dry slowly (about 50 s from full).
		const float Target = IsWetting ? Density : 0.f;
		Amount = std::max(Amount - 0.02f * Delta, Target);
	}

	if (IsWetting)
	{
		// New drops only arrive while it rains on the glass; heavier rain refreshes them faster.
		Time += 2.f * Delta * Density / std::max(1.5f - Density, 0.1f);
		if (Time > 99000.f)
		{
			Time = 0.f;
		}
	}
}

static bool HasWindowLightConstant()
{
	const RHIShaderConstant* Constant = RCache.hemi.WindowLightData;
	return Constant != nullptr && (Constant->destination & RC_dest_pixel) && Constant->fixed_id <= 0;
}

void LightList::Upload(float RainAmount, float RainTime) const
{
	if (!HasWindowLightConstant())
		return;
	// WindowLightData in forward_base.ps: count, rain amount, time and drop mode, then three float4 rows per source.
	static_assert(sizeof(Fvector4) == 16);
	Fvector4 Rows[1 + 3 * MaxLights]{};
	// r2_rain_drops_mode procedural switches the glass to the same procedural drop layers as the visor.
	Rows[0].set(float(Count), RainAmount, RainTime, g_RainDropsMode == 1 ? 1.f : 0.f);
	const Fmatrix& View = RCache.xforms.m_v;
	for (u32 I = 0; I < Count; ++I)
	{
		const Source& Lamp = Lights[I];
		Fvector P, D;
		View.transform_tiny(P, Lamp.Position);
		View.transform_dir(D, Lamp.Direction);
		Rows[1 + 3 * I].set(P.x, P.y, P.z, Lamp.InvRangeSquared);
		Rows[2 + 3 * I] = Lamp.Color;
		Rows[3 + 3 * I].set(D.x, D.y, D.z, Lamp.CosOuter);
	}
	RCache.SetPixelConstantBlock(*RCache.hemi.WindowLightData, Rows, sizeof(Rows));
}

#if defined(IXRAY_UNIT_TEST)
static Fbox LastRigidDryGlass;
static u32 LastRigidFrame = u32(-1);
#endif

static void SetDryGlass(const Fbox& Box, bool Rigid = false)
{
#if defined(IXRAY_UNIT_TEST)
	if (Rigid)
	{
		LastRigidDryGlass = Box;
		LastRigidFrame = RDEVICE.dwFrame;
	}
#endif
	RCache.set_c("DryGlassMin", Box.min.x, Box.min.y, Box.min.z, 0.f);
	RCache.set_c("DryGlassMax", Box.max.x, Box.max.y, Box.max.z, 0.f);
}

#if defined(IXRAY_UNIT_TEST)
bool CurrentDryGlassForTest(Fbox& box)
{
	if (LastRigidFrame == u32(-1))
		return false;
	box = LastRigidDryGlass;
	return true;
}
#endif

void ApplyRigid(const Fbox& LocalBox, const Fmatrix& World)
{
	SetDryGlass({}, true);
	if (!HasWindowLightConstant())
		return;
	Fbox Box;
	Box.xform(LocalBox, World);
	LightList Lights;
	Lights.Select({&Box, 1});
	// Rigid glass has no per-instance history: use the weather alone, without cover.
	const float Density = GlobalRainDensity();
	Lights.Upload(Density > 0.05f ? Density : 0.f, RDEVICE.fTimeGlobal);
}
}

namespace WindowLighting
{
struct GlassTriangle
{
	Fvector Points[3];
};

struct Pane
{
	CSkeletonX* Surface;
	Fbox Box;
	xr_vector<GlassTriangle> Faces;
	xr_vector<GlassPoint> Points;
	xr_vector<u32> Triangles;
};

// A single window material can contain the windshield, gauges and headlights.
// Join coincident bind-pose vertices across UV seams, without modifying the shared mesh.
template <typename Vertex>
static void CollectPanes(CSkeletonX& Surface, ref_smem<Vertex>& Vertices, xr_vector<Pane>& Panes, bool NeedFaces)
{
	if (!*Surface.m_Indices || !*Vertices || Vertices.size() > 65536)
	{
		return;
	}
	xr_map<std::tuple<float, float, float>, u16> Welded;
	xr_vector<u16> Parents(Vertices.size());
	for (u32 I = 0; I < Parents.size(); ++I)
	{
		const Fvector P = Vertices[I].P;
		Parents[I] = Welded.try_emplace(std::make_tuple(P.x, P.y, P.z), u16(I)).first->second;
	}
	const auto Root = [&](u16 I)
	{
		while (I != Parents[I])
		{
			Parents[I] = Parents[Parents[I]];
			I = Parents[I];
		}
		return I;
	};
	auto& Indices = Surface.m_Indices;
	for (u32 I = 0; I + 2 < Indices.size(); I += 3)
	{
		if (Indices[I] >= Parents.size() || Indices[I + 1] >= Parents.size() || Indices[I + 2] >= Parents.size())
		{
			return;
		}
		const u16 First = Root(Indices[I]);
		Parents[Root(Indices[I + 1])] = First;
		Parents[Root(Indices[I + 2])] = First;
	}
	xr_map<u16, size_t> Groups;
	for (u32 I = 0; I + 2 < Indices.size(); I += 3)
	{
		auto [It, Added] = Groups.try_emplace(Root(Indices[I]), Panes.size());
		if (Added)
		{
			auto& Part = Panes.emplace_back();
			Part.Surface = &Surface;
			Part.Box.invalidate();
		}
		auto& Part = Panes[It->second];
		Part.Triangles.push_back(I);
		if (NeedFaces)
		{
			auto& Face = Part.Faces.emplace_back();
			for (u32 J = 0; J < 3; ++J)
			{
				Face.Points[J] = Vertices[Indices[I + J]].P;
			}
		}
	}
	// Only sample each distinct bind position once, including UV seams.
	for (const auto& Entry : Welded)
	{
		const auto It = Groups.find(Root(Entry.second));
		if (It != Groups.end())
		{
			const auto& V = Vertices[Entry.second];
			auto& Part = Panes[It->second];
			Part.Box.modify(V.P);
			Part.Points.push_back({ V.P, PrimaryBone(V) });
		}
	}
}

static xr_shared_ptr<const GlassLayout> MakeGlassLayout(xr_vector<Pane>& Panes)
{
	if (Panes.empty())
	{
		return {};
	}
	auto Layout = xr_make_shared<GlassLayout>();
	for (auto& Part : Panes)
	{
		if (Part.Points.empty())
		{
			continue;
		}
		// Match a separately modelled inner face by mount and both bounds.
		// Do not merge adjacent windows just because their edges touch.
		const auto SamePane = [&](const GlassPane& Glass)
		{
			constexpr float Thickness = 0.012f;
			return Glass.Points.front().Bone == Part.Points.front().Bone &&
				Glass.Box.min.similar(Part.Box.min, Thickness) && Glass.Box.max.similar(Part.Box.max, Thickness);
		};
		const auto It = std::find_if(Layout->begin(), Layout->end(), SamePane);
		const bool NewPane = It == Layout->end();
		auto& Glass = NewPane ? Layout->emplace_back() : *It;
		if (NewPane)
		{
			Glass.Box = Part.Box;
			Glass.Points = std::move(Part.Points);
		}
		else
		{
			Glass.Points.insert(Glass.Points.end(), Part.Points.begin(), Part.Points.end());
		}
		Glass.Pieces.push_back({ Part.Surface->ChildIDX, std::move(Part.Triangles) });
	}
	return Layout;
}

static bool UnderWindshield(const Fvector& Center, xr_vector<Pane>& Panes)
{
	// Fan upwards and forwards, including nearly vertical windscreens. Count
	// directions, not triangles: double-sided glass must not count as two hits.
	u32 Hits = 0;
	for (float Forward : {2.86f, 1.25f, 0.67f, 0.33f, 0.167f, 0.05f, -0.1f, -0.2f})
	{
		const Fvector Direction = Fvector().set(0.f, 1.f, Forward);
		const bool Covered = std::any_of(Panes.begin(), Panes.end(), [&](Pane& Part)
		{
			Fvector Size;
			Part.Box.getsize(Size);
			if (Size.x < 0.65f || Size.y < 0.28f || Center.x < Part.Box.min.x || Center.x > Part.Box.max.x)
			{
				return false;
			}
			for (auto& Face : Part.Faces)
			{
				float U, V, Height;
				if (CDB::TestRayTri(Center, Direction, Face.Points, U, V, Height, false) &&
					Height > 0.09f && Height < 0.78f && std::abs(Height * Forward) < 0.85f)
				{
					return true;
				}
			}
			return false;
		});
		if (Covered && ++Hits >= 2)
		{
			return true;
		}
	}
	return false;
}
}

void CKinematics::BuildWindowPanes()
{
	const bool Dynamic = LightingModeIsDynamicRender();
	static const shared_str Window = WindowLighting::Material;
	static const shared_str Needle = "models\\dashboard_needle";
	xr_vector<WindowLighting::Pane> Panes;
	Fbox Gauges;
	Gauges.invalidate();
	for (auto* Child : children)
	{
		auto& Surface = *static_cast<CSkeletonX*>(Child);
		const shared_str Material = Surface.getCompiledShaderName();
		if (Material == Window)
		{
			if (*Surface.Vertices1W)
			{
				WindowLighting::CollectPanes(Surface, Surface.Vertices1W, Panes, Dynamic);
			}
			else if (*Surface.Vertices2W)
			{
				WindowLighting::CollectPanes(Surface, Surface.Vertices2W, Panes, Dynamic);
			}
			else if (*Surface.Vertices3W)
			{
				WindowLighting::CollectPanes(Surface, Surface.Vertices3W, Panes, Dynamic);
			}
			else if (*Surface.Vertices4W)
			{
				WindowLighting::CollectPanes(Surface, Surface.Vertices4W, Panes, Dynamic);
			}
		}
		else if (Material == Needle)
		{
			Gauges.merge(Surface.vis.box);
		}
	}
	GlassPanes = WindowLighting::MakeGlassLayout(Panes);
	if (!Dynamic || !GlassPanes)
	{
		return;
	}
	Gauges.grow(Fvector().set(0.22f, 0.14f, 0.12f));
	for (const auto& Part : Panes)
	{
		Fvector Center, Size;
		Part.Box.getcenter(Center);
		Part.Box.getsize(Size);
		if (Size.x > 0.72f || Size.y > 0.31f || Size.z > 0.22f)
		{
			continue;
		}
		// Needle geometry also covers armoured vehicles with narrow vision ports.
		if (Gauges.contains(Center) || (std::abs(Center.x) < 0.65f && Size.x > 0.035f && WindowLighting::UnderWindshield(Center, Panes)))
		{
			Fbox& Dry = Part.Surface->DryGlass;
			if (Dry.min.x == Dry.max.x)
			{
				Dry.invalidate();
			}
			Fbox Padded = Part.Box;
			Dry.merge(Padded.grow(0.002f));
		}
	}
}

void CSkeletonX::BuildWindowBounds()
{
	if (!*Vertices1W || !*m_Indices)
	{
		return;
	}
	// Most vehicles put several rigid panes in one surface. Group whole triangles by
	// bone and X/Z quadrant; even a triangle crossing a split stays inside its box.
	Fvector Center;
	vis.box.getcenter(Center);
	xr_map<std::pair<u32, u32>, Fbox> Groups;
	for (u32 I = 0; I + 2 < m_Indices.size(); I += 3)
	{
		const auto& A = Vertices1W[m_Indices[I]];
		const auto& B = Vertices1W[m_Indices[I + 1]];
		const auto& C = Vertices1W[m_Indices[I + 2]];
		if (A.m != B.m || A.m != C.m)
		{
			return; // A triangle spanning bones needs their combined hull, as for blended vertices.
		}
		const Fvector Sum = A.P + B.P + C.P;
		const u32 Quadrant = (Sum.x > 3.f * Center.x ? 1u : 0u) | (Sum.z > 3.f * Center.z ? 2u : 0u);
		auto [It, Inserted] = Groups.try_emplace({A.m, Quadrant});
		if (Inserted)
		{
			It->second.invalidate();
		}
		It->second.modify(A.P).modify(B.P).modify(C.P);
	}
	xr_vector<WindowLighting::BoneBounds> Parts;
	for (const auto& [Key, Box] : Groups)
	{
		Parts.push_back({Key.first, Box});
	}
	if (!Parts.empty())
	{
		WindowBounds.create(crc32(Parts.data(), Parts.size() * sizeof(Parts[0])), u32(Parts.size()), Parts.data());
	}
}

void CKinematics::ApplyWindowLights(CSkeletonX& Drawn, const Fmatrix& World, const CBoneInstance* Pose)
{
	if (!WindowLights)
	{
		WindowLights = xr_make_unique<WindowLighting::Instance>();
	}
	auto& Cache = *WindowLights;
	if (Cache.Frame != RDEVICE.dwFrame || std::memcmp(Cache.World.m, World.m, sizeof(World.m)) != 0)
	{
		Cache.Frame = RDEVICE.dwFrame;
		Cache.World = World;
		Cache.Bounds.clear();
		static const shared_str Material = WindowLighting::Material;
		for (auto* Child : children)
		{
			auto& Surface = *static_cast<CSkeletonX*>(Child);
			if (!Surface.visible || (&Surface != &Drawn && Surface.getCompiledShaderName() != Material))
			{
				continue;
			}
			if (*Surface.WindowBounds)
			{
				for (u32 I = 0; I < Surface.WindowBounds.size(); ++I)
				{
					const auto& Part = Surface.WindowBounds[I];
					if (LL_GetBoneVisible(u16(Part.Bone)))
					{
						Fmatrix Transform;
						Transform.mul_43(World, Pose[Part.Bone].mRenderTransform);
						Cache.Bounds.emplace_back().xform(Part.Box, Transform);
					}
				}
			}
			else
			{
				// Skinning interpolates between transformed positions, not between disjoint boxes.
				Fbox Hull;
				Hull.invalidate();
				for (u32 I = 0; I < Surface.BonesUsed.size(); ++I)
				{
					Fmatrix Transform;
					Transform.mul_43(World, Pose[Surface.BonesUsed[I]].mRenderTransform);
					Hull.merge(Fbox().xform(Surface.vis.box, Transform));
				}
				if (Hull.is_valid())
				{
					Cache.Bounds.push_back(Hull);
				}
			}
		}
		Cache.Lights.Select(Cache.Bounds);
		Fbox ModelBox;
		ModelBox.xform(vis.box, World);
		Cache.Rain.Update(ModelBox);
	}
	WindowLighting::SetDryGlass(Drawn.DryGlass);
	Cache.Lights.Upload(Cache.Rain.GetAmount(), Cache.Rain.GetTime());
}
