#include "stdafx.h"
#include "WindowLighting.h"
#include "SkeletonX.h"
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

void LightList::Upload(float RainAmount, float RainTime) const
{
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

void ApplyRigid(const Fbox& LocalBox, const Fmatrix& World)
{
	Fbox Box;
	Box.xform(LocalBox, World);
	LightList Lights;
	Lights.Select({&Box, 1});
	// Rigid glass has no per-instance history: use the weather alone, without cover.
	const float Density = GlobalRainDensity();
	Lights.Upload(Density > 0.05f ? Density : 0.f, RDEVICE.fTimeGlobal);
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
	Cache.Lights.Upload(Cache.Rain.GetAmount(), Cache.Rain.GetTime());
}
