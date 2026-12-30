#include "StdAfx.h"
#include "Level.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/bone.h"
#include "../xrPhysics/PhysicsShell.h"
#include "Hit.h"
#ifdef IXRAY_UNIT_TEST
#include "xrMessages.h"
#endif
#include "../Include/xrRender/BodyDentSampling.h"
#include "CarImpactSurface.h"
#include <array>
#include "../xrCore/Save/SaveInterface.h"
#include "../xrCore/math/_random.h"
#include <algorithm>
#include <cmath>
#include <iterator>

namespace CarDeformation
{
	using Dent = IKinematics::BodyDent;
	constexpr u32 LegacyMagic = 0x444E5431; // DNT1
	constexpr u32 SeedMagic = 0x444E5432; // DNT2
	constexpr u32 CapsuleMagic = 0x444E5433;
	constexpr u32 PatchMagic = 0x444E5434; // DNT4: 21 x 15 depth samples
	constexpr u32 SaveMagic = 0x444E5435; // DNT5: additional mask for finite wall limits
	constexpr u8 Limit = 8;
	constexpr float MinContactWeight = 0.1f;
	constexpr float MaxRadius = 2.4f;
	constexpr float MaxDepthRatio = 0.55f;

	// File sanity bound only. Runtime reach is measured from the vehicle.
	constexpr float MaxStoredReach = 200.f;

	u32 NextSeed()
	{
		static thread_local CFFxRandom Patterns;
		return 1u + Patterns.next_int();
	}

	struct ContactWindow
	{
		struct Sample
		{
			Fvector Delta;
			Fvector Normal;
			float Weight;
		};

		u32 Started = 0;
		u32 Seed = 0;
		// GE_HIT carries a full object ID, including 0xffffffff for level geometry.
		ALife::_OBJECT_ID Source = ALife::INVALID_OBJECT_ID;
		u16 Bone = 0;
		Fvector Position;
		Fvector Center;
		Fvector Inward;
		float Power = 0.f;
		std::array<Sample, 8> Samples{};
		u8 Count = 0;
		Fvector Size{};
		Fvector ModelCenter{};
		ImpactGeometry Geometry;
		bool VisualOnly = false;
		float AvailableHealth = 1.f;
		bool Confirmed = false;
		bool Received = false;

		bool Matches(const SHit& Hit) const
		{
			// GE_HIT preserves these fields exactly. Its direction is quantized.
			return !VisualOnly && !Received && Bone == Hit.boneID && Source == Hit.weaponID && Position == Hit.p_in_bone_space;
		}

		// Prefer the most energetic contact, including a late roof strike.
		// Rebase previous samples instead of adding their energies together.
		void Observe(const Fvector& Point, const Fvector& Normal, float Strength)
		{
			if (!(Strength > 0.f))
			{
				return;
			}
			if (Strength <= Power)
			{
				Collect(Point, Normal, Strength);
				return;
			}
			if (Power <= 0.f)
			{
				Center = Point;
				Inward = Normal;
				Power = Strength;
				return;
			}
			Fvector Delta;
			Delta.sub(Point, Center);
			if (!Compatible(Delta, Normal))
			{
				return;
			}
			const Fvector OldCenter = Center, OldNormal = Inward;
			const float OldPower = Power;
			const auto OldSamples = Samples;
			const u8 OldCount = Count;
			Center = Point;
			Inward = Normal;
			Power = Strength;
			Count = 0;
			Collect(OldCenter, OldNormal, OldPower);
			for (u8 Index = 0; Index < OldCount; ++Index)
			{
				const auto& Item = OldSamples[Index];
				Fvector OldPoint;
				OldPoint.add(OldCenter, Item.Delta);
				Collect(OldPoint, Item.Normal, Item.Weight * OldPower);
			}
		}

		bool Compatible(const Fvector& Delta, const Fvector& Normal) const
		{
			// Compare per-axis extents, so a long bus can span its roof without
			// also accepting impacts a bus-length away across its width.
			const float Along = Delta.dotproduct(Inward);
			const float Distance2 = Delta.square_magnitude();
			return Normal.dotproduct(Inward) >= 0.75f &&
				std::abs(Delta.x) <= Size.x && std::abs(Delta.y) <= Size.y && std::abs(Delta.z) <= Size.z &&
				Distance2 <= MaxStoredReach * MaxStoredReach && std::abs(Along) <= 0.75f &&
				(Distance2 < 0.01f || Along * Along <= 0.5f * Distance2);
		}

		void Collect(const Fvector& Point, const Fvector& Normal, float Strength)
		{
			if (Strength < MinContactWeight * Power)
			{
				return;
			}
			Fvector Delta;
			Delta.sub(Point, Center);
			const float Distance2 = Delta.square_magnitude();
			if (Distance2 < 0.01f || !Compatible(Delta, Normal))
			{
				return;
			}
			const float Weight = std::min(Strength / Power, 1.f);
			Sample* Weakest = nullptr;
			float Worst = flt_max;
			for (u8 Index = 0; Index < Count; ++Index)
			{
				auto& Item = Samples[Index];
				if (Delta.distance_to_sqr(Item.Delta) < 0.01f)
				{
					// Repeated solver contacts at one spot must not add up.
					if (Weight > Item.Weight)
					{
						Item = { Delta, Normal, Weight };
					}
					return;
				}
				const float Score = Item.Delta.square_magnitude() * _sqr(Item.Weight);
				if (Score < Worst)
				{
					Weakest = &Item;
					Worst = Score;
				}
			}
			if (Count < std::size(Samples))
			{
				Samples[Count++] = { Delta, Normal, Weight };
			}
			else if (Weakest && Distance2 * _sqr(Weight) > Worst)
			{
				*Weakest = { Delta, Normal, Weight };
			}
		}

		bool Extend(Dent& Value, float RadiusFactor) const
		{
			// Fit one line through the strongest hit. Rank both sides by
			// reach times strength, keeping full depth at the anchor.
			const float Width = Value.Radius * RadiusFactor;
			const auto Score = [](const IKinematics::BodyDentSpan& Span)
			{
				return Span.Back * Span.BackWeight + Span.Front * Span.FrontWeight;
			};
			if (!Count)
			{
				return false;
			}
			// A merged impact has its own anchor. Express every sample in the
			// stored dent's frame before fitting or lengthening its segment.
			Fvector Origin;
			Origin.sub(Center, Value.Center);
			const bool HasSpan = Value.Span.Front > 0.f || Value.Span.Back > 0.f;
			float Best = Score(Value.Span);
			bool Changed = false;
			for (u8 Index = 0; Index < (HasSpan ? 1 : Count); ++Index)
			{
				auto Candidate = HasSpan ? Value.Span : IKinematics::BodyDentSpan{};
				if (!HasSpan)
				{
					Candidate.Axis.add(Origin, Samples[Index].Delta);
					if (Candidate.Axis.square_magnitude() < 0.01f)
					{
						continue;
					}
					Candidate.Axis.normalize();
				}
				for (u8 Other = 0; Other <= Count; ++Other)
				{
					Sample Item{ Origin, Inward, 1.f };
					if (Other < Count)
					{
						Item = Samples[Other];
						Item.Delta.add(Origin);
					}
					const float Projection = Candidate.Axis.dotproduct(Item.Delta);
					if (Item.Delta.square_magnitude() - _sqr(Projection) > _sqr(0.6f * Width))
					{
						continue;
					}
					float& Reach = Projection < 0.f ? Candidate.Back : Candidate.Front;
					float& End = Projection < 0.f ? Candidate.BackWeight : Candidate.FrontWeight;
					const float Distance = std::abs(Projection);
					// Close, weak samples should not cut a notch in the primary dent.
					const float Weight = std::max(Item.Weight, _sqr(std::max(0.f, 1.f - _sqr(Distance / Width))));
					if (Distance >= 0.1f && Distance <= MaxStoredReach && Distance * Weight > Reach * End && (!HasSpan || Distance >= Reach))
					{
						Reach = Distance;
						End = Weight;
					}
				}
				if (Score(Candidate) > Best + EPS)
				{
					Best = Score(Candidate);
					Value.Span = Candidate;
					Changed = true;
				}
			}
			return Changed;
		}
	};

	bool Valid(const Dent& Value)
	{
		const auto& Span = Value.Span;
		if (Value.Patch)
		{
			const auto& Grid = *Value.Patch;
			if (Span.Back != 0.f || Span.Front != 0.f || !_valid(Grid.Right) ||
				!fsimilar(Grid.Right.square_magnitude(), 1.f, EPS_L) || !_valid(Value.Offset) ||
				!(Value.Offset.square_magnitude() > 0.f) || std::abs(Value.Offset.dotproduct(Grid.Right)) > EPS_L * Value.Offset.magnitude() ||
				!(Grid.StepX >= 0.025f && Grid.StepX <= MaxStoredReach / (Patch::Columns - 1) + EPS) ||
				!(Grid.StepY >= 0.025f && Grid.StepY <= MaxStoredReach / (Patch::Rows - 1) + EPS) ||
				std::any_of(std::begin(Grid.Stop), std::end(Grid.Stop), [&](float Stop)
				{
					return !(Stop >= 0.f) || Stop > Value.Radius * MaxDepthRatio * 1000.f + 1.f;
				}) ||
				!std::any_of(std::begin(Grid.Depth), std::end(Grid.Depth), [](u8 Depth) { return Depth != 0; }))
			{
				return false;
			}
		}
		const auto ValidEnd = [](float Reach, float Weight)
		{
			return (Reach == 0.f || (Reach >= 0.1f && Reach <= MaxStoredReach + EPS)) && Weight >= 0.f && Weight <= 1.f;
		};
		return ValidEnd(Span.Back, Span.BackWeight) && ValidEnd(Span.Front, Span.FrontWeight) &&
			_valid(Span.Axis) && ((Span.Back == 0.f && Span.Front == 0.f) || fsimilar(Span.Axis.square_magnitude(), 1.f, EPS_L)) &&
			_valid(Value.Center) && _valid(Value.Offset) && Value.Center.square_magnitude() < 10000.f &&
			Value.Radius >= 0.6f && Value.Radius <= MaxRadius &&
			Value.Offset.square_magnitude() <= _sqr(MaxDepthRatio * Value.Radius) + EPS;
	}

	float DepthLimit(float Radius, const IKinematics::BodyDentSettings& Settings, bool Footprint = false)
	{
		// Budget the base stroke independently from the exaggerated effects.
		// Beyond the normal range, shrinking the stroke would cancel out the
		// controls. The field limits lateral flow and total displacement.
		const float Width = Radius * Settings.RadiusFactor;
		const float Folds = std::min(Settings.Randomness, 4.f);
		// Patch flow is independently limited by the cell spacing. The
		// spherical fallback needs a larger allowance for its free rim.
		const float Spread = std::min(Settings.Spread, Footprint ? 0.5f : 2.f);
		const float Rim = std::min(Settings.Bulge, Footprint ? 0.5f : 2.f);
		const float Noise = std::min(1.f, 0.67f * Folds);
		const float A = std::max(1.6f + 0.6f * Noise + Spread, 3.8f * Rim + 1.4f * Spread);
		const float B = 6.f * Width * Spread * Folds;
		const float Ratio = 2.f / (A + std::sqrt(A * A + 4.f * B));
		const float Depth = std::min(MaxDepthRatio * std::min(Radius, Width), Ratio * Width);
		// Store the limited depth so even a partial repair takes effect immediately.
		return Settings.MaxOffset > 0.f ? std::min(Depth, Settings.MaxOffset) : Depth;
	}

	bool InitDent(Dent& Impact, const Fvector& Center, const Fvector& Inward, float Loss, float Factor,
		const IKinematics::BodyDentSettings& Settings, bool Footprint = false)
	{
		// Limit the base slope independently of the visible folds.
		const float Strength = std::min(Loss * Factor, 2.f);
		const float Radius = std::min(0.65f + 1.25f * std::sqrt(Strength), MaxRadius);
		const float Depth = std::min(0.85f * Strength, DepthLimit(Radius, Settings, Footprint));
		if (!(Depth > EPS))
		{
			return false;
		}

		Impact.Center = Center;
		Impact.Offset.mul(Inward, Depth);
		Impact.Radius = Radius;
		return Valid(Impact);
	}

	Dent* StoreDent(xr_vector<Dent>& Dents, Dent& Impact, u32 Seed)
	{
		// New imprints get a private pattern. Merging and repairing an existing
		// dent keep its seed, without consuming the gameplay random sequence.
		Impact.Seed = Seed ? Seed : NextSeed();
		if (Dents.size() < Limit)
		{
			Dents.push_back(Impact);
			return &Dents.back();
		}

		auto Weakest = std::min_element(Dents.begin(), Dents.end(), [](const Dent& A, const Dent& B)
		{
			return A.Offset.square_magnitude() < B.Offset.square_magnitude();
		});
		if (Weakest->Offset.square_magnitude() < Impact.Offset.square_magnitude())
		{
			*Weakest = Impact;
			return &*Weakest;
		}
		return nullptr;
	}

	Dent* Add(xr_vector<Dent>& Dents, const Fvector& Center, const Fvector& Inward, float Loss, float Factor,
		const IKinematics::BodyDentSettings& Settings = IKinematics::BodyDentSettings{}, u32 Seed = 0)
	{
		Dent Impact;
		if (!InitDent(Impact, Center, Inward, Loss, Factor, Settings))
		{
			return nullptr;
		}
		const float Depth = Impact.Offset.magnitude();
		const float Radius = Impact.Radius;
		Dent* Closest = nullptr;
		float BestDistance = flt_max;
		for (Dent& Existing : Dents)
		{
			const float Distance = Existing.Center.distance_to_sqr(Center);
			if (!Existing.Patch && Distance < BestDistance && Distance < _sqr(0.45f * Settings.RadiusFactor * std::min(Radius, Existing.Radius)) &&
				Existing.Offset.dotproduct(Inward) > 0.7f * Existing.Offset.magnitude())
			{
				BestDistance = Distance;
				Closest = &Existing;
			}
		}

		if (Closest)
		{
			const float OldDepth = Closest->Offset.magnitude();
			// Keep both measured endpoints fixed during a local second hit.
			if (Closest->Span.Back == 0.f && Closest->Span.Front == 0.f)
			{
				Closest->Center.lerp(Closest->Center, Center, Depth / (Depth + OldDepth));
			}
			Closest->Radius = std::max(Radius, Closest->Radius);
			Closest->Offset.add(Impact.Offset);
			const float Combined = Closest->Offset.magnitude();
			const float MaxDepth = DepthLimit(Closest->Radius, Settings);
			if (Combined > MaxDepth)
			{
				Closest->Offset.mul(MaxDepth / Combined);
			}
			return Closest;
		}

		return StoreDent(Dents, Impact, Seed);
	}

	// Re-sample the later impact in the first wall's frame. Ordinary local
	// patches retain their strict original merge rules and never acquire a stop.
	bool ReprojectWall(const Dent& Existing, const Dent& Impact, float Cosine, float LimitDepth, Patch& Result)
	{
		const auto& From = *Impact.Patch;
		const auto& To = *Existing.Patch;
		Fvector Axis = Existing.Offset, Incoming = Impact.Offset;
		Axis.normalize();
		Incoming.normalize();
		Fvector Up, IncomingUp, Origin;
		Up.crossproduct(Axis, To.Right);
		IncomingUp.crossproduct(Incoming, From.Right);
		Origin.sub(Existing.Center, Impact.Center);
		if (std::abs(Origin.dotproduct(Axis)) > 0.25f)
		{
			return false;
		}
		int Overlap = 0, OldCount = 0, NewCount = 0;
		for (int I = 0; I < Patch::Count; ++I)
		{
			OldCount += To.Stop[I] != 0;
			Fvector Delta = Origin;
			Delta.mad(To.Right, float(I % Patch::Columns - Patch::Columns / 2) * To.StepX);
			Delta.mad(Up, float(I / Patch::Columns - Patch::Rows / 2) * To.StepY);
			BodyDentSampling::Lookup Sample;
			if (!Sample.Init(From, IncomingUp, Delta))
			{
				continue;
			}
			float Dx, Dy;
			const float Weight = Sample.Interpolate(From.Depth, Dx, Dy);
			Result.Depth[I] = u8(std::clamp(Weight * Cosine, 0.f, 255.f) + 0.5f);
			const float Coverage = Sample.Interpolate(From.Stop, Dx, Dy, true);
			if (Coverage < 0.5f)
			{
				continue;
			}
			const float Target = Sample.Interpolate(From.Stop, Dx, Dy) * 0.001f / Coverage;
			const float Height = (Target - Delta.dotproduct(Incoming)) / Cosine;
			Result.Stop[I] = std::clamp(Height, 0.f, LimitDepth) * 1000.f;
			NewCount += Result.Stop[I] != 0;
			Overlap += To.Stop[I] != 0 && Result.Stop[I] != 0;
		}
		return Overlap > 0 && 2 * Overlap >= std::max(OldCount, NewCount);
	}

	bool StorePatch(xr_vector<Dent>& Dents, Dent& Impact, const IKinematics::BodyDentSettings& Settings, bool* Merged = nullptr)
	{
		const bool Broad = Impact.Patch->HasStop();
		const float Added = Impact.Offset.magnitude();
		for (Dent& Existing : Dents)
		{
			if (!Existing.Patch || Existing.Patch->HasStop() != Broad)
			{
				continue;
			}
			const float Old = Existing.Offset.magnitude();
			if (!(Old > EPS && Added > EPS))
			{
				continue;
			}
			const float Cosine = Existing.Offset.dotproduct(Impact.Offset) / (Old * Added);
			const float Radius = std::max(Existing.Radius, Impact.Radius);
			const float LimitDepth = DepthLimit(Radius, Settings, true);
			Patch Aligned;
			if (Broad)
			{
				// Up to five degrees. Reprojection also handles the two
				// tangential axes trading places on nearly square vehicles.
				if (Cosine < 0.9962f || !ReprojectWall(Existing, Impact, Cosine, LimitDepth, Aligned))
				{
					continue;
				}
			}
			else if (Cosine < 0.99999f || Existing.Center.distance_to_sqr(Impact.Center) > 0.0025f ||
				Existing.Patch->Right.dotproduct(Impact.Patch->Right) < 0.99999f ||
				!fsimilar(Existing.Patch->StepX, Impact.Patch->StepX, 0.001f) ||
				!fsimilar(Existing.Patch->StepY, Impact.Patch->StepY, 0.001f))
			{
				continue;
			}
			const Patch& Incoming = Broad ? Aligned : *Impact.Patch;
			float Depths[Patch::Count];
			float Peak = 0.f;
			for (int I = 0; I < Patch::Count; ++I)
			{
				Depths[I] = std::min(LimitDepth, (Old * Existing.Patch->Depth[I] + Added * Incoming.Depth[I]) / 255.f);
				Peak = std::max(Peak, Depths[I]);
			}
			if (Peak <= EPS)
			{
				return false;
			}
			auto Combined = xr_make_shared<Patch>(*Existing.Patch);
			for (int I = 0; I < Patch::Count; ++I)
			{
				Combined->Depth[I] = u8(255.f * Depths[I] / Peak + 0.5f);
				// Absolute plane distances are limits, not additive impulses.
				Combined->Stop[I] = std::max(Combined->Stop[I], Incoming.Stop[I]);
			}
			if (Merged)
			{
				*Merged = true;
			}
			Existing.Patch = Combined;
			Existing.Offset.mul(Peak / Old);
			Existing.Radius = Radius;
			return true;
		}
		return StoreDent(Dents, Impact, Impact.Seed) != nullptr;
	}

	bool BuildPatch(Dent& Impact, const ContactWindow& Window, const xr_vector<Dent>& Previous,
		IKinematics& Model, CLevel& Context, ImpactScratch& Scratch, const IKinematics::BodyDentSettings& Settings)
	{
		const auto& Geometry = Window.Geometry;
		Scratch.Info = {};
		const float Depth = Impact.Offset.magnitude();
		Scratch.Info.Stroke = Depth;
		ImpactPlane Plane;
		if ((!Geometry.Static && Geometry.Shapes.empty()) || !Plane.Init(Window.Center, Window.Inward, Window.ModelCenter, Window.Size))
		{
			return false;
		}
#ifdef IXRAY_TRACE
		const bool Recording = g_TraceRecorder.HasChannel(Trace::ChannelCpu);
		if (Recording)
		{
			auto& Stats = Context.CarTrace;
			if (Geometry.Static)
			{
				Stats.DentQueries.fetch_add(1, std::memory_order_relaxed);
				Stats.OtherBoxes.fetch_add(1, std::memory_order_relaxed);
			}
			else
			{
				Stats.DentShapes.fetch_add(u32(Geometry.Shapes.size()), std::memory_order_relaxed);
			}
		}
#endif
		if (Geometry.Static && !Plane.GatherStatic(Context.ObjectSpace, Geometry, Depth + Geometry.Tolerance * 2.f + 0.1f, Scratch))
		{
			return false;
		}
#ifdef IXRAY_TRACE
		if (Recording && Geometry.Static)
		{
			Context.CarTrace.DentTriangles.fetch_add(u32(Scratch.Triangles.size()), std::memory_order_relaxed);
		}
#endif
		if (!Plane.SampleObstacle(Geometry, Window.Center, Depth, Scratch))
		{
			return false;
		}
		// The anchor may have shifted by half a cell to capture a narrow post.
		Impact.Center = Plane.Center;
		if (!Model.GetBodyDentProfile(Impact, Plane.Grid, Previous, Scratch.Profile))
		{
			Scratch.Info.Result = "no_profile";
			return false;
		}
		if (!Plane.Crush(Scratch, Depth, DepthLimit(Impact.Radius, Settings, true)))
		{
			return false;
		}
		Impact.Center = Plane.Center;
		Impact.Patch = xr_make_shared<Patch>(Plane.Grid);
		Impact.Seed = Window.Seed;
		if (!Valid(Impact))
		{
			Scratch.Info.Result = "invalid_patch";
			return false;
		}
		return true;
	}

	bool ApplyContact(xr_vector<Dent>& Dents, const ContactWindow& Window, float Maximum, float Immunity, float Factor,
		const IKinematics::BodyDentSettings& Settings, IKinematics* Model = nullptr, CLevel* Context = nullptr, ImpactScratch* Scratch = nullptr)
	{
		if (!(Window.Power > 0.f && Maximum > 0.f) || !(Window.VisualOnly || (Window.Received && Window.Confirmed)))
		{
			return false;
		}
		const float Loss = std::min(Window.Power * Immunity / Maximum, Window.AvailableHealth);
		if (Model && Context && Scratch)
		{
			Dent Impact;
			if (!InitDent(Impact, Window.Center, Window.Inward, Loss, Factor, Settings, true))
			{
				return false;
			}
#ifdef IXRAY_TRACE
			CTraceScope Scope("Car.DentSurface");
#endif
			const bool Built = BuildPatch(Impact, Window, Dents, *Model, *Context, *Scratch, Settings);
			bool Merged = false;
			const bool Stored = Built && StorePatch(Dents, Impact, Settings, &Merged);
#ifdef IXRAY_TRACE
			if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
			{
				auto& Stats = Context->CarTrace;
				(Built ? Stats.DentPatches : Stats.DentFallbacks).fetch_add(1, std::memory_order_relaxed);
				const auto& Info = Scratch->Info;
				string512 Text;
				xr_sprintf(Text, "source=%u bone=%u result=%s support=%s covered=%d samples=%d constrained=%d first=%.4f stroke=%.4f merged=%u stored=%u",
					u32(Window.Source), u32(Window.Bone), Info.Result, Info.Support, Info.Covered, Info.Samples, Info.Pressed,
					Info.First, Info.Stroke, u32(Merged), u32(Stored));
				g_TraceRecorder.ScopeText(Text);
			}
#endif
			if (Built)
			{
				return Stored;
			}
		}
		auto* Value = Add(Dents, Window.Center, Window.Inward, Loss, Factor, Settings, Window.Seed);
		if (!Value)
		{
			return false;
		}
		Window.Extend(*Value, Settings.RadiusFactor);
		return true;
	}

	void ScaleDent(Dent& Value, float Factor)
	{
		Value.Offset.mul(Factor);
		if (Value.Patch && Value.Patch->HasStop())
		{
			// Saved snapshots can still reference the old field.
			auto Grid = xr_make_shared<Patch>(*Value.Patch);
			for (auto& Height : Grid->Stop)
			{
				Height *= Factor;
			}
			Value.Patch = Grid;
		}
	}

	void Repair(xr_vector<Dent>& Dents, float Previous, float Health, float Maximum)
	{
		if (Health >= Maximum)
		{
			Dents.clear();
			return;
		}
		const float Remaining = (Maximum - Health) / (Maximum - Previous);
		for (Dent& Value : Dents)
		{
			ScaleDent(Value, Remaining);
		}
	}

	CPhysicsElement* FindElement(CPhysicsShell& Shell, const CODEGeom* Geometry)
	{
		// Several rigid collision bones can belong to a single dynamic element.
		for (u16 Index = 0; Index < Shell.get_ElementsNumber(); ++Index)
		{
			CPhysicsElement* Element = Shell.get_ElementByStoreOrder(Index);
			for (u16 Part = 0; Part < Element->numberOfGeoms(); ++Part)
			{
				if (Element->geometry(Part) == Geometry)
				{
					return Element;
				}
			}
		}
		return nullptr;
	}
}

struct CCar::BodyContactBuffer
{
	xrCriticalSection Mutex;
	xr_atomic_bool Active = false;
	xr_vector<CarDeformation::ContactWindow> Windows;
	Fvector ModelCenter{};
	CarDeformation::ImpactScratch Scratch;

	Fvector Size{};

	// Pair a local physics sample with its gameplay event exactly once.
	CarDeformation::ContactWindow* Receive(const SHit& Hit)
	{
		for (auto& Window : Windows)
		{
			if (Window.Matches(Hit))
			{
				Window.Received = true;
				return &Window;
			}
		}
		return nullptr;
	}
};

bool CCar::WantsPointImpact(u16 Bone) const
{
	return DentContacts && m_wheels_map.find(Bone) == m_wheels_map.end();
}

void CCar::OnBodyContact(ALife::_OBJECT_ID Source, u16 Bone, float Power, const Fvector& Direction, const Fvector& Position, u32 Started, ContactKind Kind, const CPHContact* Contact, bool First)
{
	if (!WantsPointImpact(Bone) || (Power <= 0.f && Kind != ContactKind::Primary))
	{
		return;
	}

	xrCriticalSectionGuard Guard(DentContacts->Mutex);
	auto& Windows = DentContacts->Windows;
	const u32 Duration = u32(CollisionHitCooldown() * 1000.f);
	const u32 Now = Device.dwTimeGlobal;
	auto* Current = Windows.empty() ? nullptr : &Windows.back();
	if (Kind == ContactKind::Secondary && (!Current || Current->Source != Source || Current->Started != Started))
	{
		return;
	}
	if (Kind == ContactKind::VisualOnly && Current && Now - Current->Started < Duration && Current->Source != Source)
	{
		return;
	}

	// A stronger anchor can only lower this sample's relative weight.
	// Reject it before looking up the physics element and inverting its pose.
	if (Kind != ContactKind::Primary && Current && Now - Current->Started < Duration &&
		Power < CarDeformation::MinContactWeight * Current->Power)
	{
		return;
	}

	Fvector Point, Normal;
	Fmatrix ContactToBind;
	if (!FindBodyImpact(Bone, Direction, Position, Point, Normal, &ContactToBind))
	{
		return;
	}
	// A point-only impact can precede the first damaging hit. Associate the
	// same samples with that event, without changing the damage timer.
	bool InWindow = Current && Current->Source == Source && Now - Current->Started < Duration;
	if (InWindow && Kind == ContactKind::Primary && Current->VisualOnly && Current->Power > 0.f)
	{
		// Static scenery shares one source ID. A roof hit and a wall hit
		// must not take each other's confirmation just because they coincide.
		Fvector Delta;
		Delta.sub(Point, Current->Center);
		InWindow = Current->Compatible(Delta, Normal);
	}
	if (Kind != ContactKind::Secondary && (!InWindow || (Kind == ContactKind::Primary && !Current->VisualOnly)))
	{
		if (Windows.size() >= CarDeformation::Limit)
		{
			Windows.erase(Windows.begin());
		}
		Current = &Windows.emplace_back();
		Current->ModelCenter = DentContacts->ModelCenter;
		Current->Size = DentContacts->Size;
		Current->Seed = CarDeformation::NextSeed();
		if (GetMaxHealth() > 0.f)
		{
			Current->AvailableHealth = std::clamp(GetfHealth() / GetMaxHealth(), 0.f, 1.f);
		}
		Current->Started = Started;
		Current->Source = Source;
		Current->VisualOnly = Kind == ContactKind::VisualOnly;
	}
	if (Kind == ContactKind::Primary)
	{
		Current->Started = Started;
		Current->VisualOnly = false;
		Current->Bone = Bone;
		Current->Position = Position;
	}
	const float OldPower = Current->Power;
	Current->Observe(Point, Normal, Power);
	if (Current->Power > OldPower)
	{
		Current->Geometry.Capture(Contact, First, ContactToBind, Point, Current->Size);
	}
	DentContacts->Active = true;
}

namespace CarDeformation
{
	// Several lamps can break in one impact. Keep one spatial sound at the
	// most displaced new failure, including when the light switch is off.
	const IKinematics::BodyDentLight* NewBrokenLight(const xr_vector<IKinematics::BodyDentLight>& Lights, const xr_vector<u8>& WasBroken)
	{
		const IKinematics::BodyDentLight* Result = nullptr;
		for (size_t Index = 0; Index < Lights.size(); ++Index)
		{
			const auto& Lamp = Lights[Index];
			if (!WasBroken[Index] && Lamp.Broken() && (!Result || Lamp.Shift.square_magnitude() > Result->Shift.square_magnitude()))
			{
				Result = &Lamp;
			}
		}
		return Result;
	}
}

Fvector CCar::DoorDentOffset(IKinematics& Model, u16 Bone) const
{
	// Lights and break sounds use the gameplay pose. Add the same visual
	// correction as the skinning pass, including hinges on parent leaves.
	Fvector Offset(0.f, 0.f, 0.f);
	if (!HasShiftedHinges)
	{
		return Offset;
	}
	const u16 Count = Model.LL_BoneCount();
	for (u16 Id = Bone; Id < Count; Id = Model.LL_GetData(Id).GetParentID())
	{
		for (const auto& Hinge : DentHinges)
		{
			if (Id == Hinge.Bone)
			{
				const Fmatrix& Parent = Hinge.Parent < Count ? Model.LL_GetBoneInstance(Hinge.Parent).mRenderTransform : Fidentity;
				Offset.add(Hinge.Correction(Parent, Model.LL_GetBoneInstance(Id).mRenderTransform));
				break;
			}
		}
	}
	return Offset;
}

void CCar::ApplyBodyDents(IKinematics& Model, bool PlayBreakEffects)
{
	xr_vector<u8> WasBroken;
	if (PlayBreakEffects && m_car_sound && !m_car_sound->LightBreakSounds.empty())
	{
		WasBroken.reserve(DentLights.size());
		for (const auto& Lamp : DentLights)
		{
			WasBroken.push_back(u8(Lamp.Broken()));
		}
	}
	const auto Breaks = Model.SetBodyDents(BodyDents, DentLights, DentHinges, &BulletGlass.CrushedPanes());
	HasShiftedHinges = std::any_of(DentHinges.begin(), DentHinges.end(), [](const auto& Hinge)
	{
		return Hinge.Shift.square_magnitude() > EPS_S * EPS_S;
	});
	if (!PlayBreakEffects || g_dedicated_server)
	{
		return;
	}

	const auto* Lamp = WasBroken.empty() ? nullptr : CarDeformation::NewBrokenLight(DentLights, WasBroken);
	if (!Lamp && Breaks.empty())
	{
		return;
	}

	const auto WorldPosition = [&](Fvector Point, u16 Bone)
	{
		// Hidden light bones can have a zeroed skinning matrix.
		if (Bone < Model.LL_BoneCount() && Model.LL_GetBoneVisible(Bone))
		{
			Model.LL_GetBoneInstance(Bone).mRenderTransform.transform_tiny(Point);
		}
		Point.add(DoorDentOffset(Model, Bone));
		XFORM().transform_tiny(Point);
		return Point;
	};

	// Emit shards once per pane even when the shared impact sound is muted
	// or a lamp takes priority. Keep just the loudest glass sound per impact.
	float Strongest = 0.f;
	Fvector GlassPosition{};
	for (const auto& Glass : Breaks)
	{
		const Fvector Point = WorldPosition(Glass.Position, Glass.Bone);
		PlayGlassBreakParticles(Glass.Pane);
		if (Glass.DisplacementSquared > Strongest)
		{
			Strongest = Glass.DisplacementSquared;
			GlassPosition = Point;
		}
	}
	if (m_car_sound)
	{
		Fvector LampPosition{};
		if (Lamp)
		{
			LampPosition = WorldPosition(Lamp->Center + Lamp->Shift, Lamp->Bone);
		}
		m_car_sound->PlayBodyBreak(Lamp ? &LampPosition : nullptr, Breaks.empty() ? nullptr : &GlassPosition);
	}
}

void CCar::FlushBodyContacts(bool Repairing)
{
	if (!DentContacts || !DentContacts->Active)
	{
		return;
	}
	xr_vector<CarDeformation::ContactWindow> ReadyWindows;
	{
		xrCriticalSectionGuard Guard(DentContacts->Mutex);
		auto& Windows = DentContacts->Windows;
		const u32 Duration = u32(CollisionHitCooldown() * 1000.f);
		for (auto It = Windows.begin(); It != Windows.end();)
		{
			const u32 Age = Device.dwTimeGlobal - It->Started;
			const bool Ready = It->VisualOnly || It->Received;
			if (Ready && (Age >= Duration || Repairing))
			{
				ReadyWindows.push_back(std::move(*It));
				It = Windows.erase(It);
			}
			else if (!Ready && Age >= Duration && Age - Duration >= 1000)
			{
				It = Windows.erase(It);
			}
			else
			{
				++It;
			}
		}
		DentContacts->Active = !Windows.empty();
	}
	// Static queries and mesh projection must not run under the callback lock.
	bool Changed = false;
	for (const auto& Window : ReadyWindows)
	{
		Changed |= CarDeformation::ApplyContact(BodyDents, Window, GetMaxHealth(), GetHitImmunity(ALife::eHitTypeStrike),
			BodyDeformationFactor, DentSettings, PKinematics(Visual()), &static_cast<CLevel&>(OwningLevel()), &DentContacts->Scratch);
	}
	if (Changed && Visual())
	{
		ApplyBodyDents(*PKinematics(Visual()), !Repairing);
	}
}

void CCar::ClearBodyDents()
{
	if (!DentContacts)
	{
		return;
	}
	{
		xrCriticalSectionGuard Guard(DentContacts->Mutex);
		DentContacts->Windows.clear();
		DentContacts->Active = false;
	}
	BodyDentHealth = GetfHealth();
	if (!BodyDents.empty() || !BulletGlass.CrushedPanes().empty())
	{
		BulletGlass.CrushedPanes().clear();
		BodyDents.clear();
		if (Visual())
		{
			ApplyBodyDents(*PKinematics(Visual()), false);
		}
	}
}

void CCar::BindBodyDents(IKinematics& Model)
{
	DentContacts = xr_make_shared<BodyContactBuffer>();
	Fbox Box = Model.dcast_RenderVisual()->getVisData().box;
	if (Box.is_valid() && _valid(Box.min) && _valid(Box.max))
	{
		Box.getcenter(DentContacts->ModelCenter);
		Box.getsize(DentContacts->Size);
		DentContacts->Size.add(0.1f);
	}
	BodyDentHealth = GetfHealth();
	for (auto& Dent : BodyDents)
	{
		// A save can predate the limits, or the vehicle section may have changed.
		const float Depth = Dent.Offset.magnitude();
		const float Maximum = CarDeformation::DepthLimit(Dent.Radius, DentSettings, Dent.Patch != nullptr);
		if (Depth > Maximum)
		{
			CarDeformation::ScaleDent(Dent, Maximum / Depth);
		}
	}

	// Use the cylinder center even when tire compression is disabled.
	// A roller must stay on the path used by its animated track.
	xr_vector<IKinematics::BodyDentWheel> Wheels;
	Wheels.reserve(m_wheels_map.size());
	for (const auto& Wheel : m_wheels_map)
	{
		const u16 Bone = Wheel.first;
		if (Bone >= Model.LL_BoneCount() || Bone >= bones_bind_forms.size())
		{
			continue;
		}
		// Match SWheel::BindTireDeformation, including per-car bind overrides.
		const Fmatrix& Bind = bones_bind_forms[Bone];
		Fvector Center = Bind.c;
		const auto& Shape = Model.GetBoneData(Bone).get_shape();
		if (Shape.type == SBoneShape::stCylinder)
		{
			Bind.transform_tiny(Center, Shape.cylinder.m_center);
		}
		const bool Roller = std::any_of(VisualTracks.begin(), VisualTracks.end(), [Bone](const auto& Track)
		{
			return std::any_of(Track->Rollers.begin(), Track->Rollers.end(), [Bone](const SVisualTrack::Roller& Item)
			{
				return Item.Wheel->bone_id == Bone;
			});
		});
		Wheels.push_back({ Bone, Center, Roller });
	}
	xr_vector<u16> Controls = m_steers;
	Dashboard.CollectGearBones(Controls);
	Model.BindBodyDents(DentSettings, Wheels, Controls);
	DentHinges.clear();
	const auto BindHinge = [&](u16 Bone, CPhysicsJoint* Joint, const Fvector& Anchor)
	{
		if (!Joint || Bone >= Model.LL_BoneCount() || Bone == Model.LL_GetBoneRoot() || !_valid(Anchor))
		{
			return;
		}
		if (std::any_of(DentHinges.begin(), DentHinges.end(), [Bone](const auto& Hinge) { return Hinge.Bone == Bone; }))
		{
			return;
		}

		// Use the physical mount, which can be a moving cab or another leaf.
		CPhysicsElement* Mount = Joint->PFirst_element();
		const u16 Parent = Mount ? Mount->m_SelfID : u16(-1);
		DentHinges.push_back({ Bone, Parent, Anchor });
	};
	for (const auto& Entry : m_doors)
	{
		const auto& Door = Entry.second;
		BindHinge(Door.bone_id, Door.joint, Door.hinge_anchor_in_object);
	}
	// The folding passenger doors on buses use separate powered joints.
	for (const auto& Door : engine_door)
	{
		BindHinge(Door.bone_id, Door.joint, Door.anchor_local);
	}
	DentLights.clear();
	for (auto* Group : { &m_lights, &m_stoplights, &m_reverselights, &m_indoorlights, &m_enginelights })
	{
		Group->BindDentLights(DentLights, bones_bind_forms, BodyDeformationLightLimit, BodyDeformationLightRadius);
	}
}

bool CCar::FindBodyImpact(u16 Bone, const Fvector& ContactDirection, const Fvector& ContactPosition, Fvector& Center, Fvector& Inward, Fmatrix* ContactToBind)
{
	if (Bone == BI_NONE || !m_pPhysicsShell || !Visual())
	{
		return false;
	}
	IKinematics* Model = PKinematics(Visual());
	CODEGeom* Geometry = m_pPhysicsShell->get_GeomByID(Bone);
	if (!Model || !Geometry)
	{
		return false;
	}
	CPhysicsElement* Element = CarDeformation::FindElement(*m_pPhysicsShell, Geometry);
	if (!Element || !Element->isActive() || Element->m_SelfID >= Model->LL_BoneCount())
	{
		return false;
	}

	// Collision damage packets store a world-axis offset. ODE reports it from
	// the transform geom (body COM), Box3D from the individual shape center.
	Fmatrix Shape;
	PHGeomGetXform(Geometry, Shape);
	Fvector Point;
#ifdef IXRAY_PHYSICS_BOX3D
	Point.add(Shape.c, ContactPosition);
#else
	Point.add(Element->mass_Center(), ContactPosition);
#endif
	Fvector TowardShape;
	TowardShape.sub(Shape.c, Point);
	Fvector Direction = ContactDirection;
	if (Direction.dotproduct(TowardShape) < 0.f)
	{
		Direction.invert();
	}

	// Undo the moving part's pose so even a dent on a door follows its hinge.
	Fmatrix ElementWorld, BindToWorld, WorldToBind;
	Element->GetGlobalTransformDynamic(&ElementWorld);
	BindToWorld.mul_43(ElementWorld, Model->LL_GetData(Element->m_SelfID).m2b_transform);
	WorldToBind.invert(BindToWorld);
	if (ContactToBind)
	{
		*ContactToBind = WorldToBind;
	}
	WorldToBind.transform_tiny(Center, Point);
	WorldToBind.transform_dir(Inward, Direction);
	return _valid(Center) && _valid(Inward) && safe_normalize(Inward);
}

void CCar::UpdateBodyDents(const SHit* Impact)
{
	if (BodyDeformationFactor <= 0.f)
	{
		return;
	}
	const float Maximum = GetMaxHealth();
	const float Health = GetfHealth();
	if (!(Maximum > 0.f))
	{
		return;
	}
	const float Previous = std::clamp(BodyDentHealth, 0.f, Maximum);
	BodyDentHealth = Health;
	const float Current = std::clamp(Health, 0.f, Maximum);
	const bool Collision = Impact && Impact->hit_type == ALife::eHitTypeStrike &&
		Impact->impulse == 0.f && m_wheels_map.find(Impact->boneID) == m_wheels_map.end();
	if (Collision && DentContacts && DentContacts->Active)
	{
		xrCriticalSectionGuard Guard(DentContacts->Mutex);
		if (auto* Window = DentContacts->Receive(*Impact))
		{
			Window->Confirmed = Current < Previous;
			Window->AvailableHealth = Previous / Maximum;
			return;
		}
	}
	if (Current >= Maximum && Current > Previous)
	{
		ClearBodyDents();
		return;
	}
	if (Current > Previous)
	{
		// Include a pending dent if the repair arrives during the cooldown.
		FlushBodyContacts(true);
		if (BodyDents.empty() && BulletGlass.CrushedPanes().empty())
		{
			return;
		}
		// On repair recheck the remaining displacement against the glass
		// threshold. Independent bullet damage survives a partial repair.
		BulletGlass.CrushedPanes().clear();
		CarDeformation::Repair(BodyDents, Previous, Current, Maximum);
	}
	else
	{
		if (!Collision || Current >= Previous)
		{
			return;
		}
		// Remote or scripted hits may legitimately have no local contact.
		// Count this path separately from a failed obstacle projection.
#ifdef IXRAY_TRACE
		CTraceScope Scope("Car.DentUnmatched");
		if (g_TraceRecorder.HasChannel(Trace::ChannelCpu))
		{
			string128 Text;
			xr_sprintf(Text, "car=%u source=%u bone=%u pending=%u", u32(ID()), u32(Impact->weaponID),
				u32(Impact->boneID), u32(DentContacts && DentContacts->Active));
			g_TraceRecorder.ScopeText(Text);
		}
#endif
		Fvector Center, Inward;
		if (!FindBodyImpact(Impact->boneID, Impact->dir, Impact->p_in_bone_space, Center, Inward) ||
			!CarDeformation::Add(BodyDents, Center, Inward, (Previous - Current) / Maximum, BodyDeformationFactor, DentSettings))
		{
			return;
		}
	}
	if (IKinematics* Model = PKinematics(Visual()))
	{
		ApplyBodyDents(*Model, Collision && Current < Previous);
	}
}

namespace CarDeformation
{
	u8 PatchMask(const xr_vector<Dent>& Dents, bool StopsOnly = false)
	{
		static_assert(Limit <= 8 && Patch::Columns == 21 && Patch::Rows == 15);
		u8 Mask = 0;
		for (size_t I = 0; I < Dents.size(); ++I)
		{
			if (Dents[I].Patch && (!StopsOnly || Dents[I].Patch->HasStop()))
			{
				Mask |= u8(1u << I);
			}
		}
		return Mask;
	}

	using PackedStops = std::array<u16, Patch::Count>;
	static_assert(sizeof(PackedStops) == 630); // DNT5 wire size.

	void PackStops(const Patch& Grid, PackedStops& Packed)
	{
		for (int I = 0; I < Patch::Count; ++I)
		{
			Packed[I] = u16(Grid.Stop[I] + 0.5f);
		}
	}

	void WriteDents(NET_Packet& Packet, const xr_vector<Dent>& BodyDents)
	{
		if (BodyDents.empty())
		{
			return;
		}
		const u8 Mask = PatchMask(BodyDents);
		const u8 Stops = PatchMask(BodyDents, true);
		Packet.w_u32(Stops ? SaveMagic : Mask ? PatchMagic : CapsuleMagic);
		Packet.w_u8(u8(BodyDents.size()));
		if (Mask)
		{
			Packet.w_u8(Mask);
		}
		if (Stops)
		{
			Packet.w_u8(Stops);
		}
		for (const auto& Value : BodyDents)
		{
			Packet.w_vec3(Value.Center);
			Packet.w_vec3(Value.Offset);
			Packet.w_float(Value.Radius);
			Packet.w_u32(Value.Seed);
			Packet.w_vec3(Value.Span.Axis);
			Packet.w_float(Value.Span.Back);
			Packet.w_float(Value.Span.Front);
			Packet.w_float(Value.Span.BackWeight);
			Packet.w_float(Value.Span.FrontWeight);
			if (Value.Patch)
			{
				Packet.w_vec3(Value.Patch->Right);
				Packet.w_float(Value.Patch->StepX);
				Packet.w_float(Value.Patch->StepY);
				Packet.w(Value.Patch->Depth, Patch::Count);
				if (Value.Patch->HasStop())
				{
					PackedStops Packed;
					PackStops(*Value.Patch, Packed);
					Packet.w(Packed.data(), sizeof(Packed));
				}
			}
		}
	}

	void ReadDents(IReader& Packet, xr_vector<Dent>& BodyDents, bool Enabled)
	{
		// An older car is followed immediately by the script binder's data.
		const intptr_t Start = Packet.tell();
		if (Packet.elapsed() < intptr_t(sizeof(u32) + sizeof(u8)))
		{
			return;
		}
		const u32 Magic = Packet.r_u32();
		if (Magic != SaveMagic && Magic != PatchMagic && Magic != CapsuleMagic && Magic != SeedMagic && Magic != LegacyMagic)
		{
			Packet.seek(Start);
			return;
		}
		const u8 Count = Packet.r_u8();
		const bool Patches = Magic == SaveMagic || Magic == PatchMagic;
		const bool Capsules = Patches || Magic == CapsuleMagic;
		const size_t RecordSize = (Capsules ? 14 : 7) * sizeof(float) + (Magic != LegacyMagic ? sizeof(u32) : 0);
		const u8 Mask = Patches && Packet.elapsed() > 0 ? Packet.r_u8() : 0;
		const u8 Stops = Magic == SaveMagic && Packet.elapsed() > 0 ? Packet.r_u8() : 0;
		size_t Required = Count * RecordSize;
		for (u8 Bits = Mask; Bits; Bits >>= 1)
		{
			if (Bits & 1)
			{
				Required += 5 * sizeof(float) + Patch::Count;
			}
		}
		for (u8 Bits = Stops; Bits; Bits >>= 1)
		{
			if (Bits & 1)
			{
				Required += sizeof(PackedStops);
			}
		}
		if (Count == 0 || Count > Limit || (Mask >> Count) || (Patches && !Mask) ||
			(Magic == SaveMagic && !Stops) || (Stops & ~Mask) || Packet.elapsed() < intptr_t(Required))
		{
			Packet.seek(Start);
			return;
		}
		for (u8 Index = 0; Index < Count; ++Index)
		{
			Dent Value;
			Packet.r_fvector3(Value.Center);
			Packet.r_fvector3(Value.Offset);
			Value.Radius = Packet.r_float();
			if (Magic != LegacyMagic)
			{
				Value.Seed = Packet.r_u32();
			}
			if (Capsules)
			{
				Packet.r_fvector3(Value.Span.Axis);
				Value.Span.Back = Packet.r_float();
				Value.Span.Front = Packet.r_float();
				Value.Span.BackWeight = Packet.r_float();
				Value.Span.FrontWeight = Packet.r_float();
			}
			if (Mask & (1u << Index))
			{
				auto Grid = xr_make_shared<Patch>();
				Packet.r_fvector3(Grid->Right);
				Grid->StepX = Packet.r_float();
				Grid->StepY = Packet.r_float();
				Packet.r(Grid->Depth, Patch::Count);
				if (Stops & (1u << Index))
				{
					PackedStops Packed;
					Packet.r(Packed.data(), sizeof(Packed));
					std::copy(Packed.begin(), Packed.end(), Grid->Stop);
				}
				Value.Patch = Grid;
			}
			if (Enabled && Valid(Value))
			{
				BodyDents.push_back(Value);
			}
		}
	}
}

xr_vector<IKinematics::BodyDent> CCar::SnapshotBodyDents()
{
	UpdateBodyDents();
	auto Snapshot = BodyDents;
	if (DentContacts && DentContacts->Active)
	{
		// Saving must not close the live contact window or consume the
		// break sound. The same seed is used when the impact finishes.
		xr_vector<CarDeformation::ContactWindow> Windows;
		{
			xrCriticalSectionGuard Guard(DentContacts->Mutex);
			Windows = DentContacts->Windows;
		}
		CarDeformation::ImpactScratch Scratch;
		for (const auto& Window : Windows)
		{
			CarDeformation::ApplyContact(Snapshot, Window, GetMaxHealth(), GetHitImmunity(ALife::eHitTypeStrike),
				BodyDeformationFactor, DentSettings, PKinematics(Visual()), &static_cast<CLevel&>(OwningLevel()), &Scratch);
		}
	}
	return Snapshot;
}

void CCar::SaveBodyDents(NET_Packet& Packet)
{
	CarDeformation::WriteDents(Packet, SnapshotBodyDents());
}

void CCar::LoadBodyDents(IReader& Packet)
{
	CarDeformation::ReadDents(Packet, BodyDents, BodyDeformationFactor > 0.f);
}

void CCar::SerializeBodyDents(ISaveObject& Object)
{
	xr_vector<IKinematics::BodyDent> Snapshot;
	if (Object.IsSave())
	{
		Snapshot = SnapshotBodyDents();
		if (Snapshot.empty())
		{
			return;
		}
	}
	u8 Mask = CarDeformation::PatchMask(Snapshot);
	u8 Stops = CarDeformation::PatchMask(Snapshot, true);
	const bool Planes = Object.IsSave() ? Stops != 0 : Object.HasChunk("CCar::body_dents_v5");
	const bool Patches = Planes || (Object.IsSave() ? Mask != 0 : Object.HasChunk("CCar::body_dents_v4"));
	const bool Capsules = Patches || Object.IsSave() || Object.HasChunk("CCar::body_dents_v3");
	const bool Seeded = Capsules || Object.HasChunk("CCar::body_dents_v2");
	const char* Chunk = Planes ? "CCar::body_dents_v5" : Patches ? "CCar::body_dents_v4" : Capsules ? "CCar::body_dents_v3" : (Seeded ? "CCar::body_dents_v2" : "CCar::body_dents");
	BEGIN_CHUNK(Object, Chunk)
	{
		u8 Count = u8(Snapshot.size());
		Object << Count;
		if (Count > CarDeformation::Limit)
		{
			return;
		}
		if (Patches)
		{
			Object << Mask;
			if (!Mask || (Mask >> Count))
			{
				return;
			}
		}
		if (Planes)
		{
			Object << Stops;
			if (!Stops || (Stops & ~Mask))
			{
				return;
			}
		}
		for (u8 Index = 0; Index < Count; ++Index)
		{
			IKinematics::BodyDent Dent;
			if (Object.IsSave())
			{
				Dent = Snapshot[Index];
			}
			Object << Dent.Center.x << Dent.Center.y << Dent.Center.z;
			Object << Dent.Offset.x << Dent.Offset.y << Dent.Offset.z << Dent.Radius;
			if (Seeded)
			{
				Object << Dent.Seed;
			}
			if (Capsules)
			{
				auto& Span = Dent.Span;
				Object << Span.Axis.x << Span.Axis.y << Span.Axis.z;
				Object << Span.Back << Span.Front << Span.BackWeight << Span.FrontWeight;
			}
			if (Mask & (1u << Index))
			{
				IKinematics::BodyDentPatch Grid;
				if (Object.IsSave())
				{
					Grid = *Dent.Patch;
				}
				Object << Grid.Right.x << Grid.Right.y << Grid.Right.z << Grid.StepX << Grid.StepY;
				for (auto& Depth : Grid.Depth)
				{
					Object << Depth;
				}
				if (Stops & (1u << Index))
				{
					CarDeformation::PackedStops Packed{};
					if (Object.IsSave())
					{
						CarDeformation::PackStops(Grid, Packed);
					}
					for (auto& Height : Packed)
					{
						Object << Height;
					}
					if (!Object.IsSave())
					{
						std::copy(Packed.begin(), Packed.end(), Grid.Stop);
					}
				}
				if (!Object.IsSave())
				{
					Dent.Patch = xr_make_shared<IKinematics::BodyDentPatch>(Grid);
				}
			}
			if (!Object.IsSave() && BodyDeformationFactor > 0.f && CarDeformation::Valid(Dent))
			{
				BodyDents.push_back(Dent);
			}
		}
	}
}

#ifdef IXRAY_UNIT_TEST
// Probe the final R4 displacement at bumper vertices using the same sampler
// as the lights. Keep the synthetic bumper away from the fixture's glass.
bool ValidateBodyWallSeriesForTest(IKinematics& Model)
{
	using namespace CarDeformation;
	const Fvector Size(2.f, 1.4f, 4.f);
	constexpr float Stroke = 0.08f;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	xr_vector<IKinematics::BodyDentLight> Probes;
	for (float End : { -1.f, 1.f })
	{
		const Fvector Origin(0.f, 0.f, End * 50.f);
		Probes.clear();
		for (int I = -10; I <= 10; ++I)
		{
			Probes.push_back({ 0, Fvector(float(I) * 0.1f, 0.f, Origin.z), 0.f });
		}
		xr_vector<Dent> Stored;
		for (int Hit = 0; Hit < 4; ++Hit)
		{
			const float Side = Hit % 2 == 0 ? -1.f : 1.f;
			const Fvector Corner(Side, 0.f, Origin.z);
			Fvector Axis(-Side * 0.02f, 0.f, End);
			Axis.normalize();
			ImpactPlane Plane;
			ImpactScratch Scratch;
			ImpactGeometry Wall;
			Wall.Static = true;
			Wall.Tolerance = 0.1f;
			if (!Plane.Init(Corner, Axis, Origin, Size))
			{
				return false;
			}
			const Fvector L = Plane.Center - Plane.Grid.Right * 2.f, R = Plane.Center + Plane.Grid.Right * 2.f;
			const Fvector Up(0.f, 1.f, 0.f);
			if (!Scratch.Triangles.emplace_back().Init(L - Up, R - Up, R + Up, Axis) ||
				!Scratch.Triangles.emplace_back().Init(L - Up, L + Up, R + Up, Axis) ||
				!Plane.SampleObstacle(Wall, Corner, Stroke, Scratch))
			{
				return false;
			}
			const Fvector Reference = Plane.Center;
			BodyDentSampling::Projection Surface(Scratch.Profile, 1.f);
			for (const auto& Probe : Probes)
			{
				const Fvector Rest = Probe.Center - Reference;
				const Fvector Current = Rest + Probe.Shift;
				Surface.Point({ Current.dotproduct(Plane.Grid.Right) / Plane.Grid.StepX + 10.f, 7.f,
					Rest.dotproduct(Axis), Current.dotproduct(Axis) });
			}
			if (!Plane.Crush(Scratch, Stroke, 0.55f) || !Plane.Grid.HasStop())
			{
				return false;
			}
			// Deliberately omit the ordinary depth at the very center. A
			// check of the grid alone would miss this regression in the field.
			Plane.Grid.Depth[Patch::Count / 2] = 0;
			Dent Value;
			Value.Offset.mul(Axis, Stroke);
			Value.Center = Plane.Center;
			Value.Radius = 1.f;
			Value.Patch = xr_make_shared<Patch>(Plane.Grid);
			Value.Seed = 7;
			if (!Valid(Value) || !StorePatch(Stored, Value, {}) || Stored.size() != 1 ||
				!Model.SetBodyDents(Stored, Probes, Hinges).empty())
			{
				return false;
			}
			for (const auto& Probe : Probes)
			{
				const float Final = (Probe.Center - Reference + Probe.Shift).dotproduct(Axis);
				if (!_valid(Final) || Final < Scratch.Info.First + Stroke - 0.009f)
				{
					return false;
				}
			}
		}
		if (Probes[10].Shift.z * End < 0.14f)
		{
			return false;
		}
		// Isolate a post strike at the same location. The shoulders must stay put.
		auto Local = xr_make_shared<Patch>();
		Local->StepX = Local->StepY = 0.1f;
		Local->Right.set(1.f, 0.f, 0.f);
		Local->Depth[Patch::Count / 2] = 255;
		Dent Pole;
		Pole.Center = Origin;
		Pole.Offset.set(0.f, 0.f, Stroke * End);
		Pole.Radius = 1.f;
		Pole.Patch = Local;
		Model.SetBodyDents({ Pole }, Probes, Hinges);
		if (!fsimilar(Probes[10].Shift.z * End, Stroke) || !fis_zero(Probes[7].Shift.square_magnitude()) ||
			!fis_zero(Probes[13].Shift.square_magnitude()))
		{
			return false;
		}
	}
	Model.SetBodyDents({}, Probes, Hinges);
	return true;
}

bool ValidateBodyImpactSurfacesForTest()
{
	using namespace CarDeformation;
	const Fvector Center(0.f, 0.f, 0.f), Axis(0.f, 0.f, 1.f);
	const Fvector Size(2.f, 1.4f, 4.f);
	const Fvector Left(-1.f, 0.f, 0.f), Right(1.f, 0.f, 0.f);
	constexpr int Mid = Patch::Count / 2;
	constexpr int A = Mid - Patch::Columns / 2, B = Mid + Patch::Columns / 2;
	ImpactGeometry Wall;
	Wall.Static = true;
	Wall.Tolerance = 0.1f;
	ImpactScratch Scratch;
	// Two finite triangles, with opposite winding and an interior seam.
	const Fvector P(-2.f, -1.f, 0.f), Q(2.f, -1.f, 0.f), R(2.f, 1.f, 0.f), S(-2.f, 1.f, 0.f);
	ImpactTriangle Degenerate;
	if (!Scratch.Triangles.emplace_back().Init(P, Q, R, Axis) || !Scratch.Triangles.emplace_back().Init(P, S, R, Axis) ||
		Degenerate.Init(P, Q, Q, Axis) || Degenerate.Init(P, Q, R, Fvector(0.f, 1.f, 0.f)))
	{
		return false;
	}
	ImpactPlane Plane;
	if (!Plane.Init(Left, Axis, Center, Size) || !Plane.SampleObstacle(Wall, Left, 0.2f, Scratch))
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		if (!fis_zero(Scratch.Surface[I]))
		{
			return false;
		}
		Scratch.Profile.Rest[I] = Scratch.Profile.Current[I] = 0.f;
	}
	// The visually protruding center must take the next stroke, even when
	// the rigid collision reports only the already recessed left corner.
	Scratch.Profile.Current[A] = Scratch.Profile.Current[B] = 0.15f;
	if (!Plane.Crush(Scratch, 0.2f, 0.55f) || Plane.Grid.Depth[A] != 64 || Plane.Grid.Depth[Mid] != 255 || Plane.Grid.Depth[B] != 64 ||
		Plane.Grid.Stop[A] != 200 || Plane.Grid.Stop[Mid] != 200 || Plane.Grid.Stop[B] != 200 || Scratch.Info.Pressed != Patch::Count)
	{
		return false;
	}
	// Compare bounded rasterization with an exhaustive sample on a ramp
	// crossing the grid border and a small near face over the wall seam.
	ImpactScratch Mixed;
	Mixed.Triangles = Scratch.Triangles;
	if (!Mixed.Triangles.emplace_back().Init(Fvector(-1.3f, -0.5f, 0.02f),
			Fvector(-0.15f, 0.3f, 0.07f), Fvector(-0.1f, -0.4f, 0.01f), Axis) ||
		!Mixed.Triangles.emplace_back().Init(Fvector(-0.03f, -0.02f, 0.05f),
			Fvector(0.f, 0.04f, 0.05f), Fvector(0.03f, -0.02f, 0.05f), Axis))
	{
		return false;
	}
	ImpactPlane TestPlane;
	if (!TestPlane.Init(Right, Axis, Center, Size) || !TestPlane.SampleObstacle(Wall, Right, 0.2f, Mixed) ||
		TestPlane.Wall.Left != 0 || TestPlane.Wall.Right != Patch::Columns - 1)
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		float Expected = -flt_max;
		for (const auto& Tri : Mixed.Triangles)
		{
			float Z;
			if (Tri.Height(TestPlane.Sample(I), Axis, Z))
			{
				Expected = std::max(Expected, Z);
			}
		}
		if (!fsimilar(Expected, Mixed.Surface[I], EPS_L))
		{
			return false;
		}
	}
	// Two layers project to one cell. The front layer changed after a dent.
	// An interior sample on a large triangle must survive either winding.
	IKinematics::BodyDentProfile Profile;
	BodyDentSampling::Projection Projection(Profile, 1.f);
	Projection.Point({ 10.f, 7.f, 0.f, 0.15f });
	Projection.Point({ 10.f, 7.f, 0.05f, 0.05f });
	if (!Projection.HasSamples() || !fsimilar(Profile.Rest[Mid], 0.05f) || !fsimilar(Profile.Current[Mid], 0.05f))
	{
		return false;
	}
	const BodyDentSampling::Vertex T0{ 2.f, 3.f, 0.f, 0.f }, T1{ 18.f, 3.f, 0.f, 0.f }, T2{ 10.f, 11.f, 0.02f, 0.06f };
	Projection.Triangle(T0, T0, T1);
	Projection.Triangle(T0, T1, T2);
	Projection.Triangle(T2, T1, T0);
	if (!fsimilar(Profile.Rest[Mid], 0.01f) || !fsimilar(Profile.Current[Mid], 0.03f) || Profile.Current[A] != flt_max)
	{
		return false;
	}
	Fvector Gradient;
	const float Press = BodyDentSampling::Press(Plane.Grid, Plane.Up, Axis, Center, 0.004f, Gradient);
	if (!(Press > 0.195f && Press < 0.2f) || !_valid(Gradient) ||
		BodyDentSampling::Press(Plane.Grid, Plane.Up, Axis, Fvector(0.f, 0.f, 0.23f), 0.004f, Gradient) != 0.f)
	{
		return false;
	}
	ImpactPlane Angled;
	if (!Angled.Init(Right, Axis, Center, Size) || !Angled.SampleObstacle(Wall, Right, 0.15f, Scratch))
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		// 30 degrees from a straight impact, 0.15 m stroke.
		Scratch.Profile.Current[I] = (Angled.Sample(I).x + 1.f) * 0.5f;
	}
	if (!Angled.Crush(Scratch, 0.15f, 0.55f) || Angled.Grid.Depth[A] != 255 || Angled.Grid.Depth[A + 2] == 0 ||
		Angled.Grid.Depth[A + 4] != 0 || Angled.Grid.Depth[Mid] != 0 || Angled.Grid.Depth[B] != 0)
	{
		return false;
	}
	// A gap in a compound body must not fill like the face of its bounding box.
	ImpactGeometry Pair;
	Pair.Tolerance = 0.1f;
	Shape Part;
	Part.Form.identity();
	Part.Form.c.set(-0.9f, 0.f, -0.5f);
	Part.HalfSize.set(0.15f, 0.4f, 0.5f);
	Pair.Shapes.push_back(Part);
	Part.Form.c.x = 0.9f;
	Pair.Shapes.push_back(Part);
	ImpactPlane Split;
	if (!Split.Init(Left, Axis, Center, Size) || !Split.SampleObstacle(Pair, Left, 0.2f, Scratch) ||
		Split.Wall.Right >= 0 || !fis_zero(Scratch.Surface[A]) || !fis_zero(Scratch.Surface[B]) ||
		Scratch.Surface[Mid] != -flt_max || Scratch.Surface[A + Patch::Columns * 6] != -flt_max)
	{
		return false;
	}
	// Even a full-size adjacent part must not upgrade the narrow hit.
	Shape Wide;
	Wide.Form.identity();
	Wide.Form.c.set(0.f, 0.f, -0.5f);
	Wide.HalfSize.set(1.1f, 0.8f, 0.5f);
	Pair.Shapes.push_back(Wide);
	if (!Split.SampleObstacle(Pair, Left, 0.2f, Scratch) || Split.Wall.Right >= 0)
	{
		return false;
	}
	Pair.Shapes = { Wide };
	if (!Split.SampleObstacle(Pair, Left, 0.2f, Scratch) || Split.Wall.Right != Patch::Columns - 1 ||
		!Split.Crush(Scratch, 0.2f, 0.55f) || !Split.Grid.HasStop())
	{
		return false;
	}
	// A static wall ending at the middle of the bumper has a finite edge.
	ImpactScratch Edge;
	const Fvector Base(0.f, -1.f, 0.f), Top(0.f, 1.f, 0.f);
	if (!Edge.Triangles.emplace_back().Init(P, Base, Top, Axis) || !Edge.Triangles.emplace_back().Init(P, Top, S, Axis))
	{
		return false;
	}
	std::fill_n(Edge.Profile.Rest, Patch::Count, 0.f);
	std::fill_n(Edge.Profile.Current, Patch::Count, 0.f);
	ImpactPlane Half;
	if (!Half.Init(Left, Axis, Center, Size) || !Half.SampleObstacle(Wall, Left, 0.2f, Edge) ||
		!Half.Crush(Edge, 0.2f, 0.55f) || Half.Grid.Stop[Mid] != 200 || Half.Grid.Stop[Mid + 1] || Half.Grid.Depth[B] ||
		BodyDentSampling::Press(Half.Grid, Half.Up, Axis, Fvector(0.06f, 0.f, 0.f), 0.004f, Gradient) != 0.f)
	{
		return false;
	}
	ImpactGeometry Pole;
	Pole.Tolerance = 0.08f;
	Part.Form.c.set(0.05f, 0.f, -0.02f);
	Part.Type = Shape::Kind::Cylinder;
	Part.HalfSize.set(0.02f, 0.8f, 0.f);
	Pole.Shapes.push_back(Part);
	// A wide face just behind the end of the stroke still lies inside
	// the sampling slab. It cannot replace this 4 cm pole at the anchor.
	Wide.Form.c.z = -0.65f;
	Pole.Shapes.push_back(Wide);
	std::fill_n(Scratch.Profile.Current, Patch::Count, 0.f);
	ImpactPlane Narrow;
	const Fvector Tip(0.05f, 0.f, 0.f);
	if (!Narrow.Init(Tip, Axis, Center, Size) || !Narrow.SampleObstacle(Pole, Tip, 0.1f, Scratch) ||
		(!fis_zero(Scratch.Surface[Mid]) && !fis_zero(Scratch.Surface[Mid + 1])) || Narrow.Wall.Right >= 0 ||
		!Narrow.Crush(Scratch, 0.1f, 0.55f) || Narrow.Grid.HasStop() || Narrow.Grid.Depth[A] || Narrow.Grid.Depth[B] ||
		Narrow.Grid.Depth[Mid - 1] || Narrow.Grid.Depth[Mid + 2] || Narrow.Grid.Depth[Mid] + Narrow.Grid.Depth[Mid + 1] != 255)
	{
		return false;
	}
	Part.Form.c.set(0.f, 0.f, -0.5f);
	Part.HalfSize.set(0.5f, 0.8f, 0.f);
	Part.Type = Shape::Kind::Cylinder;
	float Height = 0.f;
	const Fvector Curve(0.3f, 0.f, 0.f), Up(0.f, 1.f, 0.f);
	if (!ShapeHeight(Part, Curve, Axis, Height) || !fsimilar(Height, -0.1f) ||
		!ShapeHeight(Part, Part.Form.c, Up, Height) || !fsimilar(Height, 0.8f) ||
		ShapeHeight(Part, Up, Axis, Height) || ShapeHeight(Part, Right, Up, Height))
	{
		return false;
	}
	Part.Type = Shape::Kind::Sphere;
	if (!ShapeHeight(Part, Curve, Axis, Height) || !fsimilar(Height, -0.1f) || ShapeHeight(Part, Right, Axis, Height))
	{
		return false;
	}
	Wide.Form.c.z = -0.5f;
	Pole.Shapes = { Part, Wide };
	if (!Narrow.Init(Center, Axis, Center, Size) || !Narrow.SampleObstacle(Pole, Center, 0.1f, Scratch) || Narrow.Wall.Right >= 0)
	{
		return false;
	}
	Dent First;
	First.Center = Center;
	First.Offset.mul(Axis, 0.2f);
	First.Radius = 1.f;
	First.Seed = 5;
	First.Patch = xr_make_shared<Patch>(Plane.Grid);
	xr_vector<Dent> Stored;
	if (!Valid(First) || !StorePatch(Stored, First, {}))
	{
		return false;
	}
	const auto Original = Stored;
	auto Later = xr_make_shared<Patch>(*First.Patch);
	std::fill_n(Later->Stop, Patch::Count, u16(400));
	Dent Second = First;
	Second.Patch = Later;
	if (!StorePatch(Stored, Second, {}) || Stored.size() != 1 || !fsimilar(Stored.front().Offset.z, 0.4f) ||
		Stored.front().Patch->Stop[Mid] != 400 || Original.front().Patch->Stop[Mid] != 200 ||
		!fsimilar(Original.front().Offset.z, 0.2f) || Stored.front().Patch == Original.front().Patch)
	{
		return false;
	}
	// Each step is less than half a millimetre. Rounding each one would
	// leave the stop fixed while the rest of the panel recovers.
	auto Gradual = Stored;
	for (int I = 0; I < 100; ++I)
	{
		Repair(Gradual, float(I), float(I + 1), 1000.f);
	}
	if (!fsimilar(Gradual.front().Patch->Stop[Mid], 360.f, 0.01f) ||
		!fsimilar(Gradual.front().Offset.z, 0.36f, EPS_L))
	{
		return false;
	}
	Repair(Stored, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Stored.front().Offset.z, 0.2f) || Stored.front().Patch->Stop[Mid] != 200 || Later->Stop[Mid] != 400 ||
		!Add(Stored, Center, Axis, 0.1f, 1.f) || Stored.size() != 2)
	{
		return false;
	}
	NET_Packet Packet;
	WriteDents(Packet, Stored);
	const auto Bytes = Packet.B.data.size();
	Packet.w_u32(0x12345678);
	xr_vector<Dent> Loaded;
	IReader Truncated(Packet.B.data.data(), Bytes - 1);
	ReadDents(Truncated, Loaded, true);
	if (!Loaded.empty() || Truncated.tell() != 0)
	{
		return false;
	}
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	ReadDents(Reader, Loaded, true);
	if (Loaded.size() != 2 || !Loaded.front().Patch || Loaded.back().Patch || Reader.tell() != intptr_t(Bytes) ||
		Reader.r_u32() != 0x12345678 || !fsimilar(Loaded.front().Offset.z, 0.2f) ||
		Loaded.front().Patch->Depth[Mid] != 255 || Loaded.front().Patch->Depth[A] != 64 || Loaded.front().Patch->Stop[Mid] != 200)
	{
		return false;
	}
	// A local footprint must keep the DNT4 format and a separate slot.
	Dent Local = First;
	auto Legacy = xr_make_shared<Patch>(*First.Patch);
	std::fill_n(Legacy->Stop, Patch::Count, u16(0));
	Local.Patch = Legacy;
	if (!StorePatch(Stored, Local, {}) || Stored.size() != 3 || Stored.back().Patch->HasStop())
	{
		return false;
	}
	NET_Packet Previous;
	WriteDents(Previous, { Local });
	IReader Older(Previous.B.data.data(), Previous.B.data.size());
	if (Older.r_u32() != PatchMagic)
	{
		return false;
	}
	Older.seek(0);
	xr_vector<Dent> Converted;
	ReadDents(Older, Converted, true);
	if (Converted.size() != 1 || !Converted.front().Patch || Converted.front().Patch->HasStop() ||
		Converted.front().Patch->Depth[Mid] != 255 || Older.elapsed() != 0)
	{
		return false;
	}
	auto Invalid = xr_make_shared<Patch>(*First.Patch);
	First.Patch = Invalid;
	Invalid->StepX = 0.f;
	if (Valid(First))
	{
		return false;
	}
	Invalid->StepX = 0.1f;
	Invalid->Right = Axis;
	Repair(Loaded, 0.75f, 1.f, 1.f);
	return !Valid(First) && Loaded.empty();
}

bool ValidateBodyDentsForTest()
{
	using namespace CarDeformation;
	if (!CarLightDamage::ValidateForTest())
	{
		return false;
	}
#ifndef IXRAY_PHYSICS_BOX3D
	if (!ValidatePointImpactForTest())
	{
		return false;
	}
#endif
	// Silence an already broken lamp, pick only one new failure, and
	// allow the same fixture to break again after a repair.
	xr_vector<IKinematics::BodyDentLight> Lamps;
	Lamps.push_back({ 1, Fvector(0.f, 0.f, 0.f), 0.08f });
	Lamps.push_back({ 2, Fvector(1.f, 0.f, 0.f), 0.08f });
	Lamps[0].Shift.set(0.1f, 0.f, 0.f);
	Lamps[1].Shift.set(0.2f, 0.f, 0.f);
	if (NewBrokenLight(Lamps, { 0, 0 }) != &Lamps[1] || NewBrokenLight(Lamps, { 1, 1 }) ||
		NewBrokenLight(Lamps, { 0, 1 }) != &Lamps[0])
	{
		return false;
	}
	Lamps[1].Shift.set(0.f, 0.f, 0.f);
	if (NewBrokenLight(Lamps, { 1, 1 }))
	{
		return false;
	}
	Lamps[1].Shift.set(0.f, 0.08f, 0.f);
	if (NewBrokenLight(Lamps, { 1, 0 }) != &Lamps[1])
	{
		return false;
	}
	// Several panes share one event. An old failure must stay hidden
	// without drowning out a smaller, newly broken pane.
	IKinematics::BodyDentGlassBreak Glass;
	const Fvector GlassPoint(0.f, 1.f, 2.f);
	const Fvector LimitShift(0.f, 0.f, -0.04f);
	const float GlassLimitSquared = 0.04f * 0.04f;
	if (Glass.CheckPoint(GlassPoint, 1, LimitShift, 0.f, false) ||
		Glass.CheckPoint(GlassPoint, 1, Fvector(0.f, 0.039f, 0.f), GlassLimitSquared, false) ||
		!Glass.CheckPoint(GlassPoint, 1, Fvector(0.f, 0.2f, 0.f), GlassLimitSquared, true) ||
		Glass.DisplacementSquared != 0.f || !Glass.CheckPoint(GlassPoint, 2, LimitShift, GlassLimitSquared, false) ||
		Glass.Bone != 2 || !Glass.Position.similar(Fvector(0.f, 1.f, 1.96f)))
	{
		return false;
	}
	if (!Glass.CheckPoint(GlassPoint, 3, Fvector(0.06f, 0.f, 0.f), GlassLimitSquared, false) ||
		!Glass.CheckPoint(GlassPoint, 4, LimitShift, GlassLimitSquared, false) || Glass.Bone != 3)
	{
		return false;
	}
	// A crushed hinge must follow its mount for every opening angle.
	// Use a moving cab and an anchor away from the origin to catch mistakes
	// involving world translation, rotation order and double displacement.
	IKinematics::BodyDentHinge Hinge{ 2, 1, Fvector(0.8f, 1.1f, 0.6f), Fvector(-0.09f, 0.04f, 0.13f) };
	Fmatrix Mount;
	Mount.rotateZ(0.32f);
	Mount.c.set(0.4f, -0.3f, 1.f);
	if (!fis_zero(Hinge.Correction(Mount, Mount).square_magnitude()))
	{
		return false;
	}
	for (float Angle : { -1.3f, 0.4f, 1.57f })
	{
		Fmatrix Rotation, Leaf;
		Rotation.rotateY(Angle);
		Fvector RotatedAnchor;
		Rotation.transform_dir(RotatedAnchor, Hinge.Anchor);
		Rotation.c.sub(Hinge.Anchor, RotatedAnchor);
		Leaf.mul_43(Mount, Rotation);
		Fvector Deformed, Expected, Actual;
		Deformed.add(Hinge.Anchor, Hinge.Shift);
		Mount.transform_tiny(Expected, Deformed);
		Leaf.transform_tiny(Actual, Deformed);
		Actual.add(Hinge.Correction(Mount, Leaf));
		if (!Actual.similar(Expected, 0.00001f))
		{
			return false;
		}
	}
	// Wheel motion is evaluated in bind space. Neither a vertical hit nor
	// chassis roll may change world height, including after a partial repair.
	const Fvector Up(0.f, 1.f, 0.f);
	const Fvector RolledUp(0.6f, 0.8f, 0.f);
	const Fvector DentShift(0.2f, -0.5f, -0.1f);
	const Fvector Horizontal = IKinematics::BodyDentWheel::HorizontalShift(DentShift, Up);
	const Fvector Rolled = IKinematics::BodyDentWheel::HorizontalShift(DentShift, RolledUp);
	Fvector Half;
	Half.mul(DentShift, 0.5f);
	if (!Horizontal.similar(Fvector(0.2f, 0.f, -0.1f)) || !fis_zero(Rolled.dotproduct(RolledUp)) ||
		!Rolled.similar(Fvector(0.128f, -0.096f, -0.1f)) ||
		!IKinematics::BodyDentWheel::HorizontalShift(Half, RolledUp).similar(Fvector(0.064f, -0.048f, -0.05f)) ||
		!fis_zero(IKinematics::BodyDentWheel::HorizontalShift(Up, RolledUp).square_magnitude()))
	{
		return false;
	}
	xr_vector<Dent> Dents;
	const Fvector Front(0.f, 0.8f, 2.f);
	const Fvector Inward(0.f, 0.f, -1.f);
	Add(Dents, Front, Inward, 0.25f, 0.f);
	if (!Dents.empty())
	{
		return false;
	}
	Add(Dents, Front, Inward, 0.25f, 1.f);
	if (Dents.size() != 1 || !Valid(Dents.front()))
	{
		return false;
	}
	const float Depth = Dents.front().Offset.magnitude();
	const u32 Seed = Dents.front().Seed;
	IKinematics::BodyDentSettings Extreme;
	Extreme.Randomness = 4.f;
	Extreme.Bulge = 0.5f;
	Extreme.Spread = 0.5f;
	Extreme.RadiusFactor = 0.1f;
	const float NarrowDepth = DepthLimit(1.f, Extreme);
	Extreme.Bulge = 2.f;
	Extreme.Spread = 2.f;
	const float PeakDepth = DepthLimit(1.f, Extreme);
	const float PatchDepth = DepthLimit(1.f, Extreme, true);
	Extreme.Randomness = IKinematics::BodyDentSettings::MaxRandomness;
	Extreme.Bulge = IKinematics::BodyDentSettings::MaxBulge;
	Extreme.Spread = IKinematics::BodyDentSettings::MaxSpread;
	if (!fsimilar(PatchDepth, DepthLimit(1.f, Extreme, true)))
	{
		return false;
	}
	if (!(PeakDepth > 0.f && PeakDepth < NarrowDepth && NarrowDepth < MaxDepthRatio * Extreme.RadiusFactor))
	{
		return false;
	}
	IKinematics::BodyDentSettings Settings;
	Settings.MaxOffset = 0.1f;
	xr_vector<Dent> Limited;
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 1 || !fsimilar(Limited.front().Offset.magnitude(), Settings.MaxOffset))
	{
		return false;
	}
	Repair(Limited, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Limited.front().Offset.magnitude(), 0.05f))
	{
		return false;
	}
	Settings.RadiusFactor = 0.5f;
	const Fvector Nearby(0.4f, 0.8f, 2.f);
	Add(Limited, Nearby, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 2)
	{
		return false;
	}
	Settings.RadiusFactor = 1.f;
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 2 || !fsimilar(Limited.front().Offset.magnitude(), Settings.MaxOffset))
	{
		return false;
	}
	Add(Dents, Front, Inward, 0.25f, 1.f);
	if (Dents.size() != 1 || Seed == 0 || Dents.front().Seed != Seed || !fsimilar(Dents.front().Offset.magnitude(), 2.f * Depth))
	{
		return false;
	}
	Repair(Dents, 0.5f, 0.75f, 1.f);
	if (Dents.front().Seed != Seed || !fsimilar(Dents.front().Offset.magnitude(), Depth))
	{
		return false;
	}

	for (u8 Index = 1; Index <= Limit; ++Index)
	{
		Add(Dents, Fvector(float(Index), 0.8f, 2.f), Inward, 0.25f, 2.f);
	}
	if (Dents.size() != Limit || !fsimilar(Dents.front().Offset.magnitude(), 2.f * Depth))
	{
		return false;
	}
	// Opposite corners of the PAZ roof on a rotating vehicle. A late
	// stronger sample becomes the anchor without summing the impacts.
	ContactWindow Roof;
	Roof.VisualOnly = true;
	Roof.Size.set(2.7f, 3.1f, 7.8f);
	const Fvector Down(0.f, -1.f, 0.f);
	const Fvector Rear(-0.65f, 2.865f, -3.456f);
	const Fvector Nose(0.65f, 2.865f, 1.404f);
	Roof.Observe(Rear, Down, 5.f);
	Roof.Observe(Nose, Down, 10.f);
	Dent RoofDent;
	RoofDent.Center = Nose;
	RoofDent.Offset.mul(Down, 0.1f);
	RoofDent.Radius = 1.f;
	if (!Roof.Center.similar(Nose) || Roof.Count != 1 || !Roof.Extend(RoofDent, 1.f) ||
		!fsimilar(RoofDent.Span.Front, Nose.distance_to(Rear), EPS_L) ||
		!fsimilar(RoofDent.Span.FrontWeight, 0.5f) || !Valid(RoofDent))
	{
		return false;
	}
	Roof.Observe(Fvector(-3.f, 2.865f, 1.404f), Down, 20.f);
	if (!Roof.Center.similar(Nose) || !fsimilar(Roof.Power, 10.f))
	{
		return false;
	}
	ContactWindow Window;
	Window.Size.set(2.f, 3.f, 4.f);
	Window.Center = Dents.front().Center;
	Window.Inward = Inward;
	Window.Power = 10.f;
	Window.Bone = 5;
	Window.Position.set(-0.9f, 0.3f, 2.2f);
	// A static hit is attributed to the car but retains INVALID_OBJECT_ID
	// in the weapon slot. High object IDs must not alias their low 16 bits.
	for (const ALife::_OBJECT_ID Source : { ALife::INVALID_OBJECT_ID, ALife::_OBJECT_ID(42), ALife::_OBJECT_ID(0x1002a) })
	{
		Window.Source = Source;
		SHit Sent(Window.Power, Inward, nullptr, Window.Bone, Window.Position, 0.f, ALife::eHitTypeStrike, 0.f, false);
		Sent.PACKET_TYPE = GE_HIT;
		Sent.DestID = 7;
		Sent.whoID = Source == ALife::INVALID_OBJECT_ID ? Sent.DestID : Source;
		Sent.weaponID = Source;
		NET_Packet Packet;
		Sent.Write_Packet(Packet);
		SHit Event;
		Event.Read_Packet(Packet);
		if (Event.weaponID != Source || !Window.Matches(Event))
		{
			return false;
		}
		Event.weaponID = Source ^ 0x10000u;
		if (Window.Matches(Event))
		{
			return false;
		}
	}
	Fvector Upper, Lower;
	Upper.add(Window.Center, Fvector(0.f, 1.8f, 0.f));
	Lower.add(Window.Center, Fvector(0.f, -1.6f, 0.f));
	Window.Collect(Upper, Inward, 0.5f);
	Window.Collect(Upper, Fvector(1.f, 0.f, 0.f), 15.f);
	Window.Collect(Window.Center, Inward, 15.f);
	if (Window.Count != 0 || Window.Extend(Dents.front(), 1.f))
	{
		return false;
	}
	Fvector Cab;
	Cab.add(Upper, Fvector(0.f, 0.f, -0.5f));
	ContactWindow Slanted = Window;
	Slanted.Collect(Cab, Inward, 5.f);
	Dent TestDent = Dents.front();
	if (!Slanted.Extend(TestDent, 1.f))
	{
		return false;
	}
	Fvector EndPoint;
	EndPoint.mad(Slanted.Center, TestDent.Span.Axis, TestDent.Span.Front);
	if (!EndPoint.similar(Cab) || !fsimilar(TestDent.Span.FrontWeight, 0.5f))
	{
		return false;
	}
	Window.Collect(Upper, Inward, 5.f);
	Window.Collect(Upper, Inward, 2.f);
	Window.Collect(Lower, Inward, 15.f);
	const Fvector Before = Dents.front().Offset;
	if (Window.Count != 2 || !Window.Extend(Dents.front(), 1.f) || Window.Extend(Dents.front(), 1.f))
	{
		return false;
	}
	const auto& Span = Dents.front().Span;
	if (!Valid(Dents.front()) || !Dents.front().Offset.similar(Before) || !fsimilar(Span.Front, 1.8f) ||
		!fsimilar(Span.Back, 1.6f) || !fsimilar(Span.FrontWeight, 0.5f) || !fsimilar(Span.BackWeight, 1.f))
	{
		return false;
	}
	// A second impact must not drag either end of the old capsule.
	xr_vector<Dent> Merged{ Dents.front() };
	ContactWindow Later = Window;
	Later.VisualOnly = true;
	Later.Seed = 123;
	Later.Center.y += 0.2f;
	Later.Count = 0;
	Later.Collect(Upper, Inward, 5.f);
	Later.Collect(Lower, Inward, 10.f);
	if (!ApplyContact(Merged, Later, 40.f, 1.f, 1.f, {}) || Merged.size() != 1 ||
		!Merged.front().Center.similar(Window.Center) || !fsimilar(Merged.front().Span.Front, 1.8f) ||
		!fsimilar(Merged.front().Span.Back, 1.6f))
	{
		return false;
	}
	xr_vector<Dent> Preview, Final;
	if (!ApplyContact(Preview, Later, 40.f, 1.f, 1.f, {}) || Preview.front().Seed != Later.Seed)
	{
		return false;
	}
	Later.Collect(Fvector(Upper.x, Upper.y + 0.6f, Upper.z), Inward, 10.f);
	if (!ApplyContact(Final, Later, 40.f, 1.f, 1.f, {}) || Final.front().Seed != Preview.front().Seed ||
		Final.front().Span.Front <= Preview.front().Span.Front)
	{
		return false;
	}
	NET_Packet Packet;
	WriteDents(Packet, Dents);
	const auto Size = Packet.B.data.size();
	Packet.w_u32(0x12345678);
	Packet.w_u8(0);
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	xr_vector<Dent> Loaded;
	ReadDents(Reader, Loaded, true);
	if (Loaded.size() != Limit || Reader.tell() != intptr_t(Size) ||
		!Loaded.front().Center.similar(Dents.front().Center) || !Loaded.front().Offset.similar(Dents.front().Offset) ||
		!Loaded.front().Span.Axis.similar(Span.Axis) || !fsimilar(Loaded.front().Span.Front, Span.Front) ||
		!fsimilar(Loaded.front().Span.Back, Span.Back) || !fsimilar(Loaded.front().Span.FrontWeight, Span.FrontWeight))
	{
		return false;
	}
	for (u8 Index = 0; Index < Limit; ++Index)
	{
		if (Loaded[Index].Seed != Dents[Index].Seed || (Index && Loaded[Index].Seed == Loaded[Index - 1].Seed))
		{
			return false;
		}
	}
	// The binder follows the final optional car field in both old and new saves.
	ReadDents(Reader, Loaded, true);
	if (Reader.elapsed() != 5 || Reader.r_u32() != 0x12345678)
	{
		return false;
	}
	NET_Packet Legacy;
	Legacy.w_u32(LegacyMagic);
	Legacy.w_u8(1);
	Legacy.w_vec3(Front);
	Legacy.w_vec3(Dents.front().Offset);
	Legacy.w_float(Dents.front().Radius);
	Legacy.w_u32(0x12345678);
	IReader OldReader(Legacy.B.data.data(), Legacy.B.data.size());
	xr_vector<Dent> OldDents;
	ReadDents(OldReader, OldDents, true);
	if (OldDents.size() != 1 || OldDents.front().Seed != 0 || OldReader.elapsed() != 4 || OldReader.r_u32() != 0x12345678)
	{
		return false;
	}
	NET_Packet LongPacket;
	xr_vector<Dent> LongDents;
	LongDents.push_back(RoofDent);
	WriteDents(LongPacket, LongDents);
	IReader LongReader(LongPacket.B.data.data(), LongPacket.B.data.size());
	LongDents.clear();
	ReadDents(LongReader, LongDents, true);
	if (LongDents.size() != 1 || !fsimilar(LongDents.front().Span.Front, RoofDent.Span.Front))
	{
		return false;
	}
	NET_Packet SeededPacket;
	SeededPacket.w_u32(SeedMagic);
	SeededPacket.w_u8(1);
	SeededPacket.w_vec3(Front);
	SeededPacket.w_vec3(Dents.front().Offset);
	SeededPacket.w_float(Dents.front().Radius);
	SeededPacket.w_u32(Seed);
	IReader SeededReader(SeededPacket.B.data.data(), SeededPacket.B.data.size());
	OldDents.clear();
	ReadDents(SeededReader, OldDents, true);
	if (OldDents.size() != 1 || OldDents.front().Seed != Seed || OldDents.front().Span.Front != 0.f || SeededReader.elapsed() != 0)
	{
		return false;
	}
	Repair(Loaded, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Loaded.front().Span.Front, Span.Front) || !fsimilar(Loaded.front().Offset.magnitude(), Depth))
	{
		return false;
	}
	Repair(Loaded, 0.75f, 1.f, 1.f);
	IReader Disabled(Packet.B.data.data(), Size);
	ReadDents(Disabled, Loaded, false);
	IReader Truncated(Packet.B.data.data(), Size - 1);
	ReadDents(Truncated, Loaded, true);
	return Loaded.empty() && Disabled.elapsed() == 0 && Truncated.tell() == 0;
}
#endif
