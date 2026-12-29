#include "StdAfx.h"
#include "Level.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/bone.h"
#include "../xrPhysics/PhysicsShell.h"
#include "Hit.h"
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
	constexpr u32 SaveMagic = 0x444E5433; // DNT3, includes capsule spans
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
		u16 Source = 0;
		u16 Bone = 0;
		Fvector Position;
		Fvector Center;
		Fvector Inward;
		float Power = 0.f;
		Sample Samples[8]{};
		u8 Count = 0;
		Fvector Size{};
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
			const ContactWindow Previous = *this;
			Center = Point;
			Inward = Normal;
			Power = Strength;
			Count = 0;
			Collect(Previous.Center, Previous.Inward, Previous.Power);
			for (u8 Index = 0; Index < Previous.Count; ++Index)
			{
				const auto& Item = Previous.Samples[Index];
				Fvector OldPoint;
				OldPoint.add(Previous.Center, Item.Delta);
				Collect(OldPoint, Item.Normal, Item.Weight * Previous.Power);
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

	float DepthLimit(float Radius, const IKinematics::BodyDentSettings& Settings)
	{
		// Keep a margin against a local inversion of a single imprint. For
		// d = depth / width, bound the slope terms by A*d + B*d*d <= 1.
		// A covers the base, folds and rim. B covers the coupling of lateral
		// spread to the wave gradients, whose frequencies are in radians/m.
		const float Width = Radius * Settings.RadiusFactor;
		const float Noise = std::min(1.f, 0.67f * Settings.Randomness);
		const float A = std::max(1.6f + 0.6f * Noise + Settings.Spread, 3.8f * Settings.Bulge + 1.4f * Settings.Spread);
		const float B = 5.5f * Width * Settings.Spread * Settings.Randomness;
		const float Ratio = 2.f / (A + std::sqrt(A * A + 4.f * B));
		const float Depth = std::min(MaxDepthRatio * std::min(Radius, Width), Ratio * Width);
		// Store the limited depth so even a partial repair takes effect immediately.
		return Settings.MaxOffset > 0.f ? std::min(Depth, Settings.MaxOffset) : Depth;
	}

	Dent* Add(xr_vector<Dent>& Dents, const Fvector& Center, const Fvector& Inward, float Loss, float Factor,
		const IKinematics::BodyDentSettings& Settings = IKinematics::BodyDentSettings{}, u32 Seed = 0)
	{
		// Limit the base slope independently of the visible folds.
		const float Strength = std::min(Loss * Factor, 2.f);
		const float Radius = std::min(0.65f + 1.25f * std::sqrt(Strength), MaxRadius);
		const float Depth = std::min(0.85f * Strength, DepthLimit(Radius, Settings));
		if (!(Depth > EPS))
		{
			return nullptr;
		}

		Dent Impact;
		Impact.Center = Center;
		Impact.Offset.mul(Inward, Depth);
		Impact.Radius = Radius;
		if (!Valid(Impact))
		{
			return nullptr;
		}

		Dent* Closest = nullptr;
		float BestDistance = flt_max;
		for (Dent& Existing : Dents)
		{
			const float Distance = Existing.Center.distance_to_sqr(Center);
			if (Distance < BestDistance && Distance < _sqr(0.45f * Settings.RadiusFactor * std::min(Radius, Existing.Radius)) &&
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

	bool ApplyContact(xr_vector<Dent>& Dents, const ContactWindow& Window, float Maximum, float Immunity, float Factor,
		const IKinematics::BodyDentSettings& Settings)
	{
		if (!(Window.Power > 0.f && Maximum > 0.f) || !(Window.VisualOnly || (Window.Received && Window.Confirmed)))
		{
			return false;
		}
		const float Loss = std::min(Window.Power * Immunity / Maximum, Window.AvailableHealth);
		auto* Value = Add(Dents, Window.Center, Window.Inward, Loss, Factor, Settings, Window.Seed);
		if (!Value)
		{
			return false;
		}
		Window.Extend(*Value, Settings.RadiusFactor);
		return true;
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
			Value.Offset.mul(Remaining);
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

void CCar::OnBodyContact(u16 Source, u16 Bone, float Power, const Fvector& Direction, const Fvector& Position, u32 Started, ContactKind Kind)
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
	if (!FindBodyImpact(Bone, Direction, Position, Point, Normal))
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
	Current->Observe(Point, Normal, Power);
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
		PlayGlassBreakParticles(Glass.Pane, Glass.Bone, Point);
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
	bool Changed = false;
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
				Changed |= CarDeformation::ApplyContact(BodyDents, *It, GetMaxHealth(), GetHitImmunity(ALife::eHitTypeStrike),
					BodyDeformationFactor, DentSettings);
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
		Box.getsize(DentContacts->Size);
		DentContacts->Size.add(0.1f);
	}
	BodyDentHealth = GetfHealth();
	for (auto& Dent : BodyDents)
	{
		// A save can predate the limits, or the vehicle section may have changed.
		const float Depth = Dent.Offset.magnitude();
		const float Maximum = CarDeformation::DepthLimit(Dent.Radius, DentSettings);
		if (Depth > Maximum)
		{
			Dent.Offset.mul(Maximum / Depth);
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

bool CCar::FindBodyImpact(u16 Bone, const Fvector& ContactDirection, const Fvector& ContactPosition, Fvector& Center, Fvector& Inward)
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
		// Network or scripted strike without local contact data.
		Fvector Center, Inward;
		if (!Collision || Current >= Previous ||
			!FindBodyImpact(Impact->boneID, Impact->dir, Impact->p_in_bone_space, Center, Inward) ||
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
	void WriteDents(NET_Packet& Packet, const xr_vector<Dent>& BodyDents)
	{
		if (BodyDents.empty())
		{
			return;
		}
		Packet.w_u32(SaveMagic);
		Packet.w_u8(u8(BodyDents.size()));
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
		if (Magic != SaveMagic && Magic != SeedMagic && Magic != LegacyMagic)
		{
			Packet.seek(Start);
			return;
		}
		const u8 Count = Packet.r_u8();
		const size_t RecordSize = (Magic == SaveMagic ? 14 : 7) * sizeof(float) + (Magic != LegacyMagic ? sizeof(u32) : 0);
		if (Count == 0 || Count > Limit || Packet.elapsed() < intptr_t(Count * RecordSize))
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
			if (Magic == SaveMagic)
			{
				Packet.r_fvector3(Value.Span.Axis);
				Value.Span.Back = Packet.r_float();
				Value.Span.Front = Packet.r_float();
				Value.Span.BackWeight = Packet.r_float();
				Value.Span.FrontWeight = Packet.r_float();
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
		xrCriticalSectionGuard Guard(DentContacts->Mutex);
		for (const auto& Window : DentContacts->Windows)
		{
			CarDeformation::ApplyContact(Snapshot, Window, GetMaxHealth(), GetHitImmunity(ALife::eHitTypeStrike),
				BodyDeformationFactor, DentSettings);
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
	const bool Capsules = Object.IsSave() || Object.HasChunk("CCar::body_dents_v3");
	const bool Seeded = Capsules || Object.HasChunk("CCar::body_dents_v2");
	const char* Chunk = Capsules ? "CCar::body_dents_v3" : (Seeded ? "CCar::body_dents_v2" : "CCar::body_dents");
	BEGIN_CHUNK(Object, Chunk)
	{
		u8 Count = u8(Snapshot.size());
		Object << Count;
		if (Count > CarDeformation::Limit)
		{
			return;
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
			if (!Object.IsSave() && BodyDeformationFactor > 0.f && CarDeformation::Valid(Dent))
			{
				BodyDents.push_back(Dent);
			}
		}
	}
}

#ifdef IXRAY_UNIT_TEST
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
	Window.Source = 42;
	Window.Bone = 5;
	SHit Event;
	Event.weaponID = 42;
	Event.boneID = 5;
	Event.p_in_bone_space = Window.Position;
	if (!Window.Matches(Event))
	{
		return false;
	}
	Event.weaponID = 43;
	if (Window.Matches(Event))
	{
		return false;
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
