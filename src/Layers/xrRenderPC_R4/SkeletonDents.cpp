#include "stdafx.h"
#include "SkeletonDents.h"
#include "../../xrCore/math/_random.h"
#include <algorithm>
#include <cmath>

void BodyDentField::Imprint::InitWaves(u32 Seed)
{
	// Keep the pattern constant along the impact axis, through the panel.
	if (Seed == 0)
	{
		Waves[0].set(8.7f, 5.9f, -6.1f);
		Waves[1].set(-11.5f, 17.9f, 9.7f);
		Waves[2].set(18.2f, -7.3f, 31.1f);
		for (auto& Wave : Waves)
		{
			Wave.mad(Axis, -Wave.dotproduct(Axis));
		}
		return;
	}

	// Use a stable reference for near-frontal impacts. Slight changes in
	// direction on a second hit should not turn the pattern by 90 degrees.
	const Fvector Reference = std::abs(Axis.y) < 0.95f ? Fvector(0.f, 1.f, 0.f) : Fvector(0.f, 0.f, 1.f);
	Fvector U, V;
	U.crossproduct(Reference, Axis);
	U.normalize();
	V.crossproduct(Axis, U);
	CFFxRandom Pattern(Seed, 0);
	constexpr float Frequencies[] = { 10.f, 19.f, 32.f };
	float Angle = Pattern.next_float_range(0.f, 2.f * PI);
	for (u32 Index = 0; Index < 3; ++Index)
	{
		const float Frequency = Frequencies[Index] * Pattern.next_float_range(0.8f, 1.2f);
		Waves[Index].mul(U, Frequency * std::cos(Angle));
		Waves[Index].mad(V, Frequency * std::sin(Angle));
		Phases[Index] = Pattern.next_float_range(0.f, 2.f * PI);
		Angle += Pattern.next_float_range(0.7f, 1.4f);
	}
}

template <bool Derivatives>
bool BodyDentField::Evaluate(const Fvector& Position, Fvector& Shift, Fvector* Tangent, Fvector* Binormal) const
{
	// Evaluate every imprint at the original position, including duplicate vertices
	// at material boundaries. The falloff and its derivative vanish at the edge.
	Shift.set(0.f, 0.f, 0.f);
	Fvector DeltaT(0.f, 0.f, 0.f);
	Fvector DeltaB(0.f, 0.f, 0.f);
	bool Affected = false;
	for (const auto& Dent : Dents)
	{
		Fvector Delta;
		Delta.sub(Position, Dent.Center);
		const auto& Span = Dent.Span;
		const bool Capsule = Span.Front > 0.f || Span.Back > 0.f;
		float Along = 0.f;
		if (Capsule)
		{
			Along = Delta.dotproduct(Span.Axis);
			Delta.mad(Span.Axis, -std::clamp(Along, -Span.Back, Span.Front));
		}
		const float Distance2 = Delta.square_magnitude();
		const float Radius2 = Dent.RadiusSquared;
		if (Distance2 >= Radius2)
		{
			continue;
		}
		Affected = true;
		// Interpolate from full depth at the original hit to the measured
		// strength of each end. Smoothstep matches the spherical caps at C1.
		float Strength = 1.f;
		float Slope = 0.f;
		const bool Interior = Along > -Span.Back && Along < Span.Front;
		if (Capsule && Along != 0.f)
		{
			const float Reach = Along < 0.f ? Span.Back : Span.Front;
			if (Reach > 0.f)
			{
				const float End = Along < 0.f ? Span.BackWeight : Span.FrontWeight;
				const float T = std::min(std::abs(Along) / Reach, 1.f);
				Strength += (End - 1.f) * T * T * (3.f - 2.f * T);
				if constexpr (Derivatives)
				{
					Slope = (End - 1.f) * 6.f * T * (1.f - T) / (Along < 0.f ? -Reach : Reach);
				}
			}
		}
		const float Weight = 1.f - Distance2 / Radius2;
		const float Base = Weight * Weight;
		float Profile = Base;
		Fvector BaseGradient{}, Gradient{};
		if constexpr (Derivatives)
		{
			BaseGradient.mul(Delta, -4.f * Weight / Radius2);
			Gradient = BaseGradient;
		}
		if (Settings.Randomness > 0.f)
		{
			// A smooth bind-space pattern keeps UV seams closed. Its envelope
			// vanishes both at the center and at the edge of the impact.
			constexpr float Amplitudes[] = { 0.34f, 0.21f, 0.12f };
			float Noise = 0.f;
			Fvector NoiseGradient(0.f, 0.f, 0.f);
			for (u32 Index = 0; Index < 3; ++Index)
			{
				const float Phase = Position.dotproduct(Dent.Waves[Index]) + Dent.Phases[Index];
				const float Scale = Settings.Randomness * Amplitudes[Index];
				Noise += Scale * std::sin(Phase);
				if constexpr (Derivatives)
				{
					NoiseGradient.mad(Dent.Waves[Index], Scale * std::cos(Phase));
				}
			}
			// Leave ordinary folds linear. Above the knee, approach +/-1
			// smoothly so the noise alone cannot push metal out of the dent.
			const float Excess = std::abs(Noise) - 0.75f;
			if (Excess > 0.f)
			{
				const float Attenuation = 1.f / (1.f + 4.f * Excess);
				Noise = std::copysign(1.f - 0.25f * Attenuation, Noise);
				if constexpr (Derivatives)
				{
					NoiseGradient.mul(Attenuation * Attenuation);
				}
			}
			const float Envelope = Profile * (1.f - Profile);
			if constexpr (Derivatives)
			{
				Gradient.mul(1.f + Noise * (1.f - 2.f * Profile));
				Gradient.mad(NoiseGradient, Envelope);
			}
			Profile += Noise * Envelope;
		}
		if (Settings.Bulge > 0.f || Dent.SpreadScale > 0.f)
		{
			// In-plane distance keeps the rim off the back of the panel.
			Fvector Radial;
			Radial.mad(Delta, Dent.Axis, -Delta.dotproduct(Dent.Axis));
			if (Settings.Bulge > 0.f)
			{
				// For q = (radial distance / radius)^2 the ring q^8 (1-q)^2
				// peaks at q = 4/5. Its value and slope vanish at both ends.
				constexpr float Normalize = 3125.f / 256.f;
				const float Q = Radial.square_magnitude() / Radius2;
				const float Q2 = Q * Q;
				const float Q7 = Q2 * Q2 * Q2 * Q;
				const float Rim = Settings.Bulge * Normalize * Normalize * Q7;
				Profile -= Rim * Q * Base;
				if constexpr (Derivatives)
				{
					Gradient.mad(BaseGradient, -Rim * Q);
					Fvector RimGradient = Radial;
					if (Interior)
					{
						RimGradient.mad(Span.Axis, -Radial.dotproduct(Span.Axis));
					}
					Gradient.mad(RimGradient, -16.f * Rim * Base / Radius2);
				}
			}
			if (Dent.SpreadScale > 0.f)
			{
				const float Scale = Dent.SpreadScale * Base * Strength;
				Shift.mad(Radial, Scale);
				if constexpr (Derivatives)
				{
					const auto SpreadDerivative = [&](Fvector& Result, const Fvector& Direction)
					{
						Result.mad(Direction, Scale);
						Result.mad(Dent.Axis, -Direction.dotproduct(Dent.Axis) * Scale);
						float Derivative = Strength * BaseGradient.dotproduct(Direction);
						if (Interior)
						{
							// The closest point moves along the segment with the vertex.
							const float Projection = Direction.dotproduct(Span.Axis);
							Result.mad(Span.Axis, -Scale * Projection);
							Result.mad(Dent.Axis, Scale * Projection * Span.Axis.dotproduct(Dent.Axis));
							Derivative += Base * Slope * Projection;
						}
						Result.mad(Radial, Dent.SpreadScale * Derivative);
					};
					SpreadDerivative(DeltaT, *Tangent);
					SpreadDerivative(DeltaB, *Binormal);
				}
			}
		}
		if (Capsule)
		{
			if constexpr (Derivatives)
			{
				Gradient.mul(Strength);
				Gradient.mad(Span.Axis, Profile * Slope);
			}
			Profile *= Strength;
		}
		Shift.mad(Dent.Offset, Profile);
		if constexpr (Derivatives)
		{
			DeltaT.mad(Dent.Offset, Gradient.dotproduct(*Tangent));
			DeltaB.mad(Dent.Offset, Gradient.dotproduct(*Binormal));
		}
	}
	if (!Affected)
	{
		return false;
	}
	// Limit the sum, including overlapping impacts. Differentiate the
	// projection onto the limit sphere so shading follows the clamped shape.
	const float Length = Settings.MaxOffset > 0.f ? Shift.magnitude() : 0.f;
	if (Length > Settings.MaxOffset)
	{
		const float Scale = Settings.MaxOffset / Length;
		if constexpr (Derivatives)
		{
			Fvector Axis;
			Axis.mul(Shift, 1.f / Length);
			const auto Project = [&](Fvector& Delta)
			{
				Delta.mad(Axis, -Delta.dotproduct(Axis));
				Delta.mul(Scale);
			};
			Project(DeltaT);
			Project(DeltaB);
		}
		Shift.mul(Scale);
	}
	if constexpr (Derivatives)
	{
		Tangent->add(DeltaT);
		Binormal->add(DeltaB);
	}
	return true;
}

bool BodyDentField::Sample(const Fvector& Position, Fvector& Shift) const
{
	return Evaluate<false>(Position, Shift, nullptr, nullptr);
}

bool BodyDentField::Deform(Fvector& Position, Fvector& Normal, Fvector& Tangent, Fvector& Binormal) const
{
	Fvector Shift;
	Fvector T = Tangent;
	Fvector B = Binormal;
	if (!Evaluate<true>(Position, Shift, &T, &B))
	{
		return false;
	}
	Position.add(Shift);

	// Preserve the original handedness of mirrored UV islands.
	Fvector N, Original;
	N.crossproduct(T, B);
	Original.crossproduct(Tangent, Binormal);
	if (N.square_magnitude() > EPS_S && Original.square_magnitude() > EPS_S)
	{
		if (Original.dotproduct(Normal) < 0.f)
		{
			N.invert();
		}
		Normal.normalize(N);
		Tangent.normalize(T);
		Binormal.normalize(B);
	}
	return true;
}

void CKinematics::BindBodyDents(const BodyDentSettings& Settings, const xr_vector<BodyDentWheel>& Wheels, const xr_vector<u16>& Controls)
{
	BodyDamage = xr_make_shared<BodyDentState>();
	BodyDamage->Pending.Settings = Settings;
	auto& Field = BodyDamage->Current;
	Field.Settings = Settings;
	const u16 Count = LL_BoneCount();
	Field.BoneModes.resize(Count, BodyDentField::Deformable);
	for (const auto& Wheel : Wheels)
	{
		if (Wheel.Bone < Count && Wheel.Bone != LL_GetBoneRoot())
		{
			Field.BoneModes[Wheel.Bone] = Wheel.Fixed ? BodyDentField::Rigid : BodyDentField::WheelPivot;
		}
	}

	// Protect the entire subtree, but move only the topmost control.
	// A descendant inherits its parent's translation through normal skinning.
	for (u16 Bone : Controls)
	{
		if (Bone < Count && Bone != LL_GetBoneRoot() && !LL_GetBoneInstance(Bone).callback_overwrite() && Field.BoneModes[Bone] == BodyDentField::Deformable)
		{
			Field.BoneModes[Bone] = BodyDentField::ControlPivot;
		}
	}
	for (u16 Bone = 0; Bone < Count; ++Bone)
	{
		const u16 Parent = LL_GetData(Bone).GetParentID();
		for (u16 Ancestor = Parent; Ancestor < Count; Ancestor = LL_GetData(Ancestor).GetParentID())
		{
			if (Field.BoneModes[Ancestor] != BodyDentField::Deformable)
			{
				Field.BoneModes[Bone] = BodyDentField::Rigid;
				break;
			}
		}
		if (Field.BoneModes[Bone] == BodyDentField::ControlPivot && Parent < Count)
		{
			Fmatrix Bind;
			Bind.invert(LL_GetData(Bone).m2b_transform);
			BodyDamage->Pivots.push_back({ Bone, Bind.c, LL_GetData(Parent).m2b_transform });
		}
	}
	for (const auto& Wheel : Wheels)
	{
		if (Wheel.Bone < Count && Field.BoneModes[Wheel.Bone] == BodyDentField::WheelPivot)
		{
			BodyDamage->Wheels.push_back(Wheel);
		}
	}
	if (!BodyDamage->Pivots.empty())
	{
		BodyDamage->LocalOffsets.resize(Count, Fvector(0.f, 0.f, 0.f));
	}
}

u32 CKinematics::BindBulletGlass(u32& LayoutId)
{
	if (!GlassPanes || GlassPanes->empty())
	{
		return 0;
	}
	if (!BodyDamage)
	{
		// Cars without collision dents still need an instance-local index mask.
		BindBodyDents({}, {}, {});
	}
	// A replacement OGF can have the same number of panes in a different
	// order. Use the original mount and bounds, never animated positions.
	xr_vector<float> Layout;
	Layout.reserve(GlassPanes->size() * 7);
	for (const auto& Pane : *GlassPanes)
	{
		const auto& Box = Pane.Box;
		Layout.insert(Layout.end(), { float(Pane.Points.front().Bone), Box.min.x, Box.min.y, Box.min.z, Box.max.x, Box.max.y, Box.max.z });
	}
	LayoutId = crc32(Layout.data(), Layout.size() * sizeof(float));
	return u32(GlassPanes->size());
}

bool CKinematics::GetGlassPaneSize(u32 Pane, Fvector& Size) const
{
	if (!GlassPanes || Pane >= GlassPanes->size())
	{
		return false;
	}
	(*GlassPanes)[Pane].Box.getsize(Size);
	return true;
}

void CKinematics::SetBulletGlassDamage(const xr_vector<float>& Damage)
{
	if (!BodyDamage || !GlassPanes || (!Damage.empty() && Damage.size() != GlassPanes->size()))
	{
		return;
	}
	xrCriticalSectionGuard Guard(BodyDamage->Mutex);
	auto& Flags = BodyDamage->PaneDamage;
	Flags.resize(GlassPanes->size(), 0);
	bool Changed = false;
	for (size_t I = 0; I < Flags.size(); ++I)
	{
		const bool WasHidden = Flags[I] != 0;
		const bool Broken = !Damage.empty() && Damage[I] >= 1.f;
		Flags[I] = u8((Flags[I] & BodyDentState::Crushed) | (Broken ? BodyDentState::Shot : 0));
		Changed |= WasHidden != (Flags[I] != 0);
	}
	if (Changed)
	{
		BodyDamage->PublishGlass(*GlassPanes);
	}
}

void CKinematics::BodyDentState::PublishGlass(const WindowLighting::GlassLayout& Layout)
{
	Pending.BrokenGlass.clear();
	for (size_t I = 0; I < Layout.size(); ++I)
	{
		if (PaneDamage[I])
		{
			for (const auto& Piece : Layout[I].Pieces)
			{
				Pending.BrokenGlass.push_back(&Piece);
			}
		}
	}
	++GlassRevision;
	GlassChanged = true;
}

xr_vector<IKinematics::BodyDentGlassBreak> CKinematics::BodyDentState::UpdateGlass(const WindowLighting::GlassLayout& Layout, xr_vector<u8>* CrushedPanes)
{
	xr_vector<IKinematics::BodyDentGlassBreak> Breaks;
	const float Limit = Pending.Settings.GlassLimit;
	bool Changed = false;
	PaneDamage.resize(Layout.size(), 0);
	if (CrushedPanes && !CrushedPanes->empty() && CrushedPanes->size() != Layout.size())
	{
		CrushedPanes->clear();
	}
	for (size_t Index = 0; Index < Layout.size(); ++Index)
	{
		const auto& Pane = Layout[Index];
		const bool WasBroken = PaneDamage[Index] != 0;
		// Expiring or merging an imprint is not a repair. Keep collision
		// damage independent of the bullet mask and of the eight dent slots.
		bool Broken = CrushedPanes && !CrushedPanes->empty() && (*CrushedPanes)[Index];
		if (!Broken && !Pending.Dents.empty() && Limit > 0.f)
		{
			IKinematics::BodyDentGlassBreak Event;
			for (const auto& Point : Pane.Points)
			{
				Fvector Shift;
				if (Pending.Sample(Point.Position, Shift) &&
					Event.CheckPoint(Point.Position, Point.Bone, Shift, Limit * Limit, WasBroken))
				{
					Broken = true;
					if (WasBroken)
					{
						break;
					}
				}
			}
			if (Event.DisplacementSquared > 0.f)
			{
				Event.Pane = u32(Index);
				Breaks.push_back(Event);
			}
		}
		if (Broken && CrushedPanes)
		{
			if (CrushedPanes->empty())
			{
				CrushedPanes->resize(Layout.size(), 0);
			}
			(*CrushedPanes)[Index] = 1;
		}
		PaneDamage[Index] = u8((PaneDamage[Index] & Shot) | (Broken ? Crushed : 0));
		Changed |= WasBroken != (PaneDamage[Index] != 0);
	}
	if (Changed)
	{
		PublishGlass(Layout);
	}
	return Breaks;
}

bool CKinematics::GetGlassPaneCenter(u32 Pane, Fvector& Center, u16& Bone) const
{
	if (!GlassPanes || Pane >= GlassPanes->size() || (*GlassPanes)[Pane].Points.empty())
	{
		return false;
	}
	const auto& Glass = (*GlassPanes)[Pane];
	Glass.Box.getcenter(Center);
	Bone = Glass.Points.front().Bone;
	if (BodyDamage)
	{
		xrCriticalSectionGuard Guard(BodyDamage->Mutex);
		Fvector Shift;
		if (BodyDamage->Pending.Sample(Center, Shift))
		{
			Center.add(Shift);
		}
	}
	return true;
}

xr_vector<IKinematics::BodyDentGlassBreak> CKinematics::SetBodyDents(const xr_vector<BodyDent>& Dents, xr_vector<BodyDentLight>& Lights, xr_vector<BodyDentHinge>& Hinges, xr_vector<u8>* CrushedPanes)
{
	if (!BodyDamage)
	{
		return {};
	}
	xrCriticalSectionGuard Guard(BodyDamage->Mutex);
	const auto& Settings = BodyDamage->Pending.Settings;
	BodyDamage->Pending.Dents.clear();
	for (const auto& Dent : Dents)
	{
		const float Depth = Dent.Offset.magnitude();
		const float Radius = Dent.Radius * Settings.RadiusFactor;
		if (!(Depth > 0.f && Radius > 0.f))
		{
			continue;
		}
		auto& Output = BodyDamage->Pending.Dents.emplace_back();
		Output.Center = Dent.Center;
		Output.Offset = Dent.Offset;
		Output.RadiusSquared = Radius * Radius;
		Output.Axis.mul(Dent.Offset, 1.f / Depth);
		Output.Span = Dent.Span;
		// Normalize r * (1-r^2)^2 at its peak r = 1/sqrt(5).
		constexpr float SpreadPeakInverse = 3.4938562f;
		Output.SpreadScale = Settings.Spread * SpreadPeakInverse * Depth / Radius;
		if (Settings.Randomness > 0.f)
		{
			Output.InitWaves(Dent.Seed);
		}
	}
	auto& Pending = BodyDamage->Pending;
	Pending.Hinges.clear();
	for (auto& Hinge : Hinges)
	{
		if (Pending.Sample(Hinge.Anchor, Hinge.Shift) && Hinge.Bone < LL_BoneCount() &&
			Hinge.Shift.square_magnitude() > EPS_S * EPS_S)
		{
			Pending.Hinges.push_back(Hinge);
		}
	}
	bool AnyBroken = false;
	for (auto& Light : Lights)
	{
		Pending.Sample(Light.Center, Light.Shift);
		AnyBroken |= Light.Broken();
	}
	// Include working neighbors when masking a shared bone. The closest lamp
	// owns its triangles even if another lamp just beside it is broken.
	if (AnyBroken)
	{
		Pending.Lights = Lights;
	}
	else
	{
		Pending.Lights.clear();
	}
	xr_vector<BodyDentGlassBreak> Breaks;
	if (GlassPanes && Settings.GlassLimit > 0.f)
	{
		Breaks = BodyDamage->UpdateGlass(*GlassPanes, CrushedPanes);
	}
	++BodyDamage->Revision;
	BodyDamage->Dirty = true;
	return Breaks;
}

void CKinematics::BodyDentState::PreparePose()
{
	// Called with the skeleton update lock. Publish the surface field only
	// when its matching pivot offsets are ready for this bone calculation.
	if (PoseFrame == RDEVICE.dwFrame)
	{
		return;
	}
	PoseFrame = RDEVICE.dwFrame;
	if (!Dirty)
	{
		return;
	}
	xrCriticalSectionGuard Guard(Mutex);
	for (const auto& Item : Pivots)
	{
		Fvector Shift;
		Pending.Sample(Item.Position, Shift);
		Item.ModelToParent.transform_dir(LocalOffsets[Item.Bone], Shift);
	}
	Posed.swap(Pending.Dents);
	PosedLights.swap(Pending.Lights);
	PosedHinges.swap(Pending.Hinges);
	Dirty = false;
	PoseChanged = true;
}

void CKinematics::BodyDentState::PrepareDraw()
{
	// Freeze one snapshot for the main view, secondary views and shadows.
	if (Frame == RDEVICE.dwFrame)
	{
		return;
	}
	Frame = RDEVICE.dwFrame;
	if (!PoseChanged && !GlassChanged)
	{
		return;
	}
	bool UpdatePose = false;
	bool UpdateGlassMask = false;
	{
		xrCriticalSectionGuard Guard(Mutex);
		if (GlassChanged)
		{
			Current.BrokenGlass = Pending.BrokenGlass;
			GlassChanged = false;
			UpdateGlassMask = true;
		}
		if (PoseChanged)
		{
			Current.Dents.swap(Posed);
			++DrawRevision;
			Current.Lights.swap(PosedLights);
			Current.Hinges.swap(PosedHinges);
			PoseChanged = false;
			UpdatePose = true;
		}
	}
	// Release graphics resources outside the gameplay lock. On glass-only
	// updates retain all unrelated meshes, including their dented vertices.
	if (UpdateGlassMask)
	{
		for (size_t I = 0; I < MaskedGlassChildren.size() && I < Surfaces.size(); ++I)
		{
			if (MaskedGlassChildren[I])
			{
				Surfaces[I].reset();
			}
		}
		MaskedGlassChildren.clear();
		for (const auto* Piece : Current.BrokenGlass)
		{
			if (Piece->Child >= MaskedGlassChildren.size())
			{
				MaskedGlassChildren.resize(size_t(Piece->Child) + 1, 0);
			}
			MaskedGlassChildren[Piece->Child] = 1;
			if (Piece->Child < Surfaces.size())
			{
				Surfaces[Piece->Child].reset();
			}
		}
	}
	if (!UpdatePose)
	{
		return;
	}
	Surfaces.clear();
	WheelOffsets.clear();
	for (const auto& Wheel : Wheels)
	{
		Fvector Shift;
		if (Current.Sample(Wheel.Center, Shift) && Shift.x * Shift.x + Shift.z * Shift.z > EPS_S * EPS_S)
		{
			WheelOffsets.push_back({ Wheel.Bone, Shift });
		}
	}
}

BodyDentSurface* CKinematics::BodyDentState::GetSurface(CSkeletonX& Mesh)
{
	const bool MaskGlass = Mesh.ChildIDX < MaskedGlassChildren.size() && MaskedGlassChildren[Mesh.ChildIDX];
	if (Mesh.ChildIDX == u16(-1) || (Current.Dents.empty() && !MaskGlass))
	{
		return nullptr;
	}
	if (Surfaces.size() <= Mesh.ChildIDX)
	{
		Surfaces.resize(size_t(Mesh.ChildIDX) + 1);
	}
	auto& Entry = Surfaces[Mesh.ChildIDX];
	if (!Entry)
	{
		Entry = xr_make_unique<BodyDentSurface>();
		Entry->Build(Mesh, Current);
	}
	// Keep the empty entry as a negative cache, but let unaffected software
	// meshes reuse their ordinary vertex stream.
	return Entry->rm_geom || !Entry->Soft1.empty() || !Entry->Soft2.empty() || !Entry->Soft3.empty() || !Entry->Soft4.empty() ? Entry.get() : nullptr;
}

namespace
{
	void TranslatePivotBranch(const CBoneData& Bone, const Fvector& Shift, CBoneInstance* Pose)
	{
		auto& Instance = Pose[Bone.GetSelfID()];
		Instance.mTransform.c.add(Shift);
		Instance.mRenderTransform.c.add(Shift);
		for (const CBoneData* Child : Bone.children)
		{
			TranslatePivotBranch(*Child, Shift, Pose);
		}
	}
}

CBoneInstance* CKinematics::BodyDentState::ApplyPivotOffsets(CKinematics& Model, CBoneInstance* Pose, const Fmatrix& World)
{
	if (WheelOffsets.empty() && Current.Hinges.empty())
	{
		return Pose;
	}
	if (PivotFrame != RDEVICE.dwFrame)
	{
		PivotFrame = RDEVICE.dwFrame;
		PivotPoseUsed = false;
		const auto Translate = [&](u16 Bone, const Fvector& Shift)
		{
			if (Shift.square_magnitude() <= EPS_S * EPS_S)
			{
				return;
			}
			// Closed doors need no pose copy even when the hinge is dented.
			if (!PivotPoseUsed)
			{
				PivotPose.resize(Model.LL_BoneCount());
				for (size_t Index = 0; Index < PivotPose.size(); ++Index)
				{
					PivotPose[Index].mTransform = Pose[Index].mTransform;
					PivotPose[Index].mRenderTransform = Pose[Index].mRenderTransform;
				}
				PivotPoseUsed = true;
			}
			TranslatePivotBranch(Model.LL_GetData(Bone), Shift, PivotPose.data());
		};

		if (!WheelOffsets.empty())
		{
			// Project after pitch/roll so even a tilted chassis keeps axle height.
			Fvector Up(World.i.y, World.j.y, World.k.y);
			Up.normalize_safe();
			for (const auto& Wheel : WheelOffsets)
			{
				Translate(Wheel.Bone, IKinematics::BodyDentWheel::HorizontalShift(Wheel.Shift, Up));
			}
		}

		// Read both rotations from the original pose. Nested leaves inherit
		// the outer translation once and contribute only their own correction.
		for (const auto& Hinge : Current.Hinges)
		{
			const Fmatrix& Parent = Hinge.Parent < Model.LL_BoneCount() ? Pose[Hinge.Parent].mRenderTransform : Fidentity;
			Translate(Hinge.Bone, Hinge.Correction(Parent, Pose[Hinge.Bone].mRenderTransform));
		}
	}
	return PivotPoseUsed ? PivotPose.data() : Pose;
}
