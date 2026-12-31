#include "stdafx.h"
#include "SkeletonX.h"
#include "xrRender_console.h"
#include <algorithm>
#include <cmath>

namespace
{
	// Same limit as sbones_array in skin.hlsli.
	constexpr u16 MaxTireBones = 128;
	constexpr float TireFadeStartPixels = 0.5f;
	constexpr float TireFadeEndPixels = 1.5f;

	// Shared by all wheels for the lifetime of the renderer. Physics threads
	// never read the console's mutable flag word or the visual's draw state.
	xr_atomic_u32 g_TireContactGeneration{ 1 };

	float TireProjectionScale()
	{
		// Shared shadows can be drawn before either camera. Use the most
		// detailed prepared view and output pixels, independent of render scale.
		float Scale = std::abs(Device.mProject_saved._22);
		if (!RImplementation.IsSecondaryScene && Device.ScopeView.GetViewProjection(Device.dwFrame))
		{
			const auto& Lens = RImplementation.GetScopeView().GetCamera();
			Scale = std::max(Scale, std::abs(Lens.GetProject()._22) / Lens.GetScale());
		}
		return 0.5f * float(Device.TargetHeight) * Scale;
	}

	float VisibleTireCompression(const Fvector& Center, float Compression, float PixelScale)
	{
		if (Compression == 0.f || !(PixelScale > 0.f))
		{
			return Compression;
		}

		// Clip W is view depth for perspective cameras and one for orthographic views.
		const Fmatrix& VP = Device.mFullTransform_saved;
		const float W = std::abs(Center.x * VP._14 + Center.y * VP._24 + Center.z * VP._34 + VP._44);
		const float Pixels = Compression * PixelScale / std::max(W, EPS);
		const float T = std::clamp((Pixels - TireFadeStartPixels) / (TireFadeEndPixels - TireFadeStartPixels), 0.f, 1.f);
		return Compression * T * T * (3.f - 2.f * T);
	}

	// Read the original bind-space geometry once. A surface can contain several
	// wheels and rigid chassis parts, so a mesh bounding box is not a tire radius.
	template <typename Vertex>
	void MeasureTire(ref_smem<Vertex>& Vertices, u16 Bone, const IKinematics::TireShape& Shape, float& RadiusSquared)
	{
		if (!*Vertices)
		{
			return;
		}
		for (u32 Index = 0; Index < Vertices.size(); ++Index)
		{
			const auto& V = Vertices[Index];
			u32 Owner;
			if constexpr (std::is_same_v<Vertex, vertBoned1W>)
			{
				Owner = V.m;
			}
			else if constexpr (std::is_same_v<Vertex, vertBoned2W>)
			{
				Owner = V.m[V.w > 0.5f ? 1 : 0];
			}
			else
			{
				constexpr u32 Last = std::is_same_v<Vertex, vertBoned3W> ? 2 : 3;
				float Remaining = 1.f;
				float Largest = -1.f;
				Owner = V.m[0];
				for (u32 I = 0; I <= Last; ++I)
				{
					const float Weight = I == Last ? Remaining : V.w[I];
					Remaining -= Weight;
					if (Weight > Largest)
					{
						Largest = Weight;
						Owner = V.m[I];
					}
				}
			}
			if (Owner == Bone)
			{
				Fvector Radial;
				Radial.sub(V.P, Shape.Center);
				Radial.mad(Shape.Axis, -Radial.dotproduct(Shape.Axis));
				RadiusSquared = std::max(RadiusSquared, Radial.square_magnitude());
			}
		}
	}
}

void CKinematics::SyncTireDeformation()
{
	// Sample once before physics. Bound keys can change the mask without
	// executing the console command. Offscreen cars must see the change too.
	const bool Enabled = ps_r2_ls_flags_ext.test(R4FLAG_TIRE_DEFORMATION);
	const bool WasEnabled = g_TireContactGeneration.load(std::memory_order_relaxed) != 0;
	if (Enabled != WasEnabled)
	{
		static u32 LastGeneration = 1;
		g_TireContactGeneration.store(Enabled ? ++LastGeneration : 0u, std::memory_order_relaxed);
	}
}

const xr_atomic_u32* CKinematics::BindTire(u16 Bone, const TireShape& Shape)
{
	if (Bone >= LL_BoneCount() || Bone >= MaxTireBones || !(Shape.HalfWidth > EPS))
	{
		return nullptr;
	}
	xr_vector<CSkeletonX*> Parts;
	float RadiusSquared = 0.f;
	auto Collect = [&](const xr_vector<dxRender_Visual*>& Children)
	{
		for (auto* Child : Children)
		{
			auto* Mesh = smart_cast<CSkeletonX*>(Child);
			if (!Mesh || Mesh->RenderMode < CSkeletonX::RM_SKINNING_1B || Mesh->RMS_bonecount > MaxTireBones ||
				!Mesh->uses_bone(Bone) || !Mesh->shader || !Mesh->getShaderName().size() || !Mesh->getTextureName().size())
			{
				continue;
			}
			float Outer = 0.f;
			MeasureTire(Mesh->Vertices1W, Bone, Shape, Outer);
			MeasureTire(Mesh->Vertices2W, Bone, Shape, Outer);
			MeasureTire(Mesh->Vertices3W, Bone, Shape, Outer);
			MeasureTire(Mesh->Vertices4W, Bone, Shape, Outer);
			if (Outer > Shape.RimRadius * Shape.RimRadius)
			{
				RadiusSquared = std::max(RadiusSquared, Outer);
				Parts.push_back(Mesh);
			}
		}
	};
	{
		xrCriticalSectionGuard Guard(UCalc_Mutex);
		Collect(children);
		Collect(children_invisible);
	}
	const float VisualRadius = std::sqrt(RadiusSquared);
	if (!(VisualRadius > Shape.RimRadius + EPS))
	{
		return nullptr;
	}
	if (!Tires)
	{
		Tires = xr_make_unique<TireState>();
		Tires->Generation = g_TireContactGeneration.load(std::memory_order_relaxed);
	}
	for (auto* Mesh : Parts)
	{
		// Several wheels can share one surface, even when the regular shader
		// is active and TireSkinning is false.
		if (std::any_of(Tires->Surfaces.begin(), Tires->Surfaces.end(),
			[Mesh](const auto& Surface) { return Surface.Mesh == Mesh; }))
		{
			continue;
		}
		Mesh->TireSkinning = true;
		const ref_shader Deformed = Mesh->CompileSurfaceShader(Mesh->getShaderName());
		Mesh->TireSkinning = Tires->Generation != 0;
		Tires->Surfaces.push_back({ Mesh, Mesh->shader, Mesh->shader, Deformed });
		if (Mesh->TireSkinning)
		{
			Mesh->UseSurfaceShader(Mesh->getShaderName(), Deformed);
		}
	}
	auto& Tire = Tires->Wheels.emplace_back();
	Tire.Bone = Bone;
	Tire.Shape = Shape;
	Tire.VisualRadius = VisualRadius;
	return &g_TireContactGeneration;
}

void CKinematics::SetTireContacts(u16 Bone, const TireContacts& Contacts)
{
	if (!Tires)
	{
		return;
	}
	// Physics can publish a contact while the primary thread draws a previous pose.
	xrCriticalSectionGuard Guard(Tires->Mutex);
	for (auto& Tire : Tires->Wheels)
	{
		if (Tire.Bone == Bone)
		{
			Tire.Contacts = Contacts;
			return;
		}
	}
}

void CKinematics::SelectTireShaders()
{
	// Choose the variant before queuing any passes. A console change between
	// shadow and scene submission must not change the layout of queued draws.
	if (Tires->ShaderFrame == RDEVICE.dwFrame)
	{
		return;
	}
	Tires->ShaderFrame = RDEVICE.dwFrame;
	const u32 Generation = g_TireContactGeneration.load(std::memory_order_relaxed);
	if (Tires->Generation == Generation)
	{
		return;
	}

	const bool WasEnabled = Tires->Generation != 0;
	const bool Enabled = Generation != 0;
	Tires->Generation = Generation;
	Tires->PoseFrame = u32(-1);
	Tires->HasHistory = false;
	if (WasEnabled == Enabled)
	{
		return;
	}

	for (auto& Surface : Tires->Surfaces)
	{
		auto& Mesh = *Surface.Mesh;
		Mesh.TireSkinning = Enabled;
		auto& Previous = Enabled ? Surface.Regular : Surface.Deformed;
		auto& Next = Enabled ? Surface.Deformed : Surface.Regular;
		if (Mesh.shader != Previous && Mesh.shader != Next)
		{
			// Cache the pair for a script's material override as well. Keep the
			// original shader separately for when the model returns to the pool.
			Previous = Mesh.shader;
			Next = Mesh.CompileSurfaceShader(Mesh.getShaderName());
		}
		Mesh.UseSurfaceShader(Mesh.getShaderName(), Next);
	}
}

void CKinematics::UpdateTirePose(const Fmatrix& World, const CBoneInstance* Pose)
{
	if (Tires->PoseFrame == RDEVICE.dwFrame)
	{
		return;
	}
	const bool Reset = Tires->PoseFrame == u32(-1) || RDEVICE.dwFrame - Tires->PoseFrame != 1;
	Tires->PoseFrame = RDEVICE.dwFrame;
	if (Reset)
	{
		Tires->HasHistory = false;
	}
	const float PixelScale = TireProjectionScale();
	xrCriticalSectionGuard Guard(Tires->Mutex);
	const float Blend = Reset ? 1.f : 1.f - std::exp(-42.f * std::clamp(Device.fTimeDelta, 0.f, 0.1f));
	for (auto& Tire : Tires->Wheels)
	{
		if (Tire.Contacts.Generation != Tires->Generation)
		{
			// A sleeping wheel may have moved while contact collection was off.
			// Wait for a new physics step without waking the shell.
			Tire.Current = {};
			Tire.Patches[0] = {};
			Tire.Patches[1] = {};
			continue;
		}
		const auto& Shape = Tire.Shape;
		const Fmatrix& Skin = Pose[Tire.Bone].mRenderTransform;
		Fvector Center, Axis;
		Skin.transform_tiny(Center, Shape.Center);
		Skin.transform_dir(Axis, Shape.Axis);
		const bool ValidAxis = Axis.square_magnitude() > EPS;
		Axis.normalize_safe();
		Fvector WorldCenter;
		World.transform_tiny(WorldCenter, Center);

		const auto& Planes = Tire.Contacts.Planes;
		auto& Patches = Tire.Patches;
		if (Reset)
		{
			Patches[0] = {};
			Patches[1] = {};
		}
		else if (Patches[1].Compression > 0.f || Planes[1].Normal.square_magnitude() > 0.f)
		{
			// A curb can become the only support as the wheel leaves the road.
			// Match by direction before filtering, even when the slots change order.
			auto Match = [&](int Old, int Next)
			{
				return Patches[Old].Compression > 0.f ?
					std::max(0.f, Patches[Old].Normal.dotproduct(Planes[Next].Normal) - 0.7f) : 0.f;
			};
			if (Match(0, 1) + Match(1, 0) > Match(0, 0) + Match(1, 1))
			{
				std::swap(Patches[0], Patches[1]);
			}
		}

		auto UpdatePatch = [&](int Index, Fvector4& Plane)
		{
			auto& Patch = Patches[Index];
			const auto& Contact = Planes[Index];
			const bool Loaded = ValidAxis && Contact.Normal.square_magnitude() > 0.f;
			if (Loaded)
			{
				if (Patch.Compression <= EPS || Patch.Normal.dotproduct(Contact.Normal) < 0.7f)
				{
					Patch.Normal = Contact.Normal;
					Patch.Compression = 0.f;
				}
				else
				{
					Patch.Normal.lerp(Patch.Normal, Contact.Normal, Blend);
					Patch.Normal.normalize_safe();
				}
			}
			else if (Patch.Compression <= 0.f)
			{
				return 0.f;
			}

			// The plane stays in world space while the wheel turns. Project the
			// available rubber onto its normal, accounting for the visual axle tilt.
			Fvector Normal(World.i.dotproduct(Patch.Normal), World.j.dotproduct(Patch.Normal), World.k.dotproduct(Patch.Normal));
			Normal.normalize_safe();
			const float Axial = std::min(1.f, std::abs(Normal.dotproduct(Axis)));
			const float Radial = std::sqrt(1.f - Axial * Axial);
			const float Extent = Shape.HalfWidth * Axial + Tire.VisualRadius * Radial;
			const float Limit = (Tire.VisualRadius - Shape.RimRadius) * Radial;
			const float Distance = WorldCenter.dotproduct(Contact.Normal) - Contact.PlaneOffset;
			const float Target = Loaded ? std::clamp(Extent - Distance, 0.f, Limit) : 0.f;
			Patch.Compression = std::min(Limit, Patch.Compression + (Target - Patch.Compression) * Blend);
			if (Patch.Compression < EPS_S)
			{
				Patch.Compression = 0.f;
				return 0.f;
			}
			const float Visible = VisibleTireCompression(WorldCenter, Patch.Compression, PixelScale);
			Plane.set(Normal.x, Normal.y, Normal.z, Extent - Visible);
			return Visible;
		};

		auto& Current = Tire.Current;
		Current = {};
		float First = UpdatePatch(0, Current.Plane);
		float Second = UpdatePatch(1, Current.SecondPlane);
		if (First <= 0.f && Second > 0.f)
		{
			std::swap(First, Second);
			std::swap(Current.Plane, Current.SecondPlane);
		}
		if (First > 0.f)
		{
			Current.CenterRadius.set(Center.x, Center.y, Center.z, Tire.VisualRadius);
			Current.AxisRim.set(Axis.x, Axis.y, Axis.z, Shape.RimRadius);
			Current.Profile.set(First, Shape.BulgeFactor, Shape.HalfWidth, 1.f / (Tire.VisualRadius - Shape.RimRadius));
			if (Second > 0.f)
			{
				const auto& A = Current.Plane;
				const auto& B = Current.SecondPlane;
				const float Cosine = std::clamp(A.x * B.x + A.y * B.y + A.z * B.z, 0.f, 1.f);
				Current.SecondProfile.set(Second, Cosine, 1.f / std::max(0.001f, 1.f - Cosine * Cosine), 0.f);
			}
		}
	}
}

void CKinematics::TransferTires(const Fmatrix& World, const CBoneInstance* Pose, u16 BoneCount)
{
	if (!Tires || Tires->Generation == 0 || BoneCount > MaxTireBones)
	{
		return;
	}
	UpdateTirePose(World, Pose);

	// Six rows per pose, two poses per bone. Clear unused entries even on
	// mixed surfaces so another vehicle cannot leak into this draw.
	static_assert(sizeof(TireState::Pose) == 6 * sizeof(Fvector4));
	static shared_str Rows = "tire_rows";
	void* Data = nullptr;
	const u32 Bytes = BoneCount * 2 * sizeof(TireState::Pose);
	RCache.get_ConstantDirect(Rows, Bytes, &Data, nullptr, nullptr);
	if (Data)
	{
		std::memset(Data, 0, Bytes);
		auto* Poses = static_cast<TireState::Pose*>(Data);
		for (const auto& Tire : Tires->Wheels)
		{
			if (Tire.Bone < BoneCount)
			{
				Poses[2 * Tire.Bone] = Tire.Current;
				Poses[2 * Tire.Bone + 1] = Tire.Previous;
			}
		}
	}
}

#if defined(IXRAY_UNIT_TEST)
void CKinematics::ReadTireTestStats(TireTestStats& Stats) const
{
	if (!Tires)
		return;
	xrCriticalSectionGuard Guard(Tires->Mutex);
	Stats.BoundWheels = u32(Tires->Wheels.size());
	Stats.RenderGeneration = Tires->Generation;
	Stats.CurrentGeneration = g_TireContactGeneration.load(std::memory_order_relaxed);
	Stats.PoseFrame = Tires->PoseFrame;
	for (const auto& Tire : Tires->Wheels)
	{
		if (Tire.Contacts.Generation != 0 && Tire.Contacts.Generation == Tires->Generation && Tire.Contacts.Planes[0].Normal.square_magnitude() > EPS)
			++Stats.ContactWheels;
		if (Tire.Patches[0].Compression > EPS_S || Tire.Patches[1].Compression > EPS_S)
			++Stats.DeformedWheels;
	}
	for (auto* Child : children)
	{
		auto* Mesh = static_cast<CSkeletonX*>(Child);
		if (Mesh->DryGlass.min.x != Mesh->DryGlass.max.x)
			++Stats.DryGlassSurfaces;
		if (xr_strcmp(Mesh->getCompiledShaderName().c_str(), "models\\window") == 0)
			++Stats.WindowSurfaces;
		if (xr_strcmp(Mesh->getCompiledShaderName().c_str(), "models\\dashboard_needle") == 0)
			++Stats.GaugeSurfaces;
	}
}
#endif
