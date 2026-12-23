#include "StdAfx.h"
#include "compiler.h"
#include "compiler_embree.h"
#include "../../UI/CompilersUI.h"

CEmbreeRayTracer CAIRayTrace;

namespace
{
struct CoverRayContext : RTCRayQueryContext
{
	float* Energy;
};

float Transmission(const FaceDataEmbree& Face, float U, float V)
{
	const b_material& Material = comp_data.g_materials[Face.dwMaterial];
	const b_texture& Texture = comp_data.g_textures[Material.surfidx];
	const Fvector2* UV = Face.TC;
	const float W = 1.f - U - V;
	const float X = UV[0].x * W + UV[1].x * U + UV[2].x * V;
	const float Y = UV[0].y * W + UV[1].y * U + UV[2].y * V;

	auto Wrap = [](float Coordinate, int Size)
	{
		const int Pixel = iFloor(Coordinate * Size + 0.5f) % Size;
		return Pixel < 0 ? Pixel + Size : Pixel;
	};

	const u32 Column = Wrap(X, Texture.dwWidth);
	const u32 Row = Wrap(Y, Texture.dwHeight);
	const auto* Pixels = reinterpret_cast<const u32*>(*Texture.pSurface);
	return 1.f - float(color_get_A(Pixels[Row * Texture.dwWidth + Column])) / 255.f;
}

void FilterAlpha(const RTCFilterFunctionNArguments* Args)
{
	auto& Context = *static_cast<CoverRayContext*>(Args->context);
	auto* Faces = static_cast<void**>(Args->geometryUserPtr);
	for (u32 I = 0; I < Args->N; ++I)
	{
		if (!Args->valid[I])
		{
			continue;
		}

		// Embree may reorder or split packets before invoking the filter.
		const u32 RayID = RTCRayN_id(Args->ray, Args->N, I);
		const u32 Primitive = RTCHitN_primID(Args->hit, Args->N, I);
		const auto& Face = *static_cast<const FaceDataEmbree*>(Faces[Primitive]);
		float& Energy = Context.Energy[RayID];
		Energy *= Transmission(Face, RTCHitN_u(Args->hit, Args->N, I), RTCHitN_v(Args->hit, Args->N, I));
		if (Energy > 0.f)
		{
			Args->valid[I] = 0;
		}
	}
}
} // namespace

void CEmbreeRayTracer::Trace(const Fvector& Origin, const CoverRay* Rays, u32 Count, float* Energy) const
{
	VERIFY(Count > 0 && Count <= PacketSize);
	CoverRayContext Context;
	rtcInitRayQueryContext(&Context);
	Context.Energy = Energy;
	RTCOccludedArguments Args;
	rtcInitOccludedArguments(&Args);
	Args.context = &Context;

	if (UsePackets && Count == PacketSize)
	{
		alignas(32) static constexpr int Valid[PacketSize] = {-1, -1, -1, -1, -1, -1, -1, -1};
		RTCRay8 Packet;
		for (u32 I = 0; I < PacketSize; ++I)
		{
			Packet.org_x[I] = Origin.x;
			Packet.org_y[I] = Origin.y;
			Packet.org_z[I] = Origin.z;
			Packet.dir_x[I] = Rays[I].Direction.x;
			Packet.dir_y[I] = Rays[I].Direction.y;
			Packet.dir_z[I] = Rays[I].Direction.z;
			Packet.tnear[I] = 0.01f;
			Packet.tfar[I] = Rays[I].Range;
			Packet.mask[I] = ~0u;
			Packet.flags[I] = 0;
			Packet.time[I] = 0.f;
			Packet.id[I] = I;
			Energy[I] = 1.f;
		}

		Args.flags = RTC_RAY_QUERY_FLAG_COHERENT;
		rtcOccluded8(Valid, Scene, &Packet, &Args);
		for (u32 I = 0; I < PacketSize; ++I)
		{
			if (Packet.tfar[I] < 0.f)
			{
				Energy[I] = 0.f;
			}
		}
		return;
	}

	// Also handles the last incomplete packet on AVX2 systems.
	RTCRay Ray{};
	Ray.org_x = Origin.x;
	Ray.org_y = Origin.y;
	Ray.org_z = Origin.z;
	Ray.tnear = 0.01f;
	Ray.mask = ~0u;
	for (u32 I = 0; I < Count; ++I)
	{
		Ray.dir_x = Rays[I].Direction.x;
		Ray.dir_y = Rays[I].Direction.y;
		Ray.dir_z = Rays[I].Direction.z;
		Ray.tfar = Rays[I].Range;
		Ray.id = I;
		Energy[I] = 1.f;
		rtcOccluded1(Scene, &Ray, &Args);
		if (Ray.tfar < 0.f)
		{
			Energy[I] = 0.f;
		}
	}
}

void CEmbreeRayTracer::LoadGeomBuffer()
{
	Scene = rtcNewScene(EmbreeDevice);

	// Keep opaque hits on Embree's fast path. Move each face with its material data.
	auto& Faces = static_geom.faces();
	auto& Materials = static_geom.dummy;
	auto& Vertices = static_geom.vertex();
	const size_t VertexCount = Vertices.size();
	// Embree may read 16 bytes at the last float3 vertex.
	Vertices.emplace_back().set(0.f, 0.f, 0.f);
	size_t OpaqueCount = 0;
	for (size_t I = 0; I < Faces.size(); ++I)
	{
		if (static_cast<const FaceDataEmbree*>(Materials[I])->bOpaque)
		{
			std::swap(Faces[I], Faces[OpaqueCount]);
			std::swap(Materials[I], Materials[OpaqueCount]);
			++OpaqueCount;
		}
	}

	// Spatial splits in high quality BVHs can apply alpha more than once per hit.
	rtcSetSceneBuildQuality(Scene, OpaqueCount == Faces.size() ? RTC_BUILD_QUALITY_HIGH : RTC_BUILD_QUALITY_MEDIUM);
	auto Attach = [&](size_t First, size_t Count, bool Alpha)
	{
		if (Count == 0)
		{
			return;
		}

		RTCGeometry Geometry = rtcNewGeometry(EmbreeDevice, RTC_GEOMETRY_TYPE_TRIANGLE);
		rtcSetSharedGeometryBuffer(Geometry, RTC_BUFFER_TYPE_VERTEX, 0, RTC_FORMAT_FLOAT3, Vertices.data(), 0, sizeof(Fvector), VertexCount);
		rtcSetSharedGeometryBuffer(Geometry, RTC_BUFFER_TYPE_INDEX, 0, RTC_FORMAT_UINT3, Faces.data(), First * sizeof(Triangle), sizeof(Triangle), Count);
		if (Alpha)
		{
			rtcSetGeometryUserData(Geometry, Materials.data() + First);
			rtcSetGeometryOccludedFilterFunction(Geometry, FilterAlpha);
		}
		rtcCommitGeometry(Geometry);
		rtcAttachGeometry(Scene, Geometry);
		rtcReleaseGeometry(Geometry);
	};

	Attach(0, OpaqueCount, false);
	Attach(OpaqueCount, Faces.size() - OpaqueCount, true);
	rtcCommitScene(Scene);
}

void CEmbreeRayTracer::Initialize()
{
	// Let Embree select an ISA supported by both the CPU and the OS.
	EmbreeDevice = rtcNewDevice(nullptr);
	CHECK_OR_EXIT(EmbreeDevice, "Cannot initialize Embree for AI cover calculation");
	auto OnError = [](void*, RTCError, const char* Message)
	{
		CHECK_OR_EXIT(false, Message ? Message : "Embree cover traversal failed");
	};
	rtcSetDeviceErrorFunction(EmbreeDevice, OnError, nullptr);

	UsePackets = gCompilerMode.EmbreeRays8 && CPU::ID().hasFeature(CPUFeature::AVX2) &&
				 rtcGetDeviceProperty(EmbreeDevice, RTC_DEVICE_PROPERTY_NATIVE_RAY8_SUPPORTED) > 0;
	Status("AI covers: Embree %s, %s", RTC_VERSION_STRING, UsePackets ? "8-ray packets" : "single rays");
	LoadGeomBuffer();
}

void CEmbreeRayTracer::Deinitialize()
{
	if (Scene)
	{
		rtcReleaseScene(Scene);
		Scene = nullptr;
	}
	if (EmbreeDevice)
	{
		rtcReleaseDevice(EmbreeDevice);
		EmbreeDevice = nullptr;
	}
	static_geom.ClearAll();
}
