#include "stdafx.h"

#include "ImageManager.h"
#include "EditObject.h"
#include "EditMesh.h"
#include "ui_main.h"
#include "../xrEngine/xrHemisphere.h"

namespace
{
	struct LodFace
	{
		const SSimpleImage* Image = nullptr;
		const Fvector2* UV[3]{};

		u32 Alpha(const CDB::RESULT& Hit) const
		{
			const float W = 1.f - Hit.u - Hit.v;
			const float U = UV[0]->x * W + UV[1]->x * Hit.u + UV[2]->x * Hit.v;
			const float V = UV[0]->y * W + UV[1]->y * Hit.u + UV[2]->y * Hit.v;
			auto Wrap = [](float Value, int Size)
			{
				const int Coord = iFloor(Value * Size + .5f) % Size;
				return Coord < 0 ? Coord + Size : Coord;
			};
			return color_get_A(Image->layers.back()[Wrap(V, Image->h) * Image->w + Wrap(U, Image->w)]);
		}
	};

	struct LodScene
	{
		CDB::MODEL Model;
		xr_vector<LodFace> Faces;
	};

	// One immutable acceleration structure per object. Skip collision-only surfaces.
	bool PrepareLodScene(CEditableObject& Object, LodScene& Scene)
	{
		CDB::Collector Geometry;
		for (auto* Mesh : Object.Meshes())
		{
			for (const auto& [Surface, Faces] : Mesh->m_SurfFaces)
			{
				const auto* Shader = EDevice->ShaderXRLC.Get(Surface->_ShaderXRLCName());
				if (!Shader || !Shader->flags.bRendering)
				{
					continue;
				}
				if (!Surface->m_ImageData)
				{
					Surface->CreateImageData();
				}
				const auto* Image = Surface->m_ImageData;
				if (!Image || Image->layers.empty() || Image->layers.back().empty() || !Image->w || !Image->h ||
					Image->layers.back().size() < size_t(Image->w) * Image->h)
				{
					Msg("! LOD: missing or invalid texture '%s' for '%s'", Surface->_Texture(), Object.GetName());
					Surface->RemoveImageData();
					return false;
				}
				for (int Index : Faces)
				{
					const auto& Vertices = Mesh->m_Faces[Index].pv;
					const auto& A = Mesh->m_Vertices[Vertices[0].pindex];
					const auto& B = Mesh->m_Vertices[Vertices[1].pindex];
					const auto& C = Mesh->m_Vertices[Vertices[2].pindex];
					LodFace Face;
					Face.Image = Image;
					Mesh->GetFaceTC(Index, Face.UV);
					Geometry.add_face_D(A, B, C, u32(Scene.Faces.size()));
					Scene.Faces.push_back(Face);
					if (Surface->m_Flags.is(CSurface::sf2Sided))
					{
						// Reverse UVs together with the triangle so leaf cutouts match on both sides.
						std::swap(Face.UV[0], Face.UV[2]);
						Geometry.add_face_D(C, B, A, u32(Scene.Faces.size()));
						Scene.Faces.push_back(Face);
					}
				}
			}
		}
		if (Geometry.getTS() < 2)
		{
			return false;
		}
		Scene.Model.build(Geometry.getV(), Geometry.getVS(), Geometry.getT(), Geometry.getTS(), nullptr, nullptr, nullptr, false, false);
		return true;
	}

	struct LodHit
	{
		float Range;
		float Alpha;
		Fvector Normal;
	};

	struct LodRays
	{
		CDB::COLLIDER Collider;
		xr_vector<LodHit> Hits;
		xr_vector<Fvector4> Points;

		void Sample(const LodScene& Scene, const Fvector& Start, const Fvector& Direction, float Distance, Fvector& Total)
		{
			Hits.clear();
			Collider.ray_query(&Scene.Model, Start, Direction, Distance);
			for (const auto& Hit : Collider.r_vec())
			{
				const u32 Alpha = Scene.Faces[Hit.dummy].Alpha(Hit);
				if (Alpha)
				{
					auto& SampleHit = Hits.emplace_back();
					SampleHit.Range = Hit.range;
					SampleHit.Alpha = float(Alpha) / 255.f;
					SampleHit.Normal.mknormal(Hit.verts[0], Hit.verts[1], Hit.verts[2]);
				}
			}
			std::sort(Hits.begin(), Hits.end(), [](const LodHit& A, const LodHit& B) { return A.Range < B.Range; });

			Fvector Normal = {0, 0, 0};
			for (auto It = Hits.rbegin(); It != Hits.rend(); ++It)
			{
				// An opaque point overwrites all previous terms in the back-to-front lighting blend.
				if (It->Alpha == 1.f)
				{
					Points.clear();
				}
				Fvector Point;
				Point.mad(Start, Direction, It->Range - EPS_L);
				Points.emplace_back().set(Point.x, Point.y, Point.z, It->Alpha);
				Normal.mul(1.f - It->Alpha);
				Normal.mad(It->Normal, It->Alpha);
			}
			const float Length = Normal.magnitude();
			if (!fis_zero(Length, EPS))
			{
				Total.add(Normal.div(Length));
			}
		}

		float Transmission(const LodScene& Scene, const Fvector& Start, const Fvector& Direction, float Distance)
		{
			float Result = 1.f;
			Collider.ray_query(&Scene.Model, Start, Direction, Distance);
			for (const auto& Hit : Collider.r_vec())
			{
				Result *= 1.f - float(Scene.Faces[Hit.dummy].Alpha(Hit)) / 255.f;
				if (fis_zero(Result, EPS_L))
				{
					return Result;
				}
			}
			return Result;
		}

		u8 Hemisphere(const LodScene& Scene, const FvectorVec& Lights, float Radius)
		{
			float Result = 0.f;
			for (const auto& Point : Points)
			{
				float Average = 0.f;
				for (const Fvector& Direction : Lights)
				{
					Fvector Start;
					Start.mad(Fvector().set(Point.x, Point.y, Point.z), Direction, -Radius);
					Average += Transmission(Scene, Start, Direction, Radius);
				}
				Result = Result * (1.f - Point.w) + (Average / Lights.size()) * Point.w;
			}
			return u8(iFloor(Result * 255.f));
		}
	};

	void AddLight(float X, float Y, float Z, float, LPVOID Data)
	{
		static_cast<FvectorVec*>(Data)->emplace_back().set(X, Y, Z);
	}

	constexpr u32 Samples = 8;
	constexpr u32 Size = LOD_IMAGE_SIZE;
	constexpr u32 Pitch = Size * LOD_SAMPLE_COUNT;

	// Average coverage over the entire footprint, but never mix transparent black into RGB.
	u32 FilterPixel(const u32* Source)
	{
		u32 Red = 0, Green = 0, Blue = 0, Alpha = 0;
		for (u32 Y = 0; Y < Samples; ++Y)
		{
			for (u32 X = 0; X < Samples; ++X)
			{
				const u32 Pixel = Source[Y * Size * Samples + X];
				const u32 A = color_get_A(Pixel);
				Alpha += A;
				Red += color_get_R(Pixel) * A;
				Green += color_get_G(Pixel) * A;
				Blue += color_get_B(Pixel) * A;
			}
		}
		if (!Alpha)
		{
			return 0;
		}
		constexpr u32 Count = Samples * Samples;
		return color_rgba((Red + Alpha / 2) / Alpha, (Green + Alpha / 2) / Alpha, (Blue + Alpha / 2) / Alpha, (Alpha + Count / 2) / Count);
	}

	bool CaptureLod(const Fbox& Box, U32Vec& Pixels)
	{
		const Fmatrix Projection = EDevice->mProject;
		const Fmatrix View = EDevice->mView;
		const Fmatrix Full = EDevice->mFullTransform;
		const Flags32 Flags = psDeviceFlags;
		const auto FillMode = EDevice->dwFillMode;
		const auto ShadeMode = EDevice->dwShadeMode;
		const u32 ClearColor = EPrefs->scene_clear_color;
		xr_scope_exit Restore([&]()
		{
			EDevice->dwFillMode = FillMode;
			EDevice->dwShadeMode = ShadeMode;
			psDeviceFlags = Flags;
			EPrefs->scene_clear_color = ClearColor;
			RCache.set_xform_view(View);
			RCache.set_xform_project(Projection);
			EDevice->mFullTransform = Full;
		});
		EPrefs->scene_clear_color = 0;
		psDeviceFlags.zero();
		psDeviceFlags.set(rsFilterLinear, true);
		EDevice->dwFillMode = D3DFILL_SOLID;
		EDevice->dwShadeMode = D3DSHADE_GOURAUD;

		Fvector Center, Extents;
		Box.get_CD(Center, Extents);
		const float Width = 2.f * std::max(Extents.x, Extents.z);
		U32Vec Source;
		Pixels.resize(Pitch * Size);
		for (u32 Frame = 0; Frame < LOD_SAMPLE_COUNT; ++Frame)
		{
			Fmatrix Camera, Ortho;
			Fvector Direction;
			Direction.setHP(Frame * (PI_MUL_2 / LOD_SAMPLE_COUNT), 0);
			Camera.build_camera_dir(Center, Direction, Fvector().set(0.f, 1.f, 0.f));
			Fbox Bounds = Box;
			Bounds.xform(Camera);
			Ortho.build_projection_ortho(Width, Bounds.max.y - Bounds.min.y, Bounds.min.z, Bounds.max.z);
			RCache.set_xform_project(Ortho);
			RCache.set_xform_view(Camera);
			EDevice->mFullTransform.mul(Ortho, Camera);
			if (!EDevice->MakeScreenshot(Source, Size * Samples, Size * Samples))
			{
				return false;
			}
			for (u32 Y = 0; Y < Size; ++Y)
			{
				for (u32 X = 0; X < Size; ++X)
				{
					const u32 Offset = (Y * Size * Samples + X) * Samples;
					Pixels[(Size - 1 - Y) * Pitch + Frame * Size + X] = FilterPixel(Source.data() + Offset);
				}
			}
		}
		return true;
	}
}

void CImageManager::CreateLODTexture(CEditableObject* Object, U32Vec& Pixels, U32Vec& Normals, u32 Width, u32 Height, int Frames, int Quality)
{
	Pixels.clear();
	Normals.clear();
	if (Width != Size || Height != Size || Frames != LOD_SAMPLE_COUNT || Quality < 1)
	{
		Msg("! LOD: invalid parameters for '%s'", Object->GetName());
		return;
	}

	CTimer Timer;
	Timer.Start();
	auto* Progress = UI->ProgressStart(LOD_SAMPLE_COUNT, Object->GetName());
	xr_scope_exit Finish([&]() { UI->ProgressEnd(Progress); });
	LodScene Scene;
	const Fbox Box = Object->GetBox();
	if (!PrepareLodScene(*Object, Scene) || !CaptureLod(Box, Pixels))
	{
		Msg("! LOD: capture failed for '%s'", Object->GetName());
		Pixels.clear();
		return;
	}
	const float CaptureTime = Timer.GetElapsed_sec();
	Timer.Start();
	Normals.resize(Pitch * Size);
	U32Vec Lighting(Pitch * Size, 0);
	FvectorVec Lights;
	xrHemisphereBuild(1, 2.f, AddLight, &Lights);
	Fvector Center, Extents;
	Box.get_CD(Center, Extents);
	const float StepX = 2.f * std::max(Extents.x, Extents.z) / Size;
	const float StepY = 2.f * Extents.y / Size;
	const float Radius = Box.getradius();
	const int Limit = Quality / 2;

	for (u32 Frame = 0; Frame < LOD_SAMPLE_COUNT; ++Frame)
	{
		Fmatrix Transform, Inverse;
		Transform.setXYZ(0, Frame * (PI_MUL_2 / LOD_SAMPLE_COUNT), 0);
		Transform.translate_over(Center);
		Inverse.invert(Transform);

		// Each row owns its query results. GPU capture and editor state stay on the main thread.
		xr_parallel_for(0u, Size, [&](u32 Row)
		{
			LodRays Rays;
			Rays.Collider.ray_options(CDB::OPT_CULL);
			const float Y = (float(Row) + .5f - Size / 2.f) * StepY;
			for (u32 Column = 0; Column < Size; ++Column)
			{
				const u32 Index = (Size - 1 - Row) * Pitch + Size * Frame + Column;
				const u32 Alpha = color_get_A(Pixels[Index]);
				if (!Alpha)
				{
					continue;
				}
				const float X = (float(Column) + .5f - Size / 2.f) * StepX;
				Rays.Points.clear();
				Fvector Normal = {0, 0, 0};
				for (int V = -Limit; V <= Limit; ++V)
				{
					for (int U = -Limit; U <= Limit; ++U)
					{
						Fvector Start;
						Start.set(X + U * (StepX / Quality), Y + V * (StepY / Quality), 0);
						Transform.transform_tiny(Start);
						Start.mad(Transform.k, -Radius);
						Rays.Sample(Scene, Start, Transform.k, Radius * 2.f, Normal);
					}
				}
				Normal.normalize_safe();
				Inverse.transform_dir(Normal);
				Normal.mul(.5f).add(.5f).mul(255.f);
				Normals[Index] = color_rgba(iFloor(Normal.x), iFloor(Normal.y), iFloor(Normal.z), Alpha);
				const u8 Hemi = Rays.Hemisphere(Scene, Lights, Radius);
				Lighting[Index] = color_rgba(Hemi, Hemi, Hemi, Alpha);
			}
		});
		Progress->Inc();
	}

	const float RayTime = Timer.GetElapsed_sec();
	Timer.Start();
	ApplyBorders(Pixels, Pitch, Size);
	ApplyBorders(Normals, Pitch, Size);
	ApplyBorders(Lighting, Pitch, Size);
	for (u32 Index = 0; Index < Normals.size(); ++Index)
	{
		Normals[Index] = subst_alpha(Normals[Index], color_get_R(Lighting[Index]));
	}
	Msg("* LOD '%s': capture %.3fs, rays %.3fs, borders %.3fs", Object->GetName(), CaptureTime, RayTime, Timer.GetElapsed_sec());
}

void CImageManager::CreateLODTexture(CEditableObject* OBJECT, const char* tex_name, u32 tgt_w, u32 tgt_h, int samples, time_t age, int quality)
{
    U32Vec lod_pixels, nm_pixels;

    CreateLODTexture(OBJECT, lod_pixels, nm_pixels, tgt_w, tgt_h, samples, quality);

	if (lod_pixels.empty())
	{
		return;
	}

    string_path out_name, src_name;
    // save lod
    strcpy(src_name, tex_name);

    strcpy(src_name, EFS.ChangeFileExt(src_name, ".thm").c_str());
    FS.file_delete(_textures_, src_name);

    strcpy(src_name, EFS.ChangeFileExt(src_name, ".tga").c_str());
    FS.update_path(out_name, _textures_, src_name);
    DXTUtils::Converter::MakeTGA(tgt_w * samples, tgt_h, lod_pixels, out_name);
    FS.set_file_age(out_name, age);
    SynchronizeTexture(src_name, age);

    // save normal map
    xr_strconcat(src_name, tex_name, "_nm");
    strcpy(src_name, EFS.ChangeFileExt(src_name, ".thm").c_str());
    FS.file_delete(_textures_, src_name);

    strcpy(src_name, EFS.ChangeFileExt(src_name, ".tga").c_str());
    FS.update_path(out_name, _textures_, src_name);
    DXTUtils::Converter::MakeTGA(tgt_w * samples, tgt_h, nm_pixels, out_name);
    FS.set_file_age(out_name, age);
    SynchronizeTexture(src_name, age);
}
