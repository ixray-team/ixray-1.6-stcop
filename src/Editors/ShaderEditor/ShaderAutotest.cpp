#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"

#include "SHEngineTools.h"
#include "../xrECore/Editor/EditMesh.h"
#include <RedImage/RedImage.hpp>

namespace EditorAutotest
{
	static bool CheckLibrary()
	{
		STools->UpdateList(true);
		return STools->Current() && !STools->m_Items->GetItems().empty();
	}

	static bool SwitchLibraries()
	{
		if (STools->m_Tools.size() != aeMaxTools)
		{
			return false;
		}

		for (const auto& [Id, Tool] : STools->m_Tools)
		{
			STools->OnChangeEditor(Tool);
			if (STools->Current() != Tool || Tool->ID() != Id || !CheckLibrary())
			{
				return false;
			}
			const auto Count = STools->m_Items->GetItems().size();
			Msg("[EditorAutotest] %s items=%zu", Tool->ToolsName(), Count);
			if (!CheckLibrary() || Count != STools->m_Items->GetItems().size())
			{
				return false;
			}
		}
		return true;
	}

	// Compare a grid of interior samples against the actual mesh UVs, including mirrored faces.
	static bool CheckTexture(CEditableObject& Box, const RedImageTool::RedImage& Texture, const U32Vec& Model,
		const Fmatrix& Camera, float Width, float Height, u32 Size)
	{
		Fmatrix Inverse;
		Inverse.invert(Camera);
		u32 Matched = 0;
		for (u32 Y = 0; Y < 8; ++Y)
		{
			for (u32 X = 0; X < 8; ++X)
			{
				const u32 Column = 38 + X * 12, Row = 37 + Y * 12;
				Fvector Ray((float(Column) / Size - 0.5f) * Width, (float(Row + 1) / Size - 0.5f) * Height, 0.f);
				Inverse.transform_tiny(Ray);
				SRayPickInfo Hit;
				float Distance = flt_max;
				if (!Box.RayPick(Distance, Ray, Inverse.k, Fidentity, &Hit) || !Hit.e_mesh)
				{
					return false;
				}
				const Fvector2* UV[3];
				Hit.e_mesh->GetFaceTC(Hit.inf.id, UV);
				const auto& Face = Hit.inf;
				Fvector2 Point;
				Point.x = UV[0]->x * (1.f - Face.u - Face.v) + UV[1]->x * Face.u + UV[2]->x * Face.v;
				Point.y = UV[0]->y * (1.f - Face.u - Face.v) + UV[1]->y * Face.u + UV[2]->y * Face.v;
				const auto Expected = Texture.GetPixel((Point.x - floorf(Point.x)) * Texture.GetWidth(), (Point.y - floorf(Point.y)) * Texture.GetHeight());
				// Filtering and texel centers can shift a sharp color boundary by a few pixels.
				int Best = 3 * 255;
				for (u32 V = Row - 2; V <= Row + 2; ++V)
				{
					for (u32 U = Column - 2; U <= Column + 2; ++U)
					{
						const u32 Pixel = Model[V * Size + U];
						const int Delta = abs(int(color_get_R(Pixel)) - Expected.R8U) +
							abs(int(color_get_G(Pixel)) - Expected.G8U) + abs(int(color_get_B(Pixel)) - Expected.B8U);
						Best = std::min(Best, Delta);
					}
				}
				Matched += Best < 65;
			}
		}
		Msg("[ShaderCube] texture=%u/64", Matched);
		return Matched >= 56;
	}

	static bool PreviewCube()
	{
		auto* Engine = static_cast<CSHEngineTools*>(STools->m_Tools.at(aeEngine));
		STools->OnChangeEditor(Engine);
		STools->OnFrame();
		Engine->SetCurrentItem("default", false);
		if (!Engine->m_CurrentBlender)
		{
			return false;
		}
		const Fmatrix Projection = EDevice->mProject;
		const Fmatrix View = EDevice->mView;
		const Fmatrix Full = EDevice->mFullTransform;
		const u32 Background = EPrefs->scene_clear_color;
		const Flags32 Flags = psDeviceFlags;
		const auto Fill = EDevice->dwFillMode;
		xr_scope_exit Restore([&]()
		{
			Engine->SelectPreview(pvoNone);
			psDeviceFlags = Flags;
			EPrefs->scene_clear_color = Background;
			EDevice->dwFillMode = Fill;
			RCache.set_xform_view(View);
			RCache.set_xform_project(Projection);
			EDevice->mFullTransform = Full;
		});

		psDeviceFlags.zero();
		EPrefs->scene_clear_color = 0xff241039;
		EDevice->dwFillMode = D3DFILL_SOLID;
		// Finish any pending viewport resize before installing the offscreen camera.
		constexpr u32 Size = 160;
		U32Vec Empty, Model, Cleared;
		if (!EDevice->MakeScreenshot(Empty, Size, Size))
		{
			return false;
		}
		auto* Box = Engine->SelectPreview(pvoBox);
		if (!Box || Box->FirstSurface() == Box->LastSurface() || xr_strcmp((*Box->FirstSurface())->_ShaderName(), "default"))
		{
			return false;
		}
		string_path Path;
		FS.update_path(Path, "$game_textures$", "$shadertest.dds");
		RedImageTool::RedImage Texture;
		if (!Texture.LoadFromFile(Path))
		{
			return false;
		}
		Texture.Convert(RedImageTool::RedTexturePixelFormat::R8G8B8A8);
		Fvector Center, Extents;
		const Fbox Local = Box->GetBox();
		Local.get_CD(Center, Extents);
		Msg("[ShaderCube] center=%f,%f,%f extents=%f,%f,%f", Center.x, Center.y, Center.z, Extents.x, Extents.y, Extents.z);
		const float Radius = Extents.magnitude();
		if (std::min({Extents.x, Extents.y, Extents.z}) <= EPS)
		{
			return false;
		}
		RedImageTool::RedImage Sheet(Size * 3, Size * 2);
		bool Passed = true;
		for (u32 Side = 0; Side < 6; ++Side)
		{
			Fvector Direction(0.f, 0.f, 0.f), Eye;
			Direction[Side / 2] = Side % 2 ? -1.f : 1.f;
			Eye.mad(Center, Direction, -2.f * Radius);
			Fmatrix Camera, Ortho;
			Camera.build_camera_dir(Eye, Direction, Direction.y ? Fvector(0, 0, 1) : Fvector(0, 1, 0));
			Fbox Bounds = Local;
			Bounds.xform(Camera);
			const float Width = 1.5f * (Bounds.max.x - Bounds.min.x);
			const float Height = 1.5f * (Bounds.max.y - Bounds.min.y);
			Ortho.build_projection_ortho(Width, Height, 0.01f, 4.f * Radius);
			RCache.set_xform_project(Ortho);
			RCache.set_xform_view(Camera);
			EDevice->mFullTransform.mul(Ortho, Camera);
			Engine->SelectPreview(pvoNone);
			if (!EDevice->MakeScreenshot(Empty, Size, Size))
			{
				return false;
			}
			Box = Engine->SelectPreview(pvoBox);
			if (!Box || !EDevice->MakeScreenshot(Model, Size, Size))
			{
				return false;
			}
			Passed &= CheckTexture(*Box, Texture, Model, Camera, Width, Height, Size);
			u32 Inside = 0, Outside = 0;
			for (u32 Y = 0; Y < Size; ++Y)
			{
				for (u32 X = 0; X < Size; ++X)
				{
					const u32 Index = Y * Size + X;
					const u32 Pixel = Model[Index];
					Sheet.SetPixel(RedImageTool::RedColor(color_get_R(Pixel) / 255.f, color_get_G(Pixel) / 255.f, color_get_B(Pixel) / 255.f, 1.f),
						X + Size * (Side % 3), Size - 1 - Y + Size * (Side / 3));
					if ((Pixel ^ Empty[Index]) & 0xffffff)
					{
						const u32 Edge = std::min({X, Y, Size - 1 - X, Size - 1 - Y});
						Inside += Edge >= 32;
						Outside += Edge < 20;
					}
				}
			}
			Msg("[ShaderCube] side=%u inside=%u outside=%u", Side, Inside, Outside);
			Passed &= Inside > 8700 && Outside == 0;
		}
		Sheet.SaveToPng("cube.png");
		// A stale material can leave the last valid image on the cube.
		Engine->SetCurrentItem(nullptr, false);
		U32Vec Fallback;
		if (!EDevice->MakeScreenshot(Fallback, Size, Size) || Fallback == Model)
		{
			return false;
		}
		Engine->SetCurrentItem("default", false);
		U32Vec Restored;
		return Passed && EDevice->MakeScreenshot(Restored, Size, Size) && Restored == Model &&
			!Engine->SelectPreview(pvoNone) &&
			EDevice->MakeScreenshot(Cleared, Size, Size) && Empty == Cleared;
	}

	bool Run(Mode Tests)
	{
		return Check("Shader.Library", CheckLibrary) && Check("Shader.PreviewCube", PreviewCube) && (Tests == Mode::Smoke || Check("Shader.SwitchLibraries", SwitchLibraries));
	}
}
