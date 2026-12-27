#include "stdafx.h"
#include "../../Layers/xrRender/ResourceManager.h"
#include "../../Layers/xrRender/Blender_BmmD.h"
#include "../xrECore/Editor/EditorAutotest.h"

#include "../xrECore/Editor/EditorStress.h"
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

	static bool CheckTerrain(CSurface& Surface, const CBlender_BmmD& Material)
	{
		auto Shader = Surface._Shader();
		if (!Shader || !Shader->E[0] || Shader->E[0]->passes.empty())
		{
			return false;
		}

		const auto& Pass = Shader->E[0]->passes[0];
		const bool HasDetail = Material.oT2_Name[0] && xr_strcmp(Material.oT2_Name, "$null");
		if (!Pass->T || Pass->T->size() != (HasDetail ? 2 : 1))
		{
			return false;
		}

		const auto& Base = (*Pass->T)[0];
		if (Base.first != 0 || !Base.second || xr_stricmp(*Base.second->cName, "$shadertest") ||
			xr_stricmp(*Base.second->cName, Surface._Texture()))
		{
			return false;
		}
		if (!HasDetail)
		{
			return true;
		}

		const auto& Detail = (*Pass->T)[1];
		const char* Expected = strstr(Material.oT2_Name, "$base") == Material.oT2_Name ? Surface._Texture() : Material.oT2_Name;
		if (Detail.first != 1 || !Detail.second || xr_stricmp(*Detail.second->cName, Expected) ||
			!FS.exist(_game_textures_, (xr_string(Expected) + ".dds").c_str()))
		{
			return false;
		}

		const auto& Transform = Pass->M;
		if (!xr_strcmp(Material.oT2_xform, "$null"))
		{
			return !Transform || Transform->size() < 2 || !(*Transform)[1];
		}
		if (!Transform || Transform->size() < 2 || !(*Transform)[1])
		{
			return false;
		}
		const auto& Matrix = (*Transform)[1];
		if (Matrix->dwMode == CMatrix::modeTCM && Matrix->tcm == CMatrix::tcmScale)
		{
			const float Time = EDevice->fTimeGlobal;
			if (!fsimilar(Matrix->xform._11, Matrix->scaleU.Calculate(Time)) ||
				!fsimilar(Matrix->xform._22, Matrix->scaleV.Calculate(Time)))
			{
				Msg("[ShaderTerrain] Wrong detail scale %s (%f, %f)", Material.oT2_xform, Matrix->xform._11, Matrix->xform._22);
				return false;
			}
		}
		return !xr_strcmp(*Matrix->cName, Material.oT2_xform);
	}

	static bool CheckMaterialFrame(CEditableObject& Box, IBlender& Material, const U32Vec& Empty, const U32Vec& Model,
		u32 Size, U32Vec& Frame)
	{
		const auto Type = Material.getDescription().CLS;
		const char* Name = Material.getName();
		if (!EDevice->MakeScreenshot(Frame, Size, Size) || Frame.size() != Empty.size())
		{
			return false;
		}
		for (auto It = Box.FirstSurface(); It != Box.LastSurface(); ++It)
		{
			if (xr_strcmp((*It)->_ShaderName(), Name) || (Type == B_BmmD && !CheckTerrain(**It, static_cast<CBlender_BmmD&>(Material))))
			{
				Msg("[ShaderMaterials] Invalid surface or terrain bindings for %s", Name);
				return false;
			}
		}

		u32 Visible = 0, Outside = 0, Changed = 0;
		xr_hash_set<u32> Colors;
		for (u32 Y = 0; Y < Size; ++Y)
		{
			for (u32 X = 0; X < Size; ++X)
			{
				const u32 Index = Y * Size + X;
				const u32 Pixel = Frame[Index] & 0xffffff;
				if (Pixel == (Empty[Index] & 0xffffff))
				{
					continue;
				}
				const u32 Edge = std::min({ X, Y, Size - X - 1, Size - Y - 1 });
				Outside += Edge < 20;
				if (Edge >= 32)
				{
					++Visible;
					Changed += Pixel != (Model[Index] & 0xffffff);
					Colors.insert(Pixel);
					if (Type == B_SCREEN_GRAY && (color_get_R(Pixel) != color_get_G(Pixel) || color_get_R(Pixel) != color_get_B(Pixel)))
					{
						return false;
					}
				}
			}
		}
		// Wire, selection and some screen passes intentionally use flat color.
		const bool Solid = Type == B_EDITOR_WIRE || Type == B_EDITOR_SEL || Type == B_SCREEN_SET;
		const bool Distinct = Type == B_PARTICLE || Type == B_SHADOW_WORLD;
		if (Visible < 256 || Outside || (!Solid && Colors.size() < 32) || (Distinct && Changed < 256))
		{
			Msg("[ShaderMaterials] %s visible=%u outside=%u colors=%zu changed=%u", Name, Visible, Outside, Colors.size(), Changed);
			return false;
		}
		return true;
	}

	static bool CheckMaterials(CSHEngineTools& Engine, CEditableObject& Box, const U32Vec& Empty, const U32Vec& Model, u32 Size)
	{
		xr_scope_exit Restore([&]() { Engine.SetCurrentItem("default", false); });
		const auto& Items = STools->m_Items->GetItems();
		xr_set<CLASS_ID> Types;
		U32Vec Frame;
		u32 Terrain = 0;
		for (auto* Item : Items)
		{
			const char* Name = Item->Key();
			Engine.SetCurrentItem(Name, false);
			auto* Material = Engine.m_CurrentBlender;
			if (!Material || xr_strcmp(Material->getName(), Name) || !CheckMaterialFrame(Box, *Material, Empty, Model, Size, Frame))
			{
				Msg("[ShaderMaterials] Failed library item %s", Name);
				return false;
			}
			const auto Type = Material->getDescription().CLS;
			Types.insert(Type);
			Terrain += Type == B_BmmD;
		}

		Engine.SetCurrentItem("default", false);
		if (!EDevice->MakeScreenshot(Frame, Size, Size) || Frame != Model)
		{
			Msg("[ShaderMaterials] Failed to restore default on the same cube");
			return false;
		}

		// Exercise palette classes absent from shaders.xr without changing the editable library.
		TemplateVec Palette;
		IBlender::CreatePalette(Palette);
		xr_scope_exit Cleanup([&]()
		{
			for (auto*& Material : Palette)
			{
				xr_delete(Material);
			}
		});
		auto& Resources = EDevice->Resources->_GetBlenders();
		u32 Extra = 0;
		for (auto* Material : Palette)
		{
			const auto Type = Material->getDescription().CLS;
			if (Types.contains(Type))
			{
				continue;
			}
			string64 Name;
			xr_sprintf(Name, "autotest_%llu", static_cast<unsigned long long>(Type));
			Material->getDescription().Setup(Name);
			if (!Resources.emplace(Name, Material).second)
			{
				return false;
			}
			auto* Previous = Engine.m_CurrentBlender;
			xr_scope_exit Remove([&]()
			{
				Engine.SelectPreview(pvoNone);
				Engine.m_CurrentBlender = Previous;
				Resources.erase(Name);
			});
			Engine.m_CurrentBlender = Material;
			auto* Preview = Engine.SelectPreview(pvoBox);
			if (!Preview || !CheckMaterialFrame(*Preview, *Material, Empty, Model, Size, Frame))
			{
				Msg("[ShaderMaterials] Failed palette template %s", Material->getComment());
				return false;
			}
			++Extra;
		}
		Msg("[ShaderMaterials] items=%zu terrain=%u libraryTypes=%zu extraTypes=%u palette=%zu", Items.size(), Terrain, Types.size(), Extra, Palette.size());
		return !Items.empty() && !Palette.empty() && Engine.SelectPreview(pvoBox);
	}

	// At full-cube distance high TCM scales can reduce different maps to the
	// same mip color. Sample the yellow/white boundary on the +Z face up close.
	static bool CheckTerrainDetail(CSHEngineTools& Engine, const Fbox& Box)
	{
		constexpr u32 Width = 512, Height = 256;
		const Fvector Span = Fvector().sub(Box.max, Box.min);
		const Fvector Eye(Box.min.x + 0.058f * Span.x, Box.min.y + 0.079f * Span.y, Box.max.z + 1.f);
		Fmatrix Camera, Ortho;
		Camera.build_camera_dir(Eye, Fvector(0, 0, -1), Fvector(0, 1, 0));
		Ortho.build_projection_ortho(0.012f * Span.x, 0.006f * Span.y, 0.01f, 2.f);

		xr_scope_exit Restore([&]() { Engine.SetCurrentItem("default", false); });
		RedImageTool::RedImage Sheet(Width * 2, Height * 2);
		U32Vec Reference, Grass;
		u32 Tile = 0;
		for (const char* Name : { "default", "levels\\bar_asphalt", "levels\\zaton_grass", "levels\\zaton_sand" })
		{
			Engine.SetCurrentItem(Name, false);
			if (!Engine.m_CurrentBlender)
			{
				continue;
			}
			RCache.set_xform_project(Ortho);
			RCache.set_xform_view(Camera);
			EDevice->mFullTransform.mul(Ortho, Camera);
			U32Vec Frame;
			if (!EDevice->MakeScreenshot(Frame, Width, Height))
			{
				return false;
			}
			u32 Changed = 0, Different = 0, Edges = 0;
			for (u32 I = 0; I < Frame.size(); ++I)
			{
				const u32 Pixel = Frame[I];
				Sheet.SetPixel(RedImageTool::RedColor(color_get_R(Pixel) / 255.f, color_get_G(Pixel) / 255.f, color_get_B(Pixel) / 255.f, 1.f),
					I % Width + Width * (Tile % 2), Height - 1 - I / Width + Height * (Tile / 2));
				// A flat tint can differ from both references even when UV scaling failed.
				if (I % Width >= 2 && I / Width < Height / 4)
				{
					const u32 Left = Frame[I - 2];
					const int Delta = std::abs(int(color_get_R(Pixel)) - int(color_get_R(Left))) +
						std::abs(int(color_get_G(Pixel)) - int(color_get_G(Left))) +
						std::abs(int(color_get_B(Pixel)) - int(color_get_B(Left)));
					Edges += Delta > 3;
				}
				Changed += !Reference.empty() && ((Pixel ^ Reference[I]) & 0xffffff);
				Different += !Grass.empty() && ((Pixel ^ Grass[I]) & 0xffffff);
			}
			Msg("[ShaderTerrain] tile=%u %s changed=%u differentFromGrass=%u edges=%u", Tile, Name, Changed, Different, Edges);
			if ((!Reference.empty() && (Changed < Frame.size() / 20 || Edges < Width)) || (!Grass.empty() && Different < Frame.size() / 20))
			{
				return false;
			}
			if (Tile == 0)
			{
				Reference = std::move(Frame);
			}
			else if (!xr_strcmp(Name, "levels\\zaton_grass"))
			{
				Grass = std::move(Frame);
			}
			++Tile;
		}
		if (Tile == 4)
		{
			Sheet.SaveToPng("terrain.png");
		}
		return true;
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
		// Hold a second reference so releasing the preview cannot discard the cached object.
		auto* Cached = Lib.CreateEditObject("editor\\ShaderTest_Box");
		if (!Cached || Cached->FirstSurface() == Cached->LastSurface())
		{
			Lib.RemoveEditObject(Cached);
			return false;
		}
		xr_scope_exit Release([&]() { Lib.RemoveEditObject(Cached); });
		const shared_str Original((*Cached->FirstSurface())->_ShaderName());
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
		if (!CheckMaterials(*Engine, *Box, Empty, Model, Size))
		{
			return false;
		}
		U32Vec Restored;
		return Passed && EDevice->MakeScreenshot(Restored, Size, Size) && Restored == Model &&
			CheckTerrainDetail(*Engine, Local) &&
			!Engine->SelectPreview(pvoNone) && !(*Cached->FirstSurface())->IsShaderPreview() &&
			!xr_strcmp((*Cached->FirstSurface())->_ShaderName(), *Original) &&
			EDevice->MakeScreenshot(Cleared, Size, Size) && Empty == Cleared;
	}

	static bool Dispatch(u32 Id, const char* Name)
	{
		if (!ExecCommand(Id, 0, Id == COMMAND_LOAD ? 1 : 0) || ELog.BatchError)
		{
			return false;
		}
		static bool Reported[COMMAND_UPDATE_LIST + 1] = {};
		if (Id < std::size(Reported) && !Reported[Id])
		{
			Reported[Id] = true;
			Msg("[EditorAutotest] COMMAND %s", Name);
		}
		return true;
	}

#define SHADER_COMMAND(Id) Dispatch(Id, #Id)

	static xr_vector<xr_string> ItemNames()
	{
		xr_vector<xr_string> Names;
		for (auto* Item : STools->m_Items->GetItems())
		{
			Names.emplace_back(Item->Key());
		}
		std::sort(Names.begin(), Names.end());
		return Names;
	}

	static bool ResetCamera()
	{
		auto& Camera = UI->CurrentView().m_Camera;
		Camera.ViewReset();
		return SHADER_COMMAND(COMMAND_CLEAR) && Camera.GetPosition().similar(Fvector(0.f, 3.f, -10.f)) &&
			Camera.GetHPB().similar(Fvector(0.f, 0.f, 0.f));
	}

	static bool Commands()
	{
		if (!ResetCamera())
		{
			return false;
		}
		xr_map<EToolsID, xr_vector<xr_string>> Expected;
		for (const auto& [Id, Tool] : STools->m_Tools)
		{
			STools->OnChangeEditor(Tool);
			if (!CheckLibrary())
			{
				return false;
			}
			Expected[Id] = ItemNames();
		}
		// The runner copies libraries into a disposable SDK before enabling writes.
		if (strstr(Core.Params, "-shader_test_save") && (!SHADER_COMMAND(COMMAND_SAVE) || !SHADER_COMMAND(COMMAND_SAVE_BACKUP)))
		{
			return false;
		}
		for (const char* Name : {"shaders.xr", "shaders_xrlc.xr", "gamemtl.xr", "senvironment.xr"})
		{
			auto File = FS.rg_open(_game_data_, Name);
			if (!File || !File->length())
			{
				return false;
			}
		}
		for (const auto& [Id, Tool] : STools->m_Tools)
		{
			STools->OnChangeEditor(Tool);
			Msg("[ShaderTest] Reload %s", Tool->ToolsName());
			STools->m_Items->ClearList();
			if (!SHADER_COMMAND(COMMAND_LOAD) || Expected.at(Id) != ItemNames())
			{
				return false;
			}
			STools->m_Items->ClearList();
			if (!SHADER_COMMAND(COMMAND_UPDATE_LIST))
			{
				return false;
			}
			STools->OnFrame();
			if (Expected.at(Id) != ItemNames())
			{
				return false;
			}
		}
		return !ELog.BatchError;
	}

	static bool Preview(EPreviewObj Type)
	{
		auto* Engine = static_cast<CSHEngineTools*>(STools->m_Tools.at(aeEngine));
		if (STools->Current() != Engine)
		{
			STools->OnChangeEditor(Engine);
		}
		Engine->SetCurrentItem("default", false);
		auto* Object = Engine->SelectPreview(Type);
		return Engine->m_CurrentBlender && Object && !Object->Meshes().empty() && !Engine->SelectPreview(pvoNone);
	}

	static bool Monkey()
	{
		const u32 Seed = Option("-shader_seed ", 184729);
		const u32 Steps = Option("-shader_steps ", 250);
		if (!Seed || !Steps || Steps > 1000000 || STools->m_Tools.size() != aeMaxTools)
		{
			return false;
		}
		Msg("[EditorAutotest] MONKEY seed=%u steps=%u", Seed, Steps);
		CRandom Generator(Seed);
		constexpr EPreviewObj Models[] = {pvoPlane, pvoBox, pvoSphere, pvoTeapot};
		for (u32 Step = 0; Step < Steps; ++Step)
		{
			const int Action = Generator.randI(5);
			const int Value = Generator.randI();
			Msg("[ShaderMonkey] step=%u action=%d value=%d", Step, Action, Value);
			switch (Action)
			{
			case 0:
				STools->OnChangeEditor(STools->m_Tools.at(EToolsID(Value % aeMaxTools)));
				break;
			case 1:
				if (!Preview(Models[Value % std::size(Models)]))
				{
					return false;
				}
				break;
			case 2:
				if (!ResetCamera())
				{
					return false;
				}
				break;
			case 3:
				if (!SHADER_COMMAND(COMMAND_UPDATE_LIST))
				{
					return false;
				}
				break;
			case 4:
			{
				const auto& Items = STools->m_Items->GetItems();
				if (Items.empty())
				{
					return false;
				}
				const xr_string Key = Items[Value % Items.size()]->Key();
				STools->m_Items->SelectItem(Key.c_str());
				if (STools->Current()->ViewGetCurrentItem(false) != Key)
				{
					return false;
				}
				break;
			}
			}
			STools->OnFrame();
			if (STools->m_Items->GetItems().empty() || ELog.BatchError)
			{
				return false;
			}
		}
		return true;
	}

	static bool MemoryCycle()
	{
		for (const auto& [Id, Tool] : STools->m_Tools)
		{
			STools->OnChangeEditor(Tool);
			STools->OnFrame();
			if (STools->Current() != Tool || STools->m_Items->GetItems().empty())
			{
				return false;
			}
		}
		return Preview(pvoBox) && !ELog.BatchError;
	}

	static bool MemoryGrowth()
	{
		return MeasureGrowth("Shader", Option("-shader_cycles ", 24), Option("-shader_budget ", 16), MemoryCycle);
	}

	bool Run(Mode Tests)
	{
		if (!Check("Shader.Library", CheckLibrary) || !Check("Shader.PreviewCube", PreviewCube))
		{
			return false;
		}
		if (Tests == Mode::Smoke)
		{
			return true;
		}
		if (!strstr(Core.Params, "-shader_monkey") && (!Check("Shader.SwitchLibraries", SwitchLibraries) || !Check("Shader.Commands", Commands) ||
			!Check("Shader.ReloadedCube", PreviewCube)))
		{
			return false;
		}
		return Check("Shader.Monkey", Monkey) && Check("Shader.Memory", MemoryGrowth);
	}
}
