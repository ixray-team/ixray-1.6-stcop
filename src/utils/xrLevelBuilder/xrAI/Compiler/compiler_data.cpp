#include "StdAfx.h"
#include "compiler.h"
#include "../../UI/CompilersUI.h"
#include "compiler_embree.h"
#include <bit>
#include <climits>
#include <cstring>

template <class T>
void transfer(const char* name, xr_vector<T>& dest, IReader& F, u32 chunk)
{
	IReader* O = F.open_chunk(chunk);
	u32 count = O ? (O->length() / sizeof(T)) : 0;
	clMsg("* %16s: %d", name, count);
	if (count)
	{
		dest.reserve(count);
		dest.insert(dest.begin(), (T*)O->pointer(), (T*)O->pointer() + count);
	}
	if (O)
	{
		O->close();
	}
}

namespace
{
struct Dxt1Block
{
	u16 Color0;
	u16 Color1;
	u32 Indices;
};
static_assert(sizeof(Dxt1Block) == 8);

enum class Dxt1Result
{
	OtherFormat,
	Loaded,
	Invalid
};

Dxt1Result LoadDxt1Alpha(const IReader& File, b_BuildTexture& Texture)
{
	// Inspect the DDS itself. Both opaque and cutout textures can be tagged DXT1.
	constexpr size_t HeaderSize = 128;	 // Magic plus DDS_HEADER
	constexpr size_t ExtensionSize = 20; // DDS_HEADER_DXT10
	if (File.length() < static_cast<intptr_t>(HeaderSize))
	{
		return Dxt1Result::Invalid;
	}

	const size_t Size = static_cast<size_t>(File.length());
	const auto* Data = static_cast<const u8*>(File.pointer());
	auto ReadU32 = [Data](size_t Offset)
	{
		u32 Value;
		std::memcpy(&Value, Data + Offset, sizeof(Value));
		return Value;
	};
	if (std::memcmp(Data, "DDS ", 4) != 0 || ReadU32(4) != 124 || ReadU32(76) != 32)
	{
		return Dxt1Result::Invalid;
	}

	size_t Offset = HeaderSize;
	if (std::memcmp(Data + 84, "DX10", 4) == 0)
	{
		if (Size < HeaderSize + ExtensionSize)
		{
			return Dxt1Result::Invalid;
		}
		const u32 Format = ReadU32(HeaderSize);
		// DXGI_FORMAT_BC1_TYPELESS, BC1_UNORM and BC1_UNORM_SRGB.
		if (Format < 70 || Format > 72)
		{
			return Dxt1Result::OtherFormat;
		}
		Offset += ExtensionSize;
	}
	else if (std::memcmp(Data + 84, "DXT1", 4) != 0)
	{
		return Dxt1Result::OtherFormat;
	}

	const size_t Width = ReadU32(16);
	const size_t Height = ReadU32(12);
	if (!Width || !Height || Width > INT_MAX || Height > INT_MAX || Width > SIZE_MAX / sizeof(u32) / Height)
	{
		return Dxt1Result::Invalid;
	}

	const size_t Columns = (Width + 3) / 4;
	const size_t Rows = (Height + 3) / 4;
	if (Columns * Rows > (Size - Offset) / sizeof(Dxt1Block))
	{
		return Dxt1Result::Invalid;
	}

	// Only the base mip is sampled by cover rays. Allocate the RGBA surface
	// lazily and populate just the alpha values consumed by the Embree filter.
	u32* Pixels = nullptr;
	size_t Transparent = 0;
	for (size_t Y = 0; Y < Height; Y += 4)
	{
		for (size_t X = 0; X < Width; X += 4)
		{
			Dxt1Block Block;
			std::memcpy(&Block, Data + Offset, sizeof(Block));
			Offset += sizeof(Block);
			if (Block.Color0 > Block.Color1)
			{
				continue;
			}

			// In three-color mode only selector 3 (binary 11) is transparent.
			u32 Mask = Block.Indices & (Block.Indices >> 1) & 0x55555555u;
			while (Mask)
			{
				const u32 Index = std::countr_zero(Mask) / 2;
				Mask &= Mask - 1;
				const size_t Column = X + Index % 4;
				const size_t Row = Y + Index / 4;
				if (Column >= Width || Row >= Height)
				{
					continue;
				}

				if (!Pixels)
				{
					Texture.pSurface.Create(Width, Height, 1, 1, RedImageTool::RedTexturePixelFormat::R8G8B8A8);
					Pixels = static_cast<u32*>(*Texture.pSurface);
					std::fill_n(Pixels, Width * Height, 0xff000000u);
				}
				Pixels[Row * Width + Column] = 0;
				++Transparent;
			}
		}
	}

	Texture.dwWidth = Texture.THM.width = static_cast<u32>(Width);
	Texture.dwHeight = Texture.THM.height = static_cast<u32>(Height);
	Texture.bHasAlpha = Transparent != 0;
	if (Texture.bHasAlpha)
	{
		clMsg("* AI cover DXT1: %s, %zu/%zu transparent texels", Texture.name, Transparent, Width * Height);
	}
	return Dxt1Result::Loaded;
}

bool LoadCoverTexture(b_BuildTexture& Texture)
{
	const bool Required = Texture.bHasAlpha || Texture.THM.flags.test(STextureParams::flImplicitLighted);
	string_path Name;
	xr_strconcat(Name, Texture.name, ".dds");
	auto File = FS.rg_open("$game_textures$", Name);
	if (!File)
	{
		return !Required;
	}

	const Dxt1Result Result = LoadDxt1Alpha(*File, Texture);
	if (Result == Dxt1Result::Loaded)
	{
		return true;
	}
	if (Result == Dxt1Result::Invalid)
	{
		clMsg("! Invalid DDS for AI covers: %s", Name);
		return !Required;
	}
	if (!Required)
	{
		return true;
	}

	clMsg("- loading: %s", Texture.name);
	if (!Texture.pSurface.LoadFromMemory(File->pointer(), File->length()))
	{
		return false;
	}

	Texture.pSurface.ClearMipLevels();
	Texture.pSurface.Convert(RedImageTool::RedTexturePixelFormat::R8G8B8A8);
	Texture.pSurface.SwapRB();
	const auto Width = static_cast<u32>(Texture.pSurface.GetWidth());
	const auto Height = static_cast<u32>(Texture.pSurface.GetHeight());
	if (Width != Texture.dwWidth || Height != Texture.dwHeight)
	{
		clMsg("! THM size mismatch for %s: %ux%u -> %ux%u", Texture.name, Texture.dwWidth, Texture.dwHeight, Width, Height);
		Texture.dwWidth = Texture.THM.width = Width;
		Texture.dwHeight = Texture.THM.height = Height;
	}
	return true;
}
} // namespace

void IComputeData::xrLoadData(const char* name, bool draft_mode, bool skipThm)
{
	string256 N;
	if (!draft_mode)
	{
		// shaders
		string_path N__;
		FS.update_path(N__, "$game_data$", "shaders_xrlc.xr");
		comp_data.g_shaders_xrlc = new Shader_xrLC_LIB();
		comp_data.g_shaders_xrlc->Load(N__);

		// Load level data
		{
			xr_strconcat(N__, name, "build.prj");
			auto Project = FS.rg_open(N__);
			CHECK_OR_EXIT(Project, "Cannot open build.prj for AI cover calculation");
			IReader* fs = &*Project;
			IReader* F;

			// Version
			u32 version;
			fs->r_chunk(EB_Version, &version);
			R_ASSERT(XRCL_CURRENT_VERSION >= 17);
			R_ASSERT(XRCL_CURRENT_VERSION <= 18);

			// Header
			b_params Params;
			fs->r_chunk(EB_Parameters, &Params);

			// Load level data
			transfer("materials", comp_data.g_materials, *fs, EB_Materials);
			transfer("shaders_xrlc", comp_data.g_shader_compile, *fs, EB_Shaders_Compile);

			// process textures
			bool is_thm_missing = false;
			bool is_dds_missing = false;

			Status("Processing textures...");
			{
				F = fs->open_chunk(EB_Textures);
				u32 tex_count = F->length() / sizeof(b_texture_real);
				comp_data.g_textures.reserve(tex_count);
				for (u32 t = 0; t < tex_count; t++)
				{
					Progress(float(t) / float(tex_count));

					b_texture_real TEX;
					F->r(&TEX, sizeof(TEX));
					b_BuildTexture& BT = comp_data.g_textures.emplace_back();
					xr_strcpy(BT.name, TEX.name);

					// load thumbnail
					string128& N_ = BT.name;
					LPSTR extension = strext(N_);

					if (extension)
					{
						*extension = 0;
					}

					xr_strlwr(N_);

					if (0 == xr_strcmp(N_, "level_lods"))
					{
						// HACK for merged lod textures
						BT.dwWidth = 1024;
						BT.dwHeight = 1024;
						BT.bHasAlpha = true;
					}
					else
					{
						string_path th_name;
						xr_strconcat(th_name, N_, ".thm");
						auto THM = FS.rg_open("$game_textures$", th_name);
						if (!THM || !THM->find_chunk(THM_CHUNK_VERSION) || THM->find_chunk(THM_CHUNK_TEXTUREPARAM) < 32 || THM->elapsed() < 32)
						{
							BT.dwWidth = 1024;
							BT.dwHeight = 1024;
							BT.bHasAlpha = false;
							clMsg("! Missing or invalid THM: %s", th_name);
							is_thm_missing = true;
						}
						else
						{
							BT.THM.fmt = static_cast<STextureParams::ETFormat>(THM->r_u32());
							BT.THM.flags.assign(THM->r_u32());
							THM->advance(4 * sizeof(u32)); // Border, fade color, fade amount and mip filter.
							BT.dwWidth = BT.THM.width = THM->r_u32();
							BT.dwHeight = BT.THM.height = THM->r_u32();
							BT.bHasAlpha = BT.THM.HasAlphaChannel();
						}

						// A missing or stale thumbnail must not hide a DXT1 cutout.
						if (std::strncmp(N_, "lod\\", 4) != 0 && !LoadCoverTexture(BT))
						{
							clMsg("! Cannot load DDS for AI covers: %s", N_);
							is_dds_missing = true;
							BT.bHasAlpha = false;
						}
					}
				}

				F->close();

				if (!skipThm)
				{
					R_ASSERT2(!is_thm_missing, "Some of required thm's are missing. See log for details.");
					R_ASSERT2(!is_dds_missing, "Some required DDS textures are missing or invalid. See log for details.");
				}
			}

			Status("Loading Geometry ...");
			xrLoadGeometry(fs);

		}
	}

	// Load lights
	{
		xr_strconcat(N, name, "build.prj");

		IReader* F = FS.r_open(N);
		R_ASSERT2(F, "There is no file 'build.prj'!");
		IReader& fs = *F;

		// Version
		u32 version;
		fs.r_chunk(EB_Version, &version);
		R_ASSERT(XRCL_CURRENT_VERSION >= 17);
		R_ASSERT(XRCL_CURRENT_VERSION <= 18);

		// Header
		b_params Params;
		fs.r_chunk(EB_Parameters, &Params);

		// Lights (Static)
		{
			F = fs.open_chunk(EB_Light_static);
			b_light_static temp;
			u32 cnt = F->length() / sizeof(temp);
			for (u32 i = 0; i < cnt; i++)
			{
				R_Light_Fast RL;
				F->r(&temp, sizeof(temp));
				Flight& L = temp.data;
				if (std::abs(L.range) > 10000.f)
				{
					Msg("! BAD light range : %f", L.range);
					L.range = L.range > 0.f ? 10000.f : -10000.f;
				}

				// type
				RL.type = (L.type == D3DLIGHT_DIRECTIONAL) ? LT_DIRECT : LT_POINT;

				// generic properties
				RL.position.set(L.position);
				RL.direction.normalize_safe(L.direction);
				RL.range = L.range * 1.1f;
				RL.range2 = RL.range * RL.range;
				RL.attenuation0 = L.attenuation0;
				RL.attenuation1 = L.attenuation1;
				RL.attenuation2 = L.attenuation2;

				RL.amount = L.diffuse.magnitude_rgb();
				RL.tri[0].set(0, 0, 0);
				RL.tri[1].set(0, 0, 0);
				RL.tri[2].set(0, 0, 0);

				// place into layer
				if (0 == temp.controller_ID)
				{
					g_lights.push_back(RL);
				}
			}
			F->close();
		}
	}
}

void IComputeData::xrLoadGeometry(IReader* fs)
{
	auto GetShader = [&](u32 dwMaterial) -> const Shader_xrLC&
	{
		u32 shader_id = g_materials[dwMaterial].reserved;
		return *g_shaders_xrlc->Get(shader_id);
	};
 

	Status("Loading Vertices...");
	xr_vector<Fvector> vertexs;
	{
		IReader* CHVertex = fs->open_chunk(EB_Vertices);
 		u32 v_count = CHVertex->length() / sizeof(b_vertex);
 		vertexs.resize(v_count);
		for (u32 i = 0; i < v_count; i++)
 			CHVertex->r_fvector3(vertexs[i]);
 		CHVertex->close();
	}

	//*******
	Status("Loading Faces...");
	{
		IReader* ChunkFaces = fs->open_chunk(EB_Faces);
		R_ASSERT(ChunkFaces);
		u32 f_count = ChunkFaces->length() / sizeof(b_face);
 		for (u32 i = 0; i < f_count; i++)
		{
			b_face B;
			ChunkFaces->r(&B, sizeof(B));
			R_ASSERT(B.dwMaterialGame < 65536);

			const Shader_xrLC& SH = GetShader(B.dwMaterial);
			if (!SH.flags.bLIGHT_CastShadow) continue;
 			 
			FaceDataEmbree& bFace = build_faces.emplace_back();
			bFace.SetFaceBuild(B, vertexs[B.v[0]], vertexs[B.v[1]], vertexs[B.v[2]]);
		}
		ChunkFaces->close();
	}

	//*******
	Status("Models and References");
	IReader* MUChunk = fs->open_chunk(EB_MU_models);

	xr_map<u16, xr_vector<FaceDataEmbree>> mu_faces;
	if (MUChunk)
	{
		int ModelID = 0;
	
		auto LoadModel = [](IReader& F, xr_vector<FaceDataEmbree>& faces)
		{
			u16 lodID = 0;

			shared_str name;
			F.r_stringZ(name);

			// READ: vertices
			xr_vector<b_vertex> b_vertices;
			b_vertices.resize(F.r_u32());
			F.r(&*b_vertices.begin(), (u32)b_vertices.size() * sizeof(b_vertex));

			// READ: faces
			xr_vector<b_face> b_faces;
			b_faces.resize(F.r_u32());
			F.r(&*b_faces.begin(), (u32)b_faces.size() * sizeof(b_face));

 			// READ: lod-ID
			F.r(&lodID, 2);

			xr_vector<u32> sm_groups;
			sm_groups.resize(b_faces.size());
			F.r(&*sm_groups.begin(), (u32)sm_groups.size() * sizeof(u32));

			for (auto& bFace : b_faces)
			{
				FaceDataEmbree Fnew;
				Fnew.SetFaceBuild(bFace, b_vertices[bFace.v[0]], b_vertices[bFace.v[1]], b_vertices[bFace.v[2]]);
				faces.push_back(Fnew);
 			}

			clMsg("* Loading model: '%s' - v(%d), f(%d)", *name, b_vertices.size(), b_faces.size());
		};

		while (!MUChunk->eof())
		{
			LoadModel(*MUChunk, mu_faces[ModelID]);
			ModelID++;
		}
		MUChunk->close();
	}

	IReader* MUChunkRef = fs->open_chunk(EB_MU_refs);
	if (MUChunkRef)
	{
		while (!MUChunkRef->eof())
		{
			b_mu_reference R;
			MUChunkRef->r(&R, sizeof(R));
			
			Fmatrix xform = R.transform;		   // Transformation !
			auto& faces = mu_faces[R.model_index]; // Model Buffer by Index !
			for (auto& F : faces)
			{
				const Shader_xrLC& SH = GetShader(F.dwMaterial);
				if (!SH.flags.bLIGHT_CastShadow) continue;
 
				// ������ �� MU-Models !
				Fvector P[3];
				xform.transform_tiny(P[0], F.v1);
				xform.transform_tiny(P[1], F.v2);
				xform.transform_tiny(P[2], F.v3);

				// ������� !
				auto& Fnew = build_faces.emplace_back();
				Fnew.SetFace(P[0], P[1], P[2], nullptr);
				Fnew.SetMaterial(F.dwMaterial, F.dwMaterialGame, F.getTC0());
			}
		}
		MUChunkRef->close();
	}
	xrCalculateOpacity();

	// ���� ������� BOX-QUERY ��� ������� t_n !
	auto& CDATA = CAIRayTrace.static_geom;
 	CDATA.ClearAll();

	for (u32 ID = 0; ID < build_faces.size(); ID++)
	{
		FaceDataEmbree& F = build_faces[ID];
		CDATA.AddFaceRaw(&F, F.v1, F.v2, F.v3);
	}

	CDATA.useMsg = true;
	CDATA.RemoveDublicates();
 
 	CAIRayTrace.Initialize();
 
}


void IComputeData::xrUnload()
{
 	xr_delete(g_shaders_xrlc);

	// lights
	g_lights.clear();

	// vectors
	g_shader_compile.clear();
	g_shader_compile.shrink_to_fit();
	g_materials.clear();
	g_materials.shrink_to_fit();
	g_textures.clear();
	g_textures.shrink_to_fit();

	build_faces.clear();
	build_faces.shrink_to_fit();

 	CAIRayTrace.Deinitialize(); // �������� !
}
