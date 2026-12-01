#include "StdAfx.h"
#include "compiler.h"
#include "../../xrLC/Base/BuildTextureLoader.h"
#include "../../UI/CompilersUI.h"
#include "compiler_embree.h"
#include "xrCore/SharedMaterialLibrary.h"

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

 
void IComputeData::xrLoadData(const char* name, bool draft_mode)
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
			IReader* fs = FS.r_open(N__);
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
			transfer("materials", comp_data.g_materials_shared, *fs, EB_MaterialsShared);
			transfer("shaders_xrlc", comp_data.g_shader_compile, *fs, EB_Shaders_Compile);

			// process textures
			Status("Processing textures...");
			{
				CBuildTextureLoader TextureLoader;
				u32 TotalCount = g_materials_shared.size();
				u32 tex_count = 0;
				if (auto F = fs->open_chunk(EB_Textures); F)
				{
					u32 tex_count = F->length() / sizeof(b_texture_real);
					TotalCount += tex_count;
					for (u32 t = 0; t < tex_count; t++)
					{
						Progress(float(t) / float(tex_count));

						b_texture_real TEX;
						F->r(&TEX, sizeof(TEX));
						b_BuildTexture BT;

						// ptr should be copied separately
						CopyMemory(&BT, &TEX, sizeof(TEX) - 4);

						// load thumbnail
						TextureLoader.Load(BT);

						// save all the stuff we've created
						comp_data.g_textures.push_back(BT);
					}
				}
				
				for (auto& elem : g_materials_shared)
				{
					Progress(float(tex_count++) / float(TotalCount));
					
					auto Data = CSharedMaterialLibrary::Instance().GetData(elem.Name);
					b_BuildTexture& BT = g_textures_shared.try_emplace(&elem).first->second;
					xr_strcpy(BT.name, Data->m_Texture.c_str());
					
					TextureLoader.Load(BT);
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
	const bool hasSharedMaterials = !comp_data.g_materials_shared.empty();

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

			const bool isShared = hasSharedMaterials && bool(B.flags & b_face_flags::UseSharedMaterial);
 			const Shader_xrLC& SH = GetShaderXRLC(B.dwMaterial, isShared);
			if (!SH.flags.bLIGHT_CastShadow)
			{
				continue;
			}

			FaceDataEmbree& bFace = build_faces.emplace_back();
			bFace.SetFaceBuild(B, vertexs[B.v[0]], vertexs[B.v[1]], vertexs[B.v[2]]);
			bFace.bSharedMaterial = isShared;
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
	
		auto LoadModel = [hasSharedMaterials](IReader& F, xr_vector<FaceDataEmbree>& faces)
		{
			u16 lodID = 0;

			shared_str name;
			F.r_stringZ(name);

			// READ: vertices
			xr_vector<b_vertex> b_vertices;
			b_vertices.resize(F.r_u32());
			F.r(b_vertices.data(), (u32)b_vertices.size() * sizeof(b_vertex));

			// READ: faces
			xr_vector<b_face> b_faces;
			b_faces.resize(F.r_u32());
			F.r(b_faces.data(), (u32)b_faces.size() * sizeof(b_face));

 			// READ: lod-ID
			F.r(&lodID, 2);

			xr_vector<u32> sm_groups;
			sm_groups.resize(b_faces.size());
			F.r(sm_groups.data(), (u32)sm_groups.size() * sizeof(u32));

			for (auto& bFace : b_faces)
			{
				FaceDataEmbree Fnew;
				Fnew.SetFaceBuild(bFace, b_vertices[bFace.v[0]], b_vertices[bFace.v[1]], b_vertices[bFace.v[2]]);
				if (!hasSharedMaterials)
				{
					Fnew.bSharedMaterial = false;
				}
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
				const Shader_xrLC& SH = GetShaderXRLC(F.dwMaterial, F.bSharedMaterial);
				if (!SH.flags.bLIGHT_CastShadow)
				{
					continue;
				}

				// ������ �� MU-Models !
				Fvector P[3];
				xform.transform_tiny(P[0], F.v1);
				xform.transform_tiny(P[1], F.v2);
				xform.transform_tiny(P[2], F.v3);

				// ������� !
				auto& Fnew = build_faces.emplace_back();
				Fnew.SetFace(P[0], P[1], P[2], nullptr);
				Fnew.SetMaterial(F.dwMaterial, F.dwMaterialGame, F.getTC0(), F.bSharedMaterial);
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
