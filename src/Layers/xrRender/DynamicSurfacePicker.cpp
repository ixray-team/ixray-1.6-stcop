#include "stdafx.h"
#include "DynamicSurfacePicker.h"
#include "SkeletonX.h"
#include "dxRenderDeviceRender.h"
#include "../../xrEngine/ImGuiManager.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"
#include <charconv>

namespace
{
	// Combine influences shared by multiple corners at the actual intersection.
	template <typename T>
	u16 DominantBone(const T* Vertices, const u16* Indices, float U, float V)
	{
		struct Influence
		{
			u16 Bone;
			float Weight;
		};
		Influence Bones[3 * 4] = {};
		u32 Count = 0;
		auto Add = [&](u16 Bone, float Weight)
		{
			for (u32 I = 0; I < Count; ++I)
			{
				if (Bones[I].Bone == Bone)
				{
					Bones[I].Weight += Weight;
					return;
				}
			}
			Bones[Count++] = {Bone, Weight};
		};

		const float Factors[] = {1.f - U - V, U, V};
		for (u32 I = 0; I < 3; ++I)
		{
			const auto& Vertex = Vertices[Indices[I]];
			if constexpr (std::is_same_v<T, vertBoned1W>)
			{
				Add(u16(Vertex.m), Factors[I]);
			}
			else if constexpr (std::is_same_v<T, vertBoned2W>)
			{
				Add(Vertex.m[0], Factors[I] * (1.f - Vertex.w));
				Add(Vertex.m[1], Factors[I] * Vertex.w);
			}
			else
			{
				float Rest = 1.f;
				for (size_t Link = 0; Link < std::size(Vertex.w); ++Link)
				{
					Add(Vertex.m[Link], Factors[I] * Vertex.w[Link]);
					Rest -= Vertex.w[Link];
				}
				Add(Vertex.m[std::size(Vertex.w)], Factors[I] * Rest);
			}
		}
		return std::max_element(Bones, Bones + Count, [](const Influence& A, const Influence& B)
		{
			return A.Weight < B.Weight;
		})->Bone;
	}

	const char* FindSlotZero(const Shader& Material)
	{
		for (const auto& Element : Material.E)
		{
			if (!Element)
			{
				continue;
			}
			for (const auto& Pass : Element->passes)
			{
				if (!Pass || !Pass->T)
				{
					continue;
				}
				for (const auto& [Slot, Texture] : *Pass->T)
				{
					if (Slot == 0 && Texture && Texture->cName.size() && !Texture->isUser())
					{
						return *Texture->cName;
					}
				}
			}
		}
		return nullptr;
	}

	// FHierrarhyVisual names embedded children model:1, model:2, ... (chunks start at zero).
	template <typename Callback>
	void ReadModelPart(IReader& Reader, xr_string_view Suffix, const Callback& Read)
	{
		if (Suffix.empty())
		{
			Read(Reader);
			return;
		}

		Suffix.remove_prefix(1);
		const auto End = Suffix.data() + Suffix.size();
		u32 Child = 0;
		const auto [Next, Error] = std::from_chars(Suffix.data(), End, Child);
		if (Error != std::errc{} || !Child || (Next != End && *Next != ':'))
		{
			return;
		}

		xr_unique_ptr<IReader> Children(Reader.open_chunk(OGF_CHILDREN));
		if (Children)
		{
			xr_unique_ptr<IReader> Part(Children->open_chunk(Child - 1));
			if (Part)
			{
				ReadModelPart(*Part, xr_string_view(Next, size_t(End - Next)), Read);
			}
		}
	}
}

void DynamicSurfacePicker::Model::Load(const char* Name, bool ReadGeometry)
{
	if (!Name || !*Name)
	{
		return;
	}

	const xr_string_view FullName(Name);
	const auto Separator = FullName.find(':', FullName.size() > 1 && FullName[1] == ':' ? 2 : 0);
	xr_string Path(FullName.data(), u32(FullName.substr(0, Separator).size()));
	if (!strext(Path.c_str()))
	{
		Path += ".ogf";
	}
	string_path File;
	if (FS.exist(Path.c_str()))
	{
		xr_strcpy(File, Path.c_str());
	}
	else if (!FS.exist(File, "$level$", Path.c_str()) && !FS.exist(File, _game_meshes_, Path.c_str()))
	{
		return;
	}

	xr_unique_ptr<IReader> Root(FS.r_open(File));
	if (!Root)
	{
		return;
	}
	const auto Suffix = Separator == xr_string_view::npos ? xr_string_view{} : FullName.substr(Separator);
	ReadModelPart(*Root, Suffix, [&](IReader& Part)
	{
		if (Part.find_chunk(OGF_TEXTURE))
		{
			Part.r_stringZ(Textures);
			Part.r_stringZ(ShaderName);
		}

		// Plain Fvisual meshes only retain GPU buffers. Read their original FVF on demand.
		if (!ReadGeometry)
		{
			return;
		}
		xr_unique_ptr<IReader> VB(Part.open_chunk(OGF_VERTICES));
		xr_unique_ptr<IReader> IB(Part.open_chunk(OGF_INDICES));
		if (!VB || !IB || VB->elapsed() < 8 || IB->elapsed() < 4)
		{
			return;
		}
		xr_vector<RHIInputElementDesc> Layout;
		if (!RHIUtils::Shader::CreateInputLayoutFromFVF(VB->r_u32(), Layout))
		{
			return;
		}
		const size_t Stride = RHIUtils::Shader::ComputeVertexStride(Layout);
		const u32 Count = VB->r_u32();
		const u32 IndexCount = IB->r_u32();
		if (!Count || !IndexCount || Stride < sizeof(Fvector) || Layout.empty() ||
			Layout.front().Format != ERHI_FORMAT::R32G32B32_FLOAT || xr_strcmp(Layout.front().SemanticName, "SV_Position") != 0 ||
			Count > size_t(VB->elapsed()) / Stride || IndexCount > size_t(IB->elapsed()) / sizeof(u16))
		{
			return;
		}
		u32 Offset = 0;
		for (const auto& Element : Layout)
		{
			if (Element.SemanticIndex == 0 && xr_strcmp(Element.SemanticName, "TEXCOORD") == 0 &&
				Element.Format == ERHI_FORMAT::R32G32_FLOAT && Element.AlignedByteOffset <= Stride - sizeof(Fvector2))
			{
				Offset = Element.AlignedByteOffset;
				HasUV = true;
				break;
			}
		}
		Vertices.resize(Count);
		const auto* Data = static_cast<const u8*>(VB->pointer());
		for (auto& V : Vertices)
		{
			memcpy(&V.Position, Data, sizeof(V.Position));
			if (HasUV)
			{
				memcpy(&V.UV, Data + Offset, sizeof(V.UV));
			}
			Data += Stride;
		}
		Indices.resize(IndexCount);
		IB->r(Indices.data(), IndexCount * sizeof(u16));
	});
}

DynamicSurfacePicker::Model& DynamicSurfacePicker::GetModel(const shared_str& Name, bool ReadGeometry)
{
	auto [It, Inserted] = Models.try_emplace(Name);
	if (Inserted)
	{
		It->second.Load(*Name, ReadGeometry);
	}
	return It->second;
}

DynamicSurfacePicker::~DynamicSurfacePicker()
{
	SetCapture(false, {});
}

void DynamicSurfacePicker::SetCapture(bool Enabled, const SurfaceAim& Point)
{
	Aim = Point;
	if (Enabled)
	{
		RImplementation.SurfaceCapture = this;
	}
	else if (RImplementation.SurfaceCapture == this)
	{
		RImplementation.SurfaceCapture = nullptr;
	}
}

bool DynamicSurfacePicker::BeginPass(bool Hud)
{
	if (!g_pGamePersistent || !CImGuiManager::Instance().IsGUIRendering() || RImplementation.val_bUI ||
		RImplementation.phase != CRender::PHASE_NORMAL)
	{
		return false;
	}
#if RENDER == R_R4
	if (SubspaceCapture::IsDrawing())
	{
		return false;
	}
#endif
	if (Frame != Device.dwFrame)
	{
		Frame = Device.dwFrame;
		Hits.clear();
		Materials.clear();
	}
	float Scale;
	Direction = Aim.Direction(Device.mView, Device.mProject, Scale);
	Near = (Hud ? Device.fHUDViewportNear : Device.fViewportNear) * Scale;
	Far = g_pGamePersistent->Environment().CurrentEnv->far_plane * Scale;
	return true;
}

bool DynamicSurfacePicker::Skin(CSkeletonX& Mesh, u32 Count, const Fmatrix& World)
{
	// LL_GetBoneInstance reads the published world pose on R4, just like the draw.
	auto* Bones = &Mesh.Parent->LL_GetBoneInstance(0);
	auto Transform = [&](auto& Source)
	{
		if (Count > Source.size())
		{
			return false;
		}
		Skinned.resize(Count);
		for (u32 Id = 0; Id < Count; ++Id)
		{
			auto& V = Source[Id];
			get_pos_bones(V, Skinned[Id].Position, Bones);
			World.transform_tiny(Skinned[Id].Position);
			Skinned[Id].UV.set(V.u, V.v);
		}
		return true;
	};
	if (*Mesh.Vertices1W)
	{
		return Transform(Mesh.Vertices1W);
	}
	if (*Mesh.Vertices2W)
	{
		return Transform(Mesh.Vertices2W);
	}
	if (*Mesh.Vertices3W)
	{
		return Transform(Mesh.Vertices3W);
	}
	return *Mesh.Vertices4W && Transform(Mesh.Vertices4W);
}

void DynamicSurfacePicker::Inspect(dxRender_Visual& Visual, const Fmatrix& Transform, float Lod, bool Hud)
{
	const bool Skeletal = Visual.Type == MT_SKELETON_GEOMDEF_ST || Visual.Type == MT_SKELETON_GEOMDEF_PM;
	if ((!Skeletal && Visual.Type != MT_NORMAL && Visual.Type != MT_PROGRESSIVE) || !Visual.shader)
	{
		return;
	}

	auto& Mesh = static_cast<Fvisual&>(Visual);
	auto* SkinMesh = Skeletal ? static_cast<CSkeletonX*>(&Mesh) : nullptr;
	if (SkinMesh)
	{
		if (!SkinMesh->Parent || !SkinMesh->Parent->LL_BoneCount())
		{
			return;
		}
#if RENDER == R_R4
		const auto* Pose = SkinMesh->Parent->GetWorldRenderPose();
		if (Pose ? !SkinMesh->IsVisibleInWorldPose(*Pose) : !SkinMesh->get_simple_visible())
#else
		if (!SkinMesh->get_simple_visible())
#endif
		{
			return;
		}
	}

	const Fvector& Origin = Device.vCameraPosition;
	Fbox Bounds;
	Bounds.xform(SkinMesh ? SkinMesh->Parent->getVisData().box : Visual.vis.box, Transform);
	Fvector Entry;
	if (Bounds.Pick2(Origin, Direction, Entry) == Fbox::rpNone || Origin.distance_to_sqr(Entry) > Far * Far)
	{
		return;
	}

	u32 First = Mesh.iBase;
	u32 Count = Mesh.vCount;
	u32 Faces = Mesh.dwPrimitives;
	if (Visual.Type == MT_SKELETON_GEOMDEF_PM || Visual.Type == MT_PROGRESSIVE)
	{
		const auto* Window = static_cast<FProgressive&>(Mesh).GetWindowForLod(Lod);
		if (!Window)
		{
			return;
		}
		First += Window->offset;
		Count = Window->num_verts;
		Faces = Window->num_tris;
	}

	const Vertex* Vertices;
	const u16* Indices;
	size_t IndexCount;
	bool HasUV = true;
	if (SkinMesh)
	{
		if (!Skin(*SkinMesh, Count, Transform))
		{
			return;
		}
		Vertices = Skinned.data();
		Indices = *SkinMesh->m_Indices;
		IndexCount = SkinMesh->m_Indices.size();
	}
	else
	{
		const auto& Data = GetModel(Visual.dbg_name, true);
		if (Count > Data.Vertices.size())
		{
			return;
		}
		Vertices = Data.Vertices.data();
		Indices = Data.Indices.data();
		IndexCount = Data.Indices.size();
		HasUV = Data.HasUV;
	}
	if (!Indices || First > IndexCount || Faces > (IndexCount - First) / 3)
	{
		return;
	}

	const auto PreviousHits = Hits.size();
	for (u32 Face = 0; Face < Faces; ++Face)
	{
		const u16* Ids = Indices + First + 3 * Face;
		if (Ids[0] >= Count || Ids[1] >= Count || Ids[2] >= Count)
		{
			continue;
		}
		Fvector Triangle[3];
		for (u32 I = 0; I < 3; ++I)
		{
			Triangle[I] = Vertices[Ids[I]].Position;
			if (!SkinMesh)
			{
				Transform.transform_tiny(Triangle[I]);
			}
		}
		float U, V, Distance;
		if (!CDB::TestRayTri(Origin, Direction, Triangle, U, V, Distance, false) || !(Distance >= Near && Distance <= Far))
		{
			continue;
		}

		auto& Hit = Hits.emplace_back();
		std::copy_n(Triangle, 3, Hit.Vertices);
		Hit.Distance = Distance;
		Hit.Source = Hud ? SurfaceSource::Hud : SurfaceSource::World;
		Hit.Visual = u32(Materials.size());
		Hit.Triangle = First / 3 + Face;
		Hit.Position.mad(Origin, Direction, Hit.Distance);
		Hit.HasUV = HasUV;
		Hit.UV.set(0.f, 0.f);
		if (HasUV)
		{
			const auto& A = Vertices[Ids[0]].UV;
			const auto& B = Vertices[Ids[1]].UV;
			const auto& C = Vertices[Ids[2]].UV;
			Hit.UV.set(A.x * (1.f - U - V) + B.x * U + C.x * V, A.y * (1.f - U - V) + B.y * U + C.y * V);
		}
		if (SkinMesh)
		{
			const u16 BoneId = *SkinMesh->Vertices1W ? DominantBone(*SkinMesh->Vertices1W, Ids, U, V) :
				*SkinMesh->Vertices2W ? DominantBone(*SkinMesh->Vertices2W, Ids, U, V) :
				*SkinMesh->Vertices3W ? DominantBone(*SkinMesh->Vertices3W, Ids, U, V) :
				DominantBone(*SkinMesh->Vertices4W, Ids, U, V);
			const auto& Bone = SkinMesh->Parent->LL_GetData(BoneId);
			Hit.BoneName = Bone.name;
			Hit.BoneMaterial = Bone.game_mtl_idx;
		}
	}
	// A pinned result must survive visual replacement and object destruction.
	if (Hits.size() != PreviousHits)
	{
		Materials.push_back({Visual.dbg_name, Visual.shader});
	}
}

void DynamicSurfacePicker::AppendHits(xr_vector<LevelSurfaceHit>& Output) const
{
	if (Frame == Device.dwFrame)
	{
		Output.insert(Output.end(), Hits.begin(), Hits.end());
	}
}

const Shader* DynamicSurfacePicker::DrawMaterial(const LevelSurfaceHit& Hit)
{
	if (Hit.Visual >= Materials.size())
	{
		return nullptr;
	}
	const auto& Selected = Materials[Hit.Visual];
	ImGui::TextWrapped("Model   %s", *Selected.Name ? *Selected.Name : "-");
	const auto& Data = GetModel(Selected.Name, false);
	const char* Textures = Data.Textures.c_str();
	if (*Textures)
	{
		ImGui::TextWrapped("Model textures   %s", Textures);
	}
	else if (const auto* Bound = FindSlotZero(*Selected.Shader))
	{
		ImGui::TextDisabled("Preview from shader slot 0");
		Textures = Bound;
	}
	dxRenderDeviceRender::Instance().Resources->DrawSurfaceMaterial(Data.ShaderName.c_str(), Textures, Hit);
	return Selected.Shader._get();
}
