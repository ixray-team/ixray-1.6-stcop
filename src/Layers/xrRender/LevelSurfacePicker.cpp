#include "stdafx.h"
#include "imgui.h"
#include "DynamicSurfacePicker.h"
#include "FProgressive.h"
#include "FHierrarhyVisual.h"
#include "FTreeVisual.h"
#include "LegacyVertexElement.h"
#include "dxRenderDeviceRender.h"
#include "../../xrCore/Collision/cl_intersect.h"
#include "../../xrCore/FormatParsers/LevelGeom/GeomIO.h"

namespace
{
	struct SurfaceBuffer
	{
		intptr_t Offset = 0;
		u32 Count = 0;
		u32 Stride = sizeof(u16);
		int Position = -1;
		int UV = -1;
		int Tangent = -1;
		int Binormal = -1;
		u8 UVType = D3DDECLTYPE_UNUSED;

		bool ReadLayout(IReaderBase& Reader)
		{
			using namespace XRay::Legacy;
			LEGACYVERTEXELEMENT9 Layout[LEGACYMAXDECLLENGTH + 1];
			for (auto& Element : Layout)
			{
				if (Reader.elapsed() < intptr_t(sizeof(Element)))
				{
					return false;
				}
				Reader.r(&Element, sizeof(Element));
				if (Element.Stream == 0xff)
				{
					Stride = u32(ComputeVertexSize(Layout, 0));
					return Stride != 0;
				}
				if (Element.Stream || Element.UsageIndex || Element.Method != D3DDECLMETHOD_DEFAULT)
				{
					continue;
				}
				switch (Element.Usage)
				{
				case D3DDECLUSAGE_POSITION:
					if (Element.Type == D3DDECLTYPE_FLOAT3)
					{
						Position = Element.Offset;
					}
					break;
				case D3DDECLUSAGE_TEXCOORD:
					UV = Element.Offset;
					UVType = Element.Type;
					break;
				case D3DDECLUSAGE_TANGENT:
					Tangent = Element.Type == D3DDECLTYPE_D3DCOLOR ? Element.Offset + 3 : -1;
					break;
				case D3DDECLUSAGE_BINORMAL:
					Binormal = Element.Type == D3DDECLTYPE_D3DCOLOR ? Element.Offset + 3 : -1;
					break;
				}
			}
			return false;
		}

		bool ReadUV(const u8* Vertex, Fvector2& Result) const
		{
			if (UVType == D3DDECLTYPE_FLOAT2)
			{
				memcpy(&Result, Vertex + UV, sizeof(Result));
				return true;
			}
			if (UVType != D3DDECLTYPE_SHORT2 && UVType != D3DDECLTYPE_SHORT4)
			{
				return false;
			}

			// xrLC stores fractional static UVs in tangent/binormal alpha. MU uses a different scale.
			s16 Packed[2];
			memcpy(Packed, Vertex + UV, sizeof(Packed));
			Result.set(float(Packed[0]), float(Packed[1]));
			if (UVType == D3DDECLTYPE_SHORT4)
			{
				Result.mul(1.f / FTreeVisual_quant);
			}
			else
			{
				if (Tangent >= 0 && Binormal >= 0)
				{
					Result.x += Vertex[Tangent] / 255.f;
					Result.y += Vertex[Binormal] / 255.f;
				}
				Result.mul(1.f / 1024.f);
			}
			return true;
		}
	};

	using SurfaceBuffers = xr_hash_map<IRHIBuffer*, SurfaceBuffer>;

	// Keep offsets into the level readers. Copy only meshes intersected by the ray.
	bool IndexBuffers(IReaderBase& Reader, const xr_vector<IRHIBuffer*>& Buffers, bool Vertices, SurfaceBuffers& Index)
	{
		if (Reader.elapsed() < 4 || Reader.r_u32() != Buffers.size())
		{
			return false;
		}
		for (auto* Buffer : Buffers)
		{
			auto& Entry = Index[Buffer];
			if ((Vertices && !Entry.ReadLayout(Reader)) || Reader.elapsed() < 4)
			{
				return false;
			}
			Entry.Count = Reader.r_u32();
			Entry.Offset = Reader.tell();
			if (Entry.Count > Reader.elapsed() / Entry.Stride)
			{
				return false;
			}
			Reader.advance(intptr_t(Entry.Count) * Entry.Stride);
		}
		return true;
	}

	class LevelSurfacePicker final : public ILevelSurfacePicker
	{
		DynamicSurfacePicker Dynamic;
		xr_unique_ptr<XRay::Geom::IFormat> Geometry;
		SurfaceBuffers Vertices;
		SurfaceBuffers Indices;
		xr_vector<u8> VertexData;
		xr_vector<u16> IndexData;
		xr_hash_map<const dxRender_Visual*, u32> VisualIds;
		xr_vector<u32> Candidates;

		void CollectMeshes(dxRender_Visual* Visual, const Fvector& Origin, const Fvector& Direction, float FarSquared)
		{
			Fvector Entry;
			if (!Visual || Visual->vis.box.Pick2(Origin, Direction, Entry) == Fbox::rpNone || Origin.distance_to_sqr(Entry) > FarSquared)
			{
				return;
			}
			if (Visual->Type == MT_HIERRARHY || Visual->Type == MT_LOD)
			{
				for (auto* Child : static_cast<FHierrarhyVisual*>(Visual)->children)
				{
					CollectMeshes(Child, Origin, Direction, FarSquared);
				}
			}
			else if (const auto It = VisualIds.find(Visual); It != VisualIds.end())
			{
				Candidates.push_back(It->second);
			}
		}

		bool ReadMesh(const IRender_Mesh& Mesh, const MuDrawRange& Range, const SurfaceBuffer& VB, const SurfaceBuffer& IB)
		{
			if (VB.Position < 0 || !Range.VertexCount || !Range.PrimitiveCount ||
				Mesh.vBase > VB.Count || Range.VertexCount > VB.Count - Mesh.vBase ||
				Range.FirstIndex > IB.Count || Range.PrimitiveCount > (IB.Count - Range.FirstIndex) / 3)
			{
				return false;
			}
			auto& V = Geometry->GetVBData();
			auto& I = Geometry->GetIBData();
			VertexData.resize(size_t(Range.VertexCount) * VB.Stride);
			IndexData.resize(size_t(Range.PrimitiveCount) * 3);
			V.seek(VB.Offset + intptr_t(Mesh.vBase) * VB.Stride);
			I.seek(IB.Offset + intptr_t(Range.FirstIndex) * IB.Stride);
			V.r(VertexData.data(), VertexData.size());
			I.r(IndexData.data(), IndexData.size() * sizeof(u16));
			return true;
		}

	public:
		LevelSurfacePicker()
		{
			auto Reader = XRay::Geom::Read("$level$", "level", ".geom");
			if (!Reader || !Reader->HasVBData() || !Reader->HasIBData())
			{
				return;
			}
#if RENDER == R_R1
			const auto& VB = RImplementation.VB;
			const auto& IB = RImplementation.IB;
#else
			const auto& VB = RImplementation.nVB;
			const auto& IB = RImplementation.nIB;
#endif
			const auto& Visuals = RImplementation.Visuals;
			VisualIds.reserve(Visuals.size());
			for (u32 Id = 0; Id < Visuals.size(); ++Id)
			{
				VisualIds.emplace(Visuals[Id], Id);
			}
			if (IndexBuffers(Reader->GetVBData(), VB, true, Vertices) &&
				IndexBuffers(Reader->GetIBData(), IB, false, Indices))
			{
				Geometry = std::move(Reader);
			}
		}

#ifdef XRRENDER_R4_EXPORTS
		float MeasureUV(const IRender_Mesh& Mesh)
		{
			const auto V = Vertices.find(Mesh.p_rm_Vertices);
			const auto I = Indices.find(Mesh.p_rm_Indices);
			if (!Geometry || V == Vertices.end() || I == Indices.end())
			{
				return 0.f;
			}
			const auto& Layout = V->second;
			const MuDrawRange Range{Mesh.iBase, Mesh.dwPrimitives, Mesh.vCount};
			if (Layout.UV < 0 || Layout.Position < 0 || Layout.Position + sizeof(Fvector) > Layout.Stride ||
				u32(Layout.UV) + (Layout.UVType == D3DDECLTYPE_FLOAT2 ? 8u : 4u) > Layout.Stride ||
				Layout.Tangent >= int(Layout.Stride) || Layout.Binormal >= int(Layout.Stride) ||
				!ReadMesh(Mesh, Range, Layout, I->second))
			{
				return 0.f;
			}

			float Maximum = 0.f;
			for (size_t First = 0; First < IndexData.size(); First += 3)
			{
				Fvector P[3];
				Fvector2 UV[3];
				for (u32 Corner = 0; Corner < 3; ++Corner)
				{
					const u32 Index = IndexData[First + Corner];
					if (Index >= Mesh.vCount)
					{
						return 0.f;
					}
					const u8* Vertex = VertexData.data() + size_t(Index) * Layout.Stride;
					if (!Layout.ReadUV(Vertex, UV[Corner]))
					{
						return 0.f;
					}
					memcpy(&P[Corner], Vertex + Layout.Position, sizeof(Fvector));
				}

				// Invert the triangle UV basis. The Frobenius norm bounds
				// stretching in any direction, including skewed UV charts.
				Fvector A, B, Du, Dv;
				A.sub(P[1], P[0]);
				B.sub(P[2], P[0]);
				UV[1].sub(UV[0]);
				UV[2].sub(UV[0]);
				const float Det = UV[1].x * UV[2].y - UV[1].y * UV[2].x;
				if (std::abs(Det) < 1e-10f)
				{
					return 0.f;
				}
				Du.mul(A, UV[2].y).mad(B, -UV[1].y);
				Dv.mul(B, UV[1].x).mad(A, -UV[2].x);
				Maximum = std::max(Maximum, (Du.square_magnitude() + Dv.square_magnitude()) / (Det * Det));
			}
			return std::sqrt(Maximum);
		}
#endif

		bool HasLevelGeometry() const override
		{
			return Geometry != nullptr;
		}

		void Trace(const Fvector& Origin, const Fvector& Direction, float Near, float Far, xr_vector<LevelSurfaceHit>& Hits) override
		{
			PROF_EVENT("LevelSurfacePicker::Trace");
			Hits.clear();
			if (!Geometry)
			{
				return;
			}
			// Use the level hierarchy, including sectors behind the nearest visible surface.
			Candidates.clear();
			for (auto* Sector : RImplementation.Sectors)
			{
				CollectMeshes(static_cast<CSector*>(Sector)->root(), Origin, Direction, Far * Far);
			}
			std::sort(Candidates.begin(), Candidates.end());
			Candidates.erase(std::unique(Candidates.begin(), Candidates.end()), Candidates.end());
			for (const u32 Id : Candidates)
			{
				auto* Visual = RImplementation.Visuals[Id];

				const IRender_Mesh* Mesh;
				const Fmatrix* Transform = nullptr;
				MuDrawRange Range;
				// Use one full-detail window. Other windows contain overlapping simplifications.
				if (Visual->Type == MT_TREE_ST || Visual->Type == MT_TREE_PM)
				{
					const auto* Tree = static_cast<FTreeVisual*>(Visual);
					Mesh = Tree;
					Transform = &Tree->GetInstanceTransform();
					Range = Tree->GetDrawRangeForLod(1.f);
				}
				else if (Visual->Type == MT_NORMAL || Visual->Type == MT_PROGRESSIVE)
				{
					Mesh = static_cast<Fvisual*>(Visual);
					Range = {Mesh->iBase, Mesh->dwPrimitives, Mesh->vCount};
					if (Visual->Type == MT_PROGRESSIVE)
					{
						const auto* Window = static_cast<FProgressive*>(Visual)->GetFullDetailWindow();
						if (!Window)
						{
							continue;
						}
						Range = {Mesh->iBase + Window->offset, Window->num_tris, Window->num_verts};
					}
				}
				else
				{
					continue;
				}

				const auto V = Vertices.find(Mesh->p_rm_Vertices);
				const auto I = Indices.find(Mesh->p_rm_Indices);
				if (V == Vertices.end() || I == Indices.end() || !ReadMesh(*Mesh, Range, V->second, I->second))
				{
					continue;
				}

				const auto& Layout = V->second;
				for (u32 Face = 0; Face < Range.PrimitiveCount; ++Face)
				{
					const auto* Triangle = &IndexData[Face * 3];
					if (Triangle[0] >= Range.VertexCount || Triangle[1] >= Range.VertexCount || Triangle[2] >= Range.VertexCount)
					{
						continue;
					}
					LevelSurfaceHit Hit;
					const u8* Data[3];
					for (u32 Corner = 0; Corner < 3; ++Corner)
					{
						Data[Corner] = VertexData.data() + size_t(Triangle[Corner]) * Layout.Stride;
						memcpy(&Hit.Vertices[Corner], Data[Corner] + Layout.Position, sizeof(Fvector));
						if (Transform)
						{
							Transform->transform_tiny(Hit.Vertices[Corner]);
						}
					}

					float U, W;
					if (!CDB::TestRayTri(Origin, Direction, Hit.Vertices, U, W, Hit.Distance, false) ||
						!(Hit.Distance >= Near && Hit.Distance <= Far))
					{
						continue;
					}
					Hit.Visual = Id;
					Hit.Triangle = Face;
					Hit.Position.mad(Origin, Direction, Hit.Distance);
					Hit.UV.set(0.f, 0.f);
					Fvector2 UV[3];
					Hit.HasUV = Layout.ReadUV(Data[0], UV[0]) && Layout.ReadUV(Data[1], UV[1]) && Layout.ReadUV(Data[2], UV[2]);
					if (Hit.HasUV)
					{
						Hit.UV.set(UV[0].x * (1 - U - W) + UV[1].x * U + UV[2].x * W,
							UV[0].y * (1 - U - W) + UV[1].y * U + UV[2].y * W);
					}
					Hits.push_back(Hit);
				}
			}
			std::sort(Hits.begin(), Hits.end(), [](const LevelSurfaceHit& A, const LevelSurfaceHit& B)
			{
				return A.Distance < B.Distance;
			});
		}

		void SetDynamicCapture(bool Enabled, const SurfaceAim& Aim) override
		{
			Dynamic.SetCapture(Enabled, Aim);
		}

		void AppendDynamicHits(xr_vector<LevelSurfaceHit>& Hits) const override
		{
			Dynamic.AppendHits(Hits);
		}

		void DrawMaterial(const LevelSurfaceHit& Hit) override;
	};
}

#ifdef XRRENDER_R4_EXPORTS
void TextureStreamer::MeasureLevelUV()
{
	PROF_EVENT("TextureStreamer::MeasureLevelUV");
	LevelSurfacePicker Reader;
	u32 Count = 0;
	for (auto* Visual : RImplementation.Visuals)
	{
		if (Visual && Visual->Type == MT_NORMAL)
		{
			Visual->UnitsPerUV = Reader.MeasureUV(*static_cast<Fvisual*>(Visual));
			Count += Visual->UnitsPerUV > 0.f;
		}
	}
	Msg("* R4 texture streaming measured %u static UV layouts", Count);
}
#endif

xr_unique_ptr<ILevelSurfacePicker> R_dsgraph_structure::CreateLevelSurfacePicker()
{
	auto Picker = xr_make_unique<LevelSurfacePicker>();
	return xr_unique_ptr<ILevelSurfacePicker>(Picker.release());
}

namespace
{
	void DrawSurfaceTexture(CTexture& Texture, const LevelSurfaceHit* Hit)
	{
		auto* Surface = Texture.pSurface;
		if (!Surface || Texture.isUser() || Surface->GetTextureType() != ERHI_RESOURCE_DIMENSION::TEXTURE2D ||
			Surface->GetArraySize() > 1 || !Surface->GetWidth() || !Surface->GetHeight())
		{
			ImGui::TextDisabled("No 2D preview available");
			return;
		}

#ifdef USE_DX11
		// A hidden surface may still be waiting for its first draw. Promote it on the render thread.
		if (Texture.flags.bLoadedAsStaging)
		{
			auto* Loaded = Texture.surface_get();
			_RELEASE(Loaded);
			Surface = Texture.pSurface;
		}
		auto* View = Texture.GetLoadedStaticView();
		void* Image = View ? View->GetRawSRV() : nullptr;
#else
		void* Image = Surface->GetRawTexture();
#endif
		if (!Image || !Surface)
		{
			ImGui::TextDisabled("Texture is not resident");
			return;
		}

		const auto Width = Surface->GetWidth();
		const auto Height = Surface->GetHeight();
		ImGui::Text("%u x %u", Width, Height);
		const float Scale = std::clamp(ImGui::GetContentRegionAvail().x, 1.f, 256.f) / float(std::max(Width, Height));
		const ImVec2 Size(Width * Scale, Height * Scale);
		const auto Start = ImGui::GetCursorScreenPos();
		ImGui::GetWindowDrawList()->AddRectFilled(Start, ImVec2(Start.x + Size.x, Start.y + Size.y), IM_COL32(48, 48, 48, 255));
		ImGui::Image(Image, Size);
		if (Hit && Hit->HasUV)
		{
			const auto Min = ImGui::GetItemRectMin();
			const auto& UV = Hit->UV;
			const ImVec2 Marker(Min.x + (UV.x - std::floor(UV.x)) * Size.x, Min.y + (UV.y - std::floor(UV.y)) * Size.y);
			auto* Draw = ImGui::GetWindowDrawList();
			Draw->AddCircle(Marker, 5.f, IM_COL32_BLACK, 16, 3.f);
			Draw->AddCircle(Marker, 5.f, IM_COL32(255, 206, 32, 255), 16, 1.5f);
			ImGui::Text("Mesh UV   %.4f, %.4f", UV.x, UV.y);
		}
	}

	void DrawSurfacePasses(const Shader& Material)
	{
		for (int Index = 0; Index < SHADER_ELEMENTS_MAX; ++Index)
		{
			const auto& Element = Material.E[Index];
			if (!Element)
			{
				continue;
			}
			const auto& Flags = Element->flags;
			ImGui::PushID(Index);
			ImGui::Text("Element %d   Priority %u%s%s%s%s%s", Index, u32(Flags.iPriority),
				Flags.bStrictB2F ? "   B2F" : "", Flags.bEmissive ? "   Emissive" : "",
				Flags.bDistort ? "   Distort" : "", Flags.bWmark ? "   Wallmark" : "", Flags.bLandscape ? "   Landscape" : "");
			int Number = 0;
			for (const auto& Pass : Element->passes)
			{
				if (!Pass)
				{
					continue;
				}
				ImGui::PushID(++Number);
				ImGui::TextWrapped("Pass %d   VS %s   PS %s", Number,
					Pass->vs && *Pass->vs->cName ? *Pass->vs->cName : "-",
					Pass->ps && *Pass->ps->cName ? *Pass->ps->cName : "-");
				if (Pass->state)
				{
					const auto& States = Pass->state->state_code;
					const auto Toggle = [&States](u32 Name)
					{
						const auto Value = States.GetRenderState(Name);
						return Value ? (*Value ? "on" : "off") : "default";
					};
					ImGui::TextWrapped("Depth write %s   Blend %s   Alpha test %s",
						Toggle(D3DRS_ZWRITEENABLE), Toggle(D3DRS_ALPHABLENDENABLE), Toggle(D3DRS_ALPHATESTENABLE));
					if (const auto Ref = States.GetRenderState(D3DRS_ALPHAREF))
					{
						ImGui::Text("Alpha reference %u", *Ref);
					}
					if (const auto Cull = States.GetRenderState(D3DRS_CULLMODE))
					{
						ImGui::Text("Cull %s", *Cull == D3DCULL_NONE ? "none" : (*Cull == D3DCULL_CW ? "CW" : "CCW"));
					}
				}
				if (Pass->T)
				{
					for (const auto& [Slot, Texture] : *Pass->T)
					{
						if (!Texture || !Texture->cName.size())
						{
							continue;
						}
						ImGui::PushID(int(Slot));
						if (ImGui::TreeNode(Texture._get(), "[%u] %s", Slot, *Texture->cName))
						{
							DrawSurfaceTexture(*Texture, nullptr);
							ImGui::TreePop();
						}
						ImGui::PopID();
					}
				}
				ImGui::PopID();
			}
			ImGui::PopID();
		}
	}
}

void CResourceManager::DrawLevelMaterial(u32 Index, const LevelSurfaceHit& Hit)
{
	const auto It = std::lower_bound(Materials.begin(), Materials.end(), Index, [](const LevelMaterial& Material, u32 Id)
	{
		return Material.Index < Id;
	});
	if (It == Materials.end() || It->Index != Index)
	{
		ImGui::TextDisabled("No level material record");
		return;
	}

	const auto Resolved = ResolveMaterial(*It);
	ImGui::TextWrapped("Level textures [%u]   %s", Index, It->Textures.c_str());
	if (Resolved != It->Textures)
	{
		ImGui::TextWrapped("Profile material   %s", Resolved.c_str());
	}

	DrawSurfaceMaterial(It->ShaderName.c_str(), Resolved.c_str(), Hit);
}

void CResourceManager::DrawSurfaceMaterial(const char* ShaderName, const char* Textures, const LevelSurfaceHit& Hit)
{
	if (*ShaderName)
	{
		ImGui::TextWrapped("Shader   %s", ShaderName);
		if (ImGui::SmallButton("Copy shader"))
		{
			ImGui::SetClipboardText(ShaderName);
		}
	}
	if (!*Textures)
	{
		ImGui::TextDisabled("No base texture. Check shader passes.");
		return;
	}
	sh_list Names;
	_ParseList(Names, Textures);
	if (Names.empty() || !Names[0].size())
	{
		return;
	}
	const auto& Base = Names[0];
	const auto* File = ResolveTexture(*Base);
	ImGui::TextWrapped("Base   %s", File);
	if (ImGui::SmallButton("Copy texture path"))
	{
		ImGui::SetClipboardText(File);
	}

	{
		xrCriticalSectionGuard Guard(creationGuard);
		const auto Found = m_textures.find(*Base);
		if (Found != m_textures.end())
		{
			DrawSurfaceTexture(*Found->second, &Hit);
		}
		else
		{
			ImGui::TextDisabled("Base texture is not bound");
		}
	}

	const auto& Descriptions = m_textures_description;
	const auto Bump = Descriptions.GetBumpName(Base);
	ImGui::Text("Material %.3f   PBR %s   Steep parallax %s", Descriptions.GetMaterial(Base),
		Descriptions.UsePBRTexures(Base) ? "on" : "off", Descriptions.UseSteepParallax(Base) ? "on" : "off");
	ImGui::TextWrapped("Bump   %s", Bump.size() ? ResolveTexture(*Bump) : "-");
	const char* Detail = nullptr;
	RHIShaderConstant::Setup* Handler = nullptr;
	if (Descriptions.GetDetailTexture(Base, Detail, Handler) && Detail)
	{
		ImGui::TextWrapped("Detail   %s", ResolveTexture(Detail));
		if (const auto* Scale = CTextureDescrMngr::GetDetailScale(Handler))
		{
			ImGui::Text("Detail scale   %.3f", *Scale);
		}
	}
	if (const auto* Options = Descriptions.GetShaderExternal(Base))
	{
		for (const auto& [Name, Value] : *Options)
		{
			ImGui::TextWrapped("%s = %s", Name.c_str(), Value.c_str());
		}
	}
}

void LevelSurfacePicker::DrawMaterial(const LevelSurfaceHit& Hit)
{
	const Shader* Material = nullptr;
	if (Hit.Source != SurfaceSource::Level)
	{
		Material = Dynamic.DrawMaterial(Hit);
	}
	else if (Hit.Visual < RImplementation.Visuals.size())
	{
		const auto* Visual = RImplementation.Visuals[Hit.Visual];
		dxRenderDeviceRender::Instance().Resources->DrawLevelMaterial(Visual->LevelShaderId, Hit);
		Material = Visual->shader._get();
	}
	if (Material && ImGui::CollapsingHeader("Shader passes and textures"))
	{
		DrawSurfacePasses(*Material);
	}
}
