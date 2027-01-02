#include "stdafx.h"
#include "../../xrRHI/D3D11/MemoryStats.h"
#include "SpotShadowRecording.h"
#include "SpotShadowDetails.h"
#include "../xrRender/SkeletonX.h"
#include "../xrRender/FTreeVisual.h"

#include "../../xrCore/Platform/PlatformAPI.h"
#include <algorithm>
#include <atomic>
#include <cstring>
#include <memory>
#include <numeric>
#include <span>
#include <thread>
#include <tuple>
#include <type_traits>

extern float r_ssaGLOD_start, r_ssaGLOD_end;

namespace SpotShadowCommands
{
// Keep the same evaluation order as R_xforms::set_W. Inlining this into the
// batch loop under /fp:fast can change depth at silhouette edges.
static ICN void BuildShadowTransform(const Fmatrix& View, const Fmatrix& World, const Fmatrix& Projection,
	Fmatrix& WorldView, Fmatrix& WorldViewProjection)
{
	WorldView.mul_43(View, World);
	WorldViewProjection.mul(Projection, WorldView);
}

// The graph stores native shader pointers, including multiple variants of the same source.
constexpr GUID PixelShaderTag{0x90fb6227, 0x42ea, 0x40ae, {0x80, 0x5c, 0x0a, 0x87, 0xb3, 0xfb, 0xbf, 0x52}};
constexpr u32 NoBinding = u32(-1);

struct PixelBindings
{
	u32 Texture = NoBinding;
	u32 Sampler = NoBinding;
	u32 AlphaOffset = NoBinding;
	u32 BufferSize = 0;
};

bool ReadPixelBindings(ID3D11PixelShader* Shader, PixelBindings& Bindings)
{
	if (!Shader)
	{
		return true;
	}
	UINT Size = sizeof(Bindings);
	return SUCCEEDED(Shader->GetPrivateData(PixelShaderTag, &Size, &Bindings));
}

bool ReadAlphaReference(ID3D11ShaderReflection& Reflection, const char* Name, PixelBindings& Bindings)
{
	auto* Buffer = Reflection.GetConstantBufferByName(Name);
	D3D11_SHADER_BUFFER_DESC BufferDesc{};
	if (!Buffer || FAILED(Buffer->GetDesc(&BufferDesc)) || BufferDesc.Size > D3D11_REQ_CONSTANT_BUFFER_ELEMENT_COUNT * 16)
	{
		return false;
	}

	for (u32 Index = 0; Index < BufferDesc.Variables; ++Index)
	{
		auto* Variable = Buffer->GetVariableByIndex(Index);
		D3D11_SHADER_VARIABLE_DESC Desc{};
		if (!Variable || FAILED(Variable->GetDesc(&Desc)))
		{
			return false;
		}
		if (!(Desc.uFlags & D3D_SVF_USED))
		{
			continue;
		}

		D3D11_SHADER_TYPE_DESC Type{};
		if (Bindings.AlphaOffset != NoBinding || xr_strcmp(Desc.Name, "def_aref") != 0 ||
			FAILED(Variable->GetType()->GetDesc(&Type)) || Type.Class != D3D_SVC_SCALAR ||
			Type.Type != D3D_SVT_FLOAT || Type.Elements || Desc.Size != sizeof(float) ||
			Desc.StartOffset + sizeof(float) > BufferDesc.Size)
		{
			return false;
		}
		Bindings.AlphaOffset = Desc.StartOffset;
	}
	Bindings.BufferSize = BufferDesc.Size;
	return Bindings.AlphaOffset != NoBinding;
}

template <class T>
struct ComRelease
{
	void operator()(T* Object) const { Object->Release(); }
};

template <class T>
using ComOwner = std::unique_ptr<T, ComRelease<T>>;

template <class T>
ComOwner<T> Retain(T* Object)
{
	if (Object)
	{
		Object->AddRef();
	}
	return ComOwner<T>(Object);
}

struct ShadowGeometryBinding
{
	ComOwner<ID3D11InputLayout> Layout;
	ComOwner<ID3D11Buffer> Vertex;
	ComOwner<ID3D11Buffer> Index;
	u32 Stride;
};

using GeometryBindingMap = xr_hash_map<const SGeometry*, ShadowGeometryBinding>;
using ShaderGeometryBindings = xr_hash_map<const SVS*, GeometryBindingMap>;

using StaticShadowDrawList = SubspaceCapture::StaticShadowDrawList;
using MatrixShadowDrawList = SubspaceCapture::MatrixShadowDrawList;

struct ShadowMaterial
{
	ComOwner<ID3D11VertexShader> VertexShader;
	ComOwner<ID3D11PixelShader> PixelShader;
	ComOwner<ID3D11ShaderResourceView> Texture;
	ComOwner<ID3D11SamplerState> Sampler;
	PixelBindings Pixel;
	ComOwner<ID3D11RasterizerState> Rasterizer;
	ComOwner<ID3D11DepthStencilState> Depth;
	ComOwner<ID3D11BlendState> Blend;
	u16 MatrixOffset = 0;
	u32 BufferSize = 0;
	u16 BoneOffset = 0;
	u32 BoneSize = 0;
	SpotShadowTreeBindings Tree;
};

using ShadowMaterialKey = std::tuple<const SVS*, ID3DPixelShader*, const dx10State*, const STextureList*>;
using ShadowMaterials = xr_map<ShadowMaterialKey, ShadowMaterial>;

struct ShadowBatch
{
	const ShadowMaterial* Material = nullptr;
	u32 FirstDraw = 0;
	u32 DrawCount = 0;
	u32 FirstBinding = NoBinding;
	u32 FirstTree = NoBinding;
	u32 Vertices = 0;
	u32 Primitives = 0;
	u32 ProgressiveSkinnedDraws = 0;
	bool Matrix = false;
};

struct ShadowDrawStats
{
	u32 Draws = 0;
	u32 Vertices = 0;
	u32 Primitives = 0;
	u32 PreparedStaticDraws = 0;
	u32 TreeDraws = 0;
	u32 TreeVertices = 0;
	u32 MatrixDraws = 0;
	u32 PreparedMatrixDraws = 0;
	u32 SkinnedDraws = 0;
	u32 SkinnedVertices = 0;
	u32 ProgressiveSkinnedDraws = 0;

	void Add(const ShadowDrawStats& Other)
	{
		Draws += Other.Draws;
		Vertices += Other.Vertices;
		Primitives += Other.Primitives;
		PreparedStaticDraws += Other.PreparedStaticDraws;
		TreeDraws += Other.TreeDraws;
		TreeVertices += Other.TreeVertices;
		MatrixDraws += Other.MatrixDraws;
		PreparedMatrixDraws += Other.PreparedMatrixDraws;
		SkinnedDraws += Other.SkinnedDraws;
		SkinnedVertices += Other.SkinnedVertices;
		ProgressiveSkinnedDraws += Other.ProgressiveSkinnedDraws;
	}
};

struct ShadowTile
{
	light* Light;
	float Range;
	u32 Size;
	bool DrawDetails = false;
	Fvector DetailPosition;
	float DetailRangeSquared = 0.f;
	Fmatrix View;
	Fmatrix Projection;
	D3D11_VIEWPORT Viewport;
	u32 FirstBatch = 0;
	u32 BatchCount = 0;
	u32 MatrixBatchCount = 0;
	R_dsgraph::RecordedDrawGroups Recorded;
	xr_shared_ptr<const SubspaceCapture::StaticShadowDrawList> StaticDraws;
	xr_shared_ptr<const MatrixShadowDrawList> MatrixDraws;
	struct WorldPose
	{
		xr_shared_ptr<const xr_vector<Fmatrix>> Palette;
		bool Visible = true;
	};
	xr_vector<WorldPose> WorldPoses;
	u32 MatrixDrawCount = 0;
	bool PreparedMatrix = false;
	bool PreparedStatic = false;
	ShadowDrawStats Stats;
	ShadowDrawStats MatrixStats;
	ComOwner<ID3D11CommandList> MatrixCommands;
};

struct ShadowDetailTile
{
	u32 TileIndex;
	bool Expired = false;
	SpotShadowDetails::DrawStats Stats;
	ComOwner<ID3D11CommandList> Commands;
};

struct ShadowPage
{
	bool Expired = false;
	xr_hash_map<const light*, u32> DetailIndices;
	xr_vector<u32> Tiles;
	SpotShadowRecording::PagePlayback Playback;
	xr_vector<u32> MatrixTiles;
	ShadowDrawStats Stats;
	ComOwner<ID3D11CommandList> CommandList;
};

bool HasExpiredVisuals(const ShadowTile& Tile)
{
	const auto Visuals = std::span(Tile.MatrixDraws->Visuals).first(Tile.MatrixDrawCount);
	return std::ranges::any_of(Visuals, [](const MatrixShadowDrawList::Lifetime& Visual) {
		return Visual.Visual.expired() || Visual.Root.expired();
	});
}

enum class BatchRejection
{
	None,
	ShaderStages,
	VertexShader,
	PixelShader,
	PipelineState,
	Texture,
	Scissor,
	Stencil,
	Blend,
	Geometry,
	InputLayout,
	DynamicGeometry,
	Count
};

template <class T>
void RetainIfChanged(ComOwner<T>& Slot, T* Object)
{
	if (Slot.get() != Object)
		Slot = Retain(Object);
}

BatchRejection CaptureTexture(ShadowMaterial& Material, const dx10State& State, STextureList* Textures)
{
	if (Material.Pixel.Texture != NoBinding)
	{
		if (!Textures)
		{
			return BatchRejection::Texture;
		}
		const auto Entry = std::find_if(Textures->begin(), Textures->end(), [&](const auto& Binding) {
			return Binding.first == CTexture::rstPixel + Material.Pixel.Texture;
		});
		auto* Source = Entry != Textures->end() && Entry->second ? Entry->second._get()->GetLoadedStaticView() : nullptr;
		RetainIfChanged(Material.Texture, Source ? static_cast<ID3D11ShaderResourceView*>(Source->GetRawSRV()) : nullptr);
		RetainIfChanged(Material.Sampler, State.GetPixelSampler(Material.Pixel.Sampler));
		if (!Material.Texture || !Material.Sampler)
		{
			return BatchRejection::Texture;
		}
	}
	return BatchRejection::None;
}

BatchRejection CaptureMaterial(ShadowMaterial& Material, const SVS& Shader, ID3DPixelShader* Pixel, const dx10State& State, STextureList* Textures)
{
	ID3D11RasterizerState* Rasterizer;
	ID3D11DepthStencilState* Depth;
	ID3D11BlendState* Blend;
	if (!Shader.vs || !Shader.signature || !Shader.signature->signature)
	{
		return BatchRejection::VertexShader;
	}
	switch (State.GetDepthOnlyStates(Rasterizer, Depth, Blend))
	{
		case dx10State::DepthOnlyState::Missing:
			return BatchRejection::PipelineState;
		case dx10State::DepthOnlyState::Scissor:
			return BatchRejection::Scissor;
		case dx10State::DepthOnlyState::Stencil:
			return BatchRejection::Stencil;
		case dx10State::DepthOnlyState::Blend:
			return BatchRejection::Blend;
		case dx10State::DepthOnlyState::Compatible:
			break;
	}

	if (!ReadPixelBindings(Pixel, Material.Pixel))
	{
		return BatchRejection::PixelShader;
	}

	Material.VertexShader = Retain(Shader.vs);
	Material.PixelShader = Retain(Pixel);
	Material.Rasterizer = Retain(Rasterizer);
	Material.Depth = Retain(Depth);
	Material.Blend = Retain(Blend);
	Material.MatrixOffset = Shader.SpotShadowMatrixOffset;
	Material.BufferSize = Shader.SpotShadowBufferSize;
	Material.BoneOffset = Shader.SpotShadowBoneOffset;
	Material.BoneSize = Shader.SpotShadowBoneBufferSize;
	Material.Tree = Shader.SpotShadowTree;
	return CaptureTexture(Material, State, Textures);
}

BatchRejection BindGeometry(const SVS& Shader, GeometryBindingMap& Bindings, const SGeometry* Geometry, const ShadowGeometryBinding*& Binding)
{
	auto Entry = Bindings.find(Geometry);
	if (Entry == Bindings.end())
	{
		if (!Geometry || !Geometry->dcl)
		{
			return BatchRejection::Geometry;
		}
		ID3D11InputLayout* Layout = nullptr;
		if (FAILED(Geometry->dcl->GetOrCreateInputLayout(Shader, Geometry->vb_stride, Layout)) || !Layout)
		{
			return BatchRejection::InputLayout;
		}

		auto* Vertex = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry->vb));
		auto* Index = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry->ib));
		if (!Vertex || !Index)
		{
			return BatchRejection::Geometry;
		}
		Entry = Bindings.emplace(Geometry, ShadowGeometryBinding{Retain(Layout), Retain(Vertex), Retain(Index), Geometry->vb_stride}).first;
	}
	Binding = &Entry->second;
	return BatchRejection::None;
}

struct StaticDrawRange
{
	SGeometry* Geometry;
	u32 BaseVertex;
	u32 VertexCount;
	u32 FirstIndex;
	u32 PrimitiveCount;
};

u32 AddGeometryBinding(xr_vector<const SGeometry*>& Geometry, u32 FirstBinding, const SGeometry* Mesh)
{
	const auto First = Geometry.begin() + FirstBinding;
	const auto Binding = std::find(First, Geometry.end(), Mesh);
	const auto Index = u32(Binding - First);
	if (Binding == Geometry.end())
	{
		Geometry.push_back(Mesh);
	}
	return Index;
}

BatchRejection BuildMatrixGroup(MatrixShadowDrawList& List, MatrixShadowDrawList::Group& Group, const SubspaceCapture::Graph& Graph, float LodStart, float LodEnd)
{
	const auto& Items = *Group.Items;
	if (!Items.particles.empty())
	{
		return BatchRejection::DynamicGeometry;
	}
	const auto& Shader = *Group.Material.VertexShader;
	for (const auto& Item : Items.visuals)
	{
		const auto Entry = Graph.Visuals.find(Item.pVisual);
		if (Entry == Graph.Visuals.end() || !Entry->second.ShadowMesh.Geometry || Item.pObject)
		{
			return BatchRejection::DynamicGeometry;
		}
		const auto& Snapshot = Entry->second;
		const auto& Mesh = Snapshot.ShadowMesh;
		if ((Mesh.BoneCount != 0) != (Shader.SpotShadowBoneCapacity != 0) ||
			(Mesh.BoneCount && (!Snapshot.Pose || Mesh.BoneCount > Snapshot.Pose->size() || Mesh.BoneCount > Shader.SpotShadowBoneCapacity)))
		{
			return BatchRejection::DynamicGeometry;
		}

		u32 VertexCount = Mesh.VertexCount;
		u32 FirstIndex = Mesh.FirstIndex;
		u32 PrimitiveCount = Mesh.PrimitiveCount;
		if (Mesh.LodWindows)
		{
			List.HasProgressive = true;
			const float Lod = _sqrt(clampr((Item.ssa - LodEnd) / (LodStart - LodEnd), 0.f, 1.f));
			if (!(Lod >= 0.f))
			{
				return BatchRejection::DynamicGeometry;
			}
			const auto& Windows = *Mesh.LodWindows;
			const auto& Window = Windows[CSkeletonX::SelectLodWindow(Lod, u32(Windows.size()))];
			VertexCount = Window.num_verts;
			FirstIndex = Window.offset;
			PrimitiveCount = Window.num_tris;
			++Group.ProgressiveDraws;
		}
		if (!PrimitiveCount || !Mesh.Geometry->dcl)
		{
			return BatchRejection::Geometry;
		}
		const u32 Binding = AddGeometryBinding(List.Geometry, Group.FirstBinding, Mesh.Geometry._get());
		List.Draws.push_back({Binding, Mesh.BaseVertex, FirstIndex, PrimitiveCount});
		List.Poses.push_back({Item.Matrix, Mesh.BoneCount ? Snapshot.Pose : nullptr, Mesh.BoneCount,
			Mesh.BoneCount ? static_cast<const CSkeletonX*>(Item.pVisual) : nullptr});
		List.Visuals.push_back({Snapshot.Visual, Snapshot.Root});
		Group.Vertices += VertexCount;
		Group.Primitives += PrimitiveCount;
	}
	return BatchRejection::None;
}

bool IsEmpty(const R_dsgraph::mapNormalItems& Items)
{
	return Items.empty();
}

bool IsEmpty(const R_dsgraph::mapMatrixItems& Items)
{
	return Items.visuals.empty() && Items.particles.empty();
}

template <class Passes, class Visitor>
BatchRejection VisitShadowGroups(Passes& GraphPasses, Visitor Visit)
{
	for (auto& Pass : GraphPasses)
	{
		for (auto& Vs : Pass)
		{
			for (auto& Gs : Vs.val)
			{
				for (auto& Ps : Gs.val)
				{
					for (auto& Constants : Ps.val.mapCS)
					{
						for (auto& State : Constants.val)
						{
							for (auto& Textures : State.val)
							{
								if (IsEmpty(Textures.val))
								{
									continue;
								}
								const SubspaceCapture::ShadowGroupMaterial Material{
									Vs.key, Ps.key, State.key, Textures.key, Gs.key || Ps.val.hs || Ps.val.ds};
								const auto Rejection = Visit(Material, Textures.val);
								if (Rejection != BatchRejection::None)
								{
									return Rejection;
								}
							}
						}
					}
				}
			}
		}
	}
	return BatchRejection::None;
}

BatchRejection CheckGroupMaterial(const SubspaceCapture::ShadowGroupMaterial& Material)
{
	if (Material.AdditionalStages)
	{
		return BatchRejection::ShaderStages;
	}
	if (!Material.VertexShader || (Material.VertexShader->SpotShadowMatrixOffset == u16(-1) && !Material.VertexShader->SpotShadowTree.IsValid()))
	{
		return BatchRejection::VertexShader;
	}
	return Material.State ? BatchRejection::None : BatchRejection::PipelineState;
}

void BuildStaticDrawList(StaticShadowDrawList& List, SubspaceCapture::Graph& Graph, float LodStart, float LodEnd)
{
	List.Groups.clear();
	List.Draws.clear();
	List.Geometry.clear();
	List.TreeTransforms.clear();
	List.HasProgressive = false;
	VisitShadowGroups(Graph.mapNormalPasses[0], [&](const auto& Material, const R_dsgraph::mapNormalItems& Items) {
		auto& Group = List.Groups.emplace_back();
		Group.Material = Material;
		Group.Items = &Items;
		const auto Rejection = CheckGroupMaterial(Material);
		if (Rejection != BatchRejection::None)
		{
			return Rejection;
		}
		if (Material.VertexShader->SpotShadowBoneCapacity)
		{
			return BatchRejection::VertexShader;
		}

		const bool IsTreeShader = Material.VertexShader->SpotShadowTree.IsValid();
		Group.FirstDraw = u32(List.Draws.size());
		Group.FirstBinding = u32(List.Geometry.size());
		Group.FirstTree = IsTreeShader ? u32(List.TreeTransforms.size()) : NoBinding;
		for (const auto& Item : Items)
		{
			StaticDrawRange Range{Item.geom, Item.vBase, Item.vCount, Item.iBase, Item.pCount};
			const u32 Type = !Item.geom && Item.pVisual ? Item.pVisual->Type : MT_NORMAL;
			const bool Progressive = Type == MT_PROGRESSIVE || Type == MT_TREE_PM;
			List.HasProgressive |= Progressive;
			const float Lod = Progressive ? _sqrt(clampr((Item.ssa - LodEnd) / (LodStart - LodEnd), 0.f, 1.f)) : 1.f;
			if (IsTreeShader)
			{
				Range = {};
				if (Type == MT_TREE_ST || Type == MT_TREE_PM)
				{
					const auto& Tree = static_cast<const FTreeVisual&>(*Item.pVisual);
					const auto TreeRange = Tree.GetDrawRangeForLod(Lod);
					Range = {Tree.rm_geom._get(), Tree.vBase, TreeRange.VertexCount, TreeRange.FirstIndex, TreeRange.PrimitiveCount};
					List.TreeTransforms.emplace_back().transpose(Tree.GetShadowTransform());
				}
			}
			else if (Type == MT_PROGRESSIVE)
			{
				static_cast<const FProgressive*>(Item.pVisual)->GetShadowDraw(Lod, Range.Geometry, Range.BaseVertex, Range.VertexCount, Range.FirstIndex, Range.PrimitiveCount);
			}
			if (!Range.Geometry || !Range.Geometry->dcl || !Range.PrimitiveCount)
			{
				List.Draws.resize(Group.FirstDraw);
				List.Geometry.resize(Group.FirstBinding);
				if (IsTreeShader)
				{
					List.TreeTransforms.resize(Group.FirstTree);
				}
				return BatchRejection::Geometry;
			}
			const u32 Binding = AddGeometryBinding(List.Geometry, Group.FirstBinding, Range.Geometry);
			List.Draws.push_back({Binding, Range.BaseVertex, Range.FirstIndex, Range.PrimitiveCount});
			Group.Vertices += Range.VertexCount;
			Group.Primitives += Range.PrimitiveCount;
		}
		Group.DrawCount = u32(List.Draws.size()) - Group.FirstDraw;
		Group.BindingCount = u32(List.Geometry.size()) - Group.FirstBinding;
		return BatchRejection::None;
	});
}

void BuildMatrixDrawList(MatrixShadowDrawList& List, SubspaceCapture::Graph& Graph, float LodStart, float LodEnd)
{
	List.Groups.clear();
	List.Draws.clear();
	List.Poses.clear();
	List.Visuals.clear();
	List.Geometry.clear();
	List.HasProgressive = false;
	VisitShadowGroups(Graph.MatrixPasses[0], [&](const auto& Material, const R_dsgraph::mapMatrixItems& Items) {
		auto& Group = List.Groups.emplace_back();
		Group.Material = Material;
		Group.Items = &Items;
		const auto MaterialRejection = CheckGroupMaterial(Material);
		if (MaterialRejection != BatchRejection::None)
		{
			return MaterialRejection;
		}

		if (Material.VertexShader->SpotShadowTree.IsValid())
		{
			return BatchRejection::VertexShader;
		}
		Group.FirstDraw = u32(List.Draws.size());
		Group.FirstBinding = u32(List.Geometry.size());
		const auto Rejection = BuildMatrixGroup(List, Group, Graph, LodStart, LodEnd);
		if (Rejection != BatchRejection::None)
		{
			Group.InvalidRange = Rejection == BatchRejection::Geometry;
			List.Draws.resize(Group.FirstDraw);
			List.Poses.resize(Group.FirstDraw);
			List.Visuals.resize(Group.FirstDraw);
			List.Geometry.resize(Group.FirstBinding);
			return Rejection;
		}
		Group.DrawCount = u32(List.Draws.size()) - Group.FirstDraw;
		Group.BindingCount = u32(List.Geometry.size()) - Group.FirstBinding;
		return BatchRejection::None;
	});
}

BatchRejection BindMaterial(ShadowBatch& Batch, ShadowMaterials& Materials, const SubspaceCapture::ShadowGroupMaterial& Group)
{
	const auto Rejection = CheckGroupMaterial(Group);
	if (Rejection != BatchRejection::None)
	{
		return Rejection;
	}

	const ShadowMaterialKey Key{Group.VertexShader, Group.PixelShader, Group.State, Group.Textures};
	auto Material = Materials.find(Key);
	if (Material == Materials.end())
	{
		ShadowMaterial Captured;
		const auto MaterialRejection = CaptureMaterial(Captured, *Group.VertexShader, Group.PixelShader, *Group.State, Group.Textures);
		if (MaterialRejection != BatchRejection::None)
		{
			return MaterialRejection;
		}
		Material = Materials.emplace(Key, std::move(Captured)).first;
	}
	Batch.Material = &Material->second;
	return BatchRejection::None;
}

void CommitBatch(ShadowTile& Tile, ShadowBatch&& Batch, xr_vector<ShadowBatch>& Batches)
{
	Tile.Stats.Draws += Batch.DrawCount;
	if (Batch.Matrix)
	{
		Tile.Stats.MatrixDraws += Batch.DrawCount;
		Tile.Stats.ProgressiveSkinnedDraws += Batch.ProgressiveSkinnedDraws;
		if (Tile.PreparedMatrix)
		{
			Tile.Stats.PreparedMatrixDraws += Batch.DrawCount;
		}
		if (Batch.Material->BoneSize)
		{
			Tile.Stats.SkinnedDraws += Batch.DrawCount;
			Tile.Stats.SkinnedVertices += Batch.Vertices;
		}
	}
	else
	{
		if (Tile.PreparedStatic)
		{
			Tile.Stats.PreparedStaticDraws += Batch.DrawCount;
		}
		if (Batch.FirstTree != NoBinding)
		{
			Tile.Stats.TreeDraws += Batch.DrawCount;
			Tile.Stats.TreeVertices += Batch.Vertices;
		}
	}
	Tile.Stats.Vertices += Batch.Vertices;
	Tile.Stats.Primitives += Batch.Primitives;
	Batches.push_back(std::move(Batch));
}

BatchRejection BindPreparedGeometry(ShadowBatch& Batch, const SVS& Shader, ShaderGeometryBindings& Bindings, std::span<const SGeometry* const> Geometry, xr_vector<const ShadowGeometryBinding*>& PreparedBindings)
{
	Batch.FirstBinding = u32(PreparedBindings.size());
	auto& ShaderBindings = Bindings[&Shader];
	for (const auto* Mesh : Geometry)
	{
		const ShadowGeometryBinding* Binding;
		const auto Rejection = BindGeometry(Shader, ShaderBindings, Mesh, Binding);
		if (Rejection != BatchRejection::None)
		{
			PreparedBindings.resize(Batch.FirstBinding);
			return Rejection;
		}
		PreparedBindings.push_back(Binding);
	}
	return BatchRejection::None;
}

BatchRejection CollectPreparedStaticDraws(ShadowTile& Tile, SubspaceCapture::Graph& Graph, ShaderGeometryBindings& Bindings, ShadowMaterials& Materials, xr_vector<ShadowBatch>& Batches, xr_vector<const ShadowGeometryBinding*>& PreparedBindings)
{
	const bool LodMatches = Graph.SpotLodStart == r_ssaGLOD_start && Graph.SpotLodEnd == r_ssaGLOD_end;
	if (Graph.SpotStaticDraws && (!Graph.SpotStaticDraws->HasProgressive || LodMatches))
	{
		Tile.StaticDraws = Graph.SpotStaticDraws;
		Tile.PreparedStatic = true;
	}
	else
	{
		if (std::ranges::none_of(Graph.mapNormalPasses[0], [](auto& Pass) { return Pass.size() != 0; }))
		{
			return BatchRejection::None;
		}
		auto List = xr_make_shared<StaticShadowDrawList>();
		BuildStaticDrawList(*List, Graph, r_ssaGLOD_start, r_ssaGLOD_end);
		Tile.StaticDraws = std::move(List);
	}
	const auto& List = *Tile.StaticDraws;
	for (const auto& Group : List.Groups)
	{
		// A zero draw count marks where BuildStaticDrawList stopped. Keep that rejection so
		// the immediate pass draws the remaining static casters before caching depth.
		if (Graph.SeparateTreeShadows && Group.DrawCount && Group.Material.VertexShader && Group.Material.VertexShader->UsesTreeWind)
		{
			continue;
		}
		ShadowBatch Batch;
		const auto Rejection = BindMaterial(Batch, Materials, Group.Material);
		if (Rejection != BatchRejection::None)
		{
			return Rejection;
		}
		const auto& Shader = *Group.Material.VertexShader;
		if (Shader.SpotShadowBoneCapacity)
		{
			return BatchRejection::VertexShader;
		}
		if (!Group.DrawCount)
		{
			return BatchRejection::Geometry;
		}

		const auto Geometry = std::span(List.Geometry).subspan(Group.FirstBinding, Group.BindingCount);
		const auto GeometryRejection = BindPreparedGeometry(Batch, Shader, Bindings, Geometry, PreparedBindings);
		if (GeometryRejection != BatchRejection::None)
		{
			return GeometryRejection;
		}
		Batch.FirstDraw = Group.FirstDraw;
		Batch.FirstTree = Group.FirstTree;
		Batch.DrawCount = Group.DrawCount;
		Batch.Vertices = Group.Vertices;
		Batch.Primitives = Group.Primitives;
		Tile.Recorded.Static.insert(Group.Items);
		CommitBatch(Tile, std::move(Batch), Batches);
	}
	return BatchRejection::None;
}

void CaptureWorldPoses(ShadowTile& Tile, const MatrixShadowDrawList& List)
{
	if (CKinematics::ReadWorldRenderPose)
	{
		for (size_t Index = 0; Index < List.Poses.size(); ++Index)
		{
			const auto& Pose = List.Poses[Index];
			const auto& Lifetime = List.Visuals[Index];
			if (Pose.Mesh && !Lifetime.Visual.expired() && !Lifetime.Root.expired())
			{
				const auto* Skeleton = Pose.Mesh->GetSkeleton();
				if (const auto* Selected = Skeleton ? Skeleton->GetWorldRenderPose() : nullptr)
				{
					// Most snapshots already reference the visible, published world palette.
					const bool Visible = Pose.Mesh->IsVisibleInWorldPose(*Selected);
					if (Visible && Pose.Bones.get() == &Selected->Skin)
						continue;
					if (Tile.WorldPoses.empty())
						Tile.WorldPoses.resize(List.Poses.size());
					auto& Override = Tile.WorldPoses[Index];
					Override.Palette = Skeleton->ShareWorldRenderPalette();
					Override.Visible = Visible;
				}
			}
		}
	}
}

// A late recorder may outlive the scene graph. Pin native buffers, shader and
// declaration on the render thread. Group item pointers are opaque skip keys.
// No texture, mesh, skeleton or graph is accessed by the cascade worker.
struct SunInputs
{
	struct Group
	{
		u32 Index;
		ref_vs Shader;
		ShadowMaterial Material;

		BatchRejection Capture(const SubspaceCapture::ShadowGroupMaterial& Source)
		{
			// Native pipeline states are immutable. Compare retained objects, never
			// engine addresses alone. Textures and sampler slots can change each frame.
			ID3D11RasterizerState* Rasterizer;
			ID3D11DepthStencilState* Depth;
			ID3D11BlendState* Blend;
			if (Shader._get() == Source.VertexShader && Material.VertexShader.get() == Shader->vs &&
				Material.PixelShader.get() == Source.PixelShader && Source.State->GetNativePassStates(Rasterizer, Depth, Blend) &&
				Material.Rasterizer.get() == Rasterizer && Material.Depth.get() == Depth && Material.Blend.get() == Blend)
			{
				return CaptureTexture(Material, *Source.State, Source.Textures);
			}

			Shader._set(const_cast<SVS*>(Source.VertexShader));
			Material = {};
			return CaptureMaterial(Material, *Shader, Source.PixelShader, *Source.State, Source.Textures);
		}
	};

	struct Geometry
	{
		ref_declaration Declaration;
		ShadowGeometryBinding Binding;
	};

	xr_vector<Group> Groups;
	xr_vector<Geometry> Meshes;
	BatchRejection Rejection = BatchRejection::None;

	template <class ListType>
	void Capture(const ListType& List, bool SeparateWind)
	{
		Groups.resize(List.Groups.size());
		Meshes.resize(List.Geometry.size());
		size_t GroupCount = 0;
		size_t MeshCount = 0;
		Rejection = BatchRejection::None;
		for (u32 Index = 0; Index < List.Groups.size(); ++Index)
		{
			const auto& Source = List.Groups[Index];
			const auto& Mat = Source.Material;
			if (!Source.DrawCount)
			{
				Rejection = BatchRejection::Geometry;
				break;
			}
			if (SeparateWind && Mat.VertexShader && Mat.VertexShader->UsesTreeWind)
				continue;
			Rejection = CheckGroupMaterial(Mat);
			if (Rejection != BatchRejection::None)
				break;

			auto& Input = Groups[GroupCount];
			Input.Index = Index;
			Rejection = Input.Capture(Mat);
			if (Rejection == BatchRejection::None)
			{
				for (const auto* Mesh : std::span(List.Geometry).subspan(Source.FirstBinding, Source.BindingCount))
				{
					auto* Vertex = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Mesh->vb));
					auto* Indices = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Mesh->ib));
					if (!Vertex || !Indices || !Mesh->dcl)
					{
						Rejection = BatchRejection::Geometry;
						break;
					}
					auto& Item = Meshes[MeshCount++];
					if (Item.Declaration._get() != Mesh->dcl._get())
						Item.Declaration = Mesh->dcl;
					RetainIfChanged(Item.Binding.Vertex, Vertex);
					RetainIfChanged(Item.Binding.Index, Indices);
					Item.Binding.Stride = Mesh->vb_stride;
				}
			}
			if (Rejection != BatchRejection::None)
				break;
			++GroupCount;
		}
		Groups.resize(GroupCount);
		Meshes.resize(MeshCount);
	}

	template <class ListType>
	BatchRejection Build(ShadowTile& Tile, const ListType& List, xr_vector<ShadowBatch>& Batches,
		xr_vector<const ShadowGeometryBinding*>& PreparedBindings)
	{
		// A complete cascade never consumes a skip set. Only construct one if
		// the immediate renderer must draw a suffix of the original groups.
		const auto FirstBatch = Batches.size();
		const auto Partial = [&](BatchRejection Reason)
		{
			for (size_t Index = 0; Index < Batches.size() - FirstBatch; ++Index)
			{
				const auto* Items = List.Groups[Groups[Index].Index].Items;
				if constexpr (std::is_same_v<ListType, MatrixShadowDrawList>)
					Tile.Recorded.Matrix.insert(Items);
				else
					Tile.Recorded.Static.insert(Items);
			}
			return Reason;
		};

		u32 MeshIndex = 0;
		for (const auto& Input : Groups)
		{
			const auto& Source = List.Groups[Input.Index];
			ShadowBatch Batch;
			Batch.Material = &Input.Material;
			Batch.FirstBinding = u32(PreparedBindings.size());
			for (u32 Index = 0; Index < Source.BindingCount; ++Index)
			{
				auto& Item = Meshes[MeshIndex++];
				auto& Binding = Item.Binding;
				ID3D11InputLayout* Layout = nullptr;
				if (FAILED(Item.Declaration->GetOrCreateInputLayout(*Input.Shader, Binding.Stride, Layout)) || !Layout)
					return Partial(BatchRejection::InputLayout);
				RetainIfChanged(Binding.Layout, Layout);
				PreparedBindings.push_back(&Binding);
			}
			Batch.FirstDraw = Source.FirstDraw;
			Batch.DrawCount = Source.DrawCount;
			Batch.Vertices = Source.Vertices;
			Batch.Primitives = Source.Primitives;
			if constexpr (std::is_same_v<ListType, MatrixShadowDrawList>)
			{
				Batch.Matrix = true;
				Batch.ProgressiveSkinnedDraws = Source.ProgressiveDraws;
				Tile.MatrixDrawCount += Source.DrawCount;
			}
			else
			{
				Batch.FirstTree = Source.FirstTree;
			}
			CommitBatch(Tile, std::move(Batch), Batches);
		}
		return Rejection == BatchRejection::None ? Rejection : Partial(Rejection);
	}
};

bool SelectMatrixDraws(ShadowTile& Tile, SubspaceCapture::Graph& Graph)
{
	const bool LodMatches = Graph.SpotLodStart == r_ssaGLOD_start && Graph.SpotLodEnd == r_ssaGLOD_end;
	if (Graph.SpotMatrixDraws && (!Graph.SpotMatrixDraws->HasProgressive || LodMatches))
	{
		Tile.MatrixDraws = Graph.SpotMatrixDraws;
		Tile.PreparedMatrix = true;
	}
	else
	{
		if (std::ranges::none_of(Graph.MatrixPasses[0], [](auto& Pass) { return Pass.size() != 0; }))
		{
			return false;
		}
		auto List = xr_make_shared<MatrixShadowDrawList>();
		BuildMatrixDrawList(*List, Graph, r_ssaGLOD_start, r_ssaGLOD_end);
		Tile.MatrixDraws = std::move(List);
	}
	return true;
}

BatchRejection CollectPreparedMatrixDraws(ShadowTile& Tile, SubspaceCapture::Graph& Graph, ShaderGeometryBindings& Bindings, ShadowMaterials& Materials, xr_vector<ShadowBatch>& Batches, xr_vector<const ShadowGeometryBinding*>& PreparedBindings)
{
	if (!SelectMatrixDraws(Tile, Graph))
		return BatchRejection::None;

	const auto& List = *Tile.MatrixDraws;
	CaptureWorldPoses(Tile, List);
	for (const auto& Group : List.Groups)
	{
		ShadowBatch Batch;
		const auto Rejection = BindMaterial(Batch, Materials, Group.Material);
		if (Rejection != BatchRejection::None)
		{
			return Rejection;
		}
		if (!Group.DrawCount)
		{
			return Group.InvalidRange ? BatchRejection::Geometry : BatchRejection::DynamicGeometry;
		}

		const auto Geometry = std::span(List.Geometry).subspan(Group.FirstBinding, Group.BindingCount);
		const auto GeometryRejection = BindPreparedGeometry(Batch, *Group.Material.VertexShader, Bindings, Geometry, PreparedBindings);
		if (GeometryRejection != BatchRejection::None)
		{
			return GeometryRejection;
		}
		Batch.FirstDraw = Group.FirstDraw;
		Batch.DrawCount = Group.DrawCount;
		Batch.Vertices = Group.Vertices;
		Batch.Primitives = Group.Primitives;
		Batch.ProgressiveSkinnedDraws = Group.ProgressiveDraws;
		Batch.Matrix = true;
		Tile.MatrixDrawCount += Group.DrawCount;
		Tile.Recorded.Matrix.insert(Group.Items);
		CommitBatch(Tile, std::move(Batch), Batches);
	}
	return BatchRejection::None;
}

BatchRejection CollectTile(ShadowTile& Tile, SubspaceCapture::Graph& Graph, ShaderGeometryBindings& Bindings, ShadowMaterials& Materials, xr_vector<ShadowBatch>& Batches, xr_vector<const ShadowGeometryBinding*>& PreparedBindings)
{
	const auto StaticRejection = CollectPreparedStaticDraws(Tile, Graph, Bindings, Materials, Batches, PreparedBindings);
	Tile.Recorded.StaticComplete = StaticRejection == BatchRejection::None;
	const u32 FirstMatrixBatch = u32(Batches.size());
	const auto StaticStats = Tile.Stats;
	if (!Tile.Recorded.StaticComplete)
	{
		Tile.Stats = {};
	}

	const auto MatrixRejection = CollectPreparedMatrixDraws(Tile, Graph, Bindings, Materials, Batches, PreparedBindings);
	Tile.Recorded.MatrixComplete = MatrixRejection == BatchRejection::None;
	if (!Tile.Recorded.StaticComplete)
	{
		// Replay this matrix prefix after the immediate static draws in the same tile.
		Tile.MatrixStats = Tile.Stats;
		Tile.Stats = StaticStats;
		Tile.MatrixBatchCount = u32(Batches.size()) - FirstMatrixBatch;
	}
	Tile.BatchCount = u32(Batches.size()) - Tile.FirstBatch - Tile.MatrixBatchCount;
	return Tile.Recorded.StaticComplete ? MatrixRejection : StaticRejection;
}

} // namespace SpotShadowCommands

using namespace SpotShadowCommands;

void SubspaceCapture::BuildSpotStaticDraws(Graph& Input)
{
	PROF_EVENT("Render.Subspace.BuildSpotStaticDraws");
	// The recording worker can still hold a list from this graph bank after it has been retired.
	if (!Input.SpotStaticDraws || Input.SpotStaticDraws.use_count() != 1)
	{
		Input.SpotStaticDraws = xr_make_shared<StaticShadowDrawList>();
	}
	BuildStaticDrawList(*Input.SpotStaticDraws, Input, Input.SpotLodStart, Input.SpotLodEnd);
}

void SubspaceCapture::BuildSpotMatrixDraws(Graph& Input)
{
	PROF_EVENT("Render.Subspace.BuildSpotMatrixDraws");
	// A recorder may still be consuming the previous contents of this bank.
	if (!Input.SpotMatrixDraws || Input.SpotMatrixDraws.use_count() != 1)
	{
		Input.SpotMatrixDraws = xr_make_shared<MatrixShadowDrawList>();
	}
	BuildMatrixDrawList(*Input.SpotMatrixDraws, Input, Input.SpotLodStart, Input.SpotLodEnd);
}

class SpotShadowRecording::Frame
{
public:
	explicit Frame(Kind Type, u32 Lane = 2) : Type(Type), Lane(Lane)
	{
		ID3D11DeviceContext* Context = nullptr;
		if (FAILED(RDevice->CreateDeferredContext(0, &Context)))
		{
			Msg("! R4 %s shadow recording: cannot create a deferred context", Type == Kind::Sun ? "sun" : Type == Kind::Rain ? "rain" : "spot");
			return;
		}
		Deferred.reset(Context);
		NativeDevice = Retain(RDevice);

		Worker = std::jthread([this] { Run(); });
	}

	~Frame()
	{
		if (Worker.joinable())
		{
			State.wait(WorkState::Pending, std::memory_order_acquire);
			State.store(WorkState::Stopped, std::memory_order_release);
			State.notify_one();
			Worker.join();
		}
	}

	void Prepare(CRender& Renderer, const light_Package& Lights, int Mode, bool DetailsPrepared)
	{
		PROF_EVENT("Render.SpotShadow.Prepare");
		if (!Deferred || State.load(std::memory_order_acquire) == WorkState::Pending)
		{
			return;
		}

		PreparedFrame = Device.dwFrame;
		Async = Mode == 2;
		LayoutMatches = false;
		LayoutReady.store(false, std::memory_order_relaxed);
		ReadyPages.store(0, std::memory_order_relaxed);
		ReadyDetails.store(0, std::memory_order_relaxed);
		DetailTiles.clear();
		CaptureDetailInputs = Async && DetailsPrepared;
		{
			PROF_EVENT("Render.SpotShadow.Recycle");
			Pages.clear();
			Predicted.clear();
			Placements.clear();
			Tiles.clear();
			PreparedBindings.clear();
			Batches.clear();
			Materials.clear();
			Bindings.clear();
		}
		Coverage = {};
		AtlasSize = Renderer.o.smapsize;
#ifdef _EDITOR
		AlphaReference = 100 / 255.0f;
#else
		AlphaReference = ps_r2_def_aref_quality / 255.0f;
#endif

		if (!CaptureInputs(Renderer, Lights) || Tiles.empty())
		{
			return;
		}
		if (CaptureDetailInputs && std::ranges::any_of(Tiles, &ShadowTile::DrawDetails))
		{
			if (!Details)
			{
				Details = xr_make_unique<SpotShadowDetails>();
			}
			CaptureDetailInputs = Details->Capture(Renderer);
		}
		else
		{
			CaptureDetailInputs = false;
		}
		if (Coverage.Draws.TreeDraws)
		{
			TreeWind = FTreeVisual::CaptureShadowWind();
		}

		Color = Retain(static_cast<ID3D11RenderTargetView*>(Renderer.Target->rt_smap_surf->pRT->GetRawRTV()));
		Depth = Retain(static_cast<ID3D11DepthStencilView*>(Renderer.Target->rt_smap_depth->pZRT->GetRawDSV()));
		if (Async)
		{
			State.store(WorkState::Pending, std::memory_order_release);
			State.notify_one();
		}
		else
		{
			BuildAtlas();
			BuffersReady = PrepareBuffers();
		}
	}

	void PrepareDirectional(CRender& Renderer, std::span<SubspaceCapture::Graph* const> Graphs, u32 UpdateMask, u32 MatrixMask, bool Parallel = false)
	{
		PROF_EVENT("Render.DirectionalShadow.Prepare");
		if (!Deferred || State.load(std::memory_order_acquire) == WorkState::Pending)
		{
			return;
		}

		PreparedFrame = u32(-1);
		BuildOnWorker = Parallel;
		DirectionalExpired = false;
		DirectionalCommands.reset();
		SunMatrixTiles.clear();
		Tiles.clear();
		Tiles.resize(Graphs.size());
		TileOrder.clear();
		PreparedBindings.clear();
		Batches.clear();
		Materials.clear();
		Bindings.clear();
		DirectionalStats = {};
		AlphaReference = ps_r2_def_aref_quality / 255.0f;
		for (u32 Index = 0; Index < Graphs.size(); ++Index)
		{
			if (!((UpdateMask | MatrixMask) & (1u << Index)))
			{
				continue;
			}
			auto& Graph = *Graphs[Index];
			auto& Tile = Tiles[Index];
			Tile.View = Fidentity;
			Tile.Projection = Graph.Transform;
			const float Size = float(Type == Kind::Rain ? Graph.TileSize : Renderer.o.smapsize);
			Tile.Viewport = {0.0f, 0.0f, Size, Size, 0.0f, 1.0f};
			Tile.FirstBatch = u32(Batches.size());

			auto* View = Type == Kind::Rain ? Renderer.Target->rt_smap_depth->pZRT : Renderer.Target->rt_smap_depth_sun_dsv[Index];
			DirectionalDepth[Index] = Retain(static_cast<ID3D11DepthStencilView*>(View->GetRawDSV()));
			if (!DirectionalDepth[Index])
			{
				return;
			}
			if (Parallel)
			{
				PROF_EVENT("Render.SunShadow.CaptureInputs");
				const bool LodMatches = Graph.SpotLodStart == r_ssaGLOD_start && Graph.SpotLodEnd == r_ssaGLOD_end;
				if ((UpdateMask & (1u << Index)) && Graph.SpotStaticDraws && (!Graph.SpotStaticDraws->HasProgressive || LodMatches))
				{
					Tile.StaticDraws = Graph.SpotStaticDraws;
					Tile.PreparedStatic = true;
					StaticInputs.Capture(*Tile.StaticDraws, Graph.SeparateTreeShadows);
					if (!StaticInputs.Groups.empty())
					{
						TileOrder.push_back(Index);
						if (!Tile.StaticDraws->TreeTransforms.empty())
							TreeWind = FTreeVisual::CaptureShadowWind();
					}
				}
				if ((MatrixMask & (1u << Index)) && SelectMatrixDraws(Tile, Graph))
				{
					MatrixInputs.Capture(*Tile.MatrixDraws, false);
					if (!MatrixInputs.Groups.empty())
					{
						CaptureWorldPoses(Tile, *Tile.MatrixDraws);
						SunMatrixTiles.push_back(Index);
					}
				}
				continue;
			}
			// Subspace capture prepares the draw ranges. Let the immediate path handle any
			// graphs captured before recording was enabled or with different LOD settings.
			if ((UpdateMask & (1u << Index)) && Graph.SpotStaticDraws && (!Graph.SpotStaticDraws->HasProgressive ||
				(Graph.SpotLodStart == r_ssaGLOD_start && Graph.SpotLodEnd == r_ssaGLOD_end)))
			{
				const auto Rejection = CollectPreparedStaticDraws(Tile, Graph, Bindings, Materials, Batches, PreparedBindings);
				Tile.Recorded.StaticComplete = Rejection == BatchRejection::None;
			}
			Tile.BatchCount = u32(Batches.size()) - Tile.FirstBatch;
			if (UpdateMask & (1u << Index))
			{
				TileOrder.push_back(Index);
				DirectionalStats.Add(Tile.Stats);
			}

			if (MatrixMask & (1u << Index))
			{
				const auto StaticStats = std::exchange(Tile.Stats, ShadowDrawStats{});
				const auto Rejection = CollectPreparedMatrixDraws(Tile, Graph, Bindings, Materials, Batches, PreparedBindings);
				Tile.Recorded.MatrixComplete = Rejection == BatchRejection::None;
				Tile.MatrixStats = std::exchange(Tile.Stats, StaticStats);
				Tile.MatrixBatchCount = u32(Batches.size()) - Tile.FirstBatch - Tile.BatchCount;
				if (Tile.MatrixBatchCount)
					SunMatrixTiles.push_back(Index);
#ifdef IXRAY_PROFILER
				OPTICK_TAG("Sun matrix (cascade, draws, rejection)", float(Index), float(Tile.MatrixDrawCount), float(Rejection));
#endif
			}
		}

		if (Parallel ? (TileOrder.empty() && SunMatrixTiles.empty()) : Batches.empty())
		{
			return;
		}
		if (DirectionalStats.TreeDraws)
		{
			TreeWind = FTreeVisual::CaptureShadowWind();
		}
		Color = Retain(static_cast<ID3D11RenderTargetView*>(Renderer.Target->rt_smap_surf->pRT->GetRawRTV()));
		PreparedFrame = Device.dwFrame;
		State.store(WorkState::Pending, std::memory_order_release);
		State.notify_one();
	}

	void TryExecuteDirectional(std::span<const R_dsgraph::RecordedDrawGroups*> Recorded)
	{
		// Only the render thread owns the input masks. Worker results (including
		// draw counts) are readable only after acquiring Ready.
		if (PreparedFrame != Device.dwFrame || TileOrder.empty())
		{
			return;
		}
		if (State.load(std::memory_order_acquire) != WorkState::Ready)
		{
			PROF_EVENT("Render.DirectionalShadow.Late");
			std::atomic_ref(DirectionalExpired).store(true, std::memory_order_relaxed);
			return;
		}
		if (!DirectionalCommands)
		{
			return;
		}

		PROF_EVENT("Render.DirectionalShadow.Execute");
		Execute(DirectionalCommands, DirectionalStats);
		for (const u32 Index : TileOrder)
		{
			Recorded[Index] = &Tiles[Index].Recorded;
		}
	}

	const R_dsgraph::RecordedDrawGroups* TryExecuteSunMatrix(u32 Index)
	{
		if (PreparedFrame != Device.dwFrame || Index >= Tiles.size() || !Tiles[Index].MatrixDraws)
			return nullptr;

		if (State.load(std::memory_order_acquire) != WorkState::Ready)
		{
			PROF_EVENT("Render.SunShadow.MatrixLate");
			return nullptr;
		}
		auto& Tile = Tiles[Index];
		if (!Tile.MatrixCommands || HasExpiredVisuals(Tile))
			return nullptr;

		PROF_EVENT("Render.SunShadow.ExecuteMatrix");
		Execute(Tile.MatrixCommands, Tile.MatrixStats);
		return &Tile.Recorded;
	}

	bool IsSun() const { return Type == Kind::Sun; }

	bool IsLayoutReady() const
	{
		return PreparedFrame == Device.dwFrame && LayoutReady.load(std::memory_order_acquire);
	}


	bool TryExecuteDetails(const light& Light)
	{
		if (PreparedFrame != Device.dwFrame || !CaptureDetailInputs)
		{
			PROF_EVENT("Render.SpotShadow.DetailsNoInputs");
			return false;
		}
		if (!LayoutMatches || Light.vis.smap_ID >= Pages.size())
		{
			PROF_EVENT("Render.SpotShadow.DetailsNoLayout");
			return false;
		}
		const auto& Indices = Pages[Light.vis.smap_ID].DetailIndices;
		const auto Entry = Indices.find(&Light);
		if (Entry == Indices.end())
		{
			PROF_EVENT("Render.SpotShadow.DetailsNoTile");
			return false;
		}
		if (Entry->second >= ReadyDetails.load(std::memory_order_acquire))
		{
			PROF_EVENT("Render.SpotShadow.DetailsLate");
			std::atomic_ref(DetailTiles[Entry->second].Expired).store(true, std::memory_order_relaxed);
			return false;
		}
		auto& Detail = DetailTiles[Entry->second];
		if (!Detail.Commands)
		{
			PROF_EVENT("Render.SpotShadow.DetailsRecordFailed");
			return false;
		}

		PROF_EVENT("Render.SpotShadow.ExecuteDetails");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Draws", Detail.Stats.Calls);
#endif
		RContext->ExecuteCommandList(Detail.Commands.get(), TRUE);
		Detail.Commands.reset();
		RCache.set_xform_world(Fidentity);
		GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
		RCache.stat.calls += Detail.Stats.Calls;
		RCache.stat.verts += Detail.Stats.Vertices;
		RCache.stat.polys += Detail.Stats.Primitives;
		return true;
	}

	bool TryApplyLayout(xr_vector<light*>& Lights)
	{
		PROF_EVENT("Render.SpotShadow.ApplyLayout");
		if (PreparedFrame != Device.dwFrame || Tiles.empty())
		{
			return false;
		}
		if (!LayoutReady.load(std::memory_order_acquire))
		{
			PROF_EVENT("Render.SpotShadow.LayoutLate");
			return false;
		}
		ReportCoverage();
		if (Lights.size() != Predicted.size() || !std::equal(Lights.begin(), Lights.end(), Predicted.begin(), [](const light* Light, const AtlasInput& Input) {
				return Light == Input.Light && Light->X.S.size == Input.Size;
			}))
		{
			PROF_EVENT("Render.SpotShadow.LayoutMismatch");
			return false;
		}

		auto Output = Lights.rbegin();
		for (const auto& Entry : Placements)
		{
			auto& Light = *Entry.Light;
			Light.vis.smap_ID = Entry.Page;
			Light.X.S.posX = Entry.X;
			Light.X.S.posY = Entry.Y;
			*Output++ = Entry.Light;
		}
		LayoutMatches = true;
		return true;
	}

	const PagePlayback* TryExecute(u32 PageIndex)
	{
		PROF_EVENT("Render.SpotShadow.Consume");
		if (PreparedFrame != Device.dwFrame || !LayoutMatches || PageIndex >= Pages.size())
		{
			return nullptr;
		}

		if (Async && ReadyPages.load(std::memory_order_acquire) <= PageIndex)
		{
			PROF_EVENT("Render.SpotShadow.Late");
			std::atomic_ref(Pages[PageIndex].Expired).store(true, std::memory_order_relaxed);
			return nullptr;
		}
		auto& Page = Pages[PageIndex];
		if (Page.Playback.empty())
		{
			return nullptr;
		}
		if (std::ranges::any_of(Page.MatrixTiles, [this](u32 TileIndex) { return HasExpiredVisuals(Tiles[TileIndex]); }))
		{
			PROF_EVENT("Render.SpotShadow.ExpiredVisual");
			return nullptr;
		}
		if (!Async && BuffersReady)
		{
			Record(Page, PageIndex);
		}
		if (!Page.CommandList)
		{
			return nullptr;
		}

		{
			PROF_EVENT("Render.SpotShadow.Execute");
			GPU_EVENT(SpotShadowRecordedPage);
#if defined(IXRAY_PROFILER)
			OPTICK_TAG("Atlas page", PageIndex);
#endif
			Execute(Page.CommandList, Page.Stats);
		}
		return &Page.Playback;
	}

	bool TryExecuteMatrix(const TilePlayback& Playback)
	{
		auto& Tile = Tiles[Playback.DeferredMatrixTile];
		if (!Tile.MatrixCommands)
		{
			return false;
		}
		if (HasExpiredVisuals(Tile))
		{
			PROF_EVENT("Render.SpotShadow.ExpiredVisual");
			return false;
		}
		PROF_EVENT("Render.SpotShadow.ExecuteMatrix");
		Execute(Tile.MatrixCommands, Tile.MatrixStats);
		return true;
	}

private:
	static void Execute(ComOwner<ID3D11CommandList>& Commands, const ShadowDrawStats& Stats)
	{
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Draws", Stats.Draws);
		OPTICK_TAG("Prepared static draws", Stats.PreparedStaticDraws);
		OPTICK_TAG("Tree draws", Stats.TreeDraws);
		OPTICK_TAG("Prepared matrix draws", Stats.PreparedMatrixDraws);
		OPTICK_TAG("Matrix draws", Stats.MatrixDraws);
		OPTICK_TAG("Hardware skinned draws", Stats.SkinnedDraws);
		OPTICK_TAG("Progressive skinned draws", Stats.ProgressiveSkinnedDraws);
#endif
		// Keep the native bindings coherent with the immediate backend's caches.
		RContext->ExecuteCommandList(Commands.get(), TRUE);
		Commands.reset();
		RCache.stat.calls += Stats.Draws;
		RCache.stat.verts += Stats.Vertices;
		RCache.stat.polys += Stats.Primitives;
		RCache.stat.r.s_static.dips += Stats.Draws - Stats.SkinnedDraws - Stats.TreeDraws;
		RCache.stat.r.s_static.verts += Stats.Vertices - Stats.SkinnedVertices - Stats.TreeVertices;
		RCache.stat.r.s_flora.dips += Stats.TreeDraws;
		RCache.stat.r.s_flora.verts += Stats.TreeVertices;
	}

	enum class WorkState : u32
	{
		Idle,
		Pending,
		Ready,
		Stopped
	};

	struct AtlasInput
	{
		const light* Light;
		u32 Size;
	};

	struct AtlasPlacement
	{
		light* Light;
		u16 Page;
		u32 X;
		u32 Y;
	};

	struct CoverageStats
	{
		ShadowDrawStats Draws;
		u32 GraphTiles = 0;
		u32 RecordedTiles = 0;
		u32 CompleteOpaqueTiles = 0;
		xr_array<u32, size_t(BatchRejection::Count)> Rejections{};
	};

	bool CaptureInputs(CRender& Renderer, const light_Package& Lights)
	{
		PROF_EVENT("Render.SpotShadow.CaptureInputs");
		Tiles.reserve(Lights.v_shadowed.size());
		for (auto* Light : Lights.v_shadowed)
		{
			if (!Light->IsVisibleWithoutQuery())
			{
				continue;
			}
			auto* Graph = Light->flags.bHudMode ? nullptr : Renderer.Subspaces.GetSpot(Light->SpatialComponent.get());
			const u32 Size = Graph ? Graph->TileSize : (Light->flags.bHudMode ? Light->X.S.size : Light->GetShadowMapSize());
			if (Size <= 4 || Size > AtlasSize)
			{
				Tiles.clear();
				return false;
			}

			auto& Tile = Tiles.emplace_back();
			Tile.Light = Light;
			Tile.Range = Light->range;
			Tile.Size = Size;

			if (!Graph)
			{
				continue;
			}

			const bool Opaque = Graph->mapNormalPasses[0][0].size() || Graph->MatrixPasses[0][0].size();
			const bool HasGeometry = Opaque || Graph->mapNormalPasses[1][0].size() ||
				Graph->MatrixPasses[1][0].size() || Graph->mapSorted.size();
			Tile.View = Graph->View;
			Tile.Projection = Graph->Projection;
			if (CaptureDetailInputs && HasGeometry && !Graph->Decorative)
			{
				const auto& Bounds = Light->SpatialComponent->sphere;
				Tile.DrawDetails = Bounds.P.distance_to_sqr(Device.vCameraPosition) < _sqr(40.f) &&
					(Renderer.SectorsCount() <= 1 || std::ranges::any_of(Graph->Roots, [&](const auto& Root) {
						return Root.Sector == Renderer.pOutdoorSector;
					}));
				Tile.DetailPosition = Bounds.P;
				Tile.DetailRangeSquared = _sqr(Bounds.R);
			}

			if (!Opaque)
			{
				continue;
			}
			++Coverage.GraphTiles;
			Tile.FirstBatch = u32(Batches.size());
			const auto Rejection = CollectTile(Tile, *Graph, Bindings, Materials, Batches, PreparedBindings);
			++Coverage.Rejections[size_t(Rejection)];
			if (Tile.Stats.Draws || Tile.MatrixStats.Draws)
			{
				++Coverage.RecordedTiles;
				Coverage.CompleteOpaqueTiles += Tile.Recorded.StaticComplete && Tile.Recorded.MatrixComplete;
				Coverage.Draws.Add(Tile.Stats);
				Coverage.Draws.Add(Tile.MatrixStats);
			}
		}
		return true;
	}

	void BuildAtlas()
	{
		PROF_EVENT("Render.SpotShadow.PackAtlas");
		TileOrder.resize(Tiles.size());
		std::iota(TileOrder.begin(), TileOrder.end(), 0u);
		std::stable_sort(TileOrder.begin(), TileOrder.end(), [this](u32 Left, u32 Right) {
			return Tiles[Left].Range > Tiles[Right].Range;
		});
		Predicted.reserve(Tiles.size());
		Placements.reserve(Tiles.size());
		for (const u32 TileIndex : TileOrder)
		{
			const auto& Tile = Tiles[TileIndex];
			Predicted.push_back({Tile.Light, Tile.Size});
		}

		while (!TileOrder.empty())
		{
			const auto PageIndex = u16(Pages.size());
			auto& Page = Pages.emplace_back();
			Allocator.initialize(AtlasSize);
			std::sort(TileOrder.begin(), TileOrder.end(), [this](u32 Left, u32 Right) {
				return Tiles[Left].Size > Tiles[Right].Size;
			});
			for (auto It = TileOrder.begin(); It != TileOrder.end();)
			{
				auto& Tile = Tiles[*It];
				SMAP_Rect Rect;
				if (!Allocator.push(Rect, Tile.Size))
				{
					++It;
					continue;
				}

				Placements.push_back({Tile.Light, PageIndex, u32(Rect.min.x), u32(Rect.min.y)});
				const float Size = float(Tile.Size);
				Tile.Viewport = {float(Rect.min.x), float(Rect.min.y), Size, Size, 0.0f, 1.0f};
				if (CaptureDetailInputs && Tile.DrawDetails)
				{
					Page.DetailIndices.emplace(Tile.Light, u32(DetailTiles.size()));
					DetailTiles.push_back({*It});
				}
				if (Tile.Stats.Draws || Tile.MatrixStats.Draws)
				{
					Page.Playback.emplace(Tile.Light, TilePlayback{std::move(Tile.Recorded), Tile.MatrixBatchCount ? *It : NoBinding});
					Page.Tiles.push_back(*It);
					if (!Tile.MatrixBatchCount && Tile.MatrixDrawCount)
					{
						Page.MatrixTiles.push_back(*It);
					}
					Page.Stats.Add(Tile.Stats);
				}
				It = TileOrder.erase(It);
			}
		}

		// Page membership and layout become immutable before command lists are recorded.
		LayoutReady.store(true, std::memory_order_release);
	}

	void ReportCoverage() const
	{
		PROF_EVENT("Render.SpotShadow.Coverage");
#if defined(IXRAY_PROFILER)
		const auto& Rejections = Coverage.Rejections;
		OPTICK_TAG("Draws", Coverage.Draws.Draws);
		OPTICK_TAG("Prepared static draws", Coverage.Draws.PreparedStaticDraws);
		OPTICK_TAG("Tree draws", Coverage.Draws.TreeDraws);
		OPTICK_TAG("Prepared matrix draws", Coverage.Draws.PreparedMatrixDraws);
		OPTICK_TAG("Material bindings", u32(Materials.size()));
		OPTICK_TAG("Tiles", Coverage.RecordedTiles);
		OPTICK_TAG("Packed tiles", u32(Placements.size()));
		OPTICK_TAG("Atlas pages", u32(Pages.size()));
		OPTICK_TAG("Tiles with opaque graphs", Coverage.GraphTiles);
		OPTICK_TAG("Complete opaque tiles", Coverage.CompleteOpaqueTiles);
		OPTICK_TAG("Matrix draws", Coverage.Draws.MatrixDraws);
		OPTICK_TAG("Hardware skinned draws", Coverage.Draws.SkinnedDraws);
		OPTICK_TAG("Progressive skinned draws", Coverage.Draws.ProgressiveSkinnedDraws);
		OPTICK_TAG("Rejected dynamic geometry", Rejections[size_t(BatchRejection::DynamicGeometry)]);
		OPTICK_TAG("Rejected shader stages", Rejections[size_t(BatchRejection::ShaderStages)]);
		OPTICK_TAG("Rejected vertex shader", Rejections[size_t(BatchRejection::VertexShader)]);
		OPTICK_TAG("Rejected pixel shader", Rejections[size_t(BatchRejection::PixelShader)]);
		OPTICK_TAG("Unavailable alpha textures", Rejections[size_t(BatchRejection::Texture)]);
		OPTICK_TAG("Missing pipeline state", Rejections[size_t(BatchRejection::PipelineState)]);
		OPTICK_TAG("Rejected scissor state", Rejections[size_t(BatchRejection::Scissor)]);
		OPTICK_TAG("Rejected stencil state", Rejections[size_t(BatchRejection::Stencil)]);
		OPTICK_TAG("Rejected blend state", Rejections[size_t(BatchRejection::Blend)]);
		OPTICK_TAG("Rejected geometry", Rejections[size_t(BatchRejection::Geometry)]);
		OPTICK_TAG("Missing input layout", Rejections[size_t(BatchRejection::InputLayout)]);
#endif
	}

	bool PrepareBuffers()
	{
		PROF_EVENT("Render.SpotShadow.PrepareBuffers");
		if ((Type == Kind::Spot ? !Coverage.Draws.Draws : Batches.empty()) ||
			(Type != Kind::Rain && !Color) || (Type == Kind::Spot && !Depth))
		{
			return false;
		}

		u32 MatrixSize = 0;
		u32 AlphaSize = 0;
		u32 BoneSize = 0;
		xr_array<u32, 2> TreeSizes{};
		for (const auto& Batch : Batches)
		{
			const auto& Material = *Batch.Material;
			MatrixSize = std::max(MatrixSize, Material.BufferSize);
			AlphaSize = std::max(AlphaSize, Material.Pixel.BufferSize);
			BoneSize = std::max(BoneSize, Material.BoneSize);
			for (u32 Index = 0; Index < TreeSizes.size(); ++Index)
			{
				TreeSizes[Index] = std::max(TreeSizes[Index], Material.Tree.Buffers[Index].Size);
			}
		}
		if (!EnsureConstantBuffer(MatrixBuffer, MatrixBufferSize, MatrixSize) ||
			!EnsureConstantBuffer(AlphaBuffer, AlphaBufferSize, AlphaSize) ||
			!EnsureConstantBuffer(BoneBuffer, BoneBufferSize, BoneSize))
		{
			PROF_EVENT("Render.SpotShadow.BufferFailed");
			return false;
		}
		for (u32 Index = 0; Index < TreeSizes.size(); ++Index)
		{
			if (!EnsureConstantBuffer(TreeBuffers[Index], TreeBufferSizes[Index], TreeSizes[Index]))
			{
				PROF_EVENT("Render.SpotShadow.BufferFailed");
				return false;
			}
		}
		return true;
	}

	bool EnsureConstantBuffer(ComOwner<ID3D11Buffer>& Target, u32& Capacity, u32 Size)
	{
		if (Capacity >= Size)
		{
			return true;
		}

		D3D11_BUFFER_DESC Desc{};
		Desc.ByteWidth = (Size + 15u) & ~15u;
		Desc.Usage = D3D11_USAGE_DYNAMIC;
		Desc.BindFlags = D3D11_BIND_CONSTANT_BUFFER;
		Desc.CPUAccessFlags = D3D11_CPU_ACCESS_WRITE;
		ID3D11Buffer* Buffer = nullptr;
		if (FAILED(NativeDevice->CreateBuffer(&Desc, nullptr, &Buffer)))
		{
			return false;
		}
		D3D11Memory::TrackBuffer(*Buffer, Desc);
		Target.reset(Buffer);
		Capacity = Desc.ByteWidth;
		return true;
	}

	void BuildSunCascade()
	{
		PROF_EVENT("Render.SunShadow.BuildCascade");
		auto& Tile = Tiles[Lane];
		if (!TileOrder.empty())
		{
			Tile.Recorded.StaticComplete = StaticInputs.Build(Tile, *Tile.StaticDraws, Batches, PreparedBindings) == BatchRejection::None;
			Tile.BatchCount = u32(Batches.size());
			DirectionalStats = Tile.Stats;
		}
		if (!SunMatrixTiles.empty())
		{
			const auto StaticStats = std::exchange(Tile.Stats, ShadowDrawStats{});
			const auto Rejection = MatrixInputs.Build(Tile, *Tile.MatrixDraws, Batches, PreparedBindings);
			Tile.Recorded.MatrixComplete = Rejection == BatchRejection::None;
			Tile.MatrixStats = std::exchange(Tile.Stats, StaticStats);
			Tile.MatrixBatchCount = u32(Batches.size()) - Tile.BatchCount;
#ifdef IXRAY_PROFILER
			OPTICK_TAG("Sun matrix (cascade, draws, rejection)", float(Lane), float(Tile.MatrixDrawCount), float(Rejection));
#endif
		}
	}

	void Run()
	{
		static constexpr const char* SunNames[] = {"X-Ray Sun Shadow Near", "X-Ray Sun Shadow Middle", "X-Ray Sun Shadow Far"};
		const char* Name = Type == Kind::Sun ? SunNames[Lane] :
			Type == Kind::Rain ? "X-Ray Rain Shadow Recording" : "X-Ray Shadow Recording";
		Platform::SetThreadName(Name);
		PROF_THREAD(Name);
		for (;;)
		{
			const auto Work = State.load(std::memory_order_acquire);
			if (Work == WorkState::Stopped)
			{
				return;
			}
			if (Work != WorkState::Pending)
			{
				State.wait(Work, std::memory_order_acquire);
				continue;
			}
			if (Type != Kind::Spot)
			{
				PROF_EVENT("Render.DirectionalShadow.Record");
				if (BuildOnWorker && !std::atomic_ref(DirectionalExpired).load(std::memory_order_relaxed))
					BuildSunCascade();
				if (!std::atomic_ref(DirectionalExpired).load(std::memory_order_relaxed) && PrepareBuffers())
				{
					if (DirectionalStats.Draws)
						DirectionalCommands = RecordCommands(TileOrder, false, DirectionalExpired);
					for (const auto& Index : SunMatrixTiles)
					{
						if (!Tiles[Index].MatrixBatchCount)
							continue;
						PROF_EVENT("Render.SunShadow.RecordMatrix");
						Tiles[Index].MatrixCommands = RecordCommands(std::span(&Index, 1), true, DirectionalExpired);
					}
				}
				State.store(WorkState::Ready, std::memory_order_release);
				State.notify_all();
				continue;
			}
			PROF_EVENT("Render.SpotShadow.Worker");

			BuildAtlas();
			const bool OpaqueReady = PrepareBuffers();
			for (u32 Index = 0; Index < Pages.size(); ++Index)
			{
				auto& Page = Pages[Index];
				if (OpaqueReady && !Page.Playback.empty())
				{
					Record(Page, Index);
				}
				ReadyPages.store(Index + 1, std::memory_order_release);
			}
			// Publish every opaque page before recording optional detail draws. A late detail list
			// should only fall back for its own tile, while the opaque lists remain usable.
			for (u32 Index = 0; Index < DetailTiles.size(); ++Index)
			{
				auto& Detail = DetailTiles[Index];
				if (!std::atomic_ref(Detail.Expired).load(std::memory_order_relaxed))
				{
					RecordDetails(Detail);
				}
				ReadyDetails.store(Index + 1, std::memory_order_release);
			}
			State.store(WorkState::Ready, std::memory_order_release);
			State.notify_all();
		}
	}

	void RecordDetails(ShadowDetailTile& Detail)
	{
		PROF_EVENT("Render.SpotShadow.RecordDetails");
		const auto& Tile = Tiles[Detail.TileIndex];
		SpotShadowDetails::View Input{Tile.Viewport, {}, Tile.DetailPosition, Tile.DetailRangeSquared};
		const Fmatrix Projection = CRenderTarget::GetSpotShadowRasterProjection(Tile.Projection, Tile.Size);
		Input.ViewProjection.mul(Projection, Tile.View);
		Input.ViewProjection.transpose();
		const bool Complete = Details->Record(Deferred.get(), Input, Detail.Stats);
		ID3D11CommandList* List = nullptr;
		const auto Result = Deferred->FinishCommandList(FALSE, &List);
		ComOwner<ID3D11CommandList> Commands(List);
		if (Complete && SUCCEEDED(Result))
		{
			Detail.Commands = std::move(Commands);
		}
	}

	void Record(ShadowPage& Page, [[maybe_unused]] u32 PageIndex)
	{
		PROF_EVENT("Render.SpotShadow.Record");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Atlas page", PageIndex);
#endif
		Page.CommandList = RecordCommands(Page.Tiles, false, Page.Expired);
		if (!Page.CommandList)
		{
			return;
		}
		for (const u32 TileIndex : Page.Tiles)
		{
			auto& Tile = Tiles[TileIndex];
			if (Tile.MatrixBatchCount)
			{
				Tile.MatrixCommands = RecordCommands(std::span(&TileIndex, 1), true, Page.Expired);
			}
		}
	}

	ComOwner<ID3D11CommandList> RecordCommands(std::span<const u32> TileIndices, bool MatrixOnly, bool& Expired)
	{
		// The main thread has committed to immediate playback. Finish any partial list
		// before reusing the deferred context, but never publish it.
		const std::atomic_ref Cancelled(Expired);
		if (Cancelled.load(std::memory_order_relaxed))
		{
			return {};
		}
		const bool Complete = RecordDraws(TileIndices, MatrixOnly, Cancelled);
		ID3D11CommandList* List = nullptr;
		{
			PROF_EVENT("Render.ShadowMap.Finish");
			if (SUCCEEDED(Deferred->FinishCommandList(FALSE, &List)) && Complete)
			{
				return ComOwner<ID3D11CommandList>(List);
			}
			if (Complete || !Cancelled.load(std::memory_order_relaxed))
			{
				PROF_EVENT("Render.ShadowMap.RecordFailed");
			}
		}
		ComOwner<ID3D11CommandList> Discard(List);
		return {};
	}

	bool WriteConstant(ID3D11Buffer* Buffer, u32 Offset, const void* Data, size_t Size)
	{
		D3D11_MAPPED_SUBRESOURCE Mapped{};
		if (FAILED(Deferred->Map(Buffer, 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
		{
			return false;
		}
		memcpy(static_cast<u8*>(Mapped.pData) + Offset, Data, Size);
		Deferred->Unmap(Buffer, 0);
		return true;
	}

	bool WriteBones(ID3D11Buffer* Buffer, u32 Offset, const xr_vector<Fmatrix>& Palette, u16 BoneCount)
	{
		D3D11_MAPPED_SUBRESOURCE Mapped{};
		if (FAILED(Deferred->Map(Buffer, 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
		{
			return false;
		}
		auto* Rows = reinterpret_cast<Fvector4*>(static_cast<u8*>(Mapped.pData) + Offset);
		for (u32 Index = 0; Index < BoneCount; ++Index)
		{
			const auto& Bone = Palette[Index];
			Rows[Index * 3 + 0].set(Bone.i.x, Bone.j.x, Bone.k.x, Bone.c.x);
			Rows[Index * 3 + 1].set(Bone.i.y, Bone.j.y, Bone.k.y, Bone.c.y);
			Rows[Index * 3 + 2].set(Bone.i.z, Bone.j.z, Bone.k.z, Bone.c.z);
		}
		Deferred->Unmap(Buffer, 0);
		return true;
	}

	bool WriteTreeBuffer(const SpotShadowTreeBindings& Tree, u32 Index, const Fmatrix& ViewProjection, const Fmatrix* Transform)
	{
		auto* Buffer = TreeBuffers[Index].get();
		D3D11_MAPPED_SUBRESOURCE Mapped{};
		if (FAILED(Deferred->Map(Buffer, 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
		{
			return false;
		}
		auto Write = [&](SpotShadowTreeBindings::Constant Binding, const void* Data, size_t Size)
		{
			if (Binding.Buffer == Index)
			{
				memcpy(static_cast<u8*>(Mapped.pData) + Binding.Offset, Data, Size);
			}
		};
		Write(Tree.ViewProjection, &ViewProjection, sizeof(Fmatrix));
		Write(Tree.Transform, Transform, sizeof(Fvector4) * 3);
		Write(Tree.Quantization, &TreeWind.Quantization, sizeof(Fvector4));
		Write(Tree.Wind, &TreeWind.Wind, sizeof(Fvector4));
		Write(Tree.Wave, &TreeWind.Wave, sizeof(Fvector4));
		Deferred->Unmap(Buffer, 0);
		return true;
	}

	bool BindTreeBuffers(const SpotShadowTreeBindings& Tree, const Fmatrix& ViewProjection)
	{
		for (u32 Index = 0; Index < Tree.Buffers.size(); ++Index)
		{
			const auto& Layout = Tree.Buffers[Index];
			if (!Layout.Size)
			{
				continue;
			}
			auto* Buffer = TreeBuffers[Index].get();
			Deferred->VSSetConstantBuffers(Layout.Slot, 1, &Buffer);
			if (Tree.Transform.Buffer != Index && !WriteTreeBuffer(Tree, Index, ViewProjection, nullptr))
			{
				return false;
			}
		}
		return true;
	}

	bool RecordDraws(std::span<const u32> TileIndices, bool MatrixOnly, std::atomic_ref<bool> Cancelled)
	{
		auto* ColorTarget = Color.get();
		auto* Matrix = MatrixBuffer.get();
		auto* Alpha = AlphaBuffer.get();
		auto* Bones = BoneBuffer.get();
		Deferred->ClearState();
		if (Type == Kind::Spot && !MatrixOnly)
		{
			// White is the neutral multiplier for the translucent shadow pass.
			const float ClearColor[4]{1.0f, 1.0f, 1.0f, 1.0f};
			Deferred->ClearRenderTargetView(ColorTarget, ClearColor);
			Deferred->ClearDepthStencilView(Depth.get(), D3D11_CLEAR_DEPTH, 1.0f, 0);
		}
		if (Type == Kind::Spot)
		{
			Deferred->OMSetRenderTargets(1, &ColorTarget, Depth.get());
		}
		Deferred->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		Deferred->VSSetConstantBuffers(0, 1, &Matrix);
		if (Alpha)
		{
			Deferred->PSSetConstantBuffers(0, 1, &Alpha);
		}
		u32 AlphaOffset = NoBinding;
		ID3D11InputLayout* Layout = nullptr;
		ID3D11Buffer* VertexBuffer = nullptr;
		ID3D11Buffer* IndexBuffer = nullptr;
		u32 Stride = 0;

		Fmatrix Identity;
		Identity.identity();
		for (const auto TileIndex : TileIndices)
		{
			const auto& Tile = Tiles[TileIndex];
			if (Type != Kind::Spot)
			{
				auto* Slice = DirectionalDepth[TileIndex].get();
				const bool Rain = Type == Kind::Rain;
				Deferred->OMSetRenderTargets(Rain ? 0 : 1, Rain ? nullptr : &ColorTarget, Slice);
				if (!MatrixOnly)
					Deferred->ClearDepthStencilView(Slice, D3D11_CLEAR_DEPTH, 1.0f, 0);
			}
			const auto Projection = Type == Kind::Spot ? CRenderTarget::GetSpotShadowRasterProjection(Tile.Projection, Tile.Size) : Tile.Projection;
			Fmatrix WorldView;
			WorldView.mul_43(Tile.View, Identity);
			Fmatrix TileMatrix;
			TileMatrix.mul(Projection, WorldView);
			TileMatrix.transpose();
			Fmatrix ViewProjection;
			ViewProjection.mul(Projection, Tile.View);
			ViewProjection.transpose();

			Deferred->RSSetViewports(1, &Tile.Viewport);
			u16 Offset = u16(-1);
			const u32 FirstBatch = Tile.FirstBatch + (MatrixOnly ? Tile.BatchCount : 0);
			const u32 BatchCount = MatrixOnly ? Tile.MatrixBatchCount : Tile.BatchCount;
			for (u32 BatchIndex = 0; BatchIndex < BatchCount; ++BatchIndex)
			{
				if (Cancelled.load(std::memory_order_relaxed))
				{
					PROF_EVENT("Render.ShadowMap.Cancelled");
					return false;
				}
				const auto& Batch = Batches[FirstBatch + BatchIndex];
				const auto& Material = *Batch.Material;
				if (Material.Tree.IsValid())
				{
					if (!BindTreeBuffers(Material.Tree, ViewProjection))
					{
						return false;
					}
					Offset = u16(-1);
				}
				else if (Offset != Material.MatrixOffset)
				{
					Deferred->VSSetConstantBuffers(0, 1, &Matrix);
					if (!Batch.Matrix && !WriteConstant(Matrix, Material.MatrixOffset, &TileMatrix, sizeof(TileMatrix)))
					{
						return false;
					}
					Offset = Material.MatrixOffset;
				}

				if (Material.Pixel.AlphaOffset != NoBinding && AlphaOffset != Material.Pixel.AlphaOffset)
				{
					AlphaOffset = Material.Pixel.AlphaOffset;
					if (!WriteConstant(Alpha, AlphaOffset, &AlphaReference, sizeof(AlphaReference)))
					{
						return false;
					}
				}
				if (Material.Texture)
				{
					auto* Texture = Material.Texture.get();
					auto* Sampler = Material.Sampler.get();
					Deferred->PSSetShaderResources(Material.Pixel.Texture, 1, &Texture);
					Deferred->PSSetSamplers(Material.Pixel.Sampler, 1, &Sampler);
				}

				if (Material.BoneSize)
				{
					Deferred->VSSetConstantBuffers(1, 1, &Bones);
				}

				const float BlendFactors[4]{};
				Deferred->VSSetShader(Material.VertexShader.get(), nullptr, 0);
				Deferred->PSSetShader(Material.PixelShader.get(), nullptr, 0);
				Deferred->RSSetState(Material.Rasterizer.get());
				Deferred->OMSetDepthStencilState(Material.Depth.get(), 0);
				Deferred->OMSetBlendState(Material.Blend.get(), BlendFactors, u32(-1));

				for (u32 Index = 0; Index < Batch.DrawCount; ++Index)
				{
					const auto& Draw = Batch.Matrix ? Tile.MatrixDraws->Draws[Batch.FirstDraw + Index] : Tile.StaticDraws->Draws[Batch.FirstDraw + Index];
					const auto& Binding = *PreparedBindings[Batch.FirstBinding + Draw.Binding];
					if (Batch.FirstTree != NoBinding && !WriteTreeBuffer(Material.Tree, Material.Tree.Transform.Buffer,
						ViewProjection, &Tile.StaticDraws->TreeTransforms[Batch.FirstTree + Index]))
					{
						return false;
					}
					if (Batch.Matrix)
					{
						const u32 DrawIndex = Batch.FirstDraw + Index;
						const auto& Pose = Tile.MatrixDraws->Poses[DrawIndex];
						const auto* Override = Tile.WorldPoses.empty() ? nullptr : &Tile.WorldPoses[DrawIndex];
						if (Override && !Override->Visible)
						{
							continue;
						}
						const auto* Palette = Override && Override->Palette && Pose.BoneCount <= Override->Palette->size()
							? Override->Palette.get() : Pose.Bones.get();
						Fmatrix WorldMatrix;
						BuildShadowTransform(Tile.View, Pose.World, Projection, WorldView, WorldMatrix);
						WorldMatrix.transpose();
						if (!WriteConstant(Matrix, Material.MatrixOffset, &WorldMatrix, sizeof(WorldMatrix)) ||
							(Palette && !WriteBones(Bones, Material.BoneOffset, *Palette, Pose.BoneCount)))
						{
							return false;
						}
						Offset = u16(-1);
					}
					if (Layout != Binding.Layout.get())
					{
						Layout = Binding.Layout.get();
						Deferred->IASetInputLayout(Layout);
					}
					if (VertexBuffer != Binding.Vertex.get() || Stride != Binding.Stride)
					{
						VertexBuffer = Binding.Vertex.get();
						Stride = Binding.Stride;
						const u32 VertexOffset = 0;
						Deferred->IASetVertexBuffers(0, 1, &VertexBuffer, &Stride, &VertexOffset);
					}
					if (IndexBuffer != Binding.Index.get())
					{
						IndexBuffer = Binding.Index.get();
						Deferred->IASetIndexBuffer(IndexBuffer, DXGI_FORMAT_R16_UINT, 0);
					}
					Deferred->DrawIndexed(Draw.PrimitiveCount * 3u, Draw.FirstIndex, int(Draw.BaseVertex));
				}
			}
		}
		return true;
	}

	ComOwner<ID3D11Device> NativeDevice;
	ComOwner<ID3D11DeviceContext> Deferred;
	ComOwner<ID3D11Buffer> MatrixBuffer;
	ComOwner<ID3D11Buffer> AlphaBuffer;
	ComOwner<ID3D11Buffer> BoneBuffer;
	xr_array<ComOwner<ID3D11Buffer>, 2> TreeBuffers;
	ComOwner<ID3D11RenderTargetView> Color;
	ComOwner<ID3D11DepthStencilView> Depth;
	xr_array<ComOwner<ID3D11DepthStencilView>, 3> DirectionalDepth;
	bool DirectionalExpired = false;
	ComOwner<ID3D11CommandList> DirectionalCommands;
	ShadowDrawStats DirectionalStats;
	const Kind Type;
	const u32 Lane;
	bool BuildOnWorker = false;
	SunInputs StaticInputs;
	SunInputs MatrixInputs;
	// The worker consumes captured native resources and never traverses a live subspace graph.
	ShaderGeometryBindings Bindings;
	ShadowMaterials Materials;
	xr_vector<const ShadowGeometryBinding*> PreparedBindings;
	xr_vector<ShadowBatch> Batches;
	xr_vector<ShadowTile> Tiles;
	xr_vector<u32> TileOrder;
	xr_vector<u32> SunMatrixTiles;
	xr_vector<ShadowPage> Pages;
	xr_unique_ptr<SpotShadowDetails> Details;
	xr_vector<ShadowDetailTile> DetailTiles;
	bool CaptureDetailInputs = false;
	xr_atomic_u32 ReadyDetails{0};
	xr_vector<AtlasInput> Predicted;
	xr_vector<AtlasPlacement> Placements;
	SMAP_Allocator Allocator;
	CoverageStats Coverage;
	u32 AtlasSize = 0;
	u32 PreparedFrame = u32(-1);
	u32 MatrixBufferSize = 0;
	u32 AlphaBufferSize = 0;
	u32 BoneBufferSize = 0;
	xr_array<u32, 2> TreeBufferSizes{};
	FTreeVisual::ShadowWind TreeWind;
	float AlphaReference = 0.0f;
	bool Async = false;
	bool BuffersReady = false;
	bool LayoutMatches = false;
	std::atomic<bool> LayoutReady{false};
	xr_atomic_u32 ReadyPages{0};
	std::atomic<WorkState> State{WorkState::Idle};
	std::jthread Worker;
};

void SpotShadowRecording::FrameDeleter::operator()(Frame* Value) const noexcept
{
	xr_delete(Value);
}

SpotShadowRecording::SpotShadowRecording(Kind Type)
	: Data(xr_make_unique<Frame>(Type).release())
{
}

SpotShadowRecording::~SpotShadowRecording() = default;

void SpotShadowRecording::DescribePixelShader(ID3D11PixelShader& Shader, ID3D11ShaderReflection& Reflection)
{
	D3D11_SHADER_DESC Desc{};
	if (FAILED(Reflection.GetDesc(&Desc)))
	{
		return;
	}

	PixelBindings Bindings;
	for (u32 Index = 0; Index < Desc.BoundResources; ++Index)
	{
		D3D11_SHADER_INPUT_BIND_DESC Binding{};
		if (FAILED(Reflection.GetResourceBindingDesc(Index, &Binding)) || Binding.BindCount != 1)
		{
			return;
		}
		if (Binding.Type == D3D_SIT_TEXTURE && Bindings.Texture == NoBinding &&
			Binding.Dimension == D3D_SRV_DIMENSION_TEXTURE2D && xr_strcmp(Binding.Name, "s_base") == 0)
		{
			Bindings.Texture = Binding.BindPoint;
		}
		else if (Binding.Type == D3D_SIT_SAMPLER && Bindings.Sampler == NoBinding && xr_strcmp(Binding.Name, "smp_linear") == 0)
		{
			Bindings.Sampler = Binding.BindPoint;
		}
		else if (Binding.Type == D3D_SIT_CBUFFER && Binding.BindPoint == 0 && Bindings.AlphaOffset == NoBinding)
		{
			if (!ReadAlphaReference(Reflection, Binding.Name, Bindings))
			{
				return;
			}
		}
		else
		{
			return;
		}
	}

	if (Desc.BoundResources == 0 || (Bindings.Texture != NoBinding && Bindings.Sampler != NoBinding && Bindings.AlphaOffset != NoBinding))
	{
		Shader.SetPrivateData(PixelShaderTag, sizeof(Bindings), &Bindings);
	}
}

void SpotShadowRecording::Prepare(CRender& Renderer, const light_Package& Lights, int Mode, bool DetailsPrepared)
{
	Data->Prepare(Renderer, Lights, Mode, DetailsPrepared);
}

void SpotShadowRecording::PrepareDirectional(CRender& Renderer, std::span<SubspaceCapture::Graph* const> Graphs, u32 UpdateMask, u32 MatrixMask)
{
	ParallelSun = Data->IsSun() && Graphs.size() == 3 && g_SunShadowParallel;
	if (!ParallelSun)
	{
		Data->PrepareDirectional(Renderer, Graphs, UpdateMask, MatrixMask);
		return;
	}

	// Start the far cascade first. Each lane owns its context, buffers and completion state.
	for (u32 Index = 3; Index-- > 0;)
	{
		const u32 Mask = 1u << Index;
		if (!((UpdateMask | MatrixMask) & Mask))
			continue;
		auto& Worker = Index == 2 ? Data : ExtraCascades[Index];
		if (!Worker)
			Worker.reset(xr_make_unique<Frame>(Kind::Sun, Index).release());
		Worker->PrepareDirectional(Renderer, Graphs, UpdateMask & Mask, MatrixMask & Mask, true);
	}
}

const R_dsgraph::RecordedDrawGroups* SpotShadowRecording::TryExecuteSunMatrix(u32 Cascade)
{
	const auto& Worker = ParallelSun && Cascade < 2 ? ExtraCascades[Cascade] : Data;
	return Worker ? Worker->TryExecuteSunMatrix(Cascade) : nullptr;
}

void SpotShadowRecording::TryExecuteDirectional(std::span<const R_dsgraph::RecordedDrawGroups*> Recorded)
{
	if (ParallelSun)
	{
		for (auto& Worker : ExtraCascades)
		{
			if (Worker)
				Worker->TryExecuteDirectional(Recorded);
		}
	}
	Data->TryExecuteDirectional(Recorded);
}

bool SpotShadowRecording::TryApplyLayout(xr_vector<light*>& Lights)
{
	return Data->TryApplyLayout(Lights);
}

bool SpotShadowRecording::IsLayoutReady() const
{
	return Data->IsLayoutReady();
}

const SpotShadowRecording::PagePlayback* SpotShadowRecording::TryExecute(u32 PageIndex)
{
	return Data->TryExecute(PageIndex);
}

bool SpotShadowRecording::TryExecuteMatrix(const TilePlayback& Playback)
{
	return Data->TryExecuteMatrix(Playback);
}

bool SpotShadowRecording::TryExecuteDetails(const light& Light)
{
	return Data->TryExecuteDetails(Light);
}
