#include "stdafx.h"
#include "StaticGBufferRecorder.h"
#include "../xrRender/FProgressive.h"
#include "../xrRender/FTreeVisual.h"
#include "../../xrEngine/Fmesh.h"
#include <algorithm>
#include <array>
#include <cstring>
#include <tuple>
#include <utility>
#ifdef IXR_WINDOWS
#include <wrl/client.h>
using Microsoft::WRL::ComPtr;
#endif
using namespace R_dsgraph;

extern float r_ssaGLOD_start, r_ssaGLOD_end;

namespace
{
enum Stage
{
	Pixel,
	Vertex,
	Geometry,
	Hull,
	Domain,
	StageCount
};
using DC = ID3D11DeviceContext;
constexpr UINT TextureBases[] = {CTexture::rstPixel, CTexture::rstVertex, CTexture::rstGeometry, CTexture::rstHull, CTexture::rstDomain};
constexpr auto SetResources = std::array{&DC::PSSetShaderResources, &DC::VSSetShaderResources, &DC::GSSetShaderResources, &DC::HSSetShaderResources, &DC::DSSetShaderResources};
constexpr auto SetSamplers = std::array{&DC::PSSetSamplers, &DC::VSSetSamplers, &DC::GSSetSamplers, &DC::HSSetSamplers, &DC::DSSetSamplers};
constexpr auto SetBuffers = std::array{&DC::PSSetConstantBuffers, &DC::VSSetConstantBuffers, &DC::GSSetConstantBuffers, &DC::HSSetConstantBuffers, &DC::DSSetConstantBuffers};
constexpr auto GetResources = std::array{&DC::PSGetShaderResources, &DC::VSGetShaderResources, &DC::GSGetShaderResources, &DC::HSGetShaderResources, &DC::DSGetShaderResources};
constexpr auto GetSamplers = std::array{&DC::PSGetSamplers, &DC::VSGetSamplers, &DC::GSGetSamplers, &DC::HSGetSamplers, &DC::DSGetSamplers};
constexpr auto GetBuffers = std::array{&DC::PSGetConstantBuffers, &DC::VSGetConstantBuffers, &DC::GSGetConstantBuffers, &DC::HSGetConstantBuffers, &DC::DSGetConstantBuffers};

template <class T>
struct Binding
{
	UINT Slot;
	ComPtr<T> Object;

	Binding(UINT Slot, T* Native) : Slot(Slot)
	{
		Object = Native;
	}
};

template <class T, class Setter>
void BindSlots(DC& Context, Setter Set, const xr_vector<Binding<T>>& Slots)
{
	for (const auto& Entry : Slots)
	{
		auto* Native = Entry.Object.Get();
		(Context.*Set)(Entry.Slot, 1, &Native);
	}
}

struct Pipeline
{
	ComPtr<ID3D11VertexShader> VS;
	ComPtr<ID3D11PixelShader> PS;
	ComPtr<ID3D11GeometryShader> GS;
	ComPtr<ID3D11HullShader> HS;
	ComPtr<ID3D11DomainShader> DS;
	ComPtr<ID3D11RasterizerState> Raster;
	ComPtr<ID3D11DepthStencilState> Depth;
	ComPtr<ID3D11BlendState> Blend;
	UINT StencilRef;
	UINT SampleMask = UINT(-1);
	float BlendFactor[4]{};
	UINT ScissorCount = 0;
	D3D11_RECT Scissors[D3D11_VIEWPORT_AND_SCISSORRECT_OBJECT_COUNT_PER_PIPELINE];
	xr_vector<Binding<ID3D11ShaderResourceView>> Textures[StageCount];
	xr_vector<Binding<ID3D11SamplerState>> Samplers[StageCount];
	xr_vector<Binding<ID3D11Buffer>> Constants[StageCount];

	void Bind(DC& Context) const
	{
		Context.VSSetShader(VS.Get(), nullptr, 0);
		Context.PSSetShader(PS.Get(), nullptr, 0);
		Context.GSSetShader(GS.Get(), nullptr, 0);
		Context.HSSetShader(HS.Get(), nullptr, 0);
		Context.DSSetShader(DS.Get(), nullptr, 0);
		Context.RSSetState(Raster.Get());
		if (ScissorCount)
		{
			Context.RSSetScissorRects(ScissorCount, Scissors);
		}
		Context.OMSetDepthStencilState(Depth.Get(), StencilRef);
		Context.OMSetBlendState(Blend.Get(), BlendFactor, SampleMask);
		for (u32 S = 0; S < StageCount; ++S)
		{
			BindSlots(Context, SetResources[S], Textures[S]);
			BindSlots(Context, SetSamplers[S], Samplers[S]);
			BindSlots(Context, SetBuffers[S], Constants[S]);
		}
	}
};

struct Mesh
{
	ComPtr<ID3D11Buffer> VB, IB;
	ComPtr<ID3D11InputLayout> Layout;
	UINT Stride, Base, First, Tris, Vertices;
	ComPtr<ID3D11ShaderResourceView> Trees;
	xr_vector<u32> Instances;
};

struct Chunk
{
	xr_vector<Mesh> Meshes;
	FTreeVisual* Tree = nullptr; // Used only on the primary thread to update tree constants.
	float Lod = 0.f;
	ComPtr<ID3D11CommandList> Commands;
};

struct Batch
{
	Pipeline Material;
	xr_vector<Chunk> Chunks;
	xr_vector<std::pair<u32*, u32>> LodUpdates;
	u32 Calls = 0, Vertices = 0, Triangles = 0;
	R_statistics_element StaticStats{}, TreeStats{};
	int TreeSlot = -1;
	bool HasLod = false;
	bool BatchedTrees = false;
	bool GeometryReady = false;
	bool Complete = false;
};

struct GraphBatch
{
	SVS* VS;
	ID3D11GeometryShader* GS;
	ID3D11PixelShader* PS;
	ID3D11HullShader* HS;
	ID3D11DomainShader* DS;
	R_constant_table* Table;
	dx10State* States;
	STextureList* Textures;
	mapNormalItems Items;
	Batch Recorded;
};

struct GraphInputs
{
	struct Sampler
	{
		RHISampleDesc Desc{};
		ComPtr<ID3D11SamplerState> Native;
		bool Available = false;
	};
	xr_vector<GraphBatch> Batches;
	xr_map<CTexture*, ComPtr<ID3D11ShaderResourceView>> TextureViews;
	xr_map<dx10SamplerStateCache::SHandle, Sampler> Samplers;
	u32 Frame = u32(-1);
};

struct RecordedLayout
{
	ref_declaration Declaration;
	ComPtr<ID3DBlob> Signature;
	ComPtr<ID3D11InputLayout> Layout;
};

float StaticLod(float SSA, float Start, float End)
{
	return _sqrt(clampr((SSA - End) / (Start - End), 0.f, 1.f));
}

} // namespace

struct StaticGBufferRecorder::State
{
	xr_task_group RecordTasks;
	xr_atomic_u32 FinishedBatches{0};
	xr_atomic_bool RebindFinished{false};
	xr_atomic_bool Cancelled{false};
	bool Queued = false;
	ComPtr<DC> Context;
	ComPtr<DC> RebindContext;
	ComPtr<ID3D11Device> Device11;
	GraphInputs Published, Next;
	xr_map<std::pair<SDeclaration*, ID3DBlob*>, RecordedLayout> Layouts;
	std::array<ComPtr<ID3D11RenderTargetView>, 4> Targets;
	ComPtr<ID3D11DepthStencilView> Depth;
	D3D11_VIEWPORT Viewport{};
	float LodStart, LodEnd;
	int Anisotropy;
	float MipBias;
	u32 Frame = u32(-1);
	bool DecisionMade = false;

	bool CaptureMaterial(Batch& B, const GraphBatch& Input)
	{
		auto* VS = Input.VS;
		auto* Table = Input.Table;
		auto* States = Input.States;
		auto* Textures = Input.Textures;
		auto& P = B.Material;
		if (!VS || !VS->vs || !VS->signature || !Table || !States || !Textures)
		{
			return false;
		}
		P.VS = VS->vs;
		P.GS = Input.GS;
		P.PS = Input.PS;
		P.HS = Input.HS;
		P.DS = Input.DS;
		P.Raster = States->m_pRasterizerState;
		P.Depth = States->m_pDepthStencilState;
		P.Blend = States->m_pBlendState;
		if (!P.Raster || !P.Depth || !P.Blend)
		{
			return false;
		}
		D3D11_RASTERIZER_DESC RasterDesc;
		P.Raster->GetDesc(&RasterDesc);
		if (RasterDesc.ScissorEnable)
		{
			return false;
		}
		P.StencilRef = States->m_uiStencilRef == UINT(-1) ? 1u : States->m_uiStencilRef;
		const dx10SamplerStateCache::HArray* Handles[] = {&States->m_PSSamplers, &States->m_VSSamplers, &States->m_GSSamplers, &States->m_HSSamplers, &States->m_DSSamplers};
		for (u32 S = 0; S < StageCount; ++S)
		{
			for (u32 Slot = 0; Slot < Handles[S]->size(); ++Slot)
			{
				auto Handle = (*Handles[S])[Slot];
				if (Handle == dx10SamplerStateCache::hInvalidHandle)
				{
					continue;
				}
				const auto It = Published.Samplers.find(Handle);
				if (It == Published.Samplers.end() || !It->second.Available)
				{
					return false;
				}
				auto& Sampler = It->second;
				if (!Sampler.Native && FAILED(Device11->CreateSamplerState(reinterpret_cast<const D3D11_SAMPLER_DESC*>(&Sampler.Desc), Sampler.Native.GetAddressOf())))
				{
					return false;
				}
				P.Samplers[S].emplace_back(Slot, Sampler.Native.Get());
			}
		}
		for (const auto& [Code, Buffer] : Table->m_CBTable)
		{
			const auto S = (Code & CB_BufferTypeMask) / 16u - 1u;
			if (S >= StageCount || !Buffer || (Code & CB_BufferIndexMask) >= D3D11_COMMONSHADER_CONSTANT_BUFFER_API_SLOT_COUNT)
			{
				return false;
			}
			auto* Native = static_cast<ID3D11Buffer*>(GRHI->GetDX11Buffer(Buffer->GetBuffer()));
			if (!Native)
			{
				return false;
			}
			P.Constants[S].emplace_back(Code & CB_BufferIndexMask, Native);
		}
		for (auto& [Code, Texture] : *Textures)
		{
			const auto It = Published.TextureViews.find(Texture._get());
			if (Code >= CTexture::rstCompute || It == Published.TextureViews.end() || !It->second)
			{
				return false;
			}
			u32 S = Domain;
			while (Code < TextureBases[S])
			{
				--S;
			}
			const u32 Slot = Code - TextureBases[S];
			constexpr u32 Limits[] = {CBackend::mtMaxPixelShaderTextures, CBackend::mtMaxVertexShaderTextures, CBackend::mtMaxGeometryShaderTextures, CBackend::mtMaxHullShaderTextures, CBackend::mtMaxDomainShaderTextures};
			if (Slot >= Limits[S])
			{
				return false;
			}
			P.Textures[S].emplace_back(Slot, It->second.Get());
		}
		if (B.TreeSlot != FTreeVisual::GetInstanceSlot(Table))
		{
			return false;
		}
		for (const auto& C : Table->table)
		{
			if (C->type == RC_dx11UAV)
			{
				return false;
			}
			if (C->type != RC_dx10texture)
			{
				continue;
			}
			const u32 Code = C->samp.index;
			if (B.TreeSlot >= 0 && Code == CTexture::rstVertex + B.TreeSlot)
			{
				continue;
			}
			if (std::none_of(Textures->begin(), Textures->end(), [Code](const auto& T)
							 { return T.first == Code; }))
			{
				return false;
			}
		}
		return true;
	}

	bool AddMesh(Chunk& C, SGeometry* G, SDeclaration* Decl, ID3DBlob* Signature, UINT Base, UINT First, UINT Tris, UINT Vertices)
	{
		if (!G || !Decl || !Signature || !G->vb || !G->ib)
		{
			return false;
		}
		// The immediate context maintains its own mutable layout cache.
		auto [It, Inserted] = Layouts.try_emplace(std::make_pair(Decl, Signature));
		auto& Entry = It->second;
		if (Inserted)
		{
			if (FAILED(Device11->CreateInputLayout(reinterpret_cast<const D3D11_INPUT_ELEMENT_DESC*>(Decl->dx10_dcl_code.data()),
				UINT(Decl->dx10_dcl_code.size()), Signature->GetBufferPointer(), Signature->GetBufferSize(), Entry.Layout.GetAddressOf())))
			{
				Layouts.erase(It);
				return false;
			}
			Entry.Declaration = Decl;
			Entry.Signature = Signature;
		}
		auto& M = C.Meshes.emplace_back();
		M.Layout = Entry.Layout.Get();
		M.VB = static_cast<ID3D11Buffer*>(GRHI->GetDX11Buffer(G->vb));
		M.IB = static_cast<ID3D11Buffer*>(GRHI->GetDX11Buffer(G->ib));
		M.Stride = G->vb_stride;
		M.Base = Base;
		M.First = First;
		M.Tris = Tris;
		M.Vertices = Vertices;
		return M.VB && M.IB;
	}

	bool CaptureMeshes(Batch& B, const mapNormalItems& Items, R_constant_table* Table, ID3DBlob* Signature)
	{
		using TreeKey = std::tuple<const SGeometry*, u32, u32, u32, u32, const IRHIShaderResourceView*>;
		xr_map<TreeKey, xr_vector<FTreeVisual*>> Trees;
		B.BatchedTrees = B.TreeSlot >= 0 && Table && !B.HasLod && !Table->get("m_xform") && !Table->get("m_xform_v") &&
						 !Table->get("c_scale") && !Table->get("c_bias") && !Table->get("c_sun") &&
						 std::all_of(Items.begin(), Items.end(), [](const auto& I)
									 { return !I.geom && (I.pVisual->Type == MT_TREE_ST || I.pVisual->Type == MT_TREE_PM); });
		auto AddTree = [&](Chunk& C, FTreeVisual& Tree, const FTreeVisual::DrawRange& Range)
		{
			auto* G = Tree.rm_geom._get();
			if (!G || !AddMesh(C, G, B.TreeSlot >= 0 ? Tree.InstanceDeclaration._get() : G->dcl._get(), Signature, Tree.vBase, Range.FirstIndex, Range.PrimitiveCount, Range.VertexCount))
			{
				return false;
			}
			if (B.TreeSlot >= 0)
			{
				if (!Tree.InstanceData)
				{
					return false;
				}
				C.Meshes.back().Trees = static_cast<ID3D11ShaderResourceView*>(Tree.InstanceData->GetRawSRV());
			}
			return true;
		};
		for (const auto& I : Items)
		{
			if (Cancelled.load(std::memory_order_relaxed))
			{
				return false;
			}
			const float Lod = StaticLod(I.ssa, LodStart, LodEnd);
			if (!I.geom && (I.pVisual->Type == MT_TREE_ST || I.pVisual->Type == MT_TREE_PM))
			{
				auto& T = *static_cast<FTreeVisual*>(I.pVisual);
				const auto Range = T.PeekDrawRange(Lod);
				if (T.Type == MT_TREE_PM)
				{
					auto& Progressive = static_cast<FTreeVisual_PM&>(T);
					B.LodUpdates.emplace_back(&Progressive.last_lod, iFloor((1.f - Lod) * float(Progressive.pSWI->count - 1) + .5f));
				}
				if (B.BatchedTrees)
				{
					Trees[{T.rm_geom._get(), T.vBase, Range.FirstIndex, Range.PrimitiveCount, Range.VertexCount, T.GetInstanceData()}].push_back(&T);
					continue;
				}
				auto& C = B.Chunks.emplace_back();
				C.Tree = &T;
				C.Lod = Lod;
				if (!AddTree(C, T, Range))
				{
					return false;
				}
				if (B.TreeSlot >= 0)
				{
					C.Meshes.back().Instances.push_back(T.InstanceIndex);
				}
				continue;
			}
			if (B.TreeSlot >= 0)
			{
				return false;
			}
			if (B.Chunks.empty() || B.Chunks.back().Tree || (B.HasLod && B.Chunks.back().Lod != Lod))
			{
				B.Chunks.emplace_back();
			}
			auto& C = B.Chunks.back();
			C.Lod = Lod;
			auto* G = I.geom;
			u32 Base = I.vBase, First = I.iBase, Tris = I.pCount, Vertices = I.vCount;
			if (!G)
			{
				if (I.pVisual->Type != MT_PROGRESSIVE)
				{
					return false;
				}
				auto& V = *static_cast<FProgressive*>(I.pVisual);
				if (!V.nSWI.count || !V.nSWI.sw)
				{
					return false;
				}
				const u32 Index = iFloor((1.f - Lod) * float(V.nSWI.count - 1) + .5f);
				B.LodUpdates.emplace_back(&V.last_lod, Index);
				const auto& Window = V.nSWI.sw[Index];
				G = V.rm_geom._get();
				Base = V.vBase;
				First = V.iBase + Window.offset;
				Tris = Window.num_tris;
				Vertices = Window.num_verts;
			}
			if (!G || !AddMesh(C, G, G->dcl._get(), Signature, Base, First, Tris, Vertices))
			{
				return false;
			}
		}
		for (const auto& [Key, Group] : Trees)
		{
			if (B.Chunks.empty())
			{
				B.Chunks.emplace_back().Tree = Group.front();
			}
			auto& C = B.Chunks.front();
			if (!AddTree(C, *Group.front(), {std::get<2>(Key), std::get<3>(Key), std::get<4>(Key)}))
			{
				return false;
			}
			for (const auto* T : Group)
			{
				C.Meshes.back().Instances.push_back(T->InstanceIndex);
			}
		}
		return !B.Chunks.empty();
	}

	bool Record(Batch& B, DC& DC, const Pipeline& Material)
	{
		VERIFY(!g_AppInfo.IsPrimaryThread());
		B.Calls = B.Vertices = B.Triangles = 0;
		B.StaticStats = {};
		B.TreeStats = {};
		for (auto& C : B.Chunks)
		{
			if (Cancelled.load(std::memory_order_relaxed))
			{
				return false;
			}
			DC.ClearState();
			ID3D11RenderTargetView* RT[] = {Targets[0].Get(), Targets[1].Get(), Targets[2].Get(), Targets[3].Get()};
			DC.OMSetRenderTargets(4, RT, Depth.Get());
			DC.RSSetViewports(1, &Viewport);
			Material.Bind(DC);
			DC.IASetPrimitiveTopology(Material.HS || Material.DS ? D3D11_PRIMITIVE_TOPOLOGY_3_CONTROL_POINT_PATCHLIST : D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
			for (const auto& M : C.Meshes)
			{
				if (Cancelled.load(std::memory_order_relaxed))
				{
					return false;
				}
				const UINT Offset = 0;
				if (M.Tris == 0)
				{
					continue;
				}
				const u32 Instances = M.Instances.empty() ? 1u : u32(M.Instances.size());
				++B.Calls;
				B.Vertices += M.Vertices * Instances;
				B.Triangles += M.Tris * Instances;
				(C.Tree ? B.TreeStats : B.StaticStats).add(M.Vertices * Instances);
				DC.IASetInputLayout(M.Layout.Get());
				auto* VertexBuffer = M.VB.Get();
				DC.IASetVertexBuffers(0, 1, &VertexBuffer, &M.Stride, &Offset);
				DC.IASetIndexBuffer(M.IB.Get(), DXGI_FORMAT_R16_UINT, 0);
				if (M.Instances.empty())
				{
					DC.DrawIndexed(3 * M.Tris, M.First, M.Base);
					continue;
				}
				D3D11_BUFFER_DESC Desc{};
				if (M.Instances.size() > UINT_MAX / sizeof(u32))
				{
					return false;
				}
				Desc.ByteWidth = UINT(sizeof(u32) * M.Instances.size());
				Desc.Usage = D3D11_USAGE_IMMUTABLE;
				Desc.BindFlags = D3D11_BIND_VERTEX_BUFFER;
				D3D11_SUBRESOURCE_DATA Initial{M.Instances.data(), 0, 0};
				ComPtr<ID3D11Buffer> InstanceBuffer;
				if (FAILED(Device11->CreateBuffer(&Desc, &Initial, InstanceBuffer.GetAddressOf())))
				{
					return false;
				}
				const UINT Stride = sizeof(u32);
				auto* Indices = InstanceBuffer.Get();
				auto* TreeData = M.Trees.Get();
				DC.IASetVertexBuffers(1, 1, &Indices, &Stride, &Offset);
				DC.VSSetShaderResources(B.TreeSlot, 1, &TreeData);
				DC.DrawIndexedInstanced(3 * M.Tris, UINT(M.Instances.size()), M.First, M.Base, 0);
			}
			C.Commands.Reset();
			if (FAILED(DC.FinishCommandList(FALSE, C.Commands.GetAddressOf())))
			{
				return false;
			}
		}
		return true;
	}

	bool Prepare(GraphBatch& Input)
	{
		auto& B = Input.Recorded;
		if (!Input.VS || !Input.VS->signature)
		{
			return false;
		}
		B.TreeSlot = FTreeVisual::GetInstanceSlot(&Input.VS->constants);
		B.HasLod = Input.Table && Input.Table->get("triLOD");
		B.GeometryReady = CaptureMeshes(B, Input.Items, Input.Table, Input.VS->signature->signature);
		return B.GeometryReady && CaptureMaterial(B, Input);
	}

	void Run()
	{
		const u32 Count = u32(Published.Batches.size());
		xr_scope_exit Finish([this, Count]
		{
			FinishedBatches.store(Count, std::memory_order_release);
			FinishedBatches.notify_one();
		});
		if (!g_AppInfo.IsPrimaryThread() && !Cancelled.load(std::memory_order_relaxed))
		{
			PROF_START_THREAD("Static G-buffer task");
			{
				PROF_EVENT("Render.GBuffer.Static.Record");
#ifdef IXRAY_PROFILER
				OPTICK_TAG("Camera frame", Frame);
				OPTICK_TAG("Graph frame", Published.Frame);
#endif
				if (Context || SUCCEEDED(Device11->CreateDeferredContext(0, Context.GetAddressOf())))
				{
					for (u32 Index = 0; Index < Count && !Cancelled.load(std::memory_order_relaxed); ++Index)
					{
						auto& Input = Published.Batches[Index];
						if (Prepare(Input))
						{
							Input.Recorded.Complete = Record(Input.Recorded, *Context.Get(), Input.Recorded.Material);
							if (!Input.Recorded.Complete)
							{
								ComPtr<ID3D11CommandList> Discarded;
								Context->FinishCommandList(FALSE, Discarded.GetAddressOf());
							}
						}
						FinishedBatches.store(Index + 1, std::memory_order_release);
						FinishedBatches.notify_one();
					}
				}
			}
			PROF_STOP_THREAD();
		}
	}
	bool MaterialMatches(const Batch& B) const;
	bool RecordBoundMaterial(GraphBatch& Input);
	void Execute(const Batch& B) const;
};

StaticGBufferRecorder::StaticGBufferRecorder() : Data(xr_make_unique<State>())
{
}

StaticGBufferRecorder::~StaticGBufferRecorder()
{
	FinishFrame();
}

namespace
{
std::array<ID3D11RenderTargetView*, 4> GBufferTargets(CRenderTarget& Target)
{
	auto View = [](const ref_rt& RT) -> ID3D11RenderTargetView*
	{
		return RT && RT->pRT ? static_cast<ID3D11RenderTargetView*>(RT->pRT->GetRawRTV()) : nullptr;
	};
	return {View(Target.rt_Color), View(Target.rt_Normal), View(Target.rt_Surface), RImplementation.o.dx11_disable_motion_vectors ? nullptr : View(Target.rt_Velocity)};
}
} // namespace

void StaticGBufferRecorder::CaptureGraph(StaticGraphCapture& Graph)
{
	// The renderer swaps and clears these leaves when it adopts the graph next frame.
	auto& Next = Data->Next;
	Next = {};
	xr_set<dx10State*> StatesSeen;
	xr_set<STextureList*> TexturesSeen;
	for (auto& Pass : Graph.mapNormalPasses[0])
	{
		for (auto& VS : Pass)
		{
			for (auto& GS : VS.val)
			{
				for (auto& PS : GS.val)
				{
					for (auto& Constants : PS.val.mapCS)
					{
						for (auto& States : Constants.val)
						{
							if (Graph.Cancelled())
							{
								return;
							}
							auto* State = States.key;
							if (State)
							{
								StatesSeen.insert(State);
							}
							for (auto& Textures : States.val)
							{
								if (Textures.val.empty())
								{
									continue;
								}
								if (Textures.key)
								{
									TexturesSeen.insert(Textures.key);
								}
								Next.Batches.push_back({VS.key, GS.key, PS.key, PS.val.hs, PS.val.ds,
									Constants.key, State, Textures.key, Textures.val, {}});
							}
						}
					}
				}
			}
		}
	}
	for (const auto* State : StatesSeen)
	{
		for (const auto* Stage : {&State->m_PSSamplers, &State->m_VSSamplers, &State->m_GSSamplers, &State->m_HSSamplers, &State->m_DSSamplers})
		{
			for (auto Handle : *Stage)
			{
				if (Handle != dx10SamplerStateCache::hInvalidHandle)
				{
					Next.Samplers.try_emplace(Handle);
				}
			}
		}
	}
	for (const auto* Textures : TexturesSeen)
	{
		for (const auto& Entry : *Textures)
		{
			if (Entry.second)
			{
				Next.TextureViews.try_emplace(Entry.second._get());
			}
		}
	}
	Next.Frame = Graph.Frame;
}

void StaticGBufferRecorder::PublishGraph(u32 Frame)
{
	auto& S = *Data;
	if (S.Next.Frame != Frame)
	{
		return;
	}
	VERIFY(!S.Queued && g_AppInfo.IsPrimaryThread());
	std::swap(S.Next, S.Published);
	// Texture views and sampler states can change during rendering. Pin the distinct
	// resources after Present, while the graph producer and immediate renderer are idle.
	for (auto& [Texture, View] : S.Published.TextureViews)
	{
		// Animated and user textures can also be recorded. Execute checks the current view before use.
		if (!Texture->flags.bLoadedAsStaging && Texture->get_SRView())
		{
			View = static_cast<ID3D11ShaderResourceView*>(Texture->get_SRView()->GetRawSRV());
		}
	}
	S.Anisotropy = ps_r__tf_Anisotropic;
	S.MipBias = SSManager.GetMipLodBias();
	for (auto& [Handle, Sampler] : S.Published.Samplers)
	{
		Sampler.Available = SSManager.CaptureSamplerDesc(Handle, S.Anisotropy, Sampler.Desc);
	}
}

void StaticGBufferRecorder::Queue(CRenderTarget& Target)
{
	auto& S = *Data;
	if (S.Queued || S.Published.Frame != Device.dwFrame - 1 || S.Published.Batches.empty() || xr_max_concurrency() < 2)
	{
		return;
	}
	PROF_EVENT("Render.GBuffer.Static.Queue");
	const auto Targets = GBufferTargets(Target);
	if (!Targets[0] || !Targets[1] || !Targets[2] || (!RImplementation.o.dx11_disable_motion_vectors && !Targets[3]) || !RDepth)
	{
		return;
	}
	S.Depth = static_cast<ID3D11DepthStencilView*>(RDepth->GetRawDSV());
	if (!S.Depth)
	{
		return;
	}
	for (size_t I = 0; I < Targets.size(); ++I)
	{
		S.Targets[I] = Targets[I];
	}
	S.Device11 = RDevice;
	S.Frame = Device.dwFrame;
	S.Viewport = {0, 0, float(Target.rt_Color->dwWidth), float(Target.rt_Color->dwHeight), 0.f, 1.f};
	const float Screen = float(Target.get_width() * Target.get_height()) * _sqr(90.f / Device.fFOV) * (EPS_S + ps_r__LOD);
	S.LodStart = _sqr(ps_r__GLOD_ssa_start / 3.f) / Screen;
	S.LodEnd = _sqr(ps_r__GLOD_ssa_end / 3.f) / Screen;
	S.Queued = true;
	S.RecordTasks.run([StatePtr = &S] { StatePtr->Run(); });
}

const char* StaticGBufferRecorder::SubmissionError(CRenderTarget& Target)
{
	auto& S = *Data;
	if (std::exchange(S.DecisionMade, true))
	{
		return "Submission already attempted";
	}
	if (!S.Queued)
	{
		return "Command recording not queued";
	}
	if (S.Frame != Device.dwFrame || S.Published.Frame != S.Frame - 1)
	{
		return "Command frame mismatch";
	}
	if (S.Cancelled.load(std::memory_order_relaxed))
	{
		return "Recording cancelled";
	}
	if (S.LodStart != r_ssaGLOD_start || S.LodEnd != r_ssaGLOD_end)
	{
		return "Geometry LOD thresholds changed";
	}
	const auto Targets = GBufferTargets(Target);
	for (size_t I = 0; I < Targets.size(); ++I)
	{
		if (S.Targets[I].Get() != Targets[I])
		{
			return "G-buffer target changed";
		}
	}
	if (!RDepth || S.Depth.Get() != RDepth->GetRawDSV())
	{
		return "Depth target changed";
	}
	UINT Count = 1;
	D3D11_VIEWPORT Viewport{};
	RContext->RSGetViewports(&Count, &Viewport);
	if (Count != 1 || std::memcmp(&S.Viewport, &Viewport, sizeof(Viewport)))
	{
		return "Viewport changed";
	}
	ComPtr<ID3D11Predicate> Predicate;
	BOOL PredicateValue;
	RContext->GetPredication(Predicate.GetAddressOf(), &PredicateValue);
	if (Predicate)
	{
		return "D3D11 predication active";
	}
	GRHI->ApplyRenderTargetChange();
	ID3D11RenderTargetView* Bound[4]{};
	ComPtr<ID3D11DepthStencilView> Depth;
	RContext->OMGetRenderTargets(4, Bound, Depth.GetAddressOf());
	const bool Match = std::equal(Targets.begin(), Targets.end(), Bound) && Depth == S.Depth;
	for (auto* RT : Bound)
	{
		if (RT)
		{
			RT->Release();
		}
	}
	return Match ? nullptr : "Bound G-buffer targets differ";
}

bool StaticGBufferRecorder::State::MaterialMatches(const Batch& B) const
{
	if (!B.Complete || B.HasLod != bool(RCache.LOD.c_LOD) || Anisotropy != ps_r__tf_Anisotropic || MipBias != SSManager.GetMipLodBias())
	{
		return false;
	}
	if (B.BatchedTrees && (RCache.tree.c_m_xform || RCache.tree.c_m_xform_v || RCache.tree.c_c_scale ||
						   RCache.tree.c_c_bias || RCache.tree.c_c_sun))
	{
		return false;
	}
	const auto& P = B.Material;
	for (u32 Stage = 0; Stage < StageCount; ++Stage)
	{
		for (const auto& Binding : P.Textures[Stage])
		{
			auto* Texture = RCache.get_ActiveTexture(TextureBases[Stage] + Binding.Slot);
			if (!Texture || !Texture->get_SRView() || Texture->get_SRView()->GetRawSRV() != Binding.Object.Get())
			{
				return false;
			}
		}
	}
	// ExecuteCommandList restores immediate bindings. Flush the same late-bound constants
	// as the immediate draw, including TAA jitter, tree wind and the shader's alpha reference.
	GRHI->StateManager->Apply();
	ComPtr<ID3D11RasterizerState> Raster;
	ComPtr<ID3D11DepthStencilState> Depth;
	ComPtr<ID3D11BlendState> Blend;
	UINT Ref, Mask;
	float Factor[4];
	RContext->RSGetState(Raster.GetAddressOf());
	RContext->OMGetDepthStencilState(Depth.GetAddressOf(), &Ref);
	RContext->OMGetBlendState(Blend.GetAddressOf(), Factor, &Mask);
	if (Raster != P.Raster || Depth != P.Depth || Blend != P.Blend || Ref != P.StencilRef || Mask != UINT(-1) ||
		std::any_of(std::begin(Factor), std::end(Factor), [](float V)
					{ return V != 0.f; }))
	{
		return false;
	}
	return true;
}

namespace
{
template <size_t Count, class T, class Getter>
void CaptureBoundSlots(DC& Immediate, Getter Get, xr_vector<Binding<T>>& Slots)
{
	std::array<T*, Count> Objects{};
	(Immediate.*Get)(0, UINT(Count), Objects.data());
	xr_scope_exit Release([&Objects]
	{
		for (auto* Object : Objects)
		{
			if (Object)
			{
				Object->Release();
			}
		}
	});
	for (UINT Slot = 0; Slot < Count; ++Slot)
	{
		if (Objects[Slot])
		{
			Slots.emplace_back(Slot, Objects[Slot]);
		}
	}
}
}

bool StaticGBufferRecorder::State::RecordBoundMaterial(GraphBatch& Input)
{
	auto& B = Input.Recorded;
	if (!B.GeometryReady || B.HasLod != bool(RCache.LOD.c_LOD) ||
		(B.BatchedTrees && (RCache.tree.c_m_xform || RCache.tree.c_m_xform_v || RCache.tree.c_c_scale || RCache.tree.c_c_bias || RCache.tree.c_c_sun)) ||
		(Input.Table && std::ranges::any_of(Input.Table->table, [](const auto& C) { return C->type == RC_dx11UAV; })))
	{
		return false;
	}
	// Animated textures and scissor overrides resolve on the immediate context at submission.
	// Pin their active bindings; the second deferred context can record while the first advances.
	PROF_EVENT("Render.GBuffer.Static.RebindMaterial");
	GRHI->ShaderResourceCache->Apply();
	GRHI->StateManager->Apply();
	Pipeline Live;
	Live.VS = Input.VS->vs;
	Live.PS = Input.PS;
	Live.GS = Input.GS;
	Live.HS = Input.HS;
	Live.DS = Input.DS;
	RContext->RSGetState(Live.Raster.GetAddressOf());
	RContext->OMGetDepthStencilState(Live.Depth.GetAddressOf(), &Live.StencilRef);
	RContext->OMGetBlendState(Live.Blend.GetAddressOf(), Live.BlendFactor, &Live.SampleMask);
	Live.ScissorCount = UINT(std::size(Live.Scissors));
	RContext->RSGetScissorRects(&Live.ScissorCount, Live.Scissors);
	const bool Used[] = {bool(Live.PS), bool(Live.VS), bool(Live.GS), bool(Live.HS), bool(Live.DS)};
	for (u32 S = 0; S < StageCount; ++S)
	{
		if (Used[S])
		{
			CaptureBoundSlots<D3D11_COMMONSHADER_INPUT_RESOURCE_SLOT_COUNT>(*RContext, GetResources[S], Live.Textures[S]);
			CaptureBoundSlots<D3D11_COMMONSHADER_SAMPLER_SLOT_COUNT>(*RContext, GetSamplers[S], Live.Samplers[S]);
			CaptureBoundSlots<D3D11_COMMONSHADER_CONSTANT_BUFFER_API_SLOT_COUNT>(*RContext, GetBuffers[S], Live.Constants[S]);
		}
	}
	RebindFinished.store(false, std::memory_order_relaxed);
	B.Complete = false;
	RecordTasks.run([this, &B, &Live]
	{
		xr_scope_exit Finish([this]
		{
			RebindFinished.store(true, std::memory_order_release);
			RebindFinished.notify_one();
		});
		if (!g_AppInfo.IsPrimaryThread() &&
			(RebindContext || SUCCEEDED(Device11->CreateDeferredContext(0, RebindContext.GetAddressOf()))))
		{
			PROF_START_THREAD("Static G-buffer task");
			{
				PROF_EVENT("Render.GBuffer.Static.RecordBoundMaterial");
				B.Complete = Record(B, *RebindContext.Get(), Live);
				if (!B.Complete)
				{
					ComPtr<ID3D11CommandList> Discarded;
					RebindContext->FinishCommandList(FALSE, Discarded.GetAddressOf());
				}
			}
			PROF_STOP_THREAD();
		}
	});
	if (!RebindFinished.load(std::memory_order_acquire))
	{
		PROF_EVENT("Render.GBuffer.Static.WaitForCommands");
		RebindFinished.wait(false, std::memory_order_acquire);
	}
	return B.Complete;
}

void StaticGBufferRecorder::State::Execute(const Batch& B) const
{
	VERIFY(g_AppInfo.IsPrimaryThread() && B.Complete);
	for (const auto& C : B.Chunks)
	{
		if (B.HasLod)
		{
			RCache.LOD.set_LOD(C.Lod);
		}
		if (C.Tree)
		{
			C.Tree->SetTreeConstants();
			if (B.TreeSlot >= 0)
			{
				RCache.set_c("TreeInstanceScale", ps_r__Tree_SBC * 1.3333f);
			}
		}
		RCache.FlushConstants();
		RContext->ExecuteCommandList(C.Commands.Get(), TRUE);
	}
	RCache.stat.calls += B.Calls;
	RCache.stat.verts += B.Vertices;
	RCache.stat.polys += B.Triangles;
	RCache.stat.r.s_static.verts += B.StaticStats.verts;
	RCache.stat.r.s_static.dips += B.StaticStats.dips;
	RCache.stat.r.s_flora.verts += B.TreeStats.verts;
	RCache.stat.r.s_flora.dips += B.TreeStats.dips;
	for (const auto& [Destination, Lod] : B.LodUpdates)
	{
		*Destination = Lod;
	}
}

bool StaticGBufferRecorder::Submit(CRenderTarget& Target, const char*& FallbackReason)
{
	FallbackReason = SubmissionError(Target);
	if (FallbackReason)
	{
		Discard();
		return false;
	}
	PROF_EVENT("Render.GBuffer.Static.Submit");
	CScopeTimer Timer(Device.Statistic->RenderDUMP);
	RCache.set_xform_world(Fidentity);
	auto& S = *Data;
	const GraphBatch* Previous = nullptr;
#ifdef IXRAY_PROFILER
	u32 ImmediateGroups = 0;
#endif
	for (u32 Index = 0; Index < S.Published.Batches.size(); ++Index)
	{
		auto& Input = S.Published.Batches[Index];
		RCache.set_Constants(Input.Table);
		if (!Previous || Previous->Table != Input.Table || Previous->States != Input.States)
		{
			RCache.set_States(Input.States);
		}
		RCache.set_Textures(Input.Textures);
		RImplementation.apply_lmaterial();
		Previous = &Input;

		auto Finished = S.FinishedBatches.load(std::memory_order_acquire);
		if (Finished <= Index)
		{
			PROF_EVENT("Render.GBuffer.Static.WaitForCommands");
			do
			{
				S.FinishedBatches.wait(Finished, std::memory_order_acquire);
				Finished = S.FinishedBatches.load(std::memory_order_acquire);
			} while (Finished <= Index);
		}
		if (S.MaterialMatches(Input.Recorded) || S.RecordBoundMaterial(Input))
		{
			S.Execute(Input.Recorded);
		}
		else
		{
			PROF_EVENT("Render.GBuffer.Static.ImmediateMaterial");
#ifdef IXRAY_PROFILER
			++ImmediateGroups;
#endif
			RCache.set_VS(Input.VS);
			GRHI->SetShader(Input.GS, ERHI_SHADER_TYPE::GS);
			GRHI->SetShader(Input.PS, ERHI_SHADER_TYPE::PS);
			GRHI->SetShader(Input.HS, ERHI_SHADER_TYPE::HS);
			GRHI->SetShader(Input.DS, ERHI_SHADER_TYPE::DS);
			R_dsgraph_structure::RenderStaticItems(Input.Items, FTreeVisual::GetInstanceSlot(&Input.VS->constants));
		}
	}
#ifdef IXRAY_PROFILER
	OPTICK_TAG("Recorded groups", u32(S.Published.Batches.size()) - ImmediateGroups);
	OPTICK_TAG("Immediate groups", ImmediateGroups);
#endif
	return true;
}

void StaticGBufferRecorder::FinishFrame()
{
	auto& S = *Data;
	Discard();
	if (S.Queued)
	{
		S.RecordTasks.wait();
	}
	S.Published = {};
	for (auto& Target : S.Targets)
	{
		Target.Reset();
	}
	S.Depth.Reset();
	S.DecisionMade = false;
	S.Queued = false;
	S.Frame = u32(-1);
	S.Cancelled.store(false, std::memory_order_relaxed);
	S.FinishedBatches.store(0, std::memory_order_relaxed);
}

void StaticGBufferRecorder::Discard()
{
	Data->Cancelled.store(true, std::memory_order_relaxed);
}
