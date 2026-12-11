#include "stdafx.h"
#include "SpotLightRecording.h"
#include "../xrRender/du_cone.h"
#include "../xrRender/du_sphere_part.h"
#include "../../xrCore/Platform/PlatformAPI.h"
#include <algorithm>
#include <atomic>
#include <cstddef>
#include <cstring>
#include <iterator>
#include <thread>

namespace SpotLightCommands
{
constexpr GUID LayoutTag{0xa0c21ca8, 0xdb10, 0x4b43, {0x9f, 0x21, 0x44, 0x2a, 0x56, 0x75, 0x24, 0xb3}};
constexpr u32 BufferSlots = D3D11_COMMONSHADER_CONSTANT_BUFFER_API_SLOT_COUNT;
constexpr u32 ResourceSlots = D3D11_COMMONSHADER_SAMPLER_SLOT_COUNT;
constexpr u32 BufferBytes = 4096;

template <typename T>
struct Release
{
	void operator()(T* Object) const { Object->Release(); }
};

template <typename T>
using Native = std::unique_ptr<T, Release<T>>;

template <typename T>
Native<T> Retain(T* Object)
{
	if (Object)
	{
		Object->AddRef();
	}
	return Native<T>(Object);
}

struct Constants
{
	Fmatrix WorldViewProjection;
	Fmatrix Texgen;
	Fmatrix TexgenJitter;
	Fmatrix Shadow;
	xr_array<Fvector4, 2> Lightmap;
	Fvector4 Position;
	Fvector4 Color;
	s32 Hud = 0;
	Fmatrix InverseProject;
	Fmatrix InverseHudProject;
	Fmatrix HudProject;
	Fvector4 PositionDecompression;
	Fvector4 Jitter;
};

struct ConstantDesc
{
	const char* Name;
	u32 Member;
	u32 Size;
	D3D_SHADER_VARIABLE_CLASS Class;
	u32 Elements;
};

constexpr ConstantDesc ConstantFields[]{
	{"m_WVP", offsetof(Constants, WorldViewProjection), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_texgen", offsetof(Constants, Texgen), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_texgen_J", offsetof(Constants, TexgenJitter), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_shadow", offsetof(Constants, Shadow), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_lmap", offsetof(Constants, Lightmap), 2 * sizeof(Fvector4), D3D_SVC_VECTOR, 2},
	{"Ldynamic_pos", offsetof(Constants, Position), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"Ldynamic_color", offsetof(Constants, Color), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"Ldynamic_hud", offsetof(Constants, Hud), sizeof(s32), D3D_SVC_SCALAR, 0},
	{"m_invP", offsetof(Constants, InverseProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_invP_hud", offsetof(Constants, InverseHudProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_P_hud", offsetof(Constants, HudProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"pos_decompression_params2", offsetof(Constants, PositionDecompression), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"m_taa_jitter", offsetof(Constants, Jitter), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
};

struct Layout
{
	struct Binding
	{
		u16 Offset = 0;
		u8 Slot = u8(-1);
	};
	xr_array<Binding, std::size(ConstantFields)> Fields;
	xr_array<u16, BufferSlots> Sizes{};
	u32 Textures = 0;
	u32 Samplers = 0;
};

bool ReflectBuffer(ID3D11ShaderReflection& Reflection, const D3D11_SHADER_INPUT_BIND_DESC& Binding, Layout& Output)
{
	auto* Buffer = Reflection.GetConstantBufferByName(Binding.Name);
	D3D11_SHADER_BUFFER_DESC BufferDesc{};
	if (!Buffer || FAILED(Buffer->GetDesc(&BufferDesc)) || !BufferDesc.Size || BufferDesc.Size > BufferBytes ||
		Binding.BindPoint >= BufferSlots)
	{
		return false;
	}
	Output.Sizes[Binding.BindPoint] = u16(BufferDesc.Size);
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
		auto Field = std::ranges::find_if(ConstantFields, [&](const ConstantDesc& Item) { return xr_strcmp(Desc.Name, Item.Name) == 0; });
		D3D11_SHADER_TYPE_DESC Type{};
		if (Field == std::end(ConstantFields) || FAILED(Variable->GetType()->GetDesc(&Type)) ||
			Type.Class != Field->Class || Type.Elements != Field->Elements ||
			Type.Type != (Field->Class == D3D_SVC_SCALAR ? D3D_SVT_INT : D3D_SVT_FLOAT) ||
			(Field->Class == D3D_SVC_MATRIX_ROWS && (Type.Rows != 4 || Type.Columns != 4)) ||
			Desc.Size != Field->Size || Desc.StartOffset + Desc.Size > BufferDesc.Size)
		{
			return false;
		}
		Output.Fields[Field - std::begin(ConstantFields)] = {u16(Desc.StartOffset), u8(Binding.BindPoint)};
	}
	return true;
}

bool ReadLayout(ID3D11DeviceChild& Shader, Layout& Result)
{
	UINT Size = sizeof(Result);
	return SUCCEEDED(Shader.GetPrivateData(LayoutTag, &Size, &Result)) && Size == sizeof(Result);
}

struct Pass
{
	const SPass* Source = nullptr;
	const SGeometry* Geometry = nullptr;
	Layout VertexLayout;
	Layout PixelLayout;
	Native<ID3D11VertexShader> VertexShader;
	Native<ID3D11PixelShader> PixelShader;
	Native<ID3D11InputLayout> InputLayout;
	Native<ID3D11Buffer> Vertices;
	Native<ID3D11Buffer> Indices;
	xr_array<Native<ID3D11ShaderResourceView>, ResourceSlots> Textures;
	xr_array<Native<ID3D11SamplerState>, ResourceSlots> Samplers;
	Native<ID3D11BlendState> Blend;
	D3D11_RASTERIZER_DESC Rasterizer{};
	D3D11_DEPTH_STENCIL_DESC Depth{};
	u32 Stride = 0;
	bool Mask = false;
	Native<ID3D11RasterizerState> FrontCull;
	Native<ID3D11RasterizerState> BackCull;
	Native<ID3D11DepthStencilState> FrontStencil;
	Native<ID3D11DepthStencilState> BackStencil;
};

struct LightDraw
{
	const light* Source;
	Fmatrix World;
	Fmatrix ShadowView;
	Fmatrix ShadowProjection;
	Fmatrix CookieView;
	Fmatrix CookieProjection;
	Fmatrix ShadowAdjust;
	Fvector Position;
	Fvector Color;
	float InverseRangeSquared;
	u32 Mask;
	u32 Shade;
	u32 VertexCount;
	u32 FaceCount;
	u32 AtlasX;
	u32 AtlasY;
	u32 AtlasSize;
	bool Translucent;
};

bool CapturePass(Pass& Output, const SPass& Material, const SGeometry& Geometry, ID3D11Resource* Accumulator, bool Mask)
{
	if (!Material.vs || !Material.vs->vs || !Material.vs->signature || !Material.ps || !Material.ps->ps ||
		(Material.gs && Material.gs->gs) || (Material.hs && Material.hs->sh) || (Material.ds && Material.ds->sh) ||
		(Material.cs && Material.cs->sh) || !Material.state || !Material.state->state || !Geometry.dcl ||
		!ReadLayout(*Material.vs->vs, Output.VertexLayout) || !ReadLayout(*Material.ps->ps, Output.PixelLayout) ||
		Output.VertexLayout.Textures || Output.VertexLayout.Samplers)
	{
		return false;
	}
	ID3D11InputLayout* InputLayout = nullptr;
	if (FAILED(Geometry.dcl->GetOrCreateInputLayout(Material.vs->signature->signature, InputLayout)) || !InputLayout)
	{
		return false;
	}
	auto* VertexBuffer = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry.vb));
	auto* IndexBuffer = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry.ib));
	ID3D11RasterizerState* Rasterizer;
	ID3D11DepthStencilState* Depth;
	ID3D11BlendState* Blend;
	const auto& State = *Material.state->state;
	if (!VertexBuffer || !IndexBuffer || !State.GetNativePassStates(Rasterizer, Depth, Blend))
	{
		return false;
	}
	Rasterizer->GetDesc(&Output.Rasterizer);
	Depth->GetDesc(&Output.Depth);
	if (Output.Rasterizer.ScissorEnable)
	{
		return false;
	}
	for (u32 Slot = 0; Slot < ResourceSlots; ++Slot)
	{
		if (Output.PixelLayout.Textures & (1u << Slot))
		{
			if (!Material.T)
			{
				return false;
			}
			auto Entry = std::ranges::find_if(*Material.T, [Slot](const auto& Item) { return Item.first == Slot + CTexture::rstPixel; });
			if (Entry == Material.T->end() || !Entry->second)
			{
				return false;
			}
			auto& Texture = *Entry->second;
			auto* View = Texture.isUser() ? Texture.get_SRView() : Texture.GetLoadedStaticView();
			auto* NativeView = View ? static_cast<ID3D11ShaderResourceView*>(View->GetRawSRV()) : nullptr;
			if (!NativeView)
			{
				return false;
			}
			ID3D11Resource* Resource = nullptr;
			NativeView->GetResource(&Resource);
			const Native<ID3D11Resource> BoundResource(Resource);
			if (BoundResource.get() == Accumulator)
			{
				return false;
			}
			Output.Textures[Slot] = Retain(NativeView);
		}
		if (Output.PixelLayout.Samplers & (1u << Slot))
		{
			Output.Samplers[Slot] = Retain(State.GetPixelSampler(Slot));
			if (!Output.Samplers[Slot])
			{
				return false;
			}
		}
	}
	Output.Source = &Material;
	Output.Geometry = &Geometry;
	Output.Mask = Mask;
	Output.VertexShader = Retain(Material.vs->vs);
	Output.PixelShader = Retain(Material.ps->ps);
	Output.InputLayout = Retain(InputLayout);
	Output.Vertices = Retain(VertexBuffer);
	Output.Indices = Retain(IndexBuffer);
	Output.Blend = Retain(Blend);
	Output.Stride = Geometry.vb_stride;
	return true;
}

bool CreateVolumeStates(ID3D11Device& NativeDevice, Pass& Material)
{
	auto CreateCull = [&](D3D11_CULL_MODE Mode, Native<ID3D11RasterizerState>& State) {
		auto Desc = Material.Rasterizer;
		Desc.CullMode = Mode;
		ID3D11RasterizerState* NativeState = nullptr;
		const auto Result = NativeDevice.CreateRasterizerState(&Desc, &NativeState);
		State.reset(NativeState);
		return SUCCEEDED(Result);
	};
	auto CreateStencil = [&](u8 Read, u8 Write, D3D11_STENCIL_OP DepthFail, Native<ID3D11DepthStencilState>& State) {
		auto Desc = Material.Depth;
		Desc.StencilEnable = TRUE;
		Desc.StencilReadMask = Read;
		Desc.StencilWriteMask = Write;
		Desc.FrontFace = {D3D11_STENCIL_OP_KEEP, DepthFail, D3D11_STENCIL_OP_KEEP, D3D11_COMPARISON_LESS_EQUAL};
		Desc.BackFace = Desc.FrontFace;
		ID3D11DepthStencilState* NativeState = nullptr;
		const auto Result = NativeDevice.CreateDepthStencilState(&Desc, &NativeState);
		State.reset(NativeState);
		return SUCCEEDED(Result);
	};
	if (Material.Mask)
	{
		return CreateCull(D3D11_CULL_FRONT, Material.FrontCull) && CreateCull(D3D11_CULL_BACK, Material.BackCull) &&
			CreateStencil(0x01, 0xff, D3D11_STENCIL_OP_REPLACE, Material.FrontStencil) &&
			CreateStencil(0xff, 0xff, D3D11_STENCIL_OP_REPLACE, Material.BackStencil);
	}
	return CreateCull(D3D11_CULL_FRONT, Material.FrontCull) &&
		CreateStencil(0xff, 0x00, D3D11_STENCIL_OP_KEEP, Material.FrontStencil);
}
} // namespace SpotLightCommands

using namespace SpotLightCommands;

void SpotLightRecording::DescribeShader(ID3D11DeviceChild& Shader, ID3D11ShaderReflection& Reflection)
{
	D3D11_SHADER_DESC Desc{};
	if (FAILED(Reflection.GetDesc(&Desc)))
	{
		return;
	}
	Layout Result{};
	for (u32 Index = 0; Index < Desc.BoundResources; ++Index)
	{
		D3D11_SHADER_INPUT_BIND_DESC Binding{};
		if (FAILED(Reflection.GetResourceBindingDesc(Index, &Binding)) || Binding.BindCount != 1)
		{
			return;
		}
		if (Binding.Type == D3D_SIT_CBUFFER)
		{
			if (!ReflectBuffer(Reflection, Binding, Result))
			{
				return;
			}
		}
		else if (Binding.Type == D3D_SIT_TEXTURE && Binding.BindPoint < ResourceSlots)
		{
			Result.Textures |= 1u << Binding.BindPoint;
		}
		else if (Binding.Type == D3D_SIT_SAMPLER && Binding.BindPoint < ResourceSlots)
		{
			Result.Samplers |= 1u << Binding.BindPoint;
		}
		else
		{
			return;
		}
	}
	Shader.SetPrivateData(LayoutTag, sizeof(Result), &Result);
}

class SpotLightRecording::Frame
{
public:
	Frame()
	{
		if (RDevice->GetCreationFlags() & D3D11_CREATE_DEVICE_SINGLETHREADED)
		{
			return;
		}
		ID3D11DeviceContext* Context = nullptr;
		if (SUCCEEDED(RDevice->CreateDeferredContext(0, &Context)))
		{
			DeviceOwner = Retain(RDevice);
			Deferred.reset(Context);
			Worker = std::jthread([this] { Run(); });
		}
	}

	~Frame()
	{
		if (Worker.joinable())
		{
			State.wait(Work::Pending, std::memory_order_acquire);
			State.store(Work::Stopped, std::memory_order_release);
			State.notify_one();
			Worker.join();
		}
	}

	std::optional<u32> Prepare(CRender& Renderer, std::span<light* const> Page, u32 Marker)
	{
		PROF_EVENT("Render.SpotLight.Prepare");
		auto& Target = *Renderer.Target;
		if (!Deferred || State.load(std::memory_order_acquire) == Work::Pending || !Target.rt_Accumulator ||
			!Target.rt_Accumulator->pRT || !RDepth ||
			Target.dwAccumulatorClearMark != Device.dwFrame || Renderer.o.nvstencil ||
			(Renderer.o.nvdbt && ps_r2_ls_flags.test(R2FLAG_USE_NVDBT)))
		{
			return std::nullopt;
		}
		Draws.clear();
		Passes.clear();
		Commands.reset();
		FrameNumber = Device.dwFrame;
		FirstMarker = Marker;
		Viewport = {0.f, 0.f, float(Target.get_width()), float(Target.get_height()), 0.f, 1.f};
		View = Device.mView;
		Projection = Device.mProject;
		ProjectionUnjittered = Device.mProject_saved;
		HudProjection = Device.mProject_hud;
		Jitter = {ps_r_taa_jitter.x, ps_r_taa_jitter.y, ps_r_taa_jitter.z, float(Device.dwFrame)};
		const float Offset = 0.5f + 0.5f / float(Renderer.o.smapsize);
		CookieAdjust = {
			0.5f, 0.f, 0.f, 0.f,
			0.f, -0.5f, 0.f, 0.f,
			0.f, 0.f, ps_r2_ls_depth_scale, 0.f,
			Offset, Offset, ps_r2_ls_depth_bias, 1.f
		};
		Color = Retain(static_cast<ID3D11RenderTargetView*>(Target.rt_Accumulator->pRT->GetRawRTV()));
		Depth = Retain(static_cast<ID3D11DepthStencilView*>(RDepth->GetRawDSV()));
		if (!Color || !Depth)
		{
			return std::nullopt;
		}
		ID3D11Resource* Resource = nullptr;
		Color->GetResource(&Resource);
		const Native<ID3D11Resource> Accumulator(Resource);
		u32 LightOffset = 0;
		for (auto It = Page.rbegin(); It != Page.rend(); ++It)
		{
			const auto& Light = **It;
			auto* Graph = Renderer.Subspaces.GetSpot(Light.SpatialComponent.get());
			const bool Omni = Light.flags.type == IRender_Light::OMNIPART;
			if (!Graph || !Light.flags.bShadow || Light.flags.bHudMode ||
				(!Omni && Light.flags.type != IRender_Light::SPOT))
			{
				PROF_EVENT("Render.SpotLight.UnsupportedPage");
				return std::nullopt;
			}
			const bool Opaque = Graph->mapNormalPasses[0][0].size() || Graph->MatrixPasses[0][0].size();
			const bool Translucent = Graph->mapNormalPasses[1][0].size() || Graph->MatrixPasses[1][0].size() || Graph->mapSorted.size();
			if (!Opaque && !Translucent)
			{
				continue;
			}
			if (Light.flags.bVolumetric && ps_r2_ls_flags.is(R2FLAG_VOLUMETRIC_LIGHTS))
			{
				if (!Draws.empty())
				{
					break;
				}
				++LightOffset;
				FirstMarker += 2;
				continue;
			}

			const auto& Shadow = Light.X.S;
			const u32 Element = Translucent ? SE_L_TRANSLUENT : Shadow.size == Renderer.o.smapsize ? SE_L_FULLSIZE : SE_L_NORMAL;
			const auto& Shader = Omni ? (Light.s_point ? Light.s_point : Target.s_accum_point) : (Light.s_spot ? Light.s_spot : Target.s_accum_spot);
			const auto& Geometry = Omni ? Target.g_accum_omnipart : Target.g_accum_spot;
			if (!Shader || !Target.s_accum_mask || !Geometry)
			{
				return std::nullopt;
			}
			const u32 Mask = AddPass(Target.s_accum_mask->E[SE_MASK_SPOT], *Geometry, Accumulator.get(), true);
			const u32 Shade = AddPass(Shader->E[Element], *Geometry, Accumulator.get(), false);
			if (Mask == u32(-1) || Shade == u32(-1))
			{
				PROF_EVENT("Render.SpotLight.UnsupportedPass");
				return std::nullopt;
			}
			Fvector LightColor{Light.color.r, Light.color.g, Light.color.b};
			LightColor.mul((*It)->get_LOD());
			Draws.push_back({&Light, Light.m_xform, Graph->View, Graph->Projection, Shadow.view, Shadow.project,
				Target.GetSpotShadowTexelAdjust(Light), Light.position, LightColor, 1.f / (Light.range * Light.range),
				Mask, Shade, u32(Omni ? DU_SPHERE_PART_NUMVERTEX : DU_CONE_NUMVERTEX), u32(Omni ? DU_SPHERE_PART_NUMFACES : DU_CONE_NUMFACES),
				Shadow.posX, Shadow.posY, Shadow.size, Translucent});
		}
		// A marker wrap clears part of stencil and must occur in the immediate path.
		if (Draws.size() < 2 || FirstMarker + 2 * Draws.size() > 255)
		{
			PROF_EVENT("Render.SpotLight.RejectedBatch");
			return std::nullopt;
		}
		State.store(Work::Pending, std::memory_order_release);
		State.notify_one();
		return LightOffset;
	}

	u32 TryExecute(CRender& Renderer, std::span<light* const> Lights)
	{
		if (State.load(std::memory_order_acquire) != Work::Ready)
		{
			PROF_EVENT("Render.SpotLight.Late");
			return 0;
		}
		if (!Commands)
		{
			return 0;
		}
		auto& Target = *Renderer.Target;
		if (FrameNumber != Device.dwFrame || FirstMarker != Target.dwLightMarkerID ||
			Lights.size() < Draws.size() || !std::ranges::equal(Draws, Lights.first(Draws.size()), [](const LightDraw& Draw, const light* Light) {
				return Draw.Source == Light && Draw.AtlasX == Light->X.S.posX && Draw.AtlasY == Light->X.S.posY &&
					Draw.AtlasSize == Light->X.S.size && Draw.Translucent == Light->X.S.transluent;
			}))
		{
			PROF_EVENT("Render.SpotLight.Mismatch");
			return 0;
		}
		PROF_EVENT("Render.SpotLight.Execute");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Spot lights", u32(Draws.size()));
#endif
		RContext->ExecuteCommandList(Commands.get(), TRUE);
		Commands.reset();
		Target.dwLightMarkerID += 2 * u32(Draws.size());
		Renderer.stats.l_visible += u32(Draws.size());
		for (const auto& Draw : Draws)
		{
			RCache.stat.calls += 3;
			RCache.stat.verts += 3 * Draw.VertexCount;
			RCache.stat.polys += 3 * Draw.FaceCount;
		}
		return u32(Draws.size());
	}

private:
	enum class Work : u32 { Idle, Pending, Ready, Stopped };

	u32 AddPass(const ref_selement& Element, const SGeometry& Geometry, ID3D11Resource* Accumulator, bool Mask)
	{
		if (!Element || Element->passes.size() != 1 || !Element->passes[0])
		{
			return u32(-1);
		}
		const auto& Source = *Element->passes[0];
		const auto Existing = std::ranges::find_if(Passes, [&](const Pass& Material) {
			return Material.Source == &Source && Material.Geometry == &Geometry && Material.Mask == Mask;
		});
		if (Existing != Passes.end())
		{
			return u32(Existing - Passes.begin());
		}
		Pass Material;
		if (!CapturePass(Material, Source, Geometry, Accumulator, Mask))
		{
			return u32(-1);
		}
		Passes.push_back(std::move(Material));
		return u32(Passes.size() - 1);
	}

	void Run()
	{
		Platform::SetThreadName("X-Ray Spot Light Recording");
		PROF_THREAD("X-Ray Spot Light Recording");
		for (;;)
		{
			const auto Current = State.load(std::memory_order_acquire);
			if (Current == Work::Stopped)
			{
				return;
			}
			if (Current != Work::Pending)
			{
				State.wait(Current, std::memory_order_acquire);
				continue;
			}
			{
				PROF_EVENT("Render.SpotLight.Record");
				const bool Complete = Record();
				ID3D11CommandList* List = nullptr;
				const auto Result = Deferred->FinishCommandList(FALSE, &List);
				Native<ID3D11CommandList> Recorded(List);
				if (Complete && SUCCEEDED(Result))
				{
					Commands = std::move(Recorded);
				}
				else
				{
					PROF_EVENT("Render.SpotLight.RecordFailed");
				}
			}
			State.store(Work::Ready, std::memory_order_release);
			State.notify_all();
		}
	}

	using ConstantBuffers = xr_array<Native<ID3D11Buffer>, BufferSlots>;

	bool BindConstants(const Layout& Layout, const Constants& Values, ConstantBuffers& Buffers, bool Vertex)
	{
		for (u32 Slot = 0; Slot < BufferSlots; ++Slot)
		{
			const u32 Bytes = Layout.Sizes[Slot];
			if (!Bytes)
			{
				continue;
			}
			auto& Buffer = Buffers[Slot];
			if (!Buffer)
			{
				D3D11_BUFFER_DESC Desc{};
				Desc.ByteWidth = BufferBytes;
				Desc.Usage = D3D11_USAGE_DYNAMIC;
				Desc.BindFlags = D3D11_BIND_CONSTANT_BUFFER;
				Desc.CPUAccessFlags = D3D11_CPU_ACCESS_WRITE;
				ID3D11Buffer* Result = nullptr;
				if (FAILED(DeviceOwner->CreateBuffer(&Desc, nullptr, &Result)))
				{
					return false;
				}
				Buffer.reset(Result);
			}
			D3D11_MAPPED_SUBRESOURCE Mapped{};
			if (FAILED(Deferred->Map(Buffer.get(), 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
			{
				return false;
			}
			auto* Target = static_cast<u8*>(Mapped.pData);
			std::memset(Target, 0, Bytes);
			for (u32 Index = 0; Index < std::size(ConstantFields); ++Index)
			{
				const auto& Field = ConstantFields[Index];
				const auto& Binding = Layout.Fields[Index];
				if (Binding.Slot == Slot)
				{
					std::memcpy(Target + Binding.Offset, reinterpret_cast<const u8*>(&Values) + Field.Member, Field.Size);
				}
			}
			Deferred->Unmap(Buffer.get(), 0);
			auto* Binding = Buffer.get();
			if (Vertex)
			{
				Deferred->VSSetConstantBuffers(Slot, 1, &Binding);
			}
			else
			{
				Deferred->PSSetConstantBuffers(Slot, 1, &Binding);
			}
		}
		return true;
	}

	bool BindPass(const Pass& Material, const Constants& Values)
	{
		if (!BindConstants(Material.VertexLayout, Values, VertexConstants, true) ||
			!BindConstants(Material.PixelLayout, Values, PixelConstants, false))
		{
			return false;
		}
		xr_array<ID3D11ShaderResourceView*, ResourceSlots> Views;
		xr_array<ID3D11SamplerState*, ResourceSlots> Samplers;
		for (u32 Slot = 0; Slot < ResourceSlots; ++Slot)
		{
			Views[Slot] = Material.Textures[Slot].get();
			Samplers[Slot] = Material.Samplers[Slot].get();
		}
		const float BlendFactor[4]{};
		const u32 Offset = 0;
		auto* Vertices = Material.Vertices.get();
		Deferred->IASetInputLayout(Material.InputLayout.get());
		Deferred->IASetVertexBuffers(0, 1, &Vertices, &Material.Stride, &Offset);
		Deferred->IASetIndexBuffer(Material.Indices.get(), DXGI_FORMAT_R16_UINT, 0);
		Deferred->VSSetShader(Material.VertexShader.get(), nullptr, 0);
		Deferred->PSSetShader(Material.PixelShader.get(), nullptr, 0);
		Deferred->PSSetShaderResources(0, ResourceSlots, Views.data());
		Deferred->PSSetSamplers(0, ResourceSlots, Samplers.data());
		Deferred->OMSetBlendState(Material.Blend.get(), BlendFactor, u32(-1));
		return true;
	}

	bool Record()
	{
		for (auto& Material : Passes)
		{
			if (!CreateVolumeStates(*DeviceOwner, Material))
			{
				return false;
			}
		}
		auto* RTV = Color.get();
		Deferred->ClearState();
		Deferred->OMSetRenderTargets(1, &RTV, Depth.get());
		Deferred->RSSetViewports(1, &Viewport);
		Deferred->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		Constants Values{};
		Values.Jitter = Jitter;
		Values.PositionDecompression = {Viewport.Width, Viewport.Height, 1.f / Viewport.Width, 1.f / Viewport.Height};
		Values.InverseProject.invert44(ProjectionUnjittered);
		Values.InverseHudProject.invert44(HudProjection);
		Values.HudProject = HudProjection;
		Values.InverseProject.transpose();
		Values.InverseHudProject.transpose();
		Values.HudProject.transpose();
		Fmatrix InverseView;
		InverseView.invert(View);
		const Fmatrix ScreenAdjust{0.5f, 0.f, 0.f, 0.f, 0.f, -0.5f, 0.f, 0.f, 0.f, 0.f, 1.f, 0.f, 0.5f, 0.5f, 0.f, 1.f};
		Fmatrix JitterScale;
		JitterScale.scale(Viewport.Width / float(TEX_jitter), Viewport.Height / float(TEX_jitter), 1.f);
		u32 Marker = FirstMarker;
		for (const auto& Draw : Draws)
		{
			Fmatrix WorldView;
			WorldView.mul_43(View, Draw.World);
			Fmatrix WorldViewProjection;
			WorldViewProjection.mul(Projection, WorldView);
			Values.WorldViewProjection.transpose(WorldViewProjection);
			Values.Texgen.mul(ScreenAdjust, WorldViewProjection);
			Values.TexgenJitter = Values.Texgen;
			Values.TexgenJitter.mulA_44(JitterScale);
			Values.Texgen.transpose();
			Values.TexgenJitter.transpose();

			Fmatrix Project;
			Project.mul(Draw.ShadowAdjust, Draw.ShadowProjection);
			Values.Shadow.mul(Draw.ShadowView, InverseView);
			Values.Shadow.mulA_44(Project);
			Values.Shadow.transpose();
			Fmatrix Cookie;
			Project.mul(CookieAdjust, Draw.CookieProjection);
			Cookie.mul(Draw.CookieView, InverseView);
			Cookie.mulA_44(Project);
			Values.Lightmap[0] = {Cookie._11, Cookie._21, Cookie._31, Cookie._41};
			Values.Lightmap[1] = {Cookie._12, Cookie._22, Cookie._32, Cookie._42};

			Fvector Position;
			View.transform_tiny(Position, Draw.Position);
			Values.Position = {Position.x, Position.y, Position.z, Draw.InverseRangeSquared};
			Values.Color = {Draw.Color.x, Draw.Color.y, Draw.Color.z, u_diffuse2s(Draw.Color.x, Draw.Color.y, Draw.Color.z)};
			const auto& Mask = Passes[Draw.Mask];
			if (!BindPass(Mask, Values))
			{
				return false;
			}
			Deferred->RSSetState(Mask.FrontCull.get());
			Deferred->OMSetDepthStencilState(Mask.FrontStencil.get(), Marker);
			Deferred->DrawIndexed(Draw.FaceCount * 3, 0, 0);
			Deferred->RSSetState(Mask.BackCull.get());
			Deferred->OMSetDepthStencilState(Mask.BackStencil.get(), 1);
			Deferred->DrawIndexed(Draw.FaceCount * 3, 0, 0);

			const auto& Shade = Passes[Draw.Shade];
			if (!BindPass(Shade, Values))
			{
				return false;
			}
			Deferred->RSSetState(Shade.FrontCull.get());
			Deferred->OMSetDepthStencilState(Shade.FrontStencil.get(), Marker);
			Deferred->DrawIndexed(Draw.FaceCount * 3, 0, 0);
			Marker += 2;
		}
		return true;
	}

	Native<ID3D11Device> DeviceOwner;
	Native<ID3D11DeviceContext> Deferred;
	Native<ID3D11RenderTargetView> Color;
	Native<ID3D11DepthStencilView> Depth;
	Native<ID3D11CommandList> Commands;
	ConstantBuffers VertexConstants;
	ConstantBuffers PixelConstants;
	xr_vector<Pass> Passes;
	xr_vector<LightDraw> Draws;
	D3D11_VIEWPORT Viewport{};
	Fmatrix View;
	Fmatrix Projection;
	Fmatrix ProjectionUnjittered;
	Fmatrix HudProjection;
	Fmatrix CookieAdjust;
	Fvector4 Jitter;
	u32 FrameNumber = 0;
	u32 FirstMarker = 0;
	std::atomic<Work> State{Work::Idle};
	std::jthread Worker;
};

void SpotLightRecording::FrameDeleter::operator()(Frame* Value) const noexcept
{
	xr_delete(Value);
}

SpotLightRecording::SpotLightRecording() : Data(xr_make_unique<Frame>().release())
{
}

SpotLightRecording::~SpotLightRecording() = default;

std::optional<u32> SpotLightRecording::Prepare(CRender& Renderer, std::span<light* const> Page, u32 FirstMarker)
{
	return Data->Prepare(Renderer, Page, FirstMarker);
}

u32 SpotLightRecording::TryExecute(CRender& Renderer, std::span<light* const> Lights)
{
	return Data->TryExecute(Renderer, Lights);
}

std::optional<u32> CRenderTarget::PrepareSpotLightPage(CRender& Renderer, std::span<light* const> Page, u32 FirstMarker)
{
	if (!SpotLightRecorder)
	{
		SpotLightRecorder = xr_make_unique<SpotLightRecording>();
	}
	return SpotLightRecorder->Prepare(Renderer, Page, FirstMarker);
}

u32 CRenderTarget::TryExecuteSpotLightPage(CRender& Renderer, std::span<light* const> Lights)
{
	return SpotLightRecorder ? SpotLightRecorder->TryExecute(Renderer, Lights) : 0;
}
