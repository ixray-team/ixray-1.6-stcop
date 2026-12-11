#include "stdafx.h"
#include "SpotLightRecording.h"
#include "SpotShadowDetails.h"
#include "StaticSceneCapture.h"
#include "../xrRender/DetailManager.h"
#include "../xrRender/dxRenderDeviceRender.h"
#include "../xrRender/du_cone.h"
#include "../xrRender/du_sphere.h"
#include "../xrRender/du_sphere_part.h"
#include "../../xrCore/Platform/PlatformAPI.h"
#include <algorithm>
#include <atomic>
#include <bit>
#include <cstddef>
#include <cstring>
#include <iterator>
#include <thread>
#include <tuple>

extern float r_dtex_range;
extern float r__dtex_range;

namespace SpotLightCommands
{
constexpr GUID LayoutTag{0xa0c21ca8, 0xdb10, 0x4b43, {0x9f, 0x21, 0x44, 0x2a, 0x56, 0x75, 0x24, 0xb3}};
constexpr u32 BufferSlots = D3D11_COMMONSHADER_CONSTANT_BUFFER_API_SLOT_COUNT;
constexpr u32 ResourceSlots = D3D11_COMMONSHADER_SAMPLER_SLOT_COUNT;
constexpr u32 BufferBytes = 4096;
constexpr u32 DetailCapacities[]{64, 128, 256, 512, 1024, 2048, 4096, 8192};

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
	Fvector4 ShadowTile;
	xr_array<Fvector4, 2> Lightmap;
	Fvector4 LightmapW;
	Fvector4 Position;
	Fvector4 Color;
	s32 Hud = 0;
	Fmatrix InverseProject;
	Fmatrix InverseHudProject;
	Fmatrix HudProject;
	Fvector4 PositionDecompression;
	Fvector4 Jitter;
	Fmatrix ViewProjection;
	Fvector4 DetailWave;
	Fvector4 DetailWind;
	float AlphaReference;
	Fmatrix WorldView;
	Fmatrix OldWorldViewProjection;
	Fvector4 SurfaceMaterial;
	Fvector4 Parallax;
	Fvector4 DetailParameters;
};

struct ConstantDesc
{
	const char* Name;
	u32 Member;
	u32 Size;
	D3D_SHADER_VARIABLE_CLASS Class;
	u32 Elements;
	u32 Rows = 4;
};

constexpr ConstantDesc ConstantFields[]{
	{"m_WVP", offsetof(Constants, WorldViewProjection), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_texgen", offsetof(Constants, Texgen), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_texgen_J", offsetof(Constants, TexgenJitter), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_shadow", offsetof(Constants, Shadow), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_shadow_tile", offsetof(Constants, ShadowTile), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"m_lmap", offsetof(Constants, Lightmap), 2 * sizeof(Fvector4), D3D_SVC_VECTOR, 2},
	{"m_lmap_w", offsetof(Constants, LightmapW), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"Ldynamic_pos", offsetof(Constants, Position), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"Ldynamic_color", offsetof(Constants, Color), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"Ldynamic_hud", offsetof(Constants, Hud), sizeof(s32), D3D_SVC_SCALAR, 0},
	{"m_invP", offsetof(Constants, InverseProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_invP_hud", offsetof(Constants, InverseHudProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"m_P_hud", offsetof(Constants, HudProject), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"pos_decompression_params2", offsetof(Constants, PositionDecompression), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"m_taa_jitter", offsetof(Constants, Jitter), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"m_VP", offsetof(Constants, ViewProjection), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"wave", offsetof(Constants, DetailWave), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"dir2D", offsetof(Constants, DetailWind), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"def_aref", offsetof(Constants, AlphaReference), sizeof(float), D3D_SVC_SCALAR, 0},
	{"m_WV", offsetof(Constants, WorldView), 3 * sizeof(Fvector4), D3D_SVC_MATRIX_ROWS, 0, 3},
	{"m_WVP_old", offsetof(Constants, OldWorldViewProjection), sizeof(Fmatrix), D3D_SVC_MATRIX_ROWS, 0},
	{"L_material", offsetof(Constants, SurfaceMaterial), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"parallax", offsetof(Constants, Parallax), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
	{"dt_params", offsetof(Constants, DetailParameters), sizeof(Fvector4), D3D_SVC_VECTOR, 0},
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
	u32 Structured = 0;
	bool CameraOnly = false;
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
			Type.Type != (Field->Member == offsetof(Constants, Hud) ? D3D_SVT_INT : D3D_SVT_FLOAT) ||
			(Field->Class == D3D_SVC_MATRIX_ROWS && (Type.Rows != Field->Rows || Type.Columns != 4)) ||
			Desc.Size != Field->Size || Desc.StartOffset + Desc.Size > BufferDesc.Size)
		{
			return false;
		}
		Output.Fields[Field - std::begin(ConstantFields)] = {u16(Desc.StartOffset), u8(Binding.BindPoint)};
		Output.CameraOnly |= Field->Member >= offsetof(Constants, WorldView);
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
	bool Point = false;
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
	bool Shadowed;
	bool Point;
};

struct PageJob
{
	xr_vector<Pass> Passes;
	xr_vector<LightDraw> Draws;
	Native<ID3D11CommandList> Commands;
	u32 FirstMarker = 0;
};

struct DetailModel
{
	xr_array<xr_vector<CDetail::SlotItem>, 2> Instances;
	u32 Vertices;
	u32 Primitives;
	Pass Material;
};

struct DetailBuffer
{
	Native<ID3D11Buffer> Instances;
	Native<ID3D11ShaderResourceView> Resource;
};

bool CapturePass(Pass& Output, const SPass& Material, const SGeometry& Geometry, ID3D11Resource* Accumulator, bool Mask, bool Point, bool Detail = false)
{
	if (!Material.vs || !Material.vs->vs || !Material.vs->signature || !Material.ps || !Material.ps->ps ||
		(Material.gs && Material.gs->gs) || (Material.hs && Material.hs->sh) || (Material.ds && Material.ds->sh) ||
		(Material.cs && Material.cs->sh) || !Material.state || !Material.state->state || !Geometry.dcl ||
		!ReadLayout(*Material.vs->vs, Output.VertexLayout) || !ReadLayout(*Material.ps->ps, Output.PixelLayout) ||
		Output.VertexLayout.CameraOnly || Output.PixelLayout.CameraOnly ||
		Output.VertexLayout.Textures || Output.VertexLayout.Samplers || Output.PixelLayout.Structured ||
		Output.VertexLayout.Structured != u32(Detail))
	{
		return false;
	}
	ID3D11InputLayout* InputLayout = nullptr;
	if (FAILED(Geometry.dcl->GetOrCreateInputLayout(*Material.vs, Geometry.vb_stride, InputLayout)) || !InputLayout)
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
	if (Detail && State.GetDepthOnlyStates(Rasterizer, Depth, Blend) != dx10State::DepthOnlyState::Compatible)
	{
		return false;
	}
	Rasterizer->GetDesc(&Output.Rasterizer);
	Depth->GetDesc(&Output.Depth);
	if (Output.Rasterizer.ScissorEnable || (Detail && Output.Rasterizer.CullMode != D3D11_CULL_NONE))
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
	Output.Point = Point;
	Output.VertexShader = Retain(Material.vs->vs);
	Output.PixelShader = Retain(Material.ps->ps);
	Output.InputLayout = Retain(InputLayout);
	Output.Vertices = Retain(VertexBuffer);
	Output.Indices = Retain(IndexBuffer);
	Output.Blend = Retain(Blend);
	if (Detail)
	{
		Output.FrontCull = Retain(Rasterizer);
		Output.FrontStencil = Retain(Depth);
	}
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
		const auto Compare = Material.Point && !Material.Mask ? D3D11_COMPARISON_EQUAL : D3D11_COMPARISON_LESS_EQUAL;
		Desc.FrontFace = {D3D11_STENCIL_OP_KEEP, DepthFail, D3D11_STENCIL_OP_KEEP, Compare};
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
void BindGeometry(ID3D11DeviceContext* Deferred, const Pass& Material)
{
	const u32 Offset = 0;
	auto* Vertices = Material.Vertices.get();
	Deferred->IASetInputLayout(Material.InputLayout.get());
	Deferred->IASetVertexBuffers(0, 1, &Vertices, &Material.Stride, &Offset);
	Deferred->IASetIndexBuffer(Material.Indices.get(), DXGI_FORMAT_R16_UINT, 0);
}


class CommandBindings
{
	using ConstantBuffers = xr_array<Native<ID3D11Buffer>, BufferSlots>;

	bool BindConstants(ID3D11Device* NativeDevice, ID3D11DeviceContext* Deferred, const Layout& Layout, const Constants& Values, ConstantBuffers& Buffers, bool Vertex)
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
				if (FAILED(NativeDevice->CreateBuffer(&Desc, nullptr, &Result)))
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

public:
	bool BindPass(ID3D11Device* NativeDevice, ID3D11DeviceContext* Deferred, const Pass& Material, const Constants& Values)
	{
		if (!BindConstants(NativeDevice, Deferred, Material.VertexLayout, Values, VertexConstants, true) ||
			!BindConstants(NativeDevice, Deferred, Material.PixelLayout, Values, PixelConstants, false))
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
		Deferred->VSSetShader(Material.VertexShader.get(), nullptr, 0);
		Deferred->PSSetShader(Material.PixelShader.get(), nullptr, 0);
		Deferred->PSSetShaderResources(0, ResourceSlots, Views.data());
		Deferred->PSSetSamplers(0, ResourceSlots, Samplers.data());
		Deferred->OMSetBlendState(Material.Blend.get(), BlendFactor, u32(-1));
		return true;
	}

private:
	ConstantBuffers VertexConstants;
	ConstantBuffers PixelConstants;
};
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
		else if (Binding.Type == D3D_SIT_STRUCTURED && Binding.BindPoint < ResourceSlots)
		{
			Result.Structured |= 1u << Binding.BindPoint;
		}
		else
		{
			return;
		}
	}
	Shader.SetPrivateData(LayoutTag, sizeof(Result), &Result);
}

namespace
{
using CameraDraws = R_dsgraph::CameraStaticDraws;

struct CameraMaterial
{
	Pass Material;
	ref_vs VertexShader;
	ref_ctable Constants;
	ref_texture_list TextureList;
	xr_array<const CTexture*, ResourceSlots> Textures{};
	const CTexture* BaseTexture = nullptr;
	Fvector4 DetailParameters{};
	u32 StencilRef = u32(-1);

	bool Matches(const dx10State& State) const
	{
		ID3D11RasterizerState* Rasterizer;
		ID3D11DepthStencilState* Depth;
		ID3D11BlendState* Blend;
		if (State.GetStencilRef() != StencilRef || !State.GetNativePassStates(Rasterizer, Depth, Blend) || Rasterizer != Material.FrontCull.get() ||
			Depth != Material.FrontStencil.get() || Blend != Material.Blend.get())
		{
			return false;
		}
		for (u32 Slots = Material.PixelLayout.Textures; Slots; Slots &= Slots - 1)
		{
			const u32 Slot = std::countr_zero(Slots);
			auto* View = Textures[Slot]->GetLoadedStaticView();
			if (!View || View->GetRawSRV() != Material.Textures[Slot].get())
			{
				return false;
			}
		}
		return true;
	}
};

struct CameraBatch
{
	xr_shared_ptr<const CameraMaterial> Material;
	xr_shared_ptr<const xr_vector<CameraDraws::Mesh>> Meshes;
	float MaterialCoefficient = 0.f;
};

using CameraMaterialKey = std::tuple<const SVS*, ID3D11PixelShader*, const dx10State*, const R_constant_table*, const STextureList*>;

bool SupportsCameraLayout(const Layout& Shader)
{
	if (Shader.Structured)
	{
		return false;
	}
	for (u32 Index = 0; Index < std::size(ConstantFields); ++Index)
	{
		const auto Member = ConstantFields[Index].Member;
		if (Shader.Fields[Index].Slot != u8(-1) && Member != offsetof(Constants, WorldViewProjection) &&
			Member != offsetof(Constants, Jitter) && Member != offsetof(Constants, AlphaReference) &&
			Member < offsetof(Constants, WorldView))
		{
			return false;
		}
	}
	return true;
}

bool CaptureCameraMaterial(CameraMaterial& Capture, const CameraDraws::Group& Group)
{
	if (!Group.VertexShader || !Group.VertexShader->vs || !Group.VertexShader->signature ||
		!Group.VertexShader->signature->signature || !Group.PixelShader)
	{
		return false;
	}
	auto& Material = Capture.Material;
	if (!ReadLayout(*Group.VertexShader->vs, Material.VertexLayout) || !ReadLayout(*Group.PixelShader, Material.PixelLayout) ||
		Material.VertexLayout.Textures || Material.VertexLayout.Samplers ||
		!SupportsCameraLayout(Material.VertexLayout) || !SupportsCameraLayout(Material.PixelLayout))
	{
		return false;
	}
	ID3D11RasterizerState* Rasterizer;
	ID3D11DepthStencilState* Depth;
	ID3D11BlendState* Blend;
	if (!Group.State->GetNativePassStates(Rasterizer, Depth, Blend))
	{
		return false;
	}
	D3D11_RASTERIZER_DESC RasterizerDesc{};
	D3D11_DEPTH_STENCIL_DESC DepthDesc{};
	Rasterizer->GetDesc(&RasterizerDesc);
	Depth->GetDesc(&DepthDesc);
	const auto StencilRef = Group.State->GetStencilRef();
	if (RasterizerDesc.ScissorEnable || (StencilRef != u32(-1) && StencilRef != 1) ||
		(DepthDesc.StencilEnable && StencilRef != 1))
	{
		return false;
	}
	const auto Base = Group.Constants ? Group.Constants->get("s_base") : ref_constant{};
	const CTexture* BaseTexture = nullptr;
	if (Group.Textures)
	{
		for (const auto& [Register, Texture] : *Group.Textures)
		{
			if (!Texture || Register >= ResourceSlots || !(Material.PixelLayout.Textures & (1u << Register)))
			{
				continue;
			}
			auto* View = Texture->GetLoadedStaticView();
			if (!View)
			{
				return false;
			}
			Material.Textures[Register] = Retain(static_cast<ID3D11ShaderResourceView*>(View->GetRawSRV()));
			Capture.Textures[Register] = Texture._get();
			if (Base && Register == Base->samp.index)
			{
				BaseTexture = Texture._get();
			}
		}
	}
	for (u32 Slot = 0; Slot < ResourceSlots; ++Slot)
	{
		if (Material.PixelLayout.Textures & (1u << Slot) && !Material.Textures[Slot])
		{
			return false;
		}
		if (Material.PixelLayout.Samplers & (1u << Slot))
		{
			Material.Samplers[Slot] = Retain(Group.State->GetPixelSampler(Slot));
			if (!Material.Samplers[Slot])
			{
				return false;
			}
		}
	}
	for (u32 Index = 0; Index < std::size(ConstantFields); ++Index)
	{
		if (Material.VertexLayout.Fields[Index].Slot == u8(-1) && Material.PixelLayout.Fields[Index].Slot == u8(-1))
		{
			continue;
		}
		if (ConstantFields[Index].Member == offsetof(Constants, SurfaceMaterial))
		{
			if (!BaseTexture)
			{
				return false;
			}
			Capture.BaseTexture = BaseTexture;
		}
		if (ConstantFields[Index].Member == offsetof(Constants, DetailParameters))
		{
			const auto Constant = Group.Constants ? Group.Constants->get("dt_params") : ref_constant{};
			if (!BaseTexture || !Constant || !dxRenderDeviceRender::Instance().Resources->m_textures_description.GetDetailParameters(
				BaseTexture->cName, Constant->handler, Capture.DetailParameters))
			{
				return false;
			}
		}
	}
	Capture.VertexShader = Group.VertexShader;
	Capture.Constants = Group.Constants;
	Capture.TextureList = Group.Textures;
	Capture.StencilRef = StencilRef;
	Material.VertexShader = Retain(Group.VertexShader->vs);
	Material.PixelShader = Retain(Group.PixelShader);
	Material.FrontCull = Retain(Rasterizer);
	Material.FrontStencil = Retain(Depth);
	Material.Blend = Retain(Blend);
	return true;
}

Constants CameraConstants(const CRender& Renderer)
{
	Constants Values{};
	const auto& Transforms = RCache.xforms;
	Values.WorldViewProjection.transpose(Transforms.m_vp);
	Values.WorldView.transpose(Transforms.m_v);
	Fmatrix OldWorldViewProjection;
	OldWorldViewProjection.mul(Transforms.m_p_old, Transforms.m_wv_old);
	Values.OldWorldViewProjection.transpose(OldWorldViewProjection);
	Values.Jitter.set(ps_r_taa_jitter.x, ps_r_taa_jitter.y, ps_r_taa_jitter.z, float(Device.dwFrame));
	Values.AlphaReference = ps_r2_def_aref_quality / 255.f;
	Values.SurfaceMaterial.set(Renderer.o_hemi, Renderer.o_sun, 0.f, 0.f);
	const float DetailScale = 1.f / r_dtex_range;
	Values.Parallax.set(ps_r2_df_parallax_h, -ps_r2_df_parallax_h / 2.f, DetailScale, DetailScale);
	return Values;
}
} // namespace

class CameraStaticRecording::Frame
{
public:
	Frame()
	{
		ID3D11DeviceContext* Context = nullptr;
		if (!(RDevice->GetCreationFlags() & D3D11_CREATE_DEVICE_SINGLETHREADED) &&
			SUCCEEDED(RDevice->CreateDeferredContext(0, &Context)))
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
			State.store(Work::Stop, std::memory_order_release);
			State.notify_one();
			Worker.join();
		}
	}

	void Prepare(const CRender& Renderer, const CameraDraws& Draws)
	{
		PROF_EVENT("Render.StaticScene.GBuffer.Prepare");
		if (!Deferred || State.load(std::memory_order_acquire) == Work::Pending)
		{
			return;
		}
		const auto& Target = *Renderer.Target;
		if (!Target.rt_Color || !Target.rt_Color->pRT || !Target.rt_Normal || !Target.rt_Normal->pRT ||
			!Target.rt_Surface || !Target.rt_Surface->pRT || !RDepth ||
			(!Renderer.o.dx11_disable_motion_vectors && (!Target.rt_Velocity || !Target.rt_Velocity->pRT)))
		{
			return;
		}
		Source = &Draws;
		FrameId = Device.dwFrame;
		JobRange = {};
		Batches.clear();
		Commands.reset();
		const auto CurrentMaterialSettings = std::tuple(ps_r__tf_Anisotropic, SSManager.GetMipLodBias(), r__dtex_range);
		if (MaterialSettings != CurrentMaterialSettings)
		{
			Materials.clear();
			MaterialSettings = CurrentMaterialSettings;
		}
		u32 CurrentFirst = 0;
		u32 CurrentDraws = 0;
		u32 BestDraws = 0;
		for (u32 Index = 0; Index < Draws.Groups.size(); ++Index)
		{
			CameraBatch Batch;
			const auto& Group = Draws.Groups[Index];
			if (Group.RecordingMeshes && Group.State)
			{
				const CameraMaterialKey Key{Group.VertexShader, Group.PixelShader, Group.State, Group.Constants, Group.Textures};
				auto Entry = Materials.find(Key);
				if (Entry != Materials.end() && !Entry->second->Matches(*Group.State))
				{
					Materials.erase(Entry);
					Entry = Materials.end();
				}
				if (Entry == Materials.end())
				{
					auto Capture = xr_make_shared<CameraMaterial>();
					SSManager.SetMaxAnisotropy(ps_r__tf_Anisotropic);
					if (CaptureCameraMaterial(*Capture, Group))
					{
						Entry = Materials.emplace(Key, std::move(Capture)).first;
					}
				}
				if (Entry != Materials.end())
				{
					Batch.Material = Entry->second;
					Batch.Meshes = Group.RecordingMeshes;
					if (const auto* Texture = Batch.Material->BaseTexture)
					{
						Batch.MaterialCoefficient = Renderer.GetMaterialCoefficient(Texture->m_material);
					}
				}
			}
			if (!Batch.Material)
			{
				CurrentFirst = Index + 1;
				CurrentDraws = 0;
			}
			else
			{
				CurrentDraws += u32(Batch.Meshes->size());
				if (CurrentDraws > BestDraws)
				{
					BestDraws = CurrentDraws;
					JobRange = {CurrentFirst, Index + 1};
				}
			}
			Batches.push_back(std::move(Batch));
		}
		if (!BestDraws)
		{
			PROF_EVENT("Render.StaticScene.GBuffer.NoEligibleGroups");
			return;
		}
		Values = CameraConstants(Renderer);
		Colors = {Retain(static_cast<ID3D11RenderTargetView*>(Target.rt_Color->pRT->GetRawRTV())),
			Retain(static_cast<ID3D11RenderTargetView*>(Target.rt_Normal->pRT->GetRawRTV())),
			Retain(static_cast<ID3D11RenderTargetView*>(Target.rt_Surface->pRT->GetRawRTV())),
			Renderer.o.dx11_disable_motion_vectors ? Native<ID3D11RenderTargetView>{} :
				Retain(static_cast<ID3D11RenderTargetView*>(Target.rt_Velocity->pRT->GetRawRTV()))};
		Depth = Retain(static_cast<ID3D11DepthStencilView*>(RDepth->GetRawDSV()));
		Viewport = {0.f, 0.f, float(Target.rt_Color->dwWidth), float(Target.rt_Color->dwHeight), 0.f, 1.f};
		State.store(Work::Pending, std::memory_order_release);
		State.notify_one();
	}

	std::optional<Range> GetReadyRange(const CRender& Renderer, const CameraDraws& Draws) const
	{
		if (Source != &Draws || Device.dwFrame != FrameId || JobRange.First == JobRange.End)
		{
			return std::nullopt;
		}
		if (State.load(std::memory_order_acquire) != Work::Ready)
		{
			PROF_EVENT("Render.StaticScene.GBuffer.Late");
			return std::nullopt;
		}
		const auto Current = CameraConstants(Renderer);
		if (!Commands || std::memcmp(&Values.WorldViewProjection, &Current.WorldViewProjection, sizeof(Fmatrix)) != 0 ||
			std::memcmp(&Values.WorldView, &Current.WorldView, sizeof(Fmatrix)) != 0 ||
			std::memcmp(&Values.OldWorldViewProjection, &Current.OldWorldViewProjection, sizeof(Fmatrix)) != 0 ||
			std::memcmp(&Values.Jitter, &Current.Jitter, sizeof(Fvector4)) != 0 ||
			std::memcmp(&Values.Parallax, &Current.Parallax, sizeof(Fvector4)) != 0 ||
			Values.SurfaceMaterial.x != Current.SurfaceMaterial.x || Values.SurfaceMaterial.y != Current.SurfaceMaterial.y ||
			Values.AlphaReference != Current.AlphaReference)
		{
			PROF_EVENT("Render.StaticScene.GBuffer.Fallback");
			return std::nullopt;
		}
		for (u32 Index = JobRange.First; Index < JobRange.End; ++Index)
		{
			if (Draws.Groups[Index].Items->size() != Batches[Index].Meshes->size())
			{
				return std::nullopt;
			}
		}
		return JobRange;
	}

	void Execute(CRender& Renderer)
	{
		PROF_EVENT("Render.StaticScene.GBuffer.Execute");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Draws", Calls);
		OPTICK_TAG("Static groups", JobRange.End - JobRange.First);
#endif
		RContext->ExecuteCommandList(Commands.get(), TRUE);
		Commands.reset();
		Renderer.avg_lit_color = Renderer.avg_lit_dir = {0, 0, 0};
		RCache.stat.calls += Calls;
		RCache.stat.verts += Vertices;
		RCache.stat.polys += Primitives;
		RCache.stat.r.s_static.verts += Vertices;
		RCache.stat.r.s_static.dips += Calls;
	}

private:
	enum class Work : u8 { Ready, Pending, Stop };

	void Run()
	{
		Platform::SetThreadName("X-Ray G-buffer Recording");
		PROF_THREAD("X-Ray G-buffer Recording");
		for (;;)
		{
			State.wait(Work::Ready, std::memory_order_acquire);
			if (State.load(std::memory_order_acquire) == Work::Stop)
			{
				return;
			}
			{
				PROF_EVENT("Render.StaticScene.GBuffer.Record");
				const bool Complete = Record();
				ID3D11CommandList* List = nullptr;
				const HRESULT Result = Deferred->FinishCommandList(FALSE, &List);
				Commands.reset(List);
				if (!Complete || FAILED(Result))
				{
					Commands.reset();
				}
			}
			State.store(Work::Ready, std::memory_order_release);
			State.notify_all();
		}
	}

	bool Record()
	{
		Calls = Vertices = Primitives = 0;
		Deferred->ClearState();
		ID3D11RenderTargetView* Targets[]{Colors[0].get(), Colors[1].get(), Colors[2].get(), Colors[3].get()};
		Deferred->OMSetRenderTargets(Colors[3] ? 4 : 3, Targets, Depth.get());
		Deferred->RSSetViewports(1, &Viewport);
		Deferred->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		Constants BatchValues = Values;
		for (u32 Index = JobRange.First; Index < JobRange.End; ++Index)
		{
			const auto& Batch = Batches[Index];
			const auto& Material = Batch.Material->Material;
			BatchValues.SurfaceMaterial.w = Batch.MaterialCoefficient;
			BatchValues.DetailParameters = Batch.Material->DetailParameters;
			if (!Bindings.BindPass(DeviceOwner.get(), Deferred.get(), Material, BatchValues))
			{
				return false;
			}
			Deferred->RSSetState(Material.FrontCull.get());
			Deferred->OMSetDepthStencilState(Material.FrontStencil.get(), 1);
			const SGeometry* Bound = nullptr;
			for (const auto& Mesh : *Batch.Meshes)
			{
				const auto* Geometry = Mesh.Geometry._get();
				if (Geometry != Bound)
				{
					ID3D11InputLayout* Layout = nullptr;
					if (!Geometry->dcl || FAILED(Geometry->dcl->GetOrCreateInputLayout(*Batch.Material->VertexShader, Geometry->vb_stride, Layout)) || !Layout)
					{
						return false;
					}
					auto* Vertex = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry->vb));
					auto* IndexBuffer = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Geometry->ib));
					if (!Vertex || !IndexBuffer)
					{
						return false;
					}
					const u32 Offset = 0;
					Deferred->IASetInputLayout(Layout);
					Deferred->IASetVertexBuffers(0, 1, &Vertex, &Geometry->vb_stride, &Offset);
					Deferred->IASetIndexBuffer(IndexBuffer, DXGI_FORMAT_R16_UINT, 0);
					Bound = Geometry;
				}
				if (Mesh.PrimitiveCount)
				{
					Deferred->DrawIndexed(Mesh.PrimitiveCount * 3, Mesh.FirstIndex, Mesh.BaseVertex);
					++Calls;
					Vertices += Mesh.VertexCount;
					Primitives += Mesh.PrimitiveCount;
				}
			}
		}
		return true;
	}

	Native<ID3D11Device> DeviceOwner;
	Native<ID3D11DeviceContext> Deferred;
	Native<ID3D11CommandList> Commands;
	xr_array<Native<ID3D11RenderTargetView>, 4> Colors;
	Native<ID3D11DepthStencilView> Depth;
	D3D11_VIEWPORT Viewport{};
	CommandBindings Bindings;
	const CameraDraws* Source = nullptr;
	u32 FrameId = u32(-1);
	Range JobRange{};
	Constants Values{};
	std::tuple<int, float, float> MaterialSettings{};
	xr_map<CameraMaterialKey, xr_shared_ptr<const CameraMaterial>> Materials;
	xr_vector<CameraBatch> Batches;
	u32 Calls = 0;
	u32 Vertices = 0;
	u32 Primitives = 0;
	std::atomic<Work> State{Work::Ready};
	std::jthread Worker;
};

CameraStaticRecording::CameraStaticRecording() : Data(std::make_unique<Frame>()) {}
CameraStaticRecording::~CameraStaticRecording() = default;

void CameraStaticRecording::Prepare(const CRender& Renderer, const CameraDraws& Draws)
{
	Data->Prepare(Renderer, Draws);
}

std::optional<CameraStaticRecording::Range> CameraStaticRecording::GetReadyRange(const CRender& Renderer, const CameraDraws& Draws) const
{
	return Data->GetReadyRange(Renderer, Draws);
}

void CameraStaticRecording::Execute(CRender& Renderer)
{
	Data->Execute(Renderer);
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

	bool Begin(CRender& Renderer)
	{
		PROF_EVENT("Render.SpotLight.Prepare");
		auto& Target = *Renderer.Target;
		if (!Deferred || State.load(std::memory_order_acquire) == Work::Pending || !Target.rt_Accumulator ||
			!Target.rt_Accumulator->pRT || !RDepth ||
			Renderer.o.nvstencil ||
			(Renderer.o.nvdbt && ps_r2_ls_flags.test(R2FLAG_USE_NVDBT)))
		{
			return false;
		}
		Pages.clear();
		ReadyPages.store(0, std::memory_order_relaxed);
		FrameNumber = Device.dwFrame;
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
			return false;
		}
		return true;
	}

	std::optional<PagePlan> AddPage(CRender& Renderer, std::span<light* const> Page, u32 Marker, std::span<light* const> Leading)
	{
		PROF_EVENT("Render.SpotLight.CapturePage");
		auto& Target = *Renderer.Target;
		PageJob Job;
		Job.FirstMarker = Marker;
		auto& Draws = Job.Draws;
		auto& Passes = Job.Passes;
		ID3D11Resource* Resource = nullptr;
		Color->GetResource(&Resource);
		const Native<ID3D11Resource> Accumulator(Resource);
		u32 LeadingCount = 0;
		for (auto* Light : Leading)
		{
			if (!CaptureLight(Job, Target, *Light, nullptr, false, Accumulator.get()))
			{
				Draws.clear();
				Passes.clear();
				Job.FirstMarker += 2 * u32(Leading.size());
				break;
			}
		}
		LeadingCount = u32(Draws.size());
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
				Job.FirstMarker += 2;
				continue;
			}

			if (!CaptureLight(Job, Target, **It, Graph, Translucent, Accumulator.get()))
			{
				PROF_EVENT("Render.SpotLight.UnsupportedPass");
				return std::nullopt;
			}
		}
		// A marker wrap clears part of stencil and must occur in the immediate path.
		if (Draws.empty() || Job.FirstMarker + 2 * Draws.size() > 255)
		{
			PROF_EVENT("Render.SpotLight.RejectedBatch");
			return std::nullopt;
		}
		const u32 Index = u32(Pages.size());
		Pages.push_back(std::move(Job));
		return PagePlan{Index, LightOffset, LeadingCount};
	}

	void Submit()
	{
		if (!Pages.empty())
		{
			State.store(Work::Pending, std::memory_order_release);
			State.notify_one();
		}
	}

	u32 TryExecute(CRender& Renderer, const PagePlan& Plan, std::span<light* const> Lights, std::span<light* const> Leading)
	{
		if (Plan.Job >= ReadyPages.load(std::memory_order_acquire))
		{
			PROF_EVENT("Render.SpotLight.Late");
			return 0;
		}
		auto& Job = Pages[Plan.Job];
		if (!Job.Commands)
		{
			return 0;
		}
		auto& Target = *Renderer.Target;
		const auto Recorded = std::span(Job.Draws);
		const auto Shadowed = Recorded.subspan(Plan.LeadingLights);
		if (FrameNumber != Device.dwFrame || Target.dwAccumulatorClearMark != Device.dwFrame || Job.FirstMarker != Target.dwLightMarkerID ||
			!std::ranges::equal(Recorded.first(Plan.LeadingLights), Leading, [](const LightDraw& Draw, const light* Light) {
				return Draw.Source == Light && !Light->flags.bShadow && !Light->flags.bHudMode;
			}) ||
			Lights.size() < Shadowed.size() || !std::ranges::equal(Shadowed, Lights.first(Shadowed.size()), [](const LightDraw& Draw, const light* Light) {
				return Draw.Source == Light && Draw.AtlasX == Light->X.S.posX && Draw.AtlasY == Light->X.S.posY &&
					Draw.AtlasSize == Light->X.S.size && Draw.Translucent == Light->X.S.transluent;
			}))
		{
			PROF_EVENT("Render.SpotLight.Mismatch");
			return 0;
		}
		PROF_EVENT("Render.SpotLight.Execute");
#if defined(IXRAY_PROFILER)
		OPTICK_TAG("Spot lights", u32(Shadowed.size()));
		OPTICK_TAG("Unshadowed lights", Plan.LeadingLights);
#endif
		RContext->ExecuteCommandList(Job.Commands.get(), TRUE);
		Job.Commands.reset();
		// Immediate light accumulation returns from the shadow view to the camera view.
		RCache.set_xform_view(Device.mView);
		RCache.set_xform_project(Device.mProject);
		Target.dwLightMarkerID += 2 * u32(Job.Draws.size());
		Renderer.stats.l_visible += u32(Job.Draws.size());
		for (const auto& Draw : Job.Draws)
		{
			RCache.stat.calls += 3;
			RCache.stat.verts += 3 * Draw.VertexCount;
			RCache.stat.polys += 3 * Draw.FaceCount;
		}
		return u32(Job.Draws.size());
	}

private:
	enum class Work : u32 { Idle, Pending, Ready, Stopped };

	bool CaptureLight(PageJob& Job, CRenderTarget& Target, light& Light, const SubspaceCapture::Graph* Graph, bool Translucent, ID3D11Resource* Accumulator)
	{
		const bool Shadowed = Graph != nullptr;
		const bool Omni = Light.flags.type == IRender_Light::OMNIPART;
		const bool Point = Light.flags.type == IRender_Light::POINT;
		if (Light.flags.bHudMode || (!Shadowed && Light.flags.bShadow) || (!Omni && !Point && Light.flags.type != IRender_Light::SPOT))
		{
			return false;
		}
		const auto& Shadow = Light.X.S;
		const u32 Element = !Shadowed ? SE_L_UNSHADOWED : Translucent ? SE_L_TRANSLUENT :
			Shadow.size == u32(RImplementation.o.smapsize) ? SE_L_FULLSIZE : SE_L_NORMAL;
		const auto& Shader = Omni || Point ? (Light.s_point ? Light.s_point : Target.s_accum_point) :
			(Light.s_spot ? Light.s_spot : Target.s_accum_spot);
		const auto& Geometry = Point ? Target.g_accum_point : Omni ? Target.g_accum_omnipart : Target.g_accum_spot;
		if (!Shader || !Target.s_accum_mask || !Geometry)
		{
			return false;
		}
		const u32 Mask = AddPass(Job, Target.s_accum_mask->E[Point ? SE_MASK_POINT : SE_MASK_SPOT], *Geometry, Accumulator, true, Point);
		const u32 Shade = AddPass(Job, Shader->E[Element], *Geometry, Accumulator, false, Point);
		if (Mask == u32(-1) || Shade == u32(-1))
		{
			return false;
		}
		// Unshadowed points do not populate either projection constant.
		if (Point)
		{
			const auto& Layout = Job.Passes[Shade].PixelLayout;
			for (u32 Index = 0; Index < std::size(ConstantFields); ++Index)
			{
				const auto Member = ConstantFields[Index].Member;
				if (Layout.Fields[Index].Slot != u8(-1) &&
					(Member == offsetof(Constants, Shadow) || Member == offsetof(Constants, ShadowTile) ||
						Member == offsetof(Constants, Lightmap) || Member == offsetof(Constants, LightmapW)))
				{
					return false;
				}
			}
		}
		Fvector LightColor{Light.color.r, Light.color.g, Light.color.b};
		if (!Point)
		{
			LightColor.mul(Light.get_LOD());
		}
		Fmatrix Identity;
		Identity.identity();
		Job.Draws.push_back({&Light, Light.m_xform, Shadowed ? Graph->View : Identity,
			Shadowed ? Graph->Projection : Identity, Point ? Identity : Shadow.view, Point ? Identity : Shadow.project,
			Shadowed ? Target.GetSpotShadowTexelAdjust(Light) : Identity, Light.position, LightColor, 1.f / (Light.range * Light.range),
			Mask, Shade, u32(Point ? DU_SPHERE_NUMVERTEX : Omni ? DU_SPHERE_PART_NUMVERTEX : DU_CONE_NUMVERTEX),
			u32(Point ? DU_SPHERE_NUMFACES : Omni ? DU_SPHERE_PART_NUMFACES : DU_CONE_NUMFACES),
			Shadowed ? Shadow.posX : 0, Shadowed ? Shadow.posY : 0, Shadowed ? Shadow.size : 0, Translucent, Shadowed, Point});
		return true;
	}

	u32 AddPass(PageJob& Job, const ref_selement& Element, const SGeometry& Geometry, ID3D11Resource* Accumulator, bool Mask, bool Point)
	{
		if (!Element || Element->passes.size() != 1 || !Element->passes[0])
		{
			return u32(-1);
		}
		auto& Passes = Job.Passes;
		const auto& Source = *Element->passes[0];
		const auto Existing = std::ranges::find_if(Passes, [&](const Pass& Material) {
			return Material.Source == &Source && Material.Geometry == &Geometry && Material.Mask == Mask && Material.Point == Point;
		});
		if (Existing != Passes.end())
		{
			return u32(Existing - Passes.begin());
		}
		Pass Material;
		if (!CapturePass(Material, Source, Geometry, Accumulator, Mask, Point))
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
			for (u32 Index = 0; Index < Pages.size(); ++Index)
			{
				auto& Job = Pages[Index];
				PROF_EVENT("Render.SpotLight.Record");
				const bool Complete = Record(Job);
				ID3D11CommandList* List = nullptr;
				const auto Result = Deferred->FinishCommandList(FALSE, &List);
				Native<ID3D11CommandList> Recorded(List);
				if (Complete && SUCCEEDED(Result))
				{
					Job.Commands = std::move(Recorded);
				}
				else
				{
					PROF_EVENT("Render.SpotLight.RecordFailed");
				}
				ReadyPages.store(Index + 1, std::memory_order_release);
			}
			State.store(Work::Ready, std::memory_order_release);
			State.notify_all();
		}
	}

	bool Record(PageJob& Job)
	{
		for (auto& Material : Job.Passes)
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
		u32 Marker = Job.FirstMarker;
		for (const auto& Draw : Job.Draws)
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

			if (!Draw.Point)
			{
				Fmatrix Project;
				Fmatrix Cookie;
				Project.mul(CookieAdjust, Draw.CookieProjection);
				Cookie.mul(Draw.CookieView, InverseView);
				Cookie.mulA_44(Project);
				Values.Lightmap[0] = {Cookie._11, Cookie._21, Cookie._31, Cookie._41};
				Values.Lightmap[1] = {Cookie._12, Cookie._22, Cookie._32, Cookie._42};
				Values.LightmapW = {Cookie._14, Cookie._24, Cookie._34, Cookie._44};
				if (Draw.Shadowed)
				{
					Values.ShadowTile = CRenderTarget::GetSpotShadowUvBounds(Draw.ShadowAdjust);
					Project.mul(Draw.ShadowAdjust, Draw.ShadowProjection);
					Values.Shadow.mul(Draw.ShadowView, InverseView);
					Values.Shadow.mulA_44(Project);
				}
				else
				{
					Values.Shadow = Cookie;
				}
				Values.Shadow.transpose();
			}

			Fvector Position;
			View.transform_tiny(Position, Draw.Position);
			Values.Position = {Position.x, Position.y, Position.z, Draw.InverseRangeSquared};
			Values.Color = {Draw.Color.x, Draw.Color.y, Draw.Color.z, u_diffuse2s(Draw.Color.x, Draw.Color.y, Draw.Color.z)};
			const auto& Mask = Job.Passes[Draw.Mask];
			if (!Bindings.BindPass(DeviceOwner.get(), Deferred.get(), Mask, Values))
			{
				return false;
			}
			BindGeometry(Deferred.get(), Mask);
			Deferred->RSSetState(Mask.FrontCull.get());
			Deferred->OMSetDepthStencilState(Mask.FrontStencil.get(), Marker);
			Deferred->DrawIndexed(Draw.FaceCount * 3, 0, 0);
			Deferred->RSSetState(Mask.BackCull.get());
			Deferred->OMSetDepthStencilState(Mask.BackStencil.get(), 1);
			Deferred->DrawIndexed(Draw.FaceCount * 3, 0, 0);

			const auto& Shade = Job.Passes[Draw.Shade];
			if (!Bindings.BindPass(DeviceOwner.get(), Deferred.get(), Shade, Values))
			{
				return false;
			}
			BindGeometry(Deferred.get(), Shade);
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
	CommandBindings Bindings;
	xr_vector<PageJob> Pages;
	std::atomic<u32> ReadyPages{0};
	D3D11_VIEWPORT Viewport{};
	Fmatrix View;
	Fmatrix Projection;
	Fmatrix ProjectionUnjittered;
	Fmatrix HudProjection;
	Fmatrix CookieAdjust;
	Fvector4 Jitter;
	u32 FrameNumber = 0;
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

bool SpotLightRecording::Begin(CRender& Renderer)
{
	return Data->Begin(Renderer);
}

std::optional<SpotLightRecording::PagePlan> SpotLightRecording::AddPage(CRender& Renderer, std::span<light* const> Page,
	u32 FirstMarker, std::span<light* const> Leading)
{
	return Data->AddPage(Renderer, Page, FirstMarker, Leading);
}

void SpotLightRecording::Submit()
{
	Data->Submit();
}

u32 SpotLightRecording::TryExecute(CRender& Renderer, const PagePlan& Plan, std::span<light* const> Lights, std::span<light* const> Leading)
{
	return Data->TryExecute(Renderer, Plan, Lights, Leading);
}

bool CRenderTarget::BeginSpotLightPages(CRender& Renderer)
{
	if (!SpotLightRecorder)
	{
		SpotLightRecorder = xr_make_unique<SpotLightRecording>();
	}
	return SpotLightRecorder->Begin(Renderer);
}

u32 CRenderTarget::FirstNormalLightMarker(bool DrawSun) const
{
	const u32 Marker = dwAccumulatorClearMark == Device.dwFrame ? dwLightMarkerID : 5;
	return DrawSun ? (Marker + 2 > 255 ? 5 : Marker + 2) : Marker;
}

std::optional<SpotLightRecording::PagePlan> CRenderTarget::AddSpotLightPage(CRender& Renderer, std::span<light* const> Page,
	u32 FirstMarker, std::span<light* const> Leading)
{
	return SpotLightRecorder->AddPage(Renderer, Page, FirstMarker, Leading);
}

void CRenderTarget::SubmitSpotLightPages()
{
	SpotLightRecorder->Submit();
}

std::optional<SpotLightRecording::PagePlan> CRenderTarget::PrepareSpotLightPage(CRender& Renderer, std::span<light* const> Page,
	u32 FirstMarker, std::span<light* const> Leading)
{
	if (!BeginSpotLightPages(Renderer))
	{
		return std::nullopt;
	}
	const auto Plan = AddSpotLightPage(Renderer, Page, FirstMarker, Leading);
	SubmitSpotLightPages();
	return Plan;
}

u32 CRenderTarget::TryExecuteSpotLightPage(CRender& Renderer, const SpotLightRecording::PagePlan& Plan,
	std::span<light* const> Lights, std::span<light* const> Leading)
{
	return SpotLightRecorder ? SpotLightRecorder->TryExecute(Renderer, Plan, Lights, Leading) : 0;
}

class SpotShadowDetails::Frame
{
public:
	bool Capture(CRender& Renderer)
	{
		auto* Manager = Renderer.Details;
		if (!Manager || !Manager->dtFS || Manager->objects.empty() || !ps_r2_ls_flags.test(R2FLAG_LIGHTS_DETAILS) ||
			!psDeviceFlags.is(rsDetails))
		{
			return false;
		}
		PROF_EVENT("Render.SpotShadow.CaptureDetails");
		auto& Target = *Renderer.Target;
		auto* RTV = static_cast<ID3D11RenderTargetView*>(Target.rt_smap_surf->pRT->GetRawRTV());
		auto* DSV = static_cast<ID3D11DepthStencilView*>(Target.rt_smap_depth->pZRT->GetRawDSV());
		if (!RTV || !DSV || !Manager->objects[0].shader)
		{
			return false;
		}
		const auto& Element = Manager->objects[0].shader->E[SE_R2_DETAIL_SHADOW_HQ];
		if (!Element || Element->passes.size() != 1 || !Element->passes[0])
		{
			return false;
		}
		ID3D11Resource* Resource = nullptr;
		RTV->GetResource(&Resource);
		const Native<ID3D11Resource> Atlas(Resource);
		DetailModels.resize(Manager->objects.size());
		for (u32 Index = 0; Index < Manager->objects.size(); ++Index)
		{
			const auto& Object = Manager->objects[Index];
			auto& Model = DetailModels[Index];
			Model.Material = {};
			Model.Instances[0] = Object.m_items[Manager->render_key][1];
			Model.Instances[1] = Object.m_items[Manager->render_key][2];
			if (!Model.Instances[0].empty() || !Model.Instances[1].empty())
			{
				if (!Object.hw_Geom || !CapturePass(Model.Material, *Element->passes[0], *Object.hw_Geom, Atlas.get(), false, false, true))
				{
					PROF_EVENT("Render.SpotShadow.UnsupportedDetailMaterial");
					return false;
				}
				Model.Vertices = Object.number_vertices;
				Model.Primitives = Object.number_indices / 3;
			}
		}
		NativeDevice = Retain(RDevice);
		DetailColor = Retain(RTV);
		DetailDepth = Retain(DSV);
		DetailWaves[0].set(1.f / 5.f, 1.f / 7.f, 1.f / 3.f, Manager->m_time_pos).div(PI_MUL_2);
		DetailWaves[1].set(1.f / 3.f, 1.f / 7.f, 1.f / 5.f, Manager->m_time_pos).div(PI_MUL_2);
		DetailWinds = {Manager->wave_dir1, Manager->wave_dir2};
		DetailAlphaReference = ps_r2_def_aref_quality / 255.0f;
		return true;
	}

	bool EnsureDetailBuffer(DetailBuffer& Output, u32 Capacity)
	{
		if (Output.Instances && Output.Resource)
		{
			return true;
		}
		D3D11_BUFFER_DESC Desc{};
		Desc.ByteWidth = Capacity * sizeof(CDetail::SlotItem);
		Desc.Usage = D3D11_USAGE_DYNAMIC;
		Desc.BindFlags = D3D11_BIND_SHADER_RESOURCE;
		Desc.CPUAccessFlags = D3D11_CPU_ACCESS_WRITE;
		Desc.MiscFlags = D3D11_RESOURCE_MISC_BUFFER_STRUCTURED;
		Desc.StructureByteStride = sizeof(CDetail::SlotItem);
		ID3D11Buffer* Buffer = nullptr;
		if (FAILED(NativeDevice->CreateBuffer(&Desc, nullptr, &Buffer)))
		{
			return false;
		}
		Output.Instances.reset(Buffer);
		D3D11_SHADER_RESOURCE_VIEW_DESC View{};
		View.Format = DXGI_FORMAT_UNKNOWN;
		View.ViewDimension = D3D11_SRV_DIMENSION_BUFFER;
		View.Buffer.NumElements = Capacity;
		ID3D11ShaderResourceView* Resource = nullptr;
		const auto Result = NativeDevice->CreateShaderResourceView(Buffer, &View, &Resource);
		Output.Resource.reset(Resource);
		return SUCCEEDED(Result);
	}

	bool RecordDetailModel(ID3D11DeviceContext* Deferred, DrawStats& Stats, const SpotShadowDetails::View& View, const DetailModel& Model, u32 Wave)
	{
		const auto& Items = Model.Instances[Wave];
		if (Items.empty())
		{
			return true;
		}
		const auto Matching = std::ranges::lower_bound(DetailCapacities, Items.size());
		const auto Index = u32(std::min(Matching - std::begin(DetailCapacities), std::ssize(DetailCapacities) - 1));
		const u32 Capacity = DetailCapacities[Index];
		auto& Buffer = DetailBuffers[Index];
		const auto Draw = [&](u32 Count)
		{
			Deferred->Unmap(Buffer.Instances.get(), 0);
			Deferred->DrawIndexedInstanced(Model.Primitives * 3, Count, 0, 0, 0);
			++Stats.Calls;
			Stats.Vertices += Model.Vertices;
			Stats.Primitives += Model.Primitives;
		};
		D3D11_MAPPED_SUBRESOURCE Mapped{};
		u32 Count = 0;
		bool Bound = false;
		for (const auto& Item : Items)
		{
			if (View.Position.distance_to_sqr(Item.pos) >= View.RangeSquared)
			{
				continue;
			}
			if (!Bound)
			{
				if (!EnsureDetailBuffer(Buffer, Capacity))
				{
					return false;
				}
				auto* Resource = Buffer.Resource.get();
				Deferred->VSSetShaderResources(0, 1, &Resource);
				BindGeometry(Deferred, Model.Material);
				Bound = true;
			}
			if (Count == 0 && FAILED(Deferred->Map(Buffer.Instances.get(), 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
			{
				return false;
			}
			std::memcpy(static_cast<u8*>(Mapped.pData) + Count * sizeof(Item), &Item, sizeof(Item));
			if (++Count == Capacity)
			{
				Draw(Count);
				Count = 0;
			}
		}
		if (Count)
		{
			Draw(Count);
		}
		return true;
	}

	bool Record(ID3D11DeviceContext* Deferred, const SpotShadowDetails::View& View, DrawStats& Stats)
	{
		const auto Common = std::ranges::find_if(DetailModels, [](const DetailModel& Model) { return Model.Material.VertexShader != nullptr; });
		if (Common == DetailModels.end())
		{
			return true;
		}
		Deferred->ClearState();
		auto* RTV = DetailColor.get();
		Deferred->OMSetRenderTargets(1, &RTV, DetailDepth.get());
		Deferred->IASetPrimitiveTopology(D3D11_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
		Constants Values{};
		Values.AlphaReference = DetailAlphaReference;
		Deferred->RSSetViewports(1, &View.Viewport);
		Values.ViewProjection = View.ViewProjection;
		for (u32 Wave = 0; Wave < DetailWaves.size(); ++Wave)
		{
			Values.DetailWave = DetailWaves[Wave];
			Values.DetailWind = DetailWinds[Wave];
			if (!Bindings.BindPass(NativeDevice.get(), Deferred, Common->Material, Values))
			{
				return false;
			}
			Deferred->RSSetState(Common->Material.FrontCull.get());
			Deferred->OMSetDepthStencilState(Common->Material.FrontStencil.get(), 0);
			for (const auto& Model : DetailModels)
			{
				if (!RecordDetailModel(Deferred, Stats, View, Model, Wave))
				{
					return false;
				}
			}
		}
		return true;
	}

private:
	Native<ID3D11Device> NativeDevice;
	Native<ID3D11RenderTargetView> DetailColor;
	Native<ID3D11DepthStencilView> DetailDepth;
	xr_array<DetailBuffer, std::size(DetailCapacities)> DetailBuffers;
	xr_vector<DetailModel> DetailModels;
	xr_array<Fvector4, 2> DetailWaves;
	xr_array<Fvector4, 2> DetailWinds;
	float DetailAlphaReference = 0.f;
	CommandBindings Bindings;
};

void SpotShadowDetails::FrameDeleter::operator()(Frame* Value) const noexcept
{
	xr_delete(Value);
}

SpotShadowDetails::SpotShadowDetails()
	: Data(xr_make_unique<Frame>().release())
{
}

SpotShadowDetails::~SpotShadowDetails() = default;

bool SpotShadowDetails::Capture(CRender& Renderer)
{
	return Data->Capture(Renderer);
}

bool SpotShadowDetails::Record(ID3D11DeviceContext* Context, const View& Input, DrawStats& Stats)
{
	return Data->Record(Context, Input, Stats);
}
