#include "stdafx.h"
#include "dxRainRender.h"
#include "../../xrEngine/Rain.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "dxEnvironmentRender.h"
#include "xrRender_console.h"

dxRainRender::dxRainRender()
{
	AirShader.create("effects\\rain_instanced", "fx\\hud_rain");
	ImpactShader.create("effects\\rain_impact", "fx\\hud_rain");
	Geometry.create(EGeomSource::Ring);
	DropBounds.set(Fvector().set(0.f, 0.f, 0.f), 1.f);
}

dxRainRender::~dxRainRender() = default;

void dxRainRender::Copy(IRainRender& Source)
{
	// This object already owns its resources. No simulation state lives in the renderer.
	(void)Source;
}

dxRainRender* dxRainRender::Frame = nullptr;

void dxRainRender::Take(CEffect_Rain& Owner)
{
	// The drops are simulated on another thread
	xrCriticalSectionGuard Guard(Owner.rainCS);
	// The console setting for the next worker update
	Owner.RainDropsNearDistance = g_RainDropsNear;
	Frame = Owner.IsEnabled ? static_cast<dxRainRender*>(&*Owner.m_pRender) : nullptr;

	if (Frame)
	{
		Owner.BuildInstances();
		FrameState& State = Frame->State;
		State.RainInstances.assign(Owner.RainInstances.begin(), Owner.RainInstances.end());
		State.ImpactInstances.assign(Owner.ImpactInstances.begin(), Owner.ImpactInstances.end());
		State.RainColor = Owner.RainColor;
		State.RainLength = Owner.RainLength;
		State.RainWidth = Owner.RainWidth;
		State.RainDropsOpacity = Owner.RainDropsOpacity;
	}
}

void dxRainRender::Draw()
{
	if (Frame)
	{
		Frame->DrawState();
	}
}

// For a caller outside the frame's collect
void dxRainRender::Render(CEffect_Rain& Owner)
{
	Take(Owner);
	Draw();
}

void dxRainRender::DrawState()
{
	FrameState& Owner = State;
	if (Owner.RainInstances.empty() && Owner.ImpactInstances.empty())
	{
		return;
	}
	GPU_EVENT(Rain);
	GfxCmdList& Cmd = RImplementation.Imm();
	CRenderTarget& Target = *RImplementation.Target;
	const bool Pbr = g_RainShading == 2;

	// Rain has color-only output; leave the opaque scene's velocity untouched.
	Target.u_setrt(Cmd, Target.rt_Generic_0, nullptr, RDepth);
	Cmd.SetObjectTransform(Fidentity);
	Cmd.SetStencil(FALSE);
	Cmd.SetColorWriteEnable();
	Cmd.SetCullMode(ERHI_CULLMODE::NONE);
	u32 VertexOffset = 0;
	DynamicGeometry& Dynamic = RImplementation.Dynamic;
	auto* Vertices = static_cast<FVF::LIT*>(Dynamic.Lock(6, EVertexFormat::LIT, VertexOffset));
	Vertices[0].set(-1.f, -1.f, 0.f, 0xffffffff, 0.f, 1.f);
	Vertices[1].set(-1.f, 1.f, 0.f, 0xffffffff, 0.f, 0.f);
	Vertices[2].set(1.f, -1.f, 0.f, 0xffffffff, 1.f, 1.f);
	Vertices[3].set(1.f, 1.f, 0.f, 0xffffffff, 1.f, 0.f);
	Vertices[4] = Vertices[2];
	Vertices[5] = Vertices[1];
	Dynamic.Unlock(6);

	auto Draw = [&](ref_shader& Shader, const void* Data, u32 Count, u32 Stride, u32 Children, float Radius)
	{
		if (!Count)
		{
			return;
		}
		Cmd.SetPass(Shader);
		Cmd.SetStencil(FALSE);
		Cmd.SetColorWriteEnable();
		Cmd.SetCullMode(ERHI_CULLMODE::NONE);
		const u32 Slot = Shader->E[0]->passes[0]->vs->RainInstanceSlot;
		if (Slot == u32(-1))
		{
			return;
		}
		Cmd.SetGeometry(Geometry);
		CBPost& Post = Cmd.Constants.Write<CBPost>();
		Post.RainShape.set(Owner.RainWidth * (2.f / 3.f), Owner.RainLength * 0.5f, Radius, g_RainDropsFeather);
		Post.RainColor.set(Owner.RainColor.x, Owner.RainColor.y, Owner.RainColor.z, Owner.RainDropsOpacity * g_RainDropsOpacity);
		Post.RainShading.set(Pbr ? 1.f : 0.f, g_RainDropsColorBlend, g_RainDropsTransmission, g_RainDropsRefraction);
		Cmd.SetResource(ERHI_SHADER_TYPE::VS, Slot, RImplementation.NriPasses.StreamRecords(Data, Count * Stride, Stride));
		Dynamic.DrawInstanced(Cmd, ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, 6, Count * Children, VertexOffset);
		Cmd.SetResource(ERHI_SHADER_TYPE::VS, Slot);
	};
	Draw(AirShader, Owner.RainInstances.data(), u32(Owner.RainInstances.size()), sizeof(CEffect_Rain::RainInstance), 1, g_RainDropsRadius);
	Draw(ImpactShader, Owner.ImpactInstances.data(), u32(Owner.ImpactInstances.size()), sizeof(CEffect_Rain::ImpactInstance), 4, g_RainDropsImpactRadius);

	Cmd.SetCullMode(ERHI_CULLMODE::BACK);
}

const Fsphere& dxRainRender::GetDropBounds() const
{
	return DropBounds;
}
