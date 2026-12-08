#include "stdafx.h"
#include "../../xrEngine/IGame_Persistent.h"

bool UseGasmak = false;
bool UseRainDrops = false;

static void BindScreenPass()
{
	GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
	RCache.set_Stencil(false);
}

static void DrawBackBuffer(CRenderTarget& Target, const ref_shader& Shader, u32 Element)
{
	Target.DrawSQ(Shader, Target.rt_Back_Buffer_AA, Element, BindScreenPass);
	Target.ResolveSurface(Target.rt_Back_Buffer, Target.rt_Back_Buffer_AA);
}

void CRenderTarget::PhaseEffectSQ(EffectSQ Effect)
{
	switch (Effect)
	{
	case EffectSQ::FXAA:
	{
		DrawSQ(s_fxaa, rt_Generic_2);
		ResolveSurface(rt_Generic_0, rt_Generic_2);
		break;
	}
	case EffectSQ::CAS:
	{
		const u32 Element = ps_r4_sharpening_mode == 0 ? 1 : 0;
		DrawSQ(s_cas, rt_Back_Buffer_AA, Element, []
		{
			GRHI->StateManager->SetCullMode(ERHI_CULLMODE::NONE);
			RCache.set_Stencil(false);
			RCache.set_c("sharpening_intensity", ps_r4_cas_sharpening);
		});
		ResolveSurface(rt_Back_Buffer, rt_Back_Buffer_AA);
		break;
	}
	case EffectSQ::NVG:
	{
		const float TargetInterference = clampr(Device.hudViewportData.CurrentElectronicsProblemsCnt / 10.0f, 0.0f, 1.0f);
		if (!NightVisionInterferenceInitialized)
		{
			// Turning on a device during an emission must not briefly restore its image.
			NightVisionInterference = TargetInterference;
			NightVisionInterferenceInitialized = true;
			NightVisionAge = 0.0f;
			NightVisionFrame = Device.dwFrame;
			NightVisionDirection = Device.vCameraDirection;
			NightVisionSway.set(0.0f, 0.0f);
		}
		else
		{
			// Scripts can apply electronics problems immediately when restoring a saved emission.
			const float MaxDelta = 0.2f * clampr(Device.fTimeDelta, 0.0f, 0.1f);
			NightVisionInterference += clampr(TargetInterference - NightVisionInterference, -MaxDelta, MaxDelta);
		}
		// Power-on time and head motion of the device, advanced once per frame.
		if (NightVisionFrame != Device.dwFrame)
		{
			NightVisionFrame = Device.dwFrame;
			const float TimeDelta = clampr(Device.fTimeDelta, 0.0f, 0.1f);
			NightVisionAge += TimeDelta;

			if (TimeDelta > EPS_S)
			{
				// The housing lags behind a turning head and settles back.
				Fvector Turn;
				Turn.sub(Device.vCameraDirection, NightVisionDirection);
				const float TargetX = clampr(-Turn.dotproduct(Device.vCameraRight) / TimeDelta * 0.008f, -0.022f, 0.022f);
				const float TargetY = clampr(Turn.dotproduct(Device.vCameraTop) / TimeDelta * 0.008f, -0.022f, 0.022f);
				const float Blend = 1.0f - expf(-TimeDelta * 10.0f);
				NightVisionSway.x += (TargetX - NightVisionSway.x) * Blend;
				NightVisionSway.y += (TargetY - NightVisionSway.y) * Blend;
			}
			NightVisionDirection = Device.vCameraDirection;
		}

		DrawSQ(s_nvg, rt_Back_Buffer_AA, 0, [this]
		{
			BindScreenPass();
			RCache.set_c("NightVisionPostprocess", g_pGamePersistent->ShaderParams.NightVisionPostprocess);
			RCache.set_c("NightVisionInterference", NightVisionInterference);
			// x is offset by one so shaders can tell an unbound constant from a device just switched on.
			RCache.set_c("NightVisionState", NightVisionAge + 1.0f, NightVisionSway.x, NightVisionSway.y, 0.0f);

			// Target marks: xy - screen position, z - half height in screen heights, w - strength.
			static const char* const MarkNames[] = {"NightVisionMark0", "NightVisionMark1", "NightVisionMark2", "NightVisionMark3", "NightVisionMark4", "NightVisionMark5", "NightVisionMark6", "NightVisionMark7"};
			const auto& Params = g_pGamePersistent->ShaderParams;
			for (u32 Index = 0; Index < IGame_Persistent::ShaderParamsData::NightVisionTargetCount; ++Index)
			{
				const Fvector4& Target = Params.NightVisionTargets[Index];
				Fvector4 Mark{};
				if (Params.NightVisionTargetStrength[Index] > 0.0f)
				{
					Fvector Center;
					Center.set(Target.x, Target.y + Target.w * 0.5f, Target.z);
					Fvector Top;
					Top.set(Target.x, Target.y + Target.w, Target.z);

					Fvector4 ClipCenter;
					Fvector4 ClipTop;
					Device.mFullTransform.transform(ClipCenter, Center);
					Device.mFullTransform.transform(ClipTop, Top);
					if (ClipCenter.w > 0.1f && ClipTop.w > 0.1f)
					{
						const float X = ClipCenter.x / ClipCenter.w * 0.5f + 0.5f;
						const float Y = 0.5f - ClipCenter.y / ClipCenter.w * 0.5f;
						const float TopY = 0.5f - ClipTop.y / ClipTop.w * 0.5f;
						Mark.set(X, Y, std::abs(Y - TopY), Params.NightVisionTargetStrength[Index]);
					}
				}
				RCache.set_c(MarkNames[Index], Mark);
			}
		});
		ResolveSurface(rt_Back_Buffer, rt_Back_Buffer_AA);
		break;
	}
	case EffectSQ::Aberration:
	{
		DrawBackBuffer(*this, s_spp, ScreenPostProcessType::Aberration);
		break;
	}
	case EffectSQ::Raindrops:
	{
		const auto& Params = g_pGamePersistent->ShaderParams;
		const bool HasGlass = Params.ItemCfgHudRainDropsAvailable && Params.HelmetCondition >= 0.f;
		g_pGamePersistent->VisorRain.Update(UseRainDrops && HasGlass);
		if (g_pGamePersistent->VisorRain.GetAmount() < EPS_L)
		{
			break;
		}

		if (UseGasmak && Params.ItemCfgHudGasMaskAvailable && Params.GlassType == VisorGlassType::Flat)
		{
			// The flat glass pass already includes the selected rain effect.
			break;
		}

		DrawBackBuffer(*this, s_spp, g_RainDropsMode == 1 ? ScreenPostProcessType::ProceduralRaindrops : ScreenPostProcessType::Raindrops);
		break;
	}
	case EffectSQ::Gasmask:
	{
		const bool ItemCfgHudGasMaskAvailable = g_pGamePersistent->ShaderParams.ItemCfgHudGasMaskAvailable;
		if (!ItemCfgHudGasMaskAvailable)
		{
			break;
		}

		const float Condition = g_pGamePersistent->ShaderParams.HelmetCondition;
		if (Condition < 0)
		{
			break;
		}

		const auto& Params = g_pGamePersistent->ShaderParams;
		if (Params.GlassType == VisorGlassType::Flat)
		{
			g_pGamePersistent->VisorRain.Update(UseRainDrops && Params.ItemCfgHudRainDropsAvailable);
			const float ClampedCondition = clampr(Condition, 0.f, 1.f);
			const u32 DamagePhase = std::min(u32((1.f - ClampedCondition) * 10.f) + 1, 10u);
			const float RainMode = UseRainDrops && Params.ItemCfgHudRainDropsAvailable ? float(g_RainDropsMode + 1) : 0.f;
			DrawSQ(FlatGasMaskShader, rt_Back_Buffer_AA, 0, [&]
			{
				BindScreenPass();
				RCache.set_c("mask_control", float(DamagePhase), RainMode, 1.f, 0.f);
			});
			ResolveSurface(rt_Back_Buffer, rt_Back_Buffer_AA);
		}
		else
		{
			size_t CurrentState = 4 - ((1.f * Condition) * 4);
			clamp<size_t>(CurrentState, 0ull, 3ull); // size_t is unsigned long on macOS, the bounds are unsigned long long

			DrawBackBuffer(*this, s_gasmask, (u32)CurrentState);
		}
		break;
	}
	case EffectSQ::Winter:
	{
		RCache.set_xform_world(Fidentity);
		RCache.set_xform_world_old(Fidentity);
		DrawPassSQ(s_spp, ScreenPostProcessType::Winter, BindScreenPass);
		break;
	}
	}
}

void CRenderTarget::phase_ui_postprocess(Fcolor* color, bool HasBackground)
{
	DrawPassSQ(s_cas, 3, [&]
	{
		RCache.set_c("ui_has_background", HasBackground ? 1.0f : 0.0f, 0.0f, 0.0f, 0.0f);

		if (color)
			RCache.set_c("static_color", color->r, color->g, color->b, color->a);
		else
			RCache.set_c("static_color", 1, 1, 1, 1);
	});
}

void CRenderTarget::phase_ui_postprocess_copy()
{
	DrawPassSQ(s_cas, 2);
}
