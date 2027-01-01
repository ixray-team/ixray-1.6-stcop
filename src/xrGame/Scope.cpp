#include "StdAfx.h"
#include "pch_script.h"
#include "Scope.h"
#include "Silencer.h"
#include "GrenadeLauncher.h"
#include "Weapons/Components/ScopeLensZoom.h"
#include "Weapons/Components/ScopeBrightness.h"
#include "SaveObjectHelpers.h"
#include "../Include/xrRender/Kinematics.h"

CScope::CScope	()
{
}

CScope::~CScope	() 
{
}

void CScope::Load(const char* section)
{
	inherited::Load(section);

	if (pSettings->line_exist(section, "need_lens_frame") || pSettings->line_exist(section, "min_lens_factor") || pSettings->line_exist(section, "max_lens_factor"))
	{
		GetOrCreateComponent<TScopeLensZoom>();
	}

	if (pSettings->line_exist(section, "steps_brightness") || pSettings->line_exist(section, "max_night_brightness") || pSettings->line_exist(section, "min_night_brightness"))
	{
		GetOrCreateComponent<TScopeBrightness>();
	}

	if (pSettings->line_exist(section, "mark_textures"))
	{
		for (const auto& Texture : xr_string(pSettings->r_string(section, "mark_textures")).RemoveWhitespaces().Split(','))
		{
			MarkTextures.push_back(Texture.c_str());
		}
		MarkIndex = std::clamp(pSettings->read_if_exists<int>(section, "mark_default", 1), 1, static_cast<int>(MarkTextures.size())) - 1;
	}

	Magnifier = pSettings->read_if_exists<bool>(section, "magnifier", false);
	if (Magnifier)
	{
		MagnifierIdleUp = pSettings->line_exist(section, "anm_magnifier_idle_up") ? pSettings->r_string(section, "anm_magnifier_idle_up") : "idle_up";
		MagnifierIdleDown = pSettings->line_exist(section, "anm_magnifier_idle_down") ? pSettings->r_string(section, "anm_magnifier_idle_down") : "idle_down";
	}
}

bool CScope::net_Spawn(CSE_Abstract* DC)
{
	const bool Result = inherited::net_Spawn(DC);
	SetMark(MarkIndex);
	if (Magnifier)
	{
		SetMagnifier(MagnifierUp);
	}
	return Result;
}

void CScope::SetMagnifier(bool Up)
{
	MagnifierUp = Up;
	const shared_str& Motion = Up ? MagnifierIdleUp : MagnifierIdleDown;
	PlayHudModelMotion(m_hud_model, Motion, false, 1.0f);
	for (SHudMirror& Mirror : m_hud_mirrors)
	{
		PlayHudModelMotion(Mirror.model, Motion, false, 1.0f);
	}
	PlayHudModelMotion(PKinematics(Visual()), Motion, false, 1.0f);
}

shared_str CScope::HudMotionFor(const shared_str& Name) const
{
	return Magnifier ? (MagnifierUp ? MagnifierIdleUp : MagnifierIdleDown) : Name;
}

void CScope::SetMark(int Index)
{
	if (MarkTextures.empty())
	{
		return;
	}

	MarkIndex = std::clamp(Index, 0, static_cast<int>(MarkTextures.size()) - 1);

	for (IKinematics* Model : { PKinematics(Visual()), HudModel() })
	{
		if (Model)
		{
			Model->LL_SetTexture(MarkTextures[0], MarkTextures[MarkIndex].c_str());
		}
	}
}

void CScope::save(NET_Packet& output_packet)
{
	inherited::save(output_packet);

	if (const TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
	{
		output_packet.w_float(Lens->target_position);
	}

	if (const TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		output_packet.w_s32(Brightness->cur_step);
	}

	if (!MarkTextures.empty())
	{
		output_packet.w_s32(MarkIndex);
	}

	if (Magnifier)
	{
		output_packet.w_u8(MagnifierUp ? 1 : 0);
	}
}

void CScope::load(IReader& input_packet)
{
	inherited::load(input_packet);

	if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
	{
		Lens->target_position = input_packet.r_float();
	}

	if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		Brightness->saved_step = input_packet.r_s32();
		Brightness->SetStep(Brightness->saved_step);
	}

	if (!MarkTextures.empty())
	{
		SetMark(input_packet.r_s32());
	}

	if (Magnifier)
	{
		SetMagnifier(input_packet.r_u8() != 0);
	}
}

void CScope::Serialize(ISaveObject& Object)
{
	inherited::Serialize(Object);

	if (TScopeLensZoom* Lens = GetComponent<TScopeLensZoom>())
	{
		Lens->Serialize(Object);
	}

	if (TScopeBrightness* Brightness = GetComponent<TScopeBrightness>())
	{
		Brightness->Serialize(Object);
	}

	if (!MarkTextures.empty())
	{
		BEGIN_CHUNK(Object, "CScopeMark")
		{
			Object << MarkIndex;
			if (!Object.IsSave())
			{
				SetMark(MarkIndex);
			}
		}
	}

	if (Magnifier)
	{
		BEGIN_CHUNK(Object, "CScopeMagnifier")
		{
			Object << MagnifierUp;
			if (!Object.IsSave())
			{
				SetMagnifier(MagnifierUp);
			}
		}
	}
}
