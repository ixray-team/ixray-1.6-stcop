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

	if (pSettings->line_exist(section, "mark_bone") && pSettings->line_exist(section, "mark_textures"))
	{
		MarkBone = pSettings->r_string(section, "mark_bone");
		for (const auto& Texture : xr_string(pSettings->r_string(section, "mark_textures")).RemoveWhitespaces().Split(','))
		{
			MarkTextures.push_back(Texture.c_str());
		}
	}
}

bool CScope::net_Spawn(CSE_Abstract* DC)
{
	const bool Result = inherited::net_Spawn(DC);
	SetMark(MarkIndex);
	return Result;
}

void CScope::SetMark(int Index)
{
	if (MarkTextures.empty())
	{
		return;
	}

	const int Count = static_cast<int>(MarkTextures.size());
	MarkIndex = (Index % Count + Count) % Count;

	for (IKinematics* Model : { PKinematics(Visual()), HudModel() })
	{
		if (const u16 Bone = Model ? Model->LL_BoneID(MarkBone) : BI_NONE; Bone != BI_NONE)
		{
			Model->LL_SetTexture(Bone, MarkTextures[MarkIndex].c_str());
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
}
