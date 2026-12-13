#include "StdAfx.h"
#include "pch_script.h"
#include "Scope.h"
#include "Silencer.h"
#include "GrenadeLauncher.h"
#include "Weapons/Components/ScopeLensZoom.h"
#include "Weapons/Components/ScopeBrightness.h"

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
}
