#include "StdAfx.h"
#include "Vehicles/Car/CarBulletGlass.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrCore/Save/SaveInterface.h"
#include "../xrCore/net_utils.h"
#include <algorithm>

namespace CarGlassStorage
{
	constexpr u32 Magic = 0x474C5331; // GLS1, bullet damage only
	constexpr u32 CrushMagic = 0x474C5332; // GLS2, crushed panes and optional bullet damage

	bool Valid(const xr_vector<u8>& Flags)
	{
		bool Any = false;
		for (u8 Value : Flags)
		{
			if (Value > 1)
			{
				return false;
			}
			Any |= Value != 0;
		}
		return Any;
	}

	bool Valid(const xr_vector<float>& Damage)
	{
		bool Any = false;
		for (float Value : Damage)
		{
			if (!_valid(Value) || Value < 0.f || Value > 1.f)
			{
				return false;
			}
			Any |= Value > 0.f;
		}
		return Any;
	}
}

void CarBulletGlass::Reset()
{
	Durability = 0.f;
	PaneCount = 0;
	LayoutId = 0;
	Damage.clear();
	Crushed.clear();
}

void CarBulletGlass::Bind(IKinematics& Model, float Strength, bool TrackCrushing)
{
	const bool Bullets = _valid(Strength) && Strength > 0.f;
	if (!Bullets && !TrackCrushing)
	{
		Repair(Model);
		Reset();
		return;
	}
	const u32 SavedLayout = LayoutId;
	PaneCount = Model.BindBulletGlass(LayoutId);
	if (!PaneCount || PaneCount > u16(-1))
	{
		Reset();
		return;
	}
	Durability = Bullets ? Strength : 0.f;
	if (!TrackCrushing || LayoutId != SavedLayout || Crushed.size() != PaneCount)
	{
		Crushed.clear();
	}
	if (!Bullets || LayoutId != SavedLayout || Damage.size() != PaneCount)
	{
		Damage.clear();
	}
	Model.SetBulletGlassDamage(Damage);
}

bool CarBulletGlass::Hit(IKinematics& Model, u32 Pane, float Power)
{
	if (Pane >= PaneCount || Durability <= 0.f || !(Power > 0.f) || !_valid(Power))
	{
		return false;
	}
	if (Damage.empty())
	{
		Damage.resize(PaneCount, 0.f);
	}
	float& Value = Damage[Pane];
	if (Value >= 1.f)
	{
		return false;
	}
	Value = std::min(1.f, Value + Power / Durability);
	if (Value < 1.f)
	{
		return false;
	}
	Model.SetBulletGlassDamage(Damage);
	return true;
}

void CarBulletGlass::Repair(IKinematics& Model)
{
	if (!Damage.empty())
	{
		Damage.clear();
		Model.SetBulletGlassDamage(Damage);
	}
}

void CarBulletGlass::Save(NET_Packet& Packet) const
{
	if (!Damaged())
	{
		return;
	}
	Packet.w_u32(Crushed.empty() ? CarGlassStorage::Magic : CarGlassStorage::CrushMagic);
	Packet.w_u32(LayoutId);
	Packet.w_u16(u16(PaneCount));
	if (!Crushed.empty())
	{
		Packet.w_u8(u8(!Damage.empty()));
		for (u8 Flag : Crushed)
		{
			Packet.w_u8(Flag);
		}
	}
	for (float Value : Damage)
	{
		Packet.w_float(Value);
	}
}

void CarBulletGlass::Load(IReader& Packet)
{
	// An optional tail after DNT1/2/3, or directly after the seat state.
	// Older saves put the Lua binder data at this exact position.
	const intptr_t Start = Packet.tell();
	if (Packet.elapsed() < intptr_t(sizeof(u32) * 2 + sizeof(u16)))
	{
		return;
	}
	const u32 Tag = Packet.r_u32();
	const bool HasCrushed = Tag == CarGlassStorage::CrushMagic;
	if (!HasCrushed && Tag != CarGlassStorage::Magic)
	{
		Packet.seek(Start);
		return;
	}
	const u32 SavedLayout = Packet.r_u32();
	const u16 Count = Packet.r_u16();
	if (!Count || (HasCrushed && Packet.elapsed() < intptr_t(1 + Count)))
	{
		Packet.seek(Start);
		return;
	}
	const u8 HasShots = HasCrushed ? Packet.r_u8() : 1;
	if (HasShots > 1 || Packet.elapsed() < intptr_t(Count * (size_t(HasCrushed) + HasShots * sizeof(float))))
	{
		Packet.seek(Start);
		return;
	}
	xr_vector<u8> Flags(HasCrushed ? Count : 0);
	for (u8& Flag : Flags)
	{
		Flag = Packet.r_u8();
	}
	xr_vector<float> Saved(HasShots ? Count : 0);
	for (float& Value : Saved)
	{
		Value = Packet.r_float();
	}
	Reset();
	LayoutId = SavedLayout;
	if (CarGlassStorage::Valid(Flags))
	{
		Crushed.swap(Flags);
	}
	if (CarGlassStorage::Valid(Saved))
	{
		Damage.swap(Saved);
	}
}

void CarBulletGlass::Serialize(ISaveObject& Object)
{
	if (Object.IsSave() && !Damaged())
	{
		return;
	}
	const bool HasCrushed = Object.IsSave() ? !Crushed.empty() : Object.HasChunk("CCar::glass_v2");
	const char* Chunk = HasCrushed ? "CCar::glass_v2" : "CCar::bullet_glass_v1";
	BEGIN_CHUNK(Object, Chunk)
	{
		if (!Object.IsSave())
		{
			Reset();
		}
		u16 Count = u16(PaneCount);
		Object << LayoutId << Count;
		u8 HasShots = 1;
		if (HasCrushed)
		{
			HasShots = u8(!Damage.empty());
			Object << HasShots;
			if (!Object.IsSave())
			{
				Crushed.resize(Count);
			}
			for (u8& Flag : Crushed)
			{
				Object << Flag;
			}
			if (!Object.IsSave() && !CarGlassStorage::Valid(Crushed))
			{
				Crushed.clear();
			}
		}
		if (!Object.IsSave())
		{
			Damage.resize(HasShots ? Count : 0);
		}
		for (float& Value : Damage)
		{
			Object << Value;
		}
		if (!Object.IsSave() && !CarGlassStorage::Valid(Damage))
		{
			Damage.clear();
		}
	}
}
