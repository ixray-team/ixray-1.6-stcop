#include "StdAfx.h"
#include "Footprints.h"
#include "Level.h"
#include "../xrEngine/GameMtlLib.h"

namespace
{
constexpr const char* SettingsSection = "footprints";
constexpr float RayLift = 0.5f; // the foot may be inside the ground
constexpr float MinGroundUp = 0.5f; // steeper than 60 degrees is a wall

xr_vector<shared_str> ReadList(const char* Section, const char* Line)
{
	xr_vector<shared_str> Items;
	const char* Value = pSettings->r_string(Section, Line);
	const int Count = Value != nullptr ? _GetItemCount(Value) : 0;
	string256 Item;
	for (int Index = 0; Index < Count; ++Index)
	{
		_GetItem(Value, Index, Item);
		if (Item[0] != 0)
		{
			Items.emplace_back(Item);
		}
	}
	return Items;
}
}

void CFootprints::Load(const char* MarkSections)
{
	DistanceSqr = _sqr(pSettings->read_if_exists<float>(SettingsSection, "distance", 40.0f));

	const int Count = _GetItemCount(MarkSections);
	string256 Section;
	for (int Index = 0; Index < Count; ++Index)
	{
		_GetItem(MarkSections, Index, Section);
		if (!pSettings->section_exist(Section))
		{
			Msg("! [footprints] no section [%s]", Section);
			continue;
		}

		SMark& Mark = Marks.emplace_back();
		Mark.Materials = ReadList(Section, "materials");
		const char* Shader = pSettings->line_exist(Section, "shader") ? pSettings->r_string(Section, "shader") : "effects\\wallmark";
		for (const shared_str& Texture : ReadList(Section, "left"))
		{
			Mark.Left->AppendMark(Shader, Texture.c_str());
		}
		for (const shared_str& Texture : ReadList(Section, "right"))
		{
			Mark.Right->AppendMark(Shader, Texture.c_str());
		}

		Mark.HalfSize = pSettings->r_fvector2(Section, "size");
		Mark.HalfSize.mul(0.5f);
		Mark.HalfSize.x = std::max(Mark.HalfSize.x, 0.01f);
		Mark.HalfSize.y = std::max(Mark.HalfSize.y, 0.01f);
		Mark.Offset.set(0.0f, 0.0f);
		if (pSettings->line_exist(Section, "offset"))
		{
			Mark.Offset = pSettings->r_fvector2(Section, "offset");
		}
		Mark.Reach = pSettings->read_if_exists<float>(Section, "reach", 0.9f);
		Stride = std::max(Stride, pSettings->read_if_exists<float>(Section, "stride", 0.0f));
		Mark.LifeTime = pSettings->read_if_exists<float>(Section, "life_time", 120.0f);
	}
}

xr_shared_ptr<CFootprints> CFootprints::Create(const char* CreatureSection)
{
	if (g_dedicated_server || !pSettings->section_exist(SettingsSection))
	{
		return nullptr;
	}

	const char* MarkSections = nullptr;
	if (pSettings->line_exist(CreatureSection, "footprints"))
	{
		MarkSections = pSettings->r_string(CreatureSection, "footprints");
	}
	else if (pSettings->line_exist(CreatureSection, "step_params"))
	{
		const char* Kind = pSettings->r_string(CreatureSection, "step_params");
		if (pSettings->line_exist(SettingsSection, Kind))
		{
			MarkSections = pSettings->r_string(SettingsSection, Kind);
		}
	}

	if (MarkSections == nullptr || MarkSections[0] == 0)
	{
		return nullptr;
	}

	// The marks hold render resources, so the cache does not own them: they go away with the last creature
	static xrCriticalSection Lock;
	static xr_hash_map<shared_str, xr_weak_ptr<CFootprints>> Cache;

	xrCriticalSectionGuard Guard(Lock);
	xr_weak_ptr<CFootprints>& Cached = Cache[shared_str(MarkSections)];
	xr_shared_ptr<CFootprints> Footprints = Cached.lock();
	if (Footprints == nullptr)
	{
		Footprints = xr_make_shared<CFootprints>();
		Footprints->Load(MarkSections);
		Cached = Footprints;
	}
	return Footprints;
}

bool CFootprints::IsNear(const Fvector& Point) const
{
	return Point.distance_to_sqr(Device.vCameraPosition) < DistanceSqr;
}

void CFootprints::Place(const Fvector& Foot, const Fvector& Direction, bool IsLeft, CObject* Owner) const
{
	const Fvector Down = Fvector().set(0.0f, -1.0f, 0.0f);
	const Fvector Right = Fvector().set(Direction.z, 0.0f, -Direction.x);

	for (const SMark& Mark : Marks)
	{
		const FactoryPtr<IWallMarkArray>& Textures = IsLeft ? Mark.Left : Mark.Right;
		if (Textures->empty())
		{
			continue;
		}

		Fvector Start = Foot;
		Start.mad(Right, IsLeft ? -Mark.Offset.x : Mark.Offset.x);
		Start.mad(Direction, Mark.Offset.y);
		Start.y += RayLift;

		collide::rq_result Hit;
		if (!Level().ObjectSpace.RayPick(Start, Down, RayLift + Mark.Reach, collide::rqtStatic, Hit, Owner) || !Hit.IsStatic())
		{
			continue;
		}

		const CDB::TRI& Triangle = Hit.GetStatic()->get_tris()[Hit.element];
		const SGameMtl* Material = GMLib.GetMaterialByIdx(Triangle.material);
		if (Material == nullptr || std::find(Mark.Materials.begin(), Mark.Materials.end(), Material->m_Name) == Mark.Materials.end())
		{
			continue;
		}

		Fvector Vertices[3];
		const auto& ModelVertices = Hit.GetStatic()->verts;
		for (u32 Index = 0; Index < 3; ++Index)
		{
			Hit.xform.transform_tiny(Vertices[Index], ModelVertices[Triangle.verts[Index]]);
		}

		Fvector Normal;
		Normal.mknormal(Vertices[0], Vertices[1], Vertices[2]);
		if (Normal.y < MinGroundUp)
		{
			return;
		}

		const Fvector Point = Fvector().mad(Start, Down, Hit.range);
		::Render->add_OrientedStaticWallmark(&*Textures, Point, Mark.HalfSize.x, Mark.HalfSize.y, Direction, Triangle, Vertices, 0.02f, true, Mark.LifeTime);
		return;
	}
}
