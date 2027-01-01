#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "LevelSelfTests.h"

#include <thread>

#include "../Sandbox/SandboxTerrain.h"
#include "../Sandbox/SandboxLevelBuilder.h"
#include "../Sandbox/EmbeddedLevelResources.h"
#include "../xrEngine/xr_ioc_cmd.h"
#include "../xrEngine/device.h"
#include "../xrEngine/x_ray.h"
#include "../xrEngine/Autotest.h"
#include "../xrEngine/Environment.h"
#include "../xrEngine/FontManager.h"
#include "../xrEngine/string_table.h"
#include "../../xrUI/ui_base.h"
#include "../../xrCore/FS_internal.h"
#include "../xrEngine/std_classes.h"
#include "../level_graph.h"
#include "../ParticlesObject.h"
#include "../level_path_manager.h"
#include "../Level.h"
#include "../Actor.h"
#include "../GamePersistent.h"
#include "../xrServer.h"
#include "../SaveObjectHelpers.h"
#include "../MainMenu.h"
#include "../map_location.h"
#include "../map_manager.h"
#include "../GametaskManager.h"
#include "../ai_object_location.h"
#include "../ai_space.h"
#include "../alife_smart_terrain_task.h"
#include "../alife_simulator.h"
#include "../alife_monster_patrol_path_manager.h"

extern CALifeSimulator* alife();

#include "../patrol_path.h"
#include "../patrol_point.h"
#include "../patrol_path_storage.h"
#include "../cover_manager.h"
#include "../smart_cover_object.h"
#include "../xrCore/Collision/xr_area.h"
#include "../xrCore/math/_cylinder.h"
#include "../../Include/xrRender/LightTrace.h"
#include "../xrCore/Collision/ISpatial.h"
#include "../xrCore/FormatParsers/LevelCForm/CFormIO.h"
#include "../xrCore/OffsetAllocator.h"
#include "../xrCore/LocatorAPI_defs.h"
#include "../xrCore/TaskPool.h"
#include "../xrCore/IniReadAhead.h"
#include "../../xrCore/ThreadStackDump.h"
#include "../xrPhysics/PHCollideValidator.h"
#include "../xrPhysics/PHItemList.h"
#include "../xrPhysics/IPHWorld.h"
#include "../xrSound/Sound.h"
#include "../xrSound/New/SoundMixer.h"
#include "../xrEngine/xr_object.h"
#include "../xrEngine/Fmesh.h"
#include "../../Include/xrRender/RenderVisual.h"
#include "../../Include/xrRender/Kinematics.h"
#include "../Vehicles/Car/CarBulletGlass.h"
#include "../Vehicles/Car/CarVisualInterpolation.h"
#include "../WeaponAim.h"
#include "../Level_Bullet_Manager.h"
#include "../DamagableItem.h"
#include "../ImUtils/Viewer/ViewerGpuPool.h"
#include "../ImUtils/Viewer/ViewerSession.h"
#include "../ImUtils/Viewer/ViewerViewport.h"
#include "../ImUtils/Viewer/ViewerEditor.h"
#include "../ImUtils/Viewer/ViewerEditors.h"
#include "../xrNetServer/BaseClient.h"
#include "../xrScripts/script_engine.h"
#include "../xrCore/Kernel/EngineExternal.h"
#include "../xrCore/Template/TimeUtils.h"
#include "../xrScripts/exports/script_ini_file.h"
#include "../script_binder.h"
#include "../script_binder_object_wrapper.h"
#include "../saved_game_wrapper.h"
#include "../entity_alive.h"
#include "../xrNetServer/BaseServer.h"
#include "../xrServerEntities/xrServer_Objects_ALife_All.h"
#include "../alife_object_registry.h"
#include "../xrServerEntities/object_factory.h"
#include "../xrServerEntities/object_item_script.h"
#include "../ui/UIGameTutorial.h"
#include "../ui/UIGameCustom.h"
#include "../RocketLauncher.h"
#include "../space_restriction_manager.h"
#include "../space_restrictor.h"
#include "../InventoryOwner.h"
#include "../Inventory.h"
#include "../item_manager.h"
#include "../memory_manager.h"
#include "../ai/stalker/ai_stalker.h"
#include "../ai/monsters/basemonster/base_monster.h"
#include "../ai/monsters/ai_monster_squad.h"
#include "../ai/monsters/dog/dog.h"
#include "../ai/monsters/group_states/group_state_attack.h"
#include "../movement_manager.h"
#include "../level_path_builder.h"
#include "../detail_path_manager.h"
#include "../patrol_path_manager.h"
#include "../stalker_movement_manager_smart_cover.h"
#include "../restricted_object.h"
#include "../script_movement_action.h"
#include "../script_entity_action.h"
#include "../inventory_item_object.h"
#include "../eatable_item_object.h"
#include "../EntityCondition.h"
#include "../HUDManager.h"
#include "../ui/UIActorMenuBase.h"
#include "../ui/UICellItem.h"
#include "../ui/UIInventoryWnd.h"

#include <algorithm>
#include <filesystem>
#include <cmath>

extern ENGINE_API ref_light precache_light;

// ---------------------------------------------------------------------------
// framework
// ---------------------------------------------------------------------------
namespace SelfTest
{

struct STestRecord
{
	const char*	Name;
	TestFn		Fn;
	bool		NeedsDeviceReady;
	bool		RequiresCallOfPripyat;
};

// Function-local static registry: no globals, and by xrGame DLL load time
// xrCore (memory, FS) is fully initialized.
static xr_vector<STestRecord>& TestRegistry()
{
	static xr_vector<STestRecord> Registry;
	return Registry;
}

void Register(const char* name, TestFn fn, bool needsDeviceReady, bool requiresCallOfPripyat)
{
	TestRegistry().push_back({ name, fn, needsDeviceReady, requiresCallOfPripyat });
}

struct SAutoRegister
{
	SAutoRegister(const char* name, TestFn fn, bool needsDeviceReady, bool requiresCallOfPripyat = false)
	{
		Register(name, fn, needsDeviceReady, requiresCallOfPripyat);
	}
};

int RunAll(bool includeDeviceTests, const char* onlyName)
{
	int Ran = 0;
	int Failed = 0;
	for (const STestRecord& Test : TestRegistry())
	{
		if (onlyName != nullptr && onlyName[0] != 0 && 0 != xr_strcmp(Test.Name, onlyName))
			continue;
		if (Test.NeedsDeviceReady && !includeDeviceTests)
			continue;
		if (Test.RequiresCallOfPripyat && !EngineExternal().CallOfPripyatMode())
			continue;

		++Ran;
		Msg("* [selftest] begin %s", Test.Name);
		xrLogger::FlushLog();
		const bool Ok = Test.Fn();
		bool ContextValid = true;
		if (g_pGameLevel != nullptr && !g_pGameLevel->IsParallel())
		{
			const CAI_Space* Owner = g_pGameLevel->Services.AI;
			const ILevelGraph* Graph = Owner != nullptr ? Owner->get_level_graph() : nullptr;
			if (Graph == nullptr || !Graph->has_nodes())
				Msg("! [selftest] %s left the primary level without an AI-map: owner=%p global=%p graph=%p", Test.Name, Owner, g_ai_space, Graph);
			IPHWorld* Physics = g_pGameLevel->Services.Physics;
			IPHWorld* CurrentPhysics = GetCurrentPhysicsWorld();
			if (CurrentPhysics != Physics || (Physics != nullptr && Physics->IsFreezed()))
			{
				ContextValid = false;
				Msg("! [selftest] %s left primary physics inconsistent: owner=%p global=%p frozen=%d", Test.Name, Physics, CurrentPhysics, Physics != nullptr && Physics->IsFreezed());
			}
		}
		Msg("* [selftest] %-24s: %s", Test.Name, Ok && ContextValid ? "pass" : "FAIL");
		xrLogger::FlushLog();
		if (!Ok || !ContextValid)
			++Failed;
	}
	Msg("* [selftest] %d ran, %d failed, %d skipped", Ran, Failed, int(TestRegistry().size()) - Ran);
	return Failed;
}

bool StartupFlagPresent()
{
	return strstr(Core.Params, "-level_selftest") != nullptr;
}

void RunStartupTests()
{
	if (!StartupFlagPresent())
		return;

	Msg("* [selftest] -level_selftest on the command line, running startup tests");
	int Failed = 0;
	if (!Device.b_is_Ready)
	{
		constexpr const char* BootTests[] =
		{
			"mask_string_roundtrip", "desc_validate_rules", "terrain_meshes", "heightmap_pgm", "cform_roundtrip", "cylinder_degenerate_intersections", "static_light_degenerate_trace", "ini_editable_parent_sections", "physics_list_membership", "fs_alias_lifetime",
			"aimap_roundtrip", "aimap_out_of_box_clamps", "offset_allocator", "viewer_history_stream", "viewer_cpu_pool", "viewer_editor_terrain_presets",
			"tutorial_render_ordering", "loading_screen_render_ordering", "network_processor_registration", "parallel_job_removal", "viewport_fit", "map_registry_fallback",
		};
		for (const char* name : BootTests)
			Failed += RunAll(false, name);
	}
	else
	{
		Failed = RunAll(true);
	}
	if (Failed)
		Msg("! [selftest] startup: %d test(s) FAILED", Failed);
	else
		Msg("* [selftest] startup: all tests passed");
}

} // namespace SelfTest

#define SELFTEST_CHECK(condition, ...) \
	do \
	{ \
		if (!(condition)) \
		{ \
			Msg("! [selftest] %s(%d): check failed: %s", __FILE__, __LINE__, #condition); \
			Msg("! [selftest] " __VA_ARGS__); \
			return false; \
		} \
	} while (0)

#define SELFTEST(TestName, NeedsDeviceReady) \
	static bool SelfTestFn_##TestName(); \
	static const SelfTest::SAutoRegister SelfTestReg_##TestName(#TestName, &SelfTestFn_##TestName, NeedsDeviceReady); \
	static bool SelfTestFn_##TestName()

#define SELFTEST_COP(TestName, NeedsDeviceReady) \
	static bool SelfTestFn_##TestName(); \
	static const SelfTest::SAutoRegister SelfTestReg_##TestName(#TestName, &SelfTestFn_##TestName, NeedsDeviceReady, true); \
	static bool SelfTestFn_##TestName()

SELFTEST(scope_view_frame_lifetime, false)
{
	CScopeViewState State;
	constexpr u32 Frame = 42;
	State.RequestView(15.0f, 1.0f, 0.0f, Frame);
	SELFTEST_CHECK(!State.IsViewRequested(Frame), "Unsupported renderer accepted a view");

	State.SetSupported(true);
	State.RequestView(15.0f, 0.75f, 0.0f, Frame);
	SELFTEST_CHECK(State.IsViewRequested(Frame) && State.GetFOV() == 15.0f && State.GetBlur(Frame) == 0.75f, "Lost current scope request");
	SELFTEST_CHECK(!State.GetViewProjection(Frame) && !State.GetHudTransform(Frame), "Unpublished transforms are visible");

	Fmatrix Transform;
	Transform.identity();
	State.SetHudTransform(Transform, Frame);
	State.PublishViewProjection(Transform, Frame);
	SELFTEST_CHECK(State.GetHudTransform(Frame) && State.GetViewProjection(Frame), "Missing current transforms");
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1) && State.GetBlur(Frame + 1) == 0.0f, "Request survived an idle frame");

	State.RequestView(20.0f, 1.0f, 0.0f, Frame + 1);
	SELFTEST_CHECK(!State.GetViewProjection(Frame + 1) && !State.GetHudTransform(Frame + 1), "Stale transforms crossed frame boundary");
	State.Enabled = false;
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1) && State.GetBlur(Frame + 1) == 0.0f, "Disabled view still active");
	State.Enabled = true;
	State.SetSupported(false);
	State.SetSupported(true);
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1), "Renderer reset revived an old request");
	State.RequestView(15.0f, 0.0f, 0.0f, Frame + 1);
	SELFTEST_CHECK(!State.IsViewRequested(Frame + 1), "Invisible lens requested another scene");
	return true;
}

// ---------------------------------------------------------------------------
// shared helpers
// ---------------------------------------------------------------------------
namespace SelfTestDetail
{

static bool CheckFileExists(const char* levelDir, const char* fileName, bool expected)
{
	const xr_string Path = xr_string(levelDir) + "\\" + fileName;
	const bool Exists = std::filesystem::exists(Path.c_str());
	if (Exists != expected)
	{
		Msg("! [selftest] file '%s' was %s but %s was expected", Path.c_str(), Exists ? "present" : "missing", expected ? "present" : "missing");
		return false;
	}
	return true;
}

static xr_unique_ptr<CDB::MODEL> CreateSoundGeometryModel()
{
	CMemoryWriter stream;
	stream.open_chunk(0);
	stream.w_u32(0);
	stream.close_chunk();
	stream.open_chunk(1);
	struct SSomRecord
	{
		Fvector3 V1;
		Fvector3 V2;
		Fvector3 V3;
		u32 TwoSided;
		float Occ;
	};
	SSomRecord records[2] = {};
	records[0].V1.set(0.f, 0.f, 0.f);
	records[0].V2.set(0.f, 0.f, 1.f);
	records[0].V3.set(1.f, 0.f, 0.f);
	records[1].V1.set(1.f, 0.f, 0.f);
	records[1].V2.set(0.f, 0.f, 1.f);
	records[1].V3.set(1.f, 0.f, 1.f);
	for (SSomRecord& record : records)
	{
		record.TwoSided = 1;
		record.Occ = 0.65f;
	}
	stream.w(records, sizeof(records));
	stream.close_chunk();
	IReader reader(stream.pointer(), stream.size());
	return xr_unique_ptr<CDB::MODEL>(Sound->create_geometry_som(&reader));
}

} // namespace SelfTestDetail

// ---------------------------------------------------------------------------
// 1. resource mask string round trip
// ---------------------------------------------------------------------------
SELFTEST(mask_string_roundtrip, false)
{
	const ELevelResource Bits[] =
	{
		ELevelResource::LevelConfig, ELevelResource::RenderScene, ELevelResource::Collision, ELevelResource::AiMap,
		ELevelResource::GameGraph, ELevelResource::CrossTable, ELevelResource::PatrolPaths, ELevelResource::Spawn,
		ELevelResource::StaticParticles, ELevelResource::StaticSounds, ELevelResource::SoundEnv, ELevelResource::Ambience,
		ELevelResource::EnvModifiers, ELevelResource::PhysicsWorld, ELevelResource::Hud, ELevelResource::LevelScripts,
	};

	for (const ELevelResource Bit : Bits)
	{
		Flags32 Mask;
		Mask.zero();
		Mask.set(u32(Bit), true);
		const xr_string Text = LevelResourceMaskToString(Mask);
		Flags32 Parsed;
		SELFTEST_CHECK(LevelResourceMaskFromString(Text.c_str(), Parsed), "ToString output '%s' must parse", Text.c_str());
		SELFTEST_CHECK(Parsed.flags == Mask.flags, "single-bit round trip mismatch for '%s'", Text.c_str());
	}

	// all
	{
		Flags32 Mask;
		Mask.assign(u32(ELevelResource::All));
		const xr_string Text = LevelResourceMaskToString(Mask);
		SELFTEST_CHECK(Text == "all", "all mask must stringify to 'all', got '%s'", Text.c_str());
		Flags32 Parsed;
		SELFTEST_CHECK(LevelResourceMaskFromString(Text.c_str(), Parsed) && Parsed.flags == Mask.flags, "'all' round trip failed");
	}

	// none
	{
		Flags32 Mask;
		Mask.zero();
		const xr_string Text = LevelResourceMaskToString(Mask);
		SELFTEST_CHECK(Text == "none", "empty mask must stringify to 'none', got '%s'", Text.c_str());
		Flags32 Parsed;
		SELFTEST_CHECK(LevelResourceMaskFromString(Text.c_str(), Parsed) && Parsed.flags == 0, "'none' round trip failed");
	}

	// several bits, whitespace and case tolerance
	{
		Flags32 Mask;
		Mask.zero();
		Mask.set(u32(ELevelResource::Collision) | u32(ELevelResource::AiMap) | u32(ELevelResource::PatrolPaths), true);
		const xr_string Text = LevelResourceMaskToString(Mask);
		SELFTEST_CHECK(Text == "collision,ai_map,patrol_paths", "unexpected combo string '%s'", Text.c_str());
		Flags32 Parsed;
		SELFTEST_CHECK(LevelResourceMaskFromString(Text.c_str(), Parsed) && Parsed.flags == Mask.flags, "combo round trip failed");
		SELFTEST_CHECK(LevelResourceMaskFromString(" Patrol_Paths ,COLLISION", Parsed), "parser must trim and be case-insensitive");
		SELFTEST_CHECK(Parsed.flags == (u32(ELevelResource::Collision) | u32(ELevelResource::PatrolPaths)), "trim/case parse mismatch");
	}

	// unknown token must fail
	{
		Msg("* [selftest] the following 'unknown resource' log line is expected");
		Flags32 Parsed;
		SELFTEST_CHECK(!LevelResourceMaskFromString("collision,not_a_resource", Parsed), "unknown token must fail the parse");
	}
	return true;
}

// ---------------------------------------------------------------------------
// 2. SLevelDesc::Validate rules
// ---------------------------------------------------------------------------
SELFTEST(desc_validate_rules, false)
{
	// CrossTable without GameGraph is stripped.
	{
		SLevelDesc Desc;
		Desc.Resources.zero();
		Desc.Resources.set(u32(ELevelResource::CrossTable), true);
		const Flags32 Validated = Desc.Validate();
		SELFTEST_CHECK(!Validated.test(u32(ELevelResource::CrossTable)), "CrossTable without GameGraph must be cleared");
		SELFTEST_CHECK(Validated.flags == 0, "expected an empty mask, got 0x%x", Validated.flags);
	}

	// CrossTable with GameGraph stays.
	{
		SLevelDesc Desc;
		Desc.Resources.zero();
		Desc.Resources.set(u32(ELevelResource::CrossTable) | u32(ELevelResource::GameGraph), true);
		const Flags32 Validated = Desc.Validate();
		SELFTEST_CHECK(Validated.flags == Desc.Resources.flags, "CrossTable+GameGraph must survive validation");
	}

	// The full mask stays unchanged.
	{
		SLevelDesc Desc;
		const Flags32 Validated = Desc.Validate();
		SELFTEST_CHECK(Validated.flags == u32(ELevelResource::All), "full mask must stay unchanged");
	}
	return true;
}

// ---------------------------------------------------------------------------
// 3. terrain meshes
// ---------------------------------------------------------------------------
namespace SelfTestDetail
{

static bool CheckTerrainMesh(const Sandbox::STerrainParams& params, const char* what)
{
	Sandbox::STerrainMesh Mesh = Sandbox::BuildTerrainMesh(params);
	const int Cells = std::min(std::max(1, iFloor(params.Size / params.Cell + 0.5f)), Sandbox::MaxTerrainCells);
	const u32 ExpectedVerts = u32((Cells + 1) * (Cells + 1));
	const u32 ExpectedTris = u32(Cells * Cells * 2);
	SELFTEST_CHECK(Mesh.Verts.size() == ExpectedVerts, "%s: expected %u verts, got %u", what, ExpectedVerts, u32(Mesh.Verts.size()));
	SELFTEST_CHECK(Mesh.Tris.size() == ExpectedTris, "%s: expected %u tris, got %u", what, ExpectedTris, u32(Mesh.Tris.size()));

	const float Half = params.Size * 0.5f;
	SELFTEST_CHECK(std::fabs(Mesh.Bounds.min.x + Half) < 1e-4f && std::fabs(Mesh.Bounds.max.x - Half) < 1e-4f, "%s: X bounds mismatch", what);
	SELFTEST_CHECK(std::fabs(Mesh.Bounds.min.z + Half) < 1e-4f && std::fabs(Mesh.Bounds.max.z - Half) < 1e-4f, "%s: Z bounds mismatch", what);

	for (const Fvector& Vertex : Mesh.Verts)
	{
		const float Sampled = Sandbox::SampleHeight(params, Vertex.x, Vertex.z);
		SELFTEST_CHECK(std::fabs(Vertex.y - Sampled) < 1e-4f, "%s: mesh vertex y %f != SampleHeight %f at (%.2f, %.2f)", what, Vertex.y, Sampled, Vertex.x, Vertex.z);
	}
	for (const CDB::TRI& Tri : Mesh.Tris)
	{
		SELFTEST_CHECK(Tri.verts[0] < ExpectedVerts && Tri.verts[1] < ExpectedVerts && Tri.verts[2] < ExpectedVerts, "%s: triangle index out of range", what);
		SELFTEST_CHECK(Tri.material == 0 && Tri.suppress_shadows == 0 && Tri.suppress_wm == 0, "%s: triangle flags must be zeroed", what);
	}
	return true;
}

} // namespace SelfTestDetail

SELFTEST(terrain_meshes, false)
{
	Sandbox::STerrainParams Params;
	Params.Size = 40.f;
	Params.Cell = 2.f;

	Params.Kind = Sandbox::ETerrainKind::Flat;
	if (!SelfTestDetail::CheckTerrainMesh(Params, "flat"))
		return false;

	Params.Kind = Sandbox::ETerrainKind::Analytic;
	for (u32 Preset = 0; Preset < 5; ++Preset)
	{
		Params.Analytic = Sandbox::EAnalyticPreset(Preset);
		if (!SelfTestDetail::CheckTerrainMesh(Params, Sandbox::AnalyticPresetName(Params.Analytic)))
			return false;
	}
	Params.Kind = Sandbox::ETerrainKind::Flat;
	Params.Size = 64.f;
	Params.Cell = 0.25f;
	if (!SelfTestDetail::CheckTerrainMesh(Params, "64m grid capped for 16-bit indices"))
		return false;
	Params.Size = 0.25f;
	if (!SelfTestDetail::CheckTerrainMesh(Params, "single tiny terrain quad"))
		return false;
	return true;
}

// ---------------------------------------------------------------------------
// 4. heightmap PGM loading
// ---------------------------------------------------------------------------
SELFTEST(heightmap_pgm, false)
{
	// P2 ascii with a comment line.
	string_path PathP2;
	FS.update_path(PathP2, _app_data_root_, "_selftest\\test_ascii.pgm");
	{
		IWriter* Writer = FS.w_open(PathP2);
		SELFTEST_CHECK(Writer != nullptr && Writer->valid(), "cannot write '%s'", PathP2);
		Writer->w_printf("P2\n# comment\n4 3\n255\n");
		for (u32 I = 0; I < 12; ++I)
			Writer->w_printf("%u ", I);
		FS.w_close(Writer);
	}

	xr_vector<float> Heights;
	u32 Width = 0, Height = 0;
	SELFTEST_CHECK(Sandbox::LoadHeightmap(PathP2, Heights, Width, Height), "P2 load failed");
	SELFTEST_CHECK(Width == 4 && Height == 3, "P2 dimensions mismatch: %ux%u", Width, Height);
	SELFTEST_CHECK(Heights.size() == 12, "P2 value count mismatch: %u", u32(Heights.size()));
	for (u32 I = 0; I < 12; ++I)
		SELFTEST_CHECK(std::fabs(Heights[I] - float(I) / 255.f) < 1e-6f, "P2 value %u mismatch", I);

	// P5 binary, 16-bit big-endian samples.
	string_path PathP5;
	FS.update_path(PathP5, _app_data_root_, "_selftest\\test_binary.pgm");
	{
		IWriter* Writer = FS.w_open(PathP5);
		SELFTEST_CHECK(Writer != nullptr && Writer->valid(), "cannot write '%s'", PathP5);
		Writer->w_printf("P5\n2 2\n65535\n");
		const u16 Samples[4] = { 0, 32768, 65535, 1000 };
		for (u32 I = 0; I < 4; ++I)
		{
			Writer->w_u8(u8(Samples[I] >> 8));
			Writer->w_u8(u8(Samples[I] & 0xff));
		}
		FS.w_close(Writer);
	}
	SELFTEST_CHECK(Sandbox::LoadHeightmap(PathP5, Heights, Width, Height), "P5 load failed");
	SELFTEST_CHECK(Width == 2 && Height == 2, "P5 dimensions mismatch: %ux%u", Width, Height);
	SELFTEST_CHECK(std::fabs(Heights[0] - 0.f) < 1e-6f, "P5 sample 0 mismatch");
	SELFTEST_CHECK(std::fabs(Heights[1] - 32768.f / 65535.f) < 1e-6f, "P5 sample 1 mismatch");
	SELFTEST_CHECK(std::fabs(Heights[2] - 1.f) < 1e-6f, "P5 sample 2 mismatch");
	SELFTEST_CHECK(std::fabs(Heights[3] - 1000.f / 65535.f) < 1e-6f, "P5 sample 3 mismatch");

	// Missing file must fail cleanly.
	string_path PathMissing;
	FS.update_path(PathMissing, _app_data_root_, "_selftest\\definitely_missing.pgm");
	SELFTEST_CHECK(!Sandbox::LoadHeightmap(PathMissing, Heights, Width, Height), "missing file must fail");

	FS.file_delete(PathP2);
	FS.file_delete(PathP5);
	return true;
}

// ---------------------------------------------------------------------------
// 5. cform round trip + CDB ray query
// ---------------------------------------------------------------------------
SELFTEST(cylinder_degenerate_intersections, false)
{
	Fcylinder Cylinder;
	Cylinder.m_center.set(0.f, 0.f, 0.f);
	Cylinder.m_direction.set(0.f, 1.f, 0.f);
	Cylinder.m_height = 2.f;
	Cylinder.m_radius = 0.5f;
	const Fvector Start = Fvector().set(2.f, 0.f, 0.f);
	float Range = 100.f;
	SELFTEST_CHECK(Cylinder.intersect(Start, Fvector().set(0.f, 0.f, 0.f), Range) == Fcylinder::rpNone && Range == 100.f, "a zero ray must miss without normalization");

	Cylinder.m_direction.set(0.f, 0.f, 0.f);
	SELFTEST_CHECK(Cylinder.intersect(Start, Fvector().set(-1.f, 0.f, 0.f), Range) == Fcylinder::rpNone && Range == 100.f, "a zero cylinder axis must miss without constructing an invalid basis");
	Cylinder.m_direction.set(0.f, 1.f, 0.f);
	SELFTEST_CHECK(Cylinder.intersect(Start, Fvector().set(-1e-30f, 0.f, 0.f), Range) == Fcylinder::rpNone && Range == 100.f, "an underflowing ray must miss safely");
	SELFTEST_CHECK(Cylinder.intersect(Start, Fvector().set(std::numeric_limits<float>::quiet_NaN(), 0.f, 0.f), Range) == Fcylinder::rpNone && Range == 100.f, "a nonfinite ray must miss safely");

	SELFTEST_CHECK(Cylinder.intersect(Start, Fvector().set(-1.f, 0.f, 0.f), Range) == Fcylinder::rpOriginOutside && fsimilar(Range, 1.5f), "an ordinary ray must still hit the cylinder wall");
	return true;
}

SELFTEST(viewer_editor_terrain_presets, false)
{
	ImUtils::Viewer::CViewerOgfEditor ogf;
	ImUtils::Viewer::CViewerParticleEditor particle;
	ImUtils::Viewer::CViewerAiEditor ai;
	ImUtils::Viewer::CViewerEditor* editors[] = { &ogf, &particle, &ai };
	ImUtils::Viewer::SViewerPreset preset;
	preset.Terrain.Kind = Sandbox::ETerrainKind::Analytic;
	preset.Terrain.Analytic = Sandbox::EAnalyticPreset::Slope;
	for (ImUtils::Viewer::CViewerEditor* editor : editors)
	{
		editor->Configure(preset);
		SELFTEST_CHECK(preset.Terrain.Kind == Sandbox::ETerrainKind::Analytic && preset.Terrain.Analytic == Sandbox::EAnalyticPreset::Slope,
			"editor configuration must preserve the explicitly selected terrain");
	}
	return true;
}

SELFTEST(static_light_degenerate_trace, false)
{
	Fvector origin, direction;
	float distance = 0.f;
	const Fvector source = Fvector().set(3.f, 4.f, 5.f);
	SELFTEST_CHECK(!LightTrackDetail::BuildLightTrace(source, source, origin, direction, distance), "a coincident light must use the safe fallback");
	SELFTEST_CHECK(distance == 0.f && direction.similar(Fvector().set(0.f, 1.f, 0.f)) && origin.similar(source), "a coincident light must not normalize a zero vector or trace a negative range");
	const Fvector nearby = Fvector().set(3.f + EPS_L * 0.5f, 4.f, 5.f);
	SELFTEST_CHECK(!LightTrackDetail::BuildLightTrace(source, nearby, origin, direction, distance), "a degenerate light separation must be rejected");
	const Fvector distant = Fvector().set(6.f, 8.f, 5.f);
	SELFTEST_CHECK(LightTrackDetail::BuildLightTrace(source, distant, origin, direction, distance), "an ordinary light trace must remain valid");
	SELFTEST_CHECK(fsimilar(distance, 5.f) && direction.similar(Fvector().set(0.6f, 0.8f, 0.f)), "the ordinary light direction or distance changed");
	SELFTEST_CHECK(origin.distance_to(source) <= 0.2f + EPS && origin.similar(Fvector().set(3.12f, 4.16f, 5.f)), "the ordinary light origin offset changed");
	return true;
}

SELFTEST(cform_roundtrip, false)
{
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 20.f;
	Terrain.Cell = 2.f;

	Sandbox::STerrainMesh Mesh = Sandbox::BuildTerrainMesh(Terrain);
	SELFTEST_CHECK(!Mesh.Verts.empty() && !Mesh.Tris.empty(), "terrain mesh must not be empty");

	XRay::CForm::CFormatVanilla Format;
	Format.AddStaticGeom(Mesh.Verts, Mesh.Tris);
	// XRay::CForm::Write appends ".cform" to the file name itself.
	XRay::CForm::Write(_app_data_root_, "_selftest\\test_cform", Format);

	string_path CformPath;
	FS.update_path(CformPath, _app_data_root_, "_selftest\\test_cform.cform");
	// Register the file in the VFS so the FS-based reader finds it in this frame.
	FS.file_update(CformPath);

	xr_unique_ptr<XRay::CForm::IFormat> Parsed = XRay::CForm::Read(_app_data_root_, "_selftest\\test_cform");
	SELFTEST_CHECK(Parsed != nullptr, "CForm read-back failed");

	xr_vector<Fvector> Verts;
	xr_vector<CDB::TRI> Tris;
	Parsed->GetStaticGeom(Verts, Tris);
	SELFTEST_CHECK(Verts.size() == Mesh.Verts.size(), "vert count mismatch: %u != %u", u32(Verts.size()), u32(Mesh.Verts.size()));
	SELFTEST_CHECK(Tris.size() == Mesh.Tris.size(), "tri count mismatch: %u != %u", u32(Tris.size()), u32(Mesh.Tris.size()));
	SELFTEST_CHECK(Verts[0].similar(Mesh.Verts[0]) && Verts.back().similar(Mesh.Verts.back()), "corner verts mismatch");

	// CDB ray query straight down at a known (x, z) must hit at the terrain height.
	CDB::MODEL Model;
	Model.build(Verts.data(), Verts.size(), Tris.data(), Tris.size(), nullptr, nullptr, nullptr, false, false);

	CDB::COLLIDER Collider;
	Collider.ray_options(CDB::OPT_ONLYNEAREST);
	const Fvector Start = Fvector().set(3.f, 10.f, 4.f);
	const Fvector Dir = Fvector().set(0.f, -1.f, 0.f);
	Collider.ray_query(Model, Start, Dir, 100.f);
	SELFTEST_CHECK(Collider.r_count() > 0, "ray must hit the terrain");
	const float HitY = Start.y - Collider.r_any().range;
	SELFTEST_CHECK(std::fabs(HitY - Sandbox::SampleHeight(Terrain, Start.x, Start.z)) < 1e-3f, "hit y %f != terrain height", HitY);

	FS.file_delete(CformPath);
	return true;
}

SELFTEST(collision_swap, true)
{
	Sandbox::STerrainParams terrain;
	terrain.Kind = Sandbox::ETerrainKind::Flat;
	terrain.Size = 20.f;
	terrain.Cell = 2.f;
	Sandbox::STerrainMesh mesh = Sandbox::BuildTerrainMesh(terrain);
	SELFTEST_CHECK(!mesh.Verts.empty() && !mesh.Tris.empty(), "terrain must be nonempty");

	XRay::CForm::CFormatVanilla format;
	format.AddStaticGeom(mesh.Verts, mesh.Tris);
	CObjectSpace candidate;
	SELFTEST_CHECK(candidate.Create(format, nullptr, nullptr, false, false), "candidate collision must build");

	CObjectSpace live;
	live.SwapStaticGeometry(candidate);
	const Fvector start = Fvector().set(3.f, 10.f, 4.f);
	const Fvector direction = Fvector().set(0.f, -1.f, 0.f);
	collide::ray_cache cache;
	SELFTEST_CHECK(live.RayTest(start, direction, 100.f, collide::rqtStatic, &cache, nullptr), "swapped collision must hit the terrain");
	live.ClearStaticGeometry();
	SELFTEST_CHECK(!live.RayTest(start, direction, 100.f, collide::rqtStatic, nullptr, nullptr), "cleared collision must not hit");
	SELFTEST_CHECK(!live.RayTest(start, direction, 100.f, collide::rqtStatic, &cache, nullptr), "cleared collision must not reuse a cached hit");

	CObjectSpace restored;
	SELFTEST_CHECK(restored.Create(format, nullptr, nullptr, false, false), "restored collision must build");
	live.SwapStaticGeometry(restored);
	SELFTEST_CHECK(live.RayTest(start, direction, 100.f, collide::rqtStatic, nullptr, nullptr), "restored collision must hit again");
	CObjectSpace replacement;
	SELFTEST_CHECK(replacement.Create(format, nullptr, nullptr, false, false), "replacement collision must build");
	live.SwapStaticGeometry(replacement);
	SELFTEST_CHECK(live.RayTest(start, direction, 100.f, collide::rqtStatic, nullptr, nullptr), "populated swap destination must hit");
	SELFTEST_CHECK(replacement.RayTest(start, direction, 100.f, collide::rqtStatic, nullptr, nullptr), "populated swap source must hit");
	return true;
}

// ---------------------------------------------------------------------------
// 6. level.ai write + CLevelGraph read round trip
// ---------------------------------------------------------------------------
SELFTEST(aimap_roundtrip, false)
{
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 14.f;	// 7 cells
	Terrain.Cell = 2.f;		// -> 8x8 nodes over [-7, +7]

	string_path AiPath;
	FS.update_path(AiPath, _app_data_root_, "_selftest\\level.ai");
	SELFTEST_CHECK(Sandbox::WriteLevelAi(Terrain, AiPath), "WriteLevelAi failed");
	// Register the file in the VFS so FS.r_open (used by CLevelGraph) finds it.
	FS.file_update(AiPath);

	CLevelGraph Graph(AiPath);
	SELFTEST_CHECK(Graph.has_nodes(), "graph must have nodes");
	SELFTEST_CHECK(Graph.header().vertex_count() == 64, "expected 64 nodes, got %u", Graph.header().vertex_count());
	SELFTEST_CHECK(Graph.valid_vertex_id(0) && Graph.valid_vertex_id(63), "edge ids must be valid");
	SELFTEST_CHECK(!Graph.valid_vertex_id(64), "id 64 must be invalid");

	for (u32 X = 0; X < 8; ++X)
	{
		for (u32 Z = 0; Z < 8; ++Z)
		{
			const u32 Id = X * 8 + Z;
			const Fvector Position = Graph.vertex_position(Id);
			const float ExpectedX = -7.f + 2.f * float(X);
			const float ExpectedZ = -7.f + 2.f * float(Z);
			SELFTEST_CHECK(std::fabs(Position.x - ExpectedX) < 1.f && std::fabs(Position.z - ExpectedZ) < 1.f,
				"node %u position (%.2f, %.2f) != expected (%.2f, %.2f)", Id, Position.x, Position.z, ExpectedX, ExpectedZ);
			SELFTEST_CHECK(std::fabs(Position.y) < 0.01f, "node %u must sit on the flat terrain", Id);
			// Plane round trip: vertex_plane_y at the node center equals the terrain height.
			SELFTEST_CHECK(std::fabs(Graph.vertex_plane_y(Id)) < 0.01f, "node %u plane y mismatch", Id);
		}
	}

	// Interior nodes: 4 distinct neighbor links in the -X/+Z/+X/-Z convention.
	for (u32 X = 1; X < 7; ++X)
	{
		for (u32 Z = 1; Z < 7; ++Z)
		{
			const u32 Id = X * 8 + Z;
			const ILevelGraph::CVertex* Vertex = Graph.vertex(Id);
			SELFTEST_CHECK(Vertex->link(0) == Id - 8, "node %u link0 (-X) must be %u", Id, Id - 8);
			SELFTEST_CHECK(Vertex->link(1) == Id + 1, "node %u link1 (+Z) must be %u", Id, Id + 1);
			SELFTEST_CHECK(Vertex->link(2) == Id + 8, "node %u link2 (+X) must be %u", Id, Id + 8);
			SELFTEST_CHECK(Vertex->link(3) == Id - 1, "node %u link3 (-Z) must be %u", Id, Id - 1);
		}
	}

	// Corner node (0, 0): the -X/-Z links must be the no-link sentinel.
	const ILevelGraph::CVertex* Corner = Graph.vertex(u32(0));
	SELFTEST_CHECK(!Graph.valid_vertex_id(Corner->link(0)), "corner link0 must be invalid");
	SELFTEST_CHECK(Corner->link(1) == 1, "corner link1 must be node 1");
	SELFTEST_CHECK(Corner->link(2) == 8, "corner link2 must be node 8");
	SELFTEST_CHECK(!Graph.valid_vertex_id(Corner->link(3)), "corner link3 must be invalid");

	FS.file_delete(AiPath);
	return true;
}

// ---------------------------------------------------------------------------
// 7b. out-of-box positions clamp into the AI map instead of asserting
// ---------------------------------------------------------------------------
SELFTEST(aimap_out_of_box_clamps, false)
{
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 14.f;	// 7 cells
	Terrain.Cell = 2.f;		// -> 8x8 nodes over [-7, +7]

	string_path AiPath;
	FS.update_path(AiPath, _app_data_root_, "_selftest\\level_oob.ai");
	SELFTEST_CHECK(Sandbox::WriteLevelAi(Terrain, AiPath), "WriteLevelAi failed");
	FS.file_update(AiPath);

	CLevelGraph Graph(AiPath);
	SELFTEST_CHECK(Graph.has_nodes(), "graph must have nodes");
	// A position far outside the box clamps to the nearest edge, no assertion.
	ILevelGraph::CPosition Packed;
	Graph.vertex_position(Packed, Fvector().set(1000.f, 0.f, 1000.f));
	const Fvector Clamped = Graph.vertex_position(Packed);
	SELFTEST_CHECK(Clamped.x >= -8.f && Clamped.x <= 8.f && Clamped.z >= -8.f && Clamped.z <= 8.f,
		"out-of-box position must clamp into the box, got (%.2f, %.2f)", Clamped.x, Clamped.z);

	FS.file_delete(AiPath);
	return true;
}

// ---------------------------------------------------------------------------
// 7c. invalid path destinations recover through the object's nearest node
// ---------------------------------------------------------------------------
SELFTEST(nearest_vertex_recovery, false)
{
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 14.f;
	Terrain.Cell = 2.f;
	string_path AiPath;
	FS.update_path(AiPath, _app_data_root_, "_selftest\\movement_recovery.ai");
	SELFTEST_CHECK(Sandbox::WriteLevelAi(Terrain, AiPath), "WriteLevelAi failed");
	FS.file_update(AiPath);
	CLevelGraph Graph(AiPath);
	SELFTEST_CHECK(Graph.has_nodes(), "the recovery graph must have nodes");
	const u32 Recovered = Graph.FindNearestVertex(Fvector().set(10000.f, 0.f, 10000.f));
	SELFTEST_CHECK(Graph.valid_vertex_id(Recovered), "an off-map NPC must recover a valid nearest vertex");
	SELFTEST_CHECK(Recovered == Graph.header().vertex_count() - 1, "nearest recovery must select the NPC's closest corner instead of a hardcoded vertex");
	SELFTEST_CHECK(_valid(Graph.vertex_position(Recovered)), "the recovered destination must have a finite position");
	SELFTEST_CHECK(!Graph.valid_vertex_id(u32(-1)), "an unset destination must remain distinguishable from a real vertex");
	FS.file_delete(AiPath);
	return true;
}

// ---------------------------------------------------------------------------
// 7d. missing level.ai degrades to an empty graph
// ---------------------------------------------------------------------------
SELFTEST(aimap_missing_degrades, false)
{
	string_path AiPath;
	FS.update_path(AiPath, _app_data_root_, "_selftest\\definitely_missing.ai");

	CLevelGraph Graph(AiPath);
	SELFTEST_CHECK(!Graph.has_nodes(), "missing AI map must produce an empty graph");
	SELFTEST_CHECK(Graph.header().vertex_count() == 0, "empty graph must have zero vertices");
	SELFTEST_CHECK(!Graph.valid_vertex_id(0), "no vertex id may be valid in an empty graph");
	SELFTEST_CHECK(_valid(Graph.vertex_position(1234)), "an old vertex id must have a finite empty-graph position");
	SELFTEST_CHECK(_valid(Graph.vertex_position(*Graph.vertex(0u))), "the empty vertex must not divide by a zero row length");
	SELFTEST_CHECK(Graph.SearchNearestVertex(1234, Fvector().set(1.f, 0.f, 1.f), 30.f) == u32(-1), "nearest-node search must return no vertex without an AI map");
	SELFTEST_CHECK(Graph.vertex_id(Fvector().set(1.f, 0.f, 1.f)) == u32(-1), "position lookup must return no vertex without an AI map");
	SELFTEST_CHECK(Graph.vertex_id(Graph.vertex(0u)) == u32(-1), "the empty vertex must not produce a valid ID");
	SELFTEST_CHECK(Graph.check_position_in_direction(1234, Fvector().set(0.f, 0.f, 0.f), Fvector().set(1.f, 0.f, 1.f)) == u32(-1), "direction checks must return no vertex without an AI map");
	SELFTEST_CHECK(!Graph.inside(1234, Fvector().set(0.f, 0.f, 0.f)), "invalid IDs must not be treated as graph membership");

	CAI_Space First;
	CAI_Space Second;
	First.init(false);
	Second.init(false);
	SELFTEST_CHECK(&First.level_graph() != &Second.level_graph(), "fallback level graphs must belong to their AI spaces");
	SELFTEST_CHECK(&First.game_graph() != &Second.game_graph(), "fallback game graphs must belong to their AI spaces");
	SELFTEST_CHECK(_valid(First.level_graph().vertex_position(1234)), "fallback graph queries must degrade safely");
	return true;
}

// ---------------------------------------------------------------------------
// 7d. detached path graphs retain a pending destination without asserting
// ---------------------------------------------------------------------------
SELFTEST(path_without_graph, false)
{
	using GraphPath = CAbstractPathManager<ILevelGraph, SBaseParameters<float, u32, u32>, u32, u32>;
	using PathManager = CBasePathManager<ILevelGraph, SBaseParameters<float, u32, u32>, u32, u32>;
	class CDetachedPathManager final : public PathManager
	{
	public:
		using PathManager::PathManager;
		void Build(u32 StartVertex, u32 DestinationVertex) { GraphPath::build_path(StartVertex, DestinationVertex); }
	};
	CDetachedPathManager Path(nullptr);
	Path.reinit(nullptr);
	Path.set_dest_vertex(42);
	SELFTEST_CHECK(Path.dest_vertex_id() == 42, "the requested destination must be retained for a later graph binding");
	SELFTEST_CHECK(Path.failed(), "an unattached path must report failure instead of dereferencing a null graph");
	SELFTEST_CHECK(!Path.GraphPath::actual(0, 42), "an unattached path must not report itself as current");
	Path.Build(0, 42);
	SELFTEST_CHECK(Path.failed(), "building without a graph must fail safely");
	SELFTEST_CHECK(Path.path().empty(), "a failed path without a graph must not invent vertices");
	return true;
}

// ---------------------------------------------------------------------------
// 7e. independent transport settings and session ownership
// ---------------------------------------------------------------------------
SELFTEST(session_ownership, false)
{
	CTimer_paused* timer = Device.GetTimerGlobal();
	BaseClient directClient(timer);
	BaseClient remoteClient(timer);
	directClient.SetDirectConnection(true);
	remoteClient.SetDirectConnection(false);
	SELFTEST_CHECK(directClient.UseDirectConnection() && !remoteClient.UseDirectConnection(), "client transport modes must be independent");

	BaseServer directServer(timer, false);
	BaseServer remoteServer(timer, false);
	directServer.SetDirectConnection(true);
	remoteServer.SetDirectConnection(false);
	SELFTEST_CHECK(directServer.UseDirectConnection() && !remoteServer.UseDirectConnection(), "server transport modes must be independent");

	ImUtils::Viewer::CViewerSessionManager manager;
	SELFTEST_CHECK(manager.Sessions[0].Index() == 0 && manager.Sessions[1].Index() == 1, "viewer session slots must have stable identities");
	SELFTEST_CHECK(manager.Sessions[0].GetLevel() == nullptr && manager.Sessions[1].GetLevel() == nullptr, "a new manager must not create a level or process globals");
	manager.SelectSession(1);
	SELFTEST_CHECK(&manager.SelectSession() == &manager.Sessions[1], "no-argument commands must preserve the selected client session");
	manager.SelectSession(0);
	SELFTEST_CHECK(&manager.SelectSession() == &manager.Sessions[0], "no-argument commands must preserve the selected server session");
	CCoverManager covers;
	SELFTEST_CHECK(covers.smart_cover("missing_cover") == nullptr, "a missing cover must not dereference the registry end");

	CAI_Space space;
	space.init(false);
	CMemoryWriter invalid;
	invalid.w_u8(0);
	IReader invalidReader(invalid.pointer(), invalid.size());
	SELFTEST_CHECK(!space.LoadGameGraph(invalidReader), "invalid graph data must be rejected without an assertion");
	space.SetGameGraphEnabled(false);
	SELFTEST_CHECK(space.get_game_graph() == nullptr, "disabling a graph must remove it from movement queries");
	SELFTEST_CHECK(space.get_cross_table() == nullptr, "disabling a graph must detach its cross table");
	SELFTEST_CHECK(space.game_graph().header().vertex_count() == 0, "the fallback game graph must be empty and per-instance");
	SELFTEST_CHECK(!space.game_graph().accessible(0), "an absent graph must not be accessible");
	SELFTEST_CHECK(space.game_graph().vertex(0) == nullptr, "an absent graph must not return a vertex");
	IGameGraph::const_iterator begin = nullptr;
	IGameGraph::const_iterator end = nullptr;
	space.game_graph().begin(0, begin, end);
	SELFTEST_CHECK(begin == nullptr && end == nullptr, "an absent graph must return an empty edge range");
	return true;
}

namespace
{
	class ScopedSmartCoverSpace
	{
		CAI_Space Space;
		CAI_Space* Previous = ai_space_detail::SelfTestSpace;

	public:
		ScopedSmartCoverSpace()
		{
			// Share the script VM for cover descriptions, but keep the empty
			// graph even when the console command runs inside a campaign.
			Space.init(false);
			ai_space_detail::SelfTestSpace = &Space;
		}

		~ScopedSmartCoverSpace()
		{
			ai_space_detail::SelfTestSpace = Previous;
		}

		ScopedSmartCoverSpace(const ScopedSmartCoverSpace&) = delete;
		ScopedSmartCoverSpace& operator=(const ScopedSmartCoverSpace&) = delete;

		bool Ready() const
		{
			return &ai() == &Space && Space.get_script_engine() != nullptr && !Space.level_graph().has_nodes();
		}
	};
}

SELFTEST(smart_cover_missing_data, true)
{
	ScopedSmartCoverSpace Context;
	SELFTEST_CHECK(Context.Ready(), "missing cover data must be tested with a script VM and an empty AI-map");

	smart_cover::object Object;
	CCoverManager Manager;
	Manager.compute_static_cover();
	SELFTEST_CHECK(Manager.get_covers() == nullptr, "the fixture must not build spatial cover data from the active level");
	luabind::object NoLoopholes;
	const smart_cover::cover* Cover = Manager.add_smart_cover("definitely_missing_smart_cover", Object, true, true, NoLoopholes);
	SELFTEST_CHECK(Cover == nullptr && !Object.HasCover() && Manager.SmartCoverCount() == 0, "missing Lua cover data must return no cover without registration or a null-table crash");
	Manager.clear(false);
	return true;
}

SELFTEST_COP(smart_cover_lifetime, true)
{
	ScopedSmartCoverSpace Context;
	SELFTEST_CHECK(Context.Ready(), "cover lifetime must be tested with a script VM and an empty AI-map");

	CCoverManager ObjectFirstRegistry;
	ObjectFirstRegistry.compute_static_cover();
	SELFTEST_CHECK(ObjectFirstRegistry.get_covers() == nullptr, "the fixture must not build spatial cover data from the active level");
	{
		smart_cover::object Object;
		Fvector Centre;
		Object.Center(Centre);
		SELFTEST_CHECK(Object.CFORM() == nullptr && Object.Radius() == 0.f && Centre.similar(Object.Position()), "a cover without collision must use position and a zero radius instead of dereferencing a null CFORM");
		luabind::object NoLoopholes;
		const smart_cover::cover* Cover = ObjectFirstRegistry.add_smart_cover("cover_barricade_0", Object, true, true, NoLoopholes);
		SELFTEST_CHECK(Cover != nullptr && Object.HasCover(), "the stock cover must bind its owning object without an AI-map");
		SELFTEST_CHECK(ObjectFirstRegistry.SmartCoverCount() == 1, "the registry must own exactly one cover");
		ObjectFirstRegistry.clear(true);
		SELFTEST_CHECK(Object.HasCover() && ObjectFirstRegistry.SmartCoverCount() == 1, "an AI-map unload must retain the live cover");
		ObjectFirstRegistry.compute_static_cover();
		SELFTEST_CHECK(Object.HasCover() && ObjectFirstRegistry.SmartCoverCount() == 1, "an AI-map reload must rebind without duplicating the cover");
	}
	SELFTEST_CHECK(ObjectFirstRegistry.SmartCoverCount() == 0, "object destruction must unregister its cover");
	ObjectFirstRegistry.clear(false);

	smart_cover::object RegistryFirstObject;
	CCoverManager RegistryFirst;
	RegistryFirst.compute_static_cover();
	SELFTEST_CHECK(RegistryFirst.get_covers() == nullptr, "the fixture must not build spatial cover data from the active level");
	{
		luabind::object NoLoopholes;
		const smart_cover::cover* Cover = RegistryFirst.add_smart_cover("cover_barricade_0", RegistryFirstObject, true, true, NoLoopholes);
		SELFTEST_CHECK(Cover != nullptr && RegistryFirstObject.HasCover(), "the second destruction-order fixture must bind");
	}
	RegistryFirst.clear(false);
	SELFTEST_CHECK(!RegistryFirstObject.HasCover(), "registry teardown must detach the surviving object back-pointer");
	SELFTEST_CHECK(RegistryFirst.SmartCoverCount() == 0, "registry teardown must release every owned cover");
	RegistryFirst.clear(false);
	return true;
}

// ---------------------------------------------------------------------------
// 8. patrol paths: CPatrolPathStorage save/load + level.game raw round trip
// ---------------------------------------------------------------------------
SELFTEST(patrol_roundtrip, false)
{
	// CPatrolPathStorage::save(IWriter) -> load(IReader) round trip.
	CPatrolPathStorage Storage;
	CPatrolPath* Path = new CPatrolPath("zz_selftest_loop");
	const Fvector Positions[3] =
	{
		{ 0.f, 1.f, 0.f },
		{ 10.f, 2.f, 0.f },
		{ 10.f, 3.f, 10.f },
	};
	for (u32 I = 0; I < 3; ++I)
	{
		string16 PointName;
		xr_sprintf(PointName, "point_%u", I);
		// Null level graph/cross/game graph: the point stays exactly as given.
		Path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, Path, Positions[I], 0, 0, PointName), I);
	}
	Path->add_edge(0, 1, 1.f);
	Path->add_edge(1, 2, 0.5f);
	Path->add_edge(2, 0, 0.25f);
	Storage.add_path("zz_selftest_loop", Path);

	CMemoryWriter MemoryWriter;
	Storage.save(MemoryWriter);

	CPatrolPathStorage Loaded;
	IReader Reader(MemoryWriter.pointer(), MemoryWriter.size());
	Loaded.load(Reader);

	const CPatrolPath* LoadedPath = Loaded.path("zz_selftest_loop", true);
	SELFTEST_CHECK(LoadedPath != nullptr, "saved path must load back");
	SELFTEST_CHECK(LoadedPath->vertex_count() == 3, "expected 3 points, got %u", LoadedPath->vertex_count());
	SELFTEST_CHECK(LoadedPath->edge_count() == 3, "expected 3 edges, got %u", LoadedPath->edge_count());
	for (u32 I = 0; I < 3; ++I)
	{
		const CPatrolPath::CVertex* Vertex = LoadedPath->vertex(I);
		SELFTEST_CHECK(Vertex != nullptr, "vertex %u must exist", I);
		SELFTEST_CHECK(Vertex->data().position().similar(Positions[I]), "vertex %u position mismatch", I);
	}
	SELFTEST_CHECK(LoadedPath->edge(0, 1) != nullptr && std::fabs(LoadedPath->edge(0, 1)->weight() - 1.f) < EPS_S, "edge 0->1 mismatch");
	SELFTEST_CHECK(LoadedPath->edge(1, 2) != nullptr && std::fabs(LoadedPath->edge(1, 2)->weight() - 0.5f) < EPS_S, "edge 1->2 mismatch");
	SELFTEST_CHECK(LoadedPath->edge(2, 0) != nullptr && std::fabs(LoadedPath->edge(2, 0)->weight() - 0.25f) < EPS_S, "edge 2->0 mismatch");

	xr_shared_ptr<const CPatrolPath> Retained = Loaded.shared_path("zz_selftest_loop", true);
	std::weak_ptr<const CPatrolPath> Observer = Retained;
	Loaded.unload();
	SELFTEST_CHECK(!Observer.expired() && Retained->vertex_count() == 3, "a path user must retain valid data after registry unload");
	SELFTEST_CHECK(Loaded.path("zz_selftest_loop", true) == nullptr, "unloaded path must not remain discoverable");
	Retained.reset();
	SELFTEST_CHECK(Observer.expired(), "the path must be released after its last owner is gone");

	// level.game raw format (CPatrolPathStorage::load_raw) round trip.
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 20.f;

	CMemoryWriter RawWriter;
	Sandbox::WriteLevelGame(RawWriter, Terrain);

	CPatrolPathStorage RawStorage;
	IReader RawReader(RawWriter.pointer(), RawWriter.size());
	// Null level graph/cross/game graph are tolerated: points keep their raw
	// positions and an invalid level vertex id.
	RawStorage.load_raw(nullptr, nullptr, nullptr, RawReader);

	const CPatrolPath* RawPath = RawStorage.path("viewer_patrol", true);
	SELFTEST_CHECK(RawPath != nullptr, "raw path must load");
	SELFTEST_CHECK(RawPath->vertex_count() == 4, "expected 4 raw points, got %u", RawPath->vertex_count());
	SELFTEST_CHECK(RawPath->edge_count() == 4, "expected 4 raw edges, got %u", RawPath->edge_count());
	SELFTEST_CHECK(RawPath->vertex(0)->data().game_vertex_id(nullptr, nullptr, nullptr) == GameGraph::_GRAPH_ID(-1), "raw path without a game graph must have an invalid game vertex sentinel");

	const float Offset = Terrain.Size * 0.3f;
	const Fvector Expected[4] =
	{
		{ -Offset, 0.f, -Offset },
		{ Offset, 0.f, -Offset },
		{ Offset, 0.f, Offset },
		{ -Offset, 0.f, Offset },
	};
	for (u32 I = 0; I < 4; ++I)
	{
		const CPatrolPath::CVertex* Vertex = RawPath->vertex(I);
		SELFTEST_CHECK(Vertex != nullptr, "raw vertex %u must exist", I);
		SELFTEST_CHECK(Vertex->data().position().similar(Expected[I]), "raw vertex %u position mismatch", I);
	}
	return true;
}

// ---------------------------------------------------------------------------
// 9. resource mask -> produced files matrix
// ---------------------------------------------------------------------------
SELFTEST(resource_mask_matrix, false)
{
	Sandbox::STerrainParams Terrain;
	Terrain.Kind = Sandbox::ETerrainKind::Flat;
	Terrain.Size = 8.f;
	Terrain.Cell = 2.f;

	Flags32 NoResources;
	NoResources.zero();
	Sandbox::EmbeddedLevelRegistration InvalidRegistration;
	SELFTEST_CHECK(!Sandbox::BuildLevel(Terrain, "..", NoResources, InvalidRegistration), "parent-directory preset must be rejected");
	SELFTEST_CHECK(!Sandbox::BuildLevel(Terrain, "../escape", NoResources, InvalidRegistration), "relative path traversal must be rejected");
	SELFTEST_CHECK(!Sandbox::BuildLevel(Terrain, "/absolute", NoResources, InvalidRegistration), "absolute preset paths must be rejected");
	SELFTEST_CHECK(!InvalidRegistration.IsInstalled(), "an invalid preset must not register a level");

	xr_vector<Flags32> Matrix;
	{
		Flags32 None;
		None.zero();
		Matrix.push_back(None);
	}
	for (u32 Bit = 0; Bit < 16; ++Bit)
	{
		Flags32 Single;
		Single.zero();
		Single.set(1u << Bit, true);
		Matrix.push_back(Single);
	}
	{
		Flags32 Combo;
		Combo.zero();
		Combo.set(u32(ELevelResource::Collision) | u32(ELevelResource::AiMap), true);
		Matrix.push_back(Combo);
		Combo.set(u32(ELevelResource::PatrolPaths), true);
		Matrix.push_back(Combo);
	}
	{
		Flags32 All;
		All.assign(u32(ELevelResource::All));
		Matrix.push_back(All);
			for (u32 Bit = 0; Bit < 16; ++Bit)
			{
				Flags32 MissingOne = All;
				MissingOne.set(1u << Bit, false);
				Matrix.push_back(MissingOne);
			}
	}

	for (u32 I = 0; I < Matrix.size(); ++I)
	{
		SLevelDesc Desc;
		Desc.Resources = Matrix[I];
		const Flags32 Effective = Desc.Validate();

		string64 Folder;
		xr_sprintf(Folder, "zz_selftest_matrix_%02u", I);
		Sandbox::EmbeddedLevelRegistration Registration;
		const xr_string LevelDirectory = Sandbox::LevelDirectory(Folder);
		string_path LevelDir;
		xr_strcpy(LevelDir, LevelDirectory.c_str());

		const xr_string MaskText = LevelResourceMaskToString(Effective);
		Msg("* [selftest] matrix step %u [%s]", I, MaskText.c_str());
		xrLogger::FlushLog();
		SELFTEST_CHECK(Sandbox::BuildLevel(Terrain, Folder, Effective, Registration), "build failed for mask [%s]", MaskText.c_str());
		xrLogger::FlushLog();

		SELFTEST_CHECK(LevelDirectory.starts_with(FS.get_path(_app_data_root_)->m_Path), "generated level escaped the isolated appdata profile");
		bool Ok = Registration.IsInstalled();
		Ok &= SelfTestDetail::CheckFileExists(LevelDir, "level.ltx", true);
		Ok &= SelfTestDetail::CheckFileExists(LevelDir, "level.cform", Effective.test(u32(ELevelResource::Collision)));
		Ok &= SelfTestDetail::CheckFileExists(LevelDir, "level.ai", Effective.test(u32(ELevelResource::AiMap)));
		Ok &= SelfTestDetail::CheckFileExists(LevelDir, "level.game", Effective.test(u32(ELevelResource::PatrolPaths)));
		Ok &= SelfTestDetail::CheckFileExists(LevelDir, "level.som", Effective.test(u32(ELevelResource::SoundEnv)));
		{
			const xr_string relative = xr_string(Folder) + "\\level.ltx";
			string_path logicalPath;
			FS.update_path(logicalPath, _game_levels_, relative.c_str());
			IReader* reader = FS.r_open(logicalPath);
			Ok &= reader != nullptr && reader->length() != 0;
			if (reader != nullptr)
				FS.r_close(reader);
		}

		Sandbox::RemoveLevel(Folder);
		Ok &= !std::filesystem::exists(LevelDir);
		{
			const xr_string relative = xr_string(Folder) + "\\level.ltx";
			string_path logicalPath;
			FS.update_path(logicalPath, _game_levels_, relative.c_str());
			Ok &= FS.exist(logicalPath) == nullptr;
		}

		SELFTEST_CHECK(Ok, "file set mismatch for mask [%s]", MaskText.c_str());
	}
	return true;
}

// ---------------------------------------------------------------------------
// 10. empty CObjectSpace tolerates ray queries
// ---------------------------------------------------------------------------
SELFTEST(object_space_empty, true)
{
	if (g_SpatialSpace == nullptr || g_SpatialSpacePhysic == nullptr)
	{
		Msg("* [selftest] object_space_empty: spatial spaces do not exist yet, skipped");
		return true;
	}

	// An empty static collision model does not need to reinitialize spatial databases.
	CObjectSpace ObjectSpace;
	ObjectSpace.CreateEmpty(false);
	Msg("* [selftest] object_space_empty: empty databases created");
	xrLogger::FlushLog();
	const bool Hit = ObjectSpace.RayTest(Fvector().set(0.f, 10.f, 0.f), Fvector().set(0.f, -1.f, 0.f), 100.f, collide::rqtStatic, nullptr, nullptr);
	SELFTEST_CHECK(!Hit, "empty object space must not report ray hits");
	return true;
}

// ---------------------------------------------------------------------------
// 11. offset allocator (viewer GPU pool foundation)
// ---------------------------------------------------------------------------
SELFTEST(offset_allocator, false)
{
	COffsetAllocator Allocator;

	// Uninitialized allocator must not crash and must refuse.
	SELFTEST_CHECK(Allocator.Alloc(16) == COffsetAllocator::InvalidOffset, "alloc before Init must fail");

	Allocator.Init(1024);
	SELFTEST_CHECK(Allocator.GetStats().Free == 1024, "fresh pool must be fully free");

	// Simple allocation + alignment.
	const u32 A = Allocator.Alloc(100);
	SELFTEST_CHECK(A != COffsetAllocator::InvalidOffset && (A % 16) == 0, "A must be 16-aligned");
	const u32 B = Allocator.Alloc(200);
	SELFTEST_CHECK(B != COffsetAllocator::InvalidOffset && B >= A + 100, "B must follow A");
	SELFTEST_CHECK(Allocator.GetStats().Used == 300, "used bytes mismatch");
	SELFTEST_CHECK(Allocator.GetStats().AllocationCount == 2, "live allocation count mismatch");

	// Free in the middle, then re-allocate fitting and non-fitting sizes.
	Allocator.Free(A);
	SELFTEST_CHECK(Allocator.GetStats().FreeBlockCount == 2, "freeing A must split free space into two blocks");
	// A was at offset 0 (100 bytes); B at offset 112 (16-aligned, 200 bytes) with
	// 12 bytes of alignment padding. After freeing A: used = 200 (B), free = 824,
	// split as [0,112) and [312,1024).
	const COffsetAllocator::SStats AfterFreeA = Allocator.GetStats();
	SELFTEST_CHECK(AfterFreeA.Free == 1024 - 200, "total free bytes mismatch after freeing A (got %u)", AfterFreeA.Free);
	SELFTEST_CHECK(AfterFreeA.LargestFreeBlock == 712, "largest free block mismatch (got %u)", AfterFreeA.LargestFreeBlock);

	const u32 C = Allocator.Alloc(50);
	SELFTEST_CHECK(C == 0, "50 bytes must fit into the freed head block");	// A was at 0
	SELFTEST_CHECK(Allocator.Owns(B) && Allocator.Owns(C), "Owns() bookkeeping mismatch");

	// Coalescing: free B and C, the whole range must become one block again.
	Allocator.Free(B);
	Allocator.Free(C);
	SELFTEST_CHECK(Allocator.GetStats().FreeBlockCount == 1 && Allocator.GetStats().LargestFreeBlock == 1024, "free space must coalesce back to one block");
	SELFTEST_CHECK(Allocator.GetStats().Used == 0, "all memory must be returned");

	// Exhaustion must fail gracefully, never crash.
	SELFTEST_CHECK(Allocator.Alloc(1025) == COffsetAllocator::InvalidOffset, "over-capacity alloc must fail");
	const u32 Whole = Allocator.Alloc(1024);
	SELFTEST_CHECK(Whole != COffsetAllocator::InvalidOffset, "full-range alloc must succeed");
	SELFTEST_CHECK(Allocator.Alloc(1) == COffsetAllocator::InvalidOffset, "exhausted pool must refuse");
	Allocator.Free(Whole);

	// Double free must be ignored (and logged), not corrupt state.
	Allocator.Free(Whole);
	Msg("* [selftest] the 'unknown offset' log line above is expected");
	SELFTEST_CHECK(Allocator.GetStats().Free == 1024, "double free must not corrupt the pool");

	// Fragmentation: fill the pool completely with 8x128, then free two
	// non-adjacent blocks - a 256 request must fail while a 128 succeeds.
	xr_vector<u32> Fills;
	for (u32 i = 0; i < 8; ++i)
	{
		const u32 p = Allocator.Alloc(128);
		SELFTEST_CHECK(p != COffsetAllocator::InvalidOffset, "pool fill %u failed", i);
		Fills.push_back(p);
	}
	Allocator.Free(Fills[1]);
	Allocator.Free(Fills[3]);
	SELFTEST_CHECK(Allocator.Alloc(256) == COffsetAllocator::InvalidOffset, "fragmented pool must refuse 256");
	SELFTEST_CHECK(Allocator.Alloc(128) != COffsetAllocator::InvalidOffset, "fragmented pool must serve 128");
	for (u32 p : Fills)
		Allocator.Free(p);
	SELFTEST_CHECK(Allocator.GetStats().Used == 0, "all blocks freed");
	Allocator.Reset();
	SELFTEST_CHECK(Allocator.GetStats().FreeBlockCount == 1 && Allocator.GetStats().Used == 0, "Reset must restore the pool");
	return true;
}

SELFTEST(viewer_history_stream, false)
{
	const auto createFixture = [](const char* filePath)
	{
		for (u32 attempt = 0; attempt < 20; ++attempt)
		{
			std::error_code error;
			const bool regularFile = std::filesystem::is_regular_file(filePath, error);
			if (regularFile)
				std::filesystem::permissions(filePath, std::filesystem::perms::owner_all, std::filesystem::perm_options::replace, error);
			if (error && error != std::errc::no_such_file_or_directory)
				return false;
			CFileWriter fixture(filePath, EFileWriterMode::Truncate);
			if (fixture.valid())
			{
				fixture.flush();
				return true;
			}
			std::this_thread::sleep_for(std::chrono::milliseconds(5));
		}
		return false;
	};
	string_path path;
	FS.update_path(path, _app_data_root_, "_selftest\\viewer_history\\history.bin");
	SELFTEST_CHECK(createFixture(path), "history fixture must be writable");
	ImUtils::Viewer::CViewerEditorHistory history;
	SELFTEST_CHECK(history.Open(path), "history file must open");
	for (u32 index = 0; index < 25; ++index)
	{
		CMemoryWriter state;
		state.w_u32(index * 17 + 3);
		char label[32];
		xr_sprintf(label, "state %02u", index);
		SELFTEST_CHECK(history.Append(label, state), "history append %u failed", index);
	}
	SELFTEST_CHECK(history.EntryCount() == 25, "history must retain metadata for all states while payloads stay on disk");
	SELFTEST_CHECK(history.CurrentId() == 25 && !history.CanRedo(), "append cursor must be after the newest record");
	u32 undone = 0;
	while (history.CanUndo())
	{
		const u64 expected = history.CurrentId() - 2;
		const u64 expectedCursor = history.CurrentId() - 1;
		CMemoryWriter state;
		SELFTEST_CHECK(history.Undo(state), "undo must read state %llu", (unsigned long long)expected);
		IReader reader(state.pointer(), state.size());
		SELFTEST_CHECK(reader.r_u32() == expected * 17 + 3, "undo returned the wrong state");
		SELFTEST_CHECK(history.SetCursor(expectedCursor), "undo must move the cursor");
		++undone;
	}
	SELFTEST_CHECK(undone == 24, "25 states must allow 24 undo transitions");
	u32 redone = 0;
	while (history.CanRedo())
	{
		const u64 expected = history.CurrentId();
		CMemoryWriter state;
		SELFTEST_CHECK(history.Redo(state), "redo must read state %llu", (unsigned long long)expected);
		IReader reader(state.pointer(), state.size());
		SELFTEST_CHECK(reader.r_u32() == expected * 17 + 3, "redo returned the wrong state");
		SELFTEST_CHECK(history.SetCursor(expected + 1), "redo must move the cursor");
		++redone;
	}
	SELFTEST_CHECK(redone == 24, "25 states must allow 24 redo transitions");
	SELFTEST_CHECK(history.Open(path) && history.CurrentId() == 25 && history.EntryCount() == 25, "history must reopen with the full index and cursor");
	CMemoryWriter state;
	SELFTEST_CHECK(history.Undo(state) && history.SetCursor(24), "reopened history must restore a previous state");
	SELFTEST_CHECK(history.Redo(state) && history.SetCursor(25), "reopened history must restore the newest state");
	SELFTEST_CHECK(history.Restore(12, state) && history.SetCursor(13), "an arbitrary history entry must be selectable");
	{
		IReader selected(state.pointer(), state.size());
		SELFTEST_CHECK(selected.r_u32() == 12 * 17 + 3, "selected history entry contains the wrong state");
	}
	SELFTEST_CHECK(history.Append("branch", state), "a new edit after undo must replace the redo branch");
	SELFTEST_CHECK(history.CurrentId() == 14 && history.EntryCount() == 14 && !history.CanRedo(), "redo branch was not truncated correctly");
	SELFTEST_CHECK(history.Open(path) && history.CurrentId() == 14 && history.EntryCount() == 14, "truncated history must reopen correctly");

	string_path malformed;
	FS.update_path(malformed, _app_data_root_, "_selftest\\viewer_history\\malformed.bin");
	{
		IWriter* writer = FS.w_open(malformed);
		SELFTEST_CHECK(writer != nullptr, "cannot create malformed history fixture");
		writer->w_u32(u32(-1));
		FS.w_close(writer);
	}
	ImUtils::Viewer::CViewerEditorHistory recovered;
	SELFTEST_CHECK(recovered.Open(malformed), "malformed history must be handled without asserting");
	SELFTEST_CHECK(recovered.Append("recovered", state), "the next valid record must replace a malformed stream");
	SELFTEST_CHECK(recovered.CurrentId() == 1 && !recovered.CanUndo(), "a single recorded state must not undo itself");
	SELFTEST_CHECK(recovered.SetCursor(0) && !recovered.CanUndo() && recovered.CanRedo(), "the initial cursor must allow redo to the first recorded state");
	SELFTEST_CHECK(recovered.Open(malformed) && recovered.Restore(0, state), "recovered history must reopen correctly");
	std::error_code error;
	std::filesystem::remove(malformed, error);
	SELFTEST_CHECK(!error, "cannot remove the history fixture for the missing-file check");
	SELFTEST_CHECK(!recovered.Restore(0, state), "a missing history file must fail restoration without asserting");
	SELFTEST_CHECK(recovered.Open(malformed) && recovered.CurrentId() == 0 && !recovered.CanUndo() && !recovered.CanRedo(), "a missing history file must reopen as an empty history");
	SELFTEST_CHECK(history.Entry(12) != nullptr, "a valid entry is required for the EOF restoration check");
	error.clear();
	std::filesystem::resize_file(path, history.Entry(12)->Offset, error);
	SELFTEST_CHECK(!error, "cannot truncate history at an entry boundary");
	SELFTEST_CHECK(!history.Restore(12, state), "an entry exactly at EOF must fail restoration without asserting");
	string_path malformedScene;
	FS.update_path(malformedScene, _app_data_root_, "_selftest\\viewer_history\\malformed.scene");
	{
		IWriter* writer = FS.w_open(malformedScene);
		SELFTEST_CHECK(writer != nullptr, "cannot create the truncated scene fixture");
		writer->w_u32(0x43535658);
		writer->w_u32(1);
		writer->w_u32(48);
		for (u32 index = 0; index < 48; ++index)
			writer->w_u8(1);
		FS.w_close(writer);
	}
	ImUtils::Viewer::SViewerPreset preset;
	SELFTEST_CHECK(!ImUtils::Viewer::CViewerSceneStorage::ReadPreset(malformedScene, preset, u32(-1)), "a scene with an unterminated preset string must fail without asserting");
	string_path persistent;
	FS.update_path(persistent, _app_data_root_, "_selftest\\viewer_history\\persistent.history");
	SELFTEST_CHECK(history.SetCursor(12) && history.SaveAs(persistent), "a valid history must be saved persistently before repeated temporary use");
	for (u32 pass = 0; pass < 2; ++pass)
	{
		SELFTEST_CHECK(history.Open(persistent, false) && !history.IsTemporary(), "persistent history must retain its ownership");
		SELFTEST_CHECK(createFixture(path), "a repeated history fixture must be writable");
		SELFTEST_CHECK(history.Open(path), "the repeated temporary history must open");
		for (u32 index = 0; index < 25; ++index)
		{
			CMemoryWriter repeated;
			repeated.w_u32(index);
			SELFTEST_CHECK(history.Append("repeated", repeated), "repeated history append %u/%u failed", pass, index);
		}
		history.Discard();
	}
	SELFTEST_CHECK(history.Open(persistent, false) && !history.IsTemporary(), "temporary cleanup must not change the saved scene history");
	error.clear();
	const auto persistentBytes = std::filesystem::file_size(persistent, error);
	const u64 persistentCursor = history.CurrentId();
	SELFTEST_CHECK(!error && persistentBytes != 0, "persistent history must have a nonempty file before repeated saving");
	SELFTEST_CHECK(history.SaveAs(persistent) && history.CurrentId() == persistentCursor && !history.IsTemporary(), "saving a persistent history onto itself must preserve its records and cursor");
	SELFTEST_CHECK(std::filesystem::file_size(persistent, error) == persistentBytes && !error, "repeated saving must not remove or truncate the history file");
	SELFTEST_CHECK(history.Restore(persistentCursor - 1, state), "the latest record must remain readable after repeated saving");
	string_path readOnly;
	FS.update_path(readOnly, _app_data_root_, "_selftest\\viewer_history\\readonly.bin");
	SELFTEST_CHECK(createFixture(readOnly), "read-only history fixture must be created");
	error.clear();
	std::filesystem::permissions(readOnly, std::filesystem::perms::owner_read, std::filesystem::perm_options::replace, error);
	SELFTEST_CHECK(!error, "cannot make the history fixture read-only");
	ImUtils::Viewer::CViewerEditorHistory blocked;
	SELFTEST_CHECK(blocked.Open(readOnly), "a read-only history must still open for reading");
	CMemoryWriter payload;
	payload.w_u32(42);
	SELFTEST_CHECK(!blocked.Append("blocked", payload) && blocked.EntryCount() == 0, "an unwritable history must fail without losing its cursor or fabricating a record");
	error.clear();
	std::filesystem::permissions(readOnly, std::filesystem::perms::owner_all, std::filesystem::perm_options::replace, error);
	SELFTEST_CHECK(!error, "cannot restore the history fixture permissions");
	blocked.Discard();
	return true;
}

SELFTEST(viewer_cpu_pool, false)
{
	ImUtils::Viewer::CViewerCpuPool pool;
	pool.Init(64);
	SELFTEST_CHECK(pool.Capacity() == 64, "scratch pool capacity mismatch");
	SELFTEST_CHECK(pool.Allocate(24) != nullptr && pool.UsedBytes() == 24, "first allocation must be aligned");
	SELFTEST_CHECK(pool.Allocate(32) != nullptr && pool.UsedBytes() == 64, "second allocation must use the aligned offset");
	SELFTEST_CHECK(pool.Allocate(1) == nullptr, "exhausted scratch pool must refuse without crashing");
	SELFTEST_CHECK(!pool.Resize(128, false), "resize must reject disabled reallocation");
	SELFTEST_CHECK(!pool.Resize(128, true), "resize must reject outstanding allocations");
	pool.Reset();
	SELFTEST_CHECK(pool.Resize(128, true) && pool.Capacity() == 128, "idle scratch pool must resize when allowed");
	SELFTEST_CHECK(pool.Resize(128, false), "an unchanged size is valid even when resizing is disabled");
	pool.Shutdown();
	return true;
}

SELFTEST(viewer_uv_quad_layout, true)
{
	ImUtils::Viewer::CViewerGpuPool pool;
	if (!pool.Init(64 * 1024))
		return false;
	u8 reservedBytes[28] = {};
	ImUtils::Viewer::CViewerGpuPool::SBuffer reserved = pool.CreateVertexBuffer(reservedBytes, sizeof(reservedBytes));
	if (!reserved.IsValid())
	{
		pool.Shutdown();
		return false;
	}
	SRuntimeBufferSlice vertices;
	SRuntimeBufferSlice indices;
	IRenderVisual* visual = Render->CreateUvPreviewQuad(&pool, vertices, indices);
	if (visual == nullptr)
	{
		pool.Destroy(reserved);
		pool.Shutdown();
		return false;
	}
	IRender_interface::SRuntimeGeometryLayout layout;
	bool valid = Render->GetRuntimeGeometryLayoutForTest(visual, layout) && layout.VertexStride == 36 && layout.VertexCount == 4 && layout.IndexCount == 6 &&
		vertices.Offset % layout.VertexStride != 0 && layout.VertexBase == 0 && layout.VertexOffset == vertices.Offset &&
		layout.IndexBase == 0 && layout.IndexOffset == indices.Offset && visual->getVisData().sphere.R > 0.f;
	if (valid)
	{
		struct SUvExpectedVertex
		{
			Fvector Pos;
			u32 Norm;
			u32 Tang;
			u32 Binorm;
			u32 Color;
			s16 U;
			s16 V;
			s16 LightU;
			s16 LightV;
		};
		static_assert(sizeof(SUvExpectedVertex) == 36);
		SUvExpectedVertex uploaded[4] = {};
		u16 uploadedIndices[6] = {};
		constexpr Fvector positions[] = { {-1.f, -1.f, 0.f}, {-1.f, 1.f, 0.f}, {1.f, 1.f, 0.f}, {1.f, -1.f, 0.f} };
		constexpr s16 texcoords[][2] = { {0, 1024}, {0, 0}, {1024, 0}, {1024, 1024} };
		constexpr u16 expectedIndices[] = {0, 1, 2, 0, 2, 3};
		valid = vertices.Buffer->Read(uploaded, layout.VertexOffset + layout.VertexBase * layout.VertexStride, sizeof(uploaded)) &&
			indices.Buffer->Read(uploadedIndices, layout.IndexOffset + layout.IndexBase * sizeof(u16), sizeof(uploadedIndices));
		for (u32 index = 0; valid && index < std::size(uploaded); ++index)
		{
			valid = uploaded[index].Pos == positions[index] && uploaded[index].U == texcoords[index][0] && uploaded[index].V == texcoords[index][1] &&
				uploaded[index].LightU == 0 && uploaded[index].LightV == 0;
		}
		valid = valid && memcmp(uploadedIndices, expectedIndices, sizeof(expectedIndices)) == 0;
		if (!valid)
			Msg("! [selftest] UV pool offset=%u vBase=%u stride=%u vbOffset=%u ibOffset=%u iBase=%u", vertices.Offset, layout.VertexBase, layout.VertexStride, layout.VertexOffset, layout.IndexOffset, layout.IndexBase);
	}
	Render->model_Delete(visual);
	pool.Release(vertices);
	pool.Release(indices);
	pool.Destroy(reserved);
	pool.Shutdown();
	SELFTEST_CHECK(valid, "UV preview GPU layout, bytes or offset-base calculation is incorrect");
	return valid;
}

SELFTEST(particle_definition_clone, true)
{
	CMemoryWriter stream;
	stream.open_chunk(u32(PS::PE::Chunks::VERSION));
	stream.w_u16(u16(PS::PE::Version::Original));
	stream.close_chunk();
	stream.open_chunk(u32(PS::PE::Chunks::NAME));
	stream.w_stringZ("selftest_effect");
	stream.close_chunk();
	stream.open_chunk(u32(PS::PE::Chunks::EFFECTDATA));
	stream.w_u32(128);
	stream.close_chunk();
	stream.open_chunk(u32(PS::PE::Chunks::ACTIONLIST));
	stream.w_u32(0);
	stream.close_chunk();
	{
		u32 flags = PS::dfSprite | PS::dfTimeLimit;
		stream.w_chunk(u32(PS::PE::Chunks::FLAGS), &flags, sizeof(flags));
	}
	stream.open_chunk(u32(PS::PE::Chunks::SPRITE));
	stream.w_stringZ("particle\\particle");
	stream.w_stringZ("pfx\\pfx_smoke");
	stream.close_chunk();
	stream.open_chunk(u32(PS::PE::Chunks::TIMELIMIT));
	stream.w_float(4.f);
	stream.close_chunk();

	IReader source(stream.pointer(), stream.size());
	IParticleDefinition* original = Render->create_particle_definition(source);
	SELFTEST_CHECK(original != nullptr, "valid source definition must load through the neutral renderer API");
	SELFTEST_CHECK(original->SetSourceRate(16.f), "the real source-action serializer must create a default source action");
	CMemoryWriter clonedStream;
	original->Save(clonedStream);
	IReader clonedReader(clonedStream.pointer(), clonedStream.size());
	SELFTEST_CHECK(Render->validate_particle_definition(clonedReader), "the serialized definition must pass bounded runtime validation");
	IParticleDefinition* clone = Render->create_particle_definition(clonedReader);
	SELFTEST_CHECK(clone != nullptr && clone != original, "clone must own a separate definition");
	SELFTEST_CHECK(clone->GetCompiledActionBytes() == original->GetCompiledActionBytes(), "compiled action bytes must be preserved");
	clone->SetMaxParticles(256);
	clone->SetTimeLimit(9.f);
	SELFTEST_CHECK(original->GetMaxParticles() == 128 && original->GetTimeLimit() == 4.f, "editing the clone must not mutate the source");
	SELFTEST_CHECK(clone->GetMaxParticles() == 256 && clone->GetTimeLimit() == 9.f, "clone parameter edits must be applied");
	IRenderVisual* visual = Render->model_CreateParticleDefinition(clone);
	SELFTEST_CHECK(visual != nullptr, "the clone must compile through the stock particle factory");
	SELFTEST_CHECK(Render->particle_source_rate(visual) == 16.f, "source-rate action data must survive cloning");
	SELFTEST_CHECK(Render->set_particle_source_rate(visual, 24.f), "source-rate editing must use the real particle action");
	CMemoryWriter edited;
	clone->Save(edited);
	IReader editedReader(edited.pointer(), edited.size());
	IParticleDefinition* restored = Render->create_particle_definition(editedReader);
	SELFTEST_CHECK(restored != nullptr && restored->GetMaxParticles() == 256, "saved clone must reload its parameter edits");
	IRenderVisual* restoredVisual = Render->model_CreateParticleDefinition(restored);
	SELFTEST_CHECK(restoredVisual != nullptr && Render->particle_source_rate(restoredVisual) == 24.f, "saved source-rate action must reload");
	Render->model_Delete(visual);
	Render->model_Delete(restoredVisual);
	Render->destroy_particle_definition(original);
	Render->destroy_particle_definition(clone);
	Render->destroy_particle_definition(restored);
	return true;
}

SELFTEST(particle_storage_lifetime, true)
{
	SELFTEST_CHECK(::Render != nullptr && ::Render->ValidateParticleStorageForTest(), "particle SoA storage must preserve ownership and tolerate empty follow actions");
	return true;
}

SELFTEST(material_metadata_fallback, true)
{
	if (!EngineExternal().ShadowOfChernobylMode())
		return true;
	SELFTEST_CHECK(::Render != nullptr, "material restoration requires the active renderer");
	struct SVisualGuard
	{
		IRenderVisual* Visual = nullptr;
		~SVisualGuard()
		{
			if (Visual != nullptr && ::Render != nullptr)
				::Render->model_Delete(Visual);
		}
	} Guard;
	Guard.Visual = ::Render->model_Create("weapons\\ak74\\wpn_ak74");
	SELFTEST_CHECK(Guard.Visual != nullptr, "the stock SoC preview model must load");
	if (Guard.Visual->getOrigShaderName().size() != 0 || Guard.Visual->getOrigTextureName().size() != 0)
	{
		Msg("* [selftest] material metadata is present in this content; the missing-metadata case is not applicable");
		return true;
	}
	Guard.Visual->restore_shader();
	Guard.Visual->restore_texture();
	SELFTEST_CHECK(Guard.Visual->getShaderName().size() != 0 && Guard.Visual->getTextureName().size() != 0, "restoration must provide valid material names for legacy metadata-free visuals");
	return true;
}

SELFTEST(tutorial_render_ordering, false)
{
	CUISequencer sequencer;
	SELFTEST_CHECK(!sequencer.ShouldRender(true), "intro/tutorial UI must not overwrite an active main menu");
	SELFTEST_CHECK(sequencer.ShouldRender(false), "intro/tutorial UI must render without the main menu");
	sequencer.m_flags.set(CUISequencer::etsOverMainMenu, true);
	SELFTEST_CHECK(sequencer.ShouldRender(true), "over_main_menu must retain its explicit overlay behavior");
	return true;
}

SELFTEST(loading_screen_render_ordering, false)
{
	CLoadScreenRenderer loader;
	SELFTEST_CHECK(!loader.ShouldRender(false), "unregistered loading UI must not clear the scene");
	loader.b_registered = true;
	SELFTEST_CHECK(loader.ShouldRender(false), "registered loading UI must render outside the main menu");
	SELFTEST_CHECK(!loader.ShouldRender(true), "loading UI must not clear an active main menu");
	return true;
}

SELFTEST(network_processor_registration, false)
{
	const pureFrame* callback = nullptr;
	{
		CNetworkProcessor processor(nullptr);
		callback = &processor;
		Device.seqFrameMT.Add(&processor);
	}
	const bool registered = std::any_of(Device.seqFrameMT.pure_objects.begin(), Device.seqFrameMT.pure_objects.end(), [callback](const PureReg<pureFrame>& entry)
	{
		return entry.object == callback;
	});
	SELFTEST_CHECK(!registered, "network processor destructor must unregister the game-thread callback");
	return true;
}

SELFTEST(parallel_job_removal, false)
{
	struct SJob
	{
		static void Run() {}
	};
	const xr_delegate<void()> job(&SJob::Run);
	const size_t before = Device.seqParallel.size();
	SeqParallelPush(job);
	SeqParallelRemove(job);
	SELFTEST_CHECK(Device.seqParallel.size() == before, "parallel job removal must clear the owning queue");
	return true;
}

SELFTEST(missing_vertex_fallback, true)
{
	CAI_ObjectLocation location;
	location.reinit();
	SELFTEST_CHECK(location.level_vertex() == ai().level_graph().empty_vertex(), "an invalid cached vertex must use the graph's empty vertex without asserting");
	return true;
}

SELFTEST(load_tip_missing_helper, true)
{
	struct SContextRestore
	{
		CAI_Space* Ai;
		CScriptEngine* Script;
		bool TipShown;
		string64 GameType;
		~SContextRestore()
		{
			Level().SetScriptEngineForTest(Script);
			g_ai_space = Ai;
			g_pScriptEngine = Script;
			GamePersistent().IsLoadTipShown = TipShown;
			xr_strcpy(g_pGamePersistent->m_game_params.m_game_type, GameType);
		}
	} Context{ g_ai_space, g_pScriptEngine, GamePersistent().IsLoadTipShown, {} };
	xr_strcpy(Context.GameType, g_pGamePersistent->m_game_params.m_game_type);
	CAI_Space* Space = Context.Ai;
	SELFTEST_CHECK(Space != nullptr, "the existing AI space is required for the load-tip check");
	CScriptEngine* Script = Space->get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the existing VM is required for the load-tip check");
	luabind::object helper;
	if (Script->function_object("loadscreen.get_tip_number", helper, LUA_TFUNCTION))
	{
		Msg("* [selftest] load_tip_missing_helper: helper is available, not applicable");
		return true;
	}
	xr_strcpy(g_pGamePersistent->m_game_params.m_game_type, "single");
	Level().SetScriptEngineForTest(nullptr);
	GamePersistent().ShowLoadTip("marsh", false);
	SELFTEST_CHECK(!GamePersistent().IsLoadTipShown, "a missing load-tip helper must not abort loading");
	return true;
}

SELFTEST(ini_include_without_base, false)
{
	const char Data[] = "#include \"missing.ltx\"\n[section]\nfoo=bar\n";
	IReader Reader(const_cast<char*>(Data), sizeof(Data) - 1);
	CInifile File(&Reader);
	SELFTEST_CHECK(File.line_exist("section", "foo"), "an include without a base path must not discard valid local sections");
	IReader MissingReader(const_cast<char*>(Data), sizeof(Data) - 1);
	CInifile MissingFile(&MissingReader, FS.get_path(_game_config_)->m_Path);
	SELFTEST_CHECK(MissingFile.line_exist("section", "foo"), "a missing include must not discard valid local sections");
	return true;
}

SELFTEST(script_ini_exports, true)
{
	struct SContextRestore
	{
		IGame_Level* Level;
		SLevelServices Services;
		CAI_Space* Ai;
		CScriptEngine* Script;
		~SContextRestore()
		{
			if (Level != nullptr)
				Level->Services = Services;
			g_ai_space = Ai;
			g_pScriptEngine = Script;
		}
	} Context{ g_pGameLevel, g_pGameLevel != nullptr ? g_pGameLevel->Services : SLevelServices{}, g_ai_space, g_pScriptEngine };
	CAI_Space* Space = Context.Ai;
	SELFTEST_CHECK(Space != nullptr, "the existing AI space must expose INI bindings");
	CScriptEngine* Script = Space->get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the existing VM must expose INI bindings");
	lua_State* Lua = Script->lua();
	SELFTEST_CHECK(CScriptEngine::EngineFromState(Lua) == Script, "the VM registry must resolve the same INI cache owner");
	struct SLuaIniHandle
	{
		lua_State* State = nullptr;
		int Reference = LUA_NOREF;
		~SLuaIniHandle()
		{
			Reset();
		}
		void Reset()
		{
			if (State != nullptr && Reference != LUA_NOREF)
			{
				luaL_unref(State, LUA_REGISTRYINDEX, Reference);
			}
			State = nullptr;
			Reference = LUA_NOREF;
		}
	};
	auto CallIni = [](lua_State* State, const char* Binding, const char* Path, SLuaIniHandle& Handle) -> CScriptIniFile*
	{
		const int StackTop = lua_gettop(State);
		lua_getglobal(State, Binding);
		Msg("* [selftest] %s binding type=%d", Binding, lua_type(State, -1));
		lua_pushstring(State, Path);
		if (lua_pcall(State, 1, 1, 0) != 0)
		{
			const char* Error = lua_tostring(State, -1);
			Msg("! [selftest] %s call failed: %s", Binding, Error != nullptr ? Error : "<non-string error>");
			lua_settop(State, StackTop);
			return nullptr;
		}
		if (!lua_isuserdata(State, -1))
		{
			Msg("! [selftest] %s returned Lua type %d instead of an INI object", Binding, lua_type(State, -1));
			lua_settop(State, StackTop);
			return nullptr;
		}
		CScriptIniFile* File = luabind::detail::pointer_converter<luabind::detail::Direction::lua_to_cpp>().apply(State, luabind::detail::by_pointer<CScriptIniFile>(), -1);
		if (File == nullptr)
		{
			Msg("! [selftest] %s returned an incompatible native object", Binding);
			lua_settop(State, StackTop);
			return nullptr;
		}
		lua_pushvalue(State, -1);
		Handle.State = State;
		Handle.Reference = luaL_ref(State, LUA_REGISTRYINDEX);
		lua_settop(State, StackTop);
		return File;
	};
	try
	{
		SLuaIniHandle CachedReference;
		CScriptIniFile* CachedNative = CallIni(Lua, "get_cached_ini", "misc\\dialog_manager.ltx", CachedReference);
		SELFTEST_CHECK(CachedNative != nullptr && CachedNative == Script->GetCachedIni("misc\\dialog_manager.ltx"), "native and Lua INI caches must belong to the same VM");
		SLuaIniHandle DirectReference;
		CScriptIniFile* Ini = CallIni(Lua, "ini_file", "misc\\dialog_manager.ltx", DirectReference);
		SELFTEST_CHECK(Ini != nullptr && Ini->line_count("list") != 0, "the INI factory must load actual game data");
		const bool IsCop = EngineExternal().CallOfPripyatMode();
		SLuaIniHandle CachedJobReference;
		CScriptIniFile* CachedJobNative = IsCop ? CallIni(Lua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", CachedJobReference) : nullptr;
		if (IsCop)
		{
			SELFTEST_CHECK(CachedJobNative != nullptr && CachedJobNative->section_exist("logic@zat_b42_controller"), "the cached NPC job must retain its logic section");
			SLuaIniHandle DirectJobReference;
			CScriptIniFile* Job = CallIni(Lua, "ini_file", "scripts\\zaton\\zat_b42_controller.ltx", DirectJobReference);
			SELFTEST_CHECK(Job != nullptr && Job->section_exist("logic@zat_b42_controller"), "the INI factory must load an NPC job through the ordinary VFS path");
		}
		const char* IniName = "system.ltx";
		CScriptIniFile Upgrades(IniName);
		SELFTEST_CHECK(Upgrades.section_count() != 0, "an INI with relative includes must retain a valid path during its complete load");
		SELFTEST_CHECK(Upgrades.fname() != nullptr && strstr(Upgrades.fname(), IniName) != nullptr, "the loaded INI must retain its canonical filename");
		SELFTEST_CHECK(Upgrades.Reload() && Upgrades.section_count() != 0, "reloading must preserve a valid include callback and the loaded sections");
		if (EngineExternal().CallOfPripyatMode())
		{
			string_path JobPath, OtherPath;
			FS.update_path(JobPath, _game_config_, "scripts\\zaton\\zat_b42_controller.ltx");
			FS.update_path(OtherPath, _game_config_, "scripts\\jupiter\\smart\\jup_b25.ltx");
			g_IniReadAhead->Start({ JobPath, OtherPath });
			CInifile JobFile(JobPath, true, true, false);
			SELFTEST_CHECK(JobFile.section_exist("logic@zat_b42_controller"), "read-ahead must preserve the requested NPC job identity");
			CInifile OtherFile(OtherPath, true, true, false);
			SELFTEST_CHECK(OtherFile.section_exist("exclusive"), "a second INI must not inherit the first file's contents");
			g_IniReadAhead->Stop();
			CAI_Space Other;
			if (g_pGameLevel != nullptr)
			{
				g_pGameLevel->Services.AI = nullptr;
				g_pGameLevel->Services.ScriptEngine = nullptr;
			}
			g_ai_space = &Other;
			g_pScriptEngine = nullptr;
			Other.init(true);
			SELFTEST_CHECK(Other.get_script_engine() != Script, "the concurrent INI fixture must own a distinct Lua VM");
			lua_State* OtherLua = Other.get_script_engine()->lua();
			SLuaIniHandle OtherJobReference;
			CScriptIniFile* OtherCachedFile = CallIni(OtherLua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", OtherJobReference);
			SELFTEST_CHECK(OtherCachedFile != nullptr && OtherCachedFile->section_exist("logic@zat_b42_controller"), "the second VM must load the correct NPC job");
			SELFTEST_CHECK(OtherCachedFile != CachedJobNative, "independent Lua VMs must not share mutable INI ownership");
			SELFTEST_CHECK(CachedJobNative->section_exist("logic@zat_b42_controller"), "creating a second VM must retain the primary cached INI");
			CScriptIniFile* Closed = Script->GetCachedIni("scripts\\zaton\\zat_b42_controller.ltx");
			SELFTEST_CHECK(Closed == CachedJobNative && Closed->section_exist("logic@zat_b42_controller"), "the native cache must return an existing INI");
			Closed->close();
			Closed = Script->GetCachedIni("scripts\\zaton\\zat_b42_controller.ltx");
			SELFTEST_CHECK(Closed != nullptr && Closed->section_exist("logic@zat_b42_controller"), "closing a native cached INI must remove only its own cache entry");
			CachedJobReference.Reset();
			CachedJobNative = CallIni(Lua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", CachedJobReference);
			SELFTEST_CHECK(CachedJobNative == Closed, "the reopened primary INI must be shared with its owning Lua VM");
			xr_atomic_bool WorkerFailed = false;
			std::thread Worker([&]
			{
				for (u32 Index = 0; Index < 8; ++Index)
				{
					SLuaIniHandle Reference;
					CScriptIniFile* File = CallIni(OtherLua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", Reference);
					if (File != OtherCachedFile || File->section_exist("logic@zat_b42_controller") == false)
						WorkerFailed = true;
				}
			});
			bool MainValid = true;
			for (u32 Index = 0; Index < 8; ++Index)
			{
				SLuaIniHandle Reference;
				CScriptIniFile* File = CallIni(Lua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", Reference);
				MainValid = MainValid && File == CachedJobNative && File->section_exist("logic@zat_b42_controller");
			}
			Worker.join();
			SELFTEST_CHECK(MainValid && !WorkerFailed.load(), "independent Lua VMs must retain intact cached NPC INI objects");
			OtherJobReference.Reset();
			Other.get_script_engine()->init();
			OtherLua = Other.get_script_engine()->lua();
			SELFTEST_CHECK(CachedJobNative->section_exist("logic@zat_b42_controller"), "reinitializing the second VM must not destroy a primary Lua reference");
			SLuaIniHandle RestartedJobReference;
			CScriptIniFile* RestartedJob = CallIni(OtherLua, "get_cached_ini", "scripts\\zaton\\zat_b42_controller.ltx", RestartedJobReference);
			SELFTEST_CHECK(RestartedJob != nullptr && RestartedJob->section_exist("logic@zat_b42_controller"), "the restarted VM must retain a usable INI binding");
		}
	}
	catch (const std::exception& Error)
	{
		Msg("! [selftest] INI factory call failed: %s", Error.what());
		return false;
	}
	return true;
}

SELFTEST(destroyed_object_logic_storage, true)
{
	struct SContextRestore
	{
		CAI_Space* Ai;
		CScriptEngine* Script;
		~SContextRestore()
		{
			g_ai_space = Ai;
			g_pScriptEngine = Script;
		}
	} Context{ g_ai_space, g_pScriptEngine };
	CAI_Space* Space = Context.Ai;
	SELFTEST_CHECK(Space != nullptr, "the destroyed-object logic check requires an existing AI space");
	CScriptEngine* Script = Space->get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the destroyed-object logic check requires an existing VM");
	Script->process_file_if_exists("xr_logic", true);
	const luabind::object Globals = luabind::get_globals(Script->lua());
	if (Globals["db"].type() != LUA_TTABLE)
		Globals["db"] = luabind::newtable(Script->lua());

	constexpr char fixture[] = R"Lua(
local initialize = xr_logic and xr_logic.initialize_obj or initialize_obj
assert(type(initialize) == "function", "initialize_obj must be loaded")
local previousStorage = db.storage
db.storage = {}
local owner = xr_logic or _G
local previousConfigure = owner.configure_schemes
local configureCalled = false
owner.configure_schemes = function()
	configureCalled = true
	error("a destroyed object must not be configured")
end
local object = { id = function() return 0xBAAD end }
local ok, message = pcall(initialize, object, nil, false, nil, 0)
owner.configure_schemes = previousConfigure
db.storage = previousStorage
assert(ok, message)
assert(not configureCalled, "logic configuration ran after script storage was released")
return true
)Lua";
	lua_State* state = Script->lua();
	const int stack = lua_gettop(state);
	const int loadResult = luaL_loadbuffer(state, fixture, sizeof(fixture) - 1, "@destroyed_object_logic_storage");
	const int callResult = loadResult == 0 ? lua_pcall(state, 0, 1, 0) : loadResult;
	if (callResult != 0)
	{
		Msg("! [selftest] destroyed-object logic check failed: %s", lua_tostring(state, -1));
		lua_settop(state, stack);
		return false;
	}
	const bool result = lua_toboolean(state, -1) != 0;
	lua_settop(state, stack);
	return result;
}

SELFTEST_COP(simulation_target_contract, true)
{
	struct SContextRestore
	{
		CAI_Space* Ai;
		CScriptEngine* Script;
		~SContextRestore()
		{
			g_ai_space = Ai;
			g_pScriptEngine = Script;
		}
	} Context{ g_ai_space, g_pScriptEngine };
	CAI_Space* Space = Context.Ai;
	SELFTEST_CHECK(Space != nullptr, "the simulation target test requires an existing AI space");
	CScriptEngine* Script = Space->get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the simulation target test requires an existing VM");
	Script->process_file_if_exists("simulation_objects", true);
	Script->process_file_if_exists("sim_board", true);

	constexpr char fixture[] = R"Lua(
local function Method()
end
local valid = {
	id = 2,
	target_precondition = Method,
	am_i_reached = Method,
	on_reach_target = Method,
	on_after_reach = Method,
	evaluate_prior = function()
		return 1
	end
}
local invalid = {
	id = 3,
	evaluate_prior = simulation_objects.evaluate_prior
}
assert(simulation_objects.is_valid_squad_target(valid))
assert(not simulation_objects.is_valid_squad_target(invalid))
assert(not simulation_objects.is_valid_squad_target(nil))

local registry = simulation_objects.get_sim_obj_registry()
local previousRegistryObjects = registry.objects
registry.objects = { valid, invalid }
local squad = {
	id = 1,
	target_precondition = Method,
	am_i_reached = Method,
	on_reach_target = Method,
	on_after_reach = Method
}
local board = sim_board.get_sim_board()
assert(board:get_squad_target(squad) == valid)

registry.objects = previousRegistryObjects
local previousAlife = alife
alife = function()
	return {
		object = function()
			return invalid
		end
	}
end
squad.smart_id = 3
assert(board:get_squad_target(squad) == squad)
alife = previousAlife
return true
)Lua";
	lua_State* state = Script->lua();
	const int stack = lua_gettop(state);
	const int loadResult = luaL_loadbuffer(state, fixture, sizeof(fixture) - 1, "@simulation_target_contract");
	const int callResult = loadResult == 0 ? lua_pcall(state, 0, 1, 0) : loadResult;
	if (callResult != 0)
	{
		Msg("! [selftest] simulation target contract failed: %s", lua_tostring(state, -1));
		lua_settop(state, stack);
		return false;
	}
	const bool result = lua_toboolean(state, -1) != 0;
	lua_settop(state, stack);
	SELFTEST_CHECK(result, "invalid ALife targets must be skipped and an invalid smart fallback must return the squad");
	return true;
}

SELFTEST_COP(reach_task_missing_commander, true)
{
	struct SContextRestore
	{
		CAI_Space* Ai;
		CScriptEngine* Script;
		~SContextRestore()
		{
			g_ai_space = Ai;
			g_pScriptEngine = Script;
		}
	} Context{ g_ai_space, g_pScriptEngine };
	CAI_Space* Space = Context.Ai;
	SELFTEST_CHECK(Space != nullptr, "the reach-task test requires an existing AI space");
	CScriptEngine* Script = Space->get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the reach-task test requires an existing VM");
	Script->process_file_if_exists("simulation_objects", true);
	Script->process_file_if_exists("xr_conditions", true);
	Script->process_file_if_exists("xr_reach_task", true);

	constexpr char fixture[] = R"Lua(
local action = xr_reach_task.action_reach_task_location("missing_commander_test", {})
local movement = -1
local npc = {
	position = function()
		return vector():set(0, 0, 0)
	end,
	level_vertex_id = function()
		return 0
	end,
	direction = function()
		return vector():set(0, 0, 0)
	end,
	set_desired_direction = function()
	end,
	set_path_type = function()
	end,
	set_movement_type = function(self, value)
		movement = value
	end,
	set_mental_state = function()
	end
}
action.object = npc
action.target_id = 1
action.squad_id = 2
action.time_to_update = 0
action.l_vid = 0

local patrols = nil
for index = 1, 32 do
	local name, value = debug.getupvalue(action.soldier_execute, index)
	if name == "patrols" then
		patrols = value
		break
	end
end
assert(patrols ~= nil)
local previousPatrol = patrols["1_to_2"]
patrols["1_to_2"] = {
	get_npc_command = function()
		return 0, npc:direction(), "patrol"
	end
}

local previousGetSquad = get_object_squad
get_object_squad = function()
	return {
		assigned_target_id = 3,
		commander_id = function()
			return 99
		end,
		get_script_target = function()
			return nil
		end
	}
end
local previousVertexPosition = level.vertex_position
level.vertex_position = function()
	return vector():set(0, 0, 0)
end
local previousObjectById = level.object_by_id
level.object_by_id = function()
	return nil
end
local manager = xr_reach_task.PatrolManager("missing_commander_test")
manager.commander_id = 99
manager.npc_list[99] = { soldier = 99 }
manager.npc_list[100] = { soldier = 100, dir = vector():set(1, 0, 0), dist = 0 }
npc.id = function()
	return 100
end
local fallbackVertex, fallbackDirection, fallbackState = manager:get_npc_command(npc)
local direction = npc:direction()
assert(fallbackVertex == 0 and fallbackState == "patrol")
assert(fallbackDirection.x == direction.x and fallbackDirection.y == direction.y and fallbackDirection.z == direction.z)
local previousSend = utils.send_to_nearest_accessible_vertex
utils.send_to_nearest_accessible_vertex = function()
	return 0
end
local previousSurge = xr_conditions.surge_started
xr_conditions.surge_started = function()
	return false
end

local registry = simulation_objects.get_sim_obj_registry()
local previousSmart = registry.objects[3]
registry.objects[3] = {
	clsid = function()
		return clsid.smart_terrain
	end
}
action:soldier_execute()
assert(movement == move.stand)
registry.objects[3] = previousSmart
movement = -1
action.time_to_update = 0
action:soldier_execute()
assert(movement == move.stand)

get_object_squad = previousGetSquad
level.vertex_position = previousVertexPosition
level.object_by_id = previousObjectById
utils.send_to_nearest_accessible_vertex = previousSend
xr_conditions.surge_started = previousSurge
patrols["1_to_2"] = previousPatrol
return true
)Lua";
	lua_State* state = Script->lua();
	const int stack = lua_gettop(state);
	const int loadResult = luaL_loadbuffer(state, fixture, sizeof(fixture) - 1, "@reach_task_missing_commander");
	const int callResult = loadResult == 0 ? lua_pcall(state, 0, 1, 0) : loadResult;
	if (callResult != 0)
	{
		Msg("! [selftest] reach-task commander fallback failed: %s", lua_tostring(state, -1));
		lua_settop(state, stack);
		return false;
	}
	const bool result = lua_toboolean(state, -1) != 0;
	lua_settop(state, stack);
	SELFTEST_CHECK(result, "a missing commander must place soldiers on stand without indexing a nil level object");
	return true;
}

SELFTEST(script_engine_ownership, true)
{
	if (g_pGameLevel == nullptr)
	{
		SELFTEST_CHECK(alife() == nullptr, "alife() must not dereference a missing level");
	}
	struct SScriptContextRestore
	{
		IGame_Level* PreviousLevel;
		SLevelServices PreviousServices;
		CAI_Space* PreviousAi;
		CScriptEngine* PreviousScript;
		~SScriptContextRestore()
		{
			if (PreviousLevel != nullptr)
				PreviousLevel->Services = PreviousServices;
			g_ai_space = PreviousAi;
			g_pScriptEngine = PreviousScript;
		}
	} Context{ g_pGameLevel, g_pGameLevel != nullptr ? g_pGameLevel->Services : SLevelServices{}, g_ai_space, g_pScriptEngine };

	const CObjectItemScript* item = dynamic_cast<const CObjectItemScript*>(object_factory().FindItem(TEXT2CLSID("MAIN_MNU")));
	SELFTEST_CHECK(item != nullptr, "main-menu script class is not registered");
	ImUtils::Viewer::EnsureViewerSession();
	if (Context.PreviousLevel != nullptr)
	{
		Context.PreviousLevel->Services.AI = nullptr;
		Context.PreviousLevel->Services.ScriptEngine = nullptr;
	}
	CScriptEngine* secondary = nullptr;
	{
		CAI_Space Secondary;
		g_ai_space = &Secondary;
		g_pScriptEngine = nullptr;
		Secondary.init(true);
		secondary = Secondary.get_script_engine();
		SELFTEST_CHECK(Context.PreviousScript != nullptr, "primary script engine must exist");
		SELFTEST_CHECK(secondary != Context.PreviousScript, "dedicated session reused the primary Lua VM");
		SELFTEST_CHECK(&ai().script_engine() == secondary, "AI space does not use its owned Lua VM");
		SELFTEST_CHECK(item->HasCreators(Context.PreviousScript) && item->HasCreators(secondary), "script creators are not isolated per Lua VM");
		SELFTEST_CHECK(CScriptEngine::EngineFromState(secondary->lua()) == secondary, "a VM must resolve its owning engine independently of the active viewer");
		SELFTEST_CHECK(CScriptEngine::EngineFromState(Context.PreviousScript->lua()) == Context.PreviousScript, "the primary VM must retain its own engine");
		SELFTEST_CHECK(CScriptEngine::EngineFromState(nullptr) == nullptr, "an absent VM must not resolve an engine");
		lua_State* Coroutine = lua_newthread(secondary->lua());
		SELFTEST_CHECK(CScriptEngine::EngineFromState(Coroutine) == secondary, "a coroutine must resolve its owning engine rather than the active viewer");
		lua_pop(secondary->lua(), 1);
		if (Context.PreviousLevel != nullptr)
			Context.PreviousLevel->Services = Context.PreviousServices;
		g_ai_space = &Secondary;
		ImUtils::Viewer::RestoreViewerPrimaryContext();
		SELFTEST_CHECK(g_pScriptEngine == Context.PreviousScript && g_ai_space == Context.PreviousAi, "viewer work must restore the primary script context");
		if (Context.PreviousLevel != nullptr)
		{
			Context.PreviousLevel->Services.AI = nullptr;
			Context.PreviousLevel->Services.ScriptEngine = nullptr;
		}
		g_ai_space = &Secondary;
		g_pScriptEngine = nullptr;
		CScriptStorage::print_error(secondary->lua(), LUA_ERRRUN);
		secondary->script_log(ScriptStorage::eLuaMessageTypeError, "[selftest] secondary VM error routing");
		SELFTEST_CHECK(CScriptEngine::EngineFromState(secondary->lua()) == secondary, "script error reporting must not require a global engine");
		g_pScriptEngine = secondary;
		SELFTEST_CHECK(!ScriptBinding::HasActor(), "a fresh Lua VM must not report an actor binding");
		luabind::functor<void> previousFramework = g_pGamePersistent->ixr_framework_onframe;
		CScriptEngine* previousOwner = g_pGamePersistent->FrameworkScriptEngine;
		{
			const luabind::object globals = luabind::get_globals(secondary->lua());
			globals["db"] = luabind::newtable(secondary->lua());
			const luabind::object db = globals["db"];
			db["actor"] = luabind::newtable(secondary->lua());
			SELFTEST_CHECK(ScriptBinding::HasActor(), "the script actor binding must be visible to script-dependent UI");
			lua_pushnil(secondary->lua());
			const luabind::object nil(secondary->lua());
			nil.set();
			db["actor"] = nil;
			SELFTEST_CHECK(!ScriptBinding::HasActor(), "removing the script actor must make script-dependent UI idle");
			SELFTEST_CHECK(secondary->functor("___ixr_engine_callbacks.on_frame", g_pGamePersistent->ixr_framework_onframe), "secondary framework callback must be available");
		}
		previousFramework.reset();
		g_pGamePersistent->FrameworkScriptEngine = secondary;
		secondary->init();
		SELFTEST_CHECK(!g_pGamePersistent->ixr_framework_onframe.is_valid(), "script reinitialization must release its callback before closing the VM");
		SELFTEST_CHECK(g_pGamePersistent->FrameworkScriptEngine == nullptr, "reinitialization must clear the callback owner");
		if (previousOwner != nullptr)
			previousOwner->functor("___ixr_engine_callbacks.on_frame", g_pGamePersistent->ixr_framework_onframe);
		else
			g_pGamePersistent->ixr_framework_onframe.reset();
		g_pGamePersistent->FrameworkScriptEngine = previousOwner;
	}
	SELFTEST_CHECK(!item->HasCreators(secondary), "secondary Lua VM left a dangling creator");
	SELFTEST_CHECK(g_pScriptEngine == nullptr, "AI space must not retain its destroyed script engine globally");
	SELFTEST_CHECK(item->HasCreators(Context.PreviousScript), "secondary teardown removed the primary creator");
	return true;
}

bool ValidateEngineDoorsForTest();

SELFTEST(vehicle_engine_doors, true)
{
	return ValidateEngineDoorsForTest();
}

SELFTEST(vehicle_bullet_damage, true)
{
	SBullet Shot{};
	SELFTEST_CHECK(Shot.RegisterCarDamage(1) && !Shot.RegisterCarDamage(1), "multiple layers of one car must send one hit");
	SELFTEST_CHECK(Shot.RegisterCarDamage(2) && Shot.RegisterCarDamage(3), "each new vehicle can take damage");
	SELFTEST_CHECK(!Shot.RegisterCarDamage(1) && !Shot.RegisterCarDamage(2), "returning to either car must not deal another hit");
	SBullet Next{};
	SELFTEST_CHECK(Next.RegisterCarDamage(1), "each bullet has independent damage history");
	return true;
}

namespace SelfTestDetail
{
	struct VehicleModelGuard
	{
		IRenderVisual* Visual;
		~VehicleModelGuard()
		{
			if (Visual)
			{
				::Render->model_Delete(Visual);
			}
		}
	};
}

SELFTEST(vehicle_body_wall_effects, true)
{
	constexpr const char* Fixture = "dynamics\\vehicles\\volga\\veh_gaz24_u_01";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_body_wall_effects skipped (Car Pack GAZ-24 unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "wall deformation requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model, "the GAZ-24 must have a skeleton");

	// Probe the R4 field on a 7 cm straight impact, away from the lamps
	// and glass. The central strip is fully supported, including its lip.
	using Grid = IKinematics::BodyDentPatch;
	auto Patch = xr_make_shared<Grid>();
	Patch->Right.set(1.f, 0.f, 0.f);
	Patch->StepX = Patch->StepY = 0.1f;
	for (int I = 0; I < Grid::Count; ++I)
	{
		Patch->Stop[I] = 70;
		Patch->Depth[I] = std::abs(I / Grid::Columns - Grid::Rows / 2) <= 2 ? 255 : 0;
	}
	IKinematics::BodyDent Dent;
	Dent.Patch = Patch;
	Dent.Center.set(0.f, 0.f, 20.f);
	Dent.Radius = 1.f;
	Dent.Offset.set(0.f, 0.f, 0.07f);
	const auto Sample = [&](float Randomness, float Spread, float Bulge, float MaxOffset = 0.2f)
	{
		IKinematics::BodyDentSettings Settings;
		Settings.Randomness = Randomness;
		Settings.Spread = Spread;
		Settings.Bulge = Bulge;
		Settings.MaxOffset = MaxOffset;
		Model->BindBodyDents(Settings, {}, {});
		xr_vector<IKinematics::BodyDentHinge> Hinges;
		xr_vector<IKinematics::BodyDentLight> Points;
		for (int X = -8; X <= 8; ++X)
		{
			Points.push_back({ 0, Fvector(float(X) * 0.1f, 0.f, 20.f), 0.f });
		}
		Points.push_back({ 0, Fvector(0.f, 0.2f, 20.f), 0.f });
		Points.push_back({ 0, Fvector(0.f, -0.2f, 20.f), 0.f });
		Points.push_back({ 0, Fvector(0.6f, 0.f, 20.32f), 0.f });
		for (int I = 0; I <= 10; ++I)
		{
			Points.push_back({ 0, Fvector(0.8f + 0.01f * float(I), 0.f, 20.f), 0.f });
		}
		Model->SetBodyDents({ Dent }, Points, Hinges);
		return Points;
	};
	const auto Smooth = Sample(0.f, 0.f, 0.f);
	const auto Light = Sample(1.f, 0.f, 0.f);
	const auto Strong = Sample(4.f, 0.f, 0.f);
	float Small = 0.f, Large = 0.f;
	for (int I = 0; I < 17; ++I)
	{
		SELFTEST_CHECK(Smooth[I].Shift.similar(Dent.Offset, EPS_L), "zero controls must keep the original smooth wall");
		SELFTEST_CHECK(Strong[I].Shift.z >= 0.0639f, "folds must not let the nose protrude through the wall");
		Small = std::max(Small, Light[I].Shift.z - Smooth[I].Shift.z);
		Large = std::max(Large, Strong[I].Shift.z - Smooth[I].Shift.z);
	}
	SELFTEST_CHECK(Small > 0.001f && Large > 2.f * Small, "randomness must deepen folds even at full pressure");
	const auto Spread = Sample(0.f, 2.f, 0.f);
	SELFTEST_CHECK(Spread[0].Shift.x < -0.01f && Spread[16].Shift.x > 0.01f, "a flat panel must spread along the wall");
	const auto Lip = Sample(0.f, 0.f, 2.f);
	SELFTEST_CHECK(Lip[17].Shift.y > 0.01f && Lip[18].Shift.y < -0.01f && Lip[19].Shift.x > 0.01f,
		"bulge must lift both edges and displace the shoulder behind the face");
	Dent.Seed = 307;
	using Controls = IKinematics::BodyDentSettings;
	const auto NormalFolds = Sample(4.f, 0.f, 0.f);
	const auto TestFolds = Sample(Controls::MaxRandomness, 0.f, 0.f);
	float Extra = 0.f;
	for (size_t I = 0; I < 17; ++I)
	{
		Extra = std::max(Extra, TestFolds[I].Shift.z - NormalFolds[I].Shift.z);
	}
	SELFTEST_CHECK(Extra > 0.001f, "the extended range must exaggerate inward creases");
	const auto Limited = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge, 0.05f);
	const auto Repeated = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge, 0.05f);
	for (size_t I = 0; I < Limited.size(); ++I)
	{
		SELFTEST_CHECK(_valid(Limited[I].Shift) && Limited[I].Shift.magnitude() <= 0.0501f &&
			Limited[I].Shift.similar(Repeated[I].Shift, EPS_S), "the same seed must reproduce a capped deformation");
	}
	// A fully compressed node on a narrow post has no lateral wall effect.
	auto Post = xr_make_shared<Grid>(*Patch);
	std::fill_n(Post->Stop, Grid::Count, u16(0));
	std::fill_n(Post->Depth, Grid::Count, u8(0));
	Post->Depth[Grid::Count / 2] = 255;
	Dent.Patch = Post;
	const auto Narrow = Sample(4.f, 2.f, 2.f);
	SELFTEST_CHECK(Narrow[8].Shift.similar(Dent.Offset, EPS_L) && fis_zero(Narrow[5].Shift.square_magnitude()) &&
		fis_zero(Narrow[11].Shift.square_magnitude()), "a post strike must stay local with maximum effects");

	// Separated contacts used to push a vertex at x=0.87 past x=0.90.
	// Keep the anchor fixed and let the rim fold even when axial depth is zero.
	auto Pair = xr_make_shared<Grid>();
	Pair->Right = Post->Right;
	Pair->StepX = Pair->StepY = 0.1f;
	Pair->Depth[Grid::Count / 2 - 8] = Pair->Depth[Grid::Count / 2 + 8] = 255;
	Dent.Patch = Pair;
	Dent.Offset.z = 0.2f;
	const auto Flat = Sample(0.f, 0.f, 0.f);
	const auto Ripple = Sample(Controls::MaxRandomness, 0.f, 0.f);
	const auto Distorted = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge);
	float Last = -flt_max;
	float Relief = 0.f;
	for (size_t I = 20; I < Distorted.size(); ++I)
	{
		const auto& Point = Distorted[I];
		const float X = Point.Center.x + Point.Shift.x;
		SELFTEST_CHECK(_valid(Point.Shift) && Point.Shift.magnitude() <= 0.2001f && X > Last,
			"the outer edge must stay ordered under extreme lateral flow");
		Last = X;
		Relief = std::max(Relief, std::abs(Ripple[I].Shift.z - Flat[I].Shift.z));
	}
	SELFTEST_CHECK(Relief > 0.001f && Ripple[20].Shift.similar(Dent.Offset, EPS_L) &&
		Distorted.back().Shift.square_magnitude() < EPS_S, "a local strike must crease between the anchor and the untouched edge");
	return true;
}

SELFTEST(vehicle_window_aim, true)
{
	constexpr const char* Fixture = "dynamics\\vehicles\\uaz\\veh_uaz_van_u_01";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_window_aim skipped (Car Pack UAZ van unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "vehicle aiming requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model && Model->BindBulletMesh(), "the UAZ must supply bullet geometry");
	Model->CalculateBones_Invalidate();
	CarBulletGlass Glass;
	Glass.Bind(*Model, 0.5f);

	const Fvector Camera(-2.35f, 1.65f, -0.02f);
	const Fvector Forward(1.f, 0.f, 0.f);
	const Fvector Close(-1.25f, 1.65f, -0.02f);
	constexpr float TargetRange = 25.f;
	const auto Aim = [&](const Fvector& Start, float Range)
	{
		return CWeaponAimQuery::LimitByMesh(*Model, Fidentity, Start, Forward, Range);
	};
	SkeletonBulletHit Hit;
	const auto BreakPane = [&]()
	{
		return Model->TraceBullet(Fidentity, Camera, Forward, TargetRange, u32(-1), false, Hit) &&
			Hit.Glass && Glass.Hit(*Model, Hit.Pane, 0.5f);
	};
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 1.41f) < 0.02f, "near glass must set the aim range");
	SELFTEST_CHECK(Aim(Close, 0.6f) < 0.32f && BreakPane(), "intact glass must obstruct a close muzzle");
	SELFTEST_CHECK(Aim(Close, 0.6f) == 0.6f, "the muzzle must fit through the open near window");
	SELFTEST_CHECK(Aim(Fvector(-1.25f, 1.3f, -0.02f), 0.6f) < 0.3f, "metal below the window must still obstruct the muzzle");
	SELFTEST_CHECK(Aim(Camera, 2.5f) == 2.5f, "a closer target must win over the far pane");
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 3.29f) < 0.02f && BreakPane(), "the far pane must still obstruct the aim ray");
	const float Through = Aim(Camera, TargetRange);
	SELFTEST_CHECK(Through == TargetRange, "two open windows must preserve the target behind the van");

	// The lowered muzzle used to converge on the invisible cabin box.
	// At this distance that line strikes the trim above the opposite window.
	const Fvector Muzzle(-1.83f, 1.525f, -0.08f);
	const auto HitsVan = [&](float Range)
	{
		Fvector Target, Direction;
		Target.mad(Camera, Forward, Range);
		Direction.sub(Target, Muzzle).normalize_safe();
		return Model->TraceBullet(Fidentity, Muzzle, Direction, TargetRange, u32(-1), false, Hit);
	};
	SELFTEST_CHECK(HitsVan(1.332f) && !Hit.Glass && Hit.Point.y > 1.9f, "the old box range must reproduce the roof hit");
	SELFTEST_CHECK(!HitsVan(Through), "aiming behind the van must clear both windows from the muzzle");
	Glass.Repair(*Model);
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 1.41f) < 0.02f, "repair must restore the near pane");
	return true;
}

bool ValidateBodyWallSeriesForTest(IKinematics& Model);

SELFTEST(vehicle_bullet_collision, true)
{
	// Two opposite side windows. Each pane in this Car Pack fixture has
	// coincident front and back faces and shares a metal door bone.
	constexpr const char* Fixture = "dynamics\\vehicles\\gaz66\\veh_gaz66_u_02";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_bullet_collision skipped (Car Pack GAZ-66 unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "vehicle bullet test requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model, "the GAZ-66 must have a skeleton");
	SELFTEST_CHECK(Model->BindBulletMesh(), "the active renderer must supply vehicle bullet geometry");
	Model->CalculateBones_Invalidate();

	const Fvector Start(-3.f, 2.15f, 1.8f);
	const Fvector Direction(1.f, 0.f, 0.f);
	const auto Trace = [&](const Fvector& Origin, float Range, SkeletonBulletHit& Hit)
	{
		return Model->TraceBullet(Fidentity, Origin, Direction, Range, u32(-1), false, Hit);
	};
	SkeletonBulletHit First, Second, Other;
	SELFTEST_CHECK(!Trace(Start, 1.f, Other), "a short ray must not reach the door");
	SELFTEST_CHECK(!Trace(Fvector(-3.f, 2.7f, 1.85f), 6.f, Other), "a ray above the cab must miss");
	SELFTEST_CHECK(Trace(Start, 6.f, First) && First.Glass && First.Pane != u32(-1), "the first pane must override the door material");
	Fvector PaneSize;
	SELFTEST_CHECK(Model->GetGlassPaneSize(First.Pane, PaneSize) && PaneSize.y > 0.f && PaneSize.z > PaneSize.x, "side glass must supply the emitter span");
	SELFTEST_CHECK(!Model->GetGlassPaneSize(u32(-1), PaneSize), "invalid glass cannot supply an emitter");
	Fvector PaneCenter;
	u16 PaneBone = BI_NONE;
	SELFTEST_CHECK(Model->GetGlassPaneCenter(First.Pane, PaneCenter, PaneBone) && PaneBone < Model->LL_BoneCount() && std::abs(PaneCenter.x) > 0.5f,
		"side glass must supply its bind-space center and mount");
	SELFTEST_CHECK(!Model->GetGlassPaneCenter(u32(-1), PaneCenter, PaneBone), "invalid glass cannot supply an emitter center");
	SELFTEST_CHECK(std::abs(First.Distance - 1.9013f) < 0.02f && First.Normal.dotproduct(Direction) < -0.9f, "near glass position and normal");
	SELFTEST_CHECK(Model->TraceBullet(Fidentity, First.Point, Direction, 4.f, First.Pane, true, Second) &&
		Second.Glass && Second.Pane != First.Pane && Second.Distance > 2.f, "the same pane must not block twice");
	SELFTEST_CHECK(Trace(Fvector(-3.f, 1.54f, 1.85f), 6.f, Other) && !Other.Glass, "the lower door must retain its bone material");

	// Run before binding collision dents. A stand-alone glass mask must
	// become visible to the next trace in the same frame, without a draw.
	CarBulletGlass Glass;
	Glass.Bind(*Model, 0.f);
	SELFTEST_CHECK(!Glass.Hit(*Model, First.Pane, 1.f) && !Glass.Damaged(), "zero durability disables bullet breakage");
	Glass.Bind(*Model, 0.5f);
	SELFTEST_CHECK(!Glass.Hit(*Model, u32(-1), 1.f) && !Glass.Hit(*Model, First.Pane, 0.f) && !Glass.Damaged(), "invalid hits must not consume durability");
	SELFTEST_CHECK(!Glass.Hit(*Model, First.Pane, 0.25f) && Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "a partial hit must leave the pane in the trace");
	SELFTEST_CHECK(Glass.Hit(*Model, First.Pane, 0.25f) && !Glass.Hit(*Model, First.Pane, 1.f), "the threshold must fire exactly once");
	Fvector BrokenCenter;
	u16 BrokenBone = BI_NONE;
	SELFTEST_CHECK(Model->GetGlassPaneCenter(First.Pane, BrokenCenter, BrokenBone) && BrokenCenter.similar(PaneCenter) && BrokenBone == PaneBone,
		"hiding a broken pane must preserve its emitter center and mount");
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane && !Glass.Hit(*Model, Second.Pane, 0.25f), "the opposite pane has independent durability");

	NET_Packet Packet;
	Glass.Save(Packet);
	const size_t Size = Packet.B.data.size();
	SELFTEST_CHECK(Size > 0, "glass damage must be saved without dents");
	Packet.w_u32(0x12345678);
	Packet.w_u32(0x87654321);
	Packet.w_u32(0x12345678);
	Glass.Repair(*Model);
	SELFTEST_CHECK(!Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "repair restores glass on an undented car");
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	Glass.Load(Reader);
	SELFTEST_CHECK(Reader.tell() == intptr_t(Size), "the glass tail must stop before the script binder");
	Glass.Bind(*Model, 0.5f);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "a broken pane must survive save/load");
	SELFTEST_CHECK(Glass.Hit(*Model, Second.Pane, 0.25f) && !Trace(Start, 6.f, Other), "the second pane must retain partial damage across save/load");
	Glass.Repair(*Model);
	CarBulletGlass Legacy;
	Legacy.Load(Reader);
	SELFTEST_CHECK(Reader.tell() == intptr_t(Size) && !Legacy.Damaged(), "a legacy binder must remain untouched");
	IReader Truncated(Packet.B.data.data(), Size - 1);
	Legacy.Load(Truncated);
	SELFTEST_CHECK(Truncated.tell() == 0, "a truncated glass tail must be rejected");
	Packet.B.data.data()[sizeof(u32)] ^= 1;
	IReader DifferentLayout(Packet.B.data.data(), Size);
	Legacy.Load(DifferentLayout);
	Legacy.Bind(*Model, 0.5f);
	SELFTEST_CHECK(!Legacy.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "a different pane layout must discard stale damage");

	IKinematics::BodyDentSettings Settings;
	Settings.GlassLimit = 0.04f;
	Model->BindBodyDents(Settings, {}, {});
	SELFTEST_CHECK(ValidateBodyWallSeriesForTest(*Model), "alternating corner impacts must press both bumpers without widening post strikes");
	Glass.Bind(*Model, 0.5f);
	xr_vector<IKinematics::BodyDentLight> Lights;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	IKinematics::BodyDent Dent;
	Dent.Center = First.Point;
	Dent.Offset.set(0.1f, 0.f, 0.f);
	Dent.Radius = 1.f;
	// Offset the footprint origin beyond the old spherical bullet update
	// region. The whole near pane must move and its hit distance must follow.
	{
		auto Grid = xr_make_shared<IKinematics::BodyDentPatch>();
		Grid->Right.set(0.f, 0.f, 1.f);
		Grid->StepX = 0.32f;
		Grid->StepY = 0.2f;
		std::fill_n(Grid->Depth, Grid->Count, u8(255));
		auto Flat = Dent;
		Flat.Center.z -= 1.5f;
		Flat.Patch = Grid;
		Flat.Offset.set(0.025f, 0.f, 0.f);
		IKinematics::BodyDentProfile Before, After;
		SELFTEST_CHECK(Model->GetBodyDentProfile(Flat, *Grid, {}, Before) &&
			Model->GetBodyDentProfile(Flat, *Grid, { Flat }, After), "a wall must sample deformable vertices");
		bool Moved = false;
		for (int I = 0; I < Grid->Count; ++I)
		{
			Moved |= Before.Current[I] != flt_max && After.Current[I] != flt_max && After.Current[I] > Before.Current[I] + 0.01f;
		}
		SELFTEST_CHECK(Moved, "the next stroke must observe the damaged contour");
		SELFTEST_CHECK(Model->SetBodyDents({ Flat }, Lights, Hinges).empty(), "a shallow wall dent must leave the glass intact");
		SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Distance > First.Distance + 0.01f,
			"bullet refit must cover the far end of a broad dent");
		Flat.Offset = Dent.Offset;
		SELFTEST_CHECK(!Model->SetBodyDents({ Flat }, Lights, Hinges).empty() && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane,
			"the area dent must crush the near pane only");
		SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges).empty() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane,
			"repair must silently restore the original surface");
	}
	IKinematics::BodyDent Opposite = Dent;
	Opposite.Center = Second.Point;
	Opposite.Offset.invert();
	const auto Breaks = Model->SetBodyDents({ Dent, Opposite }, Lights, Hinges);
	const auto BreakCount = [&](u32 Pane)
	{
		return std::count_if(Breaks.begin(), Breaks.end(), [Pane](const auto& Break)
		{
			return Break.Pane == Pane && Break.DisplacementSquared > 0.f;
		});
	};
	SELFTEST_CHECK(BreakCount(First.Pane) == 1 && BreakCount(Second.Pane) == 1, "one shard burst per newly crushed pane, including double-sided glass");
	SELFTEST_CHECK(Model->SetBodyDents({ Dent, Opposite }, Lights, Hinges).empty(), "persistent dents must not replay break effects");
	SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges).empty(), "repair must be silent");
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Glass && Other.Pane == Second.Pane, "a broken near window must not hide the opposite pane");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Point.similar(First.Point, EPS_L), "repair must restore the near window without a draw");
	SELFTEST_CHECK(Glass.Hit(*Model, First.Pane, 1.f), "one powerful hit can break a pane");
	const auto AfterShot = Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(std::none_of(AfterShot.begin(), AfterShot.end(), [&](const auto& Break)
	{
		return Break.Pane == First.Pane;
	}), "a bullet-broken pane must not emit shards again when crushed");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "removing a dent must preserve bullet damage");
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	Glass.Repair(*Model);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "repairing bullet damage must preserve collision damage");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "clearing both causes must restore the original pane");

	// Evicting a dent does not repair glass. Save both causes, then
	// restore them before the first render pass and repair independently.
	Glass.Bind(*Model, 0.5f, true);
	Model->SetBodyDents({ Dent }, Lights, Hinges, &Glass.CrushedPanes());
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "evicted dents must not restore crushed glass");
	NET_Packet CrushedOnly;
	Glass.Save(CrushedOnly);
	SELFTEST_CHECK(!Glass.Hit(*Model, Second.Pane, 0.25f), "partial shot damage on opposite pane");
	NET_Packet Both;
	Glass.Save(Both);
	const size_t BothSize = Both.B.data.size();
	Both.w_u32(0x12345678);
	Glass.Reset();
	Model->SetBodyDents({}, Lights, Hinges);
	IReader Combined(Both.B.data.data(), Both.B.data.size());
	Glass.Load(Combined);
	Glass.Bind(*Model, 0.5f, true);
	SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes()).empty(), "loading crushed panes must not replay break effects");
	SELFTEST_CHECK(Combined.tell() == intptr_t(BothSize) && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "restore crushed pane without consuming binder data");
	SELFTEST_CHECK(Glass.Hit(*Model, Second.Pane, 0.25f) && !Trace(Start, 6.f, Other), "mixed save must keep opposite pane durability");
	Glass.CrushedPanes().clear();
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "body repair must restore the crushed pane");
	Glass.Repair(*Model);
	IReader Only(CrushedOnly.B.data.data(), CrushedOnly.B.data.size());
	Glass.Load(Only);
	Glass.Bind(*Model, 0.f, true);
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane && !Glass.Hit(*Model, Second.Pane, 1.f), "collision damage persists with bullet breakage disabled");
	Glass.CrushedPanes().clear();
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	IReader ShortGlass(Both.B.data.data(), BothSize - 1);
	Glass.Load(ShortGlass);
	SELFTEST_CHECK(ShortGlass.tell() == 0 && !Glass.Damaged(), "a truncated mixed glass record must be rejected");

	// Refit the near pane, then move the dent to the opposite door.
	// Old leaf bounds and vertices must revert without a pose change.
	Dent.Offset.set(0.03f, 0.f, 0.f);
	Dent.Radius = 1.5f;
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Distance > First.Distance + 0.005f, "a dented pane moves with the refitted mesh");
	Dent.Center = Second.Point;
	Dent.Offset.invert();
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Point.similar(First.Point, EPS_L), "moving a dent must restore the previous region");
	Model->SetBodyDents({}, Lights, Hinges);
	return true;
}

bool ValidateBodyImpactSurfacesForTest();

SELFTEST(vehicle_body_impact_surfaces, true)
{
	return ValidateBodyImpactSurfacesForTest();
}

SELFTEST(script_binder_self_owner, true)
{
	struct SScriptContextRestore
	{
		IGame_Level* PreviousLevel;
		SLevelServices PreviousServices;
		CAI_Space* PreviousAi;
		CScriptEngine* PreviousScript;
		~SScriptContextRestore()
		{
			if (PreviousLevel != nullptr)
				PreviousLevel->Services = PreviousServices;
			g_ai_space = PreviousAi;
			g_pScriptEngine = PreviousScript;
		}
	} Context{ g_pGameLevel, g_pGameLevel != nullptr ? g_pGameLevel->Services : SLevelServices{}, g_ai_space, g_pScriptEngine };

	ImUtils::Viewer::EnsureViewerSession();
	if (Context.PreviousLevel != nullptr)
	{
		Context.PreviousLevel->Services.AI = nullptr;
		Context.PreviousLevel->Services.ScriptEngine = nullptr;
	}
	CScriptEngine* OwnerScript = Context.PreviousScript;
	SELFTEST_CHECK(OwnerScript != nullptr, "the fixture requires the existing primary Lua VM");
	if (Context.PreviousLevel != nullptr && Context.PreviousLevel->CurrentViewEntity() != nullptr)
	{
		CGameObject* Existing = Context.PreviousLevel->CurrentViewEntity()->cast_game_object();
		SELFTEST_CHECK(Existing != nullptr && Existing->lua_game_object()->FindObject() == Existing, "the real actor must resolve by ID in its own level");
		SELFTEST_CHECK(Existing->lua_game_object()->ID() == Existing->ID(), "the script identity must match the real actor ID");
	}

	CAI_Space Other;
	g_ai_space = &Other;
	g_pScriptEngine = nullptr;
	Other.init(true);
	CScriptEngine* OtherScript = Other.get_script_engine();
	SELFTEST_CHECK(OtherScript != nullptr && OtherScript != OwnerScript, "the fixture requires two independent Lua VMs");
	if (Context.PreviousLevel != nullptr)
	{
		Context.PreviousLevel->Services.AI = &Other;
		Context.PreviousLevel->Services.ScriptEngine = OtherScript;
	}
	SELFTEST_CHECK(g_pScriptEngine == OtherScript, "the other VM must be active while the owner creates its binder");

	class CBinderGameObjectProbe final : public CGameObject
	{
	public:
		CBinderGameObjectProbe()
		{
			m_spawned = true;
			cName_set("selftest_inventory_box");
			cNameSect_set("inventory_box");
		}
	};
	struct SBinderCleanup
	{
		xr_unique_ptr<CBinderGameObjectProbe>& Object;
		~SBinderCleanup()
		{
			if (Object == nullptr)
				return;
			xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
			Object->setDestroy(true);
			IGame_Level* Owner = Object->OwnerLevel;
			(void)Object.release();
			if (Owner != nullptr)
			{
				Owner->Objects.Update(true);
			}
		}
	};
	auto ObjectOwner = xr_make_unique<CBinderGameObjectProbe>();
	CBinderGameObjectProbe& Object = *ObjectOwner;
	SBinderCleanup Cleanup{ ObjectOwner };
	SELFTEST_CHECK(Context.PreviousLevel != nullptr && Context.PreviousLevel->Objects.net_Find(0xBAAD) == nullptr, "the stale-object fixture needs an unused object ID");
	Object.OwnerLevel = Context.PreviousLevel;
	Object.setID(0xBAAD);
	SELFTEST_CHECK(Object.OwnerLevel->Objects.RegisterExternal(Object), "the fixture must be registered in its owning object list");
	Object.OwnerLevel->Objects.net_Register(&Object);
	SELFTEST_CHECK(Object.lua_game_object()->FindObject() == &Object, "a live script wrapper must resolve through its owning level registry");

	constexpr char Fixture[] = R"Lua(
class "__selftest_binder" (object_binder)
function __selftest_binder:__init(obj) super(obj) end
function __selftest_binder:update(delta) self.updated = delta end
function __selftest_bind_owner(obj) obj:bind_object(__selftest_binder(obj)) end
)Lua";
	const int LoadResult = luaL_loadbuffer(OwnerScript->lua(), Fixture, sizeof(Fixture) - 1, "@script_binder_self_owner");
	const int CallResult = LoadResult == 0 ? lua_pcall(OwnerScript->lua(), 0, 0, 0) : LoadResult;
	if (CallResult != 0)
	{
		const char* Error = lua_tostring(OwnerScript->lua(), -1);
		Msg("! [selftest] script binder fixture failed: %s", Error != nullptr ? Error : "<non-string Lua error>");
	}
	SELFTEST_CHECK(CallResult == 0, "the real object_binder fixture must compile and initialize");
	luabind::call_function<void>(OwnerScript->lua(), "__selftest_bind_owner", Object.lua_game_object());

	auto* Wrapper = dynamic_cast<CScriptBinderObjectWrapper*>(Object.object());
	SELFTEST_CHECK(Wrapper != nullptr, "the stock bind_object path must create a native wrapper");
	SELFTEST_CHECK(Wrapper->m_object == Object.lua_game_object(), "the native binder must refer to its owning game object");
	auto& Self = luabind::detail::wrap_access::ref(*Wrapper);
	SELFTEST_CHECK(Self.state() == OwnerScript->lua(), "the wrapper must retain its own VM rather than the active VM");
	SELFTEST_CHECK(Self.m_strong_ref.is_valid(), "adopt must retain Lua self until native net_Destroy");
	OwnerScript->collect_all_garbage();
	const int StackTop = lua_gettop(OwnerScript->lua());
	Self.get(OwnerScript->lua());
	const bool Alive = !lua_isnil(OwnerScript->lua(), -1) && lua_type(OwnerScript->lua(), -1) == LUA_TUSERDATA;
	Self.m_strong_ref.get(OwnerScript->lua());
	const bool SameObject = Alive && lua_rawequal(OwnerScript->lua(), -1, -2);
	lua_settop(OwnerScript->lua(), StackTop);
	SELFTEST_CHECK(Alive, "Lua self must survive full GC while its native wrapper is alive");
	SELFTEST_CHECK(SameObject, "weak and strong references must resolve the same binder in the owning VM");
	Wrapper->shedule_Update(1);
	Self.get(OwnerScript->lua());
	lua_getfield(OwnerScript->lua(), -1, "updated");
	const bool CallbackExecuted = lua_tonumber(OwnerScript->lua(), -1) == 1;
	lua_settop(OwnerScript->lua(), StackTop);
	SELFTEST_CHECK(CallbackExecuted, "the retained binder must execute its real Lua update callback");
	CScriptGameObject* LuaObject = Object.lua_game_object();
	Object.OwnerLevel->Objects.net_Unregister(&Object);
	SELFTEST_CHECK(LuaObject->FindObject() == nullptr, "an unregistered object must not be dereferenced through its stale wrapper");
	SELFTEST_CHECK(LuaObject->GetAttitude(LuaObject) == 0, "a destroyed target must degrade to neutral attitude");
	SELFTEST_CHECK(LuaObject->object().cast_entity() == nullptr, "a detached wrapper must provide a harmless empty native object");
	SELFTEST_CHECK(!LuaObject->Alive(), "a detached object must not report itself alive");
	SELFTEST_CHECK(xr_strcmp(LuaObject->Name(), "<destroyed>") == 0 && LuaObject->ID() == 0xBAAD, "identity access must remain safe during teardown");
	return true;
}

bool ValidateBodyDentsForTest();

SELFTEST(vehicle_body_dents, true)
{
	return ValidateBodyDentsForTest();
}

bool ValidateCarBatteryForTest();

SELFTEST(vehicle_battery, true)
{
	return ValidateCarBatteryForTest();
}

bool ValidateCarParticlesForTest();

SELFTEST(vehicle_particle_fallbacks, true)
{
	return ValidateCarParticlesForTest();
}

bool ValidateTrackDriveForTest();

SELFTEST(physics_track_drive, true)
{
	return ValidateTrackDriveForTest();
}

bool ValidateTrackSteeringForTest();

SELFTEST(physics_track_steering, true)
{
	return ValidateTrackSteeringForTest();
}

SELFTEST(vehicle_visual_interpolation, false)
{
	CarSteeringHistory History;
	SELFTEST_CHECK(History.Evaluate(0.5f) == 0.f, "an unsampled visual starts neutral");
	History.Reset(-0.5f, 10, 0.02f);
	History.Push(0.5f, 11, 0.02f);
	for (const float Factor : {0.f, 0.1f, 0.25f, 0.5f, 0.75f, 1.f})
	{
		const float Expected = Factor - 0.5f;
		SELFTEST_CHECK(fsimilar(History.Evaluate(Factor), Expected), "steering must interpolate on frames without a physics step");
		SELFTEST_CHECK(fsimilar(History.Evaluate(Factor), Expected), "repeated visual reads must not advance steering");
	}
	SELFTEST_CHECK(History.Evaluate(-1.f) == -0.5f && History.Evaluate(2.f) == 0.5f, "interpolation must not extrapolate");
	History.Push(0.75f, 11, 0.02f);
	SELFTEST_CHECK(History.Evaluate(0.f) == -0.5f && History.Evaluate(1.f) == 0.75f, "resampling one physics step must preserve the previous sample");
	History.Push(0.25f, 12, 0.02f);
	History.Push(-0.25f, 13, 0.02f);
	SELFTEST_CHECK(fsimilar(History.Evaluate(0.5f), 0.f), "multiple physics steps must retain only the last interval");
	History.Push(-0.4f, 20, 0.02f);
	SELFTEST_CHECK(History.Evaluate(0.f) == -0.4f && History.Evaluate(1.f) == -0.4f, "a sampling gap must not blend stale poses");
	History.Push(0.4f, 21, 0.01f);
	SELFTEST_CHECK(History.Evaluate(0.f) == 0.4f, "changing physics frequency must reset the sampling interval");
	History.Reset(0.1f, 21, 0.01f);
	SELFTEST_CHECK(History.Evaluate(0.f) == 0.1f && History.Evaluate(1.f) == 0.1f, "load and teleport must snap both samples");
	for (const int Fps : {30, 60, 144, 240})
	{
		float Value = 0.f;
		for (int Frame = 0; Frame < Fps; ++Frame)
		{
			Value = CarVisualInterpolation::Approach(Value, 1.f, 6.f, 1.f / float(Fps));
		}
		SELFTEST_CHECK(fsimilar(Value, CarVisualInterpolation::Approach(0.f, 1.f, 6.f, 1.f), EPS_L), "gauge damping must not depend on render frequency");
	}
	SELFTEST_CHECK(CarVisualInterpolation::Approach(0.3f, 1.f, 15.f, 0.f) == 0.3f, "a paused gauge must not move");
	SELFTEST_CHECK(CarVisualInterpolation::Approach(0.f, 1.f, 15.f, 2.f) <= 1.f, "a long frame must not overshoot");
	return true;
}

bool ValidateCarDashboardForTest();

SELFTEST(vehicle_dashboard_visual_update, false)
{
	return ValidateCarDashboardForTest();
}

#ifndef IXRAY_PHYSICS_BOX3D
bool ValidateWheelContactForTest();

SELFTEST(physics_wheel_contact, true)
{
	return ValidateWheelContactForTest();
}

SELFTEST(physics_lcp, true)
{
	return ValidateLCPForTest();
}

SELFTEST(physics_vehicle_solver, true)
{
	return ValidateVehicleIntegrationForTest();
}

SELFTEST(physics_island_teardown, true)
{
	return ValidateIslandTeardownForTest();
}

#if defined(IXR_WINDOWS)
SELFTEST(thread_stack_listener_lifecycle, true)
{
	return ValidateThreadStackListenerForTest();
}
#endif

SELFTEST(physics_suspension_bump_limit, true)
{
	return ValidateSuspensionBumpLimitForTest();
}

SELFTEST(physics_flat_contacts, true)
{
	return ValidateFlatContactsForTest();
}

SELFTEST(physics_contact_history, true)
{
	return ValidateContactHistoryForTest();
}

SELFTEST(physics_recovery_energy, true)
{
	return ValidateRecoveryEnergyForTest();
}

SELFTEST(physics_friction_direction, true)
{
	return ValidateFrictionDirectionForTest();
}

#include "../Vehicles/Car/Tests/CarPartSaveTests.inl"

SELFTEST(physics_group_lifetime, true)
{
	return ValidateCollisionGroupsForTest();
}
#endif

SELFTEST(sound_geometry_validation, true)
{
	xr_unique_ptr<CDB::MODEL> model = SelfTestDetail::CreateSoundGeometryModel();
	SELFTEST_CHECK(model != nullptr, "valid two-sided SOM polygon must load");
	SELFTEST_CHECK(model->get_tris().size() == 4, "two distinct two-sided SOM polygons must produce four triangles");

	u8 invalidVersion[] = { 1, 0, 0, 0 };
	IReader invalidReader(invalidVersion, sizeof(invalidVersion));
	SELFTEST_CHECK(Sound->create_geometry_som(&invalidReader) == nullptr, "unsupported SOM version must be rejected without an assertion");
	u8 truncatedHeader[] = { 0, 0, 0, 0, 4, 0, 0 };
	IReader truncatedReader(truncatedHeader, sizeof(truncatedHeader));
	SELFTEST_CHECK(Sound->create_geometry_som(&truncatedReader) == nullptr, "truncated chunk header must be rejected without an assertion");
	u8 invalidSize[] = { 0, 0, 0, 0, 100, 0, 0, 0 };
	IReader invalidSizeReader(invalidSize, sizeof(invalidSize));
	SELFTEST_CHECK(Sound->create_geometry_som(&invalidSizeReader) == nullptr, "out-of-bounds chunk size must be rejected without an assertion");
	SoundZoneVector zones;
	SELFTEST_CHECK(Sound->create_geometry_env(nullptr, zones) == nullptr, "missing sound environment data must degrade safely");
	return true;
}

SELFTEST(sound_geometry_concurrent_replacement, true)
{
	CDB::MODEL* Previous = Sound->swap_geometry_som(nullptr);
	xr_task_group Queries{ ETaskPriority::Background };
	xr_atomic_bool Finished = false;
	xr_atomic_bool Valid = true;
	Queries.run([&]()
	{
		const Fvector Listener = { 0.f, 2.f, 0.f };
		const Fvector Emitter = { 0.f, 2.f, 4.f };
		for (u32 Iteration = 0; Iteration < 200000 && !Finished.load(); ++Iteration)
		{
			const float Occlusion = Sound->get_occlusion_to(Listener, Emitter);
			if (!_valid(Occlusion) || Occlusion < 0.f || Occlusion > 1.f)
				Valid.store(false);
		}
	});
	for (u32 Iteration = 0; Iteration < 64; ++Iteration)
	{
		CDB::MODEL* Model = SelfTestDetail::CreateSoundGeometryModel().release();
		if (Model == nullptr)
		{
			Valid.store(false);
			break;
		}
		if (Sound->swap_geometry_som(Model) != nullptr)
			Valid.store(false);
		CDB::MODEL* Detached = Sound->swap_geometry_som(nullptr);
		if (Detached != Model)
			Valid.store(false);
		xr_delete(Detached);
	}
	Finished.store(true);
	Queries.wait();
	CDB::MODEL* Pending = Sound->swap_geometry_som(Previous);
	SELFTEST_CHECK(Pending == nullptr, "the concurrent test must detach every temporary model before restoration");
	SELFTEST_CHECK(Valid.load(), "geometry replacement must preserve valid occlusion queries during concurrent unload and deletion");
	return true;
}

SELFTEST(sound_pending_emitter_lifetime, true)
{
	const char* SoundName = pSettings->read_if_exists<str_c>("wpn_ak74", "snd_shoot", "weapons\\n_ak74_shot");
	SELFTEST_CHECK(SoundName != nullptr, "the active game must provide a weapon sound name");
	string_path path;
	SELFTEST_CHECK(FS.exist(path, _game_sounds_, SoundName, ".ogg"), "the lifetime test requires the configured stock weapon sound");
	ref_sound sound;
	CObject emitter;
	if (Core.ParamsData.test(ECoreParams::autotest) || Core.ParamsData.test(ECoreParams::nosound))
	{
		sound.create(SoundName, st_Effect, sg_SourceType);
		SELFTEST_CHECK(sound._p == nullptr, "disabled audio must not allocate sound data");
		sound.play(&emitter, sm_2D, 0.f);
		SELFTEST_CHECK(sound.slot() == 0, "disabled audio must not allocate a playback slot");
		return true;
	}
	sound.create(SoundName, st_Effect, sg_SourceType);
	SELFTEST_CHECK(sound._p != nullptr, "the stock sound must be created");
	sound.play(&emitter, sm_2D, 0.f);
	const u32 cancelledSlot = sound.slot();
	SELFTEST_CHECK(cancelledSlot != 0, "the test must allocate a playback slot");
	CObject* removed = &emitter;
	XRay::Sound::Mixer::DereferenceObjects(&removed, 1);
	XRay::Sound::Mixer::Destroy(cancelledSlot);
	XRay::Sound::Mixer::Update(nullptr, 1.f, 1.f, 1.f, Fvector().set(0.f, 0.f, 0.f),
		Fvector().set(0.f, 0.f, 1.f), Fvector().set(0.f, 1.f, 0.f));
	const u32 first = XRay::Sound::Mixer::Create();
	const u32 second = XRay::Sound::Mixer::Create();
	SELFTEST_CHECK(first != second, "cancelled playback must not recycle the same slot twice");
	XRay::Sound::Mixer::Destroy(first);
	XRay::Sound::Mixer::Destroy(second);
	sound.destroy();
	return true;
}

SELFTEST(gpu_pool_offset_storage, true)
{
	ImUtils::Viewer::CViewerGpuPool pool;
	SELFTEST_CHECK(pool.Init(64 * 1024), "small GPU pool must initialize");
	const u8 vertexData[] = { 1, 2, 3, 4 };
	const u8 indexData[] = { 5, 6, 7, 8 };
	auto vertex = pool.CreateVertexBuffer(vertexData, sizeof(vertexData));
	auto secondVertex = pool.CreateVertexBuffer(vertexData, sizeof(vertexData));
	auto index = pool.CreateIndexBuffer(indexData, sizeof(indexData));
	SELFTEST_CHECK(vertex.IsValid() && secondVertex.IsValid() && index.IsValid(), "offset allocations must succeed");
	SELFTEST_CHECK(vertex.Buffer == secondVertex.Buffer && vertex.Buffer != index.Buffer, "each buffer class must have its own shared backing storage");
	SELFTEST_CHECK(vertex.Offset != secondVertex.Offset, "same-class allocations must not overlap");
	SELFTEST_CHECK(pool.VertexStats().AllocationCount == 2 && pool.IndexStats().AllocationCount == 1, "all allocations must be live");

	u8 firstReadback[sizeof(vertexData)] = {};
	u8 secondReadback[sizeof(vertexData)] = {};
	u8 indexReadback[sizeof(indexData)] = {};
	const bool readbackOk = vertex.Buffer->Read(firstReadback, vertex.Offset, sizeof(firstReadback)) &&
		secondVertex.Buffer->Read(secondReadback, secondVertex.Offset, sizeof(secondReadback)) &&
		index.Buffer->Read(indexReadback, index.Offset, sizeof(indexReadback));
	SELFTEST_CHECK(readbackOk, "backing buffers must support staging readback");
	if (memcmp(firstReadback, vertexData, sizeof(vertexData)) != 0 || memcmp(secondReadback, vertexData, sizeof(vertexData)) != 0)
	{
		Msg("! [selftest] gpu offsets %u/%u, first %u,%u,%u,%u second %u,%u,%u,%u",
			vertex.Offset, secondVertex.Offset, firstReadback[0], firstReadback[1], firstReadback[2], firstReadback[3],
			secondReadback[0], secondReadback[1], secondReadback[2], secondReadback[3]);
	}
	SELFTEST_CHECK(memcmp(firstReadback, vertexData, sizeof(vertexData)) == 0 && memcmp(secondReadback, vertexData, sizeof(vertexData)) == 0,
		"each vertex allocation must retain its own bytes in shared backing storage");
	SELFTEST_CHECK(memcmp(indexReadback, indexData, sizeof(indexData)) == 0, "index upload must retain its bytes in index backing storage");

	auto constant = pool.CreateConstantBuffer(48);
	auto secondConstant = pool.CreateConstantBuffer(96);
	SELFTEST_CHECK(constant.IsValid() && secondConstant.IsValid(), "constant-buffer allocations must succeed");
	SELFTEST_CHECK(constant.Buffer == secondConstant.Buffer, "constant allocations must share one backing buffer");
	SELFTEST_CHECK(constant.Offset % 256 == 0 && secondConstant.Offset % 256 == 0, "constant allocations must be 256-byte aligned");
	SELFTEST_CHECK(constant.Offset != secondConstant.Offset, "constant allocations must not overlap");
	SELFTEST_CHECK(pool.ConstantStats().AllocationCount == 2, "both constant allocations must be live");
	SELFTEST_CHECK(pool.VertexStats().Capacity + pool.IndexStats().Capacity + pool.ConstantStats().Capacity == pool.BudgetBytes(),
		"vertex, index and constant capacities must stay within the total byte budget");
	pool.Destroy(constant, false, true);
	SELFTEST_CHECK(pool.ConstantStats().AllocationCount == 1 && pool.IsReady(), "freeing one constant slice must preserve the shared backing buffer");
	pool.Destroy(secondConstant, false, true);
	SELFTEST_CHECK(pool.ConstantStats().Used == 0, "both constant slices must return their bytes to the allocator");

	pool.Destroy(vertex);
	pool.Destroy(secondVertex);
	pool.Destroy(index, true);
	SELFTEST_CHECK(pool.IsReady(), "freeing an allocation must not destroy backing storage");
	pool.Shutdown();
	SELFTEST_CHECK(!pool.IsReady(), "shutdown must release backing storage");
	return true;
}

SELFTEST(patrol_task_rebind, false)
{
	CPatrolPathStorage& Storage = ai().patrol_paths_raw();
	const u32 InitialRevision = Storage.Revision();
	const shared_str PathName("zz_selftest_rebind");
	auto AddPath = [&Storage, &PathName](const Fvector& Position)
	{
		CPatrolPath* Path = new CPatrolPath(PathName);
		Path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, Path, Position, 0, 0, "point0"), 0);
		Storage.add_path(PathName, Path);
	};
	CALifeSmartTerrainTask Task(PathName, 0);
	const Fvector First = Fvector().set(1.f, 2.f, 3.f);
	AddPath(First);
	SELFTEST_CHECK(Task.position().similar(First), "a patrol task must resolve the path inserted after its construction");
	Storage.remove_path(PathName);
	const Fvector Empty = Fvector().set(0.f, 0.f, 0.f);
	SELFTEST_CHECK(Task.position().similar(Empty), "removing a path must release the task's point without asserting");
	SELFTEST_CHECK(Task.game_vertex_id() == GameGraph::_GRAPH_ID(-1), "a removed path must not retain a stale game vertex");
	SELFTEST_CHECK(Task.level_vertex_id() == u32(-1), "a removed path must not retain a stale level vertex");
	const Fvector Replacement = Fvector().set(4.f, 5.f, 6.f);
	AddPath(Replacement);
	SELFTEST_CHECK(Task.position().similar(Replacement), "restoring a path must rebind to its new point data");
	SELFTEST_CHECK(Storage.Revision() > InitialRevision, "path mutations must advance the storage revision");
	Storage.remove_path(PathName);
	SELFTEST_CHECK(Task.position().similar(Empty), "final path removal must leave a safe fallback");
	return true;
}

SELFTEST(patrol_task_value_lifetime, false)
{
	CPatrolPathStorage& Storage = ai().patrol_paths_raw();
	const shared_str PathName("zz_selftest_task_value");
	CPatrolPath* Path = new CPatrolPath(PathName);
	const Fvector Expected = Fvector().set(7.f, 8.f, 9.f);
	Path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, Path, Expected, 0, 0, "point0"), 0);
	Storage.add_path(PathName, Path);
	auto Original = xr_make_unique<CALifeSmartTerrainTask>(PathName, 0);
	auto Retained = xr_make_unique<CALifeSmartTerrainTask>(*Original);
	Original.reset();
	SELFTEST_CHECK(Retained->position().similar(Expected), "an owned task copy must remain valid after the original is destroyed");
	auto SameTask = xr_make_unique<CALifeSmartTerrainTask>(PathName, 0);
	SELFTEST_CHECK(*Retained == *SameTask, "equivalent tasks must compare by value rather than Lua object address");
	CALifeSmartTerrainTask OtherTask(PathName, 1u);
	SELFTEST_CHECK(!(*Retained == OtherTask), "a different destination must be recognized as a changed task");
	Storage.remove_path(PathName);
	SELFTEST_CHECK(Retained->position().similar(Fvector().set(0.f, 0.f, 0.f)), "a retained task must tolerate patrol storage removal");
	return true;
}

SELFTEST(square_viewport, false)
{
	ImUtils::Viewer::CViewerSessionManager manager;
	ImUtils::Viewer::CViewerSession& session = manager.Sessions[0];
	const u32 Side = static_cast<u32>(std::max(1, std::min(Device.Width, Device.Height)));
	SELFTEST_CHECK(session.ViewportDimension() == Side / 2, "the default square viewport must use half of the shorter screen dimension");
	session.ViewerState.Session = ImUtils::Viewer::EViewerSessionState::Starting;
	ImUtils::Viewer::SViewerRequest request;
	request.Type = ImUtils::Viewer::EViewerRequest::SetViewportSize;
	request.IntValue = 0;
	session.RequestHandler_LevelViewer(request);
	SELFTEST_CHECK(session.ViewerState.ViewportSize == 0, "the one-third viewport option must be selected through the request queue");
	SELFTEST_CHECK(session.Renderer.ViewportWidth() == Side / 3 && session.Renderer.ViewportHeight() == Side / 3,
		"the one-third viewport target must remain square");
	session.Renderer.ClearScene();
	SELFTEST_CHECK(session.Renderer.VerifyReadback(nullptr) >= 0.f, "readback must pack pixels when the GPU row pitch has padding");
	request.IntValue = 1;
	session.RequestHandler_LevelViewer(request);
	SELFTEST_CHECK(session.Renderer.ViewportWidth() == Side / 2 && session.Renderer.ViewportHeight() == Side / 2,
		"the half-screen viewport target must remain square");
	request.IntValue = 730;
	request.HeightValue = 410;
	session.RequestHandler_LevelViewer(request);
	SELFTEST_CHECK(session.ViewerState.ViewportSize == 2, "docked resizing must use explicit pixel dimensions");
	SELFTEST_CHECK(session.Renderer.ViewportWidth() == 730 && session.Renderer.ViewportHeight() == 410,
		"the render target must preserve both dimensions instead of forcing a square");
	session.Renderer.ClearScene();
	SELFTEST_CHECK(session.Renderer.VerifyReadback(nullptr) >= 0.f, "rectangular readback must handle row pitch correctly");
	session.Renderer.Shutdown();
	return true;
}

SELFTEST(viewport_fit, false)
{
	using namespace ImUtils::Viewer::ViewerViewport;
	const Frect Bounds = { 100.f, 50.f, 500.f, 650.f };
	const Fvector2 Screen = ClientToViewport({ 512.f, 384.f }, Bounds);
	SELFTEST_CHECK(fsimilar(Screen.x, 300.f) && fsimilar(Screen.y, 350.f), "the stock UI centre must map to the viewport centre");
	SELFTEST_CHECK(fsimilar(ViewportToClient(Screen, Bounds).x, 512.f) && fsimilar(ViewportToClient(Screen, Bounds).y, 384.f),
		"client and viewport coordinates must be reversible without letterbox offsets");
	SELFTEST_CHECK(Contains(Bounds, { 100.f, 50.f }) && !Contains(Bounds, { 500.f, 650.f }) && !Contains({}, { 1.f, 1.f }),
		"input must stay inside a nonempty viewport");
	SELFTEST_CHECK(fsimilar(ViewportToClient({ 10.f, 10.f }, {}).x, 512.f) && fsimilar(ViewportToClient({ 10.f, 10.f }, {}).y, 384.f),
		"a missing viewport must produce a finite safe cursor");
	const Frect Tall = { 0.f, 0.f, 400.f, 800.f };
	const Fvector2 Edge = ClientToViewport({ UI_BASE_WIDTH, UI_BASE_HEIGHT }, Tall);
	SELFTEST_CHECK(fsimilar(Edge.x, 400.f) && fsimilar(Edge.y, 800.f), "the complete HUD must reach the target edges without black bars");
	return true;
}

SELFTEST(viewer_font_queue_isolation, true)
{
	CFontManager& Manager = UI().Font();
	CFontPendingScope PreserveRealQueues(Manager);
	if (Manager.pFontStat == nullptr)
		Manager.InitializeFonts();
	CGameFont* Font = Manager.pFontStat;
	SELFTEST_CHECK(Font != nullptr, "the real stat font must be available for the viewer queue test");
	Font->Clear();
	Font->OutSet(16.f, 16.f);
	Font->OutNext("MSTATE: [primary]");
	const u32 PrimaryPending = Font->PendingStringCountForTest();
	SELFTEST_CHECK(PrimaryPending != 0, "the primary debug string must be queued before entering a viewer");
	CFontPendingQueue ViewerQueue;
	u32 ViewerPending = 0;
	{
		CFontPendingScope SceneOnly(Manager, ViewerQueue);
		SELFTEST_CHECK(Manager.PendingStringCountForTest() == 0, "a viewer without an actor must not inherit primary MSTATE");
	}
	SELFTEST_CHECK(Font->PendingStringCountForTest() == PrimaryPending, "a scene-only viewer must preserve primary debug text");
	{
		CFontPendingScope ViewerTick(Manager, ViewerQueue);
		SELFTEST_CHECK(Manager.PendingStringCountForTest() == 0, "a viewer tick must not inherit the primary font queue");
		Font->OutSet(16.f, 16.f);
		Font->OutNext("viewer only");
		SELFTEST_CHECK(Font->PendingStringCountForTest() != 0, "the viewer tick must retain its own queued text");
		ViewerPending = Font->PendingStringCountForTest();
	}
	SELFTEST_CHECK(Font->PendingStringCountForTest() == PrimaryPending && Manager.PendingStringCountForTest() == PrimaryPending,
		"leaving a viewer tick must restore the primary debug queue intact");
	{
		CFontPendingScope ViewerRender(Manager, ViewerQueue);
		SELFTEST_CHECK(Font->PendingStringCountForTest() == ViewerPending, "the render pass must receive the viewer tick's own queue");
		{
			CFontPendingScope PreviewQueues(Manager);
			SELFTEST_CHECK(Manager.PendingStringCountForTest() == 0, "an asset preview must not inherit the ordinary viewer queue");
			Font->OutNext("preview only");
			SELFTEST_CHECK(Font->PendingStringCountForTest() != 0, "the preview must retain its own queued text");
			Font->Clear();
		}
		SELFTEST_CHECK(Font->PendingStringCountForTest() == ViewerPending, "leaving a preview must restore the viewer's own queue");
		Font->Clear();
	}
	SELFTEST_CHECK(Font->PendingStringCountForTest() == PrimaryPending && Manager.PendingStringCountForTest() == PrimaryPending,
		"leaving a viewer render must restore the primary debug queue intact");
	Font->Clear();
	return true;
}

SELFTEST(missing_visual_fallback, false)
{
	IRender_interface* renderer = Render != nullptr ? Render : dynamic_cast<IRender_interface*>(Device.m_pRender);
	SELFTEST_CHECK(renderer != nullptr, "the stock renderer must be available for the missing-model check");
	IRenderVisual* visual = renderer->model_Create("meshes\\__viewer_missing_visual__.ogf");
	SELFTEST_CHECK(visual != nullptr, "a missing model must produce a bounded empty visual instead of a fatal error");
	if (visual == nullptr)
		return false;
	SELFTEST_CHECK(visual->getType() == MT_NORMAL, "the fallback must be a plain static visual");
	const Fbox& bounds = visual->getVisData().box;
	SELFTEST_CHECK(bounds.min.x <= bounds.max.x && bounds.min.y <= bounds.max.y && bounds.min.z <= bounds.max.z,
		"fallback bounds must be valid for physics and object code");
	IRenderVisual* duplicate = renderer->model_Duplicate(visual);
	SELFTEST_CHECK(duplicate != nullptr, "an empty visual must support the normal model duplication path");
	renderer->model_Delete(duplicate);
	renderer->model_Delete(visual);
	SELFTEST_CHECK(visual == nullptr && duplicate == nullptr, "empty visuals must release through the normal model pool");
	return true;
}

SELFTEST(request_wait_during_loading, false)
{
	ImUtils::Viewer::CViewerSessionManager manager;
	ImUtils::Viewer::CViewerSession& session = manager.Sessions[0];
	session.ViewerState.Session = ImUtils::Viewer::EViewerSessionState::Starting;
	ImUtils::Viewer::SViewerRequest request;
	request.Type = ImUtils::Viewer::EViewerRequest::SpawnActor;
	request.IntValue = 599;
	session.RequestHandler_LevelViewer(request);
	SELFTEST_CHECK(session.PendingRequests() == 1, "an active load must retain the spawn request even past its old retry budget");
	ImUtils::Viewer::SViewerRequest pending;
	session.DrainRequests([&](const ImUtils::Viewer::SViewerRequest& current)
	{
		pending = current;
		session.RequestHandler_LevelViewer(current);
	});
	SELFTEST_CHECK(pending.IntValue == 599 && session.PendingRequests() == 1,
		"waiting for the level to become active must not consume the retry budget");
	session.ViewerState.Session = ImUtils::Viewer::EViewerSessionState::Idle;
	session.DrainRequests([&](const ImUtils::Viewer::SViewerRequest& current)
	{
		session.RequestHandler_LevelViewer(current);
	});
	session.DrainRequests([&](const ImUtils::Viewer::SViewerRequest& current)
	{
		session.RequestHandler_LevelViewer(current);
	});
	SELFTEST_CHECK(session.PendingRequests() == 0, "an unavailable session must finish with a bounded rejection instead of waiting forever");
	return true;
}

SELFTEST(map_registry_fallback, false)
{
	CMapManager map;
	CGameTaskManager tasks;
	map.ReleaseStorage();
	tasks.ReleaseStorage();
	map.ResetStorage();
	tasks.ResetStorage();
	map.ReleaseStorage();
	tasks.ReleaseStorage();
	SELFTEST_CHECK(map.Locations().empty() && tasks.GetGameTasks().empty(), "map and task storage must use local fallbacks after ALife teardown without requiring an application or level");
	return true;
}

namespace SelfTestDetail
{
class CParallelLevelTestContext final
{
public:
	CLevel* Level = nullptr;
	IGame_Level* PreviousLevel = g_pGameLevel;

	CParallelLevelTestContext()
	{
		SLevelDesc desc;
		desc.Parallel = true;
		desc.Sandbox = true;
		desc.Resources.zero();
		pApp->SetNextLevelDesc(desc);
		Level = static_cast<CLevel*>(NEW_INSTANCE(CLSID_GAME_LEVEL));
		if (Level == nullptr)
		{
			g_pGameLevel = PreviousLevel;
			return;
		}
		g_pGameLevel = Level;
		Level->Services.AI = &Ai;
		g_ai_space = &Ai;
		g_pScriptEngine = nullptr;
		Ai.init(true);
		g_pScriptEngine = Ai.get_script_engine();
		Level->Services.ScriptEngine = g_pScriptEngine;
	}

	~CParallelLevelTestContext()
	{
		if (Level != nullptr)
		{
			g_pGameLevel = Level;
			g_ai_space = &Ai;
			g_pScriptEngine = Ai.get_script_engine();
			DEL_INSTANCE(Level);
		}
		g_pGameLevel = PreviousLevel;
		g_ai_space = PreviousAi;
		g_pScriptEngine = PreviousScript;
	}

private:
	CAI_Space Ai;
	CAI_Space* PreviousAi = g_ai_space;
	CScriptEngine* PreviousScript = g_pScriptEngine;
};
}

SELFTEST(script_binder_vm_restart, true)
{
	IGame_Level* PreviousLevel = g_pGameLevel;
	CAI_Space* PreviousAi = g_ai_space;
	CScriptEngine* PreviousScript = g_pScriptEngine;
	SELFTEST_CHECK(PreviousScript != nullptr, "the VM restart fixture requires the primary script engine");
	lua_State* PrimaryLua = PreviousScript->lua();
	SELFTEST_CHECK(!Core.ParamsData.test(ECoreParams::keep_lua), "the VM restart fixture requires the ordinary script-reinitialization path");
	{
		xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
		SelfTestDetail::CParallelLevelTestContext Context;
		SELFTEST_CHECK(Context.Level != nullptr && Context.Level->Services.AI != nullptr, "the VM restart fixture requires an isolated level and AI owner");
		class CBinderProbe final : public CGameObject
		{
		public:
			CBinderProbe()
			{
				m_spawned = true;
				cName_set("selftest_inventory_box");
				cNameSect_set("inventory_box");
			}
		};
		struct SBinderCleanup
		{
			xr_unique_ptr<CBinderProbe>& Object;
			~SBinderCleanup()
			{
				if (Object == nullptr)
					return;
				xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
				Object->setDestroy(true);
				IGame_Level* Owner = Object->OwnerLevel;
				(void)Object.release();
				if (Owner != nullptr)
					Owner->Objects.Update(true);
			}
		};
		auto ObjectOwner = xr_make_unique<CBinderProbe>();
		CBinderProbe& Object = *ObjectOwner;
		SBinderCleanup Cleanup{ ObjectOwner };
		Object.OwnerLevel = Context.Level;
		Object.setID(0xBAAD);
		SELFTEST_CHECK(Context.Level->Objects.RegisterExternal(Object), "the VM restart fixture must register its native owner");
		Context.Level->Objects.net_Register(&Object);
		CScriptEngine* FixtureScript = Context.Level->Services.AI->get_script_engine();
		SELFTEST_CHECK(FixtureScript != nullptr && FixtureScript->lua() != PrimaryLua, "the VM restart fixture requires an independent VM");
		constexpr char Fixture[] = R"Lua(
class "__vm_restart_binder" (object_binder)
function __vm_restart_binder:__init(obj) super(obj) end
function __vm_restart_binder:update(delta) self.updated = delta end
function __vm_restart_bind_owner(obj) obj:bind_object(__vm_restart_binder(obj)) end
)Lua";
		const int LoadResult = luaL_loadbuffer(FixtureScript->lua(), Fixture, sizeof(Fixture) - 1, "@script_binder_vm_restart");
		const int CallResult = LoadResult == 0 ? lua_pcall(FixtureScript->lua(), 0, 0, 0) : LoadResult;
		if (CallResult != 0)
		{
			const char* Error = lua_tostring(FixtureScript->lua(), -1);
			Msg("! [selftest] VM restart fixture failed: %s", Error != nullptr ? Error : "<non-string Lua error>");
		}
		SELFTEST_CHECK(CallResult == 0, "the real binder fixture must compile in the isolated VM");
		luabind::call_function<void>(FixtureScript->lua(), "__vm_restart_bind_owner", Object.lua_game_object());
		auto* Wrapper = dynamic_cast<CScriptBinderObjectWrapper*>(Object.object());
		SELFTEST_CHECK(Wrapper != nullptr, "the stock bind_object path must create a wrapper in the isolated VM");
		Wrapper->shedule_Update(1);
		auto& Self = luabind::detail::wrap_access::ref(*Wrapper);
		const int StackTop = lua_gettop(FixtureScript->lua());
		Self.get(FixtureScript->lua());
		lua_getfield(FixtureScript->lua(), -1, "updated");
		const bool CallbackExecuted = lua_tonumber(FixtureScript->lua(), -1) == 1;
		lua_settop(FixtureScript->lua(), StackTop);
		SELFTEST_CHECK(CallbackExecuted, "the isolated binder must execute its callback before the restart");
		extern void restart_all(CAI_Space&, CLevel*);
		restart_all(*Context.Level->Services.AI, Context.Level);
		SELFTEST_CHECK(Object.object() == nullptr, "native binders must detach before their owning VM is closed");
		SELFTEST_CHECK(PreviousScript->lua() == PrimaryLua, "restarting one level must not close the primary Lua VM");
		Object.shedule_Update(1);
		Object.OwnerLevel->Objects.net_Unregister(&Object);
	}
	SELFTEST_CHECK(g_pGameLevel == PreviousLevel && g_ai_space == PreviousAi && g_pScriptEngine == PreviousScript && PreviousScript->lua() == PrimaryLua,
		"the isolated VM restart must restore the primary level, AI and script context");
	return true;
}

SELFTEST(map_without_alife, false)
{
	struct CTestLocation : CRelationMapLocation
	{
		CTestLocation() : CRelationMapLocation("friend_location", 1, 0) {}
		void SetOwner(CSE_ALifeDynamicObject* owner) { m_owner_se_object = owner; }
	};
	IGame_Level* PreviousLevel = g_pGameLevel;
	IPHWorld* PreviousPhysics = GetCurrentPhysicsWorld();
	{
		SelfTestDetail::CParallelLevelTestContext Context;
		SELFTEST_CHECK(Context.Level != nullptr, "a level context must be available for map-location construction");
		SELFTEST_CHECK(Context.Level->LevelDesc.Parallel, "the loading-stage probe must use a parallel level");
		pApp->LoadStage(1);
		bool actual = false;
		{
			CSE_ALifeCreatureActor owner("actor");
			CTestLocation location;
			location.SetOwner(&owner);
			actual = location.Update();
		}
		SELFTEST_CHECK(actual, "relation-only map work must tolerate a missing ALife simulator without deleting the location");
	}
	SELFTEST_CHECK(g_pGameLevel == PreviousLevel && GetCurrentPhysicsWorld() == PreviousPhysics && (g_pGameLevel == nullptr || g_pGameLevel->Services.Physics == PreviousPhysics),
		"a temporary parallel level without physics must not destroy or replace the primary world's fallback");
	return true;
}

SELFTEST(sequencer_lifetime, false)
{
	CUISequencer* globalIntro = new CUISequencer();
	globalIntro->Destroy();
	globalIntro->Destroy();
	delete globalIntro;

	IGame_Level* previous = g_pGameLevel;
	IPHWorld* PreviousPhysics = GetCurrentPhysicsWorld();
	{
		SelfTestDetail::CParallelLevelTestContext Context;
		SELFTEST_CHECK(Context.Level != nullptr, "a level owner must be available for sequencer cleanup");
		CUISequencer* intro = new CUISequencer(Context.Level);
		Context.Level->Flow.Intro = intro;
		Context.Level->Flow.Tutorial = intro;
		Context.Level->Flow.RetiringTutorial = intro;
		intro->Destroy();
		SELFTEST_CHECK(Context.Level->Flow.Intro == nullptr && Context.Level->Flow.Tutorial == nullptr && Context.Level->Flow.RetiringTutorial == nullptr,
			"sequencer cleanup must clear every alias before its completion callback");
	}
	SELFTEST_CHECK(g_pGameLevel == previous && GetCurrentPhysicsWorld() == PreviousPhysics && (g_pGameLevel == nullptr || g_pGameLevel->Services.Physics == PreviousPhysics),
		"sequencer and owner teardown must restore the previous level and physics context");
	return true;
}

SELFTEST(embedded_level_resources, false)
{
	for (const char* folder : { "viewer_flat", "viewer_plane" })
	{
		const Sandbox::EmbeddedLevel* level = Sandbox::FindEmbeddedLevel(folder);
		SELFTEST_CHECK(level != nullptr && level->Count == 5, "embedded preset '%s' must contain all five resources", folder);
		Sandbox::EmbeddedLevelRegistration registration;
		SELFTEST_CHECK(registration.Install(*level), "embedded preset '%s' must register in the VFS", folder);
		string_path diskFolder;
		FS.update_path(diskFolder, "$game_levels$", folder);
		SELFTEST_CHECK(!std::filesystem::exists(diskFolder), "embedded preset '%s' must not require a disk folder", folder);
		string_path expectedFolder;
		xr_strconcat(expectedFolder, folder, "\\");
		xr_vector<char*>* folders = FS.file_list_open("$game_levels$", FS_ListFolders | FS_RootOnly);
		bool listed = false;
		if (folders != nullptr)
		{
			for (const char* entry : *folders)
			{
				listed = listed || _stricmp(entry, expectedFolder) == 0;
			}
		}
		FS.file_list_close(folders);
		SELFTEST_CHECK(listed, "the normal VFS enumeration must list embedded preset '%s'", folder);
		pApp->Level_Scan();
		SELFTEST_CHECK(pApp->Level_ID(folder, "1.0", false) >= 0, "embedded preset '%s' must appear in the normal level scan", folder);
		for (const Sandbox::EmbeddedFile& file : xr_span<const Sandbox::EmbeddedFile>(level->Files, level->Count))
		{
			string_path path;
			xr_strconcat(path, folder, "\\", file.Name);
			IReader* reader = FS.r_open("$game_levels$", path);
			SELFTEST_CHECK(reader != nullptr, "embedded resource '%s' must open through the VFS", path);
			if (reader == nullptr)
				continue;
			SELFTEST_CHECK(reader->length() == file.Size, "embedded resource '%s' must preserve its exact length", path);
			SELFTEST_CHECK(reader->length() == 0 || memcmp(reader->pointer(), file.Bytes, file.Size) == 0,
				"embedded resource '%s' must preserve its exact bytes", path);
			if (file.Size == level->Files[0].Size && reader->length() == file.Size)
			{
				const LevelGraph::CHeader* header = static_cast<const LevelGraph::CHeader*>(reader->pointer());
				SELFTEST_CHECK(header->version() == XRAI_LARGE_VERSION, "embedded preset '%s' must preserve its AI-map version", folder);
				SELFTEST_CHECK(header->vertex_count() == 1089, "embedded preset '%s' must preserve its 64m / 2m AI-map grid", folder);
			}
			FS.r_close(reader);
		}
		string_path path;
		xr_strconcat(path, folder, "\\level.ai");
		registration.Reset();
		SELFTEST_CHECK(!FS.exist("$game_levels$", path), "stopping an embedded preset must unregister its VFS resources");
	}
	return true;
}

SELFTEST(smart_task_missing_path, false)
{
	CALifeSmartTerrainTask task("definitely_missing_patrol_path");
	SELFTEST_CHECK(task.level_vertex_id() == u32(-1), "a missing path must not dereference a null patrol point");
	SELFTEST_CHECK(task.game_vertex_id() == GameGraph::_GRAPH_ID(-1), "a missing path must retain the empty game vertex");
	const Fvector expected = Fvector().set(0.f, 0.f, 0.f);
	SELFTEST_CHECK(task.position().similar(expected), "a missing path must use the neutral fallback position");
	return true;
}

namespace SelfTestDetail
{

static u32 SpawnStateSizeOffset(const NET_Packet& packet)
{
	NET_Packet header;
	header.construct(packet.B.data.data(), u32(packet.B.data.size()));
	u16 message = 0;
	header.r_begin(message);
	if (message != M_SPAWN)
		return 0;
	shared_str name;
	header.r_stringZ(name);
	header.r_stringZ(name);
	header.r_advance(2 + 24 + 2 + 6);
	const u16 flags = header.r_u16();
	u16 version = 0;
	if (flags & M_SPAWN_VERSION)
		header.r_u16(version);
	if (version != SPAWN_VERSION)
		return 0;
	if (version >= SPAWN_VERSION_HEADER_U32_ID)
		header.r_advance(6);
	header.r_advance(2 + 2);
	if (version >= SPAWN_VERSION_CLIENT_DATA)
		header.r_advance(sizeof(u16));
	const u16 clientDataSize = header.r_u16();
	header.r_advance(clientDataSize + 2);
	return header.r_tell();
}

static bool RewriteSpawnState(const NET_Packet& packet, u32 sizeOffset, s32 sizeDelta, const u8* extension, u32 extensionSize, NET_Packet& result)
{
	if (sizeOffset + sizeof(u16) > packet.B.data.size())
		return false;
	u16 stateSize = 0;
	memcpy(&stateSize, packet.B.data.data() + sizeOffset, sizeof(stateSize));
	const s32 newSize = s32(stateSize) + sizeDelta;
	const u32 updateOffset = sizeOffset + stateSize;
	if (newSize < 0 || updateOffset > packet.B.data.size() || (extensionSize != 0 && extension == nullptr))
		return false;
	result.construct(packet.B.data.data(), sizeOffset);
	result.w_u16(u16(newSize));
	if (updateOffset > sizeOffset + sizeof(u16))
		result.w(packet.B.data.data() + sizeOffset + sizeof(u16), updateOffset - sizeOffset - sizeof(u16));
	if (extensionSize != 0)
		result.w(extension, extensionSize);
	if (updateOffset < packet.B.data.size())
		result.w(packet.B.data.data() + updateOffset, u32(packet.B.data.size()) - updateOffset);
	return true;
}

} // namespace SelfTestDetail

SELFTEST(vfs_separator_lookup, false)
{
	FS_Path root("C:/initial/", nullptr);
	root._set_root("C:/overlay/");
	string_path joinedPath;
	root._update(joinedPath, "_selftest\\separator_lookup.txt");
	xr_string joined = joinedPath;
	SELFTEST_CHECK(joined.find("//") == xr_string::npos && joined.find("\\\\") == xr_string::npos, "changing a path root must not duplicate directory separators");
	root._set_root("C:/overlay");
	SELFTEST_CHECK(root.m_Root[xr_strlen(root.m_Root) - 1] == Platform::kPreferredSeparator[0], "a root without a trailing separator must receive the platform separator");
	root._update(joinedPath, "_selftest\\separator_lookup.txt");
	joined = joinedPath;
	SELFTEST_CHECK(joined.find("//") == xr_string::npos && joined.find("\\\\") == xr_string::npos, "adding a missing root separator must not duplicate it");
	const char OtherSeparator = Platform::kPreferredSeparator[0] == '\\' ? '/' : '\\';
	SELFTEST_CHECK(strchr(root.m_Path, OtherSeparator) == nullptr, "a stored root must use the platform separator consistently");
	FS_Path emptyRoot("", nullptr);
	SELFTEST_CHECK(emptyRoot.m_Path[0] == 0, "an intentionally empty root must remain relative");

	string_path nativePath;
	FS.update_path(nativePath, _app_data_root_, "_selftest\\separator_lookup.txt");
	{
		IWriter* writer = FS.w_open(nativePath);
		SELFTEST_CHECK(writer != nullptr && writer->valid(), "the separator fixture must be writable");
		writer->w_string("separator");
		FS.w_close(writer);
	}
	FS.file_update(nativePath);
	xr_string forwardPath = nativePath;
	std::replace(forwardPath.begin(), forwardPath.end(), '\\', '/');
	SELFTEST_CHECK(FS.exist(nativePath) != nullptr, "the separator fixture must be registered by its native path");
	IReader* reader = FS.r_open(forwardPath.c_str());
	SELFTEST_CHECK(reader != nullptr, "the VFS must accept forward slashes in a native Windows-backed path");
	xr_string text;
	reader->r_string(text);
	SELFTEST_CHECK(text == "separator", "separator-normalized lookup must preserve the file contents");
	FS.r_close(reader);

	constexpr char MemoryText[] = "memory separator";
	const auto previous = FS.RegisterMemoryFile(nativePath, reinterpret_cast<const unsigned char*>(MemoryText), sizeof(MemoryText));
	reader = FS.r_open(forwardPath.c_str());
	const bool memoryMatches = reader != nullptr && reader->length() == sizeof(MemoryText) && memcmp(reader->pointer(), MemoryText, sizeof(MemoryText)) == 0;
	FS.r_close(reader);
	FS.UnregisterMemoryFile(nativePath, previous);
	SELFTEST_CHECK(memoryMatches, "separator-normalized lookup must preserve the registered memory-file bytes");
	FS.file_delete(nativePath);
	return true;
}

SELFTEST(standard_alias_fallback, false)
{
	for (const char* alias : { _game_fonts_, "$game_particles$" })
	{
		SELFTEST_CHECK(FS.path_exist(alias), "missing fsgame alias must use its standard gamedata directory: %s", alias);
		string_path directory;
		FS.update_path(directory, alias, "");
		std::error_code error;
		SELFTEST_CHECK(std::filesystem::is_directory(directory, error) && !error, "the standard alias must resolve to an available directory: %s", alias);
	}
	return true;
}

SELFTEST(overlay_dependent_paths, false)
{
	const xr_string appdata = FS.get_path(_app_data_root_)->m_Path;
	for (const char* alias : { "$game_saves$", "$screenshots$", "$downloads$" })
	{
		SELFTEST_CHECK(FS.path_exist(alias), "the dependent appdata alias must exist: %s", alias);
		const xr_string path = FS.get_path(alias)->m_Path;
		SELFTEST_CHECK(path.StartWith(appdata), "dependent path '%s' must remain under appdata '%s'", alias, appdata.c_str());
	}
	return true;
}

SELFTEST(r4_sampler_state_bounds, true)
{
	if (!psDeviceFlags.test(rsR4))
	{
		Msg("* [selftest] r4_sampler_state_bounds: not applicable to the active renderer");
		return true;
	}
	SELFTEST_CHECK(Render != nullptr && Render->ValidateSamplerStatesForTest(), "invalid and oversized sampler arrays must be rejected without corrupting the D3D binding array");
	return true;
}

SELFTEST(shader_id_fallback, true)
{
	if (!psDeviceFlags.test(rsR4))
	{
		Msg("* [selftest] shader_id_fallback: not applicable to the active renderer");
		return true;
	}
	SELFTEST_CHECK(::Render != nullptr && ::Render->ValidateShaderFallbackForTest(), "missing shader and geometry identifiers must degrade without indexing empty scene tables");
	return true;
}

SELFTEST(ambient_without_level_name, false)
{
	string_path Path = {};
	SELFTEST_CHECK(!EnvironmentAmbient::BuildLevelPath(nullptr, Path), "a missing level must skip level-specific ambience");
	SELFTEST_CHECK(!EnvironmentAmbient::BuildLevelPath("", Path), "an unnamed level must skip level-specific ambience");
	SELFTEST_CHECK(EnvironmentAmbient::BuildLevelPath("zaton", Path), "a named level must retain its ambience path");
	SELFTEST_CHECK(0 == xr_strcmp(Path, "environment\\ambients\\zaton.ltx"), "the level ambience path must remain unchanged");
	return true;
}


SELFTEST(mesh_buffer_id_independence, true)
{
	if (!psDeviceFlags.test(rsR4))
	{
		Msg("* [selftest] mesh_buffer_id_independence: not applicable to the active renderer");
		return true;
	}
	SELFTEST_CHECK(::Render != nullptr && ::Render->ValidateMeshBufferBasesForTest(), "vertex and index buffer identifiers must resolve their own pool bases for normal and alternate meshes");
	return true;
}

SELFTEST(object_list_destroy_only_update, true)
{
	class CObjectUpdateProbe final : public CObject
	{
	public:
		u32& UpdateCount;
		u32& RelcaseCount;
		u32& DestroyCount;

		CObjectUpdateProbe(u32& updateCount, u32& relcaseCount, u32& destroyCount) : UpdateCount(updateCount), RelcaseCount(relcaseCount), DestroyCount(destroyCount) {}

		void UpdateCL() override
		{
#ifdef DEBUG
			dbg_update_cl = Device.dwFrame;
#endif
			++UpdateCount;
		}
		void net_Relcase(CObject*) override { ++RelcaseCount; }
		void net_Destroy() override
		{
			++DestroyCount;
			CObject::net_Destroy();
		}
		bool register_schedule() const override { return false; }
		bool processing_enabled() override { return true; }
	};

	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel() && g_hud != nullptr, "the object-list fixture requires an ordinary primary game");
	u32 UpdateCount = 0;
	u32 RelcaseCount = 0;
	u32 DestroyCount = 0;
	CObjectList Objects(&Level());
	auto Object = xr_make_unique<CObjectUpdateProbe>(UpdateCount, RelcaseCount, DestroyCount);
	SELFTEST_CHECK(Objects.RegisterExternal(*Object), "the update fixture must be registered exactly once");
	Object->dwFrame_AsCrow = Device.dwFrame;
	Objects.o_activate(Object.get());
	Object->setID(0xBAAD);
	Objects.net_Register(Object.get());
	Object->dwFrame_UpdateCL = Device.dwFrame - 1;
	const Flags32 SavedDeviceFlags = psDeviceFlags;
	psDeviceFlags.set(rsDisableObjectsAsCrows, true);
	Objects.Update(true);
	++Device.dwFrame;
	Object->setDestroy(true);
	Objects.register_object_to_destroy(Object.get());
	(void)Object.release();
	Objects.Update(true, true);
	psDeviceFlags = SavedDeviceFlags;
	Msg("* [selftest] object-list counts: update=%u relcase=%u destroy=%u remaining=%u", UpdateCount, RelcaseCount, DestroyCount, Objects.o_count());
	SELFTEST_CHECK(UpdateCount == 1, "ordinary updates must run once and world removal must not run gameplay UpdateCL again");
	SELFTEST_CHECK(RelcaseCount == 1, "destroy-only updates must retain ordinary relcase notifications");
	SELFTEST_CHECK(DestroyCount == 1, "destroy-only updates must run net_Destroy exactly once");
	SELFTEST_CHECK(Objects.o_count() == 0, "destroy-only updates must empty the destruction queue");
	return true;
}

SELFTEST(scheduled_callback_reentrancy, true)
{
	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel() && !g_pGameLevel->ProcessingScheduledCallbacks, "the callback fixture requires an idle primary callback queue");
	auto Scheduled = std::move(Level().scheduled_tasks);
	auto Pending = std::move(Level().PendingScheduledCallbacks);
	Level().ClearScheduledCallbacks();
	int Owner = 0;
	u32 OuterCalls = 0;
	u32 NestedCalls = 0;
	Level().schedule_callback(&Owner, 0, [&]
	{
		++OuterCalls;
		for (u32 Index = 0; Index < 128; ++Index)
			Level().schedule_callback(&Owner, 0, [&] { ++NestedCalls; });
	});
	Level().ProcessScheduledCallbacks();
	const bool Deferred = OuterCalls == 1 && NestedCalls == 0;
	Level().ProcessScheduledCallbacks();
	const bool Completed = NestedCalls == 128;
	OuterCalls = 0;
	bool ClearRan = false;
	Level().schedule_callback(&Owner, 0, [&]
	{
		ClearRan = true;
		Level().ClearScheduledCallbacks();
	});
	Level().schedule_callback(&Owner, 0, [&] { ++OuterCalls; });
	Level().ProcessScheduledCallbacks();
	const bool ClearedSafely = ClearRan && OuterCalls == 0 && Level().scheduled_tasks.empty() && Level().PendingScheduledCallbacks.empty();
	Level().ClearScheduledCallbacks();
	Level().scheduled_tasks = std::move(Scheduled);
	Level().PendingScheduledCallbacks = std::move(Pending);
	Msg("* [selftest] callback reentrancy: nested=%u deferred=%d cleared=%d", NestedCalls, Deferred, ClearedSafely);
	SELFTEST_CHECK(Deferred, "nested callbacks must be deferred rather than invalidating the current callback traversal");
	SELFTEST_CHECK(Completed, "all deferred callbacks must run on the next callback pass");
	SELFTEST_CHECK(ClearedSafely, "clearing the queue from an active callback must not destroy the executing function");
	return true;
}

SELFTEST(bullet_range_exhaustion, false)
{
	class CBulletManagerProbe final : public CBulletManager
	{
	public:
		using CBulletManager::process_bullet;
	};
	CBulletManagerProbe Manager;
	collide::rq_results Storage;
	SBullet Bullet{};
	Bullet.speed = 100.f;
	Bullet.max_dist = 10.f;
	Bullet.fly_dist = 10.f;
	SELFTEST_CHECK(!Manager.process_bullet(Storage, Bullet, 1.f / 60.f), "a bullet that exhausted its range must terminate before the trajectory solver");
	Bullet.fly_dist = 11.f;
	SELFTEST_CHECK(!Manager.process_bullet(Storage, Bullet, 1.f / 60.f), "an over-range bullet must not produce a negative remaining distance");
	Bullet.max_dist = 0.f;
	Bullet.fly_dist = 0.f;
	SELFTEST_CHECK(!Manager.process_bullet(Storage, Bullet, 1.f / 60.f), "an invalid zero-range bullet must terminate without a gravity assertion");
	return true;
}

SELFTEST(death_event_without_killer, true)
{
	if (g_pGameLevel == nullptr || g_pGameLevel->IsParallel() || Level().Server == nullptr || Level().Server->game == nullptr || ai().get_alife() == nullptr)
		return false;
	CSE_ALifeCreatureAbstract ServerCreature("m_dog_e");
	ServerCreature.m_alife_simulator = ai().get_alife();
	ServerCreature.ID = 0xBAAD;
	ServerCreature.set_health(1.f);
	Level().Server->game->on_death(&ServerCreature, nullptr);
	SELFTEST_CHECK(!ServerCreature.g_Alive(), "a missing killer must not cancel the authoritative creature death");
	SELFTEST_CHECK(ServerCreature.get_killer_id() == ALife::INVALID_OBJECT_ID, "a missing killer must not produce a stale attribution");
	return true;
}

SELFTEST(dead_entity_team_guard, true)
{
	if (g_pGameLevel == nullptr || g_pGameLevel->IsParallel())
		return false;
	CEntity* Entities[2] = {};
	for (u32 Index = 0; Index < Level().Objects.o_count(); ++Index)
	{
		CObject* Object = Level().Objects.o_get_by_iterator(Index);
		if (Object == nullptr)
			continue;
		if (CAI_Stalker* Stalker = Object->cast_stalker(); Stalker != nullptr && Stalker->g_Alive() && Entities[0] == nullptr)
			Entities[0] = Stalker;
		if (CBaseMonster* Monster = Object->cast_base_monster(); Monster != nullptr && Object->cast_stalker() == nullptr && Monster->g_Alive() && Entities[1] == nullptr)
			Entities[1] = Monster;
	}
	SELFTEST_CHECK(Entities[0] != nullptr, "the team guard requires a real stalker");
	if (Entities[0] == nullptr)
		return false;
	for (CEntity* Entity : Entities)
	{
		if (Entity == nullptr)
			continue;
		const int Team = Entity->g_Team();
		const float Health = Entity->GetfHealth();
		Entity->SetfHealth(0.f);
		Entity->ChangeTeam(Team + 1, Entity->g_Squad(), Entity->g_Group());
		SELFTEST_CHECK(Entity->g_Team() == Team, "a dead entity must not be moved to another team or re-registered in a squad");
		Entity->SetfHealth(Health);
		SELFTEST_CHECK(Entity->g_Alive(), "the test must restore the original entity health");
	}
	return true;
}

bool ValidateMonsterPreviousEnemyLifetimeForTest();

SELFTEST(monster_previous_enemy_lifetime, true)
{
	return ValidateMonsterPreviousEnemyLifetimeForTest();
}

SELFTEST(static_light_deactivation, true)
{
	return ::Render != nullptr && ::Render->ValidateStaticLightDeactivationForTest();
}

SELFTEST(killer_assignment_lifecycle, false)
{
	CSE_ALifeCreatureActor server("actor");
	server.ID = 0x12345;
	server.set_health(1.f);
	SELFTEST_CHECK(!server.assign_killer_id(0x42), "a live creature must reject an early network killer assignment");
	SELFTEST_CHECK(server.get_killer_id() == ALife::INVALID_OBJECT_ID, "a rejected assignment must not poison later saves");
	NET_Packet aliveSave;
	server.STATE_Write(aliveSave);

	CSE_ALifeCreatureActor legacyPoisoned("actor");
	legacyPoisoned.ID = 0x12346;
	legacyPoisoned.set_health(1.f);
	legacyPoisoned.set_killer_id(0x42);
	NET_Packet repairedSave;
	legacyPoisoned.STATE_Write(repairedSave);
	SELFTEST_CHECK(legacyPoisoned.get_killer_id() == ALife::INVALID_OBJECT_ID, "saving must canonicalize a stale live-creature killer from an old state transition");

	server.set_health(0.f);
	SELFTEST_CHECK(server.assign_killer_id(0x42), "the authoritative death path must retain its killer");
	SELFTEST_CHECK(server.get_killer_id() == 0x42, "the dead creature killer must be serialized");
	NET_Packet deadSave;
	server.STATE_Write(deadSave);

	u32 healthOffset = 0;
	u32 healthFields = 0;
	const u8 aliveHealth[] = { 0, 0, 128, 63 };
	const u8 zeroHealth[] = { 0, 0, 0, 0 };
	for (u32 index = 0; index + sizeof(aliveHealth) <= aliveSave.B.data.size(); ++index)
	{
		if (memcmp(aliveSave.B.data.data() + index, aliveHealth, sizeof(aliveHealth)) != 0 || memcmp(deadSave.B.data.data() + index, zeroHealth, sizeof(zeroHealth)) != 0)
			continue;
		healthOffset = index;
		++healthFields;
	}
	SELFTEST_CHECK(healthFields == 1, "the legacy packet must contain exactly one changed health field");
	memcpy(deadSave.B.data.data() + healthOffset, aliveHealth, sizeof(aliveHealth));
	NET_Packet legacyPacket;
	legacyPacket.w(deadSave.B.data.data(), deadSave.B.data.size());
	legacyPacket.read_start();
	CSE_ALifeCreatureActor legacy("actor");
	legacy.STATE_Read(legacyPacket, legacyPacket.B.data.size());
	SELFTEST_CHECK(legacy.get_health() == 1.f && legacy.get_killer_id() == ALife::INVALID_OBJECT_ID, "legacy loading must discard a stale killer instead of failing the next save");
	NET_Packet reserialized;
	legacy.STATE_Write(reserialized);

	SELFTEST_CHECK(server.assign_killer_id(ALife::INVALID_OBJECT_ID), "killer cleanup must remain valid after the retention interval");
	server.set_health(1.f);
	SELFTEST_CHECK(server.get_killer_id() == ALife::INVALID_OBJECT_ID, "a reused creature id must start without a stale killer");
	return true;
}

SELFTEST(actor_spawn_roundtrip, false)
{
	CSE_ALifeCreatureActor server("actor");
	server.o_Position.set(12.f, 34.f, 56.f);
	server.ID = 0x12345;
	server.set_health(1.f);
	server.s_flags.assign(M_SPAWN_UPDATE);
	server.m_holderID = ALife::INVALID_OBJECT_ID;
	server.mstate = 0;
	server.m_u16NumItems = 0;

	NET_Packet packet;
	server.Spawn_Write(packet, true);
	server.UPDATE_Write(packet);
	const u32 sizeOffset = SelfTestDetail::SpawnStateSizeOffset(packet);
	SELFTEST_CHECK(sizeOffset != 0, "spawn state size field must be found");
	u16 stateSize = 0;
	memcpy(&stateSize, packet.B.data.data() + sizeOffset, sizeof(stateSize));

	NET_Packet spawnOnly;
	spawnOnly.w(packet.B.data.data(), sizeOffset + stateSize);
	spawnOnly.read_start();
	CSE_ALifeCreatureActor spawnOnlyClient("actor");
	SELFTEST_CHECK(spawnOnlyClient.Spawn_Read(spawnOnly), "a state ending at the packet boundary must load without seeking past it");
	SELFTEST_CHECK(spawnOnly.r_eof(), "the exact-end state must leave the reader at packet end");

	const u8 extension[] = { 0xde, 0xad, 0xbe };
	NET_Packet extended;
	SELFTEST_CHECK(SelfTestDetail::RewriteSpawnState(packet, sizeOffset, sizeof(extension), extension, sizeof(extension), extended), "state extension must be constructed");
	CSE_ALifeCreatureActor client("actor");
	SELFTEST_CHECK(client.Spawn_Read(extended), "actor spawn header must load");
	SELFTEST_CHECK(extended.r_tell() == sizeOffset + stateSize + sizeof(extension), "unknown state extension bytes must be skipped before update data");
	client.UPDATE_Read(extended);
	Msg("* [selftest] actor spawn: expected [%.3f %.3f %.3f], actual [%.3f %.3f %.3f], remaining=%u",
		VPUSH(server.o_Position), VPUSH(client.o_Position), u32(extended.B.data.size()) - extended.r_tell());
	SELFTEST_CHECK(client.o_Position.similar(server.o_Position), "actor position must survive spawn and update");
	SELFTEST_CHECK(extended.r_eof(), "actor update left %u bytes", u32(extended.B.data.size()) - extended.r_tell());

	NET_Packet truncated;
	SELFTEST_CHECK(SelfTestDetail::RewriteSpawnState(packet, sizeOffset, -3, nullptr, 0, truncated), "truncated state must be constructed");
	CSE_ALifeCreatureActor truncatedClient("actor");
	SELFTEST_CHECK(!truncatedClient.Spawn_Read(truncated), "a state reader that consumes beyond the declared boundary must be rejected");

	NET_Packet oversized;
	SELFTEST_CHECK(SelfTestDetail::RewriteSpawnState(packet, sizeOffset, 256, nullptr, 0, oversized), "oversized state must be constructed");
	CSE_ALifeCreatureActor oversizedClient("actor");
	SELFTEST_CHECK(!oversizedClient.Spawn_Read(oversized), "a declared state beyond the packet must be rejected");
	return true;
}

SELFTEST(entity_save_version_bridge, false)
{
	class CEntitySaveProbe final : public CEntityAlive
	{
	public:
		CEntitySaveProbe()
		{
			_construct();
		}
		~CEntitySaveProbe() override
		{
			xr_delete(CEntity::m_entity_condition);
		}
		float ffGetFov() const override { return 0.f; }
		float ffGetRange() const override { return 0.f; }
		void HitSignal(float, Fvector&, CObject*, s16) override {}
	};

	CEntitySaveProbe source;
	source.SetWeaponModifier(WeaponModifier::eHitPowerCoeff, 1.75f);
	NET_Packet current;
	source.save(current);
	constexpr u32 AliveConditionSize = 18;
	const u32 conditionOffset = current.B.data.size() - source.WeaponModifierCoefficients.size() * sizeof(float) - AliveConditionSize;
	SELFTEST_CHECK(current.B.data.data()[conditionOffset] == 3, "new saves must carry condition version 1 after the physics state");

	CEntitySaveProbe restored;
	IReader currentReader(current.B.data.data(), current.B.data.size());
	restored.load(currentReader);
	SELFTEST_CHECK(currentReader.elapsed() == 0, "current entity save must be consumed completely");
	SELFTEST_CHECK(restored.GetWeaponModifier(WeaponModifier::eHitPowerCoeff) == 1.75f, "current modifier must round trip");

	NET_Packet legacy;
	legacy.w(current.B.data.data(), current.B.data.size() - source.WeaponModifierCoefficients.size() * sizeof(float));
	legacy.B.data.data()[conditionOffset] &= 1;
	CEntitySaveProbe legacyRestored;
	legacyRestored.SetWeaponModifier(WeaponModifier::eHitPowerCoeff, 4.f);
	IReader legacyReader(legacy.B.data.data(), legacy.B.data.size());
	legacyRestored.load(legacyReader);
	SELFTEST_CHECK(legacyReader.elapsed() == 0, "legacy entity save must be consumed completely");
	SELFTEST_CHECK(legacyRestored.conditions().SaveVersion() == 0, "legacy save must use version zero");
	for (const float coefficient : legacyRestored.WeaponModifierCoefficients)
	{
		SELFTEST_CHECK(coefficient == 1.0f, "legacy saves must retain the original default modifier");
	}
	return true;
}

SELFTEST(script_object_id_version_bridge, false)
{
	u8 data[sizeof(u32) + sizeof(u16)];
	constexpr u32 CurrentId = 0x12345678;
	constexpr u16 LegacyId = 0xfedc;
	memcpy(data, &CurrentId, sizeof(CurrentId));
	memcpy(data + sizeof(CurrentId), &LegacyId, sizeof(LegacyId));
	IReader reader(data, sizeof(data));
	SELFTEST_CHECK(reader.r_object_id() == CurrentId, "current script saves must read 32-bit object IDs");
	SELFTEST_CHECK(reader.tell() == sizeof(CurrentId), "current ID must consume exactly four bytes");
	reader.set_script_object_id_size(sizeof(u16));
	SELFTEST_CHECK(reader.r_object_id() == LegacyId, "legacy script saves must preserve 16-bit object IDs");
	SELFTEST_CHECK(reader.eof(), "both script ID representations must be consumed exactly");
	u16 LegacyInvalidId = u16(-1);
	IReader invalidReader(&LegacyInvalidId, sizeof(LegacyInvalidId));
	invalidReader.set_script_object_id_size(sizeof(u16));
	SELFTEST_CHECK(invalidReader.r_object_id() == u32(-1), "the legacy invalid ID must map to the current 32-bit sentinel");
	class CScriptBinderProbe final : public CScriptBinder
	{
	public:
		u32 ObjectIdSize() const { return m_object_id_size; }
	};
	CScriptBinderProbe binder;
	binder.set_client_data_version(SPAWN_VERSION_SCRIPT_U32_ID - 1);
	SELFTEST_CHECK(binder.ObjectIdSize() == sizeof(u16), "legacy spawn data must select 16-bit script IDs");
	binder.set_client_data_version(SPAWN_VERSION_SCRIPT_U32_ID);
	SELFTEST_CHECK(binder.ObjectIdSize() == sizeof(u32), "current spawn data must select 32-bit script IDs");

	CSE_ALifeCreatureActor original("actor");
	original.ID = 0;
	original.set_health(0.f);
	original.m_holderID = ALife::INVALID_OBJECT_ID;
	original.mstate = 0;
	original.m_u16NumItems = 0;
	original.client_data.resize(sizeof(CurrentId) + 1);
	memcpy(original.client_data.data(), &CurrentId, sizeof(CurrentId));
	original.client_data.back() = 0x5a;
	NET_Packet legacySpawn;
	{
		SpawnWrite::ScopedVersion legacyVersion(SPAWN_VERSION_HEADER_U32_ID);
		original.Spawn_Write(legacySpawn, true);
	}
	CSE_ALifeCreatureActor stored("actor");
	SELFTEST_CHECK(stored.Spawn_ReadWithOptions(legacySpawn, false), "legacy spawn must load");
	SELFTEST_CHECK(stored.m_client_data_version == SPAWN_VERSION_HEADER_U32_ID, "the embedded legacy payload version must survive loading");

	NET_Packet respawn;
	stored.Spawn_Write(respawn, true);
	CSE_ALifeCreatureActor restoredLegacy("actor");
	SELFTEST_CHECK(restoredLegacy.Spawn_Read(respawn), "current spawn headers must carry their embedded legacy payload version");
	SELFTEST_CHECK(restoredLegacy.m_wVersion == SPAWN_VERSION, "the runtime spawn header must be current");
	SELFTEST_CHECK(restoredLegacy.m_client_data_version == SPAWN_VERSION_HEADER_U32_ID, "upgrading a spawn header must not upgrade its untouched payload");
	SELFTEST_CHECK(0 == xr_strcmp(restoredLegacy.m_sCharacterProfile.c_str(), original.m_sCharacterProfile.c_str()), "the 32-bit native fields must remain aligned before the trader profile");
	binder.set_client_data_version(restoredLegacy.m_client_data_version);
	SELFTEST_CHECK(binder.ObjectIdSize() == sizeof(u32), "the binder must use the payload version, not the upgraded header version");
	IReader embeddedLegacy(restoredLegacy.client_data.data(), restoredLegacy.client_data.size());
	embeddedLegacy.set_script_object_id_size(binder.ObjectIdSize());
	SELFTEST_CHECK(embeddedLegacy.r_object_id() == CurrentId && embeddedLegacy.r_u8() == 0x5a && embeddedLegacy.eof(), "the legacy payload must remain byte-aligned after a current respawn");

	NET_Packet clientSave;
	clientSave.w_u16(sizeof(CurrentId) + 1);
	clientSave.w_u32(CurrentId);
	clientSave.w_u8(0x5a);
	stored.CSE_Abstract::load(clientSave);
	SELFTEST_CHECK(stored.m_client_data_version == SPAWN_VERSION, "a current client save must advance the embedded payload version");
	NET_Packet currentSpawn;
	stored.Spawn_Write(currentSpawn, true);
	CSE_ALifeCreatureActor restoredCurrent("actor");
	SELFTEST_CHECK(restoredCurrent.Spawn_Read(currentSpawn), "the current client payload must survive a respawn");
	SELFTEST_CHECK(restoredCurrent.m_client_data_version == SPAWN_VERSION, "the current payload version must round trip");
	IReader embeddedCurrent(restoredCurrent.client_data.data(), restoredCurrent.client_data.size());
	SELFTEST_CHECK(embeddedCurrent.r_object_id() == CurrentId && embeddedCurrent.r_u8() == 0x5a && embeddedCurrent.eof(), "the current payload must remain byte-aligned after a respawn");
	return true;
}

SELFTEST(scheduler_pending_cancellation, true)
{
	class CScheduleProbe final : public ISheduled
	{
	public:
		float shedule_Scale() override { return 1.f; }
		bool shedule_Needed() override { return false; }
		shared_str shedule_Name() const override { return "selftest_scheduler"; }
	};

	CSheduler Scheduler;
	Scheduler.Initialize();
	CScheduleProbe probe;
	Scheduler.Register(&probe);
	Scheduler.Unregister(&probe);
#ifdef DEBUG
	SELFTEST_CHECK(!Scheduler.Registered(&probe), "register/unregister before a pump must cancel both operations");
#endif
	Scheduler.internal_Registration();
#ifdef DEBUG
	SELFTEST_CHECK(!Scheduler.Registered(&probe), "the scheduler must not retain an expired registration");
#endif
	Scheduler.Destroy();
	return true;
}

SELFTEST(precache_light_cleanup, true)
{
	SELFTEST_CHECK(::Render != nullptr, "the real renderer is required");
	precache_light = ::Render->light_create();
	SELFTEST_CHECK(precache_light, "the renderer must create a precache light");
	precache_light->set_active(true);
	Device.ReleasePrecacheLight();
	SELFTEST_CHECK(!precache_light, "precache light must be released before renderer teardown");
	return true;
}

SELFTEST(local_transport_roundtrip, false)
{
	CTimer_paused* timer = Device.GetTimerGlobal();
	BaseClient client(timer);
	client.SetDirectConnection(false);
	MSYS_CONFIG config = {};
	config.sign1 = 0x12071980;
	config.sign2 = 0x26111975;
	client.ReceiveLocalPacket(&config, sizeof(config));
	SELFTEST_CHECK(client.net_isCompleted_Connect(), "local connection control must complete the client connection");
	NET_Packet challenge;
	challenge.w_begin(M_AUTH_CHALLENGE);
	client.ReceiveLocalPacket(challenge.B.data.data(), u32(challenge.B.data.size()));
	bool received = false;
	client.StartProcessQueue();
	if (NET_Packet* packet = client.net_msg_Retreive())
	{
		u16 type = 0;
		packet->r_begin(type);
		received = type == M_AUTH_CHALLENGE;
		client.net_msg_Release();
	}
	client.EndProcessQueue();
	SELFTEST_CHECK(received, "raw local packets must reach the client message queue without wire framing");
	return true;
}

SELFTEST(spawn_protocol_version_bridge, false)
{
	CSE_ALifeItemWeaponMagazined Server("wpn_ak74");
	Server.m_wVersion = 126;
	Server.ID = 0x12345;
	Server.s_flags.assign(M_SPAWN_UPDATE);
	Server.m_fCondition = 0.75f;
	Server.a_elapsed.MagazineElapsed = 17;
	Server.m_u8CurFireMode = 2;
	Server.misfire = TRUE;
	Server.rt_zoom_factor = 3.25f;
	Server.cur_scope = 1;
	Server.chamber_ammo_type = 1;
	Server.a_chamber_elapsed = 9;

	NET_Packet Packet;
	Server.Spawn_Write(Packet, true);
	Server.UPDATE_Write(Packet);

	NET_Packet LegacySpawn;
	LegacySpawn.construct(Packet.B.data.data(), Packet.w_tell());
	NET_Packet Header;
	Header.construct(LegacySpawn.B.data.data(), LegacySpawn.B.data.size());
	u16 Message;
	Header.r_begin(Message);
	shared_str Name;
	Header.r_stringZ(Name);
	Header.r_stringZ(Name);
	Header.r_advance(2 + 24 + 2 + 6 + 2);
	const u32 VersionOffset = Header.r_tell();
	const u16 LegacyVersion = 126;
	memcpy(LegacySpawn.B.data.data() + VersionOffset, &LegacyVersion, sizeof(LegacyVersion));
	memmove(LegacySpawn.B.data.data() + VersionOffset + 2, LegacySpawn.B.data.data() + VersionOffset + 10, Packet.w_tell() - VersionOffset - 10);
	LegacySpawn.B.data.resize(Packet.w_tell() - 8);
	const u32 SizeOffset = SelfTestDetail::SpawnStateSizeOffset(Packet);
	SELFTEST_CHECK(SizeOffset >= 8, "current spawn state size field must be found");
	const u32 LegacySizeOffset = SizeOffset - 8;
	u16 StateSize = 0;
	memcpy(&StateSize, LegacySpawn.B.data.data() + LegacySizeOffset, sizeof(StateSize));
	constexpr u32 BaseAlifeStateSize = 27;
	const u32 ScriptStoryOffset = LegacySizeOffset + sizeof(u16) + BaseAlifeStateSize;
	SELFTEST_CHECK(ScriptStoryOffset < LegacySpawn.B.data.size() && LegacySpawn.B.data.data()[ScriptStoryOffset] == 0, "the current script-story field must precede the visual");
	memmove(LegacySpawn.B.data.data() + ScriptStoryOffset, LegacySpawn.B.data.data() + ScriptStoryOffset + 1, LegacySpawn.B.data.size() - ScriptStoryOffset - 1);
	LegacySpawn.B.data.resize(LegacySpawn.B.data.size() - 1);
	const u16 LegacyStateSize = StateSize - 1;
	memcpy(LegacySpawn.B.data.data() + LegacySizeOffset, &LegacyStateSize, sizeof(LegacyStateSize));
	CSE_ALifeItemWeaponMagazined Migrated("wpn_ak74");
	SELFTEST_CHECK(Migrated.Spawn_Read(LegacySpawn), "legacy saved state must be readable");
	SELFTEST_CHECK(Migrated.m_wVersion == SPAWN_VERSION, "saved-state version must not leak into runtime updates");
	NET_Packet CurrentUpdate;
	Server.UPDATE_Write(CurrentUpdate);
	Migrated.UPDATE_Read(CurrentUpdate);
	SELFTEST_CHECK(CurrentUpdate.r_eof(), "migrated server must consume the full current update");

	CSE_ALifeItemWeaponMagazined FileObject("wpn_ak74");
	SELFTEST_CHECK(FileObject.Spawn_ReadWithOptions(LegacySpawn, false), "file wrapper must read legacy saved state");
	SELFTEST_CHECK(FileObject.m_wVersion == LegacyVersion, "file wrapper must retain the legacy version for its update");
	NET_Packet LegacyUpdate;
	{
		SpawnWrite::ScopedVersion legacyUpdateVersion(LegacyVersion);
		Server.UPDATE_Write(LegacyUpdate);
	}
	LegacyUpdate.B.data.resize(LegacyUpdate.B.data.size() - (sizeof(u8) + sizeof(float) + 2 * sizeof(u8) + sizeof(u16)));
	FileObject.UPDATE_Read(LegacyUpdate);
	SELFTEST_CHECK(LegacyUpdate.r_eof(), "legacy update was not consumed with its own version");
	FileObject.m_wVersion = SPAWN_VERSION;
	NET_Packet PromotedUpdate;
	Server.UPDATE_Write(PromotedUpdate);
	FileObject.UPDATE_Read(PromotedUpdate);
	SELFTEST_CHECK(PromotedUpdate.r_eof(), "promoted file object must consume current updates");

	CSE_ALifeItemWeaponMagazined Client("wpn_ak74");
	SELFTEST_CHECK(Client.Spawn_Read(Packet), "spawn header must be readable");
	Msg("* [selftest] spawn protocol: server version %u, client version %u, packet %u bytes, update offset %u", Server.m_wVersion, Client.m_wVersion, u32(Packet.B.data.size()), Packet.r_tell());
	SELFTEST_CHECK(Client.m_wVersion == SPAWN_VERSION, "network version must replace the level-file version");
	SELFTEST_CHECK(Client.ID == Server.ID, "spawn ID mismatch");
	Client.UPDATE_Read(Packet);
	SELFTEST_CHECK(Packet.r_eof(), "update reader left %u of %u bytes", u32(Packet.B.data.size()) - Packet.r_tell(), u32(Packet.B.data.size()));
	SELFTEST_CHECK(Client.a_elapsed.MagazineElapsed == 17, "magazine data mismatch");
	SELFTEST_CHECK(Client.m_u8CurFireMode == 2, "fire mode mismatch");
	SELFTEST_CHECK(Client.misfire != FALSE && Client.rt_zoom_factor == 3.25f, "current-version weapon fields were not read");
	SELFTEST_CHECK(Client.cur_scope == 1 && Client.chamber_ammo_type == 1 && Client.a_chamber_elapsed == 9, "weapon update tail mismatch");
	return true;
}

SELFTEST(spawn_v134_legacy_ids, false)
{
	CSE_ALifeDynamicObject server("actor");
	server.ID = 0x12345;
	server.m_tGraphID = 7;
	server.m_script_story_ID = "";
	server.s_flags.assign(M_SPAWN_UPDATE);
	NET_Packet packet;
	server.Spawn_Write(packet, true);
	server.UPDATE_Write(packet);

	const u32 sizeOffset = SelfTestDetail::SpawnStateSizeOffset(packet);
	SELFTEST_CHECK(sizeOffset != 0, "current spawn state size field must be found");
	u16 stateSize = 0;
	memcpy(&stateSize, packet.B.data.data() + sizeOffset, sizeof(stateSize));
	SELFTEST_CHECK(sizeOffset + stateSize == packet.B.data.size(), "test state must have an empty script-story terminator");
	SELFTEST_CHECK(packet.B.data.data()[sizeOffset + stateSize - 1] == 0, "empty script-story id must terminate the legacy state");

	constexpr u16 LegacyVersion = 134;
	NET_Packet adjusted;
	{
		SpawnWrite::ScopedVersion legacyWriter(LegacyVersion);
		server.Spawn_Write(adjusted, true);
	}
	const u16 adjustedStateSize = stateSize - 1;
	const u32 legacySizeOffset = sizeOffset - sizeof(u16);
	memcpy(adjusted.B.data.data() + legacySizeOffset, &adjustedStateSize, sizeof(adjustedStateSize));

	CSE_ALifeDynamicObject loaded("actor");
	SELFTEST_CHECK(loaded.Spawn_ReadWithOptions(adjusted, false), "version 134 high-word IDs must be read");
	SELFTEST_CHECK(loaded.m_wVersion == LegacyVersion, "the saved version must be retained for the adjacent update");
	SELFTEST_CHECK(loaded.ID == server.ID, "the 32-bit actor ID must survive version 134 loading");
	SELFTEST_CHECK(loaded.m_tGraphID == server.m_tGraphID, "the actor graph vertex must not be shifted");
	SELFTEST_CHECK(adjusted.r_eof(), "the legacy spawn must consume its complete packet: pos=%u size=%u expected=%u", adjusted.r_tell(), u32(adjusted.B.data.size()), legacySizeOffset + adjustedStateSize);
	return true;
}

SELFTEST(saved_game_file_metadata, false)
{
	constexpr char SaveName[] = "_selftest_быстрое_сохранение_[1]";
	string_path FileName;
	CSavedGameWrapper::saved_game_full_name(SaveName, FileName, IXRAY_DEF_SAVE_EXTENSION);
	struct SSaveFileCleanup
	{
		string_path Path;
		~SSaveFileCleanup()
		{
			FS.file_delete(Path);
		}
	} Cleanup = {};
	xr_strcpy(Cleanup.Path, FileName);

	IWriter* Writer = FS.w_open(FileName);
	SELFTEST_CHECK(Writer != nullptr && Writer->valid(), "the isolated Unicode quicksave fixture must be writable");
	constexpr char Payload[] = "quicksave";
	Writer->w(Payload, sizeof(Payload));
	FS.w_close(Writer, true);

	time_t MetadataTime = 0;
	const size_t MetadataSize = Platform::Stat(FileName, MetadataTime);
	SELFTEST_CHECK(MetadataSize == sizeof(Payload) && MetadataTime != 0, "Unicode quicksave metadata must match the written file");
	std::error_code Error;
	const std::filesystem::path DiskPath(Platform::ANSI_TO_TCHAR_U8(FileName));
	const time_t DiskTime = xr_chrono_to_time_t(std::filesystem::last_write_time(DiskPath, Error));
	SELFTEST_CHECK(!Error, "the operating system must provide the quicksave modification time: %s", Error.message().c_str());

	string128 Mask;
	xr_strconcat(Mask, SaveName, IXRAY_DEF_SAVE_EXTENSION);
	FS_FileSet Files;
	FS.file_list(Files, "$game_saves$", FS_ListFiles | FS_RootOnly, Mask);
	SELFTEST_CHECK(Files.size() == 1, "the quicksave must be registered under its exact Unicode name");
	const time_t RegisteredTime = Files.begin()->time_write;
	SELFTEST_CHECK(RegisteredTime != 0 && std::abs(std::difftime(RegisteredTime, DiskTime)) <= 2.0, "the VFS must not turn a Cyrillic quicksave timestamp into the Unix epoch");

	CScriptEngine* Script = ai().get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the stock load-dialog check requires the primary Lua VM");
	Script->process_file_if_exists("ui_load_dialog", true);
	const luabind::object Globals = luabind::get_globals(Script->lua());
	const luabind::object Dialog = Globals["ui_load_dialog"];
	SELFTEST_CHECK(Dialog.type() == LUA_TTABLE && Dialog["file_data"].type() == LUA_TFUNCTION, "the stock load-dialog module must expose file_data");
	try
	{
		const xr_string InvalidPreview = static_cast<const char*>(luabind::call_function<const char*>(Dialog["file_data"], SaveName));
		const xr_string ExpectedError = g_pStringTable->translate("ui_st_invalid_saved_game").c_str();
		SELFTEST_CHECK(InvalidPreview == ExpectedError, "an invalid quicksave must be rejected before constructing its wrapper");
	}
	catch (const std::exception& Exception)
	{
		Msg("! [selftest] invalid load-dialog preview failed: %s", Exception.what());
		return false;
	}

	FS.file_delete(FileName);
	SELFTEST_CHECK(!FS.exist(FileName) && !std::filesystem::exists(DiskPath, Error), "deleting a quicksave must remove both its file and VFS entry");
	SELFTEST_CHECK(!CSavedGameWrapper::saved_game_exist(SaveName) && !CSavedGameWrapper::valid_saved_game(SaveName), "a deleted quicksave must not be considered loadable");
	SELFTEST_CHECK(!CSavedGameWrapper::saved_game_exist(nullptr) && !CSavedGameWrapper::valid_saved_game(nullptr), "an absent save name must be rejected safely");
	CSavedGameWrapper Missing(SaveName);
	SELFTEST_CHECK(Missing.level_id() == GameGraph::_LEVEL_ID(-1) && Missing.actor_health() == 1.f && !Missing.level_name()[0] && Missing.game_time() != 0, "a missing quicksave must have deterministic fallback metadata without a null-reader dereference");
	try
	{
		const xr_string MissingPreview = static_cast<const char*>(luabind::call_function<const char*>(Dialog["file_data"], SaveName));
		SELFTEST_CHECK(MissingPreview == "no file data", "the stock load dialog must accept a deleted save without opening a null reader");
	}
	catch (const std::exception& Exception)
	{
		Msg("! [selftest] missing load-dialog preview failed: %s", Exception.what());
		return false;
	}
	MetadataTime = 123;
	SELFTEST_CHECK(Platform::Stat(FileName, MetadataTime) == size_t(-1) && MetadataTime == 0, "a failed stat must be reported instead of publishing uninitialized metadata");
	return true;
}

SELFTEST(saved_game_dialog_lifecycle, false)
{
	constexpr char SourceName[] = "_selftest_quicksave_source";
	constexpr char FirstName[] = "_selftest_быстрое_сохранение_[1]";
	constexpr char SecondName[] = "_selftest_быстрое_сохранение_[2]";
	SELFTEST_CHECK(CSavedGameWrapper::valid_saved_game(SourceName), "run the stock new-game/save scenario before the dialog lifecycle test");
	string_path SourcePath;
	CSavedGameWrapper::saved_game_full_name(SourceName, SourcePath, IXRAY_DEF_SAVE_EXTENSION);
	struct SDialogFixtureCleanup
	{
		string_path Paths[2] = {};
		~SDialogFixtureCleanup()
		{
			for (const auto& Path : Paths)
			{
				if (Path[0])
					FS.file_delete(Path);
			}
		}
	} Cleanup;
	CSavedGameWrapper::saved_game_full_name(FirstName, Cleanup.Paths[0], IXRAY_DEF_SAVE_EXTENSION);
	CSavedGameWrapper::saved_game_full_name(SecondName, Cleanup.Paths[1], IXRAY_DEF_SAVE_EXTENSION);
	const auto CopySave = [&SourcePath](const char* Destination)
	{
		IReader* Reader = FS.r_open(SourcePath);
		if (Reader == nullptr || Reader->length() <= 0 || Reader->length() >= intptr_t(u32(-1)))
		{
			FS.r_close(Reader);
			return false;
		}
		IWriter* Writer = FS.w_open(Destination);
		if (Writer == nullptr || !Writer->valid())
		{
			FS.w_close(Writer);
			FS.r_close(Reader);
			return false;
		}
		Writer->w(Reader->pointer(), u32(Reader->length()));
		FS.w_close(Writer, true);
		FS.r_close(Reader);
		return true;
	};
	SELFTEST_CHECK(CopySave(Cleanup.Paths[0]) && CopySave(Cleanup.Paths[1]), "the dialog test must create two isolated copies of a real save");
	SELFTEST_CHECK(CSavedGameWrapper::valid_saved_game(FirstName) && CSavedGameWrapper::valid_saved_game(SecondName), "both dialog fixtures must retain the stock save format");
	CMainMenu* Menu = MainMenu();
	SELFTEST_CHECK(Menu != nullptr, "the real load dialog requires the main-menu holder");
	struct SMainMenuRestore
	{
		CMainMenu* Menu;
		bool WasActive;
		bool WasPaused;
		~SMainMenuRestore()
		{
			if (!WasActive && Menu->IsActive())
				Menu->Activate(false);
			Device.Pause(WasPaused, true, false, "selftest_restore");
		}
	} MenuRestore{ Menu, Menu->IsActive(), Device.Paused() };
	if (!MenuRestore.WasActive)
		Menu->Activate(true);
	SELFTEST_CHECK(Menu->IsActive(), "the real load dialog requires an activated main-menu holder");
	CScriptEngine* Script = ai().get_script_engine();
	SELFTEST_CHECK(Script != nullptr, "the dialog lifecycle check requires the primary Lua VM");
	Script->process_file_if_exists("ui_load_dialog", true);
	lua_State* State = Script->lua();
	const int Stack = lua_gettop(State);
	lua_pushstring(State, FirstName);
	lua_setglobal(State, "_selftest_first_save");
	lua_pushstring(State, SecondName);
	lua_setglobal(State, "_selftest_second_save");
	constexpr char Fixture[] = R"Lua(
local dialog = ui_load_dialog.load_dialog()
local list
local function select_save(name)
	for index = 0, list:GetSize() - 1 do
		local item = list:GetItemByIndex(index)
		if item.fn:GetText() == name then
			list:SetSelectedIndex(index)
			return true
		end
	end
	return false
end
local ok, message = xpcall(function()
	dialog:FillList()
	dialog:ShowDialog(true)
	list = dialog.list_box
	assert(select_save(_selftest_first_save), "first save is not selectable")
	dialog:OnButton_del_clicked()
	dialog:OnMsgYes()
	assert(not valid_saved_game(_selftest_first_save), "deleted save is still valid")
	assert(select_save(_selftest_second_save), "remaining save is not selectable")
	dialog:OnListItemClicked()
	local preview = ui_load_dialog.file_data(_selftest_second_save)
	assert(string.find(preview, game.translate_string("ui_inv_time"), 1, true), "remaining save has no game-time metadata")
end, debug.traceback)
dialog.message_box:HideDialog()
dialog:HideDialog()
if not ok then
	error(message, 0)
end
return true
)Lua";
	const int LoadResult = luaL_loadbuffer(State, Fixture, sizeof(Fixture) - 1, "@saved_game_dialog_lifecycle");
	const int CallResult = LoadResult == 0 ? lua_pcall(State, 0, 1, 0) : LoadResult;
	const bool Succeeded = CallResult == 0 && lua_toboolean(State, -1) != 0;
	if (!Succeeded)
	{
		const char* Message = lua_tostring(State, -1);
		Msg("! [selftest] real load-dialog lifecycle failed: %s", Message != nullptr ? Message : "no Lua error text");
	}
	lua_pushnil(State);
	lua_setglobal(State, "_selftest_first_save");
	lua_pushnil(State);
	lua_setglobal(State, "_selftest_second_save");
	lua_settop(State, Stack);
	SELFTEST_CHECK(Succeeded, "the real load dialog must delete the first save and preview the second without errors");
	SELFTEST_CHECK(!CSavedGameWrapper::saved_game_exist(FirstName) && CSavedGameWrapper::valid_saved_game(SecondName), "only the selected fixture may be deleted; the remaining save must stay valid");
	return true;
}

SELFTEST(saved_game_wrapper, false)
{
	if (!CSavedGameWrapper::saved_game_exist("viewer_parallel_autosave"))
	{
		Msg("* [selftest] saved_game_wrapper: optional viewer_parallel_autosave is absent, skipped");
		return true;
	}
	CSavedGameWrapper wrapper("viewer_parallel_autosave");
	Msg("* [selftest] saved_game_wrapper: level=%s, id=%d", wrapper.level_name(), wrapper.level_id());
	SELFTEST_CHECK(wrapper.level_id() != GameGraph::_LEVEL_ID(-1), "saved actor graph mapping must be valid");
	SELFTEST_CHECK(0 == xr_strcmp(wrapper.level_name(), "zaton"), "the controlled save must map to zaton");
	return true;
}

SELFTEST(inventory_open_smoke, true)
{
	CActor* CurrentActor = Actor();
	SELFTEST_CHECK(CurrentActor != nullptr && CurrentActor->g_Alive(), "the inventory smoke check requires a live local actor");
	CUIGameCustom* UserInterface = CurrentGameUI();
	SELFTEST_CHECK(UserInterface != nullptr, "the inventory smoke check requires the stock game UI");
	CObject* CurrentEntity = Level().CurrentEntity();
	if (CurrentEntity == nullptr)
	{
		CurrentEntity = Level().CurrentViewEntity();
	}
	CInventoryOwner* ExpectedOwner = CurrentEntity != nullptr ? CurrentEntity->cast_inventory_owner() : nullptr;
	SELFTEST_CHECK(ExpectedOwner != nullptr, "the stock inventory check requires a current inventory owner");
	CUIInventoryWnd* Inventory = UserInterface->ActorMenu() == nullptr ? UserInterface->InventoryWnd() : nullptr;
	for (u32 Iteration = 0; Iteration < 2; ++Iteration)
	{
		if (Inventory != nullptr)
		{
			SELFTEST_CHECK(Inventory->GetInventoryOwner() == ExpectedOwner, "the inventory owner must be resolved before the first Show call");
		}
		const bool Opened = UserInterface->ShowActorMenu();
		bool OwnerBound = true;
		bool IsShown = true;
		if (Inventory != nullptr)
		{
			OwnerBound = Inventory->GetInventoryOwner() == ExpectedOwner;
			IsShown = Inventory->IsShown();
			Inventory->Update();
			Inventory->UpdateActor();
		}
		UserInterface->HideActorMenu();
		SELFTEST_CHECK(Opened && OwnerBound && IsShown, "the stock inventory must open, bind the current owner, update and close twice");
	}
	return true;
}

namespace LevelSelfTestFixture
{
	void PumpStockMessages()
	{
		Level().ClientReceive();
		Level().ProcessGameEvents();
	}

	CGameObject* SpawnStockObject(const char* Section, const Fvector& Position, u32 LevelVertex, ALife::_OBJECT_ID ParentId, ALife::_OBJECT_ID& SpawnedId, u8 RestrictorType = u8(-1),
		const CSE_ALifeSpaceRestrictor* ShapeSource = nullptr)
	{
		SpawnedId = ALife::INVALID_OBJECT_ID;
		xrServer* Server = Level().Server;
		if (Server == nullptr || Server->game == nullptr || Section == nullptr || !pSettings->section_exist(Section))
		{
			Msg("! [selftest] stock fixture '%s': server=%p game=%p section=%d", Section != nullptr ? Section : "<null>", Server, Server != nullptr ? Server->game : nullptr, Section != nullptr && pSettings->section_exist(Section));
			return nullptr;
		}
		ClientID Client = Level().GetClientID();
		if (Client.value() == 0 && Server->GetServerClient() != nullptr)
			Client = Server->GetServerClient()->ID;
		CSE_Abstract* Entity = Level().spawn_item(Section, Position, LevelVertex, ParentId, true);
		if (Entity == nullptr)
		{
			Msg("! [selftest] stock fixture '%s': the factory could not create the entity", Section);
			return nullptr;
		}
		if (RestrictorType != u8(-1))
		{
			CSE_ALifeSpaceRestrictor* Restrictor = smart_cast<CSE_ALifeSpaceRestrictor*>(Entity);
			if (Restrictor == nullptr)
			{
				Msg("! [selftest] stock fixture '%s': the entity is not a space restrictor", Section);
				F_entity_Destroy(Entity);
				return nullptr;
			}
			Restrictor->m_space_restrictor_type = RestrictorType;
			if (ShapeSource != nullptr)
				Restrictor->shapes = ShapeSource->shapes;
		}
		Entity = Server->game->spawn_end(Entity, Client);
		if (Entity == nullptr)
		{
			Msg("! [selftest] stock fixture '%s': the server rejected spawn for client %u", Section, Client.value());
			return nullptr;
		}
		SpawnedId = Entity->ID;
		Level().net_Update();
		const auto WaitStart = std::chrono::steady_clock::now();
		CObject* ClientObject = nullptr;
		while (ClientObject == nullptr && std::chrono::steady_clock::now() - WaitStart < std::chrono::seconds(10))
		{
			PumpStockMessages();
			ClientObject = Level().Objects.net_Find(Entity->ID);
			if (ClientObject == nullptr)
				std::this_thread::sleep_for(std::chrono::milliseconds(1));
		}
		if (ClientObject == nullptr && !Level().HasPendingGameEvents())
		{
			NET_Packet SpawnPacket;
			if (EngineExternal()[EEngineExternalSystem::AdvancedSerialization])
				SaveObjectNetPacketHelper::PrepareLocalSpawnPacket(SpawnPacket, *Entity);
			else
				Entity->Spawn_Write(SpawnPacket, true);
			u16 SpawnType = 0;
			SpawnPacket.r_begin(SpawnType);
			Level().ProcessPacket(M_SPAWN, SpawnPacket, ALife::INVALID_OBJECT_ID, 0);
			if (Level().Objects.net_Find(Entity->ID) == nullptr)
				Level().Objects.Update(true);
			ClientObject = Level().Objects.net_Find(Entity->ID);
		}
		Msg("* [selftest] stock fixture '%s': entity=%u client=%p", Section, SpawnedId, ClientObject);
		return ClientObject != nullptr ? ClientObject->cast_game_object() : nullptr;
	}

	struct SServerObjectCleanup
	{
		xrServer* Server = nullptr;
		ALife::_OBJECT_ID Id = ALife::INVALID_OBJECT_ID;
		bool AlifeOwned = false;
		SServerObjectCleanup() = default;
		SServerObjectCleanup(const SServerObjectCleanup&) = delete;
		SServerObjectCleanup& operator=(const SServerObjectCleanup&) = delete;
		~SServerObjectCleanup()
		{
			(void)Release();
		}
		bool Release()
		{
			if (Server == nullptr)
				return true;
			xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
			const bool NeedsAlifeRelease = AlifeOwned;
			CSE_Abstract* Entity = Server->ID_to_entity(Id);
			if (AlifeOwned)
			{
				if (Entity != nullptr && ai().get_alife() == nullptr)
				{
					Msg("! [selftest] ALife fixture %u cannot be released without its simulator", Id);
					Server = nullptr;
					AlifeOwned = false;
					return false;
				}
				if (Entity != nullptr)
				{
					const CSE_ALifeObject* AlifeObject = Entity->cast_alife_object();
					if (AlifeObject != nullptr && !AlifeObject->m_bOnline)
					{
						ai().get_alife()->release(Entity, true);
					}
					else
					{
						NET_Packet Destroy;
						Destroy.w_begin(M_EVENT);
						Destroy.w_u32(Level().timeServer());
						Destroy.w_u16(GE_DESTROY);
						Destroy << Id;
						Level().Send(Destroy, net_flags(true, true));
						Level().net_Update();
						PumpStockMessages();
					}
				}
				AlifeOwned = false;
				Entity = Server->ID_to_entity(Id);
			}
			if (Entity != nullptr && Entity->ID_Parent != ALife::INVALID_OBJECT_ID)
			{
				NET_Packet Reject;
				CGameObject::u_EventGen(Reject, GE_OWNERSHIP_REJECT, Entity->ID_Parent);
				Reject << Entity->ID;
				Level().Send(Reject, net_flags(true, true));
				Level().net_Update();
				PumpStockMessages();
				Entity = Server->ID_to_entity(Id);
			}
			if (Entity != nullptr && Entity->ID_Parent != ALife::INVALID_OBJECT_ID)
			{
				Msg("! [selftest] fixture %u was not detached from parent %u", Id, Entity->ID_Parent);
				Server = nullptr;
				return false;
			}
			if (Entity != nullptr)
				Server->Perform_destroy(Entity, net_flags(true, true));
			Level().net_Update();
			PumpStockMessages();
			Level().Objects.Update(true);
			const CObject* ClientObject = Level().Objects.net_Find(Id);
			const bool RegistryRemoved = !NeedsAlifeRelease || (ai().get_alife() != nullptr && ai().alife().objects().object(Id, true) == nullptr);
			const bool Removed = RegistryRemoved && Server->ID_to_entity(Id) == nullptr && (ClientObject == nullptr || ClientObject->getDestroy());
			if (!Removed)
				Msg("! [selftest] fixture %u was not removed: server=%p client=%p destroy=%d registry=%d pending=%d postponed=%zu", Id, Server->ID_to_entity(Id), ClientObject,
					ClientObject != nullptr && ClientObject->getDestroy(), RegistryRemoved, Level().HasPendingGameEvents(), Level().m_postponedPackets.size());
			Server = nullptr;
			return Removed;
		}
	};

	CGameObject* SpawnStockAlifeMonster(const Fvector& Position, u32 LevelVertex, GameGraph::_GRAPH_ID GameVertex, SServerObjectCleanup& Cleanup)
	{
		Cleanup.Server = Level().Server;
		if (Cleanup.Server == nullptr || Cleanup.Server->game == nullptr || ai().get_alife() == nullptr || !pSettings->section_exist("m_dog_e"))
			return nullptr;
		CSE_Abstract* Entity = ai().get_alife()->spawn_item("m_dog_e", Position, LevelVertex, GameVertex, ALife::INVALID_OBJECT_ID);
		CSE_ALifeDynamicObject* Dynamic = Entity != nullptr ? Entity->cast_alife_dynamic_object() : nullptr;
		if (Dynamic == nullptr)
			return nullptr;
		Cleanup.Id = Entity->ID;
		Cleanup.AlifeOwned = true;
		Dynamic->switch_online();
		Level().net_Update();
		CObject* ClientObject = nullptr;
		const auto WaitStart = std::chrono::steady_clock::now();
		while (ClientObject == nullptr && std::chrono::steady_clock::now() - WaitStart < std::chrono::seconds(10))
		{
			PumpStockMessages();
			ClientObject = Level().Objects.net_Find(Cleanup.Id);
			if (ClientObject == nullptr)
				std::this_thread::sleep_for(std::chrono::milliseconds(1));
		}
		Msg("* [selftest] stock ALife monster: entity=%u client=%p", Cleanup.Id, ClientObject);
		return ClientObject != nullptr ? ClientObject->cast_game_object() : nullptr;
	}
}

bool ValidateMonsterPreviousEnemyLifetimeForTest()
{
	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel(), "the previous-enemy fixture requires the ordinary primary level");
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	CBaseMonster* Monster = nullptr;
	CEntityAlive* RemovedEnemy = nullptr;
	for (u32 Index = 0; Index < Level().Objects.o_count(); ++Index)
	{
		CObject* Object = Level().Objects.o_get_by_iterator(Index);
		if (Object == nullptr)
			continue;
		if (CBaseMonster* Candidate = Object->cast_base_monster(); Candidate != nullptr && Object->cast_stalker() == nullptr && Candidate->g_Alive() && Monster == nullptr)
			Monster = Candidate;
		if (CEntityAlive* Candidate = Object->cast_entity_alive(); Candidate != nullptr && Object->cast_stalker() != nullptr && Candidate->g_Alive() && RemovedEnemy == nullptr)
			RemovedEnemy = Candidate;
	}
	SELFTEST_CHECK(RemovedEnemy != nullptr, "the previous-enemy fixture requires an independent live stalker");
	LevelSelfTestFixture::SServerObjectCleanup Cleanup;
	if (Monster == nullptr && RemovedEnemy != nullptr)
	{
		CGameObject* Spawned = LevelSelfTestFixture::SpawnStockAlifeMonster(RemovedEnemy->Position(), RemovedEnemy->ai_location().level_vertex_id(), RemovedEnemy->ai_location().game_vertex_id(), Cleanup);
		Monster = Spawned != nullptr ? Spawned->cast_base_monster() : nullptr;
	}
	SELFTEST_CHECK(Monster != nullptr && Monster->g_Alive(), "the stock ALife path must provide a real live monster on every platform");
	const bool Passed = Monster->EnemyMan.ValidatePreviousEnemyRemovalForTest(*RemovedEnemy);
	return Cleanup.Release() && Passed;
}

SELFTEST(monster_enemy_registry_lifetime, true)
{
	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel(), "the enemy-registry fixture requires the ordinary primary level");
	CActor* Player = Actor();
	SELFTEST_CHECK(Player != nullptr, "the enemy-registry fixture requires the primary actor");
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	LevelSelfTestFixture::SServerObjectCleanup CleanupAttacker;
	LevelSelfTestFixture::SServerObjectCleanup CleanupEnemy;
	CGameObject* AttackerObject = LevelSelfTestFixture::SpawnStockAlifeMonster(Player->Position(), Player->ai_location().level_vertex_id(), Player->ai_location().game_vertex_id(), CleanupAttacker);
	CGameObject* EnemyObject = LevelSelfTestFixture::SpawnStockAlifeMonster(Player->Position(), Player->ai_location().level_vertex_id(), Player->ai_location().game_vertex_id(), CleanupEnemy);
	CBaseMonster* Monster = AttackerObject != nullptr ? AttackerObject->cast_base_monster() : nullptr;
	CEntityAlive* Enemy = EnemyObject != nullptr ? EnemyObject->cast_entity_alive() : nullptr;
	SELFTEST_CHECK(Monster != nullptr && Enemy != nullptr, "the enemy-registry fixture requires two real ALife-spawned dogs");
	Monster->EnemyMan.force_enemy(Enemy);
	Monster->EnemyMan.script_enemy(*Enemy);
	SELFTEST_CHECK(Monster->EnemyMan.get_enemy() == Enemy && Monster->EnemyMan.get_script_enemy() == Enemy, "live selected and scripted enemies must resolve through the owning level");
	CMonsterEnemyManager RetainedState = Monster->EnemyMan;
	SELFTEST_CHECK(CleanupEnemy.Release(), "the enemy-registry fixture must use ordinary server and client teardown");
	Monster->EnemyMan = RetainedState;
	Monster->EnemyMan.ResetEnemySharingState(true);
	SELFTEST_CHECK(Monster->EnemyMan.get_script_enemy() == nullptr, "a scripted enemy ID must not resolve after registry removal, even without a timely unlink");
	SELFTEST_CHECK(Monster->EnemyMan.get_enemy() == nullptr, "a selected enemy ID must not resolve after registry removal, even without a timely unlink");
	SELFTEST_CHECK(!Monster->IsEnemyInCar(), "a removed target must not be cast through a stale enemy pointer");
	Monster->EnemyMan.update();
	const Fvector& LastKnownPosition = Monster->EnemyMan.GetTrackingPosition();
	SELFTEST_CHECK(std::isfinite(LastKnownPosition.x) && std::isfinite(LastKnownPosition.y) && std::isfinite(LastKnownPosition.z), "last-known enemy position must remain usable after target removal");
	return CleanupAttacker.Release() && CleanupEnemy.Release();
}

SELFTEST(monster_squad_leader_removal, true)
{
	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel(), "the monster-squad fixture requires the ordinary primary level");
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	CAI_Stalker* Stalker = nullptr;
	for (u32 Index = 0; Index < Level().Objects.o_count(); ++Index)
	{
		CObject* Object = Level().Objects.o_get_by_iterator(Index);
		if (Object == nullptr)
		{
			continue;
		}
		CAI_Stalker* Candidate = Object->cast_stalker();
		if (Candidate != nullptr && Candidate->g_Alive())
		{
			Stalker = Candidate;
			break;
		}
	}
	SELFTEST_CHECK(Stalker != nullptr, "the monster-squad fixture requires a live stalker");
	LevelSelfTestFixture::SServerObjectCleanup Cleanup;
	CGameObject* Spawned = LevelSelfTestFixture::SpawnStockAlifeMonster(Stalker->Position(), Stalker->ai_location().level_vertex_id(), Stalker->ai_location().game_vertex_id(), Cleanup);
	CBaseMonster* Monster = Spawned != nullptr ? Spawned->cast_base_monster() : nullptr;
	SELFTEST_CHECK(Monster != nullptr && Monster->g_Alive(), "the monster-squad fixture requires a real ALife-spawned monster");
	CMonsterSquad Squad;
	Squad.RegisterMember(Monster);
	Squad.RegisterMember(Stalker);
	SMemberGoal Rest;
	Rest.type = MG_Rest;
	Rest.entity = nullptr;
	Rest.position = Stalker->Position();
	Rest.node = Stalker->ai_location().level_vertex_id();
	Squad.UpdateGoal(Monster, Rest);
	Squad.UpdateGoal(Stalker, Rest);
	SELFTEST_CHECK(Squad.GetLeader() == Monster, "the first registered member must initially lead the squad");
	Monster->setDestroy(true);
	Squad.ProcessIdle();
	SELFTEST_CHECK(Squad.GetLeader() == Stalker, "removing a pending-destruction leader must select the remaining live member");
	SELFTEST_CHECK(Squad.GetCommand(Stalker).type == SC_NONE, "idle processing must preserve the live successor's empty command");
	Squad.RemoveMember(Stalker);
	SELFTEST_CHECK(Squad.GetLeader() == nullptr, "removing the final member must leave an empty squad");
	Squad.ProcessIdle();
	return Cleanup.Release();
}

SELFTEST(group_attack_removed_enemy, true)
{
	SELFTEST_CHECK(g_pGameLevel != nullptr && !g_pGameLevel->IsParallel(), "the group-attack fixture requires the ordinary primary level");
	CActor* Player = Actor();
	SELFTEST_CHECK(Player != nullptr, "the group-attack fixture requires the primary actor");
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	LevelSelfTestFixture::SServerObjectCleanup CleanupAttacker;
	LevelSelfTestFixture::SServerObjectCleanup CleanupEnemy;
	CGameObject* AttackerObject = LevelSelfTestFixture::SpawnStockAlifeMonster(Player->Position(), Player->ai_location().level_vertex_id(), Player->ai_location().game_vertex_id(), CleanupAttacker);
	CGameObject* EnemyObject = LevelSelfTestFixture::SpawnStockAlifeMonster(Player->Position(), Player->ai_location().level_vertex_id(), Player->ai_location().game_vertex_id(), CleanupEnemy);
	CAI_Dog* Attacker = AttackerObject != nullptr ? dynamic_cast<CAI_Dog*>(AttackerObject) : nullptr;
	CEntityAlive* Enemy = EnemyObject != nullptr ? EnemyObject->cast_entity_alive() : nullptr;
	SELFTEST_CHECK(Attacker != nullptr && Enemy != nullptr, "the group-attack fixture requires two real ALife-spawned dogs");
	struct CTestGroupAttack final : CStateGroupAttack<CAI_Dog>
	{
		CTestGroupAttack(CAI_Dog* Dog) : CStateGroupAttack<CAI_Dog>(Dog) {}
		void SetEnemy(const CEntityAlive& Target) { m_enemy = Target.ID(); }
		bool HasEnemy() const { return m_enemy != ALife::INVALID_OBJECT_ID; }
		const CEntityAlive* EnemyForTest() const { return ResolveEnemy(); }
	};
	{
		CTestGroupAttack State(Attacker);
		State.SetEnemy(*Enemy);
		SELFTEST_CHECK(State.EnemyForTest() == Enemy, "the group-attack state must resolve its enemy through the owning level");
		Enemy->is_agresive(true);
		Enemy->is_start_attack(true);
		const float SavedHealth = Enemy->GetfHealth();
		Enemy->SetfHealth(0.f);
		State.critical_finalize();
		const bool DeadEnemyFlagsCleared = !Enemy->is_agresive() && !Enemy->is_start_attack();
		Enemy->SetfHealth(SavedHealth);
		SELFTEST_CHECK(DeadEnemyFlagsCleared, "finalizing a dead enemy must clear its attack flags");
		State.remove_links(Enemy);
		SELFTEST_CHECK(!State.HasEnemy() && State.EnemyForTest() == nullptr, "explicit enemy removal must invalidate the stored ID");
		State.SetEnemy(*Enemy);
		SELFTEST_CHECK(CleanupEnemy.Release(), "the fixture must remove its enemy through the ordinary server and client teardown");
		SELFTEST_CHECK(State.HasEnemy() && State.EnemyForTest() == nullptr, "an unregistered enemy ID must not resolve to a stale pointer");
		State.critical_finalize();
	}
	return CleanupAttacker.Release() && CleanupEnemy.Release();
}

SELFTEST(eatable_item_without_ui, true)
{
	CActor* Consumer = Actor();
	SELFTEST_CHECK(Consumer != nullptr && Consumer->m_inventory != nullptr, "the HUD-less eatable check requires a real actor and inventory");
	const auto FindItem = [Consumer]() -> CEatableItem*
	{
		for (PIItem Candidate : Consumer->inventory().m_all)
		{
			CEatableItem* Eatable = Candidate != nullptr ? Candidate->cast_eatable_item() : nullptr;
			if (Eatable != nullptr && Eatable->m_pInventory == Consumer->m_inventory && Eatable->object().H_Parent() == Consumer && Eatable->EatableDesc().m_sUseAnimator.size() == 0 && Eatable->GetMaxUses() > 0)
				return Eatable;
		}
		return nullptr;
	};
	CEatableItem* Item = FindItem();
	LevelSelfTestFixture::SServerObjectCleanup Cleanup;
	if (Item == nullptr)
	{
		CGameObject* Spawned = LevelSelfTestFixture::SpawnStockObject("bread", Consumer->Position(), Consumer->ai_location().level_vertex_id(), Consumer->ID(), Cleanup.Id);
		Cleanup.Server = Level().Server;
		CEatableItem* Eatable = Spawned != nullptr ? Spawned->cast_eatable_item() : nullptr;
		if (Eatable != nullptr && Eatable->m_pInventory == nullptr && Eatable->object().H_Parent() == nullptr)
			Consumer->inventory().Take(&Eatable->object(), true, false, true);
		Item = FindItem();
	}
	SELFTEST_CHECK(Item != nullptr, "the stock server/client path must provide a real actor-owned eatable item");
	if (Item == nullptr)
		return Cleanup.Release();
	Item->SetRemainingUses(Item->GetMaxUses());
	const u8 Uses = Item->GetRemainingUses();
	const float Health = Consumer->GetfHealth();
	const float Satiety = Consumer->conditions().GetSatiety();
	const float Thirst = Consumer->conditions().GetThirst();
	const float Sleepiness = Consumer->conditions().GetSleepiness();
	NET_Packet ConditionState;
	Consumer->conditions().save(ConditionState);
	CCustomHUD* SavedHud = g_hud;
	IGame_CustomUI* SavedGameUI = g_pGameCustom;
	{
		xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
		g_hud = nullptr;
		g_pGameCustom = nullptr;
		SELFTEST_CHECK(CurrentGameUI() == nullptr, "the fixture must exercise a genuinely absent game UI");
		const bool Used = Item->UseBy(Consumer);
		g_hud = SavedHud;
		g_pGameCustom = SavedGameUI;
		IReader ConditionReader(ConditionState.B.data.data(), ConditionState.B.data.size(), 0);
		Consumer->conditions().load(ConditionReader);
		Consumer->SetfHealth(Health);
		Consumer->conditions().SetActorSatiety(Satiety);
		Consumer->conditions().SetActorThirst(Thirst);
		Consumer->conditions().SetActorSleepiness(Sleepiness);
		const u8 Remaining = Item->GetRemainingUses();
		Item->SetRemainingUses(Uses);
		SELFTEST_CHECK(Used, "using an eatable item must succeed without an inventory UI");
		SELFTEST_CHECK(Uses == u8(-1) ? Remaining == u8(-1) : Remaining + 1 == Uses, "the fixture must preserve ordinary finite and infinite charge behavior");
	}
	return Cleanup.Release();
}

SELFTEST(inventory_item_null_object, true)
{
	class CInventoryMenuProbe final : public CUIActorMenuBase
	{
	public:
		CInventoryMenuProbe()
		{
			m_isItemFocusLost = false;
		}

		void SetCurrentItem(CUICellItem* Cell) override
		{
			m_pCurrentCellItem = Cell;
		}

		void TrackFocus(CUICellItem* Cell, PIItem Item)
		{
			m_cell_lastFocusRecivedItem = Cell;
			m_lastFocusRecivedItem = Item;
		}

		void SetLastFocusLostId(ALife::_OBJECT_ID Id)
		{
			m_lastFocusLostItem_id = Id;
		}

		ALife::_OBJECT_ID LastFocusLostId() const
		{
			return m_lastFocusLostItem_id;
		}

		bool LoseFocus(CUICellItem* Cell)
		{
			return OnItemFocusLost(Cell);
		}

		void InvalidateCell(CUICellItem* Cell)
		{
			InvalidateTransientCellRefsForCell(Cell);
		}

		bool FocusReferencesCleared() const
		{
			return m_cell_lastFocusRecivedItem == nullptr && m_lastFocusRecivedItem == nullptr && m_lastFocusLostItem_id == ALife::INVALID_OBJECT_ID;
		}

		PIItem DropItem() const
		{
			return LastFocusedDropItem();
		}
	};

	CInventoryItemObject Item;
	CUICellItem Cell;
	CInventoryMenuProbe Menu;
	Cell.m_pData = &Item;
	Menu.TrackFocus(&Cell, &Item);
	Menu.SetLastFocusLostId(17);
	SELFTEST_CHECK(!Item.HasObject(), "the incomplete item fixture must not have a bound game object");
	SELFTEST_CHECK(Menu.DropItem() == nullptr, "an incomplete item must not enter the drop callback");
	SELFTEST_CHECK(Menu.LoseFocus(&Cell), "focus loss must tolerate an incomplete item");
	SELFTEST_CHECK(Menu.LastFocusLostId() == ALife::INVALID_OBJECT_ID, "an incomplete item must invalidate the previous focus id");

	Item._construct();
	Item.setID(4242);
	SELFTEST_CHECK(Item.HasObject() && Item.object_id() == Item.ID(), "construction must restore the ordinary object-id path");
	Menu.SetLastFocusLostId(17);
	SELFTEST_CHECK(Menu.DropItem() == nullptr, "an item without an inventory must not enter the special drop path");
	CActor* CurrentActor = Actor();
	SELFTEST_CHECK(CurrentActor != nullptr, "the inventory drop check requires a live actor");
	Item.m_pInventory = &CurrentActor->inventory();
	SELFTEST_CHECK(Menu.DropItem() == &Item, "a bound item must remain eligible for the special drop path");
	Menu.SetLastFocusLostId(Item.ID());
	SELFTEST_CHECK(Menu.DropItem() == nullptr, "the item that lost focus must not be dropped onto itself");
	Menu.SetLastFocusLostId(17);
	SELFTEST_CHECK(Menu.LoseFocus(&Cell) && Menu.LastFocusLostId() == Item.ID(), "a constructed item must retain its ordinary focus id");
	Item.m_pInventory = nullptr;

	Menu.InvalidateCell(&Cell);
	SELFTEST_CHECK(Menu.FocusReferencesCleared(), "cell invalidation must clear both the widget and inventory-item focus references");
	SELFTEST_CHECK(Menu.DropItem() == nullptr, "an invalidated cell must not expose its former item to the drop callback");
	Cell.m_pData = nullptr;
	SELFTEST_CHECK(Menu.LoseFocus(&Cell) && Menu.LastFocusLostId() == ALife::INVALID_OBJECT_ID, "a cleared cell binding must reset the focus id");

	PIItem StockItem = nullptr;
	for (PIItem Candidate : CurrentActor->inventory().m_all)
	{
		if (Candidate != nullptr && Candidate->HasObject())
		{
			StockItem = Candidate;
			break;
		}
	}
	SELFTEST_CHECK(StockItem != nullptr, "the ordinary-item control requires an item in the actor's inventory");
	Cell.m_pData = StockItem;
	Menu.TrackFocus(&Cell, StockItem);
	const ALife::_OBJECT_ID OtherId = StockItem->object_id() != 0 ? StockItem->object_id() - 1 : 1;
	Menu.SetLastFocusLostId(OtherId);
	SELFTEST_CHECK(Menu.DropItem() == StockItem, "an ordinary inventory item must keep the special drop behavior");
	Menu.SetLastFocusLostId(StockItem->object_id());
	SELFTEST_CHECK(Menu.DropItem() == nullptr, "an ordinary item must not be installed into itself");
	SELFTEST_CHECK(Menu.LoseFocus(&Cell) && Menu.LastFocusLostId() == StockItem->object_id(), "the ordinary focus-loss path must remain unchanged");
	return true;
}

SELFTEST(item_manager_stale_accessibility, true)
{
	class CItemManagerProbe final : public CItemManager
	{
	public:
		explicit CItemManagerProbe(CCreature* Object) : CItemManager(Object) {}

		void Remember(const CGameObject* Object)
		{
			m_objects.push_back(Object);
		}

		size_t RememberedCount() const
		{
			return m_objects.size();
		}
	};

	struct SEnemyRestore
	{
		CAI_Stalker* Stalker;
		const CEntityAlive* Enemy;

		~SEnemyRestore()
		{
			if (Enemy != nullptr)
				Stalker->memory().enemy().set_enemy(Enemy);
			else
				Stalker->memory().enemy().invalidate_enemy();
		}
	};

	SELFTEST_CHECK(g_pGameLevel != nullptr && ai().get_level_graph() != nullptr && ai().level_graph().has_nodes(), "the stale item-manager check requires a loaded AI-map");
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	struct SRestrictionRestore
	{
		CAI_Stalker* Stalker = nullptr;
		shared_str OutRestrictions;
		shared_str InRestrictions;
		bool Active = false;

		~SRestrictionRestore()
		{
			if (Active)
				Level().space_restriction_manager().restrict(Stalker->ID(), OutRestrictions, InRestrictions);
		}
	};

	xr_vector<CAI_Stalker*> Stalkers;
	xr_vector<CSpaceRestrictor*> Restrictors;
	CBaseMonster* Monster = nullptr;
	for (u32 Index = 0; Index < g_pGameLevel->Objects.o_count(); ++Index)
	{
		CObject* Candidate = g_pGameLevel->Objects.o_get_by_iterator(Index);
		if (Candidate == nullptr)
			continue;
		if (CBaseMonster* CandidateMonster = Candidate->cast_base_monster())
		{
			if (Monster == nullptr && CandidateMonster->CCreature::cast_stalker() == nullptr && CandidateMonster->g_Alive() && CandidateMonster->H_Parent() == nullptr)
				Monster = CandidateMonster;
		}
		if (CAI_Stalker* CandidateStalker = Candidate->cast_stalker())
		{
			const u32 LevelVertexId = CandidateStalker->ai_location().level_vertex_id();
			if (CandidateStalker->g_Alive() && ai().level_graph().valid_vertex_id(LevelVertexId) && !CandidateStalker->movement().restrictions().applied() && CandidateStalker->movement().restrictions().accessible(CandidateStalker->Position()) && CandidateStalker->movement().restrictions().accessible(LevelVertexId))
				Stalkers.push_back(CandidateStalker);
		}
		if (CSpaceRestrictor* CandidateRestrictor = smart_cast<CSpaceRestrictor*>(Candidate))
		{
			if (CandidateRestrictor->m_registered_restrictor && CandidateRestrictor->cName().size() != 0)
				Restrictors.push_back(CandidateRestrictor);
		}
	}

	CAI_Stalker* Stalker = nullptr;
	CSpaceRestrictor* Restrictor = nullptr;
	for (CAI_Stalker* CandidateStalker : Stalkers)
	{
		for (CSpaceRestrictor* CandidateRestrictor : Restrictors)
		{
			if (CandidateRestrictor->Position().distance_to_sqr(CandidateStalker->Position()) <= 10000.f)
				continue;
			Stalker = CandidateStalker;
			Restrictor = CandidateRestrictor;
			break;
		}
		if (Stalker != nullptr)
			break;
	}
	if (Stalker == nullptr || Monster == nullptr || Restrictor == nullptr)
		Msg("! [selftest] item-manager candidates: objects=%u stalkers=%zu restrictors=%zu monster=%d", g_pGameLevel->Objects.o_count(), Stalkers.size(), Restrictors.size(), Monster != nullptr);
	SELFTEST_CHECK(Stalker != nullptr && Restrictor != nullptr, "the item-manager fixture requires a live NPC and a distant registered restrictor");
	LevelSelfTestFixture::SServerObjectCleanup MonsterCleanup;
	if (Monster == nullptr)
	{
		CGameObject* Spawned = LevelSelfTestFixture::SpawnStockAlifeMonster(Stalker->Position(), Stalker->ai_location().level_vertex_id(), Stalker->ai_location().game_vertex_id(), MonsterCleanup);
		Monster = Spawned != nullptr ? Spawned->cast_base_monster() : nullptr;
		SELFTEST_CHECK(Monster != nullptr && Monster->g_Alive() && Monster->H_Parent() == nullptr, "the real ALife-spawned dog must be available as the non-stalker fixture");
	}
	SELFTEST_CHECK(Stalker != nullptr && Monster != nullptr && Restrictor != nullptr, "the fixture requires a live NPC without an applied border, a monster and a distant registered restrictor");

	class CInventoryItemProbe final : public CInventoryItemObject
	{
	public:
		void MakeUsefulForNPC()
		{
			m_flags.set(Fuseful_for_NPC, true);
		}
	};

	const u32 LevelVertexId = Stalker->ai_location().level_vertex_id();
	CInventoryItemProbe AccessibleItemObject;
	CInventoryItemProbe InaccessibleItemObject;
	AccessibleItemObject._construct();
	InaccessibleItemObject._construct();
	SELFTEST_CHECK(AccessibleItemObject.SpatialComponent != nullptr && InaccessibleItemObject.SpatialComponent != nullptr, "the item fixtures must have initialized spatial components");
	CInventoryItemProbe* FixtureItems[] = { &AccessibleItemObject, &InaccessibleItemObject };
	for (CInventoryItemProbe* Item : FixtureItems)
	{
		Item->setEnabled(true);
		Item->cNameSect_set("selftest_item_manager");
		Item->cName_set(Item == &AccessibleItemObject ? "selftest_item_manager_a" : "selftest_item_manager_b");
		Item->ai_location().level_vertex(LevelVertexId);
		Item->Position().set(Stalker->Position());
		Item->SpatialComponent->type |= ESPATIAL_TYPE::VISIBLEFORAI;
		Item->MakeUsefulForNPC();
	}
	AccessibleItemObject.setID(4241);
	InaccessibleItemObject.setID(4242);
	SELFTEST_CHECK(AccessibleItemObject.UsedAI_Locations() && InaccessibleItemObject.UsedAI_Locations(), "the item fixtures must use AI locations");
	const CGameObject* AccessibleItem = &AccessibleItemObject;
	const CGameObject* InaccessibleItem = &InaccessibleItemObject;
	Msg("* [selftest] item-manager fixture: npc=%s, restrictor=%s", Stalker->cName().c_str(), Restrictor->cName().c_str());

	SRestrictionRestore RestrictionRestore;
	CItemManagerProbe Manager(Stalker);
	Manager.reinit();
	const CEntityAlive* InitialEnemy = Stalker->memory().enemy().selected();
	SEnemyRestore Restore{ Stalker, InitialEnemy };
	Stalker->memory().enemy().invalidate_enemy();
	SELFTEST_CHECK(Manager.ShouldCheckAccessibility(), "the stale-item fixture requires enabled accessibility checks");
	Manager.Remember(AccessibleItem);
	Manager.update();
	SELFTEST_CHECK(Manager.selected() == AccessibleItem, "an accessible item must remain selectable before applying the restriction");

	RestrictionRestore.Stalker = Stalker;
	RestrictionRestore.OutRestrictions = Stalker->movement().restrictions().base_out_restrictions();
	RestrictionRestore.InRestrictions = Stalker->movement().restrictions().base_in_restrictions();
	Level().space_restriction_manager().restrict(Stalker->ID(), Restrictor->cName(), "");
	RestrictionRestore.Active = true;
	SELFTEST_CHECK(!Stalker->movement().restrictions().accessible(LevelVertexId), "the temporary restriction must reject the valid fixture vertex");
	Manager.Remember(InaccessibleItem);
	Manager.update();
	SELFTEST_CHECK(Manager.RememberedCount() == 0 && Manager.selected() == nullptr, "an inaccessible remembered item must be removed before evaluation");
	SELFTEST_CHECK(Manager.do_evaluate(InaccessibleItem) == flt_max, "an item that becomes inaccessible before evaluation must receive a neutral score");
	CActor* Enemy = Actor();
	SELFTEST_CHECK(Enemy != nullptr && Enemy->g_Alive(), "the combat item-manager check requires a live actor");
	Stalker->memory().enemy().set_enemy(Enemy);
	SELFTEST_CHECK(!Manager.ShouldCheckAccessibility(), "combat must retain the accessibility-check bypass");
	Manager.Remember(AccessibleItem);
	Manager.Remember(InaccessibleItem);
	Manager.update();
	SELFTEST_CHECK(Manager.RememberedCount() == 2 && Manager.selected() != nullptr, "combat must not purge items using out-of-combat restrictions");
	SELFTEST_CHECK(Manager.do_evaluate(InaccessibleItem) != flt_max, "combat item evaluation must retain its ordinary behavior");

	CItemManagerProbe MonsterManager(Monster);
	MonsterManager.reinit();
	const bool ExpectedMonsterResult = Monster->movement().restrictions().accessible(AccessibleItem->Position()) && Monster->movement().restrictions().accessible(AccessibleItem->ai_location().level_vertex_id());
	SELFTEST_CHECK(MonsterManager.ShouldCheckAccessibility(), "a non-stalker must retain accessibility checks");
	SELFTEST_CHECK(MonsterManager.useful(AccessibleItem) == ExpectedMonsterResult, "non-stalker filtering must not dereference an absent stalker");
	return MonsterCleanup.Release();
}

SELFTEST(item_manager_combat_accessibility, true)
{
	CAI_Stalker* Stalker = nullptr;
	for (u32 Index = 0; Index < g_pGameLevel->Objects.o_count(); ++Index)
	{
		CObject* Candidate = g_pGameLevel->Objects.o_get_by_iterator(Index);
		if (Candidate != nullptr && Candidate->cast_stalker() != nullptr && Candidate->cast_stalker()->g_Alive())
		{
			Stalker = Candidate->cast_stalker();
			break;
		}
	}
	SELFTEST_CHECK(Stalker != nullptr, "the in-game item-manager check requires a fully initialized live NPC");
	CItemManager Manager(Stalker);
	const CEntityAlive* InitialEnemy = Stalker->memory().enemy().selected();
	const bool InitialAccessibility = Manager.ShouldCheckAccessibility();
	SELFTEST_CHECK(InitialAccessibility == (InitialEnemy == nullptr), "the initial accessibility rule must match the NPC's current enemy");
	CActor* Enemy = Actor();
	SELFTEST_CHECK(Enemy != nullptr && Enemy->g_Alive(), "the item-manager enemy fixture must be alive");
	Stalker->memory().enemy().set_enemy(Enemy);
	SELFTEST_CHECK(!Manager.ShouldCheckAccessibility(), "combat item selection must use the same rule as useful()");
	if (InitialEnemy != nullptr)
		Stalker->memory().enemy().set_enemy(InitialEnemy);
	else
		Stalker->memory().enemy().invalidate_enemy();
	SELFTEST_CHECK(Manager.ShouldCheckAccessibility() == InitialAccessibility && Stalker->memory().enemy().selected() == InitialEnemy,
		"the real NPC's enemy and accessibility state must be restored after the check");
	return true;
}

SELFTEST(talk_partner_lifetime, false)
{
	class CTalkPartnerProbe final : public CInventoryOwner
	{
	public:
		bool unlimited_ammo() override { return false; }
		bool infinite_fire() override { return false; }
	};
	CTalkPartnerProbe first;
	CTalkPartnerProbe second;
	first.StartTalk(&second);
	second.StartTalk(&first);
	first.DetachTalkPartner();
	SELFTEST_CHECK(!first.IsTalking() && first.GetTalkPartner() == nullptr, "the destroyed speaker must leave dialogue locally");
	SELFTEST_CHECK(!second.IsTalking() && second.GetTalkPartner() == nullptr, "a surviving speaker must not retain a dangling partner pointer");
	return true;
}

SELFTEST(restriction_cleanup_lifetime, false)
{
	CSpaceRestrictionManager manager;
	manager.restrict(42, "", "");
	manager.clear();
	manager.unrestrict(42);
	return true;
}

SELFTEST(missing_rocket_cleanup, false)
{
	CRocketLauncher launcher;
	launcher.AttachRocket(ALife::INVALID_OBJECT_ID, nullptr);
	launcher.DetachRocket(ALife::INVALID_OBJECT_ID, false);
	SELFTEST_CHECK(launcher.getRocketCount() == 0, "absent rockets must not create a tracked attachment");
	return true;
}

SELFTEST(patrol_inaccessible_recovery, true)
{
	if (g_pGameLevel == nullptr || g_pGameLevel->IsParallel() || ai().get_level_graph() == nullptr || !ai().level_graph().has_nodes())
		return false;
	xrCriticalSectionGuard SchedulerGuard(&Engine.Sheduler.UpdateMutex());
	CAI_Stalker* Stalker = nullptr;
	const u32 Count = Level().Objects.o_count();
	for (u32 Index = 0; Index < Count; ++Index)
	{
		CObject* Object = Level().Objects.o_get_by_iterator(Index);
		CAI_Stalker* Candidate = Object != nullptr ? Object->cast_stalker() : nullptr;
		if (Candidate != nullptr && Candidate->g_Alive() && !Candidate->movement().restrictions().applied() && Candidate->movement().restrictions().accessible(Candidate->Position()))
		{
			Stalker = Candidate;
			break;
		}
	}
	SELFTEST_CHECK(Stalker != nullptr, "the patrol fixture requires a live NPC");
	if (Stalker == nullptr)
		return false;

	LevelSelfTestFixture::SServerObjectCleanup StockRestrictor;
	struct SRestrictionRestore
	{
		CAI_Stalker* Stalker = nullptr;
		shared_str OutRestrictions;
		shared_str InRestrictions;
		bool Active = false;
		SRestrictionRestore() = default;
		SRestrictionRestore(const SRestrictionRestore&) = delete;
		SRestrictionRestore& operator=(const SRestrictionRestore&) = delete;
		~SRestrictionRestore()
		{
			if (Active)
				Level().space_restriction_manager().restrict(Stalker->ID(), OutRestrictions, InRestrictions);
		}
	} Restore;
	const shared_str Out = Stalker->movement().restrictions().base_out_restrictions();
	const shared_str In = Stalker->movement().restrictions().base_in_restrictions();
	const Fvector Start = Stalker->Position();
	Fvector InaccessiblePosition = Start;
	InaccessiblePosition.x += 0.25f;
	if (!Stalker->movement().restrictions().accessible(InaccessiblePosition))
		InaccessiblePosition.x -= 0.5f;
	if (!Stalker->movement().restrictions().accessible(InaccessiblePosition))
	{
		InaccessiblePosition.x = Start.x;
		InaccessiblePosition.z += 0.25f;
	}
	if (!Stalker->movement().restrictions().accessible(InaccessiblePosition))
		InaccessiblePosition.z -= 0.5f;
	SELFTEST_CHECK(Stalker->movement().restrictions().accessible(InaccessiblePosition), "the patrol fixture must start with an accessible nearby vertex");
	if (!Stalker->movement().restrictions().accessible(InaccessiblePosition))
		return false;
	SELFTEST_CHECK(ai().get_alife() != nullptr, "the patrol fixture requires the primary ALife registry");
	const CSE_ALifeSpaceRestrictor* ShapeSource = nullptr;
	for (const auto& [Id, Object] : ai().alife().objects().objects())
	{
		const CSE_ALifeSpaceRestrictor* Candidate = smart_cast<CSE_ALifeSpaceRestrictor*>(Object);
		if (Candidate == nullptr || Candidate->shapes.empty())
			continue;
		const shared_str Name = Candidate->name_replace();
		if (Name.size() == 0)
			continue;
		const auto Bridge = Level().space_restriction_manager().restriction(Name);
		if (Bridge != nullptr && Bridge->initialized() && Bridge->border().size() > 4)
		{
			ShapeSource = Candidate;
			break;
		}
	}
	SELFTEST_CHECK(ShapeSource != nullptr, "the patrol fixture requires a real server restrictor with an initialized border");
	if (ShapeSource == nullptr)
		return false;
	CGameObject* FixtureObject = LevelSelfTestFixture::SpawnStockObject(ShapeSource->name(), InaccessiblePosition, Stalker->ai_location().level_vertex_id(), ALife::INVALID_OBJECT_ID, StockRestrictor.Id,
		RestrictionSpace::eDefaultRestrictorTypeNone, ShapeSource);
	StockRestrictor.Server = Level().Server;
	StockRestrictor.AlifeOwned = ai().get_alife() != nullptr && ai().alife().objects().object(StockRestrictor.Id, true) != nullptr;
	CSpaceRestrictor* Restrictor = FixtureObject != nullptr ? smart_cast<CSpaceRestrictor*>(FixtureObject) : nullptr;
	if (Restrictor != nullptr && Restrictor->m_registered_restrictor)
	{
		Restrictor->setEnabled(false);
		Level().space_restriction_manager().unregister_restrictor(Restrictor);
		Fvector Center;
		Restrictor->Center(Center);
		Fmatrix MovedTransform = Restrictor->XFORM();
		MovedTransform.c.x += InaccessiblePosition.x - Center.x;
		MovedTransform.c.y += InaccessiblePosition.y - Center.y;
		MovedTransform.c.z += InaccessiblePosition.z - Center.z;
		Restrictor->XFORM() = MovedTransform;
		Restrictor->spatial_move();
		Restrictor->cName_set("zz_selftest_patrol_restrictor");
		Level().space_restriction_manager().register_restrictor(Restrictor, Restrictor->restrictor_type());
		Restore.Stalker = Stalker;
		Restore.OutRestrictions = Out;
		Restore.InRestrictions = In;
		Restore.Active = true;
		Level().space_restriction_manager().restrict(Stalker->ID(), "", Restrictor->cName());
	}
	Fsphere FixtureSphere;
	FixtureSphere.P = InaccessiblePosition;
	FixtureSphere.R = EPS_L;
	const bool Contains = Restrictor != nullptr && Restrictor->inside(FixtureSphere);
	const bool Accessible = Stalker->movement().restrictions().accessible(InaccessiblePosition);
	Msg("* [selftest] stock restrictor: source='%s' registered=%d type=%d contains=%d accessible=%d radius=%.6f", ShapeSource->name_replace(),
		Restrictor != nullptr && Restrictor->m_registered_restrictor, Restrictor != nullptr ? int(Restrictor->restrictor_type()) : -1, Contains, Accessible, Restrictor != nullptr ? Restrictor->Radius() : 0.f);
	SELFTEST_CHECK(Restrictor != nullptr && Contains && !Accessible, "a real registered stock restrictor must cover the NPC and block the fixture destination");
	if (Restrictor == nullptr)
		return false;
	const u32 InaccessibleVertex = Stalker->ai_location().level_vertex_id();
	Msg("* [selftest] patrol fixture: npc='%s' restrictor='%s' point=(%.3f,%.3f,%.3f) vertex=%u", Stalker->cName().c_str(), Restrictor->cName().c_str(), VPUSH(InaccessiblePosition), InaccessibleVertex);

	CDetailPathManager Detail(&Stalker->movement().restrictions());
	Detail.reinit();
	Detail.set_start_position(Start);
	Detail.set_dest_position(Start);
	Detail.path().resize(2);
	xr_shared_ptr<CPatrolPath> Path = xr_make_shared<CPatrolPath>("zz_selftest_patrol_inaccessible");
	Path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, Path.get(), InaccessiblePosition, InaccessibleVertex, 0, "inaccessible"), 0);
	const CPatrolPath::CVertex* FixtureVertex = Path->vertex(0);
	Msg("* [selftest] patrol graph: vertices=%u vertex=%p accessible=%d valid-id=%d graph=%d", Path->vertex_count(), FixtureVertex, FixtureVertex != nullptr ? Stalker->movement().restrictions().accessible(FixtureVertex->data().position()) : -1,
		FixtureVertex != nullptr ? ai().level_graph().valid_vertex_id(FixtureVertex->data().level_vertex_id()) : -1, ai().level_graph().has_nodes());
	CPatrolPathManager Patrol(&Stalker->movement().restrictions(), Stalker);
	Patrol.set_path(Path, "zz_selftest_patrol_inaccessible");
	Patrol.set_start_type(ePatrolStartTypeFirst);
	Patrol.set_route_type(ePatrolRouteTypeStop);
	u32 DestinationId = u32(-1);
	Patrol.select_point(Start, DestinationId);
	Msg("* [selftest] patrol result: failed=%d completed=%d actual=%d destination=%u current=%u path=%p", Patrol.failed(), Patrol.completed(), Patrol.actual(), DestinationId, Stalker->ai_location().level_vertex_id(), Patrol.get_path());
	SELFTEST_CHECK(Patrol.failed() && Patrol.completed(), "an inaccessible patrol must stop without a fatal assertion");
	SELFTEST_CHECK(DestinationId == Stalker->ai_location().level_vertex_id() && Patrol.destination_position().similar(Start), "a failed patrol must not select an inaccessible destination");
	SELFTEST_CHECK(Patrol.get_path() == Path.get() && Path.use_count() == 2, "a failed patrol must retain shared ownership of its path");
	DestinationId = u32(-1);
	Patrol.select_point(Start, DestinationId);
	SELFTEST_CHECK(DestinationId == u32(-1), "a suspended patrol must leave the destination sentinel unchanged and not emit an assertion");

	Detail.set_dest_position(InaccessiblePosition);
	SELFTEST_CHECK(Detail.failed() && !Detail.actual(), "an inaccessible detail destination must invalidate the route without an assertion");
	SELFTEST_CHECK(Detail.path().empty() && Detail.completed(Start) && Detail.dest_vertex_id() == u32(-1), "a rejected detail destination must clear the old route and invalidate its vertex");

	CMovementManager Movement(Stalker);
	Movement.Load(Stalker->cNameSect().c_str());
	CSE_Abstract* ServerEntity = Level().Server != nullptr ? Level().Server->ID_to_entity(Stalker->ID()) : nullptr;
	SELFTEST_CHECK(ServerEntity != nullptr, "the movement fixture requires the NPC's real server entity");
	SELFTEST_CHECK(Movement.restrictions().net_Spawn(ServerEntity), "the movement fixture must initialize restrictions through the stock spawn path");
	Level().space_restriction_manager().restrict(Stalker->ID(), "", Restrictor->cName());
	Movement.reinit();
	Movement.set_path_type(MovementManager::ePathTypeLevelPath);
	Movement.set_level_dest_vertex(InaccessibleVertex);
	SELFTEST_CHECK(!Movement.actual() && !Movement.level_path().actual() && Movement.level_dest_vertex_id() == u32(-1), "an inaccessible level destination must be rejected before path construction");
	Movement.set_level_dest_vertex(ai().level_graph().header().vertex_count());
	SELFTEST_CHECK(!Movement.actual() && !Movement.level_path().actual() && Movement.level_dest_vertex_id() == u32(-1), "an out-of-range level destination must not reach the path manager");

	Level().space_restriction_manager().restrict(Stalker->ID(), Restore.OutRestrictions, Restore.InRestrictions);
	Restore.Active = false;
	SELFTEST_CHECK(Stalker->movement().restrictions().accessible(InaccessiblePosition), "restoring the original restrictions must make the fixture destination accessible again");
	CBasePathManager<ILevelGraph, SBaseParameters<float, u32, u32>, u32, u32> Route(&Movement.restrictions());
	Route.reinit(ai().get_level_graph());
	Route.set_evaluator(Stalker->movement().base_level_params());
	Movement.level_path().set_evaluator(Stalker->movement().base_level_params());
	u32 ValidVertex = u32(-1);
	const u32 StartVertex = Stalker->ai_location().level_vertex_id();
	const auto TryVertex = [&](u32 Vertex)
	{
		if (ValidVertex != u32(-1) || Vertex == StartVertex || !ai().level_graph().valid_vertex_id(Vertex) || !Movement.restrictions().accessible(Vertex))
		{
			return;
		}
		Route.build_path(StartVertex, Vertex);
		if (!Route.failed() && Route.path().size() > 1)
		{
			ValidVertex = Vertex;
		}
	};
	for (const float Offset : { 1.f, -1.f, 2.f, -2.f, 4.f, -4.f })
	{
		Fvector Candidate = Start;
		Candidate.x += Offset;
		TryVertex(ai().level_graph().FindNearestVertex(Candidate));
		Candidate = Start;
		Candidate.z += Offset;
		TryVertex(ai().level_graph().FindNearestVertex(Candidate));
	}
	const u32 VertexCount = ai().level_graph().header().vertex_count();
	const u32 Stride = std::max(1u, VertexCount / 128u);
	u32 Attempts = 0;
	for (u32 Vertex = 0; Vertex < VertexCount && ValidVertex == u32(-1); Vertex += Stride)
	{
		TryVertex(Vertex);
		if (++Attempts >= 32)
		{
			break;
		}
	}
	SELFTEST_CHECK(ValidVertex != u32(-1), "the movement fixture requires a reachable accessible vertex");
	GraphEngineSpace::CBaseParameters FailureParameters;
	FailureParameters.max_iteration_count = 0;
	Movement.level_path().set_evaluator(&FailureParameters);
	Movement.set_level_dest_vertex(ValidVertex);
	Movement.set_build_path_at_once();
	Movement.update_path();
	SELFTEST_CHECK(Movement.level_path().failed() && Movement.level_path().path().empty() && Movement.level_path_build_pending_for_test(), "an immediate failed build must wait for another attempt instead of selecting an empty path");
	Movement.set_build_path_at_once();
	Movement.update_path();
	SELFTEST_CHECK(Movement.level_path().failed() && Movement.level_path().path().empty() && Movement.level_path_build_pending_for_test(), "a delayed failed build must not reach intermediate-vertex selection");
	Movement.level_path_builder().use_delay_after_fail(false);
	Movement.level_path().set_evaluator(Stalker->movement().base_level_params());
	Movement.set_build_path_at_once();
	Movement.set_level_dest_vertex(ValidVertex);
	Movement.update_path();
	SELFTEST_CHECK(Movement.level_dest_vertex_id() == ValidVertex && !Movement.level_path().failed() && Movement.level_path().path().size() > 1, "a valid destination must retain ordinary path rebuilding after rejected requests");
	DestinationId = u32(-1);
	Patrol.make_inactual();
	Patrol.select_point(Start, DestinationId);
	SELFTEST_CHECK(!Patrol.failed() && !Patrol.completed(), "invalidation must allow an ordinary path selection after restrictions are removed");
	SELFTEST_CHECK(DestinationId == InaccessibleVertex && Patrol.destination_position().similar(InaccessiblePosition), "the restored patrol must select its valid original destination");
	SELFTEST_CHECK(Patrol.get_path() == Path.get() && Path.use_count() == 2, "recovery must preserve the original shared path");
	return StockRestrictor.Release();
}

SELFTEST(alife_patrol_degenerate_paths, false)
{
	constexpr char emptyName[] = "zz_selftest_alife_empty";
	constexpr char singleName[] = "zz_selftest_alife_single";
	CPatrolPathStorage& storage = ai().patrol_paths_raw();
	struct SPathCleanup
	{
		CPatrolPathStorage* Storage;
		~SPathCleanup()
		{
			Storage->remove_path("zz_selftest_alife_empty");
			Storage->remove_path("zz_selftest_alife_single");
		}
	} Cleanup{ &storage };
	storage.add_path(emptyName, new CPatrolPath(emptyName));
	CPatrolPath* single = new CPatrolPath(singleName);
	single->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, single, Fvector().set(0.f, 0.f, 0.f), 0, 0, "only"), 0);
	storage.add_path(singleName, single);

	CSE_ALifeMonsterAbstract server("m_dog_e");
	server.m_tGraphID = GameGraph::_GRAPH_ID(-1);
	server.m_tNodeID = 0;
	CALifeMonsterPatrolPathManager manager(&server);
	manager.route_type(PatrolPathManager::ePatrolRouteTypeContinue);
	manager.path("zz_selftest_alife_missing");
	manager.update();
	SELFTEST_CHECK(manager.completed(), "a missing patrol path must complete without dereferencing null");

	manager.start_type(PatrolPathManager::ePatrolStartTypeFirst);
	manager.path(storage.path(emptyName, true));
	manager.update();
	SELFTEST_CHECK(manager.completed(), "an empty patrol path must complete without selecting a vertex");

	manager.start_type(PatrolPathManager::ePatrolStartTypePoint);
	manager.start_vertex_index(99);
	manager.path(storage.path(singleName, true));
	manager.update();
	SELFTEST_CHECK(manager.completed(), "an invalid start vertex must stop navigation instead of indexing outside the path");

	manager.path(static_cast<const CPatrolPath*>(nullptr));
	manager.start_type(PatrolPathManager::ePatrolStartTypeFirst);
	manager.path(storage.path(singleName, true));
	manager.update();
	SELFTEST_CHECK(manager.completed(), "a terminal vertex without outgoing edges must return before the end iterator is dereferenced");

	manager.path(static_cast<const CPatrolPath*>(nullptr));
	manager.start_type(PatrolPathManager::ePatrolStartTypeNearest);
	manager.path(storage.path(singleName, true));
	manager.update();
	SELFTEST_CHECK(manager.completed(), "nearest-point selection without a usable game graph must stop safely");
	return true;
}

SELFTEST(patrol_path_shared_ownership, false)
{
	xr_shared_ptr<CPatrolPath> path = xr_make_shared<CPatrolPath>("selftest_patrol_ownership");
	path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, path.get(), Fvector().set(0.f, 0.f, 0.f), 0, 0, "first"), 0);
	path->add_vertex(CPatrolPoint(nullptr, nullptr, nullptr, path.get(), Fvector().set(1.f, 0.f, 0.f), 1, 0, "second"), 1);
	path->add_edge(0, 1, 1.f);
	SELFTEST_CHECK(path->vertex_count() == 2 && path->edge_count() == 1, "the lifetime test must destroy a non-empty path graph: vertices=%u edges=%u", path->vertex_count(), path->edge_count());
	xr_weak_ptr<const CPatrolPath> observer = path;
	{
		CScriptMovementAction action;
		action.SetPatrolPath(path, "selftest_patrol_ownership");
		SELFTEST_CHECK(action.m_path.get() == path.get() && path.use_count() == 2, "the action must share the existing control block");

		CScriptEntityAction entityAction;
		entityAction.SetAction(action);
		SELFTEST_CHECK(entityAction.m_tMovementAction.m_path == action.m_path && path.use_count() == 3, "copying a script action must retain the same path");

		action.SetPatrolPath(static_cast<const CPatrolPath*>(nullptr), "");
		SELFTEST_CHECK(action.m_path == nullptr && path.use_count() == 2, "clearing a raw path must not adopt or delete another owner");
	}
	SELFTEST_CHECK(!observer.expired() && path.use_count() == 1, "script action destruction must leave the final owner intact");
	path.reset();
	SELFTEST_CHECK(observer.expired(), "the final owner must destroy the path and its graph exactly once");
	return true;
}

SELFTEST(motion_pool_lifetime, true)
{
	return ::Render != nullptr && ::Render->ValidateMotionPoolLifetimeForTest();
}

SELFTEST(static_light_source_invalidation, true)
{
	return ::Render != nullptr && ::Render->ValidateStaticLightSourceInvalidationForTest();
}

SELFTEST(debug_text_null_format, true)
{
	CGameFont* Font = UI().Font().pFontMedium;
	SELFTEST_CHECK(Font != nullptr, "the medium font must be available");
	Font->OutNext(nullptr);
	return true;
}

SELFTEST(fs_alias_lifetime, false)
{
	FS_Path Alias("C:\\base\\", nullptr);
	const xr_string Original = Alias.m_Path;
	const char* Previous = Alias.m_Path;
	Alias._set("viewer_flat\\");
	Alias.SetAdd(nullptr);
	SELFTEST_CHECK(Alias.m_Add == nullptr && Alias.m_Path != nullptr && Original == Alias.m_Path, "the empty alias must restore the original root");
	SELFTEST_CHECK(Original == Previous, "the retired alias must remain readable by asynchronous workers");
	string_path Resolved;
	Alias._update(Resolved, "level.ai");
	SELFTEST_CHECK(Original + "level.ai" == Resolved, "the restored alias must resolve level assets against its own root");
	return true;
}

SELFTEST(physics_list_membership, false)
{
	struct SItem
	{
		DECLARE_PHLIST_ITEM(SItem);
		u32 Visits = 0;
	};
	SItem First;
	SItem Second;
	CPHItemList<SItem> Active;
	CPHItemList<SItem> RecentlyDisabled;

	Active.PushBack(&First);
	Active.PushBack(&Second);
	RecentlyDisabled.PushBack(&Second);
	Active.Erase(&Second);
	SELFTEST_CHECK(Active.Count() == 1 && Active[0] == &First && Active[1] == nullptr, "another list's index must not remove the first active object");
	SELFTEST_CHECK(RecentlyDisabled.Count() == 1 && RecentlyDisabled[0] == &Second, "removal from the active list must preserve the recently-disabled membership");

	RecentlyDisabled.Erase(&Second);
	SELFTEST_CHECK(RecentlyDisabled.IsEmpty(), "the invalidated index must fall back to an identity lookup");
	Active.Erase(&Second);
	SELFTEST_CHECK(Active.Count() == 1 && Active[0] == &First && Active[1] == nullptr, "a missing object must be a no-op and must not remove its neighbour");
	Active.Erase(&First);
	SELFTEST_CHECK(Active.IsEmpty(), "the remaining active object must unregister normally");

	// Only the top object is awake. Each contact wakes the support below it.
	SItem Top;
	SItem Extra;
	Active.PushBack(&First);
	Active.PushBack(&Second);
	Active.PushBack(&Top);
	Active.Erase(&First);
	Active.Erase(&Second);
	Active.ForEachGrowing([&](SItem* Item)
	{
		++Item->Visits;
		if (Item == &Top)
		{
			Active.PushBack(&Second);
		}
		else if (Item == &Second)
		{
			Active.PushBack(&First);
		}
		else if (Item == &First)
		{
			Active.PushBack(&Extra);
		}
	});
	SELFTEST_CHECK(Top.Visits == 1 && Second.Visits == 1 && First.Visits == 1 && Extra.Visits == 1,
		"a collision pass must visit every woken support, including appends while draining earlier slots");

	Active.Erase(&First);
	Active.Erase(&Top);
	Active.Erase(&Extra);
	Active.ForEachGrowing([&](SItem* Item)
	{
		++Item->Visits;
		if (Item == &Second)
		{
			Active.PushBack(&Extra);
			Active.PushBack(&Top);
			Active.PushBack(&First);
			Active.Erase(&First);
		}
		else if (Item == &Top)
		{
			Active.PushBack(&First);
		}
	});
	SELFTEST_CHECK(First.Visits == 2 && Second.Visits == 2 && Top.Visits == 2 && Extra.Visits == 2,
		"both later slots and a reoccupied pending slot must be visited exactly once");
	return true;
}

SELFTEST(ini_editable_parent_sections, false)
{
	const char Data[] = "[base]\r\nvalue = 7\r\n[child]:base\r\nother = 11\r\n";
	IReader Reader(const_cast<char*>(Data), sizeof(Data) - 1);
	CInifile Config(&Reader);
	SELFTEST_CHECK(Config.r_u32("child", "value") == 7 && Config.r_u32("child", "other") == 11, "inherited values must be evaluated before editing");
	Config.set_override_names(true);
	Config.MakeEditable();
	Config.w_string("child", "value", "9");
	SELFTEST_CHECK(Config.r_u32("child", "value") == 9, "the evaluated copy must accept edits");
	SELFTEST_CHECK(Config.r_u32("base", "value") == 7 && Config.r_u32("child", "other") == 11, "editing must preserve the parent and inherited values");
	return true;
}

SELFTEST(portable_lifetime_and_packet, false)
{
	NET_Packet Packet;
	constexpr u8 Byte = 0xAB;
	Packet.w_begin(0);
	Packet << Byte;
	Packet.r_pos = u32(sizeof(u16));
	SELFTEST_CHECK(Packet.r_u8() == Byte, "the byte overload must preserve the packet payload");

	struct SLeft
	{
		virtual ~SLeft() = default;
	};
	struct SLifetimeProbe
	{
		size_t* Destructions;
		explicit SLifetimeProbe(size_t* Count) : Destructions(Count) {}
		virtual ~SLifetimeProbe() { ++*Destructions; }
	};
	struct SDerivedProbe : SLeft, SLifetimeProbe
	{
		using SLifetimeProbe::SLifetimeProbe;
	};

	size_t Destroyed = 0;
	SLifetimeProbe* Raw = new SDerivedProbe(&Destroyed);
	xr_delete(Raw);
	SELFTEST_CHECK(Raw == nullptr && Destroyed == 1, "deleting through a second base must destroy once and null the original pointer");

	xr_unique_ptr<SLifetimeProbe> Owned(new SDerivedProbe(&Destroyed));
	Owned.reset();
	SELFTEST_CHECK(Owned == nullptr && Destroyed == 2, "the unique owner must destroy a multiple-inheritance object exactly once");
	return true;
}

// ---------------------------------------------------------------------------
// console commands
// ---------------------------------------------------------------------------
namespace SelfTest
{

class CCC_LevelSelfTest : public IConsole_Command
{
public:
	CCC_LevelSelfTest(const char* N) : IConsole_Command(N)
	{
		bEmptyArgsHandled = true;
	}
	virtual void Execute(const char* args)
	{
		const int Failed = RunAll(true, args);
		if (Failed == 0)
			Msg("* level_selftest: all tests passed");
		else
			Msg("! level_selftest: %d test(s) FAILED", Failed);
		if (Autotest::Active())
			Autotest::Complete(Failed == 0);
	}
	virtual void Info(TInfo& I)
	{
		xr_strcpy(I, "run the sandbox/level-resource self tests");
	}
};

SELFTEST(autotest_command_quoting, false)
{
	char Command[64];
	xr_strcpy(Command, "\"load cs_viewer_base\"");
	Autotest::NormalizeCommand(Command);
	SELFTEST_CHECK(0 == xr_strcmp(Command, "load cs_viewer_base"), "a quoted multi-word autotest command must reach the console without outer quotes");
	xr_strcpy(Command, "level_selftest");
	Autotest::NormalizeCommand(Command);
	SELFTEST_CHECK(0 == xr_strcmp(Command, "level_selftest"), "an unquoted command must remain unchanged");
	xr_strcpy(Command, " \t\"level_selftest\" \r\n");
	Autotest::NormalizeCommand(Command);
	SELFTEST_CHECK(0 == xr_strcmp(Command, "level_selftest"), "outer whitespace must not prevent removal of command quotes");
	xr_strcpy(Command, "\"\"");
	Autotest::NormalizeCommand(Command);
	SELFTEST_CHECK(Command[0] == 0, "an empty quoted command must remain empty");
	return true;
}

void RegisterConsoleCommands()
{
	CMD1(CCC_LevelSelfTest, "level_selftest");
}

} // namespace SelfTest
#else
#include "StdAfx.h"
#include "LevelSelfTests.h"

namespace SelfTest
{
	void Register(const char*, TestFn, bool) {}
	int RunAll(bool, const char*) { return 0; }
	bool StartupFlagPresent() { return false; }
	void RunStartupTests() {}
	void RegisterConsoleCommands() {}
}
#endif
