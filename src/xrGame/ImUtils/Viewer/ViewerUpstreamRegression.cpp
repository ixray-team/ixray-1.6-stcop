#include "StdAfx.h"

#if defined(IXRAY_UNIT_TEST)
#include "ViewerUpstreamRegression.h"
#include "ViewerSession.h"
#include "../../Vehicles/Car/Car.h"
#include "../../Actor.h"
#include "../../ActorEffector.h"
#include "../../Inventory.h"
#include "../../Weapon.h"
#include "../../Shell.h"
#include "../../HUDManager.h"
#include "../../GamePersistent.h"
#include "../../Level.h"
#include "../../ai_space.h"
#include "../../level_graph.h"
#include "../../PHSkeleton.h"
#include "../../xrServer.h"
#include "../../game_sv_base.h"
#include "../../../xrEngine/Autotest.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrEngine/xr_input.h"
#include "../../../xrEngine/IInputReceiver.h"

namespace ImUtils::Viewer::ViewerUpstreamDetail
{
class CInputReceiver final : public IInputReceiver
{
public:
	xr_map<int, u32> Press;
	xr_map<int, u32> Release;
	xr_map<int, u32> Hold;

	bool IR_WantKeyChords() override { return true; }
	void IR_OnKeyboardPress(int dik) override { ++Press[dik]; }
	void IR_OnKeyboardRelease(int dik) override { ++Release[dik]; }
	void IR_OnKeyboardHold(int dik) override { ++Hold[dik]; }
	void Clear()
	{
		Press.clear();
		Release.clear();
		Hold.clear();
	}
	u32 Count(const xr_map<int, u32>& events, int dik) const
	{
		const auto it = events.find(dik);
		return it == events.end() ? 0 : it->second;
	}
};

class CInputScope
{
public:
	CInputScope(_binding (&bindings)[3]) : Bindings(bindings), Capture(GImGUIManager->IsCapturingInputs())
	{
		for (u32 i = 0; i < 3; ++i)
			Original[i] = Bindings[i];
		GImGUIManager->SetCaptureInputs(false);
		pInput->iCapture(&Receiver);
	}
	~CInputScope()
	{
		GImGUIManager->SetCaptureInputs(false);
		for (int key : { SDL_SCANCODE_LCTRL, SDL_SCANCODE_K })
			pInput->KeyboardButtonUpdate(static_cast<SDL_Scancode>(key), false);
		pInput->OnFrame();
		if (pInput->CurrentIR() == &Receiver)
			pInput->iRelease(&Receiver);
		for (u32 i = 0; i < 3; ++i)
			Bindings[i] = Original[i];
		GImGUIManager->SetCaptureInputs(Capture);
	}
	CInputReceiver Receiver;
private:
	_binding (&Bindings)[3];
	_binding Original[3] = {};
	bool Capture = false;
};

bool CheckInput(_binding (&bindings)[3])
{
	CInputScope scope(bindings);
	auto& input = scope.Receiver;
	auto check = [](bool condition, const char* message)
	{
		if (!condition)
			Msg("! [upstream-input] %s", message);
		return condition;
	};
	_keyboard* chord = keyname_to_ptr("kLCONTROL+kK");
	_keyboard* hold = keyname_to_ptr("kK:hold");
	_keyboard* twice = keyname_to_ptr("kK:double");
	if (!check(chord && hold && twice, "cannot create test chords"))
		return false;
	g_key_bindings[kCUSTOM1].m_keyboard[0] = chord;
	g_key_bindings[kCUSTOM2].m_keyboard[0] = hold;
	g_key_bindings[kCUSTOM3].m_keyboard[0] = twice;

	pInput->KeyboardButtonUpdate(SDL_SCANCODE_LCTRL, true);
	pInput->OnFrame();
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, true);
	pInput->OnFrame();
	if (!check(input.Count(input.Press, chord->dik) == 1 && input.Count(input.Press, SDL_SCANCODE_K) == 0, "chord did not replace the raw key") ||
		!check(pInput->iGetAsyncKeyState(chord->dik), "chord has no held state"))
		return false;
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_LCTRL, false);
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, false);
	pInput->OnFrame();
	if (!check(input.Count(input.Release, chord->dik) == 1 && input.Count(input.Release, SDL_SCANCODE_K) == 0, "chord release leaked a raw key"))
		return false;

	input.Clear();
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, true);
	pInput->OnFrame();
	if (!check(input.Count(input.Press, hold->dik) == 0 && input.Count(input.Press, SDL_SCANCODE_K) == 0, "hold fired before its threshold"))
		return false;
	pInput->AdvanceRoutesForTest(psKeyHoldTime + 1);
	if (!check(input.Count(input.Press, hold->dik) == 1 && pInput->iGetAsyncKeyState(hold->dik), "hold did not fire after its threshold"))
		return false;
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, false);
	pInput->OnFrame();
	if (!check(input.Count(input.Release, hold->dik) == 1, "hold did not release"))
		return false;

	input.Clear();
	for (int press = 0; press < 2; ++press)
	{
		pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, true);
		pInput->OnFrame();
		pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, false);
		pInput->OnFrame();
		pInput->AdvanceRoutesForTest(10);
	}
	if (!check(input.Count(input.Press, twice->dik) == 1 && input.Count(input.Press, SDL_SCANCODE_K) == 0, "double-click did not select the virtual key"))
		return false;
	input.Clear();
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, true);
	pInput->OnFrame();
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, false);
	pInput->OnFrame();
	pInput->AdvanceRoutesForTest(psKeyDoubleTime + 1);
	if (!check(input.Count(input.Press, SDL_SCANCODE_K) == 1 && input.Count(input.Release, SDL_SCANCODE_K) == 1 && input.Count(input.Press, twice->dik) == 0, "single-click was swallowed or produced double-click"))
		return false;

	input.Clear();
	pInput->KeyboardButtonUpdate(SDL_SCANCODE_K, true);
	pInput->OnFrame();
	GImGUIManager->SetCaptureInputs(true);
	const u32 pressCount = input.Press.size() + input.Release.size() + input.Hold.size();
	pInput->OnFrame();
	if (!check(input.Press.size() + input.Release.size() + input.Hold.size() == pressCount, "Viewer capture generated extra input"))
		return false;
	if (!check(!pInput->iGetAsyncKeyState(hold->dik) && !pInput->iGetAsyncKeyState(chord->dik) && !pInput->iGetAsyncKeyState(twice->dik), "Viewer retained a virtual key while capturing"))
		return false;
	GImGUIManager->SetCaptureInputs(false);
	Msg("* [upstream-input] chord, hold, double-click and Viewer capture -> PASS");
	return true;
}

void Throttle(CViewerSession& session, bool pressed, bool initial = false)
{
	const int key = get_action_dik(kFWD);
	if (key <= 0)
		return;
	if (pressed && initial)
		session.GetLevel()->IR_OnKeyboardPress(key);
	if (pressed)
		session.GetLevel()->IR_OnKeyboardHold(key);
	else
		session.GetLevel()->IR_OnKeyboardRelease(key);
}

CCar* FindCar(CViewerSession& session, int id)
{
	CLevel* level = session.GetLevel();
	if (level == nullptr || id < 0)
		return nullptr;
	CObject* object = level->Objects.net_Find(ALife::_OBJECT_ID(id));
	return object != nullptr ? object->cast_car() : nullptr;
}
}

namespace ImUtils::Viewer::ViewerSessionDetail
{
bool FindLocalClientID(xrServer* server, ClientID& out);
}

namespace ImUtils::Viewer::ViewerUpstreamDetail
{
constexpr char ShellFixtureSection[] = "viewer_shell_regression";

bool ShellVisualExists(const char* section)
{
	const char* visual = pSettings->read_if_exists<str_c>(section, "visual", "");
	if (visual == nullptr || visual[0] == 0)
		return false;
	xr_string normalized = visual;
	if (strext(normalized.c_str()) == nullptr)
		normalized += ".ogf";
	if (normalized.size() >= sizeof(string_path))
		return false;
	string_path resolved;
	return FS.exist(resolved, _game_meshes_, normalized.c_str()) != nullptr;
}

bool InstallShellFixture(bool& installed)
{
	installed = false;
	if (CWeapon::ValidShellSectionForTest(ShellFixtureSection) && ShellVisualExists(ShellFixtureSection))
		return true;
	if (pSettings->section_exist(ShellFixtureSection))
		return false;

	const char* visuals[] = {
		"weapons\\ammo\\ammo_545x39_fmj.ogf",
		"dynamics\\weapons\\wpn_ammo\\ammo_545x39_fmj.ogf",
	};
	const char* visual = nullptr;
	string_path path;
	for (const char* candidate : visuals)
	{
		if (FS.exist(path, _game_meshes_, candidate) != nullptr)
		{
			visual = candidate;
			break;
		}
	}
	if (visual == nullptr)
	{
		Msg("! [upstream] no installed physical-shell OGF is available");
		return false;
	}

	CInifile::Sect section;
	section.Name = ShellFixtureSection;
	auto addLine = [&section](const char* key, const char* value)
	{
		auto& line = section.Data.emplace_back();
		line.first = key;
		line.second = value;
	};
	addLine("class", "SHELL_S_");
	addLine("remove_time", "60");
	addLine("visual", visual);
	auto& sections = pSettings->sections();
	const auto position = std::lower_bound(sections.begin(), sections.end(), ShellFixtureSection,
		[](const CInifile::Sect& value, const char* name) { return xr_strcmp(value.Name.c_str(), name) < 0; });
	sections.insert(position, std::move(section));
	installed = true;
	return CWeapon::ValidShellSectionForTest(ShellFixtureSection) && ShellVisualExists(ShellFixtureSection);
}

void RemoveShellFixture()
{
	auto& sections = pSettings->sections();
	const auto position = std::find_if(sections.begin(), sections.end(),
		[](const CInifile::Sect& section) { return xr_strcmp(section.Name.c_str(), ShellFixtureSection) == 0; });
	if (position != sections.end())
		sections.erase(position);
}

int SpawnStockCar(CViewerSession& session, const Fvector& position)
{
	struct SVehicleAsset
	{
		const char* Visual;
		const char* Definition;
	};
	constexpr SVehicleAsset Assets[] = {
		{ "dynamics\\vehicles\\btr\\veh_btr_script_u_01.ogf", "models/vehicles/veh_btr_script_u_01.ltx" },
		{ "physics\\vehicles\\btr\\veh_btr_script_u_01.ogf", "models/vehicles/veh_btr_script_u_01.ltx" },
		{ "physics\\vehicles\\btr\\veh_btr_u_01.ogf", "models/vehicles/veh_btr_u_01.ltx" },
		{ "physics\\vehicles\\niva\\veh_niva_u_01.ogf", "models/vehicles/veh_niva_u_01.ltx" },
		{ "physics\\vehicles\\uaz\\veh_uaz_u_01.ogf", "models/vehicles/veh_uaz_u_01.ltx" },
		{ "dynamics\\vehicles\\btr\\veh_btr_u_01.ogf", "models/vehicles/veh_btr_u_01.ltx" },
		{ "dynamics\\vehicles\\niva\\veh_niva_u_01.ogf", "models/vehicles/veh_niva_u_01.ltx" },
		{ "dynamics\\vehicles\\uaz\\veh_uaz_u_01.ogf", "models/vehicles/veh_uaz_u_01.ltx" },
	};
	const char* visual = nullptr;
	const char* definitionPath = nullptr;
	string_path path;
	for (const SVehicleAsset& asset : Assets)
	{
		const bool meshExists = FS.exist(path, "$game_meshes$", asset.Visual) != nullptr;
		const bool definitionExists = FS.exist(path, "$game_config$", asset.Definition) != nullptr;
		Msg("* [upstream] vehicle candidate '%s': mesh=%d config=%d", asset.Visual, meshExists, definitionExists);
		if (meshExists && definitionExists)
		{
			visual = asset.Visual;
			definitionPath = asset.Definition;
			break;
		}
	}
	CLevel* level = session.GetLevel();
	xrServer* server = level != nullptr ? level->RemoteServerEndpoint() : nullptr;
	if (visual == nullptr || server == nullptr || server->game == nullptr)
	{
		Msg("! [upstream] car prerequisites: visual='%s' level=%p server=%p game=%p", visual != nullptr ? visual : "<missing>", level, server, server != nullptr ? server->game : nullptr);
		return -1;
	}
	CSE_Abstract* entity = level->spawn_item("m_car", position, ai().level_graph().vertex_id(position), ALife::INVALID_OBJECT_ID, true);
	if (entity == nullptr)
	{
		Msg("! [upstream] m_car factory returned no entity; section=%d", pSettings->section_exist("m_car"));
		return -1;
	}
	CSE_ALifeCar* car = smart_cast<CSE_ALifeCar*>(entity);
	if (car == nullptr)
	{
		Msg("! [upstream] m_car entity has incompatible type: section='%s' class=%u visual-base=%d", entity->s_name.c_str(), entity->m_tClassID, dynamic_cast<CSE_ALifeDynamicObjectVisual*>(entity) != nullptr);
		F_entity_Destroy(entity);
		return -1;
	}
	car->set_visual(visual);
	IReader* definition = FS.r_open("$game_config$", definitionPath);
	if (definition == nullptr)
	{
		Msg("! [upstream] m_car definition is unavailable: %s", definitionPath);
		F_entity_Destroy(entity);
		return -1;
	}
	const xr_string definitionText(static_cast<const char*>(definition->pointer()), definition->length());
	entity->m_ini_string = definitionText.c_str();
	FS.r_close(definition);
	ClientID clientId = level->GetClientID();
	if (clientId.value() == 0 && !ViewerSessionDetail::FindLocalClientID(server, clientId))
	{
		Msg("! [upstream] no local client for m_car spawn");
		F_entity_Destroy(entity);
		return -1;
	}
	CSE_Abstract* spawned = server->game->spawn_end(entity, clientId);
	if (spawned == nullptr)
	{
		Msg("! [upstream] server rejected m_car spawn");
		F_entity_Destroy(entity);
		return -1;
	}
	Msg("* [upstream] spawned generic stock car with visual '%s'", visual);
	return int(spawned->ID);
}
}

namespace ImUtils::Viewer
{
void CViewerUpstreamRegression::Start(CViewerSession& session)
{
	Stage = EStage::WaitActor;
	Wait = 0;
	Ticks = 0;
	CarId = -1;
	ShellId = -1;
	ShellRemovalStartedMs = 0;
	TireEnabled = false;
	CaptureEnabled = GImGUIManager->IsCapturingInputs();
	BindingsCaptured = false;
	InputCaptured = false;
	int min = 0, max = 1;
	TireFlag = Console->GetInteger("r4_tire_deformation", min, max);
	if (!ViewerUpstreamDetail::InstallShellFixture(ShellFixtureInstalled))
	{
		Finish(session, false, "cannot register the isolated physical-shell fixture");
		return;
	}
	Msg("* [upstream] starting stock subsystem regression");
}

bool CViewerUpstreamRegression::EnterCar(CViewerSession& session, CCar& car, CActor& actor)
{
	Fvector center;
	car.Center(center);
	const Fmatrix& world = car.XFORM();
	const Fvector directions[] = { world.i, Fvector(world.i).invert(), world.k, Fvector(world.k).invert() };
	for (const Fvector& direction : directions)
	{
		Fvector position = Fvector(center).mad(direction, 2.2f);
		Fvector look = Fvector(center).sub(position).normalize_safe();
		actor.SetActorPosition(position);
		float yaw = 0.f, pitch = 0.f;
		look.getHP(yaw, pitch);
		if (actor.cam_Active() != nullptr)
			actor.cam_Active()->Set(yaw, pitch, 0.f);
		if (car.Enter(position, look, position))
		{
			actor.attach_Vehicle(&car);
			const int engine = get_action_dik(kENGINE);
			if (engine > 0 && !car.IsEngineOn())
			{
				car.OnKeyboardPress(engine);
				car.OnKeyboardRelease(engine);
			}
			return car.IsEngineOn() && car.Engaged() && actor.Holder() == &car;
		}
	}
	return false;
}

void CViewerUpstreamRegression::Finish(CViewerSession& session, bool passed, const char* reason)
{
	if (ShellFixtureInstalled)
	{
		ViewerUpstreamDetail::RemoveShellFixture();
		ShellFixtureInstalled = false;
	}
	if (TireEnabled)
	{
		string64 command;
		xr_sprintf(command, "r4_tire_deformation %d", TireFlag);
		Console->Execute(command);
		TireEnabled = false;
	}
	GImGUIManager->SetCaptureInputs(CaptureEnabled);
	Msg("* [upstream] %s: %s", passed ? "PASS" : "FAIL", reason);
	Stage = EStage::Finished;
	if (Autotest::Active())
		Autotest::Complete(passed);
}

void CViewerUpstreamRegression::Abort(CViewerSession& session)
{
	if (Active())
		Finish(session, false, "session stopped before completion");
}

void CViewerUpstreamRegression::Tick(CViewerSession& session)
{
	if (!Active())
		return;
	if (!session.IsActive() || !session.GetLevel())
	{
		Finish(session, false, "level disappeared");
		return;
	}
	CLevelSlotGuard context(&session, session.SessionLevel, session.ViewerState.Primary);
	++Ticks;
	if (++Wait > 3600 || Ticks > 18000)
	{
		Finish(session, false, "stage timed out");
		return;
	}
	auto advance = [this](EStage next)
	{
		Stage = next;
		Wait = 0;
	};
	CActor* actor = session.SessionActor;
	CCar* car = ViewerUpstreamDetail::FindCar(session, CarId);
	switch (Stage)
	{
	case EStage::WaitActor:
		if (Wait == 1)
		{
			if (actor == nullptr)
			{
				session.Preset.ArmActor = true;
				if (!session.SpawnActorNow())
				{
					Finish(session, false, "cannot create the stock actor");
					return;
				}
			}
			else if (actor->inventory().ActiveItem() == nullptr)
			{
				ALife::_OBJECT_ID weapon = ALife::INVALID_OBJECT_ID;
				if (!session.SpawnSectionNow("wpn_ak74", &weapon))
				{
					Finish(session, false, "cannot spawn the stock weapon");
					return;
				}
				session.PendingArmWeaponId = u16(weapon);
				session.ArmWaitFrames = 0;
			}
			return;
		}
		if (actor == nullptr || actor->inventory().ActiveItem() == nullptr)
			return;
		advance(EStage::SpawnCar);
		break;
	case EStage::SpawnCar:
	{
		Fvector spawn = session.AimPointOnTerrain();
		spawn.x = 0.f;
		spawn.z = 0.f;
		CarId = ViewerUpstreamDetail::SpawnStockCar(session, spawn);
		if (CarId < 0)
		{
			Finish(session, false, "no stock car section can be spawned");
			return;
		}
		advance(EStage::WaitCar);
		break;
	}
	case EStage::WaitCar:
		if (car == nullptr || car->Visual() == nullptr)
			return;
		if (Wait < 60)
			return;
		if (IKinematics* model = smart_cast<IKinematics*>(car->Visual()))
		{
			const CInifile* ini = model->LL_UserData();
			Msg("* [upstream] car visual='%s' ini=%p definition=%d drive=%d brake=%d steer=%d", car->cNameVisual().c_str(), ini,
				ini != nullptr && ini->section_exist("car_definition"), ini != nullptr && ini->line_exist("car_definition", "driving_wheels"),
				ini != nullptr && ini->line_exist("car_definition", "breaking_wheels"), ini != nullptr && ini->line_exist("car_definition", "steering_wheels"));
		}
		advance(EStage::EnterCar);
		break;
	case EStage::EnterCar:
		if (actor == nullptr)
		{
			Finish(session, false, "actor disappeared before entering the car");
			return;
		}
		if (!EnterCar(session, *car, *actor))
		{
			if (Wait % 120 == 0)
				Msg("* [upstream] waiting for a stock entry door");
			return;
		}
		CarPosition = car->Position();
		DriveSeconds = 0.f;
		ViewerUpstreamDetail::Throttle(session, true, true);
		advance(EStage::CoastExit);
		break;
	case EStage::CoastExit:
		ViewerUpstreamDetail::Throttle(session, true);
		DriveSeconds += session.TickDeltaSeconds;
		if (DriveSeconds < 2.f)
			return;
		actor->detach_Vehicle();
		advance(EStage::BrakeExit);
		break;
	case EStage::BrakeExit:
		if (Wait == 1)
		{
			if (car->HasBrakingWheelsForTest() || actor->Holder() != nullptr)
			{
				Finish(session, false, "throttle exit applied brakes instead of coasting");
				return;
			}
			if (!EnterCar(session, *car, *actor))
			{
				Finish(session, false, "second stock car entry failed");
				return;
			}
			ViewerUpstreamDetail::Throttle(session, true, true);
			return;
		}
		if (Wait > 1 && Wait < 40)
			ViewerUpstreamDetail::Throttle(session, true);
		if (Wait == 40)
		{
			car->OnKeyboardRelease(get_action_dik(kFWD));
			Msg("* [upstream] neutral pedal state before exit 0x%02X, braking wheels=%u", car->ExitInputForTest(), car->BrakingWheelCountForTest());
			actor->detach_Vehicle();
			return;
		}
		if (Wait < 42)
			return;
		if (!car->HasBrakingWheelsForTest())
		{
			Msg("! [upstream] neutral-exit state: sprint=%d speed=%.3f engine=%d holder=%p ticks=%u input=0x%02X braking-wheels=%u", car->IsSprintHeld(), car->GetSpeedKmH(), car->IsEngineOn(), actor->Holder(), Wait, car->ExitInputForTest(), car->BrakingWheelCountForTest());
			Finish(session, false, "neutral exit did not apply brakes");
			return;
		}
		if (car->Position().distance_to(CarPosition) < 0.001f)
		{
			Finish(session, false, "car did not move under ordinary throttle");
			return;
		}
		Msg("* [upstream] stock entry, throttle coast and neutral exit brakes -> PASS");
		advance(EStage::TireContacts);
		break;
	case EStage::TireContacts:
	{
		if (Wait == 1)
		{
			Fvector center;
			car->Center(center);
			session.SetCameraFocus(center, car->Radius() * 2.5f + 3.f, deg2rad(-15.f));
		}
		if (!TireEnabled)
		{
			Console->Execute("r4_tire_deformation 1");
			TireEnabled = true;
		}
		const u32 bound = car->EnableTireTest();
		IKinematics::TireTestStats stats;
		car->ReadTireTestStats(stats);
		if (Wait % 60 == 0)
			Msg("* [upstream] tires bound=%u stats=%u/%u/%u dry-glass=%u window=%u gauges=%u physical=%u generation=%u/%u/%u pose-frame=%u car=(%.2f,%.2f,%.2f) ticks=%llu visible=%d ready=%d freecam=%d", bound, stats.BoundWheels, stats.ContactWheels,
				stats.DeformedWheels, stats.DryGlassSurfaces, stats.WindowSurfaces, stats.GaugeSurfaces, stats.PhysicsContactWheels, stats.PhysicsGeneration, stats.RenderGeneration, stats.CurrentGeneration, stats.PoseFrame,
				car->Position().x, car->Position().y, car->Position().z, static_cast<unsigned long long>(session.GetState().SimulationTicks),
				ViewerWindowWasVisible(), session.Renderer.IsReady(), session.GetState().FreeCamActive);
		if (bound == 0 || stats.BoundWheels == 0 || stats.PhysicsContactWheels == 0 || stats.ContactWheels == 0 || stats.DeformedWheels == 0 || stats.PoseFrame == u32(-1))
			return;
		if (stats.WindowSurfaces > 0 && stats.DryGlassSurfaces == 0)
			return;
		if (stats.WindowSurfaces == 0)
			Msg("* [upstream] the selected stock OGF has no dashboard material; the separate rigid-glass reset check applies");
		Msg("* [upstream] physical tire contacts and rendered R4 deformation -> PASS");
		advance(EStage::Weapon);
		break;
	}
	case EStage::Weapon:
	{
		if (actor == nullptr || actor->Holder() != nullptr)
		{
			Finish(session, false, "actor is not on foot for the firing check");
			return;
		}
		CWeapon* weapon = actor->inventory().ActiveItem() != nullptr ? actor->inventory().ActiveItem()->cast_weapon() : nullptr;
		if (weapon == nullptr)
		{
			constexpr u16 slots[] = { INV_SLOT_2, INV_SLOT_3, KNIFE_SLOT, BINOCULAR_SLOT };
			constexpr EGameActions actions[] = { kWPN_2, kWPN_3, kWPN_1, kWPN_6 };
			for (u32 index = 0; index < std::size(slots); ++index)
			{
				PIItem item = actor->inventory().ItemFromSlot(slots[index]);
				if (item == nullptr || item->cast_weapon() == nullptr || actor->inventory().IsSlotBlocked(item))
					continue;
				for (int key = 0; key < SDL_SCANCODE_COUNT; ++key)
				{
					if (!is_binded(actions[index], key))
						continue;
					session.GetLevel()->IR_OnKeyboardPress(key);
					session.GetLevel()->IR_OnKeyboardRelease(key);
					return;
				}
			}
			if (Wait > 120)
			{
				Finish(session, false, "the stock weapon cannot be selected after leaving the car");
				return;
			}
			return;
		}
		auto verifyDirection = [&](bool zoom)
		{
			Fvector position, direction;
			actor->g_fireParams(weapon, position, direction);
			float distance = session.SessionHudManager->GetCurrentRayQuery().range;
			clamp(distance, 1.f, 1000.f);
			Fvector expected = Fvector(actor->Cameras().Position()).mad(actor->Cameras().Direction(), distance).sub(position).normalize_safe();
			const float dot = expected.dotproduct(direction);
			if (!fis_zero(direction.magnitude() - 1.f, 0.01f) || dot < 0.999f)
			{
				Msg("! [upstream] firing direction zoom=%d dot=%.6f", zoom, dot);
				return false;
			}
			return true;
		};
		if (!verifyDirection(false))
		{
			Finish(session, false, "hip-fire ray diverged from the active actor/HUD target");
			return;
		}
		weapon->OnZoomIn();
		if (Wait > 120)
		{
			const bool passed = verifyDirection(true);
			weapon->OnZoomOut();
			if (!passed)
			{
				Finish(session, false, "zoom ray diverged from the active actor/HUD target");
				return;
			}
			Msg("* [upstream] stock hip-fire and zoom ray directions -> PASS");
			advance(EStage::Shell);
		}
		break;
	}
	case EStage::Shell:
	{
		if (ShellId < 0)
		{
			CWeapon* weapon = actor->inventory().ActiveItem()->cast_weapon();
			const char* configured = pSettings->read_if_exists<str_c>("wpn_ak74", "shell_section", "");
			const char* candidates[] = { ViewerUpstreamDetail::ShellFixtureSection, configured, "shell_5.45", "shell_ak74", "shell_7.62" };
			const char* section = nullptr;
			for (const char* candidate : candidates)
			{
				if (candidate != nullptr && candidate[0] != 0 && CWeapon::ValidShellSectionForTest(candidate) && ViewerUpstreamDetail::ShellVisualExists(candidate))
				{
					section = candidate;
					break;
				}
			}
			if (section == nullptr)
			{
				Finish(session, false, "no valid physical-shell fixture");
				return;
			}
			Fvector position = car->Position();
			position.y += 2.5f;
			weapon->SpawnShellForTest(section, position, Fvector().set(0.f, -1.f, 0.f));
			const u32 count = session.GetLevel()->Objects.o_count();
			for (u32 index = 0; index < count; ++index)
			{
				CObject* object = session.GetLevel()->Objects.o_get_by_iterator(index);
				CShell* shell = dynamic_cast<CShell*>(object);
				if (shell != nullptr && shell->cNameSect() == section)
				{
					ShellId = shell->ID();
					if (shell->IsRemoving())
					{
						Finish(session, false, "shell was scheduled for removal before car contact");
						return;
					}
					break;
				}
			}
			if (ShellId < 0)
			{
				Finish(session, false, "stock shell spawn produced no client object");
				return;
			}
			return;
		}
		CObject* object = session.GetLevel()->Objects.net_Find(ALife::_OBJECT_ID(ShellId));
		CShell* shell = dynamic_cast<CShell*>(object);
		if (shell != nullptr && !shell->IsRemoving())
			return;
		if (ShellRemovalStartedMs == 0)
		{
			if (object == nullptr || object->getDestroy())
			{
				Finish(session, false, "shell was destroyed without a car-contact removal timer");
				return;
			}
			ShellRemovalStartedMs = Device.dwTimeGlobal;
		}
		if (Device.dwTimeGlobal - ShellRemovalStartedMs < 1600)
			return;
		if (object != nullptr && !object->getDestroy())
		{
			Finish(session, false, "car-contact shell was not removed after 1.5 seconds");
			return;
		}
		Msg("* [upstream] shell removal starts at car contact, not at ejection -> PASS");
		advance(EStage::Render);
		break;
	}
	case EStage::Render:
	{
		if (session.SceneRenderer() == nullptr)
		{
			Finish(session, false, "no stock scene renderer");
			return;
		}
		Fbox dry;
		const bool rigidObserved = session.SceneRenderer()->GetDryGlassForTest(dry);
		if (!rigidObserved || Wait % 120 == 0)
			Msg("* [upstream] rigid observation=%d dry=(%.3f %.3f %.3f)-(%.3f %.3f %.3f)", rigidObserved, dry.min.x, dry.min.y, dry.min.z, dry.max.x, dry.max.y, dry.max.z);
		if (!rigidObserved || dry.min.x != dry.max.x || dry.min.y != dry.max.y || dry.min.z != dry.max.z)
		{
			Finish(session, false, "ordinary OGF inherited vehicle dashboard dry-glass state");
			return;
		}
		Msg("* [upstream] rigid OGF resets dashboard-only glass state -> PASS");
		advance(EStage::Input);
		break;
	}
	case EStage::Input:
		for (u32 i = 0; i < 3; ++i)
			Bindings[i] = g_key_bindings[kCUSTOM1 + i];
		BindingsCaptured = true;
		if (!ViewerUpstreamDetail::CheckInput(Bindings))
		{
			Finish(session, false, "SDL chord routing or Viewer input isolation");
			return;
		}
		BindingsCaptured = false;
		Finish(session, true, "vehicle, input, firing, shell and R4 checks passed");
		break;
	default:
		break;
	}
}
}

namespace ImUtils::Viewer
{
void CViewerSession::StartUpstreamRegression()
{
	if (UpstreamRegression.Active())
	{
		Msg("! viewer_upstream_regression: already running");
		return;
	}
	UpstreamRegression.Start(*this);
}

void CViewerSession::TickUpstreamRegression()
{
	UpstreamRegression.Tick(*this);
}
}
#else
#include "ViewerSession.h"
namespace ImUtils::Viewer
{
void CViewerSession::StartUpstreamRegression() {}
void CViewerSession::TickUpstreamRegression() {}
}
#endif
