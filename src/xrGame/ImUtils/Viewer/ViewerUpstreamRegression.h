#pragma once

#include "../../../xrEngine/xr_level_controller.h"

class CCar;
class CActor;

namespace ImUtils::Viewer
{
class CViewerSession;

class CViewerUpstreamRegression
{
public:
	enum class EStage : u8
	{
		Inactive,
		WaitActor,
		SpawnCar,
		WaitCar,
		EnterCar,
		CoastExit,
		BrakeExit,
		TireContacts,
		Weapon,
		Shell,
		Render,
		Input,
		Finished,
	};

	void Start(CViewerSession& session);
	void Tick(CViewerSession& session);
	void Abort(CViewerSession& session);
	bool Active() const { return Stage != EStage::Inactive && Stage != EStage::Finished; }

private:
	void Finish(CViewerSession& session, bool passed, const char* reason);
	bool EnterCar(CViewerSession& session, CCar& car, CActor& actor);

	EStage Stage = EStage::Inactive;
	u32 Wait = 0;
	u32 Ticks = 0;
	int CarId = -1;
	int ShellId = -1;
	u32 ShellRemovalStartedMs = 0;
	Fvector CarPosition = {};
	float DriveSeconds = 0.f;
	bool TireEnabled = false;
	bool CaptureEnabled = false;
	int TireFlag = 0;
	_binding Bindings[3] = {};
	bool BindingsCaptured = false;
	bool InputCaptured = false;
	bool ShellFixtureInstalled = false;
};
}
