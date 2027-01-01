#include "stdafx.h"
#include "string_table.h"

#include "xr_input.h"
#include "xr_level_controller.h"
#include "IInputReceiver.h"
#include "GamepadService.h"
#include "Autotest.h"

CInput *	pInput	= nullptr;
IInputReceiver		dummyController;

ENGINE_API float	psMouseSens			= 0.12f;
ENGINE_API float	psMouseSensScale	= 1.f;
ENGINE_API bool		psMouseInvert		= false;

ENGINE_API float	psGamepadSens		= 0.3f;
ENGINE_API bool		psGamepadInvert		= false;

ENGINE_API bool		psGyroscopeInvertX	= false;
ENGINE_API bool		psGyroscopeInvertY	= false;

ENGINE_API float	psTouchpadSens		= 20.0f;

ENGINE_API int		psKeyHoldTime		= 300;
ENGINE_API int		psKeyDoubleTime		= 250;
ENGINE_API int		psKeyChordTime		= 150;

static bool g_exclusive	= true;
static void on_error_dialog			(bool before)
{
	if (!pInput || !g_exclusive)
		return;

	if (before) {
		pInput->unacquire	();
		return;
	}

	pInput->acquire();
}

CInput::CInput(bool bExclusive, int deviceForInit)
{
	g_exclusive = !!bExclusive;

	Log("Starting INPUT device...");

	ZeroMemory(mouseState, sizeof(mouseState));
	ZeroMemory(KBState, sizeof(KBState));

	GGamepadService = new CGamepadService;

	iCapture(&dummyController);
	Debug.set_on_dialog(&on_error_dialog);

	Device.seqAppActivate.Add(this);
	Device.seqAppDeactivate.Add(this, REG_PRIORITY_HIGH);
	Device.seqFrame.Add(this, REG_PRIORITY_HIGH);
}

CInput::~CInput()
{
	xr_delete(GGamepadService);

	Device.seqFrame.Remove(this);
	Device.seqAppDeactivate.Remove(this);
	Device.seqAppActivate.Remove(this);
}

//-----------------------------------------------------------------------

void CInput::MouseMotion(float dx, float dy, float x, float y)
{
	if (x >= 0.f && y >= 0.f)
		MousePosition.set(x, y);
	mouseMoved = true;
	// Keep the fractional part: with the system pointer scale enabled a single event
	// carries a fraction of a pixel, and truncating it here would stall slow motion.
	offs[0] += dx;
	offs[1] += dy;
}

void CInput::MouseScroll(float d)
{
	mouseScrolled = true;
	offs[2] += d;
}

void CInput::MousePressed(int button)
{
	mouseState[button] = 1;

	// Dispatch the edge right away. The frame-rate diff below loses taps shorter than
	// one frame (press+release inside the same poll collapse to no change), which is
	// exactly what happens at 20 FPS with a quick click.
#if defined(IXR_APPLE_SERIES)
	if (!Device.dwPrecacheFrame && !cbStack.empty() && !GImGUIManager->IsCapturingInputs())
	{
		old_mouseState[button] = 1;
		KeyPress(MOUSE_1 + button);
	}
#endif
}

void CInput::MouseReleased(int button)
{
	mouseState[button] = 0;

#if defined(IXR_APPLE_SERIES)
	if (!Device.dwPrecacheFrame && !cbStack.empty() && !GImGUIManager->IsCapturingInputs())
	{
		old_mouseState[button] = 0;
		KeyRelease(MOUSE_1 + button);
	}
#endif
}

void CInput::KeyboardButtonUpdate(SDL_Scancode scancode, bool IsPressed)
{
#if !defined(IXR_WINDOWS)
	// ISO keyboards report the key that carries `~` as NONUSBACKSLASH, while the
	// "console" action is bound to GRAVE. Deliver the same scancode for both so
	// the console opens on every layout.
	if (scancode == SDL_SCANCODE_NONUSBACKSLASH)
	{
		scancode = SDL_SCANCODE_GRAVE;
	}
#endif
	// Same reasoning as the mouse path: dispatch the edge immediately, keep the polled
	// state for IR_OnKeyboardHold. A tap shorter than one frame must not be dropped.
#if defined(IXR_APPLE_SERIES)
	if (KBState[scancode] != IsPressed && !Device.dwPrecacheFrame && !cbStack.empty()
		&& !GImGUIManager->IsCapturingInputs())
	{
		old_KBState[scancode] = IsPressed;
		if (IsPressed)
		{
			KeyPress((int)scancode);
		}
		else
		{
			KeyRelease((int)scancode);
		}
	}

#endif
	KBState[scancode] = IsPressed;
}

void CInput::GamepadButtonUpdate(int SDLCode, bool IsPressed)
{
	GPState[SDLCode] = IsPressed;
}

#define DEADZONE_RADIUS_UI 0.375f
void CInput::LeftAxisUpdate(bool IsX, float value)
{
	if (IsX)
	{
		LeftAxis.x = value;
	}
	else
	{
		LeftAxis.y = value * -1;
	}

	if (LeftAxis.x < -DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_LSTICK_LEFT, true);
	}
	else if (LeftAxis.x > DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_LSTICK_RIGHT, true);
	}
	else
	{
		if (GPState[DIK_LSTICK_LEFT])
			pInput->GamepadButtonUpdate(DIK_LSTICK_LEFT, false);
		if (GPState[DIK_LSTICK_RIGHT])
			pInput->GamepadButtonUpdate(DIK_LSTICK_RIGHT, false);
	}

	if (LeftAxis.y < -DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_LSTICK_DOWN, true);
	}
	else if (LeftAxis.y > DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_LSTICK_UP, true);
	}
	else
	{
		if (GPState[DIK_LSTICK_DOWN])
			pInput->GamepadButtonUpdate(DIK_LSTICK_DOWN, false);
		if (GPState[DIK_LSTICK_UP])
			pInput->GamepadButtonUpdate(DIK_LSTICK_UP, false);
	}
}

void CInput::RightAxisUpdate(bool IsX, float value)
{
	if (IsX)
	{
		RightAxis.x = value;
	}
	else
	{
		RightAxis.y = value;
	}

	if (RightAxis.x < -DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_RSTICK_LEFT, true);
	}
	else if (RightAxis.x > DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_RSTICK_RIGHT, true);
	}
	else
	{
		if (GPState[DIK_RSTICK_LEFT])
			pInput->GamepadButtonUpdate(DIK_RSTICK_LEFT, false);
		if (GPState[DIK_RSTICK_RIGHT])
			pInput->GamepadButtonUpdate(DIK_RSTICK_RIGHT, false);
	}

	if (RightAxis.y < -DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_RSTICK_UP, true);
	}
	else if (RightAxis.y > DEADZONE_RADIUS_UI)
	{
		pInput->GamepadButtonUpdate(DIK_RSTICK_DOWN, true);
	}
	else
	{
		if (GPState[DIK_RSTICK_DOWN])
			pInput->GamepadButtonUpdate(DIK_RSTICK_DOWN, false);
		if (GPState[DIK_RSTICK_UP])
			pInput->GamepadButtonUpdate(DIK_RSTICK_UP, false);
	}
}

void CInput::AdaptiveTriggerUpdate(bool IsX, float value)
{
	if (IsX)
	{
		AdaptiveTrigger.x = value;
	}
	else
	{
		AdaptiveTrigger.y = value;
	}
}

void CInput::GamepadGyroscopeUpdate(Fvector3 value)
{
	Gyroscope += value;
	gyroscopeMoved = true;
}

void CInput::TouchpadUpdate(Fvector2 value)
{
	Touchpad.add(value);
	touchpadMoved = true;
}

IInputReceiver& CInput::RouteReceiver()
{
	return ExclusiveReceiver != nullptr ? *ExclusiveReceiver : *cbStack.back();
}

void CInput::KeyboardUpdate()
{
	for (size_t i = 0; i < COUNT_KB_BUTTONS; i++)
	{
		bool Pressed = !!KBState[i];
		if (KBState[i] != old_KBState[i])
		{
			old_KBState[i] = KBState[i];
			if (Pressed)
			{
				KeyPress((int)i);
			}
			else
			{
				KeyRelease((int)i);
			}
		}
	}

	for (int i = 0; i < COUNT_KB_BUTTONS; i++)
	{
		if (KBState[i] && !IsKeyRouted(i))
		{
			RouteReceiver().IR_OnKeyboardHold((int)i);
		}
	}

	RoutesUpdate();
}

void CInput::SendPress(int dik)
{
	if (dik >= MOUSE_1 && dik <= MOUSE_8)
		RouteReceiver().IR_OnMousePress(dik - MOUSE_1);
	else
		RouteReceiver().IR_OnKeyboardPress(dik);
}

void CInput::SendRelease(int dik)
{
	if (dik >= MOUSE_1 && dik <= MOUSE_8)
		RouteReceiver().IR_OnMouseRelease(dik - MOUSE_1);
	else
		RouteReceiver().IR_OnKeyboardRelease(dik);
}

bool CInput::IsKeyRouted(int dik)
{
	auto It = KeyRoutes.find(dik);
	return It != KeyRoutes.end() && It->second.Target != dik;
}

void CInput::KeyPress(int dik)
{
	if (!RouteReceiver().IR_WantKeyChords())
	{
		SendPress(dik);
		return;
	}

	auto It = KeyRoutes.find(dik);
	if (It != KeyRoutes.end() && It->second.Stage == 2)
	{
		It->second.Target = It->second.DoubleTarget;
		It->second.Stage = 0;
		SendPress(It->second.Target);
		return;
	}

	SKeyRoute Route;
	Route.PressTarget = dik;

	if (const int Chord = HeldChord(dik))
	{
		Route.Target = Chord;
		SendPress(Chord);
		KeyRoutes[dik] = Route;
		return;
	}

	int Vdik = VKEY_BASE;
	for (const SKeyChord& Chord : key_chords())
	{
		const int ChordDik = Vdik++;
		if (Chord.Dik != dik || !is_key_bound(ChordDik))
			continue;

		switch (Chord.Trigger)
		{
		case EKeyTrigger::Press: Route.Waiting = psKeyChordTime > 0; break;
		case EKeyTrigger::Hold: Route.HoldTarget = ChordDik; break;
		case EKeyTrigger::Double: Route.DoubleTarget = ChordDik; break;
		}
	}

	if (Route.Waiting || Route.HoldTarget || Route.DoubleTarget)
	{
		Route.Time = dwCurTime;
		Route.Stage = 1;
		KeyRoutes[dik] = Route;
		return;
	}

	SendPress(dik);
	KeyRoutes.erase(dik);
}

int CInput::HeldChord(int dik)
{
	int Result = 0;
	size_t Best = 0;
	int Vdik = VKEY_BASE;
	for (const SKeyChord& Chord : key_chords())
	{
		const int ChordDik = Vdik++;
		if (Chord.Dik == dik && Chord.Trigger == EKeyTrigger::Press && Chord.Modifiers.size() > Best && is_key_bound(ChordDik)
			&& std::ranges::all_of(Chord.Modifiers, [this](int Modifier) { return iGetAsyncKeyState(Modifier); }))
		{
			Result = ChordDik;
			Best = Chord.Modifiers.size();
		}
	}
	return Result;
}

void CInput::KeyRelease(int dik)
{
	auto It = KeyRoutes.find(dik);
	if (It == KeyRoutes.end())
	{
		SendRelease(dik);
		return;
	}

	SKeyRoute& Route = It->second;
	if (Route.Stage == 1 && Route.DoubleTarget)
	{
		Route.Stage = 2;
		Route.Time = dwCurTime;
		return;
	}

	if (Route.Stage == 1)
	{
		const int Chord = Route.Waiting ? HeldChord(dik) : 0;
		Route.Target = Chord ? Chord : Route.PressTarget;
		SendPress(Route.Target);
	}

	if (Route.Stage != 2)
		SendRelease(Route.Target);

	KeyRoutes.erase(It);
}

void CInput::RoutesUpdate()
{
	for (auto It = KeyRoutes.begin(); It != KeyRoutes.end();)
	{
		SKeyRoute& Route = It->second;
		const u32 Elapsed = dwCurTime - Route.Time;

		if (Route.Stage == 1)
		{
			const int Chord = Route.Waiting && Elapsed < u32(psKeyChordTime) ? HeldChord(It->first) : 0;
			const int Limit = Route.HoldTarget ? psKeyHoldTime : Route.DoubleTarget ? psKeyDoubleTime : psKeyChordTime;
			if (Chord || Elapsed >= u32(Limit))
			{
				Route.Target = Chord ? Chord : Route.HoldTarget ? Route.HoldTarget : Route.PressTarget;
				Route.Stage = 0;
				SendPress(Route.Target);
			}
		}
		else if (Route.Stage == 2 && Elapsed >= u32(psKeyDoubleTime))
		{
			SendPress(Route.PressTarget);
			SendRelease(Route.PressTarget);
			It = KeyRoutes.erase(It);
			continue;
		}

		if (Route.Stage == 0 && Route.Target >= VKEY_BASE)
			RouteReceiver().IR_OnKeyboardHold(Route.Target);

		++It;
	}
}

void CInput::RoutesReset()
{
	for (const auto& [Dik, Route] : KeyRoutes)
	{
		if (Route.Stage == 0 && Route.Target >= VKEY_BASE)
			RouteReceiver().IR_OnKeyboardRelease(Route.Target);
	}
	KeyRoutes.clear();
}

void CInput::GamepadUpdate()
{
	if (GGamepadService->GamePadDevice == nullptr)
	{
		return;
	}

	GGamepadService->Update();
	if (cbStack.empty())
	{
		return;
	}

	IInputReceiver* KeyHolder = &RouteReceiver();

	KeyHolder->IR_GamepadUpdateStick(0, LeftAxis);
	KeyHolder->IR_GamepadUpdateStick(1, RightAxis);

	KeyHolder->IR_GamepadUpdateStick(2, AdaptiveTrigger);

	for (size_t i = 0; i < COUNT_GP_BUTTONS; i++)
	{
		bool Pressed = !!GPState[i];
		if (GPState[i] != old_GPState[i])
		{
			old_GPState[i] = GPState[i];

			if (Pressed)
			{
				KeyHolder->IR_GamepadKeyPress((int)i);
			}
			else
			{
				KeyHolder->IR_GamepadKeyRelease((int)i);
			}
		}
	}

	for (int i = 0; i < COUNT_GP_BUTTONS; i++)
	{
		if (GPState[i])
		{
			KeyHolder->IR_GamepadKeyHold((int)i);
		}
	}
}

const xr_map<int, char> russian_lookup_key_table = {
	{ SDL_SCANCODE_F, 0xE0 },
	{ SDL_SCANCODE_COMMA, 0xE1 },
	{ SDL_SCANCODE_D, 0xE2 },
	{ SDL_SCANCODE_U, 0xE3 },
	{ SDL_SCANCODE_L, 0xE4 },
	{ SDL_SCANCODE_T, 0xE5 },
	{ SDL_SCANCODE_SEMICOLON, 0xE6 },
	{ SDL_SCANCODE_P, 0xE7 },
	{ SDL_SCANCODE_B, 0xE8 },
	{ SDL_SCANCODE_Q, 0xE9 },
	{ SDL_SCANCODE_R, 0xEA },
	{ SDL_SCANCODE_K, 0xEB },
	{ SDL_SCANCODE_V, 0xEC },
	{ SDL_SCANCODE_Y, 0xED }, 
	{ SDL_SCANCODE_J, 0xEE }, 
	{ SDL_SCANCODE_G, 0xEF }, 	
	
	{ SDL_SCANCODE_H, 0xF0 },
	{ SDL_SCANCODE_C, 0xF1 },
	{ SDL_SCANCODE_N, 0xF2 },
	{ SDL_SCANCODE_E, 0xF3 },
	{ SDL_SCANCODE_A, 0xF4 },
	{ SDL_SCANCODE_LEFTBRACKET, 0xF5 },
	{ SDL_SCANCODE_W, 0xF6 },
	{ SDL_SCANCODE_X, 0xF7 },
	{ SDL_SCANCODE_I, 0xF8 },
	{ SDL_SCANCODE_O, 0xF9 },
	{ SDL_SCANCODE_RIGHTBRACKET, 0xFA },
	{ SDL_SCANCODE_S, 0xFB },
	{ SDL_SCANCODE_M, 0xFC },
	{ SDL_SCANCODE_APOSTROPHE, 0xFD },
	{ SDL_SCANCODE_PERIOD, 0xFE },
	{ SDL_SCANCODE_Z, 0xFF }, 
};

bool CInput::get_dik_name(int dik, LPSTR dest_str, int dest_sz)
{
#if defined(__APPLE__) || defined(IXR_LINUX)
	// The Cyrillic CP1251 table below is a Windows-layout hack; on macOS and
	// Linux it leaves UI hints and quick-slot labels empty. SDL knows the
	// real names.
	const char* name = SDL_GetScancodeName((SDL_Scancode)dik);
	if (name == nullptr || name[0] == 0)
		return false;
	xr_strcpy(dest_str, dest_sz, name);
	return true;
#else
#ifdef IXR_WINDOWS
	LANGID lang_locale = PRIMARYLANGID(LOWORD(HandleToLong(GetKeyboardLayout(0))));
	if (lang_locale != LANG_RUSSIAN) {
		return false;
	}

	if (g_AppInfo.IsLaunchedViaWineOrProton) {
		return false;
	}
#endif

	if (!russian_lookup_key_table.contains(dik)) {
		return false;
	}

	char sym = russian_lookup_key_table.at(dik);
	dest_str[0] = sym;
	dest_str[1] = 0;

	return true;
#endif // __APPLE__ || IXR_LINUX
}

#define MOUSE_1		(SDL_SCANCODE_COUNT + 100)
#define MOUSE_8		(SDL_SCANCODE_COUNT + 107)

bool CInput::iGetAsyncGamepadKeyState( int dik )
{
	if(dik<COUNT_GP_BUTTONS)
		return !!GPState[dik];

	return false;
}

bool CInput::iGetAsyncKeyState( int dik )
{
	if (dik >= VKEY_BASE)
		return std::ranges::any_of(KeyRoutes, [dik](const auto& Route) { return Route.second.Stage == 0 && Route.second.Target == dik; });

	if(dik<COUNT_KB_BUTTONS)
		return !!KBState[dik];
	else
	if(dik>=MOUSE_1 && dik<=MOUSE_8)
	{
		int mk = dik-MOUSE_1;
		return iGetAsyncBtnState(mk);
	}else
		return false; //unknown key ???
}

bool CInput::iGetAsyncBtnState( int btn )
{
	return !!mouseState[btn];
}

void CInput::iGetMousePosition(Fvector2& p) const
{
	p = MousePosition;
}

#pragma warning(push)
#pragma warning(disable: 4644)
void CInput::NoInputUpdate()
{
	RoutesReset();

	for (size_t i = 0; i < COUNT_KB_BUTTONS; i++) 
	{
		bool Pressed = !!KBState[i];
		if (KBState[i] != old_KBState[i])
		{
			if (!Pressed) 
			{
				cbStack.back()->IR_OnKeyboardRelease((int)i);
			}

			old_KBState[i] = KBState[i];
		}
	}

	for (size_t i = 0; i < COUNT_MOUSE_BUTTONS; i++) 
	{
		bool Pressed = !!mouseState[i];
		if (mouseState[i] != old_mouseState[i]) 
		{
			if (!Pressed) 
			{
				cbStack.back()->IR_OnMouseRelease((int)i);
			}

			old_mouseState[i] = mouseState[i];
		}
	}

	offs[0] = offs[1] = offs[2] = 0.f;

	mouseMoved = false;
	mouseScrolled = false;
}

void CInput::MouseUpdate( )
{
	if (Device.dwPrecacheFrame) {
		offs[0] = offs[1] = offs[2] = 0.f;
		mouseMoved = false;
		mouseScrolled = false;
		return;
	}

	for (size_t i = 0; i < COUNT_MOUSE_BUTTONS; i++) {
		bool Pressed = !!mouseState[i];
		if (mouseState[i] != old_mouseState[i]) {
			if (Pressed) {
				KeyPress(MOUSE_1 + (int)i);
			} else {
				KeyRelease(MOUSE_1 + (int)i);
			}
		}
	}

	for (int i = 0; i < COUNT_MOUSE_BUTTONS; i++) {
		if (mouseState[i] && old_mouseState[i] && !IsKeyRouted(MOUSE_1 + i)) {
			RouteReceiver().IR_OnMouseHold(i);
		}
	}

	if (mouseMoved) {
		// Dispatch the whole part and carry the remainder over to the next frame, so
		// sub-pixel motion is not lost.
		const int dx = (int)offs[0];
		const int dy = (int)offs[1];
		offs[0] -= (float)dx;
		offs[1] -= (float)dy;
		mouseMoved = false;

		if (dx != 0 || dy != 0) {
			RouteReceiver().IR_OnMouseMove(dx, dy);
		}
	}

	if (mouseScrolled) {
		const int wheel = (int)offs[2];
		offs[2] -= (float)wheel;
		mouseScrolled = false;

		if (wheel != 0) {
			RouteReceiver().IR_OnMouseWheel(wheel);
		}
	}

	std::memcpy(old_mouseState, mouseState, sizeof(mouseState));
}

void CInput::GyroscopeUpdate()
{
	if (Device.dwPrecacheFrame)
	{
		return;
	}

	if (gyroscopeMoved) 
	{
		RouteReceiver().IR_OnGyroscopeMove(Gyroscope);
		gyroscopeMoved = false;
	}

	Gyroscope.set(0.0f, 0.0f, 0.0f);
}

void CInput::TouchpadUpdate()
{
	if (Device.dwPrecacheFrame)
	{
		return;
	}

	if (touchpadMoved) 
	{
		RouteReceiver().IR_OnTouchpadMove(Touchpad);
		touchpadMoved = false;
	}

	Touchpad.set(0.0f, 0.0f);
}

#pragma warning(pop)

//-------------------------------------------------------
void CInput::iCapture(IInputReceiver *p)
{
	VERIFY(p);

	if (!Device.IsEditorMode() && GImGUIManager->IsCapturingInputs())
	{
		NoInputUpdate();
	} 
	else
	{
		MouseUpdate();
		GamepadUpdate();
		GyroscopeUpdate();
		TouchpadUpdate();
		KeyboardUpdate();
	}

    // change focus
	if (!cbStack.empty())
	{
		RoutesReset();
		ExclusiveReceiver = nullptr;
		cbStack.back()->IR_OnDeactivate();
	}

	cbStack.push_back(p);
	cbStack.back()->IR_OnActivate();
}

void CInput::iGetLastMouseDelta(Ivector2& p)
{
	R_ASSERT(false);
}

void CInput::iRelease(IInputReceiver *p)
{
	if (p == cbStack.back())
	{
		RoutesReset();
		cbStack.back()->IR_OnDeactivate();
		cbStack.pop_back();
		IInputReceiver * ir = cbStack.back();
		ir->IR_OnActivate();
	}else{// we are not topmost receiver, so remove the nearest one
		u32 cnt = (u32)cbStack.size();
		for(;cnt>0;--cnt)
			if( cbStack[cnt-1] == p ){
				xr_vector<IInputReceiver*>::iterator it = cbStack.begin();
				std::advance	(it,cnt-1);
				cbStack.erase	(it);
				break;
			}
	}
}

void CInput::SetExclusiveInputReceiver(IInputReceiver* receiver)
{
	if (ExclusiveReceiver == receiver)
		return;
	RoutesReset();
	ExclusiveReceiver = receiver;
}

void CInput::ReleaseInputForCapture()
{
	RoutesReset();
	for (size_t i = 0; i < COUNT_KB_BUTTONS; ++i)
	{
		if (KBState[i])
			cbStack.back()->IR_OnKeyboardRelease(int(i));
		old_KBState[i] = 0;
	}
	for (size_t i = 0; i < COUNT_MOUSE_BUTTONS; ++i)
	{
		if (mouseState[i])
			cbStack.back()->IR_OnMouseRelease(int(i));
		old_mouseState[i] = mouseState[i];
	}
	for (size_t i = 0; i < COUNT_GP_BUTTONS; ++i)
	{
		if (GPState[i])
			cbStack.back()->IR_GamepadKeyRelease(int(i));
		old_GPState[i] = 0;
	}
	offs[0] = offs[1] = offs[2] = 0.f;
	mouseMoved = false;
	mouseScrolled = false;
}

void CInput::OnAppActivate		(void)
{
	if (CurrentIR())
		CurrentIR()->IR_OnActivate();

	acquire();

	ZeroMemory		( mouseState,	sizeof(mouseState) );
	ZeroMemory		( KBState,		sizeof(KBState) );
}

void CInput::OnAppDeactivate	(void)
{
	if (CurrentIR())
	{
		RoutesReset();
		CurrentIR()->IR_OnDeactivate();
	}

	unacquire();

	ZeroMemory		( mouseState,	sizeof(mouseState) );
	ZeroMemory		( KBState,		sizeof(KBState) );
}

void CInput::OnFrame()
{
	PROF_EVENT("CInput::OnFrame");
	CScopeTimer Input(RDEVICE.Statistic->Input);

	dwCurTime = RDEVICE.TimerAsync_MMT();
#if !defined(MASTER_GOLD)
	if (!Device.IsEditorMode() && GImGUIManager->IsCapturingInputs())
	{
		NoInputUpdate();
	} 
	else 
#endif
	{
		MouseUpdate();
		GamepadUpdate();
		GyroscopeUpdate();
		TouchpadUpdate();
		KeyboardUpdate();
	}
}

IInputReceiver* CInput::CurrentIR()
{
	if(cbStack.size())
		return cbStack.back();
	else
		return nullptr;
}


unsigned char CInput::GetConnectedInputDeviceCount(void) const noexcept
{
	R_ASSERT2(false, "todo: implement");
	return 0;
}

void CInput::GetConnectedInputDevices(CInputDevice(&devices)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT]) noexcept
{
	GetConnectedInputKeyboards(devices);
	GetConnectedInputGamepads(devices);
	GetConnectedInputMouses(devices);
}

void CInput::GetInfoAboutConnectedInputDevices(const CInputDevice(&devices)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT], CInputDeviceVendorInfo(&infos)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT]) noexcept
{
	for (unsigned char i = 0; i < DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT; ++i)
	{
		CInputDeviceVendorInfo& info = infos[i];

		FillVendorInfo(devices[i],	info);
	}
}

unsigned char CInput::GetConnectedInputDeviceCount(eInputDeviceType type) const noexcept
{
	R_ASSERT2(false, "todo: implement");
	return 0;
}

bool CInput::GetVendorInfoAboutInputDevice(const CInputDevice* pDevice, CInputDeviceVendorInfo* pInfo) const noexcept
{
	R_ASSERT2(false, "todo: implement");
	return false;
}

bool CInput::GetVendorInfoAboutInputDevice(const CInputDevice& device, CInputDeviceVendorInfo* pInfo) const noexcept
{
	return GetVendorInfoAboutInputDevice(&device, pInfo);
}

void CInput::unacquire()
{
	SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, false);
	IsAcquire = false;
}

void CInput::acquire()
{
	if (Autotest::Active())
	{
		return;
	}

	IsAcquire = true;
	SDL_SetWindowRelativeMouseMode(g_AppInfo.Window, true);
}

void  CInput::feedback(u16 s1, u16 s2, float time)
{
	if (GetControllerMode())
	{
		GGamepadService->Rumble(s1, s2, time * 1000);
	}
}

bool CInput::FillVendorInfo(const CInputDevice& device, CInputDeviceVendorInfo& info) noexcept
{
	switch (device.type)
	{
	case eInputDeviceType::keyboard:
	{
		if (device.handle != u32(-1))
		{
			const char* pName = SDL_GetKeyboardNameForID((device.handle));

			if (pName)
			{
				std::memcpy(info.name, pName, sizeof(info.name));
				info.name[(sizeof(info.name)/sizeof(info.name[0])) - 1] = 0;
			}
		}

		break;
	}
	case eInputDeviceType::gamepad:
	{
		SDL_Joystick* joystick = SDL_OpenJoystick((device.handle));

		if (joystick) {
			const char* name = SDL_GetJoystickName(joystick);
			u16 vendor = SDL_GetJoystickVendor(joystick);
			u16 product = SDL_GetJoystickProduct(joystick);
			u16 version = SDL_GetJoystickFirmwareVersion(joystick);
			const char* serial = SDL_GetJoystickSerial(joystick);

			
			if (name)
			{
				std::memcpy(info.name, name, sizeof(info.name));
				info.name[(sizeof(info.name) / sizeof(info.name[0])) - 1] = 0;
			}

			if (serial)
			{
				std::memcpy(info.data2, serial, sizeof(info.data2));
				info.name[(sizeof(info.data2) / sizeof(info.data2[0])) - 1] = 0;
			}

			u16* pWrite = (u16*)&info.data[0];

			*pWrite = vendor;

			pWrite = (u16*)&info.data[2];

			*pWrite = product;

			pWrite = (u16*)&info.data[4];

			*pWrite = version;

			SDL_CloseJoystick(joystick);
		}

		break;
	}
	case eInputDeviceType::mouse:
	{
		if (device.handle)
		{
			const char* pName = SDL_GetMouseNameForID((device.handle));

			if (pName)
			{
				std::memcpy(info.name, pName, sizeof(info.name));
				info.name[(sizeof(info.name) / sizeof(info.name[0])) - 1] = 0;
			}
		}

		break;
	}
	default:
	{
		R_ASSERT(false && "unsupported device");
		break;
	}
	}


	return true;
}

bool CInput::GetConnectedInputKeyboards(CInputDevice(&pool)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT], unsigned char max_keyboards /*= DEF_XR_INPUT_MAX_INPUT_CONNECTED_KEYBOARD_COUNT*/) noexcept
{
	bool result = false;

	int count = -1;
	SDL_KeyboardID* pKeyboards = SDL_GetKeyboards(&count);

	result = !!(pKeyboards);

	if (!pKeyboards)
		return result;

	if (static_cast<unsigned char>(count) > max_keyboards)
	{
		count = max_keyboards;
	}

	unsigned char index = static_cast<unsigned char>(eInputDeviceType::keyboard);
	for (unsigned char i = 0; i < count; ++i)
	{
		pool[index].handle = u32(pKeyboards[i]);
		pool[index].type = eInputDeviceType::keyboard;

		index += i;
	}

	return result;
}

bool CInput::GetConnectedInputMouses(CInputDevice(&pool)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT], unsigned char max_mouses /*= DEF_XR_INPUT_MAX_INPUT_CONNECTED_MOUSE_COUNT*/) noexcept
{
	bool result = false;

	int count = -1;
	SDL_MouseID* pMouses = SDL_GetMice(&count);

	result = !!(pMouses);

	if (!pMouses)
		return result;

	if (static_cast<unsigned char>(count) > max_mouses)
	{
		count = max_mouses;
	}

	unsigned char index = static_cast<unsigned char>(eInputDeviceType::mouse);
	for (unsigned char i = 0; i < count; ++i)
	{
		pool[index].handle = u32(pMouses[i]);
		pool[index].type = eInputDeviceType::mouse;

		index += i;
	}

	return result;
}

bool CInput::GetConnectedInputGamepads(CInputDevice(&pool)[DEF_XR_INPUT_MAX_INPUT_CONNECTED_DEVICES_COUNT], unsigned char max_gamepads /*= DEF_XR_INPUT_MAX_INPUT_CONNECTED_GAMEPAD_COUNT*/) noexcept
{
	bool result = false;

	int count = -1;
	SDL_JoystickID* pGamepads = SDL_GetGamepads(&count);

	result = !!(pGamepads);

	bool check = SDL_HasGamepad();

	if (!pGamepads)
		return result;

	if (static_cast<unsigned char>(count) > max_gamepads)
	{
		count = max_gamepads;
	}

	unsigned char index = static_cast<unsigned char>(eInputDeviceType::gamepad);
	for (unsigned char i = 0; i < count; ++i)
	{
		pool[index].handle = u32(pGamepads[i]);
		pool[index].type = eInputDeviceType::gamepad;

		index += i;
	}

	return result;
}

void CInput::SetControllerMode(bool val)
{
	if (val == controllerMode)
		return;

	controllerMode = val;
	CStringTable::ReparseKeyBindings();
}

extern u32 ps_gamepad_prefix_override;
extern xr_token gamepad_prefix_override_token[];

void CInput::SelectGamepadPrefix()
{
	if (GGamepadService->GamePadDevice == nullptr)
	{
		return;
	}

	if (ps_gamepad_prefix_override != 0)
	{
		GamepadTypeName = gamepad_prefix_override_token[ps_gamepad_prefix_override].name;
		return;
	}
	
	GamepadTypeName = GGamepadService->GetGamepadPrefix();
}

bool CInput::LeftMouseButtonPressed()
{
	return iGetAsyncKeyState(MOUSE_1);
}
