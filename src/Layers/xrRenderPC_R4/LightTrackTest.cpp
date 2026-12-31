#include "stdafx.h"
#include "LightTrack.h"
#include "r4.h"
#include "../../xrEngine/xr_object.h"
#include "../../xrEngine/IGame_Level.h"

#if defined(IXRAY_UNIT_TEST)
bool ValidateStaticLightSourceInvalidationForTest()
{
	CObject TestObject;
	Fvector SourcePosition = { 128.f, 128.f, 128.f };
	if (g_pGameLevel != nullptr && g_pGameLevel->CurrentViewEntity() != nullptr)
		SourcePosition.add(g_pGameLevel->CurrentViewEntity()->Position());

	dxRender_Visual* Visual = RImplementation.Models->Instance_Create(MT_NORMAL);
	if (Visual == nullptr)
		return false;
	Visual->vis.sphere.P.set(0.f, 0.f, 0.f);
	Visual->vis.sphere.R = 1.f;
	TestObject.renderable.visual = Visual;
	TestObject.renderable.xform.c = SourcePosition;
	CROS_impl* Tracker = static_cast<CROS_impl*>(TestObject.renderable_ROS());
	if (Tracker == nullptr)
		return false;
	Tracker->dwFrameSmooth = u32(-1);
	Tracker->result_count = 0;

	light* Source = RImplementation.Lights.Create();
	if (Source == nullptr)
		return false;
	Source->set_type(IRender_Light::POINT);
	Source->set_position(SourcePosition);
	Source->set_range(16.f);
	Source->set_active(true);
	const float PreviousDelta = Device.fTimeDelta;
	Device.fTimeDelta = 1.f / 60.f;
	Tracker->update_smooth(&TestObject);
	bool Found = false;
	for (const CROS_impl::Light& Entry : Tracker->lights)
		Found |= Entry.source == Source;
	if (!Found)
	{
		Source->destroy(false);
		Device.fTimeDelta = PreviousDelta;
		Msg("! [selftest] the static light fixture was not discovered");
		return false;
	}

	auto LogState = [&](const char* Stage)
	{
		Msg("* [selftest] %s frame=%u smooth=%u revision=%u cached=%u track-frame=%u", Stage, Device.dwFrame, Tracker->dwFrameSmooth, RImplementation.Lights.Revision.load(), Tracker->LightsRevision, Tracker->track.empty() ? 0 : Tracker->track.front().frame_touched);
	};
	LogState("before destroy");
	const u32 PreviousRevision = RImplementation.Lights.Revision.load();
	Source->destroy(false);
	const bool RevisionChanged = RImplementation.Lights.Revision.load() != PreviousRevision;
	Tracker->update_smooth(&TestObject);
	LogState("after revision update");
	bool RetainedLights = false;
	bool RetainedTrack = false;
	for (const CROS_impl::Light& Entry : Tracker->lights)
		RetainedLights |= Entry.source == Source;
	for (const CROS_impl::Item& Entry : Tracker->track)
		RetainedTrack |= Entry.source == Source;
	if (RetainedLights || !RevisionChanged)
	{
		Device.fTimeDelta = PreviousDelta;
		Msg("! [selftest] stale static light: lights=%d track=%d revision-changed=%d", RetainedLights, RetainedTrack, RevisionChanged);
		return false;
	}

	const u32 PreviousFrame = Device.dwFrame;
	++Device.dwFrame;
	Tracker->update(&TestObject);
	LogState("after next frame");
	RetainedTrack = false;
	for (const CROS_impl::Item& Entry : Tracker->track)
		RetainedTrack |= Entry.source == Source;
	Device.dwFrame = PreviousFrame;
	Device.fTimeDelta = PreviousDelta;
	if (RetainedTrack)
	{
		Msg("! [selftest] the next frame retained a removed light in track");
		return false;
	}
	return true;
}
#endif
