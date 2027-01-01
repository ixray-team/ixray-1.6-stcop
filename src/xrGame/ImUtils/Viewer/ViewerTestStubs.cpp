#include "StdAfx.h"

#if !defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"

namespace ImUtils::Viewer
{
	void CViewerSession::PrimaryTestNow(const char*) {}
	void CViewerSession::StartLifecycleTest(const char*) {}
	void CViewerSession::StartPatrolSoakTest(const char*) {}
	void CViewerSession::StartSimulationStressTest(const char*) {}
	void CViewerSession::StartViewerTopBarTest() {}
	void CViewerSession::TickViewerTopBarTest() {}
	void CViewerSession::StartViewerInputIsolationTest(const char*) {}
	void CViewerSession::TickViewerInputIsolationTest() {}
	void CViewerSession::StartViewerSpawnPolicyTest() {}
	void CViewerSession::TickViewerSpawnPolicyTest() {}
	void CViewerSession::UiProbeStart(const char*, const char*, const char*) {}
	void CViewerSession::UiProbeObserve(const char*, bool) {}
	void CViewerSession::UiProbeTick() {}
	void CViewerSession::TickLifecycleTest() {}
	void CViewerSession::StartViewerFlowTest(bool) {}
	void CViewerSession::TickViewerFlowTest() {}
	void CViewerSession::TickPatrolSoakTest() {}
	void CViewerSession::TickSimulationStressTest() {}
}
#endif
