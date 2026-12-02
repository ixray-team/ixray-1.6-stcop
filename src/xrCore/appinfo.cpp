#include "stdafx.h"
#include "appinfo.h"

XRCORE_API CAppInfo g_AppInfo;

bool CAppInfo::IsSecondaryThread() const noexcept
{
	return SecondaryThread == Platform::GetCurrentThread();
}

bool CAppInfo::IsPrimaryThread() const noexcept
{
	return MainThreadId.load(std::memory_order_relaxed) == Platform::GetThreadId(Platform::GetCurrentThread());
}
