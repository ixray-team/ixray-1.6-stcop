#include "stdafx.h"
#include "appinfo.h"

XRCORE_API CAppInfo g_AppInfo;

bool CAppInfo::IsSecondaryThread() const noexcept
{
	return SecondaryThread == std::this_thread::get_id();
}

bool CAppInfo::IsPrimaryThread() const noexcept
{
	return MainThread == std::this_thread::get_id();
}
