 
#pragma once

#ifdef WIN32
#	ifdef _M_X64
#		define IXR_WIN64
#		define IXR_X64
#	elif defined(_M_ARM64)
#		define IXR_WIN64
#		define IXR_ARM64
#		define IXR_X64
#	else
#		define IXR_WIN32
#	endif
#   define IXR_WINDOWS
#	include "Windows/PlatformInit.h"
#elif defined(__linux__)
#	define IXR_LINUX
#	if defined(__ANDROID__)
#		define IXR_ANDROID
#	endif
#	if defined(__aarch64__)
#		define IXR_ARM64
#	endif
// IXR_X64 marks a 64-bit build, as on Windows ARM64.
#   define IXR_X64
#	include "Linux/PlatformInit.h"
#elif defined(__FreeBSD__)
#	define IXR_BSD
#   define IXR_X64
#	include "BSD/PlatformInit.h"
#elif defined(__APPLE__)
#	define IXR_APPLE_SERIES
#	if defined(__aarch64__)
#		define IXR_ARM64
#	else
#		define IXR_X64
#	endif
#	include "MacOS/PlatformInit.h"
#endif

#ifdef __clang__
#	define IXR_CLANG_BUILD
#endif