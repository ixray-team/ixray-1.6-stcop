#include "stdafx.h"
#include "FloatingPointMode.h"

#ifndef IXR_ARM64
#include <xmmintrin.h>
#endif

namespace
{
	constexpr u32 UnchangedMode = u32(-1);

#ifndef IXR_ARM64
	constexpr u32 FlushToZero = 1u << 15;

#ifdef IXR_WINDOWS
	constexpr u32 DenormalsAreZero = 1u << 6;

	bool SupportsDenormalsAreZero() noexcept
	{
		const u32 Mode = _mm_getcsr();
		__try
		{
			_mm_setcsr(Mode | DenormalsAreZero);
			_mm_setcsr(Mode);
			return true;
		}
		__except (EXCEPTION_EXECUTE_HANDLER)
		{
			return false;
		}
	}
#endif

	u32 EngineModeMask() noexcept
	{
		static const u32 Mask = []
		{
			if (!CPU::ID().hasFeature(CPUFeature::SSE2))
			{
				return 0u;
			}
#ifdef IXR_WINDOWS
			if (SupportsDenormalsAreZero())
			{
				return FlushToZero | DenormalsAreZero;
			}
#endif
			return FlushToZero;
		}();
		return Mask;
	}
#endif

	u32 ApplyEngineMode() noexcept
	{
#ifndef IXR_ARM64
		const u32 Mask = EngineModeMask();
		if (Mask)
		{
			const u32 Mode = _mm_getcsr();
			if ((Mode & Mask) != Mask)
			{
				_mm_setcsr(Mode | Mask);
				return Mode;
			}
		}
#endif
		return UnchangedMode;
	}
}

void Platform::SetEngineFloatingPointMode() noexcept
{
	ApplyEngineMode();
}

Platform::ScopedEngineFloatingPointMode::ScopedEngineFloatingPointMode() noexcept : PreviousMode(ApplyEngineMode())
{
}

Platform::ScopedEngineFloatingPointMode::~ScopedEngineFloatingPointMode() noexcept
{
#ifndef IXR_ARM64
	if (PreviousMode != UnchangedMode)
	{
		_mm_setcsr(PreviousMode);
	}
#endif
}

