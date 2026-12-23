#pragma once

namespace Platform
{
	XRCORE_API void SetEngineFloatingPointMode() noexcept;

	class XRCORE_API ScopedEngineFloatingPointMode
	{
	public:
		ScopedEngineFloatingPointMode() noexcept;
		~ScopedEngineFloatingPointMode() noexcept;

		ScopedEngineFloatingPointMode(const ScopedEngineFloatingPointMode&) = delete;
		ScopedEngineFloatingPointMode& operator=(const ScopedEngineFloatingPointMode&) = delete;

	private:
		u32 PreviousMode;
	};
}

