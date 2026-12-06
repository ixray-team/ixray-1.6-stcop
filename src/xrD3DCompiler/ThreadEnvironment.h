// Minimal Windows thread environment block for code that reads gs:[...].
#pragma once

namespace ThreadEnvironment
{
// Point the GS base of the calling thread at its own TEB; call before every entry into the DLL
void Enter();
} // namespace ThreadEnvironment
