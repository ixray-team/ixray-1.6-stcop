// Minimal Windows thread environment block for code that reads gs:[...].
#pragma once

#include <cstddef>
#include <cstdint>

namespace ThreadEnvironment
{
// Static TLS of the DLL (__declspec(thread)): every thread gets its own copy of the template followed by
// ZeroSize zero bytes. Call once, before the first Enter; the DLL uses TLS index 0
void SetStaticTls(const void* Template, size_t TemplateSize, size_t ZeroSize);

// TLS callbacks of the DLL, a list terminated by zero. They run in the first Enter of every thread; the first
// thread has to be the one that loads the DLL. Threads do not report their end, so what the callbacks allocate leaks
void SetTlsCallbacks(const uint64_t* Callbacks, void* Module);

// Point the GS base of the calling thread at its own TEB; call before every entry into the DLL
void Enter();
} // namespace ThreadEnvironment
