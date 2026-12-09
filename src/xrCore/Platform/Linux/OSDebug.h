#pragma once
#include <sys/ptrace.h>
#include <sys/wait.h>
#include <iostream>

XRCORE_API const char* GetCommandLineA();

namespace Platform
{
    XRCORE_API void SetCommandLine(int Argc, char* Argv[]);
}

// Like Windows IsDebuggerPresent: a tracer such as gdb is attached (TracerPid in /proc/self/status)
IC bool IsDebuggerPresent()
{
    FILE* f = fopen("/proc/self/status", "r");
    if (f == nullptr)
    {
        return false;
    }

    char line[256];
    int tracer = 0;
    while (fgets(line, sizeof(line), f) != nullptr)
    {
        if (sscanf(line, "TracerPid: %d", &tracer) == 1)
        {
            break;
        }
    }
    fclose(f);
    return tracer != 0;
}

inline void DebugBreak()
{
    __builtin_trap();
}

inline void OutputDebugStringA(const char* data)
{
    std::cout << "IXR Engine: " << data << std::endl;
}