#pragma once
#include <sys/ptrace.h>
#include <sys/wait.h>
#include <iostream>
#include <cstdio>

// Like Windows GetCommandLineA: the whole command line, arguments separated by spaces
IC const char* GetCommandLineA()
{
    static char cmdline[4096] = {};
    if (cmdline[0] == 0)
    {
        if (FILE* f = fopen("/proc/self/cmdline", "rb"))
        {
            size_t n = fread(cmdline, 1, sizeof(cmdline) - 1, f);
            fclose(f);
            for (size_t i = 0; i < n; ++i)
            {
                if (cmdline[i] == 0)
                {
                    cmdline[i] = ' ';
                }
            }
            cmdline[n] = 0;
        }
    }
    return cmdline;
}

IC bool IsDebuggerPresent()
{
    /*
    int res = 0;
    int pid = fork();

    if (pid == -1)
    {
        perror("fork");
        return -1;
    }

    if (pid == 0)
    {
        int ppid = getppid();

        if (ptrace(PTRACE_ATTACH, ppid, NULL, NULL) == 0)
        {
            waitpid(ppid, NULL, 0);
            ptrace(PTRACE_CONT, NULL, NULL);

            ptrace(PTRACE_DETACH, getppid(), NULL, NULL);
        }
        else
        {
            res = 1;
        }
        exit(res);
    }
    else
    {
        int status;
        waitpid(pid, &status, 0);
        res = WEXITSTATUS(status);
    }
        */

    return true;
    //return !!res;
}

inline void DebugBreak()
{
    __builtin_trap();
}

inline void OutputDebugStringA(const char* data)
{
    std::cout << "IXR Engine: " << data << std::endl;
}