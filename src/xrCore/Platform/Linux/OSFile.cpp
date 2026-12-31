#include "stdafx.h"

size_t Platform::Stat(const char* path, time_t& Time)
{
    struct stat st;
    if (stat(path, &st) != 0)
    {
        Time = 0;
        return size_t(-1);
    }

    Time = st.st_mtime;
    return st.st_size;
}
