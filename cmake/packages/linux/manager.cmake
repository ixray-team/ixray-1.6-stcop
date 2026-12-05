# ------------------------------------------------------------------------------
# Toolchain: libc++ with floating-point std::from_chars (libc++ 20 or newer)
# ------------------------------------------------------------------------------

if (CMAKE_CXX_COMPILER_ID STREQUAL "Clang")
    include(CheckCXXSourceCompiles)
    set(CMAKE_REQUIRED_FLAGS "-std=c++17 -stdlib=libc++")
    check_cxx_source_compiles("
        #include <charconv>
        int main()
        {
            const char Text[] = \"1.5\";
            double Value = 0;
            return std::from_chars(Text, Text + 3, Value).ec == std::errc() ? 0 : 1;
        }" IXRAY_LIBCXX_FLOAT_FROM_CHARS)
    unset(CMAKE_REQUIRED_FLAGS)
    if (NOT IXRAY_LIBCXX_FLOAT_FROM_CHARS)
        unset(IXRAY_LIBCXX_FLOAT_FROM_CHARS CACHE) # check again after libc++ is installed
        # A warning, not an error: tools such as xrCompress build with an older libc++
        message(WARNING "libc++ has no floating-point std::from_chars: xrGame will not compile "
            "(script_xr_logic.cpp). Install libc++ 20 or newer (libc++-20-dev, libc++abi-20-dev)")
    endif()
endif()

# ------------------------------------------------------------------------------
# Detect Linux package manager
# ------------------------------------------------------------------------------

find_program(APT_EXECUTABLE apt)
find_program(DNF_EXECUTABLE dnf)

if (APT_EXECUTABLE)
    include("cmake/packages/linux/dpkg.cmake")
elseif(DNF_EXECUTABLE)
    include("cmake/packages/linux/rpm.cmake")
else()
    message(FATAL_ERROR "Unsupported Linux package manager")
endif()