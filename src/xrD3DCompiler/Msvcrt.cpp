// msvcrt.dll functions used by d3dcompiler_47.dll. Windows is LLP64: long is 32 bits.
// Based on trumank/libd3dcompiler, Copyright (c) 2026 Truman Kilen, MIT License (see LICENSE).
#include "Win32Abi.h"

#include <cctype>
#include <cerrno>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <ctime>
#include <mutex>
#include <string>
#include <strings.h>

// glibc defines __isascii as a macro; the DLL needs it as a function
#undef __isascii

namespace
{
using MsQsortCompare = WIN64API int (*)(const void*, const void*);

// qsort/bsearch call back into the DLL: bridge the comparator calling convention
thread_local MsQsortCompare CurrentCompare = nullptr;

int CompareBridge(const void* Left, const void* Right)
{
	return CurrentCompare(Left, Right);
}

std::recursive_mutex CrtLocks[64];
thread_local int Errno = 0;

[[noreturn]] void Fatal(const char* Message)
{
	fprintf(stderr, "d3dcompiler_47.dll: %s\n", Message);
	abort();
}

// "e+05" -> "e+005": msvcrt prints at least three exponent digits
void WidenExponent(std::string& Text)
{
	const size_t E = Text.find_first_of("eE");
	if (E == std::string::npos || E + 2 > Text.size() || (Text[E + 1] != '+' && Text[E + 1] != '-'))
	{
		return;
	}
	size_t Digits = 0;
	while (E + 2 + Digits < Text.size() && isdigit(static_cast<unsigned char>(Text[E + 2 + Digits])))
	{
		++Digits;
	}
	if (Digits < 3)
	{
		Text.insert(E + 2, 3 - Digits, '0');
	}
}

template <typename... Args>
void Append(std::string& Out, const std::string& Spec, Args... Values)
{
	char Buffer[512];
	const int Length = snprintf(Buffer, sizeof(Buffer), Spec.c_str(), Values...);
	if (Length < 0)
	{
		return;
	}
	if (size_t(Length) < sizeof(Buffer))
	{
		Out.append(Buffer, size_t(Length));
		return;
	}
	std::string Large(size_t(Length) + 1, '\0');
	snprintf(Large.data(), Large.size(), Spec.c_str(), Values...);
	Out.append(Large.data(), size_t(Length));
}

std::string NarrowWide(const char16_t* Text)
{
	std::string Result;
	for (; Text != nullptr && *Text; ++Text)
	{
		Result += *Text < 128 ? char(*Text) : '?';
	}
	return Result;
}

// The whole formatted string; Args are 8-byte Win64 variadic slots
std::string FormatToString(const char* Format, const uint64_t* Args)
{
	std::string Out;
	const uint64_t* Arg = Args;

	for (const char* P = Format; *P; ++P)
	{
		if (*P != '%')
		{
			Out += *P;
			continue;
		}
		const char* Start = P++;
		if (*P == '%')
		{
			Out += '%';
			continue;
		}

		std::string Spec = "%";
		while (*P && strchr("-+ #0", *P))
		{
			Spec += *P++;
		}
		if (*P == '*')
		{
			Spec += std::to_string(int32_t(*Arg++));
			++P;
		}
		while (isdigit(static_cast<unsigned char>(*P)))
		{
			Spec += *P++;
		}
		if (*P == '.')
		{
			Spec += *P++;
			if (*P == '*')
			{
				Spec += std::to_string(int32_t(*Arg++));
				++P;
			}
			while (isdigit(static_cast<unsigned char>(*P)))
			{
				Spec += *P++;
			}
		}

		// Length: h, hh, l (32-bit on Windows), ll, L, w, I, I32, I64, z, j, t
		bool Is64 = false, Short = false, Char = false, Wide = false;
		for (;;)
		{
			if (*P == 'h')
			{
				Char = Short;
				Short = true;
				++P;
			}
			else if (*P == 'l')
			{
				Is64 = Wide;
				Wide = true;
				++P;
			}
			else if (*P == 'w')
			{
				Wide = true;
				++P;
			}
			else if (*P == 'L' || *P == 'z' || *P == 'j' || *P == 't')
			{
				Is64 = true;
				++P;
			}
			else if (*P == 'I')
			{
				++P;
				if (P[0] == '6' && P[1] == '4')
				{
					Is64 = true;
					P += 2;
				}
				else if (P[0] == '3' && P[1] == '2')
				{
					P += 2;
				}
				else
				{
					Is64 = true; // %I: pointer-sized
				}
			}
			else
			{
				break;
			}
		}
		if (Is64)
		{
			Wide = false; // "ll" is a 64-bit integer, not a wide string
		}

		const char Conversion = *P;
		switch (Conversion)
		{
			case 'd':
			case 'i':
			{
				const uint64_t Raw = *Arg++;
				const long long Value = Is64 ? (long long)Raw : Char ? (long long)int8_t(Raw)
															: Short	 ? (long long)int16_t(Raw)
																	 : (long long)int32_t(Raw);
				Append(Out, Spec + "lld", Value);
				break;
			}
			case 'u':
			case 'o':
			case 'x':
			case 'X':
			{
				const uint64_t Raw = *Arg++;
				const unsigned long long Value = Is64 ? Raw : Char ? uint8_t(Raw)
														  : Short  ? uint16_t(Raw)
																   : uint32_t(Raw);
				Append(Out, Spec + "ll" + Conversion, Value);
				break;
			}
			case 'c':
			case 'C':
			{
				const uint64_t Raw = *Arg++;
				const bool WideChar = Conversion == 'C' ? !Short : Wide;
				const int Value = WideChar ? (uint16_t(Raw) < 128 ? int(uint16_t(Raw)) : '?') : int(uint8_t(Raw));
				Append(Out, Spec + "c", Value);
				break;
			}
			case 's':
			case 'S':
			{
				const void* Pointer = reinterpret_cast<const void*>(*Arg++);
				const bool WideString = Conversion == 'S' ? !Short : Wide;
				std::string Text;
				if (Pointer == nullptr)
				{
					Text = "(null)";
				}
				else
				{
					Text = WideString ? NarrowWide(static_cast<const char16_t*>(Pointer)) : static_cast<const char*>(Pointer);
				}
				Append(Out, Spec + "s", Text.c_str());
				break;
			}
			case 'p':
				Append(Out, std::string("%016llX"), (unsigned long long)*Arg++);
				break;
			case 'e':
			case 'E':
			case 'f':
			case 'F':
			case 'g':
			case 'G':
			case 'a':
			case 'A':
			{
				double Value;
				memcpy(&Value, Arg++, sizeof(Value));
				std::string Text;
				Append(Text, Spec + Conversion, Value);
				if (Conversion == 'e' || Conversion == 'E' || Conversion == 'g' || Conversion == 'G')
				{
					WidenExponent(Text);
				}
				Out += Text;
				break;
			}
			case 'n':
				*reinterpret_cast<int*>(*Arg++) = int(Out.size());
				break;
			default:
				// Unknown conversion: keep the text as written
				Out.append(Start, size_t(P - Start) + (*P ? 1 : 0));
				break;
		}
		if (*P == 0)
		{
			break;
		}
	}
	return Out;
}
} // namespace

int Win32::FormatWin64(char* Buffer, size_t Count, const char* Format, const uint64_t* Args)
{
	const std::string Text = FormatToString(Format, Args);
	if (Text.size() < Count)
	{
		memcpy(Buffer, Text.c_str(), Text.size() + 1);
		return int(Text.size());
	}
	if (Buffer != nullptr)
	{
		memcpy(Buffer, Text.data(), Count);
	}
	return Text.size() == Count ? int(Count) : -1;
}

namespace Msvcrt
{
// ---- CRT start-up, locks, errors ---------------------------------------------------------

using InitFunction = WIN64API void (*)();

WIN64API void _initterm(InitFunction* Begin, InitFunction* End)
{
	for (InitFunction* It = Begin; It < End; ++It)
	{
		if (*It != nullptr)
		{
			(*It)();
		}
	}
}

// At-exit handlers of the DLL are not run: the image lives until the process ends
WIN64API void* __dllonexit(void* Function, void**, void**)
{
	return Function;
}

WIN64API void* _onexit(void* Function)
{
	return Function;
}

WIN64API void _lock(int Lock)
{
	CrtLocks[unsigned(Lock) % 64].lock();
}

WIN64API void _unlock(int Lock)
{
	CrtLocks[unsigned(Lock) % 64].unlock();
}

WIN64API int* _errno()
{
	return &Errno;
}

WIN64API int _callnewh(size_t)
{
	return 0;
}

WIN64API void _purecall()
{
	Fatal("pure virtual function call");
}

WIN64API void _amsg_exit(int Code)
{
	char Message[64];
	snprintf(Message, sizeof(Message), "CRT runtime error %d", Code);
	Fatal(Message);
}

WIN64API void terminate()
{
	Fatal("std::terminate called");
}

WIN64API void TypeInfoDestructor(void*)
{
}

// ---- Floating point ----------------------------------------------------------------------

WIN64API unsigned _controlfp(unsigned, unsigned)
{
	return 0x0009001f; // _CW_DEFAULT: round to nearest, all exceptions masked
}

WIN64API unsigned _clearfp()
{
	return 0;
}

WIN64API int _fpclass(double Value)
{
	switch (std::fpclassify(Value))
	{
		case FP_NAN:
			return 0x0002; // _FPCLASS_QNAN
		case FP_INFINITE:
			return std::signbit(Value) ? 0x0004 : 0x0200;
		case FP_ZERO:
			return std::signbit(Value) ? 0x0020 : 0x0040;
		case FP_SUBNORMAL:
			return std::signbit(Value) ? 0x0010 : 0x0080;
		default:
			return std::signbit(Value) ? 0x0008 : 0x0100;
	}
}

WIN64API int _finite(double Value)
{
	return std::isfinite(Value);
}

WIN64API int _isnan(double Value)
{
	return std::isnan(Value);
}

WIN64API double sqrt(double X)
{
	return std::sqrt(X);
}
WIN64API double sin(double X)
{
	return std::sin(X);
}
WIN64API double cos(double X)
{
	return std::cos(X);
}
WIN64API double tan(double X)
{
	return std::tan(X);
}
WIN64API double asin(double X)
{
	return std::asin(X);
}
WIN64API double acos(double X)
{
	return std::acos(X);
}
WIN64API double atan(double X)
{
	return std::atan(X);
}
WIN64API double atan2(double Y, double X)
{
	return std::atan2(Y, X);
}
WIN64API double sinh(double X)
{
	return std::sinh(X);
}
WIN64API double cosh(double X)
{
	return std::cosh(X);
}
WIN64API double tanh(double X)
{
	return std::tanh(X);
}
WIN64API double exp(double X)
{
	return std::exp(X);
}
WIN64API double log(double X)
{
	return std::log(X);
}
WIN64API double pow(double X, double Y)
{
	return std::pow(X, Y);
}
WIN64API double floor(double X)
{
	return std::floor(X);
}
WIN64API float floorf(float X)
{
	return std::floor(X);
}
WIN64API double ceil(double X)
{
	return std::ceil(X);
}
WIN64API double fmod(double X, double Y)
{
	return std::fmod(X, Y);
}
WIN64API double modf(double X, double* Integer)
{
	return std::modf(X, Integer);
}

// ---- Memory ------------------------------------------------------------------------------

WIN64API void* malloc(size_t Size)
{
	return ::malloc(Size);
}
WIN64API void free(void* Block)
{
	::free(Block);
}
// The DLL passes null pointers with a zero size (valid for msvcrt, undefined for glibc)
WIN64API void* memset(void* Target, int Value, size_t Size)
{
	return Size != 0 ? ::memset(Target, Value, Size) : Target;
}
WIN64API void* memcpy(void* Target, const void* Source, size_t Size)
{
	return Size != 0 ? ::memcpy(Target, Source, Size) : Target;
}
WIN64API void* memmove(void* Target, const void* Source, size_t Size)
{
	return Size != 0 ? ::memmove(Target, Source, Size) : Target;
}
WIN64API int memcmp(const void* Left, const void* Right, size_t Size)
{
	return Size != 0 ? ::memcmp(Left, Right, Size) : 0;
}

WIN64API int _memicmp(const void* Left, const void* Right, size_t Size)
{
	const unsigned char* A = static_cast<const unsigned char*>(Left);
	const unsigned char* B = static_cast<const unsigned char*>(Right);
	for (size_t Index = 0; Index < Size; ++Index)
	{
		const int Diff = ::tolower(A[Index]) - ::tolower(B[Index]);
		if (Diff != 0)
		{
			return Diff;
		}
	}
	return 0;
}

WIN64API int memcpy_s(void* Target, size_t TargetSize, const void* Source, size_t Count)
{
	if (Count == 0)
	{
		return 0;
	}
	if (Target == nullptr || Source == nullptr)
	{
		return EINVAL;
	}
	if (Count > TargetSize)
	{
		::memset(Target, 0, TargetSize);
		return ERANGE;
	}
	::memcpy(Target, Source, Count);
	return 0;
}

// ---- Strings -----------------------------------------------------------------------------

WIN64API size_t _mbstrlen(const char* Text)
{
	return ::strlen(Text);
}
WIN64API size_t strnlen(const char* Text, size_t Max)
{
	return ::strnlen(Text, Max);
}
WIN64API int strcmp(const char* Left, const char* Right)
{
	return ::strcmp(Left, Right);
}
WIN64API int _mbscmp(const unsigned char* Left, const unsigned char* Right)
{
	return ::strcmp(reinterpret_cast<const char*>(Left), reinterpret_cast<const char*>(Right));
}
WIN64API int strncmp(const char* Left, const char* Right, size_t Size)
{
	return ::strncmp(Left, Right, Size);
}
WIN64API int _stricmp(const char* Left, const char* Right)
{
	return ::strcasecmp(Left, Right);
}
WIN64API int _strnicmp(const char* Left, const char* Right, size_t Size)
{
	return ::strncasecmp(Left, Right, Size);
}
WIN64API const char* strchr(const char* Text, int Char)
{
	return ::strchr(Text, Char);
}
WIN64API const char* strrchr(const char* Text, int Char)
{
	return ::strrchr(Text, Char);
}
WIN64API const char* strstr(const char* Text, const char* Part)
{
	return ::strstr(Text, Part);
}
WIN64API char* _strdup(const char* Text)
{
	return Text ? ::strdup(Text) : nullptr;
}

WIN64API int strcpy_s(char* Target, size_t Size, const char* Source)
{
	if (Target == nullptr || Size == 0)
	{
		return EINVAL;
	}
	const size_t Length = ::strlen(Source);
	if (Length >= Size)
	{
		Target[0] = 0;
		return ERANGE;
	}
	::memcpy(Target, Source, Length + 1);
	return 0;
}

WIN64API int strcat_s(char* Target, size_t Size, const char* Source)
{
	if (Target == nullptr || Size == 0)
	{
		return EINVAL;
	}
	const size_t Used = ::strnlen(Target, Size);
	const size_t Length = ::strlen(Source);
	if (Used == Size || Used + Length >= Size)
	{
		Target[0] = 0;
		return ERANGE;
	}
	::memcpy(Target + Used, Source, Length + 1);
	return 0;
}

WIN64API int strncpy_s(char* Target, size_t Size, const char* Source, size_t Count)
{
	constexpr size_t Truncate = size_t(-1);
	constexpr int Truncated = 80; // STRUNCATE
	if (Target == nullptr || Size == 0)
	{
		return EINVAL;
	}
	const size_t Length = ::strnlen(Source, Count == Truncate ? Size : Count);
	if (Length >= Size)
	{
		if (Count == Truncate)
		{
			::memcpy(Target, Source, Size - 1);
			Target[Size - 1] = 0;
			return Truncated;
		}
		Target[0] = 0;
		return ERANGE;
	}
	::memcpy(Target, Source, Length);
	Target[Length] = 0;
	return 0;
}

// ---- Characters (C locale) ---------------------------------------------------------------

WIN64API int isalnum(int C)
{
	return ::isalnum(C);
}
WIN64API int isalpha(int C)
{
	return ::isalpha(C);
}
WIN64API int isdigit(int C)
{
	return ::isdigit(C);
}
WIN64API int isxdigit(int C)
{
	return ::isxdigit(C);
}
WIN64API int isspace(int C)
{
	return ::isspace(C);
}
WIN64API int __isascii(int C)
{
	return C >= 0 && C <= 127;
}
WIN64API int tolower(int C)
{
	return ::tolower(C);
}
WIN64API int toupper(int C)
{
	return ::toupper(C);
}

// ---- Conversions -------------------------------------------------------------------------

WIN64API double atof(const char* Text)
{
	return ::atof(Text);
}
WIN64API int atoi(const char* Text)
{
	return ::atoi(Text);
}
WIN64API int64_t _atoi64(const char* Text)
{
	return ::atoll(Text);
}
WIN64API double strtod(const char* Text, char** End)
{
	return ::strtod(Text, End);
}
WIN64API uint32_t strtoul(const char* Text, char** End, int Base)
{
	return uint32_t(::strtoul(Text, End, Base));
}
WIN64API uint64_t _strtoui64(const char* Text, char** End, int Base)
{
	return ::strtoull(Text, End, Base);
}

// ---- Sorting -----------------------------------------------------------------------------

WIN64API void qsort(void* Base, size_t Count, size_t Size, MsQsortCompare Compare)
{
	const MsQsortCompare Previous = CurrentCompare;
	CurrentCompare = Compare;
	::qsort(Base, Count, Size, CompareBridge);
	CurrentCompare = Previous;
}

WIN64API void* bsearch(const void* Key, const void* Base, size_t Count, size_t Size, MsQsortCompare Compare)
{
	const MsQsortCompare Previous = CurrentCompare;
	CurrentCompare = Compare;
	void* Found = ::bsearch(Key, Base, Count, Size, CompareBridge);
	CurrentCompare = Previous;
	return Found;
}

// ---- Formatting --------------------------------------------------------------------------

WIN64API int _vsnprintf(char* Buffer, size_t Count, const char* Format, const uint64_t* Args)
{
	return Win32::FormatWin64(Buffer, Count, Format, Args);
}

WIN64API int sprintf_s(char* Buffer, size_t Size, const char* Format, ...)
{
	__builtin_ms_va_list Args;
	__builtin_ms_va_start(Args, Format);
	int Result = -1;
	if (Buffer != nullptr && Size != 0)
	{
		const std::string Text = FormatToString(Format, reinterpret_cast<const uint64_t*>(Args));
		if (Text.size() < Size)
		{
			::memcpy(Buffer, Text.c_str(), Text.size() + 1);
			Result = int(Text.size());
		}
		else
		{
			Buffer[0] = 0;
		}
	}
	__builtin_ms_va_end(Args);
	return Result;
}

// ---- Environment, locale, time -----------------------------------------------------------

WIN64API char* getenv(const char* Name)
{
	return ::getenv(Name);
}

// Never change the engine's locale; the compiler only needs the "C" locale
WIN64API const char* setlocale(int, const char*)
{
	return "C";
}

WIN64API int64_t _time64(int64_t* Time)
{
	const int64_t Now = int64_t(::time(nullptr));
	if (Time != nullptr)
	{
		*Time = Now;
	}
	return Now;
}
} // namespace Msvcrt

namespace Win32
{
#define MSVCRT_IMPORT(Name) {#Name, reinterpret_cast<void*>(&Msvcrt::Name)}
const ImportEntry MsvcrtImports[] =
	{
		MSVCRT_IMPORT(_initterm),
		MSVCRT_IMPORT(__dllonexit),
		MSVCRT_IMPORT(_onexit),
		MSVCRT_IMPORT(_lock),
		MSVCRT_IMPORT(_unlock),
		MSVCRT_IMPORT(_errno),
		MSVCRT_IMPORT(_callnewh),
		MSVCRT_IMPORT(_purecall),
		MSVCRT_IMPORT(_amsg_exit),
		{"?terminate@@YAXXZ", reinterpret_cast<void*>(&Msvcrt::terminate)},
		{"??1type_info@@UEAA@XZ", reinterpret_cast<void*>(&Msvcrt::TypeInfoDestructor)},
		MSVCRT_IMPORT(_controlfp),
		MSVCRT_IMPORT(_clearfp),
		MSVCRT_IMPORT(_fpclass),
		MSVCRT_IMPORT(_finite),
		MSVCRT_IMPORT(_isnan),
		MSVCRT_IMPORT(sqrt),
		MSVCRT_IMPORT(sin),
		MSVCRT_IMPORT(cos),
		MSVCRT_IMPORT(tan),
		MSVCRT_IMPORT(asin),
		MSVCRT_IMPORT(acos),
		MSVCRT_IMPORT(atan),
		MSVCRT_IMPORT(atan2),
		MSVCRT_IMPORT(sinh),
		MSVCRT_IMPORT(cosh),
		MSVCRT_IMPORT(tanh),
		MSVCRT_IMPORT(exp),
		MSVCRT_IMPORT(log),
		MSVCRT_IMPORT(pow),
		MSVCRT_IMPORT(floor),
		MSVCRT_IMPORT(floorf),
		MSVCRT_IMPORT(ceil),
		MSVCRT_IMPORT(fmod),
		MSVCRT_IMPORT(modf),
		MSVCRT_IMPORT(malloc),
		MSVCRT_IMPORT(free),
		MSVCRT_IMPORT(memset),
		MSVCRT_IMPORT(memcpy),
		MSVCRT_IMPORT(memmove),
		MSVCRT_IMPORT(memcmp),
		MSVCRT_IMPORT(_memicmp),
		MSVCRT_IMPORT(memcpy_s),
		MSVCRT_IMPORT(_mbstrlen),
		MSVCRT_IMPORT(strnlen),
		MSVCRT_IMPORT(strcmp),
		MSVCRT_IMPORT(_mbscmp),
		MSVCRT_IMPORT(strncmp),
		MSVCRT_IMPORT(_stricmp),
		MSVCRT_IMPORT(_strnicmp),
		MSVCRT_IMPORT(strchr),
		MSVCRT_IMPORT(strrchr),
		MSVCRT_IMPORT(strstr),
		MSVCRT_IMPORT(_strdup),
		MSVCRT_IMPORT(strcpy_s),
		MSVCRT_IMPORT(strcat_s),
		MSVCRT_IMPORT(strncpy_s),
		MSVCRT_IMPORT(isalnum),
		MSVCRT_IMPORT(isalpha),
		MSVCRT_IMPORT(isdigit),
		MSVCRT_IMPORT(isxdigit),
		MSVCRT_IMPORT(isspace),
		MSVCRT_IMPORT(__isascii),
		MSVCRT_IMPORT(tolower),
		MSVCRT_IMPORT(toupper),
		MSVCRT_IMPORT(atof),
		MSVCRT_IMPORT(atoi),
		MSVCRT_IMPORT(_atoi64),
		MSVCRT_IMPORT(strtod),
		MSVCRT_IMPORT(strtoul),
		MSVCRT_IMPORT(_strtoui64),
		MSVCRT_IMPORT(qsort),
		MSVCRT_IMPORT(bsearch),
		MSVCRT_IMPORT(_vsnprintf),
		MSVCRT_IMPORT(sprintf_s),
		MSVCRT_IMPORT(getenv),
		MSVCRT_IMPORT(setlocale),
		MSVCRT_IMPORT(_time64),
		{nullptr, nullptr},
};
#undef MSVCRT_IMPORT
} // namespace Win32
