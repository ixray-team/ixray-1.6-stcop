#include "stdafx.h"
#include "../OSCrash.h"
#include "../../Kernel/EngineExternal.h"
#include "../../Kernel/os_clipboard.h"
#include "../../CrashDumpHelper.h"

#pragma warning(push)
#pragma warning(disable:4995)
#if defined(_MSC_VER) && !defined(IXR_ARM64) && !defined(__clang__)
#	include <direct.h>
#	include <dxerr.h>
#endif
#pragma warning(pop)

#ifndef DEBUG
#	define USE_OWN_MINI_DUMP
#endif // DEBUG

typedef void (*full_memory_stats_callback_type) ( );
extern XRCORE_API full_memory_stats_callback_type g_full_memory_stats_callback;

static int out_of_memory_handler	(size_t size)
{
	if ( g_full_memory_stats_callback )
		g_full_memory_stats_callback	( );
	else {
		Memory.mem_compact	();

		u32 process_heap = mem_usage_impl((void*)_get_heap_handle(), nullptr, nullptr);

		int					eco_strings		= (int)g_pStringContainer->stat_economy			();
		int					eco_smem		= (int)g_pSharedMemoryContainer->stat_economy	();
		Msg					("* [x-ray]: process heap[%d K]", process_heap / 1024);
		Msg					("* [x-ray]: economy: strings[%d K], smem[%d K]",eco_strings/1024,eco_smem);
	}

	Debug.fatal				(DEBUG_INFO,"Out of memory. Memory request: %d K",size/1024);
	return					1;
}

typedef long WINAPI UnhandledExceptionFilterType(struct _EXCEPTION_POINTERS *pExceptionInfo);
typedef long (  *PFNCHFILTFN ) ( EXCEPTION_POINTERS * pExPtrs ) ;
extern "C" bool  SetCrashHandlerFilter ( PFNCHFILTFN pFn );

static UnhandledExceptionFilterType	*previous_filter = nullptr;

#ifdef USE_OWN_MINI_DUMP
typedef bool (WINAPI *MINIDUMPWRITEDUMP)(HANDLE hProcess, DWORD dwPid, HANDLE hFile, MINIDUMP_TYPE DumpType,
										 CONST PMINIDUMP_EXCEPTION_INFORMATION ExceptionParam,
										 CONST PMINIDUMP_USER_STREAM_INFORMATION UserStreamParam,
										 CONST PMINIDUMP_CALLBACK_INFORMATION CallbackParam
										 );

// TODO: windows specific stuff, Linux would require debugging tools and APIs like `libunwind`, `libbfd`, and `gdb`...
void save_mini_dump			(_EXCEPTION_POINTERS *pExceptionInfo)
{
	const char* szResult = nullptr;
	string_path	szDumpPath;
	string_path	szScratch;
	string64	t_stemp;

	timestamp	(t_stemp);
	xr_strcpy		( szDumpPath, Core.ApplicationName);
	xr_strcat		( szDumpPath, "_"					);
	xr_strcat		( szDumpPath, Core.UserName			);
	xr_strcat		( szDumpPath, "_"					);
	xr_strcat		( szDumpPath, t_stemp				);
	xr_strcat		( szDumpPath, ".mdmp"				);

	__try {
		if (FS.path_exist("$logs$"))
			FS.update_path	(szDumpPath,"$logs$",szDumpPath);
	}
	__except( EXCEPTION_EXECUTE_HANDLER ) {
		string_path	temp;
		xr_strcpy		(temp,szDumpPath);
		xr_strcpy		(szDumpPath,"logs/");
		xr_strcat		(szDumpPath,temp);
	}

	// create the file
	HANDLE hFile = ::CreateFileA( szDumpPath, GENERIC_WRITE, FILE_SHARE_WRITE, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr );
	if (INVALID_HANDLE_VALUE==hFile)	
	{
		// try to place into current directory
		const char* filename = strrchr(szDumpPath, '\\');
		const char* slash = strrchr(szDumpPath, '/');
		if (slash && (!filename || slash > filename))
			filename = slash;
		if (filename)
			MoveMemory(szDumpPath, filename + 1, strlen(filename + 1) + 1);
		hFile		= ::CreateFileA( szDumpPath, GENERIC_WRITE, FILE_SHARE_WRITE, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr );
	}
	if (hFile != INVALID_HANDLE_VALUE)
	{
		_MINIDUMP_EXCEPTION_INFORMATION ExInfo;
			
		ExInfo.ThreadId = ::GetCurrentThreadId();
		ExInfo.ExceptionPointers = pExceptionInfo;
		ExInfo.ClientPointers = false;

		// The full dump takes seconds while the other threads run on: the process may end before it is written.
		// A small dump with the stacks goes first, next to it.
		const bool IsFullDump = strstr(Core.Params, "-full_dump") != nullptr;
		if (IsFullDump)
		{
			string_path SmallDumpPath;
			xr_strcpy(SmallDumpPath, szDumpPath);
			if (char* Extension = strrchr(SmallDumpPath, '.'))
				*Extension = 0;
			xr_strcat(SmallDumpPath, "_small.mdmp");
			HANDLE hSmallFile = ::CreateFileA(SmallDumpPath, GENERIC_WRITE, FILE_SHARE_WRITE, nullptr, CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr);
			if (hSmallFile != INVALID_HANDLE_VALUE)
			{
				MiniDumpWriteDump(GetCurrentProcess(), GetCurrentProcessId(), hSmallFile, MINIDUMP_TYPE(MiniDumpNormal | MiniDumpWithThreadInfo), &ExInfo, nullptr, nullptr);
				::CloseHandle(hSmallFile);
			}
		}

		// write the dump
		MINIDUMP_TYPE dump_flags = IsFullDump ? MINIDUMP_TYPE(MiniDumpNormal | MiniDumpWithFullMemory | MiniDumpIgnoreInaccessibleMemory | MiniDumpWithDataSegs | MiniDumpWithThreadInfo | MiniDumpWithFullMemoryInfo) : MINIDUMP_TYPE(MiniDumpNormal | MiniDumpWithThreadInfo);

		bool bOK = MiniDumpWriteDump( GetCurrentProcess(), GetCurrentProcessId(), hFile, dump_flags, &ExInfo, nullptr, nullptr );
		if (bOK)
		{
			xr_sprintf( szScratch, "Saved dump file to '%s'", szDumpPath );
			szResult = szScratch;
//			retval = EXCEPTION_EXECUTE_HANDLER;
		}
		else
		{
			xr_sprintf( szScratch, "Failed to save dump file to '%s' (error %d)", szDumpPath, GetLastError() );
			szResult = szScratch;
		}
		::CloseHandle(hFile);
	}
	else
	{
		xr_sprintf( szScratch, "Failed to create dump file '%s' (error %d)", szDumpPath, GetLastError() );
		szResult = szScratch;
	}
}
#endif // USE_OWN_MINI_DUMP

void format_message	(LPSTR buffer, const u32 &buffer_size)
{
	LPVOID		message;
	DWORD		error_code = GetLastError(); 

	if (!error_code) {
		*buffer	= 0;
		return;
	}

	FormatMessageA(
		FORMAT_MESSAGE_ALLOCATE_BUFFER | 
		FORMAT_MESSAGE_FROM_SYSTEM,
		nullptr,
		error_code,
		MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT),
		(LPSTR)&message,
		0,
		nullptr
	);

	xr_sprintf	(buffer,buffer_size,"[error][%8d]    : %s",error_code,message);
	LocalFree	(message);
}

#include <errorrep.h>

#include "../../StackTrace/StackTrace.h"
static bool EnabledStackTrace = true;

void ProcessStackTrace(_EXCEPTION_POINTERS *pExceptionInfo)
{
	
	string256				error_message;
	format_message			(error_message,sizeof(error_message));

	if (EnabledStackTrace)
	{
		CONTEXT save = *pExceptionInfo->ContextRecord;

		using namespace StackTrace;
		std::vector<std::string> stackTrace = BuildStackTrace(pExceptionInfo->ContextRecord, 1024);
		*pExceptionInfo->ContextRecord = save;
		Msg("\n----------------------------------------------");
		Msg("stack trace:\n");

		string4096			buffer;

		for (size_t i = 0; i < stackTrace.size(); i++)
		{
			Msg(stackTrace[i].c_str());
			xr_sprintf(buffer, sizeof(buffer), "%s\r\n", stackTrace[i].c_str());
		}

		Msg("----------------------------------------------\n\n");

		if (*error_message)
		{
			//if (shared_str_initialized)
			Msg("\n%s", error_message);
			if (EngineExternal()[EEngineExternalSystem::CustomMessageInClipboardOnCrash])
			{
				xr_stack_string256 ClipboardMessage = "Please, provide a full log in bugreport";
				auto GetFunc = ClipboardMessageCallback::instance().GetFunc();
				if (GetFunc)
				{
					ClipboardMessage = GetFunc();
				}
				os_clipboard::update_clipboard(ClipboardMessage.c_str());
			} else
			{

				xr_strcat(error_message, sizeof(error_message), "\r\n");
				os_clipboard::update_clipboard(buffer);
			}
		}
	}	

	xrLogger::FlushLog();
}

LONG WINAPI UnhandledFilter	(_EXCEPTION_POINTERS *pExceptionInfo)
{
	// One thread reports the crash. Another thread failing meanwhile (a corrupted heap often fails on several)
	// waits here instead of ending the process before the dump is written.
	static std::atomic<DWORD> CrashingThread = 0;
	DWORD ExpectedThread = 0;
	const DWORD CurrentThread = ::GetCurrentThreadId();
	if (!CrashingThread.compare_exchange_strong(ExpectedThread, CurrentThread) && ExpectedThread != CurrentThread)
	{
		::Sleep(INFINITE);
	}

#ifdef USE_OWN_MINI_DUMP
	// Before the stack trace: the symbol engine takes seconds and allocates from a heap that may be broken.
	// The helper process writes the dumps without this process allocating; without it the dump is written here.
	if (!CrashDumpHelper::Write(pExceptionInfo))
	{
		save_mini_dump	(pExceptionInfo);
	}
#endif // USE_OWN_MINI_DUMP

	ProcessStackTrace(pExceptionInfo);

	if (!Debug.ErrorAfterDialog)
	{
		if (Debug.get_on_dialog())
		{
			Debug.get_on_dialog()	(true);
		}

		extern XRCORE_API bool ignore_error_window;
		if(!ignore_error_window)
			SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_ERROR, "Fatal error", "Fatal error occured\n\nPress OK to abort program execution", nullptr);
	}

	ReportFault(pExceptionInfo, 0);

	if (Debug.get_on_dialog())
	{
		Debug.get_on_dialog()(false);
	}

	return EXCEPTION_EXECUTE_HANDLER;
}

IC void handler_base(const char* reason_string)
{
#if defined(IXRAY_UNIT_TEST)
	Platform::WalkStack([](const char* Frame, void*) { Msg("* [crash-handler] %s", Frame); }, nullptr);
#endif
	bool skip;
	Debug.backend("Error handler is invoked!", reason_string, nullptr, nullptr, DEBUG_INFO, skip);
}

void invalid_parameter_handler(const wchar_t* expression, const wchar_t* function, const wchar_t* file, unsigned int line, uintptr_t reserved)
{
	string4096	expression_,
		function_,
		file_;

	size_t converted_chars = 0;

	if (expression)
		wcstombs_s(&converted_chars, expression_, sizeof(expression_), expression, (wcslen(expression) + 1) * 2 * sizeof(char));
	else
		xr_strcpy(expression_, "");

	if (function)
		wcstombs_s(&converted_chars, function_, sizeof(function_), function, (wcslen(function) + 1) * 2 * sizeof(char));
	else
		xr_strcpy(function_, __FUNCTION__);

	if (file)
		wcstombs_s(&converted_chars, file_, sizeof(file_), file, (wcslen(file) + 1) * 2 * sizeof(char));
	else
	{
		line = __LINE__;
		xr_strcpy(file_, __FILE__);
	}

	bool skip;
	Debug.backend("Error handler is invoked!", expression_, nullptr, nullptr, file_, line, function_, skip);
}

void Platform::WalkStack([[maybe_unused]] StackFrameVisitor Visitor, [[maybe_unused]] void* Context)
{
#if USE_CXX_STACKTRACE
	WalkCxxStack(Visitor, Context);
#endif
}

void Platform::InstallCrashHandler()
{
	previous_filter = ::SetUnhandledExceptionFilter(UnhandledFilter);	// exception handler to all "unhandled" exceptions
}

void Platform::InstallThreadCrashHandler()
{
	SetUnhandledExceptionFilter(UnhandledFilter);

	auto abort_handler = [](int signal) { handler_base("Application is aborting"); };
	auto floating_point_handler = [](int signal) { handler_base("Floating point error"); };
	auto pure_call_handler = []() { handler_base("Pure virtual function call"); };
	auto illegal_instruction_handler = [](int signal) { handler_base("Illegal instruction"); };

	signal(SIGABRT, abort_handler);
	signal(SIGFPE, floating_point_handler);
	signal(SIGILL, illegal_instruction_handler);

	_set_invalid_parameter_handler(&invalid_parameter_handler);

	_set_new_mode(1);
	_set_new_handler(&out_of_memory_handler);

	_set_purecall_handler(pure_call_handler);
}

void Platform::GetSystemErrorText(long Code, char* Out, size_t OutSize)
{
	if (OutSize == 0)
	{
		return;
	}
	*Out = 0;
	FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM, nullptr, Code, MAKELANGID(LANG_NEUTRAL, SUBLANG_DEFAULT), Out, u32(OutSize), nullptr);
}

void Platform::GetGraphicsErrorText(long Code, char* Out, size_t OutSize)
{
	if (OutSize == 0)
	{
		return;
	}
	*Out = 0;
#if defined(_MSC_VER) && !defined(IXR_ARM64) && !defined(__clang__)
	DXGetErrorDescriptionA(Code, Out, u32(OutSize));
#else
	GetSystemErrorText(Code, Out, OutSize);
#endif
}
