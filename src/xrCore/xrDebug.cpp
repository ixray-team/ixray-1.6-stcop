#include "stdafx.h"
#include "EventManager.h"
#include "xrDebug.h"

#include "Kernel/os_clipboard.h"
#include "Platform/OSCrash.h"

extern bool shared_str_initialized;
XRCORE_API xrDebug Debug;


void xrDebug::gather_info(const char* expression, const char* description, const char* argument0, const char* argument1, const char* file, int line, const char* function, char* assertion_info, u32 const assertion_info_size)
{
	char* buffer_base = assertion_info;
	char* buffer = assertion_info;
	int assertion_size	= (int)assertion_info_size;
	const char*				endline = "\n";
	const char*				prefix = "[error]";
	bool				extended_description = (description && !argument0 && strchr(description,'\n'));
	for (int i=0; i<2; ++i) {
		if (!i)
			buffer		+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sFATAL ERROR%s%s",endline,endline,endline);
		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sExpression    : %s%s",prefix,expression,endline);
		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sFunction      : %s%s",prefix,function,endline);
		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sFile          : %s%s",prefix,file,endline);
		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sLine          : %d%s",prefix,line,endline);
		
		if (extended_description) {
			buffer		+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%s%s%s",endline,description,endline);
			if (argument0) {
				if (argument1) {
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%s%s",argument0,endline);
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%s%s",argument1,endline);
				}
				else
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%s%s",argument0,endline);
			}
		}
		else {
			buffer		+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sDescription   : %s%s",prefix,description,endline);
			if (argument0) {
				if (argument1) {
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sArgument 0    : %s%s",prefix,argument0,endline);
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sArgument 1    : %s%s",prefix,argument1,endline);
				}
				else
					buffer	+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%sArguments     : %s%s",prefix,argument0,endline);
			}
		}

		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"%s",endline);
		if (!i) {
			if (shared_str_initialized) {
				Msg		("%s",assertion_info);
				xrLogger::FlushLog();
			}
			buffer		= assertion_info;
			endline		= "\r\n";
			prefix		= "";
		}
	}

	if (SendErrorCallback)
	{
		SendErrorCallback(assertion_info);
	}

	if (!ignore_error_window && !IsDebuggerPresent() && !strstr(GetCommandLineA(), "-no_call_stack_assert")) {
		if (shared_str_initialized)
			Msg			("stack trace:\n");

		buffer			+= xr_sprintf(buffer,assertion_size - u32(buffer - buffer_base),"stack trace:%s%s",endline,endline);

		struct StackReport
		{
			char* Buffer;
			char* BufferBase;
			int BufferSize;
			const char* Endline;
			int FrameIndex;
		};
		StackReport Report = {buffer, buffer_base, assertion_size, endline, 0};

		Platform::WalkStack([](const char* Frame, void* Context)
		{
			// The error reporting functions themselves.
			if (strstr(Frame, "xrDebug::gather_info") != nullptr || strstr(Frame, "xrDebug::backend") != nullptr || strstr(Frame, "xrDebug::fail") != nullptr)
			{
				return;
			}

			StackReport& Report = *static_cast<StackReport*>(Context);
			Msg("Frame %d: %s", ++Report.FrameIndex, Frame);

			// The message box text keeps the frames that fit.
			const int BufferLeft = Report.BufferSize - int(Report.Buffer - Report.BufferBase);
			if (BufferLeft > xr_strlen(Frame) + 32)
			{
				Report.Buffer += xr_sprintf(Report.Buffer, BufferLeft, "Frame %d: %s%s", Report.FrameIndex, Frame, Report.Endline);
			}
		}, &Report);
		buffer = Report.Buffer;

		if (shared_str_initialized)
			xrLogger::FlushLog	();

		os_clipboard::copy_to_clipboard	(assertion_info);
	}
}

void xrDebug::do_exit(const std::string& message)
{
	extern XRCORE_API bool ignore_error_window;
	xrLogger::FlushLog();

	if (!SilentErrorMode)
	{
		if (!ignore_error_window)
		{
			SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_ERROR, "Error", message.c_str(), nullptr);
		}
	}

	exit(1);
}

void xrDebug::backend	(const char *expression, const char *description, const char *argument0, const char *argument1, const char *file, int line, const char *function, bool &ignore_always)
{
	PROF_EVENT("xrDebug::backend");
	static xrCriticalSection CS;

	CS.Enter			();

	ErrorAfterDialog	= true;

	string4096			assertion_info;

	gather_info			(expression, description, argument0, argument1, file, line, function, assertion_info, sizeof(assertion_info) );

	const char*				endline = "\r\n";
	char* buffer = assertion_info + xr_strlen(assertion_info);
	buffer				+= xr_sprintf(buffer,sizeof(assertion_info) - u32(buffer - &assertion_info[0]),"%sPress CANCEL to abort execution%s",endline,endline);
	buffer				+= xr_sprintf(buffer,sizeof(assertion_info) - u32(buffer - &assertion_info[0]),"Press TRY AGAIN to continue execution%s",endline);
	buffer				+= xr_sprintf(buffer,sizeof(assertion_info) - u32(buffer - &assertion_info[0]),"Press CONTINUE to continue execution and ignore all the errors of this type%s%s",endline,endline);

	if (g_pEventManager == nullptr || g_pEventManager->IsEventThread())
	{
		show_dialog(assertion_info, ignore_always);
	}
	else
	{
		static std::string LastError = "";
		LastError = assertion_info;

		g_pEventManager->Event.Defer("KERNEL:assert", (size_t)&LastError, (size_t)&ignore_always);

		if (IsDebuggerPresent() && (!SilentErrorMode || Core.ParamsData.test(ECoreParams::no_silent_errors)))
		{
			DebugBreak();
		}
	}

	CS.Leave();
}

void xrDebug::show_dialog(const std::string& message, bool& ignore_always)
{
	if (SilentErrorMode)
	{
		return;
	}

	if (!ignore_error_window && handler)
		handler();

	if (!ignore_error_window && get_on_dialog())
		get_on_dialog()	(true);

	xrLogger::FlushLog();

	int buttonid = -1;

	const SDL_MessageBoxButtonData buttons[] = 
	{
		{ 0, 0, "Cancel" },
		{ 0, 1, "Try again" },
		{ SDL_MESSAGEBOX_BUTTON_RETURNKEY_DEFAULT, 2, "Continue" },
#ifdef DEBUG
			{0, 3, "Trigger breakpoint and try again"},
			{0, 4, "Trigger breakpoint and continue"},
#endif
	};

	auto utf8_message = Platform::ANSI_TO_UTF8(Platform::UTF8_to_CP1251(message.c_str()));

	const SDL_MessageBoxData messageboxdata = 
	{
		SDL_MESSAGEBOX_ERROR | SDL_MESSAGEBOX_BUTTONS_LEFT_TO_RIGHT,		/* .flags */
		nullptr,					/* .window */
		"Fatal Error",				/* .title */
		utf8_message.c_str(),			/* .message */
		std::size(buttons),			/* .numbuttons */
		buttons,					/* .buttons */
		nullptr						/* .colorScheme */
	};
	extern XRCORE_API bool ignore_error_window;
	int ret = ignore_error_window ? 0 : SDL_ShowMessageBox(&messageboxdata, &buttonid);

	if (buttonid == 1)
	{
		// Return to main menu
		ErrorAfterDialog = false;
	}
	else if (buttonid == 2)
	{
		ErrorAfterDialog = false;
		ignore_always = true;
	}
#ifdef DEBUG
	else if (buttonid == 3)
	{
		// Return to main menu
		ErrorAfterDialog = false;
		if (IsDebuggerPresent())
		{
			__debugbreak();
		}
	}
	else if (buttonid == 4)
	{
		ErrorAfterDialog = false;
		ignore_always = true;
		if (IsDebuggerPresent())
		{
			__debugbreak();
		}
	}
#endif
	else
	{
		if(!ignore_error_window)
		{
			if (IsDebuggerPresent())
			{
				__debugbreak();
			}
			// TODO: Maybe not correct
			exit(-1);
		}
	}
	if (!ignore_error_window && get_on_dialog())
		get_on_dialog()	(false);
}

const char* xrDebug::error2string(long code)
{
	static char desc_storage[1024] = {};
	Platform::GetSystemErrorText(code, desc_storage, sizeof(desc_storage));
	return desc_storage;
}

const char* xrDebug::dxerror2string(long code)
{
	static string512 Err = {};
	Platform::GetGraphicsErrorText(code, Err, sizeof(Err));
	return Err;
}

void xrDebug::error(long hr, const char* expr, const char* file, int line, const char* function, bool& ignore_always)
{
	backend(error2string(hr), expr, nullptr, nullptr, file, line, function, ignore_always);
}

void xrDebug::error(long hr, const char* expr, const char* e2, const char* file, int line, const char* function, bool& ignore_always)
{
	backend(error2string(hr), expr, e2, nullptr, file, line, function, ignore_always);
}

void xrDebug::fail(const char* e1, const char* file, int line, const char* function, bool& ignore_always)
{
#if defined(IXRAY_UNIT_TEST)
	Msg("! [assert] %s", e1 ? e1 : "");
	xrLogger::FlushLog();
#endif
	backend("assertion failed", e1, nullptr, nullptr, file, line, function, ignore_always);
}

void xrDebug::fail(const char* e1, const std::string& e2, const char* file, int line, const char* function, bool& ignore_always)
{
#if defined(IXRAY_UNIT_TEST)
	Msg("! [assert] %s %s", e1 ? e1 : "", e2.c_str());
	xrLogger::FlushLog();
#endif
	backend(e1, e2.c_str(), nullptr, nullptr, file, line, function, ignore_always);
}

void xrDebug::fail(const char* e1, const char* e2, const char* file, int line, const char* function, bool& ignore_always)
{
#if defined(IXRAY_UNIT_TEST)
	Msg("! [assert] %s %s", e1 ? e1 : "", e2 ? e2 : "");
	xrLogger::FlushLog();
#endif
	backend(e1, e2, nullptr, nullptr, file, line, function, ignore_always);
}

void xrDebug::fail(const char* e1, const char* e2, const char* e3, const char* file, int line, const char* function, bool& ignore_always)
{
#if defined(IXRAY_UNIT_TEST)
	Msg("! [assert] %s %s %s", e1 ? e1 : "", e2 ? e2 : "", e3 ? e3 : "");
	xrLogger::FlushLog();
#endif
	backend(e1, e2, e3, nullptr, file, line, function, ignore_always);
}

void xrDebug::fail(const char* e1, const char* e2, const char* e3, const char* e4, const char* file, int line, const char* function, bool& ignore_always)
{
#if defined(IXRAY_UNIT_TEST)
	Msg("! [assert] %s %s %s %s", e1 ? e1 : "", e2 ? e2 : "", e3 ? e3 : "", e4 ? e4 : "");
	xrLogger::FlushLog();
#endif
	backend(e1, e2, e3, e4, file, line, function, ignore_always);
}

void xrDebug::error_dx(long hr, const char* expr, const char* file, int line, const char* function, bool& ignore_always)
{
	backend(dxerror2string(hr), expr, nullptr, nullptr, file, line, function, ignore_always);
}

void __cdecl xrDebug::fatal(const char *file, int line, const char *function, const char* F,...)
{
	string1024	buffer;

	va_list		p;
	va_start	(p,F);
	vsprintf	(buffer,F,p);
	va_end		(p);

	bool		ignore_always = true;
#if defined(IXRAY_UNIT_TEST)
	Msg("! [fatal] %s:%d %s: %s", file, line, function, buffer);
	xrLogger::FlushLog();
#endif

	backend		("fatal error","<no expression>",buffer,nullptr,file,line,function,ignore_always);
}

typedef void (*full_memory_stats_callback_type) ( );
XRCORE_API full_memory_stats_callback_type g_full_memory_stats_callback = nullptr;

XRCORE_API string_path g_bug_report_file;

//////////////////////////////////////////////////////////////////////
void _terminate()
{
	if (strstr(GetCommandLineA(), "-silent_error_mode"))
		exit(-1);

	string4096				assertion_info;

	Debug.gather_info(
		//gather_info				(
		"<no expression>",
		"Unexpected application termination",
		nullptr,
		nullptr,
#ifdef ANONYMOUS_BUILD
		"",
		0,
#else
		__FILE__,
		__LINE__,
#endif
		__FUNCTION__,
		assertion_info
	);

	const char* endline = "\r\n";
	char* buffer = assertion_info + xr_strlen(assertion_info);
	buffer += xr_sprintf(buffer, xr_strlen(assertion_info), "Press OK to abort execution%s", endline);

	extern XRCORE_API bool ignore_error_window;
	if (!ignore_error_window)
		SDL_ShowSimpleMessageBox(SDL_MESSAGEBOX_ERROR, "Fatal Error", assertion_info, nullptr);

	exit(-1);
}

void __cdecl debug_on_thread_spawn(void)
{
	Platform::InstallThreadCrashHandler();
}

void xrDebug::_initialize(bool dedicated)
{
	PROF_EVENT("xrDebug::_initialize");
	if (dedicated)
	{
		SilentErrorMode = true;
	}
	*g_bug_report_file = 0;
	Platform::InstallCrashHandler();
}

ClipboardMessageCallback& ClipboardMessageCallback::instance()
{
	static ClipboardMessageCallback s_instance;
	return s_instance;
}
