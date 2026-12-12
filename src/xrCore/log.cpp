#include "stdafx.h"

#include <time.h>
#include "log.h"

static xrLogger* theLogger = nullptr;
XRCORE_API xr_queue <xrLogger::LogRecord>* xrLogger::logData;

void Log(const char* s)
{
	if (IsDebuggerPresent())
	{
		OutputDebugStringA(s);
		OutputDebugStringA("\n");
	}
	if (theLogger)
	{
		theLogger->SimpleMessage(s);
	}
}

void Msg(const char *format, ...)
{
	va_list		mark;
	va_start	(mark, format );
	if (theLogger)
	{
		theLogger->Msg(format, mark);
	}
    va_end		(mark);
}

void Log(const char* msg, const Fvector& dop)
{
	u32 buffer_size = (xr_strlen(msg) + 2 + 3 * (64 + 1) + 1) * sizeof(char);
	char* buf = (char*)_alloca(buffer_size);

	xr_sprintf(buf, buffer_size, "%s (%f,%f,%f)", msg, VPUSH(dop));
	Log(buf);
}

void Log(const char* msg, const Fmatrix& dop)
{
	u32 buffer_size = (xr_strlen(msg) + 2 + 4 * (4 * (64 + 1) + 1) + 1) * sizeof(char);
	char* buf = (char*)_alloca(buffer_size);

	xr_sprintf(buf, buffer_size, "%s:\n%f,%f,%f,%f\n%f,%f,%f,%f\n%f,%f,%f,%f\n%f,%f,%f,%f\n", msg, dop.i.x, dop.i.y, dop.i.z, dop._14_, dop.j.x, dop.j.y, dop.j.z, dop._24_, dop.k.x, dop.k.y, dop.k.z, dop._34_, dop.c.x, dop.c.y, dop.c.z, dop._44_);
	Log(buf);
}

void xrLogger::Msg(const char* Msg, va_list argList)
{
	string4096	formattedMessage;
	int MsgSize = _vsnprintf(formattedMessage, sizeof(formattedMessage) - 1, Msg, argList);

	if (MsgSize < 0)
		return;

	formattedMessage[MsgSize] = 0;

	if (IsDebuggerPresent() && bFastDebugLog)
	{
		OutputDebugStringA(formattedMessage);
		OutputDebugStringA("\n");
	}

	SimpleMessage(formattedMessage, MsgSize);
}

static bool TryLockWithTimeout(xrCriticalSection& Lock, u32 TimeoutMs)
{
	for (u32 Elapsed = 0; Elapsed <= TimeoutMs; ++Elapsed)
	{
		if (Lock.TryEnter())
		{
			return true;
		}
		if (Elapsed < TimeoutMs)
		{
			Sleep(1);
		}
	}
	return false;
}

void xrLogger::SimpleMessage(const char* Message, u32 MessageSize /*= 0*/)
{
	if (!Message)
	{
		return;
	}
	switch (MessageSize)
	{
	case (u32(-1)): return;
	case 0:			MessageSize = (u32)xr_strlen(Message); break;
	default:		break;
	}
	if (bCrashMode.load(std::memory_order_relaxed))
	{
		InternalWriteCrashText(Message, MessageSize, true);
		return;
	}
	if (!logData)
	{
		return;
	}
	xrCriticalSectionGuard guard(&logDataGuard);
	logData->emplace(LogRecord(Message, MessageSize));
}

void xrLogger::OpenLogFile()
{
	if (theLogger && !theLogger->bLogFileOpened)
	{
		theLogger->InternalOpenLogFile();
		theLogger->bLogFileOpened = true;
	}
}

const string_path& xrLogger::GetLogPath()
{
	static string_path emptyPath = "";
	return theLogger ? theLogger->logFileName : emptyPath;
}

void xrLogger::EnableFastDebugLog()
{
	if (theLogger)
	{
		theLogger->bFastDebugLog = true;
	}
}

void xrLogger::InitLog()
{
	if (theLogger == nullptr)
	{
		theLogger = new xrLogger;
		xrLogger::logData = new xr_queue <xrLogger::LogRecord>;
		theLogger->Worker = std::thread(&xrLogger::LogThreadEntry, theLogger);
	}
}

void xrLogger::FlushLog()
{
	if (theLogger)
	{
		theLogger->InternalFlushLog();
	}
}

void xrLogger::EmergencyFlush()
{
	if (theLogger)
	{
		theLogger->InternalEmergencyFlush();
	}
}

void xrLogger::WriteCrashLine(const char* Line)
{
	if (!Line)
	{
		return;
	}
	if (IsDebuggerPresent())
	{
		OutputDebugStringA(Line);
		OutputDebugStringA("\n");
	}
	if (theLogger)
	{
		theLogger->bCrashMode.store(true, std::memory_order_release);
		theLogger->InternalWriteCrashText(Line, (u32)xr_strlen(Line), true);
	}
}

void xrLogger::CloseLog()
{
	if (theLogger == nullptr)
		return;

	theLogger->bIsAlive = false;

	theLogger->Worker.join();

	xr_delete(theLogger);
	xr_delete(logData);
}

void xrLogger::AddLogCallback(LogCallback logCb)
{
	if (logCb == nullptr || theLogger == nullptr)
		return;

	xrCriticalSectionGuard guard(&theLogger->logCallbackGuard);
	theLogger->logCallbackList.push_back(logCb);
}

void xrLogger::RemoveLogCallback(LogCallback logCb)
{
	if (logCb == nullptr || theLogger == nullptr)
		return;

	xrCriticalSectionGuard guard(&theLogger->logCallbackGuard);
	theLogger->logCallbackList.remove(logCb);
}

void xrLogger::WriteRecord(const LogRecord& Record, bool bRunCallbacks)
{
	if (Record.Message.empty())
	{
		return;
	}

	const bool bIsDebug = IsDebuggerPresent();
	xr_vector<xr_string> LogLines = Record.Message.Split('\n');

	PROF_EVENT("Log: Apply Messages");
	for (const xr_string& Line : LogLines)
	{
		u32 LineSize = (u32)Line.size();
		if (LineSize > 0 && Line[LineSize - 1] == '\r')
		{
			--LineSize;
		}

		if (bIsDebug && !bFastDebugLog)
		{
			OutputDebugStringA(Line.c_str());
			OutputDebugStringA("\n");
		}

		{
			xrCriticalSectionGuard FileGuard(&logFileGuard);
			if (logFile != nullptr)
			{
				if (LineSize > 0)
				{
					logFile->w(Line.c_str(), LineSize);
				}
				logFile->w("\r\n", 2);
			}
		}

		if (bRunCallbacks)
		{
			xrCriticalSectionGuard CallbackGuard(&logCallbackGuard);
			for (const LogCallback& FnCallback : logCallbackList)
			{
				FnCallback(Line.c_str());
			}
		}
	}
}

void xrLogger::InternalWriteCrashText(const char* Text, u32 Size, bool bAppendNewLine)
{
	if (!TryLockWithTimeout(logFileGuard, 100))
	{
		return;
	}
	if (logFile != nullptr)
	{
		if (Text != nullptr && Size > 0)
		{
			logFile->w(Text, Size);
		}
		if (bAppendNewLine)
		{
			logFile->w("\r\n", 2);
		}
		logFile->flush();
	}
	logFileGuard.Leave();
}

void xrLogger::InternalFlushLog()
{
	if (bCrashMode.load(std::memory_order_acquire))
	{
		InternalEmergencyFlush();
		return;
	}

	if (!bLogFileOpened && bIsAlive && !Core.ParamsData.test(ECoreParams::nolog))
	{
		return;
	}

	xrCriticalSectionGuard Drain(DrainGuard);
	PROF_EVENT("Log Flush");
	while (!bCrashMode.load(std::memory_order_acquire))
	{
		LogRecord TheRecord;
		{
			xrCriticalSectionGuard Guard(&logDataGuard);
			if (!logData || logData->empty())
			{
				break;
			}
			TheRecord = std::move(logData->front());
			logData->pop();
		}
		WriteRecord(TheRecord, true);
	}

	{
		xrCriticalSectionGuard FileGuard(&logFileGuard);
		if (logFile != nullptr)
		{
			logFile->flush();
		}
	}
}

void xrLogger::InternalEmergencyFlush()
{
	bCrashMode.store(true, std::memory_order_release);

	// Bound lock waits for the entire queue, even if the writer crashed holding a lock.
	if (!TryLockWithTimeout(logFileGuard, 100))
	{
		return;
	}
	if (logFile != nullptr)
	{
		if (logData != nullptr && TryLockWithTimeout(logDataGuard, 100))
		{
			while (!logData->empty())
			{
				const xr_string& Message = logData->front().Message;
				if (!Message.empty())
				{
					logFile->w(Message.c_str(), (u32)Message.size());
					logFile->w("\r\n", 2);
				}
				logData->pop();
			}
			logDataGuard.Leave();
		}
		logFile->flush();
	}
	logFileGuard.Leave();
}

void xrLogger::InternalCloseLog()
{
	InternalFlushLog();

	IWriter* tempCopy = nullptr;
	{
		xrCriticalSectionGuard FileGuard(&logFileGuard);
		tempCopy = logFile;
		logFile = nullptr;
	}

	if (tempCopy != nullptr)
	{
		tempCopy->flush();
		FS.w_close(tempCopy);
	}
}

xrLogger::xrLogger()
	: logFile(nullptr), bFastDebugLog(true), bLogFileOpened(false), bCrashMode(false)
{}

xrLogger::~xrLogger()
{
	InternalCloseLog();
}

void xrLogger::InternalOpenLogFile()
{
	string256 CurrentDate;
	string256 CurrentTime;
	
	Time time;
	xr_strconcat(CurrentDate, time.GetYearString().c_str(), ".", time.GetMonthString().c_str(), ".", time.GetDayString().c_str());
	xr_strconcat(CurrentTime, time.GetHoursString().c_str(), ".", time.GetMinutesString().c_str(), ".", time.GetSecondsString().c_str());

	xr_strconcat(logFileName, Core.ApplicationName, "-", CurrentDate, "-" , CurrentTime, "-", Core.UserName, ".log");
	if (FS.path_exist("$logs$"))
	{
		FS.update_path(logFileName, "$logs$", logFileName);
	}
	IWriter* OpenedFile = FS.w_open_ex(logFileName);
	CHECK_OR_EXIT(OpenedFile, "Can't create log file");
	xrCriticalSectionGuard FileGuard(&logFileGuard);
	logFile = OpenedFile;
}

void xrLogger::LogThreadEntry()
{
	thread_name("X-Ray Log Thread");
	_initialize_cpu_thread();
	PROF_THREAD("Logger Thread");
	while (bIsAlive)
	{
		PROF_EVENT("Log Frame");
		bool HasRecords;
		{
			xrCriticalSectionGuard Guard(logDataGuard);
			HasRecords = !logData->empty();
		}
		if (HasRecords && !bCrashMode.load(std::memory_order_acquire))
		{
			InternalFlushLog();
		}
		Sleep(13);
	}
}

xrLogger::LogRecord::LogRecord(const char* Msg, u32 sizeMsg)
	: Message(Msg, sizeMsg)
{}
