#pragma once

#ifdef IXRAY_TRACE
#include "TraceFormat.h"

// Lets xrInsights connect over TCP, start and stop captures, and receive them live.
// One viewer at a time. A capture streams when it starts while a viewer is connected; it is saved to disk as usual.
class XRCORE_API CTraceServer
{
public:
	// Listens unless -trace_no_server is given. -trace_port=<port> (default 1950),
	// -trace_listen=<address> (default 127.0.0.1; 0.0.0.0 accepts remote viewers).
	void ListenFromCommandLine();
	bool Listen(const char* Host, u16 Port);
	void Shutdown();

	bool IsStreaming() const;

	// Recorder hooks
	void OnCaptureStarted(const Trace::Header& Header);
	void OnChunk(const Trace::ChunkHeader& Chunk, const u8* Data);
	void OnCaptureStopped(const char* FileName);
};

extern XRCORE_API CTraceServer g_TraceServer;
#endif
