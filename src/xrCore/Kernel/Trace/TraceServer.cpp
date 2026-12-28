#include "stdafx.h"

#ifdef IXRAY_TRACE
#include "TraceServer.h"
#include "TraceRecorder.h"
#include "../../Platform/OSSocket.h"

#include <thread>

XRCORE_API CTraceServer g_TraceServer;

namespace
{
	struct ServerState
	{
		xrSocket Listener;
		// Replaced and closed only by the server thread, under SendLock.
		xrSocket Client;
		xrCriticalSection SendLock;
		bool ClientAlive = false;
		xr_atomic_bool Streaming = false;
		xr_atomic_bool Running = false;
		std::thread Thread;
	};

	ServerState g_Server;

	// Caller holds SendLock. A failed send marks the client dead; the server thread closes it.
	bool SendLocked(Trace::Net::EMessage Type, const void* First, u32 FirstSize, const void* Second = nullptr, u32 SecondSize = 0)
	{
		if (!g_Server.ClientAlive)
		{
			return false;
		}

		const Trace::Net::MessageHeader Message = { u32(Type), FirstSize + SecondSize };
		if (!g_Server.Client.SendAll(&Message, sizeof(Message)) ||
			(FirstSize != 0 && !g_Server.Client.SendAll(First, FirstSize)) ||
			(SecondSize != 0 && !g_Server.Client.SendAll(Second, SecondSize)))
		{
			g_Server.ClientAlive = false;
			g_Server.Streaming.store(false, std::memory_order_relaxed);
			return false;
		}
		return true;
	}

	void SendStatus()
	{
		const u32 Channels = g_TraceRecorder.ActiveChannels.load(std::memory_order_relaxed);
		const char* FileName = Channels != 0 ? g_TraceRecorder.GetFileName() : "";
		xrCriticalSectionGuard Guard(g_Server.SendLock);
		SendLocked(Trace::Net::EMessage::Status, &Channels, sizeof(Channels), FileName, u32(strlen(FileName)));
	}

	void DropClient()
	{
		xrCriticalSectionGuard Guard(g_Server.SendLock);
		g_Server.Client.Close();
		g_Server.ClientAlive = false;
		g_Server.Streaming.store(false, std::memory_order_relaxed);
	}

	void HandleCommand(Trace::Net::EMessage Type, const u8* Payload, u32 Size)
	{
		switch (Type)
		{
		case Trace::Net::EMessage::Start:
		{
			u32 Channels = Trace::ChannelAll;
			if (Size >= sizeof(Channels))
			{
				memcpy(&Channels, Payload, sizeof(Channels));
			}
			if (!g_TraceRecorder.IsCapturing())
			{
				g_TraceRecorder.Start(Channels);
			}
			break;
		}
		case Trace::Net::EMessage::Stop:
			g_TraceRecorder.Stop();
			break;
		default:
			break;
		}
		SendStatus();
	}

	void ServerLoop()
	{
		g_TraceRecorder.SuppressCurrentThread();
		u8 Payload[Trace::Net::MaxCommandSize];
		while (g_Server.Running.load(std::memory_order_acquire))
		{
			bool Connected = false;
			{
				xrCriticalSectionGuard Guard(g_Server.SendLock);
				Connected = g_Server.ClientAlive;
			}

			if (!Connected)
			{
				if (g_Server.Client.IsValid())
				{
					DropClient();
					Msg("* Trace: xrInsights disconnected");
				}

				if (g_Server.Listener.WaitReadable(100))
				{
					xrSocket Incoming;
					if (g_Server.Listener.Accept(Incoming))
					{
						{
							xrCriticalSectionGuard Guard(g_Server.SendLock);
							g_Server.Client = std::move(Incoming);
							g_Server.ClientAlive = true;
						}
						Msg("* Trace: xrInsights connected");
						SendStatus();
					}
				}
				continue;
			}

			if (!g_Server.Client.WaitReadable(100))
			{
				continue;
			}

			Trace::Net::MessageHeader Message = {};
			if (!g_Server.Client.ReceiveAll(&Message, sizeof(Message)) || Message.Size > sizeof(Payload) ||
				(Message.Size != 0 && !g_Server.Client.ReceiveAll(Payload, Message.Size)))
			{
				xrCriticalSectionGuard Guard(g_Server.SendLock);
				g_Server.ClientAlive = false;
				continue;
			}

			HandleCommand(Trace::Net::EMessage(Message.Type), Payload, Message.Size);
		}

		// A live Start command can arrive while the main thread is stopping the capture.
		g_TraceRecorder.Stop();
		DropClient();
	}

	u16 PortFromParams()
	{
		if (const char* Param = strstr(Core.Params, "-trace_port="))
		{
			const int Port = atoi(Param + strlen("-trace_port="));
			if (Port > 0 && Port < 65536)
			{
				return u16(Port);
			}
		}
		return Trace::Net::DefaultPort;
	}
}

void CTraceServer::ListenFromCommandLine()
{
	if (strstr(Core.Params, "-trace_no_server") != nullptr)
	{
		return;
	}

	string64 Host = "127.0.0.1";
	if (const char* Param = strstr(Core.Params, "-trace_listen="))
	{
		sscanf(Param + strlen("-trace_listen="), "%63[^ ]", Host);
	}
	Listen(Host, PortFromParams());
}

bool CTraceServer::Listen(const char* Host, u16 Port)
{
	if (g_Server.Running.load())
	{
		return true;
	}

	if (!g_Server.Listener.Listen(Host, Port))
	{
		// Another engine process may own the port: profiling still works through files.
		Msg("~ Trace: cannot listen on %s:%u, live viewing is off", Host, u32(Port));
		return false;
	}

	g_Server.Running.store(true, std::memory_order_release);
	g_Server.Thread = std::thread(ServerLoop);
	Msg("* Trace: xrInsights can connect to %s:%u", Host, u32(Port));
	return true;
}

void CTraceServer::Shutdown()
{
	if (!g_Server.Running.exchange(false))
	{
		return;
	}

	if (g_Server.Thread.joinable())
	{
		g_Server.Thread.join();
	}
	g_Server.Listener.Close();
}

bool CTraceServer::IsStreaming() const
{
	return g_Server.Streaming.load(std::memory_order_relaxed);
}

void CTraceServer::OnCaptureStarted(const Trace::Header& Header)
{
	xrCriticalSectionGuard Guard(g_Server.SendLock);
	if (SendLocked(Trace::Net::EMessage::Header, &Header, sizeof(Header)))
	{
		g_Server.Streaming.store(true, std::memory_order_relaxed);
	}
}

void CTraceServer::OnChunk(const Trace::ChunkHeader& Chunk, const u8* Data)
{
	if (!IsStreaming())
	{
		return;
	}

	xrCriticalSectionGuard Guard(g_Server.SendLock);
	if (g_Server.Streaming.load(std::memory_order_relaxed))
	{
		SendLocked(Trace::Net::EMessage::Chunk, &Chunk, sizeof(Chunk), Data, Chunk.Size);
	}
}

void CTraceServer::OnCaptureStopped(const char* FileName)
{
	{
		xrCriticalSectionGuard Guard(g_Server.SendLock);
		if (g_Server.Streaming.exchange(false))
		{
			SendLocked(Trace::Net::EMessage::End, FileName, u32(strlen(FileName)));
		}
	}
	SendStatus();
}
#endif
