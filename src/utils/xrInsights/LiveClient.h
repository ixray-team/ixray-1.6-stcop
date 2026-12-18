#pragma once

#include "Kernel/Trace/TraceFormat.h"
#include "Platform/OSSocket.h"

#include <thread>

namespace Insights
{
	// Connection to a running engine. A background thread receives messages; the UI thread drains them.
	class LiveClient
	{
	public:
		enum class EState
		{
			Disconnected,
			Connecting,
			Connected,
			Failed
		};

		struct Message
		{
			Trace::Net::EMessage Type;
			xr_vector<u8> Payload;
		};

		LiveClient() = default;
		~LiveClient();

		LiveClient(const LiveClient&) = delete;
		LiveClient& operator=(const LiveClient&) = delete;

		void Connect(const char* Host, u16 Port);
		void Disconnect();

		EState GetState() const
		{
			return EState(State.load(std::memory_order_acquire));
		}

		// Engine status from the last Status message.
		u32 RemoteChannels() const
		{
			return Channels.load(std::memory_order_relaxed);
		}

		void SendStart(u32 RequestedChannels);
		void SendStop();

		// Moves every received message into Out, in arrival order.
		void Drain(xr_vector<Message>& Out);

	private:
		xrSocket Socket;
		std::thread Receiver;
		xr_atomic_u32 State = u32(EState::Disconnected);
		xr_atomic_u32 Channels = 0;
		xr_atomic_bool StopRequested = false;
		xr_string Host;
		u16 Port = 0;

		xrCriticalSection QueueLock;
		xr_vector<Message> Queue;
		xrCriticalSection SendLock;

		void ReceiveLoop();
		void Send(Trace::Net::EMessage Type, const void* Payload, u32 Size);
	};
}
