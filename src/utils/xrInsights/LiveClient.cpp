#include "xrCore.h"
#include "LiveClient.h"

namespace Insights
{
	namespace
	{
		// Larger than any chunk the engine sends (64 KB blocks); anything bigger is a broken stream.
		constexpr u32 MaxMessageSize = 16u << 20;
	}

	LiveClient::~LiveClient()
	{
		Disconnect();
	}

	void LiveClient::Connect(const char* TargetHost, u16 TargetPort)
	{
		Disconnect();
		Host = TargetHost;
		Port = TargetPort;
		StopRequested.store(false);
		State.store(u32(EState::Connecting), std::memory_order_release);
		Receiver = std::thread([this]() { ReceiveLoop(); });
	}

	void LiveClient::Disconnect()
	{
		StopRequested.store(true);
		if (Receiver.joinable())
		{
			Receiver.join();
		}

		{
			xrCriticalSectionGuard Guard(SendLock);
			Socket.Close();
		}
		Channels.store(0);
		if (GetState() != EState::Failed)
		{
			State.store(u32(EState::Disconnected), std::memory_order_release);
		}
	}

	void LiveClient::Send(Trace::Net::EMessage Type, const void* Payload, u32 Size)
	{
		if (GetState() != EState::Connected)
		{
			return;
		}

		xrCriticalSectionGuard Guard(SendLock);
		const Trace::Net::MessageHeader Header = { u32(Type), Size };
		if (!Socket.SendAll(&Header, sizeof(Header)) || (Size != 0 && !Socket.SendAll(Payload, Size)))
		{
			StopRequested.store(true);
		}
	}

	void LiveClient::SendStart(u32 RequestedChannels)
	{
		Send(Trace::Net::EMessage::Start, &RequestedChannels, sizeof(RequestedChannels));
	}

	void LiveClient::SendStop()
	{
		Send(Trace::Net::EMessage::Stop, nullptr, 0);
	}

	void LiveClient::Drain(xr_vector<Message>& Out)
	{
		xrCriticalSectionGuard Guard(QueueLock);
		for (Message& Item : Queue)
		{
			Out.push_back(std::move(Item));
		}
		Queue.clear();
	}

	void LiveClient::ReceiveLoop()
	{
		{
			xrSocket Connection;
			if (!Connection.Connect(Host.c_str(), Port))
			{
				State.store(u32(EState::Failed), std::memory_order_release);
				return;
			}

			xrCriticalSectionGuard Guard(SendLock);
			Socket = std::move(Connection);
		}
		State.store(u32(EState::Connected), std::memory_order_release);

		while (!StopRequested.load())
		{
			if (!Socket.WaitReadable(100))
			{
				continue;
			}

			Trace::Net::MessageHeader Header = {};
			Message Item;
			if (!Socket.ReceiveAll(&Header, sizeof(Header)) || Header.Size > MaxMessageSize)
			{
				break;
			}
			Item.Type = Trace::Net::EMessage(Header.Type);
			Item.Payload.resize(Header.Size);
			if (Header.Size != 0 && !Socket.ReceiveAll(Item.Payload.data(), Header.Size))
			{
				break;
			}

			if (Item.Type == Trace::Net::EMessage::Status && Item.Payload.size() >= sizeof(u32))
			{
				u32 Value = 0;
				memcpy(&Value, Item.Payload.data(), sizeof(Value));
				Channels.store(Value, std::memory_order_relaxed);
			}

			xrCriticalSectionGuard Guard(QueueLock);
			Queue.push_back(std::move(Item));
		}

		// The engine went away or the stream broke: a live capture ends with what arrived.
		{
			xrCriticalSectionGuard Guard(QueueLock);
			Queue.push_back({ Trace::Net::EMessage::End, {} });
		}
		State.store(u32(StopRequested.load() ? EState::Disconnected : EState::Failed), std::memory_order_release);
	}
}
