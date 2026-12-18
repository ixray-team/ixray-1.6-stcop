#pragma once

// Blocking TCP socket over WinSock or BSD sockets. Owns its handle; move-only.
class XRCORE_API xrSocket
{
public:
	xrSocket() = default;
	~xrSocket();

	xrSocket(xrSocket&& Other) noexcept;
	xrSocket& operator=(xrSocket&& Other) noexcept;
	xrSocket(const xrSocket&) = delete;
	xrSocket& operator=(const xrSocket&) = delete;

	// Host is a numeric IPv4 address or a name; null or "0.0.0.0" listens on every interface.
	bool Listen(const char* Host, u16 Port);
	bool Accept(xrSocket& Client);
	bool Connect(const char* Host, u16 Port);

	// Sends every byte or fails.
	bool SendAll(const void* Data, size_t Size);
	// Receives exactly Size bytes; false when the peer closed or on error.
	bool ReceiveAll(void* Data, size_t Size);
	// True when a read (or an accept on a listening socket) will not block. TimeoutMs 0 polls.
	bool WaitReadable(u32 TimeoutMs);

	void Close();

	bool IsValid() const
	{
		return Handle != InvalidHandle;
	}

private:
	static constexpr intptr_t InvalidHandle = -1;
	intptr_t Handle = InvalidHandle;
};
