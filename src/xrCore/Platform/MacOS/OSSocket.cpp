#include "stdafx.h"

#include "../OSSocket.h"

#include <arpa/inet.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <unistd.h>

namespace
{
#ifdef MSG_NOSIGNAL
	constexpr int SendFlags = MSG_NOSIGNAL;
#else
	constexpr int SendFlags = 0;
#endif

	// A write to a closed peer must fail, not raise SIGPIPE.
	void ConfigureSocket(int Socket)
	{
#ifdef SO_NOSIGPIPE
		int On = 1;
		setsockopt(Socket, SOL_SOCKET, SO_NOSIGPIPE, &On, sizeof(On));
#endif
		int NoDelay = 1;
		setsockopt(Socket, IPPROTO_TCP, TCP_NODELAY, &NoDelay, sizeof(NoDelay));
	}

	bool Resolve(const char* Host, u16 Port, bool Passive, sockaddr_in& Address)
	{
		addrinfo Hints = {};
		Hints.ai_family = AF_INET;
		Hints.ai_socktype = SOCK_STREAM;
		Hints.ai_flags = Passive ? AI_PASSIVE : 0;
		string16 Service;
		xr_sprintf(Service, "%u", u32(Port));

		addrinfo* Result = nullptr;
		if (getaddrinfo(Host, Service, &Hints, &Result) != 0 || Result == nullptr)
		{
			return false;
		}
		memcpy(&Address, Result->ai_addr, sizeof(Address));
		freeaddrinfo(Result);
		return true;
	}
}

xrSocket::~xrSocket()
{
	Close();
}

xrSocket::xrSocket(xrSocket&& Other) noexcept : Handle(Other.Handle)
{
	Other.Handle = InvalidHandle;
}

xrSocket& xrSocket::operator=(xrSocket&& Other) noexcept
{
	if (this != &Other)
	{
		Close();
		Handle = Other.Handle;
		Other.Handle = InvalidHandle;
	}
	return *this;
}

bool xrSocket::Listen(const char* Host, u16 Port)
{
	Close();
	sockaddr_in Address = {};
	if (!Resolve(Host != nullptr && Host[0] != '\0' ? Host : nullptr, Port, true, Address))
	{
		return false;
	}

	const int Socket = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
	if (Socket < 0)
	{
		return false;
	}

	int Reuse = 1;
	setsockopt(Socket, SOL_SOCKET, SO_REUSEADDR, &Reuse, sizeof(Reuse));
	if (bind(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address)) != 0 || listen(Socket, 1) != 0)
	{
		close(Socket);
		return false;
	}

	Handle = Socket;
	return true;
}

bool xrSocket::Accept(xrSocket& Client)
{
	const int Socket = accept(int(Handle), nullptr, nullptr);
	if (Socket < 0)
	{
		return false;
	}

	ConfigureSocket(Socket);
	Client.Close();
	Client.Handle = Socket;
	return true;
}

bool xrSocket::Connect(const char* Host, u16 Port)
{
	Close();
	sockaddr_in Address = {};
	if (!Resolve(Host, Port, false, Address))
	{
		return false;
	}

	const int Socket = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
	if (Socket < 0)
	{
		return false;
	}

	if (connect(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address)) != 0)
	{
		close(Socket);
		return false;
	}

	ConfigureSocket(Socket);
	Handle = Socket;
	return true;
}

bool xrSocket::SendAll(const void* Data, size_t Size)
{
	const char* Cursor = static_cast<const char*>(Data);
	while (Size != 0)
	{
		const ssize_t Sent = send(int(Handle), Cursor, Size, SendFlags);
		if (Sent <= 0)
		{
			return false;
		}
		Cursor += Sent;
		Size -= size_t(Sent);
	}
	return true;
}

bool xrSocket::ReceiveAll(void* Data, size_t Size)
{
	char* Cursor = static_cast<char*>(Data);
	while (Size != 0)
	{
		const ssize_t Received = recv(int(Handle), Cursor, Size, 0);
		if (Received <= 0)
		{
			return false;
		}
		Cursor += Received;
		Size -= size_t(Received);
	}
	return true;
}

bool xrSocket::WaitReadable(u32 TimeoutMs)
{
	pollfd Poll = {};
	Poll.fd = int(Handle);
	Poll.events = POLLIN;
	return poll(&Poll, 1, int(TimeoutMs)) > 0;
}

void xrSocket::Close()
{
	if (Handle != InvalidHandle)
	{
		close(int(Handle));
		Handle = InvalidHandle;
	}
}
