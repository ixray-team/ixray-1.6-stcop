#include "stdafx.h"
#include "../OSSocket.h"

#include <winsock2.h>
#include <ws2tcpip.h>

namespace
{
	bool StartWinsock()
	{
		static const bool Started = []()
		{
			WSADATA Data = {};
			return WSAStartup(MAKEWORD(2, 2), &Data) == 0;
		}();
		return Started;
	}

	SOCKET Native(intptr_t Handle)
	{
		return SOCKET(Handle);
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
	if (!StartWinsock() || !Resolve(Host != nullptr && Host[0] != '\0' ? Host : nullptr, Port, true, Address))
	{
		return false;
	}

	const SOCKET Socket = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
	if (Socket == INVALID_SOCKET)
	{
		return false;
	}

	// Refuse a second process on the same port instead of sharing it.
	BOOL Exclusive = TRUE;
	setsockopt(Socket, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, reinterpret_cast<const char*>(&Exclusive), sizeof(Exclusive));
	if (bind(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address)) != 0 || listen(Socket, 1) != 0)
	{
		closesocket(Socket);
		return false;
	}

	Handle = intptr_t(Socket);
	return true;
}

bool xrSocket::Accept(xrSocket& Client)
{
	const SOCKET Socket = accept(Native(Handle), nullptr, nullptr);
	if (Socket == INVALID_SOCKET)
	{
		return false;
	}

	BOOL NoDelay = TRUE;
	setsockopt(Socket, IPPROTO_TCP, TCP_NODELAY, reinterpret_cast<const char*>(&NoDelay), sizeof(NoDelay));
	Client.Close();
	Client.Handle = intptr_t(Socket);
	return true;
}

bool xrSocket::Connect(const char* Host, u16 Port)
{
	Close();
	sockaddr_in Address = {};
	if (!StartWinsock() || !Resolve(Host, Port, false, Address))
	{
		return false;
	}

	const SOCKET Socket = socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
	if (Socket == INVALID_SOCKET)
	{
		return false;
	}

	if (connect(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address)) != 0)
	{
		closesocket(Socket);
		return false;
	}

	BOOL NoDelay = TRUE;
	setsockopt(Socket, IPPROTO_TCP, TCP_NODELAY, reinterpret_cast<const char*>(&NoDelay), sizeof(NoDelay));
	Handle = intptr_t(Socket);
	return true;
}

bool xrSocket::SendAll(const void* Data, size_t Size)
{
	const char* Cursor = static_cast<const char*>(Data);
	while (Size != 0)
	{
		const int Sent = send(Native(Handle), Cursor, int(std::min<size_t>(Size, 1 << 20)), 0);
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
		const int Received = recv(Native(Handle), Cursor, int(std::min<size_t>(Size, 1 << 20)), 0);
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
	WSAPOLLFD Poll = {};
	Poll.fd = Native(Handle);
	Poll.events = POLLRDNORM;
	return WSAPoll(&Poll, 1, int(TimeoutMs)) > 0;
}

void xrSocket::Close()
{
	if (Handle != InvalidHandle)
	{
		closesocket(Native(Handle));
		Handle = InvalidHandle;
	}
}
