#include "stdafx.h"
#include "WinsocksHelper.h"

#include <cerrno>
#include <netdb.h>
#include <arpa/inet.h>
#include <netinet/in.h>
#include <sys/socket.h>
#include <unistd.h>

unsigned long WinsocksHelper::GetIpAddress(const char* hostName)
{
	if (!hostName || hostName[0] == '\0')
	{
		return 0;
	}

	addrinfo hints = {};
	hints.ai_family = AF_INET; // IPv4 only
	hints.ai_socktype = SOCK_STREAM;

	addrinfo* res = nullptr;
	const int err = getaddrinfo(hostName, nullptr, &hints, &res);
	if (err != 0 || res == nullptr)
	{
		Msg("[WinsocksHelper] getaddrinfo failed: %s", gai_strerror(err));
		return 0;
	}

	unsigned long ip = 0;
	if (res->ai_family == AF_INET)
	{
		const sockaddr_in* addr = reinterpret_cast<const sockaddr_in*>(res->ai_addr);
		ip = ntohl(addr->sin_addr.s_addr); // Host byte order
	}

	freeaddrinfo(res);
	return ip;
}

bool WinsocksHelper::IsUdpPortFree(u16 Port)
{
	// One IPv6 socket covers IPv4 as well. IPv4 alone is used when the system has no IPv6.
	bool IsV6 = true;
	int Socket = socket(AF_INET6, SOCK_DGRAM, 0);
	if (Socket < 0)
	{
		IsV6 = false;
		Socket = socket(AF_INET, SOCK_DGRAM, 0);
	}
	if (Socket < 0)
	{
		return true;
	}

	// SO_REUSEADDR stays off, so the bind fails if anyone holds the port.
	int Result = 0;
	if (IsV6)
	{
		int V6Only = 0;
		setsockopt(Socket, IPPROTO_IPV6, IPV6_V6ONLY, &V6Only, sizeof(V6Only));

		sockaddr_in6 Address = {};
		Address.sin6_family = AF_INET6;
		Address.sin6_port = htons(Port);
		Result = bind(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address));
	}
	else
	{
		sockaddr_in Address = {};
		Address.sin_family = AF_INET;
		Address.sin_port = htons(Port);
		Result = bind(Socket, reinterpret_cast<const sockaddr*>(&Address), sizeof(Address));
	}

	const bool IsFree = Result == 0 || errno != EADDRINUSE;
	close(Socket);
	return IsFree;
}
