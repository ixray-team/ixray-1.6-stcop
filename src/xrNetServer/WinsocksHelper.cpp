#include "stdafx.h"
#include "WinsocksHelper.h"

#define _WINSOCK_DEPRECATED_NO_WARNINGS

#pragma warning(push)
#pragma warning(disable:4995)

#include <winsock2.h>
#include <ws2tcpip.h>

#pragma warning(pop)

unsigned long WinsocksHelper::GetIpAddress(const char* hostName)
{
    // Initialize Winsock
    WSADATA wsaData;
    int iResult = WSAStartup(MAKEWORD(2, 2), &wsaData);
    if (iResult != 0)
    {
        Msg("[WinsocksHelper] WSAStartup failed: %d\n", iResult);
        WSACleanup();
        return 0;
    }

    hostent* remoteHost = gethostbyname(hostName);
    if (remoteHost != nullptr && remoteHost->h_length > 0 &&
        remoteHost->h_addrtype == AF_INET // Supports only IPv4 (AF_INET)
        )
    {
        in_addr addr;
        addr.s_addr = *(u_long*)remoteHost->h_addr_list[0];
        u_long ip = htonl(addr.S_un.S_addr);

        WSACleanup();
        return ip;
    }

    WSACleanup();
    return 0;
}

bool WinsocksHelper::IsUdpPortFree(u16 Port)
{
	WSADATA Data;
	if (WSAStartup(MAKEWORD(2, 2), &Data) != 0)
	{
		return true;
	}

	// One IPv6 socket covers IPv4 as well. IPv4 alone is used when the system has no IPv6.
	bool IsV6 = true;
	SOCKET Socket = socket(AF_INET6, SOCK_DGRAM, IPPROTO_UDP);
	if (Socket == INVALID_SOCKET)
	{
		IsV6 = false;
		Socket = socket(AF_INET, SOCK_DGRAM, IPPROTO_UDP);
	}

	bool IsFree = true;
	if (Socket != INVALID_SOCKET)
	{
		// Without the exclusive flag Windows lets the bind through if the other socket shares its port.
		int Exclusive = 1;
		setsockopt(Socket, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, reinterpret_cast<const char*>(&Exclusive), sizeof(Exclusive));

		int Result = 0;
		if (IsV6)
		{
			int V6Only = 0;
			setsockopt(Socket, IPPROTO_IPV6, IPV6_V6ONLY, reinterpret_cast<const char*>(&V6Only), sizeof(V6Only));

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

		if (Result == SOCKET_ERROR)
		{
			const int Error = WSAGetLastError();
			IsFree = Error != WSAEADDRINUSE && Error != WSAEACCES;
		}
		closesocket(Socket);
	}

	WSACleanup();
	return IsFree;
}
