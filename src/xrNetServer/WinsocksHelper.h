#pragma once
class WinsocksHelper
{
public:
	static unsigned long GetIpAddress(const char* hostName);

	// The network library shares its port with other processes, which then steal packets from each other.
	// Returns false only when the port is certainly taken.
	static bool IsUdpPortFree(u16 Port);
};
