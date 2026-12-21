// xrGameSpy.cpp : Defines the entry point for the DLL application.
//

#include "stdafx.h"
#include "xrGameSpy.h"
BOOL APIENTRY DllMain( HANDLE hModule, 
                       DWORD  ul_reason_for_call, 
                       LPVOID lpReserved
					 )
{
	switch (ul_reason_for_call)
	{
	case DLL_PROCESS_ATTACH:
	case DLL_THREAD_ATTACH:
	case DLL_THREAD_DETACH:
	case DLL_PROCESS_DETACH:
		break;
	}
    return true;
}

void	FillSecretKey(char* SecretKey)
{
	SecretKey[0] = 'L';
	SecretKey[1] = 'T';
	SecretKey[2] = 'U';
	SecretKey[3] = '2';
	SecretKey[4] = 'z';
	SecretKey[5] = '2';
	SecretKey[6] = '\0';
}

const char* GetGameVersion	()
{
	return GAME_VERSION;
}

XRGAMESPY_API const char* xrGS_GetGameVersion	()
{
	return GetGameVersion();
}
