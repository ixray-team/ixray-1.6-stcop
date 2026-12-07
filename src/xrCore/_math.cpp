#include "stdafx.h"

#ifdef IXR_WINDOWS
#include <process.h>
#include <winver.h>
#include <VersionHelpers.h>

// mmsystem.h
#define MMNOSOUND
#define MMNOMIDI
#define MMNOAUX
#define MMNOMIXER
#define MMNOJOY
#include <mmsystem.h>
#endif

// Initialized on startup
XRCORE_API	Fmatrix			Fidentity;
XRCORE_API	Dmatrix			Didentity;
XRCORE_API	CRandom			Random;
XRCORE_API float pvUVAdjustment[0x2000];
namespace CPU 
{
	XRCORE_API u64				clk_per_second	;
	XRCORE_API u64				clk_overhead	;
	XRCORE_API float			clk_to_seconds	;
	XRCORE_API float			clk_to_milisec	;
	XRCORE_API float			clk_to_microsec	;
	XRCORE_API u64				qpc_freq		= 0	;
	XRCORE_API u64				qpc_overhead	= 0	;
	XRCORE_API u32				qpc_counter		= 0	;
	
	XRCORE_API const processor_info& ID()
	{
		static processor_info SingletonID;
		return SingletonID;
	}

	XRCORE_API u64				QPC	()
    {
		u64 _dest =  SDL_GetPerformanceCounter();
		qpc_counter	++	;
		return	_dest	;
	}

	XRCORE_API size_t GetTickCount()
	{
		return SDL_GetTicks();
	}

	void Detect	()
	{
		// Detect QPC
		qpc_freq = SDL_GetPerformanceFrequency();
	}
};

bool g_initialize_cpu_called = false;

#ifdef IXR_WINDOWS
using SetThreadDescriptionDesc = HRESULT(WINAPI*)(HANDLE, PCWSTR);
static SetThreadDescriptionDesc SetThreadDescriptionProc;

bool IsRunningInWine()
{
	const char* WineVersion = std::getenv("WINELOADER");
	const char* WinePrefix = std::getenv("WINEPREFIX");
	return WineVersion != nullptr || WinePrefix != nullptr;
}

bool IsRunningInProton()
{
	if (!IsRunningInWine())
	{
		return false;
	}

	const char* SteamGameId = std::getenv("SteamGameId");
	const char* SteamAppId = std::getenv("SteamAppId");
	const char* SteamRuntime = std::getenv("STEAM_RUNTIME");

	return SteamGameId != nullptr || SteamAppId != nullptr || SteamRuntime != nullptr;
}
#endif

//------------------------------------------------------------------------------------
void _initialize_cpu	(void) 
{
	Msg
	(
		"* Detected CPU: %s [%s], F%d/M%d/S%d",
		CPU::ID().modelName, CPU::ID().vendor,
		CPU::ID().family,CPU::ID().model,CPU::ID().stepping
    );
#ifdef IXR_WINDOWS

	if (IsRunningInProton())
	{
		Msg("Running under Proton (Steam Play)!");
	}
	else if (IsRunningInWine())
	{
		Msg("Running under standard Wine!");
	}

	string256 features;
	xr_strcpy(features, sizeof(features), "RDTSC");

    if (CPU::ID().hasFeature(CPUFeature::MMX))			
		xr_strcat(features, ", MMX");

    if (CPU::ID().hasFeature (CPUFeature::AMD_3DNowExt))	
		xr_strcat(features, ", 3DNow!");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE))	
		xr_strcat(features, ", SSE");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE2))	
		xr_strcat(features, ", SSE2");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE3))	
		xr_strcat(features, ", SSE3");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE41))	
		xr_strcat(features, ", SSE 4.1");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE42))	
		xr_strcat(features, ", SSE 4.2");
	
    if (CPU::ID().hasFeature (CPUFeature::SSE4a))	
		xr_strcat(features, ", SSE 4.a");
	
    if (CPU::ID().hasFeature (CPUFeature::HT))	
		xr_strcat(features, ", HT");

	Msg("* CPU features: %s" , features );
#endif
	Msg("* CPU cores/threads: %d/%d\n" , CPU::ID().n_cores , CPU::ID().n_threads );

	Fidentity.identity		();	// Identity matrix
	Didentity.identity		();	// Identity matrix
	pvInitializeStatics();	// Lookup table for compressed normals
	// as X-Ray 1.0006 (FPU init in xrCore/_math.cpp): the global generator gets a new seed on every start; unseeded it
	// started from the same state each time (single player never seeds it), the same "random" choices every new game
	::Random.seed(s32(CPU::GetCLK() & 0x7fffffff));
	_initialize_cpu_thread	();

	g_initialize_cpu_called = true;

}

// per-thread initialization
#define _MM_DENORMALS_ZERO_MASK 0x0040
#define _MM_DENORMALS_ZERO_ON 0x0040
#define _MM_FLUSH_ZERO_MASK 0x8000
#define _MM_FLUSH_ZERO_ON 0x8000

#ifndef IXR_ARM64
#	define _MM_SET_FLUSH_ZERO_MODE(mode) _mm_setcsr((_mm_getcsr() & ~_MM_FLUSH_ZERO_MASK) | (mode))
#	define _MM_SET_DENORMALS_ZERO_MODE(mode) _mm_setcsr((_mm_getcsr() & ~_MM_DENORMALS_ZERO_MASK) | (mode))
#endif

static	bool	_denormals_are_zero_supported	= true;
extern void __cdecl _terminate		();
void debug_on_thread_spawn	();

void _initialize_cpu_thread()
{
	debug_on_thread_spawn();

	if (CPU::ID().hasFeature(CPUFeature::SSE2))
	{
		_MM_SET_FLUSH_ZERO_MODE(_MM_FLUSH_ZERO_ON);
#ifdef IXR_WINDOWS
		if (_denormals_are_zero_supported)
		{
			__try
			{
				_MM_SET_DENORMALS_ZERO_MODE(_MM_DENORMALS_ZERO_ON);
			}
			__except (EXCEPTION_EXECUTE_HANDLER)
			{
				_denormals_are_zero_supported = false;
			}
		}
#endif
	}
}

// threading API 
void thread_name(const char* name)
{
    Platform::SetThreadName(name);
}

struct	THREAD_STARTUP
{
	thread_t*	entry	;
	char*		name	;
	void*		args	;
};

void	__cdecl thread_entry	(void*	_params )	{
	// initialize
	THREAD_STARTUP*		startup	= (THREAD_STARTUP*)_params	;
	thread_name			(startup->name);
	thread_t*			entry	= startup->entry;
	void*				arglist	= startup->args;

	free(startup->name);
	xr_delete(startup);

	_initialize_cpu_thread		();

	// call
	entry				(arglist);
}
#ifndef IXR_WINDOWS
void* pthread_entry(void* params)
{
	thread_entry(params);
	return nullptr;
}
#endif

ThreadID thread_spawn	(thread_t*	entry, const char*	name, unsigned	stack, void* arglist )
{
	THREAD_STARTUP*		startup	= new THREAD_STARTUP	();
	startup->entry		= entry;
	startup->name		= xr_strdup((char*)name);
	startup->args		= arglist;

#ifdef IXR_WINDOWS
	return (ThreadID)_beginthread		(thread_entry,stack,startup);
#else
	pthread_t handle;
	pthread_attr_t attr;
	pthread_attr_init(&attr);
    
	if (stack > 0)
	{
		pthread_attr_setstacksize(&attr, stack);
	}

	pthread_create(&handle, &attr, pthread_entry, startup);
	pthread_attr_destroy(&attr);

	return (ThreadID)handle;
#endif
}

void spline1	( float t, Fvector *p, Fvector *ret )
{
	float     t2  = t * t;
	float     t3  = t2 * t;
	float     m[4];

	ret->x=0.0f;
	ret->y=0.0f;
	ret->z=0.0f;
	m[0] = ( 0.5f * ( (-1.0f * t3) + ( 2.0f * t2) + (-1.0f * t) ) );
	m[1] = ( 0.5f * ( ( 3.0f * t3) + (-5.0f * t2) + ( 0.0f * t) + 2.0f ) );
	m[2] = ( 0.5f * ( (-3.0f * t3) + ( 4.0f * t2) + ( 1.0f * t) ) );
	m[3] = ( 0.5f * ( ( 1.0f * t3) + (-1.0f * t2) + ( 0.0f * t) ) );

	for( int i=0; i<4; i++ )
	{
		ret->x += p[i].x * m[i];
		ret->y += p[i].y * m[i];
		ret->z += p[i].z * m[i];
	}
}

void spline2( float t, Fvector *p, Fvector *ret )
{
	float	s= 1.0f - t;
	float   t2 = t * t;
	float   t3 = t2 * t;
	float   m[4];

	m[0] = s*s*s;
	m[1] = 3.0f*t3 - 6.0f*t2 + 4.0f;
	m[2] = -3.0f*t3 + 3.0f*t2 + 3.0f*t +1;
	m[3] = t3;

	ret->x = (p[0].x*m[0]+p[1].x*m[1]+p[2].x*m[2]+p[3].x*m[3])/6.0f;
	ret->y = (p[0].y*m[0]+p[1].y*m[1]+p[2].y*m[2]+p[3].y*m[3])/6.0f;
	ret->z = (p[0].z*m[0]+p[1].z*m[1]+p[2].z*m[2]+p[3].z*m[3])/6.0f;
}

#define beta1 1.0f
#define beta2 0.8f

void spline3( float t, Fvector *p, Fvector *ret )
{
	float	s= 1.0f - t;
	float   t2 = t * t;
	float   t3 = t2 * t;
	float	b12=beta1*beta2;
	float	b13=b12*beta1;
	float	delta=2.0f-b13+4.0f*b12+4.0f*beta1+beta2+2.0f;
	float	d=1.0f/delta;
	float	b0=2.0f*b13*d*s*s*s;
	float	b3=2.0f*t3*d;
	float	b1=d*(2*b13*t*(t2-3*t+3)+2*b12*(t3-3*t2+2)+2*beta1*(t3-3*t+2)+beta2*(2*t3-3*t2+1));
	float	b2=d*(2*b12*t2*(-t+3)+2*beta1*t*(-t2+3)+beta2*t2*(-2*t+3)+2*(-t3+1));

	ret->x = p[0].x*b0+p[1].x*b1+p[2].x*b2+p[3].x*b3;
	ret->y = p[0].y*b0+p[1].y*b1+p[2].y*b2+p[3].y*b3;
	ret->z = p[0].z*b0+p[1].z*b1+p[2].z*b2+p[3].z*b3;
}
