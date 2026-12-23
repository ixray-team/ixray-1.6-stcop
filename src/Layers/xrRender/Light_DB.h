#pragma once

#include "light.h"
#include "Light_Package.h"

class	CLight_DB
{
private:
	xr_vector<ref_light>	v_static;
	xr_vector<ref_light>	v_hemi;
public:
	ref_light				sun_original;
	ref_light				sun_adapted;
	light*					rain_light;
	light_Package			package;
public:
	void					add_light			(light*		L	);

	void					Load				(IReader*	fs	);
#if RENDER != R_R1
	void					LoadHemi			();
#endif
	void					Unload				();

	light*					Create				();
	void					Update				();
	static void GetSunPoses(Fvector& OriginalDirection, Fvector& OriginalPosition, Fvector& AdaptedDirection, Fvector& AdaptedPosition);

	CLight_DB				();
	~CLight_DB				();
};
