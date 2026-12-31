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
	light*					rain_light = nullptr;
	xr_atomic_u32 Revision = 0;
	light_Package			package;
public:
	void					add_light			(light*		L	);

	void					Load				(IReader*	fs	);
	// Sun and rain lights for the editors, which have no level light chunk
	void					LoadEditor			();
	void					LoadHemi			();
	void					Unload				();

	light*					Create				();
	void					Update				();

	CLight_DB				();
	~CLight_DB				();
};
