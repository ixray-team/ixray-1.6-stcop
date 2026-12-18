#include "../../../xrCore/xrCore.h"
#include "../xrLC/xrLC_Light.h"
#include "../xrLC/DetailLight/global_calculation_data.h"
#include "../Common/cl_log.h"
 
void xrLight_Details();
 
#include "../UI/CompilersUI.h"
extern CompilersMode gCompilerMode;

void StartupDO(const xr_vector<xr_string>& Levels)
{
	for (const xr_string& Name : Levels)
	{
		const xr_string Title = Name + " - Detail Compiler";
		SDL_SetWindowTitle(g_AppInfo.Window, Title.c_str());
		FS.get_path("$level$")->_set(Name.c_str());

		Phase("Loading level...");
		gl_data.xrLoad(gCompilerMode.SkipTHM);

		Phase("Lighting nodes...");
		xrLight_Details();

		gl_data.slots_data.Free();
	}
}
