#include "stdafx.h"


#include "SoundRender_CoreA.h"

XRSOUND_API xr_token*		snd_devices_token	= nullptr;
XRSOUND_API u32				snd_device_id		= u32(-1);
void CSound_manager_interface::_create(int stage)
{
	if(stage==0)
	{
		SoundRenderA	= new CSoundRender_CoreA();
		SoundRender		= SoundRenderA;
		Sound			= SoundRender;

		const bool SilentAutotest = Core.ParamsData.test(ECoreParams::autotest) && !strstr(Core.Params, "-autotest_sound");
		if (strstr(Core.Params, "-nosound") || SilentAutotest)
		{
			SoundRender->bPresent = false;
			return;
		}else
			SoundRender->bPresent = true;

	}

	if(!SoundRender->bPresent) return;
	Sound->_initialize	(stage);
}

void CSound_manager_interface::_destroy	()
{
	Sound->_clear		();
    xr_delete			(SoundRender);
    Sound				= 0;
}
