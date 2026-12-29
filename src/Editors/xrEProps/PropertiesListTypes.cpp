#include "stdafx.h"
#include "GameTypeModes.h"

#include "../Public/PropertiesListTypes.h"
//------------------------------------------------------------------------------
            
xr_string	ShortcutValue::GetDrawText		(TOnDrawTextEvent )
{
	xr_string 	txt;// = ToStr(MxShortCutToText(value->hotkey)).c_str();
	if (value->key == 0)
	{
		txt.append("none");
		return txt;
	}
	if (value->ext.test(xr_shortcut::flCtrl))
	{
		txt.append("Ctrl+");
	}
	if(value->ext.test(xr_shortcut::flShift))
	{
		txt.append("Shift+");
	}
	if (value->ext.test(xr_shortcut::flAlt))
	{
		txt.append("Alt+");
	}

	txt += SDL_GetScancodeName((SDL_Scancode)value->key);

	return 			txt;
}

xr_string GameTypeValue::GetDrawText(TOnDrawTextEvent)
{
	xr_string Result;
	for (const auto& Mode : GameTypeEditor::Modes)
	{
		if (GetValue().MatchType(Mode.Id))
		{
			if (!Result.empty())
			{
				Result += " ";
			}
			Result += Mode.Name;
		}
	}
	return Result;
}
