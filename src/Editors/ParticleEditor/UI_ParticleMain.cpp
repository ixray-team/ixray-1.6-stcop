//---------------------------------------------------------------------------
#include "stdafx.h"
       

#include "../../xrEngine/ParticleAnimCurveInterface.h"
#include "UI_ParticleMain.h"
#include "UI_ParticleTools.h"     
#include "../xrEngine/xr_input.h"

//---------------------------------------------------------------------------
CParticleMain*	PUI=(CParticleMain*)UI;
//---------------------------------------------------------------------------

CParticleMain::CParticleMain()  
{
    EPrefs			= new CCustomPreferences();
}
//---------------------------------------------------------------------------

CParticleMain::~CParticleMain()
{
    xr_delete		(EPrefs);
}
//---------------------------------------------------------------------------

CCommandVar CParticleTool::CommandEditPreviewProps(CCommandVar p1, CCommandVar p2)
{
    return true;
}

CCommandVar CParticleTool::CommandSaveXR(CCommandVar p1, CCommandVar p2)
{
	const xr_string Path = p1.IsString() ? xr_string(p1) : xr_string();
	return Save(true, Path.empty() ? nullptr : Path.c_str());
}

CCommandVar CParticleTool::CommandLoadXR(CCommandVar p1, CCommandVar p2)
{
	xr_string Path;
	if (p1.IsString())
	{
		Path = xr_string(p1);
	}
	else if (!EFS.GetOpenName("$game_data$", Path, false, nullptr, 0))
	{
		return false;
	}
	if (!FS.TryLoad(Path.c_str()))
	{
		return false;
	}
	ResetCurrent();
	m_ItemProps->ClearProperties();
	RImplementation.PSLibrary.OnDestroy();
	const bool Loaded = RImplementation.PSLibrary.Load(Path.c_str());
	PS::CPACLibraryWrapper::GetInstance().SetPACLibrary(&RImplementation.PSLibrary);
	UpdateProperties(true);
	return Loaded;
}

CCommandVar CParticleTool::CommandSave(CCommandVar p1, CCommandVar p2)
{
	return Save(false);
}
CCommandVar CParticleTool::CommandSaveBackup(CCommandVar p1, CCommandVar p2)
{
	return ExecCommand(COMMAND_SAVE);
}
CCommandVar CParticleTool::CommandReload(CCommandVar p1, CCommandVar p2)
{
    if (!IfModified()) 	return false;
    Reload				();
    return true;
}
CCommandVar CParticleTool::CommandValidate(CCommandVar p1, CCommandVar p2)
{
	return Validate(true);
}
CCommandVar CParticleTool::CommandClear(CCommandVar p1, CCommandVar p2)
{
    UI->CurrentView().m_Camera.Reset();
    ResetPreviewObject();
    return true;
}
CCommandVar CParticleTool::CommandPlayCurrent(CCommandVar p1, CCommandVar p2)
{
    PlayCurrent();
    return true;
}
CCommandVar CParticleTool::CommandStopCurrent(CCommandVar p1, CCommandVar p2)
{
    StopCurrent(p1);
    return true;
}

CCommandVar CommandJumpToItem(CCommandVar p1, CCommandVar p2)
{
	return PTools->CommandJumpToItem();
}

void CParticleMain::RegisterCommands()
{
	inherited::RegisterCommands();
    // tools
	REGISTER_CMD_CE	(COMMAND_SAVE,            	"File\\Save",			PTools,CParticleTool::CommandSave, true);
	REGISTER_CMD_C	(COMMAND_SAVE_BACKUP,       PTools,CParticleTool::CommandSaveBackup);
	REGISTER_CMD_CE	(COMMAND_LOAD,            	"File\\Reload",			PTools,CParticleTool::CommandReload, true);
	REGISTER_CMD_C	(COMMAND_VALIDATE,          PTools,CParticleTool::CommandValidate);
	REGISTER_CMD_CE	(COMMAND_CLEAR,             "File\\Clear",			PTools,CParticleTool::CommandClear, true);
	REGISTER_CMD_CE	(COMMAND_PLAY_CURRENT,      "Particles\\Play",		PTools,CParticleTool::CommandPlayCurrent, true);
    REGISTER_SUB_CMD_CE (COMMAND_STOP_CURRENT,	"Particles",			PTools,CParticleTool::CommandStopCurrent, true);
    	APPEND_SUB_CMD	("Stop Immediate",		0,0);
    	APPEND_SUB_CMD	("Stop Deffered", 		1,0);
    REGISTER_SUB_CMD_END;
	REGISTER_CMD_S	(COMMAND_JUMP_TO_ITEM,     CommandJumpToItem);
	REGISTER_CMD_C	(COMMAND_SAVE_XR,     		PTools, CParticleTool::CommandSaveXR);
	REGISTER_CMD_C	(COMMAND_LOAD_XR,     		PTools, CParticleTool::CommandLoadXR);
	REGISTER_CMD_C	(COMMAND_COMPACT_PARTICLES,	PTools, CParticleTool::Compact);
	REGISTER_CMD_CE	(COMMAND_CREATE_GROUP_FROM_SELECTED,"Particles\\CreateGroupFromEffect",	PTools, CParticleTool::CreateGroupFromSelected, true);
}

void CParticleMain::OnDrawUI()
{
    inherited::OnDrawUI();
    PTools->OnDrawUI();
}

char* CParticleMain::GetCaption()
{
	return (char*)"particles";
}

bool  CParticleMain::ApplyShortCut(DWORD Key, TShiftState Shift)
{
    return inherited::ApplyShortCut(Key,Shift);
}
//---------------------------------------------------------------------------

bool  CParticleMain::ApplyGlobalShortCut(DWORD Key, TShiftState Shift)
{
    return inherited::ApplyGlobalShortCut(Key,Shift);
}
//---------------------------------------------------------------------------

void CParticleMain::RealUpdateScene()
{
	inherited::RealUpdateScene	();
}
//---------------------------------------------------------------------------


//---------------------------------------------------------------------------
// Common
//---------------------------------------------------------------------------
void CParticleMain::ResetStatus()
{
	/*VERIFY(m_bReady);
    if (fraBottomBar->paStatus->Caption!=""){
	    fraBottomBar->paStatus->Caption=""; fraBottomBar->paStatus->Repaint();
    }*/
}
void CParticleMain::SetStatus(const char* s, bool bOutLog)
{
	/*VERIFY(m_bReady);
    if (fraBottomBar->paStatus->Caption!=s){
	    fraBottomBar->paStatus->Caption=s; fraBottomBar->paStatus->Repaint();
    	if (bOutLog&&s&&s[0]) ELog.Msg(mtInformation,s);
    }*/
}
void CParticleMain::ProgressDraw()
{
    inherited::ProgressDraw();
/*	fraBottomBar->RedrawBar();*/
}

//---------------------------------------------------------------------------
void CParticleMain::RealQuit()
{
    inherited::Quit();
}
//---------------------------------------------------------------------------
