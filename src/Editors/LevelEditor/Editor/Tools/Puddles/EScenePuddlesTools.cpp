#include "stdafx.h"
#include "EScenePuddlesTools.h"

EScenePuddlesTool::EScenePuddlesTool() :
	ESceneCustomOTool(OBJCLASS_PUDDLES)
{
	Clear();
}

EScenePuddlesTool::~EScenePuddlesTool()
{
}

void EScenePuddlesTool::Clear(bool bSpecific)
{
	inherited::Clear(bSpecific);

	lcontrol_last_idx	= 0;
	lcontrols.clear		();
}

void EScenePuddlesTool::BeforeRender()
{
	
}

void EScenePuddlesTool::AfterRender()
{
}

void EScenePuddlesTool::OnRender(int priority, bool strictB2F)
{
	for (ObjectIt it=m_Objects.begin(); it!=m_Objects.end(); it++)
    	(*it)->Render(priority,strictB2F);
}

void EScenePuddlesTool::OnControlAppendClick(ButtonValue* sender, bool& bDataModified, bool& bSafe)
{
	ExecCommand(COMMAND_UPDATE_PROPERTIES);
	bDataModified = true;
}

void EScenePuddlesTool::OnControlRenameRemoveClick(ButtonValue* V, bool& bDataModified, bool& bSafe)
{
}

void EScenePuddlesTool::FillProp(const char* pref, PropItemVec& items)
{
	inherited::FillProp(pref, items);
}

bool EScenePuddlesTool::Export(const char* Path)
{
	if (m_Objects.empty())
	{
		return true;
	}

	CMemoryWriter Writer;
	for (const CCustomObject* Object : m_Objects)
	{
		const Fvector& Position = Object->FPosition;
		const Fvector& Rotation = Object->FRotation;
		const Fvector& Scale = Object->FScale;
		Writer.w_string(std::format("[{}]", Object->FName.c_str()).c_str());
		Writer.w_string(std::format("position = {:.3f}, {:.3f}, {:.3f}", Position.x, Position.y, Position.z).c_str());
		Writer.w_string(std::format("rotation = {:.3f}, {:.3f}, {:.3f}", Rotation.x, Rotation.y, Rotation.z).c_str());
		Writer.w_string(std::format("max_height = {:.3f}", Scale.y / 2.f).c_str());
		Writer.w_string(std::format("size_xz = {:.3f}, {:.3f}", Scale.x / 2.f, Scale.z / 2.f).c_str());
	}

	const xr_string FileName = xr_string(Path) + "level.puddles";
	if (FS.exist(FileName.c_str()))
	{
		EFS.MarkFile(FileName.c_str(), true);
	}

	return Writer.save_to(FileName.c_str());
}

bool EScenePuddlesTool::Validate(bool full_test)
{
	return true;
}

void EScenePuddlesTool::CreateControls()
{
	inherited::CreateDefaultControls(estDefault);
}
 
void EScenePuddlesTool::RemoveControls()
{
	inherited::RemoveControls();
}


CCustomObject* EScenePuddlesTool::CreateObject(LPVOID data, const char* name)
{
	CCustomObject* O = new CPuddle(data, name);
	O->FParentTools = this;
	return O;
}

void EScenePuddlesTool::OnDrawUI()
{
	xr_string result;
	bool ok = false;
	if (UITextForm::GetResult(ok,result))
	{
		if (ok)
		{
		}
	}

	UITextForm::Update();
}