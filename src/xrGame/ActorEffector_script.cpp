#include "StdAfx.h"
#include "pch_script.h"
#include "ai_space.h"
#include "../xrScripts/script_engine.h"
#include "ActorEffector.h"
#include "Level.h"
#include "../xrEngine/ObjectAnimator.h"

void CAnimatorCamEffectorScriptCB::StartScript(const char* File)
{
	if (!Cyclic() && Level().StartCamera.Begin(File, GetType(), m_bAbsolutePositioning,
		*m_objectAnimator, CompensateTime, TimelineStart))
	{
		fLifeTime = m_objectAnimator->GetLength();
		return;
	}
	Start(File);
}

void CAnimatorCamEffectorScriptCB::ProcessIfInvalid(SCamEffectorInfo& info)
{
	if(m_bAbsolutePositioning)
	{
		const Fmatrix& m			= m_objectAnimator->XFORM();
		info.d						= m.k;
		info.n						= m.j;
		info.p						= m.c;
		if(m_fov>0.0f)
			info.fFov				= m_fov;
	}
}

bool CAnimatorCamEffectorScriptCB::Valid()
{
	if (CompensateTime)
	{
		// Use the same pause-aware clock as ALife, including time lost to stalls.
		const float Elapsed = float(Device.dwTimeGlobal - TimelineStart) * 0.001f;
		m_objectAnimator->Seek(Elapsed);
		fLifeTime = m_objectAnimator->GetLength() - Elapsed;
	}
	bool res = inherited::Valid();
	if(!res && cb_name.size() )
	{
		luabind::functor<const char*> Callback;
		const shared_str Name = cb_name;
		cb_name = "";
		if (ai().script_engine().functor<const char*>(*Name, Callback))
		{
			Callback();
		}
		else
		{
			Msg("! Missing camera callback: %s", *Name);
		}
	}
	return res;
}
