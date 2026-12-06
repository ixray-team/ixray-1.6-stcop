////////////////////////////////////////////////////////////////////////////
//	Module 		: script_effector.cpp
//	Created 	: 06.02.2004
//  Modified 	: 06.02.2004
//	Author		: Dmitriy Iassenev
//	Description : XRay Script effector class
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "script_effector.h"
#include "Actor.h"
#include "ActorEffector.h"

CScriptEffector::~CScriptEffector	()
{
	Msg								("CScriptEffector::~CScriptEffector() called");
}

bool CScriptEffector::Process		(SPPInfo	&pp)
{
	return							(!!process(&pp));
}

bool CScriptEffector::process		(SPPInfo *pp)
{
	return							(!!inherited::Process(*pp));
}

void CScriptEffector::Add			()
{
	// A script may call effector:start() before the actor exists (e.g. while
	// scripts load during CGamePersistent construction). Test g_actor, not
	// Actor(): in single player Actor() asserts on a missing actor in Debug.
	if (g_actor)
	{
		Actor()->Cameras().AddPPEffector(this);
	}
}

void CScriptEffector::Remove		()
{
	if (g_actor)
	{
		Actor()->Cameras().RemovePPEffector(m_tEffectorType);
	}
}
