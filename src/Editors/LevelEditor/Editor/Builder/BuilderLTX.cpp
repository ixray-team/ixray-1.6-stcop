#include "stdafx.h"


bool SceneBuilder::ParseLTX(CInifile* pIni, ObjectList& lst, const char* prefix)
{
    return true;
}


bool SceneBuilder::BuildLTX()
{
	bool bResult	= true;
	int objcount 	= Scene->ObjCount();
	if( objcount <= 0 ) return true;

	xr_string ltx_filename	= MakeLevelPath("level.ltx");

    if (FS.exist(ltx_filename.c_str()))
    	EFS.MarkFile(ltx_filename.c_str(),true);

	// -- defaults --           
    IWriter* F		= FS.w_open(ltx_filename.c_str());

    if (F)
    {
    	string256	buff;
    	F->w_string("[map_usage]");
        sprintf(buff,"ver=%s",Scene->m_LevelOp.m_map_version.c_str());
    	F->w_string(buff);
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDDeathmatch))
        	F->w_string("deathmatch");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDTeamDeathmatch))
        	F->w_string("teamdeathmatch");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDArtefactHunt))
        	F->w_string("artefacthunt");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDCaptureTheArtefact))
        	F->w_string("capturetheartefact");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDDominationZone))
        	F->w_string("dominationzone");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDCapturePoints))
        	F->w_string("capturepoints");
        if(Scene->m_LevelOp.m_mapUsage.MatchType(eGameIDFreeMP))
        	F->w_string("freemp");

//----
        F->w_string( ";");

		if (Scene->m_LevelOp.GenerateLevelMap)
		{
			Fbox Bounds;
			Fbox GroupBounds;
			Scene->GetBox(Bounds, OBJCLASS_SCENEOBJECT);
			if (Scene->GetBox(GroupBounds, OBJCLASS_GROUP))
			{
				Bounds.merge(GroupBounds);
			}

			for (CCustomObject* Object : Scene->ListObj(OBJCLASS_SHAPE))
			{
				CEditShape* Shape = smart_cast<CEditShape*>(Object);
				R_ASSERT(Shape);
				if (Shape->m_shape_type == eShapeLevelBound)
				{
					Shape->GetBox(Bounds);
					break;
				}
			}

			F->w_string("[level_map]");
			xr_sprintf(buff, "bound_rect = %f,%f,%f,%f", Bounds.min.x, Bounds.min.z, Bounds.max.x, Bounds.max.z);
			F->w_string(buff);
			xr_sprintf(buff, "texture = map\\map_%s", Scene->m_LevelOp.m_FNLevelPath.c_str());
			F->w_string(buff);
			F->w_string(";");
		}

		if (Scene->m_LevelOp.m_BOPText.size())
		{
			F->w_string(Scene->m_LevelOp.m_BOPText.c_str());
		}

//---- 
        ObjectIt _F = Scene->FirstObj(OBJCLASS_SECTOR);
        ObjectIt _E = Scene->LastObj(OBJCLASS_SECTOR);

        F->w_string		(";");
        F->w_string		("[sub_level_map]");
        for(;_F!=_E;++_F)
        {
            CSector* _S		= (CSector*)(*_F);
            sprintf			(buff,"%d = %d", _S->m_sector_num, _S->m_map_idx);
            F->w_string		(buff);
        }

        FS.w_close	(F);
    }else{
    	bResult 	= false;
    }

	return bResult;
}
