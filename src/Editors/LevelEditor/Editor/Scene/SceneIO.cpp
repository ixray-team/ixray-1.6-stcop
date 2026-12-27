#include "stdafx.h"
#include <fstream>

// file: SceneChunks.h
#define CURRENT_FILE_VERSION    	0x00000005

#define CURRENT_LEVELOP_VERSION 	0x0000000C
//0x00000008

#define CURRENT_LEVELOP_BP_VERSION 	0x00000009
#define CURRENT_ENV_VERSION	 		0x00000007

#define CHUNK_VERSION       	0x9df3
#define CHUNK_OBJECT_CLASS  	0x7703
#define CHUNK_OBJECT_LIST		0x7708
#define CHUNK_CAMERA        	0x7709
#define CHUNK_SNAPOBJECTS   	0x7710
#define CHUNK_LEVELOP       	0x7711
#define CHUNK_OBJECT_COUNT  	0x7712
#define CHUNK_LEVEL_TAG			0x7777

#define CHUNK_TOOLS_GUID		0x7000
#define CHUNK_TOOLS_DATA		0x8000

// level options
#define CHUNK_LO_VERSION		0x7801
#define CHUNK_LO_NAMES 			0x7802
#define CHUNK_LO_BOP		 	0x7803
#define CHUNK_LO_PREFIX 		0x7804
#define CHUNK_LO_BP_VERSION		0x7849
#define CHUNK_BUILD_PARAMS		0x7850
#define CHUNK_LIGHT_QUALITY		0x7851
#define CHUNK_MAP_USAGE			0x7852
#define CHUNK_LO_MAP_VER	 	0x7853
#define CHUNK_LO_GENERATE_LEVEL_MAP 0x7854

// Level Options

void st_LevelOptions::SaveLTX( CInifile& ini )
{
	const char* section 	= "level_options";
	ini.w_u32		(section, "version", CURRENT_LEVELOP_VERSION);

	ini.w_string	(section, "level_path", m_FNLevelPath.c_str());
	ini.w_string	(section, "level_prefix", m_LevelPrefix.c_str());
	xr_string s		= "\"";
	s 				+= m_BOPText.c_str();
	s				+= "\"";
	ini.w_string	(section, "bop", s.c_str());
	ini.w_string	(section, "map_version", m_map_version.c_str());
	ini.w_bool(section, "generate_level_map", GenerateLevelMap);

	ini.w_u32		(section, "version_bp", CURRENT_LEVELOP_BP_VERSION);

	m_BuildParams.SaveLTX	(ini);

	ini.w_u8		(section, "light_hemi_quality", m_LightHemiQuality );
	ini.w_u8		(section, "light_sun_quality", m_LightSunQuality );

	m_mapUsage.SaveLTX(ini,section);
}

void st_LevelOptions::Save( IWriter& F )
{
	F.open_chunk( CHUNK_LO_VERSION );
	F.w_u32		( CURRENT_LEVELOP_VERSION );
	F.close_chunk();

	F.open_chunk( CHUNK_LO_NAMES );
	F.w_stringZ	( m_FNLevelPath.size()?m_FNLevelPath.c_str():"" );
	F.close_chunk();

	F.open_chunk( CHUNK_LO_PREFIX );
	F.w_stringZ	( m_LevelPrefix.size()?m_LevelPrefix.c_str():"");
	F.close_chunk();

	F.open_chunk( CHUNK_LO_BOP );
	F.w_stringZ	( m_BOPText.size()?m_BOPText.c_str():"" );
	F.close_chunk();

	F.open_chunk( CHUNK_LO_MAP_VER );
	F.w_stringZ	( m_map_version.size()?m_map_version.c_str():"1.0" );
	F.close_chunk();

	F.open_chunk( CHUNK_LO_BP_VERSION );
	F.w_u32		( CURRENT_LEVELOP_BP_VERSION );
	F.close_chunk();

	F.open_chunk( CHUNK_BUILD_PARAMS );
	F.w			( &m_BuildParams, sizeof(m_BuildParams) );
	F.close_chunk();

	F.open_chunk( CHUNK_LIGHT_QUALITY );
	F.w_u8		( m_LightHemiQuality );
	F.w_u8		( m_LightSunQuality );
	F.close_chunk();

	F.open_chunk( CHUNK_MAP_USAGE );
	F.w_u16		( m_mapUsage.m_GameType.get() );
	F.close_chunk();

	F.open_chunk(CHUNK_LO_GENERATE_LEVEL_MAP);
	F.w_u8(GenerateLevelMap ? 1 : 0);
	F.close_chunk();
}

void st_LevelOptions::ReadLTX(CInifile& ini)
{
	const char* section 	= "level_options";

	u32 vers_op 		= ini.r_u32(section, "version");
	if( vers_op < 0x00000008 )
	{
		ELog.DlgMsg( mtError, "Skipping bad version of level options." );
		return;
	}

	m_FNLevelPath		= ini.r_string 		(section, "level_path");
	m_LevelPrefix		= ini.r_string 		(section, "level_prefix");
	m_BOPText			= ini.r_string_wb	(section, "bop");

	if(vers_op > 0x0000000B)
		m_map_version		= ini.r_string		(section, "map_version");

	GenerateLevelMap = READ_IF_EXISTS(&ini, r_bool, section, "generate_level_map", DefaultGenerateLevelMap());

	m_BuildParams.LoadLTX(ini);

	m_LightHemiQuality 				= ini.r_u8(section, "light_hemi_quality" );
	m_LightSunQuality 				= ini.r_u8(section, "light_sun_quality" );

	m_mapUsage.SetDefaults			();
	if(vers_op > 0x0000000A)
	{
	 m_mapUsage.LoadLTX				(ini,section,false);
	}else
	{

	m_mapUsage.m_GameType.set		(eGameIDDeathmatch ,	ini.r_s32(section, "usage_deathmatch"));
	m_mapUsage.m_GameType.set		(eGameIDTeamDeathmatch, ini.r_s32(section, "usage_teamdeathmatch"));
	m_mapUsage.m_GameType.set		(eGameIDArtefactHunt,	ini.r_s32(section, "usage_artefacthunt"));


	if(vers_op > 0x00000008)
	{
		m_mapUsage.m_GameType.set	(eGameIDCaptureTheArtefact,	ini.r_s32(section, "usage_captretheartefact"));

		m_mapUsage.m_GameType.set	(eGameIDCapturePoints,	ini.r_s32(section, "usage_team_domination_zone"));
		if(vers_op==0x00000009)
			m_mapUsage.m_GameType.set(eGameIDDominationZone,		ini.r_s32(section, "domination_zone"));
		else
			m_mapUsage.m_GameType.set(eGameIDDominationZone,		ini.r_s32(section, "usage_domination_zone"));
	 }
	}
}

void st_LevelOptions::Read(IReader& F)
{
	R_ASSERT(F.find_chunk(CHUNK_LO_VERSION));
	DWORD vers = F.r_u32( );
	if( vers < 0x00000008 )
	{
		ELog.DlgMsg( mtError, "Skipping bad version of level options." );
		return;
	}

	R_ASSERT(F.find_chunk(CHUNK_LO_NAMES));
	F.r_stringZ 	(m_FNLevelPath);

	if (F.find_chunk(CHUNK_LO_PREFIX)) F.r_stringZ 	(m_LevelPrefix);

	R_ASSERT(F.find_chunk(CHUNK_LO_BOP));
	F.r_stringZ 	(m_BOPText); 

	if (F.find_chunk(CHUNK_LO_MAP_VER))
		F.r_stringZ	(m_map_version);

	vers = 0;
	if (F.find_chunk(CHUNK_LO_BP_VERSION))
		vers = F.r_u32( );

	if (CURRENT_LEVELOP_BP_VERSION==vers){
		if (F.find_chunk(CHUNK_BUILD_PARAMS)) 	
			F.r(&m_BuildParams, sizeof(m_BuildParams));
	}else{
		ELog.DlgMsg	(mtError, "Skipping bad version of build params.");
		m_BuildParams.Init();
	}

	if (F.find_chunk(CHUNK_LIGHT_QUALITY))
	{
		m_LightHemiQuality 	= F.r_u8();
		m_LightSunQuality 	= F.r_u8();
	}

	if (F.find_chunk(CHUNK_MAP_USAGE))
	{
		if(vers > 0x00000008)
		{
		  m_mapUsage.m_GameType.assign	(F.r_u16());
		}else
		{
			m_mapUsage.m_GameType.zero					();
			m_mapUsage.m_GameType.set					(eGameIDDeathmatch ,	F.r_s32());
			m_mapUsage.m_GameType.set					(eGameIDTeamDeathmatch, F.r_s32());
			m_mapUsage.m_GameType.set					(eGameIDArtefactHunt,	F.r_s32());
		}
	}

	GenerateLevelMap = F.find_chunk(CHUNK_LO_GENERATE_LEVEL_MAP) == sizeof(u8) ? F.r_u8() != 0 : DefaultGenerateLevelMap();
}


// Scene

bool EScene::LoadLevelPartLTX(ESceneToolBase* M, const char* mn)
{
	string_path map_name;
	strcpy(map_name, mn);
	
	//if(!M->can_use_inifile())
	//	return LoadLevelPartStream(M, map_name);

	int fnidx=0;
	
	while(  FS.TryLoad(map_name))
	{
		IReader* R		= FS.r_open	(map_name);
		VERIFY			(R);
		char 			ch;
		R->r			(&ch,sizeof(ch));
		bool b_is_inifile = (ch=='[');
		FS.r_close		(R);

		if(!b_is_inifile)
			return LoadLevelPartStream(M, map_name);

		M->m_EditFlags.set(ESceneToolBase::flReadonly,false);

		CInifile			ini(map_name);

		// check level part GUID
		xrGUID				guid;
		guid.LoadLTX		(ini, "guid", "guid");

		if (guid!=m_GUID)
		{
			ELog.DlgMsg		(mtWarning,"Part GUID doesn't match with level GUID: '%s\\%s.part'.\nUnexpected behavior possible.",EFS.ExtractFileName(map_name).c_str(),M->ClassName());
		}
		// read data
		M->LoadLTX			(ini);

		++fnidx;
		sprintf(map_name, "%s%d", mn, fnidx);
	}

	return 					true;
}

bool EScene::LoadLevelPart(ESceneToolBase* M, const char* map_name)
{
	if(M->can_use_inifile())
		return LoadLevelPartLTX(M, map_name);
	return LoadLevelPartStream(M, map_name);
	
}

bool EScene::LoadLevelPartStream(ESceneToolBase* M, const char* map_name)
{
	if (FS.TryLoad(map_name))
	{
		// check locking
		M->m_EditFlags.set(ESceneToolBase::flReadonly, false);

		IReader* R = FS.r_open(map_name);
		VERIFY(R);
		// check level part GUID
		R_ASSERT(R->find_chunk(CHUNK_TOOLS_GUID));
		xrGUID			guid;
		R->r(&guid, sizeof(guid));

		if (guid != m_GUID)
		{
			ELog.DlgMsg(mtWarning, "Part GUID doesn't match with level GUID: '%s\\%s.part'.\nUnexpected behavior possible.", EFS.ExtractFileName(map_name).c_str(), M->ClassName());
		}
		// read data
		IReader* chunk = R->open_chunk(CHUNK_TOOLS_DATA + M->FClassID);
		if (chunk != NULL)
		{
			M->LoadStream(*chunk);
			chunk->close();
		}
		else
		{
			ELog.DlgMsg(mtError, "Skipping corrupted version of level part: '%s\\%s.part'", EFS.ExtractFileName(map_name).c_str(), M->ClassName());
			FS.r_close(R);
			return 			false;
		}
		//success
		FS.r_close(R);
		return 				true;
	}
	return 					true;
}

bool EScene::LoadLevelPart(const char* map_name, ObjClassID cls)
{
	xr_string pn	= LevelPartName(map_name,cls);
	if (LoadLevelPart(GetTool(cls),pn.c_str()))
		return 		true;
	else
		return 			false;
}

bool EScene::UnloadLevelPart(ESceneToolBase* M)
{
	M->Clear		();
	return 			true;
}

bool EScene::UnloadLevelPart(const char* map_name, ObjClassID cls)
{
	xr_string pn	= LevelPartName(map_name,cls);
	if (UnloadLevelPart(GetTool(cls)))
		return 		true;
	else
		return			false;
}

xr_string EScene::LevelPartPath(const char* full_name)
{
	return 			EFS.ExtractFilePath(full_name)+EFS.ExtractFileName(full_name)+"\\";
}

xr_string EScene::LevelPartName(const char* map_name, ObjClassID cls)
{
	xr_string path = LevelPartPath(map_name);
	xr_string class_name = GetTool(cls)->ClassName();

	if (cls == OBJCLASS_AIMAP)
	{
		xr_string ixray_name = path + "ai_map_ixray.part";
		if (FS.TryLoad(ixray_name))
		{
			Msg("* [AI MAP] Load: %s", ixray_name.c_str());
			return ixray_name;
		}
		else
		{
			Msg("~ [AI MAP] Load Legacy AI-MAP");
		}
	}

	return path + class_name + ".part";
}


void EScene::SaveLTX(const char* map_name, bool bForUndo, bool bForceSaveAll)
{
	VERIFY			(map_name);
	R_ASSERT		(!bForUndo);

	CTimer 			T;
	T.Start			();
	xr_string 		full_name;
	full_name		= map_name;
	
	xr_string 		part_prefix;

	bool bSaveMain	= true;
	
	if (!bForUndo)
	{
		if (bSaveMain)
		{
			EFS.MarkFile	(full_name.c_str(),true);
		}
		part_prefix		= LevelPartPath(full_name.c_str());
	}

	
	CInifile ini(full_name.c_str(),false,false,true);

	if (bSaveMain)
	{
		ini.w_u32			("version","value",CURRENT_FILE_VERSION);

		m_LevelOp.SaveLTX	(ini);

		m_GUID.SaveLTX		(ini,"guid","guid");

		ini.w_string		("level_tag","owner",m_OwnerName.c_str());
		ini.w_u32			("level_tag","create_time",m_CreateTime);

		ini.w_fvector3		("camera","hpb",UI->Views[0].m_Camera.GetHPB());
		ini.w_fvector3		("camera","pos",UI->Views[0].m_Camera.GetPosition());

		for(ObjectIt SO=m_ESO_SnapObjects.begin(); SO!=m_ESO_SnapObjects.end(); ++SO)
		{
			ini.w_string	("snap_objects",(*SO)->GetName(),NULL);
		}
	}

	m_SaveCache.clear		();

	SceneToolsMapPairIt _I = m_SceneTools.begin();
	SceneToolsMapPairIt _E = m_SceneTools.end();

	for (; _I!=_E; ++_I)
	{
		if (		(_I->first!=OBJCLASS_DUMMY) && 
					_I->second && 
					_I->second->IsEnabled() && 
					_I->second->IsEditable()
			)
		{
			if (bForUndo)
			{
				if (_I->second->IsNeedSave())
					_I->second->SaveStream	(m_SaveCache);
			}else
			{
				// !ForUndo
				xr_string class_name = _I->second->ClassName();

				xr_string part_name;
				if (class_name == "ai_map")
				{
					part_name = part_prefix + "ai_map_ixray.part";
					Msg("* [AI MAP] Save: %s", part_name.c_str());
				}
				else
				{
					part_name = part_prefix + class_name + ".part";
					Msg("* [SCENE] Save: %s", part_name.c_str());
				}


					if(_I->second->can_use_inifile())
					{
						EFS.MarkFile			(part_name.c_str(),true);
						SaveToolLTX				(_I->second->FClassID, part_name.c_str());
					}  //can_use_ini_file
					else
					{
						_I->second->SaveStream	(m_SaveCache);

						EFS.MarkFile			(part_name.c_str(),true);

						IWriter* FF				= FS.w_open	(part_name.c_str());
						R_ASSERT			(FF);
						FF->open_chunk		(CHUNK_TOOLS_GUID);
						FF->w				(&m_GUID,sizeof(m_GUID));
						FF->close_chunk		();

						FF->open_chunk		(CHUNK_TOOLS_DATA+_I->first);
						FF->w				(m_SaveCache.pointer(),m_SaveCache.size());
						FF->close_chunk		();

						FS.w_close			(FF);

					}//  ! can_use_ini_file
			}
			m_SaveCache.clear	();
		}
	}
		
	if (!bForUndo)
	{
		m_RTFlags.set	(flRT_Unsaved,false);
		Msg				("Saving time: %3.2f sec",T.GetElapsed_sec());
	}
}

void EScene::SaveToolLTX(ObjClassID clsid, const char* fn)
{
	ESceneToolBase* tool 	= GetTool(clsid);
	int fc = tool->SaveFileCount();
	if(fc==1)
	{
	  CInifile ini_part		(fn, false, false, false);
	  tool->SaveLTX			(ini_part, 0);
	  m_GUID.SaveLTX			(ini_part,"guid","guid");
	  ini_part.save_as		();
	}else
	{
		for(int i=0; i<fc; ++i)
		{
			
			string_path 			filename;
			if(i)
				sprintf				(filename, "%s%d", fn, i);
			else
				strcpy				(filename, fn);

			CInifile ini_part		(filename, false, false, false);
			tool->SaveLTX			(ini_part, i);
			m_GUID.SaveLTX			(ini_part,"guid","guid");
			ini_part.save_as		();
		}
	}
}

bool EScene::LoadToolLTX(ObjClassID clsid, const char* fn)
{
	ESceneToolBase* tool 	= GetTool(clsid);
	tool->Clear				(true);
	bool res 				= LoadLevelPartLTX(tool, fn);
	return 					res;
}

void EScene::Save(const char* map_name, bool bUndo, bool bForceSaveAll)
{
	R_ASSERT		(bUndo);
	VERIFY			(map_name);

	CTimer 			T;
	T.Start			();
	xr_string 		full_name;
	full_name		= map_name;
	
	xr_string 		part_prefix;

	bool bSaveMain	= true;
	
	IWriter* F			= 0;

	if (bSaveMain)
	{
		F				= FS.w_open(full_name.c_str()); R_ASSERT(F);
		
		F->open_chunk	(CHUNK_VERSION);
		F->w_u32		(CURRENT_FILE_VERSION);
		F->close_chunk	();

		F->open_chunk	(CHUNK_LEVELOP);
		m_LevelOp.Save	(*F);
		F->close_chunk	();

		F->open_chunk	(CHUNK_TOOLS_GUID);
		F->w			(&m_GUID,sizeof(m_GUID));
		F->close_chunk	();

		F->open_chunk	(CHUNK_LEVEL_TAG);
		F->w_stringZ	(m_OwnerName);
		F->w			(&m_CreateTime,sizeof(m_CreateTime));
		F->close_chunk	();
	
		F->open_chunk	(CHUNK_CAMERA);
		F->w_fvector3	(UI->CurrentView().m_Camera.GetHPB());
		F->w_fvector3	(UI->CurrentView().m_Camera.GetPosition());
		F->close_chunk	();

		F->open_chunk		(CHUNK_SNAPOBJECTS);
		F->w_u32			(m_ESO_SnapObjects.size());

		for(ObjectIt _F=m_ESO_SnapObjects.begin();_F!=m_ESO_SnapObjects.end();++_F)
			F->w_stringZ	((*_F)->GetName());

		F->close_chunk		();
	}

	m_SaveCache.clear		();

	for (auto& [ToolID, ToolPtr] : m_SceneTools)
	{
		if ((ToolID != OBJCLASS_DUMMY) && ToolPtr && ToolPtr->IsEnabled() && ToolPtr->IsEditable() && (ToolPtr->IsChanged() || bForceSaveAll))
		{
			if (ToolPtr->IsEnabled() && ToolPtr->IsEditable())
			{
				if (ToolPtr->IsNeedSave())
				{
					ToolPtr->SaveStream(m_SaveCache);
					F->open_chunk(CHUNK_TOOLS_DATA + ToolID);
					F->w(m_SaveCache.pointer(), m_SaveCache.size());
					F->close_chunk();
				}
			}
			m_SaveCache.clear();
		}
	}
		
	// save data
	if (bSaveMain)		FS.w_close(F);
}


void EScene::SaveObjectLTX(CCustomObject* O, const char* sect_name, CInifile& ini)
{
	ini.w_u32	(sect_name,"clsid",O->FClassID);
	O->SaveLTX	(ini, sect_name);
}

void EScene::SaveObjectStream( CCustomObject* O, IWriter& F )
{
	F.open_chunk	(CHUNK_OBJECT_CLASS);
	F.w_u32			(O->FClassID);
	F.close_chunk	();
	F.open_chunk	(CHUNK_OBJECT_BODY);
	O->SaveStream	(F);
	F.close_chunk	();
}


void EScene::SaveObjectsLTX(ObjectList& lst, const char* sect_name_parent, const char* sect_name_prefix, CInifile& ini)
{
	u32 i 				= 0;
	string256			buff;
	for(ObjectIt _F = lst.begin(); _F!=lst.end(); ++_F, ++i)
	{
		sprintf				(buff,"%s_%s_%d",sect_name_parent,sect_name_prefix,i);
		SaveObjectLTX		(*_F,buff,ini);
	}
	sprintf					(buff,"%s_count",sect_name_prefix);
	ini.w_u32				(sect_name_parent, buff, lst.size());
}

void EScene::SaveObjectsStream( ObjectList& lst, u32 chunk_id, IWriter& F )
{
	F.open_chunk			(chunk_id);
	int count 				= 0;
	for(ObjectIt _F = lst.begin();_F!=lst.end();++_F)
	{
		F.open_chunk		(count);
		++count;
		SaveObjectStream	(*_F,F);
		F.close_chunk		();
	}
	F.close_chunk			();
}

bool EScene::ReadObjectStream(IReader& F, CCustomObject*& O)
{
	ObjClassID clsid		=OBJCLASS_DUMMY;
	R_ASSERT				(F.find_chunk(CHUNK_OBJECT_CLASS));
	clsid 					= ObjClassID(F.r_u32());
	O 						= GetOTool(clsid)->CreateObject(0,0);

	IReader* S 				= F.open_chunk(CHUNK_OBJECT_BODY);
	R_ASSERT				(S);
	bool bRes 				= O->LoadStream(*S);
	S->close				();

	if (!bRes)
		xr_delete			(O);

	return bRes;
}

bool EScene::ReadObjectLTX(CInifile& ini, const char* sect_name, CCustomObject*& O)
{
	if (!ini.section_exist(sect_name))
		return false;

	ObjClassID clsid		= OBJCLASS_DUMMY;
	clsid 					= ObjClassID(ini.r_u32(sect_name,"clsid"));
	O 						= GetOTool(clsid)->CreateObject(0,0);

	bool bRes 				= O->LoadLTX(ini, sect_name);

	if (!bRes)
		xr_delete			(O);

	return bRes;
}

bool EScene::ReadObjectsLTX(CInifile& ini,  const char* sect_name_parent, const char* sect_name_prefix, TAppendObject on_append, SPBItem* pb)
{
	string128			buff;
	R_ASSERT			(on_append);
	sprintf				(buff, "%s_count", sect_name_prefix);
	u32 count			= ini.r_u32(sect_name_parent, buff);
	bool bRes 			= true;

	for(u32 i=0; i<count; ++i)
	{
		sprintf				(buff, "%s_%s_%d", sect_name_parent, sect_name_prefix, i);
		CCustomObject* obj	= NULL;

		if (ReadObjectLTX(ini, buff, obj))
		{
			const char* obj_name = obj->GetName();
			CCustomObject* existing = FindObjectByName(obj_name, obj->FClassID);
			if (existing)
			{

				/*if(g_frmConflictLoadObject->m_result!=2 && g_frmConflictLoadObject->m_result!=4 && g_frmConflictLoadObject->m_result!=6)
				{
					g_frmConflictLoadObject->m_existing_object 	= existing;
					g_frmConflictLoadObject->m_new_object 		= obj;
					g_frmConflictLoadObject->Prepare			();
					g_frmConflictLoadObject->ShowModal			();
				}*/
				/*     switch(g_frmConflictLoadObject->m_result)
					 {
						 case 1: //Overwrite
						 case 2: //Overwrite All
						 {
							bool res = RemoveObject		(existing, true, true);
							 if(!res)
								 Msg("! RemoveObject [%s] failed", existing->GetName());
							  else
								 xr_delete(existing);
						 }break;
						 case 3: //Insert new
						 case 4: //Insert new All
						 {
							 string256 				buf;
							 GenObjectName			(obj->FClassID, buf, obj->GetName());
							 obj->SetName(buf);
						 }break;
						 case 0: //Cancel
						 case 5: //Skip
						 case 6: //Skip All
						 {
							 xr_delete(obj);
						 }break;
					 } //switch
				 } //if exist*/
				string256 				buf;
				GenObjectName(obj->FClassID, buf, obj->GetName());
				obj->SetName(buf);
			}
			if (obj && !on_append(obj))
				xr_delete(obj);

		}
		
		else
			bRes = false;

		if (pb)
			pb->Inc();
	}
	return bRes;
}

bool EScene::ReadObjectsStream(IReader& F, u32 chunk_id, TAppendObject on_append, SPBItem* pb)
{
	R_ASSERT			(on_append);
	bool bRes 			= true;
	IReader* OBJ 		= F.open_chunk(chunk_id);
	if (OBJ)
	{
		IReader* O   	= OBJ->open_chunk(0);
		for (int count=1; O; ++count)
		{
			CCustomObject* obj	=NULL;
			if (ReadObjectStream(*O, obj))
			{
				const char* obj_name = obj->GetName();
				CCustomObject* existing = FindObjectByName(obj_name,obj->FClassID);
				if(existing)
				{
					/*if(g_frmConflictLoadObject->m_result!=2 && g_frmConflictLoadObject->m_result!=4 && g_frmConflictLoadObject->m_result!=6)
					{
						g_frmConflictLoadObject->m_existing_object 	= existing;
						g_frmConflictLoadObject->m_new_object 		= obj;
						g_frmConflictLoadObject->Prepare			();
						g_frmConflictLoadObject->ShowModal			();
					}
					switch(g_frmConflictLoadObject->m_result)
					{
						case 1: //Overwrite
						case 2: //Overwrite All
						{
						   bool res = RemoveObject		(existing, true, true);
							if(!res)
								Msg("! RemoveObject [%s] failed", existing->Name);
							 else
								xr_delete(existing);
						}break;
						case 3: //Insert new
						case 4: //Insert new All*/
						
							string256 				buf;
							GenObjectName			(obj->FClassID, buf, obj->GetName());
							obj->SetName(buf);
						/*}break;
						case 0: //Cancel
						case 5: //Skip
						case 6: //Skip All
						{
							xr_delete(obj);
						}break;
					}*/
				}
				if (obj && !on_append(obj))
					xr_delete(obj);}
			else
				bRes = false;

			O->close	();
			O 			= OBJ->open_chunk(count);

			if (pb)
			pb->Inc();
		}
		OBJ->close();
	}
	return bRes;
}

bool EScene::OnLoadAppendObject(CCustomObject* O)
{
	AppendObject	(O,false);
	return true;
}


bool EScene::LoadLTX(const char* map_name, bool bUndo)
{
	DWORD version = 0;
	if (!map_name||(0==map_name[0])) return false;

	if (!bUndo)
	{
		xr_string Name = "IX-Ray Level Editor [";
		Name += map_name;
		Name += "]";

		SDL_SetWindowTitle(g_AppInfo.Window, Name.c_str());
	}

	shared_str LevelPath = xr_path(map_name).stem().string().c_str();
	UI->GeneralTabs[0] = { LevelPath, []()->bool {return Scene->IsUnsaved(); } };
	full_name = map_name;

	ELog.Msg( mtInformation, "EScene: loading '%s'", map_name);

	if (FS.TryLoad(full_name.c_str()))
	{
		CTimer T; 
		T.Start();

		// lock main level
		CInifile ini(full_name.c_str());
		version = ini.r_u32("version","value");

		if (version!=CURRENT_FILE_VERSION)
		{
			ELog.DlgMsg( mtError, "EScene: unsupported file version. Can't load Level.");
			UI->UpdateScene();
			return false;
		}

		m_LevelOp.ReadLTX	(ini);

		Fvector hpb, pos;
		pos					= ini.r_fvector3("camera","pos");
		hpb					= ini.r_fvector3("camera","hpb");
		UI->Views[0].m_Camera.Set(hpb,pos);
		UI->Views[0].m_Camera.SetStyle(UI->Views[0].m_Camera.GetStyle());

		m_GUID.LoadLTX			(ini,"guid","guid");

		m_OwnerName				= ini.r_string("level_tag","owner");
		m_CreateTime			= ini.r_u32("level_tag","create_time");


		SceneToolsMapPairIt _I 	= m_SceneTools.begin();
		SceneToolsMapPairIt _E 	= m_SceneTools.end();
		Scene->setSkipCantFindDialog(false);
		for (; _I!=_E; ++_I)
		{
			if (_I->second)
			{
				{
					if (!bUndo && _I->second->IsEnabled() && (_I->first!=OBJCLASS_DUMMY))
					{
						xr_string fn 		 = LevelPartName(map_name, _I->first).c_str();
						LoadLevelPartLTX	(_I->second, fn.c_str());
					}
				}
			}
		}

		if(ini.section_exist("snap_objects"))
		{
			CInifile::Sect& S 		= ini.r_section("snap_objects");
			CInifile::SectCIt Si 	= S.Data.begin();
			CInifile::SectCIt Se 	= S.Data.end();
			for(;Si!=Se; ++Si)
			{
				CCustomObject* 	O = FindObjectByName(Si->first.c_str(),OBJCLASS_SCENEOBJECT);
				if (!O)
					ELog.Msg(mtError,"EScene: Can't find snap object '%s'.",Si->second.c_str());
				else
					m_ESO_SnapObjects.push_back(O);
			}
			UpdateSnapList();
		}

		Msg("EScene: %d objects loaded, %3.2f sec", ObjCount(), T.GetElapsed_sec() );

		UI->UpdateScene(true);

		SynchronizeObjects();

		if (!bUndo)
			m_RTFlags.set(flRT_Unsaved|flRT_Modified,false);
		
		return true;
	}else
	{
		ELog.Msg(mtError,"Can't find file: '%s'",map_name);
	}
	return false;
}

bool EScene::Load(const char* map_name, bool bUndo)
{
	u32 version = 0;

	if (!map_name||(0==map_name[0])) return false;

	if (!bUndo)
	{
		xr_string Name = "IX-Ray Level Editor [";
		Name += map_name;
		Name += "]";

		SDL_SetWindowTitle(g_AppInfo.Window, Name.c_str());
	}

	xr_string full_name;
	full_name = map_name;

	ELog.Msg( mtInformation, "EScene: loading '%s'", map_name);
	if (  FS.TryLoad(full_name.c_str()))
	{
		CTimer T; 
		T.Start();

		// read main level
		IReader* F 	= FS.r_open(full_name.c_str()); VERIFY(F);
		// Version
		R_ASSERT	(F->r_chunk(CHUNK_VERSION, &version));
		if (version!=CURRENT_FILE_VERSION)
		{
			ELog.DlgMsg( mtError, "EScene: unsupported file version. Can't load Level.");
			UI->UpdateScene();
			FS.r_close(F);
			return false;
		}

		// Lev. ops.
		IReader* LOP = F->open_chunk(CHUNK_LEVELOP);
		if (LOP)
		{
			m_LevelOp.Read	(*LOP);
			LOP->close		();
		}else
		{
			ELog.DlgMsg		(mtError, "Skipping old version of level options.\nCheck level options after loading.");
		}

		//
		if (F->find_chunk(CHUNK_CAMERA))
		{
			Fvector hpb, pos;
			F->r_fvector3	(hpb);
			F->r_fvector3	(pos);
			UI->CurrentView().m_Camera.Set(hpb,pos);
			UI->CurrentView().m_Camera.SetStyle(UI->CurrentView().m_Camera.GetStyle());
		}

		if (F->find_chunk(CHUNK_TOOLS_GUID))
		{
			F->r			(&m_GUID,sizeof(m_GUID));
		}

		if (F->find_chunk(CHUNK_LEVEL_TAG))
		{
			F->r_stringZ	(m_OwnerName);
			F->r			(&m_CreateTime,sizeof(m_CreateTime));
		}else
		{
			m_OwnerName		= "";
			m_CreateTime	= 0;
		}

		DWORD obj_cnt 		= 0;

		if (F->find_chunk(CHUNK_OBJECT_COUNT))
			obj_cnt 		= F->r_u32();

		SPBItem* pb 		= UI->ProgressStart(obj_cnt,"Loading objects...");
		ReadObjectsStream	(*F,CHUNK_OBJECT_LIST, TAppendObject(this, &EScene::OnLoadAppendObject),pb);
		UI->ProgressEnd		(pb);

		SceneToolsMapPairIt _I = m_SceneTools.begin();
		SceneToolsMapPairIt _E = m_SceneTools.end();
		for (; _I!=_E; ++_I)
		{
			if (_I->second)
			{
				IReader* chunk 		= F->open_chunk(CHUNK_TOOLS_DATA+_I->first);
				if (chunk){
					_I->second->LoadStream(*chunk);
					chunk->close	();
				}else{
					if (!bUndo && _I->second->IsEnabled() && (_I->first!=OBJCLASS_DUMMY))
					{
						LoadLevelPart	(_I->second,LevelPartName(map_name,_I->first).c_str());
					}
				}
			}
		}
		
		// snap list
		if (F->find_chunk(CHUNK_SNAPOBJECTS))
		{
			shared_str 	buf;
			int cnt 	= F->r_u32();
			if (cnt)
			{
				for (int i=0; i<cnt; ++i)
				{
					F->r_stringZ		(buf);
					CCustomObject* 	O = FindObjectByName(buf.c_str(),OBJCLASS_SCENEOBJECT);
					if (!O)
						ELog.Msg(mtError,"EScene: Can't find snap object '%s'.",buf.c_str());

					else
					m_ESO_SnapObjects.push_back(O);
				}
			}
			UpdateSnapList();
		}

		Msg("EScene: %d objects loaded, %3.2f sec", ObjCount(), T.GetElapsed_sec() );

		UI->UpdateScene(true); 

		FS.r_close(F);

		SynchronizeObjects();

		if (!bUndo)
			m_RTFlags.set(flRT_Unsaved|flRT_Modified,false);
		
		return true;
	}else
	{
		ELog.Msg(mtError,"Can't find file: '%s'",map_name);
	}
	return false;
}


//copy/paste utils

void EScene::SaveSelection(ObjClassID Class, const char* File)
{
	auto Writer = FS.wg_open(File);
	if (!Writer)
	{
		ELog.Msg(mtError, "Cannot save selection to '%s'", File);
		return;
	}
	WriteSelection(Class, *Writer);
}

void EScene::WriteSelection(ObjClassID Class, IWriter& Writer)
{
	Writer.open_chunk(CHUNK_VERSION);
	Writer.w_u32(CURRENT_FILE_VERSION);
	Writer.close_chunk();

	for (auto& [Id, Tool] : m_SceneTools)
	{
		if (!Tool || (Class == OBJCLASS_DUMMY ? !Tool->IsNeedSave() : Id != Class))
		{
			continue;
		}
		m_SaveCache.clear();
		Tool->SaveSelection(m_SaveCache);
		Writer.open_chunk(CHUNK_TOOLS_DATA + Id);
		Writer.w(m_SaveCache.pointer(), m_SaveCache.size());
		Writer.close_chunk();
		m_SaveCache.clear();
	}
}


bool EScene::OnLoadSelectionAppendObject(CCustomObject* obj)
{
	string256 				buf;
	GenObjectName			(obj->FClassID,buf,obj->GetName());
	obj->SetName(buf);
	AppendObject			(obj, false);
	obj->Select				(true);
	return 					true;
}


bool EScene::LoadSelection(const char* File)
{
	ELog.Msg(mtInformation, "EScene: loading part %s...", File);
	if (!FS.TryLoad(File))
	{
		return false;
	}
	auto Reader = FS.rg_open(File);
	return Reader && ReadSelection(*Reader);
}

bool EScene::ReadSelection(IReader& Reader)
{
	u32 Version = 0;
	if (!Reader.r_chunk(CHUNK_VERSION, &Version) || Version != CURRENT_FILE_VERSION)
	{
		ELog.DlgMsg(mtError, "Unsupported scene selection version.");
		return false;
	}
	SelectObjects(false);
	bool Result = ReadObjectsStream(Reader, CHUNK_OBJECT_LIST, TAppendObject(this, &EScene::OnLoadSelectionAppendObject), nullptr);
	if (!Result)
	{
		ELog.DlgMsg(mtError, "EScene. Failed to load selection.");
	}
	for (auto& [Id, Tool] : m_SceneTools)
	{
		if (!Tool || !Tool->IsEnabled() || !Tool->IsEditable())
		{
			continue;
		}
		if (auto* Chunk = Reader.open_chunk(CHUNK_TOOLS_DATA + Id))
		{
			xr_scope_exit Close([Chunk]() { Chunk->close(); });
			Result &= Tool->LoadSelection(*Chunk);
		}
	}
	SynchronizeObjects();
	return Result;
}


#pragma pack(push,1)
struct SceneClipData {
	int m_ClassFilter;
	char m_FileName[MAX_PATH];
};
#pragma pack(pop)

void EScene::CopySelection( ObjClassID classfilter )
{
	if (ELog.BatchMode)
	{
		BatchClipboard.clear();
		WriteSelection(classfilter, BatchClipboard);
		return;
	}

	HGLOBAL hmem = GlobalAlloc(GMEM_MOVEABLE|GMEM_DDESHARE, sizeof(SceneClipData) );
	SceneClipData *sceneclipdata = (SceneClipData *)GlobalLock(hmem);

	sceneclipdata->m_ClassFilter = classfilter;
	GetTempFileNameA( FS.get_path(_temp_)->m_Path, "clip", 0, sceneclipdata->m_FileName );
	SaveSelection( classfilter, sceneclipdata->m_FileName );

	GlobalUnlock( hmem );

	int clipformat = RegisterClipboardFormatA( "CF_XRAY_CLASS_LIST" );
	if( OpenClipboard( 0 ) ){
		SetClipboardData( clipformat, hmem );
		CloseClipboard();
	} else {
		ELog.DlgMsg( mtError, "Failed to open clipboard" );
		GlobalFree( hmem );
	}
}

void EScene::PasteSelection() 
{
	if (ELog.BatchMode)
	{
		if (BatchClipboard.size())
		{
			IReader Reader(BatchClipboard.pointer(), BatchClipboard.size());
			ReadSelection(Reader);
		}
		return;
	}

	int clipformat = RegisterClipboardFormatA( "CF_XRAY_CLASS_LIST" );
	if( OpenClipboard( 0 ) ){

		HGLOBAL hmem = GetClipboardData(clipformat);
		if( hmem ){
			SceneClipData *sceneclipdata = (SceneClipData *)GlobalLock(hmem);
			LoadSelection( sceneclipdata->m_FileName );
			GlobalUnlock( hmem );
		} else {
			ELog.DlgMsg( mtError, "No data in clipboard" );
		}

		CloseClipboard();

	} else {
		ELog.DlgMsg( mtError, "Failed to open clipboard" );
	}
}

bool EScene::DuplicateSelection(ObjClassID Class)
{
	CMemoryWriter Data;
	WriteSelection(Class, Data);
	IReader Reader(Data.pointer(), Data.size());
	return ReadSelection(Reader);
}

void EScene::CutSelection( ObjClassID classfilter )
{
	CopySelection( classfilter );
	RemoveSelection( classfilter );
}


// Chunk 10 stored raw Point objects, including process-local string storage.
// Recover the fixed fields only. Chunk 13 stores descriptions by value.
void EScene::LoadCompilerError(const char* fn)
{
	auto File = FS.rg_open(fn);
	if (!File)
	{
		return;
	}
	Tools->ClearDebugDraw();
	auto& Draw = Tools->m_DebugDraw;
	const u32 Size = File->find_chunk(13);
	const u32 Bytes = Size ? Size : File->find_chunk(10);
	if (Bytes >= sizeof(u32))
	{
		const u32 Count = File->r_u32();
		const u32 Stride = Count ? (Bytes - sizeof(u32)) / Count : 0;
		constexpr u32 Prefix = sizeof(Fvector) + sizeof(u32) + 2;
		const auto End = File->tell() + Bytes - sizeof(u32);
		for (u32 Index = 0; Index < Count && Stride >= Prefix && File->tell() + Prefix <= End; ++Index)
		{
			Fvector Position;
			File->r_fvector3(Position);
			const u32 Color = File->r_u32();
			const bool Info = File->r_u8() != 0;
			const bool Marker = File->r_u8() != 0;
			if (Size)
			{
				if (!memchr(File->pointer(), 0, End - File->tell()))
				{
					return;
				}
				xr_string Description;
				File->r_stringZ(Description);
				Draw.AppendPoint(Position, Color, Info, Marker, Description.c_str());
			}
			else
			{
				Draw.AppendPoint(Position, Color, Info, Marker);
				File->advance(Stride - Prefix);
			}
		}
	}
	else if (File->find_chunk(0))
	{
		for (u32 Count = File->r_u32(); Count; --Count)
		{
			Fvector Position;
			File->r_fvector3(Position);
			Draw.AppendPoint(Position, 0xff00ff00, true, true, "TJ");
		}
	}

	auto ReadGeometry = [&](u32 Chunk, auto& Items)
	{
		const u32 Length = File->find_chunk(Chunk);
		if (Length < sizeof(u32))
		{
			return false;
		}
		const u32 Count = File->r_u32();
		if (Count && Count <= (Length - sizeof(u32)) / sizeof(Items.front()))
		{
			Items.resize(Count);
			File->r(Items.data(), Count * sizeof(Items.front()));
		}
		return true;
	};
	Fvector Points[3];
	if (!ReadGeometry(11, Draw.m_Lines) && File->find_chunk(1))
	{
		for (u32 Count = File->r_u32(); Count; --Count)
		{
			File->r(Points, sizeof(Fvector) * 2);
			Draw.AppendLine(Points[0], Points[1], 0xff0000ff, false, false);
		}
	}
	if (!ReadGeometry(12, Draw.m_WireFaces) && File->find_chunk(2))
	{
		for (u32 Count = File->r_u32(); Count; --Count)
		{
			File->r(Points, sizeof(Points));
			Draw.AppendWireFace(Points[0], Points[1], Points[2]);
		}
	}
}

void EScene::SaveCompilerError(const char* fn)
{
	CMemoryWriter File;
	const auto& Draw = Tools->m_DebugDraw;
	File.open_chunk(13);
	File.w_u32(u32(Draw.m_Points.size()));
	for (const auto& Point : Draw.m_Points)
	{
		File.w_fvector3(Point.p[0]);
		File.w_u32(Point.c);
		File.w_u8(Point.i);
		File.w_u8(Point.m);
		File.w_stringZ(Point.descr.c_str());
	}
	File.close_chunk();
	auto WriteGeometry = [&](u32 Chunk, const auto& Items)
	{
		File.open_chunk(Chunk);
		File.w_u32(u32(Items.size()));
		if (!Items.empty())
		{
			File.w(Items.data(), Items.size() * sizeof(Items.front()));
		}
		File.close_chunk();
	};
	WriteGeometry(11, Draw.m_Lines);
	WriteGeometry(12, Draw.m_WireFaces);
	File.save_to(fn);
}

void EScene::ExportObj(bool b_selected_only)
{
	Builder.m_save_as_object 	= true;
	Builder.Compile				(b_selected_only);
	Builder.m_save_as_object 	= false;

}

void EScene::LoadXrAICompilerError(const char* fn)
{
	Tools->ClearDebugDraw();

	std::ifstream file(fn);

	if (file.is_open())
	{
		std::string line;
		bool need_next_line = false;

		while (std::getline(file, line))
		{
			if (line.find("Vertex") != line.npos)
			{
				size_t start_pos;
				size_t end_pos;
				Fvector3 vector;
				std::string buff = line;
				for (size_t i = 0; i < 3; i++)
				{
					start_pos = buff.find_first_of('[');
					end_pos = buff.find_first_of(']');
					float val = atof(buff.substr(start_pos + 1, end_pos - start_pos - 1).c_str());
					buff = buff.substr(end_pos + 1, buff.length() - end_pos - 1);
					if (i == 0)
						vector.x = val;
					if (i == 1)
						vector.y = val;
					if (i == 2)
						vector.z = val;
				}
				Tools->m_DebugDraw.AppendPoint(vector, 0xff00ff00, true, true, "single linked node");
			}

			if (need_next_line) 
			{
				size_t start_pos;
				size_t end_pos;
				Fvector3 vector;
				std::string buff = line;
				for (size_t i = 0; i < 3; i++)
				{
					start_pos = buff.find_first_of('[');
					end_pos = buff.find_first_of(']');
					float val = atof(buff.substr(start_pos + 1, end_pos - start_pos - 1).c_str());
					buff = buff.substr(end_pos + 1, buff.length() - end_pos - 1);
					if (i == 0)
						vector.x = val;
					if (i == 1)
						vector.y = val;
					if (i == 2)
						vector.z = val;
				}
				need_next_line = false;
				Tools->m_DebugDraw.AppendPoint(vector, 0xff00ff00, true, true, "cannot be reached to the node");
			}

			if (line.find("Node ") != line.npos)
			{
				need_next_line = true;
			}
		}
		file.close();
	}
}
