#include "stdafx.h"


#include "EThumbnail.h"
//#include "ImageManager.h"


//------------------------------------------------------------------------------
#define THM_SOUND_VERSION				0x0014
//------------------------------------------------------------------------------
#define THM_CHUNK_SOUNDPARAM			0x1000
#define THM_CHUNK_SOUNDPARAM2			0x1001
#define THM_CHUNK_SOUND_AI_DIST			0x1002
//------------------------------------------------------------------------------
ESoundThumbnail::ESoundThumbnail(const char* src_name, bool bLoad, bool bFullPath) :
    ECustomThumbnail(src_name,ETSound),
    IsFullPath(bFullPath)
{
    m_fQuality 		= 0.f;
    m_fMinDist 		= 1.f;
    m_fMaxDist		= 300.f;
    m_fMaxAIDist	= 300.f;
    m_fBaseVolume  	= 1.f;
    m_uGameType		= 0;
    if (bLoad) 		Load();
}
//------------------------------------------------------------------------------

ESoundThumbnail::~ESoundThumbnail()
{
}
//------------------------------------------------------------------------------

bool ESoundThumbnail::Load(const char* src_name, const char* path)
{
    string_path fn;
    strcpy(fn,EFS.ChangeFileExt(src_name?src_name:m_Name.c_str(),".thm").c_str());

    if (!IsFullPath)
    {
        if (path)
            FS.update_path(fn, path, fn);
        else
            FS.update_path(fn, _sounds_, fn);
    }

    if (!FS.exist(fn))
    {
        return false;
    }

	auto F = FS.rg_open(fn);
	if (!F || F->find_chunk(THM_CHUNK_VERSION) != sizeof(u16) || F->r_u16() != THM_SOUND_VERSION)
	{
		Msg("! Cannot read sound thumbnail version: %s", fn);
		return false;
	}
	if (F->find_chunk(THM_CHUNK_TYPE) != sizeof(u32) || F->r_u32() != ETSound
		|| F->find_chunk(THM_CHUNK_SOUNDPARAM) < 3 * sizeof(float) + sizeof(u32))
	{
		Msg("! Invalid sound thumbnail: %s", fn);
		return false;
	}

    m_fQuality 		= F->r_float();
    m_fMinDist		= F->r_float();
    m_fMaxDist		= F->r_float();
    m_uGameType		= F->r_u32();

    if (F->find_chunk(THM_CHUNK_SOUNDPARAM2) >= sizeof(float))
		m_fBaseVolume	= F->r_float();

    if (F->find_chunk(THM_CHUNK_SOUND_AI_DIST) >= sizeof(float))
    	m_fMaxAIDist= F->r_float();
    else
    	m_fMaxAIDist= m_fMaxDist;
	
    m_Age 			= FS.get_file_age(fn);

    return true;
}
//------------------------------------------------------------------------------

void ESoundThumbnail::Save(int age, const char* path)
{
	if (!Valid()) 	return;

    CMemoryWriter F;
	F.open_chunk	(THM_CHUNK_VERSION);
	F.w_u16			(THM_SOUND_VERSION);
	F.close_chunk	();

    F.open_chunk	(THM_CHUNK_TYPE);
    F.w_u32			(m_Type);
	F.close_chunk	();

    F.open_chunk	(THM_CHUNK_SOUNDPARAM);
    F.w_float		(m_fQuality);
    F.w_float		(m_fMinDist);
    F.w_float		(m_fMaxDist);
    F.w_u32			(m_uGameType);
    F.close_chunk	();

    F.open_chunk	(THM_CHUNK_SOUNDPARAM2);
    F.w_float		(m_fBaseVolume);
    F.close_chunk	();

    F.open_chunk	(THM_CHUNK_SOUND_AI_DIST);
    F.w_float		(m_fMaxAIDist);
    F.close_chunk	();
    
	string_path fn;
	if (path && !*path)
	{
		xr_strcpy(fn, m_Name.c_str());
	}
	else
	{
		FS.update_path(fn, path ? path : _sounds_, m_Name.c_str());
	}

    if (F.save_to(fn))
    {
	    FS.set_file_age	(fn,age?age:m_Age);
    }else{
        Log			("!Can't save thumbnail:",fn);
    }
}
//------------------------------------------------------------------------------

#include "../Engine/ai_sounds.h"

bool ESoundThumbnail::OnMaxAIDistAfterEdit(PropValue* sender, float& edit_val)
{
    UIPropertiesForm* P	= sender->Owner()->Owner(); 		VERIFY(P);
    PropItem* S 	= P->FindItemOfName("Max Dist"); 			VERIFY(S);
    FloatValue* V 	= dynamic_cast<FloatValue*>(S->GetFrontValue());VERIFY(V);
    float max_val 	= V->GetValue	();
	return edit_val<max_val;
    return false;
}
void ESoundThumbnail::OnMaxDistChange(PropValue* sender)
{
    FloatValue* SV 	= dynamic_cast<FloatValue*>(sender);VERIFY(SV);
    UIPropertiesForm* P	= sender->Owner()->Owner(); 		VERIFY(P);
    PropItem* S 	= P->FindItemOfName("Max AI Dist"); 		VERIFY(S);
    bool bChanged 	= false;
    for (PropItem::PropValueIt it=S->Values().begin(); S->Values().end() != it; ++it){
	    FloatValue* CV = dynamic_cast<FloatValue*>(*it);VERIFY(CV);
        CV->lim_mx	= *SV->value;
        if (*CV->value>CV->lim_mx){ 
        	ELog.DlgMsg	(mtInformation,"'Max AI Dist' <= 'Max Dist'. 'Max AI Dist' will be clamped.");
        	bChanged	= true;
        	*CV->value 	= CV->lim_mx;
        }
        if (!CV->Equal(S->Values().front()))
            S->m_Flags.set(PropItem::flMixed,true);
    }
	if (bChanged){ 
    	/*P->Modified		();
        P->RefreshForm	();*//*TODO:Это теперь не нужно*/
    }
}

void ESoundThumbnail::FillProp(PropItemVec& items)
{                                    
	FloatValue* V	= nullptr;  
    PHelper().CreateFloat		(items, "Quality", 		&m_fQuality);
    PHelper().CreateFloat		(items, "Min Dist",		&m_fMinDist, 	0.01f,1000.f);
    V = PHelper().CreateFloat	(items, "Max Dist",		&m_fMaxDist, 	0.1f,1000.f);
    V->OnChangeEvent.bind		(this,&ESoundThumbnail::OnMaxDistChange);
    V = PHelper().CreateFloat	(items, "Max AI Dist",	&m_fMaxAIDist, 	0.1f,1000.f);
    V->OnAfterEditEvent.bind	(this,&ESoundThumbnail::OnMaxAIDistAfterEdit);
    PHelper().CreateFloat		(items, "Base Volume",	&m_fBaseVolume, 0.f,2.f);
    PHelper().CreateToken32		(items, "Game Type",	&m_uGameType, 	anomaly_type_token);
}
//------------------------------------------------------------------------------

void ESoundThumbnail::FillInfo(PropItemVec& items)
{
    PHelper().CreateCaption		(items, "Quality", 		std::to_string(m_fQuality).c_str());
    PHelper().CreateCaption		(items, "Min Dist", 	std::to_string(m_fMinDist).c_str());
    PHelper().CreateCaption		(items, "Max Dist",		std::to_string(m_fMaxDist).c_str());
    PHelper().CreateCaption		(items, "Max AI Dist",	std::to_string(m_fMaxAIDist).c_str());
    PHelper().CreateCaption		(items, "Base Volume",	std::to_string(m_fBaseVolume).c_str());
    PHelper().CreateCaption		(items, "Game Type",	get_token_name(anomaly_type_token,m_uGameType));
}
//------------------------------------------------------------------------------
