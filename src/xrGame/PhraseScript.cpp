#include "StdAfx.h"
#include "pch_script.h"
#include "PhraseScript.h"
#include "../xrScripts/script_engine.h"
#include "ai_space.h"
#include "GameObject.h"
#include "script_game_object.h"
#include "InfoPortion.h"
#include "InventoryOwner.h"
#include "ai_debug.h"
#include "../../xrUI/xrUIXmlParser.h"
#include "Actor.h"

namespace PhraseScriptPrecondition
{
	constexpr xr_string_view ReverseSuffix = ".ReturnReverse";

	xr_string ParseName(const char* Name, bool& Reverse)
	{
		xr_string Result = Name;
		Reverse = Result.size() > ReverseSuffix.size() && xr_string_view(Result).substr(Result.size() - ReverseSuffix.size()) == ReverseSuffix;
		if (Reverse)
		{
			Result.resize(Result.size() - ReverseSuffix.size());
		}
		return Result;
	}
}


//загрузка из XML файла
void CDialogScriptHelper::Load		(CUIXml* uiXml, XML_NODE* phrase_node)
{
	LoadSequence(uiXml,phrase_node, "precondition",		m_Preconditions);
	LoadSequence(uiXml,phrase_node, "action",			m_ScriptActions);
	
	LoadSequence(uiXml,phrase_node, "has_info",			m_HasInfo);
	LoadSequence(uiXml,phrase_node, "dont_has_info",	m_DontHasInfo);

	LoadSequence(uiXml,phrase_node, "give_info",		m_GiveInfo);
	LoadSequence(uiXml,phrase_node, "disable_info",		m_DisableInfo);
}

template<class T> 
void  CDialogScriptHelper::LoadSequence (CUIXml* uiXml, XML_NODE* phrase_node, 
								  const char* tag, T&  str_vector)
{
	int tag_num = uiXml->GetNodesNum(phrase_node, tag);
	str_vector.clear();
	for(int i=0; i<tag_num; ++i)
	{
		const char* tag_text = uiXml->Read(phrase_node, tag, i, nullptr);
		str_vector.push_back(tag_text);
	}
}

bool  CDialogScriptHelper::CheckInfo(const CInventoryOwner* pOwner) const
{
	THROW(pOwner);

	for(u32 i=0; i<m_HasInfo.size(); ++i) 
	{
		if (!Actor()->HasInfo(m_HasInfo[i])) {
#ifdef DEBUG
			if(psAI_Flags.test(aiDialogs) )
				Msg("----rejected: [%s] has info %s", pOwner->Name(), *m_HasInfo[i]);
#endif
			return false;
		}
	}

	for(u32 i=0; i<m_DontHasInfo.size(); i++) {
		if (Actor()->HasInfo(m_DontHasInfo[i])) {
#ifdef DEBUG
			if(psAI_Flags.test(aiDialogs) )
				Msg("----rejected: [%s] dont has info %s", pOwner->Name(), *m_DontHasInfo[i]);
#endif
			return false;
		}
	}
	return true;
}


void  CDialogScriptHelper::TransferInfo	(const CInventoryOwner* pOwner) const
{
	THROW(pOwner);

	for(u32 i=0; i<m_GiveInfo.size(); ++i)
		Actor()->TransferInfo(m_GiveInfo[i], true);

	for(u32 i=0; i<m_DisableInfo.size(); ++i)
		Actor()->TransferInfo(m_DisableInfo[i], false);
}

const char* CDialogScriptHelper::GetScriptText(const char* str_to_translate, const CGameObject* pSpeakerGO1, const CGameObject* pSpeakerGO2, const char* dialog_id, const char* phrase_id)
{
	if(!m_sScriptTextFunc.size())
		return str_to_translate;

	luabind::functor<const char*>		lua_function;
	bool functor_exists				= ai().script_engine().functor(m_sScriptTextFunc.c_str() ,lua_function);
	THROW3							(functor_exists, "Cannot find phrase script text ", m_sScriptTextFunc.c_str());

	const char* res						= lua_function(	pSpeakerGO1->lua_game_object(), 
													pSpeakerGO2->lua_game_object(), 
													dialog_id,
													phrase_id);

	return res;

}

bool CDialogScriptHelper::Precondition	(const CGameObject* pSpeakerGO, const char* dialog_id, const char* phrase_id) const 
{
	bool predicate_result = true;

	if(!CheckInfo(smart_cast<const CInventoryOwner*>(pSpeakerGO)))
	{
		#ifdef DEBUG
			if (psAI_Flags.test(aiDialogs))
				Msg("dialog [%s] phrase[%s] rejected by CheckInfo",dialog_id,phrase_id);
		#endif
		return false;
	}

	for(u32 i = 0; i<Preconditions().size(); ++i)
	{
		luabind::functor<bool>	lua_function;
		THROW(*Preconditions()[i]);
		bool Reverse = false;
		const xr_string FunctionName = PhraseScriptPrecondition::ParseName(*Preconditions()[i], Reverse);
		if (!ai().script_engine().functor(FunctionName.c_str(), lua_function))
		{
			Msg("! Cannot find precondition [%s] in dialog [%s]", *Preconditions()[i], dialog_id);
			predicate_result = false;
			break;
		}
		predicate_result = lua_function	(pSpeakerGO->lua_game_object()) != Reverse;
		if(!predicate_result){
		#ifdef DEBUG
			if (psAI_Flags.test(aiDialogs))
				Msg("dialog [%s] phrase[%s] rejected by script predicate", dialog_id, phrase_id);
		#endif
			break;
		} 
	}
	return predicate_result;
}

void CDialogScriptHelper::Action			(const CGameObject* pSpeakerGO, const char* dialog_id, const char* phrase_id) const 
{

	for(u32 i = 0; i<Actions().size(); ++i)
	{
		luabind::functor<void>	lua_function;
		THROW(*Actions()[i]);
		bool functor_exists = ai().script_engine().functor(*Actions()[i] ,lua_function);
		THROW3(functor_exists, "Cannot find phrase dialog script function", *Actions()[i]);
		lua_function		(pSpeakerGO->lua_game_object(), dialog_id);
	}
	TransferInfo(smart_cast<const CInventoryOwner*>(pSpeakerGO));
}

bool CDialogScriptHelper::Precondition	(	const CGameObject* pSpeakerGO1, 
										const CGameObject* pSpeakerGO2, 
										const char* dialog_id, 
										const char* phrase_id,
										const char* next_phrase_id) const 
{
	bool predicate_result = true;

	if(!CheckInfo(smart_cast<const CInventoryOwner*>(pSpeakerGO1))){
		#ifdef DEBUG
		if (psAI_Flags.test(aiDialogs))
			Msg("dialog [%s] phrase[%s] rejected by CheckInfo",dialog_id,phrase_id);
		#endif
		return false;
	}
	for(u32 i = 0; i<Preconditions().size(); ++i)
	{
		luabind::functor<bool>	lua_function;
		THROW(*Preconditions()[i]);
		bool Reverse = false;
		const xr_string FunctionName = PhraseScriptPrecondition::ParseName(*Preconditions()[i], Reverse);
		if (!ai().script_engine().functor(FunctionName.c_str(), lua_function))
		{
			Msg("! Cannot find phrase precondition [%s] in dialog [%s]", *Preconditions()[i], dialog_id);
			predicate_result = false;
			break;
		}
		predicate_result = lua_function	(pSpeakerGO1->lua_game_object(), pSpeakerGO2->lua_game_object(), dialog_id, phrase_id, next_phrase_id) != Reverse;
		if(!predicate_result)
		{
		#ifdef DEBUG
			if (psAI_Flags.test(aiDialogs))
				Msg("dialog [%s] phrase[%s] rejected by script predicate",dialog_id,phrase_id);
		#endif
			break;
		}
	}
	return predicate_result;
}

void CDialogScriptHelper::Action			(const CGameObject* pSpeakerGO1, const CGameObject* pSpeakerGO2, const char* dialog_id, const char* phrase_id) const 
{
	TransferInfo(smart_cast<const CInventoryOwner*>(pSpeakerGO1));

	for(u32 i = 0; i<Actions().size(); ++i)
	{
		luabind::functor<void>	lua_function;
		THROW(*Actions()[i]);
		bool functor_exists = ai().script_engine().functor(*Actions()[i] ,lua_function);
		if (!functor_exists) {
			Msg("[ERROR] Cannot find phrase dialog script function %s", *Actions()[i]);
			return;
		}

		lua_function(pSpeakerGO1->lua_game_object(), pSpeakerGO2->lua_game_object(), dialog_id, phrase_id);
	}
}
