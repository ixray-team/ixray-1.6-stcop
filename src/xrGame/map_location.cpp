#include "StdAfx.h"
#include "map_location.h"
#include "map_spot.h"
#include "map_manager.h"
#include "Level.h"
#include "../xrEngine/xr_object.h"
#include "ai_space.h"
#include "game_graph.h"
#include "xrServer.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "../../xrUI/UIXmlInit.h"
#include "../../xrUI/ui_base.h"
#include "ui/UIMap.h"
#include "alife_simulator.h"
#include "graph_engine.h"
#include "Actor.h"
#include "ai_object_location.h"
#include "alife_object_registry.h"
#include "relation_registry.h"
#include "InventoryOwner.h"
#include "object_broker.h"
#include "../xrEngine/string_table.h"
#include "level_changer.h"
#include "actor_memory.h"
#include "visual_memory_manager.h"
#include "location_manager.h"
#include "GameTask.h"
#include "GametaskManager.h"
#include "ActorHelmet.h"
#include "Inventory.h"
#include "HudPdaAnimator.h"

CMapLocation::CMapLocation(const char* type, ALife::_OBJECT_ID object_id, bool is_user_loc, CAI_Space* aiSpace)
{
	m_type					= type;
	m_flags.zero			();

	m_level_spot			= nullptr;
	m_level_spot_pointer	= nullptr;
	m_minimap_spot			= nullptr;
	m_minimap_spot_pointer	= nullptr;
	m_complex_spot			= nullptr;
	m_complex_spot_pointer	= nullptr;

	m_level_map_spot_border	= nullptr;
	m_mini_map_spot_border	= nullptr;
	m_complex_spot_border	= nullptr;

	m_level_map_spot_border_na = nullptr;
	m_mini_map_spot_border_na = nullptr;
	m_complex_spot_border_na = nullptr;

	if (is_user_loc)
	{
		m_flags.set(eUserDefined, true);
	}

	m_objectID				= object_id;
	m_actual_time			= 0;
	m_compassOverrideSize.set(0.0f, 0.0f);
	m_compassOverrideColor = 0;
	m_compassOverrideOffsetX = 0.0f;
	m_compassOverrideOffsetY = 0.0f;
	m_compassOverrideMaxDist = 0.0f;
	m_compassOverrideVertAlign = valCenter;
	m_hasCompassOverride = false;
	m_compassShadowOverridden = false;
	m_compassShadow = {};
	m_ai_space = aiSpace;
	m_owner_resolved = false;
	m_flags.set				(eHintEnabled, true);
	LoadSpot				(type, false);
	
	DisablePointer			();

	EnableSpot				();
	m_cached.m_Position.set	(10000,10000);
	m_cached.m_updatedFrame = u32(-1);
	m_cached.m_graphID		= GameGraph::_GRAPH_ID(-1);
	if(!IsGameTypeSingle())
		m_cached.m_LevelName = Level().name();
	if (aiSpace != nullptr)
		BindAIContext(*aiSpace);
}

CAI_Space& CMapLocation::ContextAI() const
{
	return m_ai_space != nullptr ? *m_ai_space : ai();
}

void CMapLocation::BindAIContext(CAI_Space& aiSpace)
{
	m_ai_space = &aiSpace;
	m_owner_resolved = true;
	m_owner_se_object = !IsUserDefined() && aiSpace.get_alife() != nullptr && aiSpace.alife().initialized() ? aiSpace.alife().objects().object(m_objectID, true) : nullptr;
	if (m_owner_se_object != nullptr)
	{
		m_cached.m_graphID = m_owner_se_object->m_tGraphID;
		CalcLevelName();
	}
	else if (IsUserDefined() && m_cached.m_LevelName.size() != 0)
		InitUserSpot(m_cached.m_LevelName, m_position_global);
}

ECompassSpotKind CMapLocation::GetCompassSpotKind() const
{
	const char* typeStr = GetType();
	if (!typeStr || !*typeStr)
	{
		return ECompassSpotKind::Generic;
	}

	if (strstr(typeStr, "enemy_location") || strstr(typeStr, "friend_location") ||
		strstr(typeStr, "neutral_location") || strstr(typeStr, "deadbody_location"))
	{
		return ECompassSpotKind::Npc;
	}

	if (strstr(typeStr, "storyline") || strstr(typeStr, "additional") || strstr(typeStr, "task"))
	{
		return ECompassSpotKind::Mission;
	}

	return ECompassSpotKind::Generic;
}

CMapLocation::~CMapLocation()
{
}

void CMapLocation::destroy()
{
	delete_data(m_level_spot);
	delete_data(m_level_spot_pointer);
	delete_data(m_minimap_spot);
	delete_data(m_minimap_spot_pointer);
	delete_data(m_complex_spot);
	delete_data(m_complex_spot_pointer);

	delete_data(m_level_map_spot_border);
	delete_data(m_mini_map_spot_border);
	delete_data(m_complex_spot_border);
	
	delete_data(m_level_map_spot_border_na);
	delete_data(m_mini_map_spot_border_na);
	delete_data(m_complex_spot_border_na);
}

void CMapLocation::InitUserSpot(const shared_str& level_name, const Fvector& pos)
{
	m_cached.m_LevelName = level_name;
	m_position_global = pos;
	m_position_on_map.set(pos.x, pos.z);
	m_cached.m_graphID = GameGraph::_GRAPH_ID(-1);
	m_cached.m_Position.set(pos.x, pos.z);
	m_cached.m_Direction.set(0.f, 0.f);

	if (ContextAI().get_alife() != nullptr && ContextAI().get_game_graph() != nullptr)
	{
		const CGameGraph::SLevel& level = ContextAI().game_graph().header().level(*level_name);
		float min_dist = 128; // flt_max;

		GameGraph::_GRAPH_ID n = ContextAI().game_graph().header().vertex_count();

		for (GameGraph::_GRAPH_ID i = 0; i < n; ++i)
		{
			if (ContextAI().game_graph().vertex(i)->level_id() == level.id())
			{
				float distance = ContextAI().game_graph().vertex(i)->game_point().distance_to_sqr(m_position_global);
				if (distance < min_dist)
				{
					min_dist = distance;
					m_cached.m_graphID = i;
				}
			}
		}
		if (!ContextAI().game_graph().vertex(m_cached.m_graphID))
		{
			R_ASSERT(ContextAI().game_graph().vertex(m_cached.m_graphID));
		}
	}
}

CUIXml* g_uiSpotXml = nullptr;

void CMapLocation::LoadSpot(const char* type, bool bReload)
{
	if (!g_uiSpotXml)
	{
		g_uiSpotXml = new CUIXml();
		shared_str spotXmlName;
		if (pGameGlobals && pGameGlobals->section_exist("map_spots") &&
			pGameGlobals->line_exist("map_spots", "map_spots_file"))
		{
			spotXmlName = pGameGlobals->r_string("map_spots", "map_spots_file");
		}
		else
		{
			spotXmlName = UI().get_xml_name("map_spots.xml");
		}
		g_uiSpotXml->Load(CONFIG_PATH, UI_PATH, spotXmlName.c_str());
	}

	XML_NODE* node = nullptr;
	string512 path_base, path;
	xr_strcpy		(path_base,type);
	m_compass_spot_color = 0;
	m_compassShadowOverridden = false;
	R_ASSERT3		(g_uiSpotXml->NavigateToNode(path_base,0), "XML node not found in file map_spots.xml", path_base);
	const char* s		= g_uiSpotXml->ReadAttrib(path_base, 0, "hint", "no hint");
	SetHint			(s);
	
	s = g_uiSpotXml->ReadAttrib(path_base, 0, "store", nullptr);
	if ( s )
	{
		m_flags.set( eSerailizable, true);
	}

	s = g_uiSpotXml->ReadAttrib(path_base, 0, "no_offline", nullptr);
	if ( s )
	{
		m_flags.set( eHideInOffline, true);
	}

	m_ttl = g_uiSpotXml->ReadAttribInt(path_base, 0, "ttl", 0);
	if ( m_ttl > 0 )
	{
		m_flags.set( eTTL, true);
		m_actual_time = Device.dwTimeGlobal+m_ttl*1000;
	}

	s = g_uiSpotXml->ReadAttrib(path_base, 0, "pos_to_actor", nullptr);
	if ( s )
	{
		m_flags.set( ePosToActor, true);
	}
	xr_strconcat(path,path_base,":level_map");
	node = g_uiSpotXml->NavigateToNode(path,0);
	if ( node )
	{
		const char* str = g_uiSpotXml->ReadAttrib(path, 0, "spot", "");
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_level_spot = new CMapSpot(this);
			}
			m_level_spot->Load(g_uiSpotXml, str, CHudPdaAnimator::GetPDAScreen_kx());
		}else{
			VERIFY( !(bReload&&m_level_spot) );
		}

		m_spot_border_names[0] = g_uiSpotXml->ReadAttrib(path, 0, "spot_a", "level_map_spot_border");
		m_spot_border_names[1] = g_uiSpotXml->ReadAttrib(path, 0, "spot_na", "");

		str = g_uiSpotXml->ReadAttrib(path, 0, "pointer", "");
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_level_spot_pointer = new CMapSpotPointer(this);
			}
			m_level_spot_pointer->Load(g_uiSpotXml, str, CHudPdaAnimator::GetPDAScreen_kx());
		}else{
			VERIFY( !(bReload && m_level_spot_pointer) );
		}
	}

	xr_strconcat(path,path_base,":mini_map");
	node = g_uiSpotXml->NavigateToNode(path,0);
	if ( node )
	{
		const char* str = g_uiSpotXml->ReadAttrib(path, 0, "spot", "");
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_minimap_spot = new CMiniMapSpot(this);
			}
			m_minimap_spot->Load(g_uiSpotXml,str, UI().get_current_kx());

			// A minimap spot with a fixed heading inherits the world heading of its
			// level-map counterpart: level changers encode the transition direction
			// only in the level spot, while the minimap icon is shared by all of them.
			if (m_minimap_spot->GetConstHeading() && m_level_spot && m_level_spot->GetConstHeading())
			{
				m_minimap_spot->SetConstHeadingAngle(m_level_spot->GetConstHeadingAngle());
			}
		}else{
			VERIFY( !(bReload && m_minimap_spot) );
		}
		if (g_uiSpotXml->ReadAttribInt(path, 0, "compass", 0) != 0)
		{
			m_flags.set(eShowOnCompass, true);
		}
		if (xr_strlen(str))
		{
			string512 buf;
			xr_strconcat(buf, str, ":texture");
			if ( g_uiSpotXml->NavigateToNode(buf, 0) )
			{
				m_compass_spot_texture = g_uiSpotXml->Read(buf, 0, nullptr);
				int r = g_uiSpotXml->ReadAttribInt(buf, 0, "r", -1);
				int g = g_uiSpotXml->ReadAttribInt(buf, 0, "g", -1);
				int b = g_uiSpotXml->ReadAttribInt(buf, 0, "b", -1);
				int a = g_uiSpotXml->ReadAttribInt(buf, 0, "a", 255);
				if (r >= 0 || g >= 0 || b >= 0)
					m_compass_spot_color = color_argb(a >= 0 ? a : 255, r >= 0 ? r : 255, g >= 0 ? g : 255, b >= 0 ? b : 255);
				else
					m_compass_spot_color = 0;

				CUIXmlInit::ReadShadowsNode(*g_uiSpotXml, buf, 0, m_compassShadow);
			}
			else
				m_compass_spot_color = 0;
			if (g_uiSpotXml->NavigateToNode(str, 0))
			{
				m_compass_spot_size.x = g_uiSpotXml->ReadAttribFlt(str, 0, "width", 0.0f);
				m_compass_spot_size.y = g_uiSpotXml->ReadAttribFlt(str, 0, "height", 0.0f);
			}
			else
			{
				m_compass_spot_size.set(0.0f, 0.0f);
			}
		}
		else
		{
			m_compass_spot_color = 0;
			m_compass_spot_size.set(0.0f, 0.0f);
		}
		
		string512 compassPath;
		bool hasCompassNode = false;
		if (xr_strlen(str))
		{
			xr_strconcat(compassPath, str, ":compass");
			hasCompassNode = g_uiSpotXml->NavigateToNode(compassPath, 0);
			if (hasCompassNode)
			{
				m_hasCompassOverride = true;
				m_compassOverrideTexture = g_uiSpotXml->Read(compassPath, 0, "");
				m_compassOverrideOffsetX = g_uiSpotXml->ReadAttribFlt(compassPath, 0, "x", 0.0f);
				m_compassOverrideOffsetY = g_uiSpotXml->ReadAttribFlt(compassPath, 0, "y", 0.0f);
				m_compassOverrideSize.x = g_uiSpotXml->ReadAttribFlt(compassPath, 0, "width", 0.0f);
				m_compassOverrideSize.y = g_uiSpotXml->ReadAttribFlt(compassPath, 0, "height", 0.0f);
				m_compassOverrideMaxDist = g_uiSpotXml->ReadAttribFlt(compassPath, 0, "max_dist", 0.0f);
				// max_dist: not specified or 0.0f = infinite distance, > 0.0f = distance in game meters
				
				const char* colorName = g_uiSpotXml->ReadAttrib(compassPath, 0, "color", nullptr);
				if (colorName && xr_strlen(colorName) > 0)
				{
					CUIXmlInit::ColorDefs::const_iterator colorIt = CUIXmlInit::GetColorDefs()->find(colorName);
					m_compassOverrideColor = (colorIt != CUIXmlInit::GetColorDefs()->end()) ? colorIt->second : 0;
				}
				else
				{
					const int r = g_uiSpotXml->ReadAttribInt(compassPath, 0, "r", -1);
					const int g = g_uiSpotXml->ReadAttribInt(compassPath, 0, "g", -1);
					const int b = g_uiSpotXml->ReadAttribInt(compassPath, 0, "b", -1);
					const int a = g_uiSpotXml->ReadAttribInt(compassPath, 0, "a", 255);
					if (r >= 0 || g >= 0 || b >= 0)
					{
						m_compassOverrideColor = color_argb(
							a >= 0 ? a : 255,
							r >= 0 ? r : 255,
							g >= 0 ? g : 255,
							b >= 0 ? b : 255);
					}
					else
					{
						m_compassOverrideColor = 0;
					}
				}
				
				const char* vertAlignStr = g_uiSpotXml->ReadAttrib(compassPath, 0, "vert_align", nullptr);
				if (vertAlignStr && xr_strlen(vertAlignStr) > 0)
				{
					if (_stricmp(vertAlignStr, "top") == 0)
					{
						m_compassOverrideVertAlign = valTop;
					}
					else if (_stricmp(vertAlignStr, "bottom") == 0)
					{
						m_compassOverrideVertAlign = valBotton;
					}
					else
					{
						m_compassOverrideVertAlign = valCenter;
					}
				}
				else
				{
					m_compassOverrideVertAlign = valCenter;
				}

				string512 compassShadowsPath;
				xr_strconcat(compassShadowsPath, compassPath, ":shadows");
				const bool hasCompassShadowNode = g_uiSpotXml->NavigateToNode(compassShadowsPath, 0);

				SUITextureShadowParams compassShadow;
				CUIXmlInit::ReadShadowsNode(*g_uiSpotXml, compassPath, 0, compassShadow);
				if (hasCompassShadowNode)
				{
					m_compassShadowOverridden = true;
					m_compassShadow = compassShadow;
				}
				else if (compassShadow.enabled)
				{
					m_compassShadow = compassShadow;
				}
			}
		}
		if (!hasCompassNode)
		{
			m_hasCompassOverride = false;
		}
		
		m_spot_border_names[2] = g_uiSpotXml->ReadAttrib(path, 0, "spot_a", "mini_map_spot_border");
		m_spot_border_names[3] = g_uiSpotXml->ReadAttrib(path, 0, "spot_na", "");

		str = g_uiSpotXml->ReadAttrib(path, 0, "pointer", "");
		if (!xr_strlen(str) && IsUserDefined())
		{
			string512 levelMapPath;
			xr_strconcat(levelMapPath, path_base, ":level_map");
			str = g_uiSpotXml->ReadAttrib(levelMapPath, 0, "pointer", "");
			if (!xr_strlen(str))
				str = "quest_pointer";
		}
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_minimap_spot_pointer = new CMapSpotPointer(this);
			}
			m_minimap_spot_pointer->Load(g_uiSpotXml,str, UI().get_current_kx());
		}else{
			VERIFY( !(bReload && m_minimap_spot_pointer) );
		}
	}

	xr_strconcat(path, path_base, ":complex_spot" );
	node = g_uiSpotXml->NavigateToNode(path, 0);
	if ( node )
	{
		const char* str = g_uiSpotXml->ReadAttrib(path, 0, "spot", "");
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_complex_spot = new CComplexMapSpot(this);
			}
			m_complex_spot->Load(g_uiSpotXml,str, CHudPdaAnimator::GetPDAScreen_kx());
		}else{
			VERIFY( !(bReload && m_complex_spot) );
		}
		m_spot_border_names[4] = g_uiSpotXml->ReadAttrib(path, 0, "spot_a", "complex_map_spot_border");
		m_spot_border_names[5] = g_uiSpotXml->ReadAttrib(path, 0, "spot_na", "");

		str = g_uiSpotXml->ReadAttrib(path, 0, "pointer", "");
		if( xr_strlen(str) )
		{
			if ( !bReload )
			{
				m_complex_spot_pointer = new CMapSpotPointer(this);
			}
			m_complex_spot_pointer->Load(g_uiSpotXml, str, CHudPdaAnimator::GetPDAScreen_kx());
		}else{
			VERIFY( !(bReload && m_complex_spot_pointer) );
		}
	}

	if ( m_minimap_spot == nullptr && m_level_spot == nullptr && m_complex_spot == nullptr )
	{
		DisableSpot();
	}
}

Fvector2 CMapLocation::CalcPosition()
{
	if (IsUserDefined())
		return m_cached.m_Position;

	Fvector2 pos;
	pos.set(0.0f, 0.0f);

	if (m_flags.test(ePosToActor) && Level().CurrentEntity())
	{
		m_position_global = Level().CurrentEntity()->Position();
		pos.set(m_position_global.x, m_position_global.z);
		m_cached.m_Position = pos;
		return pos;
	}

	CObject* pObject = Level().Objects.net_Find(m_objectID);
	if (!pObject)
	{
		CSE_ALifeDynamicObject* owner = (ContextAI().get_alife() && !IsUserDefined()) ? ContextAI().alife().objects().object(m_objectID, true) : nullptr;
		if (owner)
		{
			m_position_global = owner->draw_level_position();
			pos.set(m_position_global.x, m_position_global.z);
		}
	}
	else
	{
		m_position_global = pObject->Position();
		pos.set(m_position_global.x, m_position_global.z);
	}

	m_cached.m_Position = pos;
	return m_cached.m_Position;
}

const Fvector2& CMapLocation::CalcDirection()
{
	if (IsUserDefined())
		return m_cached.m_Direction;

	if(Level().CurrentViewEntity()&&Level().CurrentViewEntity()->ID()==m_objectID )
	{
		m_cached.m_Direction.set(Device.vCameraDirection.x,Device.vCameraDirection.z);
	}else
	{
		CObject* pObject =  Level().Objects.net_Find(m_objectID);
		if(!pObject)
			m_cached.m_Direction.set(0.0f, 0.0f);
		else{
			const Fvector& op = pObject->Direction();
			m_cached.m_Direction.set(op.x, op.z);
		}
	}

	if(m_flags.test(ePosToActor)){
		CObject* pObject =  Level().Objects.net_Find(m_objectID);
		if(pObject){
			Fvector2 dcp,obj_pos;
			dcp.set(Device.vCameraPosition.x, Device.vCameraPosition.z);
			obj_pos.set(pObject->Position().x, pObject->Position().z);
			m_cached.m_Direction.sub(obj_pos, dcp);
			m_cached.m_Direction.normalize_safe();
		}
	}
	return					m_cached.m_Direction;
}

void CMapLocation::CalcLevelName()
{
	if (IsUserDefined())
		return;

	if (m_owner_se_object && ContextAI().get_game_graph())
	{
		GameGraph::_GRAPH_ID gid = m_owner_se_object->m_tGraphID;
		if (ContextAI().game_graph().valid_vertex_id(gid) && m_cached.m_graphID != gid)
		{
			m_cached.m_LevelName = ContextAI().game_graph().header().level(ContextAI().game_graph().vertex(gid)->level_id()).name();
			m_cached.m_graphID = gid;
		}
		else if (!ContextAI().game_graph().valid_vertex_id(gid))
		{
			m_cached.m_LevelName = Level().name();
		}
	}
	else
	{
		m_cached.m_LevelName = Level().name();
	}
}

bool CMapLocation::Update() //returns actual
{
	if (!m_owner_resolved)
	{
		m_owner_resolved = true;
		if (m_owner_se_object == nullptr && !IsUserDefined() && ContextAI().get_alife() != nullptr && ContextAI().alife().initialized())
			m_owner_se_object = ContextAI().alife().objects().object(m_objectID, true);
	}
	if (m_cached.m_updatedFrame == Device.dwFrame)
		return true;

	if(	m_flags.test(eTTL) )
	{
		if( m_actual_time < Device.dwTimeGlobal)
		{
			m_cached.m_Actuality		= false;
			m_cached.m_updatedFrame		= Device.dwFrame;
			return						m_cached.m_Actuality;
		}
	}

	CObject* pObject					= Level().Objects.net_Find(m_objectID);
	
	if (m_owner_se_object || (!IsGameTypeSingle() && pObject) )
	{
		m_cached.m_Actuality			= true;
		if(IsGameTypeSingle())
			CalcLevelName				();

		CalcPosition					();
	}
	else if (IsUserDefined())
		m_cached.m_Actuality = true;
	else
		m_cached.m_Actuality = false;

	m_cached.m_updatedFrame				= Device.dwFrame;
	return								m_cached.m_Actuality;
}

extern xr_vector<CLevelChanger*>	g_lchangers;
xr_vector<u32> map_point_path;

void CMapLocation::UpdateSpot(CUICustomMap* map, CMapSpot* sp )
{
	if( map->MapName() == GetLevelName() )
	{
		if (!IsUserDefined())
		{
			bool b_alife = !!ContextAI().get_alife();
			if (b_alife && m_owner_se_object != nullptr && m_flags.test(eHideInOffline) && !m_owner_se_object->m_bOnline)
			{
				return;
			}

			if (b_alife && m_owner_se_object != nullptr && m_owner_se_object->m_flags.test(CSE_ALifeObject::flVisibleForMap) == false)
			{
				return;
			}
		}

		bool border_show = false;
		if (CGameTask* ml_task = Level().GameTaskManager()->HasGameTask(this, true))
		{
			CGameTask* storyTask = Level().GameTaskManager()->ActiveTask(eTaskTypeStoryline);
			CGameTask* additionalTask = Level().GameTaskManager()->ActiveTask(eTaskTypeAdditional);
			border_show = ml_task == storyTask || ml_task == additionalTask;
		}
		else if (IsUserDefined())
		{
			border_show = Level().MapManager().IsUserNavigationLocation(this);
		}

		if (m_minimap_spot)
		{
			m_minimap_spot->show_static_border(border_show);
		}
		if (m_level_spot)
		{
			m_level_spot->show_static_border(border_show);
		}
		if (m_complex_spot)
		{
			m_complex_spot->show_static_border(border_show);
		}

		//update spot position
		Fvector2 position	= GetPosition();

		m_position_on_map	= map->ConvertRealToLocal(position, (map->Heading())?false:true); //for visibility calculating

		sp->SetWndPos		(m_position_on_map);

		Frect wnd_rect		= sp->GetWndRect();

		if (map->IsRectVisible(wnd_rect))
		{
			if (!IsUserDefined())
			{
				//update heading if needed
				if (sp->Heading() && !sp->GetConstHeading())
				{
					Fvector2 dir_global = CalcDirection();
					float h = dir_global.getH();
					float h_ = map->GetHeading() + h;
					sp->SetHeading(h_);
				}
			}
			map->AttachChild(sp);
		}
		//update heading if needed
		if (map->Heading())
		{
			// Fixed-heading spots (level changers, etc.) must rotate with the map so that
			// their world direction stays stable; dynamic spots follow their object.
			if (sp->Heading())
			{
				const float h = sp->GetConstHeading() ? sp->GetConstHeadingAngle() : CalcDirection().getH(); 
				sp->SetHeading(map->GetHeading() + h);
			}
			Fvector2 tmp = m_position_on_map;
			m_position_on_map = map->ConvertRealToLocal(position, true);
			sp->SetWndPos(m_position_on_map);
			m_position_on_map = tmp;
		}
		CMapSpot* s = GetSpotBorder(sp);
		if (s && map->IsRectVisible(wnd_rect))
		{
			s->SetWndPos(sp->GetWndPos());
			map->AttachChild(s);
		}

		if(GetSpotPointer(sp) && map->NeedShowPointer(wnd_rect))
			UpdateSpotPointer( map, GetSpotPointer(sp));
	}
	else if ( Level().name() == map->MapName() && GetSpotPointer(sp) )
	{
		GameGraph::_GRAPH_ID		dest_graph_id;

		if (!IsUserDefined() && m_owner_se_object != nullptr)
		{
			dest_graph_id = m_owner_se_object->m_tGraphID;
		}
		else
		{
			dest_graph_id = m_cached.m_graphID;
		}

		map_point_path.clear();

		VERIFY( Actor() );
		bool res = ContextAI().game_graph().Search(Actor()->ai_location().game_vertex_id(),dest_graph_id, map_point_path,&Actor()->locations().vertex_types());

		if ( res )
		{
			xr_vector<u32>::reverse_iterator it = map_point_path.rbegin();
			xr_vector<u32>::reverse_iterator it_e = map_point_path.rend();

			xr_vector<CLevelChanger*>::iterator lit = g_lchangers.begin();
			//xr_vector<CLevelChanger*>::iterator lit_e = g_lchangers.end();
			bool bDone						= false;
			//for(; (it!=it_e)&&(!bDone) ;++it){
			//	for(lit=g_lchangers.begin();lit!=lit_e; ++lit){

			//		if((*it)==(*lit)->ai_location().game_vertex_id() )
			//		{
			//			bDone = true;
			//			break;
			//		}

			//	}
			//}
			static bool bbb = false;
			if(!bDone&&bbb)
			{
				Msg("! Error. Path from actor to selected map spot does not contain level changer :(");
				Msg("Path:");
				xr_vector<u32>::iterator it_			= map_point_path.begin();
				xr_vector<u32>::iterator it_e_		= map_point_path.end();
				for(; it_!=it_e_;++it_){
					//					Msg("%d-%s",(*it),ContextAI().game_graph().vertex(*it));
					Msg("[%d] level[%s]",(*it_),*ContextAI().game_graph().header().level(ContextAI().game_graph().vertex(*it_)->level_id()).name());
				}
				Msg("- Available LevelChangers:");
				xr_vector<CLevelChanger*>::iterator lit_,lit_e;
				lit_e							= g_lchangers.end();
				for(lit_=g_lchangers.begin();lit_!=lit_e; ++lit_){
					GameGraph::_GRAPH_ID gid = (*lit_)->ai_location().game_vertex_id();
					Msg("[%d]",gid);
					Fvector p = ContextAI().game_graph().vertex(gid)->level_point();
					Msg("lch_name=%s pos=%f %f %f",*ContextAI().game_graph().header().level(ContextAI().game_graph().vertex(gid)->level_id()).name(), p.x, p.y, p.z);
				}


			};
			if(bDone)
			{
				Fvector2 position;
				position.set			((*lit)->Position().x, (*lit)->Position().z);
				m_position_on_map		= map->ConvertRealToLocal(position, false);
				UpdateSpotPointer		(map, GetSpotPointer(sp));
			}
			else
			{
				xr_vector<u32>::reverse_iterator it_ = map_point_path.rbegin();
				xr_vector<u32>::reverse_iterator it_e_ = map_point_path.rend();
				for(; (it_!=it_e_)&&(!bDone) ;++it_)
				{
					if(*ContextAI().game_graph().header().level(ContextAI().game_graph().vertex(*it_)->level_id()).name()==Level().name())
						break;
				}
				if(it_!=it_e_)
				{
					Fvector p = ContextAI().game_graph().vertex(*it_)->level_point();
					if(Actor()->Position().distance_to_sqr(p)>45.0f*45.0f)
					{
						Fvector2 position;
						position.set			(p.x, p.z);
						m_position_on_map		= map->ConvertRealToLocal(position, false);
						UpdateSpotPointer		(map, GetSpotPointer(sp));
					}
				}
			}
		}
	}


}

void CMapLocation::UpdateSpotPointer(CUICustomMap* map, CMapSpotPointer* sp)
{
	if(sp->GetParent()) 
		return ;// already is child

	float		heading;
	Fvector2	pointer_pos;

	if (map->GetPointerTo(m_position_on_map, sp->GetWidth() / 2, pointer_pos, heading))
	{
		sp->SetWndPos(pointer_pos);
		sp->SetHeading(heading);

		map->AttachChild(sp);

		Fvector2 LocalPosition = m_position_on_map;
		Frect WorldBounds = map->BoundRect();
		if (map->Heading())
		{
			// Visibility coordinates are rotated, but do not include the drawing
			// aspect correction. Undo that rotation before converting to meters.
			const Fvector2 Pivot = map->GetStaticItem()->GetHeadingPivot();
			LocalPosition.sub(Pivot);
			const float CosHeading = std::cos(map->GetHeading());
			const float SinHeading = std::sin(map->GetHeading());
			const float LocalX = LocalPosition.x;
			LocalPosition.x = LocalX * CosHeading - LocalPosition.y * SinHeading;
			LocalPosition.y = LocalPosition.y * CosHeading + LocalX * SinHeading;
			LocalPosition.add(Pivot);
		}
		else
		{
			WorldBounds.x1 /= CHudPdaAnimator::GetPDAScreen_kx();
			WorldBounds.x2 /= CHudPdaAnimator::GetPDAScreen_kx();
		}
		Fvector2 tt = map->ConvertLocalToReal(LocalPosition, WorldBounds);
		Fvector ttt;
		ttt.set(tt.x, 0.0f, tt.y);

		float dist_to_target = Level().CurrentEntity()->Position().distance_to(ttt);
		CGameTask* task = Level().GameTaskManager()->HasGameTask(this, true);
		if (task || Level().MapManager().IsUserNavigationLocation(this))
		{
			map->SetPointerDistance(dist_to_target);
		}

		u32 clr = sp->GetTextureColor();
		u32 a = 0xff;
		if (dist_to_target >= 0.0f && dist_to_target < 10.0f)
			a = 255;
		else
			if (dist_to_target >= 10.0f && dist_to_target < 50.0f)
				a = 200;
			else
				if (dist_to_target >= 50.0f && dist_to_target < 100.0f)
					a = 150;
				else
					a = 100;

		sp->SetTextureColor(subst_alpha(clr, a));
	}
}

void CMapLocation::UpdateMiniMap(CUICustomMap* map)
{
	CMapSpot* sp = m_minimap_spot;
	if(!sp) return;
	if(SpotEnabled())
		UpdateSpot(map, sp);

}

void CMapLocation::UpdateLevelMap(CUICustomMap* map)
{
	CComplexMapSpot* csp = m_complex_spot;
	if ( csp && SpotEnabled() )
	{
		UpdateSpot(map, csp);
		return;
	}

	CMapSpot* sp = m_level_spot;
	if ( sp && SpotEnabled() )
	{
		UpdateSpot(map, sp);
	}
}


void CMapLocation::save(IWriter &stream)
{
	stream.w_stringZ(m_hint);
	stream.w_u32	(m_flags.flags);
	stream.w_stringZ(m_owner_task_id);

	if (IsUserDefined())
	{
		save_data(m_cached.m_LevelName, stream);
		save_data(m_cached.m_Position, stream);
		save_data(m_cached.m_graphID, stream);
	}
}

void CMapLocation::load(IReader &stream)
{
	xr_string		str;
	stream.r_stringZ(str);
	SetHint			(str.c_str());
	m_flags.flags	= stream.r_u32	();

	stream.r_stringZ(str);
	m_owner_task_id	= str.c_str();

	if (IsUserDefined())
	{
		load_data(m_cached.m_LevelName, stream);
		load_data(m_cached.m_Position, stream);
		load_data(m_cached.m_graphID, stream);

		m_position_on_map = m_cached.m_Position;
		m_position_global.set(m_position_on_map.x, 0.f, m_position_on_map.y);
	}
}

void CMapLocation::serialize(ISaveObject& Object)
{
	BEGIN_CHUNK(Object, "CMapLocation")
	{
		if (Object.IsSave())
		{
			Object << m_hint;
		} else
		{
			xr_string str;
			Object << str;
			SetHint(str.c_str());
		}
		Object << m_flags << m_owner_task_id;
		if (IsUserDefined())
		{
			BEGIN_CHUNK(Object, "CMapLocation::UserDefined")
			{
				Object << m_cached.m_LevelName << m_cached.m_Position << m_cached.m_graphID;
				if (!Object.IsSave())
				{
					m_position_on_map = m_cached.m_Position;
					m_position_global.set(m_position_on_map.x, 0.f, m_position_on_map.y);
				}
			}
		}
	}
}

void CMapLocation::SetHint(const shared_str& hint)		
{
	if ( hint == "disable_hint" )
	{
		m_flags.set(eHintEnabled, false);
		m_hint		= "" ;
		return;
	}
	m_hint = hint;
}

Fvector2 CMapLocation::SpotSize()
{
	return m_level_spot->GetWndSize();
}

const char* CMapLocation::GetHint()
{
	if ( !HintEnabled() ) 
	{
		return nullptr;
	}
	return g_pStringTable->ParseStringFromScript(m_hint).c_str();
};

CMapSpotPointer* CMapLocation::GetSpotPointer(CMapSpot* sp)
{
	R_ASSERT( sp );
	if ( !PointerEnabled() )
	{
		return nullptr;
	}
	if ( sp == m_level_spot)
	{
		return m_level_spot_pointer;
	}
	else if ( sp == m_minimap_spot)
	{
		return m_minimap_spot_pointer;
	}
	else if ( sp == m_complex_spot)
	{
		return m_complex_spot_pointer;
	}

	return nullptr;
}

CMapSpot* CMapLocation::GetSpotBorder(CMapSpot* sp)
{
	R_ASSERT(sp);
	if ( PointerEnabled() )
	{
		if( sp == m_level_spot )
		{
			if ( nullptr == m_level_map_spot_border )
			{
				m_level_map_spot_border			= new CMapSpot(this);
				m_level_map_spot_border->Load	(g_uiSpotXml,m_spot_border_names[0].c_str(), CHudPdaAnimator::GetPDAScreen_kx());
			}
			return m_level_map_spot_border;
		}
		else if( sp == m_minimap_spot )
		{
			if ( nullptr == m_mini_map_spot_border )
			{
				m_mini_map_spot_border			= new CMapSpot(this);
				m_mini_map_spot_border->Load	(g_uiSpotXml,m_spot_border_names[2].c_str(), UI().get_current_kx());
			}
			return m_mini_map_spot_border;
		}
		else if( sp == m_complex_spot )
		{
			if ( nullptr == m_complex_spot_border )
			{
				m_complex_spot_border			= new CMapSpot(this);
				m_complex_spot_border->Load		(g_uiSpotXml,m_spot_border_names[4].c_str(), CHudPdaAnimator::GetPDAScreen_kx());
			}
			return m_complex_spot_border;
		}
	}
	else
	{// inactive state
		if ( sp == m_level_spot )
		{
			if ( nullptr == m_level_map_spot_border_na && m_spot_border_names[1].size() )
			{
				m_level_map_spot_border_na			= new CMapSpot(this);
				m_level_map_spot_border_na->Load	(g_uiSpotXml,m_spot_border_names[1].c_str(), CHudPdaAnimator::GetPDAScreen_kx());
			}
			return m_level_map_spot_border_na;
		}
		else if ( sp == m_minimap_spot )
		{
			if ( nullptr == m_mini_map_spot_border_na && m_spot_border_names[3].size() )
			{
				m_mini_map_spot_border_na			= new CMapSpot(this);
				m_mini_map_spot_border_na->Load		(g_uiSpotXml,m_spot_border_names[3].c_str(), UI().get_current_kx());
			}
			return m_mini_map_spot_border_na;
		}
		else if ( sp == m_complex_spot )
		{
			if ( nullptr == m_complex_spot_border_na && m_spot_border_names[5].size() )
			{
				m_complex_spot_border_na			= new CMapSpot(this);
				m_complex_spot_border_na->Load		(g_uiSpotXml,m_spot_border_names[5].c_str(), CHudPdaAnimator::GetPDAScreen_kx());
			}
			return m_complex_spot_border_na;
		}
	}

	return nullptr;
}


CRelationMapLocation::CRelationMapLocation(const shared_str& type, ALife::_OBJECT_ID object_id, ALife::_OBJECT_ID pInvOwnerActorID, CAI_Space* aiSpace)
:CMapLocation(*type,object_id, false, aiSpace)
{
	m_curr_spot_name	= type;
	m_pInvOwnerActorID	= pInvOwnerActorID;
	m_b_visible			= false;
	m_b_minimap_visible	= true;
	m_b_levelmap_visible= true;
}

CRelationMapLocation::~CRelationMapLocation			()
{}

xr_vector<CMapLocation*> find_locations_res;

bool CRelationMapLocation::Update()
{
	if (m_owner_se_object != nullptr && (g_ai_space == nullptr || ContextAI().get_alife() == nullptr))
	{
		return true;
	}
	if (false==inherited::Update() ) return false;
	
	bool bAlive = true;
	m_last_relation = ALife::eRelationTypeFriend;

	if(m_owner_se_object)
	{
		CSE_ALifeTraderAbstract*	pEnt = nullptr;
		CSE_ALifeTraderAbstract*	pAct = nullptr;
		pEnt = smart_cast<CSE_ALifeTraderAbstract*>(m_owner_se_object);
		pAct = smart_cast<CSE_ALifeTraderAbstract*>(ContextAI().alife().objects().object(m_pInvOwnerActorID,true));
		if(!pEnt || !pAct)	
			return false;

		m_last_relation =  RELATION_REGISTRY().GetRelationType(pEnt, pAct);
		CSE_ALifeCreatureAbstract*		pCreature = smart_cast<CSE_ALifeCreatureAbstract*>(m_owner_se_object);
		if(pCreature) //maybe trader ?
			bAlive = pCreature->g_Alive		();
	}
	else
	{
		CInventoryOwner* pEnt = nullptr;
		CInventoryOwner* pAct = nullptr;

		CObject* finded_object = Level().Objects.net_Find(m_objectID);
		pEnt = finded_object != nullptr ? finded_object->cast_inventory_owner() : nullptr;

		finded_object = Level().Objects.net_Find(m_pInvOwnerActorID);
		pAct = finded_object != nullptr ? finded_object->cast_inventory_owner() : nullptr;

		if(!pEnt || !pAct)	
			return false;

		m_last_relation =  RELATION_REGISTRY().GetRelationType(pEnt, pAct);
		CEntityAlive* pEntAlive = pEnt != nullptr ? pEnt->cast_entity_alive() : nullptr;
		if(pEntAlive)
			bAlive = !!pEntAlive->g_Alive		();
	}
	shared_str sname;

	if(bAlive==false)
		sname = "deadbody_location";
	else
		sname = RELATION_REGISTRY().GetSpotName(m_last_relation);

	if(m_curr_spot_name != sname){
		LoadSpot(*sname, true);
		m_curr_spot_name = sname;
	}
// update visibility
	bool vis_res = true;
	if(m_last_relation==ALife::eRelationTypeEnemy || m_last_relation==ALife::eRelationTypeWorstEnemy)
	{
		CObject* _object_ = Level().Objects.net_Find(m_objectID);
		if(_object_)
		{
			CEntityAlive* ea = _object_->cast_entity_alive();
			if(ea&&!ea->g_Alive()) 
				vis_res =  true;	
			else
			{
				const CGameObject* pObj = _object_->cast_game_object();
				CObject* finded_object = Level().Objects.net_Find(m_pInvOwnerActorID);

				CActor* pAct = finded_object != nullptr ? finded_object->cast_actor() : nullptr;
				CHelmet* helm = pAct->GetHelmet();

				if(helm && helm->m_fShowNearestEnemiesDistance)
				{
					if(pAct->Position().distance_to(pObj->Position()) < helm->m_fShowNearestEnemiesDistance)
						vis_res = true;
					else
						vis_res = Actor()->memory().visual().visible_now(pObj);
				}
				else
					vis_res = Actor()->memory().visual().visible_now(pObj);
			}
		}
		else
			vis_res = false;
	}

	if(bAlive==false)
	{
		CObject* _object_ = Level().Objects.net_Find(m_objectID);
		if(_object_)
		{
			const CGameObject* pObj = _object_->cast_game_object();
			CObject* finded_object = Level().Objects.net_Find(m_pInvOwnerActorID);
			CActor* pAct = finded_object != nullptr ? finded_object->cast_actor() : nullptr;

			if(abs(pObj->Position().y-pAct->Position().y)<3.0f)
				vis_res = true;
			else
				vis_res = false;
		}
		else
			vis_res = false;
	}
	
	if(m_b_visible==false && vis_res==true)
		m_minimap_spot->ResetXformAnimation();

	m_b_visible = vis_res;	

	if(m_b_visible)
	{
		m_b_minimap_visible		= true;
		m_b_levelmap_visible	= true;

		if (Level().MapManager().GetMapLocationsForObject(m_objectID, find_locations_res) )
		{
			xr_vector<CMapLocation*>::iterator it = find_locations_res.begin();
			xr_vector<CMapLocation*>::iterator it_e = find_locations_res.end();
			for(;it!=it_e;++it)
			{
				CMapLocation* ml = (*it);
				if(ml==this)
					continue;

				m_b_minimap_visible	= m_b_minimap_visible && (ml->MiniMapSpot()==nullptr);
				m_b_levelmap_visible= m_b_levelmap_visible && (ml->LevelMapSpot()==nullptr);
			}
			
		}

	}

	return true;
}

void CRelationMapLocation::UpdateMiniMap(CUICustomMap* map)
{
	if(IsVisible() && m_b_minimap_visible)
		inherited::UpdateMiniMap		(map);
}

void CRelationMapLocation::UpdateLevelMap(CUICustomMap* map)
{
	if(IsVisible() && m_b_levelmap_visible)
		inherited::UpdateLevelMap		(map);
}

#ifdef DEBUG
void CRelationMapLocation::Dump							()
{
	inherited::Dump();
	Msg("--CRelationMapLocation m_curr_spot_name=[%s]",*m_curr_spot_name);
}
#endif

void CMapLocation::HighlightSpot(bool state, const Fcolor& color)
{
	CUIStatic* st = smart_cast<CUIStatic*>(m_level_spot);
	if (state)
	{
		u32 clr = color_rgba((u32)color.r, (u32)color.g, (u32)color.b, (u32)color.a);
		st->SetTextureColor(clr);
	}
	else
	{
		if (st->GetTextureColor() != 0xffffffff)
			st->SetTextureColor(0xffffffff);
	}
}

const shared_str& CMapLocation::GetCompassTexture() const
{
	if (m_hasCompassOverride)
	{
		return m_compassOverrideTexture.size() > 0 ? m_compassOverrideTexture : m_compass_spot_texture;
	}
	return m_compass_spot_texture;
}

Fvector2 CMapLocation::GetCompassSize() const
{
	if (m_hasCompassOverride && m_compassOverrideSize.magnitude() > 0.0f)
	{
		return m_compassOverrideSize;
	}
	return m_compass_spot_size;
}

u32 CMapLocation::GetCompassColor() const
{
	return (m_hasCompassOverride && m_compassOverrideColor != 0) ? 
		m_compassOverrideColor : m_compass_spot_color;
}

float CMapLocation::GetCompassOffsetX() const
{
	return m_hasCompassOverride ? m_compassOverrideOffsetX : 0.0f;
}

float CMapLocation::GetCompassOffsetY() const
{
	return m_hasCompassOverride ? m_compassOverrideOffsetY : 0.0f;
}

float CMapLocation::GetCompassMaxDist() const
{
	return m_hasCompassOverride ? m_compassOverrideMaxDist : 0.0f;
}

EVTextAlignment CMapLocation::GetCompassVertAlign() const
{
	return m_hasCompassOverride ? m_compassOverrideVertAlign : valCenter;
}
