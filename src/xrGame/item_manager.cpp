////////////////////////////////////////////////////////////////////////////
//	Module 		: item_manager.cpp
//	Created 	: 27.12.2003
//  Modified 	: 27.12.2003
//	Author		: Dmitriy Iassenev
//	Description : Item manager
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "item_manager.h"
#include "inventory_item.h"
#include "Creature.h"
#include "ai_object_location.h"
#include "level_graph.h"
#include "restricted_object.h"
#include "movement_manager.h"
#include "ai_space.h"
#include "ai/stalker/ai_stalker.h"
#include "stalker_movement_manager_smart_cover.h"
#include "restricted_object.h"
#include "memory_manager.h"
#include "enemy_manager.h"

CItemManager::CItemManager			(CCreature *object)
{
	VERIFY					(object);
	m_object				= object;

	m_stalker				= m_object->cast_stalker();
}

bool CItemManager::is_useful		(const CGameObject *object) const
{
	return					(m_object->useful(this,object));
}

bool CItemManager::ShouldCheckAccessibility() const
{
	return !m_stalker || !m_stalker->memory().enemy().selected();
}

bool CItemManager::IsAccessible(const CGameObject* Object) const
{
	if (Object == nullptr || !ai().get_level_graph())
		return false;

	const u32 LevelVertexId = Object->ai_location().level_vertex_id();
	if (!ai().level_graph().valid_vertex_id(LevelVertexId))
		return false;

	if (!ShouldCheckAccessibility())
		return true;

	if (!m_object->movement().restrictions().accessible(Object->Position()))
		return false;

	if (!m_object->movement().restrictions().accessible(LevelVertexId))
		return false;

	if (m_stalker != nullptr)
	{
		const CInventoryItem* InventoryItem = const_cast<CGameObject*>(Object)->cast_inventory_item();
		if (InventoryItem != nullptr && !m_stalker->movement().restrictions().accessible(InventoryItem->object().Position()))
			return false;
	}

	return true;
}

bool CItemManager::useful			(const CGameObject *object) const
{
	if (object->getDestroy())
		return false;

	if (!object->getEnabled())
		return false;

	// FX: чзнх
	//if (!&object->ai_location())
	//	return false;

	if (!inherited::is_useful(object))
		return false;

	if (m_object->getDestroy())
		return false;

	// we do not want to keep in memory attached objects
	if (m_object->H_Parent())
		return false;

	auto gameObject = const_cast<CGameObject*>(object);
	if (!gameObject || !gameObject->UsedAI_Locations())
		return false;

	const CInventoryItem* inventory_item = gameObject->cast_inventory_item();
	if (!inventory_item || !inventory_item->useful_for_NPC())
		return (false);

	if (m_stalker && !m_stalker->can_take(inventory_item))
		return (false);

	if (!IsAccessible(object))
		return (false);

	if ( !ai().level_graph().inside( object->ai_location().level_vertex_id(), inventory_item->object().Position()) )
		return				(false);

	return					(true);
}

float CItemManager::do_evaluate		(const CGameObject *object) const
{
	if (ShouldCheckAccessibility() && !IsAccessible(object))
		return flt_max;

	return					(m_object->evaluate(this,object));
}

float CItemManager::evaluate		(const CGameObject *object) const
{
	CGameObject* GO = const_cast<CGameObject*>(object);
	const CInventoryItem	*inventory_item = GO ? GO->cast_inventory_item() : NULL;
	VERIFY					(inventory_item);
	VERIFY					(inventory_item->useful_for_NPC());
	return					(1000000.f - (float)inventory_item->Cost());
}

void CItemManager::update()
{
	PROF_EVENT("Memory Manager/items::update")

	if (ShouldCheckAccessibility())
	{
		auto IsNotAccessibleLambda = [this](const CGameObject* Object)
		{
			return !IsAccessible(Object);
		};
		m_objects.erase(std::remove_if(m_objects.begin(), m_objects.end(), IsNotAccessibleLambda), m_objects.end());
	}

	inherited::update		();

	VERIFY3					(
		!selected() ||
		!ShouldCheckAccessibility() ||
		IsAccessible(selected()),
		*m_object->cName(),
		selected() ? *selected()->cName() : "<no selected item>"
	);
}

void CItemManager::remove_links		(CObject *object)
{
	// since we use no members in CGameObject during search,
	// we just use the pinter itself, we can just statically cast object
	OBJECTS::iterator		I = std::find(m_objects.begin(),m_objects.end(), object->cast_game_object());
	if (I != m_objects.end())
		m_objects.erase		(I);

	if (m_selected && (m_selected->ID() == object->ID()))
		m_selected			= 0;
}

void CItemManager::on_restrictions_change	()
{
	if (!m_selected)
		return;

	if (!m_object->movement().restrictions().accessible(m_selected->ai_location().level_vertex_id())) {
		m_selected			= 0;
		return;
	}

	if (m_object->movement().restrictions().accessible(m_selected->Position()))
		return;

	m_selected				= 0;
}
