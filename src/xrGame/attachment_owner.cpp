////////////////////////////////////////////////////////////////////////////
//	Module 		: attachment_owner.cpp
//	Created 	: 12.02.2004
//  Modified 	: 12.02.2004
//	Author		: Dmitriy Iassenev
//	Description : Attachment owner
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "attachment_owner.h"
#include "attachable_item.h"
#include "../Include/xrRender/Kinematics.h"
#include "inventory_item.h"
#include "PhysicsShellHolder.h"

CAttachmentOwner::~CAttachmentOwner()
{}

void CAttachmentOwner::reload(const char* section)
{
	if (!pSettings->line_exist(section, "attachable_items"))
	{
		m_attach_item_sections.clear();
		return;
	}

	const char* attached_sections = pSettings->r_string(section, "attachable_items");
	u32 item_count = _GetItemCount(attached_sections);
	string256 current_item_section = {};
	m_attach_item_sections.resize(item_count);
	for (u32 i = 0; i < item_count; ++i)
	{
		m_attach_item_sections[i] = _GetItem(attached_sections, i, current_item_section);
	}
}

void CAttachmentOwner::reinit()
{
	VERIFY(m_attached_objects.empty());
}

void CAttachmentOwner::net_Destroy()
{
#ifdef DEBUG
	if (!attached_objects().empty())
	{
		Msg("Object %s has attached items :", cast_game_object()->cName().c_str());
	}
#endif
	R_ASSERT(attached_objects().empty());
}

void CAttachmentOwner::renderable_Render()
{
	for (CAttachableItem* item : m_attached_objects)
	{
		item->renderable_Render();
	}
}

void AttachmentCallback(IKinematics* tpKinematics)
{
	CObject* callback = static_cast<CObject*>(tpKinematics->GetUpdateCallbackParam());
	CGameObject* game_object = callback != nullptr ? callback->cast_game_object() : nullptr;
	VERIFY(game_object);

	CAttachmentOwner* attachment_owner = game_object != nullptr ? game_object->cast_attachment_owner() : nullptr;
	VERIFY(attachment_owner);

	if (game_object == nullptr)
	{
		R_ASSERT(game_object);
		return;
	}

	IKinematics* kinematics = PKinematics(game_object->Visual());

	for (const CAttachableItem* it : attachment_owner->attached_objects())
	{
		Fmatrix bone_mtx;
		kinematics->Bone_GetAnimPos(bone_mtx, it->bone_id(), u8(-1), false);
		it->item().object().XFORM().mul_43(bone_mtx, it->offset());
		it->item().object().XFORM().mulA_43(game_object->XFORM());
	}
}

void CAttachmentOwner::attach(CInventoryItem* inventory_item)
{
	//xr_vector<CAttachableItem*>::const_iterator	I = m_attached_objects.begin();
	//xr_vector<CAttachableItem*>::const_iterator	E = m_attached_objects.end();
	//for (; I != E; ++I)
	for (const CAttachableItem* item : m_attached_objects)
	{
		if (item->item().object().ID() == inventory_item->object().ID())
		{
			return; //already attached, fake, I'll repair It
		}
	}

	if (can_attach(inventory_item))
	{
		CAttachableItem* attachable_item = inventory_item->cast_attachable_item();
		VERIFY(attachable_item);

		CGameObject* game_object = cast_game_object();
		VERIFY(game_object && game_object->Visual());

		IKinematics::CallbackGuard Guard(PKinematics(game_object->Visual()));
		if (m_attached_objects.empty())
		{
			game_object->add_visual_callback(AttachmentCallback);
		}

		attachable_item->set_bone_id(PKinematics(game_object->Visual())->LL_BoneID(attachable_item->bone_name()));
		m_attached_objects.push_back(inventory_item->cast_attachable_item());

		inventory_item->object().setVisible(true);
		attachable_item->afterAttach();
	}
}

void CAttachmentOwner::detach(CInventoryItem* inventory_item)
{
	auto* Owner = cast_game_object();
	IKinematics::CallbackGuard Guard(Owner ? PKinematics(Owner->Visual()) : nullptr);
	xr_vector<CAttachableItem*>::iterator I = m_attached_objects.begin();
	xr_vector<CAttachableItem*>::iterator E = m_attached_objects.end();
	for (; I != E; ++I)
	{
		if ((*I)->item().object().ID() == inventory_item->object().ID())
		{
			CAttachableItem* ai = *I;
			m_attached_objects.erase(I);
			ai->afterDetach();

			if (m_attached_objects.empty())
			{
				VERIFY(Owner && Owner->Visual());
				Owner->remove_visual_callback(AttachmentCallback);

				inventory_item->object().setVisible(false);
			}
			break;
		}
	}
}

bool CAttachmentOwner::attached(const CInventoryItem* inventory_item) const
{
	return (attachedItem(inventory_item->object().ID()) != nullptr);
}

bool  CAttachmentOwner::attached(shared_str sect_name) const
{
	return (attachedItem(sect_name) != nullptr);
}

bool CAttachmentOwner::can_attach(const CInventoryItem* inventory_item) const
{
	PIItem cast_piitem = const_cast<PIItem>(inventory_item);
	const CAttachableItem* item = cast_piitem != nullptr ? cast_piitem->cast_attachable_item() : nullptr;
	if (item == nullptr || !item->enabled() || !item->can_be_attached())
	{
		return false;
	}

	//можно ли присоединять объекты такого типа
	if (m_attach_item_sections.end() == std::find(m_attach_item_sections.begin(), m_attach_item_sections.end(), inventory_item->object().cNameSect()))
	{
		return false;
	}

	//если уже есть присоединненый объет такого типа 
	if (attached(inventory_item->object().cNameSect()))
	{
		return false;
	}

	return true;
}

void CAttachmentOwner::reattach_items()
{
	CGameObject* game_object = cast_game_object();
	VERIFY(game_object && game_object->Visual());

	IKinematics::CallbackGuard Guard(PKinematics(game_object->Visual()));
	for (CAttachableItem* attachable_item : m_attached_objects)
	{
		attachable_item->set_bone_id(PKinematics(game_object->Visual())->LL_BoneID(attachable_item->bone_name()));
	}
}

CAttachableItem* CAttachmentOwner::attachedItem(CLASS_ID clsid) const
{
	for (CAttachableItem* attachable_item : m_attached_objects)
	{
		if (attachable_item->item().object().CLS_ID == clsid)
		{
			return attachable_item;
		}
	}

	return nullptr;
}

CAttachableItem* CAttachmentOwner::attachedItem(u16 id) const
{
	for (CAttachableItem* attachable_item : m_attached_objects)
	{
		if (attachable_item->item().object().ID() == id)
		{
			return attachable_item;
		}
	}

	return nullptr;
}

CAttachableItem* CAttachmentOwner::attachedItem(shared_str& section) const
{
	for (CAttachableItem* attachable_item : m_attached_objects)
	{
		if (!xr_strcmp(attachable_item->item().object().cNameSect(), section) && !attachable_item->item().IsInvalid())
		{
			return attachable_item;
		}
	}

	return nullptr;
}
