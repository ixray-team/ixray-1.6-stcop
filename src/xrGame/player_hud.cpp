#include "StdAfx.h"
#include "player_hud.h"
#include "PlayerHudUtils.h"
#include <algorithm>
#include "WatchDevice/WatchDevice.h"
#include "HudItem.h"
#include "Actor.h"
#include "physic_item.h"
#include "ActorEffector.h"
#include "../xrEngine/IGame_Persistent.h"
#include "InertionData.h"
#include "CharacterPhysicsSupport.h"
#include "PHMovementControl.h"
#include "Inventory.h"
#include "WeaponBinoculars.h"
#include "WeaponPistol.h"
#include "../xrEngine/GameMtlLib.h"

player_hud* g_player_hud = nullptr;
player_hud* g_player_hud2 = nullptr;

Fvector _ancor_pos;
Fvector _wpn_root_pos;
extern float AnimatorHideSpeedFactor;
extern bool g_camera_anims;

float CalcMotionSpeed(const shared_str& anim_name)
{
	if (!IsGameTypeSingle() && (anim_name == "anm_show" || anim_name == "anm_hide"))
	{
		return 2.0f;
	}
	else if (CActor* Actor = (Level().CurrentControlEntity() != nullptr ? Level().CurrentControlEntity()->cast_actor() : nullptr); Actor && Actor->HudAnimator()->TargetAnimator())
	{
		return AnimatorHideSpeedFactor;
	}
	else
	{
		return 1.0f;
	}
}

player_hud_motion* player_hud_motion_container::find_motion(const shared_str& name)
{
	xr_vector<player_hud_motion>::iterator it = m_anims.begin();
	xr_vector<player_hud_motion>::iterator it_e = m_anims.end();
	for (; it != it_e; ++it)
	{
		const shared_str& s = (true) ? (*it).m_alias_name : (*it).m_base_name;
		if (s == name)
		{
			return &(*it);
		}
	}

	return nullptr;
}

attachable_hud_item_motion* player_hud_motion_container::find_item_motion(const shared_str& name)
{
	xr_vector<attachable_hud_item_motion>::iterator it = m_item_anims.begin();
	xr_vector<attachable_hud_item_motion>::iterator it_e = m_item_anims.end();
	for (; it != it_e; ++it)
	{
		const shared_str& s = (true) ? (*it).m_alias_name : (*it).m_name;
		if (s == name)
		{
			return &(*it);
		}
	}

	return nullptr;
}

bool player_hud_motion_container::has_motion(const shared_str& name)
{
	return m_names[name];
}

void player_hud_motion_container::load(IKinematicsAnimated* model, const shared_str& sect, IKinematicsAnimated* item_model)
{
	CInifile::Sect& _sect = pSettings->r_section(sect);

	for (const auto& data : _sect.Data)
	{
		xr_string res = data.first.c_str();

		if (strstr(res.c_str(), "anim_") == res.c_str() &&
			res.find_first_of("anim_") != xr_string::npos)
		{
			if (model == g_player_hud->GetModel())
			{
				continue;
			}
			xr_string str = res.substr(5);
			res = "anm_" + str;
		};

		if (strstr(data.first.c_str(), "anm_bp_") == data.first.c_str())
		{
			load_bonepart_motions(item_model, data, sect);
		}
		else if (strstr(res.c_str(), "anm_") == res.c_str())
		{
			// St4lker0k765: little hack for SoC animations
			CInifile::Item itmTemp;
			itmTemp.first = res.c_str();
			itmTemp.second = data.second;

			load_default_motions(model, itmTemp, sect);
		}
	}
}

void player_hud_motion_container::load_default_motions(IKinematicsAnimated* model, const CInifile::Item& data, const shared_str& sect)
{
	player_hud_motion* pm = nullptr;

	string512 buff = {};
	MotionID motion_ID;

	m_names[data.first] = true;
	const shared_str& anm = data.second;
	m_anims.resize(m_anims.size() + 1);
	pm = &m_anims.back();
	pm->m_alias_name = data.first;

	int items_count = _GetItemCount(anm.c_str());
	if (items_count == 1)
	{
		pm->m_base_name = anm;
		pm->m_additional_name = anm;
		pm->m_anim_speed = 1.0f;
	}
	else
	{
		string512 str_item = {};
		_GetItem(anm.c_str(), 0, str_item);
		pm->m_base_name = str_item;

		_GetItem(anm.c_str(), 1, str_item);
		pm->m_additional_name = (strlen(str_item) > 0) ? pm->m_additional_name = str_item : pm->m_base_name;

		_GetItem(anm.c_str(), 2, str_item);
		pm->m_anim_speed = strlen(str_item) > 0 ? atof(str_item) : 1.0f;

		if (items_count > 3)
		{
			for (u32 j = 3; j < items_count; ++j)
			{
				string512 str_item = {};
				_GetItem(anm.c_str(), j, str_item);
				pm->m_bone_parts.push_back(str_item);
			}
		}
	}


	for (u32 i = 0; i <= 8; ++i)
	{
		if (i == 0)
		{
			xr_strcpy(buff, pm->m_base_name.c_str());
		}
		else
		{
			xr_sprintf(buff, "%s%d", pm->m_base_name.c_str(), i);
		}

		motion_ID = model->ID_Cycle_Safe(buff);
		if (!motion_ID.valid() && i == 0)
		{
			motion_ID = model->ID_Cycle_Safe("hand_idle_doun");
			Msg("! motion not found[%s] section [%s]", pm->m_base_name.c_str(), sect.c_str());
		}

		if (motion_ID.valid())
		{
			pm->m_animations.resize(pm->m_animations.size() + 1);
			pm->m_animations.back().mid = motion_ID;
			pm->m_animations.back().name = buff;
		}
	}

	if (pm->m_animations.empty())
	{
		Msg("! motion [%s] of [%s] is not in the model, the motion is skipped", pm->m_base_name.c_str(), sect.c_str());
		m_names[data.first] = false;
		m_anims.pop_back();
	}
}

void player_hud_motion_container::load_bonepart_motions(IKinematicsAnimated* model, const CInifile::Item& data, const shared_str& sect)
{
	if (model == nullptr)
	{
		return;
	}

	attachable_hud_item_motion* ahim = nullptr;

	string512 buff = {};
	MotionID motion_ID;

	m_names[data.first] = true;
	const shared_str& anm = data.second;
	m_item_anims.resize(m_item_anims.size() + 1);
	ahim = &m_item_anims.back();
	ahim->m_alias_name = data.first;

	int items_count = _GetItemCount(anm.c_str());
	if (items_count == 1)
	{
		ahim->m_name = anm;
		ahim->m_anim_speed = 1.0f;
	}
	else
	{
		string512 str_item = {};
		_GetItem(anm.c_str(), 0, str_item);
		ahim->m_name = str_item;

		for (u32 j = 1; j < items_count; ++j)
		{
			string512 str_item = {};
			_GetItem(anm.c_str(), j, str_item);
			ahim->m_bone_parts.push_back(str_item);

			if (std::find(m_banned_bone_parts.begin(), m_banned_bone_parts.end(), str_item) == m_banned_bone_parts.end())
			{
				m_banned_bone_parts.push_back(str_item);
			}
		}

		ahim->m_anim_speed = 1.0f;
	}

	for (u32 i = 0; i <= 8; ++i)
	{
		if (i == 0)
		{
			xr_strcpy(buff, ahim->m_name.c_str());
		}
		else
		{
			xr_sprintf(buff, "%s%d", ahim->m_name.c_str(), i);
		}

		motion_ID = model->ID_Cycle_Safe(buff);
		if (!motion_ID.valid() && i == 0)
		{
			motion_ID = model->ID_Cycle_Safe("idle");
			Msg("! motion not found[%s] section [%s]", ahim->m_name.c_str(), sect.c_str());
		}

		if (motion_ID.valid())
		{
			ahim->m_animations.resize(ahim->m_animations.size() + 1);
			ahim->m_animations.back().mid = motion_ID;
			ahim->m_animations.back().name = buff;
		}
	}

	R_ASSERT2(ahim->m_animations.size(), make_string<const char*>("motion not found [%s]", ahim->m_name.c_str()));
}

Fvector& attachable_hud_item::hands_attach_pos()
{
	return m_measures.m_hands_attach_real[EHudOffsetAxis::eAxisPos];
}

Fvector& attachable_hud_item::hands_attach_rot()
{
	return m_measures.m_hands_attach_real[EHudOffsetAxis::eAxisRot];
}

Fvector& attachable_hud_item::hands_offset_pos()
{
	EHudOffsetType idx = m_parent_hud_item->GetCurrentHudOffsetIdx();
	return m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisPos][idx];
}

Fvector& attachable_hud_item::hands_offset_rot()
{
	EHudOffsetType idx = m_parent_hud_item->GetCurrentHudOffsetIdx();
	return m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisRot][idx];
}

void attachable_hud_item::set_bone_visible(const shared_str& bone_name, bool bVisibility, bool bSilent)
{
	u16  bone_id;
	bool bVisibleNow;
	bone_id			= m_model->LL_BoneID			(bone_name);
	if(bone_id==BI_NONE)
	{
		if(bSilent)	return;
		R_ASSERT2	(0, make_string<const char*>("model [%s] has no bone [%s]",m_visual_name.c_str(), bone_name.c_str()));
	}
	bVisibleNow		= m_model->LL_GetBoneVisible	(bone_id);
	if(bVisibleNow!=bVisibility)
		m_model->LL_SetBoneVisible	(bone_id,bVisibility, false);
}

void attachable_hud_item::update(bool bForce)
{
	if(!bForce && m_upd_firedeps_frame==Device.dwFrame)	return;
	bool isWidescreen = UI().is_widescreen() && !m_model_combined;
	
	if(!!m_measures.m_prop_flags.test(hud_item_measures::e_16x9_mode_now)!=isWidescreen)
	{
		m_measures.load(m_sect_name, m_model, m_model_combined);
	}

	Fvector ypr = m_measures.m_item_attach[EHudOffsetAxis::eAxisRot];
	ypr.mul							(PI/180.f);
	m_attach_offset.setHPB			(ypr.x,ypr.y,ypr.z);
	m_attach_offset.translate_over(m_measures.m_item_attach[EHudOffsetAxis::eAxisPos]);

	m_parent->calc_transform		(m_attach_place_idx, m_attach_offset, m_item_transform, m_model_combined);

	// A device mounted in a vehicle supplies the world transform of its anchor.
	// The HUD keeps working in camera-relative space, so only the position is
	// rebased here; the orientation stays in world axes.
	Fmatrix WorldTransform;
	if (m_parent_hud_item != nullptr && m_parent_hud_item->GetWorldHudTransform(WorldTransform))
	{
		m_item_transform = m_parent->ToHud(WorldTransform);
	}

	m_upd_firedeps_frame			= Device.dwFrame;

	IKinematicsAnimated* ka			=	m_model->dcast_PKinematicsAnimated();
	if(ka)
	{
		ka->UpdateTracks									();
		ka->dcast_PKinematics()->CalculateBones_Invalidate	();
		ka->dcast_PKinematics()->CalculateBones				(true);
	}
}

void attachable_hud_item::update_hud_additional(Fmatrix& trans)
{
	// A world-drawn item has no hand collision box; the car draws and places it.
	if (m_parent_hud_item != nullptr && m_parent_hud_item->UsesWorldHudModel())
	{
		return;
	}

	if (m_parent_hud_item)
	{
		m_parent_hud_item->UpdateHudAdditonal(trans);
	}

	m_collision_box.m_halfsize = m_measures.m_collision_params.obb_scale;
	trans.transform_tiny(m_collision_box.m_translate, m_measures.m_collision_params.obb_pos);
	m_collision_box.m_translate = m_parent->ToWorld(m_collision_box.m_translate);
	m_collision_box.m_rotate.set(trans);

	CDB::COLLIDER xrc;
	xrc.obb_options(CDB::OPT_FULL_TEST);
	xrc.obb_query(Level().ObjectSpace, m_collision_box);

	float nearest_obb_dist = 1000.0f;

	for (CDB::RESULT& result : xrc.r_vec())
	{
		auto& Tris = result.model->get_tris()[result.tris_id];
		SGameMtl* pMtl = GMLib.GetMaterialByIdx(Tris.material);
		if (pMtl && (pMtl->Flags.is(SGameMtl::flPassable) || pMtl->Flags.is(SGameMtl::flActorObstacle)))
		{
			continue;
		}
		
		Fvector verts[3];
		result.ModelWorldTransform.transform_tiny(verts[0], result.model->get_verts()[Tris.verts[0]]);
		result.ModelWorldTransform.transform_tiny(verts[1], result.model->get_verts()[Tris.verts[1]]);
		result.ModelWorldTransform.transform_tiny(verts[2], result.model->get_verts()[Tris.verts[2]]);

		m_collision_box.FindContactsClipping(verts, [](const Fvector& contact, void* user_data)
		{
			float& nearest_obb_dist = *(float*)user_data;
			float to_cam_dist = Device.vCameraPosition.distance_to(contact);
			nearest_obb_dist = std::min(to_cam_dist, nearest_obb_dist);
		}, &nearest_obb_dist);
	}
	clamp(nearest_obb_dist, 0.0f, 1.0f);

	float fContactK = 1.0f - ((nearest_obb_dist - m_measures.m_collision_params.dist_min) / (m_measures.m_collision_params.dist_max - m_measures.m_collision_params.dist_min));

	clamp(fContactK, 0.0f, 1.0f);

	fContactK *= 1.0f - (m_parent->attached_item(0) ? m_parent->attached_item(0)->m_parent_hud_item->GetAimFactor() : 0.0f);

	Fvector fTargetPos = m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eCollision];
	fTargetPos.mul(fContactK);
	Fvector fTargetRot = m_measures.m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eCollision];
	fTargetRot.mul(fContactK);

	m_collision_inertia_pos.spring_inertion(fTargetPos, m_collision_inertia_pos_vel, Device.fTimeDelta,
		m_measures.m_collision_params.stifness, m_measures.m_collision_params.damping);
	m_collision_inertia_rot.spring_inertion(fTargetRot, m_collision_inertia_rot_vel, Device.fTimeDelta,
		m_measures.m_collision_params.stifness, m_measures.m_collision_params.damping);

	Fmatrix hud_collision;
	hud_collision.identity();
	hud_collision.rotateX(m_collision_inertia_rot.x);

	Fmatrix hud_collision_y;
	hud_collision_y.identity();
	hud_collision_y.rotateY(m_collision_inertia_rot.y);
	hud_collision.mulA_43(hud_collision_y);

	Fmatrix hud_collision_z;
	hud_collision_z.identity();
	hud_collision_z.rotateZ(m_collision_inertia_rot.z);
	hud_collision.mulA_43(hud_collision_z);

	hud_collision.translate_over(m_collision_inertia_pos);
	CollisionXform.set(hud_collision);
	trans.mulB_43(hud_collision);
}

void attachable_hud_item::setup_firedeps(firedeps& fd)
{
	update							(false);
	if(m_measures.m_prop_flags.test(hud_item_measures::e_fire_point))
	{
		if (I_ASSERT_M(m_measures.m_fire_bone != BI_NONE, 
			"Invalid fire bone specified", 
			m_sect_name.c_str(), 
			pSettings->r_string(m_sect_name, "fire_bone")))
		{
			Fmatrix& fire_mat								= m_model->LL_GetTransform(m_measures.m_fire_bone);
			fire_mat.transform_tiny							(fd.vLastFP, m_measures.m_fire_point_offset);
			m_item_transform.transform_tiny					(fd.vLastFP);
			fd.vLastFP = m_parent->ToWorld(fd.vLastFP);
	
			fd.vLastFD.set									(m_item_transform.k);
			VERIFY(_valid(fd.vLastFD));
	
			fd.m_FireParticlesXForm.identity				();
			fd.m_FireParticlesXForm.set(m_item_transform);
			VERIFY(_valid(fd.m_FireParticlesXForm));
		}
	}

	if(m_measures.m_prop_flags.test(hud_item_measures::e_fire_point) || m_measures.m_prop_flags.test(hud_item_measures::e_fire_point2))
	{
		Fmatrix& fire_mat			= m_measures.m_fire_bone2 != u16(-1) ? m_model->LL_GetTransform(m_measures.m_fire_bone2) : m_model->LL_GetTransform(m_measures.m_fire_bone);
		fire_mat.transform_tiny		(fd.vLastFP2,m_measures.m_fire_point2_offset);
		m_item_transform.transform_tiny	(fd.vLastFP2);
		fd.vLastFP2 = m_parent->ToWorld(fd.vLastFP2);
		VERIFY(_valid(fd.vLastFP2));
	}

	if(m_measures.m_prop_flags.test(hud_item_measures::e_shell_point))
	{
		Fmatrix& fire_mat = m_measures.m_shell_bone != u16(-1) ? m_model->LL_GetTransform(m_measures.m_shell_bone) : m_model->LL_GetTransform(m_measures.m_fire_bone);
		fire_mat.transform_tiny		(fd.vLastSP,m_measures.m_shell_point_offset);
		m_item_transform.transform_tiny	(fd.vLastSP);
		fd.vLastSP = m_parent->ToWorld(fd.vLastSP);
		VERIFY(_valid(fd.vLastSP));
	}
}

bool attachable_hud_item::GetAdditionalShellPoint(const shared_str& PointKey, Fvector& Point) const
{
	const auto Offset = m_measures.m_additional_shell_points.find(PointKey);
	if (Offset == m_measures.m_additional_shell_points.end())
	{
		return false;
	}

	m_item_transform.transform_tiny(Point, Offset->second);
	Point = m_parent->ToWorld(Point);
	return true;
}

void hud_item_measures::hud_hands_positions::Load(const shared_str& section, bool is_16x9)
{
	bool default_is_self = sSection.size() > 0;

	if (sSection.size() == 0 || bIs16x9 == is_16x9)
	{
		sSection = section;
	}

	bIs16x9 = is_16x9;

	string64 _prefix = {};
	xr_sprintf(_prefix, "%s", bIs16x9 ? "_16x9" : "");
	string128 val_name = {};

	xr_strconcat(val_name, "hands_position", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault] : zero_vel);
	xr_strconcat(val_name, "hands_orientation", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault] : zero_vel);
	
	LoadAimParams(section, is_16x9, default_is_self);

	xr_strconcat(val_name, "alter_aim_hud_offset_pos", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimAlt] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimAlt] : zero_vel);
	xr_strconcat(val_name, "alter_aim_hud_offset_rot", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimAlt] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimAlt] : zero_vel);

	xr_strconcat(val_name, "safemode_hud_offset_pos", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eSafemode] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eSafemode] : zero_vel);
	xr_strconcat(val_name, "safemode_hud_offset_rot", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eSafemode] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eSafemode] : zero_vel);

	xr_strconcat(val_name, "collision_hud_offset_pos", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eCollision] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eCollision] : zero_vel);
	xr_strconcat(val_name, "collision_hud_offset_rot", _prefix);
	hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eCollision] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eCollision] : zero_vel);

	memcpy(hands_offsets_tune, hands_offsets, sizeof(hands_offsets_tune));

	hands_offsets_saved[EHudOffsetAxis::eAxisPos] = zero_vel;
	hands_offsets_saved[EHudOffsetAxis::eAxisRot] = zero_vel;
}

void hud_item_measures::hud_hands_positions::LoadAimParams(const shared_str& section, bool is_16x9, bool default_is_self)
{
	string64 widescreenPrefix = {};
	xr_sprintf(widescreenPrefix, "%s", bIs16x9 ? "_16x9" : "");
	string128 val_name = {};

	xr_strconcat(val_name, "aim_hud_offset_pos", widescreenPrefix);
	if (pSettings->line_exist(section, val_name))
	{
		hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAim] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAim] : zero_vel);
	}
	else
	{
		hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAim] = pSettings->read_if_exists<Fvector3>(sSection, "zoom_offset", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAim] : zero_vel);
	}

	xr_strconcat(val_name, "aim_hud_offset_rot", widescreenPrefix);
	if (pSettings->line_exist(section, val_name))
	{
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim] : zero_vel);
	}
	else
	{
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].x = pSettings->read_if_exists<float>(sSection, "zoom_rotate_x", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].x : 0.0f);
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].y = pSettings->read_if_exists<float>(sSection, "zoom_rotate_y", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].y : 0.0f);
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].z = pSettings->read_if_exists<float>(sSection, "zoom_rotate_z", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAim].z : 0.0f);
	}

	xr_strconcat(val_name, "gl_hud_offset_pos", widescreenPrefix);
	if (pSettings->line_exist(section, val_name))
	{
		hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimGL] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimGL] : zero_vel);
	}
	else
	{
		hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimGL] = pSettings->read_if_exists<Fvector3>(sSection, "grenade_zoom_offset", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eAimGL] : zero_vel);
	}

	xr_strconcat(val_name, "gl_hud_offset_rot", widescreenPrefix);
	if (pSettings->line_exist(section, val_name))
	{
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL] = pSettings->read_if_exists<Fvector3>(sSection, val_name, default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL] : zero_vel);
	}
	else
	{
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].x = pSettings->read_if_exists<float>(sSection, "grenade_zoom_rotate_x", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].x : 0.0f);
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].y = pSettings->read_if_exists<float>(sSection, "grenade_zoom_rotate_y", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].y : 0.0f);
		hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].z = pSettings->read_if_exists<float>(sSection, "grenade_zoom_rotate_z", default_is_self ? hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eAimGL].z : 0.0f);
	}
}

bool attachable_hud_item::need_renderable()
{
	return m_parent_hud_item->need_renderable();
}

void attachable_hud_item::render()
{
	::Render->set_Transform(m_item_transform);
	::Render->add_Visual(m_model->dcast_RenderVisual(), true);
	m_parent_hud_item->item().RenderHud(m_item_transform, m_model);
	debug_draw_firedeps();

	m_parent_hud_item->render_hud_mode();
}

bool attachable_hud_item::render_item_ui_query()
{
	// A world-drawn item keeps its panel in the scene, so the HUD pass must not
	// draw a camera-relative copy of the same UI.
	if (m_parent_hud_item != nullptr && m_parent_hud_item->UsesWorldHudModel())
	{
		return false;
	}

	return m_parent_hud_item->render_item_3d_ui_query();
}

void attachable_hud_item::render_item_ui()
{
	m_parent_hud_item->render_item_3d_ui();
}

void hud_item_measures::load(const shared_str& sect_name, IKinematics* K, bool combined_model)
{
	if (combined_model)
	{
		m_item_attach[EHudOffsetAxis::eAxisPos] = pSettings->read_if_exists<Fvector3>(sect_name, "position", zero_vel);
		m_item_attach[EHudOffsetAxis::eAxisRot] = pSettings->read_if_exists<Fvector3>(sect_name, "orientation", zero_vel);
	}
	else
	{
		m_item_attach[EHudOffsetAxis::eAxisPos] = pSettings->read_if_exists<Fvector3>(sect_name, "item_position", zero_vel);
		m_item_attach[EHudOffsetAxis::eAxisRot] = pSettings->read_if_exists<Fvector3>(sect_name, "item_orientation", zero_vel);
	}

	shared_str bone_name;
	m_prop_flags.set(e_fire_point, pSettings->line_exist(sect_name, "fire_bone"));
	if (m_prop_flags.test(e_fire_point))
	{
		bone_name = pSettings->r_string(sect_name, "fire_bone");
		m_fire_bone = K->LL_BoneID(bone_name);
		m_fire_point_offset = pSettings->r_fvector3(sect_name, "fire_point");
	}
	else
	{
		m_fire_point_offset.set(0, 0, 0);
	}

	m_prop_flags.set(e_fire_point2, pSettings->line_exist(sect_name, "fire_bone2"));
	if (m_prop_flags.test(e_fire_point2))
	{
		bone_name = pSettings->r_string(sect_name, "fire_bone2");
		m_fire_bone2 = K->LL_BoneID(bone_name);
	}
	// St4lker0k765: got to move this param from fire_bone2 because SoC don't have it in configs
	m_fire_point2_offset = pSettings->read_if_exists<Fvector3>(sect_name, "fire_point2", zero_vel);

	m_free_look_pull = pSettings->read_if_exists<Fvector3>(sect_name, "free_look_hud_pull", pSettings->read_if_exists<Fvector3>("actor_free_look", "hud_pull", Fvector().set(0.0f, -0.03f, -0.08f)));

	m_prop_flags.set(e_shell_point, pSettings->line_exist(sect_name, "shell_point"));
	if (m_prop_flags.test(e_shell_point))
	{
		bone_name = pSettings->read_if_exists<str_c>(sect_name, "shell_bone", "");
		m_shell_bone = bone_name.size() ? K->LL_BoneID(bone_name) : u16(-1);
		m_shell_point_offset = pSettings->r_fvector3(sect_name, "shell_point");
	}
	else
	{
		m_shell_point_offset.set(0, 0, 0);
	}

	m_additional_shell_points.clear();
	for (const auto& [Key, Value] : pSettings->r_section(sect_name).Data)
	{
		if (Key.size() && Value.size() && xr_string_view(Key.c_str()).starts_with("additional_shell_point_"))
		{
			const Fvector Offset = pSettings->r_fvector3(sect_name, *Key);
			if (_valid(Offset))
			{
				m_additional_shell_points.emplace(Key, Offset);
			}
		}
	}

	m_inertion_params.m_tendto_speed = pSettings->read_if_exists<float>(sect_name, "inertion_tendto_speed", 1.0f);
	m_inertion_params.m_tendto_speed_aim = pSettings->read_if_exists<float>(sect_name, "inertion_tendto_aim_speed", 1.0f);
	m_inertion_params.m_tendto_ret_speed = pSettings->read_if_exists<float>(sect_name, "inertion_tendto_ret_speed", 5.0f);
	m_inertion_params.m_tendto_ret_speed_aim = pSettings->read_if_exists<float>(sect_name, "inertion_tendto_ret_aim_speed", 5.0f);

	bool is_16x9 = UI().is_widescreen() && !combined_model;

	m_hands_positions.Load(sect_name, is_16x9);
	m_hands_attach_real[EHudOffsetAxis::eAxisPos] = m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault];
	m_hands_attach_real[EHudOffsetAxis::eAxisRot] = m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault];

	m_weapon_inertion.Load(sect_name, is_16x9);

	m_collision_params.obb_pos = pSettings->read_if_exists<Fvector3>(sect_name, "collision_box_pos", zero_vel);
	m_collision_params.obb_scale = pSettings->read_if_exists<Fvector3>(sect_name, "collision_box_scale", Fvector({1.0f, 1.0f, 1.0f}));

	m_collision_params.damping = pSettings->read_if_exists<float>(sect_name, "collision_damping", 40.0f);
	m_collision_params.stifness = pSettings->read_if_exists<float>(sect_name, "collision_stifness", 400.0f);

	m_collision_params.dist_min = pSettings->read_if_exists<float>(sect_name, "collision_dist_min", 0.5f);
	m_collision_params.dist_max = pSettings->read_if_exists<float>(sect_name, "collision_dist_max", 0.8f);

	m_prop_flags.set(e_16x9_mode_now,is_16x9);
}

void weapon_inertion::Load(const shared_str& section, bool is_16x9)
{
	move_suicide_offset.Load(section, "hud_move_suicide_offset", is_16x9);

	move_to_crouch_offset.Load(section, "hud_move_to_crouch_offset", is_16x9);
	move_from_crouch_offset.Load(section, "hud_move_from_crouch_offset", is_16x9);
	move_to_slow_crouch_offset.Load(section, "hud_move_to_slow_crouch_offset", is_16x9);
	move_from_slow_crouch_offset.Load(section, "hud_move_from_slow_crouch_offset", is_16x9);

	move_to_rlookout_offset.Load(section, "hud_move_to_rlookout_offset", is_16x9);
	move_from_rlookout_offset.Load(section, "hud_move_from_rlookout_offset", is_16x9);
	move_to_llookout_offset.Load(section, "hud_move_to_llookout_offset", is_16x9);
	move_from_llookout_offset.Load(section, "hud_move_from_llookout_offset", is_16x9);

	aim_move_to_crouch_offset.Load(section, "hud_aim_move_to_crouch_offset", is_16x9);
	aim_move_from_crouch_offset.Load(section, "hud_aim_move_from_crouch_offset", is_16x9);
	aim_move_to_slow_crouch_offset.Load(section, "hud_aim_move_to_slow_crouch_offset", is_16x9);
	aim_move_from_slow_crouch_offset.Load(section, "hud_aim_move_from_slow_crouch_offset", is_16x9);

	aim_move_to_rlookout_offset.Load(section, "hud_aim_move_to_rlookout_offset", is_16x9);
	aim_move_from_rlookout_offset.Load(section, "hud_aim_move_from_rlookout_offset", is_16x9);
	aim_move_to_llookout_offset.Load(section, "hud_aim_move_to_llookout_offset", is_16x9);
	aim_move_from_llookout_offset.Load(section, "hud_aim_move_from_llookout_offset", is_16x9);

	aim_move_jump_offset.Load(section, "hud_aim_move_jump_offset", is_16x9);
	aim_move_fall_offset.Load(section, "hud_aim_move_fall_offset", is_16x9);
	aim_move_landing_offset.Load(section, "hud_aim_move_landing_offset", is_16x9);
	aim_move_landing2_offset.Load(section, "hud_aim_move_landing2_offset", is_16x9);

	move_rlookout_offset.Load(section, "hud_move_rlookout_offset", is_16x9);
	move_llookout_offset.Load(section, "hud_move_llookout_offset", is_16x9);

	aim_move_rlookout_offset.Load(section, "hud_aim_move_rlookout_offset", is_16x9);
	aim_move_llookout_offset.Load(section, "hud_aim_move_llookout_offset", is_16x9);

	move_left_offset.Load(section, "hud_move_left_offset", is_16x9);
	move_right_offset.Load(section, "hud_move_right_offset", is_16x9);
	move_forward_offset.Load(section, "hud_move_forward_offset", is_16x9);
	move_back_offset.Load(section, "hud_move_back_offset", is_16x9);

	move_crouch_offset.Load(section, "hud_move_crouch_offset", is_16x9);
	move_slow_crouch_offset.Load(section, "hud_move_slow_crouch_offset", is_16x9);

	move_jump_offset.Load(section, "hud_move_jump_offset", is_16x9);
	move_fall_offset.Load(section, "hud_move_fall_offset", is_16x9);
	move_landing_offset.Load(section, "hud_move_landing_offset", is_16x9);
	move_landing2_offset.Load(section, "hud_move_landing2_offset", is_16x9);

	move_rlookout_offset_speed_factor = pSettings->read_if_exists<float>(section, "hud_move_rlookout_offset_speed_factor", 1.0f);
	move_llookout_offset_speed_factor = pSettings->read_if_exists<float>(section, "hud_move_llookout_offset_speed_factor", 1.0f);

	aim_move_slow_crouch_factor = pSettings->read_if_exists<float>(section, "hud_aim_move_slow_crouch_factor", 1.0f);
	aim_move_crouch_factor = pSettings->read_if_exists<float>(section, "hud_aim_move_crouch_factor", 1.0f);
	aim_move_slow_factor = pSettings->read_if_exists<float>(section, "hud_aim_move_slow_factor", 1.0f);

	move_slow_crouch_factor = pSettings->read_if_exists<float>(section, "hud_move_slow_crouch_factor", 1.0f);
	move_crouch_factor = pSettings->read_if_exists<float>(section, "hud_move_crouch_factor", 1.0f);
	move_slow_factor = pSettings->read_if_exists<float>(section, "hud_move_slow_factor", 1.0f);

	no_other_hud_moving_while_suicide = pSettings->read_if_exists<bool>(section, "no_other_hud_moving_while_suicide", false);

	to_crouch_time = floor(pSettings->read_if_exists<float>(section, "to_crouch_time", 0.0f) * 1000.f);
	from_crouch_time = floor(pSettings->read_if_exists<float>(section, "from_crouch_time", 0.0f) * 1000.f);
	to_slow_crouch_time = floor(pSettings->read_if_exists<float>(section, "to_slow_crouch_time", 0.0f) * 1000.f);
	from_slow_crouch_time = floor(pSettings->read_if_exists<float>(section, "from_slow_crouch_time", 0.0f) * 1000.f);

	to_rlookout_time = floor(pSettings->read_if_exists<float>(section, "to_rlookout_time", 0.0f) * 1000.f);
	from_rlookout_time = floor(pSettings->read_if_exists<float>(section, "from_rlookout_time", 0.0f) * 1000.f);
	to_llookout_time = floor(pSettings->read_if_exists<float>(section, "to_llookout_time", 0.0f) * 1000.f);
	from_llookout_time = floor(pSettings->read_if_exists<float>(section, "from_llookout_time", 0.0f) * 1000.f);

	move_weaponhide_factor = pSettings->read_if_exists<float>(section, "hud_move_weaponhide_factor", 1.0f);
	move_unzoom_factor = pSettings->read_if_exists<float>(section, "hud_move_unzoom_factor", 1.0f);
	move_stabilize_factor = pSettings->read_if_exists<float>(section, "hud_move_stabilize_factor", 2.0f);

	move_speed_pos = pSettings->read_if_exists<float>(section, "hud_move_speed_pos", 0.1f);
	move_speed_rot = pSettings->read_if_exists<float>(section, "hud_move_speed_rot", 0.4f);

	move_suicide_speed_pos = pSettings->read_if_exists<float>(section, "suicide_speed_pos", 0.2f);
	move_suicide_speed_rot = pSettings->read_if_exists<float>(section, "suicide_speed_rot", 0.002f);
}

void weapon_inertion::base_params::Load(const shared_str& section, const shared_str& str, bool is_16x9)
{
	shared_str name;

	name.printf("%s_pos%s", *str, is_16x9 ? "_16x9" : "");
	position = pSettings->read_if_exists<Fvector3>(section, *name, zero_vel);

	name.printf("%s_rot%s", *str, is_16x9 ? "_16x9" : "");
	rotation = pSettings->read_if_exists<Fvector3>(section, *name, zero_vel);
}

attachable_hud_item::~attachable_hud_item()
{
	IRenderVisual* v			= m_model->dcast_RenderVisual();
	::Render->model_Delete		(v);
	m_model						= nullptr;
}

static void hud_read_motion_list(const shared_str& sect, const char* key, xr_vector<shared_str>& list)
{
	list.clear();
	if (const char* motions = pSettings->read_if_exists<str_c>(sect, key, nullptr))
	{
		string128 motion;
		for (int i = 0, count = _GetItemCount(motions); i < count; ++i)
		{
			list.emplace_back(_GetItem(motions, i, motion));
		}
	}
}

void attachable_hud_item::load(const shared_str& sect_name)
{
	m_sect_name					= sect_name;

	m_model_combined			= !pSettings->line_exist(sect_name, "item_visual");
	m_visual_name = m_model_combined ? pSettings->r_string(sect_name, "visual") : pSettings->r_string(sect_name, "item_visual");
	m_model						 = PKinematics(::Render->model_Create(m_visual_name.c_str()));

	LoadRigParams();

	m_attach_place_idx = pSettings->read_if_exists<u16>(sect_name, "attach_place_idx", 0);

	HudMass = std::max(pSettings->read_if_exists<float>(sect_name, "hud_mass", 1.f), 0.1f);
	IkEnabled = pSettings->read_if_exists<bool>(sect_name, "hud_ik", true);

	hud_read_motion_list(sect_name, "additive_motions", AdditiveMotions);
	AdditiveReference = pSettings->read_if_exists<str_c>(sect_name, "additive_reference", nullptr);
	hud_read_motion_list(sect_name, "retarget_motions", RetargetMotions);
	RetargetReference = pSettings->read_if_exists<str_c>(sect_name, "retarget_reference", nullptr);
	RetargetSource = pSettings->read_if_exists<str_c>(sect_name, "retarget_source", nullptr);
	LoadRetargetLayers();
	hud_read_motion_list(sect_name, "left_hand_free_motions", LeftHandFreeMotions);

	const char* left_ik_bone = pSettings->read_if_exists<str_c>(sect_name, "left_hand_ik_bone", pSettings->read_if_exists<str_c>("camera_rig", "left_hand_ik_bone", nullptr));
	if (!m_model_combined && left_ik_bone != nullptr)
	{
		LeftIkBone = m_model->LL_BoneID(left_ik_bone);
		LeftIkFixed = pSettings->line_exist(sect_name, "left_hand_ik_pos") || pSettings->line_exist(sect_name, "left_hand_ik_rot");
		Fvector ypr = pSettings->read_if_exists<Fvector3>(sect_name, "left_hand_ik_rot", zero_vel);
		ypr.mul(PI / 180.f);
		LeftIkOffset.setHPB(ypr.x, ypr.y, ypr.z);
		LeftIkOffset.c = pSettings->read_if_exists<Fvector3>(sect_name, "left_hand_ik_pos", zero_vel);

		LeftHandAttachTarget = pSettings->read_if_exists<str_c>(sect_name, "left_hand_attach_target", pSettings->read_if_exists<str_c>("camera_rig", "left_hand_attach_target", "anm_idle"));

		hud_read_motion_list(sect_name, "left_hand_attach_motions", LeftHandAttachMotions);
		hud_read_motion_list(sect_name, "left_hand_attach_animated_arm_motions", LeftHandAttachAnimatedArmMotions);
	}

	m_measures.load				(sect_name, m_model, m_model_combined);
}

static CBlend* hud_playing_cycle(IKinematicsAnimated* ka, u16 part, MotionID motion, u8 channel = 0, MotionID reference = MotionID())
{
	for (u32 i = 0, count = ka->LL_PartBlendsCount(part); i < count; i++)
	{
		CBlend* B = ka->LL_PartBlend(part, i);
		if (B != nullptr && B->channel == channel && B->motionID == motion && B->additive_ref == reference && !B->stop_at_end && B->blend_state() != CBlend::eFalloff)
		{
			return B;
		}
	}

	return nullptr;
}

static bool hud_additive_playing(IKinematicsAnimated* ka, u16 part)
{
	for (u32 i = 0, count = ka->LL_PartBlendsCount(part); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(part, i);
		if (B != nullptr && B->channel == ADDITIVE_CHANNEL && B->blend_state() != CBlend::eFREE_SLOT && B->blendAmount > 0.f)
		{
			return true;
		}
	}

	return false;
}

static MotionID hud_base_cycle(IKinematicsAnimated* ka, u16 part, MotionID idle)
{
	MotionID Motion;
	float Amount = 0.f;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(part); i < count; i++)
	{
		const CBlend* B = ka->LL_PartBlend(part, i);
		if (B != nullptr && B->channel == 0 && B->blend_state() != CBlend::eFREE_SLOT && B->blend_state() != CBlend::eFalloff && B->blendAmount > Amount)
		{
			Amount = B->blendAmount;
			Motion = B->stop_at_end && idle.valid() ? idle : B->motionID;
		}
	}

	return Motion;
}

static CBlend* hud_play_cycle(IKinematicsAnimated* ka, u16 part, MotionID motion, bool mix, float speed, float fade, const SHudCycleMode& mode)
{
	if (mode.Type == EHudCycleMode::Additive)
	{
		if (CBlend* Playing = mode.Loop ? hud_playing_cycle(ka, part, motion, ADDITIVE_CHANNEL, mode.Reference) : nullptr)
		{
			return Playing;
		}

		ka->LL_FadeCycle(part, 1.f / mode.BlendOut, 1 << ADDITIVE_CHANNEL);
		CMotionDef* def = ka->LL_GetMotionDef(motion);
		const bool blend_in = mode.BlendIn > 0.f;
		CBlend* B = ka->LL_PlayCycle(part, motion, blend_in, blend_in ? 1.f / mode.BlendIn : 1.f, 1.f / mode.BlendOut, (def != nullptr ? def->Speed() : 1.f) * speed, !mode.Loop, nullptr, nullptr, ADDITIVE_CHANNEL);
		if (B != nullptr)
		{
			B->additive_ref = mode.Reference;
		}

		return B;
	}

	if (mode.FadeAdditive)
	{
		ka->LL_FadeCycle(part, 1.f / mode.BlendOut, 1 << ADDITIVE_CHANNEL);
	}

	if (mode.Type == EHudCycleMode::KeepBase)
	{
		if (CBlend* B = hud_playing_cycle(ka, part, motion))
		{
			return B;
		}
	}

	CBlend* B = ka->PlayCycle(part, motion, mix || fade > 0.f);
	if (B == nullptr)
	{
		return nullptr;
	}

	B->speed *= speed;
	if (fade <= 0.f)
	{
		return B;
	}

	B->blendAccrue = 1.f / fade;
	for (u32 i = 0, count = ka->LL_PartBlendsCount(part); i < count; i++)
	{
		CBlend* old = ka->LL_PartBlend(part, i);
		if (old != nullptr && old != B && old->channel == B->channel)
		{
			old->blendFalloff = 1.f / fade;
		}
	}

	return B;
}

void attachable_hud_item::anim_play(const shared_str& item_anm_name, EHudMixType bMixIn, float speed, player_hud_motion* anm)
{
	if (IKinematicsAnimated* ka = m_model->dcast_PKinematicsAnimated())
	{
		MotionID M2 = ka->ID_Cycle_Safe(item_anm_name);
		if (!M2.valid())
		{
			M2 = ka->ID_Cycle_Safe("idle");
		}
		else if (bDebug)
		{
			Msg("playing item animation [%s]", item_anm_name.c_str());
		}

		R_ASSERT3(M2.valid(), "model has no motion [idle] ", m_visual_name.c_str());

		if (!m_model_combined)
		{
			u16 root_id = m_model->LL_GetBoneRoot();
			CBoneInstance& root_binst = m_model->LL_GetBoneInstance(root_id);
			root_binst.set_callback_overwrite(true);
			root_binst.mTransform.identity();
		}

		MotionID IdleMotion;
		if (m_parent->CycleMode.Shot)
		{
			if (const player_hud_motion* Idle = OwnIdle())
			{
				IdleMotion = ka->ID_Cycle_Safe(Idle->m_base_name != Idle->m_additional_name ? Idle->m_additional_name : Idle->m_animations.front().name);
			}

			if (!IdleMotion.valid())
			{
				IdleMotion = ka->ID_Cycle_Safe("idle");
			}
		}

		u16 pc = ka->partitions().count();
		for (u16 pid = 0; pid < pc; ++pid)
		{
			const shared_str& part_name = ka->partitions().part(pid).Name;

			bool skip = true;

			if (anm != nullptr)
			{
				if (std::find(anm->m_bone_parts.begin(), anm->m_bone_parts.end(), part_name) != anm->m_bone_parts.end())
				{
					skip = false;
				}
				else if (std::find(m_hand_motions.m_banned_bone_parts.begin(), m_hand_motions.m_banned_bone_parts.end(), part_name) == m_hand_motions.m_banned_bone_parts.end())
				{
					skip = false;
				}
			}

			if (skip)
			{
				continue;
			}

			SHudCycleMode item_mode = m_parent->CycleMode;
			item_mode.Reference = item_mode.Shot ? hud_base_cycle(ka, pid, IdleMotion) : MotionID();
			const bool OverMotion = !m_model_combined && item_mode.Shot && !(item_mode.Reference == hud_base_cycle(ka, pid, MotionID()));
			if (!m_model_combined)
			{
				if (item_mode.Shot)
				{
					ka->LL_CloseCycle(pid, 1 << ADDITIVE_CHANNEL);
					item_mode.BlendIn = 0.f;
				}
				else if (item_mode.Type == EHudCycleMode::Replace && hud_additive_playing(ka, pid))
				{
					item_mode.Type = EHudCycleMode::KeepBase;
				}
			}

			CBlend* B = hud_play_cycle(ka, pid, M2, bMixIn > EHudMixType::eMixHands, speed, m_parent->CycleFade, item_mode);
			R_ASSERT(B);
			B->AdditiveSkipStatic = OverMotion;
		}

		m_model->CalculateBones_Invalidate();
	}

	m_parent_hud_item->item().PlayHudMotion(item_anm_name, bMixIn > EHudMixType::eMixHands, speed);
}

void attachable_hud_item::anim_play_bonepart(const shared_str& anim, bool bMixIn)
{
	if (IKinematicsAnimated* ka = m_model->dcast_PKinematicsAnimated())
	{
		attachable_hud_item_motion* anm = m_hand_motions.find_item_motion(anim);

		if (anm == nullptr)
		{
			Msg("Missing anim [%s]", *anim);
			return;
		}

		MotionID M2 = ka->ID_Cycle_Safe(anm->m_name);
		if (!M2.valid())
		{
			M2 = ka->ID_Cycle_Safe("idle");
		}
		else if (bDebug)
		{
			Msg("playing item animation [%s]", anm->m_name.c_str());
		}

		R_ASSERT3(M2.valid(), "model has no motion [idle] ", m_visual_name.c_str());

		u16 root_id = m_model->LL_GetBoneRoot();
		CBoneInstance& root_binst = m_model->LL_GetBoneInstance(root_id);
		root_binst.set_callback_overwrite(true);
		root_binst.mTransform.identity();

		u16 pc = ka->partitions().count();
		for (u16 pid = 0; pid < pc; ++pid)
		{
			bool skip = true;
			for (const shared_str& bone_part : anm->m_bone_parts)
			{
				if (ka->partitions().part(pid).Name == bone_part)
				{
					skip = false;
					break;
				}
			}

			if (skip)
			{
				continue;
			}

			CBlend* B = ka->PlayCycle(pid, M2, bMixIn);
			R_ASSERT(B);
			B->speed *= anm->m_anim_speed;
		}

		m_model->CalculateBones_Invalidate();
	}
}

u32 attachable_hud_item::anim_play(const shared_str& anm_name_b, EHudMixType bMixIn, const CMotionDef*& md, u8& rnd_idx, bool disable_random)
{
	R_ASSERT				(strstr(anm_name_b.c_str(),"anm_")==anm_name_b.c_str());

	UpdateAttachGrip();

	player_hud_motion* anm	= m_hand_motions.find_motion(anm_name_b);
	R_ASSERT2(anm, make_string<const char*>("model [%s] has no motion alias defined [%s]", m_sect_name.c_str(), anm_name_b.c_str()));
	R_ASSERT2(anm->m_animations.size(), make_string<const char*>("model [%s] has no motion defined in motion_alias [%s]", m_visual_name.c_str(), anm_name_b.c_str()));

	rnd_idx					= disable_random ? (u8)0 : (u8)Random.randI(anm->m_animations.size()) ;
	if (disable_random && ForcedVariant < anm->m_animations.size())
	{
		rnd_idx = ForcedVariant;
	}

	const motion_descr& M	= anm->m_animations[ rnd_idx ];

	if (anm->m_animations.size() == 1)
	{
		rnd_idx = u8(-1);
	}

	float speed = CalcMotionSpeed(anm_name_b) * anm->m_anim_speed;

	bool need_mix_hands = bMixIn >= EHudMixType::eMixHands;

	const bool idle = strstr(anm_name_b.c_str(), "anm_idle") == anm_name_b.c_str();
	const bool rig = CCameraRig::Enabled();
	// A model mounted in a vehicle is drawn and animated on its own. Playing the
	// hand motion here would animate the held weapon or bare hands, and the
	// camera-rig track would shake the first-person camera from the cabin.
	const bool WorldHud = m_parent_hud_item != nullptr && m_parent_hud_item->UsesWorldHudModel();
	shared_str retarget_reference;
	MotionID HandsMotion = M.mid;
	const bool Layer = RetargetLayer(anm_name_b, HandsMotion, retarget_reference);
	const bool retarget = Layer || RetargetMode(anm_name_b, retarget_reference);
	if (Layer && retarget_reference.size() == 0)
	{
		retarget_reference = anm->m_base_name;
	}

	const bool overlay = ForceAdditive;
	IKinematicsAnimated* kaModel = m_model_combined ? m_model->dcast_PKinematicsAnimated() : nullptr;
	IKinematicsAnimated* ItemModel = m_model->dcast_PKinematicsAnimated();
	const bool Crossfade = rig && CrossfadeNext && Rig.draw_hide_blend > 0.f;

	struct SInertializationBypass
	{
		IKinematicsAnimated* Models[2] = {};

		~SInertializationBypass()
		{
			for (IKinematicsAnimated* Model : Models)
			{
				if (Model != nullptr)
				{
					Model->LL_SetInertializationBypass(false);
				}
			}
		}
	} Bypass;

	struct SFreshAttach
	{
		bool& Flag;

		~SFreshAttach()
		{
			Flag = false;
		}
	} Fresh{ FreshAttach };

	if (FreshAttach && rig && !m_model_combined && g_player_hud->GetModel() != nullptr && g_player_hud->attached_item(0) == this && g_player_hud->attached_item(1) == nullptr)
	{
		IKinematicsAnimated* Hands = g_player_hud->GetModel();
		for (u16 pid = 0, count = Hands->partitions().count(); pid < count; ++pid)
		{
			Hands->LL_CloseCycle(pid, (1 << 0) | (1 << ADDITIVE_CHANNEL));
		}

		Hands->LL_ResetInertialization();
	}
	else
	{
		FreshAttach = false;
	}

	if (Crossfade)
	{
		Bypass.Models[0] = kaModel != nullptr ? kaModel : g_player_hud->GetModel();
		Bypass.Models[1] = ItemModel != Bypass.Models[0] ? ItemModel : nullptr;
		for (IKinematicsAnimated* Model : Bypass.Models)
		{
			if (Model != nullptr)
			{
				Model->LL_SetInertializationBypass(true);
			}
		}

		need_mix_hands = true;
		bMixIn = EHudMixType::eMixAll;
	}

	if (!WorldHud && retarget && KeepAdditive && AdditivePlaying)
	{
		PlayRetargetBase(Layer ? anm_name_b : shared_str("anm_idle"));
		return 0;
	}

	if (!WorldHud && retarget && !overlay)
	{
		PlayRetargetBase(Layer ? anm_name_b : shared_str("anm_idle"));
	}

	g_player_hud->CycleFade = idle && rig ? Rig.idle_fade : 0.f;

	const bool listed = hud_motion_listed(AdditiveMotions, anm_name_b);
	const bool additive = retarget || overlay || listed;
	const bool keep_additive = KeepAdditive && AdditivePlaying;
	SHudCycleMode& mode = g_player_hud->CycleMode;
	mode.Type = additive ? EHudCycleMode::Additive : AdditivePlaying && (idle || keep_additive) ? EHudCycleMode::KeepBase : EHudCycleMode::Replace;
	mode.BlendIn = FreshAttach ? 0.f : Crossfade ? Rig.draw_hide_blend : Rig.additive_blend_in;
	mode.BlendOut = Crossfade ? Rig.draw_hide_blend : Rig.additive_blend_out;
	if (Crossfade)
	{
		g_player_hud->CycleFade = Rig.draw_hide_blend;
	}

	if (FreshAttach)
	{
		g_player_hud->CycleFade = 0.f;
		need_mix_hands = false;
	}
	mode.Loop = additive && idle && strstr(anm_name_b.c_str(), "_start") == nullptr && strstr(anm_name_b.c_str(), "_end") == nullptr;
	mode.FadeAdditive = !additive && AdditivePlaying && !keep_additive;
	mode.Shot = additive && listed && !retarget && !mode.Loop;
	mode.Reference = MotionID();
	shared_str additive_reference = AdditiveReference;
	if (listed && additive_reference.size() == 0)
	{
		if (const player_hud_motion* own_idle = OwnIdle())
		{
			additive_reference = own_idle->m_base_name;
		}
	}

	const shared_str reference = retarget ? retarget_reference : listed ? additive_reference : shared_str();
	if (additive && reference.size() != 0 && !m_model_combined && g_player_hud->GetModel() != nullptr)
	{
		mode.Reference = g_player_hud->GetModel()->ID_Cycle_Safe(reference);
	}

	AdditiveOverlay = overlay || (keep_additive && AdditiveOverlay);
	AdditivePlaying = additive || keep_additive;
	if (!overlay)
	{
		RetargetPlaying = retarget;
		RetargetLayerPlaying = Layer && additive;
		if (retarget)
		{
			RetargetMotion = HandsMotion;
			RetargetReferenceMotion = mode.Reference.valid() ? mode.Reference : HandsMotion;
		}
		LeftHandFree = rig && hud_motion_listed(LeftHandFreeMotions, anm_name_b);
	}

	u32 ret = 0;
	if (WorldHud)
	{
		// The item animation is not paired with a hand motion, so do not leave a
		// stale motion definition on the item.
		md = nullptr;
	}
	else
	{
		ret = g_player_hud->anim_play(m_attach_place_idx, HandsMotion, need_mix_hands, md, speed, kaModel);
	}
	if(ItemModel != nullptr)
	{
		shared_str item_anm_name;
		if(anm->m_base_name!=anm->m_additional_name)
			item_anm_name = anm->m_additional_name;
		else
			item_anm_name = M.name;

		anim_play(item_anm_name, bMixIn, speed, anm);
	}

	g_player_hud->CycleFade = 0.f;
	g_player_hud->CycleMode = {};

	R_ASSERT2		(m_parent_hud_item, "parent hud item is nullptr");
	CPhysicItem&	parent_object = m_parent_hud_item->object();

	if (!WorldHud && IsGameTypeSingle() && parent_object.H_Parent() == Level().CurrentControlEntity())
	{
		CActor* current_actor = static_cast<CActor*>(Level().CurrentControlEntity());
		VERIFY(current_actor);

		if (g_camera_anims && (m_attach_place_idx == 1 && g_player_hud->attached_item(0) == nullptr || m_attach_place_idx == 0))
		{
			string_path ce_path;
			string_path anm_name;
			xr_strconcat(anm_name, "camera_effects\\weapon\\", M.name.c_str(), ".anm");
			if (CCameraRig::Enabled())
			{
				if (!current_actor->Cameras().Rig().PlayAnim(anm_name, crcMotion, speed, false))
				{
					current_actor->Cameras().Rig().StopChannel(crcMotion);
				}
			}
			else if (FS.exist(ce_path, "$game_anims$", anm_name))
			{
				CAnimatorCamEffector* e = new CAnimatorCamEffector();
				e->SetType(ECamEffectorType(Random.randI(29999, 31999)));
				e->SetHudAffect(false);
				e->SetCyclic(false);
				e->Start(anm_name);
				current_actor->Cameras().AddCamEffector(e);
			}
		}
	}
	return ret;
}

void attachable_hud_item::AddOffsets(weapon_inertion::base_params& base, Fvector& pos, Fvector& rot, float koef)
{
	Fvector tmp = zero_vel;

	tmp = base.position;
	tmp.mul(koef);
	pos.add(tmp);

	tmp = base.rotation;
	tmp.mul(koef);
	rot.add(tmp);
}

void attachable_hud_item::AddSuicideOffset(weapon_inertion& inertion_params, const shared_str& section, Fvector& pos, Fvector& rot)
{
	if (pSettings->read_if_exists<bool>(section, "prohibit_suicide", false))
		return;

	if (inertion_params.no_other_hud_moving_while_suicide)
	{
		rot.set(zero_vel);
		pos.set(zero_vel);
	}

	AddOffsets(inertion_params.move_suicide_offset, pos, rot);

}

void attachable_hud_item::GetCurrentTargetOffset_aim(weapon_inertion& inertion_params, Fvector& pos, Fvector& rot, float& factor, u32& real)
{
	pos.set(zero_vel);
	rot.set(zero_vel);
	factor = 1.0f;

	float koef = 1.0f;

	if ((real & mcCrouch) && (real & mcAccel))
	{
		koef = inertion_params.aim_move_slow_crouch_factor;
	}
	else if (real & mcCrouch)
	{
		koef = inertion_params.aim_move_crouch_factor;
	}
	else if (real & mcAccel)
	{
		koef = inertion_params.aim_move_slow_factor;
	}

	if (tocrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_to_crouch_offset, pos, rot, koef);
	}

	if (fromcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_from_crouch_offset, pos, rot, koef);
	}

	if (toslowcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_to_slow_crouch_offset, pos, rot, koef);
	}

	if (fromslowcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_from_slow_crouch_offset, pos, rot, koef);
	}

	if (torlookout_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_to_rlookout_offset, pos, rot, koef);
	}

	if (fromrlookout_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_from_rlookout_offset, pos, rot, koef);
	}

	if (tollookout_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_to_llookout_offset, pos, rot, koef);
	}

	if (fromllookout_time_remains > 0)
	{
		AddOffsets(inertion_params.aim_move_from_llookout_offset, pos, rot, koef);
	}

	if ((real & mcRLookout) && !(real & mcLLookout))
	{
		AddOffsets(inertion_params.aim_move_rlookout_offset, pos, rot, koef);
		factor = inertion_params.move_rlookout_offset_speed_factor;
	}

	if ((real & mcLLookout) && !(real & mcRLookout))
	{
		AddOffsets(inertion_params.aim_move_llookout_offset, pos, rot, koef);
		factor = inertion_params.move_llookout_offset_speed_factor;
	}

	if ((real & mcJump) && !(real & mcFall) && !(real & mcLanding) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.aim_move_jump_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcFall) && !(real & mcJump) && !(real & mcLanding) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.aim_move_fall_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcLanding) && !(real & mcJump) && !(real & mcFall) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.aim_move_landing_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcLanding2) && !(real & mcJump) && !(real & mcFall) && !(real & mcLanding))
	{
		AddOffsets(inertion_params.aim_move_landing2_offset, pos, rot, koef);
		factor = 1.0f;
	}
}

void attachable_hud_item::GetCurrentTargetOffset(weapon_inertion& inertion_params, Fvector& pos, Fvector& rot, float& factor, u32& real)
{
	factor = inertion_params.move_stabilize_factor;

	pos.set(zero_vel);
	rot.set(zero_vel);

	float koef = 1.0f;

	if ((real & mcCrouch) && (real & mcAccel))
	{
		koef = inertion_params.move_slow_crouch_factor;
	}
	else if (real & mcCrouch)
	{
		koef = inertion_params.move_crouch_factor;
	}
	else if (real & mcAccel)
	{
		koef = inertion_params.move_slow_factor;
	}

	if (tocrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.move_to_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (fromcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.move_from_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (toslowcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.move_to_slow_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (fromslowcrouch_time_remains > 0)
	{
		AddOffsets(inertion_params.move_from_slow_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (torlookout_time_remains > 0)
	{
		AddOffsets(inertion_params.move_to_rlookout_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (fromrlookout_time_remains > 0)
	{
		AddOffsets(inertion_params.move_from_rlookout_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (tollookout_time_remains > 0)
	{
		AddOffsets(inertion_params.move_to_llookout_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if (fromllookout_time_remains > 0)
	{
		AddOffsets(inertion_params.move_from_llookout_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcRLookout) && !(real & mcLLookout))
	{
		AddOffsets(inertion_params.move_rlookout_offset, pos, rot, koef);
		factor = inertion_params.move_rlookout_offset_speed_factor;
	}

	if ((real & mcLLookout) && !(real & mcRLookout))
	{
		AddOffsets(inertion_params.move_llookout_offset, pos, rot, koef);
		factor = inertion_params.move_llookout_offset_speed_factor;
	}

	if ((real & mcLStrafe) && !(real & mcRStrafe))
	{
		AddOffsets(inertion_params.move_left_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcRStrafe) && !(real & mcLStrafe))
	{
		AddOffsets(inertion_params.move_right_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcFwd) && !(real & mcBack))
	{
		AddOffsets(inertion_params.move_forward_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcBack) && !(real & mcFwd))
	{
		AddOffsets(inertion_params.move_back_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcCrouch) && !(real & mcAccel))
	{
		AddOffsets(inertion_params.move_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcCrouch) && (real & mcAccel))
	{
		AddOffsets(inertion_params.move_slow_crouch_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcJump) && !(real & mcFall) && !(real & mcLanding) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.move_jump_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcFall) && !(real & mcJump) && !(real & mcLanding) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.move_fall_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcLanding) && !(real & mcJump) && !(real & mcFall) && !(real & mcLanding2))
	{
		AddOffsets(inertion_params.move_landing_offset, pos, rot, koef);
		factor = 1.0f;
	}

	if ((real & mcLanding2) && !(real & mcJump) && !(real & mcFall) && !(real & mcLanding))
	{
		AddOffsets(inertion_params.move_landing2_offset, pos, rot, koef);
		factor = 1.0f;
	}
}

void attachable_hud_item::UpdateInertion(u32 delta, CActor* actor)
{
	CHudItem* itm = m_parent_hud_item;
	CHudItem* det = m_attach_place_idx == 1 ? nullptr : (m_parent->attached_item(1) != nullptr) ? m_parent->attached_item(1)->m_parent_hud_item : nullptr;

	if (itm == nullptr)
	{
		return;
	}

	time_accumulator += delta;

	shared_str section = itm->HudSection();
	auto& current_params = m_measures.m_weapon_inertion;

	u32 wishful = actor->GetMovementState(eWishful);
	u32 real = actor->GetMovementState(eReal);

	const auto Transition = [](bool Wish, bool Real, u32& To, u32& From, u32 ToTime, u32 FromTime)
	{
		if (Wish && !Real)
		{
			To = ToTime;
			From = 0;
		}
		else if (!Wish && Real)
		{
			From = FromTime;
			To = 0;
		}
	};

	Transition(wishful & mcCrouch, real & mcCrouch, tocrouch_time_remains, fromcrouch_time_remains, current_params.to_crouch_time, current_params.from_crouch_time);
	if (wishful & mcCrouch)
	{
		Transition(wishful & mcAccel, real & mcAccel, toslowcrouch_time_remains, fromslowcrouch_time_remains, current_params.to_slow_crouch_time, current_params.from_slow_crouch_time);
	}
	Transition(wishful & mcRLookout, real & mcRLookout, torlookout_time_remains, fromrlookout_time_remains, current_params.to_rlookout_time, current_params.from_rlookout_time);
	Transition(wishful & mcLLookout, real & mcLLookout, tollookout_time_remains, fromllookout_time_remains, current_params.to_llookout_time, current_params.from_llookout_time);

	Fvector pos = m_measures.m_hands_positions.hands_offsets_tune[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault];
	Fvector rot = m_measures.m_hands_positions.hands_offsets_tune[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault];

	Fvector targetpos = zero_vel;
	Fvector targetrot = zero_vel;

	float factor = 1.0f;

	bool IsZooming = m_attach_place_idx == 1 && static_cast<CCustomDevice*>(m_parent_hud_item)->IsZoomed()
		|| ((itm->WpnCanShoot() || itm->cast_weapon_binoculars() != nullptr) && (static_cast<CWeapon*>(itm)->IsZoomed() || static_cast<CWeapon*>(itm)->m_bIsAimStarted));

	bool ActorVisForContr = actor->CheckActorVisibilityForController();

	if (itm->GetState() == CHUDState::eHiding || det != nullptr && det->GetState() == CHUDState::eHiding)
	{
		factor = current_params.move_weaponhide_factor;
	}
	else if (IsZooming)
	{
		GetCurrentTargetOffset_aim(current_params, targetpos, targetrot, factor, real);
		factor = current_params.move_unzoom_factor;
	}
	else
	{
		GetCurrentTargetOffset(current_params, targetpos, targetrot, factor, real);
		if (actor->SuicideNow && ActorVisForContr)
		{
			AddSuicideOffset(current_params, section, targetpos, targetrot);
		}
	}

	const float StepTime = delta * 0.001f;
	const bool Airborne = (real & (mcJump | mcFall | mcLanding | mcLanding2)) != 0;
	if (Airborne)
	{
		AirTime += StepTime;
	}
	else
	{
		if (AirTime > 0.3f)
		{
			LandingRecoverTime = 0.f;
		}

		AirTime = 0.f;
		LandingRecoverTime += StepTime;
	}

	constexpr float LandingRecover = 0.6f;
	if (CCameraRig::Enabled() && !Airborne && LandingRecoverTime < LandingRecover && itm->GetState() != CHUDState::eHiding)
	{
		const float Fade = hud_smooth(std::clamp((LandingRecoverTime - LandingRecover * 0.5f) / (LandingRecover * 0.5f), 0.f, 1.f));
		factor = lerp(factor, std::max(factor, current_params.move_stabilize_factor), 1.f - Fade);
	}

	targetpos.add(pos);
	targetrot.add(rot);

	float speed_pos = 0.0f;
	float speed_rot = 0.0f;

	if (!actor->SuicideNow && !actor->PlanningSuicide)
	{
		speed_rot = current_params.move_speed_rot * factor / 100.0f;
		speed_pos = current_params.move_speed_pos * factor / 100.0f;
	}
	else
	{
		speed_rot = current_params.move_suicide_speed_rot;
		speed_pos = current_params.move_suicide_speed_pos;
	}

	const SHudJitterParams& jitter = itm->GetCurJitterParams();

	const bool spring = CCameraRig::Enabled() && !actor->SuicideNow && !actor->PlanningSuicide;
	const auto spring_step = [this](Fvector& offset, Fvector& velocity, float speed)
	{
		constexpr float step = 0.008f;
		const float omega = std::min(speed / step * CCameraRig::MassSpeed(HudMass), 1.5f / step);
		Fvector moved = { 0.f, 0.f, 0.f };
		HudSpring::Step(moved, velocity, offset, omega, Rig.inertia_damping, step);
		offset = moved;
	};

	if (!spring)
	{
		InertiaVelPos.set(0.f, 0.f, 0.f);
		InertiaVelRot.set(0.f, 0.f, 0.f);
	}

	const Fquaternion target_rotation = HudRotation::FromEuler(targetrot);

	while (time_accumulator > 8)
	{
		pos = targetpos;

		Fvector cur_pos = hands_attach_pos();
		Fquaternion cur_rotation = HudRotation::FromEuler(hands_attach_rot());

		pos.sub(cur_pos);
		rot = HudRotation::Delta(cur_rotation, target_rotation);

		if (actor->SuicideNow)
		{
			if (pos.magnitude() > speed_pos)
			{
				pos.set_length(speed_pos);
			}
		
			if (rot.magnitude() > speed_rot)
			{
				rot.set_length(speed_rot);
			}
		}
		else if (spring)
		{
			spring_step(pos, InertiaVelPos, speed_pos);
			spring_step(rot, InertiaVelRot, speed_rot);
		}
		else
		{
			if (pos.magnitude() > 0.0001f)
			{
				pos.mul(speed_pos);
			}

			if (rot.magnitude() > 0.0001f)
			{
				rot.mul(speed_rot);
			}
		}

		cur_pos.add(pos);
		cur_rotation = HudRotation::Apply(rot, cur_rotation);

		if (actor->IsHandJitter())
		{
			const auto Shake = [](float Height, float Length)
			{
				return Fvector().set(::Random.randF(-500.f, 500.f), ::Random.randF(-Height, Height), ::Random.randF(-500.f, 500.f)).set_length(Length);
			};

			const float Scale = actor->GetHandJitterScale(itm);
			cur_pos.add(Shake(250.f, jitter.pos_amplitude * Scale));
			cur_rotation = HudRotation::Apply(Shake(500.f, jitter.rot_amplitude * Scale), cur_rotation);
		}

		const Fvector cur_rot = HudRotation::ToEuler(cur_rotation);

		cur_pos.sub(m_measures.m_hands_attach_real[EHudOffsetAxis::eAxisPos]);
		m_measures.m_hands_attach_real[EHudOffsetAxis::eAxisPos].add(cur_pos);
		m_measures.m_hands_attach_real[EHudOffsetAxis::eAxisRot].set(cur_rot);

		time_accumulator -= 8;
	}

	if (actor->SuicideNow && ActorVisForContr && !(itm->HudDesc().ProhibitSuicide || itm->cast_weapon() && itm->cast_weapon()->SuicideByAnimation))
	{
		pos = hands_attach_pos();
		rot = HudRotation::Delta(target_rotation, HudRotation::FromEuler(hands_attach_rot()));

		pos.sub(targetpos);
	
		if (pos.magnitude() < jitter.pos_amplitude * 2.0f && rot.magnitude() < jitter.rot_amplitude * 2.0f)
		{
			actor->DoSuicideShot();
		}
	}

	for (u32* Remains : { &tocrouch_time_remains, &fromcrouch_time_remains, &toslowcrouch_time_remains, &fromslowcrouch_time_remains, &torlookout_time_remains, &fromrlookout_time_remains, &tollookout_time_remains, &fromllookout_time_remains })
	{
		*Remains = *Remains > delta ? *Remains - delta : 0;
	}
}

player_hud::player_hud(bool invert)
{
	m_model = nullptr;
	m_attached_items[0] = nullptr;
	m_attached_items[1] = nullptr;
	m_transform.identity();
	m_transformL.identity();
	m_binverted = invert;
	m_blocked_part_idx = u16(-1);
	m_bhands_visible = false;
	m_legs_model = nullptr;
	m_watch_device = new CWatchDevice();

	m_bone_callback_params.emplace(r_finger0,  new BoneCallbackParams());
	m_bone_callback_params.emplace(r_finger01, new BoneCallbackParams());
	m_bone_callback_params.emplace(r_finger02, new BoneCallbackParams());

	if (!pSettings->section_exist("hud_movement_layers"))
	{
		return;
	}

	shared_str layer_name;

	for (u8 i = 0; i < EMovementLayers::eLayersCount; i++)
	{
		layer_name.printf("movement_layer_%d", (EMovementLayers)i);
		if (pSettings->line_exist("hud_movement_layers", layer_name))
		{
			const char* layer_line = pSettings->r_string("hud_movement_layers", *layer_name);

			movement_layer* anm = new movement_layer();

			m_default_movement_layers_params[i].Load("hud_movement_layers", layer_name, false);

			anm->Load(m_default_movement_layers_params[i].camera_name);
			anm->speed = m_default_movement_layers_params[i].speed_power.x;
			anm->power = m_default_movement_layers_params[i].speed_power.y;
			anm->blend_factors = m_default_movement_layers_params[i].blend_params;

			m_movement_layers[i] = anm;
		}
	}
}

void player_hud::destroy_watches()
{
	m_watch_device->Unbind();

	if (m_watches_model)
	{
		IRenderVisual* watches_visual = m_watches_model->dcast_RenderVisual();
		::Render->model_Delete(watches_visual);
		m_watches_model = nullptr;
		m_watches_bone = BI_NONE;
	}
}

player_hud::~player_hud()
{
	destroy_watches();
	xr_delete(m_watch_device);

	if (m_model)
	{
		IRenderVisual* v = m_model->dcast_RenderVisual();
		::Render->model_Delete(v);
		m_model = nullptr;
	}

	xr_vector<attachable_hud_item*>::iterator it	= m_pool.begin();
	xr_vector<attachable_hud_item*>::iterator it_e	= m_pool.end();
	for(;it!=it_e;++it)
	{
		attachable_hud_item* a	= *it;
		xr_delete				(a);
	}
	m_pool.clear				();

	xr_delete(m_animator_item);

	delete_data(m_movement_layers);
	delete_data(m_script_layers);
	delete_data(m_bone_callback_params);
}

void player_hud::load(const shared_str& player_hud_sect)
{
	PendingDefaultSect = nullptr;
	if (player_hud_sect == m_sect_name)
	{
		return;
	}

	Ik.ResetModel();
	for (attachable_hud_item* item : m_pool)
	{
		item->FingerGripPoseMotion = nullptr;
	}

	if (!m_need_reload)
	{
		return;
	}

	bool b_reload = (m_model != nullptr);

	if(m_model)
	{
		IRenderVisual* v = m_model->dcast_RenderVisual();
		::Render->model_Delete(v);
	}

	if(m_legs_model)
	{
		IRenderVisual* v = m_legs_model->dcast_RenderVisual();
		::Render->model_Delete(v);

		m_legs_model = nullptr;
	}

	m_sect_name = player_hud_sect;
	BareSprintStart = pSettings->read_if_exists<str_c>(player_hud_sect, "anm_sprint_bare_start", nullptr);
	BareSprintIdle = pSettings->read_if_exists<str_c>(player_hud_sect, "anm_sprint_bare_idle", nullptr);
	BareSprintEnd = pSettings->read_if_exists<str_c>(player_hud_sect, "anm_sprint_bare_end", nullptr);
	BareBlend = pSettings->read_if_exists<float>(player_hud_sect, "anm_sprint_bare_blend", 0.3f);
	BareHudFov = pSettings->read_if_exists<float>(player_hud_sect, "anm_sprint_bare_hud_fov", 0.0f);

	const shared_str& model_name = pSettings->read_if_exists<str_c>(player_hud_sect, "visual", nullptr);
	
	if (model_name.size())
	{
		auto CreatedModel = ::Render->model_Create(model_name.c_str());
		m_model = dynamic_cast<IKinematicsAnimated*>(CreatedModel);
	}

	if (m_model)
	{
		m_model->LL_SetInertialization(CCameraRig::HudInertialization());
		m_model->LL_SetSmoothBlend(CCameraRig::Enabled());
		m_model->LL_SetCubicInterpolation(CCameraRig::AnimCubic());
	}

	if (m_model)
	{
		u16 bone_r_finger0 = m_model->dcast_PKinematics()->LL_BoneID("r_finger0");
		u16 bone_r_finger01 = m_model->dcast_PKinematics()->LL_BoneID("r_finger01");
		u16 bone_r_finger02 = m_model->dcast_PKinematics()->LL_BoneID("r_finger02");
	
		if (bone_r_finger0 != BI_NONE && bone_r_finger01 != BI_NONE && bone_r_finger02 != BI_NONE)
		{
			m_model->dcast_PKinematics()->LL_GetBoneInstance(bone_r_finger0).set_callback(bctCustom, FingerCallback, m_bone_callback_params[r_finger0]);
			m_model->dcast_PKinematics()->LL_GetBoneInstance(bone_r_finger01).set_callback(bctCustom, FingerCallback, m_bone_callback_params[r_finger01]);
			m_model->dcast_PKinematics()->LL_GetBoneInstance(bone_r_finger02).set_callback(bctCustom, FingerCallback, m_bone_callback_params[r_finger02]);
		}
	}

	auto pathOmfs = EngineExternal().GetPlayerHudOmfAdditional();
	if (m_model && pathOmfs && pathOmfs[0])
	{
		string_path nm = {};
		for (int i = 0, n = _GetItemCount(pathOmfs); i < n; ++i)
		{
			auto path = _GetItem(pathOmfs, i, nm);
			m_model->append_motion_from_path(model_name.c_str(), path);
		}
	}

	if(pSettings->line_exist(player_hud_sect, "legs_visual")) {
		auto model_name = pSettings->r_string(player_hud_sect, "legs_visual");
		m_legs_model = PKinematics(::Render->model_Create(model_name));
	}

	destroy_watches();
	m_watch_device->Load("watch");

	if (pSettings->line_exist(player_hud_sect, "visual_watches"))
	{
		auto model_name = pSettings->r_string(player_hud_sect, "visual_watches");
		m_watches_model = PKinematics(::Render->model_Create(model_name));

		m_watches_pos = zero_vel;
		m_watches_rot = zero_vel;
		m_watches_scale = 1.0f;
		pSettings->r_fvector3_nullable(player_hud_sect, "watches_pos", m_watches_pos);
		pSettings->r_fvector3_nullable(player_hud_sect, "watches_rot", m_watches_rot);
		pSettings->r_float_nullable(player_hud_sect, "watches_scale", m_watches_scale);

		if (m_model)
		{
			m_watches_bone = m_model->dcast_PKinematics()->LL_BoneID(pSettings->r_string(player_hud_sect, "watches_bone"));
		}
		m_watch_device->BindModel(m_watches_model);
	}

	if (m_model)
	{
		u16 l_arm = m_model->dcast_PKinematics()->LL_BoneID("l_clavicle");
		if (l_arm != BI_NONE)
		{
			// The bone callback receives only the bone; the owning hud instance
			// travels in the callback param (was: global g_player_hud - crashes
			// when no primary hud exists, and would drive the wrong instance
			// for a second/parallel hud).
			m_model->dcast_PKinematics()->LL_GetBoneInstance(l_arm).set_callback(bctCustom, [](CBoneInstance* B) { if (player_hud* self = static_cast<player_hud*>(B->callback_param())) self->LeftArmCallback(B); }, this);
		}

		auto& _sect = pSettings->r_section(player_hud_sect);
		auto _b = _sect.Data.begin();
		auto _e = _sect.Data.end();

		m_ancors.clear();

		LoadHandsIkChains(player_hud_sect);

		for (; _b != _e; ++_b)
		{
			if (strstr(_b->first.c_str(), "ancor_") == _b->first.c_str())
			{
				const shared_str& _bone = _b->second;
				m_ancors.push_back(m_model->dcast_PKinematics()->LL_BoneID(_bone));
			}
		}

		if (!b_reload) {
			m_model->PlayCycle("hand_idle_doun");
		}
		else if (!m_attached_items[0] && !m_attached_items[1] && !m_animator_item)
		{
			const MotionID BareRun = BareSprint && BareSprintIdle.size() ? m_model->ID_Cycle_Safe(BareSprintIdle) : MotionID();
			const MotionID BareMotion = BareRun.valid() ? BareRun : m_model->ID_Cycle_Safe("hand_idle_doun");
			if (BareMotion.valid())
			{
				const CMotionDef* md = nullptr;
				anim_play(0, BareMotion, false, md, 1.0f, nullptr);
				m_model->LL_ResetInertialization();
			}
			if (BareRun.valid())
			{
				BareTime = 0;
			}
		}
		else
		{
			if (m_attached_items[1])
			{
				m_attached_items[1]->m_parent_hud_item->on_a_hud_attach();
			}

			if (m_attached_items[0])
			{
				m_attached_items[0]->m_parent_hud_item->on_a_hud_attach();
			}
		}

		m_model->dcast_PKinematics()->CalculateBones_Invalidate();
		m_model->dcast_PKinematics()->CalculateBones(TRUE);
	}
	if(m_legs_model) {
		m_legs_model->CalculateBones_Invalidate();
		m_legs_model->CalculateBones(true);
	}

	if(Actor()) {
		float m_fLegs_shift = pSettings->read_if_exists<float>("actor_hud", "legs_shift_delta", -0.55f);
		Actor()->m_fLegs_shift = pSettings->read_if_exists<float>(player_hud_sect, "legs_shift_delta", m_fLegs_shift);
	}

	if (m_watches_model)
	{
		m_watches_model->CalculateBones_Invalidate();
		m_watches_model->CalculateBones(true);
	}
}

bool player_hud::render_item_ui_query()
{
	bool res = false;
	if(m_attached_items[0])
		res |= m_attached_items[0]->render_item_ui_query();

	if(m_attached_items[1])
		res |= m_attached_items[1]->render_item_ui_query();

	if (m_watches_model && need_render_hands())
		res |= m_watch_device->RenderUIQuery();

	return res;
}

void player_hud::render_item_ui()
{
	if(m_attached_items[0] && m_attached_items[0]->render_item_ui_query())
		m_attached_items[0]->render_item_ui();

	if(m_attached_items[1] && m_attached_items[1]->render_item_ui_query())
		m_attached_items[1]->render_item_ui();

	if (m_watches_model && need_render_hands() && m_watch_device->RenderUIQuery())
		m_watch_device->RenderUI(m_watches_transform);
}

attachable_hud_item* player_hud::CarDetectorItem()
{
	CActor* Actor = Level().CurrentControlEntity() != nullptr ? Level().CurrentControlEntity()->cast_actor() : nullptr;
	if (Actor == nullptr)
	{
		return nullptr;
	}

	PIItem Item = Actor->inventory().ItemFromSlot(DEVICE_SLOT);
	CHudItem* HudItem = Item != nullptr ? Item->cast_hud_item() : nullptr;
	if (HudItem == nullptr || !HudItem->UsesWorldHudModel())
	{
		return nullptr;
	}

	return HudItem->HudItemData();
}

bool player_hud::CarDetectorUiQuery()
{
	attachable_hud_item* Item = CarDetectorItem();
	if (Item == nullptr || Item->m_parent_hud_item == nullptr || Item->m_model == nullptr)
		return false;

	// The HUD-side query is disabled for a world-drawn item; ask the item
	// directly because the world pass owns this panel.
	return Item->m_parent_hud_item->render_item_3d_ui_query();
}

void player_hud::RenderCarDetectorUi()
{
	attachable_hud_item* Item = CarDetectorItem();
	if (Item == nullptr || Item->m_parent_hud_item == nullptr || !Item->m_parent_hud_item->render_item_3d_ui_query())
	{
		return;
	}

	Item->render_item_ui();
}

bool player_hud::need_render_hands()
{
	const bool b_r0 = (m_attached_items[0] && m_attached_items[0]->need_renderable());
	const bool b_r1 = (m_attached_items[1] && m_attached_items[1]->need_renderable());
	const bool animatorPlaying = m_animator_item && m_animator_item->IsPlaying;

	return (b_r0 && !m_attached_items[0]->m_model_combined) || b_r1 || animatorPlaying || m_bhands_visible || BareVisible;
}

void player_hud::render_hud()
{
	EnsureDefaultLoaded();
	bool b_r0 = (m_attached_items[0] && m_attached_items[0]->need_renderable());
	bool b_r1 = (m_attached_items[1] && m_attached_items[1]->need_renderable());
	bool animatorPlaying = m_animator_item && m_animator_item->IsPlaying;

	if (need_render_hands())
	{
		if (m_model || animatorPlaying)
		{
			::Render->set_Transform(m_transform);
			::Render->add_Visual(m_model->dcast_RenderVisual(), true);
		}

		if (m_watches_model)
		{
			::Render->set_Transform(m_watches_transform);
			::Render->add_Visual(m_watches_model->dcast_RenderVisual(), true);
		}
	}

	if(b_r0) {
		m_attached_items[0]->render();
	}

	if(b_r1) {
		m_attached_items[1]->render();
	}

	if (m_animator_item && m_animator_item->IsPlaying)
		m_animator_item->render();

	if(m_show_legs > 0 && Actor() && m_legs_model && Actor()->Holder() == nullptr && Actor()->active_cam() == eacFirstEye)
	{
		bool isClimb = Actor()->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) & mcClimb;
		if(!isClimb) 
		{
			IKinematics* actor_model = Actor()->Visual()->dcast_PKinematics();

			actor_model->CalculateBones(true);

			m_legs_model->CalculateBones_Invalidate();
			m_legs_model->CalculateBones(true);

			u16 legs_bones_cnt = m_legs_model->LL_BoneCount();
			if(legs_bones_cnt == actor_model->LL_BoneCount())
			{
				for(u16 i = 0; i < legs_bones_cnt; ++i)
				{
					auto& BoneInstance = m_legs_model->LL_GetBoneInstance(i);

					BoneInstance.mTransform.set(actor_model->LL_GetBoneInstance(i).mTransform);
					BoneInstance.mRenderTransform.mul_43(BoneInstance.mTransform, m_legs_model->LL_GetData(i).m2b_transform);
				}
			}
			else
			{
				for(auto& [bonename, ID] : *m_legs_model->LL_Bones())
				{
					auto BoneID = actor_model->LL_BoneID(bonename);

					if (BoneID != BI_NONE) 
					{
						auto& BoneInstance = m_legs_model->LL_GetBoneInstance(ID);

						BoneInstance.mTransform.set(actor_model->LL_GetBoneInstance(BoneID).mTransform);
						BoneInstance.mRenderTransform.mul_43(BoneInstance.mTransform, m_legs_model->LL_GetData(ID).m2b_transform);
					}
				}
			}

			if (auto BoneID = m_legs_model->LL_BoneID("bip01_spine"); BoneID != BI_NONE)
			{
				auto& BoneInstance = m_legs_model->LL_GetData(BoneID);
				m_legs_model->Bone_Calculate(&BoneInstance, &m_legs_model->LL_GetTransform(BoneInstance.GetParentID()));
			}

			auto bHud = ::Render->get_HUD();
			::Render->set_HUD(false);

			::Render->set_Transform(Actor()->XFORM());
			::Render->add_Visual(m_legs_model->dcast_RenderVisual(), true);

			::Render->set_HUD(bHud);
		}
	}
}

#include "../xrEngine/motion.h"

u32 player_hud::motion_length(const shared_str& anim_name, const shared_str& hud_name, const CMotionDef*& md)
{
	float speed						= CalcMotionSpeed(anim_name);
	attachable_hud_item* pi = create_hud_item(hud_name);
	player_hud_motion*	pm			= pi->m_hand_motions.find_motion(anim_name);
	if(!pm)
		return						-1; 

	R_ASSERT2						(pm, 
		make_string<const char*>("hudItem model [%s] has no motion with alias [%s]", hud_name.c_str(), anim_name.c_str())
		);

	IKinematicsAnimated* modelMotion = pi->m_model_combined ? pi->m_model->dcast_PKinematicsAnimated() : m_model;
	return motion_length(pm->m_animations[0].mid, md, speed, modelMotion);
}

u32 player_hud::motion_length(const MotionID& M, const CMotionDef*& md, float speed, IKinematicsAnimated* model)
{
	md = model->LL_GetMotionDef(M);
	VERIFY(md);
	if (md != nullptr && md->flags & esmStopAtEnd)
	{
		CMotion* motion = model->LL_GetRootMotion(M);
		return iFloor(0.5f + 1000.f * motion->GetLength() / (md->Dequantize(md->speed) * speed));
	}
	return 0;
}

const Fvector& player_hud::attach_rot() const
{
	static Fvector m_last_rot = zero_vel;

	if (m_animator_item)
	{
		return m_last_rot = m_animator_item->hands_attach_rot();
	}

	if (m_attached_items[0])
		return m_last_rot=m_attached_items[0]->hands_attach_rot();
	else
	{
		if (m_attached_items[1])
			return m_last_rot=m_attached_items[1]->hands_attach_rot();
	}
	return BareVisible ? m_last_rot = zero_vel : m_last_rot;
}

const Fvector& player_hud::attach_pos() const
{
	static Fvector m_last_pos = zero_vel;

	if (m_animator_item)
	{
		return m_last_pos = m_animator_item->hands_attach_pos();
	}

	if (m_attached_items[0])
		return m_last_pos=m_attached_items[0]->hands_attach_pos();
	else
	{
		if (m_attached_items[1])
			return m_last_pos=m_attached_items[1]->hands_attach_pos();
	}
	return BareVisible ? m_last_pos = zero_vel : m_last_pos;
}

void player_hud::LeftArmCallback(CBoneInstance* B)
{
	B->mTransform.mulA_43(m_transformL);
	B->mTransform.mulA_43(Fmatrix().invert(m_transform));
}

void angle_inertion(Fvector& c_hpb, const Fvector& t_hpb, float speed)
{
	c_hpb.x = angle_inertion(c_hpb.x, t_hpb.x, speed, PI, Device.fTimeDelta);
	c_hpb.x = angle_inertion(c_hpb.x, t_hpb.x, speed, PI, Device.fTimeDelta);
	c_hpb.x = angle_inertion(c_hpb.x, t_hpb.x, speed, PI, Device.fTimeDelta);
}

void player_hud::UpdateBareSprint()
{
	const bool EmptyHands = m_model && !m_attached_items[0] && !m_attached_items[1] && !m_animator_item;
	const u32 MoveState = Actor() ? Actor()->GetMovementState(ACTOR_DEFS::EMovementStates::eReal) : 0;
	const bool BareSprintMove = (MoveState & ACTOR_DEFS::EMoveCommand::mcSprint) && !(MoveState & (ACTOR_DEFS::EMoveCommand::mcJump | ACTOR_DEFS::EMoveCommand::mcFall));
	const MotionID BareRun = EmptyHands && m_need_reload && BareSprintIdle.size() && Actor() && Actor()->inventory().GetNextActiveSlot() == NO_ACTIVE_SLOT && !Actor()->HudAnimator()->TargetAnimator() && BareSprintMove ? m_model->ID_Cycle_Safe(BareSprintIdle) : MotionID();
	if (BareRun.valid() != BareSprint)
	{
		BareSprint = BareRun.valid();
		const MotionID BareIdle = EmptyHands ? m_model->ID_Cycle_Safe("hand_idle_doun") : MotionID();
		const shared_str& BareTransAnim = BareSprint ? BareSprintStart : BareSprintEnd;
		const MotionID BareTrans = EmptyHands && BareTransAnim.size() ? m_model->ID_Cycle_Safe(BareTransAnim) : MotionID();
		const MotionID BareMotion = BareTrans.valid() ? BareTrans : BareSprint ? BareRun : BareIdle;
		const bool BareMix = BareVisible || !BareTrans.valid();
		const CMotionDef* md = nullptr;
		if (BareSprint && !BareVisible)
		{
			for (u16 pid = 0, count = m_model->partitions().count(); pid < count; ++pid)
			{
				m_model->LL_CloseCycle(pid, (1 << 0) | (1 << ADDITIVE_CHANNEL));
			}

			if (!BareTrans.valid() && BareIdle.valid())
			{
				anim_play(0, BareIdle, false, md, 1.0f, nullptr);
			}
		}
		BareTime = 0;
		if (BareMotion.valid())
		{
			CycleFade = BareMix ? BareBlend : 0.0f;
			anim_play(0, BareMotion, BareMix, md, 1.0f, nullptr);
			CycleFade = 0.0f;
			if (!BareMix)
			{
				m_model->LL_ResetInertialization();
			}
			BareTime = BareSprint && !BareTrans.valid() ? 0 : Device.dwTimeGlobal + (BareTrans.valid() ? iFloor(1000.0f * m_model->LL_GetRootMotion(BareTrans)->GetLength() / md->Dequantize(md->speed)) : iFloor(BareBlend * 1000.0f));
		}
	}
	else if (BareSprint && BareTime && Device.dwTimeGlobal >= BareTime)
	{
		const CMotionDef* md = nullptr;
		BareTime = 0;
		CycleFade = BareBlend;
		anim_play(0, BareRun, true, md, 1.0f, nullptr);
		CycleFade = 0.0f;
	}
	BareVisible = BareSprint || EmptyHands && Device.dwTimeGlobal < BareTime;
}

void player_hud::update(const Fmatrix& world_cam_trans, const Fvector* camera_origin)
{
	EnsureDefaultLoaded();

	CameraOrigin.set(camera_origin != nullptr ? *camera_origin : Device.vCameraPosition);
	Fmatrix cam_trans = world_cam_trans;
	cam_trans.c.sub(CameraOrigin);

	if(!m_attached_items[0] && !m_attached_items[1] && !m_animator_item && !BareVisible)
	{
		m_transform.set(cam_trans);
		m_transformL.set(cam_trans);
		return;
	}

	Fmatrix trans = cam_trans;
	update_inertion(trans);
	Fvector turn_offset = Fvector().sub(trans.c, cam_trans.c);

	const float turn_smooth = CCameraRig::TurnSwaySmooth();
	if (turn_smooth > 0.f)
	{
		const Fvector local = { turn_offset.dotproduct(cam_trans.i), turn_offset.dotproduct(cam_trans.j), turn_offset.dotproduct(cam_trans.k) };
		TurnOffset.lerp(TurnOffset, local, HudBlend::Smooth(turn_smooth, Device.fTimeDelta));
		turn_offset.set(0.f, 0.f, 0.f).mad(cam_trans.i, TurnOffset.x).mad(cam_trans.j, TurnOffset.y).mad(cam_trans.k, TurnOffset.z);
		trans.c.add(cam_trans.c, turn_offset);
	}

	CActor* actor = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_actor() : nullptr;
	const Fmatrix trans_turn = trans;
	if (actor != nullptr)
	{
		actor->Cameras().Rig().ApplyHud(trans, m_attached_items[0] != nullptr ? m_attached_items[0] : m_attached_items[1]);

		if (const attachable_hud_item* Item = m_attached_items[0] != nullptr ? m_attached_items[0] : m_attached_items[1])
		{
			const Fvector2& Look = actor->Cameras().FreeLook;
			const float Down = std::clamp(Look.y / std::max(actor->FreeLookPitch.y, EPS), 0.0f, 1.0f);
			const float Side = std::clamp(std::abs(Look.x) / std::max(Look.x < 0.0f ? -actor->FreeLookYaw.x : actor->FreeLookYaw.y, EPS), 0.0f, 1.0f);
			Fvector Pull = Fvector(Item->m_measures.m_free_look_pull).mul(Fvector().set(Down, Down, std::max(Down, Side)));
			trans.transform_dir(Pull);
			trans.c.add(Pull);
		}

		CWeapon* weapon = m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item != nullptr ? m_attached_items[0]->m_parent_hud_item->cast_weapon() : nullptr;
		const u32 movement = actor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);
		const bool airborne = (movement & (ACTOR_DEFS::EMoveCommand::mcJump | ACTOR_DEFS::EMoveCommand::mcFall)) != 0;
		const u32 key = (movement & (ACTOR_DEFS::EMoveCommand::mcAnyMove | ACTOR_DEFS::EMoveCommand::mcSprint | ACTOR_DEFS::EMoveCommand::mcAccel | ACTOR_DEFS::EMoveCommand::mcCrouch)) | (airborne ? 0x40000000 : 0) | (weapon != nullptr && weapon->IsZoomed() ? 0x80000000 : 0);
		if (key != MovementKey)
		{
			MovementKey = key;
			UpdateMovementLayers();
		}

		Sprint.UpdateChain(m_model, m_attached_items[0]);
		UpdateRetargetLayerWeight();
	}

	UpdateCarryPose(actor);

	const float ik_share = CCameraRig::HudIkShare();

	Fmatrix trans_2 = trans;
	const Fmatrix trans_rig = trans;

	if (m_animator_item)
	{
		m_animator_item->update_hud_additional(trans);
	}

	if (m_attached_items[0])
	{
		m_attached_items[0]->update_hud_additional(trans);
	}

	if (m_attached_items[1])
	{
		m_attached_items[1]->update_hud_additional(trans_2);

		if (m_attached_items[0] == nullptr)
		{
			trans = trans_2;
		}
	}
	else
	{
		trans_2 = trans;
	}

	{
		m_attach_offsetr.setHPB(VPUSH(Fvector(attach_rot()).mul(PI / 180.0f)));
		m_attach_offsetr.c.set(attach_pos());
		m_transform.mul_43(trans, m_attach_offsetr);
	}

	{
		bool left_hand_active = m_attached_items[1];

		Fmatrix attach_offset;
		attach_offset.setHPB(VPUSH(Fvector(left_hand_active ? m_attached_items[1]->hands_attach_rot() : attach_rot()).mul(PI / 180.f)));
		attach_offset.c.set(left_hand_active ? m_attached_items[1]->hands_attach_pos() : attach_pos());
		m_transformL.mul_43(trans_2, m_attach_offsetl.set(attach_offset));
	}

	Fmatrix script_layers = Fidentity;

	UpdateSprintPose();
	Sprint.Yield = Sprint.Pose;
	Fmatrix movement_layers = Fidentity;

	const CWeapon* AimWeapon = m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item != nullptr ? m_attached_items[0]->m_parent_hud_item->cast_weapon() : nullptr;
	float AimLayers = 0.f;

	constexpr float AimHoldOut = 0.2f;
	AimHold = HudBlend::Ramp(AimHold, AimWeapon != nullptr && AimWeapon->AimLayered(), 0.f, AimHoldOut, Device.fTimeDelta);

	for (size_t LayerIndex = 0; LayerIndex < m_script_layers.size(); ++LayerIndex)
	{
		script_layer* anm = m_script_layers[LayerIndex];
		if (!anm || !anm->anim || (!anm->active && anm->blend_scale == 0.0f))
		{
			continue;
		}
	
		bool need_stop = false;
	
		if (anm->active)
		{
			anm->blend_scale += anm->mix ? Device.fTimeDelta / anm->blend_factors.x : 1.0f;
		}
		else
		{
			anm->blend_scale -= anm->mix ? Device.fTimeDelta / anm->blend_factors.y : 1.0f;
		}
	
		clamp(anm->blend_scale, 0.0f, 1.0f);
	
		if (anm->blend_scale > 0.0f)
		{
			if (anm->anim->IsLooped() || anm->anim->anim_param().t_current < anm->anim->anim_param().max_t)
			{
				anm->anim->Update(Device.fTimeDelta);
			}
			else if (anm->IsOutTransition())
			{
				anm->CallEndCallback();
				need_stop = true;
			}
		}
		else
		{
			anm->CallEndCallback();
			anm->Stop(true);
			continue;
		}

		Fmatrix layer = anm->XFORM();
		float LayerYield = Sprint.Yield;
		if (AimWeapon != nullptr)
		{
			AimWeapon->AimLayerPath(anm->name, hud_smooth(anm->blend_scale), layer);
			if (AimWeapon->AimLayer(anm->name))
			{
				LayerYield *= 1.f - AimHold;
			}
		}

		if (LayerYield > 0.f)
		{
			layer = scale_layer_offset(layer, 1.f - LayerYield);
		}

		if (anm->part == 0 || anm->part == 2)
		{
			m_transform.mulB_43(layer);
			script_layers.mulB_43(layer);

			if (AimWeapon != nullptr)
			{
				AimLayers += AimWeapon->AimLayerProgress(anm->name, layer);
			}
		}
		
		if (anm->part == 1 || anm->part == 2)
		{
			m_transformL.mulB_43(layer);
		}

		if (need_stop)
		{
			anm->Stop(!anm->mix);
		}
	}

	if (ScriptInertiaPending)
	{
		ScriptInertiaPending = false;
		const Fmatrix gap = Fmatrix().mul_43(Fmatrix().invert(script_layers), ScriptLayersLast);
		ScriptInertiaPos.set(gap.c);
		ScriptInertiaRot.set(gap);
		ScriptInertiaTime = 0.f;
		AimProgressGap = AimProgress - AimLayers;
	}

	if (ScriptInertiaHalfLife > 0.f && ScriptInertiaTime < ScriptInertiaHalfLife * 8.f)
	{
		const float omega = 1.6783469f / ScriptInertiaHalfLife;
		const float t = omega * ScriptInertiaTime;
		const float weight = (1.f + t) * expf(-t);
		Fquaternion rotation;
		rotation.slerp(Fquaternion().identity(), ScriptInertiaRot, weight);
		Fmatrix gap;
		gap.rotation(rotation);
		gap.c.mul(ScriptInertiaPos, weight);
		AimLayers += AimProgressGap * weight;
		m_transform.mulB_43(gap);
		if (m_attached_items[1] == nullptr)
		{
			m_transformL.mulB_43(gap);
		}
		script_layers.mulB_43(gap);
		ScriptInertiaTime += Device.fTimeDelta;
	}

	ScriptLayersLast = script_layers;
	AimProgress = AimLayers;

	bool need_blend_0 = m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item->NeedMovementBlend() || m_animator_item != nullptr && m_animator_item->NeedMovementBlend();
	bool need_blend_1 = m_attached_items[1] != nullptr && m_attached_items[1]->m_parent_hud_item->NeedMovementBlend() || m_animator_item != nullptr && m_animator_item->NeedMovementBlend();

	for (movement_layer* anm : m_movement_layers)
	{
		if (anm == nullptr || anm->anim == nullptr || !anm->playing && anm->blend_scale <= 0.0f)
		{
			continue;
		}

		if (anm->playing && (need_blend_0 || need_blend_1))
		{
			anm->blend_scale += Device.fTimeDelta / anm->blend_factors.x;
		}
		else
		{
			anm->blend_scale -= Device.fTimeDelta / anm->blend_factors.y;
		}

		clamp(anm->blend_scale, 0.0f, 1.0f);

		if (anm->blend_scale > 0.0f)
		{
			anm->anim->Update(Device.fTimeDelta);

			m_transform.mulB_43(anm->XFORM());
			m_transformL.mulB_43(anm->XFORM());
			movement_layers.mulB_43(anm->XFORM());
		}
		else
		{
			if (anm->playing)
			{
				anm->Stop(true);
			}
		}
	}

	MovementLayersOffset = movement_layers;

	const Fmatrix carry_pose = CarryPoseOffset();
	m_transform.mulB_43(carry_pose);
	m_transformL.mulB_43(carry_pose);

	ApplyLayersIk(trans, trans_rig, trans_turn, turn_offset, script_layers, movement_layers, carry_pose, actor, ik_share);

	if ((m_model &&(m_attached_items[0] && !m_attached_items[0]->m_model_combined || m_attached_items[1])) || (m_animator_item && m_animator_item->IsPlaying) || BareVisible)
	{
		m_model->UpdateTracks();
		m_model->dcast_PKinematics()->CalculateBones_Invalidate();
		m_model->dcast_PKinematics()->CalculateBones(true);
	}

	UpdateShotFingers(true);
	UpdateEmptyShotFingers(true);

	if(m_attached_items[0])
		m_attached_items[0]->update(true);

	if(m_attached_items[1])
		m_attached_items[1]->update(true);

	if (m_animator_item && m_animator_item->IsPlaying)
		m_animator_item->update(true);

	update_hands_ik(cam_trans, actor);
	UpdateShotFingers(false);
	UpdateEmptyShotFingers(false);

	{
		if (m_watches_bone != BI_NONE)
		{
			Fmatrix AttachBone = m_model->dcast_PKinematics()->LL_GetTransform(m_watches_bone);
			m_watches_transform.mul_43(m_transform, AttachBone);
			m_watches_attach_offset.setHPB(VPUSH(Fvector(m_watches_rot).mul(PI / 180.0f)));
			m_watches_attach_offset.c.set(m_watches_pos);
			m_watches_transform.mulB_43(m_watches_attach_offset);

			{
				Fmatrix m = Fidentity;
				m.scale(m_watches_scale, m_watches_scale, m_watches_scale);
				m_watches_transform.mulB_43(m);
			}
		}
	}

	m_watch_device->Update(Device.fTimeDelta);

	if (m_watches_model)
	{
		m_watches_model->CalculateBones_Invalidate();
		m_watches_model->CalculateBones(true);
		if (need_render_hands())
		{
			m_watch_device->SyncHudLights(m_watches_transform);
		}
		else
		{
			m_watch_device->TurnOffHudLights();
		}
	}
	else
	{
		m_watch_device->TurnOffHudLights();
	}
}

u32 player_hud::anim_play(u16 part, const MotionID& M, bool bMixIn, const CMotionDef*& md, float speed, IKinematicsAnimated* model)
{
	IKinematicsAnimated* itemModel = model;

	if (!itemModel && m_model)
	{
		itemModel = m_model;

		bool disable_root_part = false;
		u16 part_id = u16(-1);
		if (attached_item(0) && attached_item(1))
		{
			disable_root_part = part == 1;
			part_id = m_model->partitions().part_id((part == 0) ? "right_hand" : "left_hand");
		}

		u16 pc = m_model->partitions().count();
		for (u16 pid = 0; pid < pc; ++pid)
		{
			if (pid == 0 && disable_root_part)
			{
				continue;
			}

			if (pid == 0 || pid == part_id || part_id == u16(-1))
			{
				if (m_blocked_part_idx == pid)
				{
					continue;
				}

				hud_play_cycle(m_model, pid, M, part == 0 && pid == 0 && attached_item(1) ? true : bMixIn, speed, CycleFade, CycleMode);
			}
		}

		m_model->dcast_PKinematics()->CalculateBones_Invalidate();
	}

	return				motion_length(M, md, speed, itemModel);
}

void player_hud::update_inertion(Fmatrix& trans)
{
	auto hi = m_attached_items[0] ? m_attached_items[0] : m_attached_items[1];

	if (hi)
	{
		auto& inertion = hi->m_parent_hud_item->CurrentInertionData();

		Fmatrix								xform;
		Fvector& origin						= trans.c; 
		xform								= trans;

		static Fvector						st_last_dir={0,0,0};

		Fvector								diff_dir;
		diff_dir.sub						(xform.k, st_last_dir);

		Fvector last;						last.normalize_safe(st_last_dir);
		float dot							= last.dotproduct(xform.k);
		if (dot<EPS){
			Fvector v0;
			v0.crossproduct					(st_last_dir,xform.k);
			st_last_dir.crossproduct		(xform.k,v0);
			diff_dir.sub					(xform.k, st_last_dir);
		}

		st_last_dir.mad						(diff_dir, inertion.TendtoSpeed*Device.fTimeDelta);
		if (!CCameraRig::Enabled())
		{
			origin.mad						(diff_dir, inertion.OriginOffset);
		}

		float pitch							= angle_normalize_signed(xform.k.getP());
		origin.mad							(xform.k,	-pitch * inertion.PitchOffsetD);
		origin.mad							(xform.i,	-pitch * inertion.PitchOffsetR);
		origin.mad							(xform.j,	-pitch * inertion.PitchOffsetN);
	}
}

extern u32 hud_adj_mode;

void player_hud::UpdateWeaponOffset(u32 delta)
{
	static const bool isInertion = EngineExternal()[EEngineExternalGame::EnableWeaponInertion];

	if (!isInertion || hud_adj_mode || Engine.External.EditorStates[static_cast<u8>(EditorUI::Game_HudAdjustManager)])
	{
		return;
	}

	CActor* actor = Level().CurrentControlEntity() ? Level().CurrentControlEntity()->cast_actor() : nullptr;

	if (actor == nullptr)
	{
		return;
	}

	if (attachable_hud_item* item = attached_item(0))
	{
		item->UpdateInertion(delta, actor);
	}

	if (attachable_hud_item* item = attached_item(1))
	{
		item->UpdateInertion(delta, actor);
	}
}

attachable_hud_item* player_hud::create_hud_item(const shared_str& sect)
{
	EnsureDefaultLoaded();
	xr_vector<attachable_hud_item*>::iterator it = m_pool.begin();
	xr_vector<attachable_hud_item*>::iterator it_e = m_pool.end();
	for(;it!=it_e;++it)
	{
		attachable_hud_item* itm = *it;
		if(itm->m_sect_name==sect)
			return itm;
	}
	attachable_hud_item* res	= new attachable_hud_item(this);
	res->load					(sect);
	res->m_hand_motions.load	(res->m_model_combined ? res->m_model->dcast_PKinematicsAnimated() : m_model, sect, res->m_model->dcast_PKinematicsAnimated());
	m_pool.push_back			(res);

	return	res;
}

void player_hud::RemoveHudItem(const shared_str& sect)
{
	attachable_hud_item* itm = nullptr;
	for (attachable_hud_item* Item : m_pool)
	{
		if (Item->m_sect_name == sect)
		{
			itm = Item;
		}
	}

	auto Iter = std::find(m_pool.begin(), m_pool.end(), itm);
	m_pool.erase(Iter);

	xr_delete(itm);
}

bool player_hud::allow_activation(CHudItem* item)
{
	if (m_animator_item || BareVisible)
		return false;

	if(m_attached_items[1])
		return m_attached_items[1]->m_parent_hud_item->CheckCompatibility(item);
	else
	{
		CEntity* pEntity = Level().CurrentEntity() != nullptr ? Level().CurrentEntity()->cast_entity() : nullptr;
		if (pEntity)
		{
			CActor* pActor = pEntity->cast_actor();
			if(pActor)
			{
				CHudItem* pDetector = pActor->inventory().ItemFromSlot(DEVICE_SLOT) ? pActor->inventory().ItemFromSlot(DEVICE_SLOT)->cast_hud_item() : nullptr;
				if(pDetector && pDetector->GetState()!=CHUDState::eHidden)
					return pDetector->CheckCompatibility(item);
			}
		}
	}

	return true;
}

void player_hud::attach_item(CHudItem* item)
{
	EnsureDefaultLoaded();
	attachable_hud_item* pi = create_hud_item(item->HudSection());
	int item_idx = pi->m_attach_place_idx;

	if (m_attached_items[item_idx] != pi || pi->m_parent_hud_item != item)
	{
		if (m_attached_items[item_idx])
		{
			m_attached_items[item_idx]->m_parent_hud_item->on_b_hud_detach();
			StopAllBlendAnms(true);
		}

		m_attached_items[item_idx] = pi;
		pi->m_parent_hud_item = item;
		pi->m_parent_hud_item->m_disable_random_animations = pi->m_model_combined;

		if (item_idx == 0 && m_model != nullptr)
		{
			for (u16 pid = 0, count = m_model->partitions().count(); pid < count; ++pid)
			{
				m_model->LL_FadeCycle(pid, 1.f / pi->Rig.additive_blend_out, 1 << ADDITIVE_CHANNEL);
			}

			Sprint.Attach(m_model, pi);
			Ik.ResetItem();
			ShotWeight = 0.f;
			ShotRelease = 1.f;
			ShotHoldWeight = 0.f;
			AimReload.Reset();
			m_model->LL_ResetInertialization();
			pi->FreshAttach = true;
		}

		if (IKinematicsAnimated* animated = pi->m_model->dcast_PKinematicsAnimated())
		{
			animated->LL_ResetInertialization();
		}

		pi->AdditivePlaying = false;
		pi->AdditiveOverlay = false;
		pi->RetargetPlaying = false;

		if (item_idx == 0 && m_attached_items[1])
		{
			m_attached_items[1]->m_parent_hud_item->CheckCompatibility(item);
		}
		item->on_a_hud_attach();
		UpdateMovementLayers(true);
	}

	pi->m_parent_hud_item = item;
	pi->m_parent_hud_item->m_disable_random_animations = pi->m_model_combined;
}

void player_hud::RestoreHandBlends(const char* ignored_part)
{
	u16 part_id			= m_model->partitions().part_id(ignored_part);
	u32 blends_count	= m_model->LL_PartBlendsCount(part_id);
	for(u32 blend_id=0; blend_id<blends_count; ++blend_id)
	{
		CBlend* parallel_blend			= m_model->LL_PartBlend(part_id, blend_id);
		if(!parallel_blend)
			continue;

		MotionID M			= parallel_blend->motionID;

		u16 parts_count	= m_model->partitions().count();
		for(u16 pid=0; pid<parts_count; ++pid)
		{
			if(pid==part_id)
				continue;
			CBlend* B			= m_model->PlayCycle(pid, M, true);
			if( parallel_blend->blend_state() != CBlend::eFREE_SLOT )
			{
				u16 bop				= B->bone_or_part;
				*B					= *parallel_blend;
				B->bone_or_part		= bop;
			}
		}
	}
}

void player_hud::detach_item_idx(u16 idx)
{
	if (attached_item(idx) == nullptr || attached_item(idx)->m_parent_hud_item->IsHudHeld())
	{
		return;
	}

	const bool Thrown = m_attached_items[idx]->m_parent_hud_item->object().H_Parent() == nullptr;
	m_attached_items[idx]->m_parent_hud_item->on_b_hud_detach();
	StopAllBlendAnms(true);

	CObject* entity = Level().CurrentControlEntity();
	CActor* actor = entity != nullptr ? entity->cast_actor() : nullptr;
	if (actor != nullptr && (idx == 0 || m_attached_items[0] == nullptr))
	{
		CCameraRig& rig = actor->Cameras().Rig();
		rig.StopChannel(crcMotion);
		rig.StopChannel(crcAction);
		rig.StopChannel(crcShot);
		rig.StopChannel(crcSprint);
	}

	m_attached_items[idx]->m_parent_hud_item = nullptr;
	m_attached_items[idx] = nullptr;

	const ACTOR_DEFS::EMoveCommand MoveCmd = ACTOR_DEFS::EMoveCommand(actor != nullptr ? actor->mstate_real | mcAnyMove : mcAnyMove);
	if (idx == 1 && m_attached_items[0])
	{
		m_attached_items[0]->m_parent_hud_item->OnMovementChanged(MoveCmd);
		RestoreHandBlends("right_hand");
	}
	else if (idx == 0 && m_attached_items[1])
	{
		m_model->PlayCycle(2, m_model->ID_Cycle("hand_idle_doun"), false);
		if (!Thrown)
		{
			m_attached_items[1]->m_parent_hud_item->OnMovementChanged(MoveCmd);
		}
	}
}

void player_hud::detach_item(CHudItem* item)
{
	if( nullptr==item->HudItemData() )		return;
	u16 item_idx						= item->HudItemData()->m_attach_place_idx;

	if( m_attached_items[item_idx]==item->HudItemData() )
	{
		detach_item_idx	(item_idx);
	}
}

void player_hud::calc_transform(u16 attach_slot_idx, const Fmatrix& offset, Fmatrix& result, bool forceLegacyTransform)
{
	if (m_model && !forceLegacyTransform)
	{
		Fmatrix ancor_m = m_model->dcast_PKinematics()->LL_GetTransform(m_ancors[attach_slot_idx]);
		result.mul_43(m_transform, ancor_m);
	}
	else
	{
		result.set(m_transform);
	}
	result.mulB_43			(offset);
}

bool player_hud::RestAncor(attachable_hud_item* Item, const shared_str& Alias, Fmatrix& Result)
{
	if (m_model == nullptr || Item == nullptr || Item->m_model_combined || Item->m_attach_place_idx >= m_ancors.size())
	{
		return false;
	}

	shared_str Reference;
	const player_hud_motion* Motion = Item->m_hand_motions.find_motion(Item->RetargetMode(Alias, Reference) ? shared_str("anm_idle") : Alias);
	if (Motion == nullptr || Motion->m_animations.empty())
	{
		return false;
	}

	return m_model->LL_GetMotionBoneTransform(Motion->m_animations[0].mid, 0.f, m_ancors[Item->m_attach_place_idx], Result);
}

void player_hud::UpdateMovementLayers(bool reload_anims)
{
	CObject* current_entity = Level().CurrentEntity();
	CActor* pActor = current_entity != nullptr ? current_entity->cast_actor() : nullptr;

	if (pActor == nullptr)
	{
		return;
	}

	SyncSprintBlend();

	bool stop_force = m_attached_items[0] == nullptr && m_attached_items[1] == nullptr && m_animator_item == nullptr;

	if (reload_anims && m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item != nullptr)
	{
		for (u8 i = 0; i < EMovementLayers::eLayersCount; i++)
		{
			if (!m_movement_layers[i])
			{
				continue;
			}

			const auto& blend_params = m_attached_items[0]->m_parent_hud_item->HudDesc().m_sMovementBlendParams[i];
			if (blend_params.has_motion)
			{
				m_movement_layers[i]->Reload(blend_params.camera_name, blend_params.speed_power, blend_params.blend_params);
			}
			else
			{
				m_movement_layers[i]->Reload(m_default_movement_layers_params[i].camera_name, m_default_movement_layers_params[i].speed_power, m_default_movement_layers_params[i].blend_params);
			}
		}
	}

	float phase = -1.0f;
	float phase_weight = 0.0f;
	for (u8 i = 0; i < EMovementLayers::eStrafeLeft; i++)
	{
		movement_layer* anm = m_movement_layers[i];
		if (anm != nullptr && anm->blend_scale > phase_weight && anm->Phase() >= 0.0f)
		{
			phase_weight = anm->blend_scale;
			phase = anm->Phase();
		}
	}

	for (movement_layer* anm : m_movement_layers)
	{
		if (!anm)
		{
			continue;
		}

		anm->Stop(stop_force);
	}

	bool need_blend_0 = m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item != nullptr && m_attached_items[0]->m_parent_hud_item->NeedMovementBlend() || m_animator_item != nullptr && m_animator_item->NeedMovementBlend();
	bool need_blend_1 = m_attached_items[1] != nullptr && m_attached_items[1]->m_parent_hud_item != nullptr && m_attached_items[1]->m_parent_hud_item->NeedMovementBlend() || m_animator_item != nullptr && m_animator_item->NeedMovementBlend();

	if (!need_blend_0 && !need_blend_1)
	{
		return;
	}

	CWeapon* pWeapon = m_attached_items[0] != nullptr && m_attached_items[0]->m_parent_hud_item != nullptr ? m_attached_items[0]->m_parent_hud_item->cast_weapon() : nullptr;

	u32 state = pActor->GetMovementState(ACTOR_DEFS::EMovementStates::eReal);

	if (pActor->AnyMove())
	{
		if (m_movement_layers[EMovementLayers::eAimWalk] != nullptr && pWeapon != nullptr && pWeapon->IsZoomed())
		{
			m_movement_layers[EMovementLayers::eAimWalk]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eSprint] != nullptr && (state & ACTOR_DEFS::EMoveCommand::mcSprint) != 0)
		{
			m_movement_layers[EMovementLayers::eSprint]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eWalkSlow] != nullptr && (state & ACTOR_DEFS::EMoveCommand::mcAccel) != 0 && (state & ACTOR_DEFS::EMoveCommand::mcCrouch) == 0)
		{
			m_movement_layers[EMovementLayers::eWalkSlow]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eCrouch] != nullptr && (state & ACTOR_DEFS::EMoveCommand::mcAccel) == 0 && (state & ACTOR_DEFS::EMoveCommand::mcCrouch) != 0)
		{
			m_movement_layers[EMovementLayers::eCrouch]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eCrouchSlow] != nullptr && (state & ACTOR_DEFS::EMoveCommand::mcAccel) != 0 && (state & ACTOR_DEFS::EMoveCommand::mcCrouch) != 0)
		{
			m_movement_layers[EMovementLayers::eCrouchSlow]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eWalk] != nullptr)
		{
			m_movement_layers[EMovementLayers::eWalk]->Play(true, phase);
		}

		const u16 strafe = (state & ACTOR_DEFS::EMoveCommand::mcSprint) != 0 ? u16(-1) : (state & ACTOR_DEFS::EMoveCommand::mcLStrafe) != 0 ? EMovementLayers::eStrafeLeft : (state & ACTOR_DEFS::EMoveCommand::mcRStrafe) != 0 ? EMovementLayers::eStrafeRight : u16(-1);
		if (strafe != u16(-1) && m_movement_layers[strafe] != nullptr)
		{
			m_movement_layers[strafe]->Play(true, phase);
		}
	}
	else
	{
		if (m_movement_layers[EMovementLayers::eIdleAim] != nullptr && pWeapon != nullptr && pWeapon->IsZoomed())
		{
			m_movement_layers[EMovementLayers::eIdleAim]->Play(true, phase);
		}
		else if (m_movement_layers[EMovementLayers::eIdle] != nullptr)
		{
			m_movement_layers[EMovementLayers::eIdle]->Play(true, phase);
		}
	}
}

void player_hud::OnMovementChanged(ACTOR_DEFS::EMoveCommand cmd)
{
	CObject* cur_entity = Level().CurrentEntity();
	if (CEntity* pEntity = cur_entity != nullptr ? cur_entity->cast_entity() : nullptr)
	{
		if (CActor* pActor = pEntity->cast_actor())
		{
			if (pActor->HUDview())
			{
				if (cmd == 0)
				{
					if (m_attached_items[0] != nullptr)
					{
						if (m_attached_items[0]->m_parent_hud_item->GetState() == CHUDState::EHudStates::eIdle)
						{
							m_attached_items[0]->m_parent_hud_item->PlayAnimIdle();
						}
					}

					if (m_attached_items[1] != nullptr)
					{
						if (m_attached_items[1]->m_parent_hud_item->GetState() == CHUDState::EHudStates::eIdle)
						{
							m_attached_items[1]->m_parent_hud_item->PlayAnimIdle();
						}
					}
				}
				else
				{
					if (m_attached_items[0] != nullptr)
					{
						m_attached_items[0]->m_parent_hud_item->OnMovementChanged(cmd);
					}

					if (m_attached_items[1] != nullptr)
					{
						m_attached_items[1]->m_parent_hud_item->OnMovementChanged(cmd);
					}
				}
			}
			else
			{
				PIItem active_item = pActor->inventory().ActiveItem();

				if (cmd == 0)
				{
					if (CHudItem* pWeap = active_item != nullptr ? active_item->cast_hud_item() : nullptr)
					{
						if (pWeap->GetState() == CHUDState::EHudStates::eIdle)
						{
							pWeap->PlayAnimIdle();
						}
					}

					if (CCustomDevice* pDevice = pActor->GetDevice(true))
					{
						if (pDevice->GetState() == CHUDState::EHudStates::eIdle)
						{
							pDevice->PlayAnimIdle();
						}
					}
				}
				else
				{
					if (CHudItem* pWeap = active_item != nullptr ? active_item->cast_hud_item() : nullptr)
					{
						if (!pWeap->IsHidden())
						{
							pWeap->OnMovementChanged(cmd);
						}
					}

					if (CCustomDevice* pDevice = pActor->GetDevice(true))
					{
						if (!pDevice->IsHidden())
						{
							pDevice->OnMovementChanged(cmd);
						}
					}
				}
			}
		}
	}

	UpdateMovementLayers();
}

script_layer* player_hud::PlayBlendAnm(const shared_str& name, float speed, float power, Fvector2 blend_factors, bool looped, bool mix, bool restart, u8 part, u8 item, u8 state)
{
	if (restart)
	{
		StopBlendAnm(name);
	}

	for (script_layer* cycle_anim : m_script_layers)
	{
		if (cycle_anim->name == name)
		{
			cycle_anim->Play(name, speed, power, blend_factors, looped, mix, part, item, state);
			return cycle_anim;
		}
	}

	return m_script_layers.emplace_back(new script_layer(name, speed, power, blend_factors, looped, mix, part, item, state));
}

void player_hud::StopBlendAnm(const shared_str& name, bool bForce)
{
	for (script_layer* anm : m_script_layers)
	{
		if (anm->name == name)
		{
			anm->Stop(bForce);
			return;
		}
	}
}

void player_hud::StopAllBlendAnms(bool bForce)
{
	for (script_layer* anm : m_script_layers)
	{
		anm->Stop(bForce);
	}
}

bool player_hud::IsBlendAnmActive(const shared_str& name)
{
	for (script_layer* anm : m_script_layers)
	{
		if (anm->name == name)
		{
			if (anm->active)
			{
				return true;
			}
		}
	}

	return false;
}

void script_layer::CallStartCallback()
{
	if (item == 2)
	{
		for (int i = 0; i < item; i++)
		{
			if (g_player_hud->attached_item(i) && g_player_hud->attached_item(i)->m_parent_hud_item)
			{
				g_player_hud->attached_item(i)->m_parent_hud_item->OnBlendStart(state);
			}
		}
	}
	else
	{
		if (g_player_hud->attached_item(item) && g_player_hud->attached_item(item)->m_parent_hud_item)
		{
			g_player_hud->attached_item(item)->m_parent_hud_item->OnBlendStart(state);
		}
	}
}

void script_layer::CallEndCallback()
{
	if (state == EBlendLayers::eNone)
	{
		return;
	}

	if (item == 2)
	{
		for (int i = 0; i < item; i++)
		{
			if (g_player_hud->attached_item(i) && g_player_hud->attached_item(i)->m_parent_hud_item)
			{
				g_player_hud->attached_item(i)->m_parent_hud_item->OnBlendEnd(state);
			}
		}
	}
	else
	{
		if (g_player_hud->attached_item(item) && g_player_hud->attached_item(item)->m_parent_hud_item)
		{
			g_player_hud->attached_item(item)->m_parent_hud_item->OnBlendEnd(state);
		}
	}

	state = EBlendLayers::eNone;
}

bool player_hud::check_anim(const shared_str& anim_name, u16 place_idx)
{
	if (place_idx != u16(-1) && (place_idx >= std::size(m_attached_items) || !m_attached_items[place_idx]))
	{
		return false;
	}

	MotionID Motion;
	if (place_idx < std::size(m_attached_items) && m_attached_items[place_idx])
	{
		if (m_attached_items[place_idx]->m_hand_motions.find_motion(anim_name))
		{
			return true;
		}
	}
	else
	{
		Motion = m_model->ID_Cycle_Safe(anim_name);

		if (Motion && Motion.valid())
		{
			return true;
		}
	}

	return false;
}

MotionID player_hud::animator_motion(const shared_str& anim_name, u16 place_idx, u8 anm_idx, float& speed, player_hud_motion*& anm)
{
	anm = nullptr;
	if (place_idx < std::size(m_attached_items) && m_attached_items[place_idx])
	{
		anm = m_attached_items[place_idx]->m_hand_motions.find_motion(anim_name);
		if (anm != nullptr)
		{
			speed *= anm->m_anim_speed;
			return anm->m_animations[anm_idx].mid;
		}

		Msg("! Animation [%s] not found in %s motion container!", anim_name.c_str(), m_attached_items[place_idx]->m_sect_name.c_str());
		return MotionID();
	}

	const MotionID motion = m_model != nullptr ? m_model->ID_Cycle_Safe(anim_name) : MotionID();
	if (m_model != nullptr && !motion.valid())
	{
		Msg("! Animation [%s] not found in %s motion container!", anim_name.c_str(), section_name().c_str());
	}

	return motion;
}

bool player_hud::animator_play(const shared_str& anim_name, u16 place_idx, u16 part_id, bool bMixIn, float speed, u8 anm_idx, bool impact_on_item, bool similar_check, PlayCallback Callback, LPVOID CallbackParam, bool UpdateCallbackType)
{
	player_hud_motion* anm = nullptr;
	const MotionID motion = animator_motion(anim_name, place_idx, anm_idx, speed, anm);
	if (anm != nullptr && impact_on_item)
	{
		const shared_str& item_anm_name = anm->m_base_name != anm->m_additional_name ? anm->m_additional_name : anm->m_animations[anm_idx].name;
		m_attached_items[place_idx]->anim_play(item_anm_name, bMixIn ? EHudMixType::eMixAll : EHudMixType::eNoMix, speed);
	}

	const auto AnyBlend = [this](u16 Part, const auto& Pred)
	{
		for (u32 i = 0, Count = m_model->LL_PartBlendsCount(Part); i < Count; ++i)
		{
			const CBlend* Blend = m_model->LL_PartBlend(Part, i);
			if (Blend != nullptr && Pred(*Blend))
			{
				return true;
			}
		}

		return false;
	};

	const u16 Parts = m_model != nullptr ? m_model->partitions().count() : 0;
	for (u16 Part = 0; Part < Parts; ++Part)
	{
		if (AnyBlend(Part, [&motion](const CBlend& Blend) { return Blend.motionID != motion && Blend.stop_at_end; }))
		{
			ResetBlockedPartID();
			return false;
		}
	}

	m_blocked_part_idx = part_id;

	CBlend* B = nullptr;
	if (m_model)
	{
		const auto Same = [&](u16 Part) { return AnyBlend(Part, [&motion](const CBlend& Blend) { return Blend.motionID == motion; }); };
		bool Playing = false;
		if (similar_check)
		{
			if (part_id <= 2)
			{
				Playing = Same(part_id);
			}
			else if (part_id == u16(-1))
			{
				Playing = Same(m_model->LL_GetMotionDef(motion)->bone_or_part);
			}
			else
			{
				for (u16 Part = 0; Part < Parts && !Playing; ++Part)
				{
					Playing = Same(Part);
				}
			}
		}

		if (Playing)
		{
			ResetBlockedPartID();
			return false;
		}

		if (part_id <= 2)
		{
			B = m_model->PlayCycle(part_id, motion, bMixIn, Callback, CallbackParam);
		}
		else if (part_id == u16(-1))
		{
			B = m_model->PlayCycle(motion, bMixIn, Callback, CallbackParam);
		}
		else
		{
			for (u16 Part = 0; Part < 3; ++Part)
			{
				B = m_model->PlayCycle(Part, motion, bMixIn, Callback, CallbackParam);
			}
		}
	}

	if(B)
	{
		B->update_callback = UpdateCallbackType;
		B->speed *= speed;
	}
	else
	{
		if(Callback)
		{
			CBlend B;
			B.CallbackParam = CallbackParam;
			Callback(&B);
		}
		ResetBlockedPartID();
		return false;
	}

	return true;
}

void player_hud::animator_fx_play(const shared_str& anim_name, u16 place_idx, u16 part_id, u8 anm_idx, float blendAccrue, float blendFalloff, float Speed, float Power)
{
	player_hud_motion* anm = nullptr;
	const MotionID motion = animator_motion(anim_name, place_idx, anm_idx, Speed, anm);
	CMotionDef* m_def = m_model->LL_GetMotionDef(motion);
	if (m_def == nullptr)
	{
		return;
	}

	const auto Play = [&](u16 Bone)
	{
		m_model->LL_PlayFX(Bone, motion, m_def->Accrue() * blendAccrue, m_def->Falloff() * blendFalloff, m_def->Speed() * Speed, m_def->Power() * Power);
	};

	if (part_id <= 2 || part_id == u16(-1))
	{
		for (u32 Bone : m_model->partitions().part(part_id <= 2 ? part_id : m_def->bone_or_part).bones)
		{
			Play(u16(Bone));
		}
	}
	else
	{
		for (const auto& [Name, Bone] : *m_model->dcast_PKinematics()->LL_Bones())
		{
			Play(Bone);
		}
	}
}

static shared_str DefaultPlayerHudSection()
{
	static shared_str actorHudDefault = pSettings->read_if_exists<str_c>(
		"actor", "player_hud_default", "actor_hud");
	return actorHudDefault;
}

void player_hud::load_default()
{
	load(DefaultPlayerHudSection());
}

void player_hud::RequestDefault()
{
	PendingDefaultSect = DefaultPlayerHudSection();
	for (const char* Line : { "visual", "legs_visual", "visual_watches" })
	{
		if (pSettings->line_exist(PendingDefaultSect, Line))
		{
			::Render->model_Request(pSettings->r_string(PendingDefaultSect, Line), EModelRequestPriority::High);
		}
	}
}

void player_hud::RequestAllHands()
{
	static bool IsRequested = false;
	if (IsRequested)
	{
		return;
	}
	IsRequested = true;

	PROF_EVENT("player_hud::RequestAllHands");
	xr_hash_set<shared_str> Sections;
	Sections.insert(DefaultPlayerHudSection());
	for (CInifile::Sect& Sect : pSettings->sections())
	{
		if (Sect.line_exist("player_hud_section"))
		{
			Sections.insert(pSettings->r_string(Sect.Name, "player_hud_section"));
		}
	}

	u32 Count = 0;
	for (const shared_str& Section : Sections)
	{
		if (!pSettings->section_exist(Section))
		{
			continue;
		}

		for (const char* Line : { "visual", "legs_visual", "visual_watches" })
		{
			if (!pSettings->line_exist(Section, Line))
			{
				continue;
			}

			const char* Visual = pSettings->r_string(Section, Line);
			string_path FileName;
			xr_strconcat(FileName, Visual, strext(Visual) ? "" : ".ogf");
			if (FS.exist(_game_meshes_, FileName))
			{
				::Render->model_Request(Visual, EModelRequestPriority::Low);
				++Count;
			}
		}
	}
	Msg("* Hands of %u player hud sections: %u models requested", u32(Sections.size()), Count);
}

void player_hud::FinishDefaultLoad(bool IsEarly)
{
	if (!PendingDefaultSect.size())
	{
		return;
	}

#ifdef DEBUG
	if (IsEarly)
	{
		Msg("! player_hud loaded before the end of level loading");
	}
#endif
	PROF_EVENT("player_hud::FinishDefaultLoad");
	const shared_str Section = PendingDefaultSect;
	PendingDefaultSect = nullptr;
	load(Section);
}

animator_item* player_hud::create_animator_item(CHudAnimatorBase* animator, const shared_str& section)
{
	if (m_animator_item && m_animator_item->m_section != section)
	{
		xr_delete(m_animator_item);
	}

	if (!m_animator_item)
	{
		m_animator_item = new animator_item(animator, this, section);
	}

	return m_animator_item;
}

void player_hud::delete_animator_item()
{
	if (m_animator_item)
	{
		xr_delete(m_animator_item);
	}
}

animator_item::animator_item(CHudAnimatorBase* animator, player_hud* pParent, const shared_str& section) : m_parent(pParent), m_section(section), m_animator(animator)
{
	if (pSettings->line_exist(section, "item_visual"))
	{
		const shared_str& visual_name = pSettings->r_string(section, "item_visual");
		m_item = PKinematics(::Render->model_Create(visual_name.c_str()));

		m_has_fire_point =  pSettings->line_exist(section, "fire_bone");
		if (m_has_fire_point)
		{
			m_fire_bone = m_item->LL_BoneID(pSettings->r_string(section, "fire_bone"));
			m_fire_point_offset = pSettings->r_fvector3(section, "fire_point");
		}
		else
			m_fire_point_offset.set(0, 0, 0);

		m_item_attach[EHudOffsetAxis::eAxisPos] = pSettings->read_if_exists<Fvector3>(section.c_str(), "item_position", zero_vel);
		m_item_attach[EHudOffsetAxis::eAxisRot] = pSettings->read_if_exists<Fvector3>(section.c_str(), "item_orientation", zero_vel);
	}

	m_hands_positions.Load(section, UI().is_widescreen());

	m_hand_motions.load(pParent->GetModel(), section);
}

animator_item::~animator_item()
{
	m_animator = nullptr;
	IsPlaying = false;
	if (m_item)
	{
		IRenderVisual* v = m_item->dcast_RenderVisual();
		::Render->model_Delete(v);
		m_item = nullptr;
	}
}

void animator_item::update(bool bForce)
{
	if (!m_item)
		return;

	if (!bForce && m_upd_firedeps_frame == Device.dwFrame)
		return;

	Fvector ypr = m_item_attach[EHudOffsetAxis::eAxisRot];
	ypr.mul(PI / 180.f);
	m_attach_offset.setHPB(ypr.x, ypr.y, ypr.z);
	m_attach_offset.translate_over(m_item_attach[EHudOffsetAxis::eAxisPos]);

	m_parent->calc_transform(0, m_attach_offset, m_item_transform);
	m_upd_firedeps_frame = Device.dwFrame;

	IKinematicsAnimated* ka = m_item->dcast_PKinematicsAnimated();
	if (ka)
	{
		ka->UpdateTracks();
		ka->dcast_PKinematics()->CalculateBones_Invalidate();
		ka->dcast_PKinematics()->CalculateBones(true);
	}
}

void animator_item::render()
{
	if (!m_item)
	{
		return;
	}

	::Render->set_Transform(m_item_transform);
	::Render->add_Visual(m_item->dcast_RenderVisual(), true);
}

void animator_item::anim_play(const shared_str& item_anm_name, bool bMixIn, float speed)
{
	if (m_item->dcast_PKinematicsAnimated())
	{
		IKinematicsAnimated* ka = m_item->dcast_PKinematicsAnimated();

		MotionID M2 = ka->ID_Cycle_Safe(item_anm_name);
		if (!M2.valid())
			M2 = ka->ID_Cycle_Safe("idle");
		else
			if (bDebug)
				Msg("playing item animation [%s]", item_anm_name.c_str());

		u16 root_id = m_item->LL_GetBoneRoot();
		CBoneInstance& root_binst = m_item->LL_GetBoneInstance(root_id);
		root_binst.set_callback_overwrite(true);
		root_binst.mTransform.identity();

		u16 pc = ka->partitions().count();
		for (u16 pid = 0; pid < pc; ++pid)
		{
			CBlend* B = ka->PlayCycle(pid, M2, bMixIn);
			R_ASSERT(B);
			B->speed *= speed;
		}

		m_item->CalculateBones_Invalidate();
	}
}

u32 animator_item::anim_play(const shared_str& anm_name_b, bool bMixIn, const CMotionDef*& md)
{
	player_hud_motion* anm = m_hand_motions.find_motion(anm_name_b);

	u8 rnd_idx = (u8)Random.randI(anm->m_animations.size());
	const motion_descr& M = anm->m_animations[rnd_idx];
	float speed = anm->m_anim_speed;

	if (m_animator->IsTimingOnly())
	{
		// Preserve the selected motion's marks and duration without playing hands, item or camera.
		IsPlaying = false;
		return m_parent->motion_length(M.mid, md, speed, m_parent->GetModel());
	}

	u32 ret = m_parent->anim_play(0, M.mid, bMixIn, md, speed, nullptr);
	
	if (m_item)
	{
		if (auto ka = m_item->dcast_PKinematicsAnimated())
		{
			shared_str item_anm_name;
			if (anm->m_base_name != anm->m_additional_name)
				item_anm_name = anm->m_additional_name;
			else
				item_anm_name = M.name;

			anim_play(item_anm_name, bMixIn, speed);

			for (auto& bpart_anim : anm->m_bone_parts) {
				MotionID M3 = ka->ID_Cycle_Safe(bpart_anim);

				if (M3.valid()) {
					CBlend* B = ka->PlayCycle(M3, bMixIn);
					if (B)
					{
						B->speed *= speed;
					}
				}
			}
		}
	}

	IsPlaying = true;

	if (Level().CurrentControlEntity())
	{
		CActor* current_actor = static_cast<CActor*>(Level().CurrentControlEntity());
		VERIFY(current_actor);
		string_path ce_path;
		string_path anm_name;
		xr_strconcat(anm_name, "camera_effects\\weapon\\", M.name.c_str(), ".anm");
		if (g_camera_anims && FS.exist(ce_path, "$game_anims$", anm_name)) {
			CEffectorCam* ec = current_actor->Cameras().GetCamEffector(eCEWeaponAction);
			if (ec)
				current_actor->Cameras().RemoveCamEffector(eCEWeaponAction);
			CAnimatorCamEffector* e = new CAnimatorCamEffector();
			e->SetType(eCEWeaponAction);
			e->SetHudAffect(false);
			e->SetCyclic(false);
			e->Start(anm_name);
			current_actor->Cameras().AddCamEffector(e);
		}
	}
	return ret;
}

void animator_item::update_hud_additional(Fmatrix& trans)
{
	m_animator->UpdateHudAdditonal(trans);
}

Fvector& animator_item::hands_attach_pos()
{
	return m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisPos][EHudOffsetType::eDefault];
}

Fvector& animator_item::hands_attach_rot()
{
	return m_hands_positions.hands_offsets[EHudOffsetAxis::eAxisRot][EHudOffsetType::eDefault];
}

void animator_item::setup_firedeps(firedeps& fd)
{
	update							(false);
	if(m_has_fire_point)
	{
		if (m_fire_bone == BI_NONE)
			return;

		Fmatrix& fire_mat								= m_item->LL_GetTransform(m_fire_bone);
		fire_mat.transform_tiny							(fd.vLastFP, m_fire_point_offset);
		m_item_transform.transform_tiny					(fd.vLastFP);
		fd.vLastFP = m_parent->ToWorld(fd.vLastFP);

		fd.vLastFD.set									(0.f,0.f,1.f);
		m_item_transform.transform_dir					(fd.vLastFD);
		VERIFY(_valid(fd.vLastFD));
		VERIFY(_valid(fd.vLastFD));

		fd.m_FireParticlesXForm.identity				();
		fd.m_FireParticlesXForm.k.set					(fd.vLastFD);
		Fvector::generate_orthonormal_basis_normalized	(	fd.m_FireParticlesXForm.k,
															fd.m_FireParticlesXForm.j, 
															fd.m_FireParticlesXForm.i);
		VERIFY(_valid(fd.m_FireParticlesXForm));
	}
}

bool animator_item::NeedMovementBlend()
{
	return m_animator->NeedMovementBlend() && IsPlaying;
}

void player_hud::FingerCallback(CBoneInstance* B)
{
	BoneCallbackParams* params = static_cast<BoneCallbackParams*>(B->callback_param());

	Fvector& target = params->m_target;
	Fvector& current = params->m_current;


	current = EulerYawPitchRollInertion(current, target, 1.0f, Device.fTimeDelta);

	Fmatrix rotation;
	rotation.identity();
	rotation.setHPB(current.y, -current.x, current.z);

	B->mTransform.mulB_43(rotation);
}

static struct
{
	xr_hash_map<shared_str, shared_str> Sources;
	xr_hash_map<shared_str, shared_str> ByName;
	xr_hash_set<shared_str> Idles;
	bool Built = false;
} g_retarget_sources;

void ResetHudRetargetSources()
{
	g_retarget_sources = {};
}

static const shared_str& hud_retarget_source_idle(const shared_str& motion)
{
	auto& sources = g_retarget_sources.Sources;
	auto& idles = g_retarget_sources.Idles;
	bool& built = g_retarget_sources.Built;
	if (!built)
	{
		built = true;
		string128 name;
		const auto read_list = [&name](CInifile::Sect& sect, const char* key, xr_vector<shared_str>& list)
		{
			const char* value = nullptr;
			if (sect.line_exist(key, &value) && value != nullptr)
			{
				for (int i = 0, count = _GetItemCount(value); i < count; ++i)
				{
					list.emplace_back(_GetItem(value, i, name));
				}
			}
		};

		for (int pass = 0; pass < 3; ++pass)
		{
			for (CInifile::Sect& sect : pSettings->sections())
			{
				const char* idle = nullptr;
				if (!sect.line_exist("anm_idle", &idle) || idle == nullptr || _GetItemCount(idle) == 0)
				{
					continue;
				}

				const bool motion_set = !sect.line_exist("item_visual") && !sect.line_exist("visual");
				if (motion_set != (pass == 0))
				{
					continue;
				}

				const shared_str idle_motion = _GetItem(idle, 0, name);
				idles.insert(idle_motion);
				xr_vector<shared_str> retarget;
				read_list(sect, "retarget_motions", retarget);

				for (const CInifile::Item& line : sect.Data)
				{
					const char* alias = line.first.c_str();
					if (alias == nullptr || strstr(alias, "anm_") != alias || strstr(alias, "anm_bp_") == alias || line.second.size() == 0
						|| (motion_set ? xr_strcmp(alias, "anm_idle") == 0 : strstr(alias, "anm_idle") == alias || hud_motion_listed(retarget, line.first) != (pass == 2)))
					{
						continue;
					}

					sources.try_emplace(shared_str(_GetItem(line.second.c_str(), 0, name)), idle_motion);
				}
			}
		}
	}

	auto& by_name = g_retarget_sources.ByName;
	if (const auto named = by_name.find(motion); named != by_name.end())
	{
		return named->second;
	}

	shared_str found;
	xr_string prefix = motion.c_str() != nullptr ? motion.c_str() : "";
	for (size_t split = prefix.rfind('_'); split != xr_string::npos && split > 0; split = prefix.rfind('_'))
	{
		prefix.resize(split);
		const shared_str candidate = (prefix + "_idle").c_str();
		if (idles.contains(candidate))
		{
			found = candidate;
			break;
		}
	}

	if (found.size() == 0)
	{
		if (const auto it = sources.find(motion); it != sources.end())
		{
			found = it->second;
		}
	}

	return by_name.try_emplace(motion, found).first->second;
}

void attachable_hud_item::PlayRetargetBase(const shared_str& alias)
{
	player_hud_motion* base = m_hand_motions.find_motion(alias);
	if (base == nullptr || base->m_animations.empty() || g_player_hud->GetModel() == nullptr)
	{
		return;
	}

	const motion_descr& M = base->m_animations[0];
	g_player_hud->CycleFade = FreshAttach ? 0.f : CrossfadeNext && Rig.draw_hide_blend > 0.f ? Rig.draw_hide_blend : Rig.idle_fade;
	g_player_hud->CycleMode = {};
	g_player_hud->CycleMode.Type = EHudCycleMode::KeepBase;

	const CMotionDef* md = nullptr;
	g_player_hud->anim_play(m_attach_place_idx, M.mid, false, md, 1.f, nullptr);
	if (m_model->dcast_PKinematicsAnimated() != nullptr)
	{
		anim_play(base->m_base_name != base->m_additional_name ? base->m_additional_name : M.name, eNoMix, 1.f, base);
	}

	g_player_hud->CycleFade = 0.f;
	g_player_hud->CycleMode = {};
}

bool attachable_hud_item::RetargetMode(const shared_str& motion, shared_str& reference) const
{
	reference = nullptr;
	if (m_model_combined)
	{
		return false;
	}

	const auto base_name = [this](const char* alias)
	{
		for (const player_hud_motion& it : m_hand_motions.m_anims)
		{
			if (it.m_alias_name == alias)
			{
				return it.m_base_name;
			}
		}

		return shared_str();
	};

	if (!hud_motion_listed(RetargetMotions, motion))
	{
		return false;
	}

	const shared_str& source = hud_retarget_source_idle(base_name(motion.c_str()));
	if (RetargetReference.size() != 0 && source == RetargetSource)
	{
		reference = RetargetReference;
		return true;
	}

	const player_hud_motion* own_idle = OwnIdle();
	const shared_str own = own_idle != nullptr ? own_idle->m_base_name : shared_str();
	if (source.size() != 0 ? source != own : RetargetReference.size() != 0)
	{
		reference = source.size() != 0 ? source : RetargetReference;
		return true;
	}

	reference = own.size() != 0 ? own : GripIdleReference;
	return GripIdleReference.size() != 0;
}

bool attachable_hud_item::RetargetLayer(const shared_str& alias, MotionID& motion, shared_str& reference) const
{
	const auto It = RetargetLayers.find(alias);
	if (It == RetargetLayers.end() || m_model_combined || g_player_hud->GetModel() == nullptr || hud_motion_listed(RetargetMotions, alias))
	{
		return false;
	}

	const MotionID Layer = g_player_hud->GetModel()->ID_Cycle_Safe(It->second.Motion);
	if (!Layer.valid())
	{
		return false;
	}

	motion = Layer;
	reference = It->second.Reference;
	return true;
}

void attachable_hud_item::LoadRetargetLayers()
{
	RetargetLayers.clear();
	for (auto It = RetargetMotions.begin(); It != RetargetMotions.end();)
	{
		if (!pSettings->section_exist(*It))
		{
			++It;
			continue;
		}

		const shared_str Reference = pSettings->read_if_exists<str_c>(*It, "retarget_reference", nullptr);
		for (const CInifile::Item& Line : pSettings->r_section(*It).Data)
		{
			if (strstr(Line.first.c_str(), "anm_") == Line.first.c_str() && Line.second.size() != 0)
			{
				string128 Motion;
				RetargetLayers[Line.first] = { _GetItem(Line.second.c_str(), 0, Motion), Reference };
			}
		}

		It = RetargetMotions.erase(It);
	}
}

const player_hud_motion* attachable_hud_item::OwnIdle() const
{
	const player_hud_motion* numbered = nullptr;
	for (const player_hud_motion& it : m_hand_motions.m_anims)
	{
		if (it.m_animations.empty())
		{
			continue;
		}

		if (it.m_alias_name == "anm_idle")
		{
			return &it;
		}

		const char* name = it.m_alias_name.c_str();
		if (numbered == nullptr && strstr(name, "anm_idle_") == name && isdigit(static_cast<unsigned char>(name[9])))
		{
			numbered = &it;
		}
	}

	return numbered;
}

MotionID attachable_hud_item::AliasMotion(const char* alias) const
{
	for (const player_hud_motion& it : m_hand_motions.m_anims)
	{
		if (it.m_alias_name == alias && !it.m_animations.empty())
		{
			return it.m_animations[0].mid;
		}
	}

	return MotionID();
}

bool attachable_hud_item::SprintLayered() const
{
	if (m_model_combined || !CCameraRig::Enabled() || !AliasMotion("anm_idle_sprint").valid())
	{
		return false;
	}

	const shared_str alias = "anm_idle_sprint";
	return hud_motion_listed(RetargetMotions, alias) || hud_motion_listed(AdditiveMotions, alias);
}

shared_str attachable_hud_item::SprintLayerReference() const
{
	shared_str reference;
	RetargetMode("anm_idle_sprint", reference);
	if (reference.size() != 0)
	{
		return reference;
	}

	if (AdditiveReference.size() != 0)
	{
		return AdditiveReference;
	}

	if (const player_hud_motion* idle = OwnIdle())
	{
		return idle->m_base_name;
	}

	return reference;
}

bool attachable_hud_item::AdditiveAlias(const shared_str& alias) const
{
	if (strstr(alias.c_str(), "anm_idle_sprint") == alias.c_str() && SprintLayered())
	{
		return true;
	}

	shared_str reference;
	return RetargetMode(alias, reference) || hud_motion_listed(AdditiveMotions, alias);
}
