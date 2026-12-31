#include "StdAfx.h"
#include "ImUtils.h"
#include "Viewer/ViewerSession.h"
#include "../Actor.h"
#include "../ActorEffector.h"
#include "../CameraRig.h"
#include "../HudItem.h"
#include "../Inventory.h"
#include "../player_hud.h"
#include "../PlayerHudIK.h"
#include "../../Include/xrRender/animation_blend.h"
#include "../../xrEngine/SkeletonMotions.h"

static struct
{
	int			Selected = -1;
	int			Variant = 0;
	CHudItem*	Item = nullptr;
	shared_str	Motion;
	shared_str	Camera;
	MotionID	ArmsMotion;
	MotionID	ItemMotion;
	MotionID	AdditiveMotion;
	MotionID	AdditiveReference;
	shared_str	AdditiveName;
	string64	AdditiveFilter = {};
	float		OmfSpeed = 1.f;
	float		BaseSpeed = 1.f;
	float		ItemBaseSpeed = 1.f;
	float		Speed = 1.f;
	float		PrevTime = 0.f;
	bool		Playing = false;
	bool		Paused = false;
	bool		Keys = true;
}
imgui_hud_motion_player;

constexpr float HudMotionPlayerAdditiveEnterTime = 0.1f;
constexpr float HudMotionPlayerAdditiveExitTime = 0.3f;

static void HudMotionPlayerToolbarItem(float Width)
{
	const float RightEdge = ImGui::GetCursorScreenPos().x + ImGui::GetContentRegionAvail().x;
	if (RightEdge - ImGui::GetItemRectMax().x - ImGui::GetStyle().ItemSpacing.x < Width)
	{
		ImGui::NewLine();
	}
	else
	{
		ImGui::SameLine();
	}
}

template <typename Func>
static CBlend* HudMotionPlayerFind(IKinematicsAnimated* model, MotionID motion, const Func& func)
{
	if (model == nullptr || !motion.valid())
	{
		return nullptr;
	}

	for (u16 part = 0; part < MAX_PARTS; ++part)
	{
		for (u32 i = 0, count = model->LL_PartBlendsCount(part); i < count; ++i)
		{
			CBlend* blend = model->LL_PartBlend(part, i);
			if (blend != nullptr && blend->motionID == motion && blend->blend_state() != CBlend::eFREE_SLOT && func(*blend))
			{
				return blend;
			}
		}
	}

	return nullptr;
}

static CBlend* HudMotionPlayerBlend(IKinematicsAnimated* model, MotionID motion)
{
	CBlend* active = HudMotionPlayerFind(model, motion, [](CBlend& blend) { return blend.blend_state() != CBlend::eFalloff; });
	return active != nullptr ? active : HudMotionPlayerFind(model, motion, [](CBlend&) { return true; });
}

template <typename Func>
static void HudMotionPlayerForEach(IKinematicsAnimated* model, MotionID motion, const Func& func)
{
	HudMotionPlayerFind(model, motion, [&func](CBlend& blend)
	{
		func(blend);
		return false;
	});
}

static IKinematicsAnimated* HudMotionPlayerArmsModel(attachable_hud_item* item)
{
	return item->m_model_combined ? item->m_model->dcast_PKinematicsAnimated() : g_player_hud->GetModel();
}

static IKinematicsAnimated* HudMotionPlayerItemModel(attachable_hud_item* item)
{
	return item->m_model_combined ? nullptr : item->m_model->dcast_PKinematicsAnimated();
}

static bool HudMotionPlayerIsIdle(const shared_str& motion)
{
	return strstr(motion.c_str(), "anm_idle") == motion.c_str();
}

static bool HudMotionPlayerWeaponGrip(const shared_str& motion)
{
	return HudMotionPlayerIsIdle(motion) || strstr(motion.c_str(), "anm_shot") != nullptr || strstr(motion.c_str(), "anm_shoot") != nullptr;
}

static void HudMotionPlayerSetTime(attachable_hud_item* item, float normalized)
{
	auto& state = imgui_hud_motion_player;
	HudMotionPlayerForEach(HudMotionPlayerArmsModel(item), state.ArmsMotion, [normalized](CBlend& blend)
	{
		blend.timeCurrent = normalized * blend.timeTotal;
	});
	HudMotionPlayerForEach(HudMotionPlayerItemModel(item), state.ItemMotion, [normalized](CBlend& blend)
	{
		blend.timeCurrent = normalized * blend.timeTotal;
	});
}

static void HudMotionPlayerApplyPlayback(attachable_hud_item* item)
{
	auto& state = imgui_hud_motion_player;
	const bool playing = !state.Paused;
	const float speed = state.Speed;
	const float item_speed = state.BaseSpeed > EPS ? state.ItemBaseSpeed * state.Speed / state.BaseSpeed : state.Speed;

	HudMotionPlayerForEach(HudMotionPlayerArmsModel(item), state.ArmsMotion, [playing, speed](CBlend& blend)
	{
		blend.playing = playing;
		blend.speed = speed;
	});
	HudMotionPlayerForEach(HudMotionPlayerItemModel(item), state.ItemMotion, [playing, item_speed](CBlend& blend)
	{
		blend.playing = playing;
		blend.speed = item_speed;
	});
}

static void HudMotionPlayerSyncCamera(const CBlend& blend)
{
	auto& state = imgui_hud_motion_player;
	CActor* actor = Actor();
	if (actor == nullptr || state.Camera.size() == 0 || !CCameraRig::Enabled())
	{
		return;
	}

	const float omf = state.OmfSpeed > EPS ? state.OmfSpeed : 1.f;
	actor->Cameras().Rig().PreviewAnim(state.Camera.c_str(), crcMotion, blend.timeCurrent / omf, state.Paused ? 0.f : state.Speed / omf);
}

static void HudMotionPlayerStop()
{
	auto& state = imgui_hud_motion_player;
	state.Playing = false;
	state.Paused = false;
	state.ArmsMotion = MotionID();
	state.ItemMotion = MotionID();
	state.Camera = nullptr;

	if (g_player_hud != nullptr)
	{
		g_player_hud->PreviewGripBlocked = false;
	}
}

static void HudMotionPlayerSmoothAdditiveExit(IKinematicsAnimated* Arms)
{
	constexpr float Rate = 1.f / HudMotionPlayerAdditiveExitTime;
	for (u16 Part = 0, Count = Arms->partitions().count(); Part < Count; ++Part)
	{
		for (u32 i = 0, Blends = Arms->LL_PartBlendsCount(Part); i < Blends; ++i)
		{
			CBlend* Blend = Arms->LL_PartBlend(Part, i);
			if (Blend == nullptr || Blend->channel != ADDITIVE_CHANNEL || Blend->blend_state() == CBlend::eFREE_SLOT)
			{
				continue;
			}

			if (Blend->blend_state() == CBlend::eFalloff)
			{
				Blend->blendFalloff = Rate;
			}
			else
			{
				Blend->blendAmount = EPS_S;
				Blend->blendAccrue = Rate;
			}
		}
	}
}

static void HudMotionPlayerClearAdditive()
{
	auto& state = imgui_hud_motion_player;
	state.AdditiveMotion = MotionID();
	state.AdditiveReference = MotionID();
	state.AdditiveName = nullptr;
}

static bool HudMotionPlayerIsTransition(const CHudItem* hud_item)
{
	if (hud_item == nullptr)
	{
		return true;
	}
	const u8 state = hud_item->GetState();
	return state == CHUDState::eShowing || state == CHUDState::eHiding;
}

static void HudMotionPlayerIdle(CHudItem* hud_item)
{
	auto& state = imgui_hud_motion_player;
	const bool additive = state.Playing && state.AdditiveMotion.valid() && state.ArmsMotion == state.AdditiveMotion;
	HudMotionPlayerStop();
	if (!HudMotionPlayerIsTransition(hud_item) && !hud_item->IsHidden())
	{
		hud_item->PlayAnimIdle();
	}

	if (additive && g_player_hud != nullptr && g_player_hud->GetModel() != nullptr)
	{
		HudMotionPlayerSmoothAdditiveExit(g_player_hud->GetModel());
	}
}

static void HudMotionPlayerPlay(CHudItem* hud_item, attachable_hud_item* item, const shared_str& motion, bool paused, EHudMixType mix = EHudMixType::eMixHands)
{
	if (HudMotionPlayerIsTransition(hud_item))
	{
		return;
	}
	auto& state = imgui_hud_motion_player;
	const player_hud_motion* anm = item->m_hand_motions.find_motion(motion);
	if (anm == nullptr || anm->m_animations.empty())
	{
		return;
	}

	const u8 variant = u8(std::clamp(state.Variant, 0, int(anm->m_animations.size()) - 1));
	hud_item->StopCurrentAnimWithoutCallback();
	item->ForcedVariant = variant;
	const u32 played = hud_item->PlayHUDMotion_noCB(motion, mix, true);
	item->ForcedVariant = u8(-1);
	if (played == 0)
	{
		return;
	}

	const motion_descr& descr = anm->m_animations[variant];
	state.Item = hud_item;
	state.Motion = motion;
	state.Camera = shared_str().printf("camera_effects\\weapon\\%s.anm", descr.name.c_str());
	state.ArmsMotion = descr.mid;
	state.ItemMotion = MotionID();
	state.Playing = true;
	state.Paused = paused;
	state.PrevTime = 0.f;

	IKinematicsAnimated* arms = HudMotionPlayerArmsModel(item);
	CMotionDef* def = arms->LL_GetMotionDef(descr.mid);
	state.OmfSpeed = def != nullptr ? def->Speed() : 1.f;
	const CBlend* blend = HudMotionPlayerBlend(arms, descr.mid);
	state.BaseSpeed = blend != nullptr ? blend->speed : state.OmfSpeed;
	state.ItemBaseSpeed = state.BaseSpeed;
	state.Speed = state.BaseSpeed;

	if (IKinematicsAnimated* item_model = HudMotionPlayerItemModel(item))
	{
		const u32 count = item_model->LL_PartBlendsCount(0);
		if (count > 0)
		{
			const CBlend* item_blend = item_model->LL_PartBlend(0, count - 1);
			state.ItemMotion = item_blend->motionID;
			state.ItemBaseSpeed = item_blend->speed;
		}
	}

	g_player_hud->PreviewGripBlocked = !HudMotionPlayerWeaponGrip(motion);
	HudMotionPlayerApplyPlayback(item);
}

static void HudMotionPlayerPlayAdditive(CHudItem* hud_item, attachable_hud_item* item, bool paused)
{
	if (HudMotionPlayerIsTransition(hud_item))
	{
		return;
	}
	auto& state = imgui_hud_motion_player;
	IKinematicsAnimated* Arms = g_player_hud->GetModel();
	CMotionDef* Def = Arms != nullptr && !item->m_model_combined && state.AdditiveMotion.valid() ? Arms->LL_GetMotionDef(state.AdditiveMotion) : nullptr;
	const shared_str Base = hud_item->SetCurrentStateAnimation(hud_item->SetCurrentIdleAnimation());
	if (Def == nullptr || !hud_item->HudAnimationExist(Base))
	{
		return;
	}

	hud_item->StopCurrentAnimWithoutCallback();
	hud_item->PlayHUDMotion_noCB(Base, EHudMixType::eMixHands, true);

	constexpr float Rate = 1.f / HudMotionPlayerAdditiveEnterTime;
	for (u16 Part = 0, Count = Arms->partitions().count(); Part < Count; ++Part)
	{
		Arms->LL_FadeCycle(Part, Rate, 1 << ADDITIVE_CHANNEL);
		if (CBlend* Blend = Arms->LL_PlayCycle(Part, state.AdditiveMotion, false, 1.f, Rate, Def->Speed(), true, nullptr, nullptr, ADDITIVE_CHANNEL))
		{
			Blend->additive_ref = state.AdditiveReference;
			Blend->fall_at_end = false;
		}
	}

	item->AdditivePlaying = true;
	item->AdditiveOverlay = false;
	item->RetargetPlaying = true;
	item->RetargetLayerPlaying = true;
	item->RetargetMotion = state.AdditiveMotion;
	item->RetargetReferenceMotion = state.AdditiveReference.valid() ? state.AdditiveReference : state.AdditiveMotion;

	state.Item = hud_item;
	state.Motion = state.AdditiveName;
	state.Camera = nullptr;
	state.ArmsMotion = state.AdditiveMotion;
	state.ItemMotion = MotionID();
	state.Playing = true;
	state.Paused = paused;
	state.PrevTime = 0.f;
	state.OmfSpeed = Def->Speed();
	state.BaseSpeed = state.OmfSpeed;
	state.ItemBaseSpeed = state.OmfSpeed;
	state.Speed = state.OmfSpeed;

	g_player_hud->PreviewGripBlocked = false;
	HudMotionPlayerApplyPlayback(item);
}

static void HudMotionPlayerStart(CHudItem* hud_item, attachable_hud_item* item, const shared_str& motion, bool paused, EHudMixType mix = EHudMixType::eMixHands)
{
	if (imgui_hud_motion_player.AdditiveMotion.valid())
	{
		HudMotionPlayerPlayAdditive(hud_item, item, paused);
	}
	else
	{
		HudMotionPlayerPlay(hud_item, item, motion, paused, mix);
	}
}

struct SHudAdditiveMotion
{
	shared_str	Name;
	int			Alias = -1;
	MotionID	Motion;
	shared_str	Reference;
	int			Variant = 0;
};

static xr_vector<SHudAdditiveMotion> HudMotionPlayerAdditiveMotions(attachable_hud_item* Item, IKinematicsAnimated* Model, const char* Filter)
{
	xr_vector<SHudAdditiveMotion> Motions;
	const auto Matches = [Filter](const shared_str& Name) { return Filter[0] == 0 || strstr(Name.c_str(), Filter) != nullptr; };

	const xr_vector<player_hud_motion>& Anims = Item->m_hand_motions.m_anims;
	for (int i = 0; i < int(Anims.size()); ++i)
	{
		const player_hud_motion& Anm = Anims[i];
		if (Item->AdditiveAlias(Anm.m_alias_name))
		{
			if (Anm.m_animations.size() > 1)
			{
				for (int Variant = 0; Variant < int(Anm.m_animations.size()); ++Variant)
				{
					const shared_str Name = shared_str().printf("%s [%s]", Anm.m_alias_name.c_str(), Anm.m_animations[Variant].name.c_str());
					if (Matches(Name))
					{
						Motions.push_back({ Name, i, MotionID(), shared_str(), Variant });
					}
				}
			}
			else if (Matches(Anm.m_alias_name))
			{
				Motions.push_back({ Anm.m_alias_name, i });
			}
		}

		const auto Layer = Item->RetargetLayers.find(Anm.m_alias_name);
		if (Layer == Item->RetargetLayers.end())
		{
			continue;
		}

		const MotionID Motion = Model->ID_Cycle_Safe(Layer->second.Motion);
		const bool Listed = std::any_of(Motions.begin(), Motions.end(), [&](const SHudAdditiveMotion& It) { return It.Alias < 0 && It.Motion == Motion; });
		if (!Listed && Motion.valid() && Matches(Layer->second.Motion))
		{
			Motions.push_back({ Layer->second.Motion, -1, Motion, Layer->second.Reference.size() != 0 ? Layer->second.Reference : Anm.m_base_name });
		}
	}

	std::sort(Motions.begin(), Motions.end(), [](const SHudAdditiveMotion& A, const SHudAdditiveMotion& B) { return xr_strcmp(A.Name, B.Name) < 0; });
	return Motions;
}

static void RenderHudMotionPlayerAdditive(CHudItem* HudItem, attachable_hud_item* Item)
{
	auto& state = imgui_hud_motion_player;
	IKinematicsAnimated* Model = g_player_hud->GetModel();
	const xr_vector<player_hud_motion>& Anims = Item->m_hand_motions.m_anims;
	const bool AliasSelected = state.Selected >= 0 && Item->AdditiveAlias(Anims[state.Selected].m_alias_name);
	shared_str AliasPreview;
	if (AliasSelected)
	{
		const player_hud_motion& Anm = Anims[state.Selected];
		const int Variant = std::clamp(state.Variant, 0, std::max(int(Anm.m_animations.size()) - 1, 0));
		AliasPreview = Anm.m_animations.size() > 1 ? shared_str().printf("%s [%s]", Anm.m_alias_name.c_str(), Anm.m_animations[Variant].name.c_str()) : Anm.m_alias_name;
	}
	const char* Preview = AliasSelected ? AliasPreview.c_str() : state.AdditiveName.size() != 0 ? state.AdditiveName.c_str() : "-##additive";

	ImGui::SetNextItemWidth(ImGui::GetFontSize() * 14.f);
	if (ImGui::BeginCombo("Additive##motion", Preview))
	{
		ImGui::SetNextItemWidth(-FLT_MIN);
		ImGui::InputTextWithHint("##filter", "Filter", state.AdditiveFilter, sizeof(state.AdditiveFilter));
		if (ImGui::Selectable("-##additive", !AliasSelected && state.AdditiveName.size() == 0))
		{
			state.Selected = -1;
			state.Variant = 0;
			HudMotionPlayerClearAdditive();
			HudMotionPlayerIdle(HudItem);
		}

		for (const SHudAdditiveMotion& It : HudMotionPlayerAdditiveMotions(Item, Model, state.AdditiveFilter))
		{
			const bool Selected = It.Alias >= 0 ? It.Alias == state.Selected && It.Variant == state.Variant : It.Motion == state.AdditiveMotion;
			if (!ImGui::Selectable(It.Name.c_str(), Selected))
			{
				continue;
			}

			HudMotionPlayerClearAdditive();
			state.Selected = It.Alias;
			state.Variant = It.Variant;
			if (It.Alias >= 0)
			{
				HudMotionPlayerPlay(HudItem, Item, Anims[It.Alias].m_alias_name, true);
			}
			else
			{
				state.AdditiveName = It.Name;
				state.AdditiveMotion = It.Motion;
				state.AdditiveReference = Model->ID_Cycle_Safe(It.Reference);
				HudMotionPlayerPlayAdditive(HudItem, Item, true);
			}
		}

		ImGui::EndCombo();
	}

	ImGui::SetItemTooltip("Motions this weapon plays additively over the current idle, with the reference the game uses for them");
}

static float HudMotionPlayerMarkTime(float motion_time, float speed)
{
	return speed <= EPS || fsimilar(speed, 1.f) ? motion_time : motion_time / speed;
}

const player_hud_motion* HudMotionPlayerSelectedAnim(attachable_hud_item* item)
{
	const auto& state = imgui_hud_motion_player;
	const xr_vector<player_hud_motion>& motions = item->m_hand_motions.m_anims;
	if (state.Item != item->m_parent_hud_item || state.Selected < 0 || state.Selected >= int(motions.size()) || motions[state.Selected].m_animations.empty())
	{
		return nullptr;
	}

	return &motions[state.Selected];
}

const motion_descr* HudMotionPlayerSelectedMotion(attachable_hud_item* item)
{
	const player_hud_motion* anm = HudMotionPlayerSelectedAnim(item);
	if (anm == nullptr)
	{
		return nullptr;
	}

	return &anm->m_animations[std::clamp(imgui_hud_motion_player.Variant, 0, int(anm->m_animations.size()) - 1)];
}

bool HudMotionPlayerSelectedAdditive(attachable_hud_item* item, motion_descr& motion)
{
	const auto& state = imgui_hud_motion_player;
	if (state.Item != item->m_parent_hud_item || !state.AdditiveMotion.valid())
	{
		return false;
	}

	motion.mid = state.AdditiveMotion;
	motion.name = state.AdditiveName;
	return true;
}

bool& HudMotionPlayerKeys()
{
	return imgui_hud_motion_player.Keys;
}

void RenderHudMotionPlayerSpeed(attachable_hud_item* item)
{
	auto& state = imgui_hud_motion_player;
	const CBlend* blend = state.Playing && state.Item == item->m_parent_hud_item ? HudMotionPlayerBlend(HudMotionPlayerArmsModel(item), state.ArmsMotion) : nullptr;

	ImGui::BeginDisabled(blend == nullptr);
	ImGui::SetNextItemWidth(ImGui::GetFontSize() * 5.f);
	if (ImGui::DragFloat("Speed", &state.Speed, 0.01f, 0.001f, 100.f, "%.3f"))
	{
		state.Speed = std::max(state.Speed, 0.001f);
		HudMotionPlayerApplyPlayback(item);
	}

	ImGui::SetItemTooltip("Playback speed of this motion; the default is the OMF speed multiplied by the config speed");
	ImGui::SameLine();
	if (ImGui::SmallButton("Reset"))
	{
		state.Speed = state.BaseSpeed;
		HudMotionPlayerApplyPlayback(item);
	}
	ImGui::EndDisabled();
}

bool HudMotionPlayerCurrentMarkTime(attachable_hud_item* item, IKinematicsAnimated* model, MotionID motion, float& time)
{
	const auto& state = imgui_hud_motion_player;
	const CBlend* blend = state.Playing && state.Item == item->m_parent_hud_item ? HudMotionPlayerBlend(model, motion) : nullptr;
	CMotionDef* def = blend != nullptr ? model->LL_GetMotionDef(motion) : nullptr;
	if (def == nullptr)
	{
		return false;
	}

	time = HudMotionPlayerMarkTime(blend->timeCurrent, def->Speed());
	return true;
}

void HudMotionPlayerRefresh()
{
	auto& state = imgui_hud_motion_player;
	CActor* actor = Actor();
	PIItem active = actor != nullptr ? actor->inventory().ActiveItem() : nullptr;
	CHudItem* hud_item = active != nullptr ? active->cast_hud_item() : nullptr;
	if (!state.Playing || hud_item == nullptr || hud_item != state.Item || g_player_hud == nullptr)
	{
		return;
	}

	attachable_hud_item* item = hud_item->HudItemData();
	const CBlend* blend = item != nullptr ? HudMotionPlayerBlend(HudMotionPlayerArmsModel(item), state.ArmsMotion) : nullptr;
	if (blend == nullptr)
	{
		return;
	}

	const float normalized = blend->timeTotal > 0.f ? blend->timeCurrent / blend->timeTotal : 0.f;
	const bool paused = state.Paused;
	const float speed = state.Speed;
	const shared_str motion = state.Motion;

	HudMotionPlayerStart(hud_item, item, motion, paused, EHudMixType::eNoMix);
	state.Speed = speed;
	HudMotionPlayerApplyPlayback(item);
	HudMotionPlayerSetTime(item, normalized);
}

bool HudMotionPlayerIsPlaying()
{
	return imgui_hud_motion_player.Playing;
}

void HudMotionPlayerClose()
{
	auto& state = imgui_hud_motion_player;
	if (!state.Playing)
	{
		return;
	}

	CActor* actor = state.AdditiveMotion.valid() ? Actor() : nullptr;
	PIItem active = actor != nullptr ? actor->inventory().ActiveItem() : nullptr;
	CHudItem* hud_item = active != nullptr ? active->cast_hud_item() : nullptr;
	if (hud_item != nullptr && hud_item == state.Item && hud_item->HudItemData() != nullptr)
	{
		HudMotionPlayerIdle(hud_item);
	}
	else
	{
		HudMotionPlayerStop();
	}
}

ImU32 HudMotionPlayerMarkColor(const shared_str& name)
{
	static constexpr ImU32 colors[] =
	{
		IM_COL32(235, 70, 70, 255),
		IM_COL32(80, 170, 255, 255),
		IM_COL32(110, 215, 90, 255),
		IM_COL32(245, 185, 50, 255),
		IM_COL32(195, 115, 245, 255),
		IM_COL32(60, 215, 205, 255),
		IM_COL32(245, 125, 195, 255),
		IM_COL32(240, 140, 60, 255),
		IM_COL32(170, 200, 90, 255),
		IM_COL32(150, 150, 255, 255),
	};

	static xr_hash_map<shared_str, u32> indices;
	const u32 index = indices.try_emplace(name, u32(indices.size())).first->second;
	return colors[index % std::size(colors)];
}

bool HudMotionPlayerSeekMark(attachable_hud_item* item, IKinematicsAnimated* model, MotionID motion, float mark_time)
{
	auto& state = imgui_hud_motion_player;
	const xr_vector<player_hud_motion>& motions = item->m_hand_motions.m_anims;
	const bool additive = state.AdditiveMotion.valid();
	if (state.Item != item->m_parent_hud_item || (!additive && (state.Selected < 0 || state.Selected >= int(motions.size()))))
	{
		return false;
	}

	if (!state.Playing)
	{
		HudMotionPlayerStart(item->m_parent_hud_item, item, additive ? state.AdditiveName : motions[state.Selected].m_alias_name, true);
	}

	const CBlend* blend = HudMotionPlayerBlend(model, motion);
	CMotionDef* def = blend != nullptr ? model->LL_GetMotionDef(motion) : nullptr;
	if (def == nullptr || blend->timeTotal <= EPS)
	{
		return false;
	}

	if (!state.Paused)
	{
		state.Paused = true;
		HudMotionPlayerApplyPlayback(item);
	}

	const float speed = def->Speed();
	const float time = speed <= EPS || fsimilar(speed, 1.f) ? mark_time : mark_time * speed;
	HudMotionPlayerSetTime(item, std::clamp(time / blend->timeTotal, 0.f, 1.f));
	return true;
}

static ImU32 HudMotionPlayerAlpha(ImU32 Color, float Alpha)
{
	const u32 Source = (Color >> IM_COL32_A_SHIFT) & 0xFF;
	const u32 Value = u32(std::clamp(float(Source) * Alpha * ImGui::GetStyle().Alpha, 0.f, 255.f));
	return (Color & ~IM_COL32_A_MASK) | (Value << IM_COL32_A_SHIFT);
}

static float HudMotionPlayerTimelineInset()
{
	return ImGui::GetFrameHeight() * 0.5f;
}

struct SHudMotionTimeline
{
	float Value = 0.f;
	float ValueMax = 0.f;
	float Snap = 0.f;
	float TotalKeys = 0.f;
	float TotalSeconds = 0.f;
	const char* Label = "";
};

static void HudMotionPlayerShadowText(ImDrawList* Draw, const ImVec2& Pos, ImU32 Color, const char* Text)
{
	Draw->AddText(ImVec2(Pos.x + 1.f, Pos.y + 1.f), HudMotionPlayerAlpha(IM_COL32(0, 0, 0, 255), 0.7f), Text);
	Draw->AddText(Pos, Color, Text);
}

static bool HudMotionPlayerTimeline(const CMotionDef* Def, float AvailableWidth, SHudMotionTimeline& Timeline)
{
	const float Width = std::max(AvailableWidth, ImGui::GetFrameHeight() * 2.f);
	const ImGuiStyle& Style = ImGui::GetStyle();
	const ImGuiIO& Io = ImGui::GetIO();
	const float Height = ImGui::GetFrameHeight() * 1.5f;
	const ImVec2 Pos = ImGui::GetCursorScreenPos();
	const ImVec2 End(Pos.x + Width, Pos.y + Height);
	ImGui::InvisibleButton("##position", ImVec2(Width, Height));
	const bool Hovered = ImGui::IsItemHovered();
	const bool Active = ImGui::IsItemActive();

	const float Inset = HudMotionPlayerTimelineInset();
	const float Left = Pos.x + Inset;
	const float Usable = std::max(Width - Inset * 2.f, 1.f);
	const auto ToX = [Left, Usable](float Fraction)
	{
		return Left + Usable * std::clamp(Fraction, 0.f, 1.f);
	};

	bool Changed = false;
	if (Active && Timeline.ValueMax > 0.f)
	{
		float Next = std::clamp((Io.MousePos.x - Left) / Usable, 0.f, 1.f) * Timeline.ValueMax;
		if (Io.KeyCtrl && Timeline.Snap > 0.f)
		{
			Next = std::min(roundf(Next / Timeline.Snap) * Timeline.Snap, Timeline.ValueMax);
		}

		if (!fsimilar(Next, Timeline.Value, EPS_S))
		{
			Timeline.Value = Next;
			Changed = true;
		}
	}

	ImDrawList* Draw = ImGui::GetWindowDrawList();
	const float Rounding = std::max(Style.FrameRounding, 3.f);
	Draw->AddRectFilled(Pos, End, ImGui::GetColorU32(Active ? ImGuiCol_FrameBgActive : Hovered ? ImGuiCol_FrameBgHovered : ImGuiCol_FrameBg), Rounding);

	const float Fraction = Timeline.ValueMax > 0.f ? Timeline.Value / Timeline.ValueMax : 0.f;
	const float Head = ToX(Fraction);
	const ImU32 Accent = ImGui::GetColorU32(ImGuiCol_SliderGrabActive);
	Draw->AddRectFilledMultiColor(ImVec2(Left, Pos.y + 1.f), ImVec2(Head, End.y - 1.f),HudMotionPlayerAlpha(Accent, 0.05f), HudMotionPlayerAlpha(Accent, 0.35f), HudMotionPlayerAlpha(Accent, 0.35f), HudMotionPlayerAlpha(Accent, 0.05f));

	if (Timeline.TotalKeys > 0.f)
	{
		const float Spacing = Usable / Timeline.TotalKeys;
		int Step = 1;
		while (Spacing * float(Step) < 5.f)
		{
			Step *= Step == 1 ? 5 : 2;
		}

		const int Major = Step * (Step == 1 ? 10 : 5);
		const ImU32 Minor = ImGui::GetColorU32(ImGuiCol_TextDisabled, 0.35f);
		const ImU32 MajorColor = ImGui::GetColorU32(ImGuiCol_TextDisabled, 0.8f);
		for (int Key = 0; float(Key) <= Timeline.TotalKeys + EPS_L; Key += Step)
		{
			const float X = ToX(float(Key) / Timeline.TotalKeys);
			const bool IsMajor = Key % Major == 0;
			Draw->AddLine(ImVec2(X, Pos.y + 1.f), ImVec2(X, Pos.y + Height * (IsMajor ? 0.32f : 0.18f)), IsMajor ? MajorColor : Minor);
		}
	}

	xr_string Tooltip;
	if (Def != nullptr && !Def->marks.empty() && Timeline.TotalSeconds > 0.f)
	{
		const float Strip = Height * 0.3f;
		const float RowHeight = Strip / float(Def->marks.size());
		const float Radius = std::clamp(RowHeight * 0.5f, 2.f, ImGui::GetFontSize() * 0.18f);
		for (size_t Row = 0; Row < Def->marks.size(); ++Row)
		{
			const motion_marks& Marks = Def->marks[Row];
			const ImU32 Color = HudMotionPlayerMarkColor(Marks.name);
			const float Y = End.y - Strip + RowHeight * (float(Row) + 0.5f) - 1.f;
			for (const motion_marks::interval& Interval : Marks.intervals)
			{
				const float From = ToX(Interval.first / Timeline.TotalSeconds);
				const float To = ToX(Interval.second / Timeline.TotalSeconds);
				const bool Span = Interval.second > Interval.first + EPS_L;
				if (Span)
				{
					Draw->AddRectFilled(ImVec2(From, Y - RowHeight * 0.3f), ImVec2(To, Y + RowHeight * 0.3f), HudMotionPlayerAlpha(Color, 0.45f), RowHeight * 0.3f);
				}

				Draw->AddCircleFilled(ImVec2(From, Y), Radius, Color);
				if (Span && Interval.second < Timeline.TotalSeconds - EPS_L)
				{
					Draw->AddCircleFilled(ImVec2(To, Y), Radius, ImGui::GetColorU32(ImGuiCol_FrameBg));
					Draw->AddCircle(ImVec2(To, Y), Radius, Color, 0, 1.5f);
				}

				if (Hovered && !Active && Io.MousePos.y >= End.y - Strip - Radius && Io.MousePos.x >= From - Radius * 2.f && Io.MousePos.x <= (Span ? To : From) + Radius * 2.f)
				{
					if (!Tooltip.empty())
					{
						Tooltip += "\n";
					}

					const shared_str Line = Span ? shared_str().printf("%s  %.3f - %.3f s", Marks.name.c_str(), Interval.first, Interval.second) : shared_str().printf("%s  %.3f s", Marks.name.c_str(), Interval.first);
					Tooltip += Line.c_str();
				}
			}
		}
	}

	if (Hovered && !Active)
	{
		const float Ghost = std::clamp(Io.MousePos.x, Left, Left + Usable);
		Draw->AddLine(ImVec2(Ghost, Pos.y + 2.f), ImVec2(Ghost, End.y - 2.f), ImGui::GetColorU32(ImGuiCol_Text, 0.25f));
	}

	const ImU32 HeadColor = ImGui::GetColorU32(Active || Hovered ? ImGuiCol_SliderGrabActive : ImGuiCol_SliderGrab);
	Draw->AddLine(ImVec2(Head, Pos.y + 1.f), ImVec2(Head, End.y - 1.f), HeadColor, 2.f);
	const float Knob = Height * 0.16f;
	Draw->AddTriangleFilled(ImVec2(Head - Knob, Pos.y), ImVec2(Head + Knob, Pos.y), ImVec2(Head, Pos.y + Knob * 1.3f), HeadColor);
	Draw->AddRect(Pos, End, ImGui::GetColorU32(ImGuiCol_Border), Rounding);

	const ImVec2 LabelSize = ImGui::CalcTextSize(Timeline.Label);
	HudMotionPlayerShadowText(Draw, ImVec2(Pos.x + (Width - LabelSize.x) * 0.5f, Pos.y + (Height * 0.7f - LabelSize.y) * 0.5f + 1.f), ImGui::GetColorU32(ImGuiCol_Text), Timeline.Label);

	if (!Tooltip.empty())
	{
		ImGui::SetTooltip("%s", Tooltip.c_str());
	}
	else
	{
		ImGui::SetItemTooltip("Drag to scrub, hold Ctrl to snap to whole keys");
	}

	return Changed;
}

enum class EHudMarkLayer : u8
{
	Grip,
	Attach,
	Fingers
};

struct SHudMarkLayer
{
	shared_str Mark;
	const char* Title = "";
	const char* Note = nullptr;
	EHudMarkLayer Type = EHudMarkLayer::Grip;
	float Blend = 0.f;
};

static float HudMotionPlayerLayerWeight(const SHudMarkLayer& Layer, const CMotionDef* Def, float Time, float Length)
{
	switch (Layer.Type)
	{
	case EHudMarkLayer::Grip:
	{
		bool Leaving = false;
		const float Weight = PlayerHudIK::GripMarkWeight(Def, Layer.Mark.c_str(), Time, Length, Layer.Blend, Leaving);
		return Leaving ? hud_snap_out(Weight) : hud_snap(Weight);
	}
	case EHudMarkLayer::Attach:
	{
		bool PreStart = false;
		const float Weight = PlayerHudIK::AttachMarkWeight(Def, Layer.Mark.c_str(), Time, Length, Layer.Blend, PreStart);
		return PreStart ? hud_snap_out(Weight) : hud_snap(Weight);
	}
	case EHudMarkLayer::Fingers:
	{
		float Grab = 0.f;
		float Release = 0.f;
		return PlayerHudIK::FingerMarkWeight(Def, Layer.Mark.c_str(), Time, Layer.Blend, Grab, Release) ? std::min(hud_snap(Grab), hud_snap_out(Release)) : 0.f;
	}
	}

	return 0.f;
}

static bool HudMotionPlayerHasMark(const CMotionDef* Def, const shared_str& Mark)
{
	return std::any_of(Def->marks.begin(), Def->marks.end(), [&Mark](const motion_marks& Marks) { return Marks.name == Mark && !Marks.is_empty(); });
}

struct SHudMarkEdge
{
	const CMotionDef* Def = nullptr;
	int Marks = -1;
	int Interval = -1;
	bool Start = true;
};

static SHudMarkEdge g_hud_mark_drag;

static void HudMotionPlayerDrawLayers(attachable_hud_item* Item, CMotionDef* Def, float X, float AvailableWidth, float Seconds, float TotalSeconds, float Snap)
{
	const float Width = std::max(AvailableWidth, ImGui::GetFrameHeight() * 2.f);
	if (Def == nullptr || Def->marks.empty() || TotalSeconds <= 0.f)
	{
		return;
	}

	xr_vector<SHudMarkLayer> Layers;
	if (HudMotionPlayerHasMark(Def, Item->IkMark))
	{
		SHudMarkLayer& Layer = Layers.emplace_back();
		Layer.Mark = Item->IkMark;
		Layer.Title = "Left hand";
		const float AttachBlend = Item->Rig.left_hand_attach_blend;
		if (g_player_hud->GripArmItem(Item) != nullptr)
		{
			Layer.Type = EHudMarkLayer::Grip;
			Layer.Blend = AttachBlend > 0.f ? AttachBlend : Item->Rig.left_hand_ik_blend;
			Layer.Note = Item->LeftHandFree ? "left hand is free in this motion" : nullptr;
		}
		else
		{
			Layer.Type = AttachBlend > 0.f ? EHudMarkLayer::Attach : EHudMarkLayer::Grip;
			Layer.Blend = AttachBlend > 0.f ? AttachBlend : Item->Rig.left_hand_ik_blend;
			Layer.Note = AttachBlend > 0.f ? nullptr : "not used: left_hand_attach_blend is 0 and the item has no grip arm";
		}
	}

	if (HudMotionPlayerHasMark(Def, Item->FingersMark))
	{
		SHudMarkLayer& Layer = Layers.emplace_back();
		Layer.Mark = Item->FingersMark;
		Layer.Title = "Fingers";
		Layer.Type = EHudMarkLayer::Fingers;
		Layer.Blend = PlayerHudIK::FingerMarkBlend;
	}

	if (Layers.empty())
	{
		return;
	}

	const ImGuiIO& Io = ImGui::GetIO();
	const float Inset = HudMotionPlayerTimelineInset();
	const float Left = X + Inset;
	const float Usable = std::max(Width - Inset * 2.f, 1.f);
	const float LaneHeight = ImGui::GetFrameHeight() * 1.4f;
	const float Head = Left + Usable * std::clamp(Seconds / TotalSeconds, 0.f, 1.f);
	ImDrawList* Draw = ImGui::GetWindowDrawList();

	for (const SHudMarkLayer& Layer : Layers)
	{
		ImGui::SetCursorScreenPos(ImVec2(X, ImGui::GetCursorScreenPos().y));
		ImGui::PushID(Layer.Mark.c_str());
		const ImVec2 Pos = ImGui::GetCursorScreenPos();
		const ImVec2 End(Pos.x + Width, Pos.y + LaneHeight);
		ImGui::InvisibleButton("##lane", ImVec2(Width, LaneHeight));
		const bool Hovered = ImGui::IsItemHovered();
		const bool Active = ImGui::IsItemActive();
		const bool Used = Layer.Note == nullptr;
		const ImU32 Color = HudMotionPlayerMarkColor(Layer.Mark);
		const float Rounding = std::max(ImGui::GetStyle().FrameRounding, 3.f);
		const float Top = Pos.y + ImGui::GetFontSize() * 0.35f;
		const float Bottom = End.y - 2.f;
		const auto ToX = [Left, Usable, TotalSeconds](float Time)
		{
			return Left + Usable * std::clamp(Time / TotalSeconds, 0.f, 1.f);
		};

		SHudMarkEdge HoverEdge;
		if (Hovered && !Active)
		{
			float Best = ImGui::GetFontSize() * 0.4f;
			for (int MarksIndex = 0; MarksIndex < int(Def->marks.size()); ++MarksIndex)
			{
				const motion_marks& Marks = Def->marks[MarksIndex];
				for (int IntervalIndex = 0; Marks.name == Layer.Mark && IntervalIndex < int(Marks.intervals.size()); ++IntervalIndex)
				{
					const motion_marks::interval& Interval = Marks.intervals[IntervalIndex];
					for (const bool Start : { true, false })
					{
						const float EdgeX = ToX(Start ? Interval.first : Interval.second);
						const float Distance = std::abs(Io.MousePos.x - EdgeX) - (Start == (Io.MousePos.x < EdgeX) ? 0.01f : 0.f);
						if (Distance <= Best)
						{
							Best = Distance;
							HoverEdge = { Def, MarksIndex, IntervalIndex, Start };
						}
					}
				}
			}
		}

		SHudMarkEdge& Drag = g_hud_mark_drag;
		if (ImGui::IsItemActivated())
		{
			const float MouseX = Io.MouseClickedPos[ImGuiMouseButton_Left].x;
			float Best = ImGui::GetFontSize() * 0.4f;
			for (int MarksIndex = 0; MarksIndex < int(Def->marks.size()); ++MarksIndex)
			{
				const motion_marks& Marks = Def->marks[MarksIndex];
				for (int IntervalIndex = 0; Marks.name == Layer.Mark && IntervalIndex < int(Marks.intervals.size()); ++IntervalIndex)
				{
					const motion_marks::interval& Interval = Marks.intervals[IntervalIndex];
					for (const bool Start : { true, false })
					{
						const float Distance = std::abs(MouseX - ToX(Start ? Interval.first : Interval.second));
						if (Distance <= Best)
						{
							Best = Distance;
							Drag = { Def, MarksIndex, IntervalIndex, Start };
						}
					}
				}
			}
		}

		const bool Owned = Drag.Def == Def && Drag.Marks >= 0 && Drag.Marks < int(Def->marks.size()) && Def->marks[Drag.Marks].name == Layer.Mark && Drag.Interval >= 0 && Drag.Interval < int(Def->marks[Drag.Marks].intervals.size());
		if (Owned && !Active)
		{
			Drag = SHudMarkEdge();
		}

		const bool Dragging = Owned && Active;
		if (Dragging)
		{
			motion_marks& Marks = Def->marks[Drag.Marks];
			motion_marks::interval& Interval = Marks.intervals[Drag.Interval];
			float Time = std::clamp((Io.MousePos.x - Left) / Usable, 0.f, 1.f) * TotalSeconds;
			if (Io.KeyCtrl && Snap > 0.f)
			{
				Time = roundf(Time / Snap) * Snap;
			}

			if (Drag.Start)
			{
				const float Low = Drag.Interval > 0 ? Marks.intervals[Drag.Interval - 1].second : 0.f;
				Interval.first = std::clamp(Time, Low, std::max(Interval.second, Low));
			}
			else
			{
				const float High = Drag.Interval + 1 < int(Marks.intervals.size()) ? Marks.intervals[Drag.Interval + 1].first : TotalSeconds;
				Interval.second = std::clamp(Time, std::min(Interval.first, High), High);
			}
		}

		if (HoverEdge.Def != nullptr || Dragging)
		{
			ImGui::SetMouseCursor(ImGuiMouseCursor_ResizeEW);
		}

		Draw->AddRectFilled(Pos, End, ImGui::GetColorU32(ImGuiCol_FrameBg, 0.6f), Rounding);
		Draw->PushClipRect(Pos, End, true);

		for (int MarksIndex = 0; MarksIndex < int(Def->marks.size()); ++MarksIndex)
		{
			const motion_marks& Marks = Def->marks[MarksIndex];
			if (Marks.name != Layer.Mark)
			{
				continue;
			}

			for (int IntervalIndex = 0; IntervalIndex < int(Marks.intervals.size()); ++IntervalIndex)
			{
				const motion_marks::interval& Interval = Marks.intervals[IntervalIndex];
				const float From = ToX(Interval.first);
				const float To = ToX(Interval.second);
				Draw->AddRectFilled(ImVec2(From, Pos.y), ImVec2(std::max(To, From + 1.f), End.y), HudMotionPlayerAlpha(Color, 0.1f));
				for (const bool Start : { true, false })
				{
					const float EdgeX = Start ? From : To;
					const bool Hot = (HoverEdge.Def != nullptr && HoverEdge.Marks == MarksIndex && HoverEdge.Interval == IntervalIndex && HoverEdge.Start == Start)
						|| (Dragging && Drag.Marks == MarksIndex && Drag.Interval == IntervalIndex && Drag.Start == Start);
					Draw->AddLine(ImVec2(EdgeX, Pos.y), ImVec2(EdgeX, End.y), HudMotionPlayerAlpha(Color, Hot ? 1.f : 0.5f), Hot ? 2.f : 1.f);
					const float HandleHalf = Hot ? 3.f : 2.f;
					const float HandleY = (Pos.y + End.y) * 0.5f;
					Draw->AddRectFilled(ImVec2(EdgeX - HandleHalf, HandleY - LaneHeight * 0.2f), ImVec2(EdgeX + HandleHalf, HandleY + LaneHeight * 0.2f), HudMotionPlayerAlpha(Color, Hot ? 1.f : 0.7f), HandleHalf);
				}
			}
		}

		Draw->AddLine(ImVec2(Left, Top), ImVec2(Left + Usable, Top), ImGui::GetColorU32(ImGuiCol_TextDisabled, 0.2f));
		const float Alpha = Used ? 1.f : 0.35f;
		const int Samples = std::max(int(Usable / 2.f), 2);
		xr_vector<ImVec2> Curve;
		Curve.reserve(Samples + 1);
		for (int Index = 0; Index <= Samples; ++Index)
		{
			const float Fraction = float(Index) / float(Samples);
			const float Weight = HudMotionPlayerLayerWeight(Layer, Def, Fraction * TotalSeconds, TotalSeconds);
			Curve.emplace_back(Left + Usable * Fraction, Bottom - (Bottom - Top) * Weight);
		}

		const ImU32 Fill = HudMotionPlayerAlpha(Color, 0.28f * Alpha);
		for (size_t Index = 1; Index < Curve.size(); ++Index)
		{
			Draw->AddQuadFilled(ImVec2(Curve[Index - 1].x, Bottom), Curve[Index - 1], Curve[Index], ImVec2(Curve[Index].x, Bottom), Fill);
		}

		Draw->AddPolyline(Curve.data(), int(Curve.size()), HudMotionPlayerAlpha(Color, Alpha), ImDrawFlags_None, 1.5f);

		const float Current = HudMotionPlayerLayerWeight(Layer, Def, std::clamp(Seconds, 0.f, TotalSeconds), TotalSeconds);
		const ImVec2 Dot(Head, Bottom - (Bottom - Top) * Current);
		Draw->AddLine(ImVec2(Head, Pos.y), ImVec2(Head, End.y), ImGui::GetColorU32(ImGuiCol_SliderGrab, 0.7f), 1.f);
		Draw->AddCircleFilled(Dot, 3.5f, HudMotionPlayerAlpha(Color, Alpha));
		Draw->AddCircle(Dot, 3.5f, ImGui::GetColorU32(ImGuiCol_Text, 0.8f), 0, 1.f);

		Draw->PopClipRect();
		Draw->AddRect(Pos, End, ImGui::GetColorU32(ImGuiCol_Border), Rounding);

		const shared_str Title = shared_str().printf("%s  %s", Layer.Title, Layer.Mark.c_str());
		HudMotionPlayerShadowText(Draw, ImVec2(Pos.x + 6.f, Pos.y + 2.f), HudMotionPlayerAlpha(Color, Alpha), Title.c_str());

		const shared_str Value = shared_str().printf("%.2f", Current);
		const float ValueWidth = ImGui::CalcTextSize(Value.c_str()).x;
		const float ValueX = Head + 6.f + ValueWidth < End.x - 4.f ? Head + 6.f : Head - 6.f - ValueWidth;
		HudMotionPlayerShadowText(Draw, ImVec2(ValueX, Pos.y + 2.f), ImGui::GetColorU32(ImGuiCol_Text), Value.c_str());

		if (Dragging)
		{
			const motion_marks::interval& Interval = Def->marks[Drag.Marks].intervals[Drag.Interval];
			const float Time = Drag.Start ? Interval.first : Interval.second;
			ImGui::SetTooltip("%s %s: %.3f s (%.2f key)\nHold Ctrl to snap to whole keys", Layer.Mark.c_str(), Drag.Start ? "start" : "end", Time, Time * SAMPLE_FPS);
		}
		else if (HoverEdge.Def != nullptr)
		{
			const motion_marks::interval& Interval = Def->marks[HoverEdge.Marks].intervals[HoverEdge.Interval];
			const float Time = HoverEdge.Start ? Interval.first : Interval.second;
			ImGui::SetTooltip("%s %s: %.3f s\nDrag to move, the motion is changed in memory; save it in the OMF editor", Layer.Mark.c_str(), HoverEdge.Start ? "start" : "end", Time);
		}
		else if (Hovered)
		{
			const float Time = std::clamp((Io.MousePos.x - Left) / Usable, 0.f, 1.f) * TotalSeconds;
			const float Weight = HudMotionPlayerLayerWeight(Layer, Def, Time, TotalSeconds);
			Draw->AddLine(ImVec2(Io.MousePos.x, Pos.y + 1.f), ImVec2(Io.MousePos.x, End.y - 1.f), ImGui::GetColorU32(ImGuiCol_Text, 0.25f));
			if (Used)
			{
				ImGui::SetTooltip("%s at %.3f s: %.2f\nFade time %.2f s", Layer.Mark.c_str(), Time, Weight, Layer.Blend);
			}
			else
			{
				ImGui::SetTooltip("%s at %.3f s: %.2f\n%s", Layer.Mark.c_str(), Time, Weight, Layer.Note);
			}
		}

		ImGui::PopID();
	}
}

void RenderHudMotionPlayer()
{
	auto& state = imgui_hud_motion_player;

	CActor* actor = Actor();
	PIItem active = actor != nullptr ? actor->inventory().ActiveItem() : nullptr;
	CHudItem* hud_item = active != nullptr ? active->cast_hud_item() : nullptr;
	attachable_hud_item* item = hud_item != nullptr && g_player_hud != nullptr ? hud_item->HudItemData() : nullptr;

	if (item == nullptr)
	{
#if defined(IXRAY_UNIT_TEST)
		if (ImUtils::Viewer::CViewerSession* session = ImUtils::Viewer::ViewerSessionAt(0); session != nullptr && session->UiProbeActive() && ImGui::GetFrameCount() % 120 == 0)
		{
			Msg("! [editor-checks] HUD motion has no item: actor=%p active=%p hud-item=%p player-hud=%p playing=%d", actor, active, hud_item, g_player_hud, state.Playing);
		}
#endif
		if (state.Playing)
		{
			HudMotionPlayerStop();
		}

		ImGui::TextDisabled("No active HUD item");
		return;
	}

	if (state.Item != hud_item)
	{
		HudMotionPlayerStop();
		state.Item = hud_item;
		state.Selected = -1;
		state.Variant = 0;
		HudMotionPlayerClearAdditive();
	}

	const xr_vector<player_hud_motion>& motions = item->m_hand_motions.m_anims;
	if (state.Selected >= int(motions.size()))
	{
		state.Selected = -1;
		state.Variant = 0;
	}

	ImGui::BeginDisabled(HudMotionPlayerIsTransition(hud_item));
	ImGui::SetNextItemWidth(std::min(ImGui::GetFontSize() * 14.f, ImGui::GetContentRegionAvail().x));
	const bool motionCombo = ImGui::BeginCombo("##motion", state.Selected >= 0 && !item->AdditiveAlias(motions[state.Selected].m_alias_name) ? motions[state.Selected].m_alias_name.c_str() : "-");
	ImUtils::Viewer::CViewerSession* session = ImUtils::Viewer::ViewerSessionAt(0);
	if (session != nullptr)
	{
		session->UiProbeObserve("Select HUD motion", motionCombo);
	}
	if (motionCombo)
	{
		int firstMotion = -1;
		for (int i = 0; i < int(motions.size()); ++i)
		{
			const bool selected = i == state.Selected;
			if (item->AdditiveAlias(motions[i].m_alias_name))
			{
				continue;
			}
			if (firstMotion < 0)
			{
				firstMotion = i;
			}

			const bool activated = ImGui::Selectable(motions[i].m_alias_name.c_str(), selected);
			if (firstMotion == i && session != nullptr)
			{
				session->UiProbeObserve("First available HUD motion", activated);
			}
			if (activated)
			{
				state.Selected = i;
				state.Variant = 0;
				HudMotionPlayerClearAdditive();
				HudMotionPlayerPlay(hud_item, item, motions[i].m_alias_name, true);
			}

			if (selected)
			{
				ImGui::SetItemDefaultFocus();
			}
		}

		ImGui::EndCombo();
	}
	ImGui::EndDisabled();

	const ImGuiStyle& Style = ImGui::GetStyle();
	HudMotionPlayerToolbarItem(ImGui::CalcTextSize("Pause").x + Style.FramePadding.x * 2.f);
	const bool additive = state.AdditiveMotion.valid();
	ImGui::BeginDisabled((state.Selected < 0 && !additive) || HudMotionPlayerIsTransition(hud_item));
	if (ImGui::Button(state.Playing && !state.Paused ? "Pause" : "Play"))
	{
		const shared_str motion = additive ? state.AdditiveName : motions[state.Selected].m_alias_name;
		CBlend* current = state.Playing && state.Motion == motion ? HudMotionPlayerBlend(HudMotionPlayerArmsModel(item), state.ArmsMotion) : nullptr;
		if (current == nullptr || state.Paused && current->timeCurrent >= current->timeTotal - END_EPS - EPS_L)
		{
			const float speed = current != nullptr ? state.Speed : -1.f;
			HudMotionPlayerStart(hud_item, item, motion, false);
			if (speed > 0.f)
			{
				state.Speed = speed;
				HudMotionPlayerApplyPlayback(item);
			}
		}
		else
		{
			state.Paused = !state.Paused;
			HudMotionPlayerApplyPlayback(item);
		}
	}
	ImGui::EndDisabled();

	HudMotionPlayerToolbarItem(ImGui::CalcTextSize("Idle").x + Style.FramePadding.x * 2.f);
	const bool idle = ImGui::Button("Idle");
	if (ImUtils::Viewer::CViewerSession* session = ImUtils::Viewer::ViewerSessionAt(0); session != nullptr)
	{
		session->UiProbeObserve("Idle", idle);
	}
	if (idle)
	{
		HudMotionPlayerIdle(hud_item);
	}

	ImGui::SetItemTooltip("Play the idle motion now");
	const float RadioWidth = ImGui::GetFontSize() + Style.FramePadding.y * 2.f + Style.ItemInnerSpacing.x + Style.FramePadding.x * 2.f;
	HudMotionPlayerToolbarItem(ImGui::CalcTextSize("Keys").x + RadioWidth);
	if (ImGui::RadioButton("Keys", state.Keys))
	{
		state.Keys = true;
	}

	HudMotionPlayerToolbarItem(ImGui::CalcTextSize("Seconds").x + RadioWidth);
	if (ImGui::RadioButton("Seconds", !state.Keys))
	{
		state.Keys = false;
	}

	if (!item->m_model_combined)
	{
		RenderHudMotionPlayerAdditive(hud_item, item);
	}

	CBlend* blend = state.Playing ? HudMotionPlayerBlend(HudMotionPlayerArmsModel(item), state.ArmsMotion) : nullptr;
	if (state.Playing && blend == nullptr)
	{
		HudMotionPlayerStop();
	}

	ImGui::BeginDisabled(blend == nullptr);
	const float total = blend != nullptr ? blend->timeTotal : 0.f;
	const float total_keys = total * SAMPLE_FPS;
	float key = blend != nullptr ? blend->timeCurrent * SAMPLE_FPS : 0.f;

	const float seconds = HudMotionPlayerMarkTime(key / SAMPLE_FPS, state.OmfSpeed);
	const float total_seconds = HudMotionPlayerMarkTime(total, state.OmfSpeed);

	const shared_str position = state.Keys ? shared_str().printf("%.3f s", seconds) : shared_str().printf("%.1f key", key);
	const float position_width = ImGui::CalcTextSize(state.Keys ? "000.000 s" : "0000.0 key").x;

	CMotionDef* def = blend != nullptr ? HudMotionPlayerArmsModel(item)->LL_GetMotionDef(state.ArmsMotion) : nullptr;
	const float row_y = ImGui::GetCursorPosY();
	const float row_offset = ImGui::GetFrameHeight() * 0.25f;
	ImGui::SetCursorPosY(row_y + row_offset);
	const bool step_back = ImGui::ArrowButton("##step_back", ImGuiDir_Left);
	ImGui::SetItemTooltip("Previous key");
	ImGui::SameLine();
	ImGui::SetCursorPosY(row_y);
	const ImVec2 slider_pos = ImGui::GetCursorScreenPos();
	const float slider_width = ImGui::GetContentRegionAvail().x - ImGui::GetFrameHeight() - position_width - ImGui::GetStyle().ItemSpacing.x * 2.f;
	const shared_str label = state.Keys ? shared_str().printf("%.1f / %.0f", key, total_keys) : shared_str().printf("%.3f / %.3f s", seconds, total_seconds);
	SHudMotionTimeline timeline;
	timeline.Value = state.Keys ? key : seconds;
	timeline.ValueMax = state.Keys ? total_keys : total_seconds;
	timeline.Snap = state.Keys ? 1.f : HudMotionPlayerMarkTime(1.f / SAMPLE_FPS, state.OmfSpeed);
	timeline.TotalKeys = total_keys;
	timeline.TotalSeconds = total_seconds;
	timeline.Label = label.c_str();
	const bool scrubbed = HudMotionPlayerTimeline(def, slider_width, timeline);
	const float value = timeline.Value;
	const float value_max = timeline.ValueMax;
	ImGui::SameLine();
	ImGui::SetCursorPosY(row_y + row_offset);
	const bool step_forward = ImGui::ArrowButton("##step_forward", ImGuiDir_Right);
	ImGui::SetItemTooltip("Next key");
	ImGui::SameLine();
	ImGui::SetCursorPosY(row_y + row_offset + ImGui::GetStyle().FramePadding.y);
	ImGui::TextUnformatted(position.c_str());

	if (scrubbed || step_back || step_forward)
	{
		if (!state.Paused)
		{
			state.Paused = true;
			HudMotionPlayerApplyPlayback(item);
		}

		if (scrubbed)
		{
			HudMotionPlayerSetTime(item, value_max > 0.f ? std::clamp(value / value_max, 0.f, 1.f) : 0.f);
		}
		else
		{
			const float stepped = std::clamp(step_back ? ceilf(key - EPS_L) - 1.f : floorf(key + EPS_L) + 1.f, 0.f, total_keys);
			HudMotionPlayerSetTime(item, total_keys > 0.f ? stepped / total_keys : 0.f);
		}
	}

	if (blend != nullptr)
	{
		HudMotionPlayerDrawLayers(item, def, slider_pos.x, slider_width, seconds, total_seconds, HudMotionPlayerMarkTime(1.f / SAMPLE_FPS, state.OmfSpeed));
	}

	if (state.Keys)
	{
		ImGui::Text("Mark key: %.2f", seconds * SAMPLE_FPS);
	}
	else
	{
		ImGui::Text("Mark time: %.3f s", seconds);
	}

	ImGui::SetItemTooltip("Value for the motion mark at this frame: key / OMF speed (the key itself at speed 1)");

	ImGui::EndDisabled();

	if (blend != nullptr)
	{
		HudMotionPlayerSyncCamera(*blend);
	}

	if (blend != nullptr && !state.Paused)
	{
		const bool finished = blend->timeCurrent >= blend->timeTotal - END_EPS - EPS_L || blend->timeCurrent < state.PrevTime - EPS_L;
		if (finished && !HudMotionPlayerIsIdle(state.Motion))
		{
			HudMotionPlayerIdle(hud_item);
			blend = nullptr;
		}
	}

	state.PrevTime = blend != nullptr ? blend->timeCurrent : 0.f;
}
