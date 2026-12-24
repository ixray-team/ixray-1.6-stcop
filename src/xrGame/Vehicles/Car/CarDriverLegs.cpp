#include "StdAfx.h"
#include "Vehicles/Car/CarDriverLegs.h"
#include "Actor.h"
#include "CustomOutfit.h"
#include "player_hud.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/Render.h"

CCarDriverLegs::~CCarDriverLegs()
{
	Destroy();
}

shared_str CCarDriverLegs::ResolveSection(CActor* Actor, EMode Mode)
{
	if (pSettings == nullptr || Mode == EMode::None)
	{
		return shared_str();
	}

	// The car asks for the section every frame while the local actor sits in
	// any seat. The answer depends on the outfit HUD section, the player HUD
	// section and the configured mode, so cache it until one of them changes.
	static CInifile* CachedIni = nullptr;
	static shared_str CachedOutfitSection;
	static shared_str CachedHudSection;
	static EMode CachedMode = EMode::Auto;
	static shared_str CachedSection;

	CCustomOutfit* Outfit = Actor != nullptr ? Actor->GetOutfit() : nullptr;
	const shared_str OutfitSection = Outfit != nullptr ? Outfit->OutfitDesc().PlayerHudSection : shared_str();
	const shared_str HudSection = g_player_hud != nullptr ? g_player_hud->section_name() : shared_str();

	if (CachedIni == pSettings && CachedOutfitSection == OutfitSection &&
		CachedHudSection == HudSection && CachedMode == Mode)
	{
		return CachedSection;
	}

	CachedIni = pSettings;
	CachedOutfitSection = OutfitSection;
	CachedHudSection = HudSection;
	CachedMode = Mode;
	CachedSection = shared_str();

	const auto HasLegsVisual = [&](const shared_str& Section) -> bool
	{
		if (Section.size() == 0 || !pSettings->line_exist(Section, "legs_visual"))
		{
			return false;
		}

		const char* VisualName = pSettings->read_if_exists<str_c>(Section, "legs_visual", nullptr);
		if (VisualName == nullptr || VisualName[0] == '\0')
		{
			return false;
		}

		if (Mode == EMode::On)
		{
			return true;
		}

		string_path VisualFile;
		xr_strconcat(VisualFile, VisualName, strext(VisualName) ? "" : ".ogf");
		return FS.exist(_game_meshes_, VisualFile);
	};

	const char* DefaultSection = pSettings->read_if_exists<str_c>("actor", "player_hud_default", "actor_hud");
	const shared_str DefaultHudSection = DefaultSection != nullptr ? shared_str(DefaultSection) : shared_str();
	const shared_str Candidates[3] = {OutfitSection, HudSection, DefaultHudSection};
	for (const shared_str& Candidate : Candidates)
	{
		if (HasLegsVisual(Candidate))
		{
			CachedSection = Candidate;
			break;
		}
	}

	return CachedSection;
}

void CCarDriverLegs::Load(const shared_str& Section, EMode Mode)
{
	Destroy();
	SourceSectionName = Section;
	SourceModeValue = Mode;

	if (Mode == EMode::None || g_dedicated_server || pSettings == nullptr)
	{
		return;
	}

	const char* VisualName = nullptr;
	if (Section.size() != 0)
	{
		VisualName = pSettings->read_if_exists<str_c>(Section, "legs_visual", nullptr);
	}
	if (VisualName == nullptr || VisualName[0] == '\0')
	{
		if (Mode == EMode::On)
		{
			if (Section.size() != 0)
			{
				Msg("! [%s] driver legs: legs_visual is not configured", Section.c_str());
			}
			else
			{
				Msg("! driver legs: no HUD section with legs_visual, using the regular first-person model");
			}
		}
		return;
	}

	string_path VisualFile;
	xr_strconcat(VisualFile, VisualName, strext(VisualName) ? "" : ".ogf");
	if (!FS.exist(_game_meshes_, VisualFile))
	{
		if (Mode == EMode::On)
		{
			Msg("! [%s] driver legs visual not found: %s", Section.c_str(), VisualName);
		}
		return;
	}

	IRenderVisual* NewVisual = ::Render->model_Create(VisualName);
	IKinematics* NewKinematics = NewVisual != nullptr ? NewVisual->dcast_PKinematics() : nullptr;
	if (NewKinematics == nullptr)
	{
		if (NewVisual != nullptr)
		{
			::Render->model_Delete(NewVisual);
		}
		Msg("! [%s] driver legs: cannot load visual %s", Section.c_str(), VisualName);
		return;
	}

	Visual = NewVisual;
	Kinematics = NewKinematics;
	Ready = true;
	Msg("* [%s] driver legs: %s", Section.c_str(), VisualName);
}

void CCarDriverLegs::Destroy()
{
	if (Visual != nullptr)
	{
		::Render->model_Delete(Visual);
		Visual = nullptr;
	}

	Kinematics = nullptr;
	Ready = false;
	SourceSectionName = shared_str();
	SourceModeValue = EMode::Auto;
}

void CCarDriverLegs::Render(CActor* Driver, float VisualRotation) const
{
	if (!IsReady() || Driver == nullptr || Driver->Visual() == nullptr)
	{
		return;
	}

	if (::Render->phase != IRender_interface::PHASE_NORMAL)
	{
		return;
	}

	IKinematics* ActorKinematics = Driver->Visual()->dcast_PKinematics();
	if (ActorKinematics == nullptr)
	{
		return;
	}

	ActorKinematics->CalculateBones(true);
	Kinematics->CalculateBones_Invalidate();
	Kinematics->CalculateBones(true);

	// Copy the actor's final local pose by name. The actor's vehicle
	// callbacks (torso aim twist, head and arms) are already baked into these
	// transforms. The legs model has no such callbacks, so recalculating its
	// spine subtree here would overwrite the copied torso with bind transforms.
	for (auto& [BoneName, Id] : *Kinematics->LL_Bones())
	{
		const u16 ActorBone = ActorKinematics->LL_BoneID(BoneName);
		if (ActorBone == BI_NONE)
		{
			continue;
		}

		CBoneInstance& Bone = Kinematics->LL_GetBoneInstance(Id);
		Bone.mTransform.set(ActorKinematics->LL_GetBoneInstance(ActorBone).mTransform);
		Bone.mRenderTransform.mul_43(Bone.mTransform, Kinematics->LL_GetData(Id).m2b_transform);
	}

	const u16 Spine = Kinematics->LL_BoneID("bip01_spine");
	const bool Turned = fabsf(VisualRotation) > EPS_L;
	Fmatrix EscapeRotation = Fidentity;
	if (Turned)
	{
		EscapeRotation.rotateY(VisualRotation);
	}
	const u16 Torso = Turned ? Spine : BI_NONE;
	const bool TorsoTurned = Kinematics->SetRenderSubtreeTransform(Torso, EscapeRotation);
	Fmatrix RenderXform = Driver->XFORM();
	if (Turned && !TorsoTurned)
	{
		RenderXform.mulB_43(EscapeRotation);
	}

	const bool Hud = ::Render->get_HUD();
	::Render->set_HUD(false);
	::Render->set_Transform(RenderXform);
	::Render->add_Visual(Visual, true);
	::Render->set_HUD(Hud);
}
