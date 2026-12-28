#include "StdAfx.h"
#include "Vehicles/Car/CarLights.h"
#include <cmath>
#ifdef DEBUG
#include "ode_include.h"
#include "../xrEngine/StatGraph.h"
#include "PHDebug.h"
#endif
#include "alife_space.h"
#include "Hit.h"
#include "PHDestroyable.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/Kinematics.h"
#include "PHWorld.h"
#include "HUDManager.h"


namespace CarLightDamage
{
	// Use precisely the same order as the live light transform. In particular
	// some models place a rear marker many metres from a front headlight bone.
	Fmatrix LocalPose(const Fmatrix& Bone, const Fvector& Position, const Fvector& Direction)
	{
		Fmatrix Mount, Pose;
		Mount.setXYZ(Direction);
		Mount.c = Position;
		Pose.mul_43(Mount, Bone);
		return Pose;
	}

	void ShiftPose(Fmatrix& Pose, const Fmatrix& Skin, const Fvector& Displacement)
	{
		// Skin only the displacement. The original beam orientation is retained.
		Fvector Shift;
		Skin.transform_dir(Shift, Displacement);
		Pose.c.add(Shift);
	}

	size_t BindLamp(xr_vector<IKinematics::BodyDentLight>& Lights, size_t First, u16 Bone, const Fvector& Center, float Limit, float Radius = 0.f)
	{
		// A spot, fill light and glow can represent a single fixture. Never
		// join distinct bones or independent switches (brake, reverse, etc.).
		constexpr float PairDistance = 0.1f;
		float BestDistance = PairDistance * PairDistance;
		size_t Best = Lights.size();
		for (size_t Index = First; Index < Lights.size(); ++Index)
		{
			const auto& Lamp = Lights[Index];
			if (Lamp.Bone != Bone)
			{
				continue;
			}
			const float Distance = Lamp.Center.distance_to_sqr(Center);
			if (Distance <= BestDistance)
			{
				BestDistance = Distance;
				Best = Index;
			}
		}
		if (Best == Lights.size())
		{
			Lights.push_back({ Bone, Center, Limit });
		}
		else if (Lights[Best].Limit < 0.f && Limit >= 0.f)
		{
			Lights[Best].Limit = Limit;
		}
		if (Lights[Best].Radius == 0.f && Radius > 0.f)
		{
			Lights[Best].Radius = Radius;
		}
		return Best;
	}

#ifdef IXRAY_UNIT_TEST
	bool ValidateForTest()
	{
		using Lamp = IKinematics::BodyDentLight;
		xr_vector<Lamp> Lights;
		const Fvector Front(0.f, 1.f, 3.f);
		const Fvector Tail(0.f, 1.f, -3.95f);
		const size_t Head = BindLamp(Lights, 0, 1, Front, 0.08f);
		Lights[Head].LocalOnly = true;
		const size_t Fill = BindLamp(Lights, 0, 1, Fvector(0.f, 1.f, 3.06f), 0.f);
		const size_t Rear = BindLamp(Lights, 0, 1, Tail, 0.08f);
		const size_t Brake = BindLamp(Lights, Lights.size(), 1, Fvector(0.f, 1.f, -3.9f), 0.f);
		const size_t Cabin = BindLamp(Lights, 0, 2, Front, 0.08f);
		if (Lights.size() != 4 || Head != Fill || Rear == Brake || Lights[Head].Limit != 0.08f)
		{
			return false;
		}

		Lights[Head].Shift.set(0.f, 0.f, -0.08f);
		Lights[Brake].Shift.set(0.25f, 0.f, 0.f);
		const Fvector Panel(0.f, 1.f, 2.f);
		if (!Lamp::Hidden(Lights, 1, Front) || Lamp::Hidden(Lights, 1, Tail) ||
			Lamp::Hidden(Lights, 1, Panel) || Lamp::Hidden(Lights, 2, Front) || Lights[Brake].Broken())
		{
			return false;
		}
		// A marker half a metre away follows the headlight only with the
		// larger radius. Protect the panel and geometry on other bones.
		const Fvector Marker(0.f, 0.5f, 3.f);
		const Fvector Gauges(0.f, 1.62f, 3.f);
		if (Lamp::Hidden(Lights, 1, Marker))
		{
			return false;
		}
		Lights[Head].Radius = 0.55f;
		if (!Lamp::Hidden(Lights, 1, Marker) || Lamp::Hidden(Lights, 1, Gauges) ||
			Lamp::Hidden(Lights, 2, Marker) || Lamp::Hidden(Lights, 1, Tail))
		{
			return false;
		}
		Lights[Head].Shift.mul(0.5f);
		Lights[Rear].Shift.set(0.09f, 0.f, 0.f);
		Lights[Cabin].Shift.set(0.f, 0.1f, 0.f);
		if (Lamp::Hidden(Lights, 1, Front) || !Lamp::Hidden(Lights, 1, Tail) ||
			Lamp::Hidden(Lights, 1, Lights[Brake].Center) || !Lamp::Hidden(Lights, 2, Panel))
		{
			return false;
		}

		// The right marker mesh can be skinned to the left lamp bone.
		// The similarly placed brake light has its own switch.
		Lights.clear();
		const size_t Left = BindLamp(Lights, 0, 3, Fvector(-1.f, 1.f, -2.f), 0.08f);
		const size_t Right = BindLamp(Lights, 0, 4, Fvector(1.f, 1.f, -2.f), 0.08f);
		const size_t Stop = BindLamp(Lights, 0, 5, Lights[Right].Center, 0.08f);
		Lights[Stop].Group = 1;
		Lights[Right].Shift.set(0.f, 0.f, 0.12f);
		if (!Lamp::Hidden(Lights, 3, Lights[Right].Center) || Lamp::Hidden(Lights, 3, Lights[Left].Center) ||
			Lamp::Hidden(Lights, 5, Lights[Stop].Center))
		{
			return false;
		}

		Fmatrix Skin;
		Skin.rotateY(PI * 0.5f);
		Skin.c = Tail;
		Fmatrix Pose = LocalPose(Fidentity, Front, Fvector(0.2f, 0.f, 0.f));
		const Fmatrix Original = Pose;
		ShiftPose(Pose, Skin, Fvector(0.f, 0.f, -0.04f));
		Fvector Expected;
		Expected.mad(Original.c, Skin.k, -0.04f);
		return Pose.c.similar(Expected) && Pose.k.similar(Original.k) && Pose.i.similar(Original.i);
	}
#endif
}

SCarLight::SCarLight()
{
	light_render	= NULL;
	glow_render		= NULL;
	bone_id			= BI_NONE;
	m_holder		= NULL;
	light_type		= 0;
	l_direction		= Fvector().set(0.f, 0.f, 0.f);
	l_position		= Fvector().set(0.f, 0.f, 0.f);
	// f_position		= Fvector().set(0.f, 0.f, 0.f);
	// eff_LensFlare	= NULL;
	// m_Fl_desc		= NULL;
}

SCarLight::~SCarLight()
{
	light_render.destroy	()	;
	glow_render.destroy		()	;
	bone_id			=	BI_NONE	;
	// xr_delete(eff_LensFlare);
	// xr_delete(m_Fl_desc);
}

void SCarLight::Destroy()
{
	light_render.destroy();
	glow_render.destroy();
	bone_id = BI_NONE;
	// if (eff_LensFlare) {}
}

void SCarLight::Init(CCarLights* holder)
{
	m_holder=holder;
}
#include "Actor.h"
void SCarLight::ParseDefinitions(LPCSTR section)
{
	IKinematics*			pKinematics=smart_cast<IKinematics*>(m_holder->PCar()->Visual());
	CInifile* ini			= pKinematics->LL_UserData();
	Fcolor					clr;
	clr.set					(ini->read_if_exists<Fcolor>(section,"color",Fcolor().set(1.f,1.f,1.f,1.f)));
	const bool default_visible = ini->read_if_exists<bool>(section, "default_visible", false);
	Requested = default_visible;
	const float Limit = ini->read_if_exists<float>(section, "body_deformation_light_limit", -1.f);
	DentLimit = std::isfinite(Limit) && Limit >= 0.f ? Limit : -1.f;
	const float Radius = ini->read_if_exists<float>(section, "body_deformation_light_radius", 0.f);
	DentRadius = std::isfinite(Radius) && Radius > 0.f ? Radius : 0.f;
	/*shared_str light_name = "";
	light_name.printf("car light %s %s", m_holder->PCar()->cName().c_str(), (bone_id != BI_NONE && bone_id < pKinematics->LL_BoneCount()) ? pKinematics->LL_BoneName_dbg(bone_id) : "");*/
	light_type				= ini->read_if_exists<u8>(section,"type",2);
	light_render			= ::Render->light_create();
	light_render->set_type(IRender_Light::LT(light_type));
	light_render->set_shadow(ini->read_if_exists<bool>(section,"shadow",TRUE));
	light_render->set_range	(ini->read_if_exists<float>(section,"range",40.f));
    light_render->set_volumetric_distance(ini->read_if_exists<float>(section,"volumetric_distance",1.0f));
    light_render->set_volumetric_intensity(ini->read_if_exists<float>(section,"volumetric_intensity",1.0f));
    light_render->set_volumetric_quality(ini->read_if_exists<float>(section,"volumetric_quality",1.0f));
    light_render->set_volumetric(ini->read_if_exists<bool>(section,"volumetric",FALSE));
	light_render->set_color	(clr);
	light_render->set_cone	(deg2rad(ini->read_if_exists<float>(section,"cone_angle",50.f)));
	light_render->set_texture(ini->read_if_exists<str_c>(section,"spot_texture",""));
	light_render->set_active(default_visible);

	if(!(m_holder->l_type == CCarLights::ELightsType::flHeadLights && light_type == 2))
		light_render->set_decor_object(m_holder->PCar()->dcast_CObject(), 0);
	
	glow_render				= ::Render->glow_create();
	glow_render->set_texture(ini->read_if_exists<str_c>(section,"glow_texture",""));
	glow_render->set_color	(clr);
	glow_render->set_radius	(ini->read_if_exists<float>(section,"glow_radius",1.0f));
	glow_render->set_active(default_visible);
	l_direction = ini->read_if_exists<Fvector3>(section,"direction", l_direction);
	l_position = ini->read_if_exists<Fvector3>(section,"position", l_position);
	LPCSTR bone_name = ini->read_if_exists<str_c>(section,"bone",pKinematics->LL_BoneName_dbg(pKinematics->LL_GetBoneRoot()));
	bone_id	= pKinematics->LL_BoneID(bone_name);
	if(bone_id != BI_NONE && bone_id < pKinematics->LL_BoneCount())
		pKinematics->LL_SetBoneVisible(bone_id,default_visible,TRUE);	
	else
		Msg("! CarLight bone %s not found in model!", bone_name);
}

const IKinematics::BodyDentLight* SCarLight::Dent() const
{
	const auto& Lights = m_holder->PCar()->DentLights;
	return DentIndex < Lights.size() ? &Lights[DentIndex] : nullptr;
}

void SCarLight::SetActive(bool Active)
{
	if (light_render->get_active() != Active)
	{
		glow_render->set_active(Active);
		light_render->set_active(Active);
	}
}

void SCarLight::Switch()
{
	VERIFY(!physics_world()->Processing());
	if(isOn())TurnOff();
	else	  TurnOn();
}
void SCarLight::TurnOn()
{
	VERIFY(!physics_world()->Processing());
	if(isOn()) return;
	IKinematics* K=PKinematics(m_holder->PCar()->Visual());
	if(bone_id != BI_NONE && bone_id < K->LL_BoneCount())
	{
		K->LL_SetBoneVisible(bone_id,TRUE,TRUE);
	}
	Requested = true;
	const auto* Lamp = Dent();
	SetActive(!Lamp || !Lamp->Broken());
	m_holder->PCar()->SyncDashboardNeedleLight(*m_holder);
	// if(eff_LensFlare) {}

	m_holder->PCar()->calc_bones_at_once = true;
}
void SCarLight::TurnOff()
{
	VERIFY(!physics_world()->Processing());
	if(!isOn()) return;
	Requested = false;
	SetActive(false);
	m_holder->PCar()->SyncDashboardNeedleLight(*m_holder);
	IKinematics* K=PKinematics(m_holder->PCar()->Visual());
	if(bone_id != BI_NONE && bone_id < K->LL_BoneCount())
	{
		K->LL_SetBoneVisible(bone_id,FALSE,TRUE);
	}
	// if(eff_LensFlare) {}
}

bool SCarLight::isOn()
{
	VERIFY(!physics_world()->Processing());
	VERIFY(light_render->get_active()==glow_render->get_active());
	// Saves, networking, instruments and hideaways track the switch.
	return Requested;
}

void SCarLight::Update()
{
	VERIFY(!physics_world()->Processing());
	if (!Requested)
	{
		return;
	}
	const auto* Lamp = Dent();
	if (Lamp && Lamp->Broken())
	{
		SetActive(false);
		return;
	}
	CCar* pcar=m_holder->PCar();
	IKinematics* K=PKinematics(pcar->Visual());
	if(bone_id == BI_NONE || bone_id >= K->LL_BoneCount())
		return;
	CBoneInstance& BI = K->LL_GetBoneInstance(bone_id);

	Fmatrix Pose = CarLightDamage::LocalPose(BI.mTransform, l_position, l_direction);
	if (Lamp && Lamp->Shift.square_magnitude() > 0.f)
	{
		CarLightDamage::ShiftPose(Pose, BI.mRenderTransform, Lamp->Shift);
	}
	if (pcar->HasShiftedHinges)
	{
		Pose.c.add(pcar->DoorDentOffset(*K, bone_id));
	}
	Fmatrix M;
	M.mul(pcar->XFORM(), Pose);
	light_render->set_position	(M.c);
	light_render->set_rotation	(M.k,M.i);
	glow_render->set_direction(M.k);
	glow_render->set_position	(M.c);
	SetActive(true);
}


CCarLights::CCarLights()
{
	m_pcar=NULL;
}

void CCarLights::Init(CCar* pcar)
{
	m_pcar=pcar;
	LIGHTS_I i = m_lights.begin(), e = m_lights.end();
	for (; i != e; ++i)
	{
		xr_delete(*i);
	}
	l_type = flMax;
	m_lights.clear();
}

void CCarLights::ParseDefinitions(LPCSTR S, ELightsType type)
{
	CInifile* ini = smart_cast<IKinematics*>(m_pcar->Visual())->LL_UserData();
	if (!ini->section_exist("lights")) return;
	if (!ini->line_exist("lights", S)) return;
	l_type = type;
	LPCSTR S_ = ini->r_string("lights", S);
	string64					S1;
	int count = _GetItemCount(S_);
	for (int i = 0; i < count; ++i)
	{
		_GetItem(S_, i, S1);
		m_lights.push_back(new SCarLight());
		m_lights.back()->Init(this);
		m_lights.back()->ParseDefinitions(S1);
	}
	//TurnOnLights();
}

void CCarLights::BindDentLights(xr_vector<IKinematics::BodyDentLight>& Lights, const xr_vector<Fmatrix>& Bind, float DefaultLimit, float DefaultRadius)
{
	if (m_lights.empty())
	{
		return;
	}
	const size_t First = Lights.size();
	const u16 RootBone = PKinematics(m_pcar->Visual())->LL_GetBoneRoot();
	// The spot defines the optical center and has priority for an explicit
	// override. Otherwise use the first explicit setting in this fixture.
	for (bool Spots : { true, false })
	{
		for (SCarLight* Light : m_lights)
		{
			if ((Light->light_type == 2) != Spots || Light->bone_id >= Bind.size())
			{
				continue;
			}
			const Fmatrix Pose = CarLightDamage::LocalPose(Bind[Light->bone_id], Light->l_position, Light->l_direction);
			Light->DentIndex = CarLightDamage::BindLamp(Lights, First, Light->bone_id, Pose.c, Light->DentLimit, Light->DentRadius);
			Lights[Light->DentIndex].LocalOnly |= Spots || Light->bone_id == RootBone || Light->DentRadius > 0.f;
		}
	}
	for (size_t Index = First; Index < Lights.size(); ++Index)
	{
		Lights[Index].Group = u8(l_type);
		if (Lights[Index].Radius == 0.f)
		{
			Lights[Index].Radius = DefaultRadius;
		}
		if (Lights[Index].Limit < 0.f)
		{
			Lights[Index].Limit = DefaultLimit;
		}
	}
}

void CCarLights::Update()
{
	VERIFY(!physics_world()->Processing());
	LIGHTS_I i = m_lights.begin(), e = m_lights.end();
	for (; i != e; ++i) (*i)->Update();
}

void CCarLights::SwitchLights()
{
	VERIFY(!physics_world()->Processing());
	LIGHTS_I i =m_lights.begin(),e=m_lights.end();
	for(;i!=e;++i) (*i)->Switch();

	if (l_type == flHeadLights)
	{
		bool hideaways_up = false;
		LIGHTS_I i = m_lights.begin();
		for (; i != m_lights.end(); ++i)
			if ((*i)->isOn())
				hideaways_up = true;

		auto b_b = m_pcar->headlight_hideaways.begin();
		for (; b_b != m_pcar->headlight_hideaways.end(); ++b_b)
			b_b->Switch(hideaways_up);
	}
}

void CCarLights::TurnOnLights()
{
	VERIFY(!physics_world()->Processing());
	LIGHTS_I i =m_lights.begin(),e=m_lights.end();
	for(;i!=e;++i) (*i)->TurnOn();
}
void CCarLights::TurnOffLights()
{
	VERIFY(!physics_world()->Processing());
	LIGHTS_I i =m_lights.begin(),e=m_lights.end();
	for(;i!=e;++i) (*i)->TurnOff();
}

void CCar::ToggleLights()
{
	const bool HasLights = m_lights.IsAvailable();

	m_lights.SwitchLights();

	// A car without a light group still runs SwitchLights for the hideaway
	// animation, but there is no actual switch to click.
	if (HasLights && m_car_sound != nullptr)
		m_car_sound->LightsSwitch();
}

// UNUSED: IsLight
// bool CCarLights::IsLight(u16 bone_id)
// {
// 	SCarLight* light=NULL;
// 	return findLight(bone_id,light);
// }
bool CCarLights::findLight(u16 bone_id,SCarLight* &light)
{
	LIGHTS_I i,e=m_lights.end();
	SCarLight find_light;
	find_light.bone_id=bone_id;
	i=std::find_if(m_lights.begin(),e,SFindLightPredicate(&find_light));
	light = i != e ? *i : nullptr;
	return light != nullptr;
}
CCarLights::~CCarLights()
{
	LIGHTS_I i =m_lights.begin(),e=m_lights.end();
	for(;i!=e;++i) xr_delete(*i);
	m_lights.clear();
}

void CCar::RefreshStopLights()
{
	const bool On = b_engine_on && m_brake_effects_active &&
		(break_start_dt >= 0.1f || brp);

	if (On)
		m_stoplights.TurnOnLights();
	else
		m_stoplights.TurnOffLights();
}

void CCar::UpdateLightsState()
{
	PROF_EVENT("Car.UpdateLightsState");
	const bool IndoorDoorOpen = std::any_of(m_doors.begin(), m_doors.end(), [this](const auto& Door)
	{
		const SDoor& State = Door.second;
		return State.joint != nullptr && State.state != SDoor::closed
			&& std::find(m_indoor_l_available_doors.begin(), m_indoor_l_available_doors.end(), State.bone_id) != m_indoor_l_available_doors.end();
	});
	if (IndoorDoorOpen)
		m_indoorlights.TurnOnLights();
	else
		m_indoorlights.TurnOffLights();

	if(b_engine_on)
	{
		m_enginelights.TurnOnLights();
		RefreshStopLights();
		if(0 == CurrentTransmission())
			m_reverselights.TurnOnLights();
		else
			m_reverselights.TurnOffLights();

	}
	else
	{
		m_reverselights.TurnOffLights();
		m_stoplights.TurnOffLights();
		m_enginelights.TurnOffLights();
	}
}

void CCar::TurnOffAllLights()
{
	m_lights.TurnOffLights();
	m_stoplights.TurnOffLights();
	m_indoorlights.TurnOffLights();
	m_enginelights.TurnOffLights();
	m_reverselights.TurnOffLights();
}
