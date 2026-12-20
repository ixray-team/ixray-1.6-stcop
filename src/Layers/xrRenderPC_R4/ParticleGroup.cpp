#include "stdafx.h"
#include "ParticleGroup.h"
#include "PSLibrary.h"
#include "ParticleEffect.h"

using namespace PS;

extern bool ps_r2_particle_dt;

//------------------------------------------------------------------------------
CPGDef::CPGDef()
{                             
	m_Flags.zero	();
	m_fTimeLimit	= 0.f;
}

CPGDef::~CPGDef()
{
	for (EffectIt it=m_Effects.begin(); it!=m_Effects.end(); it++)
		xr_delete	(*it);
	m_Effects.clear	();
}

void CPGDef::SetName(const char* name)
{
	m_Name			= name;
}

void CPGDef::Clone	(CPGDef* source)
{
	m_Name			= "<invalid_name>";
	m_Flags			= source->m_Flags;
	m_fTimeLimit	= source->m_fTimeLimit;

	m_Effects.resize(source->m_Effects.size(),nullptr);		
	for (EffectIt d_it=m_Effects.begin(),s_it=source->m_Effects.begin(); s_it!=source->m_Effects.end(); s_it++,d_it++)
		*d_it		= new SEffect(**s_it);
}

//------------------------------------------------------------------------------
// I/O part
//------------------------------------------------------------------------------
bool CPGDef::LoadOriginal(IReader& F)
{
	bool FoundedChunk = !!F.find_chunk(PS::PG::Chunks::VERSION);
	R_ASSERT2(FoundedChunk, "Not found chunk PGD_CHUNK_VERSION");

	PS::PG::Version version	= F.r_enum<PS::PG::Version>();

	if (version!=PS::PG::Version::Original){
		Log			("!Unsupported PG version. Load failed.");
		return false;
	}

	FoundedChunk = !!F.find_chunk(PS::PG::Chunks::NAME);
	R_ASSERT2(FoundedChunk, "Not found chunk PGD_CHUNK_NAME");

	F.r_stringZ		(m_Name);

	F.r_chunk		(PS::PG::Chunks::FLAGS,&m_Flags);

	if (F.find_chunk(PS::PG::Chunks::TIME_LIMIT))
		m_fTimeLimit= F.r_float();
	else
		m_fTimeLimit	= 0.0f;
	
	bool dont_calc_timelimit = m_fTimeLimit > 0.0f;
	if (F.find_chunk(PS::PG::Chunks::EFFECTS))
	{
		m_Effects.resize(F.r_u32());
		for (EffectIt it=m_Effects.begin(); it!=m_Effects.end(); it++){
			*it				= new SEffect();
			(*it)->parent = this;
			F.r_stringZ		((*it)->m_EffectName);
			F.r_stringZ		((*it)->m_OnPlayChildName);
			F.r_stringZ		((*it)->m_OnBirthChildName);
			F.r_stringZ		((*it)->m_OnDeadChildName);
			(*it)->m_Time0 	= F.r_float();
			(*it)->m_Time1 	= F.r_float();
			(*it)->m_Flags.assign	(F.r_u32());
			
			if(!dont_calc_timelimit)
				m_fTimeLimit	= std::max(m_fTimeLimit, (*it)->m_Time1);
		}
	}
	return true;
}                   

bool CPGDef::Load2(CInifile& ini)
{
//.	u16 version						= ini.r_u16("_group", "version");
	
	auto ver = ini.r_enum<PS::PG::Version>("_group", "version");
	switch (ver)
	{
	case PG::Version::Original:
		{
			return Load2Original(ini);
		}
	case PG::Version::Extended:
		{
			return Load2Extended(ini);
		}
	default:
		{
			return false;
		}
	}
}

bool CPGDef::Load2Original(CInifile& ini)
{
	m_Flags.assign					(ini.r_u32("_group", "flags"));
	m_Effects.resize				(ini.r_u32("_group", "effects_count"));

	u32 counter						= 0;
	string256						buff;
	for (EffectIt it=m_Effects.begin(); it!=m_Effects.end(); ++it,++counter)
	{
		*it							= new SEffect();
		(*it)->parent = this;

		xr_sprintf					(buff, sizeof(buff), "effect_%04d", counter);
		
		(*it)->m_EffectName			= ini.r_string	(buff, "effect_name");
		(*it)->m_OnPlayChildName	= ini.r_string	(buff, "on_play_child");
		(*it)->m_OnBirthChildName	= ini.r_string	(buff, "on_birth_child");
		(*it)->m_OnDeadChildName	= ini.r_string	(buff, "on_death_child");

		(*it)->m_Time0 				= ini.r_float(buff, "time0");
		(*it)->m_Time1 				= ini.r_float(buff, "time1");
		(*it)->m_Flags.assign		(ini.r_u32(buff, "flags"));
	}
	m_fTimeLimit					= ini.r_float		("_group", "timelimit");
	return							true;
}

bool CPGDef::Load2Extended(CInifile& ini)
{
	return true;
}

void CPGDef::Save(IWriter& F)
{
	F.open_chunk	(PS::PG::Chunks::VERSION);
	F.w_enum		(PS::PG::Version::Original);
	F.close_chunk	();

	F.open_chunk	(PS::PG::Chunks::NAME);
	F.w_stringZ		(m_Name);
	F.close_chunk	();

	F.w_chunk		(PS::PG::Chunks::FLAGS,&m_Flags,sizeof(m_Flags));

	F.open_chunk	(PS::PG::Chunks::EFFECTS);
	F.w_u32			((u32)m_Effects.size());
	for (EffectIt it=m_Effects.begin(); it!=m_Effects.end(); it++){
		F.w_stringZ	((*it)->m_EffectName);
		F.w_stringZ	((*it)->m_OnPlayChildName);
		F.w_stringZ	((*it)->m_OnBirthChildName);
		F.w_stringZ	((*it)->m_OnDeadChildName);
		F.w_float	((*it)->m_Time0);
		F.w_float	((*it)->m_Time1);
		F.w_u32		((*it)->m_Flags.get());
	}
	F.close_chunk	();

	F.open_chunk	(PS::PG::Chunks::TIME_LIMIT);
	F.w_float		(m_fTimeLimit);
	F.close_chunk	();
}

void CPGDef::Save2(CInifile& ini)
{
	ini.w_enum		("_group", "version", PS::PG::Version::Original);

	ini.w_u32		("_group", "flags", m_Flags.get());

	ini.w_u32		("_group", "effects_count", (u32)m_Effects.size());

	u32 counter		= 0;
	string256		buff;
	for (EffectIt it=m_Effects.begin(); it!=m_Effects.end(); ++it,++counter)
	{
		xr_sprintf		(buff, sizeof(buff), "effect_%04d", counter);
		
		ini.w_string	(buff, "effect_name",	(*it)->m_EffectName.c_str());
		ini.w_string	(buff, "on_play_child", (*it)->m_Flags.test(SEffect::flOnPlayChild)?(*it)->m_OnPlayChildName.c_str():"");
		ini.w_string	(buff, "on_birth_child",(*it)->m_Flags.test(SEffect::flOnBirthChild)?(*it)->m_OnBirthChildName.c_str():"");
		ini.w_string	(buff, "on_death_child",(*it)->m_Flags.test(SEffect::flOnDeadChild)?(*it)->m_OnDeadChildName.c_str():"");
		ini.w_float		(buff, "time0",			(*it)->m_Time0);
		ini.w_float		(buff, "time1",			(*it)->m_Time1);
		ini.w_u32		(buff, "flags",			(*it)->m_Flags.get());
	}

	ini.w_float		("_group", "timelimit", m_fTimeLimit);
}

//------------------------------------------------------------------------------
// Particle Group item
//------------------------------------------------------------------------------
void CParticleGroup::SItem::Clear()
{
	xrCriticalSectionGuard guard(childs_cs);
	for (CParticleEffect* ChildPart : children_related)
		RImplementation.Models->DeleteDeffered((dxRender_Visual*&)ChildPart);

	for (CParticleEffect* ChildPart : children_free)
		RImplementation.Models->DeleteDeffered((dxRender_Visual*&)ChildPart);

	RImplementation.Models->DeleteDeffered((dxRender_Visual*&)root_effect);
	children_related.clear();
	children_free.clear();
}

void CParticleGroup::SItem::StartRelatedChild(CParticleEffect* emitter, const char* eff_name, PAPI::Particles& P, size_t pID)
{
	CParticleEffect* C = static_cast<CParticleEffect*>(RImplementation.model_CreatePE(eff_name));
	
	C->SetHudMode(emitter->GetHudMode());
	C->SetScale(emitter->GetScale());
	C->SetOpacity(emitter->Opacity);

	Fmatrix M; M.identity();
	Fvector vel; vel.sub(P.pos_arr[pID],P.posB_arr[pID]); vel.div(C->IsFrameStepped()?Device.fTimeDelta:fDT_STEP);
	if (emitter->m_RT_Flags.is(CParticleEffect::flRT_XFORM))
	{
		M.set(emitter->m_XFORM);
		M.transform_dir(vel);
	}
	Fvector p;
	M.transform_tiny(p,P.pos_arr[pID]);
	M.c.set(p);
	C->Play();
	C->UpdateParent(M,vel,false);
	C->m_RT_Flags.set(CParticleEffect::flRT_FreeChild, false);
	C->m_RT_Flags.set(CParticleEffect::flRT_RelatedChild, true);
	xrCriticalSectionGuard guard(childs_cs);
	children_related.push_back(C);
}
void CParticleGroup::SItem::StopRelatedChild(u32 idx)
{
	xrCriticalSectionGuard guard(childs_cs);
	VERIFY(idx<children_related.size());
	CParticleEffect* V = children_related[idx];
	V->Stop(true);
	V->m_RT_Flags.set(CParticleEffect::flRT_RelatedChild, false);
	V->m_RT_Flags.set(CParticleEffect::flRT_FreeChild, true);
	children_free.push_back(V);
	
	fast_erase(children_related, idx);
}
void CParticleGroup::SItem::StartFreeChild(CParticleEffect* emitter, const char* nm, PAPI::Particles& P, size_t pID)
{
	CParticleEffect* C = static_cast<CParticleEffect*>(RImplementation.model_CreatePE(nm));
	C->SetHudMode(emitter->GetHudMode());
	C->SetScale(emitter->GetScale());
	C->SetOpacity(emitter->Opacity);
	if(!C->IsLooped())
	{
		Fmatrix M; M.identity();
		Fvector vel; vel.sub(P.pos_arr[pID],P.posB_arr[pID]); vel.div(C->IsFrameStepped()?Device.fTimeDelta:fDT_STEP);
		if (emitter->m_RT_Flags.is(CParticleEffect::flRT_XFORM))
		{
			M.set(emitter->m_XFORM);
			M.transform_dir(vel);
		}
		Fvector p;
		M.transform_tiny(p,P.pos_arr[pID]);
		M.c.set(p);
		C->Play();
		C->UpdateParent(M,vel,false);
		C->m_RT_Flags.set(CParticleEffect::flRT_RelatedChild, false);
		C->m_RT_Flags.set(CParticleEffect::flRT_FreeChild, true);
		children_free.push_back(C);
	}
	else
	{
		if (Device.IsEditorMode())
		{
			Msg			("!Can't use looped effect '%s' as 'On Birth' child for group.",nm);
		}
		else
		{
			Debug.fatal	(DEBUG_INFO,"Can't use looped effect '%s' as 'On Birth' child for group.",nm);
		}
	}
}
void CParticleGroup::SItem::Play()
{
	if (root_effect)
		root_effect->Play();
}

void CParticleGroup::SItem::Stop(bool def_stop)
{
	// stop all effects
	if (root_effect)
		root_effect->Stop(def_stop);

	{
		xrCriticalSectionGuard guard(childs_cs);
		for (CParticleEffect* ChildPart : children_related)
		{
			ChildPart->Stop(def_stop);
			if (!def_stop)
				RImplementation.Models->DeleteDeffered((dxRender_Visual*&)ChildPart);
		}

		for (CParticleEffect* ChildPart : children_free)
		{
			ChildPart->Stop(def_stop);
			if (!def_stop)
				RImplementation.Models->DeleteDeffered((dxRender_Visual*&)ChildPart);
		}
	}

	if (!def_stop)
	{
		xrCriticalSectionGuard guard(childs_cs);
		children_related.clear();
		children_free.clear();
	}
}

bool CParticleGroup::SItem::IsPlaying() const
{
	return root_effect ? root_effect->IsPlaying() : false;
}

void CParticleGroup::SItem::UpdateParent(const Fmatrix& m, const Fvector& velocity, bool bXFORM)
{
	if (root_effect)
		root_effect->UpdateParent(m,velocity,bXFORM);
}
//------------------------------------------------------------------------------
void OnGroupParticleBirth(void* owner, u32 param, PAPI::Particles& P, size_t pID, u32 idx)
{
	CParticleGroup* PG = static_cast<CParticleGroup*>(owner); VERIFY(PG);
	CParticleEffect* PE	= PG->items[param].root_effect;
	PS::OnEffectParticleBirth(PE, param, P, pID, idx);
	// if have child
	const CPGDef* PGD = PG->GetDefinition(); VERIFY(PGD);
	const CPGDef::SEffect* eff = PGD->m_Effects[param];

	if (eff->m_Flags.is(CPGDef::SEffect::flOnBirthChild))
		PG->items[param].StartFreeChild(PE,*eff->m_OnBirthChildName, P, pID);

	if (eff->m_Flags.is(CPGDef::SEffect::flOnPlayChild))
		PG->items[param].StartRelatedChild(PE,*eff->m_OnPlayChildName, P, pID);
}

void OnGroupParticleDead(void* owner, u32 param, PAPI::Particles& P, size_t pID, u32 idx)
{
	CParticleGroup* PG = static_cast<CParticleGroup*>(owner); VERIFY(PG);
	CParticleEffect* PE = PG->items[param].root_effect;
	PS::OnEffectParticleDead(PE, param, P, pID, idx);
	// if have child
	const CPGDef* PGD = PG->GetDefinition(); VERIFY(PGD);
	const CPGDef::SEffect* eff = PGD->m_Effects[param];

	if (eff->m_Flags.is(CPGDef::SEffect::flOnPlayChild))
		PG->items[param].StopRelatedChild(idx);

	if (eff->m_Flags.is(CPGDef::SEffect::flOnDeadChild))
		PG->items[param].StartFreeChild(PE,*eff->m_OnDeadChildName, P, pID);
}

void CParticleGroup::SItem::SetLevelContext(const SParticleLevelContext& context)
{
	LevelContext = context;
}

void CParticleGroup::SetLevelContext(const SParticleLevelContext& context)
{
	LevelContext = context;
	for (SItem& item : items)
		item.SetLevelContext(context);
}

void CParticleGroup::SItem::OnFrame(u32 u_dt, const CPGDef::SEffect& def, Fbox& box, bool& bPlaying)
{
	{
		xrCriticalSectionGuard guard(childs_cs);
		if (root_effect)
			root_effect->SetLevelContext(LevelContext);
		for (CParticleEffect* child : children_related)
			child->SetLevelContext(LevelContext);
		for (CParticleEffect* child : children_free)
			child->SetLevelContext(LevelContext);
	}
	// PROF_EVENT(__FUNCTION__);
	if (CParticleEffect* E = root_effect)
	{
		E->OnFrame(u_dt);
		if (E->IsPlaying())
		{
			bPlaying = true;
			if (E->vis.box.is_valid())
				box.merge(E->vis.box);

			if (def.m_Flags.is(CPGDef::SEffect::flOnPlayChild) && def.m_OnPlayChildName.size())
			{
				u32 p_cnt;
				auto& particles = E->Pholder.GetParticles(p_cnt);
				xrCriticalSectionGuard guard(childs_cs);
				VERIFY(p_cnt == children_related.size());

				if (p_cnt)
				{
					auto PosArr = particles.pos_arr;
					auto PosBArr = particles.posB_arr;
					for (u32 i = 0; i < p_cnt; i++)
					{
						CParticleEffect* C = children_related[i];
						Fmatrix M;
						M.translate(PosArr[i]);
						Fvector vel;
						vel.sub(PosArr[i], PosBArr[i]);
						vel.div(C->IsFrameStepped() ? Device.fTimeDelta : fDT_STEP);
						C->UpdateParent(M, vel, false);
					}
				}
			}
		}
	}
	xrCriticalSectionGuard guard(childs_cs);
	if (!children_related.empty())
	{
		for (CParticleEffect* E_ : children_related)
		{
			E_->OnFrame(u_dt);
			if (E_->IsPlaying())
			{
				bPlaying = true;
				if (E_->vis.box.is_valid())
					box.merge(E_->vis.box);
			}
			else
			{
				if (def.m_Flags.is(CPGDef::SEffect::flOnPlayChildRewind))
					E_->Play();
			}
		}
	}

	for (size_t i = 0; i < children_free.size();)
	{
		CParticleEffect* E = children_free[i];
		E->OnFrame(u_dt);

		if (E->IsPlaying())
		{
			bPlaying = true;
			if (E->vis.box.is_valid())
				box.merge(E->vis.box);
			++i;
		}
		else
		{
			RImplementation.Models->DeleteDeffered((dxRender_Visual*&)E);
			fast_erase(children_free, i);
		}
	}
}

u32	CParticleGroup::SItem::SpriteCount()
{
	u32 p_count = root_effect ? root_effect->SpriteCount() : 0u;
	xrCriticalSectionGuard guard(childs_cs);
	for (CParticleEffect* ChildPart : children_related)
		p_count += ChildPart->SpriteCount();

	for (CParticleEffect* ChildPart : children_free)
		p_count += ChildPart->SpriteCount();

	return p_count;
}


//------------------------------------------------------------------------------
// Particle Group part
//------------------------------------------------------------------------------
CParticleGroup::CParticleGroup()
{
	m_RT_Flags.zero			();
	m_InitialPosition.set	(0,0,0);
}

CParticleGroup::~CParticleGroup()
{
	// Msg ("!!! destoy PG");
	for (SItem& item : items)
		item.Clear();
}

void CParticleGroup::OnFrame(u32 u_dt)
{
	// PROF_EVENT(__FUNCTION__);
	xrCriticalSectionGuard guard(&onframe_lock);
	if (!m_Def || !m_RT_Flags.is(flRT_Playing))
	{
		vis.box.set(m_InitialPosition, m_InitialPosition);
		vis.box.grow(EPS_L);
		vis.box.getsphere(vis.sphere.P, vis.sphere.R);

		return;
	}

	float fdeltaTime = float(u_dt) / 1000.f;

	auto& def_effects = m_Def->m_Effects;
	bool bPlaying = false;
	Fbox BBOX; BBOX.invalidate();

	for (size_t i = 0; i < def_effects.size(); i++)
	{
		PS::CPGDef::SEffect* pEffect = def_effects[i];
		SItem& particleRenderItem = items[i];
		if (pEffect->m_Flags.is(CPGDef::SEffect::flEnabled))
		{
			VERIFY(items.size() == def_effects.size());


			if (particleRenderItem.IsPlaying())
			{
				if ((m_CurrentTime <= pEffect->m_Time1) && (m_CurrentTime + fdeltaTime >= pEffect->m_Time1))
				{
					particleRenderItem.Stop(pEffect->m_Flags.is(CPGDef::SEffect::flDefferedStop));
				}
			}
			else
			{
				if (!m_RT_Flags.is(flRT_DefferedStop))
				{
					if ((m_CurrentTime <= pEffect->m_Time0) && (m_CurrentTime + fdeltaTime >= pEffect->m_Time0))
					{
						particleRenderItem.Play();
					}
				}
			}
		}

		particleRenderItem.OnFrame(u_dt, *pEffect, BBOX, bPlaying);
	}

	m_CurrentTime += fdeltaTime;
	if ((m_Def->m_fTimeLimit > 0.f) && (m_CurrentTime > m_Def->m_fTimeLimit))
	{
		if (!m_RT_Flags.is(flRT_DefferedStop))
		{
			Stop(true);
		}
	}

	if (m_RT_Flags.is(flRT_DefferedStop) && !bPlaying)
	{
		m_RT_Flags.set(flRT_Playing | flRT_DefferedStop, false);
	}

	if (BBOX.is_valid())
	{
		vis.box.set(BBOX);
		vis.box.getsphere(vis.sphere.P, vis.sphere.R);
	}
}

void CParticleGroup::UpdateCache()
{
	// PROF_EVENT(__FUNCTION__);
	for (SItem& item : items)
	{
		if(item.root_effect)
			item.root_effect->UpdateCache();
		xrCriticalSectionGuard guard(item.childs_cs);
		for (CParticleEffect* ChildPart : item.children_related)
			ChildPart->UpdateCache();

		for (CParticleEffect* ChildPart : item.children_free)
			ChildPart->UpdateCache();
	}
}

void CParticleGroup::UpdateParent(const Fmatrix& m, const Fvector& velocity, bool bXFORM)
{
	{
		xrCriticalSectionGuard guard(&onframe_lock);
		m_InitialPosition = m.c;
	}
	for (SItem& item : items)
		item.UpdateParent(m,velocity,bXFORM);
}

void CParticleGroup::Compile(CPGDef* def)
{
	xrCriticalSectionGuard guard(&onframe_lock);
	m_Def = def;
	// destroy existing
	for (SItem& item : items)
		item.Clear();
	items.clear();
	// create new
	if (m_Def)
	{
		auto& def_effects = m_Def->m_Effects;
		items.resize(def_effects.size());
		for (CPGDef::EffectVec::const_iterator e_it=def_effects.begin(); e_it!=def_effects.end(); e_it++)
		{
			CParticleEffect* eff = (CParticleEffect*)RImplementation.model_CreatePE(*(*e_it)->m_EffectName);
			eff->SetScale(Scale);
			eff->SetOpacity(Opacity);
			eff->SetParentMotionOverride(ParentMotionOverride);
			eff->SetBirthDeadCB	(OnGroupParticleBirth,OnGroupParticleDead,this,u32(e_it-def_effects.begin()));
			items[e_it-def->m_Effects.begin()].root_effect = eff;
		}
	}
}

void CParticleGroup::Play()
{
	xrCriticalSectionGuard guard(&onframe_lock);
	m_CurrentTime = 0;
	m_RT_Flags.set(flRT_DefferedStop,false);
	m_RT_Flags.set(flRT_Playing,true);
}

void CParticleGroup::Stop(bool bDefferedStop)
{
	{
		xrCriticalSectionGuard guard(&onframe_lock);
		if (bDefferedStop)
			m_RT_Flags.set(flRT_DefferedStop, true);
		else
			m_RT_Flags.set(flRT_Playing, false);
	}
	for (SItem& item : items)
		item.Stop(bDefferedStop);
}

u32 CParticleGroup::SpriteCount()
{
	u32 p_count = 0u;
	{
		for (SItem& item : items)
			p_count += item.SpriteCount();
	}
	return p_count;
}

void CParticleGroup::SetScale(float NewScale)
{
	R_ASSERT2(_valid(NewScale) && NewScale > 0.0f, "Particle scale must be finite and positive");
	xrCriticalSectionGuard Guard(&onframe_lock);
	Scale = NewScale;
	for (SItem& Item : items)
	{
		if (Item.root_effect)
		{
			Item.root_effect->SetScale(Scale);
		}
		xrCriticalSectionGuard ChildrenGuard(Item.childs_cs);
		for (CParticleEffect* Child : Item.children_related)
		{
			Child->SetScale(Scale);
		}
		for (CParticleEffect* Child : Item.children_free)
		{
			Child->SetScale(Scale);
		}
	}
}

void CParticleGroup::SetOpacity(float Value)
{
	xrCriticalSectionGuard Guard(&onframe_lock);
	Opacity = Value;
	for (SItem& Item : items)
	{
		if (Item.root_effect)
		{
			Item.root_effect->SetOpacity(Opacity);
		}
		xrCriticalSectionGuard ChildrenGuard(Item.childs_cs);
		for (CParticleEffect* Child : Item.children_related)
		{
			Child->SetOpacity(Opacity);
		}
		for (CParticleEffect* Child : Item.children_free)
		{
			Child->SetOpacity(Opacity);
		}
	}
}

void CParticleGroup::SetParentMotionOverride(float Value)
{
	const float Override = Value >= 0.0f ? Value : -1.0f;
	xrCriticalSectionGuard Guard(&onframe_lock);
	ParentMotionOverride = Override;
	// Children follow individual particles using their own authored parent_motion.
	for (SItem& Item : items)
	{
		if (Item.root_effect)
		{
			Item.root_effect->SetParentMotionOverride(Override);
		}
	}
}

float CParticleGroup::GetScale()
{
	xrCriticalSectionGuard Guard(&onframe_lock);
	return Scale;
}

PAPI::ParticleAction* CParticleGroup::FindPA(shared_str PEName, PAPI::PActionEnum Action)
{
	auto it = std::find_if(items.begin(), items.end(), [PEName](SItem& elem)
	{
		return elem.root_effect->dcast_ParticleCustom()->Name() == PEName;
	});
	R_ASSERT4(it != items.end(), "Unable to find PE in PG", PEName.c_str(), Name().c_str());
	return it != items.end() ? it->root_effect->dcast_ParticleCustom()->FindPA(PEName, Action) : nullptr;
}

void CParticleGroup::SetHudMode(bool b)
{
	for (SItem& item : items)
	{
		if(item.root_effect)
			item.root_effect->SetHudMode(b);
	}
}

bool CParticleGroup::GetHudMode()
{
	if(!items.empty() && items[0].root_effect)
		return items[0].root_effect->GetHudMode();

	return false;
}

void CParticleGroup::SetLiveUpdate(bool b)
{
	for (SItem& item : items)
	{
		if(item.root_effect)
			item.root_effect->SetLiveUpdate(b);
	}
}

bool CParticleGroup::GetLiveUpdate()
{
	if(!items.empty() && items[0].root_effect)
		return items[0].root_effect->GetLiveUpdate();

	return false;
}
