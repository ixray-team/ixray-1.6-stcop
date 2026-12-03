#include "stdafx.h"
#include "ParticleEffectDef.h"
#include "ParticleEffect.h"
#include "EditorRenderHost.h"
#include "../../xrEngine/IGame_Level.h"
#include "../../xrEngine/Engine.h"
#include "../../xrServerEntities/object_destroyer.h"

#include "particle_core/EditorLegacy/ParticleEffectActions.h"

RENDER_API PS::IParticleEditorActions* PS::g_ParticleEditorActions = nullptr;

//---------------------------------------------------------------------------
using namespace PAPI;
using namespace PS;

//------------------------------------------------------------------------------
// class CParticleEffectDef
//------------------------------------------------------------------------------
CPEDef::CPEDef()
{                                          
    m_Frame.InitDefault	();
    m_MaxParticles		= 0;
	m_CachedShader		= nullptr;
	m_fTimeLimit		= 0.f;
    // collision
    m_fCollideOneMinusFriction 	= 1.f;
    m_fCollideResilience		= 0.f;
    m_fCollideSqrCutoff			= 0.f;
    // velocity scale
    m_VelocityScale.set			(0.f,0.f,0.f);
    // align to path
    m_APDefaultRotation.set		(-PI_DIV_2,0.f,0.f);
	// flags
    m_Flags.zero		();
}

CPEDef::~CPEDef()
{
	if (g_ParticleEditorActions)
	{
		g_ParticleEditorActions->DestroyActions(*this);
	}
}
void CPEDef::CreateShader()
{
    if (*m_ShaderName&&*m_TextureName && !m_CachedShader._get())	
        m_CachedShader.create(*m_ShaderName,*m_TextureName);
}
void CPEDef::DestroyShader()
{
    m_CachedShader.destroy();
}
void CPEDef::SetName(const char* name)
{
    m_Name				= name;
}

void CPEDef::ExecuteAnimate(Particles& particles, u32 p_cnt, float dt)
{
	float speedFac = m_Frame.m_fSpeed * dt;
	for(u32 i = 0; i < p_cnt; i++){
		auto& frame = particles.frame_arr[i];
		auto flags = particles.flags_arr[i];
		float f = (float(frame)/255.f+((flags.is(Particles::ANIMATE_CCW))?-1.f:1.f)*speedFac);
		if (f>m_Frame.m_iFrameCount)
		{
			f-=m_Frame.m_iFrameCount;
		}
		if (f<0.f)
		{
			f+=m_Frame.m_iFrameCount;
		}
		frame = (u16)iFloor(f*255.f);
	}
}

void CPEDef::ExecuteCollision(Particles& particles, u32 p_cnt, float dt, CParticleEffect* owner, CollisionCallback cb)
{
	Fvector pt,n;
	// The editor picks against its scene through the host; the game picks the level.
	const bool EditorPick = Device.IsEditorMode();
	const SParticleLevelContext* context = owner->GetLevelContext();
	IGame_Level* level = context != nullptr && context->Level != nullptr ? context->Level : g_pGameLevel;
	if (!EditorPick && level == nullptr)
		return;
	// Editor picks can build mesh collision data. Game picks use the level's ObjectSpace while PreRender waits under this lock.
	xrCriticalSectionGuard EditorGuard(EditorPick ? &Engine.Sheduler.UpdateMutex() : nullptr);

	xr_vector<CDB::TRI>* tris = nullptr;
	xr_vector<Fvector>* verts = nullptr;
	if (!EditorPick)
	{
		tris = &level->ObjectSpace.GetStaticTris();
		verts = &level->ObjectSpace.GetStaticVerts();
	}
	// Must traverse list in reverse order so Remove will work
	for(int i = p_cnt-1; i >= 0; i--){
		auto& pos = particles.pos_arr[i];
		auto& vel = particles.vel_arr[i];
		auto posB = particles.posB_arr[i];

		bool pick_needed;
		int pick_cnt=0;
		do
		{
			pick_needed = false;
			Fvector dir;
			dir.sub(pos,posB);
			float dist = dir.magnitude();
			if (dist>=EPS){
				dir.div	(dist);
				bool Picked = false;
				if (EditorPick)
				{
					Picked = g_EditorRenderHost->RayPick(posB,dir,dist,&pt,&n);
				}
				else
				{
					collide::rq_result RQ;
					collide::rq_target RT = m_Flags.is(dfCollisionDyn)?collide::rqtBoth:collide::rqtStatic;
					if (level->ObjectSpace.RayPick(posB,dir,dist,RT,RQ,nullptr))
					{
						pt.mad(posB,dir,RQ.range);
						if (!RQ.IsStatic())
						{
							n.set(0.f,1.f,0.f);
						}
						else
						{
							auto& Tidxs = RQ.GetStatic()->get_tris()[RQ.element].verts;
							Fvector Verts[3];
							RQ.xform.transform_tiny(Verts[0], RQ.GetStatic()->get_verts()[Tidxs[0]]);
							RQ.xform.transform_tiny(Verts[1], RQ.GetStatic()->get_verts()[Tidxs[1]]);
							RQ.xform.transform_tiny(Verts[2], RQ.GetStatic()->get_verts()[Tidxs[2]]);
							n.mknormal(Verts[0],Verts[1],Verts[2]);
						}
						Picked = true;
					}
				}
				if (Picked)
				{
					pick_cnt++;
					if (cb&&(pick_cnt==1))
					{
						if (!cb(owner,particles,i,pt,n))
						{
							break;
						}
					}
					if (m_Flags.is(dfCollisionDel))
					{ 
						owner->Pholder.RemoveParticle(i);
					}
					else
					{
						// Compute tangential and normal components of velocity
						float nmag = vel * n;
						Fvector vn(n * nmag); 	// Normal Vn = (V.N)N
						Fvector vt(vel - vn);	// Tangent Vt = V - Vn

						// Compute _new velocity heading out:
						// Don't apply friction if tangential velocity < cutoff
						if(vt.square_magnitude() <= m_fCollideSqrCutoff)
						{
							vel = vt - vn * m_fCollideResilience;
						}
						else
						{
							vel = vt * m_fCollideOneMinusFriction - vn * m_fCollideResilience;
						}
						pos	= posB + vel * dt; 
						pick_needed = true;
					}
				}
			}
			else
			{
				pos	= posB;
			}
		}while(pick_needed&&(pick_cnt<2));
	}
}

//------------------------------------------------------------------------------
// I/O part
//------------------------------------------------------------------------------
bool CPEDef::LoadOriginal(IReader& F)
{
	bool FoundedChunk = !!F.find_chunk(PS::PE::Chunks::VERSION);
	R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_VERSION");

	auto version = F.r_enum<PS::PE::Version>();
	if (version!=PS::PE::Version::Original)
	{
		return false;
	}

	FoundedChunk = !!F.find_chunk(PS::PE::Chunks::NAME);
	R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_NAME");

	F.r_stringZ		(m_Name);

	FoundedChunk = !!F.find_chunk(PS::PE::Chunks::EFFECTDATA);
	R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_EFFECTDATA");

	m_MaxParticles	= F.r_u32();

	{
		u32 action_list	= F.find_chunk(PS::PE::Chunks::ACTIONLIST); 
		R_ASSERT(action_list);
		m_Actions.w		(F.pointer(),action_list);
	}

	F.r_chunk(PS::PE::Chunks::FLAGS,&m_Flags);

	if (m_Flags.is(dfSprite))
	{
		FoundedChunk = !!F.find_chunk(PS::PE::Chunks::SPRITE);
		R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_SPRITE");

		F.r_stringZ	(m_ShaderName);
		F.r_stringZ	(m_TextureName);
	}

	if (m_Flags.is(dfFramed))
	{
		FoundedChunk = !!F.find_chunk(PS::PE::Chunks::FRAME);
		R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_FRAME");

		F.r			(&m_Frame,sizeof(SFrame));
	}

	if (m_Flags.is(dfTimeLimit))
	{
		FoundedChunk = !!F.find_chunk(PS::PE::Chunks::TIMELIMIT);
		R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_TIMELIMIT");

		m_fTimeLimit= F.r_float();
	}

	if (m_Flags.is(dfCollision))
	{
		FoundedChunk = !!F.find_chunk(PS::PE::Chunks::COLLISION);
		R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_COLLISION");

		m_fCollideOneMinusFriction 	= F.r_float();
		m_fCollideResilience		= F.r_float();
		m_fCollideSqrCutoff			= F.r_float();
	}

	if (m_Flags.is(dfVelocityScale))
	{
		FoundedChunk = !!F.find_chunk(PS::PE::Chunks::VEL_SCALE);
		R_ASSERT2(FoundedChunk, "Not found chunk PED_CHUNK_VEL_SCALE");

		F.r_fvector3				(m_VelocityScale); 
	}

	if (m_Flags.is(dfAlignToPath))
	{
		if (F.find_chunk(PS::PE::Chunks::ALIGN_TO_PATH))
		{
			F.r_fvector3			(m_APDefaultRotation);
		}
	}

	if (g_ParticleEditorActions && F.find_chunk(PS::PE::Chunks::EDATA))
	{
		g_ParticleEditorActions->LoadActions(*this, F);
	}

	return true;
}

bool CPEDef::LoadExtended(IReader& F)
{
	R_ASSERT(false);
	return false;
}

bool CPEDef::Load2(CInifile& ini)
{
	auto ver = ini.r_enum<PS::PE::Version>("_effect", "version");

	switch (ver)
	{
	case PE::Version::Original:
		{
			return Load2Original(ini);
		}
	case PE::Version::Extended:
		{
			return Load2Entended(ini);
		}
	default:
		{
			return false;
		}
	}
}

bool CPEDef::Load2Original(CInifile& ini)
{
	m_MaxParticles	= ini.r_u32("_effect", "max_particles");
	m_Flags.assign	(ini.r_u32("_effect", "flags"));

	if (m_Flags.is(dfSprite))
	{
		m_ShaderName	= ini.r_string	("sprite", "shader");
		m_TextureName	= ini.r_string	("sprite", "texture");
	}

	if (m_Flags.is(dfFramed))
	{
		m_Frame.m_fTexSize		= ini.r_fvector2		("frame",	"tex_size");
		m_Frame.reserved		= ini.r_fvector2		("frame",	"reserved");
		m_Frame.m_iFrameDimX	= ini.r_s32				("frame",	"dim_x");
		m_Frame.m_iFrameCount	= ini.r_s32				("frame",	"frame_count");
		m_Frame.m_fSpeed		= ini.r_float			("frame",	"speed");
	}

	if (m_Flags.is(dfTimeLimit))
	{
		m_fTimeLimit			= ini.r_float			("timelimit", "value");
	}

	if (m_Flags.is(dfCollision))
	{
		m_fCollideOneMinusFriction	= ini.r_float		("collision", "one_minus_friction");
		m_fCollideResilience		= ini.r_float		("collision", "collide_resilence");
		m_fCollideSqrCutoff			= ini.r_float		("collision", "collide_sqr_cutoff");
	}

	if (m_Flags.is(dfVelocityScale))
	{
		m_VelocityScale				= ini.r_fvector3	("velocity_scale", "value");
	}

	if (m_Flags.is(dfAlignToPath))
	{
		m_APDefaultRotation			= ini.r_fvector3	("align_to_path", "default_rotation");
	}
	if (g_ParticleEditorActions)
	{
		g_ParticleEditorActions->LoadActions2(*this, ini);
	}
	else
	{
		u32 count		= ini.r_u32("_effect", "action_count");
		EPAVec LegacyActions;
		LegacyActions.resize(count);
		u32 action_id	= 0;
		for (auto it=LegacyActions.begin(); it!=LegacyActions.end(); ++it,++action_id)
		{
			string256					sect;
			xr_sprintf					(sect, sizeof(sect), "action_%04d", action_id);
			PAPI::PActionEnum type		= (PAPI::PActionEnum)(ini.r_u32(sect,"action_type"));
			(*it)						= EPALegacy::EPACreator::pCreateEActionImpl(type);
			(*it)->parent = this;
			(*it)->Load2				(ini, sect);
		}
		Compile							(LegacyActions);
		delete_data(LegacyActions);
	}
	return true;
}

bool CPEDef::Load2Entended(CInifile& ini)
{
	R_ASSERT(false);
	return false;
}

void CPEDef::Save2(CInifile& ini)
{
	ini.w_enum		("_effect", "version",			PS::PE::Version::Original);
//.	ini.w_string	("_effect", "name",				m_Name.c_str());
	ini.w_u32		("_effect", "max_particles",	m_MaxParticles);
//.!!	F.w				(m_Actions.pointer(),m_Actions.size());
	ini.w_u32		("_effect", "flags",				m_Flags.get());

	if (m_Flags.is(dfSprite))
	{
		ini.w_string	("sprite", "shader", m_ShaderName.c_str());
		ini.w_string	("sprite", "texture", m_TextureName.c_str());
	}

	if (m_Flags.is(dfFramed))
	{
		ini.w_fvector2		("frame",	"tex_size", 	m_Frame.m_fTexSize);
		ini.w_fvector2		("frame",	"reserved", 	m_Frame.reserved);
		ini.w_s32			("frame",	"dim_x", 		m_Frame.m_iFrameDimX);
		ini.w_s32			("frame",	"frame_count",	m_Frame.m_iFrameCount);
		ini.w_float			("frame",	"speed",		m_Frame.m_fSpeed);
	}

	if (m_Flags.is(dfTimeLimit))
	{
		ini.w_float		("timelimit", "value", m_fTimeLimit);
	}

	if (m_Flags.is(dfCollision))
	{
		ini.w_float		("collision", "one_minus_friction", m_fCollideOneMinusFriction);	
		ini.w_float		("collision", "collide_resilence", m_fCollideResilience);
		ini.w_float		("collision", "collide_sqr_cutoff", m_fCollideSqrCutoff);
	}

	if (m_Flags.is(dfVelocityScale))
	{
		ini.w_fvector3	("velocity_scale", "value", m_VelocityScale);
	}

	if (m_Flags.is(dfAlignToPath))
	{
		ini.w_fvector3	("align_to_path", "default_rotation", m_APDefaultRotation);
	}
	if (g_ParticleEditorActions)
	{
		g_ParticleEditorActions->SaveActions2(*this, ini);
	}
}

void CPEDef::Save(IWriter& F)
{
	F.open_chunk	(PS::PE::Chunks::VERSION);
	F.w_enum		(PS::PE::Version::Original);
	F.close_chunk	();

	F.open_chunk	(PS::PE::Chunks::NAME);
	F.w_stringZ		(m_Name);
	F.close_chunk	();

	F.open_chunk	(PS::PE::Chunks::EFFECTDATA);
	F.w_u32			(m_MaxParticles);
	F.close_chunk	();

	F.open_chunk	(PS::PE::Chunks::ACTIONLIST);
	F.w				(m_Actions.pointer(),m_Actions.size());
	F.close_chunk	();

	F.w_chunk		(PS::PE::Chunks::FLAGS,&m_Flags,sizeof(m_Flags));

	if (m_Flags.is(dfSprite))
	{
		F.open_chunk	(PS::PE::Chunks::SPRITE);
		F.w_stringZ		(m_ShaderName);
		F.w_stringZ		(m_TextureName);
		F.close_chunk	();
	}

	if (m_Flags.is(dfFramed))
	{
		F.open_chunk	(PS::PE::Chunks::FRAME);
		F.w				(&m_Frame,sizeof(SFrame));
		F.close_chunk	();
	}

	if (m_Flags.is(dfTimeLimit))
	{
		F.open_chunk	(PS::PE::Chunks::TIMELIMIT);
		F.w_float		(m_fTimeLimit);
		F.close_chunk	();
	}

	if (m_Flags.is(dfCollision))
	{
		F.open_chunk	(PS::PE::Chunks::COLLISION);
		F.w_float		(m_fCollideOneMinusFriction);	
		F.w_float		(m_fCollideResilience);
		F.w_float		(m_fCollideSqrCutoff);
		F.close_chunk	();
	}

	if (m_Flags.is(dfVelocityScale))
	{
		F.open_chunk	(PS::PE::Chunks::VEL_SCALE);
		F.w_fvector3	(m_VelocityScale);
		F.close_chunk	();
	}

	if (m_Flags.is(dfAlignToPath))
	{
		F.open_chunk	(PS::PE::Chunks::ALIGN_TO_PATH);
		F.w_fvector3	(m_APDefaultRotation);
		F.close_chunk	();
	}
	if (g_ParticleEditorActions)
	{
		F.open_chunk(PS::PE::Chunks::EDATA);
		g_ParticleEditorActions->SaveActions(*this, F);
		F.close_chunk();
	}
}

void PS::CPEDef::Compile(EPAVec& v)
{
	m_Actions.clear	();
    m_Actions.w_u32	(v.size());
    int cnt			= 0;
	EPAVecIt it		= v.begin();
	EPAVecIt it_e	= v.end();
    
	for(; it!=it_e; ++it)
	{
		if ((*it) != nullptr && (*it)->flags.is(EPALegacy::EParticleAction::flEnabled))
		{
    	    (*it)->Compile(m_Actions);
            cnt++;
        }
    }
    m_Actions.seek	(0);
    m_Actions.w_u32 (cnt);
}
