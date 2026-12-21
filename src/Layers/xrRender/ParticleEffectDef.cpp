#include "stdafx.h"
#include "ParticleEffectDef.h"
#include "ParticleEffect.h"
#include "../../xrServerEntities/object_destroyer.h"

#ifdef _EDITOR
	#include "../../Editors/xrECore/Editor/UI_ToolsCustom.h"
	#include "../../Editors/xrECore/Editor/ParticleEffectActions.h"
#else
#include "particle_core/EditorLegacy/ParticleEffectActions.h"
#endif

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
#ifdef _EDITOR
	for (EPAVecIt it=m_EActionList.begin(); it!=m_EActionList.end(); it++) 
		xr_delete(*it);
#endif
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

void CPEDef::ExecuteAnimate(Particle *particles, u32 p_cnt, float dt)
{
	float speedFac = m_Frame.m_fSpeed * dt;
	for(u32 i = 0; i < p_cnt; i++){
		Particle &m = particles[i];
		float f						= (float(m.frame)/255.f+((m.flags.is(Particle::ANIMATE_CCW))?-1.f:1.f)*speedFac);
		if (f>m_Frame.m_iFrameCount)f-=m_Frame.m_iFrameCount;
		if (f<0.f)					f+=m_Frame.m_iFrameCount;
		m.frame						= (u16)iFloor(f*255.f);
	}
}

void CPEDef::ExecuteCollision(PAPI::Particle* particles, u32 p_cnt, float dt, CParticleEffect* owner, CollisionCallback cb)
{
	Fvector pt,n;
#ifndef _EDITOR
	xr_vector<CDB::TRI>& tris = g_pGameLevel->ObjectSpace.GetStaticTris();
	xr_vector<Fvector>& verts = g_pGameLevel->ObjectSpace.GetStaticVerts();
#endif
	// Must traverse list in reverse order so Remove will work
	for(int i = p_cnt-1; i >= 0; i--){
		Particle &m = particles[i];

		bool pick_needed;
		int pick_cnt=0;
		do{
			pick_needed = false;
			Fvector 	dir;
			dir.sub		(m.pos,m.posB);
			float dist 	= dir.magnitude();
			if (dist>=EPS){
				dir.div	(dist);
#ifdef _EDITOR                
				if (Tools->RayPick(m.posB,dir,dist,&pt,&n))
				//if (false)
				{
#else
				collide::rq_result RQ;
                collide::rq_target RT = m_Flags.is(dfCollisionDyn)?collide::rqtBoth:collide::rqtStatic;
				if (g_pGameLevel->ObjectSpace.RayPick(m.posB,dir,dist,RT,RQ,nullptr))
				{	
					pt.mad(m.posB,dir,RQ.range);
					if (RQ.O)
						n.set(0.f,1.f,0.f);
					else
					{
						auto& Tidxs = tris[RQ.element].verts;
						n.mknormal(verts[Tidxs[0]],verts[Tidxs[1]],verts[Tidxs[2]]);
					}
#endif
					pick_cnt++;
					if (cb&&(pick_cnt==1)) if (!cb(owner,m,pt,n)) break;
					if (m_Flags.is(dfCollisionDel)){ 
						owner->Pholder.RemoveParticle(i);
					}else{
						// Compute tangential and normal components of velocity
						float nmag = m.vel * n;
						Fvector vn(n * nmag); 	// Normal Vn = (V.N)N
						Fvector vt(m.vel - vn);	// Tangent Vt = V - Vn

						// Compute _new velocity heading out:
						// Don't apply friction if tangential velocity < cutoff
						if(vt.square_magnitude() <= m_fCollideSqrCutoff){
							m.vel = vt - vn * m_fCollideResilience;
						}else{
							m.vel = vt * m_fCollideOneMinusFriction - vn * m_fCollideResilience;
						}
						m.pos	= m.posB + m.vel * dt; 
						pick_needed = true;
					}
				}
			}else{
				m.pos	= m.posB;
			}
		}while(pick_needed&&(pick_cnt<2));
	}
}

//------------------------------------------------------------------------------
// Action layout detection
//------------------------------------------------------------------------------
namespace ParticleActionLayout
{
	// An incompatible layout can run out of data before the action finishes loading.
	class ActionReader final : public IReader
	{
	public:
		using IReader::IReader;

		void r(void* Destination, intptr_t Count) override
		{
			if (Failed || Count > elapsed())
			{
				Failed = true;
				std::memset(Destination, 0, Count);
				return;
			}
			IReader::r(Destination, Count);
		}

		bool Failed = false;
	};

	struct ParseResult
	{
		bool Success = false;
		u32 ActionIndex = 0;
		u32 ActionId = 0;
		u32 Offset = 0;
	};

	void DeleteActions(xr_vector<PAPI::ParticleAction*>& Actions)
	{
		for (PAPI::ParticleAction* Action : Actions)
		{
			xr_delete(Action);
		}
		Actions.clear();
	}

	ParseResult Parse(const u8* Data, u32 Size, bool Legacy, xr_vector<PAPI::ParticleAction*>& Actions)
	{
		ParseResult Result;
		if (Size < sizeof(u32))
		{
			return Result;
		}

		// r_stringZ scans for a terminator directly. Keep its sentinel outside the payload.
		xr_vector<u8> Buffer(size_t(Size) + 1, 0);
		std::memcpy(Buffer.data(), Data, Size);
		ActionReader Reader(Buffer.data(), Size);

		const u32 Count = Reader.r_u32();
		// Every action holds at least id, flags and type.
		if (Count > Size / (3 * sizeof(u32)))
		{
			return Result;
		}

		Actions.reserve(Count);
		for (u32 Index = 0; Index < Count; ++Index)
		{
			Result.ActionIndex = Index;
			Result.Offset = u32(Reader.tell());
			if (Reader.elapsed() < intptr_t(3 * sizeof(u32)))
			{
				DeleteActions(Actions);
				return Result;
			}

			const PAPI::PActionEnum Id = (PAPI::PActionEnum)Reader.r_u32();
			Result.ActionId = u32(Id);
			PAPI::ParticleAction* Action = PAPI::ParticleHolder::CreateAction(Id);
			if (!Action)
			{
				DeleteActions(Actions);
				return Result;
			}

			if (Legacy && Id == PAPI::PATargetColorID)
			{
				static_cast<PAPI::PATargetColor*>(Action)->LegacyLayout = true;
			}

			Action->Load(Reader);
			Actions.push_back(Action);
			if (Reader.Failed || Reader.tell() > intptr_t(Size))
			{
				DeleteActions(Actions);
				return Result;
			}
		}

		Result.Offset = u32(Reader.tell());
		Result.Success = Reader.tell() == intptr_t(Size);
		if (!Result.Success)
		{
			DeleteActions(Actions);
		}
		return Result;
	}
}

void CPEDef::NormalizeActionLayout()
{
	const u8* Data = static_cast<const u8*>(m_Actions.pointer());
	const u32 Size = u32(m_Actions.size());
	if (Size == 0)
	{
		return;
	}

	xr_vector<PAPI::ParticleAction*> Actions;
	const ParticleActionLayout::ParseResult Current = ParticleActionLayout::Parse(Data, Size, false, Actions);
	if (Current.Success)
	{
		ParticleActionLayout::DeleteActions(Actions);
		return;
	}

	const ParticleActionLayout::ParseResult Legacy = ParticleActionLayout::Parse(Data, Size, true, Actions);
	if (Legacy.Success)
	{
		// Rewrite in the current layout so runtime loading needs no format switch.
		m_Actions.clear();
		m_Actions.w_u32(u32(Actions.size()));
		for (PAPI::ParticleAction* Action : Actions)
		{
			// Same record layout as CPEDef::Compile: action id, then the action body.
			m_Actions.w_u32(u32(Action->type));
			Action->Save(m_Actions);
		}
		ParticleActionLayout::DeleteActions(Actions);
		// Msg("* Particle effect '%s': SoC action layout converted", m_Name.c_str());
		return;
	}

	string1024 Message;
	xr_sprintf(Message,
		"Particle effect '%s': action list matches neither CoP nor SoC layout (%u bytes). "
		"CoP: failed at action %u, id %u, offset %u. SoC: failed at action %u, id %u, offset %u.",
		m_Name.c_str(), Size,
		Current.ActionIndex, Current.ActionId, Current.Offset,
		Legacy.ActionIndex, Legacy.ActionId, Legacy.Offset);
	FATAL(Message);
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
	NormalizeActionLayout();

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

#ifdef _EDITOR
    if (pCreateEAction &&F.find_chunk(PS::PE::Chunks::EDATA))
	{
        m_EActionList.resize(F.r_u32());
        for (EPAVecIt it=m_EActionList.begin(); it!=m_EActionList.end(); ++it)
		{
            PAPI::PActionEnum type		= (PAPI::PActionEnum)F.r_u32();
    		VERIFY(PAPI::IsValidAction(type));
            (*it)						= pCreateEAction(type);
        	(*it)->parent = this;
			if ((*it) != nullptr)
			{
				(*it)->Load(F);
			}
        }
		Compile(m_EActionList);
    } 
#endif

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
#ifdef _EDITOR
	if(pCreateEAction)
	{
		u32 count		= ini.r_u32("_effect", "action_count");
		m_EActionList.resize(count);
		u32 action_id	= 0;
		for (EPAVecIt it=m_EActionList.begin(); it!=m_EActionList.end(); ++it,++action_id)
		{
			string256					sect;
			xr_sprintf					(sect, sizeof(sect), "action_%04d", action_id);
			PAPI::PActionEnum type		= (PAPI::PActionEnum)(ini.r_u32(sect,"action_type"));
    		VERIFY(PAPI::IsValidAction(type));
			(*it)						= pCreateEAction(type);
			(*it)->parent = this;
			(*it)->Load2				(ini, sect);
		}
		Compile							(m_EActionList);
	}
#else
	u32 count		= ini.r_u32("_effect", "action_count");
	EPAVec m_EActionList;
	m_EActionList.resize(count);
	u32 action_id	= 0;
	for (auto it=m_EActionList.begin(); it!=m_EActionList.end(); ++it,++action_id)
	{
		string256					sect;
		xr_sprintf					(sect, sizeof(sect), "action_%04d", action_id);
		PAPI::PActionEnum type		= (PAPI::PActionEnum)(ini.r_u32(sect,"action_type"));
		(*it)						= EPALegacy::EPACreator::pCreateEActionImpl(type);
		(*it)->parent = this;
		(*it)->Load2				(ini, sect);
	}
	Compile							(m_EActionList);
	delete_data(m_EActionList);
#endif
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
#ifdef _EDITOR
    ini.w_u32			("_effect", "action_count", m_EActionList.size());
    u32					action_id = 0;
	for (EPAVecIt it=m_EActionList.begin(); it!=m_EActionList.end(); ++it,++action_id)
	{
    	VERIFY(PAPI::IsValidAction((*it)->type));
		string256		sect;
		xr_sprintf		(sect, sizeof(sect), "action_%04d", action_id);
		ini.w_u32		(sect, "action_type", (*it)->type);
    	(*it)->Save2	(ini, sect);
    }
#endif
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
#ifdef _EDITOR
	F.open_chunk	(PS::PE::Chunks::EDATA);
    F.w_u32			(m_EActionList.size());
    for (EPAVecIt it=m_EActionList.begin(); it!=m_EActionList.end(); it++){
    	VERIFY(PAPI::IsValidAction((*it)->type));
        F.w_u32		((*it)->type);
    	(*it)->Save	(F);
    }
	F.close_chunk	();
#endif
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
#ifdef _EDITOR
		if ((*it) != nullptr && (*it)->flags.is(EParticleAction::flEnabled))
#else
		if ((*it) != nullptr && (*it)->flags.is(EPALegacy::EParticleAction::flEnabled))
#endif
		{
    	    (*it)->Compile(m_Actions);
            cnt++;
        }
    }
    m_Actions.seek	(0);
    m_Actions.w_u32 (cnt);
}
