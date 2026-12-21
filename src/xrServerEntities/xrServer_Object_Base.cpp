////////////////////////////////////////////////////////////////////////////
//	Module 		: xrServer_Object_Base.cpp
//	Created 	: 19.09.2002
//  Modified 	: 16.07.2004
//	Author		: Oles Shyshkovtsov, Alexander Maksimchuk, Victor Reutskiy and Dmitriy Iassenev
//	Description : Server base object
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "xrServer_Objects.h"
#include "xrMessages.h"
#include "game_base_space.h"
#include "script_value_container_impl.h"
#include "clsid_game.h"
#include "../xrCore/Save/SaveManager.h"

#ifndef AI_COMPILER
#	include "object_factory.h"
#endif

#ifdef XRGAME_EXPORTS
#	include "ai_space.h"
#	include "alife_simulator.h"
#	include "../xrCore/Save/SaveObject.h"
#	include "../xrCore/Save/SaveManager.h"
#	include "Level.h"
#endif 

const char* script_section = "script";
const char* current_version = "current_server_entity_version";

u16	script_server_object_version	()
{
	static bool initialized		= false;
	static u16  script_version	= 0;
	if (!initialized) {
		initialized				= true;
		if (!pSettings->section_exist(script_section) || !pSettings->line_exist(script_section,current_version))
			script_version		= 0;
		script_version			= pSettings->r_u16(script_section,current_version);
	}
	return						(script_version);
}

////////////////////////////////////////////////////////////////////////////
// CPureServerObject
////////////////////////////////////////////////////////////////////////////
void CPureServerObject::save				(IWriter	&tMemoryStream)
{
}

void CPureServerObject::load				(IReader	&tFileStream)
{
}

void CPureServerObject::load				(NET_Packet	&tNetPacket)
{
}

void CPureServerObject::save				(NET_Packet	&tNetPacket)
{
}

////////////////////////////////////////////////////////////////////////////
// CSE_Abstract
////////////////////////////////////////////////////////////////////////////
CSE_Abstract::CSE_Abstract					(const char* caSection)
{
	m_editor_flags.zero			();
	RespawnTime					= 0;
	net_Ready					= false;
	ID							= ALife::INVALID_OBJECT_ID;
	ID_Parent					= ALife::INVALID_OBJECT_ID;
	ID_Phantom					= ALife::INVALID_OBJECT_ID;
	owner						= nullptr;
	m_gameType.SetDefaults		();
//.	s_gameid					= 0;
	s_RP						= 0xFE;			// Use supplied coords
	s_flags.assign				(0);
	s_name						= caSection;
	s_name_replace				= nullptr;			//xr_strdup("");
	o_Angle.set					(0.f,0.f,0.f);
	o_Position.set				(0.f,0.f,0.f);
	m_bALifeControl				= false;
	m_wVersion					= 0;
	m_client_data_version		= SPAWN_VERSION;
	m_script_version			= 0;
	m_tClassID					= TEXT2CLSID(pSettings->r_string(caSection,"class"));

//	m_spawn_probability			= 1.f;
	m_spawn_flags.zero			();
	m_spawn_flags.set			(flSpawnEnabled			,true);
	m_spawn_flags.set			(flSpawnOnSurgeOnly		,true);
	m_spawn_flags.set			(flSpawnSingleItemOnly	,true);
	m_spawn_flags.set			(flSpawnIfDestroyedOnly	,true);
	m_spawn_flags.set			(flSpawnInfiniteCount	,true);
//	m_max_spawn_count			= 1;
//	m_spawn_control				= "";
//	m_spawn_count				= 0;
//	m_last_spawn_time			= 0;
//	m_next_spawn_time			= 0;
//	m_min_spawn_interval		= 0;
//	m_max_spawn_interval		= 0;
	m_ini_file					= 0;

	if (pSettings->line_exist(caSection,"custom_data")) {
		const char* const raw_file_name	= pSettings->r_string(caSection,"custom_data");
		IReader const* config	= nullptr;
#ifdef XRGAME_EXPORTS
		if ( ai().get_alife() )
			config				= ai().alife().get_config( raw_file_name );
		else
#endif // #ifdef XRGAME_EXPORTS
		{
			string_path			file_name;
			FS.update_path		(file_name,_game_config_, raw_file_name);
			if ( FS.exist(file_name) )
				config			= FS.r_open(file_name);
		}

		if ( config ) {
			int					size = config->length()*sizeof(char);
			LPSTR				temp = (LPSTR)_alloca(size + 1);
			CopyMemory			(temp,config->pointer(),size);
			temp[size]			= 0;
			m_ini_string		= temp;

#ifdef XRGAME_EXPORTS
		if ( nullptr==ai().get_alife() )
#endif // #ifdef XRGAME_EXPORTS
		{
			IReader* _r	= (IReader*)config;
			FS.r_close(_r);
		}

		}
		else
			Msg					( "! cannot open config file %s", raw_file_name );
	}

#ifndef AI_COMPILER
	m_script_clsid				= object_factory().script_clsid(m_tClassID);
#endif
}

CSE_Abstract::~CSE_Abstract					()
{
	xr_free						(s_name_replace);
	xr_delete					(m_ini_file);

	if (client_data_new)
	{
		client_data_new->Clear();
		CSaveManager::GetInstance().ReleaseSaveable(client_data_new);
		client_data_new = nullptr;
	}
}

CSE_Visual* CSE_Abstract::visual			()
{
	return						(0);
}

ISE_Shape*  CSE_Abstract::shape				()
{
	return						(0);
}

CSE_Motion* CSE_Abstract::motion			()
{
	return						(0);
}

CInifile &CSE_Abstract::spawn_ini			()
{
	if (!m_ini_file) {
		IReader temp(
			(void*) (*(m_ini_string)),
			m_ini_string.size()
		);

		m_ini_file = new CInifile(
			&temp,
			FS.get_path(_game_config_)->m_Path
		);
	}
#pragma warning(push)
#pragma warning(disable:4238)
#pragma warning(pop)
	return						(*m_ini_file);
}
	
u16 g_SpawnWriteVersion = SPAWN_VERSION;

void CSE_Abstract::Spawn_Write				(NET_Packet	&tNetPacket, bool bLocal)
{
	// generic
	tNetPacket.w_begin			(M_SPAWN);
	tNetPacket.w_stringZ		(s_name			);
	tNetPacket.w_stringZ		(s_name_replace ?	s_name_replace : "");
	tNetPacket.w_u8				(0);
	tNetPacket.w_u8				(s_RP			);
	tNetPacket.w_vec3			(o_Position		);
	tNetPacket.w_vec3			(o_Angle		);
	tNetPacket.w_u16			(RespawnTime	);
	const bool U16ObjectID = SpawnWrite::UseU16ObjectID();
	if (U16ObjectID)
	{
		SpawnWrite::ObjectID(tNetPacket, ID);
		SpawnWrite::ObjectID(tNetPacket, ID_Parent);
		SpawnWrite::ObjectID(tNetPacket, ID_Phantom);
	}
	else
	{
		tNetPacket.w_u16(ID & 0xffff);
		tNetPacket.w_u16(ID_Parent & 0xffff);
		tNetPacket.w_u16(ID_Phantom & 0xffff);
	}

	s_flags.set					(M_SPAWN_VERSION,true);
	// This is develop, use develop flag
	// s_flags.set(M_SPAWN_FLAG_A, true); // swap for default
	s_flags.set(M_SPAWN_FLAG_B, true);
	if (bLocal)
		tNetPacket.w_u16		(u16(s_flags.flags|M_SPAWN_OBJECT_LOCAL) );
	else
		tNetPacket.w_u16		(u16(s_flags.flags&~(M_SPAWN_OBJECT_LOCAL|M_SPAWN_OBJECT_ASPLAYER)));
	
	tNetPacket.w_u16			(g_SpawnWriteVersion);

	if (!U16ObjectID)
	{
		tNetPacket.w_u16(ID >> 16);
		tNetPacket.w_u16(ID_Parent >> 16);
		tNetPacket.w_u16(ID_Phantom >> 16);
	}

	tNetPacket.w_u16			(m_gameType.m_GameType.get());
	
	tNetPacket.w_u16			(script_server_object_version());


	//client object custom data serialization SAVE
	if (g_SpawnWriteVersion >= SPAWN_VERSION_CLIENT_DATA)
		tNetPacket.w_u16(m_client_data_version);
	u16 client_data_size		= (u16)client_data.size(); //не может быть больше 256 байт
	tNetPacket.w_u16			(client_data_size);
//	Msg							("SERVER:saving:save:%d bytes:%d:%s",client_data_size,ID,s_name_replace ? s_name_replace : "");
	if (client_data_size > 0) {
		tNetPacket.w			(client_data.data(),client_data_size);
	}

	tNetPacket.w_u16			(m_tSpawnID);
//	tNetPacket.w_float			(m_spawn_probability);
//	tNetPacket.w_u32			(m_spawn_flags.get());
//	tNetPacket.w_stringZ		(m_spawn_control);
//	tNetPacket.w_u32			(m_max_spawn_count);
//	tNetPacket.w_u64			(m_min_spawn_interval);
//	tNetPacket.w_u64			(m_max_spawn_interval);

#ifdef XRSE_FACTORY_EXPORTS
	CScriptValueContainer::assign();
#endif

	// write specific data
	u32	position				= tNetPacket.w_tell();
	tNetPacket.w_u16			(0);
	STATE_Write					(tNetPacket);
	u16 size					= u16(tNetPacket.w_tell() - position);
//#ifdef XRSE_FACTORY_EXPORTS
	R_ASSERT3					((m_tClassID == CLSID_SPECTATOR) || (size > sizeof(size)),
		"object isn't successfully saved, get your backup :(",name_replace());
//#endif
	tNetPacket.w_seek			(position,&size,sizeof(u16));
}

enum EGameTypes {
	GAME_ANY							= 0,
	GAME_SINGLE							= 1,
	GAME_DEATHMATCH						= 2,
//	GAME_CTF							= 3,
//	GAME_ASSAULT						= 4,	// Team1 - assaulting, Team0 - Defending
	GAME_CS								= 5,
	GAME_TEAMDEATHMATCH					= 6,
	GAME_ARTEFACTHUNT					= 7,
	GAME_CAPTURETHEARTEFACT				= 8,

	//identifiers in range [100...254] are registered for script game type
	GAME_DUMMY							= 255	// temporary game type
};

bool CSE_Abstract::Spawn_Read(NET_Packet& tNetPacket)
{
	return Spawn_ReadWithOptions(tNetPacket, true);
}

bool CSE_Abstract::Spawn_ReadWithOptions(NET_Packet& tNetPacket, bool PromoteRuntimeVersion)
{
	u16							dummy16;
	// generic
	tNetPacket.r_begin			(dummy16);	
	R_ASSERT					(M_SPAWN==dummy16);
	tNetPacket.r_stringZ		(s_name			);
	
	string256					temp;
	tNetPacket.r_stringZ		(temp);
	set_name_replace			(temp);
	u8							temp_gt;
	tNetPacket.r_u8				(temp_gt/*s_gameid*/		);
	tNetPacket.r_u8				(s_RP			);
	tNetPacket.r_vec3			(o_Position		);
	tNetPacket.r_vec3			(o_Angle		);
	tNetPacket.r_u16			(RespawnTime	);
	u16 OldType_ID, OldType_ID_Parent, OldType_ID_Phantom;
	tNetPacket.r_u16(OldType_ID);
	tNetPacket.r_u16(OldType_ID_Parent);
	tNetPacket.r_u16(OldType_ID_Phantom);

	tNetPacket.r_u16(s_flags.flags	); 
	
	// dangerous!!!!!!!!!
	if (s_flags.is(M_SPAWN_VERSION))
	{
		tNetPacket.r_u16(m_wVersion);
	}
	
	if(!s_flags.test(M_SPAWN_FLAG_A)){
		s_flags.set(M_SPAWN_FLAG_B, true); // for develop spawn of version 135 and 136 without flag
	}

	if (m_wVersion >= SPAWN_VERSION_HEADER_U32_ID)
	{
		ID = (tNetPacket.r_u16() << 16)&0xffff0000;
		ID |= OldType_ID;
		
		ID_Parent = (tNetPacket.r_u16() << 16)&0xffff0000;
		ID_Parent |= OldType_ID_Parent;
		
		ID_Phantom = (tNetPacket.r_u16() << 16)&0xffff0000;
		ID_Phantom |= OldType_ID_Phantom;
	} else
	{
		ID = OldType_ID == 0xffff ? ALife::INVALID_OBJECT_ID : OldType_ID;
		ID_Parent = OldType_ID_Parent == 0xffff ? ALife::INVALID_OBJECT_ID : OldType_ID_Parent;
		ID_Phantom = OldType_ID_Phantom == 0xffff ? ALife::INVALID_OBJECT_ID : OldType_ID_Phantom;
	}
	
	if(m_wVersion > 120 && !SpawnRead::IsLostAlphaVersion(m_wVersion))
	{
		u16 gt;
		tNetPacket.r_u16			(gt);
		m_gameType.m_GameType.assign(gt);
	}else
		m_gameType.SetDefaults		();

	if (0==m_wVersion) {
		tNetPacket.r_pos		-= sizeof(u16);
		m_wVersion				= 0;
        return					false;
	}

	if (m_wVersion > 69)
		m_script_version		= tNetPacket.r_u16();

	// read specific data

	//client object custom data serialization LOAD
	m_client_data_version = m_wVersion;
	if (m_wVersion >= SPAWN_VERSION_CLIENT_DATA && s_flags.test(M_SPAWN_FLAG_B))
	{
		tNetPacket.r_u16(m_client_data_version);
	}
	if (m_wVersion > 70) {
		u16 client_data_size	= (m_wVersion > 93) ? tNetPacket.r_u16() : tNetPacket.r_u8(); //не может быть больше 256 байт
		if (client_data_size > 0) {
//			Msg					("SERVER:loading:load:%d bytes:%d:%s",client_data_size,ID,s_name_replace ? s_name_replace : "");
			client_data.resize	(client_data_size);
			tNetPacket.r		(client_data.data(),client_data_size);
		}
		else
			client_data.clear	();
	}
	else
		client_data.clear		();

	if (m_wVersion > 79)
		tNetPacket.r_u16			(m_tSpawnID);

	if (m_wVersion < 112) {
		if (m_wVersion > 82)
			tNetPacket.r_float		();//m_spawn_probability);

		if (m_wVersion > 83) {
			tNetPacket.r_u32		();//m_spawn_flags.assign(tNetPacket.r_u32());
			xr_string				temp_;
			tNetPacket.r_stringZ	(temp_);//tNetPacket.r_stringZ(m_spawn_control);
			tNetPacket.r_u32		();//m_max_spawn_count);
			// this stuff we do not need even in case of uncomment
			tNetPacket.r_u32		();//m_spawn_count);
			tNetPacket.r_u64		();//m_last_spawn_time);
		}

		if (m_wVersion > 84) {
			tNetPacket.r_u64		();//m_min_spawn_interval);
			tNetPacket.r_u64		();//m_max_spawn_interval);
		}
	}

	// Text (ltx) packets have no byte positions: the state size and bounds checks apply to binary packets only.
	const bool IsBinary = (tNetPacket.inistream == nullptr);
	const u32 sizeOffset = IsBinary ? tNetPacket.r_tell() : 0;
	u16							size;
	tNetPacket.r_u16			(size);	// size
	bool b1						= (m_tClassID == CLSID_SPECTATOR);
	bool b2						= size > sizeof(size)|| !IsBinary;
	R_ASSERT3					( (b1 || b2),"cannot read object, which is not successfully saved :(",name_replace());
	if (!IsBinary)
	{
		STATE_Read(tNetPacket, size);
		if (PromoteRuntimeVersion)
			m_wVersion = SPAWN_VERSION;
		return true;
	}

	const u32 updateOffset = sizeOffset + size;
	if (updateOffset > tNetPacket.B.data.size())
	{
		Msg("! Spawn state is invalid for '%s': size=%u exceeds the packet boundary", s_name.c_str(), size);
		return false;
	}
	STATE_Read					(tNetPacket,size);
	if (tNetPacket.r_tell() > updateOffset)
	{
		Msg("! Spawn state is invalid for '%s': size=%u, consumed=%u", s_name.c_str(), size, tNetPacket.r_tell() - sizeOffset);
		return false;
	}
	if (tNetPacket.r_tell() < updateOffset && updateOffset < tNetPacket.B.data.size())
		tNetPacket.r_seek(updateOffset);

	// File wrappers may need the legacy version for their adjacent update packet.
	if (PromoteRuntimeVersion)
		m_wVersion = SPAWN_VERSION;
	return						true;
}

void	CSE_Abstract::load			(NET_Packet	&tNetPacket)
{
	CPureServerObject::load		(tNetPacket);
	m_client_data_version		= SPAWN_VERSION;
	u16 client_data_size		= (m_wVersion > 93) ? tNetPacket.r_u16() : tNetPacket.r_u8(); //не может быть больше 256 байт
	if (client_data_size > 0) {
#ifdef DEBUG
//		Msg						("SERVER:loading:load:%d bytes:%d:%s",client_data_size,ID,s_name_replace ? s_name_replace : "");
#endif // DEBUG
		client_data.resize		(client_data_size);
		tNetPacket.r			(client_data.data(),client_data_size);
	}
	else {
#ifdef DEBUG
		if (!client_data.empty())
			Msg					("CSE_Abstract::load: client_data is cleared for [%d][%s]",ID,name_replace());
#endif // DEBUG
        client_data.clear		();
	}
}

CSE_Abstract *CSE_Abstract::base	()
{
	return						(this);
}

const CSE_Abstract *CSE_Abstract::base	() const
{
	return						(this);
}

CSE_Abstract *CSE_Abstract::init	()
{
	return						(this);
}

const char*		CSE_Abstract::name			() const
{
	return	(*s_name);
}

const char*		CSE_Abstract::name_replace	() const
{
	return	(s_name_replace);
}

Fvector&	CSE_Abstract::position		()
{
	return	(o_Position);
}

Fvector&	CSE_Abstract::angle			()
{
	return	(o_Angle);
}

Flags16&	CSE_Abstract::flags			()
{
	return	(s_flags);
}

xr_token game_types[]={
	{ "any_game",				eGameIDNoGame				},
	{ "single",					eGameIDSingle				},
	{ "deathmatch",				eGameIDDeathmatch			},
	{ "teamdeathmatch",			eGameIDTeamDeathmatch		},
	{ "artefacthunt",			eGameIDArtefactHunt			},
	{ "capture_the_artefact",	eGameIDCaptureTheArtefact	},
	{ "freemp",					eGameIDFreeMP				},
	{ "capturepoints",			eGameIDCapturePoints		},
	{ 0,				0				}
};

#if !defined(XRGAME_EXPORTS)
void CSE_Abstract::FillProps(const char* pref, PropItemVec& items)
{
#ifdef XRSE_FACTORY_EXPORTS
    m_gameType.FillProp(pref, items);
#endif
}

void CSE_Abstract::FillProp					(const char* pref, PropItemVec &items)
{
	CScriptValueContainer::assign();
	CScriptValueContainer::clear();
	FillProps					(pref,items);
}
#endif // #ifndef XRGAME_EXPORTS

bool CSE_Abstract::validate					()
{
	return						(true);
}

bool CSE_Abstract::Spawn_Serialize(ISaveObject& Object, bool bLocal, bool Copying) 
{
	BEGIN_CHUNK(Object,"CSE_Abstract")
	{
		Object << s_name << s_name_replace << s_RP << o_Position << o_Angle << RespawnTime << ID << ID_Parent << ID_Phantom;
#ifdef XRSE_FACTORY_EXPORTS
		if (ID >= u16(-1) && ID != ALife::INVALID_OBJECT_ID)
		{
			ID = ALife::INVALID_OBJECT_ID;
		}
		if (ID_Parent >= u16(-1) && ID_Parent != ALife::INVALID_OBJECT_ID)
		{
			ID_Parent = ALife::INVALID_OBJECT_ID;
		}
		if (ID_Phantom >= u16(-1) && ID_Phantom != ALife::INVALID_OBJECT_ID)
		{
			ID_Phantom = ALife::INVALID_OBJECT_ID;
		}
#endif
		
		/*BEGIN_CHUNK(Object,"CSE_Abstract::Ticking") // Uncomment if ticking disable functionality will port, delete overwise
		{
			Object << bIsTicking;
		}*/
		
		{
			u16 FlagsTemp;
			u16 SpawnVersion;
			if (Object.IsSave()) {
				if (bLocal) {
					FlagsTemp = u16(s_flags.flags | M_SPAWN_OBJECT_LOCAL);
				}
				else {
					FlagsTemp = u16(s_flags.flags & ~(M_SPAWN_OBJECT_LOCAL | M_SPAWN_OBJECT_ASPLAYER));
				}
				SpawnVersion = SPAWN_VERSION;
			}
			Object << FlagsTemp << SpawnVersion;
			if (!Object.IsSave()) {
				s_flags.assign(FlagsTemp);
				m_wVersion = SpawnVersion;
			}
		}
		Object << m_gameType.m_GameType;
		{
			u16 SpawnVer;
			if (Object.IsSave()) {
				SpawnVer = script_server_object_version();
			}
			Object << SpawnVer;
			if(!Object.IsSave()) {
				m_script_version = SpawnVer;
			}
		}

#ifdef XRGAME_EXPORTS
		BEGIN_CHUNK(Object,"CSE_Abstract::ClientObject")
		{
			bool has_data = false;
			if (Object.IsSave()) {
				auto Obj = smart_cast<CGameObject*>(Level().Objects.net_Find(ID));
				has_data = Obj || (Copying && client_data_new);
				Object << has_data;
				if (has_data)
				{
					if (Copying)
					{
						Object.MergeSubchunk(client_data_new);
					} else
					{
						Obj->net_Serialize(Object);
					}
				}
			}
			else {
				Object << has_data;
				if(has_data)
				{
					if (client_data_new)
					{
						client_data_new->Clear();
						CSaveManager::GetInstance().ReleaseSaveable(client_data_new);
					}
					client_data_new = Object.ExtractCurrentChunkRaw();
				}
			}
		}
#endif

		Object << m_tSpawnID;

#ifdef XRSE_FACTORY_EXPORTS
		assign();
#endif

		{
#ifndef MASTER_GOLD
			((CSaveObject&)Object).ClearDebugData();
#endif
			auto ChunkDepth = Object.GetChunkStackDepth();
			STATE_Serialize(Object);
			if (ChunkDepth != Object.GetChunkStackDepth())
			{
				R_ASSERT4(ChunkDepth == Object.GetChunkStackDepth(), "Serializing object result invalid chunk opening and closing tags!", "STATE_Serialize", name());
#ifndef MASTER_GOLD
				((CSaveObject&)Object).PopDebugData();
			} else
			{
				((CSaveObject&)Object).ClearDebugData();
#endif
			}
		}
	}
	return true;
}