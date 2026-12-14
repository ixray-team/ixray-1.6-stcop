#include "StdAfx.h"
#include "Entity.h"
#include "xrServer_Objects.h"
#include "Level.h"
#include "xrMessages.h"
#include "game_cl_base.h"
#include "NET_Queue.h"
//#include "Physics.h"
#include "xrServer.h"
#include "Actor.h"
#include "Artefact.h"
#include "game_cl_base_weapon_usage_statistic.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "saved_game_wrapper.h"
#include "level_graph.h"
#include "file_transfer.h"
#include "Message_Filter.h"
#include "../xrPhysics/IPHWorld.h"

extern const char* map_ver_string;
LPSTR remove_version_option(const char* opt_str, LPSTR new_opt_str, u32 new_opt_str_size)
{
	const char* temp_substr = strstr(opt_str, map_ver_string);
	if (!temp_substr)
	{
		xr_strcpy(new_opt_str, new_opt_str_size, opt_str);
		return new_opt_str;
	}
	strncpy_s(new_opt_str, new_opt_str_size, opt_str, static_cast<size_t>(temp_substr - opt_str - 1));
	temp_substr = strchr(temp_substr, '/');
	if (!temp_substr)
		return new_opt_str;

	xr_strcat(new_opt_str, new_opt_str_size, temp_substr);
	return new_opt_str;
}

#ifdef DEBUG
s32 lag_simmulator_min_ping	= 0;
s32 lag_simmulator_max_ping	= 0;
static bool SimmulateNetworkLag()
{
	static u32 max_lag_time	= 0;

	if (!lag_simmulator_max_ping && !lag_simmulator_min_ping)
		return false;
	
	if (!max_lag_time || (max_lag_time <= Device.dwTimeGlobal))
	{
		CRandom				tmp_random(Device.dwTimeGlobal);
		max_lag_time		= Device.dwTimeGlobal + tmp_random.randI(lag_simmulator_min_ping, lag_simmulator_max_ping);
		return false;
	}
	return true;
}
#endif

void CLevel::ClientReceive()
{
	PROF_EVENT("CLevel::ClientReceive");
	m_dwRPC = 0;
	m_dwRPS = 0;
	
	if (IsDemoPlayStarted())
	{
		SimulateServerUpdate();
	}
#ifdef DEBUG
	if (SimmulateNetworkLag())
		return;
#endif
	StartProcessQueue();
	for (NET_Packet* P = net_msg_Retreive(); P; P=net_msg_Retreive())
	{
		if (IsDemoSaveStarted())
		{
			SavePacket(*P);
		}
		//-----------------------------------------------------
		m_dwRPC++;
		m_dwRPS += P->B.count;
		//-----------------------------------------------------
		u16			m_type;
		u16			ID;
		P->r_begin	(m_type);

#ifdef _DEBUG
		Msg("Process package %d", m_type);
#endif

		switch (m_type)
		{
		case M_SPAWN:			
			{
				u64 SquadSpawnToken = 0;
				if (!IncomingSquadSpawnTokens.empty() && IncomingSquadSpawnTokens.front().first == P)
				{
					SquadSpawnToken = IncomingSquadSpawnTokens.front().second;
					IncomingSquadSpawnTokens.pop_front();
				}
				if (!bReady) //!m_bGameConfigStarted || 
				{
					Msg ("! Unconventional M_SPAWN received : map_data[%s] | bReady[%s] | deny_m_spawn[%s]",
						(map_data.m_map_sync_received) ? "true" : "false",
						(bReady) ? "true" : "false",
						deny_m_spawn ? "true" : "false");
					if (auto* Alife = SquadSpawnToken ? ai().get_alife() : nullptr)
					{
						Alife->OnSquadClientSpawnPacket(SquadSpawnToken, ESquadClientSpawnResult::Discarded);
					}
					break;
				}
				game_events->insert(*P, SquadSpawnToken);
				if (g_bDebugEvents)		ProcessGameEvents();
			}
			break;
		case M_EVENT:
			game_events->insert		(*P);
			if (g_bDebugEvents)		ProcessGameEvents();
			break;
		case M_EVENT_PACK:
			{
				NET_Packet	tmpP;
				while (!P->r_eof())
				{
					tmpP.B.count = P->r_u8();
					P->r(&tmpP.B.data, tmpP.B.count);
					tmpP.timeReceive = P->timeReceive;

					game_events->insert		(tmpP);
					if (g_bDebugEvents)		ProcessGameEvents();
				};			
			}break;
		case M_UPDATE:
			{
				game->net_import_update	(*P);
			}break;
		case M_UPDATE_OBJECTS:
			{
				Objects.net_Import		(P);

				if (OnClient()) UpdateDeltaUpd(timeServer());
				IClientStatistic pStat = Level().GetStatistic();
				u32 dTime = 0;
				
				if ((Level().timeServer() + pStat.getPing()) < P->timeReceive)
				{
					dTime = pStat.getPing();
				}
				else
					dTime = Level().timeServer() - P->timeReceive + pStat.getPing();

				u32 NumSteps = physics_world()->CalcNumSteps(dTime);
				SetNumCrSteps(NumSteps);
			}break;
		case M_COMPRESSED_UPDATE_OBJECTS:
			{
				u8 compression_type = P->r_u8();
				ProcessCompressedUpdate(*P, compression_type);
			}break;
		case M_CL_UPDATE:
			{
				if (OnClient())
				{
					break;
				}

				P->r_u16(ID);
				u32 Ping = P->r_u32();
				CObject* finded = Objects.net_Find(ID);
				CGameObject* O = finded != nullptr ? finded->cast_game_object() : nullptr;
				if (O == nullptr)
				{
					break;
				}
				O->net_Import(*P);
		//---------------------------------------------------
				UpdateDeltaUpd(timeServer());
				if (pObjects4CrPr.empty() && pActors4CrPr.empty())
				{
					break;
				}

				if (O->cast_actor() == nullptr)
				{
					break;
				}

				u32 dTime = 0;
				if ((Level().timeServer() + Ping) < P->timeReceive)
				{
					dTime = Ping;
				}
				else					
					dTime = Level().timeServer() - P->timeReceive + Ping;
				u32 NumSteps = physics_world()->CalcNumSteps(dTime);
				SetNumCrSteps(NumSteps);

				O->CrPr_SetActivationStep(u32(physics_world()->StepsNum()) - NumSteps);
				AddActor_To_Actors4CrPr(O);

			}break;
		case M_MOVE_PLAYERS:
			{
				game_events->insert		(*P);
				if (g_bDebugEvents)		ProcessGameEvents();
			}break;
		// [08.11.07] Alexander Maniluk: added new message handler for moving artefacts.
		case M_MOVE_ARTEFACTS:
			{
				u8 Count = P->r_u8();
				for (u8 i = 0; i < Count; ++i)
				{
					u16 ID_ = P->r_u16();
					Fvector NewPos;
					P->r_vec3(NewPos);
					CObject* finded = Objects.net_Find(ID_);
					CArtefact* OArtefact = finded != nullptr ? finded->cast_artefact() : nullptr;
					if (!OArtefact)
					{
						break;
					}

					OArtefact->MoveTo(NewPos);
				};
			}break;
		//------------------------------------------------
		case M_CL_INPUT:
			{
				P->r_u16		(ID);
				CObject*	O	= Objects.net_Find		(ID);
				if (0 == O)		break;
				O->net_ImportInput(*P);
			}break;
		//---------------------------------------------------
		case M_SV_CONFIG_NEW_CLIENT:
			InitializeClientGame	(*P);
			break;
		case M_SV_CONFIG_GAME:
			game->net_import_state(*P);
			break;
		case M_SV_CONFIG_FINISHED:
			{
				game_configured			= true;
				if (IsDemoPlayStarted() && !m_current_spectator)
				{
					SpawnDemoSpectator();
				}
			}break;
		case M_MIGRATE_DEACTIVATE:	// TO:   Changing server, just deactivate
			{
				NODEFAULT;
			}
			break;
		case M_MIGRATE_ACTIVATE:	// TO:   Changing server, full state
			{
				NODEFAULT;
			}
			break;
		case M_CHAT:
			{
				char	buffer[256];
				P->r_stringZ(buffer);
				Msg		("- %s",buffer);
			}
			break;
		case M_GAMEMESSAGE:
			{
				if (!game) break;
				game_events->insert		(*P);
				if (g_bDebugEvents)		ProcessGameEvents();
			}break;
		case M_RELOAD_GAME:
		case M_LOAD_GAME:
		case M_CHANGE_LEVEL:
			{
				if(m_type==M_LOAD_GAME)
				{
					string256						saved_name;
					P->r_stringZ_s					(saved_name);
					if(xr_strlen(saved_name) && ai().get_alife())
					{
						CSavedGameWrapper			wrapper(saved_name);
						if (wrapper.level_id() == ai().level_graph().level_id()) 
						{
							g_pEventManager->Event.Defer	("Game:QuickLoad", size_t(xr_strdup(saved_name)), 0);

							break;
						}
					}
				}
				MakeReconnect();
			}break;
		case M_SAVE_GAME:
			{
				ClientSave			();
			}break;
		case M_GAMESPY_CDKEY_VALIDATION_CHALLENGE:
			{
				OnGameSpyChallenge(P);
			}break;
		case M_AUTH_CHALLENGE:
			{
				ClientSendProfileData		();
				OnBuildVersionChallenge		();
			}break;
		case M_CLIENT_CONNECT_RESULT:
			{
				OnConnectResult(P);
			}break;
		case M_CHAT_MESSAGE:
			{
				if (!game) break;
				Game().OnChatMessage(P);
			}break;
		case M_VOICE_MESSAGE:
		{
			if (!game) break;
			Game().OnVoiceMessage(P);
		}break;

		case M_CLIENT_WARN:
			{
				if (!game) break;
				Game().OnWarnMessage(P);
			}break;
		case M_REMOTE_CONTROL_AUTH:
		case M_REMOTE_CONTROL_CMD:
			{
				Game().OnRadminMessage(m_type, P);
			}break;
		case M_SV_MAP_NAME:
			{
				map_data.ReceiveServerMapSync(*P);
			}break;
		case M_SV_DIGEST:
			{
				SendClientDigestToServer();
			}break;
		case M_CHANGE_LEVEL_GAME:
			{
				Msg("- M_CHANGE_LEVEL_GAME Received");

				if (OnClient())
				{
					MakeReconnect();
				}
				else
				{
					const char* m_SO = m_caServerOptions.c_str();
//					const char* m_CO = m_caClientOptions.c_str();

					m_SO = strchr(m_SO, '/'); if (m_SO) m_SO++;
					m_SO = strchr(m_SO, '/'); 

					shared_str LevelName;
					shared_str LevelVersion;
					shared_str GameType;

					P->r_stringZ(LevelName);
					P->r_stringZ(LevelVersion);
					P->r_stringZ(GameType);

					string4096 NewServerOptions = "";
					xr_sprintf(NewServerOptions, "%s/%s/%s%s",
						LevelName.c_str(),
						GameType.c_str(),
						map_ver_string,
						LevelVersion.c_str()
					);

					if (m_SO)
					{
						string4096 additional_options;
						xr_strcat(NewServerOptions, sizeof(NewServerOptions),
							remove_version_option(m_SO, additional_options, sizeof(additional_options))
						);
					}
					m_caServerOptions = NewServerOptions;
					MakeReconnect();
				};
			}break;
		case M_CHANGE_SELF_NAME:
			{
				net_OnChangeSelfName(P);
			}break;
		case M_BULLET_CHECK_RESPOND:
			{
				if (!game) break;
				if (!IsGameTypeSingle())
					Game().m_WeaponUsageStatistic->On_Check_Respond(P);
			}break;
		case M_STATISTIC_UPDATE:
			{
				Msg("--- CL: On Update Request");
					if (!game) break;
				game_events->insert		(*P);
				if (g_bDebugEvents)		ProcessGameEvents();
			}break;
		case M_STATISTIC_UPDATE_RESPOND: //deprecated, see  xrServer::OnMessage
			{
			}break;
		case M_FILE_TRANSFER:
			{
				game_events->insert		(*P);
				if (g_bDebugEvents)		ProcessGameEvents();
			}break;
		case M_SECURE_KEY_SYNC:
			{
				OnSecureKeySync			(*P);
			}break;
		case M_SECURE_MESSAGE:
			{
				OnSecureMessage			(*P);
			}break;
		case M_SCRIPT_EVENT:
		{
			if (OnClient())
			{
				script_client_events.push_back(NET_Packet());
				NET_Packet* NewPacket = &(script_client_events.back());
				CopyMemory(NewPacket, &(*P), sizeof(NET_Packet));
			}
		}break;
		}

		net_msg_Release();
	}	
	EndProcessQueue();

	if (g_bDebugEvents) ProcessGameSpawns();
}

void CLevel::OnMessage(void* data, u32 size)
{	
	IPureClient::OnMessage(data, size);	
}


void CLevel::OnTrackedSquadSpawnMessage(void* Data, u32 Size, u64 Token)
{
	// The local server uses the same receive queue as ordinary M_SPAWN packets.
	net_Queue.Lock();
	const xr_scope_exit Unlock([this] { net_Queue.Unlock(); });
	auto* Packet = net_Queue.Create();
	Packet->construct(Data, Size);
	Packet->timeReceive = timeServer_Async();
	IncomingSquadSpawnTokens.emplace_back(Packet, Token);
}

NET_Packet* CLevel::GetLastClientScriptEvent()
{
	R_ASSERT2(script_client_events.size() > 0, "empty script client events");
	return &(script_client_events.back());
}

void CLevel::PopLastClientScriptEvent()
{
	script_client_events.pop_back();
}

u32 CLevel::GetSizeClientScriptEvent()
{
	return script_client_events.size();
}