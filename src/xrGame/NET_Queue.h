#pragma once

#include "xrMessages.h"

extern bool		g_bCheckTime;
extern int		g_dwEventDelay;

class	NET_Event
{
public:
	u16					ID;
	u32					timestamp;
	u16					type;
	u16					destination;
	xr_vector<u8>		data;
	u64 SquadSpawnToken = 0;
public:
	void				import		(NET_Packet& P)
	{
		data.clear		();
		P.r_begin		(ID			);	//VERIFY(M_EVENT==ID);
		switch (ID)
		{
		case M_SPAWN:
			{
				P.read_start();
//				timestamp = P->
			}break;
		case M_EVENT:
			{
				P.r_u32			(timestamp	);
				timestamp += u32(g_dwEventDelay);				
				P.r_u16			(type		);
				P.r_u16			(destination);
			}break;
		case M_MOVE_PLAYERS:
		case M_STATISTIC_UPDATE:
		case M_FILE_TRANSFER:
		case M_GAMEMESSAGE:
			{
			}break;
		default:
			{
				VERIFY(0);
			}break;
		}		

		u32 size		= P.r_elapsed();
		if (size)	
		{
			data.resize		(size);
			P.r				(&*data.begin(),size);
		}
	}
	void				_export		(NET_Packet& P)
	{
		u16	ID_			=	M_EVENT;
		P.w_begin		(ID_			);
		P.w_u32			(timestamp	);
		P.w_u16			(type		);
		P.w_u16			(destination);
		if (data.size())	P.w(&*data.begin(),(u32)data.size());
	}
	void				implication	(NET_Packet& P) const
	{
		CopyMemory	(P.B.data,&*data.begin(),(u32)data.size());
		P.B.count		= (u32)data.size();
		P.r_pos			= 0;
	}
};

IC bool operator < (const NET_Event& A, const NET_Event& B)	{ return A.timestamp<B.timestamp; }



class	NET_Queue_Event
{
public:
//	xr_multiset<NET_Event>	queue;	
	xr_deque<NET_Event>	queue;
public:
	IC void				insert		(NET_Packet& P, u64 SquadSpawnToken = 0)
	{
		NET_Event		E;
		E.import		(P);
		E.SquadSpawnToken = SquadSpawnToken;
//		queue.insert	(E);
		queue.push_back	(E);
		/*
		//-------------------------------------------
#ifdef DEBUG
		shared_str EventName;
		string16 tmp;
		
		switch (E.type)
		{
		case 1: EventName = "GE_OWNERSHIP_TAKE [1]"; break;
		case 2: EventName = "GE_OWNERSHIP_REJECT [2]"; break;
		case 5: EventName = "GE_DIE [5]"; break;
		case 7: EventName = "GE_DESTROY [7]"; break;
		default: EventName = _itoa(E.type, tmp, 10); break;
		}

		Msg("Event %s to %d - at %d", *EventName, E.destination, E.timestamp);		
#endif
		//-------------------------------------------
		//*/
	}
	IC bool				available	(u32 T)
	{
//		if (queue.empty()/* || (T<queue.begin()->timestamp)*/)	return false;
//		else												return true;
		if (queue.empty()) return false;
		/**
		else 
		{
			if (!g_bCheckTime) return true;
#ifdef _DEBUG
			if (T<queue.begin()->timestamp) return false;
#endif
			return true;
		}
		/**/
		return			true;
	}
	IC void				get			(u16& ID, u16& dest, u16& type, NET_Packet& P, u64& SquadSpawnToken)
	{
		const NET_Event& E	= *queue.begin();
		ID					= E.ID;
		dest				= E.destination;
		type				= E.type;
		E.implication		(P);
		SquadSpawnToken = E.SquadSpawnToken;
//		queue.erase			(queue.begin());
		queue.pop_front();
	}
};
