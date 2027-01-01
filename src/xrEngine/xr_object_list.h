#ifndef __XR_OBJECT_LIST_H__
#define __XR_OBJECT_LIST_H__
#include "alife_space.h"

// refs
class	ENGINE_API	CObject;
class	ENGINE_API	IGame_Level;
class	NET_Packet	;

class	ENGINE_API 				CObjectList
{
private:
	// data
//.	xr_map<u32,CObject*>		map_NETID;

	xr_vector<CObject*> map_NETID;


private:
	typedef xr_vector<CObject*>	Objects;

private:
	Objects destroy_queue;
	Objects objects_active;
	Objects objects_sleeping;
	Objects objects_iteration;
	Objects	 m_crows[2];
	std::thread::id m_owner_thread_id;

public:
	typedef xr_delegate<void(CObject*)>	RELCASE_CALLBACK;
	struct SRelcasePair{
		int*					m_ID;
		RELCASE_CALLBACK		m_Callback;
								SRelcasePair		(int* id, RELCASE_CALLBACK cb):m_ID(id),m_Callback(cb){}
						bool	operator==			(RELCASE_CALLBACK cb) {return m_Callback == cb;}
	};
	typedef xr_vector<SRelcasePair>					RELCASE_CALLBACK_VEC;
	RELCASE_CALLBACK_VEC							m_relcase_callbacks;

	void						relcase_register	(RELCASE_CALLBACK,int*);
	void						relcase_unregister	(int*);

public:
	IGame_Level* OwnerLevel = nullptr;

	// methods
								CObjectList			(IGame_Level* owner = nullptr);
								~CObjectList		( );

	CObject*					FindObjectByName	( shared_str	name	);
	CObject*					FindObjectByName	( const char*		name	);
	CObject*					FindObjectByCLS_ID	( CLASS_ID		cls		);

	void						Load				( );
	void						Unload				( );

	CObject*					Create				( const char*		name	);
	bool						RegisterExternal	( CObject& object );
	void						Destroy				( CObject*		O		);

	void						SingleUpdate		( CObject*		O		);
	void						Update				( bool bForce, bool DestroyOnly = false );

	void						net_Register		( CObject*		O		);
	void						net_Unregister		( CObject*		O		);

	u32							net_Export			( NET_Packet*	P,		u32 _start, u32 _count	);	// return next start
	void						net_Import			( NET_Packet*	P		);

	ICF CObject*				net_Find			( ALife::_OBJECT_ID ID) const
	{
		if ( ID == ALife::INVALID_OBJECT_ID )
			return				( nullptr );

		if (ID >= map_NETID.size())
		{
			// Don't have this ID registered yet
			return				( nullptr );
		}
		IVERIFY(ID < map_NETID.size());
		return					( map_NETID[ID] );
	}

			void				o_crow				(CObject*	O);
	void						o_remove			( Objects&	v,  CObject*	O);
	void						o_activate			( CObject*		O		);
	void						o_sleep				( CObject*		O		);
	IC u32						o_count				()	{ return u32(objects_active.size()+objects_sleeping.size()); };
	IC CObject*					o_get_by_iterator	(u32 _it)	{
		if (_it<objects_active.size())	return objects_active	[_it];
		else							return objects_sleeping	[_it-objects_active.size()];
	}
	bool						dump_all_objects	();

public:
			void				register_object_to_destroy	(CObject *object_to_destroy);
#ifdef DEBUG
			bool				registered_object_to_destroy(const CObject *object_to_destroy) const;
#endif // #ifdef DEBUG

private:
	IC		Objects&			get_crows			()
	{
		if (std::this_thread::get_id() == m_owner_thread_id)
			return				(m_crows[0]);

		return					(m_crows[1]);
	}

	static	void				clear_crow_vec		(Objects& o);
	static	void				dump_list			(Objects& v, const char* reason);
};

#endif //__XR_OBJECT_LIST_H__
