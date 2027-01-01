//---------------------------------------------------------------------------
#ifndef SkeletonMotionsH
#define SkeletonMotionsH

//#include		"skeletoncustom.h"
#include "bone.h"
#include "SkeletonMotionDefs.h"

// refs
class CKinematicsAnimated;
class CBlend;
class IKinematics;

// callback
typedef void	( * PlayCallback)		(CBlend*		P);


//*** Key frame definition ************************************************************************
enum
{
    flTKeyPresent 	= (1<<0),
    flRKeyAbsent 	= (1<<1),
    flTKey16IsBit 	= (1<<2),
	flTKeyFFT_Bit   = (1<<3),
};

#pragma pack(push,2)
struct CKey
{
	Fquaternion	Q;			// rotation
	Fvector		T;			// translation
};

// rotation
template<typename T>
struct CKeyQRBase
{
	T x,y,z,w;
};

template<typename T>
struct CKeyQTBase
{
	T x1, y1, z1;
};

using CKeyQR = CKeyQRBase<s16>;
using CKeyQR32 = CKeyQRBase<float>;

using CKeyQT8 = CKeyQTBase<s8>;
using CKeyQT16 = CKeyQTBase<s16>;
using CKeyQT32 = CKeyQTBase<float>;

#pragma pack(pop)

struct ENGINE_API anim_notify
{
	shared_str ExternalRef = "";
};

struct NotifyTrack {
	xr_map<float, anim_notify> Notifies;
};

using NotifyTracksType = xr_map<shared_str, xr_vector<NotifyTrack>>;

struct editor_notify_data {
	NotifyTracksType NotifyTracks;
	xr_unique_ptr<xr_tuple<shared_str, float, int>> NotifyToRemove;
};

//*** Motion Data *********************************************************************************
template <typename T>
class CMotionKeys
{
	const T* Keys = nullptr;

public:
	void Set(const void* Source) { Keys = static_cast<const T*>(Source); }
	const T& operator[](size_t Index) const { return Keys[Index]; }
	bool operator!() const { return Keys == nullptr; }

	void Rebase(const u8* OldBase, size_t Length, const u8* NewBase)
	{
		const u8* Current = reinterpret_cast<const u8*>(Keys);
		if (Current != nullptr && Current >= OldBase && Current < OldBase + Length)
		{
			Keys = reinterpret_cast<const T*>(NewBase + (Current - OldBase));
		}
	}
};

class 	ENGINE_API	CMotion
{
	struct
	{
    	u32				_flags	: 8;
		u32				_count 	: 24;
    };
public:
	CMotionKeys<CKeyQR>		_keysR;
	CMotionKeys<CKeyQR32>	_keysR32;
	CMotionKeys<CKeyQT8>	_keysT8;
	CMotionKeys<CKeyQT16>	_keysT16;
	CMotionKeys<CKeyQT32>	_keysT32;

	Fvector				_initT;
    Fvector				_sizeT;
	
public:    
    void				set_flags			(u8 val)			{_flags=val;}
    void				set_flag			(u8 mask, u8 val)	{if (val)_flags|=mask; else _flags&=~mask;}
    bool				test_flag			(u8 mask) const		{return bool(_flags&mask);}

    void				set_count			(u32 cnt){VERIFY(cnt); _count=cnt;}
    ICF u32					get_count			() const {return (u32(_count)&0x00FFFFFF);}

	float				GetLength			(){ return float(_count)*SAMPLE_SPF; }

	void				RebaseKeys			(const u8* OldBase, size_t Length, const u8* NewBase)
	{
		_keysR.Rebase(OldBase, Length, NewBase);
		_keysR32.Rebase(OldBase, Length, NewBase);
		_keysT8.Rebase(OldBase, Length, NewBase);
		_keysT16.Rebase(OldBase, Length, NewBase);
		_keysT32.Rebase(OldBase, Length, NewBase);
	}

	u32					mem_usage			(){ return sizeof(*this); }
};

class ENGINE_API motion_marks
{
public:
	typedef					std::pair<  float, float > 				interval;
public:
	typedef xr_vector< interval >									STORAGE;
	typedef STORAGE::iterator										ITERATOR;
	typedef STORAGE::const_iterator									C_ITERATOR;

	STORAGE			intervals;	
public:
	shared_str		name;
	void			Load				(IReader*);
	void			Save				(IWriter*);

	bool			is_empty			() const { return intervals.empty(); }
	const interval*	pick_mark			(float const &t) const;
	bool			is_mark_between		(float const &t0, float const &t1) const;
	float			time_to_next_mark	(float time) const;
};


const float	fQuantizerRangeExt	= 1.5f;
class 	ENGINE_API	CMotionDef
{
public:
    u16						bone_or_part;
	u16						motion;
	u16						speed;				// quantized: 0..10
	u16						power;				// quantized: 0..10
	u16						accrue;				// quantized: 0..10
	u16						falloff;			// quantized: 0..10
    u16						flags;
	xr_vector<motion_marks>	marks;

	IC float				Dequantize			(u16 V)	const	{	return  float(V)/655.35f; }
	IC u16					Quantize			(float V) const		{	s32		t = iFloor(V*655.35f); clamp(t,0,65535); return u16(t); }

	void					Load				(IReader* MP, u32 fl, u16 vers);
	u32						mem_usage			(){ return sizeof(*this);}

    ICF float				Accrue				(){return fQuantizerRangeExt*Dequantize(accrue);}
    ICF float				Falloff				(){return fQuantizerRangeExt*Dequantize(falloff);}
    ICF float				Speed				(){return Dequantize(speed);}
    ICF float				Power				(){return Dequantize(power);}
    bool					StopAtEnd			();
};

struct accel_str_pred
{
	IC bool operator()(const shared_str& x, const shared_str& y) const	{	return xr_strcmp(x,y)<0;	}
};

using accel_map = xr_map<shared_str, u16, accel_str_pred>;

using MotionDefVec = xr_vector<CMotionDef>; 
using MotionDefVecIt = MotionDefVec::iterator;

using MotionVec = xr_vector<CMotion>;
using MotionVecIt = MotionVec::iterator;

using BoneMotionsVec = xr_vector<MotionVec*>;
using BoneMotionsVecIt = BoneMotionsVec::iterator;

using BoneMotionMap = xr_map<shared_str, MotionVec>;
using BoneMotionMapIt = BoneMotionMap::iterator;

struct anim_notify_prefetched
{
	xr_hash_map<float, xr_vector<anim_notify*>> data;
	xr_vector<float> order;
};

using NotifyVec = xr_vector<xr_hash_map<u16, anim_notify_prefetched>>;

// partition
class ENGINE_API CPartDef final
{
public:
	shared_str Name;
	U32Vec bones = {};

	CPartDef() = default;
	~CPartDef() = default;

	u32	mem_usage() { return sizeof(*this) + (u32)bones.size() * sizeof(u32) + sizeof(Name); }
};

class ENGINE_API CPartition final
{
	CPartDef P[MAX_PARTS];
public:
	IC CPartDef& operator[] (u16 id) { return P[id]; }
	IC const CPartDef& part(u16 id)	const { return P[id]; }
	u16	part_id(const shared_str& name) const;
	u32	mem_usage() { return P[0].mem_usage() * MAX_PARTS; }
	void load(IKinematics* V, const char* model_name);
	u8 count() const { u8 ret = 0; for (u8 i = 0; i < MAX_PARTS; ++i) if (P[i].Name.size())ret++; return ret; };

	CPartition() = default;
	~CPartition() = default;
};

// shared motions
struct 	ENGINE_API	motions_value
{
	accel_map			m_motion_map;		// motion associations
	accel_map			m_cycle;			// motion data itself	(shared)
	accel_map			m_fx;				// motion data itself	(shared)
	CPartition			m_partition;		// partition
	xr_atomic_u32		m_dwReference;
	BoneMotionMap		m_motions;
    MotionDefVec		m_mdefs;
	NotifyVec			m_notifies;

	shared_str			m_id;

	IReader*			SourceFile = nullptr;
	IReader*			KeysChunk = nullptr;
	void*				KeysCopy = nullptr;

						motions_value		();
#if defined(IXRAY_UNIT_TEST)
	static xr_atomic_u32 LiveInstancesForTest;
#endif
						~motions_value		();
						motions_value		(const motions_value&) = delete;
	motions_value&		operator=			(const motions_value&) = delete;

	bool				load				(const char* N, IReader *data, vecBones* bones);
	MotionVec*			bone_motions		(shared_str bone_name);
	bool				DetachSource		();

	u32					mem_usage			(){
		u32 sz			=	sizeof(*this)+(u32)m_motion_map.size()*6+m_partition.mem_usage();
		if (KeysChunk)
			sz			+=	u32(KeysChunk->length());
        for (MotionDefVecIt it=m_mdefs.begin(); it!=m_mdefs.end(); it++)
			sz			+=	it->mem_usage();
		for (BoneMotionMapIt bm_it=m_motions.begin(); bm_it!=m_motions.end(); bm_it++)
			for (MotionVecIt m_it=bm_it->second.begin(); m_it!=bm_it->second.end(); m_it++)
				sz		+=	m_it->mem_usage();
		return sz;
	}
};

class 	ENGINE_API	motions_container
{
	struct SharedEntry
	{
		xr_shared_ptr<motions_value> Value;
		xr_atomic_bool		IsReady = false;
		xrCriticalSection	LoadGuard;
	};

	using SharedMotionsMap = xr_map<shared_str, SharedEntry*>;
	using SharedMotionsMapIt = SharedMotionsMap::iterator;

	SharedMotionsMap	container;
	xrSRWLock			ContainerGuard;

	xr_shared_ptr<motions_value> Dock				(shared_str Key, vecBones* Bones, IReader* Data, const char* FileName);
public:
						motions_container	();
						~motions_container	();
	bool				has					(shared_str key);
	xr_shared_ptr<motions_value> dock				(shared_str key, IReader *data, vecBones* bones);
	xr_shared_ptr<motions_value> dock_file			(shared_str key, const char* FileName, vecBones* bones);
	void				dump				();
	void				clean				(bool force_destroy);
};

 extern	ENGINE_API	motions_container*	g_pMotionsContainer;

class 	ENGINE_API	shared_motions
{
private:
	motions_value*		p_;
	xr_shared_ptr<motions_value> Owner;
protected:
	// ref-counting
	void				destroy			()							{	if (0==p_) return;	if (0==--p_->m_dwReference)	{ p_=0; Owner.reset(); }	}
public:
	bool				create			(shared_str key, IReader *data, vecBones* bones, motions_container* Container = nullptr);
	bool				create_from_file(shared_str key, const char* FileName, vecBones* bones, motions_container* Container = nullptr);
	bool				create			(shared_motions const &rhs);
public:
	// construction
						shared_motions	()							{	p_ = 0;											}
						shared_motions	(shared_motions const &rhs)	{	p_ = 0;	create(rhs);							}
						~shared_motions	()							{	destroy();										}

	// assignment & accessors
	shared_motions&		operator=		(shared_motions const &rhs)	{	create(rhs);return *this;	}
	bool				operator==		(shared_motions const &rhs)	const {return (p_ == rhs.p_);}

	// misc func
	MotionVec*			bone_motions	(shared_str bone_name)		{	if (p_ == nullptr) return nullptr; return p_->bone_motions(bone_name);	}
	accel_map*			motion_map		()							{	if (p_ == nullptr) return nullptr; return &p_->m_motion_map;			}
	accel_map*			cycle			()							{	if (p_ == nullptr) return nullptr; return &p_->m_cycle;				}
	accel_map*			fx				()							{	if (p_ == nullptr) return nullptr; return &p_->m_fx;					}
	CPartition*			partition		()							{	if (p_ == nullptr) return nullptr; return &p_->m_partition;			}
    MotionDefVec*		motion_defs		() const							{	if (p_ == nullptr) return nullptr; return &p_->m_mdefs;				}
    CMotionDef*			motion_def		(u16 idx) const					{	if (p_ == nullptr || idx >= p_->m_mdefs.size()) return nullptr; return &p_->m_mdefs[idx];			}
	const anim_notify_prefetched* motion_notify(u16 idx, u16 bone) const
	{
		VERIFY(p_);
		if (p_->m_notifies.empty())
			return nullptr;
		const auto& Notifies = p_->m_notifies[idx];
		auto It = Notifies.find(bone);
		return It != Notifies.end() ? &It->second : nullptr;
	}

	const shared_str	&id				() const					{	VERIFY(p_); return p_->m_id;					}
	bool				DetachSource	()							{	return p_ != nullptr && p_->DetachSource();	}

};
//---------------------------------------------------------------------------
#endif
