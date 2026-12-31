//---------------------------------------------------------------------------
#include "stdafx.h"


#include 	"SkeletonMotions.h"
#include	"Fmesh.h"
#include	"motion.h"
#include	"../Include/xrRender/Kinematics.h"

motions_container* g_pMotionsContainer = 0;

u16 CPartition::part_id(const shared_str& name) const
{
	for (u16 i = 0; i < MAX_PARTS; ++i)
	{
		const CPartDef& pd = part(i);
		if (pd.Name == name)
			return i;
	}
	Msg("!there is no part named [%s]", name.c_str());
	return u16(-1);
}

void CPartition::load(IKinematics* V, const char* model_name)
{
	PROF_EVENT(__FUNCTION__);
	string_path fn = {}, fn_full = {};
	xr_strcpy(fn, sizeof(fn), model_name);
	if (strext(fn))
	{
		*strext(fn) = 0;
	}

	xr_strcat(fn, sizeof(fn), ".ltx");

	FS.update_path(fn_full, _game_meshes_, fn);

	CInifile ini(fn_full, true, true, false);

	if (ini.sections().empty())
	{
		return;
	}

	static const shared_str part_name = "partition_name";
	for (u32 i = 0; i < MAX_PARTS; ++i)
	{
		string64 buff = {};
		xr_sprintf(buff, sizeof(buff), "part_%d", i);

		P[i].bones.resize(0);

		if (!ini.section_exist(buff))
		{
			continue;
		}

		CInifile::Sect S = ini.r_section(buff);

		for (const auto& line : S.Data)
		{
			if (line.first == part_name)
			{
				P[i].Name = line.second;
			}
			else
			{
				u32 bid = V->LL_BoneID(line.first.c_str());
				P[i].bones.push_back(bid);
			}
		}
	}
}

u16 find_bone_id(vecBones* bones, shared_str nm)
{
	for (u16 i = 0; i < (u16)bones->size(); i++)
		if (bones->at(i)->name == nm) return i;
	return BI_NONE;
}

//-----------------------------------------------------------------------
bool motions_value::load(const char* N, IReader* data, vecBones* bones)
{
	PROF_EVENT(__FUNCTION__);
	m_id = N;

	bool bRes = true;
	// Load definitions
	U16Vec rm_bones;
	IReader* MP = data->open_chunk(OGF_S_SMPARAMS);

	if (MP)
	{
		u16 vers = MP->r_u16();
		u16 part_bone_cnt = 0;
		string128 buf;
		R_ASSERT3(vers<=xrOGF_SMParamsVersion, "Invalid OGF/OMF version:", N);

		xr_vector<bool> BoneHasTrack(bones->size(), false);

		// partitions
		u16 part_count;
		part_count = MP->r_u16();

		for (u16 part_i = 0; part_i < part_count; part_i++)
		{
			CPartDef& PART = m_partition[part_i];
			MP->r_stringZ(buf, sizeof(buf));
			PART.Name = _strlwr(buf);
			const u16 PartTrackCount = MP->r_u16();
			PART.bones.clear();
			PART.bones.reserve(PartTrackCount);

			for (u16 TrackIndex = 0; TrackIndex < PartTrackCount; TrackIndex++)
			{
				MP->r_stringZ(buf, sizeof(buf));
				u16 m_idx = u16(MP->r_u32());
				const u16 BoneID = find_bone_id(bones, buf);
				if (BoneID == BI_NONE)
				{
					if (Device.IsEditorMode())
					{
						bRes = false;
						Msg("!Can't find bone: '%s'", buf);
					}
					else
					{
						Msg("! Motions '%s': bone '%s' is missing in the model, its track is skipped", N, buf);
					}
				}

				if (rm_bones.size() <= m_idx)
				{
					rm_bones.resize(m_idx + 1, BI_NONE);
				}

				rm_bones[m_idx] = BoneID;
				if (BoneID != BI_NONE)
				{
					PART.bones.push_back(BoneID);
					BoneHasTrack[BoneID] = true;
				}
			}
			part_bone_cnt = u16(part_bone_cnt + PartTrackCount);
		}

		if (rm_bones.size() != part_bone_cnt)
		{
			if (Device.IsEditorMode())
			{
				bRes = false;
				Msg("!Can't load: '%s' invalid bones count", N);
			}
			else
			{
				Debug.fatal(DEBUG_INFO, "Invalid bone track indices in motions '%s' [Tracks: '%d' <-> Indices: '%d']", N, part_bone_cnt, (u32)rm_bones.size());
			}
		}

		if (part_bone_cnt != (u16)bones->size())
		{
			if (Device.IsEditorMode())
			{
				bRes = false;
				Msg("!Different bone count[%s] [Object: '%d' <-> Motions: '%d']", N, bones->size(), part_bone_cnt);
			}
			else
			{
				Msg("! Different bone count [%s] [Object: '%d' <-> Motions: '%d']", N, (u32)bones->size(), part_bone_cnt);
			}
		}

		if (!Device.IsEditorMode())
		{
			for (u16 BoneID = 0; BoneID < (u16)bones->size(); BoneID++)
			{
				if (!BoneHasTrack[BoneID])
				{
					Msg("! Motions '%s': model bone '%s' has no track, it keeps its bind pose", N, bones->at(BoneID)->name.c_str());
				}
			}
		}

		if (bRes)
		{
			// motion defs (cycle&fx)
			u16 mot_count = MP->r_u16();
			m_mdefs.resize(mot_count);

			for (u16 mot_i = 0; mot_i < mot_count; mot_i++)
			{
				MP->r_stringZ(buf, sizeof(buf));
				shared_str nm = _strlwr(buf);
				u32 dwFlags = MP->r_u32();
				CMotionDef& D = m_mdefs[mot_i];
				D.Load(MP, dwFlags, vers);
				//.             m_mdefs.push_back	(D);

				if (dwFlags & esmFX)
					m_fx.try_emplace(nm, mot_i);
				else
					m_cycle.try_emplace(nm, mot_i);

				m_motion_map.try_emplace(nm, mot_i);
			}
		}
		MP->close();
	}
	else
	{
		Debug.fatal(DEBUG_INFO, "Old skinned model version unsupported! (%s)", N);
	}
	if (!bRes) return false;

	// Load animation
	IReader* MS = data->open_chunk(OGF_S_MOTIONS);
	if (!MS) return false;

	VERIFY(KeysChunk == nullptr);
	if (SourceFile == nullptr)
	{
		const size_t Length = size_t(MS->length());
		KeysCopy = xr_malloc(Length);
		memcpy(KeysCopy, MS->pointer(), Length);
		MS->close();
		MS = new IReader(KeysCopy, Length);
	}
	KeysChunk = MS;

	u32 dwCNT = 0;
	MS->r_chunk_safe(0, &dwCNT, sizeof(dwCNT));
	VERIFY(dwCNT<0x3FFF); // MotionID 2 bit - slot, 14 bit - motion index

	// set per bone motion size
	for (u32 i = 0; i < bones->size(); i++)
		m_motions[bones->at(i)->name].resize(dwCNT);

	// load motions
	for (u16 m_idx = 0; m_idx < (u16)dwCNT; m_idx++)
	{
		string128 mname;
		R_ASSERT(MS->find_chunk(m_idx+1));
		MS->r_stringZ(mname, sizeof(mname));
#ifdef _DEBUG
		// sanity check
		xr_strlwr			(mname);
        accel_map::iterator I= m_motion_map.find(mname); 
        VERIFY3				(I!=m_motion_map.end(),"Can't find motion:",mname);
        VERIFY3				(I->second==m_idx,"Invalid motion index:",mname);
#endif
		u32 dwLen = MS->r_u32();
		for (u32 i = 0; i < rm_bones.size(); i++)
		{
			u16 bone_id = rm_bones[i];
			CMotion SkippedMotion{};
			CMotion& M = bone_id == BI_NONE ? SkippedMotion : m_motions[bones->at(bone_id)->name][m_idx];
			M.set_count(dwLen);
			M.set_flags(MS->r_u8());

			if (M.test_flag(flTKeyFFT_Bit))
			{
				if (M.test_flag(flRKeyAbsent))
				{
					M._keysR32.Set(MS->pointer());
					MS->advance(1 * sizeof(CKeyQR32));
				}
				else
				{
					MS->advance(sizeof(u32));
					M._keysR32.Set(MS->pointer());
					MS->advance(dwLen * sizeof(CKeyQR32));
				}

				if (M.test_flag(flTKeyPresent))
				{
					MS->advance(sizeof(u32));
					M._keysT32.Set(MS->pointer());
					MS->advance(dwLen * sizeof(CKeyQT32));
				}
				else
				{
					MS->r_fvector3(M._initT);
				}
			}
			else
			{
				if (M.test_flag(flRKeyAbsent))
				{
					M._keysR.Set(MS->pointer());
					MS->advance(1 * sizeof(CKeyQR));
				}
				else
				{
					MS->advance(sizeof(u32));
					M._keysR.Set(MS->pointer());
					MS->advance(dwLen * sizeof(CKeyQR));
				}

				if (M.test_flag(flTKeyPresent))
				{
					MS->advance(sizeof(u32));
					if (M.test_flag(flTKey16IsBit))
					{
						M._keysT16.Set(MS->pointer());
						MS->advance(dwLen * sizeof(CKeyQT16));
					}
					else
					{
						M._keysT8.Set(MS->pointer());
						MS->advance(dwLen * sizeof(CKeyQT8));
					};

					MS->r_fvector3(M._sizeT);
					MS->r_fvector3(M._initT);
				}
				else
				{
					MS->r_fvector3(M._initT);
				}
			}
		}
		
		IReader* notify_data = MS->open_chunk(dwCNT+2+m_idx);
		if (notify_data)
		{
			m_notifies.resize(dwCNT);
			auto bones_size = notify_data->r_u32();
			for (u32 i = 0; i < bones_size; ++i)
			{
				u16 Key = notify_data->r_u16(); // bone id
				m_notifies[m_idx][Key] = {};
				auto& bones_notifies = m_notifies[m_idx][Key];
				u32 amount = notify_data->r_u32();
				for (u32 j = 0; j < amount; j++)
				{
					auto time = notify_data->r_float();
					bones_notifies.data[time] = {};
					auto notifies_at_time = notify_data->r_u32();
					for (u32 k = 0; k < notifies_at_time; k++)
					{
						bones_notifies.data[time].push_back(new anim_notify());
						notify_data->r_stringZ(bones_notifies.data[time].back()->ExternalRef);
					}
					bones_notifies.order.push_back(time);
				}
				std::ranges::sort(bones_notifies.order);
			}
			notify_data->close();
		}
	}
	//	Msg("Motions %d/%d %4d/%4d/%d, %s",p_cnt,m_cnt, m_load,m_total,m_r,N);

	return bRes;
}

#if defined(IXRAY_UNIT_TEST)
xr_atomic_u32 motions_value::LiveInstancesForTest = 0;
#endif

motions_value::motions_value()
{
#if defined(IXRAY_UNIT_TEST)
	LiveInstancesForTest.fetch_add(1, std::memory_order_relaxed);
#endif
}

motions_value::~motions_value()
{
#if defined(IXRAY_UNIT_TEST)
	LiveInstancesForTest.fetch_sub(1, std::memory_order_relaxed);
#endif
	if (KeysChunk != nullptr)
		KeysChunk->close();
	xr_free(KeysCopy);
	if (SourceFile != nullptr)
		FS.r_close(SourceFile);
}

bool motions_value::DetachSource()
{
	if (SourceFile == nullptr || KeysChunk == nullptr)
	{
		return true;
	}

	const size_t Length = size_t(KeysChunk->length());
	const u8* OldBase = static_cast<const u8*>(KeysChunk->pointer()) - KeysChunk->tell();
	u8* Copy = static_cast<u8*>(xr_malloc(Length));
	if (Copy == nullptr)
	{
		return false;
	}

	memcpy(Copy, OldBase, Length);
	for (auto& [Bone, Motions] : m_motions)
	{
		for (CMotion& Motion : Motions)
		{
			Motion.RebaseKeys(OldBase, Length, Copy);
		}
	}

	KeysChunk->close();
	KeysChunk = new IReader(Copy, Length);
	KeysCopy = Copy;
	FS.r_close(SourceFile);
	return true;
}

MotionVec* motions_value::bone_motions(shared_str bone_name)
{
	BoneMotionMapIt I = m_motions.find(bone_name);
	//	VERIFY			(I != m_motions.end());
	if (I == m_motions.end())
		return (0);

	return (&(*I).second);
}

//-----------------------------------
motions_container::motions_container() = default;

//extern shared_str s_bones_array_const;
motions_container::~motions_container()
{
	//	clean	(false);
	//	clean	(true);
	//	dump	();
	VERIFY(container.empty());
	//	Igor:
	//s_bones_array_const = 0;
}

bool motions_container::has(shared_str key)
{
	xrSRWLockGuard Guard(ContainerGuard, true);
	SharedMotionsMapIt I = container.find(key);
	return I != container.end() && I->second->IsReady.load(std::memory_order_acquire) && I->second->Value;
}

xr_shared_ptr<motions_value> motions_container::dock(shared_str key, IReader* data, vecBones* bones)
{
	VERIFY(data);
	return Dock(key, bones, data, nullptr);
}

xr_shared_ptr<motions_value> motions_container::dock_file(shared_str key, const char* FileName, vecBones* bones)
{
	return Dock(key, bones, nullptr, FileName);
}

xr_shared_ptr<motions_value> motions_container::Dock(shared_str Key, vecBones* Bones, IReader* Data, const char* FileName)
{
	PROF_EVENT("motions_container::dock");
	{
		xrSRWLockGuard Guard(ContainerGuard, true);
		SharedMotionsMapIt I = container.find(Key);
		if (I != container.end() && I->second->IsReady.load(std::memory_order_acquire))
		{
			return I->second->Value;
		}
	}

	SharedEntry* Entry = nullptr;
	bool IsOwner = false;
	{
		xrSRWLockGuard Guard(ContainerGuard);
		SharedEntry*& Slot = container[Key];
		if (Slot == nullptr)
		{
			Slot = new SharedEntry();
			Slot->LoadGuard.Enter();
			IsOwner = true;
		}
		Entry = Slot;
		if (!IsOwner)
		{
			if (!Entry->IsReady.load(std::memory_order_acquire))
			{
				xrCriticalSectionGuard Wait(Entry->LoadGuard);
			}
			return Entry->Value;
		}
	}

	IReader* Reader = Data;
	if (Reader == nullptr && FileName != nullptr)
		Reader = FS.r_open(FileName);

	const bool KeepFile = Reader != Data && !Device.IsEditorMode();
	xr_shared_ptr<motions_value> Result;
	if (Reader != nullptr)
	{
		Result = xr_make_shared<motions_value>();
		Result->m_dwReference = 0;
		if (KeepFile)
			Result->SourceFile = Reader;
		if (!Result->load(Key.c_str(), Reader, Bones))
			Result.reset();
	}

	if (Reader != Data && !KeepFile)
		FS.r_close(Reader);

	Entry->Value = Result;
	Entry->IsReady.store(true, std::memory_order_release);
	Entry->LoadGuard.Leave();
	return Result;
}

void motions_container::clean(bool force_destroy)
{
	xrSRWLockGuard Guard(ContainerGuard);
	for (SharedMotionsMapIt it = container.begin(); it != container.end();)
	{
		SharedEntry* Entry = it->second;
		if (!Entry->IsReady.load(std::memory_order_acquire))
		{
			if (!force_destroy)
			{
				++it;
				continue;
			}
			xrCriticalSectionGuard Wait(Entry->LoadGuard);
		}

		if (force_destroy || Entry->Value == nullptr || 0 == Entry->Value->m_dwReference)
		{
			Entry->Value.reset();
			xr_delete(Entry);
			it = container.erase(it);
		}
		else
		{
			++it;
		}
	}
}

void motions_container::dump()
{
	xrSRWLockGuard Guard(ContainerGuard, true);
	Log("--- motion container --- begin:");
	u32 sz = sizeof(*this);
	u32 k = 0;
	for (const auto& [Key, Entry] : container)
	{
		if (!Entry->IsReady.load(std::memory_order_acquire) || Entry->Value == nullptr)
			continue;

		sz += Entry->Value->mem_usage();
		Msg("#%3d: [%3d/%5d Kb] - %s", k++, Entry->Value->m_dwReference.load(), Entry->Value->mem_usage() / 1024, Key.c_str());
	}
	Msg("--- items: %zu, mem usage: %d Kb ", container.size(), sz / 1024);
	Log("--- motion container --- end.");
}

//////////////////////////////////////////////////////////////////////////
// High level control
void CMotionDef::Load(IReader* MP, u32 fl, u16 version)
{
	// params
	bone_or_part = MP->r_u16(); // bCycle?part_id:bone_id;
	motion = MP->r_u16(); // motion_id
	speed = Quantize(MP->r_float());
	power = Quantize(MP->r_float());
	accrue = Quantize(MP->r_float());
	falloff = Quantize(MP->r_float());
	flags = (u16)fl;
	if (!(flags & esmFX) && (falloff >= accrue)) falloff = u16(accrue - 1);

	if (version >= 4)
	{
		u32 cnt = MP->r_u32();
		if (cnt > 0)
		{
			marks.resize(cnt);

			for (u32 i = 0; i < cnt; ++i)
				marks[i].Load(MP);
		}
	}
}

bool CMotionDef::StopAtEnd()
{
	return !!(flags & esmStopAtEnd);
}

bool shared_motions::create(shared_str key, IReader* data, vecBones* bones, motions_container* Container)
{
	motions_container* Target = Container != nullptr ? Container : g_pMotionsContainer;
	if (Target == nullptr)
	{
		destroy();
		Owner.reset();
		p_ = nullptr;
		return false;
	}
	xr_shared_ptr<motions_value> Next = Target->dock(key, data, bones);
	if (Next != nullptr)
		Next->m_dwReference++;
	destroy();
	Owner = std::move(Next);
	p_ = Owner.get();
	return p_ != nullptr;
}

bool shared_motions::create_from_file(shared_str key, const char* FileName, vecBones* bones, motions_container* Container)
{
	motions_container* Target = Container != nullptr ? Container : g_pMotionsContainer;
	if (Target == nullptr)
	{
		destroy();
		Owner.reset();
		p_ = nullptr;
		return false;
	}
	xr_shared_ptr<motions_value> Next = Target->dock_file(key, FileName, bones);
	if (Next != nullptr)
		Next->m_dwReference++;
	destroy();
	Owner = std::move(Next);
	p_ = Owner.get();
	return p_ != nullptr;
}

bool shared_motions::create(shared_motions const& rhs)
{
	xr_shared_ptr<motions_value> Next = rhs.Owner;
	motions_value* Value = rhs.p_;
	if (Value != nullptr)
		Value->m_dwReference++;
	destroy();
	Owner = std::move(Next);
	p_ = Value;
	return p_ != nullptr;
}

const motion_marks::interval* motion_marks::pick_mark(const float& t) const
{
	C_ITERATOR it = intervals.begin();
	C_ITERATOR it_e = intervals.end();

	for (; it != it_e; ++it)
	{
		const interval& I = (*it);
		if (I.first <= t && I.second >= t)
			return &I;

		if (I.first > t)
			break;
	}
	return nullptr;
}

bool motion_marks::is_mark_between(float const& t0, float const& t1) const
{
	VERIFY(t0 <= t1);

	C_ITERATOR i = intervals.begin();
	C_ITERATOR e = intervals.end();
	for (; i != e; ++i)
	{
		VERIFY((*i).first <= (*i).second);

		if ((*i).first == t0)
			return (true);

		if ((*i).first > t0)
		{
			if ((*i).second <= t1)
				return (true);

			if ((*i).first <= t1)
				return (true);

			return (false);
		}

		if ((*i).second < t0)
			continue;

		if ((*i).second == t0)
			return (true);

		return (true);
	}

	return (false);
}

float motion_marks::time_to_next_mark(float time) const
{
	C_ITERATOR i = intervals.begin();
	C_ITERATOR e = intervals.end();
	float result_dist = FLT_MAX;
	for (; i != e; ++i)
	{
		float dist = (*i).first - time;
		if (dist > 0.f && dist < result_dist)
			result_dist = dist;
	}
	return result_dist;
}

void motion_marks::Load(IReader* R)
{
	xr_string tmp;
	R->r_string(tmp);
	name = tmp.c_str();
	u32 cnt = R->r_u32();
	intervals.resize(cnt);
	for (u32 i = 0; i < cnt; ++i)
	{
		interval& item = intervals[i];
		item.first = R->r_float();
		item.second = R->r_float();
	}
}

void motion_marks::Save(IWriter* W)
{
	W->w_string(name.c_str());
	u32 cnt = intervals.size();
	W->w_u32(cnt);
	for (u32 i = 0; i < cnt; ++i)
	{
		interval& item = intervals[i];
		W->w_float(item.first);
		W->w_float(item.second);
	}
}
