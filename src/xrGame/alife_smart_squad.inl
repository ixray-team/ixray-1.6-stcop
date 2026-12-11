// Private, saveable objects for ordinary smart-terrain respawns.
// Included by alife_simulator_base.cpp.
namespace
{
	constexpr u32 SmartSquadChunk = 0x000c;
	constexpr u16 SmartSquadVersion = 1;
}

CSE_ALifeOnlineOfflineGroup* CALifeSimulatorBase::SmartSquadDraftGroup(u16 smart) const
{
	const auto it = smartSquads.find(smart);
	if (it == smartSquads.end() || it->second.objects.empty())
		return nullptr;
	return it->second.objects.front()->cast_online_offline_group();
}

u16 CALifeSimulatorBase::SmartSquadMemberId(u16 smart, u32 slot) const
{
	const auto it = smartSquads.find(smart);
	if (it == smartSquads.end() || !slot || slot > it->second.members.size())
		return ALife::INVALID_OBJECT_ID;
	return it->second.members[slot - 1];
}

CSE_ALifeOnlineOfflineGroup* CALifeSimulatorBase::BeginSmartSquad(u16 smart, const char* section)
{
	if (auto group = SmartSquadDraftGroup(smart))
		return xr_strcmp(group->s_name.c_str(), section) == 0 ? group : nullptr;

	auto owner = objects().object(smart, true);
	if (!owner || !owner->cast_smart_zone() || IsPublishingSmartSquad() || !pSettings->section_exist(section))
		return nullptr;
	auto result = smartSquads.emplace(smart, SmartSquadDraft{});
	if (!result.second)
		return nullptr;
	auto& draft = result.first->second;
	CSE_ALifeOnlineOfflineGroup* group;
	{
		preparingSquad = &draft;
		xr_scope_exit finish([this] { preparingSquad = nullptr; });
		auto shell = SpawnItemInternal(section, owner->o_Position, owner->m_tNodeID, owner->m_tGraphID,
			ALife::INVALID_OBJECT_ID, true, &draft);
		group = shell->cast_online_offline_group();
	}
	if (!group)
		CancelSmartSquad(smart);
	return group;
}

u16 CALifeSimulatorBase::PrepareSmartMember(u16 smart, u32 slot, const char* section, const Fvector& position,
	u32 levelVertex, GameGraph::_GRAPH_ID gameVertex)
{
	PROF_EVENT("ALife/PrepareSmartMember");
	const auto entry = smartSquads.find(smart);
	if (!slot || entry == smartSquads.end() || IsPublishingSmartSquad())
		return ALife::INVALID_OBJECT_ID;
	auto& draft = entry->second;
	if (slot <= draft.members.size())
	{
		const u16 id = draft.members[slot - 1];
		for (const auto object : draft.objects)
			if (object->ID == id && xr_strcmp(object->s_name.c_str(), section) == 0)
				return id;
		return ALife::INVALID_OBJECT_ID;
	}
	if (draft.interrupted || slot != draft.members.size() + 1 || !pSettings->section_exist(section))
		return ALife::INVALID_OBJECT_ID;

	draft.interrupted = true;
	preparingSquad = &draft;
	xr_scope_exit finish([this] { preparingSquad = nullptr; });
	auto member = SpawnItemInternal(section, position, levelVertex, gameVertex, ALife::INVALID_OBJECT_ID, true, &draft);
	auto monster = member->cast_monster_abstract();
	if (!monster || !monster->g_Alive())
		return ALife::INVALID_OBJECT_ID;
#ifdef IXRAY_PROFILER_TRACY
	ZoneValue(member->ID);
	ZoneText(section, xr_strlen(section));
#endif
	draft.members.push_back(member->ID);
	draft.interrupted = false;
	return member->ID;
}

bool CALifeSimulatorBase::PublishSmartSquad(u16 smart, u32 expected, const luabind::functor<void>& complete)
{
	PROF_EVENT("ALife/PublishSmartSquad");
	const auto entry = smartSquads.find(smart);
	auto group = SmartSquadDraftGroup(smart);
	if (!group || IsPublishingSmartSquad() || !complete || !expected || entry->second.interrupted ||
		entry->second.members.size() != expected || !objects().object(smart, true))
		return false;

	publishingSmartSquad = true;
	xr_scope_exit finish([this] { notifyingPreparedObject = nullptr; publishingSmartSquad = false; });
	SmartSquadDraft draft = std::move(entry->second);
	smartSquads.erase(entry);
	// From this point the registry owns the objects. No Lua callbacks may see an incomplete roster.
	const u16 groupId = group->ID;
#ifdef IXRAY_PROFILER_TRACY
	ZoneValue(groupId);
	ZoneText(group->s_name.c_str(), group->s_name.size());
#endif
	struct Notification
	{
		u16 id;
		u16 parent;
		CSE_ALifeDynamicObject* instance;
	};
	xr_vector<Notification> notifications;
	notifications.reserve(draft.objects.size());
	for (auto object : draft.objects)
	{
		notifications.push_back({object->ID, object->ID_Parent, object});
		object->children.clear();
		register_object(object, true, false);
	}
	for (u16 id : draft.members)
		group->register_member(id);

	// Replay recursive spawn_item order. A callback may release another object.
	xr_vector<const Notification*> ancestors;
	auto finishObject = [&]
	{
		const auto* job = ancestors.back();
		ancestors.pop_back();
		if (objects().object(job->id, true) == job->instance)
		{
			notifyingPreparedObject = job->instance;
			job->instance->on_spawn();
			notifyingPreparedObject = nullptr;
		}
	};
	for (const auto& job : notifications)
	{
		while (!ancestors.empty() && ancestors.back()->id != job.parent)
			finishObject();
		if (objects().object(job.id, true) == job.instance)
			job.instance->on_register();
		ancestors.push_back(&job);
	}
	while (!ancestors.empty())
		finishObject();
	if (objects().object(groupId, true) != group)
		return false;
	complete(group);
	return true;
}

void CALifeSimulatorBase::CancelSmartSquad(u16 smart)
{
	const auto entry = smartSquads.find(smart);
	if (entry == smartSquads.end() || preparingSquad == &entry->second)
		return;
	auto objectsToDestroy = std::move(entry->second.objects);
	smartSquads.erase(entry);
	for (auto it = objectsToDestroy.rbegin(); it != objectsToDestroy.rend(); ++it)
	{
		server().FreeID((*it)->ID, 0);
		CSE_Abstract* object = *it;
		F_entity_Destroy(object);
	}
}

void CALifeSimulatorBase::SaveSmartSquads(IWriter& stream) const
{
	if (smartSquads.empty())
		return;
	stream.open_chunk(SmartSquadChunk);
	stream.w_u16(SmartSquadVersion);
	stream.w_u32(static_cast<u32>(smartSquads.size()));
	for (const auto& entry : smartSquads)
	{
		const auto& draft = entry.second;
		stream.open_chunk(entry.first);
		stream.w_u8(draft.interrupted);
		stream.w_u32(static_cast<u32>(draft.members.size()));
		for (u16 id : draft.members)
			stream.w_u16(id);
		stream.w_u32(static_cast<u32>(draft.objects.size()));
		for (const auto object : draft.objects)
			CALifeObjectRegistry::WriteObjectRecord(stream, object);
		stream.close_chunk();
	}
	stream.close_chunk();
}

void CALifeSimulatorBase::LoadSmartSquads(IReader& source)
{
	IReader* chunk = source.open_chunk(SmartSquadChunk);
	if (!chunk)
		return;
	readingSmartSquad = true;
	xr_scope_exit finish([&] { readingSmartSquad = false; chunk->close(); });
	if (chunk->elapsed() < 6 || chunk->r_u16() != SmartSquadVersion)
	{
		Msg("! Unsupported smart squad save chunk; pending formations are suspended");
		return;
	}
	// Private STATE_Read must not register draft NPCs in SGM's public offline table.
	luabind::functor<void> isolateScriptState;
	if (!ai().script_engine().functor("sgm_respawn.isolate_smart_squad_load", isolateScriptState))
	{
		Msg("! Smart squad storage handler unavailable; pending formations are suspended");
		return;
	}
	isolateScriptState(true);
	xr_scope_exit restoreScriptState([&] { isolateScriptState(false); });
	const u32 count = chunk->r_u32();
	xr_set<u16> reserved;
	for (u32 i = 0; i < count; ++i)
	{
		if (chunk->elapsed() < 8)
			break;
		const u32 ownerId = chunk->r_u32();
		const u32 size = chunk->r_u32();
		if (size > chunk->elapsed())
			break;
		IReader stream(chunk->pointer(), size);
		chunk->advance(size);
		const auto owner = ownerId < ALife::INVALID_OBJECT_ID ? objects().object(u16(ownerId), true) : nullptr;
		if (!owner || !owner->cast_smart_zone() || smartSquads.contains(u16(ownerId)) || size < 9)
			continue;

		SmartSquadDraft draft;
		draft.interrupted = stream.r_u8() != 0;
		const u32 members = stream.r_u32();
		if (members >= ALife::INVALID_OBJECT_ID || members * sizeof(u16) + sizeof(u32) > size_t(stream.elapsed()))
			continue;
		for (u32 j = 0; j < members; ++j)
			draft.members.push_back(stream.r_u16());
		const u32 objectCount = stream.r_u32();
		if (objectCount <= members || objectCount > ALife::INVALID_OBJECT_ID - reserved.size())
			continue;
		xr_map<u16, CSE_ALifeDynamicObject*> objectsById;
		bool valid = true;
		for (u32 j = 0; j < objectCount; ++j)
		{
			// Verify both stock packet lengths before passing this slice to the registry.
			const auto start = stream.tell();
			for (u32 packet = 0; packet < 2; ++packet)
			{
				if (stream.elapsed() < sizeof(u16)) { valid = false; break; }
				const auto length = stream.r_u16();
				if (length < sizeof(u16) || length > NET_PacketSizeLimit || length > stream.elapsed())
				{
					valid = false;
					break;
				}
				const auto* data = static_cast<const u8*>(stream.pointer());
				u16 message;
				std::memcpy(&message, data, sizeof(message));
				if (message != (packet ? M_UPDATE : M_SPAWN))
				{
					valid = false;
					break;
				}
				if (!packet)
				{
					const char* section = reinterpret_cast<const char*>(data + sizeof(message));
					const auto* end = static_cast<const char*>(std::memchr(section, 0, length - sizeof(message)));
					if (!end || end == section || end - section >= sizeof(string64) || !pSettings->section_exist(section))
					{
						valid = false;
						break;
					}
				}
				stream.advance(length);
			}
			if (!valid)
				break;
			stream.seek(start);
			auto object = CALifeObjectRegistry::get_object(stream);
			draft.objects.push_back(object);
			const u16 id = object->ID;
			if (id == ALife::INVALID_OBJECT_ID || reserved.contains(id) || objects().object(id, true) ||
				objectsById.contains(id) || (j == 0 && !object->cast_online_offline_group()))
			{
				valid = false;
				break;
			}
			setup_simulator(object);
			object->children.clear();
			if (object->ID_Parent != ALife::INVALID_OBJECT_ID)
			{
				const auto parent = objectsById.find(object->ID_Parent);
				if (parent == objectsById.end()) { valid = false; break; }
				parent->second->children.push_back(id);
			}
			objectsById.emplace(id, object);
		}
		xr_set<u16> slots;
		for (const u16 id : draft.members)
		{
			const auto object = objectsById.find(id);
			if (object == objectsById.end() || !object->second->cast_monster_abstract() ||
				object->second->ID_Parent != ALife::INVALID_OBJECT_ID || !slots.insert(id).second)
				valid = false;
		}
		if (!valid || !stream.eof())
		{
			Msg("! Smart squad save for owner %u could not be reconciled; formation suspended", ownerId);
			for (auto it = draft.objects.rbegin(); it != draft.objects.rend(); ++it)
			{
				CSE_Abstract* object = *it;
				F_entity_Destroy(object);
			}
			continue;
		}
		for (const auto& item : objectsById)
		{
			const u16 id = server().PerformIDgen(item.first);
			R_ASSERT(id == item.first);
			reserved.insert(id);
		}
		smartSquads.emplace(u16(ownerId), std::move(draft));
	}
}
