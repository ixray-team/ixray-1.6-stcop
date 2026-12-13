#include "stdafx.h"
#include "ComponentOwner.h"

XRCORE_API CComponentRegistry* GComponentRegistry;

CComponentRegistry::~CComponentRegistry()
{
	DestroyAll();
}

void CComponentRegistry::DestroyAll()
{
	xr_vector<IComponentOwner*> Snapshot;
	{
		xrSRWLockGuard guard(RWMutex, false);
		Snapshot.assign(Owners.begin(), Owners.end());
	}

	for (IComponentOwner* Owner : Snapshot)
	{
		Owner->DestroyAllComponents();
	}
}

void CComponentRegistry::Register(IComponentOwner* Owner)
{
	xrSRWLockGuard guard(RWMutex, false);
	Owners.insert(Owner);
}

void CComponentRegistry::Unregister(IComponentOwner* Owner)
{
	xrSRWLockGuard guard(RWMutex, false);
	Owners.erase(Owner);
}

namespace
{
	struct DebugDrawTable
	{
		xrSRWLock Lock;
		xr_hash_map<xr_string, ObjectComponents::DebugDrawFn> Draws;
	};

	// Function-local: modules register while they load, independently of the registry object.
	DebugDrawTable& GetDebugDrawTable()
	{
		static DebugDrawTable Table;
		return Table;
	}
}

void ObjectComponents::RegisterDebugDraws(const DebugDrawEntry* Entries, size_t Count)
{
	DebugDrawTable& Table = GetDebugDrawTable();
	xrSRWLockGuard guard(Table.Lock, false);
	for (size_t Index = 0; Index < Count; ++Index)
	{
		Table.Draws[Entries[Index].Name] = Entries[Index].Draw;
	}
}

void ObjectComponents::UnregisterDebugDraws(const DebugDrawEntry* Entries, size_t Count)
{
	DebugDrawTable& Table = GetDebugDrawTable();
	xrSRWLockGuard guard(Table.Lock, false);
	for (size_t Index = 0; Index < Count; ++Index)
	{
		auto Iter = Table.Draws.find(Entries[Index].Name);
		if (Iter != Table.Draws.end() && Iter->second == Entries[Index].Draw)
		{
			Table.Draws.erase(Iter);
		}
	}
}

ObjectComponents::DebugDrawFn ObjectComponents::FindDebugDraw(const char* Name)
{
	DebugDrawTable& Table = GetDebugDrawTable();
	xrSRWLockGuard guard(Table.Lock, true);
	auto Iter = Table.Draws.find(Name);
	return Iter != Table.Draws.end() ? Iter->second : nullptr;
}
