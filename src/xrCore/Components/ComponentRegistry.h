#pragma once
#include "ComponentTraits.h"

// Registry of owners that currently hold components. Components themselves are owned by
// their IComponentOwner; the registry is touched only when an owner gains its first component or
// loses its last one, and is used for global teardown and the debug viewer.
class XRCORE_API CComponentRegistry final
{
	friend class IComponentOwner;

public:
	CComponentRegistry() = default;
	~CComponentRegistry();

	// Destroys the components of every registered owner.
	void DestroyAll();

	// Visits every owner that holds components, under the shared registry lock.
	template <typename Fn>
	void ForEachOwner(Fn&& Callback)
	{
		xrSRWLockGuard guard(RWMutex, true);
		for (IComponentOwner* Owner : Owners)
		{
			Callback(*Owner);
		}
	}

private:
	void Register(IComponentOwner* Owner);
	void Unregister(IComponentOwner* Owner);

private:
	xrSRWLock RWMutex;
	xr_hash_set<IComponentOwner*> Owners;
};

extern XRCORE_API CComponentRegistry* GComponentRegistry;
#include "ComponentDebugView.h"
