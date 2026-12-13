#include "stdafx.h"
#include "ComponentOwner.h"

IComponentOwner::IComponentOwner()
{
}

IComponentOwner::~IComponentOwner()
{
	DestroyAllComponents();
}

void IComponentOwner::DestroyAllComponents()
{
	xr_vector<ObjectComponents::ComponentEntry> Removed;
	{
		xrSRWLockGuard guard(ComponentsLock, false);
		Removed.swap(Components);
	}

	if (Registered.exchange(false) && GComponentRegistry != nullptr)
	{
		GComponentRegistry->Unregister(this);
	}

	for (auto Iter = Removed.rbegin(); Iter != Removed.rend(); ++Iter)
	{
		Iter->Destroy(Iter->Component);
	}
}

void IComponentOwner::RegisterInManager()
{
	if (!Registered.exchange(true) && GComponentRegistry != nullptr)
	{
		GComponentRegistry->Register(this);
	}
}
