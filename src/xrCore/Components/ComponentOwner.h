#pragma once
#include "ComponentRegistry.h"

// Base of every object that can hold components (UE-like: the owner owns its components).
// Lookup is a linear scan over a handful of entries guarded by a per-owner lock, so objects
// never contend with each other. Owner hooks (SetupOwner/BeginComponent/EndComponent) run
// outside the lock and may freely query other components of the same owner.
class XRCORE_API IComponentOwner
{
public:
	IComponentOwner();
	virtual ~IComponentOwner();

	IComponentOwner(const IComponentOwner&) = delete;
	IComponentOwner& operator=(const IComponentOwner&) = delete;

	template <typename T>
	T& CreateComponent()
	{
		T* Existing = nullptr;
		T* Created = nullptr;
		{
			xrSRWLockGuard guard(ComponentsLock, false);
			Existing = FindLocked<T>();
			if (Existing == nullptr)
			{
				Created = AddLocked<T>();
			}
		}

		if (Existing != nullptr)
		{
			VERIFY3(false, "Components: owner already has component", ObjectComponents::TComponentTraits<T>::Name());
			return *Existing;
		}

		BeginLifetime(Created);
		return *Created;
	}

	template <typename T>
	T* GetComponent()
	{
		xrSRWLockGuard guard(ComponentsLock, true);
		return FindLocked<T>();
	}

	template <typename T>
	const T* GetComponent() const
	{
		xrSRWLockGuard guard(ComponentsLock, true);
		return FindLocked<T>();
	}

	template <typename T>
	T* GetOrCreateComponent()
	{
		if (T* Existing = GetComponent<T>())
		{
			return Existing;
		}

		T* Created = nullptr;
		{
			xrSRWLockGuard guard(ComponentsLock, false);
			if (T* Existing = FindLocked<T>())
			{
				return Existing;
			}
			Created = AddLocked<T>();
		}

		BeginLifetime(Created);
		return Created;
	}

	template <typename T>
	void DestroyComponent()
	{
		ObjectComponents::ComponentEntry Removed;
		{
			xrSRWLockGuard guard(ComponentsLock, false);
			const ObjectComponents::ComponentTypeID TypeID = ObjectComponents::TComponentTraits<T>::TypeID();
			auto Iter = std::find_if(Components.begin(), Components.end(), [TypeID](const ObjectComponents::ComponentEntry& Entry) { return Entry.TypeID == TypeID; });
			if (Iter == Components.end())
			{
				return;
			}
			Removed = *Iter;
			Components.erase(Iter);
		}

		Removed.Destroy(Removed.Component);
	}

	// Destroys every component in reverse creation order.
	void DestroyAllComponents();

	// Visits the components of this owner under its shared lock (debug viewer).
	template <typename Fn>
	void ForEachComponent(Fn&& Callback) const
	{
		xrSRWLockGuard guard(ComponentsLock, true);
		for (const ObjectComponents::ComponentEntry& Entry : Components)
		{
			Callback(Entry);
		}
	}

private:
	template <typename T>
	T* FindLocked() const
	{
		const ObjectComponents::ComponentTypeID TypeID = ObjectComponents::TComponentTraits<T>::TypeID();
		for (const ObjectComponents::ComponentEntry& Entry : Components)
		{
			if (Entry.TypeID == TypeID)
			{
				VERIFY3(xr_strcmp(Entry.Name, ObjectComponents::TComponentTraits<T>::Name()) == 0, "Components: component type id collision", Entry.Name);
				return static_cast<T*>(Entry.Component);
			}
		}
		return nullptr;
	}

	template <typename T>
	T* AddLocked()
	{
		T* Component = new T();
		Components.emplace_back(ObjectComponents::TComponentTraits<T>::MakeEntry(Component));
		return Component;
	}

	// Registers the owner (outside the owner lock: lock order is registry -> owner)
	// and runs the component's owner hooks.
	template <typename T>
	void BeginLifetime(T* Component)
	{
		RegisterInManager();

		if constexpr (ComponentHasSetupOwner<T>)
		{
			Component->SetupOwner(this);
		}

		if constexpr (ComponentHasBeginComponent<T>)
		{
			Component->BeginComponent(this);
		}
	}

	void RegisterInManager();

private:
	xr_vector<ObjectComponents::ComponentEntry> Components;
	mutable xrSRWLock ComponentsLock;
	std::atomic<bool> Registered = false;
};
