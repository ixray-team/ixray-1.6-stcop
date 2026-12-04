#include "StdAfx.h"
#include "PHObject.h"
#include "PHCollideValidator.h"
#if defined(IXRAY_UNIT_TEST)
#include "PHShell.h"
#include "../xrCore/TaskPool.h"
#include <algorithm>
#endif

std::atomic<CGID> CPHCollideValidator::freeGroupID{ 0 };
_flags<CLClassBits> CPHCollideValidator::ClassFlags = { CLClassBits(cbClassDynamic | cbClassCharacter | cbClassSmall | cbClassRagDoll | cbClassAnimated) };
_flags<CLClassBits> CPHCollideValidator::ClassNCFlags = { CLClassBits(cbNCClassCharacter | cbNCClassSmall | cbNCClassDynamic | cbNCClassRagDoll | cbNCClassAnimated) };
_flags<CLClassBits> CPHCollideValidator::NonTypeFlags = { CLClassBits(cbNCGroupObject) };
void CPHCollideValidator::Init()
{
	// Group ids outlive individual physics worlds and are never recycled by creating another one.
}
CGID CPHCollideValidator::RegisterGroup()
{
	return freeGroupID.fetch_add(1, std::memory_order_relaxed);
}

void CPHCollideValidator::InitObject(CPHObject& obj)
{
	obj.collide_class_bits().assign(0);
	obj.collide_class_bits().set(cbClassDynamic,true);
	obj.collide_bits()=0;
}
void CPHCollideValidator::RegisterObjToGroup(CGID group,CPHObject& obj)
{
	R_ASSERT(group<freeGroupID.load(std::memory_order_relaxed));
	obj.collide_bits()=group;
	obj.collide_class_bits().set(cbNCGroupObject,true);
}
bool CPHCollideValidator::IsGroupObject(const CPHObject& obj)
{
	return !!obj.collide_class_bits().test(cbNCGroupObject);
}


bool CPHCollideValidator::IsAnimatedObject(const CPHObject& obj)
{
	return !!obj.collide_class_bits().test(cbClassAnimated);
}


void CPHCollideValidator::RegisterObjToLastGroup(CPHObject& obj)
{
	RegisterObjToGroup(LastGroupRegistred(),obj);
}

CGID CPHCollideValidator::LastGroupRegistred()
{
	return freeGroupID.load(std::memory_order_relaxed) - 1;
}

void CPHCollideValidator::RestoreGroupObject(const CPHObject& obj)
{
}

void CPHCollideValidator::SetStaticNotCollide(CPHObject& obj)
{
	obj.collide_class_bits().set(cbNCStatic,true);
}
void CPHCollideValidator::SetDynamicNotCollide(CPHObject& obj)
{
	obj.collide_class_bits().set(cbNCClassDynamic,true);
}
void CPHCollideValidator::SetNonDynamicObject(CPHObject& obj)
{
	obj.collide_class_bits().set(cbClassDynamic,false);
}

void	CPHCollideValidator::SetCharacterClass			(CPHObject& obj)
{
	obj.collide_class_bits().set(cbClassCharacter,true);
}

void	CPHCollideValidator::SetCharacterClassNotCollide	(CPHObject& obj)
{
	obj.collide_class_bits().set(cbNCClassCharacter,true);
}

void	CPHCollideValidator::SetRagDollClass				(CPHObject& obj)
{
	obj.collide_class_bits().set(cbClassRagDoll,true);
}
void	CPHCollideValidator::SetRagDollClassNotCollide		(CPHObject& obj)
{
	obj.collide_class_bits().set(cbNCClassRagDoll,true);
}

	//Относит физический объект к классу анимированных объектов
	void	CPHCollideValidator::SetAnimatedClass				(CPHObject& obj)
	{
		obj.collide_class_bits().set(cbClassAnimated,true);
	}

	//Задаёт игнорирование коллизий данного физического
	//объекта с анимированными телами
	void	CPHCollideValidator::SetAnimatedClassNotCollide		(CPHObject& obj)
	{
		obj.collide_class_bits().set(cbNCClassAnimated,true);
	}

void	CPHCollideValidator::		SetClassSmall				(CPHObject& obj)
{
	obj.collide_class_bits().set(cbClassSmall,true);
}
void	CPHCollideValidator::		SetClassSmallNotCollide		(CPHObject& obj)
{
	obj.collide_class_bits().set(cbNCClassSmall,true);
}

CGID			RegisterGroup				()
{
	return CPHCollideValidator::RegisterGroup();
}

#if defined(IXRAY_UNIT_TEST)
bool ValidateCollisionGroupsForTest()
{
	const auto check = [](bool condition, const char* message)
	{
		if (!condition)
			Msg("! [selftest] physics_group_lifetime: %s", message);
		return condition;
	};
	CPHCollideValidator::Init();
	const CGID first = RegisterGroup();
	CPHShell firstShell;
	firstShell.RegisterToCLGroup(first);
	CPHCollideValidator::Init();
	const CGID second = RegisterGroup();
	CPHShell secondShell;
	secondShell.RegisterToCLGroup(second);
	if (!check(first != second, "a second physics world must not recycle an existing collision group") ||
		!check(CPHCollideValidator::LastGroupRegistred() == second, "creating a physics world must not reset the group allocator"))
		return false;
	CPHCollideValidator::RegisterObjToGroup(first, firstShell);
	if (!check(firstShell.GetCLGroup() == first && secondShell.GetCLGroup() == second, "existing shells must retain their group ids after another world is created"))
		return false;

	constexpr u32 count = 4096;
	xr_vector<CGID> ids(count);
	xr_task_group allocation{ ETaskPriority::Background };
	for (u32 worker = 0; worker < 4; ++worker)
	{
		allocation.run([&, worker]()
		{
			for (u32 index = worker; index < count; index += 4)
				ids[index] = RegisterGroup();
		});
	}
	allocation.wait();
	std::sort(ids.begin(), ids.end());
	return check(std::adjacent_find(ids.begin(), ids.end()) == ids.end(), "concurrent collision group allocation must not produce duplicate ids");
}
#endif
