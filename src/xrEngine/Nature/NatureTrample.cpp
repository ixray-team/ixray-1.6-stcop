/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Engine
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "NatureTrample.h"
#include "../device.h"

namespace Nature
{
namespace
{
xrCriticalSection MarkGuard;
}

void Trample::Clear()
{
	xrCriticalSectionGuard Guard(MarkGuard);
	Live.clear();
	Near.clear();
}

void Trample::Drop(float Now)
{
	std::erase_if(Live, [Now](const Mark& Each) { return Now - Each.Pressed >= Life; });
}

void Trample::Step(u32 Owner, const Fvector& Position, float Radius, float Strength)
{
	if (!(Radius > 0.0f && std::isfinite(Radius + Strength + Position.x + Position.y + Position.z)))
	{
		return;
	}

	Radius = std::clamp(Radius, 0.1f, 4.0f);
	Strength = std::clamp(Strength, 0.0f, 1.0f);
	const float Now = Device.fTimeGlobal;
	xrCriticalSectionGuard Guard(MarkGuard);
	Drop(Now);
	const auto Last = std::find_if(Live.begin(), Live.end(), [Owner](const Mark& Each) { return Each.Owner == Owner && Each.IsLast; });

	if (Last != Live.end())
	{
		if (Last->Position.distance_to_sqr(Position) <= _sqr(Last->Radius / 3.0f))
		{
			Last->Pressed = Now;
			Last->Strength = Strength;
			return;
		}

		Last->IsLast = false;
	}

	if (Live.size() >= MaxMarks)
	{
		const auto Oldest = std::min_element(Live.begin(), Live.end(), [](const Mark& Left, const Mark& Right) { return Left.Pressed < Right.Pressed; });
		*Oldest = Live.back();
		Live.pop_back();
	}

	Live.reserve(MaxMarks);
	Live.push_back({ Position, Radius, Strength, Now, Now, Owner, true });
}

u32 Trample::Marks(const Fvector2& Middle, float Half, TrampleMark* Out, u32 Most)
{
	const float Now = Device.fTimeGlobal;
	xrCriticalSectionGuard Guard(MarkGuard);
	Drop(Now);
	Near.clear();

	for (u32 Index = 0; Index < Live.size(); ++Index)
	{
		const Mark& Each = Live[Index];
		const float Across = std::max(std::abs(Each.Position.x - Middle.x) - Half, 0.0f), Down = std::max(std::abs(Each.Position.z - Middle.y) - Half, 0.0f);

		if (Across * Across + Down * Down < Each.Radius * Each.Radius)
		{
			Near.emplace_back(_sqr(Each.Position.x - Middle.x) + _sqr(Each.Position.z - Middle.y), Index);
		}
	}

	const u32 Count = std::min(u32(Near.size()), Most);
	std::partial_sort(Near.begin(), Near.begin() + Count, Near.end());

	for (u32 Index = 0; Index < Count; ++Index)
	{
		const Mark& Each = Live[Near[Index].second];
		Out[Index] = { Each.Position, Each.Radius, Each.Strength, std::clamp((Now - Each.Pressed) / Life, 0.0f, 1.0f), std::max(Now - Each.Born, 0.0f) };
	}

	return Count;
}

Trample& LevelTrample()
{
	static Trample Instance;
	return Instance;
}
}
