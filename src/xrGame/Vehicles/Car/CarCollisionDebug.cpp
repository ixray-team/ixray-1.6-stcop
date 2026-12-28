#include "StdAfx.h"
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
#include "Hit.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "Level.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/PhysicsCommon.h"

namespace
{
	CCar* PlayerCollisionCar(IPhysicsShellHolder* Object)
	{
		auto* Holder = smart_cast<CPhysicsShellHolder*>(Object);
		auto* Car = Holder ? smart_cast<CCar*>(Holder) : nullptr;
		return Car && !Car->getDestroy() && Car->OwnerActor() && Car->OwnerActor()->IsMyCamera() ? Car : nullptr;
	}
}

CarCollisionDebug::Frame& CarCollisionDebug::Current(CCar& Car)
{
	if (!Car.CollisionTrace)
	{
		Car.CollisionTrace = xr_make_unique<CarCollisionDebug>();
	}
	const u64 Number = physics_world()->StepsNum();
	Frame& Sample = Car.CollisionTrace->History[Number % Capacity];
	if (Sample.Number != Number)
	{
		Sample.Number = Number;
		Sample.Hits.clear();
		Sample.Wheels.clear();
		Sample.Trigger = nullptr;
		Sample.Dropped = 0;
		Sample.SpeedDelta = 0.f;
	}
	return Sample;
}

void CarCollisionDebug::Observe(const CPHContact& Contact, bool First, const SContactOrigin& Origin, bool Accepted)
{
	CCar* Car = PlayerCollisionCar(Contact.GetObject(First));
	if (!Car)
	{
		return;
	}
	auto& Sample = Current(*Car);
	if (Sample.Hits.size() >= 96)
	{
		++Sample.Dropped;
		return;
	}
	auto& Entry = Sample.Hits.emplace_back();
	Entry.Wheel = Contact.HasObjectCallback(First, CCar::SWheel::WheellCollisionCallback);
	Entry.Accepted = Accepted;
	Entry.Dynamic = Contact.GetObject(!First) != nullptr;
	Entry.Origin = Origin;
	Entry.Shape = Contact.DebugShape(First);
	Entry.Depth = Contact.GetDepth();
	Entry.Normal.mul(Contact.GetNormal(), First ? 1.f : -1.f);
	Entry.Point = Contact.GetPosition();
	if (Entry.Wheel)
	{
		const auto* Params = static_cast<const CCar::SWheel::SWheelCollisionParams*>(Contact.GetCallbackData(First));
		if (Params && Params->pwheel)
		{
			Entry.Bone = Params->pwheel->bone_id;
		}
	}
	if (Entry.Bone == BI_NONE)
	{
		Fmatrix Form;
		Fvector Size;
		Contact.GetGeometryBox(First, Form, Size, &Entry.Bone);
	}
	if (Accepted && !Sample.Trigger)
	{
		if (Origin.Recovery || Origin.Feature[0] == 'n' || Origin.Feature[0] == 't')
		{
			Sample.Trigger = Origin.Feature;
		}
		else if (!Entry.Wheel || Entry.Depth > 0.035f)
		{
			Sample.Trigger = Entry.Wheel ? "deep-wheel" : "body";
		}
		else if (Origin.TriangleNormal.y > 0.9f && Entry.Normal.dotproduct(Origin.TriangleNormal) < 0.90f)
		{
			Sample.Trigger = "normal-mismatch";
		}
	}
}

void CarCollisionDebug::Sound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point)
{
	if (!ph_console::CarCollisionDebug() || !Object)
	{
		return;
	}
	if (CCar* Car = PlayerCollisionCar(Object))
	{
		Msg("[car-collision-sound] step=%llu car=%u source=%s pos=(%.3f %.3f %.3f)",
			static_cast<unsigned long long>(physics_world()->StepsNum()), Car->ID(), Source, Point.x, Point.y, Point.z);
	}
}

void CarCollisionDebug::ImpactSound(IPhysicsShellHolder* Object, const char* Source, const Fvector& Point, const char* Result,
	float Volume, float Input, float Threshold, u32 RemainingMs)
{
	const int Mode = ph_console::CarCollisionDebug();
	if (!Mode || !Object || (Mode == 1 && Input < Threshold) || !CPhysicsShellHolder::IsAlive(Object))
	{
		return;
	}
	if (CCar* Car = PlayerCollisionCar(Object))
	{
		// Requested source gain, before distance, occlusion and mixer limits.
		Msg("[car-collision-sound] step=%llu car=%u source=%s pos=(%.3f %.3f %.3f) result=%s volume=%.5f input=%.5f threshold=%.5f remaining_ms=%u",
			static_cast<unsigned long long>(physics_world()->StepsNum()), Car->ID(), Source, Point.x, Point.y, Point.z,
			Result, Volume, Input, Threshold, RemainingMs);
	}
}

void CarCollisionDebug::Print(CCar& Car, const Frame& Sample)
{
	const auto Number = static_cast<unsigned long long>(Sample.Number);
	auto* K = Car.Visual() ? Car.Visual()->dcast_PKinematics() : nullptr;
	const auto Name = [K](u16 Bone) -> const char* { return K && Bone < K->LL_BoneCount() ? K->LL_BoneName_dbg(Bone) : "?"; };
	const auto& V = Sample.Velocity;
	Msg("[car-collision] step=%llu car=%u speed=%.2f dv=%.3f v=(%.2f %.2f %.2f) event=%s dropped=%u",
		Number, Car.ID(), V.magnitude(), Sample.SpeedDelta, V.x, V.y, V.z, Sample.Trigger ? Sample.Trigger : "-", Sample.Dropped);
	for (const auto& Wheel : Sample.Wheels)
	{
		Msg("[car-collision-wheel] step=%llu bone=%s travel=%.4f dy=%.4f vy=%.3f contacts=%u depth=%.4f support=%s",
			Number, Name(Wheel.Bone), Wheel.Travel, Wheel.Delta, Wheel.RelativeSpeed, Wheel.Contacts, Wheel.Depth, Wheel.Support);
	}
	for (const auto& Entry : Sample.Hits)
	{
		const auto& P = Entry.Point;
		const auto& N = Entry.Normal;
		const auto& T = Entry.Origin.TriangleNormal;
		Msg("[car-collision-hit] step=%llu part=%s bone=%s shape=%s other=%s solver=%d src=%s recovery=%d depth=%.4f pos=(%.3f %.3f %.3f) n=(%.3f %.3f %.3f) tri=(%.3f %.3f %.3f)",
			Number, Entry.Wheel ? "wheel" : "body", Name(Entry.Bone), Entry.Shape, Entry.Dynamic ? "dynamic" : "static",
			Entry.Accepted, Entry.Origin.Feature, Entry.Origin.Recovery, Entry.Depth, P.x, P.y, P.z, N.x, N.y, N.z, T.x, T.y, T.z);
	}
}

void CarCollisionDebug::Finish(CCar& Car, float Step)
{
	const int Mode = ph_console::CarCollisionDebug();
	if (!Mode || !Car.OwnerActor() || !Car.OwnerActor()->IsMyCamera() || !Car.PPhysicsShell() || Step <= 0.f)
	{
		Car.CollisionTrace.reset();
		return;
	}
	Frame& Sample = Current(Car);
	auto& Trace = *Car.CollisionTrace;
	const u64 Number = Sample.Number;
	const Frame& Previous = Trace.History[(Number + Capacity - 1) % Capacity];
	const bool Continuous = Number > 0 && Previous.Number == Number - 1;
	Sample.Velocity = Car.GetVelocity();
	if (Continuous)
	{
		Sample.SpeedDelta = Sample.Velocity.magnitude() - Previous.Velocity.magnitude();
		if (!Sample.Trigger && Sample.SpeedDelta < -0.7f)
		{
			Sample.Trigger = "speed-drop";
		}
	}
	// Sample physical elements after integration, independently of render interpolation.
	Fmatrix Root;
	Car.PPhysicsShell()->GetGlobalTransformDynamic(&Root);
	for (const auto& [Bone, Wheel] : Car.m_wheels_map)
	{
		if (!Wheel.inited || Bone >= Car.bones_bind_forms.size())
		{
			continue;
		}
		auto* Element = Car.PPhysicsShell()->get_Element(Bone);
		if (!Element)
		{
			continue;
		}
		Fmatrix Pose;
		Element->GetGlobalTransformDynamic(&Pose);
		auto& State = Sample.Wheels.emplace_back();
		State.Bone = Bone;
		State.Travel = (Pose.c - Root.c).dotproduct(Root.j) - Car.bones_bind_forms[Bone].c.y;
		for (const auto& Entry : Sample.Hits)
		{
			if (Entry.Wheel && Entry.Bone == Bone && Entry.Accepted)
			{
				++State.Contacts;
				State.Depth = std::max(State.Depth, Entry.Depth);
				if (Entry.Normal.dotproduct(Root.j) > 0.4f)
				{
					State.Support = "ground";
				}
			}
		}
		if (Continuous)
		{
			for (const auto& Old : Previous.Wheels)
			{
				if (Old.Bone != Bone)
				{
					continue;
				}
				State.Delta = State.Travel - Old.Travel;
				State.RelativeSpeed = State.Delta / Step;
				const bool Supported = State.Support[0] == 'g';
				const bool WasSupported = Old.Support[0] == 'g' || Old.Support[0] == 'r';
				if (Supported != WasSupported)
				{
					State.Support = Supported ? "regained" : "lost";
				}
				if (!Sample.Trigger && (State.Delta > 0.015f || State.RelativeSpeed > 1.5f))
				{
					Sample.Trigger = "wheel-jump";
				}
				break;
			}
		}
	}
	if (Mode == 2)
	{
		Print(Car, Sample);
		return;
	}
	if (Sample.Trigger && (!Trace.HasDump || Number - Trace.LastDump >= 30))
	{
		Trace.HasDump = true;
		Trace.LastDump = Number;
		Trace.Tail = Number + 5;
		Msg("[car-collision-event] step=%llu reason=%s dt=%.5f fixes=%d recovery=%d", static_cast<unsigned long long>(Number),
			Sample.Trigger, Step, ph_console::CollisionFixesEnabled(), ph_console::PenetrationRecoveryEnabled());
		for (u64 I = Number >= Capacity ? Number - Capacity + 1 : 0; I < Number; ++I)
		{
			const Frame& Past = Trace.History[I % Capacity];
			if (Past.Number == I)
			{
				Print(Car, Past);
			}
		}
	}
	if (Trace.HasDump && Number <= Trace.Tail)
	{
		Print(Car, Sample);
	}
}
#endif
