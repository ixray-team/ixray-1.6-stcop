#include "StdAfx.h"
#if defined(DEBUG_DRAW) && !defined(IXRAY_PHYSICS_BOX3D)
#include "Hit.h"
#include "Vehicles/Car/Car.h"
#include "Actor.h"
#include "Level.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/PhysicsCommon.h"
#include <chrono>
#include <ctime>
#include <utility>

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
		Sample.Recoveries.clear();
		Sample.Wheels.clear();
		Sample.Trigger = nullptr;
		Sample.Dropped = 0;
		Sample.SpeedDelta = 0.f;
		Sample.ContactCountChange = 0;
		Sample.Comparable = false;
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
	Entry.Key = Contact.DebugKey(First);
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
		if (Contact.GetGeometryBox(First, Form, Size, &Entry.Bone) && Accepted && !Entry.Wheel && !Origin.Recovery)
		{
			Entry.CoverChecked = Contact.DebugBoxCover(First, Form, Size, Entry.CoverBone, Entry.CoverMargin);
		}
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
	const int Mode = ph_console::CarCollisionDebug();
	if (!Mode || Mode == 3 || !Object)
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
	if (!Mode || Mode == 3 || !Object || (Mode == 1 && Input < Threshold) || !CPhysicsShellHolder::IsAlive(Object))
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

void CarCollisionDebug::Queue(const Frame& Sample, float EventStep)
{
	if (Count == QueueSize)
	{
		++Skipped;
		return;
	}
	// History is reused by physics. Keep value snapshots, never contact pointers.
	auto& Item = Pending[(Head + Count) % QueueSize];
	Item.Sample = Sample;
	Item.Step = EventStep;
	++Count;
}

CarCollisionDebug::~CarCollisionDebug()
{
	CloseOutput();
}

void CarCollisionDebug::CloseOutput()
{
	if (Output)
	{
		FS.w_close(Output);
	}
}

void CarCollisionDebug::Drain(CCar& Car)
{
	if (LastFrame == Device.dwFrame)
	{
		return;
	}
	LastFrame = Device.dwFrame;
	// File mode batches whole steps outside the solver and bypasses the
	// console's line budget. Never mix a partial console step into the file.
	Batch.clear();
	while (Count && Pending[Head].Sample.File)
	{
		if (!Output && !OpenFailed)
		{
			const auto Now = std::time(nullptr);
			string64 Stamp{};
			if (const auto* Local = std::localtime(&Now))
			{
				std::strftime(Stamp, sizeof(Stamp), "%Y.%m.%d-%H.%M.%S", Local);
			}
			string_path Name;
			xr_sprintf(Name, "car-contacts-%s-%u-%u.txt", Stamp, Car.ID(), Device.dwFrame);
			Output = FS.w_open("$logs$", Name);
			OpenFailed = !Output;
			Msg("[car-collision-file] file=%s opened=%d", Name, Output != nullptr);
		}
		if (!Output)
		{
			break;
		}
		const auto& Sample = Pending[Head].Sample;
		for (size_t I = 0; I <= Sample.Wheels.size() + Sample.Hits.size(); ++I)
		{
			PrintLine(Car, Sample, I);
		}
		Head = (Head + 1) % QueueSize;
		--Count;
	}
	if (Output && !Batch.empty())
	{
		if (Skipped)
		{
			string128 Warning;
			xr_sprintf(Warning, "[car-collision-queue] car=%u skipped_frames=%u\r\n", Car.ID(), Skipped);
			Batch += Warning;
			Skipped = 0;
		}
		Output->w(Batch.data(), u32(Batch.size()));
	}
	if (ph_console::CarCollisionDebug() != 3 && (!Count || !Pending[Head].Sample.File))
	{
		CloseOutput();
		OpenFailed = false;
	}
	using Clock = std::chrono::steady_clock;
	const auto Deadline = Clock::now() + std::chrono::microseconds(500);
	for (u32 I = 0; I < 24 && Count && Clock::now() < Deadline; ++I)
	{
		auto& Item = Pending[Head];
		const auto& Sample = Item.Sample;
		if (Sample.File && !OpenFailed)
		{
			break;
		}
		if (Skipped)
		{
			Msg("[car-collision-queue] car=%u skipped_frames=%u", Car.ID(), Skipped);
			Skipped = 0;
			continue;
		}
		if (Item.Step > 0.f)
		{
			Msg("[car-collision-event] step=%llu reason=%s dt=%.5f fixes=%d", static_cast<unsigned long long>(Sample.Number),
				Sample.Trigger, Item.Step, Sample.Fixes);
			Item.Step = 0.f;
			continue;
		}
		PrintLine(Car, Sample, Line++);
		if (Line > Sample.Wheels.size() + Sample.Hits.size())
		{
			Line = 0;
			Head = (Head + 1) % QueueSize;
			--Count;
		}
	}
}

void CarCollisionDebug::PrintLine(CCar& Car, const Frame& Sample, size_t Index)
{
	const auto Number = static_cast<unsigned long long>(Sample.Number);
	const auto Print = [&](const char* Format, auto... Args)
	{
		if (Sample.File && Output)
		{
			string4096 Text;
			xr_sprintf(Text, Format, Args...);
			Batch += Text;
			Batch += "\r\n";
		}
		else
		{
			Msg(Format, Args...);
		}
	};
	auto* K = Car.Visual() ? Car.Visual()->dcast_PKinematics() : nullptr;
	const auto Name = [K](u16 Bone) -> const char* { return K && Bone < K->LL_BoneCount() ? K->LL_BoneName_dbg(Bone) : "?"; };
	if (!Index)
	{
		const auto& V = Sample.Velocity;
		Print("[car-collision] step=%llu car=%u speed=%.2f dv=%.3f v=(%.2f %.2f %.2f) event=%s dropped=%u contact_count_change=%+d comparable=%d dt=%.5f fixes=%d",
			Number, Car.ID(), V.magnitude(), Sample.SpeedDelta, V.x, V.y, V.z, Sample.Trigger ? Sample.Trigger : "-", Sample.Dropped,
			Sample.ContactCountChange, Sample.Comparable, Sample.Step, Sample.Fixes);
		if (Sample.File && Output)
		{
			Print("[car-collision-state] step=%llu shell_active=%d shell_enabled=%d body_enabled=%u bodies=%u sleep=%d wake=%d reset=%u reset_step=%llu reset_shapes=%u",
				Number, Sample.Active, Sample.Enabled, Sample.EnabledBodies, Sample.Bodies, Sample.Sleep, Sample.Wake,
				Sample.Resets, static_cast<unsigned long long>(Sample.ResetStep), Sample.ResetShapes);
			for (const auto& State : Sample.Recoveries)
			{
				const auto& E = State.Event;
				Print("[car-collision-recovery] step=%llu bone=%s hit=%d trajectory=%d saved_tri=%u recovery_tri_id=%u retained=%d back=%d recovery_reason=%s"
					" recovery_crosses=%d recovery_blocked=%d blocker_tri=%u recovery_stall=%.5f recovery_last_pos=(%.6f %.6f %.6f) recovery_distance=%.6f recovery_raw_depth=%.6f"
					" recovery_age=%.5f recovery_window=%.5f recovery_progress=%.6f same_body_opp=%d stall_candidate=%d recovery_tether=%d tether_check=%s"
					" near_tether=%d exit_gap_m=%.5f other_body_opp=%d other_body_stall=%d",
					Number, Name(E.Bone), State.HitIndex, E.Trajectory, E.Saved, E.Triangle, E.Retained, E.Back, E.Reason,
					E.Crosses, E.Blocked, E.Blocker, E.Stall, E.Last.x, E.Last.y, E.Last.z, E.Distance, E.Trajectory ? E.Distance : -1.f,
					State.Age * Sample.Step, State.Window * Sample.Step, State.Progress, State.Opposing, State.Candidate, E.Tether, E.TetherCheck,
					E.NearTether, E.ExitGap, State.OtherBodyOpposing, State.OtherBodyCandidate);
			}
		}
	}
	else if (Index <= Sample.Wheels.size())
	{
		const auto& Wheel = Sample.Wheels[Index - 1];
		Print("[car-collision-wheel] step=%llu bone=%s travel=%.4f dy=%.4f vy=%.3f contacts=%u depth=%.4f support=%s",
			Number, Name(Wheel.Bone), Wheel.Travel, Wheel.Delta, Wheel.RelativeSpeed, Wheel.Contacts, Wheel.Depth, Wheel.Support);
	}
	else
	{
		const auto& Entry = Sample.Hits[Index - 1 - Sample.Wheels.size()];
		const auto& P = Entry.Point;
		const auto& N = Entry.Normal;
		const auto& T = Entry.Origin.TriangleNormal;
		const auto& Seam = Entry.Origin.Seam;
		string256 Detail{};
		if (Seam.NeighborId != u32(-1))
		{
			const auto& Other = Seam.NeighborNormal;
			xr_sprintf(Detail, " seam_neighbor_id=%u seam_neighbor_n=(%.5f %.5f %.5f) seam_dots=(%.7g %.7g %.7g)",
				Seam.NeighborId, Other.x, Other.y, Other.z, Seam.Dots.x, Seam.Dots.y, Seam.Dots.z);
		}
		Print("[car-collision-hit] step=%llu part=%s bone=%s shape=%s other=%s solver=%d src=%s recovery=%d depth=%.4f pos=(%.3f %.3f %.3f) n=(%.3f %.3f %.3f) tri=(%.3f %.3f %.3f) pushing=%d mu=%.4g erp_in=%.5f erp=%.5f bias_mps=%.3f tri_id=%u plane_depth=%.4f sat_depth=%.4f flat=%d"
			" normal_change_deg=%.2f correction_limited=%d relative_normal_speed=%.3f seam_budget_exhausted=%d"
			" seam_neighbor_found=%d seam_angle_rejected=%d seam_internal=%d seam_fallback=%d seam_reason=%s%s"
			" hit=%u body_id=%u geom_id=%u other_body=%u decision=%s solved=%s jn=%.6g jt=%.6g cover_checked=%d cover_bone=%s cover_m=%.5f opposite=%d opp_dot=%.6f lever_m=%.4f",
			Number, Entry.Wheel ? "wheel" : "body", Name(Entry.Bone), Entry.Shape, Entry.Dynamic ? "dynamic" : "static",
			Entry.Accepted, Entry.Origin.Feature, Entry.Origin.Recovery, Entry.Depth, P.x, P.y, P.z, N.x, N.y, N.z, T.x, T.y, T.z,
			Entry.Origin.Pushing, Entry.Origin.Friction, Entry.Origin.OriginalErp, Entry.Origin.EffectiveErp, Entry.Origin.CorrectionSpeed,
			Entry.Origin.TriangleId, Entry.Origin.PlaneDepth, Entry.Origin.FiniteDepth, Entry.Origin.FlatPatch,
			Entry.NormalChange, Entry.Accepted && Entry.Origin.EffectiveErp < Entry.Origin.OriginalErp,
			Entry.Origin.RelativeNormalSpeed, Entry.Origin.Seam.BudgetExhausted, Entry.Origin.Seam.NeighborFound,
			Seam.AngleRejected, Seam.Internal, Seam.Fallback, Seam.Reason, Detail,
			u32(Index - 1 - Sample.Wheels.size()), Entry.Origin.Body, Entry.Origin.Geometry, Entry.Origin.OtherBody,
			Entry.Origin.Decision, Entry.Impulse.Solver, Entry.Impulse.Normal, Entry.Impulse.Tangent, Entry.CoverChecked,
			Entry.CoverMargin > 0.f ? Name(Entry.CoverBone) : "-", Entry.CoverMargin, Entry.Opposite, Entry.OppositeDot, Entry.Lever);
	}
}

void CarCollisionDebug::ResetEvent(CCar& Car, int Shapes)
{
	if (ph_console::CarCollisionDebug() == 3)
	{
		Current(Car);
		auto& Trace = *Car.CollisionTrace;
		++Trace.PendingResets;
		Trace.PendingShapes += u32(Shapes);
		Trace.PendingResetStep = physics_world()->StepsNum();
	}
}

void CarCollisionDebug::CaptureRecovery(CCar& Car, Frame& Sample, const Frame& Previous, bool Continuous)
{
	auto& Shell = *Car.PPhysicsShell();
	Sample.Active = Shell.isActive();
	Sample.Enabled = Shell.isEnabled();
	Sample.Bodies = Shell.get_ElementsNumber();
	Sample.EnabledBodies = CPHContact::DebugEnabledBodies(Shell);
	Sample.Sleep = Continuous && Previous.Enabled && !Sample.Enabled;
	Sample.Wake = Continuous && !Previous.Enabled && Sample.Enabled;
	Sample.Resets = std::exchange(PendingResets, 0u);
	Sample.ResetShapes = std::exchange(PendingShapes, 0u);
	Sample.ResetStep = std::exchange(PendingResetStep, u64(0));
	CPHContact::DebugRecovery(&Car, Queries);
	for (const auto& Event : Queries)
	{
		auto& State = Sample.Recoveries.emplace_back();
		State.Event = Event;
		if (!Event.Trajectory || !Event.Retained || !Sample.Fixes || Sample.Dropped || Event.Distance < 0.f)
		{
			continue;
		}
		// Geometry numbers in the printed hit list are local to one physics step.
		for (size_t I = 0; I < Sample.Hits.size(); ++I)
		{
			const auto& Entry = Sample.Hits[I];
			if (Entry.Key == Event.Key && Entry.Accepted && !Entry.Dynamic && Entry.Origin.Recovery &&
				Entry.Origin.TriangleId == Event.Triangle && xr_strcmp(Entry.Origin.Feature, "trajectory") == 0)
			{
				State.HitIndex = int(I);
				break;
			}
		}
		if (State.HitIndex < 0)
		{
			continue;
		}
		const auto& Entry = Sample.Hits[State.HitIndex];
		float Best = -0.95f;
		float BestOther = -0.95f;
		for (size_t I = 0; I < Sample.Hits.size(); ++I)
		{
			const auto& Other = Sample.Hits[I];
			if (Other.Accepted && !Other.Dynamic && Entry.Origin.Body && Other.Origin.Body &&
				!Entry.Origin.OtherBody && !Other.Origin.OtherBody && Other.Depth > 0.f)
			{
				const float Dot = Entry.Normal.dotproduct(Other.Normal);
				if (Entry.Origin.Body != Other.Origin.Body)
				{
					if (Dot <= BestOther && Other.Impulse.Normal > 0.f)
					{
						BestOther = Dot;
						State.OtherBodyOpposing = int(I);
					}
				}
				else if (Dot <= Best)
				{
					Best = Dot;
					State.Opposing = int(I);
				}
			}
		}
		State.Age = 1;
		State.Start = Event.Distance;
		if (Continuous && !Sample.Resets && !Previous.Dropped)
		{
			for (const auto& Old : Previous.Recoveries)
			{
				if (Old.Age && Old.Event.Key == Event.Key && Old.Event.Triangle == Event.Triangle &&
					Old.Event.Last.distance_to_sqr(Event.Last) < 1.e-8f)
				{
					State.Age += Old.Age;
					// Keep one completed half-second and the current partial window.
					State.Window = Old.Window + 1;
					State.Start = Old.Start;
					State.Split = Old.Split;
					State.Middle = Old.Middle;
					if ((State.Window - State.Split) * Sample.Step >= 0.5f - 1.e-6f)
					{
						if (State.Split)
						{
							State.Start = State.Middle;
							State.Window -= State.Split;
						}
						State.Middle = Event.Distance;
						State.Split = State.Window;
					}
					break;
				}
			}
		}
		State.Progress = State.Start - Event.Distance;
		const bool Stalled = State.Age * Sample.Step >= 1.5f - 1.e-6f && State.Window * Sample.Step >= 0.5f - 1.e-6f &&
			State.Progress < 0.005f && Entry.Origin.CorrectionSpeed > 0.5f;
		State.Candidate = Stalled && std::abs(Entry.Origin.RelativeNormalSpeed) < 0.05f && State.Opposing >= 0;
		State.OtherBodyCandidate = Stalled && State.OtherBodyOpposing >= 0 && Entry.Impulse.Normal > 0.f;
	}
}

void CarCollisionDebug::Finish(CCar& Car, float Step)
{
	const int Mode = ph_console::CarCollisionDebug();
	if (!Mode && Car.CollisionTrace && (Car.CollisionTrace->Count || Car.CollisionTrace->Output))
	{
		return; // Let UpdateCL drain the tail and close the capture.
	}
	if (!Mode || !Car.OwnerActor() || !Car.OwnerActor()->IsMyCamera() || !Car.PPhysicsShell() || Step <= 0.f)
	{
		Car.CollisionTrace.reset();
		return;
	}
	Frame& Sample = Current(Car);
	auto& Trace = *Car.CollisionTrace;
	const u64 Number = Sample.Number;
	const Frame& Previous = Trace.History[(Number + Capacity - 1) % Capacity];
	Sample.Step = Step;
	Sample.File = Mode == 3;
	for (auto& Entry : Sample.Hits)
	{
		if (!Entry.Accepted)
		{
			continue;
		}
		Entry.Impulse = CPHContact::DebugImpulse(Entry.Origin.SolveSlot);
		Entry.Origin.SolveSlot = 0;
		for (size_t I = 0; I < Sample.Hits.size(); ++I)
		{
			const auto& Other = Sample.Hits[I];
			if (!Other.Accepted || Entry.Origin.Geometry == Other.Origin.Geometry || Entry.Origin.OtherBody != Other.Origin.OtherBody)
			{
				continue;
			}
			const float Dot = Entry.Normal.dotproduct(Other.Normal);
			if (Dot <= -0.95f && Dot < Entry.OppositeDot)
			{
				Entry.Opposite = int(I);
				Entry.OppositeDot = Dot;
				Fvector Arm;
				Arm.crossproduct(Other.Point - Entry.Point, Entry.Normal);
				Entry.Lever = Arm.magnitude();
			}
		}
	}
	Sample.Fixes = ph_console::CollisionFixesEnabled();
	const bool Continuous = Number > 0 && Previous.Number == Number - 1 && Previous.Step == Step && Previous.Fixes == Sample.Fixes;
	if (Sample.File)
	{
		Trace.CaptureRecovery(Car, Sample, Previous, Continuous && Previous.File);
	}
	Sample.Velocity = Car.GetVelocity();
	Sample.Comparable = Continuous && !Sample.Dropped && !Previous.Dropped;
	if (Sample.Comparable)
	{
		const auto AcceptedCount = [](const Frame& State)
		{
			return int(std::count_if(State.Hits.begin(), State.Hits.end(), [](const Hit& Point) { return Point.Accepted; }));
		};
		Sample.ContactCountChange = AcceptedCount(Sample) - AcceptedCount(Previous);
		for (auto& Entry : Sample.Hits)
		{
			if (!Entry.Accepted || Entry.Dynamic || Entry.Bone == BI_NONE || (!Entry.Wheel && Entry.Origin.TriangleId == u32(-1)))
			{
				continue;
			}
			// Match spatially, not by output slot: clipping can reorder endpoints.
			const Hit* Nearest = nullptr;
			float Best = 0.25f; // squared distance, 0.5 m
			for (const auto& Old : Previous.Hits)
			{
				if (Old.Accepted && !Old.Dynamic && Old.Bone == Entry.Bone && Old.Wheel == Entry.Wheel &&
					(Entry.Wheel || Old.Origin.TriangleId == Entry.Origin.TriangleId))
				{
					const float Distance = Entry.Point.distance_to_sqr(Old.Point);
					if (Distance < Best)
					{
						Best = Distance;
						Nearest = &Old;
					}
				}
			}
			if (Nearest)
			{
				Entry.NormalChange = rad2deg(std::acos(std::clamp(Entry.Normal.dotproduct(Nearest->Normal), -1.f, 1.f)));
			}
		}
	}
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
	if (Mode >= 2)
	{
		Trace.Queue(Sample);
		return;
	}
	if (Sample.Trigger && (!Trace.HasDump || Number - Trace.LastDump >= 30))
	{
		Trace.HasDump = true;
		Trace.LastDump = Number;
		Trace.Tail = Number + 5;
		for (u64 I = Number >= Capacity ? Number - Capacity + 1 : 0; I < Number; ++I)
		{
			const Frame& Past = Trace.History[I % Capacity];
			if (Past.Number == I)
			{
				Trace.Queue(Past);
			}
		}
	}
	if (Trace.HasDump && Number <= Trace.Tail)
	{
		Trace.Queue(Sample, Number == Trace.LastDump ? Step : 0.f);
	}
}
#endif
