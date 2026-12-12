#pragma once

extern int g_Dx9ParallelGraph;
extern int g_MuInstancing;
extern float r_ssaGLOD_start, r_ssaGLOD_end;

// The worker owns the static queues until the primary thread has submitted the dynamic graph.
// No D3D9 state, projector or model lighting callbacks run on the worker.
class CameraGraphDX9 final
{
	CRender& Renderer;
	xr_task_group Tasks;
	bool Pending = false;
	R_dsgraph::StaticGraphCapture* Forward = nullptr;

	template <typename Queue>
	static void Append(Queue& Destination, Queue& Source)
	{
		for (const auto& Node : Source)
		{
			Destination.insertInAnyWay(Node.key, Node.val);
		}
		Source.clear();
	}

	void Publish(R_dsgraph::StaticGraphCapture& Graph)
	{
		for (u32 Priority = 0; Priority < 2; ++Priority)
		{
			for (u32 Pass = 0; Pass < SHADER_PASSES_MAX; ++Pass)
			{
				auto& Source = Graph.mapNormalPasses[Priority][Pass];
				if (Source.size())
				{
					auto& Destination = Renderer.mapNormalPasses[Priority][Pass];
					VERIFY(!Destination.size());
					Destination.swap(Source);
				}
			}
		}
		Append(Renderer.mapSorted, Graph.mapSorted);
		Append(Renderer.mapLOD, Graph.mapLOD);
		Append(Renderer.mapDistort, Graph.mapDistort);
#if RENDER == R_R2
		Append(Renderer.mapWmark, Graph.mapWmark);
		Append(Renderer.mapEmissive, Graph.mapEmissive);
#endif
		Renderer.counter_S += Graph.StaticCount;
	}

public:
	CameraGraphDX9(CRender& Owner, CSector* SingleSector, bool Parallel) : Renderer(Owner)
	{
		if (!psDeviceFlags.test(rsDrawStatic))
		{
			return;
		}
		if (SingleSector)
		{
			Renderer.set_Frustum(&Renderer.ViewBase);
		}
		else if (!PortalTraverser.r_sectors.empty())
		{
			auto& Views = static_cast<CSector*>(PortalTraverser.r_sectors.back())->r_frustums;
			if (!Views.empty())
			{
				Renderer.set_Frustum(&Views.back());
			}
		}
		bool Available = g_Dx9ParallelGraph && !Renderer.val_feedback;
		// Only swap into empty passes. Preserve pending work from other camera submissions.
		for (auto& Priority : Renderer.mapNormalPasses)
		{
			for (auto& Pass : Priority)
			{
				if (Pass.size())
				{
					Available = false;
				}
			}
		}
		Pending = Parallel && Available;
#if RENDER == R_R2
		auto& Saved = Renderer.ForwardCamera;
		if (!Parallel && Saved && Saved->Ready)
		{
			if (Available && Saved->Graph.Frame == Device.dwFrame &&
				Saved->Sector == Renderer.pLastSector && Saved->Graph.Options.Distortion == bool(Renderer.o.distortion) &&
				std::memcmp(&Saved->Transform, &Device.mFullTransform, sizeof(Fmatrix)) == 0 &&
				(SingleSector || Saved->Portals == PortalTraverser.CrossedPortals))
			{
				PROF_EVENT("Render.StaticScene.ForwardReuse");
				Publish(Saved->Graph);
				Saved->Ready = false;
				return;
			}
			Saved.reset();
		}
#endif
		auto Collect = [this, SingleSector]
		{
			PROF_EVENT("Render.StaticScene.BuildGraph");
			auto Add = [this](CSector* Sector, CFrustum& View)
			{
				if (Pending)
				{
					Renderer.CaptureStaticRoot(Sector->root(), View, Renderer.CameraGraph, Forward);
				}
				else
				{
					Renderer.set_Frustum(&View);
					Renderer.add_Geometry(Sector->root());
				}
			};
			if (SingleSector)
			{
				Add(SingleSector, Renderer.ViewBase);
				return;
			}
			for (auto* Entry : PortalTraverser.r_sectors)
			{
				auto* Sector = static_cast<CSector*>(Entry);
				for (auto& Frustum : Sector->r_frustums)
				{
					Add(Sector, Frustum);
				}
			}
		};
		if (!Pending)
		{
			Collect();
			return;
		}
		Renderer.PrepareCameraGraph();
#if RENDER == R_R2
		// The second pass uses this frame's camera. Never retain unconsumed queues across frames.
		if (!Saved || Saved->Ready)
		{
			Saved.emplace();
		}
		Saved->Sector = Renderer.pLastSector;
		Saved->Transform = Device.mFullTransform;
		Saved->Portals = PortalTraverser.CrossedPortals;
		Forward = &Saved->Graph;
		Forward->Frame = Device.dwFrame;
		Forward->StaticCount = 0;
		Forward->Options = Renderer.CameraGraph.Options;
		Forward->Options.PassMask[0] = false;
		Forward->Options.PassMask[1] = true;
		Forward->Options.PassMask[2] = false;
		Forward->Options.Distortion = Renderer.o.distortion_enabled;
		Tasks.run(Collect);
#else
		Tasks.run([this, Collect, Mu = g_MuInstancing, Start = r_ssaGLOD_start, End = r_ssaGLOD_end]
		{
			Collect();
			if (Mu)
			{
				Renderer.CameraGraph.PrepareMuBatches(Start, End);
			}
		});
#endif
	}

	void Finish()
	{
		if (!Pending)
		{
			return;
		}
		{
			PROF_EVENT("Render.StaticScene.Join");
			Tasks.wait();
		}
		Pending = false;
		Publish(Renderer.CameraGraph);
#if RENDER == R_R2
		Renderer.ForwardCamera->Ready = true;
#endif
	}

	~CameraGraphDX9()
	{
		Finish();
	}
};
