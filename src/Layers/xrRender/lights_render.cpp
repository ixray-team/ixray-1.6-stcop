#include "stdafx.h"
#include "../../xrEngine/xr_object.h"
#include "FBasicVisual.h"
#include "SkeletonCustom.h"
#include <algorithm>
#if RENDER == R_R4
#include <optional>
#include <span>
#endif

bool light::HasDecorativeCasters() const
{
	return std::ranges::any_of(decor_object, [](CObject* Object) { return Object && !Object->getDestroy(); });
}

#if RENDER == R_R4
static std::optional<u32> CountUnshadowedLight(const light* Candidate)
{
	if (!Candidate)
	{
		return 0u;
	}
	const auto& Light = *Candidate;
	if (!Light.flags.bOccq || Light.flags.bHudMode)
	{
		return 1u;
	}
	if (Light.vis.pending)
	{
		return std::nullopt;
	}
	return u32(Light.vis.visible);
}

static bool CollectVisibleUnshadowed(std::span<light* const> Source, xr_vector<light*>& Visible)
{
	for (auto* Light : Source)
	{
		const auto Count = CountUnshadowedLight(Light);
		if (!Count)
		{
			return false;
		}
		if (*Count)
		{
			Visible.push_back(Light);
		}
	}
	return true;
}

void CRender::PrepareNormalLightPages(bool DrawSun)
{
	const bool HasShadows = !LP_normal.v_shadowed.empty();
	if (PreparedNormalShadowFrame == Device.dwFrame || !g_SpotLightRecording ||
		(HasShadows && (g_SpotShadowRecordingMode != 2 || !SpotShadowRecorder || !SpotShadowRecorder->IsLayoutReady())) ||
		(!HasShadows && LP_normal.v_point.empty() && LP_normal.v_spot.empty()))
	{
		return;
	}
	PROF_EVENT("Render.SpotLight.PrepareNormal");
	xr_vector<light*> Ordered = LP_normal.v_shadowed;
	for (const auto* Light : Ordered)
	{
		if (Light->flags.bHudMode || (Light->flags.bOccq && Light->vis.pending))
		{
			return;
		}
	}
	std::erase_if(Ordered, [](const light* Light) { return Light->flags.bOccq && !Light->vis.visible; });
	for (auto* Light : Ordered)
	{
		auto* Graph = Subspaces.GetSpot(Light->SpatialComponent.get());
		if (!Graph)
		{
			return;
		}
		Light->SetShadowMapSize(Graph->TileSize);
	}
	if (HasShadows && !SpotShadowRecorder->TryApplyLayout(Ordered))
	{
		return;
	}
	LP_normal.v_shadowed = std::move(Ordered);
	PreparedNormalShadowFrame = Device.dwFrame;
	NormalSpotPlans.clear();
	NormalTailPlan.reset();
	if (!Target->BeginSpotLightPages(*this))
	{
		return;
	}
	auto Source = std::span(LP_normal.v_shadowed);
	auto Points = std::span(LP_normal.v_point);
	auto Spots = std::span(LP_normal.v_spot);
	u32 Marker = Target->FirstNormalLightMarker(DrawSun);
	while (!Source.empty())
	{
		const u32 PageId = Source.back()->vis.smap_ID;
		auto End = std::find_if(Source.rbegin(), Source.rend(), [PageId](const light* Light) { return Light->vis.smap_ID != PageId; });
		const auto Page = Source.last(End - Source.rbegin());
		auto* Point = Points.empty() ? nullptr : Points.back();
		auto* Spot = Spots.empty() ? nullptr : Spots.back();
		const auto PointCount = CountUnshadowedLight(Point);
		const auto SpotCount = CountUnshadowedLight(Spot);
		if (!PointCount || !SpotCount)
		{
			break;
		}
		xr_array<light*, 2> Leading{};
		u32 Count = 0;
		if (*PointCount)
		{
			Leading[Count++] = Point;
		}
		if (*SpotCount)
		{
			Leading[Count++] = Spot;
		}
		if (PageId >= NormalSpotPlans.size())
		{
			NormalSpotPlans.resize(PageId + 1);
		}
		NormalSpotPlans[PageId] = Target->AddSpotLightPage(*this, Page, Marker, std::span(Leading).first(Count));
		for (const auto* Light : Page)
		{
			auto* Graph = Subspaces.GetSpot(Light->SpatialComponent.get());
			Count += Graph->mapNormalPasses[0][0].size() || Graph->MatrixPasses[0][0].size() ||
				Graph->mapNormalPasses[1][0].size() || Graph->MatrixPasses[1][0].size() || Graph->mapSorted.size();
		}
		for (u32 Index = 0; Index < Count; ++Index)
		{
			Marker = Marker + 2 > 255 ? 5 : Marker + 2;
		}
		Source = Source.first(Source.size() - Page.size());
		Points = Points.first(Points.size() - u32(Point != nullptr));
		Spots = Spots.first(Spots.size() - u32(Spot != nullptr));
	}
	if (Source.empty() && (!Points.empty() || !Spots.empty()))
	{
		xr_vector<light*> Visible;
		Visible.reserve(Points.size() + Spots.size());
		if (CollectVisibleUnshadowed(Points, Visible) && CollectVisibleUnshadowed(Spots, Visible))
		{
			NormalTailPlan = Target->AddSpotLightPage(*this, {}, Marker, Visible);
		}
	}
	Target->SubmitSpotLightPages();
}

const SubspaceCapture::Graph* CRender::GetSpotShadowGraph(const light& Light)
{
	return Light.flags.bHudMode ? nullptr : Subspaces.GetSpot(Light.SpatialComponent.get());
}

void CRender::QueueLightShadows(const light_Package& Package)
{
	if (!Subspaces.CanQueueViews())
	{
		return;
	}
	PROF_EVENT("Render.LightShadows.Queue");
#if defined(IXRAY_PROFILER)
	static const bool TraceLod = std::strstr(Core.Params, "-optick_spot_lod") != nullptr;
	if (TraceLod && Optick::IsActive(Optick::Mode::TAGS))
	{
		static bool CameraLogged = false;
		if (!CameraLogged)
		{
			CameraLogged = true;
			const auto& P = Device.vCameraPosition;
			const auto& D = Device.vCameraDirection;
			const auto& N = Device.vCameraTop;
			Msg("~ [spot-lod] camera %.6f %.6f %.6f direction %.6f %.6f %.6f up %.6f %.6f %.6f",
				P.x, P.y, P.z, D.x, D.y, D.z, N.x, N.y, N.z);
			xrLogger::FlushLog();
		}
	}
#endif
	const auto Options = GetShadowSubspaceOptions(ps_r2_ls_flags_ext.test(R4FLAG_TSHDOWS));
	for (const auto* Light : Package.v_shadowed)
	{
		if (Light->flags.bHudMode || !Light->SpatialComponent ||
			(Light->flags.bOccq && !Light->vis.pending && !Light->vis.visible && Device.dwFrame < Light->vis.frame2test))
		{
			continue;
		}
		const u32 Size = Light->GetShadowMapSize();
		const Fmatrix Projection = Target->GetSpotShadowRasterProjection(Light->X.S.project, Size);
		Fmatrix Transform;
		Transform.mul(Projection, Light->X.S.view);
		auto* Graph = QueueSubspace(SubspaceCapture::ViewType::Spot, 0, Light->SpatialComponent->sector,
			Transform, Light->position, Options, Light->SpatialComponent);
		Graph->Decorative = Light->HasDecorativeCasters();
		Graph->View = Light->X.S.view;
		Graph->Projection = Light->X.S.project;
		Graph->TileSize = Size;
		SealSubspace(Graph);
	}
}
#endif

void	CRender::render_lights	(light_Package& LP)
{
#if RENDER == R_R4
	const bool ShadowLayoutReady = &LP == &LP_normal && PreparedNormalShadowFrame == Device.dwFrame;
	if (!ShadowLayoutReady)
#endif
	//////////////////////////////////////////////////////////////////////////
	// Refactor order based on ability to pack shadow-maps
	// 1. calculate area + sort in descending order
	// const	u16		smap_unassigned		= u16(-1);
	{
		PROF_EVENT("vis_update");
		xr_vector<light*>&	source			= LP.v_shadowed;
		for (u32 it=0; it<source.size(); it++)
		{
			light*	L		= source[it];
			if (L->flags.bOccq)
			{
				L->vis_update();
			}
			if ((L->flags.bOccq && !L->vis.visible) || (!L->flags.bHudMode && !L->SpatialComponent))
			{
				source.erase(source.begin() + it);
				--it;
				continue;
			}
			if (!L->flags.bHudMode)
			{
#if RENDER == R_R4
				const auto* Prepared = GetSpotShadowGraph(*L);
				if (Prepared)
				{
					L->SetShadowMapSize(Prepared->TileSize);
					continue;
				}
#endif
				L->optimize_smap_size();
			}
		}
	}

	// 2. refactor - infact we could go from the backside and sort in ascending order
#if RENDER == R_R4
	if (!ShadowLayoutReady && (&LP != &LP_normal || !SpotShadowRecorder || !SpotShadowRecorder->TryApplyLayout(LP.v_shadowed)))
#endif
	{
		PROF_EVENT("PHASE_SORT");
		xr_vector<light*>&		source		= LP.v_shadowed;
		xr_vector<light*>		refactored	;
		refactored.reserve		(source.size());
		u32						total		= (u32)source.size();

		for		(u16 smap_ID=0; refactored.size()!=total; smap_ID++)
		{
			LP_smap_pool.initialize	(RImplementation.o.smapsize);
			std::sort				(source.begin(),source.end(),[](light* _1, light* _2){return _1->X.S.size>_2->X.S.size;});
			for	(u32 test=0; test<source.size(); test++)
			{
				light*	L	= source[test];
				SMAP_Rect	R;
				if		(LP_smap_pool.push(R,L->X.S.size))	{
					// OK
					L->X.S.posX			= R.min.x;
					L->X.S.posY			= R.min.y;
					L->vis.smap_ID		= smap_ID;
					refactored.push_back(L);
					source.erase		(source.begin()+test);
					test				--;
				}
			}
		}

		// save (lights are popped from back)
		std::reverse	(refactored.begin(),refactored.end());
		LP.v_shadowed	= refactored;
	}
	{
		PROF_EVENT("SHADOWED_LIGHTS");
		//////////////////////////////////////////////////////////////////////////
		// sort lights by importance???
		// while (has_any_lights_that_cast_shadows) {
		//		if (has_point_shadowed)		->	generate point shadowmap
		//		if (has_spot_shadowed)		->	generate spot shadowmap
		//		switch-to-accumulator
		//		if (has_point_unshadowed)	-> 	accum point unshadowed
		//		if (has_spot_unshadowed)	-> 	accum spot unshadowed
		//		if (was_point_shadowed)		->	accum point shadowed
		//		if (was_spot_shadowed)		->	accum spot shadowed
		//	}
		//	if (left_some_lights_that_doesn't cast shadows)
		//		accumulate them
		while (!LP.v_shadowed.empty())
		{
			// if (has_spot_shadowed)
			xr_vector<light*>	L_spot_s;
			L_spot_s.reserve(LP.v_shadowed.size());
			stats.s_used++;

			// generate spot shadowmap
#if RENDER == R_R4 && defined(IXRAY_PROFILER)
			OPTICK_PUSH("Render.SpotShadow.AtlasPage");
			const u32 CallsBefore = RCache.stat.calls;
			OPTICK_TAG("LP_normal", int(&LP == &LP_normal));
#endif
			xr_vector<light*>& source = LP.v_shadowed;
			light* L = source.back();
			u16 sid = L->vis.smap_ID;
#if RENDER == R_R4
			std::optional<SpotLightRecording::PagePlan> SpotPlan;
			xr_array<light*, 2> LeadingLights{};
			u32 LeadingCount = 0;
			if (&LP == &LP_normal && g_SpotLightRecording)
			{
				const auto PointCount = CountUnshadowedLight(LP.v_point.empty() ? nullptr : LP.v_point.back());
				const auto SpotCount = CountUnshadowedLight(LP.v_spot.empty() ? nullptr : LP.v_spot.back());
				if (PointCount && SpotCount)
				{
					if (*PointCount)
					{
						LeadingLights[LeadingCount++] = LP.v_point.back();
					}
					if (*SpotCount)
					{
						LeadingLights[LeadingCount++] = LP.v_spot.back();
					}
					if (ShadowLayoutReady && (!NormalSpotPlans.empty() || NormalTailPlan))
					{
						if (sid < NormalSpotPlans.size())
						{
							SpotPlan = NormalSpotPlans[sid];
						}
					}
					else
					{
						const auto PageEnd = std::find_if(source.rbegin(), source.rend(), [sid](const light* Light) { return Light->vis.smap_ID != sid; });
						const auto Page = std::span(source).last(PageEnd - source.rbegin());
						SpotPlan = Target->PrepareSpotLightPage(*this, Page, Target->dwLightMarkerID,
							std::span(LeadingLights).first(LeadingCount));
					}
				}
			}
			const auto* Playback = &LP == &LP_normal && SpotShadowRecorder ?
				SpotShadowRecorder->TryExecute(sid) : nullptr;
			if (!Playback)
#endif
			{
				GPU_EVENT(SpotShadowAtlasClear);
				Target->phase_smap_spot_clear();
			}

			while (!source.empty())
			{
				L = source.back();
				if (L->vis.smap_ID != sid)
					break;

				source.pop_back();
#if RENDER == R_R4
				auto* Geometry = L->flags.bHudMode ? nullptr : Subspaces.GetSpot(L->SpatialComponent.get());
#endif
				if (L->flags.bOccq && !L->flags.bHudMode)
					Lights_LastFrame.push_back(L);

				// render
				phase = PHASE_SMAP;
				r_pmask(true, /*!!RImplementation.o.Tshadows*/ps_r2_ls_flags_ext.test(R4FLAG_TSHDOWS));

#if RENDER == R_R4
				std::optional<SubspaceCapture::Graph> ImmediateGraph;
				if (!Geometry && !L->flags.bHudMode)
				{
					ImmediateGraph.emplace();
					ImmediateGraph->Type = SubspaceCapture::ViewType::Spot;
				}
				SubspaceCapture::GraphScope Scope(*this, ImmediateGraph ? &*ImmediateGraph : Geometry);
				SubspaceCapture::ApplyPortals(Geometry);
				const Fmatrix ShadowProjection = Geometry ? Target->GetSpotShadowRasterProjection(Geometry->Projection, L->X.S.size)
					: Target->GetSpotShadowRasterProjection(*L);
				const Fmatrix& ShadowView = Geometry ? Geometry->View : L->X.S.view;
#else
				const Fmatrix& ShadowProjection = L->X.S.project;
				const Fmatrix& ShadowView = L->X.S.view;
				PROF_EVENT("SHADOWED_LIGHTS_RENDER_SUBSPACE");
#endif
				bool decorative_light = L->flags.bHudMode || L->HasDecorativeCasters();
#if RENDER == R_R4
				if (Geometry)
				{
					decorative_light = Geometry->Decorative;
				}
				else if (!L->flags.bHudMode)
#else
				if (!L->flags.bHudMode)
#endif
				{
					if (decorative_light)
					{
						RImplementation.marker++;
						RImplementation.set_Object(nullptr);
						for (auto* Object : L->decor_object)
						{
							if (Object && !Object->getDestroy())
							{
								Object->renderable_Render();
							}
						}
					}
					else
					{
						r_dsgraph_render_subspace(L->SpatialComponent->sector, L->X.S.combine, L->position, true, false, L->ignore_object);
					}
				}
#if RENDER != R_R4
				if (L->flags.bHudMode)
				{
					L_spot_s.push_back(L);
				}
#endif

				if (L->flags.bOccq && !L->flags.bHudMode)
					L->svis.begin();

				bool bNormal = mapNormalPasses[0][0].size() || mapMatrixPasses[0][0].size();
				bool bSpecial = mapNormalPasses[1][0].size() || mapMatrixPasses[1][0].size() || mapSorted.size();
				if (bNormal || bSpecial)
				{
					GPU_EVENT(SpotShadowTile);
					stats.s_merged++;
					L_spot_s.push_back(L);
					Target->phase_smap_spot(L);
					RCache.set_xform_world(Fidentity);
					RCache.set_xform_view(ShadowView);
					RCache.set_xform_project(ShadowProjection);
#if RENDER == R_R4
					const SpotShadowRecording::TilePlayback* Recorded = nullptr;
					if (Playback)
					{
						const auto Entry = Playback->find(L);
						if (Entry != Playback->end())
						{
							Recorded = &Entry->second;
						}
					}
					const auto* Groups = Recorded ? &Recorded->Groups : nullptr;
					bool Profile = false;
#if defined(IXRAY_PROFILER)
					Profile = &LP == &LP_normal && g_SpotShadowOpaqueProfile && Optick::IsActive(Optick::Mode::TAGS);
#endif
					if (Recorded && Recorded->HasDeferredMatrix())
					{
						CScopeTimer Timer(Device.Statistic->RenderDUMP);
						{
							PROF_EVENT("Render.SpotShadow.ImmediateOpaque");
							DrawStaticPasses(mapNormalPasses[0], false, &Groups->Static, Profile);
						}
						const bool Executed = SpotShadowRecorder->TryExecuteMatrix(*Recorded);
						if (!Executed || !Groups->MatrixComplete)
						{
							PROF_EVENT("Render.SpotShadow.ImmediateOpaque");
							DrawMatrixPasses(0, false, Executed ? &Groups->Matrix : nullptr, Profile);
						}
					}
					else if (!Groups || !Groups->StaticComplete || !Groups->MatrixComplete)
					{
						PROF_EVENT("Render.SpotShadow.ImmediateOpaque");
						r_dsgraph_render_graph(0, true, Groups, Profile);
					}
#else
					r_dsgraph_render_graph(0);
#endif

					if (ps_r2_ls_flags.test(R2FLAG_LIGHTS_DETAILS) && psDeviceFlags.is(rsDetails) &&
						Details &&
						Details->dtFS &&
						L->flags.bShadow && !decorative_light && L->SpatialComponent->sphere.P.distance_to_sqr(RDEVICE.vCameraPosition) < _sqr(40.f))
					{
#if RENDER == R_R4
						// Match the visibility test in hw_Render_dump before binding either wave.
						if (SectorsCount() > 1 && (!pOutdoorSector || PortalTraverser.i_marker != pOutdoorSector->r_marker))
						{
							PROF_EVENT("Render.SpotShadow.DetailsIndoor");
							GRHI->StateManager->SetCullMode(ERHI_CULLMODE::BACK);
						}
						else if (&LP != &LP_normal || !SpotShadowRecorder || !SpotShadowRecorder->TryExecuteDetails(*L))
#endif
						{
							PROF_EVENT("Render.SpotShadow.Details");
#if RENDER == R_R4 && defined(IXRAY_PROFILER)
							OPTICK_TAG("LP_normal", int(&LP == &LP_normal));
#endif
							Details->hw_Render(L);
						}
					}

					L->X.S.transluent = false;
					if (bSpecial)
					{
						L->X.S.transluent = true;
						Target->phase_smap_spot_tsh(L);

						{
							PROF_EVENT("SHADOWED_LIGHTS_RENDER_GRAPH");
							r_dsgraph_render_graph(1); // normal level, secondary priority
						}

						{
							PROF_EVENT("SHADOWED_LIGHTS_RENDER_SORTED");
							r_dsgraph_render_sorted(); // strict-sorted geoms
						}
					}
				}
				else
				{
#if RENDER == R_R4
					// An empty tile contains clear depth. The light still illuminates its volume.
					L->X.S.transluent = false;
					L_spot_s.push_back(L);
#else
					stats.s_finalclip++;
#endif
				}

				if (L->flags.bOccq && !L->flags.bHudMode)
					L->svis.end();
				r_pmask(true, false);
			}
#if RENDER == R_R4 && defined(IXRAY_PROFILER)
			OPTICK_TAG("Atlas page", u32(sid));
			OPTICK_TAG("Draws", RCache.stat.calls - CallsBefore);
			OPTICK_POP();
#endif
			u32 FirstImmediateSpot = 0;
			{
				PROF_EVENT("UNSHADOWED_LIGHTS");
				Target->phase_accumulator();
#if RENDER == R_R4
				bool ExecutedLeading = false;
				if (SpotPlan && SpotPlan->LeadingLights)
				{
					const auto PointCount = CountUnshadowedLight(LP.v_point.empty() ? nullptr : LP.v_point.back());
					const auto SpotCount = CountUnshadowedLight(LP.v_spot.empty() ? nullptr : LP.v_spot.back());
					if (PointCount && SpotCount && *PointCount + *SpotCount == LeadingCount &&
						(!*PointCount || LP.v_point.back() == LeadingLights[0]) &&
						(!*SpotCount || LP.v_spot.back() == LeadingLights[*PointCount]))
					{
						const u32 Executed = Target->TryExecuteSpotLightPage(*this, *SpotPlan, L_spot_s, std::span(LeadingLights).first(LeadingCount));
						if (Executed)
						{
							if (!LP.v_point.empty())
							{
								LP.v_point.pop_back();
							}
							if (!LP.v_spot.empty())
							{
								LP.v_spot.pop_back();
							}
							FirstImmediateSpot = Executed - LeadingCount;
							ExecutedLeading = true;
						}
					}
				}
				if (!ExecutedLeading)
#endif
				{
					{
						PROF_EVENT("POINT_LIGHTS");

						if (!LP.v_point.empty())
						{
							light* L_ = LP.v_point.back();
							LP.v_point.pop_back();

							if (L_->flags.bOccq && !L_->flags.bHudMode)
							{
								L_->vis_update();
								if (L_->vis.visible)
								{
									Target->accum_point(L_);
								}
							}
							else
							{
								Target->accum_point(L_);
							}
						}
					}

					{
						PROF_EVENT("SPOT_LIGHTS");

						if (!LP.v_spot.empty())
						{
							light* L_ = LP.v_spot.back();
							LP.v_spot.pop_back();
							if (L_->flags.bOccq && !L_->flags.bHudMode)
							{
								L_->vis_update();
								if (L_->vis.visible)
								{
									Target->accum_spot(L_);
								}
							}
							else
							{
								Target->accum_spot(L_);
							}
						}
					}
				}
			}

			if (!L_spot_s.empty())
			{
				PROF_EVENT("ACCUM_SPOT");
				for (u32 it = FirstImmediateSpot; it < L_spot_s.size(); it++)
				{
#if RENDER == R_R4
					if (SpotPlan && !SpotPlan->LeadingLights && SpotPlan->ShadowOffset == it)
					{
						if (const u32 Executed = Target->TryExecuteSpotLightPage(*this, *SpotPlan, std::span(L_spot_s).subspan(it)))
						{
							it += Executed - 1;
							continue;
						}
					}
#endif
					Target->accum_spot(L_spot_s[it]);
					if (ps_r2_ls_flags.is(R2FLAG_VOLUMETRIC_LIGHTS))
					{
#ifdef USE_DX11
						Target->accum_volumetric_lv(L_spot_s[it]);
#else
						Target->accum_volumetric(L_spot_s[it]);
#endif
					}
				}

				L_spot_s.clear();
			}
		}
	}
#if RENDER == R_R4
	if (ShadowLayoutReady && NormalTailPlan)
	{
		PROF_EVENT("Render.SpotLight.Tail");
		xr_vector<light*> Visible;
		Visible.reserve(LP.v_point.size() + LP.v_spot.size());
		if (CollectVisibleUnshadowed(LP.v_point, Visible) && CollectVisibleUnshadowed(LP.v_spot, Visible) &&
			Target->TryExecuteSpotLightPage(*this, *NormalTailPlan, {}, Visible))
		{
			LP.v_point.clear();
			LP.v_spot.clear();
		}
	}
#endif
	{
		PROF_EVENT("POINT_LIGHTS_ACCUM");
		if (!LP.v_point.empty())
		{
			xr_vector<light*>& Lvec = LP.v_point;
			for (u32 pid = 0; pid < Lvec.size(); pid++)
			{
				if (Lvec[pid]->flags.bOccq && !Lvec[pid]->flags.bHudMode)
				{
					Lvec[pid]->vis_update();
					if (Lvec[pid]->vis.visible)
						Target->accum_point(Lvec[pid]);
				}
				else
				{
					Target->accum_point(Lvec[pid]);
				}
			}
			Lvec.clear();
		}
	}
	{
		PROF_EVENT("SPOT_LIGHTS_ACCUM");
		if (!LP.v_spot.empty())
		{
			xr_vector<light*>& Lvec = LP.v_spot;
			for (u32 pid = 0; pid < Lvec.size(); pid++)
			{
				if (Lvec[pid]->flags.bOccq && !Lvec[pid]->flags.bHudMode)
				{
					Lvec[pid]->vis_update();
					if (Lvec[pid]->vis.visible)
						Target->accum_spot(Lvec[pid]);
				}
				else
				{
					Target->accum_spot(Lvec[pid]);
				}
			}
			Lvec.clear();
		}
	}
}
