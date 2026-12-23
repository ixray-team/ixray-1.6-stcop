#include "stdafx.h"
#include "DetailManager.h"

static CFrustum CreateDetailFrustum(const Fmatrix& CameraView, float Fov, float Aspect, float Near, float Far)
{
	Fmatrix Projection, FullTransform;
	Projection.build_projection(deg2rad(Fov), Aspect, Near, Far);
	FullTransform.mul(Projection, CameraView);
	CFrustum View;
	View.CreateFromMatrix(FullTransform, FRUSTUM_P_LRTB + FRUSTUM_P_FAR);
	return View;
}

#if RENDER == R_R4 && !defined(_EDITOR)
#include "../../xrCore/Platform/PlatformAPI.h"
#include <bit>
#include <thread>
#endif

#if (RENDER == R_R4 || RENDER == R_R1) && !defined(_EDITOR)
static EFC_Visible ClassifyDetailFog(const Fvector& Camera, const Fbox& Box, float DistanceSquared)
{
	if (!Box.is_valid())
	{
		return fcvPartial;
	}
	const Fvector FarthestOffset{
		std::max(std::abs(Camera.x - Box.min.x), std::abs(Camera.x - Box.max.x)),
		std::max(std::abs(Camera.y - Box.min.y), std::abs(Camera.y - Box.max.y)),
		std::max(std::abs(Camera.z - Box.min.z), std::abs(Camera.z - Box.max.z))
	};
	if (FarthestOffset.square_magnitude() < DistanceSquared)
	{
		return fcvFully;
	}
	const Fvector Nearest{
		std::clamp(Camera.x, Box.min.x, Box.max.x),
		std::clamp(Camera.y, Box.min.y, Box.max.y),
		std::clamp(Camera.z, Box.min.z, Box.max.z)
	};
	return Camera.distance_to_sqr(Nearest) < DistanceSquared ? fcvPartial : fcvNone;
}
#endif

#if RENDER == R_R4 && !defined(_EDITOR)
class CDetailManager::UpdateWorker
{
	enum class State : u8
	{
		Ready,
		Pending,
		Stopped
	};

	struct Release
	{
		void operator()(IUnknown* Resource) const { Resource->Release(); }
	};

	std::unique_ptr<ID3D11DeviceContext, Release> Context;
	std::unique_ptr<ID3D11CommandList, Release> Commands;
	std::atomic<State> Work{State::Ready};
	CHOM::StaticView Occlusion;
	CRandom VisibilityRandom;
	u32 Frame = u32(-1);
	Fvector Camera;
	Fmatrix CameraView;
	float Fov = 0.f;
	float Aspect = 0.f;
	float Near = 0.f;
	float FogFar = 0.f;
	float SsaDiscard = 0.0f;
	bool FastDetails = false;
	CDetailManager* Manager = nullptr;
	std::jthread Thread;

public:
	UpdateWorker()
	{
		ID3D11DeviceContext* Deferred = nullptr;
		if (SUCCEEDED(RDevice->CreateDeferredContext(0, &Deferred)))
		{
			Context.reset(Deferred);
		}
		Thread = std::jthread([this] { Run(); });
	}

	~UpdateWorker()
	{
		Wait();
		Work.store(State::Stopped, std::memory_order_release);
		Work.notify_one();
	}

	void Wait() { Work.wait(State::Pending, std::memory_order_acquire); }

	bool CanSubmit() const
	{
		if (Work.load(std::memory_order_acquire) != State::Ready)
		{
			PROF_EVENT("Render.Details.UsePrevious");
			return false;
		}
		return Frame != Device.dwFrame;
	}

	void Submit(CDetailManager& Details, bool Fast, float Ssa)
	{
		extern float ps_r__detail_rnd_scale_min;
		extern float ps_r__detail_rnd_scale_max;
		Details.DetailScaleMin = ps_r__detail_rnd_scale_min;
		Details.DetailScaleMax = ps_r__detail_rnd_scale_max;
		RImplementation.HOM.CopyStaticView(Occlusion);
		Manager = &Details;
		Frame = Device.dwFrame;
		Camera = RDEVICE.vCameraPosition;
		CameraView = Device.mView;
		Fov = Device.fFOV;
		Aspect = Device.fASPECT;
		Near = Device.fViewportNear;
		FogFar = g_pGamePersistent->Environment().CurrentEnv->fog_far;
		FastDetails = Fast;
		SsaDiscard = Ssa;
		Work.store(State::Pending, std::memory_order_release);
		Work.notify_one();
	}

	bool Visible(vis_data& Visibility)
	{
		if (!Occlusion.Enabled || Frame < Visibility.hom_frame)
		{
			return true;
		}
		const bool Result = Occlusion.Visible(Visibility.box);
		Visibility.hom_frame = Frame + (Result ? VisibilityRandom.randI(10, 25) : 1);
		Visibility.hom_tested = Frame;
		return Result;
	}

	bool ExecuteUploads()
	{
		if (!Commands)
		{
			return false;
		}
		PROF_EVENT("Render.Details.ExecuteUpload");
		GPU_EVENT(DETAILS_UPLOAD_EXECUTE);
		RContext->ExecuteCommandList(Commands.get(), TRUE);
		Commands.reset();
		return true;
	}

	void Upload(CDetailManager& Details)
	{
		PROF_EVENT("UpdateBuffers");
		if (!Context)
		{
			return;
		}

		const int Key = Details.calc_key;
		bool Complete = true;
		for (auto& Model : Details.objects)
		{
			for (u32 Variant = 0; Variant < 3 && Complete; ++Variant)
			{
				const auto& Items = Model.m_items[Key][Variant];
				if (!Items.empty())
				{
					auto& Storage = Model.DetailGPUBoundBuffers[Key][Variant];
					auto& Capacity = Model.DetailBufferCapacity[Key][Variant];
					const u32 PreviousCapacity = Capacity;
					Complete = UploadBuffer(Items, Storage, Capacity);
					auto& Views = Model.InstanceBatchViews[Key][Variant];
					if (Capacity != PreviousCapacity)
					{
						Views.clear();
					}
					const size_t Batches = Model.InstanceBatches[Key][Variant].size();
					if (Complete && Batches > 1 && Views.size() < Batches)
					{
						PrepareBatchViews(*Storage.first, Batches, Views);
					}
				}
			}
			if (!Complete)
			{
				break;
			}
		}
		ID3D11CommandList* List = nullptr;
		const HRESULT Result = Context->FinishCommandList(FALSE, &List);
		if (SUCCEEDED(Result) && Complete)
		{
			Commands.reset(List);
		}
		else
		{
			std::unique_ptr<ID3D11CommandList, Release> Discard(List);
			PROF_EVENT("Render.Details.UploadFailed");
		}
	}

private:
	void PrepareBatchViews(IRHIBuffer& Buffer, size_t Count, xr_vector<CDetail::InstanceBatchView>& Views)
	{
		PROF_EVENT("Render.Details.CreateBatchViews");
		RHIShaderResourceViewDesc Desc{};
		Desc.ElementWidth = CDetail::InstanceBatchSize;
		while (Views.size() < Count)
		{
			Desc.FirstElement = u32(Views.size()) * CDetail::InstanceBatchSize;
			auto* View = GRHI->CreateShaderResourceView(&Buffer, &Desc);
			if (!View)
			{
				break;
			}
			Views.emplace_back(View);
		}
	}

	void Run()
	{
		_initialize_cpu_thread();
		Platform::SetThreadName("X-Ray Detail Update");
		PROF_THREAD("X-Ray Detail Update");
		for (;;)
		{
			const auto Current = Work.load(std::memory_order_acquire);
			if (Current == State::Stopped)
			{
				return;
			}
			if (Current != State::Pending)
			{
				Work.wait(Current, std::memory_order_acquire);
				continue;
			}
			{
				PROF_EVENT("Render.Details.Update");
				const float FogDistance = std::max(0.f, FogFar);
				const float Far = std::max(Near + EPS_L, std::min(FogDistance, dm_fade));
				const auto Frustum = CreateDetailFrustum(CameraView, Fov, Aspect, Near, Far);
				Manager->UpdateDetails(Camera, Frustum, FastDetails, SsaDiscard, _sqr(FogDistance));
			}
			Work.store(State::Ready, std::memory_order_release);
			Work.notify_all();
		}
	}

	bool UploadBuffer(const xr_vector<CDetail::SlotItem>& Items,
		std::pair<IRHIBuffer*, IRHIShaderResourceView*>& Buffer, u32& Capacity)
	{
		if (Items.size() > Capacity)
		{
			PROF_EVENT("Render.Details.GrowBuffer");
			constexpr u32 MaxCapacity = std::bit_floor(u32(-1) / u32(sizeof(CDetail::SlotItem)));
			if (Items.size() > MaxCapacity)
			{
				return false;
			}
			const u32 NewCapacity = std::bit_ceil(std::max(64u, u32(Items.size())));
			RHIBufferDesc Desc{};
			Desc.Size = NewCapacity * sizeof(CDetail::SlotItem);
			Desc.Usage = ERHI_USAGE::USAGE_DYNAMIC;
			Desc.Type = ERHI_BUFFER_TYPE::STRUCTURED;
			Desc.CPUAccessFlags = ERHI_CPU_ACCESS_FLAG::ERHI_CPU_ACCESS_FLAG_WRITE;
			Desc.StructureByteStride = sizeof(CDetail::SlotItem);
			auto* NewBuffer = GRHI->CreateBuffer(Desc, nullptr);
			if (!NewBuffer)
			{
				return false;
			}

			RHIShaderResourceViewDesc ViewDesc{};
			ViewDesc.Format = ERHI_FORMAT::UNKNOWN;
			ViewDesc.ElementWidth = NewCapacity;
			auto* NewView = GRHI->CreateShaderResourceView(NewBuffer, &ViewDesc);
			if (!NewView)
			{
				NewBuffer->Release();
				return false;
			}
			_RELEASE(Buffer.second);
			_RELEASE(Buffer.first);
			Buffer = {NewBuffer, NewView};
			Capacity = NewCapacity;
		}

		auto* Native = static_cast<ID3D11Buffer*>(GRHI->GetNativeD3D11Buffer(Buffer.first));
		D3D11_MAPPED_SUBRESOURCE Mapped{};
		if (!Native || FAILED(Context->Map(Native, 0, D3D11_MAP_WRITE_DISCARD, 0, &Mapped)))
		{
			return false;
		}
		std::memcpy(Mapped.pData, Items.data(), Items.size() * sizeof(CDetail::SlotItem));
		Context->Unmap(Native, 0);
		return true;
	}
};

CDetailManager::CDetailManager() = default;
#endif

CDetailManager::~CDetailManager() = default;

void CDetailManager::WaitForUpdate()
{
#if RENDER == R_R4 && !defined(_EDITOR)
	if (Worker)
	{
		Worker->Wait();
	}
#else
	Device.details_task.wait();
#endif
}

u32 dm_size = 24;
u32 dm_slide_window_line = 12;
u32 dm_cache_line = 49;
u32 dm_cache_size = 2401;
float dm_fade = 47.5;
u32 dm_current_size = 24;
u32 dm_current_slide_window_line = 12;
u32 dm_current_cache_line = 49;
u32 dm_current_cache_size = 2401;
float dm_current_fade = 47.5;
float ps_current_detail_density = 0.6;
float ps_current_detail_scale = 1.f;

void CDetailManager::cache_Alloc()
{
	dm_size = dm_current_size;
	dm_cache_line = dm_current_cache_line;
	dm_slide_window_line = dm_current_slide_window_line;
	dm_cache_size = dm_current_cache_size;
	dm_fade = dm_current_fade;
	ps_r__Detail_density = ps_current_detail_density;

	slide_window.resize(dm_slide_window_line, xr_vector<SlideSlot>(dm_slide_window_line));
	cache.resize(dm_cache_line, xr_vector<Slot*>(dm_cache_line));
	cache_pool.resize(dm_cache_size);
	unpacked_slots.reserve(1024);
}

void CDetailManager::cache_Free()
{
	cache_pool.clear();
	cache_pool.shrink_to_fit();
	cache.clear();
	cache.shrink_to_fit();
	slide_window.clear();
	slide_window.shrink_to_fit();
	unpacked_slots.clear();
	unpacked_slots.shrink_to_fit();
#if RENDER != R_R4 || defined(_EDITOR)
	items_pool.clear();
#endif
#ifndef _EDITOR 
	for (CDetail& Objectl : objects)
	{
#else
	for (CDetail* D : objects)
	{
		CDetail& Objectl = *D;
#endif
		for (u32 i = 0; i < 2; ++i)
		{
			for (u32 j = 0; j < 3; ++j)
			{
				Objectl.m_items[i][j].clear();
				Objectl.m_items[i][j].shrink_to_fit();
			}
		}
	}
}

#ifndef _EDITOR
void CDetailManager::Load()
{
	// Open file stream
	if (!FS.exist("$level$","level.details"))
	{
		dtFS = nullptr;
		return;
	}

	string_path fn;
	FS.update_path(fn,"$level$","level.details");
	dtFS = FS.r_open(fn);

	// Header
	dtFS->r_chunk_safe(0,&dtH,sizeof(dtH));
	R_ASSERT(dtH.version == DETAIL_VERSION);
	const u32 ModelCount = dtH.object_count;

	// Models
	xr_vector<CDetail>(ModelCount).swap(objects);
	IReader* m_fs = dtFS->open_chunk(1);
	for (u32 m_id = 0; m_id < ModelCount; m_id++)
	{
		IReader* S = m_fs->open_chunk(m_id);
		objects[m_id].Load(S);
		S->close();
	}
	m_fs->close();

	// Get pointer to database (slots)
	IReader* m_slots = dtFS->open_chunk(2);
	dtSlots = (DetailSlot*)m_slots->pointer();
	m_slots->close();

	// Initialize 'vis' and 'cache'
	cache_ReInitialize();

	// Hardware specific optimizations
	hw_Load();

	// swing desc
	// normal
	swing_desc[0].amp1	= pSettings->r_float("details","swing_normal_amp1");
	swing_desc[0].amp2	= pSettings->r_float("details","swing_normal_amp2");
	swing_desc[0].rot1	= pSettings->r_float("details","swing_normal_rot1");
	swing_desc[0].rot2	= pSettings->r_float("details","swing_normal_rot2");
	swing_desc[0].speed	= pSettings->r_float("details","swing_normal_speed");
	// fast
	swing_desc[1].amp1	= pSettings->r_float("details","swing_fast_amp1");
	swing_desc[1].amp2	= pSettings->r_float("details","swing_fast_amp2");
	swing_desc[1].rot1	= pSettings->r_float("details","swing_fast_rot1");
	swing_desc[1].rot2	= pSettings->r_float("details","swing_fast_rot2");
	swing_desc[1].speed	= pSettings->r_float("details","swing_fast_speed");
}
#endif
void CDetailManager::Unload		()
{
	WaitForUpdate();
#if RENDER == R_R4 && !defined(_EDITOR)
	Worker.reset();
	FastDetailsReady[0] = FastDetailsReady[1] = false;
#endif
	hw_Unload();

#ifndef _EDITOR
	for (CDetail& dt : objects)
		dt.Unload();
#else
	for (CDetail* dt : objects)
	{
		dt->Unload();
		xr_delete(dt);
	}
#endif
	objects.clear();

	FS.r_close(dtFS);
}

#include "../../xrEngine/xr_ioc_cmd.h"
void CDetailManager::Render()
{
	PROF_EVENT("Render details");
	if (PrepareRender())
	{
		RenderPrepared();
	}
}

bool CDetailManager::PrepareRender()
{
	PROF_EVENT("Render.Details.Prepare");
#ifndef _EDITOR
	if (!dtFS || !psDeviceFlags.is(rsDetails))
	{
		return false;
	}
	bool in_outdoor = RImplementation.SectorsCount() <= 1 || (RImplementation.pOutdoorSector && PortalTraverser.i_marker == RImplementation.pOutdoorSector->r_marker);
#if RENDER == R_R1
	// Do not reuse a previous outdoor submission in the local light passes.
	if (!in_outdoor)
	{
		return false;
	}
#endif
#if RENDER == R_R4
	if (in_outdoor && !Worker)
	{
		Worker = std::make_unique<UpdateWorker>();
	}
	if (in_outdoor && Worker->CanSubmit())
#else
	if (in_outdoor && task_finished.load())
#endif
#else
	if (task_finished.load())
#endif
	{
#if RENDER == R_R4 && !defined(_EDITOR)
		FastDetailsReady[calc_key] = Worker->ExecuteUploads();
#endif
		std::swap(render_key, calc_key);

		extern ECORE_API float r_ssaDISCARD;
		const float SsaDiscard = r_ssaDISCARD;
		const bool FastDetails = ps_r2_ls_flags.test(R2FLAG_FAST_DETAILS_UPDATE);
#if RENDER == R_R4 && !defined(_EDITOR)
		Worker->Submit(*this, FastDetails, SsaDiscard);
#else
#if RENDER == R_R1 && !defined(_EDITOR)
		const float FogDistance = std::max(0.f, g_pGamePersistent->Environment().CurrentEnv->fog_far);
		const float Far = std::max(Device.fViewportNear + EPS_L, std::min(FogDistance, dm_fade));
#else
		const float FogDistance = g_pGamePersistent->Environment().CurrentEnv->fog_distance;
		const float Far = std::min(FogDistance, dm_fade);
#endif
		const Fvector cam_pos = RDEVICE.vCameraPosition;
		const auto View = CreateDetailFrustum(Device.mView, Device.fFOV, Device.fASPECT, Device.fViewportNear, Far);
		task_finished.store(false);
		Device.details_task.run([this, cam_pos, View, FastDetails, SsaDiscard, FogDistance]
		{
			UpdateDetails(cam_pos, View, FastDetails, SsaDiscard, _sqr(FogDistance));
			task_finished.store(true);
		});
#endif
	}

#ifndef _EDITOR
	float _factor = g_pGamePersistent->Environment().wind_strength_factor;
	static float factor = _factor;
	static float lastTime = 0.0f;
	float fTimeDelta = Device.fTimeDelta - lastTime; fTimeDelta *= 0.5f;
	factor += clampr(_factor - factor, -fTimeDelta, fTimeDelta);
	lastTime = Device.fTimeDelta;
#else
	float factor = 0.3f;
#endif
	swing_current.lerp(swing_desc[0], swing_desc[1], factor);

	float fDelta = Device.fTimeGlobal - m_global_time_old;

	if (fDelta < 0.0f || fDelta > 1.0f)
		fDelta = Device.fTimeDelta;

	wave_dir1.set(std::sin(m_time_rot_1), 0, std::cos(m_time_rot_1), 0).normalize().mul(swing_current.amp1);
	wave_dir2.set(std::sin(m_time_rot_2), 0, std::cos(m_time_rot_2), 0).normalize().mul(swing_current.amp2);

	m_global_time_old = Device.fTimeGlobal;

	m_time_rot_1 += (PI_MUL_2 * fDelta / swing_current.rot1);
	m_time_rot_2 += (PI_MUL_2 * fDelta / swing_current.rot2);
	m_time_pos += fDelta * swing_current.speed;
	return true;
}

void CDetailManager::UpdateDetails(const Fvector& Camera, const CFrustum& View, bool FastDetails, float SsaDiscard, float FogDistanceSquared)
{
	cache_Update(Camera, FastDetails);

	{
		PROF_EVENT("UpdateVisible");
#ifndef _EDITOR
		for (CDetail& Objectl : objects)
		{
#else
		for (CDetail* D : objects)
		{
			CDetail& Objectl = *D;
#endif
			for (u32 i = 0; i < 3; ++i)
			{
				Objectl.m_items[calc_key][i].clear();
#if RENDER == R_R1 && !defined(_EDITOR)
				Objectl.LightBatches[calc_key][i].clear();
#endif
			}
#if RENDER == R_R4 && !defined(_EDITOR)
			for (auto& Batches : Objectl.InstanceBatches[calc_key])
			{
				Batches.clear();
			}
#endif
		}
#if RENDER != R_R4 && !defined(_EDITOR)
		CHOM& HOM = RImplementation.HOM;
#endif
		const float fade_start = 1.0f;
		const float fade_range = dm_fade * dm_fade - fade_start;
		const float r_ssaCHEAP = 16 * SsaDiscard;

		u32 max_index = dm_slide_window_line * dm_slide_window_line;
		for (u32 index = 0; index < max_index; index++)
		{
			u32 _mz = index / dm_slide_window_line;
			u32 _mx = index % dm_slide_window_line;
			SlideSlot& MS = slide_window[_mz][_mx];
			if (MS.empty)
				continue;

			u32 mask = 0xff;
			u32 res = View.testSAABB(MS.vis.sphere.P, MS.vis.sphere.R, MS.vis.box.data(), mask);
			if (fcvNone == res)
				continue;
#ifndef _EDITOR
#if RENDER == R_R4
			if (!Worker->Visible(MS.vis))
#else
			if (!HOM.visible(MS.vis))
#endif
				continue;
#endif
			for (u32 _i = 0; _i < dm_cache_count; _i++)
			{
				Slot** slots = MS.slots[_i];
				Slot* S = *slots;

				if (S->empty)
					continue;

				if (fcvPartial == res)
				{
					u32 _mask = mask;
					u32 _res = View.testSAABB(S->vis.sphere.P, S->vis.sphere.R, S->vis.box.data(), _mask);
					if (fcvNone == _res)
						continue;
				}
#if (RENDER == R_R4 || RENDER == R_R1) && !defined(_EDITOR)
				const EFC_Visible SlotFog = ClassifyDetailFog(Camera, S->vis.box, FogDistanceSquared);
				if (SlotFog == fcvNone)
				{
					continue;
				}
#endif
#ifndef _EDITOR
#if RENDER == R_R4
				if (!Worker->Visible(S->vis))
#else
				if (!HOM.visible(S->vis))
#endif
					continue;
#endif
				float dist_sq = Camera.distance_to_sqr(S->vis.sphere.P);
				float alpha = (dist_sq < fade_start) ? 0.f : (dist_sq - fade_start) / fade_range;
				float dist_sq_rcp = 1.f / dist_sq;

				float R = S->vis.sphere.R;
				float Rq_drcp = R * R * dist_sq_rcp;

				float scale = (R*0.8f)*(1.f - alpha);
				float ssa = scale * scale * Rq_drcp;

				u32 ssa_vis_id = 1;
				if (ssa <= r_ssaCHEAP)
					ssa_vis_id = 0;

				for (int sp_id = 0; sp_id < dm_obj_in_slot; sp_id++)
				{
					SlotPart& sp = S->G[sp_id];

					if (sp.id >= objects.size())
					{
						continue;
					}
#ifndef _EDITOR
					CDetail& D = objects[sp.id];
#else
					CDetail& D = *objects[sp.id];
#endif
					auto& ditems = D.m_items[calc_key];
					auto& items = sp.items;
					for (u32 i = 0; i < 3; ++i)
					{
						const u32 Variant = ssa_vis_id == 0 ? 0 : i;
						auto& Destination = ditems[Variant];
#if RENDER == R_R4 && !defined(_EDITOR)
						const size_t Begin = Destination.size();
						if (SlotFog == fcvFully)
						{
							Destination.insert(Destination.end(), items[i].begin(), items[i].end());
						}
						else
						{
							for (const auto& Item : items[i])
							{
								if (Camera.distance_to_sqr(Item.pos) < FogDistanceSquared)
								{
									Destination.push_back(Item);
								}
							}
						}
						if (Begin == Destination.size())
						{
							continue;
						}
						auto& Batches = D.InstanceBatches[calc_key][Variant];
						const size_t First = Begin / CDetail::InstanceBatchSize;
						const size_t Last = (Destination.size() - 1) / CDetail::InstanceBatchSize;
						for (size_t Index = First; Index <= Last; ++Index)
						{
							if (Index == Batches.size())
							{
								Batches.push_back(sp.Bounds);
							}
							else
							{
								auto& Bounds = Batches[Index];
								Bounds.Box.merge(sp.Bounds.Box);
								Bounds.WindScale = std::max(Bounds.WindScale, sp.Bounds.WindScale);
							}
						}
#else
#if RENDER == R_R1 && !defined(_EDITOR)
						const size_t Begin = Destination.size();
						float MaxScale = 0.f;
#endif
						for (const auto* Item : items[i])
						{
#if RENDER == R_R1 && !defined(_EDITOR)
							if (SlotFog == fcvPartial && Camera.distance_to_sqr(Item->pos) >= FogDistanceSquared)
							{
								continue;
							}
							MaxScale = std::max(MaxScale, std::abs(Item->scale));
#endif
							Destination.push_back(*Item);
						}
#if RENDER == R_R1 && !defined(_EDITOR)
						if (Destination.size() != Begin)
						{
							auto& Batches = D.LightBatches[calc_key][Variant];
							if (Batches.empty() || Begin - Batches.back().Begin >= CDetail::LightBatchSize)
							{
								Batches.push_back({S->vis.box, Begin, MaxScale});
							}
							else
							{
								Batches.back().Box.merge(S->vis.box);
								Batches.back().MaxScale = std::max(Batches.back().MaxScale, MaxScale);
							}
						}
#endif
#endif
					}
				}
			}
		}
	}
#if RENDER == R_R4 && !defined(_EDITOR)
	if (FastDetails)
	{
		Worker->Upload(*this);
	}
#elif defined(USE_DX11)
	if (FastDetails)
	{
		PROF_EVENT("UpdateBuffers");
		RHIBufferDesc bufferDesc{};
		bufferDesc.Usage = ERHI_USAGE::USAGE_IMMUTABLE;
		bufferDesc.Type = ERHI_BUFFER_TYPE::STRUCTURED;
		bufferDesc.CPUAccessFlags = ERHI_CPU_ACCESS_FLAG::ERHI_CPU_ACCESS_FLAG_NONE;
		bufferDesc.StructureByteStride = sizeof(CDetail::SlotItem);

		RHIShaderResourceViewDesc srvDesc{};
		srvDesc.Format = ERHI_FORMAT::UNKNOWN;
		RHIBufferSubresource vbInit{};
		for (CDetail& D : objects)
		{
			auto& ditems = D.m_items[calc_key];
			auto& buffers = D.DetailGPUBoundBuffers[calc_key];
			for (u32 i = 0; i < 3; ++i)
			{
				auto& buff = buffers[i];
				u32 buff_size = ditems[i].size();
				if (buff_size)
				{
					_RELEASE(buff.first);
					_RELEASE(buff.second);

					bufferDesc.Size = buff_size * sizeof(CDetail::SlotItem);

					vbInit.pSysMem = ditems[i].data();
					buff.first = GRHI->CreateBuffer(bufferDesc, &vbInit);

					srvDesc.ElementWidth = buff_size;
					buff.second = GRHI->CreateShaderResourceView(buff.first, &srvDesc);
				}
				else
				{
					_RELEASE(buff.first);
					_RELEASE(buff.second);
				}
			}
		}
	}
#endif
}

void CDetailManager::RenderPrepared()
{
#if RENDER == R_R4 && !defined(_EDITOR)
	GPU_EVENT(GBUFFER_DETAILS);
#endif
	hw_Render();

	if (m_frame_render != Device.dwFrame) {
		m_time_pos_old = m_time_pos;

		wave_dir1_old.set(wave_dir1);
		wave_dir2_old.set(wave_dir2);

		m_frame_render = Device.dwFrame;
	}
}
