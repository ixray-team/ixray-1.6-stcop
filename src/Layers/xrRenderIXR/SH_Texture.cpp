#include "stdafx.h"

#include "../../xrRHI/RHITextureInterfaces.h"
#include "ResourceManager.h"

#include "../../xrEngine/Render.h"

#include "../../xrEngine/tntQAVI.h"
#include "../../xrEngine/xrTheora_Surface.h"

#include "dxRenderDeviceRender.h"

void resptrcode_texture::create(const char* _name)
{
	PROF_EVENT("resptrcode_texture::create");
	_set(DEV->_CreateTexture(_name));
}

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////
CTexture::CTexture		()
{
	pSurface			= nullptr;
	pAVI				= nullptr;
	pTheora				= nullptr;
	seqMSPF				= 0;
	flags.MemoryUsage	= 0;
	flags.bLoaded		= false;
	flags.bUser			= false;
	flags.seqCycles		= false;
	m_material			= 1.0f;
	can_unload = true;
	bind				= xr_make_delegate(this,&CTexture::apply_load);
}

CTexture::~CTexture()
{
	can_unload = true;
	Unload();
	DEV->_DeleteTexture(this);
}

void CTexture::surface_set(IRHISurface* surf)
{
	xrCriticalSectionGuard Guard(LoadGuard);
	FinishLoading();
	ShadowCacheRevision.fetch_add(1, std::memory_order_relaxed);
	if (surf)			surf->AddRef();
	_RELEASE(pSurface);
	Gpu.Reset();
	Source._set(nullptr);

	pSurface = surf;
}

void CTexture::Alias(CTexture* Of)
{
	IRHISurface* Surface = Of ? Of->surface_get() : nullptr;

	if (Surface != pSurface || Source._get() != Of)
	{
		surface_set(Surface);
		Source._set(Of);
	}

	_RELEASE(Surface);
}

bool CTexture::MakeResource(const RHITextureDesc& Desc, const RHISubResource* Levels)
{
	if (Gpu.Create(Desc, Levels, cName.size() ? *cName : "Texture"))
	{
		pSurface = Gpu.Adopt();
	}

	return pSurface != nullptr;
}

void CTexture::Make(const RHITextureDesc& Desc, const RHISubResource* Levels)
{
	xrCriticalSectionGuard Guard(LoadGuard);
	FinishLoading();
	ShadowCacheRevision.fetch_add(1, std::memory_order_relaxed);
	_RELEASE(pSurface);
	Source._set(nullptr);
	// Nothing can load it again after a reset unloads the textures
	can_unload = false;
	MakeResource(Desc, Levels);
}

bool CTexture::Update(u32 X, u32 Y, u32 Width, u32 Height, const void* Data, u32 RowPitch)
{
	if (!g_AppInfo.IsRenderThread())
	{
		RenderThread::WaitIdle();
	}

	return Gpu.Update(X, Y, Width, Height, Data, RowPitch);
}

IRHISurface* CTexture::surface_get()
{
	WaitForLoad();
	Shown().Ready();

	if (pSurface)
	{
		pSurface->AddRef();
	}
	return pSurface;
}

void CTexture::PostLoad	()
{
	bind = xr_make_delegate(this,&CTexture::apply_normal);
}

void CTexture::apply_load(u32 dwStage)
{
	// A texture bound for the first time in a frame is read by a worker and made by the frame's upload step; the
	// placeholder stands for it until then. Where no frame takes uploads it is loaded here
	const bool IsUploading = TextureDecode::IsUploading();

	if (IsUploading && !flags.bLoaded && !IsLoadPending() && Sampled2D.load(std::memory_order_acquire) && !Device.IsEditorMode() && ps_r__common_flags.test(RFLAG_MT_TEX_LOAD))
	{
		StartLoading(true);
	}

	if (IsUploading && ShowsPlaceholder())
	{
		return;
	}

	Load();

	bind(dwStage);
}

bool CTexture::ShowsPlaceholder() const
{
	return IsLoading.load(std::memory_order_acquire) && !LoadDone.load(std::memory_order_acquire) && Placeholder &&
		Sampled2D.load(std::memory_order_acquire);
}

GpuResource& CTexture::Shown()
{
	return Source ? Source->Shown() : SeqGpu.empty() ? Gpu : SeqGpu[SeqFrame];
}

void CTexture::Play()
{
	// A worker that records a view draws the frame that is there
	if ((pTheora || pAVI) && pSurface && g_AppInfo.IsRenderThread())
	{
		const u32 Width = pSurface->GetWidth();
		const u32 Height = pSurface->GetHeight();

		if (pTheora && pTheora->Update(m_play_time != 0xFFFFFFFF ? m_play_time : RFrame.dwTimeContinual))
		{
			int Position = 0;
			VideoFrame.resize(size_t(Width) * Height);
			pTheora->DecompressFrame(VideoFrame.data(), Width - pTheora->Width(true), Position);
			Gpu.Update(0, 0, Width, Height, VideoFrame.data(), Width * sizeof(u32));
		}
		else if (pAVI && pAVI->NeedUpdate())
		{
			u8* Frame = nullptr;
			pAVI->GetFrame(&Frame);
			Gpu.Update(0, 0, Width, Height, Frame, Width * sizeof(u32));
		}
	}

	if (seqDATA.empty())
	{
		return;
	}

	const u32 Frames = u32(seqDATA.size());
	const u32 Frame = RFrame.dwTimeContinual / seqMSPF % (flags.seqCycles ? Frames * 2 : Frames);
	SeqFrame = Frame < Frames ? Frame : Frames * 2 - 1 - Frame;
	pSurface = seqDATA[SeqFrame];
}

void CTexture::apply_normal	(u32 dwStage)
{
	Play();
	Shown().Ready();
}

void CTexture::Preload	()
{
	m_bumpmap = DEV->m_textures_description.GetBumpName(cName);
	m_material = DEV->m_textures_description.GetMaterial(cName);
}

void CTexture::Load()
{
	PROF_EVENT("CTexture::Load");
	xrCriticalSectionGuard Guard(LoadGuard);
	FinishLoading();
	if (!flags.bLoaded)
	{
		Preload();
		LoadImpl();
	}
	PostLoad();
}

bool CTexture::StartLoading(bool IsDecodeOnly)
{
	xrCriticalSectionGuard Guard(LoadGuard);
	if (LoadTask || flags.bLoaded)
	{
		return true;
	}

	string_path FileName;
	if (strchr(*cName, '$') || FS.exist(FileName, _game_textures_, *cName, ".ogm") ||
		FS.exist(FileName, _game_textures_, *cName, ".avi"))
	{
		return false;
	}

	Preload();
	if (!Placeholder)
	{
		CTexture* Shared = DEV->_GetTexturePlaceholder();
		if (Shared != this)
		{
			Placeholder._set(Shared);
		}
	}
	LoadDone.store(false, std::memory_order_relaxed);
	LoadCancelled.store(false, std::memory_order_relaxed);
	LoadTask = xr_make_unique<xr_task_group>(ETaskPriority::Background);
	auto LoadLambda = [this, IsDecodeOnly]()
	{
		if (!LoadCancelled.load(std::memory_order_acquire))
		{
			PROF_EVENT("CTexture::LoadAsync");
			string_path Sequence;

			if (!IsDecodeOnly)
			{
				LoadImpl();
			}
			else if (!FS.exist(Sequence, _game_textures_, *cName, ".seq") && TextureDecode::Read(*cName, Decoded))
			{
				// The frame says when it is made
				TextureDecode::Queue(Decoded, LoadDone);
				return;
			}
		}
		LoadDone.store(true, std::memory_order_release);
	};
	IsLoading.store(true, std::memory_order_release);
	LoadTask->run(LoadLambda);
	return true;
}

bool CTexture::CanCacheShadow(bool& Pending, u64& Revision)
{
	xrCriticalSectionGuard Guard(LoadGuard);
	Revision = ShadowCacheRevision.load(std::memory_order_relaxed);
	Pending = false;
	if (!can_unload || !cName || strchr(*cName, '$'))
	{
		return false;
	}
	Pending = LoadTask != nullptr || !flags.bLoaded;
	if (Pending)
	{
		return false;
	}
	return pSurface && !flags.bUser && !pAVI && !pTheora && seqDATA.empty();
}

void CTexture::FinishLoading(bool Discard)
{
	if (LoadTask)
	{
		if (Discard)
		{
			LoadCancelled.store(true, std::memory_order_release);
		}
		LoadTask->wait();
		LoadTask.reset();

		if (Discard)
		{
			TextureDecode::Drop(Decoded);
		}

		if (!flags.bLoaded && !Discard)
		{
			// A cancelled parent task may prevent the queued load from starting.
			LoadImpl();
		}
		IsLoading.store(false, std::memory_order_release);
	}

	Gpu.Ready();
}

void CTexture::WaitForLoad()
{
	if (IsLoading.load(std::memory_order_acquire))
	{
		xrCriticalSectionGuard Guard(LoadGuard);
		FinishLoading();
	}
}

void CTexture::EnsureLoaded()
{
	if (flags.bLoaded)
	{
		WaitForLoad();
		return;
	}

	Load();
}

IRHISurface* CTexture::BoundSurface() const
{
	IRHISurface* Surface = ShowsPlaceholder() ? Placeholder->pSurface : pSurface;
	if (!Surface && Placeholder && Sampled2D.load(std::memory_order_acquire))
	{
		Surface = Placeholder->pSurface;
	}
	return Surface;
}

nri::Descriptor* CTexture::BoundView()
{
	CTexture* Bound = ShowsPlaceholder() || (!pSurface && Placeholder && Sampled2D.load(std::memory_order_acquire)) ? Placeholder._get() : this;
	GpuResource& Item = Bound->Shown();
	Item.Ready();
	return Item.View;
}

bool CTexture::BindsBC1() const
{
	const IRHISurface* Surface = BoundSurface();
	if (!Surface)
	{
		return false;
	}

	const ERHI_FORMAT Format = Surface->GetFormat();
	return Format >= ERHI_FORMAT::BC1_TYPELESS && Format < ERHI_FORMAT::BC2_TYPELESS;
}

void CTexture::LoadImpl()
{
	flags.bLoaded = true;
	if (pSurface)
		return;

	flags.bUser = false;
	flags.MemoryUsage = 0;

	if (0 == _stricmp(*cName, "$null"))
		return;

	if (nullptr != strstr(*cName, "$user$"))
	{
		flags.bUser = true;
		return;
	}

	// Check for OGM
	string_path fn;
	if (FS.exist(fn, _game_textures_, *cName, ".ogm"))
	{
		// AVI
		pTheora = new CTheoraSurface();
		m_play_time = 0xFFFFFFFF;

		if (!pTheora->Load(fn))
		{
			xr_delete(pTheora);
			FATAL("Can't open video stream");
		}
		else
		{
			flags.MemoryUsage = pTheora->Width(true) * pTheora->Height(true) * 4;
			pTheora->Play(true, Device.dwTimeContinual);

			if (!MakeResource({ u32(pTheora->Width(false)), u32(pTheora->Height(false)), ERHI_FORMAT::R8G8B8A8_UNORM }, nullptr))
			{
				FATAL("Invalid video stream");
				xr_delete(pTheora);
			}
		}
	}
	else if (FS.exist(fn, _game_textures_, *cName, ".avi"))
	{
		// AVI
		pAVI = new CAviPlayerCustom();

		if (!pAVI->Load(fn))
		{
			xr_delete(pAVI);
			FATAL("Can't open video stream");
		}
		else
		{
			flags.MemoryUsage = pAVI->m_dwWidth * pAVI->m_dwHeight * 4;

			if (!MakeResource({ u32(pAVI->m_dwWidth), u32(pAVI->m_dwHeight), ERHI_FORMAT::R8G8B8A8_UNORM }, nullptr))
			{
				FATAL("Invalid video stream");
				xr_delete(pAVI);
			}
		}
	}
	else if (FS.exist(fn, _game_textures_, *cName, ".seq"))
	{
		// Sequence
		string256 buffer;
		IReader* _fs = FS.r_open(fn);

		flags.seqCycles = false;
		_fs->r_string(buffer, sizeof(buffer));
		if (0 == _stricmp(buffer, "cycled"))
		{
			flags.seqCycles = true;
			_fs->r_string(buffer, sizeof(buffer));
		}
		u32 fps = atoi(buffer);
		seqMSPF = 1000 / fps;

		while (!_fs->eof())
		{
			_fs->r_string(buffer, sizeof(buffer));
			_Trim(buffer);
			if (buffer[0])
			{
				u32	mem = 0;
				GpuResource Frame;

				if (Frame.Load(buffer, mem))
				{
					seqDATA.push_back(Frame.Adopt());
					SeqGpu.push_back(std::move(Frame));
					flags.MemoryUsage += mem;
				}
			}
		}
		pSurface = nullptr;
		SeqFrame = 0;
		FS.r_close(_fs);
	}
	else
	{
		u32	mem = 0;

		if (!TextureDecode::Create(Decoded, Gpu, mem))
		{
			// Read but not made, or not a file the frame can make: it is loaded here
			TextureDecode::Drop(Decoded);
			Gpu.Load(*cName, mem);
		}

		pSurface = Gpu.Adopt();

		if (pSurface)
		{
			flags.MemoryUsage = mem;
		}
	}
}

void CTexture::Unload()
{
	xrCriticalSectionGuard Guard(LoadGuard);
	FinishLoading(true);
	if (!can_unload) return;
	ShadowCacheRevision.fetch_add(1, std::memory_order_relaxed);
	flags.bLoaded = false;

	if (!seqDATA.empty())
	{
		for (u32 I = 0; I < seqDATA.size(); I++)
		{
			_RELEASE(seqDATA[I]);
		}
		seqDATA.clear();
		SeqGpu.clear();
		pSurface = nullptr;
	}

	_RELEASE(pSurface);
	Gpu.Reset();
	Source._set(nullptr);
	VideoFrame.clear();

	xr_delete(pAVI);
	xr_delete(pTheora);

	bind = xr_make_delegate(this, &CTexture::apply_load);
}

IRHISurface* CTexture::GetSurface()
{
	WaitForLoad();
	Shown().Ready();
	return pSurface;
}

void* CTexture::GetImage()
{
	return RHIUtils::ImGui::Image(GetSurface());
}

void CTexture::video_Play(bool looped, u32 _time)
{
	if (pTheora)
	{
		pTheora->Play(looped, (_time != 0xFFFFFFFF) ? (m_play_time = _time) : Device.dwTimeContinual);
	}
}

void CTexture::video_Pause(bool state)
{
	if (pTheora)
	{
		pTheora->Pause(state);
	}
}

void CTexture::video_Stop()
{
	if (pTheora)
	{
		pTheora->Stop();
	}
}

bool CTexture::video_IsPlaying()
{
	return (pTheora) ? pTheora->IsPlaying() : false;
}

void CTexture::CreateEmpty(u32 w, u32 h)
{
	xrCriticalSectionGuard Guard(LoadGuard);
	FinishLoading();
	R_ASSERT(GRHI->IsCreated() && "must be valid");

	flags.bLoaded = true;
	if (pSurface)
		return;

	flags.bUser = false;
	flags.MemoryUsage = 0;
	if (0 == _stricmp(*cName, "$null"))	return;
	if (nullptr != strstr(*cName, "$user$")) {
		flags.bUser = true;
		return;
	}

	Preload();

	if (MakeResource({ w, h, ERHI_FORMAT::R8G8B8A8_UNORM }, nullptr))
	{
		flags.MemoryUsage = w * h * 4;
	}

	PostLoad();

	can_unload = false;
}
