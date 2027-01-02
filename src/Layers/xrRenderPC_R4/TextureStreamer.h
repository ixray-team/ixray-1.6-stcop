#pragma once

#include <atomic>
#include <thread>

extern int g_TextureStreaming;
extern int g_TextureStreamBudget;
extern int g_TextureStreamUpload;
extern float g_TextureStreamBias;
extern float g_TextureStreamAggression;
extern float g_TextureStreamPrefetch;
extern int g_VRAMOverlay;
extern int g_TextureIconCache;
extern int g_TextureUIBudget;
extern int g_TextureFrameBudget;
class dxRender_Visual;

// One instance per successful DDS load. An outstanding request retains the
// original instance so a reload can never publish into a different source.
struct StreamedTexture
{
	shared_str Path;
	DXGI_FORMAT Format = DXGI_FORMAT_UNKNOWN;
	u32 Width = 0;
	u32 Height = 0;
	u32 Count = 0;
	u32 Header = 0;
	xr_array<u32, D3D11_REQ_MIP_LEVELS + 1> Bytes{};
	u32 Finest = 0;
	u32 Coarsest = 0;

	// Only the render thread accesses the fields below after loading.
	u32 Resident = 0;
	u32 Desired = 0;
	u32 LastSeen = 0;
	u32 LastFine = 0;
	u32 LastFailure = 0;
	float Pixels = 0;
	float Forecast = 0;
	u32 LastForecast = 0;
	bool Detail = false;
	bool Predicted = false;
	bool Visible = false;
	bool UI = false;
	bool QuickSlot = false;
	u32 LastUI = 0;
};

class TextureStreamer
{
public:
	~TextureStreamer();

	static IRHISurface* Load(CTexture& Owner, const char* Path, IReader& Reader, int BaseLod, u32& Size);
	static void PinDetails(const Shader& Material);
	static void DumpDetails();
	bool DeferLevelTexture(CTexture& Texture);
	void RegisterLevel(const xr_vector<ref_shader>& Shaders);
	void Observe(STextureList* Textures, float ProjectedSize, bool Hud = false, float Density = 0.f);
	void Update();
	void Cancel();
	void Dump() const;
	bool IconReady(const CTexture& Texture) const;
	bool SmallIcon = false;
	u64 UploadBytes() const { return InFlight.load(std::memory_order_relaxed); }

private:
	struct ReleaseTexture
	{
		void operator()(ID3D11Texture2D* Texture) const { Texture->Release(); }
	};
	using NativeTexture = std::unique_ptr<ID3D11Texture2D, ReleaseTexture>;
	struct Request
	{
		ref_texture Owner;
		xr_shared_ptr<StreamedTexture> Source;
		u32 Mip;
		NativeTexture Result;
	};
	struct Candidate
	{
		CTexture* Texture;
		float Priority;
	};

	static NativeTexture Create(ID3D11Device& GraphicsDevice, const StreamedTexture& Source, u32 Mip, IReader& Reader);
	void Track(CTexture& Texture);
	void RegisterModels();
	void IndexScene();
	void MeasureLevelUV();
	void Predict(u32 Now);
	void Plan(u32 Now);
	void Submit();
	void Publish(u32 Now);
	void Run(ID3D11Device& GraphicsDevice);

	bool Collecting = true;
	bool ModelsRegistered = false;
	bool WarmupStarted = false;
	bool Urgent = false;
	xr_vector<ref_texture> Initial;
	xr_vector<ref_texture> Tracked;
	xr_vector<Candidate> Pending;
	xr_vector<Request> Batch;
	size_t Published = 0;
	xr_hash_map<u64, xr_vector<dxRender_Visual*>> Cells;
	Fvector PreviousPosition{};
	Fvector PreviousDirection{};
	u32 Prefetched = 0;
	u32 LastPlan = 0;
	u64 Used = 0;
	u64 Budget = 0;
	std::atomic<u64> InFlight{0};
	u64 Uploaded = 0;
	u32 Active = 0;
	u32 Swaps = 0;
	u32 Failures = 0;
	float Projection = 0;
	float FrameCost = 0.f;
	u32 LastUpdate = 0;
	u32 EffectiveRetention = 0;
	u32 BatchLimit = 0;
	u64 IconBytes = 0;
	float Pressure = 0.f;
	enum class State
	{
		Idle,
		Loading,
		Ready,
		Stop
	};
	std::atomic<State> Work{State::Idle};
	std::jthread Worker;
};
