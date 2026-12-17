#pragma once

#include "IRenderDetailModel.h"

class ECORE_API CDetail:
	public IRender_DetailModel
{
public:
	struct alignas(32) SlotItem// один кустик
	{
		Fvector quat;
		float scale;
		Fvector pos;
		float c_hemi;
	};
	
#ifdef USE_DX11
	ref_geom hw_Geom;
	IRHIBuffer* hw_VB;
	IRHIBuffer* hw_IB;
	std::pair<IRHIBuffer*, IRHIShaderResourceView*> DetailGPUBoundBuffers[2][3];
#if RENDER == R_R4 && !defined(_EDITOR)
	CDetail() = default;
	CDetail(const CDetail&) = delete;
	CDetail& operator=(const CDetail&) = delete;

	static constexpr u32 InstanceBatchSize = 512;

	struct BatchBounds
	{
		Fbox Box;
		float WindScale = 0.f;
	};

	struct ReleaseView
	{
		void operator()(IRHIShaderResourceView* View) const;
	};

	using InstanceBatchView = std::unique_ptr<IRHIShaderResourceView, ReleaseView>;
	xr_vector<BatchBounds> InstanceBatches[2][3];
	xr_vector<InstanceBatchView> InstanceBatchViews[2][3];
	float ShadowRadius = 0.f;
	float ShadowWindScale = 0.f;
	u32 DetailBufferCapacity[2][3]{};
#endif
#endif
	
#if RENDER == R_R1 && !defined(_EDITOR)
	// Keep whole slots together so local light passes can skip distant grass.
	static constexpr size_t LightBatchSize = 128;
	struct LightBatch
	{
		Fbox Box;
		size_t Begin;
		float MaxScale;
	};
	xr_vector<LightBatch> LightBatches[2][3];
#endif
	xr_vector<SlotItem> m_items[2][3];
	void Load(IReader* S);
	void Optimize();
	virtual void Unload();

	virtual void transfer(Fmatrix& mXform, fvfVertexOut* vDest, u32 C, u16* iDest, u32 iOffset);
	virtual void transfer(Fmatrix& mXform, fvfVertexOut* vDest, u32 C, u16* iDest, u32 iOffset, float du, float dv);
	virtual ~CDetail();
};
