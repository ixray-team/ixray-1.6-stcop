#pragma once
#include "RenderAPI.h"

#include "IRenderDetailModel.h"

class RENDER_API CDetail:
	public IRender_DetailModel
{
public:
	// The layout must match InstanceData in deffer_detail.vs.hlsl, because the
	// whole array is uploaded as a structured buffer. Adding trample_linear made
	// it 52 bytes, so the struct can no longer be 16-byte aligned without the
	// shader seeing the padding as part of every instance.
	struct SlotItem
	{
		Fvector quat;
		float scale;
		Fvector pos;
		float c_hemi;
		float trample_strength;
		float trample_visual;
		float trample_dirX;
		float trample_dirZ;
		// 1 when the last trample mark on this item was a car footprint: the
		// press animation is then linear instead of exponential.
		float trample_linear;
	};
	static_assert(sizeof(SlotItem) == 52, "SlotItem stride must match InstanceData in deffer_detail.vs.hlsl");
	
	ref_geom			hw_Geom;
	IRHIBuffer*			hw_VB;
	IRHIBuffer*			hw_IB;

	std::pair<IRHIBuffer*, IRHIShaderResourceView*> DetailGPUBoundBuffers[2][3];
	virtual void	LoadGeom();
	
	xr_vector<SlotItem> m_items[2][3];
	CDetail();
	void Load(IReader* S);
	bool LoadFromDM(const char* dm_path);
	void Optimize();
	virtual void Unload();

	virtual void transfer(Fmatrix& mXform, fvfVertexOut* vDest, u32 C, u16* iDest, u32 iOffset) override;
	virtual void transfer(Fmatrix& mXform, fvfVertexOut* vDest, u32 C, u16* iDest, u32 iOffset, float du, float dv) override;
	virtual ~CDetail() override;
};