#pragma once

// refs
struct	FSlideWindowItem;

#include "FBasicVisual.h"

class	FTreeVisual				:	public dxRender_Visual, public IRender_Mesh
{
private:
	struct	_5color
	{
		Fvector					rgb;		// - all static lighting
		float					hemi;		// - hemisphere
		float					sun;		// - sun
	};
protected:
	_5color						c_scale;
	_5color						c_bias;
	Fmatrix						xform;
	void SetTreeConstants();

	struct DrawRange
	{
		u32 FirstIndex;
		u32 PrimitiveCount;
		u32 VertexCount;
#if defined(USE_DX11) && RENDER == R_R4
		u32 LodIndex = 0;
#endif
	};
	void RenderSingle(const DrawRange& Range);

#if defined(USE_DX11) && RENDER == R_R4
	ref_declaration InstanceDeclaration;
	xr_shared_ptr<IRHIShaderResourceView> InstanceData;
	u32 InstanceIndex = 0;
	void BindInstances(u32 Slot);
	void DrawInstances(const DrawRange& Range, u32 Count, u32 Offset);
#endif
public:
	virtual DrawRange GetDrawRange(float Lod);
#if defined(USE_DX11) && RENDER == R_R4
	struct ShadowWind
	{
		Fvector4 Quantization;
		Fvector4 Wind;
		Fvector4 Wave;
	};

	static ShadowWind CaptureShadowWind();
	const Fmatrix& GetShadowTransform() const { return xform; }
	virtual DrawRange GetDrawRangeForLod(float Lod) const;

	static constexpr u32 DeferInstanceUpload = 1u << 1;
	static void UploadInstances(FTreeVisual* const* Trees, u32 Count);
	static int GetInstanceSlot(R_constant_table* Constants = nullptr);
	IRHIShaderResourceView* GetInstanceData() const { return InstanceData.get(); }
	u32 GetInstanceIndex() const { return InstanceIndex; }
	void RenderInstances(FTreeVisual* const* Trees, u32 Count, const DrawRange& Range, u32 Slot);
	void RenderPreparedInstances(const DrawRange& Range, u32 Slot, u32 Count, u32 Offset);
	void RenderWithInstanceSlot(float Lod, int Slot);
#endif
	virtual void Render			(float LOD		);									// LOD - Level Of Detail  [0.0f - min, 1.0f - max], Ignored
	virtual void Load			(const char* N, IReader *data, u32 dwFlags);
	virtual void Copy			(dxRender_Visual *pFrom	);
	virtual void Release		();

	FTreeVisual(void);
	virtual ~FTreeVisual(void);
};

class FTreeVisual_ST :	public FTreeVisual
{
	typedef FTreeVisual inherited;
public:
					FTreeVisual_ST	(void);
	virtual			~FTreeVisual_ST	(void);

	virtual void	Load			(const char* N, IReader *data, u32 dwFlags);
	virtual void	Copy			(dxRender_Visual *pFrom	);
	virtual void	Release			();
private:
	FTreeVisual_ST				(const FTreeVisual_ST& other);
	void	operator=			( const FTreeVisual_ST& other);
};

class FTreeVisual_PM :	public FTreeVisual
{
	typedef FTreeVisual inherited;
private:
	FSlideWindowItem*	pSWI;
	u32					last_lod;
public:
	DrawRange GetDrawRange(float Lod) override;
#if defined(USE_DX11) && RENDER == R_R4
	DrawRange GetDrawRangeForLod(float Lod) const override;
	void SetLastLod(u32 Index) { last_lod = Index; }
#endif
					FTreeVisual_PM	(void);
	virtual			~FTreeVisual_PM	(void);

	virtual void	Load			(const char* N, IReader *data, u32 dwFlags);
	virtual void	Copy			(dxRender_Visual *pFrom	);
	virtual void	Release			();
private:
	FTreeVisual_PM				(const FTreeVisual_PM& other);
	void	operator=			( const FTreeVisual_PM& other);
};

const int		FTreeVisual_tile	= 16;
const int		FTreeVisual_quant	= 32768/FTreeVisual_tile;
