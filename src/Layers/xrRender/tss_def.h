#ifndef TSS_DEF_H
#define TSS_DEF_H

#pragma once

class	 SimulatorStates
{
private:
	struct State
	{
		u32	type = u32(-1);		// 0=RS, 1=TSS
		u32	v1 = u32(-1), v2 = u32(-1), v3 = u32(-1);

		IC void	set_RS	(u32 a, u32 b, u32 c)
		{
			type	= 0;
			v1		= a;
			v2		= b;
			v3		= c;
		}

		IC void	set_TSS	(u32 a, u32 b, u32 c)
		{
			type	= 1;
			v1		= a;
			v2		= b;
			v3		= c;
		}

		IC void set_SAMP(u32 a, u32 b, u32 c)
		{
			type	= 2;
			v1		= a;
			v2		= b;
			v3		= c;
		}
	};
private:
	xr_vector<State>		States;
public:
	xr_optional<u32> GetRenderState(u32 Name, u32 Target = 0) const
	{
		for (auto It = States.rbegin(); It != States.rend(); ++It)
		{
			if (It->type == 0 && It->v1 == Name && (It->v3 == u32(-1) || It->v3 == Target))
			{
				return It->v2;
			}
		}
		return {};
	}

	void					set_RS	(u32 a, u32 b, u32 c);
	void					set_TSS	(u32 a, u32 b, u32 c);
	void					set_SAMP(u32 a, u32 b, u32 c);
	bool					equal	(SimulatorStates& S);
	void					clear	();
	IDirect3DStateBlock9*	record	();
#ifdef USE_DX11
	void	UpdateState( dx10State &state) const;
	void	UpdateDesc( D3D_RASTERIZER_DESC &desc ) const;
	void	UpdateDesc( D3D_DEPTH_STENCIL_DESC &desc ) const;
	void	UpdateDesc( D3D_BLEND_DESC &desc ) const;
	void	UpdateDesc(RHISampleDesc descArray[RHI_COMMONSHADER_SAMPLER_SLOT_COUNT], bool SamplerUsed[RHI_COMMONSHADER_SAMPLER_SLOT_COUNT], int iBaseSamplerIndex ) const;
#endif //USE_DX11
};
#endif
