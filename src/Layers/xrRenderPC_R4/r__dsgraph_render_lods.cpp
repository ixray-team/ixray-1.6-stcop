#include "stdafx.h"
#include "FLOD.h"

#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/Environment.h"

extern float r_ssaLOD_A;
extern float r_ssaLOD_B;

void R_dsgraph_structure::r_dsgraph_render_lods(bool _setup_zb, bool _clear)
{
	PROF_EVENT("LODS: Render")
	if (!mapLOD.size())
		return;
 
	// *** Fill VB and generate groups
	u32 shid = _setup_zb?SE_R1_LMODELS:SE_R1_NORMAL_LQ;
	FLOD* firstV = (FLOD*)mapLOD[0].val.pVisual;
	float ssaRange = r_ssaLOD_A - r_ssaLOD_B;
	if (ssaRange<EPS_S)
		ssaRange = EPS_S;

	constexpr u32 VerticesPerQuad = 4;
	constexpr u32 MaxQuads = (1u << 16) / VerticesPerQuad;
	const u32 Stride = firstV->geom->vb_stride;
	const u32 Capacity = RCache.Vertex.GetSize() / Stride;
	const u32 BatchLimit = Capacity > VerticesPerQuad ? std::min((Capacity - 1) / VerticesPerQuad, MaxQuads) : 1u;

	for (u32 BatchStart = 0; BatchStart < mapLOD.size();)
	{
		const u32 BatchSize = std::min(u32(mapLOD.size()) - BatchStart, BatchLimit);
		const u32 VertexCount = BatchSize * VerticesPerQuad;
		ref_selement cur_S = mapLOD[BatchStart].val.pVisual->shader->E[shid];
		u32 PassCount = u32(cur_S->passes.size());
		int cur_count = 0;
		u32 vOffset;
		struct _hw4
		{
			FLOD::_hw buff[4];
		};
		_hw4* V = (_hw4*)RCache.Vertex.Lock(VertexCount, Stride, vOffset);

		for (u32 Index = BatchStart; Index < BatchStart + BatchSize; ++Index)
		{
			// sort out redundancy
			R_dsgraph::_LodItem	&P = mapLOD[Index].val;
			if (P.pVisual->shader->E[shid] == cur_S)
			{
				++cur_count;
			}
			else
			{
				lstLODgroups.push_back(cur_count);
				cur_S = P.pVisual->shader->E[shid];
				PassCount = std::max(PassCount, u32(cur_S->passes.size()));
				cur_count = 1;
			}

			// calculate alpha
			float ssaDiff = P.ssa - r_ssaLOD_B;
			float scale = ssaDiff/ssaRange;
			int iA = iFloor((1-scale)*255.f);	
			u32 uA = u32(clampr(iA,0,255));

			// calculate direction and shift
			FLOD* lodV = (FLOD*)P.pVisual;
			Fvector Ldir,shift;
			Ldir.sub(lodV->vis.sphere.P,Device.vCameraPosition).normalize();
			shift.mul(Ldir,-.5f * lodV->vis.sphere.R);

			// gen geometry
			FLOD::_face* facets = lodV->facets;
			float Best = -flt_max;
			float Second = -flt_max;
			float Third = -flt_max;
			u32 BestIndex = 0;
			u32 SecondIndex = 0;
			for (u32 Face = 0; Face < std::size(lodV->facets); ++Face)
			{
				const float Dot = Ldir.dotproduct(facets[Face].N);
				if (Dot >= Best)
				{
					Third = Second;
					Second = Best;
					SecondIndex = BestIndex;
					Best = Dot;
					BestIndex = Face;
				}
				else if (Dot >= Second)
				{
					Third = Second;
					Second = Dot;
					SecondIndex = Face;
				}
				else
				{
					Third = std::max(Third, Dot);
				}
			}

			const float Alpha = Best > Third ? 0.5f + 0.5f * (1.0f - (Second - Third) / (Best - Third)) : 0.5f;
			int iF = iFloor(Alpha * 255.5f);
			u32 uF = u32(clampr(iF,0,255));

			// Fill VB
			FLOD::_face& FA = facets[BestIndex];
			FLOD::_face& FB = facets[SecondIndex];
			*V =
			{
				FLOD::_hw{
					FB.v[3].v + shift,
					FA.v[3].v + shift,
					FB.N,
					FA.N,
					color_rgba(FB.v[3].c_sun,FA.v[3].c_sun,uA,uF),
					FB.v[3].t,
					FA.v[3].t,
					FB.v[3].c_rgb_hemi,
					FA.v[3].c_rgb_hemi
				},

				FLOD::_hw{
					FB.v[0].v + shift,
					FA.v[0].v + shift,
					FB.N,
					FA.N,
					color_rgba(FB.v[0].c_sun,FA.v[0].c_sun,uA,uF),
					FB.v[0].t,
					FA.v[0].t,
					FB.v[0].c_rgb_hemi,
					FA.v[0].c_rgb_hemi
				},

				FLOD::_hw{
					FB.v[2].v + shift,
					FA.v[2].v + shift,
					FB.N,
					FA.N,
					color_rgba(FB.v[2].c_sun,FA.v[2].c_sun,uA,uF),
					FB.v[2].t,
					FA.v[2].t,
					FB.v[2].c_rgb_hemi,
					FA.v[2].c_rgb_hemi
				},

				FLOD::_hw{
					FB.v[1].v + shift,
					FA.v[1].v + shift,
					FB.N,
					FA.N,
					color_rgba(FB.v[1].c_sun,FA.v[1].c_sun,uA,uF),
					FB.v[1].t,
					FA.v[1].t,
					FB.v[1].c_rgb_hemi,
					FA.v[1].c_rgb_hemi
				}
			};
			V++;
		}
		lstLODgroups.push_back(cur_count);
		RCache.Vertex.Unlock(VertexCount, Stride);

		// *** Render
		RCache.set_xform_world(Fidentity);
		for (u32 uiPass = 0; uiPass < PassCount; ++uiPass)
		{
			u32 current = BatchStart;
			u32 vCurOffset = vOffset;
			
			for (int p_count : lstLODgroups)
			{
				u32 uiNumPasses = mapLOD[current].val.pVisual->shader->E[shid]->passes.size();
				if (uiPass<uiNumPasses)
				{
					RCache.set_Element(mapLOD[current].val.pVisual->shader->E[shid], uiPass);
					RCache.set_Geometry(firstV->geom);
					RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST,vCurOffset,0,4*p_count,0,2*p_count);
					RCache.stat.r.s_flora_lods.add(4 * p_count);
				}
				current	+= p_count;
				vCurOffset += 4*p_count;
			}

		}

		lstLODgroups.clear();
		BatchStart += BatchSize;
	}

	mapLOD.clear();
}
