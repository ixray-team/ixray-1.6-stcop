#include "stdafx.h"
#include "r__occlusion.h"

#include "QueryHelper.h"

R_occlusion::R_occlusion(void)
{
	enabled = !Core.ParamsData.test(ECoreParams::no_occq);
}
R_occlusion::~R_occlusion(void)
{
	occq_destroy	();
}
void	R_occlusion::occq_create	(u32	limit	)
{
	pool.reserve	(limit);
	used.reserve	(limit);
	fids.reserve	(limit);
	for (u32 it=0; it<limit; it++)
	{
		_Q	q;	q.order	= it;
		if	(FAILED( CreateQuery(&q.Q, D3DQUERYTYPE_OCCLUSION) ))	break;
		pool.insert	(pool.begin(), q);
	}
}
void	R_occlusion::occq_destroy	(				)
{
#if RENDER == R_R4
	for (auto& Query : DeferredQueries)
	{
		_RELEASE(Query.Q);
	}
	DeferredQueries.clear();
#endif
	while	(!used.empty())	{
		_RELEASE(used.back().Q);
		used.pop_back	();
	}
	while	(!pool.empty())	{
		_RELEASE(pool.back().Q);
		pool.pop_back	();
	}
	used.clear	();
	pool.clear	();
	fids.clear	();
}

void	R_occlusion::occq_refresh()
{
	if (!enabled)		return;
	PROF_EVENT("R_occlusion::occq_refresh");
	if (!used.empty())
	{
		for (const _Q& q : used)
			if (q.Q)
				pool.push_back(q);
		std::sort(pool.begin(), pool.end(), [](const _Q& a, const _Q& b) { return a.order > b.order; });
		used.clear	();
	}
	if (!fids.empty())
		fids.clear	();
}

void	R_occlusion::occq_stats()
{
	g_FontManager->pFontSystem->SetAligment(CGameFont::alCenter);
	g_FontManager->pFontSystem->SetColor(color_rgba(0,255,100,255));
	g_FontManager->pFontSystem->Out(float(Device.Width)*0.5f, 40, "pool: %d fids: %d used: %d", pool.size(), fids.size(), used.size());
}

u32		R_occlusion::occq_begin		(u32&	ID		)
{
	if (!enabled)
	{
		ID = iInvalidHandle;
		return 0;
	}
	PROF_EVENT("R_occlusion::occq_begin");
	//	Igor: prevent release crash if we issue too many queries
	if (pool.empty())
	{
		if ((Device.dwFrame % 40) == 0)
			Msg(" RENDER [Warning]: Too many occlusion queries were issued(>1536)!!!");
		ID = iInvalidHandle;

#if RENDER == R_R4
		if (g_AsyncLightOcclusion || !DeferredQueries.empty())
		{
			// Skip this test while the GPU finishes the outstanding queries.
			return 0;
		}
#endif
		//HACK: recreate HWOCC
		occq_destroy();
		occq_create(occq_size);

		if (pool.empty())//error in recreating stage :(
		{
			occq_destroy();
			enabled = false;
		}

		return 0;
	}

	RImplementation.stats.o_queries	++;
	if (!fids.empty())	{
		ID				= fids.back	();	
		fids.pop_back	();
		VERIFY				( pool.size() );
		used[ID]			= pool.back	();
	} else {
		ID					= (u32)used.size	();
		VERIFY				( pool.size() );
		used.push_back		(pool.back());
	}
	pool.pop_back			();
	//CHK_DX					(used[ID].Q->Issue	(D3DISSUE_BEGIN));
	CHK_DX					(BeginQuery(used[ID].Q));
	
	// Msg				("begin: [%2d] - %d", used[ID].order, ID);

	return			used[ID].order;
}
void	R_occlusion::occq_end		(u32&	ID		)
{
	if (!enabled)		return;
	PROF_EVENT("R_occlusion::occq_end");
	//	Igor: prevent release crash if we issue too many queries
	if (ID == iInvalidHandle) return;
	if (ID >= used.size() || !used[ID].Q) return;

	// Msg				("end  : [%2d] - %d", used[ID].order, ID);
	//CHK_DX			(used[ID].Q->Issue	(D3DISSUE_END));
	CHK_DX			(EndQuery(used[ID].Q));
}
R_occlusion::occq_result R_occlusion::occq_get		(u32&	ID		)
{
	if (!enabled)		return 0xffffffff;

	PROF_EVENT("R_occlusion::occq_get");
	//	Igor: prevent release crash if we issue too many queries
	if (ID == iInvalidHandle) return 0xFFFFFFFF;
	if (ID >= used.size() || !used[ID].Q)
	{
		ID = iInvalidHandle;
		return 0xFFFFFFFF;
	}

	occq_result	fragments	= 0;
	HRESULT hr;
	// CHK_DX		(used[ID].Q->GetData(&fragments,sizeof(fragments),D3DGETDATA_FLUSH));
	// Msg			("get  : [%2d] - %d => %d", used[ID].order, ID, fragments);
	CTimer	T;
	T.Start	();
	Device.Statistic->RenderDUMP_Wait.Begin	();
	{
		PROF_EVENT("GPU::GetData");
		//while	((hr=used[ID].Q->GetData(&fragments,sizeof(fragments),D3DGETDATA_FLUSH))==S_FALSE) {
		VERIFY2( ID<used.size(),make_string<const char*>("_Pos = %d, size() = %d ", ID, used.size()));
		while	((hr=GetData(used[ID].Q, &fragments,sizeof(fragments)))==S_FALSE) 
		{
			if (T.GetElapsed_ms_f() >= 0.1f)
			{
				fragments = 5;
				break;
			}
		}
	}
	Device.Statistic->RenderDUMP_Wait.End	();
	if		(hr == D3DERR_DEVICELOST)	fragments = 0xffffffff;

	if (0==fragments)	RImplementation.stats.o_culled	++;

	RecycleQuery(DetachQuery(ID));
	return fragments;
}

R_occlusion::_Q R_occlusion::DetachQuery(u32& Id)
{
	const auto Query = used[Id];
	used[Id].Q = nullptr;
	fids.push_back(Id);
	Id = iInvalidHandle;
	return Query;
}

void R_occlusion::RecycleQuery(const _Q& Query)
{
	auto Position = pool.end();
	while (Position != pool.begin() && (Position - 1)->order < Query.order)
	{
		--Position;
	}
	pool.insert(Position, Query);
}

#if RENDER == R_R4
R_occlusion::occq_result R_occlusion::GetLightResult(u32& Id)
{
	if (!g_AsyncLightOcclusion)
	{
		return occq_get(Id);
	}

	constexpr occq_result AssumeVisible = 0xffffffff;
	if (!enabled || Id >= used.size() || !used[Id].Q)
	{
		Id = iInvalidHandle;
		return AssumeVisible;
	}

	PROF_EVENT("Render.LightOcclusion.TryRead");
	occq_result Samples = 0;
	const HRESULT Status = GetData(used[Id].Q, &Samples, sizeof(Samples), D3D11_ASYNC_GETDATA_DONOTFLUSH);
	const auto Query = DetachQuery(Id);
	if (Status == S_FALSE)
	{
		// Use conservative visibility, as for the legacy timeout, and keep the live query out of the pool.
		DeferredQueries.push_back(Query);
		PROF_EVENT("Render.LightOcclusion.NotReady");
		return AssumeVisible;
	}
	RecycleQuery(Query);
	if (Status == S_OK && Samples == 0)
	{
		++RImplementation.stats.o_culled;
	}
	return Status == S_OK ? Samples : AssumeVisible;
}

void R_occlusion::RecycleDeferredQueries()
{
	if (DeferredQueries.empty())
	{
		return;
	}
	PROF_EVENT("Render.LightOcclusion.Recycle");
	DeferredQueries.erase(std::remove_if(DeferredQueries.begin(), DeferredQueries.end(), [this](const _Q& Query)
	{
		if (GetData(Query.Q, nullptr, 0, D3D11_ASYNC_GETDATA_DONOTFLUSH) == S_FALSE)
		{
			return false;
		}
		RecycleQuery(Query);
		return true;
	}), DeferredQueries.end());
}
#endif
