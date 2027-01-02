#include "stdafx.h"
#include "../../xrEngine/CustomHUD.h"

float				g_fSCREEN		;
float				g_fSCREEN_MU0;
float				g_fSCREEN_MU1;
float				g_fSCREEN_MU2;
float				g_fSCREEN_MU3;
float				g_fSCREEN_MU4;

extern float		r_dtex_range	;
extern float		r_ssaDISCARD	;
extern float		r_ssaDONTSORT	;
extern float		r_ssaLOD_A		;
extern float		r_ssaLOD_B		;
extern float		r_ssaHZBvsTEX	;
extern float		r_ssaGLOD_start,	r_ssaGLOD_end;
extern float		r_ssaLOD_MU0		;
extern float		r_ssaLOD_MU1		;
extern float		r_ssaLOD_MU2		;
extern float		r_ssaLOD_MU3		;
extern float		r_ssaLOD_MU4		;

void CRender::UpdateSsaThresholds(float FOV)
{
	// Transfer to global space to avoid deep pointer access
	IRender_Target* T				=	RImplementation.getTarget	();
	float	fov_factor				=	_sqr		(90.f / FOV);
	g_fSCREEN						=	float(T->get_core_width()*T->get_core_height())*fov_factor*(EPS_S+ps_r__LOD);

	g_fSCREEN_MU0					=	(ps_r__LOD_MU_X*25.0f);
	g_fSCREEN_MU1					=	(ps_r__LOD_MU_X*50.0f);
	g_fSCREEN_MU2					=	(ps_r__LOD_MU_X*75.0f);
	g_fSCREEN_MU3					=	(ps_r__LOD_MU_X*100.0f);
	g_fSCREEN_MU4					=	(ps_r__LOD_MU_X*125.0f);

	r_ssaDISCARD					=	_sqr(ps_r__ssaDISCARD)		/g_fSCREEN;
	r_ssaDONTSORT					=	_sqr(ps_r__ssaDONTSORT/3)	/g_fSCREEN;
	r_ssaLOD_A						=	_sqr(ps_r2_ssaLOD_A/3)		/g_fSCREEN;
	r_ssaLOD_B						=	_sqr(ps_r2_ssaLOD_B/3)		/g_fSCREEN;

	r_ssaLOD_MU0					=	g_fSCREEN_MU0; //MU LOD0 (Original MU)
	r_ssaLOD_MU1					=	g_fSCREEN_MU1; //MU LOD1
	r_ssaLOD_MU2					=	g_fSCREEN_MU2; //MU LOD2
	r_ssaLOD_MU3					=	g_fSCREEN_MU3; //MU LOD3
	r_ssaLOD_MU4					=	g_fSCREEN_MU4; //MU LOD4

	r_ssaGLOD_start					=	_sqr(ps_r__GLOD_ssa_start/3)/g_fSCREEN;
	r_ssaGLOD_end					=	_sqr(ps_r__GLOD_ssa_end/3)	/g_fSCREEN;
	r_ssaHZBvsTEX					=	_sqr(ps_r__ssaHZBvsTEX/3)	/g_fSCREEN;
	r_dtex_range					=	ps_r2_df_parallax_range * g_fSCREEN / (1024.f * 768.f);
}

void CRender::Calculate		()
{
	CRenderSceneScope SceneScope(this);
	mapDistort.clear();
	mapHUDDistort.clear();
	ResetLightSelection();
	UpdateSsaThresholds(Device.fFOV);
	
	// Detect camera-sector (the editors have no sectors or portals)
	const bool HasSectors = !Device.IsEditorMode();
	if (HasSectors && !vLastCameraPos.similar(Device.vCameraPosition,EPS_S)) 
	{
		CSector* pSector		= (CSector*)detectLastSector(Device.vCameraPosition);
		if (pSector && (pSector!=pLastSector))
			g_pGamePersistent->OnSectorChanged( translateSector(pSector) );

		if (0==pSector) pSector = pLastSector;
		pLastSector = pSector;
		vLastCameraPos.set(Device.vCameraPosition);
	}

	if (Lights.sun_original._get() == nullptr || Lights.sun_adapted._get() == nullptr)
		Lights.LoadEditor();

	// The unlit editor view (no weather) has no sun
	if (!Device.IsEditorMode() || IsSecondaryScene || EditorIsLit())
	{
		Lights.Update();
	}
	else
	{
		Lights.package.clear();
	}

	lstRenderables.resize(0);
	lstRenderables.reserve(4096);
}
