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
extern float		r_ssaLOD_MU[5]		;

GraphView CRender::MakeGraphView(u32 Phase) const
{
	GraphView View;
	View.Phase = Phase;
	View.CameraPosition = RFrame.vCameraPosition;
	View.Fov = RFrame.fFOV;
	View.ViewportNear = RFrame.fViewportNear;
	View.SsaDiscard = r_ssaDISCARD;
	View.SsaLodA = r_ssaLOD_A;
	View.SsaLodB = r_ssaLOD_B;
	View.DetailTextureRange = r_dtex_range;
	std::copy(std::begin(r_ssaLOD_MU), std::end(r_ssaLOD_MU), View.LodMu);

	if (RFrame.HasEnv())
	{
		const CEnvDescriptorMixer& Env = RFrame.Env();
		View.HasEnvironment = true;
		View.FarPlane = Env.far_plane;
		View.FogDistance = Env.fog_distance;
	}
	return View;
}

void CRender::Calculate		()
{
	// Done for this frame ahead of it, with its collect (CollectFrame)
	if (CollectedFrame == RFrame.dwFrame &&!Device.IsEditorMode())
	{
		return;
	}

	// A view of the editors has a camera of its own
	RFrame.Sync();

	// Transfer to global space to avoid deep pointer access
	IRender_Target* T				=	getTarget	();
	float	fov_factor				=	_sqr		(90.f / RFrame.fFOV);
	g_fSCREEN						=	float(T->get_width()*T->get_height())*fov_factor*(EPS_S+ps_r__LOD);

	g_fSCREEN_MU0					=	(ps_r__LOD_MU_X*25.0f);
	g_fSCREEN_MU1					=	(ps_r__LOD_MU_X*50.0f);
	g_fSCREEN_MU2					=	(ps_r__LOD_MU_X*75.0f);
	g_fSCREEN_MU3					=	(ps_r__LOD_MU_X*100.0f);
	g_fSCREEN_MU4					=	(ps_r__LOD_MU_X*125.0f);

	r_ssaDISCARD					=	_sqr(ps_r__ssaDISCARD)		/g_fSCREEN;
	r_ssaDONTSORT					=	_sqr(ps_r__ssaDONTSORT/3)	/g_fSCREEN;
	r_ssaLOD_A						=	_sqr(ps_r2_ssaLOD_A/3)		/g_fSCREEN;
	r_ssaLOD_B						=	_sqr(ps_r2_ssaLOD_B/3)		/g_fSCREEN;

	r_ssaLOD_MU[0]					=	g_fSCREEN_MU0; //MU LOD0 (Original MU)
	r_ssaLOD_MU[1]					=	g_fSCREEN_MU1; //MU LOD1
	r_ssaLOD_MU[2]					=	g_fSCREEN_MU2; //MU LOD2
	r_ssaLOD_MU[3]					=	g_fSCREEN_MU3; //MU LOD3
	r_ssaLOD_MU[4]					=	g_fSCREEN_MU4; //MU LOD4

	// The pixels of error the level's clusters may show (r_lod_error) scale the screen size the progressive models lose
	// their detail at: at the minimal preset's 16 an NPC was drawn whole where the ground under it was a few triangles.
	// Not the trees' cards: a card is 64 pixels an angle, and brought four times nearer the trees stood as dark smudges
	const float Coarser = std::max(ps_r_lod_error, 1.0f);
	r_ssaGLOD_start					=	_sqr(ps_r__GLOD_ssa_start/3)/g_fSCREEN * Coarser;
	r_ssaGLOD_end					=	_sqr(ps_r__GLOD_ssa_end/3)	/g_fSCREEN * Coarser;
	r_ssaHZBvsTEX					=	_sqr(ps_r__ssaHZBvsTEX/3)	/g_fSCREEN;
	r_dtex_range					=	ps_r2_df_parallax_range * g_fSCREEN / (1024.f * 768.f);
	
	// Detect camera-sector (the editors have no sectors or portals)
	const bool HasSectors = !Device.IsEditorMode();
	if (HasSectors && !vLastCameraPos.similar(RFrame.vCameraPosition,EPS_S)) 
	{
		CSector* pSector		= (CSector*)detectLastSector(RFrame.vCameraPosition);
		if (pSector && (pSector!=pLastSector))
			g_pGamePersistent->OnSectorChanged( translateSector(pSector) );

		if (0==pSector) pSector = pLastSector;
		pLastSector = pSector;
		vLastCameraPos.set(RFrame.vCameraPosition);
	}

	// The unlit editor view (no weather) has no sun
	if (!Device.IsEditorMode() || EditorIsLit())
	{
		Lights.Update();
	}

	GraphMain.lstRenderables.clear();
	GraphMain.lstRenderables.reserve(4096);
}
