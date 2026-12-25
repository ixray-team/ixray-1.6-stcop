#include "stdafx.h"


#include "xr_efflensflare.h"

#include "IGame_Persistent.h"
#include "Environment.h"
//#include "SkeletonCustom.h"
//	Instead of SkeletonCustom:
#include "bone.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrCore/Collision/cl_intersect.h"

#include "../xrServerEntities/object_broker.h"

#ifdef _EDITOR
	#include "ui_toolscustom.h"
	#include "ui_main.h"
#else
	#include "xr_object.h"
#include "IGame_Level.h"
#endif

#define FAR_DIST g_pGamePersistent->Environment().CurrentEnv->far_plane

//#define MAX_Flares	24
//////////////////////////////////////////////////////////////////////////////
// Globals ///////////////////////////////////////////////////////////////////
//////////////////////////////////////////////////////////////////////////////
#define BLEND_INC_SPEED 8.0f
#define BLEND_DEC_SPEED 4.0f

//------------------------------------------------------------------------------
void CLensFlareDescriptor::SetSource(float fRadius, bool ign_color, const char* tex_name, const char* sh_name)
{
	m_Source.fRadius	= fRadius;
	m_Source.shader		= sh_name;
	m_Source.texture	= tex_name;
	m_Source.ignore_color=ign_color;
}

void CLensFlareDescriptor::SetGradient(float fMaxRadius, float fOpacity, const char* tex_name, const char* sh_name)
{
	m_Gradient.fRadius	= fMaxRadius;
	m_Gradient.fOpacity	= fOpacity;
	m_Gradient.shader	= sh_name;
	m_Gradient.texture	= tex_name;
}

void CLensFlareDescriptor::AddFlare(float fRadius, float fOpacity, float fPosition, const char* tex_name, const char* sh_name)
{
	SFlare F;
	F.fRadius	= fRadius;
	F.fOpacity	= fOpacity;
	F.fPosition	= fPosition;
	F.shader	= sh_name;
	F.texture	= tex_name;
	m_Flares.push_back	(F);
}

struct FlareDescriptorFields
{
	const char* line;
	const char* shader;
	const char* texture;
	const char* radius;
	const char* ignore_color;
};

FlareDescriptorFields SourceFields =
{
	"source", "source_shader", "source_texture", "source_radius", "source_ignore_color"
};

FlareDescriptorFields SunFields =
{
	"sun", "sun_shader", "sun_texture", "sun_radius", "sun_ignore_color"
};

void CLensFlareDescriptor::load(CInifile* pIni, const char* sect)
{
	section		= sect;

	const auto read = [&](FlareDescriptorFields f)
		{
			m_Flags.set(flSource, pIni->r_bool(sect, f.line));
			if (m_Flags.is(flSource))
			{
				const char* s = pIni->r_string(sect, f.shader);
				const char* t = pIni->r_string(sect, f.texture);
				float r = pIni->r_float(sect, f.radius);
				bool i = pIni->r_bool(sect, f.ignore_color);
				SetSource(r, i, t, s);
			}
		};

	if (pIni->line_exist(sect, SourceFields.line))
	{
		read(SourceFields);
		// What if someone adapted SOC configs and didn't deleted "source" field?
		// Try to read "sun" optional overriding values.
		if (pIni->line_exist(sect, SunFields.line))
			read(SunFields);
	}
	else
		read(SunFields);

	m_Flags.set	(flFlare,pIni->r_bool ( sect,"flares" ));
	if (m_Flags.is(flFlare)){
		const char* S= pIni->r_string 	( sect,"flare_shader" );
		const char* T= pIni->r_string 	( sect,"flare_textures" );
		const char* R= pIni->r_string 	( sect,"flare_radius" );
		const char* O= pIni->r_string 	( sect,"flare_opacity");
		const char* P= pIni->r_string 	( sect,"flare_position");
		u32 tcnt= _GetItemCount(T);
		string256 name;
		for (u32 i=0; i<tcnt; i++){
			_GetItem(R,i,name); float r=(float)atof(name);
			_GetItem(O,i,name); float o=(float)atof(name);
			_GetItem(P,i,name); float p=(float)atof(name);
			_GetItem(T,i,name);
			AddFlare(r,o,p,name,S);
		}
	}
	m_Flags.set	(flGradient,CInifile::IsBOOL(pIni->r_string( sect, "gradient")));
	if (m_Flags.is(flGradient)){
		const char* S= pIni->r_string 	( sect,"gradient_shader" );
		const char* T= pIni->r_string	( sect,"gradient_texture" );
		float r	= pIni->r_float		( sect,"gradient_radius"  );
		float o = pIni->r_float		( sect,"gradient_opacity" );
		SetGradient(r,o,T,S);
	}
	m_StateBlendUpSpeed	= 1.f/(std::max(pIni->r_float( sect,"blend_rise_time" ),0.f)+EPS_S);
	m_StateBlendDnSpeed	= 1.f/(std::max(pIni->r_float( sect,"blend_down_time" ),0.f)+EPS_S);

	OnDeviceCreate();
}

void CLensFlareDescriptor::OnDeviceCreate()
{
	// shaders
	m_Gradient.m_pRender->CreateShader(*m_Gradient.shader,*m_Gradient.texture);
	m_Source.m_pRender->CreateShader(*m_Source.shader,*m_Source.texture);
	for (FlareIt it=m_Flares.begin(); it!=m_Flares.end(); it++) 
		it->m_pRender->CreateShader(*it->shader,*it->texture);
	/*
	m_Gradient.hShader	= CreateShader	(*m_Gradient.texture,*m_Gradient.shader);
	m_Source.hShader	= CreateShader	(*m_Source.texture,*m_Source.shader);
	for (FlareIt it=m_Flares.begin(); it!=m_Flares.end(); it++) it->hShader = CreateShader(*it->texture,*it->shader);
	*/
}

void CLensFlareDescriptor::OnDeviceDestroy()
{
	// shaders
	m_Gradient.m_pRender->DestroyShader();
	m_Source.m_pRender->DestroyShader();
	for (FlareIt it=m_Flares.begin(); it!=m_Flares.end(); it++)
		it->m_pRender->DestroyShader();
	/*
	m_Gradient.hShader.destroy	();
	m_Source.hShader.destroy	();
	for (FlareIt it=m_Flares.begin(); it!=m_Flares.end(); it++) it->hShader.destroy();
	*/
}

//------------------------------------------------------------------------------
CLensFlare::CLensFlare()
{
	// Device
	dwFrame						= 0xfffffffe;

	fBlend						= 0.f;

	LightColor.set				( 0xFFFFFFFF );
	fGradientValue				= 0.f;

	//hGeom						= 0;
	m_Current					= 0;

	m_State						= lfsNone;
	m_StateBlend				= 0.f;

	for( int i=0; i<MAX_RAYS; ++i)
	{
		m_ray_cache[i].verts[0].set	(0,0,0);
		m_ray_cache[i].verts[1].set	(0,0,0);
		m_ray_cache[i].verts[2].set	(0,0,0);
	}

	OnDeviceCreate				();	
}

CLensFlare::~CLensFlare()
{
	OnDeviceDestroy				();
	delete_data(m_Palette);	
}

struct STranspParam
{
	Fvector				P;
	Fvector				D;
	float				f;
	//CLensFlare*			parent;
	collide::ray_cache*	pray_cache;
	float				vis;
	float				vis_threshold;
	STranspParam		(collide::ray_cache	*p, const Fvector& _P, const Fvector& _D, float _f, float _vis_threshold):P(_P),D(_D),f(_f),pray_cache(p),vis(1.f),vis_threshold(_vis_threshold){}
};

IC bool material_callback(collide::rq_result& result, void* params)
{
	STranspParam* fp= (STranspParam*)params;
	float vis		= 1.f;
	if (result.O){
		vis			= 0.f;
		//CKinematics*K=PKinematics(result.O->renderable.visual);
		IKinematics*K=PKinematics(result.O->renderable.visual);
		if (K&&(result.element>0))
			vis		= g_pGamePersistent->MtlTransparent(K->LL_GetData(u16(result.element)).game_mtl_idx);
	}
	else
	{
		CDB::TRI& T	= g_pGameLevel->ObjectSpace.GetStaticTris()[result.element];
		vis = g_pGamePersistent->MtlTransparent(T.material);
		if (fis_zero(vis))
		{
			xr_vector<Fvector>& V = g_pGameLevel->ObjectSpace.GetStaticVerts();
			auto& Tidxs = T.verts;
			fp->pray_cache->set(fp->P,fp->D,fp->f,true);
			fp->pray_cache->verts[0] = V[Tidxs[0]];
			fp->pray_cache->verts[1] = V[Tidxs[1]];
			fp->pray_cache->verts[2] = V[Tidxs[2]];
		}
	}
	fp->vis			*=vis;
	return (fp->vis>fp->vis_threshold); 
}

IC void	blend_lerp	(float& cur, float tgt, float speed, float dt)
{
	float diff		= tgt - cur;
	float diff_a	= std::abs(diff);
	if (diff_a<EPS_S)	return;
	float mot		= speed*dt;
	if (mot>diff_a) mot=diff_a;
	cur				+= (diff/diff_a)*mot;
}

static Fvector2 RayDeltas[CLensFlare::MAX_RAYS] = 
{
	{ 0,		0 },
	{ 1,		0 },
	{ -1,		0 },
	{ 0,		-1 },
	{ 0,		1 },
};

void CLensFlare::OnFrame(shared_str id)
{
	PROF_EVENT("CLensFlare::OnFrame");
	if (dwFrame==Device.dwFrame)
		return;

	if (!g_pGameLevel)
		return;

	dwFrame			= Device.dwFrame;

	R_ASSERT		( _valid(g_pGamePersistent->Environment().CurrentEnv->sun_dir) );
	// The sun and its glare stand where the renderer lights from
	vSunDir.mul		(::Render->SunDirection(),-1);
	float Risen = 1.0f;

	// The moon stands where it is, under the horizon too, and its sprite comes out of it as it rises
	if (const CEnvDescriptorMixer& Env = *g_pGamePersistent->Environment().CurrentEnv; Env.IsMoon)
	{
		constexpr float Under = -0.02f;
		constexpr float Over = 0.03f;
		vSunDir = Env.MoonWay;
		Risen = clampr((vSunDir.y - Under) / (Over - Under), 0.0f, 1.0f);
	}

	R_ASSERT		( _valid(vSunDir) );

	// color
	float tf		= g_pGamePersistent->Environment().fTimeFactor;
	Fvector& c		= g_pGamePersistent->Environment().CurrentEnv->sun_color;
	LightColor.set	(c.x,c.y,c.z,1.f); 

    CInifile * pIni = g_pGamePersistent->Environment().m_suns_config;
    if (!pIni)
        pIni = pSettings;

    CLensFlareDescriptor* desc = id.size() ? g_pGamePersistent->Environment().add_flare(m_Palette, id, pIni) : nullptr;

	// The sun and the moon change places at once: neither fades where the other stands
	if (IsMoon != g_pGamePersistent->Environment().CurrentEnv->IsMoon)
	{
		IsMoon = !IsMoon;
		m_Current = desc;
		m_State = lfsShow;
		m_StateBlend = 0.0f;
	}

//	LFState			previous_state = m_State;
	switch(m_State){
	case lfsNone: m_State=lfsShow; m_Current=desc; break;
	case lfsIdle: if (desc!=m_Current) m_State=lfsHide; 	break;
	case lfsShow: 
		m_StateBlend 	= m_Current?(m_StateBlend + m_Current->m_StateBlendUpSpeed * Device.fTimeDelta * tf):1.f+EPS;
		if (m_StateBlend>=1.f) m_State=lfsIdle;
	break;
	case lfsHide: 
		m_StateBlend 	= m_Current?(m_StateBlend - m_Current->m_StateBlendDnSpeed * Device.fTimeDelta * tf):0.f-EPS;
		if (m_StateBlend<=0.f){ 	
			m_State		= lfsShow;
			m_Current	= desc;
			m_StateBlend= m_Current?m_Current->m_StateBlendUpSpeed * Device.fTimeDelta * tf:0;
		}
	break;
	}
//	Msg				("%6d : [%s] -> [%s]", Device.dwFrame, state_to_string(previous_state), state_to_string(m_State));
	clamp(m_StateBlend,0.f,1.f);

	SourceShare = m_StateBlend * Risen;

	if ((m_Current==0)||(LightColor.magnitude_rgb()==0.f)||!(Risen > 0.0f)){bRender=false; return;}

	//
	// Compute center and axis of flares
	//
	float fDot;

	Fvector vecPos;

	Fmatrix	matEffCamPos;
	matEffCamPos.identity();
	// Calculate our position and direction

	matEffCamPos.i.set(Device.vCameraRight);
	matEffCamPos.j.set(Device.vCameraTop);
	matEffCamPos.k.set(Device.vCameraDirection);
	vecPos.set(Device.vCameraPosition);

	vecDir.set(0.0f, 0.0f, 1.0f);
	matEffCamPos.transform_dir(vecDir);
	vecDir.normalize();

	// Figure out of light (or flare) might be visible
	vecLight.set(vSunDir);
	vecLight.normalize();

	fDot = vecLight.dotproduct(vecDir);

	if(fDot <= 0.01f){	bRender = false; return;} else bRender = true;

	// Calculate the point directly in front of us, on the far clip plane
	float 	fDistance	= FAR_DIST*0.75f;
	vecCenter.mul(vecDir, fDistance);
	vecCenter.add(vecPos);
	// Calculate position of light on the far clip plane
	vecLight.mul(fDistance / fDot);
	vecLight.add(vecPos);
	// Compute axis which goes from light through the center of the screen
	vecAxis.sub(vecLight, vecCenter);

	//
	// Figure out if light is behind something else
	vecX.set(1.0f, 0.0f, 0.0f);
	matEffCamPos.transform_dir(vecX);
	vecX.normalize();
	R_ASSERT( _valid(vecX) );

	vecY.crossproduct(vecX, vecDir);
	R_ASSERT( _valid(vecY) );

#ifdef _EDITOR
	float dist = UI->ZFar();
	if (Tools->RayPick(Device.m_Camera.GetPosition(),vSunDir,dist))
		fBlend = fBlend - BLEND_DEC_SPEED * Device.fTimeDelta;
	else
		fBlend = fBlend + BLEND_INC_SPEED * Device.fTimeDelta;
#else

	//	Side vectors to bend normal.
	Fvector vecSx;
	Fvector vecSy;

	//float fScale = m_Current->m_Source.fRadius * vSunDir.magnitude();
	//float fScale = m_Current->m_Source.fRadius;
	//	HACK: it must be read from the weather!
	float fScale = 0.02f;

	vecSx.mul(vecX, fScale);
	vecSy.mul(vecY, fScale);

	CObject*	o_main		= g_pGameLevel->CurrentViewEntity();
	R_ASSERT				( _valid(vSunDir) );
	STranspParam TP			(&m_ray_cache[0],Device.vCameraPosition,vSunDir,1000.f,EPS_L);

	R_ASSERT				( _valid(TP.P) );
	R_ASSERT				( _valid(TP.D) );
	collide::ray_defs RD	(TP.P,TP.D,TP.f,CDB::OPT_CULL,collide::rqtBoth);
	float	fVisResult = 0.0f;

	for ( int i=0; i<MAX_RAYS; ++i)
	{
		TP.D = vSunDir;
		TP.D.add(Fvector().mul( vecSx, RayDeltas[i].x));
		TP.D.add(Fvector().mul( vecSy, RayDeltas[i].y));
		R_ASSERT		( _valid(TP.D) );
		TP.pray_cache	= &(m_ray_cache[i]);
		TP.vis			= 1.0f;
		RD.dir			= TP.D;

		if (m_ray_cache[i].result&&m_ray_cache[i].similar(TP.P,TP.D,TP.f)){
			// similar with previous query == 0
			TP.vis				= 0.f;
		}else{
			float _u,_v,_range;
			if (CDB::TestRayTri(TP.P,TP.D,m_ray_cache[i].verts,_u,_v,_range,false)&&(_range>0 && _range<TP.f)){
				TP.vis			= 0.f;
			}else{
				// cache outdated. real query.
				r_dest.r_clear	();
				if (g_pGameLevel->ObjectSpace.RayQuery	(r_dest,RD,material_callback,&TP,nullptr,o_main))
					m_ray_cache[i].result = false			;
			}
		}

		fVisResult += TP.vis;
	}

	fVisResult *= (1.0f / (float) MAX_RAYS);

	blend_lerp(fBlend,fVisResult,BLEND_DEC_SPEED,Device.fTimeDelta);

#endif
	clamp( fBlend, 0.0f, 1.0f );

	// gradient
	if (m_Current->m_Flags.is(CLensFlareDescriptor::flGradient))
	{
		Fvector				scr_pos;
		Device.mFullTransform.transform	( scr_pos, vecLight );
		float kx = 1, ky = 1;
		float sun_blend		= 0.5f;
		float sun_max		= 2.5f;
		scr_pos.y			*= -1;

		if (std::abs(scr_pos.x) > sun_blend)	kx = ((sun_max - (float)std::abs(scr_pos.x))) / (sun_max - sun_blend);
		if (std::abs(scr_pos.y) > sun_blend)	ky = ((sun_max - (float)std::abs(scr_pos.y))) / (sun_max - sun_blend);

		if (!((std::abs(scr_pos.x) > sun_max) || (std::abs(scr_pos.y) > sun_max))){
			float op		= m_StateBlend*m_Current->m_Gradient.fOpacity;
			fGradientValue	= kx * ky *  op * fBlend;
		}else
			fGradientValue	= 0;
	}
}

void CLensFlare::Render(bool bSun, bool bFlares, bool bGradient)
{
	if (!bRender)		return;
	if(!m_Current)		return;
	VERIFY				(m_Current);

	m_pRender->Render(*this, bSun, bFlares, bGradient);
}

shared_str CLensFlare::AppendDef(CEnvironment& environment, CInifile* pIni, const char* sect)
{
	if (!sect||(0==sect[0])) 
		return "";

	environment.add_flare(m_Palette, sect, pIni); 
	return sect;
}

void CLensFlare::OnDeviceCreate()
{
	m_pRender->OnDeviceCreate();

	// palette
	for (LensFlareDescIt it=m_Palette.begin(); it!=m_Palette.end(); it++)
		(*it)->OnDeviceCreate();
}

void CLensFlare::OnDeviceDestroy()
{
	// palette
	for (LensFlareDescIt it=m_Palette.begin(); it!=m_Palette.end(); it++)
		(*it)->OnDeviceDestroy();

	// VS
	//hGeom.destroy();
	m_pRender->OnDeviceDestroy();
}
