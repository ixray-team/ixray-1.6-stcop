#include "stdafx.h"


#define CUSTOMOBJECT_CHUNK_PARAMS 		0xF900
#define CUSTOMOBJECT_CHUNK_LOCK	 		0xF902
#define CUSTOMOBJECT_CHUNK_TRANSFORM	0xF903
#define CUSTOMOBJECT_CHUNK_GROUP		0xF904
#define CUSTOMOBJECT_CHUNK_MOTION		0xF905
#define CUSTOMOBJECT_CHUNK_FLAGS		0xF906
#define CUSTOMOBJECT_CHUNK_NAME			0xF907
#define CUSTOMOBJECT_CHUNK_MOTION_PARAM	0xF908


CCustomObject::CCustomObject(LPVOID data, const char* name)
{
	save_id				= 0;
    FClassID 			= OBJCLASS_DUMMY;

    FParentTools = 0;
    if (name) 	FName 	= name;
    m_CO_Flags.assign	(0);
    m_RT_Flags.assign	(flRT_Valid|flRT_Visible);
    m_pOwnerObject		= 0;
    ResetTransform		();
    m_RT_Flags.set		(flRT_UpdateTransform,true);
    m_Motion			= NULL;
    m_MotionParams 		= NULL;

    FPosition.set		(0,0,0);
    FScale.set			(1,1,1);
    FRotation.set		(0,0,0);
}


CCustomObject::~CCustomObject()
{
	xr_delete				(m_Motion);
    xr_delete				(m_MotionParams);
}
bool CCustomObject::IsRender()
{
	Fbox bb; GetBox(bb);
    float distance = 0.f;
    {
        Fvector center;
        bb.getcenter(center);
        distance = center.distance_to(EDevice->vCameraPosition);
    }
    if (distance > bb.getradius() + EDevice->RenderRadius)
        return false;
    return ::Render->occ_visible(bb)||( Selected() && m_CO_Flags.is_any(flRenderAnyWayIfSelected|flMotion) );
}

void CCustomObject::OnUpdateTransform()
{

	m_RT_Flags.set			(flRT_UpdateTransform,false);
    // update transform matrix

	FTransformR.setXYZi		(-GetRotation().x, -GetRotation().y, -GetRotation().z);
                                
	FTransformS.scale		(GetScale());
	FTransformP.translate	(GetPosition());
	FTransformRP.mul		(FTransformP,FTransformR);
	FTransform.mul			(FTransformRP,FTransformS);
    FITransformRP.invert	(FTransformRP);
    FITransform.invert		(FTransform);

    if (Motionable()&&Visible()&&Selected()&&m_CO_Flags.is(flAutoKey)) AnimationCreateKey(m_MotionParams->Frame());
}

void CCustomObject::Select( int flag )
{
    if (m_RT_Flags.is(flRT_Visible) && (!!m_RT_Flags.is(flRT_Selected) != flag))
    {
        m_RT_Flags.set(flRT_Selected, (flag == -1) ? (m_RT_Flags.is(flRT_Selected) ? false : true) : flag);
        //UI->RedrawScene		();
        ExecCommand(COMMAND_UPDATE_PROPERTIES);

        if (FParentTools)
        {
            FParentTools->OnSelected(this);
        }
    }
}

void CCustomObject::Show( bool flag )
{
	m_RT_Flags.set	   	(flRT_Visible,flag);

    if (!m_RT_Flags.is(flRT_Visible)) 
    	m_RT_Flags.set(flRT_Selected, false);
        
    UI->RedrawScene();
};

void CCustomObject::Lock( bool flag )
{
	m_RT_Flags.set(flRT_Locked, flag);
}

bool   CCustomObject::Editable() const 
{
	bool b1 = m_CO_Flags.is(flObjectInGroup);
    bool b2 = m_CO_Flags.is(flObjectInGroupUnique);
	return !b1 || (b1&&b2);
}

bool  CCustomObject::LoadLTX(CInifile& ini, const char* sect_name)
{
    u32 flags = ini.r_u32(sect_name, "co_flags");
    m_CO_Flags.assign(flags);

    if (ini.line_exist(sect_name, "rt_flags"))
    {
        flags = ini.r_u32(sect_name, "rt_flags");
        m_RT_Flags.assign(flags);
    }

	FName				= ini.r_string(sect_name, "name");
    FPosition			= ini.r_fvector3 	(sect_name, "position");
    VERIFY2				(_valid(FPosition), sect_name);
    FRotation			= ini.r_fvector3 	(sect_name, "rotation");
    VERIFY2				(_valid(FRotation), sect_name);
    FScale				= ini.r_fvector3 	(sect_name, "scale");
    VERIFY2				(_valid(FScale), sect_name);

	// Saved runtime flags may have cleared the update bit, but LTX stores no matrices.
	UpdateTransform();

    // object motion
    if (m_CO_Flags.is(flMotion))
    {
    	m_CO_Flags.set(flMotion, false);
//    	R_ASSERT		(0);
/*
    	VERIFY			(m_Motion);
		F.open_chunk	(CUSTOMOBJECT_CHUNK_MOTION);
		m_Motion->Save	(F);
		F.close_chunk	();
  */
//        m_MotionParams->t_current = ini.r_float		(sect_name, "motion_params_t");
    }
	return true;
}

bool CCustomObject::LoadStream(IReader& F)
{
    R_ASSERT(F.find_chunk(CUSTOMOBJECT_CHUNK_FLAGS));
    {
        m_CO_Flags.assign(F.r_u32());
    	
        R_ASSERT(F.find_chunk(CUSTOMOBJECT_CHUNK_NAME));
        F.r_stringZ		(FName);
    }

	m_RT_Flags.set(flRT_Locked, F.find_chunk(CUSTOMOBJECT_CHUNK_LOCK) == sizeof(u16) && F.r_u16() != 0);

	if(F.find_chunk(CUSTOMOBJECT_CHUNK_TRANSFORM))
    {
        F.r_fvector3(FPosition);
        F.r_fvector3(FRotation);
    VERIFY(_valid(FRotation));
        F.r_fvector3(FScale);
    }

    // object motion
    if (F.find_chunk(CUSTOMOBJECT_CHUNK_MOTION))
    {
        m_Motion 	= new COMotion();
        if (!m_Motion->Load(F)){
            ELog.Msg(mtError,"CustomObject: '%s' - motion has different version. Load failed.",GetName());
            xr_delete(m_Motion);
        }
        m_MotionParams = new SAnimParams();
	    m_MotionParams->Set(m_Motion);
        AnimationUpdate(m_MotionParams->Frame());
    }

    if (F.find_chunk(CUSTOMOBJECT_CHUNK_MOTION_PARAM)){
    	m_MotionParams->t_current = F.r_float();
        AnimationUpdate(m_MotionParams->Frame());
    }

	UpdateTransform	();

	return true;
}

void CCustomObject::SaveLTX(CInifile& ini, const char* sect_name)
{
	ini.w_u32		(sect_name, "co_flags", m_CO_Flags.get());
    ini.w_u32		(sect_name, "rt_flags", m_RT_Flags.get());

	ini.w_string	(sect_name, "name", FName.c_str());

    ini.w_fvector3 	(sect_name, "position", FPosition);
    ini.w_fvector3 	(sect_name, "rotation", FRotation);
    ini.w_fvector3 	(sect_name, "scale", FScale);

/*
    // object motion
    if (m_CO_Flags.is(flMotion))
    {
    	R_ASSERT		(0);

    	VERIFY			(m_Motion);
		F.open_chunk	(CUSTOMOBJECT_CHUNK_MOTION);
		m_Motion->Save	(F);
		F.close_chunk	();

        ini.w_float		(sect_name, "motion_params_t", m_MotionParams->t_current);
    }
*/
}

void CCustomObject::SaveStream(IWriter& F)
{
	F.open_chunk	(CUSTOMOBJECT_CHUNK_FLAGS);
	F.w_u32			(m_CO_Flags.get());
	F.close_chunk	();

	F.open_chunk	(CUSTOMOBJECT_CHUNK_NAME);
	F.w_stringZ		(FName);
	F.close_chunk	();

	// Binary undo snapshots do not store the full runtime flags.
	if (Locked())
	{
		F.open_chunk(CUSTOMOBJECT_CHUNK_LOCK);
		F.w_u16(1);
		F.close_chunk();
	}

	F.open_chunk	(CUSTOMOBJECT_CHUNK_TRANSFORM);
    F.w_fvector3 	(FPosition);
    F.w_fvector3 	(FRotation);
    F.w_fvector3 	(FScale);
	F.close_chunk	();

    // object motion
    if (m_CO_Flags.is(flMotion))
    {
    	VERIFY			(m_Motion);
		F.open_chunk	(CUSTOMOBJECT_CHUNK_MOTION);
		m_Motion->Save	(F);
		F.close_chunk	();

        F.open_chunk	(CUSTOMOBJECT_CHUNK_MOTION_PARAM);
        F.w_float		(m_MotionParams->t_current);
        F.close_chunk	();
    }
}

void CCustomObject::OnFrame()
{
    if (m_Motion) 			AnimationOnFrame();
	if (m_RT_Flags.is(flRT_UpdateTransform)) OnUpdateTransform();
    if(m_CO_Flags.test(flObjectInGroup) && m_pOwnerObject==NULL)
		m_CO_Flags.set(flObjectInGroup, false);
}

void CCustomObject::Render(int priority, bool strictB2F)
{
	if ((1==priority)&&(false==strictB2F)){
        if (EPrefs->object_flags.is(epoDrawPivot)&&Selected()){
            DU_impl.DrawObjectAxis(FTransformRP,0.1f,Selected());
        }
        if (m_Motion&&Visible()&&Selected())
            AnimationDrawPath();
    }
}

bool CCustomObject::RaySelect(int flag, const Fvector& start, const Fvector& dir, bool bRayTest){
	float dist = UI->ZFar();
	if ((bRayTest&&RayPick(dist,start,dir))||!bRayTest){
		Select(flag);
        return true;
    }
    return false;
};

bool CCustomObject::FrustumSelect(int flag, const CFrustum& frustum){
	if (FrustumPick(frustum)){
    	Select(flag);
        return true;
    }
	return false;
};

bool CCustomObject::GetSummaryInfo(SSceneSummary* inf)
{
	Fbox bb; 
    if (GetBox(bb))
    {
        inf->bbox.modify(bb.min);
        inf->bbox.modify(bb.max);
    }
    return true;
}

void CCustomObject::OnSynchronize()
{
	OnFrame		();
}

