#include "stdafx.h"
#include "Terrain.h"

static constexpr u32 TerrainHeightChunk = 0x1000;

CTerrain::CTerrain(LPVOID data, const char* name):
	inherited(data,name), TerrainObject(new CEditableObject(name ? name : "terrain"))
{
	Construct(data);
	FScale.set(1, 1, 1);
	m_RT_Flags.set(flRT_Visible, true);
}

void CTerrain::Construct(LPVOID data)
{
	FClassID = OBJCLASS_TERRAIN;
}

CTerrain::~CTerrain()
{
	xr_delete(TerrainObject);
}

void CTerrain::OnUpdateTransform()
{
	inherited::OnUpdateTransform();

	// update bounding volume
	if (TerrainObject) 
	{
		m_TBBox.set(TerrainObject->GetBox());
		m_TBBox.xform(_Transform());
	}
}

bool CTerrain::LoadHeightMap(IReader& Reader)
{
	if (!HMap.LoadSteam(&Reader))
	{
		return false;
	}

	XRay::Editor::HeightmapUtils::GenerateMeshByHeightmap(HMap, TerrainObject, ScaleY);
	HMap.MarkDirty();
	UpdateTransform();
	return true;
}

bool CTerrain::LoadStream(IReader& F)
{
	const auto Size = F.find_chunk(TerrainHeightChunk);
	if (Size <= sizeof(s32))
	{
		return false;
	}

	ScaleY = F.r_s32();
	IReader Raw(F.pointer(), Size - sizeof(s32));
	return inherited::LoadStream(F) && LoadHeightMap(Raw);
}

void CTerrain::SaveStream(IWriter& F)
{
	inherited::SaveStream(F);
	F.open_chunk(TerrainHeightChunk);
	F.w_s32(ScaleY);
	HMap.SaveSteam(&F);
	F.close_chunk();
}

void CTerrain::OnFrame()
{
	CCustomObject::OnFrame();

	auto fequal = [](float a, float b, float eps = EPS)
	{
		return fabs(a - b) < eps;
	};

	if (!fequal(HMap.Pos.x, FPosition.x) || !fequal(HMap.Pos.y, FPosition.y) || !fequal(HMap.Pos.z, FPosition.z))
	{
		HMap.Pos = FPosition;
		HMap.MarkDirty();
	}

	if (!fequal(HMap.Size.x, FScale.x) || !fequal(HMap.Size.y, FScale.y) || !fequal(HMap.Size.z, FScale.z))
	{
		HMap.Size = FScale;
		HMap.MarkDirty();
	}
}

bool CTerrain::RayPick(float& dist, const Fvector& S, const Fvector& D, SRayPickInfo* pinf)
{
	if (!IsLoaded && !pinf->IsForcePickup)
		return false;

	if (LTools->GetTarget() == OBJCLASS_TERRAIN)
	{
		if (HMap.RayPick(dist, S, D, _ITransform(), pinf))
		{
			if (pinf) pinf->s_obj = this;
			return true;
		}
	}
	else
	{
		if (TerrainObject->RayPick(dist, S, D, _ITransform(), pinf))
		{
			if (pinf) pinf->s_obj = this;
			return true;
		}
	}

	return false;
}

void CTerrain::Render(int priority, bool strictB2F)
{
	if (LTools->GetTarget() == OBJCLASS_TERRAIN && !IsPreview)
	{
		if (priority == 1 && !strictB2F)
		{
			HMap.Draw(ScaleY, 1.f);

			if (Selected())
			{
				EDevice->SetShader(EDevice->m_WireShader);
				RCache.set_xform_world(_Transform());
				u32 clr = Locked() ? 0xFFFF0000 : 0xFFFFFFFF;
				DU_impl.DrawSelectionBoxB(TerrainObject->GetBox(), &clr);
			}
		}
	}
	else
	{
		TerrainObject->Render(_Transform(), priority, strictB2F);
	}
}

void CTerrain::Move(Fvector& amount)
{
	inherited::Move(amount);
	HMap.MarkDirty();
	HMap.Pos = FPosition;
}

void CTerrain::Scale(Fvector& amount)
{
	inherited::Scale(amount);
	HMap.MarkDirty();
	HMap.Size = FScale;
}

void CTerrain::FillProp(const char* pref, PropItemVec& items)
{
	inherited::FillProp(pref, items);

	SurfaceVec& s_lst = TerrainObject->m_Surfaces;
	PHelper().CreateBool(items, "Height Map\\Preview", &IsPreview);
	
	S32Value* ScaleEdit = PHelper().CreateS32(items, "Height Map\\Multiply Y", &ScaleY);
	ScaleEdit->OnAfterEditEvent.bind(this, &CTerrain::OnChangeHMData);

	shared_str Pref1 = PrepareKey(pref, "Surfaces").c_str();

	for (SurfaceIt s_it = s_lst.begin(); s_it != s_lst.end(); s_it++)
	{
		shared_str Pref2 = PrepareKey(Pref1.c_str(), (*s_it)->_Name()).c_str();
		{
			PropValue* V;
			V = PHelper().CreateChoose(items, PrepareKey(Pref2.c_str(), "Texture"), &(*s_it)->m_Texture, smTexture);		V->OnChangeEvent.bind(this, &CTerrain::OnChangeShader);
			V = PHelper().CreateChoose(items, PrepareKey(Pref2.c_str(), "Shader"), &(*s_it)->m_ShaderName, smEShader);		V->OnChangeEvent.bind(this, &CTerrain::OnChangeShader);
			V = PHelper().CreateChoose(items, PrepareKey(Pref2.c_str(), "Compile"), &(*s_it)->m_ShaderXRLCName, smCShader); V->OnChangeEvent.bind(this, &CTerrain::OnChangeSurface);
			V = PHelper().CreateChoose(items, PrepareKey(Pref2.c_str(), "Game Mtl"), &(*s_it)->m_GameMtlName, smGameMaterial); V->OnChangeEvent.bind(this, &CTerrain::OnChangeSurface);
		}
	}
}

void CTerrain::OnChangeShader(PropValue* sender)
{
	OnChangeSurface(sender);
	for (CSurface* i : TerrainObject->m_Surfaces) { i->OnDeviceDestroy(); }
}

void CTerrain::OnChangeSurface(PropValue* sender)
{
	//m_Flags.set(flUseSurface, 1);
}

bool CTerrain::OnChangeHMData(PropValue* sender, int& NewValue)
{
	if (NewValue < 0)
		return false;

	HMap.MarkDirty();

	// Очень медленная херня. Нужно просто аплаить дельту на высоту вертексов
	// но пока впадлу, мб потом
	CEditableObject* OldObject = TerrainObject;
	UI->CommandList[TUI::ECommandListID::NextFrame].push_back
	(
		[OldObject]()
		{
			xr_delete(OldObject);
		}
	);

	TerrainObject = new CEditableObject(GetName());
	XRay::Editor::HeightmapUtils::GenerateMeshByHeightmap(HMap, TerrainObject, NewValue);
	UpdateTransform();

	LTools->UpdateProperties(false);

	return true;
}

void CTerrain::BoxQuery(SPickQuery& pinf)
{
	if (!TerrainObject) 
		return;

	TerrainObject->BoxQuery(_Transform(), _ITransform(), pinf);
}

void CTerrain::RayQuery(SPickQuery& pinf)
{
	if (!TerrainObject) 
		return;

	TerrainObject->RayQuery(_Transform(), _ITransform(), pinf);
}

bool CTerrain::GetBox(Fbox& box)
{
	if (!TerrainObject) return false;
	box.set(m_TBBox);
	return true;
}

bool CTerrain::BoxPick(const Fbox& box, SBoxPickInfoVec& pinf)
{
	if (!TerrainObject)
		return false;

	return TerrainObject->BoxPick(this, box, _ITransform(), pinf);
}

bool CTerrain::GetUTBox(Fbox& box)
{
	if (!TerrainObject) return false;
	box.set(TerrainObject->GetBox());

	return true;
}
