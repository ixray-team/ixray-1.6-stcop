#include "stdafx.h"

// ---------------------------------------------------------------------------
// Level append (map merge helper)
//
// Loads the object parts of another .level on top of the open scene without
// clearing it. The open scene keeps its file name, level options, camera,
// GUID, detail objects, AI map and wallmarks. Only object tools are read
// (groups, glows, scene objects, lights, shapes, sound sources, spawns, ways,
// sound envs, static particles, fog volumes, terrain). Sectors and portals are
// skipped: they depend on object names and world positions and must be
// recalculated for the merged scene anyway.
//
// Names that already exist in the scene are renamed (logged as "[Append]").
// Appended objects are tracked by name, so tracking survives undo/redo.
// ---------------------------------------------------------------------------

static xr_string AppendKey(const char* Name)
{
	xr_string Key = Name ? Name : "";
	xr_strlwr(Key);
	return Key;
}

void EScene::OnAppendLevelObject(CCustomObject* O)
{
	VERIFY(m_AppendTarget);

	const char* OldName = O->GetName();
	xr_string Key = AppendKey(OldName);

	if (!Key.empty() && m_AppendUsedNames.find(Key) != m_AppendUsedNames.end())
	{
		if (O->FClassID == OBJCLASS_TERRAIN)
		{
			// terrain objects load their heightmap by name, keep it
			Msg("! [Append] terrain name '%s' already exists, kept as is", OldName);
		}
		else
		{
			xr_string Old = OldName;
			string256 NewName;
			GenObjectName(O->FClassID, NewName, Old.c_str());
			O->SetName(NewName);
			Key = AppendKey(O->GetName());
			Msg("! [Append] renamed '%s' -> '%s'", Old.c_str(), O->GetName());
			m_AppendRenamed++;
		}
	}

	if (!Key.empty())
		m_AppendUsedNames[Key] = 1;

	m_AppendTarget->Objects.push_back(O->GetName());
}

bool EScene::AppendLevel(const char* map_name)
{
	if (!map_name || !map_name[0])
		return false;

	if (locked())
	{
		ELog.DlgMsg(mtError, "Scene sharing violation");
		return false;
	}

	if (!FS.TryLoad(map_name))
	{
		ELog.DlgMsg(mtError, "Append Level: can't find file '%s'", map_name);
		return false;
	}

	// only text (LTX) .level files are supported
	{
		IReader* R = FS.r_open(map_name);
		if (!R)
			return false;
		char ch = 0;
		R->r(&ch, sizeof(ch));
		FS.r_close(R);
		if (ch != '[')
		{
			ELog.DlgMsg(mtError, "Append Level: '%s' is a binary .level.\nOnly text (LTX) .level files can be appended.", map_name);
			return false;
		}
	}

	CInifile ini(map_name);
	if (ini.r_u32("version", "value") != CURRENT_FILE_VERSION)
	{
		ELog.DlgMsg(mtError, "Append Level: unsupported file version in '%s'.", map_name);
		return false;
	}

	// box of the scene as it is now (scene objects + terrain), used for placement
	SAppendedLevel Entry;
	Entry.Name = EFS.ExtractFileName(map_name);
	{
		ObjectList Existing;
		ESceneCustomOTool* SO = GetOTool(OBJCLASS_SCENEOBJECT);
		if (SO)
			Existing.insert(Existing.end(), SO->GetObjects().begin(), SO->GetObjects().end());
		ESceneCustomOTool* TR = GetOTool(OBJCLASS_TERRAIN);
		if (TR)
			Existing.insert(Existing.end(), TR->GetObjects().begin(), TR->GetObjects().end());
		Entry.HasAnchor = !Existing.empty() && GetBox(Entry.AnchorBox, Existing);
	}

	// names already in use
	m_AppendUsedNames.clear();
	for (const auto& [Key, Tool] : m_SceneTools)
	{
		ESceneCustomOTool* OTool = smart_cast<ESceneCustomOTool*>(Tool);
		if (!OTool)
			continue;
		for (CCustomObject* Obj : OTool->GetObjects())
			m_AppendUsedNames[AppendKey(Obj->GetName())] = 1;
	}

	m_AppendedLevels.push_back(Entry);
	m_AppendTarget = &m_AppendedLevels.back();
	m_AppendRenamed = 0;

	// parts of the appended level carry its GUID; use it while loading so
	// the part GUID check doesn't warn for every part
	xrGUID SavedGUID = m_GUID;
	m_GUID.LoadLTX(ini, "guid", "guid");

	ELog.Msg(mtInformation, "EScene: appending '%s'", map_name);
	CTimer T;
	T.Start();

	for (const auto& [ClassID, Tool] : m_SceneTools)
	{
		if (!Tool || ClassID == OBJCLASS_DUMMY || !Tool->IsEnabled())
			continue;

		if (ClassID == OBJCLASS_SECTOR || ClassID == OBJCLASS_PORTAL)
		{
			Msg("* [Append] skipped %s (recalculate sectors/portals for the merged scene)", Tool->ClassDesc());
			continue;
		}

		if (!smart_cast<ESceneCustomOTool*>(Tool))
		{
			Msg("* [Append] skipped %s (scene-wide data, kept from the open level)", Tool->ClassDesc());
			continue;
		}

		xr_string PartName = LevelPartName(map_name, ClassID);
		LoadLevelPartLTX(Tool, PartName.c_str());
	}

	m_GUID = SavedGUID;
	m_AppendTarget = nullptr;
	m_AppendUsedNames.clear();

	SAppendedLevel& Added = m_AppendedLevels.back();
	Msg("EScene: appended '%s': %d objects, %d renamed, %3.2f sec",
		Added.Name.c_str(), (int)Added.Objects.size(), (int)m_AppendRenamed, T.GetElapsed_sec());

	if (Added.Objects.empty())
	{
		m_AppendedLevels.pop_back();
		ELog.DlgMsg(mtError, "Append Level: nothing was loaded from '%s'.", map_name);
		return false;
	}

	SynchronizeObjects();
	UI->UpdateScene(true);

	SelectObjects(false);
	SelectAppendedLevel((u32)m_AppendedLevels.size() - 1, true);

	m_RTFlags.set(flRT_Unsaved | flRT_Modified, true);
	UndoSave();
	return true;
}

void EScene::CollectAppendedObjects(u32 idx, ObjectList& out)
{
	out.clear();
	if (idx >= m_AppendedLevels.size())
		return;

	xr_map<xr_string, CCustomObject*> ByName;
	for (const auto& [Key, Tool] : m_SceneTools)
	{
		ESceneCustomOTool* OTool = smart_cast<ESceneCustomOTool*>(Tool);
		if (!OTool)
			continue;
		for (CCustomObject* Obj : OTool->GetObjects())
			ByName[AppendKey(Obj->GetName())] = Obj;
	}

	for (const shared_str& Name : m_AppendedLevels[idx].Objects)
	{
		auto It = ByName.find(AppendKey(Name.c_str()));
		if (It != ByName.end())
			out.push_back(It->second);
	}
}

bool EScene::GetAppendedBox(u32 idx, Fbox& box)
{
	ObjectList Lst;
	CollectAppendedObjects(idx, Lst);

	ObjectList Geometry;
	for (CCustomObject* Obj : Lst)
		if (Obj->FClassID == OBJCLASS_SCENEOBJECT || Obj->FClassID == OBJCLASS_TERRAIN)
			Geometry.push_back(Obj);

	if (Geometry.empty())
		return !Lst.empty() && GetBox(box, Lst);
	return GetBox(box, Geometry);
}

void EScene::OffsetAppendedLevel(u32 idx, const Fvector& offset)
{
	ObjectList Lst;
	CollectAppendedObjects(idx, Lst);
	if (Lst.empty())
		return;

	for (CCustomObject* Obj : Lst)
	{
		// objects inside a group move with the group
		if (Obj->GetOwner())
			continue;

		if (Obj->FClassID == OBJCLASS_WAY)
		{
			CWayObject* Way = smart_cast<CWayObject*>(Obj);
			if (Way)
			{
				Way->OffsetAllPoints(offset);
				Way->UpdateTransform(true);
			}
			continue;
		}

		Fvector P = Obj->GetPosition();
		P.add(offset);
		Obj->NumSetPosition(P);
		Obj->UpdateTransform(true);
	}

	m_RTFlags.set(flIsBuildedCForm, false);
	m_RTFlags.set(flRT_Unsaved | flRT_Modified, true);
	UI->UpdateScene(true);
	UndoSave();
}

void EScene::PlaceAppendedLevel(u32 idx, int side, float gap)
{
	if (idx >= m_AppendedLevels.size())
		return;

	const SAppendedLevel& L = m_AppendedLevels[idx];
	if (!L.HasAnchor)
	{
		ELog.DlgMsg(mtError, "Place: the scene had no geometry when '%s' was appended.", L.Name.c_str());
		return;
	}

	Fbox Box;
	if (!GetAppendedBox(idx, Box))
	{
		ELog.DlgMsg(mtError, "Place: no geometry found for '%s'.", L.Name.c_str());
		return;
	}

	const Fbox& A = L.AnchorBox;
	Fvector Offset = { 0.f, 0.f, 0.f };

	float AcX = (A.min.x + A.max.x) * 0.5f, BcX = (Box.min.x + Box.max.x) * 0.5f;
	float AcZ = (A.min.z + A.max.z) * 0.5f, BcZ = (Box.min.z + Box.max.z) * 0.5f;

	switch (side)
	{
	case 0: // +Z
		Offset.z = (A.max.z + gap) - Box.min.z;
		Offset.x = AcX - BcX;
		break;
	case 1: // -Z
		Offset.z = (A.min.z - gap) - Box.max.z;
		Offset.x = AcX - BcX;
		break;
	case 2: // +X
		Offset.x = (A.max.x + gap) - Box.min.x;
		Offset.z = AcZ - BcZ;
		break;
	case 3: // -X
		Offset.x = (A.min.x - gap) - Box.max.x;
		Offset.z = AcZ - BcZ;
		break;
	default:
		return;
	}

	Msg("* [Append] place '%s': offset %.2f %.2f %.2f", L.Name.c_str(), Offset.x, Offset.y, Offset.z);
	OffsetAppendedLevel(idx, Offset);
}

void EScene::SelectAppendedLevel(u32 idx, bool flag)
{
	ObjectList Lst;
	CollectAppendedObjects(idx, Lst);
	for (CCustomObject* Obj : Lst)
		if (Obj->Visible())
			Obj->Select(flag);
	UI->RedrawScene();
}

void EScene::LockAppendedLevel(u32 idx, bool flag)
{
	ObjectList Lst;
	CollectAppendedObjects(idx, Lst);
	for (CCustomObject* Obj : Lst)
		Obj->Lock(flag);
	m_RTFlags.set(flRT_Unsaved | flRT_Modified, true);
	UI->RedrawScene();
}

void EScene::ShowAppendedLevel(u32 idx, bool flag)
{
	ObjectList Lst;
	CollectAppendedObjects(idx, Lst);
	for (CCustomObject* Obj : Lst)
		Obj->Show(flag);
	UI->UpdateScene(true);
}
