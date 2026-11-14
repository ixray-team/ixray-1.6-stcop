#pragma once
#include "Engine/communicate.h"
#include "../xrCore/memory/doug_lea_allocator.h"
#include "../../../xrECore/Editor/UndoJournal.h"

extern doug_lea_area_allocator g_render_lua_allocator_area;

template <class T>
class doug_lea_alloc
{
public:
	typedef	size_t		size_type;
	typedef ptrdiff_t	difference_type;
	typedef T* pointer;
	typedef const T* const_pointer;
	typedef T& reference;
	typedef const T& const_reference;
	typedef T			value_type;

public:
	template<class _Other>
	struct rebind { typedef doug_lea_alloc<_Other> other; };
public:
	pointer					address(reference _Val) const { return (&_Val); }
	const_pointer			address(const_reference _Val) const { return (&_Val); }
	doug_lea_alloc() = default;
	doug_lea_alloc(const doug_lea_alloc<T>&) {	}
	template<class _Other>							doug_lea_alloc(const doug_lea_alloc<_Other>&) {	}
	template<class _Other>	doug_lea_alloc<T>& operator=		(const doug_lea_alloc<_Other>&) { return (*this); }
	pointer					allocate(size_type n, const void* p = 0) const { return (T*)g_render_lua_allocator_area.malloc_impl(sizeof(T) * (u32)n); }
	void					deallocate(pointer p, size_type n) const { g_render_lua_allocator_area.free_impl((void*&)p); }
	void					deallocate(void* p, size_type n) const { g_render_lua_allocator_area.free_impl(p); }
	char* __charalloc(size_type n) { return (char*)allocate(n); }
	void					construct(pointer p, const T& _Val) { new(p)T(_Val); }

	void					destroy(pointer p) { p->~T(); }
	size_type				max_size() const { size_type _Count = (size_type)(-1) / sizeof(T);	return (0 < _Count ? _Count : 1); }
};

template<class _Ty, class _Other>	inline	bool operator==(const doug_lea_alloc<_Ty>&, const doug_lea_alloc<_Other>&) { return (true); }
template<class _Ty, class _Other>	inline	bool operator!=(const doug_lea_alloc<_Ty>&, const doug_lea_alloc<_Other>&) { return (false); }

class PropValue;
struct SPBItem;

class TProperties;

struct st_LevelOptions
{
	shared_str		m_FNLevelPath;
	shared_str		m_LevelPrefix;
	shared_str 		m_BOPText;
	shared_str 		m_map_version;
	
	u8	 			m_LightHemiQuality;
	u8 				m_LightSunQuality;

	b_params		m_BuildParams;

	GameTypeChooser	m_mapUsage;
					st_LevelOptions	();

	void			SetCustomQuality();
	void			SetDraftQuality	();
	void			SetHighQuality	();
	
	void 			Save			(IWriter&);
	void 			SaveLTX			(CInifile&);

	void 			Read			(IReader&);
	void 			ReadLTX			(CInifile&);
	void			Reset			();
};

class EScene :
	public XrEditorSceneInterface,
	public pureFrame
{
	CMemoryWriter 	m_SaveCache;
public:
	st_LevelOptions	m_LevelOp;
protected:
	bool m_Valid;
	bool m_SkipCantFindDialog;
	int m_Locked;
	// version control 
	xrGUID			m_GUID;
	shared_str		m_OwnerName;
	time_t			m_CreateTime;

	// 
	int m_LastAvailObject;

	SceneToolsMap   m_SceneTools;

	CUndoJournal	UndoJournal;
	xrCriticalSection UndoLock;
	u32				ModifyCount = 0;

	TProperties* m_SummaryInfo;

	ObjectList		m_ESO_SnapObjects; // �������� ����� � ������ ����� ��������� � ESceneTools
protected:
	bool 			OnLoadAppendObject(CCustomObject* O);
	bool 			OnLoadSelectionAppendObject(CCustomObject* O);
protected:
	void			RegisterSceneTools(ESceneToolBase* mt);
	void			CreateSceneTools();
	void			DestroySceneTools();

	void 			FindObjectByNameCB(const char* new_name, bool& res) { res = !!FindObjectByName(new_name, (CCustomObject*)0); }

	void  	OnBuildControlClick(ButtonValue* sender, bool& bModif, bool& bSafe);
	void  	OnRTFlagsChange(PropValue* sender);
	void  	OnNameChange(PropValue* sender);
public:
	enum {
		flRT_Unsaved = (1 << 0),
		flRT_Modified = (1 << 1),
		flUpdateSnapList = (1 << 2),
		flIsBuildedCForm = (1 << 3),
		flIsBuildedAIMap = (1 << 4),
		flIsBuildedGameGraph = (1 << 5),
		flIsBuildedSndEnv = (1 << 5),
		flIsStopPlayInEditor = (1 << 6),
	};
	Flags32			m_RTFlags;
public:
	typedef  xr_delegate<bool(CCustomObject*)> TAppendObject;

	bool 			ReadObjectStream(IReader& F, CCustomObject*& O);
	bool 			ReadObjectLTX(CInifile& ini, const char* sect_name, CCustomObject*& O);
	bool 			ReadObjectsStream(IReader& F, u32 chunk_id, TAppendObject on_append, SPBItem* pb);
	bool 			ReadObjectsLTX(CInifile& ini, const char* sect_name_parent, const char* sect_name_prefix, TAppendObject on_append, SPBItem* pb);


	void 			SaveObjectStream(CCustomObject* O, IWriter& F);
	void 			SaveObjectLTX(CCustomObject* O, const char* sect_name, CInifile& ini);
	void 			SaveObjectsStream(ObjectList& lst, u32 chunk_id, IWriter& F);
	void 			SaveObjectsLTX(ObjectList& lst, const char* sect_name_parent, const char* sect_name_prefix, CInifile& ini);

	xr_string		LevelPartPath(const char* map_name);
	xr_string		LevelPartName(const char* map_name, ObjClassID cls);

	bool			LoadLevelPart(ESceneToolBase* M, const char* map_name);
	bool			LoadLevelPartStream(ESceneToolBase* M, const char* map_name);
	bool			LoadLevelPartLTX(ESceneToolBase* M, const char* map_name);

	bool			LoadLevelPart(const char* map_name, ObjClassID cls);
	bool		 	UnloadLevelPart(ESceneToolBase* M);
	bool			UnloadLevelPart(const char* map_name, ObjClassID cls);
public:
	bool			ExportGame(SExportStreams* F);

	bool 			Load(const char* map_name, bool bUndo);
	bool 			LoadLTX(const char* map_name, bool bUndo);

	void 			SaveLTX(const char* map_name, bool bUndo, bool bForceSaveAll);

	bool 			LoadSelection(const char* fname);
	void 			SaveSelection(ObjClassID classfilter, const char* fname);

	void			SaveToolLTX(ObjClassID clsid, const char* fn);
	void			SaveToolLTX(ESceneToolBase* tool, const char* fn);
	// Level header: options, guid, camera and snap list
	void			SaveMainLTX(CInifile& ini);
	// One tool into its part file; reads only the tool, so the level backup runs it on a worker thread
	void			SaveToolPart(ESceneToolBase* tool, const char* part_name, CMemoryWriter& save_cache);
	static bool		IsSavedTool(ObjClassID clsid, ESceneToolBase* tool);
	static xr_string	ToolPartName(ESceneToolBase* tool, const xr_string& part_prefix);
	bool			LoadToolLTX(ObjClassID clsid, const char* fn);

	void 			Unload(bool bEditableToolsOnly);
	void 			Clear(bool bEditableToolsOnly);
	void			Reset();
	void 			LoadCompilerError(const char* fn);
	void			SaveCompilerError(const char* fn);
	void			HighlightTexture(const char* t_name, bool allow_ratio, u32 t_width, u32 t_height, bool leave_previous);

	int				MultiRenameObjects();

	bool			isSkipCantFindDialog() { return m_SkipCantFindDialog; }
	void			setSkipCantFindDialog(bool b) { m_SkipCantFindDialog = b; }
	IC bool 		valid() { return m_Valid; }

	IC bool 		locked() { return m_Locked != 0; }
	IC void 		lock() { m_Locked++; }
	IC void 		unlock() { m_Locked--; }
	IC void 		waitlock() { while (locked()) Sleep(0); }

	IC ESceneToolBase* GetTool(ObjClassID cat) { return m_SceneTools[cat]; }
	IC u32					ToolCount() { return m_SceneTools.size(); }

	IC ESceneCustomOTool* GetOTool(ObjClassID cat) { return smart_cast<ESceneCustomOTool*>(GetTool(cat)); }

	IC SceneToolsMapPairIt 	FirstTool() { return m_SceneTools.begin(); }
	IC SceneToolsMapPairIt 	LastTool() { return m_SceneTools.end(); }

	IC ObjectList& ListObj(ObjClassID cat) { VERIFY(GetOTool(cat)); return GetOTool(cat)->GetObjects(); }
	IC ObjectIt 	FirstObj(ObjClassID cat) { VERIFY(GetOTool(cat)); return ListObj(cat).begin(); }
	IC ObjectIt 	LastObj(ObjClassID cat) { VERIFY(GetOTool(cat)); return ListObj(cat).end(); }
	IC int 			ObjCount(ObjClassID cat) { return ListObj(cat).size(); }
	int 			ObjCount();

	void 			Render(const Fmatrix& camera);
	// Objects seen by the view being rendered (world partition, frustum, occlusion); valid within Render
	const xr_vector<CCustomObject*>& GetVisibleObjects() const;
	// Geometry of the scene objects only (shadow-map passes of the renderer)
	void 			RenderShadowCasters();
	// Hash of the shadow casters touching the sphere (see IEditorRenderHost::GetShadowCasterSignature)
	u64 			GetShadowCasterSignature(const Fvector& Center, float Radius);
	// Static objects of the scene passes, for the frame-wide prepared submit list
	void 			PrepareSubmit();
	void 			OnFrame(float dT);

	virtual void 	AppendObject(CCustomObject* object, bool bExecUnd = true);
	virtual bool 	RemoveObject(CCustomObject* object, bool bExecUndo, bool bDeleting);
	void			BeforeObjectChange(CCustomObject* object);
	bool 			ContainsObject(CCustomObject* object, ObjClassID classfilter);

	// Snap List Part
	bool 			FindObjectInSnapList(CCustomObject* O);
	bool 			AddToSnapList(CCustomObject* O, bool bUpdateScene = true);
	bool			DelFromSnapList(CCustomObject* O, bool bUpdateScene = true);
	int 			AddSelToSnapList();
	int 			DelSelFromSnapList();
	int 			SetSnapList();
	void 			RenderSnapList();
	void 			ClearSnapList(bool bCurrentOnly);
	void 			SelectSnapList();
	void 			UpdateSnapList();
	void			UpdateSnapListReal();
	virtual ObjectList* GetSnapList(bool bIgnoreUse);

	virtual CCustomObject* RayPickObject(float dist, const Fvector& start, const Fvector& dir, ObjClassID classfilter, SRayPickInfo* pinf, ObjectList* from_list);
	int 			BoxPickObjects(const Fbox& box, SBoxPickInfoVec& pinf, ObjectList* from_list);
	int				RayQuery(SPickQuery& RQ, const Fvector& start, const Fvector& dir, float dist, u32 flags, ObjectList* snap_list);
	int 			BoxQuery(SPickQuery& RQ, const Fbox& bb, u32 flags, ObjectList* snap_list);
	int				RayQuery(SPickQuery& RQ, const Fvector& start, const Fvector& dir, float dist, u32 flags, CDB::MODEL* model);
	int 			BoxQuery(SPickQuery& RQ, const Fbox& bb, u32 flags, CDB::MODEL* model);

	int 			RaySelect(int flag, ObjClassID classfilter = OBJCLASS_DUMMY); // flag=0,1,-1 (-1 invert)
	int 			FrustumSelect(int flag, ObjClassID classfilter = OBJCLASS_DUMMY);
	void			SelectObjects(bool flag, ObjClassID classfilter = OBJCLASS_DUMMY);
	void 			ShowObjects(bool flag, ObjClassID classfilter = OBJCLASS_DUMMY, bool bAllowSelectionFlag = false, bool bSelFlag = true);
	int 			LockObjects(bool flag, ObjClassID classfilter=OBJCLASS_DUMMY, bool bAllowSelectionFlag=false, bool bSelFlag=true);
	void			InvertSelection(ObjClassID classfilter);
	int 			SelectionCount(bool testflag, ObjClassID classfilter);
	void			RemoveSelection(ObjClassID classfilter);
	void 			CutSelection(ObjClassID classfilter);
	void			CopySelection(ObjClassID classfilter);
	void			PasteSelection();
	void			DuplicateSelection(ObjClassID classfilter);

	void 			SelectLightsForObject(CCustomObject* obj);

	void 			ZoomExtents(ObjClassID cls, bool bSelectedOnly);

	int 			FrustumPick(const CFrustum& frustum, ObjClassID classfilter, ObjectList& ol);
	int 			SpherePick(const Fvector& center, float radius, ObjClassID classfilter, ObjectList& ol);

	virtual void			GenObjectName(ObjClassID cls_id, char* buffer, const char* prefix = NULL);
	virtual CCustomObject* FindObjectByName(const char* name, ObjClassID classfilter);
	virtual CCustomObject* FindObjectByName(const char* name, CCustomObject* pass_object);
	bool 			FindDuplicateName();

	void 			UndoClear();
	void 			UndoSave();
	bool 			Undo();
	bool 			Redo();
	void			CaptureUndoState(CUndoJournal::State& Parts);
	void			RestoreUndoState(const CUndoJournal::State& Parts);

	bool 			GetBox(Fbox& box, ObjClassID classfilter);
	bool 			GetBox(Fbox& box, ObjectList& lst);

public:
	int  			GetQueryObjects(ObjectList& objset, ObjClassID classfilter, int iSel = 1, int iVis = 1, int iLock = 0);
	const Fvector&	GetCameraPosition() const;

	bool GetPlayInEditorRayPickCall();
	virtual void SetPlayInEditorRayPickCall(bool Value) override;

	void 			OnCreate();
	void 			OnDestroy();
	void 			Modified();
	// Grows with every Modified call
	u32				GetModifyCount() const { return ModifyCount; }
	bool 			IfModified();
	bool 			IsUnsaved();
	bool 			IsModified();

	size_t 			GetUndoCount() const { return UndoJournal.UndoCount(); }
	size_t 			GetRedoCount() const { return UndoJournal.RedoCount(); }

	bool 			Validate(bool bNeedOkMsg, bool bTestPortal, bool bTestHOM, bool bTestGlow, bool bTestShaderCompatible, bool bFullTest);
	void 			OnObjectsUpdate();

	EScene();
	virtual 		~EScene();

	virtual	void	OnDeviceCreate();
	virtual	void	OnDeviceDestroy();

	void 			OnShowHint(AStringVec& dest);

	void			SynchronizeObjects();

	void			ClearSummaryInfo();
	void			CollectSummaryInfo();
	void			ExportObj(bool b_selected_only);
	void			ShowSummaryInfo();
	void			ExportSummaryInfo(const char* f_name);
	
	void			LoadXrAICompilerError(const char* fn);
	xr_string		LevelPath();
	shared_str 		LevelPrefix() { return m_LevelOp.m_LevelPrefix; }

	void 			FillProp(const char* pref, PropItemVec& items, ObjClassID cls_id);
	void 			FillPropObjects(const char* pref, PropItemVec& items, ObjClassID cls_id);
	const char* Play();
	bool IsPlayInEditor();
	virtual void Stop();

	virtual	void LoadCForm(CObjectSpace* Space, CDB::build_callback cb);
	virtual IReader* LoadSpawn();
	virtual IGameGraph* GetGameGraph();
	virtual ILevelGraph* GetLevelGraph();

	const char* BuildSpawn();
	bool BuildAIMap();
	bool BuildGameGraph();
	bool BuildCForm();
	bool BuildForPCPlay();

	virtual bool RayPick(const Fvector& start, const Fvector& dir, float& dist, Fvector* pt = 0, Fvector* n = 0);
protected:
	typedef std::pair<xr_string, xr_string>  TSubstPair;
	typedef xr_vector<TSubstPair>           TSubstPairs;
	typedef TSubstPairs::iterator           TSubstPairs_it;
	typedef TSubstPairs::const_iterator     TSubstPairs_cit;
	TSubstPairs                             m_subst_pairs;


public:
	void            RegisterSubstObjectName(const xr_string& from, const xr_string& to);
	bool            GetSubstObjectName(const xr_string& from, xr_string& to) const;

private:
	virtual void OnFrame() override;

public:
	xr_string full_name;

	bool IsValidateAtMake = true;
	bool IsValidateDublicateNames = true;
	bool IsValidateLODs = true;

	bool IsAIMapDefaultLegacy = false;
	// Index in SpawnWrite::Targets used to write level.spawn.
	u32 SpawnTarget = 0;
private:
	bool IsAppliedPos = false;
	bool IsPIERayPick = false;
	CLevelGraphEditor m_level_graph;
	CGameGraphEditor m_game_graph;
	CMemoryWriter	m_spawn_data;

	CGameGraphBuilder m_graph_builder;
	CFormBuilder m_cform_builder;

	Fvector ActorNewPos = {};
	Fvector ActorNewDir = {};
	xrCriticalSection PickUpLock;
};


extern EScene* Scene;
