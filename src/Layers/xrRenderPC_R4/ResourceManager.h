// TextureManager.h: interface for the CTextureManager class.
//
//////////////////////////////////////////////////////////////////////

#ifndef ResourceManagerH
#define ResourceManagerH
#pragma once
#include "RenderAPI.h"

#include "Shader.h"
#include "ResourceLifetime.h"
#include	"tss_def.h"
#include	"TextureDescrManager.h"
#include "dx11XMLBlendCompiler.h"

// refs
class dx10ConstantBuffer;
class CSVGStorage;

// defs
class RENDER_API CResourceManager
{
private:
	struct str_pred {
		IC bool operator()(const char* x, const char* y) const
		{	return xr_strcmp(x,y)<0;	}
	};
	struct texture_detail	{
		const char*			T;
		RHIShaderConstant::Setup*	cs;
	};
public:
	using map_Blender = xr_map<const char*, IBlender*, str_pred>;
	using map_BlenderIt = map_Blender::iterator;

	using map_Texture = xr_map<const char*, CTexture*, str_pred>;
	using map_TextureIt = map_Texture::iterator;

	using map_Matrix = xr_map<const char*, CMatrix*, str_pred>;
	using map_MatrixIt = map_Matrix::iterator;

	using map_Constant = xr_map<const char*, CConstant*, str_pred>;
	using map_ConstantIt = map_Constant::iterator;

	using map_RT = xr_map<const char*, CRT*, str_pred>;
	using map_RTIt = map_RT::iterator;

	using map_VS = xr_map<const char*, SVS*, str_pred>;
	using map_VSIt = map_VS::iterator;

	using map_GS = xr_map<const char*, SGS*, str_pred>;
	using map_GSIt = map_GS::iterator;

	using map_HS = xr_map<const char*, SHS*, str_pred>;
	using map_HSIt = map_HS::iterator;

	using map_DS = xr_map<const char*, SDS*, str_pred>;
	using map_DSIt = map_DS::iterator;

	using map_CS = xr_map<const char*, SCS*, str_pred>;
	using map_CSIt = map_CS::iterator;

	using map_RTC = xr_map<const char*, CRTC*, str_pred>;
	using map_RTCIt = map_RTC::iterator;

	using map_PS = xr_map<const char*, SPS*, str_pred>;
	using map_PSIt = map_PS::iterator;

	using map_TD = xr_map<const char*, texture_detail, str_pred>;
	using map_TDIt = map_TD::iterator;

private:
	// data
	map_Blender											m_blenders;
	map_Texture											m_textures;
	map_Matrix											m_matrices;
	map_Constant										m_constants;
	map_RT												m_rtargets;

	xr_vector<CRT*>										m_rt_sorter;

	map_VS												m_vs;
	map_PS												m_ps;

	map_RTC												m_rtargets_c;
	map_GS												m_gs;
	map_TD												m_td;

	xr_vector<SState*>									v_states;
	xr_vector<SDeclaration*>							v_declarations;
	xr_vector<SGeometry*>								v_geoms;
	xr_vector<R_constant_table*>						v_constant_tables;

	xr_vector<dx10ConstantBuffer*>						v_constant_buffer;
	xr_vector<SInputSignature*>							v_input_signature;

	// lists
	xr_vector<STextureList*>							lst_textures;
	xr_vector<SMatrixList*>								lst_matrices;
	xr_vector<SConstantList*>							lst_constants;

	// main shader-array
	xr_vector<SPass*>									v_passes;
	xr_vector<ShaderElement*>							v_elements;
	xr_vector<Shader*>									v_shaders;
	
	xr_vector<ref_texture>								m_necessary;
	xr_vector<ref_texture>								PinnedTextures;
	ref_texture TexturePlaceholder;
	void CreateTexturePlaceholder();

	// misc
	xrCriticalSection creationGuard;
	void LoadTexture(CTexture* Texture);
	void WarnLuaBlends();

public:
	CTextureDescrMngr									m_textures_description;
	xr_vector<std::pair<shared_str,RHIShaderConstant::Setup*> >	v_constant_setup;
	std::atomic<bool>									bDeferredLoad;
	// Miscelaneous
	void							_ParseList			(sh_list& dest, const char* names);
	IBlender*						_GetBlender			(const char* Name);
	IBlender* 						_FindBlender		(const char* Name);
	void							_GetMemoryUsage		(u32& m_base, u32& c_base, u32& m_lmaps, u32& c_lmaps);
	void							_GetVideoMemoryUsage(u64& RenderTargets, u64& ShadowMaps, u64& Textures);
	void							_DumpMemoryUsage	();
//.	bool							_GetDetailTexture	(const char* Name, const char*& T, RHIShaderConstant::Setup* &M);

	map_Blender&					_GetBlenders		()		{	return m_blenders;	}

	// Editor cooperation
	void							ED_UpdateBlender	(const char* Name, IBlender*		data);
	// Applies an edited shader library (shaders.xr layout) without a device reset,
	// so the render models stay alive
	void							ED_ReloadLibrary	(IReader* F);
	void							ED_UpdateTextures	(xr_vector<xr_string>* names);

	// Low level resource creation
	ref_texture						_CreateTexture		(const char* Name);
	CTexture*						_CreateTextureFromMemory(const char* Name, const void* Data, u32 RowPitch, const RHITextureDesc& Desc);
	// For code that keeps only the surface: the texture stays until the manager is destroyed
	CTexture*						_GetPinnedTexture	(const char* Name);
	CTexture* GetTexturePlaceholder() const { return TexturePlaceholder._get(); }
	void							_DeleteTexture		(const CTexture* T);

	CMatrix*						_CreateMatrix		(const char* Name);
	void							_DeleteMatrix		(const CMatrix*  M);
	ref_shader _CreateShader(Shader* InShader);
	CConstant*						_CreateConstant		(const char* Name);
	void							_DeleteConstant		(const CConstant* C);

	ref_ctable _CreateConstantTable(R_constant_table& C);
	void							_DeleteConstantTable(const R_constant_table* C);

	ref_cbuffer _CreateConstantBuffer(ID3DShaderReflectionConstantBuffer* pTable);
	void							_DeleteConstantBuffer(const dx10ConstantBuffer* pBuffer);

	ref_input_sign _CreateInputSignature(ID3DBlob* pBlob);
	void							_DeleteInputSignature(const SInputSignature* pSignature);

	CRT*							_CreateRT			(const char* Name, u32 w, u32 h, ERHI_FORMAT f, u32 SampleCount = 1, CRT::CRTCreationFlags CreationFlags = (CRT::CRTCreationFlags)0);
	CRTC*							_CreateRTC			(const char* Name, u32 size, ERHI_FORMAT f, CRT::CRTCreationFlags CreationFlags = (CRT::CRTCreationFlags)0);
	void							_DeleteRT			(const CRT*	RT	);

	ref_gs							_CreateGS			(const char* Name);
	void							_DeleteGS			(const SGS*	GS);
	void							_DeleteRTC			(const CRTC* RT);

	ref_hs							_CreateHS			(const char* Name);
	void							_DeleteHS			(const SHS*	HS	);

	ref_ds							_CreateDS			(const char* Name);
	void							_DeleteDS			(const SDS*	DS	);

	ref_cs							_CreateCS			(const char* Name);
	void							_DeleteCS			(const SCS*	CS	);

	ref_ps							_CreatePS			(const char* Name);
	void							_DeletePS			(const SPS*	PS	);

	ref_vs							_CreateVS			(const char* Name);
	void							_DeleteVS			(const SVS*	VS	);

	ref_pass _CreatePass(const SPass& proto);
	void							_DeletePass			(const SPass* P	);

	// Shader compiling / optimizing
	ref_state _CreateState(SimulatorStates& Code);
	void							_DeleteState		(const SState* SB);

	ref_declaration _CreateDecl(D3DVERTEXELEMENT9* dcl);
	ref_declaration _CreateDecl(const RHIInputElementDesc* dcl, size_t declSize);
	void							_DeleteDecl			(const SDeclaration* dcl);

	ref_texture_list _CreateTextureList(STextureList& L);
	void							_DeleteTextureList	(const STextureList* L);

	ref_matrix_list _CreateMatrixList(SMatrixList& L);
	void							_DeleteMatrixList	(const SMatrixList* L);

	ref_constant_list _CreateConstantList(SConstantList& L);
	void							_DeleteConstantList	(const SConstantList* L);

	ref_selement _CreateElement(ShaderElement& L);
	void							_DeleteElement		(const ShaderElement* L);

	ref_shader _cpp_Create(const char* s_shader, const char* s_textures = nullptr, const char* s_constants = nullptr, const char* s_matrices = nullptr);
	ref_shader _cpp_Create(IBlender* B, const char* s_shader = nullptr, const char* s_textures = nullptr, const char* s_constants = nullptr, const char* s_matrices = nullptr);
	ref_shader _Compile(const char* s_shader, const char* s_textures, const char* s_constants, const char* s_matrices);

	xr_vector<SGeometry*>&			_GetGeoms			()		{	return v_geoms;	}

	CResourceManager						()	: bDeferredLoad(true){	}
	~CResourceManager						()	;

	void			OnDeviceCreate			(IReader* F);
	void			OnDeviceCreate			(const char* name);
	void			OnDeviceDestroy			(bool   bKeepTextures);

	void			reset_begin				();
	void			reset_end				();

	// Creation/Destroying
	bool HasShader(const char* Name);
	ref_shader Create(const char* s_shader = nullptr, const char* s_textures = nullptr, const char* s_constants = nullptr, const char* s_matrices = nullptr);
	ref_shader Create(IBlender* B, const char* s_shader = nullptr, const char* s_textures = nullptr, const char* s_constants = nullptr, const char* s_matrices = nullptr);
	void			Delete					(const Shader*		S	);
	void			RecompileShaders		();
	void			RegisterConstantSetup	(const char* name,		RHIShaderConstant::Setup* s)	{	v_constant_setup.push_back(std::make_pair(shared_str(name),s));	}

	SGeometry*		CreateGeom				(RHIInputElementDesc* decl, size_t DeclSize, IRHIBuffer* vb, IRHIBuffer* ib, u32 vbOffset = 0, u32 ibOffset = 0);
	SGeometry*		CreateGeom				(D3DVERTEXELEMENT9* decl, IRHIBuffer* vb, IRHIBuffer* ib);
	SGeometry*		CreateGeom				(u32 FVF				, IRHIBuffer* vb, IRHIBuffer* ib);
	void			DeleteGeom				(const SGeometry* VS		);
	void			DeferredLoad			(bool E)					{ bDeferredLoad=E;	}

	void			SetForceBlenderShader	(const char* name)			{ m_ForceBlenderShader = name; }
	bool			IsForceBlenderShader	(const char* name) const	{ return name && m_ForceBlenderShader.size() && 0 == xr_strcmp(m_ForceBlenderShader.c_str(), name); }
private:
	shared_str		m_ForceBlenderShader;
public:
	void			DeferredUpload			();
	void WaitForTextureLoading();
	void ReloadTextureDescriptions();
	// Unloads and loads every texture, whatever the deferred load flag says
	void ReloadTextures();
	void			DeferredUnload			();
	void			Evict					();
	void			StoreNecessaryTextures	();
	void			DestroyNecessaryTextures();
	void			Dump					(bool bBrief);

	/// @brief creates a valid CTexture with allocated by GPU ID3DTexture and ID3DShaderResourceView, initial usage of this method is for creating atlas textures and where user needs own 'freedom' for working on resource, but at the same time maintain GSC's renderer usage of blenders and passes creation on high level (frontend, see CTextureAtlas class)
	/// @param pName a name this field must be valid e.g. a not empty string and not null pointer
	/// @param w width in pixels (like 1920)
	/// @param h height in pixels (like 1080)
	/// @return allocated CTexture instance
	ref_texture _CreateEmptyTexture(const char* pName, u32 w, u32 h);
	
	CSVGStorage* GetSVGStorage() const;

	// for dx9 call only after vid_restart because device will contain allocated texture that weren't deleted and thus we couldn't make a succesful DxDevice->Reset
	void Initialize_SVGStorage();

private:
	CSVGStorage* m_pStorageSVG = nullptr;
	
	map_DS	m_ds;
	map_HS	m_hs;
	map_CS	m_cs;

	template<typename T>
	T& GetShaderMap();

	template<typename T>
	resptr_core<T, resptr_base<T>> CreateShader(const char* name);

	template<typename T>
	void DestroyShader(const T* sh);

private:

	struct XMLBlendCacheEntry
	{
#ifndef MASTER_GOLD
		u32 crc = 0;
#endif
		Shader* shader = nullptr;
	};

	xr_hash_map<xr_string, XMLBlendCacheEntry> m_xmlBlendCache;
	void ClearXMLBlendCache();
};

#endif //ResourceManagerH
