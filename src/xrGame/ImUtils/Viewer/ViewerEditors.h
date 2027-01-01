#pragma once

#include "../../GameObject.h"
#include "../../ParticlesObject.h"
#include "../../../Include/xrRender/ParticleDefinition.h"
#include "../../../Include/xrRender/Kinematics.h"

#include "ViewerModes.h"
#include "ViewerStaticPreviewCache.h"
#include "../AssetBrowser.h"
#include "../TextureAssetPreview.h"

class CGameObject;
class CParticlesObject;
class CSE_ALifeDynamicObjectVisual;
class CLevel;

namespace ImUtils::Viewer
{
	namespace ViewerParticleDetail
	{
		IParticleDefinition* LoadDefinition(CViewerSession& session, IReader& source);

		class CPreviewParticlesObject final : public CParticlesObject
		{
		public:
			CPreviewParticlesObject() : CParticlesObject("", false, false) {}
			void renderable_Render() override;
			void SetPreviewRendering(bool enabled) { PreviewRendering = enabled; }
			u32 SceneCallsForTest() const { return SceneCalls; }
			u32 SuppressedSceneCallsForTest() const { return SuppressedSceneCalls; }
			u32 PreviewSubmissionsForTest() const { return PreviewSubmissions; }

		private:
			bool PreviewRendering = false;
			u32 SceneCalls = 0;
			u32 SuppressedSceneCalls = 0;
			u32 PreviewSubmissions = 0;
		};
	}

	class CViewerPreviewObject : public CGameObject
	{
	public:
		bool Spawn(CSE_ALifeDynamicObjectVisual& description, CLevel& level);
		void Release();
		bool IsRegistered() const { return Registered; }
		bool ScriptCallbacksEnabled() const override { return false; }
		bool UsedAI_Locations() override { return false; }
		bool register_schedule() const override { return false; }
		bool renderable_ShadowGenerate() override { return getVisible(); }
		bool renderable_ShadowReceive() override { return getVisible(); }
		void SetSceneVisible(bool visible) { setVisible(visible); }
		void OnChangeVisual() override
		{
			CGameObject::OnChangeVisual();
			if (IKinematics* skeleton = Visual() != nullptr ? Visual()->dcast_PKinematics() : nullptr)
			{
				skeleton->CalculateBones_Invalidate();
				skeleton->CalculateBones(true);
			}
		}
		void renderable_Render() override
		{
			if (!getVisible())
				return;
			++RenderCalls;
			::Render->set_Object(this);
			CGameObject::renderable_Render();
		}
		u32 RenderCallsForTest() const { return RenderCalls; }

	protected:
		void spawn_supplies() override {}

	private:
		bool Spawned = false;
		bool Registered = false;
		u32 RenderCalls = 0;
	};

	class CViewerOgfEditor : public CViewerEditor
	{
	public:
		static constexpr float RotationDegreesPerPixel = 0.3f;
		static constexpr u32 AnimationStateMagic = 0x314d4f56;
		const char* Name() const override { return "OGF Viewer"; }
		bool FreeCameraEnabled() const override { return false; }
		void Configure(SViewerPreset& preset) override;
		void OnEnter(CViewerSession& session) override;
		void OnSessionReady(CViewerSession& session) override;
		void OnExit(CViewerSession& session) override;
		void TickEditor(CViewerSession& session) override;
		bool EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) override;
		bool BeginAssetPreview(CViewerSession& session) override;
		void EndAssetPreview(CViewerSession& session, bool rendered) override;
		CViewerRenderer* AssetPreviewRenderer() override { return ActiveStaticTarget.get(); }
		const char* HistoryFolder() const override { return "ogf_viewer"; }
		bool HasPersistentState() const override { return true; }
		bool WriteModeState(IWriter& state) override;
		bool ReadModeState(IReader& state) override;
		void Restored(CViewerSession& session) override;
		bool CanSimulate() const override;
		bool IsSimulating() const override { return AnimationPlaying; }
		float AnimationTimeForTest() const;
		void SetSimulating(CViewerSession& session, bool enabled) override;
		void DrawTopBarActions(CViewerSession& session) override;
		void PrepareHistoryTest(CViewerSession& session, u32 index) override { RotationYaw = float(index); }
		bool VerifyHistoryTestState(CViewerSession& session, u32 index) override;
		bool LoadPreview(CViewerSession& session, const char* path);
		float RotationYawAngle() const { return RotationYaw; }
		float RotationPitchAngle() const { return RotationPitch; }
		void ReleasePreview(CViewerSession& session);
		CGameObject* PreviewObject(CViewerSession& session) const;
#if defined(IXRAY_UNIT_TEST)
		u32 ModelCountForTest() const { return ModelBrowser.Count(); }
		const char* ModelPathForTest(u32 index) const { return ModelBrowser.Path(index); }
		const char* PreviewPathForTest() const { return PreviewPath; }
		bool ReadModeStateForTest(IReader& state) { return ReadModeState(state); }
		bool LoadAlternateModelForTest(CViewerSession& session);
		bool CameraBoundsValidForTest(const CViewerSession& session) const;
		float PreviewBottomForTest() const;
		float PreviewGroundForTest() const { return PreviewGroundHeight; }
		bool LightingReadyForTest();
		bool SkeletonReadyForTest();
		u32 RenderCallsForTest() const { return Preview != nullptr ? Preview->RenderCallsForTest() : 0; }
		bool PrivateVisualReadyForTest() const { return PrivateVisualValidated; }
		u32 StaticPreviewCountForTest() const { return StaticPreviews.Size(); }
		u32 StaticPreviewRendersForTest() const { return StaticPreviews.RenderCount(); }
		u32 StaticPreviewHitsForTest() const { return StaticPreviews.CacheHits(); }
		CViewerRenderer* StaticPreviewTargetForTest(const xr_string& key) const { return StaticPreviews.FindForTest(key); }
		CViewerRenderer* LatestStaticPreviewForTest() const { return StaticPreviews.LatestForTest(); }
#endif

	protected:
		void DrawEditor(CViewerSession& session) override;
		char PreviewPath[256] = "dynamics\\weapons\\wpn_ak74\\wpn_ak74.ogf";
		float RotationYaw = -PI_DIV_2;
		float RotationPitch = 0.f;
		ALife::_OBJECT_ID PreviewId = ALife::INVALID_OBJECT_ID;
		CViewerPreviewObject* Preview = nullptr;
		char OgfShaderName[128] = {};
		char OgfTextureName[256] = {};
		bool AnimationPlaying = false;
		MotionID AnimationMotion;
		u16 AnimationPartition = BI_NONE;
		bool AnimationAllParts = false;
		char AnimationMotionName[64] = "idle";

	protected:
		struct SStaticRequest
		{
			xr_string Key;
			xr_string Model;
			xr_string Shader;
			xr_string Texture;
			bool Material = false;
		};
	private:
		struct SOrbitState
		{
			float Yaw = 0.f;
			float Pitch = 0.f;
			bool Changed = false;
			bool Initialized = false;
			bool Left = false;
			bool Right = false;
			s32 LastInput = -1;
			Fvector Position = {};
			Fvector Focus = {};
			Fvector FocusTarget = {};
			Fvector Camera = {};
			float Distance = 0.f;
			float TargetDistance = 0.f;
			float MinimumDistance = 0.f;
			float Radius = 0.f;
			float Ground = 0.f;
		};
		struct SStaticRestore
		{
			CViewerPreviewObject* Object = nullptr;
			ALife::_OBJECT_ID Id = ALife::INVALID_OBJECT_ID;
			string_path Model = {};
			string128 Shader = {};
			string_path Texture = {};
			SOrbitState Orbit;
			Fvector CameraPosition = {};
			float CameraYaw = 0.f;
			float CameraPitch = 0.f;
			bool FreeCamera = false;
			u32 ViewWidth = 0;
			u32 ViewHeight = 0;
			bool ObjectVisible = true;
		};

		bool RotationChanged = false;
		bool OrbitInitialized = false;
		bool OrbitLeftDrag = false;
		bool OrbitRightDrag = false;
		s32 LastOrbitInputFrame = -1;
		Fvector PreviewPosition = {};
		Fvector OrbitFocus = {};
		Fvector OrbitFocusTarget = {};
		Fvector OrbitCameraPosition = {};
		float OrbitDistance = 2.5f;
		float OrbitTargetDistance = 2.5f;
		float OrbitMinimumDistance = 0.2f;
		float OrbitRadius = 0.1f;
		float PreviewGroundHeight = 0.f;
		AssetBrowser::CBrowser ModelBrowser;
		CViewerStaticPreviewCache StaticPreviews;
		SStaticRequest PendingStatic;
		SStaticRestore StaticRestore;
		xr_unique_ptr<CViewerRenderer> ActiveStaticTarget;
		xr_string ActiveStaticKey;
		xr_string FailedStaticKey;
		bool StaticRenderActive = false;
		CViewerPreviewObject* RetiredPreview = nullptr;
		ALife::_OBJECT_ID RetiredPreviewId = ALife::INVALID_OBJECT_ID;

		void UpdateOrbitCamera(CViewerSession& session);
		bool ReplacePreview(CViewerSession& session, const char* path);
	protected:
		virtual void ReleaseRetiredPreview(CViewerSession& session);
		virtual void DrawStaticTooltip(CViewerSession& session, char kind, const char* path);
		bool QueueStaticTooltip(char kind, const char* path);
		bool BuildStaticRequest(char kind, const char* path, SStaticRequest& request);
		SOrbitState SaveOrbit() const;
		void RestoreOrbit(const SOrbitState& state);
		virtual void FillStaticMaterial(SStaticRequest& request) {}
		virtual bool ApplyStaticMaterial(CViewerSession& session, const SStaticRequest& request) { return !request.Material; }
		virtual bool RequiresAuxiliaryPreview() const { return false; }
		virtual bool AuxiliaryPreviewSucceeded() const { return true; }
		virtual xr_unique_ptr<CViewerRenderer> TakeAuxiliaryPreviewTarget() { return nullptr; }
		CViewerRenderer* FindStaticPreview(const xr_string& key) { return StaticPreviews.Find(key, Device.dwFrame); }
		CViewerRenderer* FindStaticAuxiliaryPreview(const xr_string& key) { return StaticPreviews.FindAuxiliary(key, Device.dwFrame); }
		const SStaticRequest& ActiveStaticRequest() const { return PendingStatic; }
#if defined(IXRAY_UNIT_TEST)
		CViewerRenderer* LatestStaticAuxiliaryPreview() const { return StaticPreviews.LatestAuxiliaryForTest(); }
#endif
		bool StaticPreviewFailed(const xr_string& key) const { return FailedStaticKey == key; }
#if defined(IXRAY_UNIT_TEST)
		bool PrivateVisualValidated = false;
#endif
	};

	class CViewerMaterialEditor : public CViewerOgfEditor
	{
	public:
		const char* Name() const override { return "Material Editor"; }
		void Configure(SViewerPreset& preset) override;
		void OnSessionReady(CViewerSession& session) override;
		void OnExit(CViewerSession& session) override;
		bool EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) override;
		const char* HistoryFolder() const override { return "material_editor"; }
		bool WriteModeState(IWriter& state) override;
		bool ReadModeState(IReader& state) override;
		void Restored(CViewerSession& session) override;
		u32 ShaderCountForTest() const { return ShaderBrowser.Count(); }
		u32 TextureCountForTest() const { return TextureBrowser.Count(); }
		const char* ShaderPathForTest(u32 index) const;
		const char* TexturePathForTest(u32 index, const char* excluded = nullptr) const;
#if defined(IXRAY_UNIT_TEST)
		bool TexturePreviewReadyForTest() const { return TexturePreview.IsReady(); }
		bool TextureMetadataReadyForTest() const { return TexturePreview.Metadata().Valid; }
		bool MaterialMetadataReadyForTest() const { return ShaderInfoValid; }
		u32 EditableTextureSlotCountForTest() const;
		u32 AppliedSurfaceCountForTest() const { return AppliedSurfaceCount; }
		const char* ShaderDescriptionForTest() const { return ShaderInfo.Description.c_str(); }
		const char* CurrentShaderForTest() const { return ShaderPath; }
		const char* MaterialStatusForTest() const { return MaterialStatus.c_str(); }
		const char* TextureNameForTest(u32 slot) const { return slot < TexturePaths.size() ? TexturePaths[slot].c_str() : nullptr; }
		bool TexturePickerOpenForTest() const { return TexturePickerSlot >= 0; }
		void FilterTextureForTest(const char* path) { TextureBrowser.SetFilterForTest(path); }
#endif

	protected:
		void DrawEditor(CViewerSession& session) override;
		void DrawStaticTooltip(CViewerSession& session, char kind, const char* path) override;

	private:
		struct SCachedShaderMetadata
		{
			SShaderMetadata Data;
			bool Valid = false;
		};

		bool ApplyMaterial(CViewerSession& session);
		bool SelectShader(CViewerSession& session, const char* path);
		bool SelectTexture(CViewerSession& session, u32 slot, const char* path);
		void InitializeMaterial(CViewerSession& session, IRenderVisual* visual);
		void RefreshShaderMetadata(CViewerSession& session, bool preserveTextures);
		const SCachedShaderMetadata* MetadataFor(CViewerSession& session, const char* shader, const char* baseTexture);
		void DrawShaderMetadataTooltip(CViewerSession& session, const char* path);
		void OpenTextureSelector(u32 slot);
		void DrawTextureSelectorModal(CViewerSession& session);
		const char* TextureSlotLabel(u32 slot) const;
		void FillStaticMaterial(SStaticRequest& request) override;
		bool ApplyStaticMaterial(CViewerSession& session, const SStaticRequest& request) override;
		char ShaderPath[128] = {};
		char TexturePath[256] = {};
		xr_vector<shared_str> TexturePaths;
		SShaderMetadata ShaderInfo;
		xr_hash_map<xr_string, SCachedShaderMetadata> MetadataCache;
		xr_string MaterialStatus;
		int TexturePickerSlot = -1;
		xr_string TexturePickerPreviewPath;
		u32 AppliedSurfaceCount = 0;
		bool ShaderInfoValid = false;
		AssetBrowser::CBrowser ShaderBrowser;
		AssetBrowser::CBrowser TextureBrowser;
		TextureAssetPreview::CPreview TexturePreview;
	};

	class CViewerParticleEditor : public CViewerEditor
	{
	public:
		~CViewerParticleEditor() override;
		const char* Name() const override { return "Particle Editor"; }
		void Configure(SViewerPreset& preset) override;
		void OnSessionReady(CViewerSession& session) override;
		void OnExit(CViewerSession& session) override;
		void TickEditor(CViewerSession& session) override;
		bool EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) override;
		bool BeginAssetPreview(CViewerSession& session) override;
		void EndAssetPreview(CViewerSession& session, bool rendered) override;
		CViewerRenderer* AssetPreviewRenderer() override { return &PreviewRenderer; }
		const char* HistoryFolder() const override { return "particle_editor"; }
		bool HasPersistentState() const override { return true; }
		bool WriteModeState(IWriter& state) override;
		bool ReadModeState(IReader& state) override;
		void Restored(CViewerSession& session) override;
		void PrepareHistoryTest(CViewerSession& session, u32 index) override
		{
			MaximumParticles = 128 + int(index);
			Scale = 1.f + float(index) * 0.01f;
			SourceRate = 1.f + float(index);
			Rebuild(session);
		}
		bool VerifyHistoryTestState(CViewerSession& session, u32 index) override
		{
			float actualRate = -1.f;
			return MaximumParticles == 128 + int(index) && fsimilar(Scale, 1.f + float(index) * 0.01f) &&
				Definition != nullptr && Definition->GetSourceRate(actualRate) && fsimilar(actualRate, 1.f + float(index)) &&
				Effect != nullptr && Effect->renderable.visual != nullptr && Effect->IsPlaying();
		}
		bool LoadEffect(CViewerSession& session, const char* name);
		void StopEffect(CViewerSession& session, bool destroy = true);
		bool CanSimulate() const override { return true; }
		bool IsSimulating() const override { return LoopPreview; }
		void SetSimulating(CViewerSession& session, bool enabled) override { EditorRequest(session, enabled ? EViewerEditorCommand::Play : EViewerEditorCommand::Stop, nullptr, 0.f); }
		void DrawTopBarActions(CViewerSession& session) override;
		bool PlayingForTest() const { return Effect != nullptr && Effect->IsPlaying(); }
		float SourceRateForTest() const { return SourceRate; }
		u32 CatalogCountForTest() const { return ParticleBrowser.Count(); }
		const char* ParticlePathForTest(CViewerSession& session, u32 index) const;
		const char* EffectNameForTest() const { return EffectName.c_str(); }
		u32 LivePreviewPassesForTest() const { return PreviewPasses; }
		u32 LivePreviewSpritesForTest() const { return PreviewEffect != nullptr ? PreviewEffect->GetSpriteCount() : 0; }
		u32 LivePreviewSceneCallsForTest() const { return PreviewEffect != nullptr ? PreviewEffect->SceneCallsForTest() : 0; }
		u32 LivePreviewSuppressedSceneCallsForTest() const { return PreviewEffect != nullptr ? PreviewEffect->SuppressedSceneCallsForTest() : 0; }
		u32 LivePreviewSubmissionsForTest() const { return PreviewEffect != nullptr ? PreviewEffect->PreviewSubmissionsForTest() : 0; }
		IRHIRenderTargetView* LivePreviewTargetForTest() const { return PreviewRenderer.SceneTargetView(); }
		const CViewerRenderer* LivePreviewRendererForTest() const { return &PreviewRenderer; }
		float PreviewBoundsRadiusForTest() const { return PreviewBoundsRadius; }
		float PreviewCameraDistanceForTest() const { return PreviewCameraDistance; }
		bool PreviewBoundsValidForTest() const { return PreviewBoundsValid; }
		bool PreviewCameraLockedForTest() const { return PreviewCameraLocked; }
		Fvector PreviewBoundsCenterForTest() const { return PreviewBoundsCenter; }
#if defined(IXRAY_UNIT_TEST)
		bool LoadMetadataRegressionForTest(CViewerSession& session);
		bool TextureMetadataReadyForTest() const { return TexturePreview.Metadata().Valid; }
		bool TexturePreviewReadyForTest() const { return TexturePreview.IsReady(); }
		const char* TextureNameForTest() const { return TextureName.c_str(); }
#endif

	protected:
		void DrawEditor(CViewerSession& session) override;

	private:
		void Rebuild(CViewerSession& session);
		void ApplyDefinition(CViewerSession& session, IParticleDefinition* definition, bool rebuildVisual = true);
		void ReleaseDefinition(CViewerSession& session);
		bool LoadFile(CViewerSession& session, const char* path);
		bool SaveFile(CViewerSession& session, const char* path) const;
		void DrawEffectTooltip(CViewerSession& session, const char* path);
		bool CreatePreviewEffect(CViewerSession& session);
		void StopPreviewEffect(CViewerSession& session);
		void FocusPreviewCamera(CViewerSession& session);
		xr_string EffectName;
		IParticleDefinition* Definition = nullptr;
		xr_shared_ptr<CParticlesObject> Effect;
		xr_string ShaderName;
		xr_string TextureName;
		float TimeLimit = 4.f;
		int MaximumParticles = 256;
		float Scale = 2.f;
		float SourceRate = -1.f;
		u32 NextStatsMs = 0;
		bool LoopPreview = true;
		AssetBrowser::CBrowser ParticleBrowser;
		TextureAssetPreview::CPreview TexturePreview;
		CViewerRenderer PreviewRenderer;
		IParticleDefinition* PreviewDefinition = nullptr;
		xr_shared_ptr<ViewerParticleDetail::CPreviewParticlesObject> PreviewEffect;
		IRenderVisual* HiddenEffectVisual = nullptr;
		xr_string RequestedEffect;
		u32 PreviewPasses = 0;
		bool PreviewFailed = false;
		float PreviewBoundsRadius = 1.f;
		float PreviewCameraDistance = 0.f;
		bool PreviewBoundsValid = false;
		Fvector PreviewBoundsCenter = {0.f, 1.5f, 0.f};
		bool PreviewCameraLocked = false;
		struct SParticlePreviewCamera
		{
			Fvector Position = {};
			float Yaw = 0.f;
			float Pitch = 0.f;
			u32 Width = 0;
			u32 Height = 0;
			bool FreeCamera = false;
			bool Valid = false;
		} PreviewCamera;
#if defined(IXRAY_UNIT_TEST)
		SParticlePreviewCamera BaselineCamera;
		bool PreviewNeedBaseline = false;
#endif
	};

	class CViewerAiEditor : public CViewerEditor
	{
	public:
		const char* Name() const override { return "AI Editor"; }
		void Configure(SViewerPreset& preset) override;
		void OnSessionReady(CViewerSession& session) override;
		void TickEditor(CViewerSession& session) override;
		bool EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value) override;
		bool CanSimulate() const override { return true; }
		bool IsSimulating() const override { return Wander; }
		void SetSimulating(CViewerSession& session, bool enabled) override { EditorRequest(session, enabled ? EViewerEditorCommand::Play : EViewerEditorCommand::Stop, nullptr, 0.f); }
		void DrawTopBarActions(CViewerSession& session) override;
		bool NavigationProbeCompletedForTest() const { return Probe.Completed; }
		bool NavigationProbePassedForTest() const { return Probe.Passed; }

	protected:
		void DrawEditor(CViewerSession& session) override;

	private:
		struct SAiMovementProbe
		{
			ALife::_OBJECT_ID ObjectId = ALife::INVALID_OBJECT_ID;
			Fvector StartPosition = {};
			u32 Destination = 0;
			u32 PendingDestination = 0;
			u32 PendingTicks = 0;
			u32 DeadlineMs = 0;
			u32 ClosestVertex = u32(-1);
			float Distance = 0.f;
			bool Completed = false;
			bool Passed = false;
		};

		ALife::_OBJECT_ID TestActorId = ALife::INVALID_OBJECT_ID;
		SAiMovementProbe Probe;
		u32 Destination = 0;
		bool Wander = false;
	};

	xr_unique_ptr<IViewerMode> CreateViewerEditor(EViewerEditorKind kind);
}
