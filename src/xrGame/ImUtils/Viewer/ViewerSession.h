#pragma once

// In-game "level viewer" session driver.
//
// Architecture rules for this folder (per project decision):
//  - Deferred init: level/session resources are created only when a viewer is
//    opened or a console command requests one. The ticker owns bounded session
//    storage; no level is constructed at library load.
//  - Command-based: every state-changing action (start, stop, spawn, toggles,
//    mode/preset selection) is an SViewerRequest pushed into a fixed-capacity
//    ring queue and executed by RequestHandler_LevelViewer on the primary
//    thread inside the session tick. UI and console never touch the session
//    directly. (Idea mirrors RequestHandler_TextureEditor.)
//  - One named state struct: SViewerState is the session's full externally
//    visible state; the window renders from it.
//  - No anonymous namespaces; named detail namespaces instead.
//  - Streaming over caching: per-frame data (overlay) lives in fixed-capacity
//    raw arrays that are refilled every frame (sliding window) - no growing
//    caches, no per-frame allocation.
//
// Up to two independent sessions are supported, including a server/client pair.

#include "../../../xrEngine/LevelResources.h"
#include "../../../xrEngine/XR_IOConsole.h"
#include "../../../xrEngine/IInputReceiver.h"
#include "../../../xrEngine/pure.h"
#include "../../HUDManager.h"
#include "../../../xrEngine/Engine.h"
#include "../../../xrEngine/IGame_Actor.h"
#include "../../../xrEngine/IGame_Persistent.h"
#include "../../../xrEngine/WeatherEditorControls.h"
#include "../../../xrEngine/FontManager.h"
#include "../../LevelInspector.h"
#include "../../Sandbox/SandboxTerrain.h"
#include "ViewerGpuPool.h"
#include "ViewerRenderer.h"
#include "../../Sandbox/EmbeddedLevelResources.h"
#include "ViewerEditor.h"
#include "ViewerSceneStorage.h"
#include "ViewerTopBar.h"
#include "ViewerUpstreamRegression.h"
#include "../../xrUI/ui_defs.h"
#include "../../../xrUI/UICursor.h"

class CLevel;
class CScriptIniFile;
class CActor;
extern CActor* g_actor;
extern CActor* g_actor_single;
class CAI_Space;
class IPHWorld;
class xrServer;
class player_hud;
class CCustomHUD;
class CUIMMShniaga;
class IGame_CustomUI;
class ISpatial_DB;
struct IGame_ObjectFactory;

namespace ImUtils::Viewer
{
	enum class EViewerSessionState : u8
	{
		Idle,       // no session, no pending start
		Starting,   // KERNEL:start deferred, level not up yet
		Active,     // our level object exists and name matches
	};

	enum class EViewerRole : u8
	{
		Standalone,
		Server,
		Client,
	};

	struct SViewerPreset
	{
		Sandbox::STerrainParams Terrain;
		Flags32                 Resources;
		bool                    SpawnActor = false;
		bool                    SpawnActorWithHud = true;
		bool                    ArmActor = true;
		bool                    StartAlife = false;
		EViewerRole             Role = EViewerRole::Standalone;
		xrServer*               RemoteServer = nullptr;
		xr_string               AlifeSpawnFile = "all";
		xr_string               WeatherCycle = "default_clear";
		EViewerEditorKind       EditorKind = EViewerEditorKind::LevelSandbox;
		SViewerMemoryConfig     Memory;
		xr_string               SceneFile;
		bool                    PausePrimaryGame = false;
		bool                    SpawnActorOnlyOnSimulate = false;

		SViewerPreset();
	};

	struct SViewerWindowState
	{
		SViewerPreset Preset;
		int TerrainKind = 0;
		int AnalyticPreset = 0;
		int PresetIndex = 0;
		int ModeIndex = 1;
		char HeightmapPath[256] = {};
		char PrebuiltLevel[64] = {};
		bool ShowScenePicker = false;
		bool SaveSceneRequested = false;
		bool SaveSceneDialogOpen = false;
		char SaveSceneName[64] = "scene";
		SViewerShortcutSet Shortcuts[5] = {};
		u32 ShortcutSetsLoaded = 0;
		int ShortcutCapture = -1;
		bool ShortcutCaptureSeen = false;
		bool ShortcutDown[size_t(EViewerShortcutAction::Count)] = {};
		u32 ShortcutFrame = u32(-1);
		bool SettingsRequested = false;
		bool SettingsOpen = false;
		bool ModalCaptureActive = false;
		bool SimulationCursorOwned = false;
		bool StopEscapePending = false;
		bool GameUIInputActive = false;
		bool GameUIRestoreCapture = false;

		void SyncToPreset()
		{
			Preset.Terrain.Kind = Sandbox::ETerrainKind(TerrainKind);
			Preset.Terrain.Analytic = Sandbox::EAnalyticPreset(AnalyticPreset);
			Preset.Terrain.HeightmapPath = HeightmapPath;
			Preset.Terrain.PrebuiltLevel = PrebuiltLevel;
		}
	};

	// ------------------------------------------------------------------------
	// Requests (the command channel)
	// ------------------------------------------------------------------------

	enum class EViewerRequest : u8
	{
		None,
		StartSession,     // Preset
		StopSession,
		SpawnSection,     // Section
		SpawnActor,
		SetSimulation,
		SetPatrolPaths,   // BoolValue
		SetResource,      // IntValue - ELevelResource bit index; BoolValue - load or unload
		SetRenderPass,    // Section - pass name; BoolValue - enabled
		SetMode,          // IntValue
		SetWeatherCycle,  // Section - CEnvironment weather-cycle name
		SetWeatherSection, // Section - descriptor identifier within the current cycle
		SetWeatherTimeFactor, // FloatValue - environment time factor
		SetWander,        // BoolValue - NPC wander driver (Gameplay mode)
		Screenshot,       // IntValue - take a screenshot this many frames after activation
		VerifyRender,     // Section - RT readback coverage check + BMP dump path
		RunSpawnTest,
		VerifyPatrolPaths,  // BoolValue - expected registry availability
		TestActorMovement,
		DumpTerrainTexture,
		DumpSceneTargets,
		SetViewportSize,  // IntValue / HeightValue - pixel size; legacy 0: one-third, 1: one-half square
		SetWindowSize,    // IntValue / HeightValue - requested ImGui window dimensions
		SetHudEnabled,    // BoolValue - enable stock HUD and actor UI on spawn
		VerifyHud,        // Verify stock weapon and inventory UI
		ToggleInventory,  // HeightValue - optional delay in session ticks
		DumpSwapchain,    // Section - BMP name; HeightValue - optional delay in session ticks
		SetWireframe,     // IntValue - 0: off, 1: solid+wire, 2: wire-only; HeightValue - object id or -1 for all
		PrimaryTest,      // Section - native primary-game validation operation
		SetInspector,     // Section - inspector category; BoolValue - enabled
		SetSimulationPaused,
		SetPrimaryPause,
		SetPresentationEnabled,
		RunResourceMatrix,
		EditorCommand,
		VerifyPair,
		UpstreamRegression,
	};

	struct SViewerRequest
	{
		EViewerRequest Type = EViewerRequest::None;
		SViewerPreset  Preset;                 // StartSession
		char           Section[64] = {};       // SpawnSection
		string_path    Path = {};              // Editor asset or parameter
		int            IntValue = 0;           // SetMode / SetViewportSize / window width / editor command
		int            HeightValue = 0;        // SetWindowSize
		bool           BoolValue = false;      // SetPatrolPaths
		float          FloatValue = 0.f;
	};

	// Fixed-capacity ring (sliding window): producers (window, console commands)
	// push, the session tick drains. No heap, no reallocation, no locking -
	// all producers and the consumer run on the primary thread.
	class CViewerRequestQueue
	{
	public:
		static constexpr u32 Capacity = 16;

		// false when full (the request is dropped and logged).
		bool Push(const SViewerRequest& request);
		// Hands queued requests to the handler until empty; returns how many.
		template <typename F>
		u32 Drain(F&& handler)
		{
			u32 drained = 0;
			u32 todo = Count; // snapshot: a handler re-pushing runs it next tick
			while (todo != 0 && Count != 0)
			{
				--todo;
				SViewerRequest request = Buffer[Head];
				Head = (Head + 1) % Capacity;
				--Count;
				++drained;
				handler(request);
			}
			return drained;
		}
		u32 Pending() const { return Count; }
		bool Contains(EViewerRequest type) const
		{
			for (u32 index = 0; index < Count; ++index)
			{
				if (Buffer[(Head + index) % Capacity].Type == type)
					return true;
			}
			return false;
		}
		void Clear()
		{
			for (SViewerRequest& request : Buffer)
				request = {};
			Head = 0;
			Tail = 0;
			Count = 0;
		}

	private:
		SViewerRequest Buffer[Capacity] = {};
		u32 Head = 0;
		u32 Tail = 0;
		u32 Count = 0;
	};

	// ------------------------------------------------------------------------
	// State snapshot (the named state struct the window renders from)
	// ------------------------------------------------------------------------

	struct SViewerState
	{
		EViewerSessionState Session = EViewerSessionState::Idle;
		EViewerEditorKind RequestedEditorKind = EViewerEditorKind::LevelSandbox;
		bool    StartRequested = false;
		bool    PairStartRequested = false;
		bool    Primary = false;          // stock KERNEL:start chain owns the global slots
		bool    HasRenderScene = false;
		bool    HasActor = false;         // session-bound player actor exists
		bool    AiMapPresent = false;
		bool    AiSimulationActive = false;
		char    LevelFolder[64] = {};
		int     ModeIndex = 0;
		u32     ObjectCount = 0;
		int     LastSpawnedId = -1;
		bool    SimulationPaused = false;
		bool    PresentationEnabled = true;
		u64     SimulationTicks = 0;

		// Live controls (written by the window on widget change, read by Tick).
		Fvector CamPos = { 0.f, 30.f, 0.f };
		float   CamYaw = 0.f;
		float   CamPitch = -0.7f;
		float   CamSpeed = 10.f;
		bool    FreeCamActive = false;    // off: the viewport follows the actor when one exists; on: free camera
		bool    InputCapture = false;     // forward game input to the session level
		bool    ViewportHovered = false;  // scene image owns orbit gestures; UI controls never start them
		int     ViewportSize = 1;         // 0: one-third, 1: one-half, 2: fill the docked viewport
		u32     ViewportWidth = 600;
		u32     ViewportHeight = 600;
		Frect   ViewportBounds = {};

		// Live lighting controls: the parallel render pass applies them to the
		// environment's current descriptor before the scene render and restores
		// it after. The deferred pipeline relights from the descriptor every
		// frame, so a slider change is visible on the very next frame.
		bool    LightingOverride = false;
		float   SunAzimuthDeg = 135.f;    // sun_longitude
		float   SunElevationDeg = -45.f;  // sun_altitude - negative: the sun shines downward
		float   SunIntensity = 1.f;       // scales sun_color
		float   AmbientIntensity = 1.f;   // scales ambient + hemi_color
		float   FogDensity = 0.15f;       // viewer-only fog override; weather is preserved outside the pass
		string_path WeatherCycle = "default_clear";

		Flags32 RenderPassFlags;
		bool    RenderPassOverride = false;
		int     WireframeMode = 0;
		int     WireframeObjectId = -1;

		Flags32 InspectorSceneFlags;
		Flags32 InspectorZoneFlags;
		Flags32 InspectorSkeletonFlags;
		Flags32 InspectorSelectionFlags;
		Flags32 InspectorTextFlags;
		u64     InspectorSpatialMask = 0;
		int     InspectorWaypointMode = 2;
		char    InspectorWaypointPrefix[32] = {};
		bool    InspectorZBuffer = true;
		bool    InspectorVisibleCurrents = true;

		EResourceState ResourceStates[16] = {};
	};

	struct SViewerUiProbeState
	{
		bool Active = false;
		bool RectangleSeen = false;
		bool WindowSeen = false;
		bool ExplicitWindow = false;
		bool FocusIssued = false;
		bool Pressed = false;
		bool Activated = false;
		bool Hovered = false;
		EViewerEditorKind Editor = EViewerEditorKind::LevelSandbox;
		string_path Control = {};
		string_path FollowUpControl = {};
		string_path Window = {};
		bool TopBarAction = false;
		Fvector2 Center = {};
		Fvector2 QueuedPointer = {};
		bool QueuedPointerValid = false;
		Fvector2 OriginalPointer = {};
		bool PointerCaptured = false;
		bool HoverOnly = false;
		u8 GestureStage = 0;
		s32 GestureFrame = 0;
	};

	enum class EViewerAssetTestStage : u8
	{
		Inactive,
		CheckPreview,
		WaitPreview,
		TooltipNavigate,
		TooltipWait,
		TooltipRehover,
		TooltipCached,
		TextureMetadata,
		ClearTexture,
		OpenTextureSelector,
		ChooseModalTexture,
		VerifyHidden,
		LoadAlternate,
		WaitAlternate,
		UndoAlternate,
		RedoAlternate,
		SaveScene,
		WaitSceneRestore,
		VerifyTerrain,
		WaitSceneModal,
		Cleanup,
	};

	struct SViewerAssetTestState
	{
		EViewerAssetTestStage Stage = EViewerAssetTestStage::Inactive;
		u32 Wait = 0;
		string_path ScenePath = {};
		string_path OriginalModel = {};
		string_path SelectedModel = {};
		u32 TooltipValue = 0;
		u32 TooltipPass = 0;
		u32 TooltipFrames = 0;
		u32 TooltipSuppressed = 0;
		Fvector ParticleCameraCenter = {};
		float ParticleCameraDistance = 0.f;
		u32 ParticleCameraPass = 0;
		bool ParticlePixelCaptured = false;
		Frect PreviewScreenBounds = {};
	};

	struct SViewerFlowTestState
	{
		struct SMenuAnimationState
		{
			CUIMMShniaga* Menu = nullptr;
			Fvector2 Position = {};
			float Heading[2] = {};
			u32 StartTime = 0;
			u32 RunTime = 0;
			float Origin = 0.f;
			float Destination = 0.f;
			Flags32 Flags = {};
		};
		struct SMenuVideoState
		{
			ui_shader Shader;
			bool WasPlaying = false;
		};
		xr_vector<SMenuAnimationState> MenuAnimations;
		xr_vector<SMenuVideoState> MenuVideos;
		bool MenuAnimationCaptured = false;
		bool Active = false;
		bool Passed = true;
		bool MenuResizeOnly = false;
		bool RestoreCapture = false;
		bool RestoreHiddenWindow = false;
		bool ActorRequested = false;
		bool FixtureItemSpawned = false;
		bool FixtureItemReady = false;
		bool SimulationRequested = false;
		bool PickupKeySent = false;
		bool PickupReleaseSent = false;
		bool PrimaryMetricsCaptured = false;
		bool BaselineValid = false;
		u32 BaselineWidth = 0;
		u32 BaselineHeight = 0;
		u32 BaselinePitch = 0;
		xr_vector<u8> BaselinePixels;
		xr_vector<u8> TerrainPixels;
		u32 TerrainWidth = 0;
		u32 TerrainHeight = 0;
		u32 TerrainPitch = 0;
		u32 PrimaryWidth = 0;
		u32 PrimaryHeight = 0;
		u32 PrimaryTargetWidth = 0;
		u32 PrimaryTargetHeight = 0;
		float PrimaryScaleX = 0.f;
		float PrimaryScaleY = 0.f;
		Frect PrimaryMenuRect = {};
		s32 PrimaryPixelWidth = 0;
		s32 PrimaryPixelHeight = 0;
		u16 WeaponId = u16(-1);
		s32 WindowX = 0;
		s32 WindowY = 0;
		s32 WindowWidth = 0;
		s32 WindowHeight = 0;
		Fvector2 OriginalPointer = {};
		u16 FixtureItemId = u16(-1);
		u32 Stage = 0;
		u32 Wait = 0;
		u32 StartedMs = 0;
		u32 BaselineCapturedMs = 0;
		u32 RenderFrame = 0;
		void* Item = nullptr;
		void* ReleasedTarget = nullptr;
		Frect ReleasedViewport = {};
		Frect ClickBounds = {};
		Fvector2 ClickPosition = {};
		shared_str PreviousTab;
	};

	struct SViewerTopBarTestState
	{
		bool Active = false;
		bool RestoreCapture = false;
		Fvector2 OriginalPointer = {};
		s32 WindowX = 0;
		s32 WindowY = 0;
		s32 WindowWidth = 0;
		s32 WindowHeight = 0;
		bool RestoreHiddenWindow = false;
		bool ShortcutBound = false;
		bool ShortcutRestored = false;
		bool Animated = false;
		bool ModeStarted = false;
		bool ModeStopConfirmed = false;
		bool AiSpawnConfirmed = false;
		float AnimationTime = -1.f;
		u32 Stage = 0;
		u32 StageStartMs = 0;
		u32 Wait = 0;
		u32 EditorIndex = 0;
		u32 ModelIndex = 0;
		Fvector AltOrigin = {};
		string_path ScenePath = {};
	};

	namespace ViewerUiTestsDetail
	{
		void QueueKey(SDL_Scancode key, bool down);
	}

	struct SViewerInputIsolationTestState
	{
		bool Active = false;
		bool RestoreCapture = false;
		bool RestoreHiddenWindow = false;
		u32 Stage = 0;
		u32 Wait = 0;
		u32 StageStartMs = 0;
		s32 WindowX = 0;
		s32 WindowY = 0;
		s32 WindowWidth = 0;
		s32 WindowHeight = 0;
		Fvector2 OriginalPointer = {};
		Fvector PrimaryOrigin = {};
		Fvector ViewerOrigin = {};
		float PrimaryDelta = 0.f;
		float ViewerDelta = 0.f;
		s32 QuickSaveBefore = 0;
		s32 QuickSaveAfter = 0;
		ALife::_OBJECT_ID PrimaryWeaponId = ALife::INVALID_OBJECT_ID;
		u32 PrimarySlotRequested = 0;
		Fvector PrimaryDirectionBefore = {};
		Fvector PrimaryCameraPositionBefore = {};
		bool OriginalPausePrimaryGame = false;
		u32 PrimaryStableSamples = 0;
		u32 PrimarySampleMs = 0;
		u32 PrimaryIdleMs = 0;
		Fmatrix ViewerHudBefore = {};
		Fmatrix ViewerCameraBefore = {};
		xr_vector<u8> PrimaryPixels;
		IRHIShaderResourceView* PrimaryMaterialView = nullptr;
		Fmatrix PrimaryView = {};
		Fmatrix PrimaryProjection = {};
		Fmatrix PrimarySavedView = {};
		Fmatrix PrimarySavedProjection = {};
		Fmatrix PrimaryHudView = {};
		Fmatrix PrimaryHudProjection = {};
		u32 PrimaryWidth = 0;
		u32 PrimaryHeight = 0;
		u32 PrimaryPitch = 0;
		bool PrimaryRenderChecked = false;
		bool PrimaryRenderPassed = false;
		bool PrimaryLateRenderChecked = false;
		bool PrimaryLateRenderPassed = false;
		bool SceneLightingPassed = false;
		bool HudRenderRequested = false;
		bool HudRenderChecked = false;
		bool HudRenderPassed = false;
	};

	struct SViewerSpawnPolicyTestState
	{
		bool Active = false;
		bool RestoreCapture = false;
		bool RestoreHiddenWindow = false;
		u32 Stage = 0;
		u32 Wait = 0;
		u32 StageStartMs = 0;
		s32 WindowX = 0;
		s32 WindowY = 0;
		s32 WindowWidth = 0;
		s32 WindowHeight = 0;
		Fvector2 OriginalPointer = {};
		string_path ScenePath = {};
	};

	struct SViewerLifecycleTestState
	{
		enum class EStage : u8
		{
			WaitViewer,
			StartPrimary,
			SkipIntro,
			EditorChecks,
			SaveLoad,
			WaitSave,
			PrimaryGameplay,
			ChangeLevel,
			SaveTransition,
			ToolWindows,
			NextEditor,
		};

		EStage Stage = EStage::WaitViewer;
		u32 Ticks = 0;
		u32 StageStartMs = 0;
		int EditorIndex = 0;
		EViewerEditorKind ExpectedEditor = EViewerEditorKind::LevelSandbox;
		bool ViewerFirst = false;
		bool MenuOnly = false;
		bool SingleEditor = false;
		bool WaitObserved = false;
		bool Active = false;
		bool StartCommandSent = false;
		bool ActorRequested = false;
		bool EditorStarted = false;
		bool InitialEditorChecksDone = false;
		bool GameplayCompleted = false;
		bool TransitionReload = false;
		bool ToolWindowsDone = false;
		u32 CheckIndex = 0;
		u32 CheckWait = 0;
		u32 OMFNoModelWait = 0;
		u32 ResourceUiStep = 0;
		u32 ResourceUiIndex = 0;
		Flags32 ResourceUiOriginalResources = {};
		bool ResourceUiRequested = false;
		bool ResourceUiWasPaused = false;
		bool ResourceUiCollisionRestored = false;
		u32 ResourceUiOpenSections = 0;
		u64 HistoryChangedId = 0;
		SViewerAssetTestState AssetTest;
		SViewerUiProbeState Ui;
		bool RestoreCapture = false;
		bool OtherEditorsPending = false;
		bool RestoreMenu = false;
		bool MenuWasActive = false;
		Flags32 PrimaryInspectorSceneFlags = {};
		Flags32 PrimaryInspectorZoneFlags = {};
		CCustomHUD* PrimaryInspectorHud = nullptr;
		bool PrimaryInspectorWindowOpen = false;
		bool HudIsolationScreenshot = false;
		bool FontIsolationVerified = false;
		struct SHudMovementState
		{
			s32 PathType = -1;
			s32 MovementType = -1;
			bool Enabled = false;
			bool Captured = false;
		};
		SHudMovementState HudPrimaryMovement;
		SHudMovementState HudViewerMovement;
		struct SHudActorState
		{
			Fvector Position = {};
			float Yaw = 0.f;
			float Pitch = 0.f;
			bool Captured = false;
		};
		SHudActorState HudPrimaryActor;
		SHudActorState HudViewerActor;
		SHudActorState OMFExitActor;
		bool OMFExitZoneRequested = false;
		s32 OriginalDifficulty = -1;
		string_path OriginalWeatherCycle = {};
		string_path TestWeatherCycle = {};
		char SaveName[64] = {};
		char ExpectedLevel[64] = {};
		char HudNpcSection[64] = {};
		bool PrimaryOnly = false;
		bool TransitionOnly = false;
		u32 PrimaryLoadCount = 0;
		u32 PrimaryLifetimeWait = 0;
		bool PrimaryLifetimeRequested = false;
		bool PrimaryLifetimeSwitchCaptured = false;
		Fvector PrimaryLifetimeSwitchCentre = {};
		bool PrimaryRegressionSpawned = false;
		bool PrimaryExistingClientChecked = false;
		struct SPrimaryNavigationState
		{
			ALife::_OBJECT_ID ObjectId = ALife::INVALID_OBJECT_ID;
			u32 Target = 0;
			u32 Destination = u32(-1);
			u32 Wait = 0;
			u32 StartTime = 0;
			s32 PathType = -1;
			s32 MovementType = -1;
			bool Enabled = false;
			bool Captured = false;
			Fvector StartPosition = {};
		};
		SPrimaryNavigationState PrimaryNavigation;
	};

	struct SViewerPatrolSoakState
	{
		enum class EStage : u8
		{
			WaitPrimary,
			Prepare,
			VisitSmartTerrain,
			FindSnork,
			WaitOffline,
			WaitOnline,
			WaitDestroyed,
		};

		static constexpr u32 MaxSmartTerrains = 96;
		EStage Stage = EStage::WaitPrimary;
		bool Active = false;
		bool OwnershipPassed = false;
		bool StorageCyclePassed = false;
		bool DestructionObserved = false;
		bool GodModeAtStart = false;
		bool GodModeCaptured = false;
		u32 TotalTicks = 0;
		u32 Wait = 0;
		u32 DwellTicks = 900;
		ALife::_OBJECT_ID SmartTerrains[MaxSmartTerrains] = {};
		u32 SmartTerrainCount = 0;
		u32 SmartTerrainIndex = 0;
		ALife::_OBJECT_ID SnorkSmartId = ALife::INVALID_OBJECT_ID;
		ALife::_OBJECT_ID SnorkId = ALife::INVALID_OBJECT_ID;
		Fvector StartPosition = {};
		Fvector SnorkPosition = {};
	};

	struct SSimulationStressCounters
	{
		u64 Online = 0;
		u64 Offline = 0;
		u64 SwitchCandidates = 0;
		u64 UpdateCalls = 0;
		u64 SwitchPasses = 0;
		u64 ScheduledPasses = 0;
		u64 ValidationRounds = 0;
		u64 ValidatedObjects = 0;
		u64 ValidatedActions = 0;
		u64 PatrolAttached = 0;
		u64 SmartCoverObservations = 0;
		u64 CombatObservations = 0;
		u64 ScriptControlledObservations = 0;
		u64 ExplicitJobObservations = 0;
		u64 StorageReloads = 0;
		u64 OwnershipChecks = 0;
		u64 LuaCalls = 0;
		u64 ScriptErrors = 0;
		u64 MemoryPeak = 0;
	};

	struct SViewerSimulationStressState
	{
		enum class EMode : u8
		{
			Marathon,
			Endurance,
		};
		enum class EStage : u8
		{
			WaitPrimary,
			ResumeLoading,
			Prepare,
			ScriptedJobs,
			EnduranceCoverage,
			Run,
		};

		static constexpr u32 MaxSmartTerrains = 96;
		EMode Mode = EMode::Marathon;
		EStage Stage = EStage::WaitPrimary;
		bool Active = false;
		bool PendingStart = false;
		xr_string PendingArgs;
		bool ResumeRequested = false;
		bool SnorkChecked = false;
		bool GodModeAtStart = false;
		bool GodModeCaptured = false;
		bool ScriptCoverageStarted = false;
		float Days = 28.f;
		float Acceleration = 1000.f;
		float PreviousTimeFactor = 1.f;
		float PreviousAlifeTimeFactor = 1.f;
		float PreviousEnvironmentTimeFactor = 1.f;
		u64 TargetVirtualMs = 0;
		u64 StartVirtualTime = 0;
		u64 StartDeviceTime = 0;
		u64 StartWallTime = 0;
		u64 ResumeVirtualMs = 0;
		u64 ResumeWallMs = 0;
		u64 ResumeDeviceMs = 0;
		u64 LastCheckpointWall = 0;
		u64 CheckpointPendingTicks = 0;
		u32 ResumeWaitTicks = 0;
		u32 ResumeStableTicks = 0;
		u32 CheckpointIndex = 0;
		u32 CurrentZone = u32(-1);
		u32 VisitedZones = 0;
		u32 SmartTerrainCount = 0;
		u32 ValidationCountdown = 0;
		u64 PreviousOnline = 0;
		u64 PreviousOffline = 0;
		u64 PreviousCandidates = 0;
		u64 PreviousUpdateCalls = 0;
		u64 PreviousSwitchPasses = 0;
		u64 PreviousScheduledPasses = 0;
		u64 PreviousLuaCalls = 0;
		u64 PreviousScriptErrors = 0;
		ALife::_OBJECT_ID SmartTerrains[MaxSmartTerrains] = {};
		SSimulationStressCounters Counters;
		u64 RequiredModuleMask = 0;
		char PendingSaveName[64] = {};
		xr_shared_ptr<CScriptIniFile> JobIni;
		xr_shared_ptr<CScriptIniFile> CoverageMonsterIni;
		CScriptIniFile* OriginalJobIni = nullptr;
		ALife::_OBJECT_ID JobNpcId = ALife::INVALID_OBJECT_ID;
		xr_string OriginalJobSection;
		xr_string OriginalJobScheme;
		xr_string OriginalGulagName;
		Fvector JobAnchor = {};
		bool FixturePositionInitialized = false;
		u32 FixtureWaitTicks = 0;
		bool FixtureAttempted = false;
		u32 JobWaitTicks = 0;
		u32 JobRetryCount = 0;
		u32 EnduranceCoverageStep = 0;
		u32 EnduranceCoverageWaitTicks = 0;
		ALife::_OBJECT_ID CoverageSnorkId = ALife::INVALID_OBJECT_ID;
		bool CoverageSquadRequested = false;
		bool CoverageDeathRequested = false;
		bool CoverageDeathCallbackObserved = false;
		bool JobOriginalInvulnerable = false;
		bool JobOriginalCanSwitchOffline = false;
		ALife::_OBJECT_ID JobGroupId = ALife::INVALID_OBJECT_ID;
		bool JobGroupCaptured = false;
		bool JobOriginalGroupCanSwitchOffline = false;
		u32 JobOfflineRetryCount = 0;
		bool ResumeProbeAfterRestore = false;
		bool ScriptedJobsActive = false;
		bool ResumeJobsAfterCheckpoint = false;
		bool RestorePending = false;
		bool RestoreFailed = false;
		u32 RestoreWaitTicks = 0;
		bool FinishPending = false;
		bool FinishPassed = false;
		char FinishReason[128] = {};
	};

	class CViewerSessionTicker;
	class IViewerMode;

	class CViewerSession
	{
		friend class CLevelSlotGuard;
		friend void RenderParallelPass(CLevel* level);
		friend class CViewerSessionTicker;
		friend class CViewerSessionManager;
		friend class CViewerEditor;
		friend class CViewerSceneStorage;
		friend class CViewerUpstreamRegression;
		friend bool RenderParallelScene(CViewerSession* session, CLevel* level, CViewerRenderer& target);
	public:
		// All actions arrive as requests (pushed by the window/console commands),
		// drained here once per tick on the primary thread.
		bool PushRequest(const SViewerRequest& request);
		void RequestEditorCommand(EViewerEditorCommand command, const char* argument = nullptr, float value = 0.f);
		u32 PendingRequests() const { return Requests.Pending(); }
		template <typename F>
		u32 DrainRequests(F&& handler) { return Requests.Drain(handler); }
		bool RetryRequestWhileUnavailable(const SViewerRequest& request, bool requireActor = false);
		// The command handler: executes one request. Public so console commands
		// that must run synchronously (autorun) can call it directly.
		void RequestHandler_LevelViewer(const SViewerRequest& request);

		// True once the session's level object exists, is ready, and name matches.
		bool HasLevel() const;
		bool IsActive() const; // fully started (Active state && HasLevel)
		void StartLifecycleTest(const char* args);
		void StartViewerFlowTest(bool menuResizeOnly = false);
		void StartViewerTopBarTest();
		void StartViewerInputIsolationTest(const char* args = nullptr);
#if defined(IXRAY_UNIT_TEST)
		void ValidateInputIsolationRender();
#endif
		void StartViewerSpawnPolicyTest();
		void StartPatrolSoakTest(const char* args);
		void StartSimulationStressTest(const char* args);
		void OpenSavedScenes(const char* folder);
		void DrawSavedScenes();
		CViewerSceneStorage& Scenes() { return SceneBrowser; }
		float FrameDeltaSeconds() const { return TickDeltaSeconds; }
		void UiProbeStart(const char* control, const char* windowName = nullptr, const char* parentControl = nullptr);
		void UiProbeObserve(const char* control, bool activated);
		bool UiProbeActive() const { return Lifecycle.Ui.Active; }
#if defined(IXRAY_UNIT_TEST)
		u32 ResourceUiOpenSectionsForTest() const { return Lifecycle.ResourceUiOpenSections; }
		void UiProbeHover(const char* control);
#endif
		EViewerSessionState State() const { return ViewerState.Session; }
		const SViewerState& GetState() const { return ViewerState; }
		const SViewerPreset& ActivePreset() const { return Preset; }
		u32 Index() const { return SessionIndex; }
		const xr_vector<shared_str>& WeatherCycleNames() const { return AvailableWeatherCycles; }
		CEnvironment* WeatherEnvironment() const { return SessionEnvironment; }
		CWeatherEditorControls& WeatherEditor() { return WeatherControls; }
		shared_str CurrentWeatherCycleForTest() const;
		SViewerWindowState& GetWindowState() { return WindowState; }
		// The session's level object, whichever path drives it (nullptr when idle).
		CLevel* GetLevel() const { return ViewerState.Primary ? (CLevel*)g_pGameLevel : SessionLevel; }
		const CActor* PlayerActor() const { return SessionActor; }
		float ActorMovementDistance() const { return ActorMovementLastDistance; }
		bool ActorMovementPassed() const { return ActorMovementSucceeded; }
		bool ActorMovementInProgress() const { return ActorMovementTimeLeft > -1.f; }
			IRender_interface* SceneRenderer() const { return SessionRender; }
			u32 ViewportDimension() const;
			float ViewportAspect() const { return float(ViewerState.ViewportWidth) / float(std::max(1u, ViewerState.ViewportHeight)); }
			void SetCameraFocus(const Fvector& focus, float distance, float pitch);

		// Status query: the session level's per-resource state when active.
		EResourceState ResourceState(ELevelResource res) const;

		// Projects a world point into viewport pixel coordinates (session-local
		// dimensions for parallel sessions, device dimensions for primary ones).
		bool ProjectWorldPoint(const Fvector& world, Fvector2& out) const;

		// Viewer modes (see ViewerModes.h); mode switching is a request.
		IViewerMode* Mode();
		bool HasGameModalUI() const;

		// Primary thread only: drains requests, pumps the session, refreshes the
		// state snapshot and the overlay stream.
		void Tick();
		// The actual tick body; Tick() wraps it with an SEH guard so a faulting
		// sandbox never takes the process down.
		void TickInternal();

		// Isolated, budget-capped GPU storage for viewer geometry (see ViewerGpuPool.h).
		CViewerGpuPool GpuPool;
		// The parallel-session viewport renderer: draws the session terrain
		// (pool buffers) into its own render target shown in the viewport.
		CViewerRenderer Renderer;

		SViewerState   ViewerState;

	private:
		// Request handlers (one per request type).
		void HandleStart(const SViewerPreset& preset);
		void HandleStop(bool cancelRequests = true);
		bool SpawnSectionNow(const char* section, ALife::_OBJECT_ID* outObjectId = nullptr, const Fvector* position = nullptr);
		bool SpawnActorNow();
		bool SetHudEnabledNow(bool enabled);
		bool VerifyHudNow();
		bool ToggleInventoryNow(const char* state = nullptr);
		bool SetPatrolPathsNow(bool enabled);
		void VerifyPatrolPathsNow(bool expectedLoaded);
		bool SetResourceNow(ELevelResource resource, bool enabled);
		bool SetRenderPassNow(const char* name, bool enabled);
		bool SetWeatherCycleNow(const char* name);
		bool SetWeatherSectionNow(const char* identifier);
		bool SetWeatherTimeFactorNow(float factor);
#if defined(IXRAY_UNIT_TEST)
		bool VerifyRainNow();
#endif
		void RunSpawnTestNow();
		void BeginActorMovementTest(bool backwards = false);
		void UpdateActorMovementTest();
		void RunInContext(const xr_delegate<void()>& work);
		int RunResourceMatrixNow();
		int RunHudIsolationProbeNow();
		void RestoreHudProbeState();

		void UpdateFreeCamera();
		void UploadTerrainToGpuPool();
		bool RebuildRuntimeTerrainScene(CViewerGpuPool& pool);
		// The terrain mesh is also injected into the stock renderer as a runtime
		// terrain scene (one synthetic outdoor sector) so the deferred pass draws
		// it; released on session stop. No-op when none was created.
		void ReleaseRuntimeTerrainScene();
		void ReleaseSessionEnvironment();
			void ReleaseSessionRender();
		void UpdateGameInput();      // forwards game input to the session level
		void UpdateArmActor();       // stock ownership transfer, then slot activation
		void PumpDeferredCmds();     // deferred autorun entries ("@<ticks> <cmd>")
		void RefreshStateSnapshot();
		void RunAutorunOnce();       // $app_data_root$/viewer_autorun.ltx, once
		void PrimaryTestNow(const char* args);
		void VerifyPairNow(int attempt);
		void TickLifecycleTest();
		void TickViewerFlowTest();
		void TickViewerTopBarTest();
		void TickViewerInputIsolationTest();
		void TickViewerSpawnPolicyTest();
		void TickAssetTest();
		void TickPatrolSoakTest();
		void FinishPatrolSoakTest(bool passed, const char* reason);
		void TickSimulationStressTest();
		void FinishSimulationStressTest(bool passed, const char* reason);
		void StartUpstreamRegression();
		void TickUpstreamRegression();
		void WriteSimulationStressCheckpoint();
		bool ReadSimulationStressCheckpoint();
		void ValidateSimulationStressObjects();
		bool StartScriptedJobs();
		bool RestoreScriptedJobs();
		bool TickEnduranceCoverage();
		void UiProbeTick();
		void TickEditorChecks();
		void TickPrimaryGameplayChecks();
		int TickPrimaryNavigationRegression();
		bool VerifyMapAndTaskStorageNow();
		int PreparePrimaryLifetimeProbe(bool requireUnscripted = false);
		void RestorePrimaryLifetimeSwitch();
		bool SpawnPrimaryRegressionNpc();
		int ReconcilePrimaryExistingClientForTest();
		void RestorePrimaryNavigationRegression();
		void TickToolWindowChecks();
		void SetLifecycleStage(SViewerLifecycleTestState::EStage stage);
		void FinishLifecycleTest(bool passed, const char* reason);
		void UpdatePrimaryPause();
		void RestorePrimaryPause();
		bool PrimaryPauseOwned = false;
		bool SetWireframeNow(u32 mode, u16 objectId);
		bool SetInspectorNow(const char* category, bool enabled);

		Fvector AimPointOnTerrain() const;
		CViewerUpstreamRegression UpstreamRegression;
		SViewerLifecycleTestState Lifecycle;
		SViewerFlowTestState FlowTest;
		SViewerTopBarTestState TopBarTest;
		SViewerInputIsolationTestState InputIsolationTest;
		SViewerSpawnPolicyTestState SpawnPolicyTest;
		SViewerPatrolSoakState PatrolSoak;
		SViewerSimulationStressState SimulationStress;
		ALife::_OBJECT_ID PrimaryNpcId = ALife::INVALID_OBJECT_ID;
		ALife::_OBJECT_ID PrimaryAnomalyId = ALife::INVALID_OBJECT_ID;

		SViewerPreset       Preset;
		mutable xr_string   SessionFolder;
		CViewerRequestQueue Requests;
		xr_unique_ptr<IViewerMode> ModeInstance;
		bool                SessionReadyNotified = false;
		bool                CameraInitialized = false;
		bool                AutorunDone = false;
		bool                ActorSpawnAttempted = false;
		bool                SpawnTestPending = false; // queued RunSpawnTest
		CEnvironment*       SessionEnvironment = nullptr;
		CWeatherEditorControls WeatherControls;
		xr_vector<shared_str> AvailableWeatherCycles;
		int                 ScreenshotCountdown = -1; // >=0: fires 'screenshot' this many frames after activation
		u16                 PendingArmWeaponId = u16(-1); // weapon to acquire through the stock pickup event
		u32                 ArmWaitFrames = 0;
		float               ActorMovementTimeLeft = -1.f;
		float               ActorMovementLastDistance = -1.f;
		bool                ActorMovementSucceeded = false;
		Fvector             ActorMovementOrigin = {};
		u16                 ActorMovementKey = SDL_SCANCODE_W;
			u32 PreviousTickMs = 0;
			float TickDeltaSeconds = 0.f;

		class CExclusiveInput final : public IInputReceiver
		{
		public:
			CViewerSession* Owner = nullptr;
			IInputReceiver* Receiver() const;
			bool IR_WantKeyChords() override;
			void IR_OnMousePress(int button) override;
			void IR_OnMouseRelease(int button) override;
			void IR_OnMouseHold(int button) override;
			void IR_OnMouseWheel(int direction) override;
			void IR_OnMouseMove(int x, int y) override;
			void IR_OnMouseStop(int x, int y) override;
			void IR_OnKeyboardPress(int key) override;
			void IR_OnKeyboardRelease(int key) override;
			void IR_OnKeyboardHold(int key) override;
			void IR_GamepadUpdateStick(int id, Fvector2 value) override;
			void IR_GamepadKeyPress(int id) override;
			void IR_GamepadKeyRelease(int id) override;
			void IR_GamepadKeyHold(int id) override;
			void IR_OnGyroscopeMove(Fvector3 value) override;
			void IR_OnTouchpadMove(Fvector2 value) override;
		};
		CExclusiveInput ExclusiveInput;
		void ReleaseExclusiveInput();
		bool CapturedKeys[SDL_SCANCODE_COUNT] = {};
		bool CapturedMouse[3] = {};
		SUICursorState CursorState;

			// Deferred console commands from viewer_autorun.ltx ("@<ticks> <cmd>"),
		// so a test can start a level first and open the viewer afterwards.
		struct SDeferredCmd { char Text[256]; u32 WaitTicks; };
		static constexpr u32 DeferredCapacity = 128;
		SDeferredCmd        DeferredCmds[DeferredCapacity] = {};
		u32                 DeferredCmdCount = 0;
		u32                 DeferredCmdHead = 0;
		class CLevel*       SessionLevel = nullptr;	// owned when parallel; mirrors g_pGameLevel when primary

		// Session-local camera transform for the parallel overlay projection
		// (Device camera matrices are owned by the primary session / menu).
		Fmatrix             ViewerCamFull = {};

		// Session-owned actor globals, lent to the real globals by
		// CLevelSlotGuard for the duration of each session scope (see the guard).
		CActor*             SessionActor = nullptr;
		CActor*             SessionActorSingle = nullptr;
		IGame_Actor*        SessionActorItf = nullptr;

		// Session-owned AI space and physics world (parallel sessions only):
		// the sandbox gets its own AI-map/graph/patrol/cover state and its own
		// ODE world instead of touching the primary session's globals.
		CAI_Space*          SessionAiSpace = nullptr;
		IPHWorld*           SessionPhysicsWorld = nullptr;
		// Session-owned player HUD object: load_default()ed at creation, weapon
		// hud sections load into it on demand through the actor's own logic.
		// Actor code paths reach g_player_hud unconditionally, so a parallel
		// session lends its own instance instead of the primary session's.
		player_hud*         SessionPlayerHud = nullptr;
		struct LevelInspector* SessionInspector = nullptr;
		// Session-owned HUD manager: the renderer's hands pass calls through the
		// global g_hud, so a parallel session lends its own (ctor/dtor save and
		// restore the global around CCustomHUD's self-registration).
		::CHUDManager*    SessionHudManager = nullptr;
		IGame_CustomUI*     SessionGameUI = nullptr;
		Flags32             SessionHudFlags = {};
		CFontPendingQueue   PendingFontQueue;
		// Session-owned spatial databases: the renderer's scene traversal reads
		// the global g_SpatialSpace*, so a parallel session lends its own.
		ISpatial_DB*        SessionSpatial = nullptr;
		ISpatial_DB*        SessionSpatialPhysic = nullptr;
				IRender_interface*  SessionRender = nullptr;
				Sandbox::EmbeddedLevelRegistration EmbeddedResources;

		// Session-local game params (level/single/...): the stock boot menu logic
		// (CGamePersistent::start_logo_intro) reads the global m_game_or_spawn and
		// skips the main menu entirely when it is non-empty, so a parallel session
		// must never write the global. The slot guard lends these to the global
		// only while session code runs (net_Start stages, net_Update, spawn).
		IGame_Persistent::params SessionGameParams;

		// The terrain was injected into the stock renderer as a runtime terrain
		// scene (CreateRuntimeTerrainScene succeeded); the pipeline pass drives
		// the viewport.
		bool                  SessionTerrainScene = false;
		bool                  AutorunOwner = false;
		u32                   SessionIndex = 0;
		SViewerWindowState    WindowState;
		CViewerSceneStorage SceneBrowser;
	};

#include "ViewerSessionManager.h"

	CViewerSession* ViewerSession();
	CViewerSession* ViewerSessionAt(u32 index);
	CViewerSession& EnsureViewerSession(u32 index = CViewerSessionManager::MaxSessions);
	CViewerSession* ViewerSessionForLevel(const CLevel* level);
	void SetViewerSessionManager(CViewerSessionManager& manager);
	void RestoreViewerPrimaryContext();
	void NotifyPrimaryLevelDestroyed(const CLevel* level);
	bool& ViewerSecondWindowVisible();
	bool& ViewerWindowWasVisible();

	// RAII slot lending: gameplay code resolves the level through the global
	// g_pGameLevel/Level() even mid-load, so a parallel session borrows the slot
	// for the duration of its pump/tick/spawn and restores it on scope exit.
	// The same lending covers the actor globals (g_actor/g_actor_single/
	// GActorInterface), the AI space (g_ai_space) and the physics world
	// (GetCurrentPhysicsWorld): a parallel session owns its own instances of each, and the
	// rest of the engine (menu, primary game, HUD update in on_idle) never
	// sees them. Out-of-line in ViewerSession.cpp to keep the heavy AI/physics
	// includes out of this header. The level filesystem alias and current level
	// index are restored on scope exit as well.
	class CLevelSlotGuard
	{
	public:
		CLevelSlotGuard(CViewerSession* session, class CLevel* level, bool primary, bool lockScheduler = true);
		~CLevelSlotGuard();
	private:
		CViewerSession* Session = nullptr;
		CLevel* SlotLevel = nullptr;
		IGame_Level* PrevLevel = nullptr;
		CActor* PrevActor = nullptr;
		CActor* PrevActorSingle = nullptr;
		IGame_Actor* PrevActorItf = nullptr;
		CAI_Space* PrevAiSpace = nullptr;
		CScriptEngine* PrevScriptEngine = nullptr;
		IPHWorld* PrevPhysicsWorld = nullptr;
		player_hud* PrevPlayerHud = nullptr;
		CCustomHUD* PrevHud = nullptr;
		IGame_CustomUI* PrevGameUI = nullptr;
		Flags32 PrevHudFlags = {};
		SUICursorState PrevCursorState;
		ISpatial_DB* PrevSpatial = nullptr;
		ISpatial_DB* PrevSpatialPhysic = nullptr;
		IGame_Persistent::params PrevGameParams = {};
			IGame_ObjectFactory* PrevObjectFactory = nullptr;
		CEnvironment* PrevEnvironment = nullptr;
		CDB::MODEL* PrevSoundEnv = nullptr;
		CDB::MODEL* PrevSoundSom = nullptr;
		CObjectSpace* PrevSoundOccluder = nullptr;
		SoundZoneVector PrevSoundZones;
			IRender_interface* PrevRender = nullptr;
		xr_string PrevLevelAliasAdd;
		xr_string PrevLevelAliasPath;
		bool PrevLevelAliasHasAdd = false;
		u32 PrevLevelCurrent = u32(-1);
		bool Active = false;
		xrCriticalSectionGuard ContextGuard;
	};

	class CPrimaryEditorContextGuard
	{
	public:
		CPrimaryEditorContextGuard();
		~CPrimaryEditorContextGuard() = default;

	private:
		CLevelSlotGuard Slot;
	};

	// ImGui entry points, wired up from RegisterImGuiInGame().
	void RenderViewerWindow();
	void RegisterViewerConsoleCommand();
	// Renders a parallel session's scene with the stock renderer and copies the
	// frame into the viewer's render target (called from CLevel::OnRender when
	// the level is a parallel session). No-op when no parallel session runs.
	void RenderParallelPass(CLevel* level);
	// True while the viewer window is shown (drives whether the pass renders).
	bool ViewerWindowIsVisible();
#if defined(IXRAY_UNIT_TEST)
	void ObserveActiveViewerUiProbe(const char* control, bool activated);
#endif
}
