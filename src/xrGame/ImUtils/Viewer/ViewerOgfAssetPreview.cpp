#include "StdAfx.h"
#include "ViewerEditors.h"
#include "ViewerSession.h"
#include "../../Level.h"

namespace ImUtils::Viewer
{
	bool CViewerOgfEditor::BuildStaticRequest(char kind, const char* path, SStaticRequest& request)
	{
		if (path == nullptr || path[0] == 0)
			return false;
		request = {};
		if (kind == 'm')
		{
			request.Model = path;
			request.Key = xr_string("m:") + path;
			return true;
		}
		if ((kind != 's' && kind != 't') || Preview == nullptr)
			return false;
		request.Material = true;
		request.Model = PreviewPath;
		FillStaticMaterial(request);
		if (kind == 's')
			request.Shader = path;
		else
			request.Texture = path;
		request.Key = xr_string(kind == 's' ? "s:" : "t:") + path + "|" + request.Model + "|" + request.Shader + "|" + request.Texture;
		return true;
	}

	bool CViewerOgfEditor::QueueStaticTooltip(char kind, const char* path)
	{
		SStaticRequest request;
		if (!BuildStaticRequest(kind, path, request))
			return false;
		if (FailedStaticKey == request.Key)
			return true;
		if (StaticPreviews.Find(request.Key, Device.dwFrame) != nullptr)
		{
			PendingStatic = {};
			return true;
		}
		PendingStatic = std::move(request);
		return true;
	}

	void CViewerOgfEditor::DrawStaticTooltip(CViewerSession& session, char kind, const char* path)
	{
		MarkAssetTooltip();
		SStaticRequest request;
		if (!BuildStaticRequest(kind, path, request))
		{
			AssetBrowser::DrawScenePreview("Scene preview", nullptr, false, "Select an object before choosing a material.");
			return;
		}
		string_path command;
		if (strlen(path) + 3 > sizeof(command))
		{
			AssetBrowser::DrawScenePreview("Scene preview", nullptr, false, "The asset path is too long for the preview request.");
			return;
		}
		command[0] = kind;
		command[1] = ':';
		xr_strcpy(command + 2, sizeof(command) - 2, path);
		session.RequestEditorCommand(EViewerEditorCommand::ScenePreview, command);
		if (CViewerRenderer* target = StaticPreviews.Find(request.Key, Device.dwFrame); target != nullptr)
		{
			AssetBrowser::DrawScenePreview("Static scene preview", target->ViewSRV(), true, "", ImVec2(float(AssetPreviewSize), float(AssetPreviewSize)));
			ImGui::TextDisabled("Rendered once and cached. Up to %u images are retained.", CViewerStaticPreviewCache::MaxEntries);
			return;
		}
		const bool failed = FailedStaticKey == request.Key;
		AssetBrowser::DrawScenePreview("Scene preview", nullptr, false, failed ? "The asset could not be rendered." : "Rendering preview...");
	}

	CViewerOgfEditor::SOrbitState CViewerOgfEditor::SaveOrbit() const
	{
		SOrbitState state;
		state.Yaw = RotationYaw;
		state.Pitch = RotationPitch;
		state.Changed = RotationChanged;
		state.Initialized = OrbitInitialized;
		state.Left = OrbitLeftDrag;
		state.Right = OrbitRightDrag;
		state.LastInput = LastOrbitInputFrame;
		state.Position = PreviewPosition;
		state.Focus = OrbitFocus;
		state.FocusTarget = OrbitFocusTarget;
		state.Camera = OrbitCameraPosition;
		state.Distance = OrbitDistance;
		state.TargetDistance = OrbitTargetDistance;
		state.MinimumDistance = OrbitMinimumDistance;
		state.Radius = OrbitRadius;
		state.Ground = PreviewGroundHeight;
		return state;
	}

	void CViewerOgfEditor::RestoreOrbit(const SOrbitState& state)
	{
		RotationYaw = state.Yaw;
		RotationPitch = state.Pitch;
		RotationChanged = state.Changed;
		OrbitInitialized = state.Initialized;
		OrbitLeftDrag = state.Left;
		OrbitRightDrag = state.Right;
		LastOrbitInputFrame = state.LastInput;
		PreviewPosition = state.Position;
		OrbitFocus = state.Focus;
		OrbitFocusTarget = state.FocusTarget;
		OrbitCameraPosition = state.Camera;
		OrbitDistance = state.Distance;
		OrbitTargetDistance = state.TargetDistance;
		OrbitMinimumDistance = state.MinimumDistance;
		OrbitRadius = state.Radius;
		PreviewGroundHeight = state.Ground;
	}

	bool CViewerOgfEditor::BeginAssetPreview(CViewerSession& session)
	{
		if (PendingStatic.Key.empty() || StaticRenderActive)
			return false;
		if (StaticPreviews.Find(PendingStatic.Key, Device.dwFrame) != nullptr)
		{
			if (!RequiresAuxiliaryPreview() || StaticPreviews.FindAuxiliary(PendingStatic.Key, Device.dwFrame) != nullptr)
			{
				PendingStatic = {};
				return false;
			}
		}
		ActiveStaticTarget = xr_make_unique<CViewerRenderer>();
		if (!ActiveStaticTarget->Init(AssetPreviewSize, AssetPreviewSize))
		{
			FailedStaticKey = PendingStatic.Key;
			PendingStatic = {};
			ActiveStaticTarget.reset();
			return false;
		}

		CViewerOgfEditor loader;
		if (!loader.ReplacePreview(session, PendingStatic.Model.c_str()))
		{
			FailedStaticKey = PendingStatic.Key;
			PendingStatic = {};
			ActiveStaticTarget.reset();
			return false;
		}

		ActiveStaticKey = PendingStatic.Key;
		StaticRestore.Object = Preview;
		StaticRestore.ObjectVisible = Preview == nullptr || Preview->getVisible();
		StaticRestore.Id = PreviewId;
		xr_strcpy(StaticRestore.Model, PreviewPath);
		xr_strcpy(StaticRestore.Shader, OgfShaderName);
		xr_strcpy(StaticRestore.Texture, OgfTextureName);
		StaticRestore.Orbit = SaveOrbit();
		StaticRestore.CameraPosition = session.ViewerState.CamPos;
		StaticRestore.CameraYaw = session.ViewerState.CamYaw;
		StaticRestore.CameraPitch = session.ViewerState.CamPitch;
		StaticRestore.FreeCamera = session.ViewerState.FreeCamActive;
		StaticRestore.ViewWidth = session.ViewerState.ViewportWidth;
		StaticRestore.ViewHeight = session.ViewerState.ViewportHeight;
		StaticRenderActive = true;
		if (Preview != nullptr)
			Preview->SetSceneVisible(false);
		Preview = loader.Preview;
		PreviewId = loader.PreviewId;
		loader.Preview = nullptr;
		loader.PreviewId = ALife::INVALID_OBJECT_ID;
		xr_strcpy(PreviewPath, PendingStatic.Model.c_str());
		xr_strcpy(OgfShaderName, loader.OgfShaderName);
		xr_strcpy(OgfTextureName, loader.OgfTextureName);
		RotationYaw = -PI_DIV_2;
		RotationPitch = 0.f;
		RotationChanged = false;
		OrbitLeftDrag = false;
		OrbitRightDrag = false;
		OrbitInitialized = false;
		session.ViewerState.ViewportWidth = AssetPreviewSize;
		session.ViewerState.ViewportHeight = AssetPreviewSize;
		TickEditor(session);
		if (!ApplyStaticMaterial(session, PendingStatic))
		{
			EndAssetPreview(session, false);
			return false;
		}
		return true;
	}

	void CViewerOgfEditor::EndAssetPreview(CViewerSession& session, bool rendered)
	{
		if (!StaticRenderActive)
			return;
		RetiredPreview = Preview;
		RetiredPreviewId = PreviewId;
		if (RetiredPreview != nullptr)
			RetiredPreview->SetSceneVisible(false);
		Preview = StaticRestore.Object;
		PreviewId = StaticRestore.Id;
		if (Preview != nullptr)
			Preview->SetSceneVisible(StaticRestore.ObjectVisible);
		xr_strcpy(PreviewPath, StaticRestore.Model);
		xr_strcpy(OgfShaderName, StaticRestore.Shader);
		xr_strcpy(OgfTextureName, StaticRestore.Texture);
		RestoreOrbit(StaticRestore.Orbit);
		session.ViewerState.CamPos = StaticRestore.CameraPosition;
		session.ViewerState.CamYaw = StaticRestore.CameraYaw;
		session.ViewerState.CamPitch = StaticRestore.CameraPitch;
		session.ViewerState.FreeCamActive = StaticRestore.FreeCamera;
		session.ViewerState.ViewportWidth = StaticRestore.ViewWidth;
		session.ViewerState.ViewportHeight = StaticRestore.ViewHeight;
		StaticRenderActive = false;
#if defined(IXRAY_UNIT_TEST)
		PrivateVisualValidated = Preview != nullptr && Preview->Visual() != nullptr;
#endif
		if (rendered && AuxiliaryPreviewSucceeded())
			StaticPreviews.Store(ActiveStaticKey, Device.dwFrame, std::move(ActiveStaticTarget), TakeAuxiliaryPreviewTarget());
		else
			FailedStaticKey = ActiveStaticKey;
		ActiveStaticTarget.reset();
		ActiveStaticKey.clear();
		PendingStatic = {};
		StaticRestore = {};
	}

	void CViewerOgfEditor::ReleaseRetiredPreview(CViewerSession& session)
	{
		if (RetiredPreview == nullptr)
			return;
		CLevel* level = session.GetLevel();
		if (level != nullptr && level->Objects.net_Find(RetiredPreviewId) == RetiredPreview)
		{
			RetiredPreview->Release();
			if (level->Server != nullptr)
				level->Server->FreeID(RetiredPreviewId, 0);
		}
		if (RetiredPreview->IsRegistered() && level != nullptr)
			level->Objects.Destroy(RetiredPreview);
		else
			xr_delete(RetiredPreview);
		RetiredPreview = nullptr;
		RetiredPreviewId = ALife::INVALID_OBJECT_ID;
	}

}
