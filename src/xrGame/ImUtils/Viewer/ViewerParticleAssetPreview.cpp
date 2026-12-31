#include "StdAfx.h"
#include "ViewerEditors.h"
#include "ViewerSession.h"

#include "../../Level.h"
#include "../../GamePersistent.h"
#include "../../../Include/xrRender/RenderVisual.h"

namespace ImUtils::Viewer
{
	namespace ViewerParticleDetail
	{
		void CPreviewParticlesObject::renderable_Render()
		{
			++SceneCalls;
			if (!PreviewRendering)
			{
				++SuppressedSceneCalls;
				return;
			}
			++PreviewSubmissions;
			CParticlesObject::renderable_Render();
		}
	}

	void CViewerParticleEditor::DrawEffectTooltip(CViewerSession& session, const char* path)
	{
		MarkAssetTooltip();
		string_path command;
		if (strlen(path) + 3 > sizeof(command))
		{
			AssetBrowser::DrawScenePreview("Live scene preview", nullptr, false, "The asset path is too long for the preview request.");
			return;
		}
		command[0] = 'p';
		command[1] = ':';
		xr_strcpy(command + 2, sizeof(command) - 2, path);
		session.RequestEditorCommand(EViewerEditorCommand::ScenePreview, command);
		if (PreviewFailed && RequestedEffect == path)
		{
			AssetBrowser::DrawScenePreview("Live scene preview", nullptr, false, "This effect cannot be simulated.");
			return;
		}
		if (PreviewEffect == nullptr || RequestedEffect != path || !PreviewRenderer.IsReady())
		{
			AssetBrowser::DrawScenePreview("Live scene preview", nullptr, false, "Starting particle simulation...");
			return;
		}
		AssetBrowser::DrawScenePreview("Live scene preview", PreviewRenderer.ViewSRV(), true, "", ImVec2(float(AssetPreviewSize), float(AssetPreviewSize)));
		ImGui::TextDisabled("Live simulation while hovered; sprites: %u", PreviewEffect->GetSpriteCount());
	}

#if defined(IXRAY_UNIT_TEST)
	const char* CViewerParticleEditor::ParticlePathForTest(CViewerSession& session, u32 index) const
	{
		if (session.SceneRenderer() == nullptr)
			return nullptr;
		for (u32 current = index; current < ParticleBrowser.Count(); ++current)
		{
			const char* path = ParticleBrowser.Path(current);
			IParticleDefinition* definition = path != nullptr ? session.SceneRenderer()->find_particle_definition(path) : nullptr;
			float rate = 0.f;
			if (definition == nullptr || definition->GetCompiledActionBytes() == 0 || !definition->GetSourceRate(rate) || rate <= 0.f || definition->GetMaxParticles() < 16)
				continue;
			const shared_str shader = definition->GetShaderName();
			if (strstr(path, "distort") != nullptr || (shader.size() != 0 && strstr(shader.c_str(), "distort") != nullptr))
				continue;
			const shared_str texture = definition->GetTextureName();
			string_path resolved;
			if (texture.size() == 0 || (!FS.exist(resolved, _game_textures_, texture.c_str(), ".dds") && !FS.exist(resolved, _game_textures_, texture.c_str())))
				continue;
			return path;
		}
		return nullptr;
	}

	bool CViewerParticleEditor::LoadMetadataRegressionForTest(CViewerSession& session)
	{
		const char* SourceName = ParticlePathForTest(session, 0);
		IParticleDefinition* Source = SourceName != nullptr ? session.SceneRenderer()->find_particle_definition(SourceName) : nullptr;
		if (Source == nullptr)
			return false;
		CMemoryWriter Stream;
		Source->Save(Stream);
		IReader Reader(Stream.pointer(), Stream.size());
		IParticleDefinition* Clone = ViewerParticleDetail::LoadDefinition(session, Reader);
		if (Clone == nullptr)
			return false;
		xr_string LongShader;
		LongShader.assign(160, 's');
		xr_string LongTexture;
		LongTexture.assign(300, 't');
		Clone->SetSprite(LongShader.c_str(), LongTexture.c_str());
		string_path Path;
		FS.update_path(Path, _app_data_root_, "particle_editor\\metadata_regression.pe");
		IWriter* Writer = FS.w_open(Path);
		if (Writer == nullptr)
		{
			session.SceneRenderer()->destroy_particle_definition(Clone);
			return false;
		}
		Clone->Save(*Writer);
		FS.w_close(Writer, true);
		session.SceneRenderer()->destroy_particle_definition(Clone);
		Msg("* [asset-checks] loading a real particle stream with shader=%u texture=%u", u32(LongShader.size()), u32(LongTexture.size()));
		const xr_string OriginalEffect = EffectName;
		const bool Loaded = LoadEffect(session, "metadata_regression");
		const bool MetadataPreserved = ShaderName == LongShader && TextureName == LongTexture;
		FS.file_delete(Path);
		const bool Restored = LoadEffect(session, OriginalEffect.c_str());
		Msg("* [asset-checks] long metadata loaded=%d preserved=%d restored-effect=%d playing=%d", Loaded, MetadataPreserved, Restored, PlayingForTest());
		return Loaded && MetadataPreserved && Restored && PlayingForTest();
	}
#endif

	bool CViewerParticleEditor::CreatePreviewEffect(CViewerSession& session)
	{
		if (PreviewEffect != nullptr)
			return true;
		if (PreviewFailed || RequestedEffect.empty() || session.SceneRenderer() == nullptr || session.GetLevel() == nullptr)
			return false;
		IParticleDefinition* source = session.SceneRenderer()->find_particle_definition(RequestedEffect.c_str());
		if (source == nullptr)
		{
			PreviewFailed = true;
			return false;
		}
		CMemoryWriter stream;
		source->Save(stream);
		IReader reader(stream.pointer(), stream.size());
		PreviewDefinition = ViewerParticleDetail::LoadDefinition(session, reader);
		if (PreviewDefinition == nullptr)
		{
			PreviewFailed = true;
			return false;
		}
		PreviewDefinition->SetMaxParticles(std::min(PreviewDefinition->GetMaxParticles(), 512));
		PreviewDefinition->CreateShader();
		PreviewEffect = xr_make_shared<ViewerParticleDetail::CPreviewParticlesObject>();
		PreviewEffect->renderable.visual = session.SceneRenderer()->model_CreateParticleDefinition(PreviewDefinition);
		PreviewEffect->LevelContext = {session.GetLevel(), session.GetLevel()->Services.Spatial};
		IParticleCustom* visual = PreviewEffect->renderable.visual != nullptr ? PreviewEffect->renderable.visual->dcast_ParticleCustom() : nullptr;
		if (visual == nullptr)
		{
			StopPreviewEffect(session);
			PreviewFailed = true;
			return false;
		}
		visual->SetLevelContext(PreviewEffect->LevelContext);
		PreviewEffect->m_bLooped = true;
		PreviewEffect->m_iLifeTime = 0;
		Fmatrix transform;
		transform.translate(0.f, 1.5f, 0.f);
		PreviewEffect->SetXFORM(transform);
		PreviewEffect->SetScale(2.f);
		GamePersistent().ps_active_deffer.push_back(PreviewEffect);
		PreviewEffect->Play(false);
#if defined(IXRAY_UNIT_TEST)
		const vis_data& bounds = PreviewEffect->renderable.visual->getVisData();
		Msg("* Particle tooltip: '%s' playing=%d sprites=%u type=%u radius=%.4f spatial=%u node=%p shader='%s' texture='%s'", RequestedEffect.c_str(), PreviewEffect->IsPlaying(), PreviewEffect->GetSpriteCount(),
			PreviewEffect->renderable.visual->getType(), bounds.sphere.R, u32(PreviewEffect->SpatialComponent->type), PreviewEffect->SpatialComponent->node_ptr,
			PreviewDefinition->GetShaderName().c_str(), PreviewDefinition->GetTextureName().c_str());
#endif
		return true;
	}

	void CViewerParticleEditor::StopPreviewEffect(CViewerSession& session)
	{
		if (PreviewEffect != nullptr)
		{
			PreviewEffect->Stop(false);
			PreviewEffect->Destroy();
			GamePersistent().ps_active.erase(std::remove(GamePersistent().ps_active.begin(), GamePersistent().ps_active.end(), PreviewEffect), GamePersistent().ps_active.end());
			GamePersistent().ps_active_deffer.erase(std::remove(GamePersistent().ps_active_deffer.begin(), GamePersistent().ps_active_deffer.end(), PreviewEffect), GamePersistent().ps_active_deffer.end());
			GamePersistent().ps_needtoplay.erase(std::remove(GamePersistent().ps_needtoplay.begin(), GamePersistent().ps_needtoplay.end(), PreviewEffect), GamePersistent().ps_needtoplay.end());
			if (session.SceneRenderer() != nullptr && PreviewEffect->renderable.visual != nullptr)
				session.SceneRenderer()->model_Delete(PreviewEffect->renderable.visual);
			PreviewEffect.reset();
		}
		if (PreviewDefinition != nullptr && session.SceneRenderer() != nullptr)
			session.SceneRenderer()->destroy_particle_definition(PreviewDefinition);
		PreviewDefinition = nullptr;
		HiddenEffectVisual = nullptr;
		PreviewBoundsValid = false;
		PreviewBoundsRadius = 1.f;
		PreviewCameraDistance = 0.f;
		PreviewBoundsCenter = {0.f, 1.5f, 0.f};
		PreviewCameraLocked = false;
#if defined(IXRAY_UNIT_TEST)
		BaselineCamera = {};
#endif
	}

	void CViewerParticleEditor::FocusPreviewCamera(CViewerSession& session)
	{
		if (PreviewCameraLocked)
		{
			PreviewBoundsValid = true;
			session.SetCameraFocus(PreviewBoundsCenter, PreviewCameraDistance, -0.2f);
			return;
		}
		Fvector Center = {0.f, 1.5f, 0.f};
		PreviewBoundsRadius = 1.f;
		PreviewBoundsValid = false;
		if (PreviewEffect != nullptr && PreviewEffect->GetSpriteCount() != 0)
		{
			const vis_data& Bounds = PreviewEffect->renderable.visual->getVisData();
			if (_valid(Bounds.sphere.P) && _valid(Bounds.sphere.R) && Bounds.sphere.R > EPS_L)
			{
				PreviewBoundsRadius = Bounds.sphere.R;
				PreviewEffect->XFORM().transform_tiny(Center, Bounds.sphere.P);
				PreviewBoundsValid = _valid(Center);
			}
		}
		const float HalfFovY = deg2rad(Device.fFOV) * 0.5f;
		const float HalfFovX = std::atan(std::tan(HalfFovY) * session.ViewportAspect());
		const float HalfFov = std::max(deg2rad(1.f), std::min(HalfFovX, HalfFovY));
		PreviewCameraDistance = PreviewBoundsRadius * 1.2f / std::sin(HalfFov);
		PreviewCameraDistance = std::max(PreviewCameraDistance, PreviewBoundsRadius + Device.fViewportNear * 2.f);
		if (PreviewBoundsValid)
		{
			PreviewBoundsCenter = Center;
			PreviewCameraLocked = true;
		}
		session.SetCameraFocus(Center, PreviewCameraDistance, -0.2f);
#if defined(IXRAY_UNIT_TEST)
		if (PreviewBoundsValid && PreviewPasses % 5 == 0 && !PreviewNeedBaseline && !BaselineCamera.Valid)
		{
			Msg("* Particle tooltip camera: center=[%.3f %.3f %.3f] position=[%.3f %.3f %.3f] radius=%.3f distance=%.3f", VPUSH(Center), VPUSH(session.ViewerState.CamPos), PreviewBoundsRadius, PreviewCameraDistance);
		}
#endif
	}

	bool CViewerParticleEditor::BeginAssetPreview(CViewerSession& session)
	{
		if (RequestedEffect.empty() || PreviewFailed)
			return false;
		if (!PreviewRenderer.IsReady() && !PreviewRenderer.Init(AssetPreviewSize, AssetPreviewSize))
			return false;
		if (!CreatePreviewEffect(session))
			return false;
#if defined(IXRAY_UNIT_TEST)
		PreviewEffect->SetPreviewRendering(!PreviewNeedBaseline);
#else
		PreviewEffect->SetPreviewRendering(true);
#endif
		if (Effect != nullptr)
		{
			HiddenEffectVisual = Effect->renderable.visual;
			Effect->renderable.visual = nullptr;
		}
		PreviewCamera.Position = session.ViewerState.CamPos;
		PreviewCamera.Yaw = session.ViewerState.CamYaw;
		PreviewCamera.Pitch = session.ViewerState.CamPitch;
		PreviewCamera.Width = session.ViewerState.ViewportWidth;
		PreviewCamera.Height = session.ViewerState.ViewportHeight;
		PreviewCamera.FreeCamera = session.ViewerState.FreeCamActive;
		PreviewCamera.Valid = true;
		session.ViewerState.ViewportWidth = AssetPreviewSize;
		session.ViewerState.ViewportHeight = AssetPreviewSize;
		FocusPreviewCamera(session);
#if defined(IXRAY_UNIT_TEST)
		if (!PreviewNeedBaseline && BaselineCamera.Valid)
		{
			session.ViewerState.CamPos = BaselineCamera.Position;
			session.ViewerState.CamYaw = BaselineCamera.Yaw;
			session.ViewerState.CamPitch = BaselineCamera.Pitch;
			session.ViewerState.FreeCamActive = BaselineCamera.FreeCamera;
			PreviewBoundsValid = false;
			BaselineCamera.Valid = PreviewEffect->GetSpriteCount() == 0;
		}
#endif
		return true;
	}

	void CViewerParticleEditor::EndAssetPreview(CViewerSession& session, bool rendered)
	{
		if (PreviewEffect != nullptr)
			PreviewEffect->SetPreviewRendering(false);
#if defined(IXRAY_UNIT_TEST)
		if (PreviewNeedBaseline)
		{
			BaselineCamera.Position = session.ViewerState.CamPos;
			BaselineCamera.Yaw = session.ViewerState.CamYaw;
			BaselineCamera.Pitch = session.ViewerState.CamPitch;
			BaselineCamera.Width = session.ViewerState.ViewportWidth;
			BaselineCamera.Height = session.ViewerState.ViewportHeight;
			BaselineCamera.FreeCamera = session.ViewerState.FreeCamActive;
			BaselineCamera.Valid = true;
		}
#endif
		if (Effect != nullptr && HiddenEffectVisual != nullptr)
			Effect->renderable.visual = HiddenEffectVisual;
		HiddenEffectVisual = nullptr;
		if (PreviewCamera.Valid)
		{
			session.ViewerState.CamPos = PreviewCamera.Position;
			session.ViewerState.CamYaw = PreviewCamera.Yaw;
			session.ViewerState.CamPitch = PreviewCamera.Pitch;
			session.ViewerState.ViewportWidth = PreviewCamera.Width;
			session.ViewerState.ViewportHeight = PreviewCamera.Height;
			session.ViewerState.FreeCamActive = PreviewCamera.FreeCamera;
			PreviewCamera.Valid = false;
		}
#if defined(IXRAY_UNIT_TEST)
		if (PreviewNeedBaseline)
		{
			CViewerRenderer::DumpRTVToBmp(PreviewRenderer.SceneTargetView(), "viewer_particle_baseline.bmp");
			PreviewNeedBaseline = false;
			return;
		}
#endif
		if (rendered)
			++PreviewPasses;
	}
}
