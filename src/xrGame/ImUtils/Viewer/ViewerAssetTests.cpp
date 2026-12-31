#include "StdAfx.h"
#if defined(IXRAY_UNIT_TEST)
#include "ViewerSession.h"
#include "ViewerEditors.h"
#include "ViewerSceneStorage.h"
#include "../../Level.h"
#include "../../LevelInspector.h"
#include "../../../xrCore/FS_internal.h"

#include <filesystem>

namespace ImUtils::Viewer
{
namespace ViewerAssetTestsDetail
{
bool FileAtLeast(const char* path, u64 bytes)
{
	std::error_code error;
	return std::filesystem::is_regular_file(path, error) && std::filesystem::file_size(path, error) >= bytes && !error;
}

bool ProjectPreviewBounds(const CGameObject& preview, const Fmatrix& full, u32 width, u32 height, Frect& bounds)
{
	if (preview.Visual() == nullptr || width == 0 || height == 0)
	{
		return false;
	}
	bounds.set(flt_max, flt_max, -flt_max, -flt_max);
	const Fbox& box = preview.Visual()->getVisData().box;
	for (u32 corner = 0; corner < 8; ++corner)
	{
		Fvector point = Fvector().set((corner & 1) != 0 ? box.max.x : box.min.x, (corner & 2) != 0 ? box.max.y : box.min.y, (corner & 4) != 0 ? box.max.z : box.min.z);
		preview.XFORM().transform_tiny(point);
		Fvector4 clip;
		full.transform(clip, Fvector4().set(point.x, point.y, point.z, 1.f));
		if (!_valid(clip) || clip.w <= EPS_S)
		{
			return false;
		}
		const float x = (clip.x / clip.w * 0.5f + 0.5f) * width;
		const float y = (0.5f - clip.y / clip.w * 0.5f) * height;
		bounds.x1 = std::min(bounds.x1, x);
		bounds.y1 = std::min(bounds.y1, y);
		bounds.x2 = std::max(bounds.x2, x);
		bounds.y2 = std::max(bounds.y2, y);
	}
	return bounds.x2 > bounds.x1 && bounds.y2 > bounds.y1;
}

bool CountChangedPixels(IRHIRenderTargetView* target, const char* path, u32& changed, string128& bounds, const Frect& region)
{
	changed = 0;
	bounds[0] = 0;
	string_path fullPath;
	FS.update_path(fullPath, "$logs$", path);
	xr_unique_ptr<CFileReader> reader = xr_make_unique<CFileReader>(fullPath);
	if (reader == nullptr || reader->length() < 54)
	{
		if (reader != nullptr)
		{
			reader.reset();
		}
		return false;
	}
	reader->seek(18);
	const u32 width = reader->r_u32();
	const u32 height = reader->r_u32();
	if (width == 0 || height == 0 || reader->length() < 54 + width * height * 3)
	{
		reader.reset();
		return false;
	}
	reader->seek(54);
	const u8* expected = static_cast<const u8*>(reader->pointer());
	xr_vector<u8> pixels;
	pixels.resize(size_t(width) * height * 4);
	u32 actualWidth = 0, actualHeight = 0, pitch = 0;
	if (!GRHI->DevicePtr->ReadRenderTargetPixels(target, pixels.data(), u32(pixels.size()), actualWidth, actualHeight, pitch) || actualWidth != width || actualHeight != height)
	{
		reader.reset();
		return false;
	}
	const u8* topLeft = expected + (height - 1) * width * 3;
	Msg("* [asset-checks] pixel format=%u before=[%u %u %u %u] after=[%u %u %u %u]", u32(target->GetSurface()->GetFormat()), topLeft[0], topLeft[1], topLeft[2], topLeft[3], pixels[0], pixels[1], pixels[2], pixels[3]);
	const u32 firstX = u32(clampr(iFloor(region.x1), 0, int(width - 1)));
	const u32 firstY = u32(clampr(iFloor(region.y1), 0, int(height - 1)));
	const u32 lastX = u32(clampr(iFloor(region.x2) + 1, 0, int(width)));
	const u32 lastY = u32(clampr(iFloor(region.y2) + 1, 0, int(height)));
	if (firstX >= lastX || firstY >= lastY)
	{
		reader.reset();
		return false;
	}
	u32 minX = width, minY = height, maxX = 0, maxY = 0;
	for (u32 y = firstY; y < lastY; ++y)
	{
		for (u32 x = firstX; x < lastX; ++x)
		{
			const u8* before = expected + ((height - 1 - y) * width + x) * 3;
			const u8* after = pixels.data() + y * pitch + x * 4;
			u32 difference = 0;
			for (u32 channel = 0; channel < 3; ++channel)
			{
				difference += before[channel] > after[2 - channel] ? before[channel] - after[2 - channel] : after[2 - channel] - before[channel];
			}
			if (difference <= 24)
			{
				continue;
			}
			++changed;
			minX = std::min(minX, x);
			minY = std::min(minY, y);
			maxX = std::max(maxX, x);
			maxY = std::max(maxY, y);
		}
	}
	if (changed != 0)
	{
		xr_sprintf(bounds, "%u,%u..%u,%u", minX, minY, maxX, maxY);
	}
	reader.reset();
	return true;
}
} // namespace ViewerAssetTestsDetail

void CViewerSession::TickAssetTest()
{
	CLevelSlotGuard slotGuard(this, GetLevel(), ViewerState.Primary);
	SViewerAssetTestState& test = Lifecycle.AssetTest;
	auto advance = [this](EViewerAssetTestStage stage)
	{
		Lifecycle.AssetTest.Stage = stage;
		Lifecycle.AssetTest.Wait = 0;
		Lifecycle.CheckWait = 0;
	};
	auto cleanupFiles = [this]
	{
		if (Lifecycle.AssetTest.ScenePath[0] == 0)
		{
			return;
		}
		std::error_code error;
		std::filesystem::path scene(Lifecycle.AssetTest.ScenePath);
		std::filesystem::remove(scene, error);
		scene.replace_extension(".history");
		std::filesystem::remove(scene, error);
		scene.replace_extension(".bmp");
		std::filesystem::remove(scene, error);
	};
	auto fail = [this, &cleanupFiles](const char* reason)
	{
		cleanupFiles();
		Lifecycle.AssetTest.Stage = EViewerAssetTestStage::Inactive;
		FinishLifecycleTest(false, reason);
	};
	if (++test.Wait > 1800)
	{
		fail("asset preview/scene test timed out");
		return;
	}
	Lifecycle.CheckWait = 0;
	CViewerEditor* editor = dynamic_cast<CViewerEditor*>(Mode());
	if (editor == nullptr)
	{
		fail("asset editor is unavailable");
		return;
	}
	CViewerOgfEditor* ogf = dynamic_cast<CViewerOgfEditor*>(Mode());
	CViewerMaterialEditor* material = dynamic_cast<CViewerMaterialEditor*>(Mode());
	CViewerParticleEditor* particle = dynamic_cast<CViewerParticleEditor*>(Mode());
	const EViewerEditorKind kind = ActivePreset().EditorKind;

	switch (test.Stage)
	{
		case EViewerAssetTestStage::CheckPreview:
		{
			if (!IsActive())
			{
				return;
			}
			if (kind == EViewerEditorKind::OgfPreview || kind == EViewerEditorKind::MaterialEditor)
			{
				if (ogf == nullptr || ogf->ModelCountForTest() < 2 || ogf->PreviewObject(*this) == nullptr || !ogf->PrivateVisualReadyForTest() || !ogf->LightingReadyForTest() || !ogf->SkeletonReadyForTest() ||
					SessionPhysicsWorld != nullptr || ResourceState(ELevelResource::PhysicsWorld) != EResourceState::NotLoaded || ResourceState(ELevelResource::RenderScene) != EResourceState::Ready)
				{
					fail("OGF catalog, default terrain, skeleton/light state or disabled physics is invalid");
					return;
				}
				if (material != nullptr && (material->ShaderCountForTest() == 0 || material->TextureCountForTest() == 0))
				{
					fail("registered shader/texture catalogs are empty");
					return;
				}
				Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "zoom", -1.f);
			}
			else if (particle == nullptr || particle->CatalogCountForTest() == 0 || !particle->PlayingForTest())
			{
				fail("installed particle catalog or live preview is unavailable");
				return;
			}
			else
			{
				const char* Path = "alexmx\\test1_00_old00";
				IParticleDefinition* Definition = SceneRenderer() != nullptr ? SceneRenderer()->find_particle_definition(Path) : nullptr;
				if (Definition != nullptr)
				{
					Msg("* [asset-checks] selecting installed legacy particle '%s': shader=%u texture=%u", Path, u32(Definition->GetShaderName().size()), u32(Definition->GetTextureName().size()));
					if (!particle->LoadEffect(*this, Path) || !particle->PlayingForTest())
					{
						fail("the installed legacy particle could not be selected safely");
						return;
					}
				}
				else
				{
					Msg("* [asset-checks] legacy particle '%s' is not installed; using the deterministic long-metadata fixture", Path);
					if (!particle->LoadMetadataRegressionForTest(*this))
					{
						fail("a real particle stream with long metadata could not be selected safely");
						return;
					}
				}
			}
			ViewerState.InspectorSceneFlags.set(LevelInspector::ESF_DRAW_OBJECTS, false);
			ViewerState.InspectorSkeletonFlags.set(LevelInspector::ESI_BONES | LevelInspector::ESI_BONES_LINKS | LevelInspector::ESI_BONES_VERTS | LevelInspector::ESI_PH_BBOX | LevelInspector::ESI_ACTOR, true);
			SetInspectorNow("selection", true);
			advance(EViewerAssetTestStage::WaitPreview);
			break;
		}
		case EViewerAssetTestStage::WaitPreview:
		{
			if (!IsActive())
			{
				return;
			}
			if (ogf != nullptr && ogf->RenderCallsForTest() == 0)
			{
				if (test.Wait < 120)
				{
					return;
				}
				fail("the OGF visual never reached renderable_Render");
				return;
			}
			if (ogf != nullptr && (SessionInspector == nullptr || SessionInspector->TestSkeletonBonesSubmitted == 0 || SessionInspector->TestSkeletonLinksSubmitted == 0 ||
								   SessionInspector->TestSkeletonVerticesSubmitted == 0 || SessionInspector->TestPhysicsBoundsSubmitted == 0))
			{
				if (test.Wait < 120)
				{
					return;
				}
				fail("selected skeleton overlays did not submit geometry without the Objects flag");
				return;
			}
			if (ogf != nullptr && (!ogf->CameraBoundsValidForTest(*this) || ogf->PreviewBottomForTest() + 0.001f < ogf->PreviewGroundForTest()))
			{
				if (test.Wait < 120)
				{
					return;
				}
				fail("OGF orbit distance or terrain placement escaped its bounds");
				return;
			}
			if (ogf != nullptr && test.Wait == 1)
			{
				CGameObject* preview = ogf->PreviewObject(*this);
				if (preview == nullptr || preview->Visual() == nullptr)
				{
					fail("the OGF visual was lost before the render proof");
					return;
				}
				const vis_data& visual = preview->Visual()->getVisData();
				Fvector center;
				preview->XFORM().transform_tiny(center, visual.sphere.P);
				Fvector forward, right, top, offset;
				forward.setHP(ViewerState.CamYaw, ViewerState.CamPitch);
				right.crossproduct(Fvector().set(0.f, 1.f, 0.f), forward).normalize();
				top.crossproduct(forward, right).normalize();
				offset.sub(center, ViewerState.CamPos);
				Fmatrix view, projection, full;
				view.build_camera_dir(ViewerState.CamPos, forward, top);
				projection.build_projection(deg2rad(Device.fFOV), float(ViewerState.ViewportWidth) / std::max(1u, ViewerState.ViewportHeight), Device.fViewportNear, 1000.f);
				full.mul(projection, view);
				CFrustum frustum;
				frustum.CreateFromMatrix(full, FRUSTUM_P_ALL);
				const bool visible = frustum.testSphere_dirty(center, visual.sphere.R) != fcvNone;
				Msg("* [asset-checks] OGF bounds min=[%.3f %.3f %.3f] max=[%.3f %.3f %.3f] radius=%.3f center=[%.3f %.3f %.3f] camera=[%.3f %.3f %.3f] forward=[%.3f %.3f %.3f] facing=%.3f visible=%d frustum=%d position=[%.3f %.3f %.3f]",
					VPUSH(visual.box.min),
					VPUSH(visual.box.max),
					visual.sphere.R,
					VPUSH(center),
					VPUSH(ViewerState.CamPos),
					VPUSH(forward),
					offset.dotproduct(forward),
					preview->getVisible(),
					visible,
					VPUSH(preview->Position()));
				if (!visible)
				{
					fail("the actual OGF bounds lie outside the viewport camera frustum");
					return;
				}
				if (!ViewerAssetTestsDetail::ProjectPreviewBounds(*preview, full, ViewerState.ViewportWidth, ViewerState.ViewportHeight, test.PreviewScreenBounds))
				{
					fail("the OGF bounds could not be projected into the viewport");
					return;
				}
				const bool submitted = preview->getVisible() && preview->SpatialComponent->node_ptr != nullptr && preview->SpatialComponent->sector != nullptr;
				Msg("* [asset-checks] OGF type=%u shader='%s' texture='%s' submitted=%d node=%p sector=%p roi=[%.1f %.1f %.1f %.1f]", preview->Visual()->getType(), preview->Visual()->getShaderName().c_str(), preview->Visual()->getTextureName().c_str(), submitted, preview->SpatialComponent->node_ptr, preview->SpatialComponent->sector, test.PreviewScreenBounds.x1, test.PreviewScreenBounds.y1, test.PreviewScreenBounds.x2, test.PreviewScreenBounds.y2);
				if (!submitted)
				{
					fail("the OGF is not registered in a visible scene sector");
					return;
				}
			}
			SetInspectorNow("all_off", false);
			if (material != nullptr)
			{
				string128 originalShader;
				xr_strcpy(originalShader, material->CurrentShaderForTest());
				const char* candidate = material->ShaderPathForTest(0);
				const char* path = material->TexturePathForTest(0);
				const auto select = [this, path](const char* shader)
				{
					const xr_string shaderArgument = shader != nullptr ? xr_string("shader ") + shader : xr_string();
					const xr_string textureArgument = path != nullptr ? xr_string("texture ") + path : xr_string();
					return shader != nullptr && path != nullptr &&
						Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, shaderArgument.c_str(), 0.f) &&
						Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, textureArgument.c_str(), 0.f);
				};
				if (originalShader[0] == 0 || candidate == nullptr || path == nullptr || !select(candidate))
				{
					fail("material test fixtures could not be selected");
					return;
				}
				const bool candidateApplied = Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "apply", 0.f);
				if (candidateApplied && material->AppliedSurfaceCountForTest() == 0)
				{
					fail("material Apply reported success without updating a surface");
					return;
				}
				if (!candidateApplied && (material->AppliedSurfaceCountForTest() != 0 || material->MaterialStatusForTest()[0] == 0))
				{
					fail("an incompatible material was rejected without restoring the surface and reporting the reason");
					return;
				}
				if (!candidateApplied && (!select(originalShader) || !Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, "apply", 0.f)))
				{
					fail("the original compatible material could not be restored after an incompatible candidate");
					return;
				}
				if (!material->MaterialMetadataReadyForTest() || material->EditableTextureSlotCountForTest() == 0 || material->AppliedSurfaceCountForTest() == 0 || material->ShaderDescriptionForTest()[0] == 0)
				{
					fail("material metadata or the compatible Apply result is invalid");
					return;
				}
				Msg("* [asset-checks] material candidate='%s' applied=%d restored-shader='%s' texture='%s' editable-slots=%u applied-surfaces=%u", candidate, candidateApplied, originalShader, path, material->EditableTextureSlotCountForTest(), material->AppliedSurfaceCountForTest());
			}
			if (!editor->VerifyMemoryRollbackForTest(*this))
			{
				fail("GPU allocation rollback destroyed the previous terrain or allocator state");
				return;
			}
			Msg("* [asset-checks] catalogs, live preview, skeleton/Selection and camera bounds passed for %s", Mode()->Name());
			if (!CViewerRenderer::DumpRTVToBmp(Renderer.SceneTargetView(), "viewer_asset_preview.bmp"))
			{
				fail("could not capture the actual OGF scene preview");
				return;
			}
			const char* path = ogf != nullptr ? ogf->ModelPathForTest(0) : particle->ParticlePathForTest(*this, 0);
			if (material != nullptr)
				path = material->ShaderPathForTest(0);
			if (path == nullptr)
			{
				fail("no installed asset is available for the tooltip probe");
				return;
			}
			xr_strcpy(test.OriginalModel, path);
			xr_strcpy(test.SelectedModel, ogf != nullptr ? ogf->PreviewPathForTest() : particle->EffectNameForTest());
			test.TooltipPass = 0;
			test.TooltipValue = ogf != nullptr ? ogf->StaticPreviewRendersForTest() : particle->LivePreviewPassesForTest();
			test.TooltipFrames = editor->AssetTooltipFramesForTest();
			const char* title = ogf != nullptr ? "Installed OGF models" : "Installed particle effects";
			if (material != nullptr)
				title = "Registered shaders";
			UiProbeHover(title);
			advance(EViewerAssetTestStage::TooltipNavigate);
			break;
		}
		case EViewerAssetTestStage::TooltipNavigate:
			if (test.Wait == 1 || test.Wait % 120 == 0)
			{
				Msg("* [asset-checks] tooltip navigation control='%s' active=%d rectangle=%d activated=%d material=%d pass=%u", Lifecycle.Ui.Control, Lifecycle.Ui.Active, Lifecycle.Ui.RectangleSeen, Lifecycle.Ui.Activated, material != nullptr, test.TooltipPass);
			}
			if (!Lifecycle.Ui.Activated)
				return;
			if (material != nullptr && test.TooltipPass == 1)
				material->FilterTextureForTest(test.OriginalModel);
			UiProbeHover(test.OriginalModel);
			advance(EViewerAssetTestStage::TooltipWait);
			break;
		case EViewerAssetTestStage::TooltipWait:
		{
			if (test.Wait == 1 || test.Wait % 120 == 0)
			{
				const ImVec2 mouse = ImGui::GetIO().MousePos;
				Msg("* [asset-checks] tooltip wait control='%s' active=%d activated=%d rectangle=%d center=[%.1f %.1f] mouse=[%.1f %.1f] frames=%u/%u static=%u/%u live=%u/%u", Lifecycle.Ui.Control, Lifecycle.Ui.Active, Lifecycle.Ui.Activated, Lifecycle.Ui.RectangleSeen,
					Lifecycle.Ui.Center.x, Lifecycle.Ui.Center.y, mouse.x, mouse.y, editor->AssetTooltipFramesForTest(), test.TooltipFrames,
					ogf != nullptr ? ogf->StaticPreviewRendersForTest() : 0, test.TooltipValue,
					particle != nullptr ? particle->LivePreviewPassesForTest() : 0, test.TooltipValue);
			}
			if (!Lifecycle.Ui.Activated || editor->AssetTooltipFramesForTest() <= test.TooltipFrames)
				return;
			const char* selected = ogf != nullptr ? ogf->PreviewPathForTest() : particle->EffectNameForTest();
			if (0 != _stricmp(selected, test.SelectedModel))
			{
				fail("hovering an asset changed the selected model or effect");
				return;
			}
			if (material != nullptr)
			{
				if (test.TooltipPass == 0)
				{
					if (!material->MaterialMetadataReadyForTest() || material->EditableTextureSlotCountForTest() == 0 || material->ShaderDescriptionForTest()[0] == 0)
						return;
					if (ogf->StaticPreviewRendersForTest() != test.TooltipValue)
					{
						fail("a metadata-only shader tooltip started a scene render");
						return;
					}
				}
				else
				{
					if (!material->TexturePreviewReadyForTest())
						return;
					if (!material->TextureMetadataReadyForTest())
					{
						fail("the DDS preview has no file metadata");
						return;
					}
				}
			}
			else if (ogf != nullptr)
			{
				CViewerRenderer* target = ogf->LatestStaticPreviewForTest();
				if (ogf->StaticPreviewRendersForTest() <= test.TooltipValue || target == nullptr)
					return;
				if (target->ViewportWidth() != AssetPreviewSize || target->ViewportHeight() != AssetPreviewSize)
				{
					fail("the static preview target is not square");
					return;
				}
				if (target->VerifyReadback("viewer_tooltip_static.bmp") <= 0.f)
				{
					fail("the static tooltip has no rendered scene pixels");
					return;
				}
			}
			else
			{
				if (particle->LivePreviewPassesForTest() <= test.TooltipValue || particle->LivePreviewSpritesForTest() == 0)
					return;
				const CViewerRenderer* target = particle->LivePreviewRendererForTest();
				if (target == nullptr || target->ViewportWidth() != AssetPreviewSize || target->ViewportHeight() != AssetPreviewSize)
				{
					fail("the live preview target is not square");
					return;
				}
				if (particle->LivePreviewSubmissionsForTest() == 0 || particle->LivePreviewSuppressedSceneCallsForTest() == 0)
				{
					if (test.Wait < 120)
						return;
					fail("the particle preview was not submitted to its target and suppressed in the ordinary viewport");
					return;
				}
				if (!particle->PlayingForTest())
				{
					fail("the selected particle was lost while its tooltip was rendered");
					return;
				}
				test.TooltipSuppressed = particle->LivePreviewSuppressedSceneCallsForTest();
				if (!test.ParticlePixelCaptured)
				{
					u32 changed = 0;
					string128 bounds;
					const Frect region = {0.f, 0.f, float(AssetPreviewSize), float(AssetPreviewSize)};
					if (particle->LivePreviewTargetForTest() == nullptr || !CViewerRenderer::DumpRTVToBmp(particle->LivePreviewTargetForTest(), "viewer_tooltip_particle.bmp") ||
						!ViewerAssetTestsDetail::CountChangedPixels(particle->LivePreviewTargetForTest(), "viewer_particle_baseline.bmp", changed, bounds, region) || changed < 8)
					{
						fail("the live particle tooltip did not change the scene pixels");
						return;
					}
					test.ParticlePixelCaptured = true;
					Msg("* [asset-checks] live particle pixel proof: %u changed pixels, bounds %s", changed, bounds);
				}
				if (!particle->PreviewBoundsValidForTest())
					return;
				const float MinimumDistance = particle->PreviewBoundsRadiusForTest() / std::sin(deg2rad(Device.fFOV) * 0.5f);
				if (particle->PreviewCameraDistanceForTest() + EPS_L < MinimumDistance)
				{
					fail("the particle camera clips its actual bounds");
					return;
				}
				if (!particle->PreviewCameraLockedForTest())
				{
					fail("the particle camera did not lock after fitting its bounds");
					return;
				}
				if (test.TooltipPass == 0)
				{
					test.ParticleCameraCenter = particle->PreviewBoundsCenterForTest();
					test.ParticleCameraDistance = particle->PreviewCameraDistanceForTest();
					test.ParticleCameraPass = particle->LivePreviewPassesForTest();
					test.TooltipPass = 1;
					return;
				}
				if (particle->LivePreviewPassesForTest() < test.ParticleCameraPass + 3)
					return;
				if (!test.ParticleCameraCenter.similar(particle->PreviewBoundsCenterForTest(), EPS_L) || !fsimilar(test.ParticleCameraDistance, particle->PreviewCameraDistanceForTest()))
				{
					fail("the particle camera moved after its one-time fit");
					return;
				}
				Msg("* [asset-checks] particle framing: target=%ux%u radius=%.3f distance=%.3f locked=1 stable-passes=3", target->ViewportWidth(), target->ViewportHeight(), particle->PreviewBoundsRadiusForTest(), particle->PreviewCameraDistanceForTest());
			}
			test.TooltipValue = ogf != nullptr ? ogf->StaticPreviewRendersForTest() : particle->LivePreviewPassesForTest();
			test.TooltipFrames = editor->AssetTooltipFramesForTest();
			UiProbeHover(nullptr);
			advance(EViewerAssetTestStage::TooltipRehover);
			break;
		}
		case EViewerAssetTestStage::TooltipRehover:
			if (test.Wait < 5)
				return;
			UiProbeHover(test.OriginalModel);
			advance(EViewerAssetTestStage::TooltipCached);
			break;
		case EViewerAssetTestStage::TooltipCached:
		{
			if (!Lifecycle.Ui.Activated || editor->AssetTooltipFramesForTest() <= test.TooltipFrames)
				return;
			const char* selected = ogf != nullptr ? ogf->PreviewPathForTest() : particle->EffectNameForTest();
			if (0 != _stricmp(selected, test.SelectedModel))
			{
				fail("cached tooltip rendering changed the selected asset");
				return;
			}
			if (particle != nullptr && !particle->PlayingForTest())
			{
				fail("cached tooltip rendering stopped the selected particle");
				return;
			}
			if (material != nullptr)
			{
				if (ogf->StaticPreviewRendersForTest() != test.TooltipValue)
				{
					fail("a metadata or DDS-only tooltip started a scene render on rehover");
					return;
				}
			}
			else if (ogf != nullptr)
			{
				if (ogf->StaticPreviewRendersForTest() != test.TooltipValue || ogf->StaticPreviewHitsForTest() == 0)
				{
					fail("a cached OGF was rendered again on the second hover");
					return;
				}
			}
			else if (particle->LivePreviewPassesForTest() <= test.TooltipValue || particle->LivePreviewSpritesForTest() == 0 ||
				particle->LivePreviewSuppressedSceneCallsForTest() <= test.TooltipSuppressed)
			{
				return;
			}
			Msg("* [asset-checks] real tooltip hover: static-renders=%u cache-hits=%u live-passes=%u sprites=%u scene-calls=%u suppressed-main-submits=%u preview-submits=%u -> PASS",
				ogf != nullptr ? ogf->StaticPreviewRendersForTest() : 0,
				ogf != nullptr ? ogf->StaticPreviewHitsForTest() : 0,
				particle != nullptr ? particle->LivePreviewPassesForTest() : 0,
				particle != nullptr ? particle->LivePreviewSpritesForTest() : 0,
				particle != nullptr ? particle->LivePreviewSceneCallsForTest() : 0,
				particle != nullptr ? particle->LivePreviewSuppressedSceneCallsForTest() : 0,
				particle != nullptr ? particle->LivePreviewSubmissionsForTest() : 0);
			if (material != nullptr && test.TooltipPass == 0)
			{
				const char* path = material->TexturePathForTest(0);
				if (path == nullptr)
				{
					fail("no texture is available for the material tooltip probe");
					return;
				}
				test.TooltipPass = 1;
				xr_strcpy(test.OriginalModel, path);
				test.TooltipValue = ogf->StaticPreviewRendersForTest();
				test.TooltipFrames = editor->AssetTooltipFramesForTest();
				UiProbeHover("Registered textures");
				advance(EViewerAssetTestStage::TooltipNavigate);
				break;
			}
			if (material != nullptr)
			{
				const char* original = material->TextureNameForTest(0);
				const char* path = material->TexturePathForTest(0, original);
				if (original == nullptr || path == nullptr)
				{
					fail("an alternate installed texture is required for the material selector probe");
					return;
				}
				xr_strcpy(test.SelectedModel, original);
				xr_strcpy(test.OriginalModel, path);
				test.TooltipValue = material->AppliedSurfaceCountForTest();
				material->FilterTextureForTest(path);
				UiProbeStart("Select material texture");
				advance(EViewerAssetTestStage::OpenTextureSelector);
				break;
			}
			UiProbeHover(nullptr);
			advance(particle != nullptr ? EViewerAssetTestStage::TextureMetadata : EViewerAssetTestStage::VerifyHidden);
			break;
		}
		case EViewerAssetTestStage::TextureMetadata:
		{
			if (test.Wait == 1)
			{
				const char* path = particle->ParticlePathForTest(*this, 0);
				if (path == nullptr || !particle->LoadEffect(*this, path) || !particle->PlayingForTest())
				{
					fail("a particle with a valid texture is required for the metadata hover");
					return;
				}
				UiProbeHover("Texture");
				return;
			}
			if (!Lifecycle.Ui.Activated)
				return;
			if (!particle->TextureMetadataReadyForTest() || !particle->TexturePreviewReadyForTest())
			{
				if (test.Wait < 120)
					return;
				fail("the particle texture field did not load its DDS image and metadata");
				return;
			}
			Msg("* [asset-checks] particle texture hover loaded the image and DDS metadata -> PASS");
			UiProbeStart("Clear texture");
			advance(EViewerAssetTestStage::ClearTexture);
			break;
		}
		case EViewerAssetTestStage::ClearTexture:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			if (test.Wait < 3)
				return;
			if (particle->TextureNameForTest()[0] != 0)
			{
				fail("the separate Particle Clear button did not clear the assigned texture");
				return;
			}
			Msg("* [asset-checks] separate Particle Clear button removed the assigned texture -> PASS");
			advance(EViewerAssetTestStage::SaveScene);
			break;
		}
		case EViewerAssetTestStage::OpenTextureSelector:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			if (!material->TexturePickerOpenForTest())
			{
				fail("Select... did not open the material texture modal");
				return;
			}
			if (test.Wait < 3)
				return;
			UiProbeStart(test.OriginalModel, "Select material texture");
			advance(EViewerAssetTestStage::ChooseModalTexture);
			break;
		}
		case EViewerAssetTestStage::ChooseModalTexture:
		{
			if (!Lifecycle.Ui.Activated)
				return;
			if (test.Wait < 3)
				return;
			const char* chosen = material->TextureNameForTest(0);
			if (material->TexturePickerOpenForTest() || chosen == nullptr || 0 != _stricmp(chosen, test.OriginalModel) || 0 == _stricmp(chosen, test.SelectedModel) || material->AppliedSurfaceCountForTest() != test.TooltipValue)
			{
				fail("modal texture selection did not update the pending base slot without applying the material");
				return;
			}
			Msg("* [asset-checks] modal texture selector changed base slot '%s' -> '%s' before Apply -> PASS", test.SelectedModel, chosen);
			const xr_string argument = xr_string("texture ") + test.SelectedModel;
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::SetParameter, argument.c_str(), 0.f))
			{
				fail("the material texture could not be restored after the modal selector probe");
				return;
			}
			material->FilterTextureForTest("");
			advance(EViewerAssetTestStage::VerifyHidden);
			break;
		}
		case EViewerAssetTestStage::VerifyHidden:
		{
			if (test.Wait < 3)
			{
				return;
			}
			CGameObject* preview = ogf->PreviewObject(*this);
			if (preview == nullptr)
			{
				fail("the preview object disappeared before the pixel comparison");
				return;
			}
			u32 changed = 0;
			string128 bounds;
			const bool captured = CViewerRenderer::DumpRTVToBmp(Renderer.SceneTargetView(), "viewer_asset_preview_hidden.bmp");
			const bool compared = captured && ViewerAssetTestsDetail::CountChangedPixels(Renderer.SceneTargetView(), "viewer_asset_preview.bmp", changed, bounds, test.PreviewScreenBounds);
			preview->setVisible(true);
			preview->spatial_register();
			if (!compared || changed < 8)
			{
				fail("the visible and hidden OGF frames have no distinct model pixels");
				return;
			}
			Msg("* [asset-checks] OGF render proof: %u changed pixels, bounds %s", changed, bounds);
			xr_strcpy(test.OriginalModel, ogf->PreviewPathForTest());
			advance(EViewerAssetTestStage::LoadAlternate);
			break;
		}
		case EViewerAssetTestStage::LoadAlternate:
			if (!ogf->LoadAlternateModelForTest(*this))
			{
				fail("no alternate OGF could be selected from the VFS catalog");
				return;
			}
			advance(EViewerAssetTestStage::WaitAlternate);
			break;
		case EViewerAssetTestStage::WaitAlternate:
			if (0 == _stricmp(test.OriginalModel, ogf->PreviewPathForTest()))
			{
				return;
			}
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::Undo, nullptr, 0.f))
			{
				fail("Undo after adding an OGF failed");
				return;
			}
			advance(EViewerAssetTestStage::UndoAlternate);
			break;
		case EViewerAssetTestStage::UndoAlternate:
			if (0 != _stricmp(test.OriginalModel, ogf->PreviewPathForTest()))
			{
				fail("Undo did not restore the previous OGF");
				return;
			}
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::Redo, nullptr, 0.f))
			{
				fail("Redo after adding an OGF failed");
				return;
			}
			advance(EViewerAssetTestStage::RedoAlternate);
			break;
		case EViewerAssetTestStage::RedoAlternate:
			if (0 == _stricmp(test.OriginalModel, ogf->PreviewPathForTest()) || !ogf->CameraBoundsValidForTest(*this) || ogf->PreviewBottomForTest() + 0.001f < ogf->PreviewGroundForTest())
			{
				if (test.Wait < 120)
					return;
				Msg("! [asset-checks] Redo geometry: expected-other='%s' actual='%s' bottom=%.6f ground=%.6f", test.OriginalModel, ogf->PreviewPathForTest(), ogf->PreviewBottomForTest(), ogf->PreviewGroundForTest());
				fail("Redo did not restore the alternate OGF and its camera/terrain bounds");
				return;
			}
			advance(EViewerAssetTestStage::SaveScene);
			break;
		case EViewerAssetTestStage::SaveScene:
		{
			const char* folder = CViewerSceneStorage::Folder(kind);
			if (ogf != nullptr)
			{
				xr_strcpy(test.OriginalModel, ogf->PreviewPathForTest());
			}
			const xr_string relative = xr_string(folder) + "\\scenes\\_asset_test.scene";
			FS.update_path(test.ScenePath, _app_data_root_, relative.c_str());
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::SaveScene, "_asset_test", 0.f) ||
				!CViewerSceneStorage::ReadPreset(test.ScenePath, Preset, u32(kind)) || !CViewerSceneStorage::HasScenes(kind) ||
				!ViewerAssetTestsDetail::FileAtLeast(test.ScenePath, 32) || editor->History.IsTemporary())
			{
				fail("scene preset or persistent history could not be saved");
				return;
			}
			std::filesystem::path history(test.ScenePath);
			history.replace_extension(".history");
			std::filesystem::path preview(test.ScenePath);
			preview.replace_extension(".bmp");
			if (!ViewerAssetTestsDetail::FileAtLeast(history.string().c_str(), 48) || !ViewerAssetTestsDetail::FileAtLeast(preview.string().c_str(), 54))
			{
				fail("scene history or its actual BMP preview is missing");
				return;
			}
			SViewerRequest restart;
			restart.Type = EViewerRequest::StartSession;
			restart.Preset = Preset;
			restart.Preset.SceneFile = test.ScenePath;
			PushRequest(restart);
			advance(EViewerAssetTestStage::WaitSceneRestore);
			break;
		}
		case EViewerAssetTestStage::WaitSceneRestore:
		{
			if (!IsActive())
			{
				return;
			}
			if (ogf != nullptr && 0 != _stricmp(test.OriginalModel, ogf->PreviewPathForTest()))
			{
				fail("scene restore did not reinstate the saved OGF");
				return;
			}
			if (particle != nullptr && !particle->PlayingForTest())
			{
				fail("scene restore did not restart the particle simulation");
				return;
			}
			if (editor->History.IsTemporary() || !editor->History.CanUndo())
			{
				fail("scene history was not reopened from its persistent file");
				return;
			}
			if (!Mode()->HandleRequest(*this, EViewerEditorCommand::TestHistory, nullptr, 0.f) || editor->History.IsTemporary())
			{
				fail("disk-backed undo/redo changed the persistent scene history ownership");
				return;
			}
			OpenSavedScenes(CViewerSceneStorage::Folder(kind));
			if (!SceneBrowser.PreviewReadyForTest())
			{
				if (test.Wait < 120)
				{
					return;
				}
				fail("saved BMP could not be loaded as an ImGui preview");
				return;
			}
			UiProbeStart("Open selected scene", "Saved scenes");
			advance(EViewerAssetTestStage::WaitSceneModal);
			break;
		}
		case EViewerAssetTestStage::WaitSceneModal:
			if (!Lifecycle.Ui.Activated || !IsActive() || PendingRequests() != 0)
			{
				return;
			}
			if (ogf != nullptr && 0 != _stricmp(test.OriginalModel, ogf->PreviewPathForTest()))
			{
				fail("modal scene selection did not restore the saved OGF");
				return;
			}
			if (GetWindowState().ShowScenePicker || editor->History.IsTemporary())
			{
				fail("modal scene selection retained a modal or temporary history state");
				return;
			}
			advance(EViewerAssetTestStage::Cleanup);
			break;
		case EViewerAssetTestStage::Cleanup:
		{
			cleanupFiles();
			CViewerEditorHistory::DiscardTemporaryFiles();
			const xr_string relative = xr_string(CViewerSceneStorage::Folder(kind)) + "\\history.bin";
			string_path temporary;
			FS.update_path(temporary, _app_data_root_, relative.c_str());
			if (!editor->History.Open(temporary) || editor->History.EntryCount() != 0 || !editor->CommitHistoryForTest("asset test restored"))
			{
				fail("temporary history was not cleared and reopened cleanly");
				return;
			}
			Msg("* [asset-checks] PASS scene, complete history, BMP preview and modal restore for %s", Mode()->Name());
			SViewerRequest restart;
			restart.Type = EViewerRequest::StartSession;
			restart.Preset = ActivePreset();
			restart.Preset.SceneFile.clear();
			restart.Preset.Terrain.Kind = Sandbox::ETerrainKind::Analytic;
			restart.Preset.Terrain.Analytic = Sandbox::EAnalyticPreset::Slope;
			restart.Preset.Terrain.Size = 64.f;
			restart.Preset.Terrain.Cell = 0.25f;
			PushRequest(restart);
			advance(EViewerAssetTestStage::VerifyTerrain);
			break;
		}
		case EViewerAssetTestStage::VerifyTerrain:
		{
			if (!IsActive())
			{
				return;
			}
			const bool terrainReady = ActivePreset().Terrain.Kind == Sandbox::ETerrainKind::Analytic && ActivePreset().Terrain.Analytic == Sandbox::EAnalyticPreset::Slope &&
									  ResourceState(ELevelResource::RenderScene) == EResourceState::Ready;
			const Sandbox::STerrainMesh mesh = Sandbox::BuildTerrainMesh(ActivePreset().Terrain);
			const float extent = mesh.Bounds.max.x - mesh.Bounds.min.x;
			if (!terrainReady || mesh.Verts.size() > 65025 || !fsimilar(extent, ActivePreset().Terrain.Size) || (particle != nullptr && !particle->PlayingForTest()) ||
				(ogf != nullptr && (ogf->PreviewObject(*this) == nullptr || !ogf->CameraBoundsValidForTest(*this) || ogf->PreviewBottomForTest() + 0.001f < ogf->PreviewGroundForTest())))
			{
				if (test.Wait < 120)
				{
					return;
				}
				fail("the selected analytic terrain was not preserved or the preview is outside its bounds");
				return;
			}
			Msg("* [asset-checks] PASS scene, complete history, modal restore and applied analytic terrain for %s", Mode()->Name());
			Lifecycle.AssetTest.Stage = EViewerAssetTestStage::Inactive;
			Lifecycle.CheckIndex = 6;
			Lifecycle.CheckWait = 0;
			break;
		}
		default:
			break;
	}
}
} // namespace ImUtils::Viewer
#endif
