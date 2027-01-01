#include "StdAfx.h"
#include "ViewerEditors.h"
#include "ViewerSession.h"

#include "../../Level.h"
#include "../../xrServer.h"
#include "../../GamePersistent.h"
#include "../../../xrServerEntities/xrServer_Objects_ALife.h"
#include "../../../xrServerEntities/clsid_game.h"
#include "../../../xrEngine/xr_input.h"
#include "../../../xrEngine/Fmesh.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../ai_space.h"
#include "../../level_graph.h"
#include "../../ai/stalker/ai_stalker.h"
#include "../../stalker_movement_manager_smart_cover.h"
#include "../../ai_monster_space.h"
#include "../../detail_path_manager.h"

namespace ImUtils::Viewer
{
	namespace ViewerEditorsDetail
	{
		template <typename T>
		xr_unique_ptr<IViewerMode> MakeViewerMode()
		{
			return xr_unique_ptr<IViewerMode>(static_cast<IViewerMode*>(xr_make_unique<T>().release()));
		}
	}

	bool CViewerPreviewObject::Spawn(CSE_ALifeDynamicObjectVisual& description, CLevel& level)
	{
		CLS_ID = CLSID_SCRIPT_OBJECT;
		Registered = level.Objects.RegisterExternal(*this);
		if (!Registered)
			return false;
		if (!net_Spawn(&description))
		{
			setDestroy(true);
			net_Destroy();
			return false;
		}
		Spawned = true;
		setVisible(true);
		return true;
	}

	void CViewerPreviewObject::Release()
	{
		if (!Spawned)
			return;
		setDestroy(true);
		net_Destroy();
		Spawned = false;
	}

	CGameObject* CViewerOgfEditor::PreviewObject(CViewerSession& session) const
	{
		CObject* object = session.GetLevel() != nullptr ? session.GetLevel()->Objects.net_Find(PreviewId) : nullptr;
		return object != nullptr ? object->cast_game_object() : nullptr;
	}

	void CViewerOgfEditor::OnEnter(CViewerSession& session)
	{
		ModelBrowser.Refresh(nullptr);
		CViewerEditor::OnEnter(session);
	}

	void CViewerOgfEditor::Configure(SViewerPreset& preset)
	{
		CViewerEditor::Configure(preset);
		preset.Resources.zero();
		preset.Resources.set(u32(ELevelResource::LevelConfig) | u32(ELevelResource::RenderScene) | u32(ELevelResource::Collision) | u32(ELevelResource::SoundEnv), true);
	}

	void CViewerOgfEditor::OnSessionReady(CViewerSession& session)
	{
		ModelBrowser.Refresh(session.SceneRenderer());
		OrbitInitialized = false;
		CenterCamera(session, Fvector().set(0.f, 1.f, 0.f), 2.5f);
		const bool restored = RestoreLatest(session);
		if (!restored || Preview == nullptr)
		{
			if (restored)
				Msg("! %s: the saved preview is unavailable; using the active game's configured model", Name());
			const char* visual = pSettings->read_if_exists<str_c>("wpn_ak74", "visual", nullptr);
			LoadPreview(session, visual != nullptr ? visual : PreviewPath);
		}
	}

	void CViewerOgfEditor::OnExit(CViewerSession& session)
	{
		PendingStatic = {};
		FailedStaticKey.clear();
		ActiveStaticTarget.reset();
		StaticPreviews.Clear();
		ReleaseRetiredPreview(session);
		ReleasePreview(session);
		CViewerEditor::OnExit(session);
	}

	bool CViewerOgfEditor::CanSimulate() const
	{
		IRenderVisual* visual = Preview != nullptr ? Preview->Visual() : nullptr;
		IKinematicsAnimated* animated = visual != nullptr ? visual->dcast_PKinematicsAnimated() : nullptr;
		if (animated == nullptr)
			return false;
		for (u16 slot = 0; slot < animated->LL_MotionsSlotCount(); ++slot)
		{
			const MotionDefVec* definitions = animated->LL_MotionsSlot(slot).motion_defs();
			if (definitions != nullptr && !definitions->empty())
				return true;
		}
		return false;
	}

	float CViewerOgfEditor::AnimationTimeForTest() const
	{
		IRenderVisual* visual = Preview != nullptr ? Preview->Visual() : nullptr;
		IKinematicsAnimated* animated = visual != nullptr ? visual->dcast_PKinematicsAnimated() : nullptr;
		if (!AnimationPlaying || animated == nullptr || AnimationPartition == BI_NONE || animated->LL_PartBlendsCount(AnimationPartition) == 0)
			return -1.f;
		const CBlend* blend = animated->LL_PartBlend(AnimationPartition, 0);
		return blend != nullptr ? blend->timeCurrent : -1.f;
	}

	void CViewerOgfEditor::SetSimulating(CViewerSession& session, bool enabled)
	{
		IRenderVisual* visual = Preview != nullptr ? Preview->Visual() : nullptr;
		IKinematicsAnimated* animated = visual != nullptr ? visual->dcast_PKinematicsAnimated() : nullptr;
		if (animated == nullptr)
		{
			AnimationPlaying = false;
			return;
		}
		if (!enabled)
		{
			if (AnimationAllParts)
			{
				for (u32 part = 0; part < MAX_PARTS; ++part)
					animated->LL_CloseCycle(u16(part));
			}
			else if (AnimationPartition != BI_NONE)
				animated->LL_CloseCycle(AnimationPartition);
			AnimationPartition = BI_NONE;
			AnimationAllParts = false;
			AnimationPlaying = false;
			return;
		}
		MotionID motion = AnimationMotionName[0] != 0 ? animated->ID_Cycle_Safe(AnimationMotionName) : MotionID();
		CMotionDef* definition = motion.valid() && motion.slot < animated->LL_MotionsSlotCount() ? animated->LL_MotionsSlot(motion.slot).motion_def(motion.idx) : nullptr;
		if (definition == nullptr)
		{
			for (u16 slot = 0; slot < animated->LL_MotionsSlotCount(); ++slot)
			{
				definition = animated->LL_MotionsSlot(slot).motion_def(0);
				if (definition != nullptr)
				{
					motion = MotionID(slot, 0);
					break;
				}
			}
		}
		if (definition == nullptr)
		{
			Msg("! %s: no playable animation in '%s'", Name(), PreviewPath);
			AnimationPlaying = false;
			return;
		}
		AnimationAllParts = definition->bone_or_part == BI_NONE;
		AnimationPartition = definition->bone_or_part;
		AnimationMotion = motion;
		animated->LL_PlayCycle(AnimationPartition, motion, false, 0.1f, 0.1f, 1.f, false, nullptr, nullptr, 0);
		if (AnimationAllParts)
		{
			for (u32 part = 0; part < MAX_PARTS; ++part)
			{
				if (animated->LL_PartBlendsCount(u16(part)) != 0)
				{
					AnimationPartition = u16(part);
					break;
				}
			}
		}
		AnimationPlaying = AnimationPartition != BI_NONE && animated->LL_PartBlendsCount(AnimationPartition) != 0;
		if (!AnimationPlaying)
		{
			Msg("! %s: motion %u/%u created no blends in '%s'", Name(), motion.slot, motion.idx, PreviewPath);
			AnimationPartition = BI_NONE;
			AnimationAllParts = false;
		}
	}

	void CViewerOgfEditor::DrawTopBarActions(CViewerSession& session)
	{
		const bool resetRotation = ImGui::MenuItem("Reset rotation");
		session.UiProbeObserve("Reset rotation", resetRotation);
		if (resetRotation)
			session.RequestEditorCommand(EViewerEditorCommand::Reset, "rotation");
		if (session.ActivePreset().EditorKind == EViewerEditorKind::MaterialEditor)
		{
			const bool apply = ImGui::MenuItem("Apply material");
			session.UiProbeObserve("Apply", apply);
			if (apply)
				session.RequestEditorCommand(EViewerEditorCommand::SetParameter, "apply");
			const bool restore = ImGui::MenuItem("Restore original material");
			session.UiProbeObserve("Restore original material", restore);
			if (restore)
				session.RequestEditorCommand(EViewerEditorCommand::Reset, "material");
		}
	}

	void CViewerOgfEditor::ReleasePreview(CViewerSession& session)
	{
		SetSimulating(session, false);
#if defined(IXRAY_UNIT_TEST)
		PrivateVisualValidated = false;
#endif
		CLevel* level = session.GetLevel();
		if (Preview != nullptr && level != nullptr && level->Objects.net_Find(PreviewId) == Preview)
		{
			Preview->Release();
			if (level->Server != nullptr)
				level->Server->FreeID(PreviewId, 0);
		}
		if (Preview != nullptr)
		{
			if (Preview->IsRegistered() && level != nullptr)
				level->Objects.Destroy(Preview);
			else
				xr_delete(Preview);
			Preview = nullptr;
		}
		PreviewId = ALife::INVALID_OBJECT_ID;
	}

	bool CViewerOgfEditor::ReplacePreview(CViewerSession& session, const char* path)
	{
		if (!session.IsActive() || session.SceneRenderer() == nullptr || path == nullptr || path[0] == 0)
			return false;
		CLevel* level = session.GetLevel();
		if (level->Server == nullptr)
			return false;
		string_path modelPath;
		xr_strcpy(modelPath, path);
		if (strext(modelPath) == nullptr)
			xr_strcat(modelPath, ".ogf");

		IReader* reader = FS.r_open(modelPath);
		if (reader == nullptr)
		{
			string_path resolved;
			if (FS.exist(resolved, _game_meshes_, modelPath))
				reader = FS.r_open(resolved);
		}
		if (reader == nullptr)
		{
			Msg("! %s: model '%s' is missing", Name(), modelPath);
			return false;
		}
		ogf_header header = {};
		const bool valid = reader->r_chunk_safe(OGF_HEADER, &header, sizeof(header)) && header.format_version == xrOGF_FormatVersion;
		if (reader->find_chunk(OGF_TEXTURE))
		{
			reader->r_stringZ(OgfTextureName, sizeof(OgfTextureName));
			reader->r_stringZ(OgfShaderName, sizeof(OgfShaderName));
		}
		else
		{
			OgfTextureName[0] = 0;
			OgfShaderName[0] = 0;
		}
		FS.r_close(reader);
		if (!valid)
		{
			Msg("! %s: model '%s' has an invalid OGF header", Name(), modelPath);
			return false;
		}

		ReleasePreview(session);
		CSE_Abstract* entity = F_entity_Create("script_object");
		CSE_ALifeDynamicObjectVisual* description = entity != nullptr ? dynamic_cast<CSE_ALifeDynamicObjectVisual*>(entity) : nullptr;
		if (description == nullptr)
		{
			if (entity != nullptr)
				F_entity_Destroy(entity);
			Msg("! %s: the stock visual entity type is unavailable", Name());
			return false;
		}
		description->ID = level->Server->PerformIDgen(ALife::INVALID_OBJECT_ID);
		description->o_Position.set(0.f, 1.f, 0.f);
		description->s_flags.set(M_SPAWN_OBJECT_LOCAL, true);
		description->set_name_replace("");
		description->m_ini_string = "";
		description->m_wVersion = SPAWN_VERSION;
		description->visual_name = modelPath;
		Preview = new CViewerPreviewObject();
		if (!Preview->Spawn(*description, *level))
		{
			Msg("! %s: cannot spawn model '%s'", Name(), modelPath);
			ReleasePreview(session);
			level->Server->FreeID(description->ID, 0);
			F_entity_Destroy(entity);
			return false;
		}
		PreviewId = description->ID;
		IRenderVisual* original = Preview->Visual();
		IRenderVisual* duplicate = original != nullptr ? session.SceneRenderer()->model_Duplicate(original) : nullptr;
		if (duplicate == nullptr)
		{
			Msg("! %s: cannot duplicate the model's visual", Name());
			ReleasePreview(session);
			F_entity_Destroy(entity);
			return false;
		}
#if defined(IXRAY_UNIT_TEST)
		const bool distinctVisual = original != duplicate;
#endif
		session.SceneRenderer()->model_Delete(original);
		Preview->renderable.visual = duplicate;
		Preview->OnChangeVisual();
		if (IKinematics* skeleton = duplicate->dcast_PKinematics())
		{
			skeleton->LL_RestoreShader();
		}
		else
		{
			duplicate->restore_shader();
		}
		F_entity_Destroy(entity);
		xr_strcpy(PreviewPath, modelPath);
		OrbitInitialized = false;
		Preview->renderable_ROS();
		UpdateOrbitCamera(session);
		Preview->spatial_move();
#if defined(IXRAY_UNIT_TEST)
		PrivateVisualValidated = distinctVisual && Preview->Visual() == duplicate;
#endif
		Msg("* %s: loaded '%s' (id %u), private visual", Name(), PreviewPath, PreviewId);
		return true;
	}

	bool CViewerOgfEditor::LoadPreview(CViewerSession& session, const char* path)
	{
		if (!ReplacePreview(session, path))
			return false;
		return CommitHistory("load model");
	}

	void CViewerOgfEditor::UpdateOrbitCamera(CViewerSession& session)
	{
		CGameObject* object = PreviewObject(session);
		if (object == nullptr || object->Visual() == nullptr)
			return;
		const vis_data& visual = object->Visual()->getVisData();
		Fvector localCenter, halfSize;
		visual.box.get_CD(localCenter, halfSize);
		OrbitRadius = std::max(0.05f, std::max(visual.sphere.R, halfSize.magnitude()));
		OrbitMinimumDistance = OrbitRadius + std::max(0.1f, Device.fViewportNear * 4.f);
		if (!OrbitInitialized)
		{
			PreviewGroundHeight = Sandbox::SampleHeight(session.ActivePreset().Terrain, 0.f, 0.f);
			collide::rq_result hit;
			if (session.GetLevel()->GetResourceState(ELevelResource::Collision) == EResourceState::Ready &&
				session.GetLevel()->ObjectSpace.RayPick(Fvector().set(0.f, PreviewGroundHeight + 1000.f, 0.f), Fvector().set(0.f, -1.f, 0.f), 2000.f, collide::rqtStatic, hit, nullptr))
				PreviewGroundHeight += 1000.f - hit.range;
			PreviewPosition.set(0.f, PreviewGroundHeight - visual.box.min.y + 0.02f, 0.f);
			OrbitFocusTarget = PreviewPosition;
			const float fitDistance = OrbitRadius / std::max(0.1f, std::tan(deg2rad(Device.fFOV) * 0.5f)) * 1.2f + OrbitRadius;
			OrbitFocus = OrbitFocusTarget;
			OrbitTargetDistance = OrbitDistance = std::max(OrbitMinimumDistance, fitDistance);
			Fvector direction;
			direction.setHP(0.f, -0.25f);
			OrbitCameraPosition.mad(OrbitFocus, direction, -OrbitDistance);
			OrbitInitialized = true;
		}
		OrbitFocusTarget = PreviewPosition;
		OrbitTargetDistance = clampr(OrbitTargetDistance, OrbitMinimumDistance, std::max(OrbitMinimumDistance * 4.f, OrbitRadius * 20.f));
		const float blend = 1.f - std::exp(-12.f * std::max(0.001f, session.FrameDeltaSeconds()));
		OrbitFocus.lerp(OrbitFocus, OrbitFocusTarget, blend);
		OrbitDistance = clampr(OrbitDistance + (OrbitTargetDistance - OrbitDistance) * blend, OrbitMinimumDistance, OrbitRadius * 20.f);
		Fvector desired, direction;
		direction.setHP(0.f, -0.25f);
		desired.mad(OrbitFocus, direction, -OrbitDistance);
		OrbitCameraPosition.lerp(OrbitCameraPosition, desired, blend);
		Fvector offset;
		offset.sub(OrbitCameraPosition, OrbitFocus);
		const float distance = offset.magnitude();
		if (distance < OrbitMinimumDistance)
			OrbitCameraPosition.mad(OrbitFocus, offset.normalize_safe(), OrbitMinimumDistance);
		else if (distance > 0.f)
			OrbitCameraPosition.mad(OrbitFocus, offset.div(distance), distance);
		session.ViewerState.CamPos = OrbitCameraPosition;
		session.ViewerState.CamYaw = 0.f;
		session.ViewerState.CamPitch = -0.25f;
		session.ViewerState.FreeCamActive = true;
	}

	void CViewerOgfEditor::TickEditor(CViewerSession& session)
	{
		ReleaseRetiredPreview(session);
		CGameObject* object = PreviewObject(session);
		if (object == nullptr)
		{
			Preview = nullptr;
			PreviewId = ALife::INVALID_OBJECT_ID;
			return;
		}
		Preview = static_cast<CViewerPreviewObject*>(object);
		if (RotationChanged && !ImGui::IsMouseDown(ImGuiMouseButton_Left))
			CommitHistory("rotate model");
		RotationChanged = false;
		if (!GImGUIManager->IsCapturingInputs())
		{
			OrbitLeftDrag = false;
			OrbitRightDrag = false;
		}
		else if (LastOrbitInputFrame != ImGui::GetFrameCount())
		{
			LastOrbitInputFrame = ImGui::GetFrameCount();
			const ImGuiIO& io = ImGui::GetIO();
			if (!ImGui::IsMouseDown(ImGuiMouseButton_Left))
				OrbitLeftDrag = false;
			else if (ImGui::IsMouseClicked(ImGuiMouseButton_Left) && session.GetState().ViewportHovered)
				OrbitLeftDrag = true;
			if (!ImGui::IsMouseDown(ImGuiMouseButton_Right))
				OrbitRightDrag = false;
			else if (ImGui::IsMouseClicked(ImGuiMouseButton_Right) && session.GetState().ViewportHovered)
				OrbitRightDrag = true;
			if (OrbitLeftDrag && (io.MouseDelta.x != 0.f || io.MouseDelta.y != 0.f))
			{
				RotationYaw += io.MouseDelta.x * deg2rad(RotationDegreesPerPixel);
				RotationPitch = clampr(RotationPitch + io.MouseDelta.y * deg2rad(RotationDegreesPerPixel), -PI_DIV_2, PI_DIV_2);
				RotationChanged = true;
			}
			if (OrbitRightDrag)
				OrbitTargetDistance *= std::exp(io.MouseDelta.y * 0.008f);
			if (session.GetState().ViewportHovered && io.MouseWheel != 0.f)
				OrbitTargetDistance *= std::exp(-io.MouseWheel * 0.15f);
		}
		if (object->Visual() != nullptr)
		{
			const Fbox& bounds = object->Visual()->getVisData().box;
			Fvector center;
			bounds.getcenter(center);
			Fmatrix pivot, rotation, transform;
			pivot.translate(-center);
			rotation.setXYZ(RotationPitch, RotationYaw, 0.f);
			transform.mul_43(pivot, rotation);
			float minimumY = flt_max;
			for (u32 corner = 0; corner < 8; ++corner)
			{
				Fvector point;
				point.set((corner & 1) != 0 ? bounds.max.x : bounds.min.x, (corner & 2) != 0 ? bounds.max.y : bounds.min.y, (corner & 4) != 0 ? bounds.max.z : bounds.min.z);
				transform.transform_tiny(point);
				minimumY = std::min(minimumY, point.y);
			}
			const Fvector Placement = { 0.f, PreviewGroundHeight + 0.02f - minimumY, 0.f };
			transform.c.add(Placement);
			Fvector RotatedCenter;
			rotation.transform_tiny(RotatedCenter, center);
			PreviewPosition.add(Placement, RotatedCenter).sub(center);
			object->XFORM() = transform;
			object->renderable_ROS();
			object->spatial_move();
		}
		if (AnimationPlaying && Preview != nullptr && Preview->Visual() != nullptr)
		{
			IKinematicsAnimated* animated = Preview->Visual()->dcast_PKinematicsAnimated();
			IKinematics* skeleton = Preview->Visual()->dcast_PKinematics();
			if (animated != nullptr && skeleton != nullptr)
			{
				animated->LL_UpdateTracks(session.FrameDeltaSeconds(), false, false);
				skeleton->CalculateBones_Invalidate();
				skeleton->CalculateBones(true);
			}
		}
		UpdateOrbitCamera(session);
	}

#if defined(IXRAY_UNIT_TEST)
	bool CViewerOgfEditor::LoadAlternateModelForTest(CViewerSession& session)
	{
		for (u32 index = 0; index < ModelBrowser.Count(); ++index)
		{
			const char* path = ModelBrowser.Path(index);
			if (path != nullptr && strstr(path, "wpn_") != nullptr && 0 != _stricmp(path, PreviewPath))
				return LoadPreview(session, path);
		}
		return false;
	}

	bool CViewerOgfEditor::CameraBoundsValidForTest(const CViewerSession& session) const
	{
		return OrbitInitialized && OrbitDistance + 0.001f >= OrbitMinimumDistance && session.ViewerState.CamPos.distance_to(OrbitFocus) + 0.001f >= OrbitMinimumDistance;
	}

	float CViewerOgfEditor::PreviewBottomForTest() const
	{
		if (Preview == nullptr || Preview->Visual() == nullptr)
			return -flt_max;
		const Fbox& bounds = Preview->Visual()->getVisData().box;
		float minimum = flt_max;
		for (u32 corner = 0; corner < 8; ++corner)
		{
			Fvector point;
			point.set((corner & 1) != 0 ? bounds.max.x : bounds.min.x, (corner & 2) != 0 ? bounds.max.y : bounds.min.y, (corner & 4) != 0 ? bounds.max.z : bounds.min.z);
			Preview->XFORM().transform_tiny(point);
			minimum = std::min(minimum, point.y);
		}
		return minimum;
	}

	bool CViewerOgfEditor::LightingReadyForTest()
	{
		return Preview != nullptr && Preview->Visual() != nullptr && Preview->renderable_ROS() != nullptr && Preview->renderable_ShadowReceive();
	}

	bool CViewerOgfEditor::SkeletonReadyForTest()
	{
		if (Preview == nullptr || Preview->Visual() == nullptr)
			return false;
		IKinematics* skeleton = Preview->Visual()->dcast_PKinematics();
		if (skeleton == nullptr || skeleton->LL_BoneCount() == 0)
			return true;
		const Fmatrix& transform = skeleton->LL_GetTransform(0);
		return _valid(transform) && std::abs(DET(transform)) > EPS_S;
	}
#endif

	bool CViewerOgfEditor::VerifyHistoryTestState(CViewerSession& session, u32 index)
	{
		return PreviewId != ALife::INVALID_OBJECT_ID && PreviewObject(session) != nullptr && fsimilar(RotationYaw, float(index));
	}

	bool CViewerOgfEditor::EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value)
	{
		if (command == EViewerEditorCommand::ScenePreview)
		{
			if (argument == nullptr || argument[0] == 'c')
			{
				PendingStatic = {};
				return true;
			}
			if ((argument[0] != 'm' && argument[0] != 's' && argument[0] != 't') || argument[1] != ':')
				return false;
			return QueueStaticTooltip(argument[0], argument + 2);
		}
		if (command == EViewerEditorCommand::Load)
			return LoadPreview(session, argument != nullptr && argument[0] != 0 ? argument : PreviewPath);
		if (command == EViewerEditorCommand::Rotate)
		{
			if (argument != nullptr && 0 == _stricmp(argument, "pitch"))
				RotationPitch = clampr(RotationPitch + deg2rad(value), -PI_DIV_2, PI_DIV_2);
			else
				RotationYaw += deg2rad(value);
			return CommitHistory("rotate model");
		}
		if (command == EViewerEditorCommand::SetParameter)
		{
			if (argument != nullptr && 0 == _stricmp(argument, "zoom"))
			{
				OrbitTargetDistance = value;
				return true;
			}
			if (argument != nullptr && 0 == _stricmp(argument, "pitch"))
				RotationPitch = clampr(deg2rad(value), -PI_DIV_2, PI_DIV_2);
			else
				RotationYaw = deg2rad(value);
			return CommitHistory("set rotation");
		}
		if (command == EViewerEditorCommand::Reset)
		{
			RotationYaw = -PI_DIV_2;
			RotationPitch = 0.f;
			return CommitHistory("reset rotation");
		}
		return false;
	}

	bool CViewerOgfEditor::WriteModeState(IWriter& state)
	{
		state.w_stringZ(PreviewPath);
		state.w_float(RotationYaw);
		state.w_float(RotationPitch);
		state.w_u32(AnimationStateMagic);
		state.w_u8(AnimationPlaying);
		state.w_stringZ(AnimationMotionName);
		return true;
	}

	bool CViewerOgfEditor::ReadModeState(IReader& state)
	{
		state.r_stringZ(PreviewPath, sizeof(PreviewPath));
		RotationYaw = state.r_float();
		RotationPitch = state.r_float();
		AnimationPlaying = false;
		if (state.elapsed() >= sizeof(u32))
		{
			if (state.r_u32() == AnimationStateMagic)
			{
				if (state.elapsed() < 2)
					return false;
				AnimationPlaying = state.r_u8() != 0;
				state.r_stringZ(AnimationMotionName, sizeof(AnimationMotionName));
			}
			else
			{
				state.seek(state.tell() - sizeof(u32));
			}
		}
		return _valid(RotationYaw) && _valid(RotationPitch);
	}

	void CViewerOgfEditor::Restored(CViewerSession& session)
	{
#if defined(IXRAY_UNIT_TEST)
		Msg("* [editor-checks] restored OGF yaw=%.8f path='%s'", RotationYaw, History.Path());
#endif
		const bool playing = AnimationPlaying;
		ReplacePreview(session, PreviewPath);
		SetSimulating(session, playing);
	}

	void CViewerOgfEditor::DrawEditor(CViewerSession& session)
	{
		if (!ImGui::CollapsingHeader("Model", ImGuiTreeNodeFlags_DefaultOpen))
			return;
		ImGui::InputText("OGF path", PreviewPath, sizeof(PreviewPath));
		if (ImGui::Button("Load model"))
			session.RequestEditorCommand(EViewerEditorCommand::Load, PreviewPath, 0.f);
		ImGui::InputText("Animation motion", AnimationMotionName, sizeof(AnimationMotionName));
		ImGui::TextDisabled("Simulate/F5 uses this named stock animation, or the first motion slot as a fallback.");
		float yawDegrees = rad2deg(RotationYaw);
		if (ImGui::DragFloat("Yaw (degrees)", &yawDegrees, 0.25f))
			session.RequestEditorCommand(EViewerEditorCommand::SetParameter, "yaw", yawDegrees);
		float pitchDegrees = rad2deg(RotationPitch);
		if (ImGui::DragFloat("Pitch (degrees)", &pitchDegrees, 0.25f, -90.f, 90.f))
			session.RequestEditorCommand(EViewerEditorCommand::SetParameter, "pitch", pitchDegrees);
		ModelBrowser.Draw("Installed OGF models", PreviewPath,
			[&session](const char* path) { session.RequestEditorCommand(EViewerEditorCommand::Load, path); },
			[this, &session](const char* path) { DrawStaticTooltip(session, 'm', path); },
			[&session](const char* path, bool chosen) { session.UiProbeObserve(path, chosen); });
		ImGui::TextDisabled("LMB rotates the model around its center. RMB drag / mouse wheel zooms smoothly.\nPhysics is disabled; the model is placed above the selected terrain using its bounds.");
		ImGui::Text("Preview object: %u", PreviewId);
	}

	void CViewerAiEditor::Configure(SViewerPreset& preset)
	{
		CViewerEditor::Configure(preset);
		preset.Resources.set(u32(ELevelResource::AiMap) | u32(ELevelResource::PatrolPaths), true);
	}

	void CViewerAiEditor::OnSessionReady(CViewerSession& session)
	{
		CenterCamera(session, Fvector().set(0.f, 0.f, 0.f), 24.f, -0.8f);
		session.ViewerState.InspectorSceneFlags.set(LevelInspector::ESF_DRAW_L_GRID | LevelInspector::ESF_DRAW_W_GRID | LevelInspector::ESF_DRAW_AI_PATHS, true);
		session.ViewerState.InspectorWaypointMode = int(LevelInspector::EWAYPOINT_INFO::EWI_ALL);
		CViewerEditor::OnSessionReady(session);
	}

	void CViewerAiEditor::TickEditor(CViewerSession& session)
	{
		TestActorId = ALife::_OBJECT_ID(session.GetState().LastSpawnedId);
		const auto startProbe = [this](CAI_Stalker& stalker, u32 destination)
		{
			Wander = false;
			stalker.movement().set_path_type(MovementManager::ePathTypeNoPath);
			stalker.movement().set_path_type(MovementManager::ePathTypeLevelPath);
			stalker.movement().set_movement_type(MonsterSpace::eMovementTypeWalk);
			stalker.movement().set_level_dest_vertex(destination);
			const Fvector start = stalker.Position();
			Probe = {};
			Probe.ObjectId = TestActorId;
			Probe.StartPosition = start;
			Probe.Destination = destination;
			Probe.DeadlineMs = Device.dwTimeGlobal + 10000;
		};
		if (Probe.PendingTicks != 0)
		{
			CObject* object = session.GetLevel()->Objects.net_Find(TestActorId);
			CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker != nullptr)
				startProbe(*stalker, Probe.PendingDestination);
			else if (--Probe.PendingTicks == 0)
			{
				Probe.Completed = true;
				Probe.Passed = false;
				Msg("! AI Editor: timed out waiting for the spawned stalker -> FAIL");
			}
		}
		if (Probe.DeadlineMs != 0 && session.IsActive())
		{
			CObject* object = session.GetLevel()->Objects.net_Find(Probe.ObjectId);
			const CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker == nullptr)
			{
				Probe.DeadlineMs = 0;
				Probe.Completed = true;
				Probe.Passed = false;
				Msg("! AI Editor: navigation probe lost the stalker -> FAIL");
			}
			else
			{
				const ILevelGraph* graph = ai().get_level_graph();
				Probe.Distance = Probe.StartPosition.distance_to(stalker->Position());
				const bool destinationBound = stalker->movement().level_dest_vertex_id() == Probe.Destination;
				const bool routeComplete = Probe.Distance > 0.25f && destinationBound && !stalker->movement().path().empty();
				if (routeComplete || Device.dwTimeGlobal >= Probe.DeadlineMs)
				{
					Probe.ClosestVertex = graph != nullptr && graph->has_nodes() ? graph->vertex_id(stalker->Position()) : u32(-1);
					Probe.Passed = routeComplete && graph != nullptr && graph->valid_vertex_id(Probe.ClosestVertex);
					Probe.Completed = true;
					Probe.DeadlineMs = 0;
					Msg("* AI Editor: navigation probe id=%u destination=%u closest=%u bound=%d distance=%.3f path=%u actual=%d path-type=%d movement-type=%d -> %s",
						Probe.ObjectId, Probe.Destination, Probe.ClosestVertex, destinationBound, Probe.Distance,
						u32(stalker->movement().path().size()), stalker->movement().actual(), int(stalker->movement().path_type()), int(stalker->movement().movement_type()), Probe.Passed ? "PASS" : "FAIL");
				}
			}
		}
		if (!Wander || !session.IsActive() || session.GetState().SimulationTicks % 120 != 0)
			return;
		const ILevelGraph* graph = ai().get_level_graph();
		if (graph == nullptr || !graph->has_nodes())
			return;
		CLevel* level = session.GetLevel();
		for (u32 index = 0; index < level->Objects.o_count(); ++index)
		{
			CAI_Stalker* stalker = level->Objects.o_get_by_iterator(index)->cast_stalker();
			if (stalker == nullptr || stalker->getDestroy() || !stalker->g_Alive())
				continue;
			stalker->movement().set_path_type(MovementManager::ePathTypeNoPath);
			stalker->movement().set_path_type(MovementManager::ePathTypeLevelPath);
			stalker->movement().set_movement_type(MonsterSpace::eMovementTypeWalk);
			stalker->movement().set_level_dest_vertex(Random.randI(graph->header().vertex_count()));
		}
	}

	bool CViewerAiEditor::EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value)
	{
		if (command == EViewerEditorCommand::Play)
		{
			Wander = true;
			Probe.DeadlineMs = 0;
			Probe.PendingTicks = 0;
			return true;
		}
		if (command == EViewerEditorCommand::Stop)
		{
			Wander = false;
			return true;
		}
		if (command == EViewerEditorCommand::SetParameter)
		{
			const ILevelGraph* graph = ai().get_level_graph();
			if (graph == nullptr || !graph->has_nodes() || value < 0.f || value >= graph->header().vertex_count())
			{
				Msg("! AI Editor: destination is unavailable without a valid AI-map");
				return false;
			}
			Destination = u32(value);
			CObject* object = session.GetLevel()->Objects.net_Find(TestActorId);
			CAI_Stalker* stalker = object != nullptr ? object->cast_stalker() : nullptr;
			if (stalker == nullptr)
			{
				Probe = {};
				Probe.Destination = Destination;
				Probe.PendingDestination = Destination;
				Probe.PendingTicks = 600;
				return true;
			}
			Wander = false;
			stalker->movement().set_path_type(MovementManager::ePathTypeNoPath);
			stalker->movement().set_path_type(MovementManager::ePathTypeLevelPath);
			stalker->movement().set_movement_type(MonsterSpace::eMovementTypeWalk);
			stalker->movement().set_level_dest_vertex(Destination);
			Probe = {};
			Probe.ObjectId = TestActorId;
			Probe.StartPosition = stalker->Position();
			Probe.Destination = Destination;
			Probe.DeadlineMs = Device.dwTimeGlobal + 10000;
			return true;
		}
		return false;
	}

	void CViewerAiEditor::DrawTopBarActions(CViewerSession& session)
	{
		const bool spawnStalker = ImGui::MenuItem("Spawn stalker");
		session.UiProbeObserve("Spawn stalker", spawnStalker);
		if (spawnStalker)
		{
			SViewerRequest request;
			request.Type = EViewerRequest::SpawnSection;
			xr_strcpy(request.Section, "stalker");
			session.PushRequest(request);
		}
		if (ImGui::MenuItem("Spawn dog"))
		{
			SViewerRequest request;
			request.Type = EViewerRequest::SpawnSection;
			xr_strcpy(request.Section, "m_dog_e");
			session.PushRequest(request);
		}
		if (ImGui::MenuItem("Move last spawned stalker"))
			session.RequestEditorCommand(EViewerEditorCommand::SetParameter, "destination", float(Destination));
	}

	void CViewerAiEditor::DrawEditor(CViewerSession& session)
	{
		if (!ImGui::CollapsingHeader("AI test", ImGuiTreeNodeFlags_DefaultOpen))
			return;
		ImGui::Text("AI-map: %s", session.GetState().AiMapPresent ? "available" : "not loaded");
		ImGui::InputInt("Destination node", reinterpret_cast<int*>(&Destination));
		TestActorId = ALife::_OBJECT_ID(session.GetState().LastSpawnedId);
		if (Probe.DeadlineMs != 0)
			ImGui::Text("Navigation probe: %.1f s remaining", Probe.DeadlineMs > Device.dwTimeGlobal ? float(Probe.DeadlineMs - Device.dwTimeGlobal) * 0.001f : 0.f);
		else if (Probe.Completed)
			ImGui::Text("Navigation: %s; %.2f m; vertex %u", Probe.Passed ? "PASS" : "FAIL", Probe.Distance, Probe.ClosestVertex);
		ImGui::TextDisabled("Spawn and navigation commands are in Actions. Simulate toggles the existing native Wander driver.\nThe stock Level Inspector renders the session-local AI-map and patrol paths.");
	}

	xr_unique_ptr<IViewerMode> CreateViewerEditor(EViewerEditorKind kind)
	{
		switch (kind)
		{
		case EViewerEditorKind::OgfPreview:
			return ViewerEditorsDetail::MakeViewerMode<CViewerOgfEditor>();
		case EViewerEditorKind::ParticleEditor:
			return ViewerEditorsDetail::MakeViewerMode<CViewerParticleEditor>();
		case EViewerEditorKind::AiEditor:
			return ViewerEditorsDetail::MakeViewerMode<CViewerAiEditor>();
		case EViewerEditorKind::MaterialEditor:
			return ViewerEditorsDetail::MakeViewerMode<CViewerMaterialEditor>();
		default:
			return CreateViewerLegacyMode(1);
		}
	}
}
