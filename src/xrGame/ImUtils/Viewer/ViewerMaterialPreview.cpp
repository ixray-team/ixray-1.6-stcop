#include "StdAfx.h"
#include "ViewerEditors.h"
#include "ViewerSession.h"

#include "../../Level.h"

namespace ImUtils::Viewer
{
	namespace ViewerMaterialDetail
	{
		xr_string NormalizeTexturePath(const char* path)
		{
			if (path == nullptr)
				return {};
			xr_string normalized = path;
			if (char* extension = strext(normalized.data()); extension != nullptr && _stricmp(extension, ".dds") == 0)
				normalized.resize(size_t(extension - normalized.data()));
			return normalized;
		}

		bool TextureExists(const shared_str& texture)
		{
			if (texture.size() == 0 || texture.c_str()[0] == '$')
				return true;
			string_path resolved;
			return FS.exist(resolved, _game_textures_, texture.c_str(), ".dds") || FS.exist(resolved, _game_textures_, texture.c_str());
		}

		xr_vector<u32> EditableSlots(const SShaderMetadata& metadata)
		{
			xr_vector<u32> slots = {0};
			for (const SShaderTextureMetadata& texture : metadata.Textures)
			{
				if (texture.SourceIndex < 64)
					slots.push_back(texture.SourceIndex);
			}
			std::sort(slots.begin(), slots.end());
			slots.erase(std::unique(slots.begin(), slots.end()), slots.end());
			return slots;
		}

		xr_string Join(const xr_vector<xr_string>& values)
		{
			xr_string result;
			for (const xr_string& value : values)
			{
				if (!result.empty())
					result += ", ";
				result += value;
			}
			return result.empty() ? xr_string("<none>") : result;
		}
	}

	void CViewerMaterialEditor::Configure(SViewerPreset& preset)
	{
		CViewerOgfEditor::Configure(preset);
	}

	const CViewerMaterialEditor::SCachedShaderMetadata* CViewerMaterialEditor::MetadataFor(CViewerSession& session, const char* shader, const char* baseTexture)
	{
		if (shader == nullptr || shader[0] == 0 || session.SceneRenderer() == nullptr)
			return nullptr;
		const xr_string base = baseTexture != nullptr && baseTexture[0] != 0 ? baseTexture : "ed\\ed_not_existing_texture";
		const xr_string key = xr_string(shader) + "|" + base;
		auto [entry, inserted] = MetadataCache.try_emplace(key);
		if (inserted)
			entry->second.Valid = session.SceneRenderer()->GetShaderMetadata(shader, base.c_str(), entry->second.Data);
		return &entry->second;
	}

	void CViewerMaterialEditor::InitializeMaterial(CViewerSession& session, IRenderVisual* visual)
	{
		if (visual == nullptr)
			return;
		IRenderVisual* source = visual;
		if (IKinematics* skeleton = visual->dcast_PKinematics(); skeleton != nullptr && !skeleton->LL_GetChilds().empty())
			source = skeleton->LL_GetChilds().front();
		shared_str shader = source->getCompiledShaderName();
		if (shader.size() == 0)
			shader = source->getOrigShaderName();
		if (shader.size() == 0)
			shader = OgfShaderName;
		if (shader.size() == 0)
			shader = source->getShaderName();
		if (shader.size() == 0)
			shader = source->dcast_PKinematics() != nullptr ? shared_str("deffer_model") : shared_str("def_shaders\\def_vertex");
		xr_strcpy(ShaderPath, shader.c_str());

		shared_str texture = source->getTextureName();
		if (texture.size() == 0)
			texture = source->getOrigTextureName();
		if (texture.size() == 0)
			texture = OgfTextureName;
		const xr_string normalized = ViewerMaterialDetail::NormalizeTexturePath(texture.size() != 0 ? texture.c_str() : "ed\\ed_not_existing_texture");
		xr_strcpy(TexturePath, normalized.c_str());
		TexturePaths.assign(1, shared_str(normalized.c_str()));
		RefreshShaderMetadata(session, false);
	}

	void CViewerMaterialEditor::RefreshShaderMetadata(CViewerSession& session, bool preserveTextures)
	{
		const xr_vector<shared_str> previous = TexturePaths;
		const SCachedShaderMetadata* metadata = MetadataFor(session, ShaderPath, TexturePath);
		ShaderInfoValid = metadata != nullptr && metadata->Valid;
		ShaderInfo = metadata != nullptr ? metadata->Data : SShaderMetadata{};
		TexturePaths.clear();
		for (const shared_str& texture : ShaderInfo.InputTextures)
			TexturePaths.push_back(texture);
		if (TexturePaths.empty())
			TexturePaths.emplace_back(TexturePath[0] != 0 ? TexturePath : "ed\\ed_not_existing_texture");
		for (u32 index = 0; index < TexturePaths.size(); ++index)
		{
			if (preserveTextures && index < previous.size() && previous[index].size() != 0)
				TexturePaths[index] = previous[index];
		}
		if (!preserveTextures && TexturePath[0] != 0)
			TexturePaths.front() = TexturePath;
		if (TexturePaths.front().size() == 0)
			TexturePaths.front() = "ed\\ed_not_existing_texture";
		xr_strcpy(TexturePath, ViewerMaterialDetail::NormalizeTexturePath(TexturePaths.front().c_str()).c_str());
	}

	bool CViewerMaterialEditor::SelectShader(CViewerSession& session, const char* path)
	{
		if (path == nullptr || path[0] == 0 || strlen(path) >= sizeof(ShaderPath))
		{
			MaterialStatus = "The shader name is empty or too long.";
			return false;
		}
		xr_strcpy(ShaderPath, path);
		RefreshShaderMetadata(session, false);
		MaterialStatus = ShaderInfoValid ? "Shader selected. Review its texture slots and press Apply." : "The renderer returned limited metadata. Review the base texture and press Apply.";
		return true;
	}

	bool CViewerMaterialEditor::SelectTexture(CViewerSession& session, u32 slot, const char* path)
	{
		(void)session;
		const xr_string normalized = ViewerMaterialDetail::NormalizeTexturePath(path);
		if (slot >= 64 || normalized.size() >= sizeof(string_path))
		{
			MaterialStatus = "The texture slot or path is not supported.";
			return false;
		}
		if (TexturePaths.size() <= slot)
			TexturePaths.resize(slot + 1);
		TexturePaths[slot] = normalized.c_str();
		if (slot == 0)
			xr_strcpy(TexturePath, normalized.c_str());
		MaterialStatus = "Texture selection changed. Press Apply to compile the private material.";
		return true;
	}

	const char* CViewerMaterialEditor::TextureSlotLabel(u32 slot) const
	{
		for (const SShaderTextureMetadata& texture : ShaderInfo.Textures)
		{
			if (texture.SourceIndex == slot && !texture.ResourceName.empty())
				return texture.ResourceName.c_str();
		}
		return slot == 0 ? "s_base" : "additional input";
	}

	bool CViewerMaterialEditor::ApplyMaterial(CViewerSession& session)
	{
		CGameObject* object = PreviewObject(session);
		IRenderVisual* visual = object != nullptr ? object->Visual() : nullptr;
		if (visual == nullptr)
		{
			MaterialStatus = "A material requires an object on the scene.";
			return false;
		}
		if (ShaderPath[0] == 0)
			InitializeMaterial(session, visual);
		if (TexturePaths.empty())
			RefreshShaderMetadata(session, true);
		if (ShaderPath[0] == 0)
		{
			MaterialStatus = "The model has no compatible shader.";
			return false;
		}

		xr_vector<shared_str> textures = TexturePaths;
		if (textures.empty())
			textures.emplace_back(TexturePath[0] != 0 ? TexturePath : "ed\\ed_not_existing_texture");
		const xr_vector<u32> editable = ViewerMaterialDetail::EditableSlots(ShaderInfo);
		for (const u32 slot : editable)
		{
			if (textures.size() <= slot)
				textures.resize(slot + 1);
		}
		if (textures.front().size() == 0)
			textures.front() = TexturePath[0] != 0 ? TexturePath : "ed\\ed_not_existing_texture";
		bool usedFallback = false;
		for (u32 index = 1; index < textures.size(); ++index)
		{
			if (textures[index].size() != 0)
				continue;
			textures[index] = textures.front();
			usedFallback = true;
		}
		for (const shared_str& texture : textures)
		{
			if (ViewerMaterialDetail::TextureExists(texture))
				continue;
			MaterialStatus = "Texture is missing: ";
			MaterialStatus += texture.c_str();
			return false;
		}

		xr_vector<IRenderVisual*> surfaces = {visual};
		if (IKinematics* skeleton = visual->dcast_PKinematics(); skeleton != nullptr)
		{
			for (IRenderVisual* child : skeleton->LL_GetChilds())
			{
				if (child != nullptr)
					surfaces.push_back(child);
			}
		}
		u32 updated = 0;
		AppliedSurfaceCount = 0;
		for (IRenderVisual* surface : surfaces)
		{
			if (surface->ApplyMaterial(ShaderPath, textures))
				++updated;
		}
		if (updated != surfaces.size())
		{
			for (IRenderVisual* surface : surfaces)
			{
				surface->restore_shader();
				surface->restore_texture();
			}
			MaterialStatus = "The shader failed compilation or its vertex inputs are incompatible with a model surface; the original material was restored.";
			return false;
		}

		TexturePaths = std::move(textures);
		xr_strcpy(TexturePath, TexturePaths.front().c_str());
		AppliedSurfaceCount = updated;
		string512 status;
		xr_sprintf(status, "Applied '%s' to %u surface(s)%s.", ShaderPath, updated, usedFallback ? "; empty inputs use the base texture" : "");
		MaterialStatus = status;
		Msg("* %s: %s", Name(), status);
		return true;
	}

	void CViewerMaterialEditor::OnSessionReady(CViewerSession& session)
	{
		MetadataCache.clear();
		ShaderInfo = {};
		ShaderInfoValid = false;
		TexturePickerSlot = -1;
		AppliedSurfaceCount = 0;
		MaterialStatus.clear();
		ShaderBrowser.Reset(AssetBrowser::EKind::Shaders);
		ShaderBrowser.Refresh(session.SceneRenderer());
		TextureBrowser.Reset(AssetBrowser::EKind::Textures);
		TextureBrowser.Refresh(session.SceneRenderer());
		CViewerOgfEditor::OnSessionReady(session);
		CGameObject* preview = PreviewObject(session);
		if (preview != nullptr && ShaderPath[0] == 0)
			InitializeMaterial(session, preview->Visual());
		if (ApplyMaterial(session))
			CommitHistory("apply material");
	}

	void CViewerMaterialEditor::OnExit(CViewerSession& session)
	{
		TexturePreview.Reset();
		MetadataCache.clear();
		TexturePickerSlot = -1;
		AppliedSurfaceCount = 0;
		CViewerOgfEditor::OnExit(session);
	}

	bool CViewerMaterialEditor::EditorRequest(CViewerSession& session, EViewerEditorCommand command, const char* argument, float value)
	{
		if (command == EViewerEditorCommand::SetParameter &&
			(argument == nullptr || (0 != _stricmp(argument, "yaw") && 0 != _stricmp(argument, "pitch"))))
		{
			if (argument != nullptr && 0 == strncmp(argument, "shader ", 7))
				return SelectShader(session, argument + 7);
			if (argument != nullptr && 0 == strncmp(argument, "texture ", 8))
				return SelectTexture(session, 0, argument + 8);
			if (argument != nullptr && 0 == strncmp(argument, "slot ", 5))
			{
				u32 slot = 0;
				int consumed = 0;
				if (sscanf(argument + 5, "%u %n", &slot, &consumed) == 1 && consumed > 0)
					return SelectTexture(session, slot, argument + 5 + consumed);
				return false;
			}
			if (argument == nullptr || 0 == _stricmp(argument, "apply"))
			{
				if (!ApplyMaterial(session))
					return false;
				return CommitHistory("apply material");
			}
			return false;
		}
		if (command == EViewerEditorCommand::Reset && (argument == nullptr || 0 != _stricmp(argument, "rotation")))
		{
			CGameObject* object = PreviewObject(session);
			IRenderVisual* visual = object != nullptr ? object->Visual() : nullptr;
			if (visual == nullptr)
				return false;
			visual->restore_shader();
			visual->restore_texture();
			if (IKinematics* skeleton = visual->dcast_PKinematics(); skeleton != nullptr)
			{
				skeleton->LL_RestoreShader();
				skeleton->LL_RestoreTexture();
			}
			AppliedSurfaceCount = 0;
			InitializeMaterial(session, visual);
			MaterialStatus = "The original material was restored.";
			return CommitHistory("restore material");
		}
		return CViewerOgfEditor::EditorRequest(session, command, argument, value);
	}

	bool CViewerMaterialEditor::WriteState(IWriter& state)
	{
		if (!CViewerOgfEditor::WriteState(state))
			return false;
		state.w_stringZ(ShaderPath);
		state.w_stringZ(TexturePath);
		state.w_u32(1);
		state.w_u32(u32(TexturePaths.size()));
		for (const shared_str& texture : TexturePaths)
			state.w_stringZ(texture.c_str());
		return true;
	}

	bool CViewerMaterialEditor::ReadState(IReader& state)
	{
		if (!CViewerOgfEditor::ReadState(state))
			return false;
		state.r_stringZ(ShaderPath, sizeof(ShaderPath));
		state.r_stringZ(TexturePath, sizeof(TexturePath));
		TexturePaths.assign(1, shared_str(TexturePath));
		if (state.elapsed() == 0)
			return true;
		if (state.elapsed() < 8 || state.r_u32() != 1)
			return false;
		const u32 count = state.r_u32();
		if (count > 64)
			return false;
		TexturePaths.clear();
		for (u32 index = 0; index < count; ++index)
		{
			string_path texture;
			state.r_stringZ(texture, sizeof(texture));
			TexturePaths.emplace_back(texture);
		}
		return !TexturePaths.empty();
	}

	void CViewerMaterialEditor::Restored(CViewerSession& session)
	{
		CViewerOgfEditor::Restored(session);
		RefreshShaderMetadata(session, true);
		ApplyMaterial(session);
	}

	void CViewerMaterialEditor::DrawShaderMetadataTooltip(CViewerSession& session, const char* path)
	{
		const SCachedShaderMetadata* cached = MetadataFor(session, path, TexturePath);
		if (cached == nullptr)
		{
			ImGui::TextDisabled("Shader metadata is unavailable.");
			return;
		}
		const SShaderMetadata& metadata = cached->Data;
		ImGui::Text("Shader: %s", path);
		ImGui::TextWrapped("Purpose: %s", metadata.Description.empty() ? "No description is registered." : metadata.Description.c_str());
		ImGui::Text("Compilation: %s", cached->Valid ? "available" : "metadata only / compilation failed");
		ImGui::Text("Main-pass count: %u", metadata.PassCount);
		ImGui::Text("Lightmaps: %s; detail: %s; steep parallax: %s", metadata.SupportsLightmaps ? "yes" : "no", metadata.SupportsDetail ? "yes" : "no", metadata.SupportsSteepParallax ? "yes" : "no");
		ImGui::SeparatorText("Texture dependencies");
		for (const SShaderTextureMetadata& texture : metadata.Textures)
		{
			if (texture.SourceIndex != u32(-1))
				ImGui::TextWrapped("%s <- input[%u] = %s", texture.ResourceName.empty() ? "sampler" : texture.ResourceName.c_str(), texture.SourceIndex, texture.TextureName.c_str());
			else
				ImGui::TextWrapped("%s <- engine/shader resource = %s", texture.ResourceName.empty() ? "sampler" : texture.ResourceName.c_str(), texture.TextureName.c_str());
		}
		if (metadata.Textures.empty())
			ImGui::TextDisabled("No explicit texture bindings were reported for the main pass.");
		xr_vector<xr_string> inputs;
		for (const shared_str& texture : metadata.InputTextures)
			inputs.emplace_back(texture.c_str());
		ImGui::TextWrapped("Input textures: %s", ViewerMaterialDetail::Join(inputs).c_str());
		ImGui::TextWrapped("Constants / engine data: %s", ViewerMaterialDetail::Join(metadata.Constants).c_str());
		ImGui::TextWrapped("Matrices: %s", ViewerMaterialDetail::Join(metadata.Matrices).c_str());
		ImGui::TextDisabled("Specialized skinning, HUD and particle passes may require their real scene.");
	}

	void CViewerMaterialEditor::DrawStaticTooltip(CViewerSession& session, char kind, const char* path)
	{
		if (kind != 's' && kind != 't')
		{
			CViewerOgfEditor::DrawStaticTooltip(session, kind, path);
			return;
		}
		MarkAssetTooltip();
		if (kind == 's')
			DrawShaderMetadataTooltip(session, path);
		else
			TextureAssetPreview::DrawPreview(TexturePreview, session.SceneRenderer(), path, float(AssetPreviewSize));
	}

	void CViewerMaterialEditor::OpenTextureSelector(u32 slot)
	{
		TexturePickerSlot = int(slot);
		TexturePickerPreviewPath = slot < TexturePaths.size() ? TexturePaths[slot].c_str() : "";
		if (TexturePickerPreviewPath.empty() && TextureBrowser.Count() != 0)
			TexturePickerPreviewPath = TextureBrowser.Path(0);
		ImGui::OpenPopup("Select material texture");
	}

	void CViewerMaterialEditor::DrawTextureSelectorModal(CViewerSession& session)
	{
		if (TexturePickerSlot < 0)
			return;
		ImGui::PushID(TexturePickerSlot);
		ImGui::SetNextWindowSize(ImVec2(760.f, 540.f), ImGuiCond_Appearing);
		if (!ImGui::BeginPopupModal("Select material texture", nullptr, ImGuiWindowFlags_NoSavedSettings))
		{
			TexturePickerSlot = -1;
			TexturePickerPreviewPath.clear();
			ImGui::PopID();
			return;
		}
		const u32 slot = u32(TexturePickerSlot);
		const char* selected = slot < TexturePaths.size() ? TexturePaths[slot].c_str() : "";
		const float footerHeight = ImGui::GetFrameHeightWithSpacing();
		if (ImGui::BeginChild("TextureCatalog", ImVec2(400.f, -footerHeight), true))
		{
			TextureBrowser.Draw("Registered textures", selected,
				[this, &session, slot](const char* path)
				{
					const xr_string argument = "slot " + xr_string::ToString(slot) + " " + path;
					session.RequestEditorCommand(EViewerEditorCommand::SetParameter, argument.c_str());
					TexturePickerSlot = -1;
					TexturePickerPreviewPath.clear();
					ImGui::CloseCurrentPopup();
				},
				[this](const char* path) { TexturePickerPreviewPath = path; },
				[&session](const char* path, bool chosen) { session.UiProbeObserve(path, chosen); },
				ImVec2(0.f, 320.f), false);
		}
		ImGui::EndChild();
		ImGui::SameLine();
		if (ImGui::BeginChild("TextureDetails", ImVec2(0.f, -footerHeight), true))
		{
			ImGui::Text("Input[%u]: %s", slot, TextureSlotLabel(slot));
			if (!TexturePickerPreviewPath.empty())
				TextureAssetPreview::DrawPreview(TexturePreview, session.SceneRenderer(), TexturePickerPreviewPath.c_str(), float(AssetPreviewSize));
			else
				ImGui::TextDisabled("Hover a texture to inspect its DDS image and metadata.");
		}
		ImGui::EndChild();
		const bool cancel = ImGui::Button("Cancel");
		session.UiProbeObserve("Cancel texture selection", cancel);
		if (cancel)
		{
			TexturePickerSlot = -1;
			TexturePickerPreviewPath.clear();
			ImGui::CloseCurrentPopup();
		}
		ImGui::EndPopup();
		ImGui::PopID();
	}

	void CViewerMaterialEditor::DrawEditor(CViewerSession& session)
	{
		if (ImGui::CollapsingHeader("Material", ImGuiTreeNodeFlags_DefaultOpen))
		{
			CGameObject* object = PreviewObject(session);
			if (object == nullptr)
				ImGui::TextDisabled("A material preview requires an object on the scene.");
			ImGui::TextWrapped("Shader: %s", ShaderPath[0] != 0 ? ShaderPath : "<not selected>");
			if (ShaderPath[0] != 0 && ImGui::BeginItemTooltip())
			{
				DrawShaderMetadataTooltip(session, ShaderPath);
				ImGui::EndTooltip();
			}
			if (!ShaderInfo.Description.empty())
				ImGui::TextDisabled("%s", ShaderInfo.Description.c_str());
			for (const u32 slot : ViewerMaterialDetail::EditableSlots(ShaderInfo))
			{
				ImGui::PushID(int(slot));
				ImGui::Text("%s", TextureSlotLabel(slot));
				const bool assigned = slot < TexturePaths.size() && TexturePaths[slot].size() != 0;
				const char* texture = assigned ? TexturePaths[slot].c_str() : "";
				if (!assigned)
				{
					const bool select = ImGui::Button("Select...");
					session.UiProbeObserve("Select material texture", select);
					if (select)
						OpenTextureSelector(slot);
				}
				else
				{
					const float clearWidth = ImGui::CalcTextSize("Clear").x + ImGui::GetStyle().FramePadding.x * 2.f;
					const float textureWidth = std::max(80.f, ImGui::GetContentRegionAvail().x - clearWidth - ImGui::GetStyle().ItemSpacing.x);
					const bool select = ImGui::Selectable(texture, false, 0, ImVec2(textureWidth, 0.f));
					session.UiProbeObserve("Select material texture", select);
					if (select)
						OpenTextureSelector(slot);
					if (ImGui::BeginItemTooltip())
					{
						TextureAssetPreview::DrawPreview(TexturePreview, session.SceneRenderer(), texture, float(AssetPreviewSize));
						ImGui::EndTooltip();
					}
					ImGui::SameLine();
					const bool clear = ImGui::SmallButton("Clear");
					session.UiProbeObserve("Clear", clear);
					if (clear)
					{
						const xr_string argument = "slot " + xr_string::ToString(slot);
						session.RequestEditorCommand(EViewerEditorCommand::SetParameter, argument.c_str());
					}
				}
				ImGui::PopID();
			}
			ImGui::BeginDisabled(object == nullptr);
			const bool apply = ImGui::Button("Apply");
			session.UiProbeObserve("Apply", apply);
			if (apply)
				session.RequestEditorCommand(EViewerEditorCommand::SetParameter, "apply", 0.f);
			ImGui::SameLine();
			const bool restore = ImGui::Button("Restore");
			session.UiProbeObserve("Restore original material", restore);
			if (restore)
				session.RequestEditorCommand(EViewerEditorCommand::Reset, nullptr, 0.f);
			ImGui::EndDisabled();
			if (!MaterialStatus.empty())
				ImGui::TextWrapped("%s", MaterialStatus.c_str());

			ShaderBrowser.Draw("Registered shaders", ShaderPath,
				[&session](const char* path)
				{
					const xr_string argument = xr_string("shader ") + path;
					session.RequestEditorCommand(EViewerEditorCommand::SetParameter, argument.c_str());
				},
				[this, &session](const char* path) { DrawStaticTooltip(session, 's', path); },
				[&session](const char* path, bool chosen) { session.UiProbeObserve(path, chosen); });
			TextureBrowser.Draw("Registered textures", TexturePath,
				[&session](const char* path)
				{
					const xr_string argument = xr_string("texture ") + path;
					session.RequestEditorCommand(EViewerEditorCommand::SetParameter, argument.c_str());
				},
				[this, &session](const char* path) { DrawStaticTooltip(session, 't', path); },
				[&session](const char* path, bool chosen) { session.UiProbeObserve(path, chosen); });
			DrawTextureSelectorModal(session);
		}
		CViewerOgfEditor::DrawEditor(session);
	}

#if defined(IXRAY_UNIT_TEST)
	const char* CViewerMaterialEditor::ShaderPathForTest(u32 index) const
	{
		if (index == 0)
		{
			for (u32 current = 0; current < ShaderBrowser.Count(); ++current)
			{
				const char* path = ShaderBrowser.Path(current);
				if (path != nullptr && 0 == _stricmp(path, "def_shaders\\def_aref"))
					return path;
			}
		}
		return ShaderBrowser.Path(index);
	}

	const char* CViewerMaterialEditor::TexturePathForTest(u32 index, const char* excluded) const
	{
		for (u32 current = index; current < TextureBrowser.Count(); ++current)
		{
			const char* path = TextureBrowser.Path(current);
			string_path resolved;
			if (path != nullptr && path[0] != '$' && (excluded == nullptr || 0 != _stricmp(path, excluded)) && FS.exist(resolved, _game_textures_, path, ".dds"))
				return path;
		}
		return nullptr;
	}

	u32 CViewerMaterialEditor::EditableTextureSlotCountForTest() const
	{
		return ViewerMaterialDetail::EditableSlots(ShaderInfo).size();
	}
#endif

	void CViewerMaterialEditor::FillStaticMaterial(SStaticRequest& request)
	{
		request.Shader = ShaderPath;
		request.Texture = TexturePath;
	}

	bool CViewerMaterialEditor::ApplyStaticMaterial(CViewerSession& session, const SStaticRequest& request)
	{
		if (!request.Material)
			return true;
		string128 originalShader;
		string_path originalTexture;
		xr_strcpy(originalShader, ShaderPath);
		xr_strcpy(originalTexture, TexturePath);
		const xr_vector<shared_str> originalPaths = TexturePaths;
		const xr_string originalStatus = MaterialStatus;
		xr_strcpy(ShaderPath, request.Shader.c_str());
		xr_strcpy(TexturePath, request.Texture.c_str());
		TexturePaths.assign(1, shared_str(TexturePath));
		const bool applied = ApplyMaterial(session);
		xr_strcpy(ShaderPath, originalShader);
		xr_strcpy(TexturePath, originalTexture);
		TexturePaths = originalPaths;
		MaterialStatus = originalStatus;
		return applied;
	}
}
