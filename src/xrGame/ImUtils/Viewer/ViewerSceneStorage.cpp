#include "StdAfx.h"
#include "ViewerSceneStorage.h"
#include "ViewerSession.h"
#include "../../xrEngine/Render.h"
#include "../../../xrEngine/ImGuiManager.h"
#include "../../../xrCore/FS_internal.h"

#include <filesystem>

namespace ImUtils::Viewer
{
namespace ViewerSceneDetail
{
constexpr u32 Magic = 0x43535658;
constexpr u32 Version = 3;
constexpr u32 MaximumStateBytes = CViewerEditorHistory::MaximumRecordBytes;

bool WritePreset(IWriter& writer, const SViewerPreset& preset)
{
	const Sandbox::STerrainParams& terrain = preset.Terrain;
	writer.w_u8(u8(terrain.Kind));
	writer.w_u8(u8(terrain.Analytic));
	writer.w_float(terrain.Size);
	writer.w_float(terrain.Cell);
	writer.w_float(terrain.Amplitude);
	writer.w_float(terrain.Frequency);
	writer.w_stringZ(terrain.HeightmapPath.c_str());
	writer.w_float(terrain.HeightScale);
	writer.w_stringZ(terrain.PrebuiltLevel.c_str());
	writer.w_u32(preset.Resources.flags);
	writer.w_u8(preset.SpawnActor);
	writer.w_u8(preset.SpawnActorWithHud);
	writer.w_u8(preset.ArmActor);
	writer.w_u8(preset.StartAlife);
	writer.w_stringZ(preset.AlifeSpawnFile.c_str());
	writer.w_stringZ(preset.WeatherCycle.c_str());
	writer.w_u32(u32(preset.EditorKind));
	writer.w_u32(preset.Memory.GpuBytes);
	writer.w_u32(preset.Memory.CpuBytes);
	writer.w_u8(preset.Memory.AllowGpuResize);
	writer.w_u8(preset.Memory.AllowCpuResize);
	writer.w_u8(preset.PausePrimaryGame);
	writer.w_u8(preset.SpawnActorOnlyOnSimulate);
	return true;
}

template <typename T>
bool ReadText(IReader& reader, T& text)
{
	const u8* begin = static_cast<const u8*>(reader.pointer());
	const u8* end = begin + reader.elapsed();
	const u8* terminator = std::find(begin, end, u8(0));
	if (terminator == end)
	{
		return false;
	}
	text = reinterpret_cast<const char*>(begin);
	reader.advance(terminator - begin + 1);
	return true;
}

bool ReadPresetFields(IReader& reader, SViewerPreset& preset, u32 version)
{
	if (reader.elapsed() < 48)
	{
		return false;
	}
	Sandbox::STerrainParams& terrain = preset.Terrain;
	terrain.Kind = Sandbox::ETerrainKind(reader.r_u8());
	terrain.Analytic = Sandbox::EAnalyticPreset(reader.r_u8());
	terrain.Size = reader.r_float();
	terrain.Cell = reader.r_float();
	terrain.Amplitude = reader.r_float();
	terrain.Frequency = reader.r_float();
	if (!ReadText(reader, terrain.HeightmapPath) || reader.elapsed() < 4)
	{
		return false;
	}
	terrain.HeightScale = reader.r_float();
	if (!ReadText(reader, terrain.PrebuiltLevel) || reader.elapsed() < 4)
	{
		return false;
	}
	preset.Resources.flags = reader.r_u32();
	if (reader.elapsed() < 4)
	{
		return false;
	}
	preset.SpawnActor = reader.r_u8() != 0;
	preset.SpawnActorWithHud = reader.r_u8() != 0;
	preset.ArmActor = reader.r_u8() != 0;
	preset.StartAlife = reader.r_u8() != 0;
	if (!ReadText(reader, preset.AlifeSpawnFile) || !ReadText(reader, preset.WeatherCycle) || reader.elapsed() < 14)
	{
		return false;
	}
	preset.EditorKind = EViewerEditorKind(reader.r_u32());
	preset.Memory.GpuBytes = reader.r_u32();
	preset.Memory.CpuBytes = reader.r_u32();
	preset.Memory.AllowGpuResize = reader.r_u8() != 0;
	preset.Memory.AllowCpuResize = reader.r_u8() != 0;
	if (version >= 2)
	{
		if (reader.elapsed() < 1)
			return false;
		preset.PausePrimaryGame = reader.r_u8() != 0;
	}
	if (version >= 3)
	{
		if (reader.elapsed() < 1)
			return false;
		preset.SpawnActorOnlyOnSimulate = reader.r_u8() != 0;
	}
	preset.SceneFile.clear();
	preset.Role = EViewerRole::Standalone;
	preset.RemoteServer = nullptr;
	return u32(terrain.Kind) <= u32(Sandbox::ETerrainKind::PrebuiltLevel) && u32(terrain.Analytic) <= u32(Sandbox::EAnalyticPreset::Steps) &&
		   u32(preset.EditorKind) <= u32(EViewerEditorKind::MaterialEditor) && _valid(terrain.Size) && terrain.Size >= 16.f && terrain.Size <= 4096.f &&
		   _valid(terrain.Cell) && terrain.Cell >= 0.25f && terrain.Cell <= 16.f && _valid(terrain.Amplitude) && _valid(terrain.Frequency) && _valid(terrain.HeightScale) &&
		   preset.Memory.GpuBytes >= 64u * 1024u && preset.Memory.GpuBytes <= 512u * 1024u * 1024u && preset.Memory.CpuBytes >= 1024u && preset.Memory.CpuBytes <= 16u * 1024u * 1024u;
}

bool ReadHeader(IReader& reader, CMemoryWriter& preset, u32& version)
{
	if (reader.elapsed() < sizeof(u32) * 3 || reader.r_u32() != Magic)
		return false;
	version = reader.r_u32();
	if (version == 0 || version > Version)
		return false;
	const u32 bytes = reader.r_u32();
	if (bytes == 0 || bytes > 4096 || reader.elapsed() < bytes)
	{
		return false;
	}
	preset.w(reader.pointer(), bytes);
	reader.advance(bytes);
	return true;
}

xr_string Sanitize(const char* name)
{
	xr_string result;
	for (const char* current = name; current != nullptr && *current != 0 && result.size() < 64; ++current)
	{
		const u8 value = u8(*current);
		if (std::isalnum(value) || value == '_' || value == '-')
		{
			result += char(value);
		}
	}
	return result.empty() ? "scene" : result;
}

void MakePath(const char* folder, const xr_string& name, const char* extension, string_path& result)
{
	const xr_string relative = xr_string(folder) + "\\scenes\\" + name + extension;
	FS.update_path(result, _app_data_root_, relative.c_str());
}
IRHISurface* LoadPreviewTexture(const char* path)
{
	auto failure = [path](const char* reason)
	{
		Msg("! Saved scene preview: %s '%s'", reason, path);
		return static_cast<IRHISurface*>(nullptr);
	};
	std::error_code error;
	if (!std::filesystem::is_regular_file(path, error) || error)
		return failure("cannot access");
	CFileReader file(path);
	if (file.length() < 54 || file.r_u8() != 'B' || file.r_u8() != 'M')
		return failure("unsupported BMP signature");
	file.seek(10);
	const u32 dataOffset = file.r_u32();
	const u32 dibBytes = file.r_u32();
	file.seek(18);
	const s32 width = file.r_s32();
	const s32 signedHeight = file.r_s32();
	file.seek(26);
	const u16 planes = file.r_u16();
	const u16 bits = file.r_u16();
	const u32 compression = file.r_u32();
	const u64 height = signedHeight < 0 ? u64(-s64(signedHeight)) : u64(signedHeight);
	if (dibBytes < 40 || width <= 0 || height == 0 || u64(width) * height > 16u * 1024u * 1024u || planes != 1 || bits != 24 || compression != 0 || u64(dataOffset) < 14ull + dibBytes)
	{
		Msg("! Saved scene preview: bytes=%lld offset=%u dib=%u size=%d x %d planes=%u bits=%u compression=%u", (long long)file.length(), dataOffset, dibBytes, width, signedHeight, planes, bits, compression);
		return failure("unsupported BMP layout");
	}
	const u64 rowPitch = (u64(width) * 3 + 3) & ~3ull;
	const u64 imageBytes = rowPitch * height;
	if (u64(dataOffset) > u64(file.length()) || imageBytes > u64(file.length()) - dataOffset)
		return failure("truncated BMP pixels");
	if (GRHI == nullptr)
		return failure("RHI is not initialized");
	xr_vector<u8> pixels;
	pixels.resize(size_t(width) * height * 4);
	for (u32 y = 0; y < u32(height); ++y)
	{
		file.seek(dataOffset + (signedHeight < 0 ? y : u32(height) - y - 1) * rowPitch);
		for (s32 x = 0; x < width; ++x)
		{
			const u8 blue = file.r_u8();
			const u8 green = file.r_u8();
			const u8 red = file.r_u8();
			const size_t offset = (size_t(y) * width + x) * 4;
			pixels[offset] = red;
			pixels[offset + 1] = green;
			pixels[offset + 2] = blue;
			pixels[offset + 3] = 255;
		}
	}
	RHISubResource resource;
	resource.Data = pixels.data();
	resource.DataSize = width * 4;
	resource.Width = u32(width);
	resource.Height = u32(height);
	resource.RowPitch = width * 4;
	resource.DepthPitch = width * u32(height) * 4;
	resource.TextureFormat = ERHI_FORMAT::R8G8B8A8_UNORM;
	RHITextureDesc description(u32(width), u32(height), ERHI_FORMAT::R8G8B8A8_UNORM);
	description.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE;
	return GRHI->CreateTexture2D(description, resource);
}
} // namespace ViewerSceneDetail

CViewerSceneStorage::~CViewerSceneStorage()
{
	ReleasePreview();
}

void CViewerSceneStorage::ReleasePreview()
{
	if (PreviewView != nullptr)
	{
		PreviewView->Release();
	}
	if (PreviewSurface != nullptr)
	{
		PreviewSurface->Release();
	}
	PreviewView = nullptr;
	PreviewSurface = nullptr;
}

const char* CViewerSceneStorage::Folder(EViewerEditorKind kind)
{
	switch (kind)
	{
		case EViewerEditorKind::LevelSandbox: return "level_sandbox";
		case EViewerEditorKind::OgfPreview: return "ogf_viewer";
		case EViewerEditorKind::MaterialEditor: return "material_editor";
		case EViewerEditorKind::ParticleEditor: return "particle_editor";
		case EViewerEditorKind::AiEditor: return "ai_editor";
		default: return nullptr;
	}
}

void CViewerSceneStorage::Refresh(const char* folder)
{
	Scenes.clear();
	Selected.clear();
	ReleasePreview();
	if (folder == nullptr)
	{
		return;
	}
	string_path path;
	const xr_string relative = xr_string(folder) + "\\scenes";
	FS.update_path(path, _app_data_root_, relative.c_str());
	std::error_code error;
	if (!std::filesystem::is_directory(path, error))
	{
		return;
	}
	for (const std::filesystem::directory_entry& entry : std::filesystem::directory_iterator(path, error))
	{
		if (!entry.is_regular_file(error) || entry.path().extension() != ".scene")
		{
			continue;
		}
		SViewerSavedScene scene;
		scene.Name = entry.path().stem().string().c_str();
		const auto modified = entry.last_write_time(error).time_since_epoch();
		scene.ModifiedTime = error ? 0 : u64(std::max<s64>(0, std::chrono::duration_cast<std::chrono::seconds>(modified).count()));
		xr_strcpy(scene.Scene, entry.path().string().c_str());
		std::filesystem::path historyPath = entry.path();
		historyPath.replace_extension(".history");
		xr_strcpy(scene.History, historyPath.string().c_str());
		std::filesystem::path previewPath = entry.path();
		previewPath.replace_extension(".bmp");
		xr_strcpy(scene.Preview, previewPath.string().c_str());
		Scenes.push_back(scene);
	}
	std::sort(Scenes.begin(), Scenes.end(), [](const SViewerSavedScene& left, const SViewerSavedScene& right)
	{
		if (left.ModifiedTime != right.ModifiedTime)
			return left.ModifiedTime > right.ModifiedTime;
		return _stricmp(left.Name.c_str(), right.Name.c_str()) < 0;
	});
	if (!Scenes.empty())
	{
		Select(Scenes.front());
	}
	OpenRequested = true;
}

bool CViewerSceneStorage::HasScenes(EViewerEditorKind kind)
{
	CViewerSceneStorage storage;
	storage.Refresh(Folder(kind));
	return !storage.Empty();
}

bool CViewerSceneStorage::ReadPreset(const char* path, SViewerPreset& preset, u32 expectedKind)
{
	IReader* file = FS.r_open(path);
	if (file == nullptr)
	{
		return false;
	}
	CMemoryWriter block;
	u32 version = 0;
	const bool valid = ViewerSceneDetail::ReadHeader(*file, block, version);
	FS.r_close(file);
	if (!valid)
	{
		return false;
	}
	IReader fields(block.pointer(), block.size());
	SViewerPreset candidate;
	return ViewerSceneDetail::ReadPresetFields(fields, candidate, version) && fields.eof() && (expectedKind == u32(-1) || u32(candidate.EditorKind) == expectedKind) ? (preset = candidate, true) : false;
}

bool CViewerSceneStorage::Load(const char* path, u32 expectedKind, CMemoryWriter& state, xr_string& history, u64& cursor)
{
	IReader* file = FS.r_open(path);
	if (file == nullptr)
	{
		return false;
	}
	CMemoryWriter block;
	u32 version = 0;
	bool valid = ViewerSceneDetail::ReadHeader(*file, block, version);
	if (valid)
	{
		IReader fields(block.pointer(), block.size());
		SViewerPreset preset;
		const bool fieldsValid = ViewerSceneDetail::ReadPresetFields(fields, preset, version);
		const bool kindValid = u32(preset.EditorKind) == expectedKind;
		const bool stateValid = file->elapsed() >= sizeof(u32) + sizeof(u64);
		if (!fieldsValid || !fields.eof() || !kindValid || !stateValid)
		{
			Msg("! Saved scene: fields=%d eof=%d kind=%u expected=%u state-bytes=%lld file-bytes=%lld", fieldsValid, fields.eof(), u32(preset.EditorKind), expectedKind, (long long)file->elapsed(), (long long)file->length());
		}
		valid = fieldsValid && fields.eof() && kindValid && stateValid;
		if (valid)
		{
			const u32 bytes = file->r_u32();
			cursor = file->r_u64();
			valid = bytes != 0 && bytes <= ViewerSceneDetail::MaximumStateBytes && file->elapsed() >= bytes;
			if (!valid)
			{
				Msg("! Saved scene: invalid state size=%u remaining=%lld cursor=%llu", bytes, (long long)file->elapsed(), (unsigned long long)cursor);
			}
			if (valid)
			{
				state.w(file->pointer(), bytes);
			}
		}
	}
	else
	{
		Msg("! Saved scene: invalid header in '%s'", path);
	}
	FS.r_close(file);
	if (!valid)
	{
		Msg("! Saved scene: cannot decode '%s', expected editor %u", path, expectedKind);
		return false;
	}
	history = path;
	const size_t extension = history.rfind(".scene");
	if (extension != xr_string::npos)
	{
		history.replace(extension, 6, ".history");
	}
	return true;
}

bool CViewerSceneStorage::Save(CViewerSession& session, const char* folder, const char* name, const CMemoryWriter& state, CViewerEditorHistory& history)
{
	if (folder == nullptr || state.size() == 0 || state.size() > ViewerSceneDetail::MaximumStateBytes || !session.IsActive())
	{
		return false;
	}
	const xr_string safeName = ViewerSceneDetail::Sanitize(name);
	string_path scenePath, historyPath, previewPath;
	ViewerSceneDetail::MakePath(folder, safeName, ".scene", scenePath);
	ViewerSceneDetail::MakePath(folder, safeName, ".history", historyPath);
	ViewerSceneDetail::MakePath(folder, safeName, ".bmp", previewPath);
	std::error_code error;
	std::filesystem::create_directories(std::filesystem::path(scenePath).parent_path(), error);
	if (error)
	{
		return false;
	}
	if (!history.HasInitialState() && !history.Append("scene", state))
	{
		return false;
	}
	if (!history.SaveAs(historyPath))
	{
		return false;
	}
	if (!CViewerRenderer::DumpRTVToBmp(session.Renderer.SceneTargetView(), previewPath))
	{
		return false;
	}
	CMemoryWriter preset;
	ViewerSceneDetail::WritePreset(preset, session.ActivePreset());
	{
		CFileWriter file(scenePath, EFileWriterMode::Truncate);
		if (!file.valid())
		{
			return false;
		}
		file.w_u32(ViewerSceneDetail::Magic);
		file.w_u32(ViewerSceneDetail::Version);
		file.w_u32(preset.size());
		file.w(preset.pointer(), preset.size());
		file.w_u32(state.size());
		file.w_u64(history.CurrentId());
		file.w(const_cast<CMemoryWriter&>(state).pointer(), state.size());
		file.flush();
	}
	FS.file_update(scenePath);
	session.Preset.SceneFile = scenePath;
	session.GetWindowState().Preset.SceneFile = scenePath;
	session.Scenes().InvalidateRecent();
	Msg("* %s: saved scene '%s' with %u history entries and a scene preview", session.Mode()->Name(), scenePath, history.EntryCount());
	return true;
}

void CViewerSceneStorage::Select(const SViewerSavedScene& scene)
{
	if (Selected == scene.Scene)
		return;
	ReleasePreview();
	Selected = scene.Scene;
	std::error_code error;
	if (!std::filesystem::is_regular_file(scene.Preview, error) || Render == nullptr)
		return;
	PreviewSurface = ViewerSceneDetail::LoadPreviewTexture(scene.Preview);
	if (PreviewSurface == nullptr)
		Msg("! Saved scenes: cannot decode viewport preview '%s'", scene.Preview);
	if (PreviewSurface != nullptr)
		PreviewView = GRHI->CreateShaderResourceView(PreviewSurface, nullptr);
}

void CViewerSceneStorage::DrawPreviewTooltip() const
{
	if (PreviewView == nullptr || PreviewView->GetRawSRV() == nullptr || !ImGui::BeginTooltip())
		return;
	ImGui::Image(PreviewView->GetRawSRV(), ImVec2(320.f, 220.f));
	ImGui::TextDisabled("Captured from this scene's viewport.");
	ImGui::EndTooltip();
}

bool CViewerSceneStorage::OpenSelected(CViewerSession& session)
{
	SViewerRequest request;
	request.Type = EViewerRequest::StartSession;
	if (Selected.empty() || !ReadPreset(Selected.c_str(), request.Preset, u32(-1)))
	{
		Msg("! Saved scenes: '%s' is not a valid scene", Selected.c_str());
		return false;
	}
	const EViewerEditorKind requestedKind = session.GetWindowState().Preset.EditorKind;
	if (request.Preset.EditorKind != requestedKind)
	{
		Msg("! Saved scenes: '%s' belongs to editor %u, requested %u; starting a new scene of the requested type", Selected.c_str(), u32(request.Preset.EditorKind), u32(requestedKind));
		request.Preset.EditorKind = requestedKind;
		request.Preset.SceneFile.clear();
	}
	else
	{
		request.Preset.SceneFile = Selected;
		Msg("* Saved scenes: restoring '%s' for editor %u", Selected.c_str(), u32(requestedKind));
	}
	session.GetWindowState().Preset = request.Preset;
	session.GetWindowState().ShowScenePicker = false;
	session.ViewerState.RequestedEditorKind = request.Preset.EditorKind;
	session.ViewerState.StartRequested = session.PushRequest(request);
	ImGui::CloseCurrentPopup();
	return session.ViewerState.StartRequested;
}

bool CViewerSceneStorage::DeleteSelected(CViewerSession& session)
{
	if (Selected.empty())
		return false;
	bool succeeded = true;
	const std::filesystem::path scenePath = Selected.c_str();
	std::filesystem::path historyPath = scenePath;
	historyPath.replace_extension(".history");
	std::filesystem::path previewPath = scenePath;
	previewPath.replace_extension(".bmp");
	const std::filesystem::path* paths[] = { &scenePath, &historyPath, &previewPath };
	for (const std::filesystem::path* path : paths)
	{
		std::error_code error;
		std::filesystem::remove(*path, error);
		if (error)
		{
			Msg("! Saved scenes: cannot delete '%s': %s", path->string().c_str(), error.message().c_str());
			succeeded = false;
		}
	}
	if (!succeeded)
		return false;
	if (session.ActivePreset().SceneFile == Selected)
	{
		session.Preset.SceneFile.clear();
		session.GetWindowState().Preset.SceneFile.clear();
	}
	Msg("* Saved scenes: deleted '%s'", Selected.c_str());
	Selected.clear();
	ReleasePreview();
	Refresh(Folder(session.ActivePreset().EditorKind));
	session.GetWindowState().ShowScenePicker = !Scenes.empty();
	DeleteConfirmationOpen = false;
	OpenRequested = false;
	return true;
}

void CViewerSceneStorage::DrawDeleteConfirmation(CViewerSession& session)
{
	if (DeleteConfirmationRequested)
	{
		DeleteConfirmationRequested = false;
		DeleteConfirmationOpen = true;
		ImGui::OpenPopup("Delete scene");
	}
	if (!DeleteConfirmationOpen)
		return;
	ImGui::SetNextWindowSize(ImVec2(480.f, 0.f), ImGuiCond_Always);
	if (!ImGui::BeginPopupModal("Delete scene", &DeleteConfirmationOpen, ImGuiWindowFlags_NoSavedSettings))
		return;
	ImGui::Text("Are you sure that you want to delete the scene?");
	ImGui::TextDisabled("%s", std::filesystem::path(Selected.c_str()).stem().string().c_str());
	ImGui::Separator();
	const bool confirmed = ImGui::Button("Yes, delete scene");
	session.UiProbeObserve("Confirm delete scene", confirmed);
	if (confirmed)
	{
		if (DeleteSelected(session))
			ImGui::CloseCurrentPopup();
	}
	ImGui::SameLine();
	const bool cancelled = ImGui::Button("No, keep scene");
	session.UiProbeObserve("Cancel delete scene", cancelled);
	if (cancelled)
	{
		DeleteConfirmationOpen = false;
		ImGui::CloseCurrentPopup();
	}
	ImGui::EndPopup();
}

void CViewerSceneStorage::DrawOpenRecent(CViewerSession& session)
{
	if (Scenes.empty())
	{
		Refresh(Folder(session.ActivePreset().EditorKind));
		OpenRequested = false;
	}
	if (Scenes.empty())
	{
		ImGui::TextDisabled("No saved scenes");
		return;
	}
	for (const SViewerSavedScene& scene : Scenes)
	{
		ImGui::PushID(scene.Scene);
		const bool activated = ImGui::MenuItem(scene.Name.c_str());
		session.UiProbeObserve("Open recent entry", activated);
		if (ImGui::IsItemHovered())
		{
			Select(scene);
			DrawPreviewTooltip();
			session.UiProbeObserve("Recent scene preview", false);
		}
		if (activated)
		{
			Select(scene);
			OpenSelected(session);
		}
		ImGui::PopID();
	}
}

void CViewerSceneStorage::InvalidateRecent()
{
	Scenes.clear();
	Selected.clear();
	ReleasePreview();
}

void CViewerSceneStorage::DrawOpenModal(CViewerSession& session)
{
	if (OpenRequested)
	{
		ImGui::OpenPopup("Saved scenes");
		OpenRequested = false;
	}
	ImGui::SetNextWindowSize(ImVec2(720.f, 440.f), ImGuiCond_Appearing);
	if (!ImGui::BeginPopupModal("Saved scenes", nullptr, ImGuiWindowFlags_NoSavedSettings))
		return;
	const bool newScene = ImGui::Button("New scene");
	session.UiProbeObserve("New scene", newScene);
	if (newScene)
	{
		SViewerRequest request;
		request.Type = EViewerRequest::StartSession;
		request.Preset = session.GetWindowState().Preset;
		request.Preset.SceneFile.clear();
		session.GetWindowState().ShowScenePicker = false;
		session.PushRequest(request);
		ImGui::CloseCurrentPopup();
	}
	ImGui::SameLine();
	const bool cancel = ImGui::Button("Cancel");
	session.UiProbeObserve("Cancel", cancel);
	if (cancel)
	{
		session.GetWindowState().ShowScenePicker = false;
		GImGUIManager->SetCaptureInputs(!session.GetWindowState().SimulationCursorOwned);
		ImGui::CloseCurrentPopup();
	}
	ImGui::Separator();
	ImGui::BeginChild("SavedSceneList", ImVec2(330.f, 300.f), true);
	for (const SViewerSavedScene& scene : Scenes)
	{
		if (ImGui::Selectable(scene.Name.c_str(), Selected == scene.Scene))
			Select(scene);
	}
	ImGui::EndChild();
	ImGui::SameLine();
	ImGui::BeginChild("SavedScenePreview", ImVec2(0.f, 300.f), true);
	if (PreviewView != nullptr && PreviewView->GetRawSRV() != nullptr)
		ImGui::Image(PreviewView->GetRawSRV(), ImVec2(320.f, 220.f));
	else
		ImGui::TextDisabled("This scene has no readable preview.");
	ImGui::TextDisabled("The scene includes its configuration and complete history.");
	ImGui::EndChild();
	ImGui::BeginDisabled(Selected.empty());
	const bool openSelected = ImGui::Button("Open selected scene");
	session.UiProbeObserve("Open selected scene", openSelected);
	if (openSelected)
		OpenSelected(session);
	ImGui::SameLine();
	const bool deleteSelected = ImGui::Button("Delete selected scene");
	session.UiProbeObserve("Delete selected scene", deleteSelected);
	if (deleteSelected)
		DeleteConfirmationRequested = true;
	ImGui::EndDisabled();
	DrawDeleteConfirmation(session);
	ImGui::EndPopup();
}
} // namespace ImUtils::Viewer
