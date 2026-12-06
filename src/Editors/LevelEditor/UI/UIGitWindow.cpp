#include "stdafx.h"
#include "UIGitWindow.h"
#include "Editor/Utils/GitIntegration.h"
#include "Editor/Utils/GitLFSConfig.h"

#include "IconsFontAwesome7.h"

UIGitWindow::UIGitWindow()
	: IEditorWnd()
{
	CommitMessage[0] = '\0';
}

UIGitWindow::~UIGitWindow()
{
}

UIGitWindow* UIGitWindow::Form = nullptr;

void UIGitWindow::Update()
{
	if (Form)
	{
		if (!Form->IsClosed())
		{
			Form->Draw();
		}
		else
		{
			xr_delete(Form);
		}
	}
}

void UIGitWindow::Show()
{
	if (Form == nullptr)
	{
		Form = new UIGitWindow();
	}

	Form->bOpen = true;
}

void UIGitWindow::Close()
{
	xr_delete(Form);
}

void UIGitWindow::ResetBegin()
{
}

void UIGitWindow::ResetEnd()
{
}

const char* UIGitWindow::GitStatusIcon(const EGitFileInfo& Info)
{
	if (Info.IsDirectory)
	{
		return ICON_FA_FILE_LINES;
	}

	switch (Info.Status)
	{
		case EGitFileStatus::Modified:
			return ICON_FA_FILE_PEN;
		case EGitFileStatus::Added:
			return ICON_FA_FILE_CIRCLE_PLUS;
		case EGitFileStatus::Deleted:
			return ICON_FA_FILE_CIRCLE_MINUS;
		case EGitFileStatus::Renamed:
		case EGitFileStatus::Copied:
			return ICON_FA_ARROW_RIGHT_ARROW_LEFT;
		case EGitFileStatus::Untracked:
			return ICON_FA_FILE_CIRCLE_QUESTION;
		case EGitFileStatus::Ignored:
			return ICON_FA_BAN;
		case EGitFileStatus::Conflicted:
			return ICON_FA_CIRCLE_EXCLAMATION;
		default:
			return ICON_FA_FILE_LINES;
	}
}

namespace
{
	const ImVec4 ColorAccent = ImVec4(0.33f, 0.66f, 0.88f, 1.0f);
	const ImVec4 ColorSuccess = ImVec4(0.35f, 0.76f, 0.42f, 1.0f);
	const ImVec4 ColorError = ImVec4(0.88f, 0.33f, 0.31f, 1.0f);
	const ImVec4 ColorWarning = ImVec4(0.89f, 0.69f, 0.24f, 1.0f);
	const ImVec4 ColorLfs = ImVec4(0.62f, 0.52f, 0.90f, 1.0f);

	void HandCursorTooltip(const char* Tooltip)
	{
		if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
		{
			ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
			if (Tooltip)
			{
				ImGui::SetTooltip("%s", Tooltip);
			}
		}
	}

	// Small rounded label drawn behind text, e.g. the current branch or the LFS mark.
	void Badge(const char* Text, const ImVec4& Color)
	{
		const ImVec2 Padding = ImVec2(6.0f, 1.0f);
		const ImVec2 TextSize = ImGui::CalcTextSize(Text);
		// Centre the badge on a frame-height line so it matches the text around it.
		ImGui::AlignTextToFramePadding();
		ImVec2 Pos = ImGui::GetCursorScreenPos();
		Pos.y += ImGui::GetStyle().FramePadding.y - Padding.y;
		const ImVec2 Size = ImVec2(TextSize.x + Padding.x * 2.0f, TextSize.y + Padding.y * 2.0f);

		ImVec4 Back = Color;
		Back.w = 0.18f;
		ImDrawList* DrawList = ImGui::GetWindowDrawList();
		DrawList->AddRectFilled(Pos, ImVec2(Pos.x + Size.x, Pos.y + Size.y), ImGui::GetColorU32(Back), Size.y * 0.5f);
		DrawList->AddText(ImVec2(Pos.x + Padding.x, Pos.y + Padding.y), ImGui::GetColorU32(Color), Text);
		ImGui::Dummy(ImVec2(Size.x, ImGui::GetFrameHeight()));
	}

	// Text clipped to the given width with a trailing ellipsis.
	void ClippedText(ImDrawList* DrawList, ImVec2 Pos, float MaxWidth, ImU32 Color, const char* Text)
	{
		const char* End = Text + strlen(Text);
		if (ImGui::CalcTextSize(Text, End).x <= MaxWidth)
		{
			DrawList->AddText(Pos, Color, Text, End);
			return;
		}

		const float EllipsisW = ImGui::CalcTextSize("...").x;
		while (End > Text && ImGui::CalcTextSize(Text, End).x + EllipsisW > MaxWidth)
		{
			--End;
		}

		DrawList->AddText(Pos, Color, Text, End);
		DrawList->AddText(ImVec2(Pos.x + ImGui::CalcTextSize(Text, End).x, Pos.y), Color, "...");
	}

	const ImVec4 ColorDiffAddedBack = ImVec4(0.18f, 0.40f, 0.22f, 0.45f);
	const ImVec4 ColorDiffDeletedBack = ImVec4(0.50f, 0.18f, 0.18f, 0.45f);
	const ImVec4 ColorDiffHunkBack = ImVec4(0.25f, 0.30f, 0.40f, 0.35f);

	// Icon and colour for a `--name-status` letter of a commit change.
	const char* ChangeIcon(char Status, ImVec4& Color)
	{
		switch (Status)
		{
			case 'A':
				Color = ColorSuccess;
				return ICON_FA_SQUARE_PLUS;
			case 'D':
				Color = ColorError;
				return ICON_FA_SQUARE_MINUS;
			case 'R':
			case 'C':
				Color = ColorAccent;
				return ICON_FA_SQUARE_CARET_RIGHT;
			default:
				Color = ColorWarning;
				return ICON_FA_PEN_TO_SQUARE;
		}
	}

	// Compact bordered checkbox: the square is only slightly taller than a text line.
	bool SmallCheckbox(const char* Id, bool* Value)
	{
		ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(1.0f, 1.0f));
		ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 1.0f);
		const bool Changed = ImGui::Checkbox(Id, Value);
		ImGui::PopStyleVar(2);
		return Changed;
	}

	float SmallCheckboxSize()
	{
		return ImGui::GetTextLineHeight() + 2.0f;
	}

	// Right-click menu of the last item, roomier than the default popup.
	bool BeginItemMenu(const char* Id)
	{
		ImGui::OpenPopupOnItemClick(Id, ImGuiPopupFlags_MouseButtonRight);
		if (!ImGui::IsPopupOpen(Id))
		{
			return false;
		}

		ImGui::SetNextWindowSizeConstraints(ImVec2(220.0f, 0.0f), ImVec2(10000.0f, 10000.0f));
		ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(10.0f, 8.0f));
		ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(10.0f, 10.0f));
		if (!ImGui::BeginPopup(Id))
		{
			ImGui::PopStyleVar(2);
			return false;
		}

		return true;
	}

	void EndItemMenu()
	{
		ImGui::EndPopup();
		ImGui::PopStyleVar(2);
	}

	// Absolute path of a repository file. The text is UTF-8, so the path is built from char8_t:
	// a plain char string would be read in the ANSI code page and break non-Latin names.
	xr_path RepositoryFile(const xr_string& Relative)
	{
		const xr_string Absolute = Git->RepositoryRoot + "/" + Relative;
		return xr_path(std::filesystem::path(reinterpret_cast<const char8_t*>(Absolute.c_str())));
	}

	void DiffHint(const char* Text)
	{
		ImGui::SetCursorPos(ImVec2(ImGui::GetCursorPosX() + (ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(Text).x) * 0.5f, ImGui::GetCursorPosY() + ImGui::GetContentRegionAvail().y * 0.45f));
		ImGui::TextDisabled("%s", Text);
	}

	float IconButtonWidth(const char* Label)
	{
		return ImGui::CalcTextSize(Label).x + ImGui::GetStyle().FramePadding.x * 2.0f;
	}
}

void UIGitWindow::Draw()
{
	if (!bOpen)
	{
		return;
	}

	ImGui::SetNextWindowSize(ImVec2(900, 600), ImGuiCond_FirstUseEver);
	ImGui::SetNextWindowPos(ImGui::GetMainViewport()->GetCenter(), ImGuiCond_FirstUseEver, ImVec2(0.5f, 0.5f));

	if (ImGui::Begin("Git Integration", &bOpen))
	{
		if (Git && Git->IsRepository)
		{
			DrawHeader();
			ImGui::Spacing();

			DrawToolbar();
			ImGui::SameLine();
			DrawRemotesAndBranches();

			ImGui::Spacing();

			if (ImGui::BeginTabBar("##git_tabs"))
			{
				char ChangesLabel[64];
				xr_sprintf(ChangesLabel, ICON_FA_LIST_CHECK " Changes (%d)###git_changes", ChangedCount);
				if (ImGui::BeginTabItem(ChangesLabel))
				{
					const ImVec2 Avail = ImGui::GetContentRegionAvail();
					if (ImGui::BeginTable("##git_changes_split", 2, ImGuiTableFlags_Resizable | ImGuiTableFlags_BordersInnerV, Avail))
					{
						ImGui::TableSetupColumn("##changes", ImGuiTableColumnFlags_WidthFixed, 320.0f);
						ImGui::TableSetupColumn("##diff", ImGuiTableColumnFlags_WidthStretch);
						ImGui::TableNextRow(ImGuiTableRowFlags_None, Avail.y);

						ImGui::TableSetColumnIndex(0);
						DrawFilesPanel(0.0f, std::max(120.0f, Avail.y - CommitBoxHeight()));
						DrawCommitRow();

						ImGui::TableSetColumnIndex(1);
						if (ImGui::BeginChild("##git_working_diff", ImVec2(0, Avail.y), ImGuiChildFlags_None, ImGuiWindowFlags_HorizontalScrollbar))
						{
							DrawWorkingDiff();
						}
						ImGui::EndChild();

						ImGui::EndTable();
					}
					ImGui::EndTabItem();
				}

				if (ImGui::BeginTabItem(ICON_FA_CLOCK_ROTATE_LEFT " History"))
				{
					DrawHistory();
					ImGui::EndTabItem();
				}

				if (ImGui::BeginTabItem(ICON_FA_DATABASE " LFS"))
				{
					DrawLFSSettings();
					ImGui::EndTabItem();
				}

				ImGui::EndTabBar();
			}

			DrawAddRemoteDialog();
			DrawNewBranchDialog();
		}
		else
		{
			const float AvailY = ImGui::GetContentRegionAvail().y;
			ImGui::SetCursorPosY(ImGui::GetCursorPosY() + std::max(0.0f, AvailY * 0.35f));

			auto Centered = [](const char* Text, bool Disabled)
			{
				ImGui::SetCursorPosX((ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(Text).x) * 0.5f);
				Disabled ? ImGui::TextDisabled("%s", Text) : ImGui::TextUnformatted(Text);
			};

			Centered(ICON_FA_CODE_BRANCH "  Git repository not found", false);
			Centered("Run `git init` in the game data root, then press Retry.", true);
			ImGui::Spacing();

			const float RetryW = 120.0f;
			ImGui::SetCursorPosX((ImGui::GetContentRegionAvail().x - RetryW) * 0.5f);
			if (XRay::ImGui::ToolbarButton("##git_retry", ICON_FA_ARROWS_ROTATE " Retry", nullptr, ImVec2(RetryW, 0), ImDrawFlags_RoundCornersAll))
			{
				if (Git)
				{
					Git->RefreshStatus(true);
				}
			}
			HandCursorTooltip(nullptr);
		}

		ImGui::End();
	}
}

void UIGitWindow::DrawHeader()
{
	xr_string BranchName;
	{
		xrSRWLockGuard Guard(Git->Mutex, true);
		BranchName = Git->Branch;
	}

	ImGui::AlignTextToFramePadding();
	ImGui::TextColored(ColorAccent, ICON_FA_CODE_BRANCH);
	ImGui::SameLine();
	ImGui::TextUnformatted(Git->RepositoryName.c_str());
	ImGui::SameLine();
	Badge(BranchName.empty() ? "no branch" : BranchName.c_str(), ColorAccent);

	if (Git->Ahead > 0)
	{
		ImGui::SameLine();
		ImGui::TextColored(ColorWarning, ICON_FA_ARROW_UP " %u", Git->Ahead);
		if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
		{
			ImGui::SetTooltip("%u commit(s) to push", Git->Ahead);
		}
	}

	if (Git->Behind > 0)
	{
		ImGui::SameLine();
		ImGui::TextColored(ColorAccent, ICON_FA_ARROW_DOWN " %u", Git->Behind);
		if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
		{
			ImGui::SetTooltip("%u commit(s) to pull", Git->Behind);
		}
	}

	ImGui::SameLine();
	DrawTaskStatus();
	ImGui::Separator();
}

void UIGitWindow::DrawToolbar()
{
	// Same look as the Select/Add/Move action buttons: a joined group with
	// rounded outer corners, tooltip and hand cursor on hover.
	auto ToolbarBtn = [&](const char* id, const char* label, const char* tooltip, ImDrawFlags flags, auto&& OnClick)
	{
		if (XRay::ImGui::ToolbarButton(id, label, nullptr, ImVec2(0, 0), flags))
		{
			OnClick();
		}
		HandCursorTooltip(tooltip);
	};

	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(0, 0));
	ToolbarBtn("##git_push", ICON_FA_UPLOAD " Push", "Push commits to remote", ImDrawFlags_RoundCornersLeft, []() { Git->Push(); });
	ImGui::SameLine();
	ToolbarBtn("##git_pull", ICON_FA_DOWNLOAD " Pull", "Pull commits from remote", ImDrawFlags_RoundCornersNone, []() { Git->Pull(); });
	ImGui::SameLine();
	ToolbarBtn("##git_fetch", ICON_FA_CLOUD_ARROW_DOWN " Fetch", "Fetch from remote without merging", ImDrawFlags_RoundCornersNone, []() { Git->Fetch(); });
	ImGui::SameLine();
	ToolbarBtn("##git_refresh", ICON_FA_ARROWS_ROTATE " Refresh", "Refresh git status", ImDrawFlags_RoundCornersRight, []() { Git->RefreshStatus(true); });
	ImGui::PopStyleVar();
}

void UIGitWindow::DrawFilesPanel(float Width, float Height)
{
	xr_vector<std::pair<xr_string, EGitFileInfo>> Files;
	Git->GetFiles(Files);
	std::sort(Files.begin(), Files.end(), [](const auto& A, const auto& B)
			  { return A.first < B.first; });

	const s64 Now = std::chrono::steady_clock::now().time_since_epoch().count();
	const s64 PendingTimeout = std::chrono::duration_cast<std::chrono::steady_clock::duration>(std::chrono::seconds(15)).count();

	auto ResolveStaged = [&](const xr_string& FilePath, bool Actual) -> bool
	{
		auto It = PendingStage.find(FilePath);
		if (It == PendingStage.end())
		{
			return Actual;
		}

		if (It->second.first == Actual || Now - It->second.second > PendingTimeout)
		{
			PendingStage.erase(It);
			return Actual;
		}

		return It->second.first;
	};

	ChangedCount = static_cast<int>(Files.size());
	StagedCount = 0;
	for (const auto& [MarkedPath, MarkedInfo] : Files)
	{
		if (ResolveStaged(MarkedPath, MarkedInfo.Staged))
		{
			++StagedCount;
		}
	}

	// The selected file disappears after a commit or discard.
	bool SelectedExists = false;
	for (const auto& [FilePath, Info] : Files)
	{
		if (FilePath == SelectedChange)
		{
			SelectedExists = true;
			break;
		}
	}

	if (!SelectedExists)
	{
		SelectedChange = Files.empty() ? xr_string() : Files.front().first;
	}

	if (!ImGui::BeginChild("##git_files", ImVec2(Width, Height)))
	{
		ImGui::EndChild();
		return;
	}

	const ImGuiStyle& Style = ImGui::GetStyle();

	// Filter
	ImGui::SetNextItemWidth(-1.0f);
	ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 1.0f);
	ImGui::InputTextWithHint("##git_filter", ICON_FA_FILTER " Filter", FilterText, sizeof(FilterText));
	ImGui::PopStyleVar();

	xr_string Filter = FilterText;
	std::transform(Filter.begin(), Filter.end(), Filter.begin(), [](char C) { return static_cast<char>(tolower(static_cast<unsigned char>(C))); });

	// "N changed files" with the stage-all checkbox.
	bool AllStaged = ChangedCount > 0 && StagedCount == ChangedCount;
	ImGui::BeginDisabled(Files.empty());
	ImGui::SetCursorPosX(ImGui::GetCursorPosX() + Style.FramePadding.x * 0.5f);
	ImGui::SetCursorPosY(ImGui::GetCursorPosY() + (ImGui::GetFrameHeight() - SmallCheckboxSize()) * 0.5f);
	if (SmallCheckbox("##git_mark_all", &AllStaged))
	{
		for (const auto& [MarkedPath, MarkedInfo] : Files)
		{
			PendingStage[MarkedPath] = {AllStaged, Now};
		}

		if (AllStaged)
		{
			Git->StageAll();
		}
		else
		{
			Git->UnstageAll();
		}
	}
	ImGui::EndDisabled();
	HandCursorTooltip(AllStaged ? "Unstage all" : "Stage all");

	ImGui::SameLine();
	ImGui::AlignTextToFramePadding();
	ImGui::Text("%d changed file%s", ChangedCount, ChangedCount == 1 ? "" : "s");
	ImGui::Separator();

	const float ListH = ImGui::GetContentRegionAvail().y;
	if (ImGui::BeginChild("##git_files_list", ImVec2(0, ListH)))
	{
		if (Files.empty())
		{
			const char* Title = ICON_FA_CIRCLE_CHECK "  No local changes";
			ImGui::SetCursorPos(ImVec2((ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(Title).x) * 0.5f, ImGui::GetContentRegionAvail().y * 0.4f));
			ImGui::TextColored(ColorSuccess, "%s", Title);
		}

		const float RowH = ImGui::GetFrameHeight() + 2.0f;
		const float BoxSize = SmallCheckboxSize();
		ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(Style.ItemSpacing.x, 0.0f));

		for (int Index = 0; Index < static_cast<int>(Files.size()); ++Index)
		{
			const auto& [Path, Info] = Files[Index];
			// Original case for display and git commands; Path is the lower-case key.
			const xr_string& GitPath = Info.Path.empty() ? Path : Info.Path;

			if (!Filter.empty())
			{
				xr_string Lower = Path;
				std::transform(Lower.begin(), Lower.end(), Lower.begin(), [](char C) { return static_cast<char>(tolower(static_cast<unsigned char>(C))); });
				if (Lower.find(Filter) == xr_string::npos)
				{
					continue;
				}
			}

			ImGui::PushID(Index);

			const ImVec2 Pos = ImGui::GetCursorScreenPos();
			const float Width = ImGui::GetContentRegionAvail().x;

			// Whole-row selectable under the checkbox and the text.
			ImGui::SetNextItemAllowOverlap();
			if (ImGui::Selectable("##row", Path == SelectedChange, ImGuiSelectableFlags_None, ImVec2(Width, RowH)))
			{
				SelectedChange = Path;
			}

			if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
			{
				ImGui::SetTooltip("%s\n%s%s", GitPath.c_str(), GitStatusText(Info), Info.Lfs ? " (LFS)" : "");
			}

			if (BeginItemMenu("##file_menu"))
			{
				if (ImGui::MenuItem(ICON_FA_COPY " Copy path"))
				{
					ImGui::SetClipboardText(GitPath.c_str());
				}
				ImGui::Separator();
				if (ImGui::MenuItem(ICON_FA_ROTATE_LEFT " Discard changes..."))
				{
					PendingDiscard = GitPath;
				}
				EndItemMenu();
			}

			// Checkbox: stage/unstage the file
			ImGui::SetCursorScreenPos(ImVec2(Pos.x + Style.FramePadding.x * 0.5f, Pos.y + (RowH - BoxSize) * 0.5f));
			bool Staged = ResolveStaged(Path, Info.Staged);
			if (SmallCheckbox("##stage", &Staged))
			{
				PendingStage[Path] = {Staged, Now};

				if (Staged)
				{
					Git->Stage(RepositoryFile(GitPath));
				}
				else
				{
					Git->Unstage(RepositoryFile(GitPath));
				}
			}

			ImDrawList* DrawList = ImGui::GetWindowDrawList();
			const char* Icon = GitStatusIcon(Info);
			const float IconW = ImGui::CalcTextSize(Icon).x;
			const float TextY = Pos.y + (RowH - ImGui::GetTextLineHeight()) * 0.5f;
			DrawList->AddText(ImVec2(Pos.x + Width - IconW - Style.FramePadding.x, TextY), GitStatusColor(Info), Icon);

			float RightW = IconW + Style.FramePadding.x * 2.0f;
			if (Info.Lfs)
			{
				const float LfsW = ImGui::CalcTextSize("LFS").x;
				RightW += LfsW + Style.ItemSpacing.x;
				DrawList->AddText(ImVec2(Pos.x + Width - RightW + Style.FramePadding.x, TextY), ImGui::GetColorU32(ColorLfs), "LFS");
			}

			// Directory dimmed, file name bright; the name keeps priority when space runs out.
			const float TextStartX = Pos.x + Style.FramePadding.x * 0.5f + BoxSize + Style.ItemSpacing.x;
			const float TextAreaW = Pos.x + Width - RightW - TextStartX;
			const size_t Slash = GitPath.find_last_of('/');
			const char* Name = Slash == xr_string::npos ? GitPath.c_str() : GitPath.c_str() + Slash + 1;
			const float NameW = std::min(ImGui::CalcTextSize(Name).x, TextAreaW);
			float TextX = TextStartX;

			if (Slash != xr_string::npos)
			{
				const xr_string Directory = GitPath.substr(0, Slash + 1);
				const float DirectoryW = std::min(ImGui::CalcTextSize(Directory.c_str()).x, TextAreaW - NameW);
				if (DirectoryW > ImGui::CalcTextSize("...").x)
				{
					ClippedText(DrawList, ImVec2(TextX, TextY), DirectoryW, ImGui::GetColorU32(ImGuiCol_TextDisabled), Directory.c_str());
					TextX += DirectoryW;
				}
			}

			if (NameW > 0.0f)
			{
				ClippedText(DrawList, ImVec2(TextX, TextY), NameW, ImGui::GetColorU32(ImGuiCol_Text), Name);
			}

			ImGui::SetCursorScreenPos(ImVec2(Pos.x, Pos.y + RowH));
			ImGui::Dummy(ImVec2(0, 0));

			ImGui::PopID();
		}

		ImGui::PopStyleVar();
	}
	ImGui::EndChild();

	if (!PendingDiscard.empty() && !ImGui::IsPopupOpen("Discard changes?"))
	{
		ImGui::OpenPopup("Discard changes?");
	}

	ImGui::SetNextWindowPos(ImGui::GetMainViewport()->GetCenter(), ImGuiCond_Appearing, ImVec2(0.5f, 0.5f));
	ImGui::SetNextWindowSizeConstraints(ImVec2(420.0f, 0.0f), ImVec2(900.0f, 10000.0f));
	ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(18.0f, 14.0f));
	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(8.0f, 8.0f));
	const bool DiscardOpen = ImGui::BeginPopupModal("Discard changes?", nullptr, ImGuiWindowFlags_AlwaysAutoResize);
	ImGui::PopStyleVar(2);

	if (DiscardOpen)
	{
		ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(8.0f, 8.0f));

		// Warning icon next to the message, file path below in its own frame.
		ImGui::TextColored(ColorWarning, ICON_FA_TRIANGLE_EXCLAMATION);
		ImGui::SameLine();
		ImGui::TextUnformatted("Discard local changes to this file?");

		const size_t Slash = PendingDiscard.find_last_of('/');
		ImGui::PushStyleColor(ImGuiCol_ChildBg, ImGui::GetStyleColorVec4(ImGuiCol_FrameBg));
		ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(10.0f, 6.0f));
		if (ImGui::BeginChild("##discard_path", ImVec2(0, ImGui::GetTextLineHeight() + 12.0f), ImGuiChildFlags_AlwaysUseWindowPadding))
		{
			if (Slash != xr_string::npos)
			{
				ImGui::TextDisabled("%.*s", static_cast<int>(Slash + 1), PendingDiscard.c_str());
				ImGui::SameLine(0.0f, 0.0f);
			}
			ImGui::TextUnformatted(Slash == xr_string::npos ? PendingDiscard.c_str() : PendingDiscard.c_str() + Slash + 1);
		}
		ImGui::EndChild();
		ImGui::PopStyleVar();
		ImGui::PopStyleColor();

		ImGui::TextDisabled("The changes cannot be restored.");
		ImGui::Spacing();

		// Buttons on the right, the destructive one in red; Escape cancels.
		const float ButtonW = 110.0f;
		ImGui::SetCursorPosX(ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x - ButtonW * 2.0f - ImGui::GetStyle().ItemSpacing.x);

		bool Cancel = XRay::ImGui::ToolbarButton("##git_discard_cancel", "Cancel", nullptr, ImVec2(ButtonW, 0), ImDrawFlags_RoundCornersAll);
		Cancel |= ImGui::IsKeyPressed(ImGuiKey_Escape);

		ImGui::SameLine();
		ImGui::PushStyleColor(ImGuiCol_Button, ImVec4(0.62f, 0.20f, 0.20f, 1.0f));
		ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0.75f, 0.25f, 0.25f, 1.0f));
		ImGui::PushStyleColor(ImGuiCol_ButtonActive, ImVec4(0.52f, 0.16f, 0.16f, 1.0f));
		const bool Confirm = ImGui::Button(ICON_FA_ROTATE_LEFT " Discard", ImVec2(ButtonW, ImGui::GetItemRectSize().y));
		ImGui::PopStyleColor(3);

		if (Confirm)
		{
			Git->Discard(RepositoryFile(PendingDiscard));
		}

		if (Confirm || Cancel)
		{
			PendingDiscard.clear();
			ImGui::CloseCurrentPopup();
		}

		ImGui::PopStyleVar();
		ImGui::EndPopup();
	}

	ImGui::EndChild();
}

void UIGitWindow::DrawTaskStatus()
{
	xr_string CurrentTask;
	{
		xrSRWLockGuard Guard(Git->Mutex, true);
		CurrentTask = Git->TaskName;
	}

	const EGitTaskState CurrentState = Git->TaskState.load();

	ImVec4 StateColor = ImGui::GetStyle().Colors[ImGuiCol_TextDisabled];
	const char* Icon = ICON_FA_CIRCLE;
	const char* Suffix = "";
	switch (CurrentState)
	{
		case EGitTaskState::Running:
			StateColor = ColorAccent;
			Icon = ICON_FA_SPINNER;
			Suffix = "...";
			break;
		case EGitTaskState::Succeeded:
			StateColor = ColorSuccess;
			Icon = ICON_FA_CIRCLE_CHECK;
			break;
		case EGitTaskState::Failed:
			StateColor = ColorError;
			Icon = ICON_FA_CIRCLE_XMARK;
			Suffix = " failed";
			break;
		case EGitTaskState::Idle:
		default:
			break;
	}

	char Label[256];
	xr_sprintf(Label, "%s  %s%s", Icon, CurrentTask.empty() ? "Idle" : CurrentTask.c_str(), Suffix);

	const float LabelW = ImGui::CalcTextSize(Label).x;
	const float RightX = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x - LabelW;
	if (RightX > ImGui::GetCursorPosX())
	{
		ImGui::SetCursorPosX(RightX);
	}

	ImGui::TextColored(StateColor, "%s", Label);
	if (CurrentState == EGitTaskState::Failed && ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
	{
		ImGui::SetTooltip("See the log for git output");
	}
}

void UIGitWindow::DrawRemotesAndBranches()
{
	xr_vector<xr_string> Remotes;
	xr_vector<xr_string> Branches;
	Git->GetRemotes(Remotes);
	Git->GetBranches(Branches);

	xr_string CurrentRemote;
	xr_string CurrentBranch;
	{
		xrSRWLockGuard Guard(Git->Mutex, true);
		CurrentRemote = Git->SelectedRemote;
		CurrentBranch = Git->Branch;
	}

	if (CurrentRemote.empty())
	{
		CurrentRemote = Git->ResolveRemote();
	}

	// Right-aligned group: [server] remote [+]   [branch] branch [+]
	// Wraps under the toolbar when the window is too narrow and shrinks the combos to fit.
	const float Spacing = ImGui::GetStyle().ItemSpacing.x;
	const float PlusW = IconButtonWidth(ICON_FA_PLUS);
	const float FixedW = ImGui::CalcTextSize(ICON_FA_SERVER).x + ImGui::CalcTextSize(ICON_FA_CODE_BRANCH).x + PlusW * 2.0f + Spacing * 7.0f;
	float RemoteW = 140.0f;
	float BranchW = 180.0f;
	if (ImGui::GetContentRegionAvail().x < FixedW + RemoteW + BranchW)
	{
		ImGui::NewLine();
		const float Scale = std::clamp((ImGui::GetContentRegionAvail().x - FixedW) / (RemoteW + BranchW), 0.3f, 1.0f);
		RemoteW *= Scale;
		BranchW *= Scale;
	}
	const float GroupW = FixedW + RemoteW + BranchW;
	const float RightX = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x - GroupW;
	if (RightX > ImGui::GetCursorPosX())
	{
		ImGui::SetCursorPosX(RightX);
	}

	ImGui::AlignTextToFramePadding();
	ImGui::TextDisabled(ICON_FA_SERVER);
	if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
	{
		ImGui::SetTooltip("Remote");
	}

	ImGui::SameLine();
	ImGui::SetNextItemWidth(RemoteW);
	if (ImGui::BeginCombo("##git_remote", CurrentRemote.empty() ? "no remote" : CurrentRemote.c_str()))
	{
		for (const auto& Remote : Remotes)
		{
			const bool Selected = Remote == CurrentRemote;
			if (ImGui::Selectable(Remote.c_str(), Selected))
			{
				xrSRWLockGuard Guard(Git->Mutex);
				Git->SelectedRemote = Remote;
			}
			if (Selected)
			{
				ImGui::SetItemDefaultFocus();
			}
		}

		if (Remotes.empty())
		{
			ImGui::TextDisabled("No remotes configured");
		}

		ImGui::EndCombo();
	}

	ImGui::SameLine();
	if (XRay::ImGui::ToolbarButton("##git_add_remote", ICON_FA_PLUS, nullptr, ImVec2(0, 0), ImDrawFlags_RoundCornersAll))
	{
		ImGui::OpenPopup("Add Remote");
	}
	HandCursorTooltip("Add remote");

	ImGui::SameLine(0.0f, Spacing * 2.0f);
	ImGui::TextDisabled(ICON_FA_CODE_BRANCH);
	if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
	{
		ImGui::SetTooltip("Branch");
	}

	ImGui::SameLine();
	ImGui::SetNextItemWidth(BranchW);
	if (ImGui::BeginCombo("##git_branch", CurrentBranch.empty() ? "no branch" : CurrentBranch.c_str()))
	{
		for (const auto& BranchName : Branches)
		{
			const bool Selected = BranchName == CurrentBranch;
			if (ImGui::Selectable(BranchName.c_str(), Selected) && !Selected)
			{
				Git->CheckoutBranch(BranchName.c_str());
			}
			if (Selected)
			{
				ImGui::SetItemDefaultFocus();
			}
		}
		ImGui::EndCombo();
	}
	if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
	{
		ImGui::SetTooltip("Switch branch (checkout)");
	}

	ImGui::SameLine();
	if (XRay::ImGui::ToolbarButton("##git_new_branch", ICON_FA_PLUS, nullptr, ImVec2(0, 0), ImDrawFlags_RoundCornersAll))
	{
		ImGui::OpenPopup("New Branch");
	}
	HandCursorTooltip("Create branch");
}

float UIGitWindow::CommitBoxHeight()
{
	const ImGuiStyle& Style = ImGui::GetStyle();
	return Style.ItemSpacing.y * 4.0f + ImGui::GetFrameHeight() * 2.0f + ImGui::GetTextLineHeight() * 4.0f + Style.FramePadding.y * 2.0f;
}

void UIGitWindow::DrawCommitRow()
{
	ImGui::Separator();

	ImGui::SetNextItemWidth(-1.0f);
	ImGui::InputTextWithHint("##git_commit_summary", "Summary (required)", CommitMessage, sizeof(CommitMessage));

	const float DescriptionH = ImGui::GetTextLineHeight() * 4.0f + ImGui::GetStyle().FramePadding.y * 2.0f;
	ImGui::InputTextMultiline("##git_commit_description", CommitDescription, sizeof(CommitDescription), ImVec2(-1.0f, DescriptionH));

	// Multiline inputs have no hint: draw it over the empty field.
	if (CommitDescription[0] == '\0' && !ImGui::IsItemActive())
	{
		const ImVec2 Min = ImGui::GetItemRectMin();
		const ImVec2 Padding = ImGui::GetStyle().FramePadding;
		ImGui::GetWindowDrawList()->AddText(ImVec2(Min.x + Padding.x, Min.y + Padding.y), ImGui::GetColorU32(ImGuiCol_TextDisabled), "Description");
	}

	xr_string BranchName;
	{
		xrSRWLockGuard Guard(Git->Mutex, true);
		BranchName = Git->Branch;
	}

	const bool CanCommit = CommitMessage[0] != '\0' && StagedCount > 0;

	char CommitLabel[256];
	xr_sprintf(CommitLabel, ICON_FA_CODE_COMMIT " Commit %d file%s to %s", StagedCount, StagedCount == 1 ? "" : "s", BranchName.empty() ? "HEAD" : BranchName.c_str());

	ImGui::BeginDisabled(!CanCommit);
	ImGui::PushStyleColor(ImGuiCol_Button, ImVec4(0.16f, 0.38f, 0.66f, 1.0f));
	ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0.20f, 0.45f, 0.78f, 1.0f));
	ImGui::PushStyleColor(ImGuiCol_ButtonActive, ImVec4(0.13f, 0.32f, 0.56f, 1.0f));
	bool DoCommit = ImGui::Button(CommitLabel, ImVec2(-1.0f, 0.0f));
	ImGui::PopStyleColor(3);
	ImGui::EndDisabled();

	if (ImGui::IsItemHovered(ImGuiHoveredFlags_AllowWhenDisabled | ImGuiHoveredFlags_DelayShort))
	{
		if (CanCommit)
		{
			ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
			ImGui::SetTooltip("Commit the checked files (Ctrl+Enter)");
		}
		else
		{
			ImGui::SetTooltip("%s", StagedCount == 0 ? "Check files to commit" : "Enter a summary");
		}
	}

	if (CanCommit && ImGui::GetIO().KeyCtrl && ImGui::IsKeyPressed(ImGuiKey_Enter) && ImGui::IsWindowFocused(ImGuiFocusedFlags_RootAndChildWindows))
	{
		DoCommit = true;
	}

	if (DoCommit)
	{
		xr_string Message = CommitMessage;
		if (CommitDescription[0] != '\0')
		{
			Message += "\n\n";
			Message += CommitDescription;
		}

		Git->Commit(Message);
		CommitMessage[0] = '\0';
		CommitDescription[0] = '\0';
	}
}

void UIGitWindow::DrawWorkingDiff()
{
	if (SelectedChange.empty())
	{
		DiffHint("Select a file to see its changes");
		return;
	}

	xr_vector<std::pair<xr_string, EGitFileInfo>> Files;
	Git->GetFiles(Files);

	bool Untracked = false;
	xr_string GitPath = SelectedChange;
	for (const auto& [Path, Info] : Files)
	{
		if (Path == SelectedChange)
		{
			Untracked = Info.Status == EGitFileStatus::Untracked;
			GitPath = Info.Path.empty() ? Path : Info.Path;
			break;
		}
	}

	Git->LoadWorkingDiff(GitPath, Untracked);
	DrawDiffView(GitPath, Git->WorkingDiffKeyFor(GitPath));
}

void UIGitWindow::DrawHistory()
{
	xr_vector<SGitCommit> Commits;
	Git->GetHistory(Commits);

	if (Commits.empty())
	{
		ImGui::TextDisabled("No commits yet.");
		return;
	}

	const SGitCommit* Selected = nullptr;
	for (const SGitCommit& Commit : Commits)
	{
		if (Commit.Hash == SelectedCommit)
		{
			Selected = &Commit;
			break;
		}
	}

	// Commit list | commit header with its files and the diff of the selected file.
	const ImVec2 Avail = ImGui::GetContentRegionAvail();
	if (!ImGui::BeginTable("##git_history_split", 2, ImGuiTableFlags_Resizable | ImGuiTableFlags_BordersInnerV, Avail))
	{
		return;
	}

	ImGui::TableSetupColumn("##commits", ImGuiTableColumnFlags_WidthFixed, 280.0f);
	ImGui::TableSetupColumn("##details", ImGuiTableColumnFlags_WidthStretch);
	ImGui::TableNextRow(ImGuiTableRowFlags_None, Avail.y);

	ImGui::TableSetColumnIndex(0);
	if (ImGui::BeginChild("##git_commit_list", ImVec2(0, Avail.y)))
	{
		DrawCommitList(Commits);
	}
	ImGui::EndChild();

	ImGui::TableSetColumnIndex(1);
	if (Selected)
	{
		DrawCommitDetails(*Selected, Avail.y);
	}
	else
	{
		const char* Hint = "Select a commit to see its changes";
		ImGui::SetCursorPos(ImVec2(ImGui::GetCursorPosX() + (ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(Hint).x) * 0.5f, ImGui::GetCursorPosY() + Avail.y * 0.45f));
		ImGui::TextDisabled("%s", Hint);
	}

	ImGui::EndTable();
}

void UIGitWindow::DrawCommitList(const xr_vector<SGitCommit>& Commits)
{
	const ImGuiStyle& Style = ImGui::GetStyle();
	const float LineH = ImGui::GetTextLineHeight();
	const float RowH = LineH * 2.0f + Style.FramePadding.y * 3.0f;
	const ImU32 TextColor = ImGui::GetColorU32(ImGuiCol_Text);
	const ImU32 DimColor = ImGui::GetColorU32(ImGuiCol_TextDisabled);
	const ImU32 LineColor = ImGui::GetColorU32(ImGuiCol_Separator, 0.5f);

	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(0, 0));

	ImGuiListClipper Clipper;
	Clipper.Begin(static_cast<int>(Commits.size()), RowH);
	while (Clipper.Step())
	{
		for (int Index = Clipper.DisplayStart; Index < Clipper.DisplayEnd; ++Index)
		{
			const SGitCommit& Commit = Commits[Index];
			ImGui::PushID(Index);

			const ImVec2 Pos = ImGui::GetCursorScreenPos();
			const float Width = ImGui::GetContentRegionAvail().x;
			if (ImGui::Selectable("##commit", Commit.Hash == SelectedCommit, ImGuiSelectableFlags_None, ImVec2(Width, RowH)))
			{
				SelectedCommit = Commit.Hash;
				SelectedFile.clear();
				Git->LoadCommitChanges(Commit.Hash);
			}

			if (BeginItemMenu("##commit_menu"))
			{
				if (ImGui::MenuItem(ICON_FA_COPY " Copy hash"))
				{
					ImGui::SetClipboardText(Commit.Hash.c_str());
				}
				if (ImGui::MenuItem(ICON_FA_COPY " Copy message"))
				{
					ImGui::SetClipboardText(Commit.Subject.c_str());
				}
				EndItemMenu();
			}

			ImDrawList* DrawList = ImGui::GetWindowDrawList();
			const float TextX = Pos.x + Style.FramePadding.x;
			const float TextW = Width - Style.FramePadding.x * 2.0f;
			ClippedText(DrawList, ImVec2(TextX, Pos.y + Style.FramePadding.y), TextW, TextColor, Commit.Subject.c_str());

			char Meta[256];
			xr_sprintf(Meta, ICON_FA_USER " %s  -  %s", Commit.Author.c_str(), Commit.Date.c_str());
			ClippedText(DrawList, ImVec2(TextX, Pos.y + Style.FramePadding.y * 2.0f + LineH), TextW, DimColor, Meta);

			DrawList->AddLine(ImVec2(Pos.x, Pos.y + RowH - 1.0f), ImVec2(Pos.x + Width, Pos.y + RowH - 1.0f), LineColor);

			ImGui::PopID();
		}
	}
	Clipper.End();

	ImGui::PopStyleVar();
}

void UIGitWindow::DrawCommitDetails(const SGitCommit& Commit, float Height)
{
	xr_string ChangesHash;
	xr_vector<SGitCommitChange> Changes;
	bool Loading = false;
	Git->GetCommitChanges(ChangesHash, Changes, Loading);

	if (ChangesHash != Commit.Hash)
	{
		Git->LoadCommitChanges(Commit.Hash);
		Loading = true;
		Changes.clear();
	}

	int TotalAdded = 0;
	int TotalDeleted = 0;
	for (const SGitCommitChange& Change : Changes)
	{
		TotalAdded += std::max(Change.Added, 0);
		TotalDeleted += std::max(Change.Deleted, 0);
	}

	// Header: subject, author, hash and the total line counts.
	const float HeaderStartY = ImGui::GetCursorPosY();
	ImGui::TextUnformatted(Commit.Subject.c_str());
	ImGui::TextDisabled(ICON_FA_USER " %s", Commit.Author.c_str());
	ImGui::SameLine();
	ImGui::TextDisabled("  " ICON_FA_CODE_COMMIT " %s", Commit.ShortHash.c_str());
	if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
	{
		ImGui::SetMouseCursor(ImGuiMouseCursor_Hand);
		ImGui::SetTooltip("%s\nClick to copy", Commit.Hash.c_str());
	}
	if (ImGui::IsItemClicked())
	{
		ImGui::SetClipboardText(Commit.Hash.c_str());
	}
	ImGui::SameLine();
	ImGui::TextDisabled("  %s", Commit.Date.c_str());

	char Totals[64];
	xr_sprintf(Totals, "+%d", TotalAdded);
	char TotalsDeleted[64];
	xr_sprintf(TotalsDeleted, "-%d", TotalDeleted);
	const float TotalsW = ImGui::CalcTextSize(Totals).x + ImGui::CalcTextSize(TotalsDeleted).x + ImGui::GetStyle().ItemSpacing.x;
	ImGui::SameLine(std::max(ImGui::GetCursorPosX(), ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x - TotalsW));
	ImGui::TextColored(ColorSuccess, "%s", Totals);
	ImGui::SameLine();
	ImGui::TextColored(ColorError, "%s", TotalsDeleted);
	ImGui::Separator();

	const float BodyH = std::max(50.0f, Height - (ImGui::GetCursorPosY() - HeaderStartY));
	if (!ImGui::BeginTable("##git_commit_body", 2, ImGuiTableFlags_Resizable | ImGuiTableFlags_BordersInnerV, ImVec2(0, BodyH)))
	{
		return;
	}

	ImGui::TableSetupColumn("##files", ImGuiTableColumnFlags_WidthFixed, 300.0f);
	ImGui::TableSetupColumn("##diff", ImGuiTableColumnFlags_WidthStretch);
	ImGui::TableNextRow(ImGuiTableRowFlags_None, BodyH);

	// Changed files: directory dimmed, file name bright, status icon on the right.
	ImGui::TableSetColumnIndex(0);
	if (ImGui::BeginChild("##git_commit_files", ImVec2(0, BodyH)))
	{
		char FilesTitle[64];
		if (Loading)
		{
			xr_sprintf(FilesTitle, ICON_FA_SPINNER " Loading...");
		}
		else
		{
			xr_sprintf(FilesTitle, "%d changed file%s", static_cast<int>(Changes.size()), Changes.size() == 1 ? "" : "s");
		}
		ImGui::SetCursorPosX(ImGui::GetCursorPosX() + (ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(FilesTitle).x) * 0.5f);
		ImGui::TextUnformatted(FilesTitle);
		ImGui::Separator();

		if (!Loading && SelectedFile.empty() && !Changes.empty())
		{
			SelectedFile = Changes.front().Path;
		}

		const ImGuiStyle& Style = ImGui::GetStyle();
		const float RowH = ImGui::GetFrameHeight();
		ImGuiListClipper Clipper;
		Clipper.Begin(static_cast<int>(Changes.size()), RowH);
		while (Clipper.Step())
		{
			for (int Index = Clipper.DisplayStart; Index < Clipper.DisplayEnd; ++Index)
			{
				const SGitCommitChange& Change = Changes[Index];
				ImGui::PushID(Index);

				const ImVec2 Pos = ImGui::GetCursorScreenPos();
				const float Width = ImGui::GetContentRegionAvail().x;
				if (ImGui::Selectable("##file", Change.Path == SelectedFile, ImGuiSelectableFlags_None, ImVec2(Width, RowH - Style.ItemSpacing.y)))
				{
					SelectedFile = Change.Path;
				}

				if (ImGui::IsItemHovered(ImGuiHoveredFlags_DelayShort))
				{
					if (Change.Added < 0)
					{
						ImGui::SetTooltip("%s\nBinary file", Change.Path.c_str());
					}
					else
					{
						ImGui::SetTooltip("%s\n+%d -%d", Change.Path.c_str(), Change.Added, Change.Deleted);
					}
				}

				if (BeginItemMenu("##file_menu"))
				{
					if (ImGui::MenuItem(ICON_FA_COPY " Copy path"))
					{
						ImGui::SetClipboardText(Change.Path.c_str());
					}
					EndItemMenu();
				}

				ImVec4 IconColor;
				const char* Icon = ChangeIcon(Change.Status, IconColor);
				const float IconW = ImGui::CalcTextSize(Icon).x;
				const float TextY = Pos.y + (RowH - Style.ItemSpacing.y - ImGui::GetTextLineHeight()) * 0.5f;

				ImDrawList* DrawList = ImGui::GetWindowDrawList();
				DrawList->AddText(ImVec2(Pos.x + Width - IconW - Style.FramePadding.x, TextY), ImGui::GetColorU32(IconColor), Icon);

				// Keep the file name visible: the directory gets whatever space is left.
				const size_t Slash = Change.Path.find_last_of('/');
				const char* Name = Slash == xr_string::npos ? Change.Path.c_str() : Change.Path.c_str() + Slash + 1;
				const float TextAreaW = Width - IconW - Style.FramePadding.x * 3.0f;
				const float NameW = std::min(ImGui::CalcTextSize(Name).x, TextAreaW);
				float TextX = Pos.x + Style.FramePadding.x;

				if (Slash != xr_string::npos)
				{
					const xr_string Directory = Change.Path.substr(0, Slash + 1);
					const float DirectoryW = std::min(ImGui::CalcTextSize(Directory.c_str()).x, TextAreaW - NameW);
					if (DirectoryW > ImGui::CalcTextSize("...").x)
					{
						ClippedText(DrawList, ImVec2(TextX, TextY), DirectoryW, ImGui::GetColorU32(ImGuiCol_TextDisabled), Directory.c_str());
						TextX += DirectoryW;
					}
				}

				ClippedText(DrawList, ImVec2(TextX, TextY), NameW, ImGui::GetColorU32(ImGuiCol_Text), Name);

				ImGui::PopID();
			}
		}
		Clipper.End();
	}
	ImGui::EndChild();

	ImGui::TableSetColumnIndex(1);
	if (ImGui::BeginChild("##git_commit_diff", ImVec2(0, BodyH), ImGuiChildFlags_None, ImGuiWindowFlags_HorizontalScrollbar))
	{
		DrawCommitDiff(Commit.Hash);
	}
	ImGui::EndChild();

	ImGui::EndTable();
}

void UIGitWindow::ParseDiff(const xr_string& Diff)
{
	DiffLines.clear();

	int OldLine = 0;
	int NewLine = 0;
	bool InHunk = false;

	size_t Start = 0;
	while (Start < Diff.size())
	{
		size_t End = Diff.find('\n', Start);
		if (End == xr_string::npos)
		{
			End = Diff.size();
		}

		xr_string Line = Diff.substr(Start, End - Start);
		Start = End + 1;

		if (!Line.empty() && Line.back() == '\r')
		{
			Line.pop_back();
		}

		// ImGui does not expand tabs.
		for (size_t Tab = Line.find('\t'); Tab != xr_string::npos; Tab = Line.find('\t', Tab))
		{
			Line.replace(Tab, 1, "    ");
		}

		SDiffLine Parsed;
		if (Line.starts_with("@@"))
		{
			// "@@ -old,count +new,count @@ context"
			const size_t Minus = Line.find('-');
			const size_t Plus = Line.find('+');
			OldLine = Minus == xr_string::npos ? 0 : atoi(Line.c_str() + Minus + 1);
			NewLine = Plus == xr_string::npos ? 0 : atoi(Line.c_str() + Plus + 1);
			InHunk = true;

			Parsed.Kind = '@';
			Parsed.Text = Line;
		}
		else if (!InHunk)
		{
			if (!Line.starts_with("Binary files"))
			{
				continue;
			}

			Parsed.Kind = 'i';
			Parsed.Text = "Binary file not shown";
		}
		else if (Line.starts_with("\\"))
		{
			continue;
		}
		else if (Line.starts_with("+"))
		{
			Parsed.Kind = '+';
			Parsed.NewLine = NewLine++;
			Parsed.Text = Line.substr(1);
		}
		else if (Line.starts_with("-"))
		{
			Parsed.Kind = '-';
			Parsed.OldLine = OldLine++;
			Parsed.Text = Line.substr(1);
		}
		else
		{
			Parsed.Kind = ' ';
			Parsed.OldLine = OldLine++;
			Parsed.NewLine = NewLine++;
			Parsed.Text = Line.empty() ? Line : Line.substr(1);
		}

		DiffLines.push_back(std::move(Parsed));
	}
}

void UIGitWindow::DrawCommitDiff(const xr_string& Hash)
{
	if (SelectedFile.empty())
	{
		DiffHint("Select a file to see its diff");
		return;
	}

	Git->LoadCommitDiff(Hash, SelectedFile);
	DrawDiffView(SelectedFile, CGitIntegration::CommitDiffKeyFor(Hash, SelectedFile));
}

void UIGitWindow::DrawDiffView(const xr_string& Path, const xr_string& Key)
{
	if (ParsedDiffKey != Key)
	{
		xr_string Diff;
		if (!Git->GetDiff(Key, Diff))
		{
			DiffHint(ICON_FA_SPINNER " Loading diff...");
			return;
		}

		ParseDiff(Diff);
		ParsedDiffKey = Key;
	}

	if (DiffLines.empty())
	{
		DiffHint("No textual changes");
		return;
	}

	// File path bar.
	ImGui::TextDisabled("%s", Path.c_str());
	ImGui::Separator();

	const ImGuiStyle& Style = ImGui::GetStyle();
	const float LineH = ImGui::GetTextLineHeight() + 2.0f;
	// Gutter: | pad old pad | pad new pad | then the sign and the code.
	int MaxNumber = 999;
	for (const SDiffLine& Line : DiffLines)
	{
		MaxNumber = std::max(MaxNumber, std::max(Line.OldLine, Line.NewLine));
	}

	char Widest[16];
	xr_sprintf(Widest, "%d", MaxNumber);
	const float Pad = Style.ItemSpacing.x;
	const float NumberW = ImGui::CalcTextSize(Widest).x;
	const float OldRight = Pad + NumberW;
	const float NewSplit = OldRight + Pad;
	const float NewRight = NewSplit + Pad + NumberW;
	const float GutterW = NewRight + Pad;
	const float SignW = ImGui::CalcTextSize("+").x + Pad;
	const ImU32 NumberColor = ImGui::GetColorU32(ImGuiCol_Text, 0.45f);
	const ImU32 GutterColor = ImGui::GetColorU32(ImGuiCol_FrameBg, 0.6f);
	const ImU32 TextColor = ImGui::GetColorU32(ImGuiCol_Text);

	ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(Style.ItemSpacing.x, 0.0f));

	ImGuiListClipper Clipper;
	Clipper.Begin(static_cast<int>(DiffLines.size()), LineH);
	while (Clipper.Step())
	{
		for (int Index = Clipper.DisplayStart; Index < Clipper.DisplayEnd; ++Index)
		{
			const SDiffLine& Line = DiffLines[Index];
			const ImVec2 Pos = ImGui::GetCursorScreenPos();
			const float TextW = ImGui::CalcTextSize(Line.Text.c_str()).x;
			const float RowW = std::max(ImGui::GetContentRegionAvail().x, GutterW + Pad + SignW + TextW + Pad);

			ImDrawList* DrawList = ImGui::GetWindowDrawList();
			const ImVec2 RowMax = ImVec2(Pos.x + RowW, Pos.y + LineH);
			if (Line.Kind == '+')
			{
				DrawList->AddRectFilled(Pos, RowMax, ImGui::GetColorU32(ColorDiffAddedBack));
			}
			else if (Line.Kind == '-')
			{
				DrawList->AddRectFilled(Pos, RowMax, ImGui::GetColorU32(ColorDiffDeletedBack));
			}
			else if (Line.Kind == '@')
			{
				DrawList->AddRectFilled(Pos, RowMax, ImGui::GetColorU32(ColorDiffHunkBack));
			}

			// Line-number gutter, darker than the code and split from it by a line.
			const float GutterRight = Pos.x + GutterW;
			const ImU32 SplitColor = ImGui::GetColorU32(ImGuiCol_Separator, 0.6f);
			DrawList->AddRectFilled(Pos, ImVec2(GutterRight, Pos.y + LineH), GutterColor);
			DrawList->AddLine(ImVec2(Pos.x + NewSplit, Pos.y), ImVec2(Pos.x + NewSplit, Pos.y + LineH), SplitColor);
			DrawList->AddLine(ImVec2(GutterRight, Pos.y), ImVec2(GutterRight, Pos.y + LineH), SplitColor);

			char Number[16];
			if (Line.OldLine > 0)
			{
				xr_sprintf(Number, "%d", Line.OldLine);
				DrawList->AddText(ImVec2(Pos.x + OldRight - ImGui::CalcTextSize(Number).x, Pos.y), NumberColor, Number);
			}
			if (Line.NewLine > 0)
			{
				xr_sprintf(Number, "%d", Line.NewLine);
				DrawList->AddText(ImVec2(Pos.x + NewRight - ImGui::CalcTextSize(Number).x, Pos.y), NumberColor, Number);
			}

			const float TextX = Pos.x + GutterW + Pad;
			if (Line.Kind == '+' || Line.Kind == '-')
			{
				const char Sign[2] = {Line.Kind, '\0'};
				DrawList->AddText(ImVec2(TextX, Pos.y), ImGui::GetColorU32(Line.Kind == '+' ? ColorSuccess : ColorError), Sign);
			}

			const bool Dim = Line.Kind == '@' || Line.Kind == 'i';
			DrawList->AddText(ImVec2(TextX + SignW, Pos.y), Dim ? NumberColor : TextColor, Line.Text.c_str());

			// Reserve the row so the child gets its scroll size.
			ImGui::Dummy(ImVec2(RowW, LineH));
		}
	}
	Clipper.End();

	ImGui::PopStyleVar();
}

void UIGitWindow::DrawLFSSettings()
{
	CGitLFSConfig& Config = CGitLFSConfig::Instance();

	if (!Git->LfsAvailable)
	{
		ImGui::TextColored(ColorWarning, ICON_FA_TRIANGLE_EXCLAMATION "  git-lfs is not installed: files are committed as regular blobs.");
		ImGui::Spacing();
	}

	bool AutoTrack = Config.AutoTrackEnabled;
	if (ImGui::Checkbox("Track matching files automatically when saved", &AutoTrack))
	{
		Config.AutoTrackEnabled = AutoTrack;
		Config.Save();
	}

	ImGui::Spacing();

	if (ImGui::BeginTable("##git_lfs_patterns", 3, ImGuiTableFlags_ScrollY | ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersInnerV | ImGuiTableFlags_Resizable, ImGui::GetContentRegionAvail()))
	{
		ImGui::TableSetupScrollFreeze(0, 1);
		ImGui::TableSetupColumn("##enabled", ImGuiTableColumnFlags_WidthFixed, ImGui::GetFrameHeight());
		ImGui::TableSetupColumn("Pattern", ImGuiTableColumnFlags_WidthFixed, 120.0f);
		ImGui::TableSetupColumn("Description", ImGuiTableColumnFlags_WidthStretch);
		ImGui::TableHeadersRow();

		for (const auto& Pattern : Config.Patterns)
		{
			ImGui::PushID(Pattern.Pattern.c_str());
			ImGui::TableNextRow();

			ImGui::TableSetColumnIndex(0);
			bool Enabled = Pattern.Enabled;
			if (ImGui::Checkbox("##enabled", &Enabled))
			{
				Config.SetPatternEnabled(Pattern.Pattern, Enabled);
				Config.Save();
			}

			ImGui::TableSetColumnIndex(1);
			ImGui::AlignTextToFramePadding();
			if (Pattern.Enabled)
			{
				ImGui::TextColored(ColorLfs, "%s", Pattern.Pattern.c_str());
			}
			else
			{
				ImGui::TextDisabled("%s", Pattern.Pattern.c_str());
			}

			ImGui::TableSetColumnIndex(2);
			ImGui::AlignTextToFramePadding();
			ImGui::TextDisabled("%s", Pattern.Description.c_str());

			ImGui::PopID();
		}

		ImGui::EndTable();
	}
}

void UIGitWindow::DrawAddRemoteDialog()
{
	if (!Git)
	{
		return;
	}

	if (ImGui::BeginPopupModal("Add Remote", nullptr, ImGuiWindowFlags_AlwaysAutoResize))
	{
		ImGui::SetNextItemWidth(300.0f);
		ImGui::InputTextWithHint("##git_new_remote_name", "Name (e.g. origin)", NewRemoteName, sizeof(NewRemoteName));
		ImGui::SetNextItemWidth(300.0f);
		ImGui::InputTextWithHint("##git_new_remote_url", "URL", NewRemoteUrl, sizeof(NewRemoteUrl));

		const bool CanAdd = strlen(NewRemoteName) > 0 && strlen(NewRemoteUrl) > 0;
		if (!CanAdd)
		{
			ImGui::BeginDisabled();
		}
		if (XRay::ImGui::ToolbarButton("##git_add_remote_confirm", "Add", nullptr, ImVec2(120.0f, 0), ImDrawFlags_RoundCornersAll))
		{
			Git->AddRemote(NewRemoteName, NewRemoteUrl);
			NewRemoteName[0] = '\0';
			NewRemoteUrl[0] = '\0';
			ImGui::CloseCurrentPopup();
		}
		if (!CanAdd)
		{
			ImGui::EndDisabled();
		}

		ImGui::SameLine();
		if (XRay::ImGui::ToolbarButton("##git_add_remote_cancel", "Cancel", nullptr, ImVec2(120.0f, 0), ImDrawFlags_RoundCornersAll))
		{
			NewRemoteName[0] = '\0';
			NewRemoteUrl[0] = '\0';
			ImGui::CloseCurrentPopup();
		}

		ImGui::EndPopup();
	}
}

void UIGitWindow::DrawNewBranchDialog()
{
	if (!Git)
	{
		return;
	}

	if (ImGui::BeginPopupModal("New Branch", nullptr, ImGuiWindowFlags_AlwaysAutoResize))
	{
		ImGui::SetNextItemWidth(300.0f);
		ImGui::InputTextWithHint("##git_new_branch_name", "Branch name", NewBranchName, sizeof(NewBranchName));
		ImGui::Checkbox("Switch to it", &NewBranchCheckout);

		const bool CanCreate = strlen(NewBranchName) > 0;
		if (!CanCreate)
		{
			ImGui::BeginDisabled();
		}
		if (XRay::ImGui::ToolbarButton("##git_new_branch_confirm", "Create", nullptr, ImVec2(120.0f, 0), ImDrawFlags_RoundCornersAll))
		{
			Git->CreateBranch(NewBranchName, NewBranchCheckout);
			NewBranchName[0] = '\0';
			ImGui::CloseCurrentPopup();
		}
		if (!CanCreate)
		{
			ImGui::EndDisabled();
		}

		ImGui::SameLine();
		if (XRay::ImGui::ToolbarButton("##git_new_branch_cancel", "Cancel", nullptr, ImVec2(120.0f, 0), ImDrawFlags_RoundCornersAll))
		{
			NewBranchName[0] = '\0';
			ImGui::CloseCurrentPopup();
		}

		ImGui::EndPopup();
	}
}
