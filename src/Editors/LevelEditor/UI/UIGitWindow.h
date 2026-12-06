#pragma once

#include "EditorWnd.h"
#include "../Editor/Utils/GitIntegration.h"

class UIGitWindow final : public IEditorWnd
{
public:
	UIGitWindow();
	virtual ~UIGitWindow() override;

	virtual void Draw() override;
	virtual void ResetBegin() override;
	virtual void ResetEnd() override;

	static void Update();
	static void Show();
	static void Close();
	static IC bool IsOpen() { return Form; }

	void DrawHeader();
	void DrawToolbar();
	void DrawTaskStatus();
	void DrawRemotesAndBranches();
	void DrawFilesPanel(float Width, float Height);
	void DrawCommitRow();
	static float CommitBoxHeight();
	void DrawWorkingDiff();
	void DrawDiffView(const xr_string& Path, const xr_string& Key);
	void DrawHistory();
	void DrawCommitList(const xr_vector<SGitCommit>& Commits);
	void DrawCommitDetails(const SGitCommit& Commit, float Height);
	void DrawCommitDiff(const xr_string& Hash);
	void ParseDiff(const xr_string& Diff);
	void DrawLFSSettings();
	void DrawAddRemoteDialog();
	void DrawNewBranchDialog();

	static const char* GitStatusIcon(const EGitFileInfo& Info);

	char CommitMessage[1024] = {};
	char CommitDescription[4096] = {};
	char FilterText[128] = {};
	xr_string SelectedChange;
	xr_string PendingDiscard;
	char NewRemoteName[256] = {};
	char NewRemoteUrl[512] = {};
	char NewBranchName[256] = {};
	bool NewBranchCheckout = true;

	// Counts from the last drawn file list (tab label and commit button).
	int ChangedCount = 0;
	int StagedCount = 0;

	// Locally requested stage states not yet confirmed by `git status`.
	// The worker round-trip takes a while; without this the checkbox
	// snaps back to the stale snapshot right after clicking.
	xr_hash_map<xr_string, std::pair<bool, s64>> PendingStage;

	// History: selected commit/file and the parsed diff of that file.
	struct SDiffLine
	{
		char Kind = ' '; // ' ' context, '+' added, '-' deleted, '@' hunk header, 'i' info
		int OldLine = 0;
		int NewLine = 0;
		xr_string Text;
	};

	xr_string SelectedCommit;
	xr_string SelectedFile;
	xr_string ParsedDiffKey;
	xr_vector<SDiffLine> DiffLines;

	static UIGitWindow* Form;
};
