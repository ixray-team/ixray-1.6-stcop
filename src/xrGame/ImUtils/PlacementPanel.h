#pragma once

#include "../../xrEngine/ImGuiModal.h"
#include "../../xrEngine/xr_level_controller.h"

namespace ScriptPlacement
{
struct Thumbnail;
struct FileSelection;
class Panel final : public IImGuiModal
{
public:
	~Panel() override { Close(); }
	bool Publish(const luabind::object& Data, bool Passive = false);
	const char* Poll();
	void Dismiss();
	void DrawModal() override;

private:
	struct Row
	{
		xr_string Kind;
		xr_string Label;
		xr_string Value;
		xr_string Detail;
		xr_string Search, Model, Payload, Tag;
		bool Inline = false;
		bool Selected = false;
		float Number = 0.f;
		float Low = 0.f;
		float High = 1.f;
	};
	void DrawRow(Row& Item, int Index);
	void Send(int Index, const char* Value);
	int Pressed();
	void DrawOverlay();
	void DrawShortcuts();
	void DrawGrid(size_t Begin, size_t End, const xr_string& Needle);
	void DrawCard(Row& Item, int Index, float Width);
	void BeginFile(Row& Item, int Index);
	void PollFile();
	xr_shared_ptr<FileSelection> Dialog;
	xr_map<xr_string, xr_shared_ptr<Thumbnail>> Images;
	int PendingImages = 0;
	bool Overlay = false;
	xr_string Caption, Focus;
	char Name[257]{};
	xr_string EditId;

	xrCriticalSection Lock;
	xr_vector<Row> Rows;
	xr_string Title, Status, Event, Delivered, Prompt, Reset;
	char Filter[128]{};
	bool Down[MOUSE_8 + 1]{};
	bool Visible = false;
	int Listening = 0;
	int Shortcut = 0;
	int Cancel = 0;
};
} // namespace ScriptPlacement
