#pragma once

#include "../../xrEngine/ImGuiModal.h"
#include "../../xrEngine/xr_level_controller.h"

namespace ScriptPlacement
{
class Panel final : public IImGuiModal
{
public:
	~Panel() override { Close(); }
	bool Publish(const luabind::object& Data);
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
		xr_string Search;
		float Number = 0.f;
		float Low = 0.f;
		float High = 1.f;
	};
	void DrawRow(Row& Item, int Index);
	void Send(int Index, const char* Value);
	int Pressed();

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
