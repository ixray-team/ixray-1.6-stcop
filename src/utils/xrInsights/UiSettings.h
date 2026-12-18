#pragma once

struct ImGuiTextBuffer;

namespace Insights
{
	// View options kept between runs in xrInsights.ini ([Insights][Options]): each view lists its checkboxes and
	// sliders here, and the app saves them whenever one changes.
	class UiSettings
	{
	public:
		void Add(const char* Key, bool* Value);
		void Add(const char* Key, int* Value);
		void Add(const char* Key, float* Value);

		// Registers the ini handler; call before the first ImGui frame so the saved values are read.
		void Register();
		// Marks the ini file for saving when any value changed since the last call.
		void Update();

	private:
		struct Item
		{
			const char* Key;
			bool* Bool = nullptr;
			int* Int = nullptr;
			float* Float = nullptr;
			float Last = 0;
		};

		float Read(const Item& Entry) const;
		void Apply(const char* Key, const char* Text);
		void Write(ImGuiTextBuffer* Buffer) const;

		xr_vector<Item> Items;
	};
}
