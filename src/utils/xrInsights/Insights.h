#pragma once

#include "TimingView.h"
#include "MemoryView.h"
#include "LiveClient.h"

#include <thread>

struct SDL_Window;
struct ImFont;

namespace Insights
{
	// Large font for page titles; null when only the built-in font is available.
	inline ImFont* g_TitleFont = nullptr;

	// The application shell: the trace browser shown with no capture open, and the Session,
	// Timing Insights and Memory Insights tabs of an open capture.
	class InsightsApp
	{
	public:
		explicit InsightsApp(SDL_Window* MainWindow);
		~InsightsApp();

		InsightsApp(const InsightsApp&) = delete;
		InsightsApp& operator=(const InsightsApp&) = delete;

		// A capture file opens; a folder becomes the browsed folder. Safe to call from any thread.
		void RequestOpen(const char* Path);
		void Frame();

		bool QuitRequested() const
		{
			return Quit;
		}

	private:
		enum class ETab
		{
			Session,
			Timing,
			Memory
		};

		struct TraceFile
		{
			xr_string Path;
			xr_string Name;
			u64 Size;
			s64 Modified;
		};

		SDL_Window* Window;
		xr_unique_ptr<TraceData> Data;
		TimingView Timing;
		MemoryView Memory;
		ETab Tab = ETab::Timing;
		ETab SelectedTab = ETab::Timing;
		bool ForceTab = false;
		bool ResetLayout = false;
		bool Quit = false;

		// Background loading
		std::thread Loader;
		xr_atomic_bool Loading = false;
		xr_atomic_float Progress = 0.0f;
		xr_unique_ptr<TraceData> LoadedData;
		xr_string LoadingPath;
		xr_string LoadError;

		// Open requests may come from the file dialog thread.
		xrCriticalSection RequestLock;
		xr_string RequestedPath;

		char Folder[1024] = {};
		xr_vector<TraceFile> Files;

		// Live connection
		LiveClient Live;
		char LiveAddress[256] = "127.0.0.1:1950";
		xr_vector<LiveClient::Message> LiveMessages;
		u64 LastRefresh = 0;
		bool LiveDirty = false;
		xr_string LiveNotice;

		void ConnectLive();
		void PumpLive();
		void AdoptData(xr_unique_ptr<TraceData> NewData);
		void DrawLiveControls();
		void DrawRecordControls();
		// Channels of the next live capture, ticked in the menu bar.
		bool RecordCpu = true;
		bool RecordMemory = true;
		bool RecordStacks = false;
		bool RecordSamples = false;
		UiSettings Options;

		void StartLoad(const xr_string& Path);
		void FinishLoad();
		void ShowOpenDialog();
		void ScanFolder();

		void DrawMenu();
		void DrawBrowser();
		void DrawSession();
		void EnsureLayout(u32 DockId, bool Timeline);
	};
}
