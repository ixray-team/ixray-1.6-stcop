#pragma once

#include "ViewerRenderer.h"

namespace ImUtils::Viewer
{
	class CViewerStaticPreviewCache
	{
	public:
		static constexpr u32 MaxEntries = 4;

		CViewerRenderer* Find(const xr_string& key, u64 frame)
		{
			for (SEntry& entry : Entries)
			{
				if (entry.Key != key)
					continue;
				entry.LastUsed = frame;
				++Hits;
				return entry.Target.get();
			}
			return nullptr;
		}

		CViewerRenderer* FindAuxiliary(const xr_string& key, u64 frame)
		{
			for (SEntry& entry : Entries)
			{
				if (entry.Key != key)
					continue;
				entry.LastUsed = frame;
				return entry.Auxiliary.get();
			}
			return nullptr;
		}

		void Store(const xr_string& key, u64 frame, xr_unique_ptr<CViewerRenderer>&& target, xr_unique_ptr<CViewerRenderer>&& auxiliary = nullptr)
		{
			if (target == nullptr || !target->IsReady())
				return;
			if (Entries.size() == MaxEntries)
			{
				auto oldest = std::min_element(Entries.begin(), Entries.end(), [](const SEntry& left, const SEntry& right) { return left.LastUsed < right.LastUsed; });
				Entries.erase(oldest);
			}
			Entries.push_back({key, frame, std::move(target), std::move(auxiliary)});
			++Renders;
		}

		void Clear()
		{
			Entries.clear();
			Hits = 0;
			Renders = 0;
		}

		u32 Size() const { return u32(Entries.size()); }
		u32 CacheHits() const { return Hits; }
		u32 RenderCount() const { return Renders; }
#if defined(IXRAY_UNIT_TEST)
		CViewerRenderer* LatestForTest() const { return Entries.empty() ? nullptr : Entries.back().Target.get(); }
		CViewerRenderer* LatestAuxiliaryForTest() const { return Entries.empty() ? nullptr : Entries.back().Auxiliary.get(); }
		CViewerRenderer* FindForTest(const xr_string& key) const
		{
			for (const SEntry& entry : Entries)
			{
				if (entry.Key == key)
					return entry.Target.get();
			}
			return nullptr;
		}
#endif

	private:
		struct SEntry
		{
			xr_string Key;
			u64 LastUsed = 0;
			xr_unique_ptr<CViewerRenderer> Target;
			xr_unique_ptr<CViewerRenderer> Auxiliary;
		};
		xr_vector<SEntry> Entries;
		u32 Hits = 0;
		u32 Renders = 0;
	};
}
