#include "stdafx.h"
#include "../xrRender/ResourceManager.h"
#include "TextureStreamer.h"
#include "Platform/TextureBudget.h"
#include "../../xrEngine/ImGuiManager.h"
#include <DirectXTex.h>

int g_VRAMOverlay = 0;

namespace
{
struct Allocation
{
	xr_string Name;
	const char* Category;
	u64 Bytes;
	u32 Width;
	u32 Height;
	u32 Mips;
	u32 Format;
};

struct Total
{
	u64 Bytes = 0;
	u32 Count = 0;
};

const char* Classify(xr_string_view Name)
{
	if (Name.starts_with("ui\\") || Name.starts_with("hud\\"))
	{
		return "ui";
	}
	if (Name.find("lmap#") != xr_string_view::npos)
	{
		return "lightmaps";
	}
	if (Name.starts_with("act\\"))
	{
		return "actors";
	}
	if (Name.starts_with("wpn\\"))
	{
		return "weapons";
	}
	if (Name.starts_with("detail\\"))
	{
		return "detail_maps";
	}
	if (Name.starts_with("level_lods"))
	{
		return "level_lods";
	}
	if (Name.starts_with("terrain"))
	{
		return "terrain";
	}
	if (Name.starts_with("sky\\") || Name.starts_with("$user$sky"))
	{
		return "sky";
	}
	if (Name.starts_with("$user$smap_depth_sun"))
	{
		return "sun_shadows";
	}
	if (Name.starts_with("$"))
	{
		return "internal";
	}
	return "static";
}

} // namespace

class VRAMSnapshot
{
public:
	void Add(IRHISurface* Surface, const char* Name, const char* Category)
	{
		if (!Surface || Surface->GetUsage() == ERHI_USAGE::USAGE_STAGING || !Surface->GetRawTexture() ||
			!Seen.insert(Surface->GetRawTexture()).second)
		{
			return;
		}
		const auto Format = DXGI_FORMAT(Surface->GetFormat());
		const auto Mips = Surface->GetMipLevels();
		u64 Bytes = 0;
		for (u32 Level = 0; Level < Mips; ++Level)
		{
			size_t Row = 0;
			size_t Slice = 0;
			if (FAILED(DirectX::ComputePitch(Format, std::max(1u, Surface->GetWidth() >> Level),
				std::max(1u, Surface->GetHeight() >> Level), Row, Slice)))
			{
				++Unknown;
				return;
			}
			Bytes += u64(Slice) * std::max(1u, Surface->GetDepth() >> Level);
		}
		Bytes *= std::max(1u, Surface->GetArraySize()) * std::max(1u, Surface->GetSampleDescCount());
		Items.push_back({Name, Category, Bytes, Surface->GetWidth(), Surface->GetHeight(), Mips, u32(Format)});
		auto& Group = Groups[Category];
		Group.Bytes += Bytes;
		++Group.Count;
		Payload += Bytes;
	}

	void Sort()
	{
		std::sort(Items.begin(), Items.end(), [](const Allocation& Left, const Allocation& Right)
		{
			return Left.Bytes != Right.Bytes ? Left.Bytes > Right.Bytes : Left.Name < Right.Name;
		});
	}

	void Draw(CResourceManager& Resources)
	{
		if (!g_VRAMOverlay)
		{
			return;
		}
		ImGui::SetNextWindowSize(ImVec2(490, 510), ImGuiCond_FirstUseEver);
		bool Open = true;
		if (ImGui::Begin("R4 VRAM", &Open))
		{
			const u32 Now = Device.dwTimeContinual;
			if (ImGui::Button("Refresh") || !LastUpdate || Now - LastUpdate >= 1000)
			{
				Items.clear();
				Seen.clear();
				Groups.clear();
				Payload = 0;
				Unknown = 0;
				Resources.CaptureVRAM(*this);
				LastUpdate = Now;
				Local = TextureBudget::Query(*RDevice, true);
				History[Next] = float(Local.Usage) / 1048576.f;
				Next = (Next + 1) % History.size();
			}
			ImGui::Text("DXGI local %.1f / %.1f MiB    Nonlocal %.1f MiB", double(Local.Usage) / 1048576.,
				double(Local.Budget) / 1048576., double(Local.NonLocal) / 1048576.);
			ImGui::PlotLines("##Local", History.data(), int(History.size()), int(Next), "Local MiB / 60 samples",
				0.f, FLT_MAX, ImVec2(-1.f, 66.f));
			ImGui::Text("Surface payload %.1f MiB  (%zu surfaces)", double(Payload) / 1048576., Items.size());
			if (ImGui::CollapsingHeader("Groups", ImGuiTreeNodeFlags_DefaultOpen))
			{
				for (const auto& [Name, Group] : Groups)
				{
					ImGui::Text("%-16s %5u   %7.2f MiB", Name.c_str(), Group.Count, double(Group.Bytes) / 1048576.);
				}
			}
			if (ImGui::CollapsingHeader("Largest surfaces", ImGuiTreeNodeFlags_DefaultOpen))
			{
				Filter.Draw("Filter");
				u32 Count = 0;
				for (const auto& Item : Items)
				{
					if (Filter.PassFilter(Item.Name.c_str()))
					{
						ImGui::Text("%6.2f MiB  %ux%u  %s", double(Item.Bytes) / 1048576., Item.Width, Item.Height, Item.Name.c_str());
						if (++Count == 30)
						{
							break;
						}
					}
				}
			}
		}
		ImGui::End();
		if (!Open)
		{
			g_VRAMOverlay = 0;
		}
	}

	void Dump(bool Full)
	{
		const auto Memory = TextureBudget::Query(*RDevice, true);
		Msg("* [VRAM] frame=%u local=%llu budget=%llu nonlocal=%llu surface_bytes=%llu surfaces=%zu unknown=%u local_MiB=%.2f",
			Device.dwFrame, Memory.Usage, Memory.Budget, Memory.NonLocal, Payload, Items.size(), Unknown, double(Memory.Usage) / 1048576.);
		for (const auto& [Name, Group] : Groups)
		{
			Msg("* [VRAM] group=%s bytes=%llu count=%u MiB=%.2f", Name.c_str(), Group.Bytes, Group.Count, double(Group.Bytes) / 1048576.);
		}
		u32 Rank = 0;
		for (const auto& Item : Items)
		{
			if (!Full && Rank >= 20)
			{
				break;
			}
			Msg("* [VRAM] rank=%u bytes=%llu group=%s size=%ux%u mips=%u dxgi=%u name=%s",
				++Rank, Item.Bytes, Item.Category, Item.Width, Item.Height, Item.Mips, Item.Format, Item.Name.c_str());
		}
	}

private:
	TextureBudget::LocalMemory Local{};
	xr_array<float, 60> History{};
	ImGuiTextFilter Filter;
	u32 Next = 0;
	u32 LastUpdate = 0;
	xr_hash_set<void*> Seen;
	xr_vector<Allocation> Items;
	xr_map<xr_string, Total> Groups;
	u64 Payload = 0;
	u32 Unknown = 0;
};

void CResourceManager::SubscribeVRAM()
{
	CImGuiManager::Instance().Subscribe("R4VRAM", CImGuiManager::eMedium, [this, Snapshot = xr_make_shared<VRAMSnapshot>()]
	{
		Snapshot->Draw(*this);
	});
}

void CResourceManager::DumpVRAM(bool Full)
{
	VRAMSnapshot Snapshot;
	CaptureVRAM(Snapshot);
	Snapshot.Dump(Full);
}

void CResourceManager::CaptureVRAM(VRAMSnapshot& Snapshot)
{
	{
		xrCriticalSectionGuard Guard(creationGuard);
		// Count render targets before their shader aliases. Never force a load.
		for (const auto& [Name, Target] : m_rtargets)
		{
			Snapshot.Add(Target->pSurface, Name, "targets");
		}
		for (const auto& [Name, Target] : m_rtargets_c)
		{
			Snapshot.Add(Target->pSurface, Name, "targets");
		}
		for (const auto& [Name, Texture] : m_textures)
		{
			for (auto* Surface : Texture->seqDATA)
			{
				Snapshot.Add(Surface, Name, "sequences");
			}
			const char* Category = Classify(Name);
			if (Texture->StreamPinned)
			{
				Category = "details";
			}
			else if (Texture->StreamWorld && Texture->Stream)
			{
				Category = Texture->Stream->UI ? "icons" : (Texture->Stream->Detail ? "stream_detail" : "stream");
			}
			Snapshot.Add(Texture->pSurface, Name, Category);
		}
	}
	Snapshot.Sort();
}
