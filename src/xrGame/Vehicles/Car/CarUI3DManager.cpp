#include "StdAfx.h"
#include "Vehicles/Car/CarUI3DManager.h"
#include "Vehicles/Car/Car.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/RenderFactory.h"
#include "../Include/xrRender/VideoResource.h"
#include "../xrEngine/GameFont.h"
#include "../xrEngine/Render.h"

#include <algorithm>
#include <cmath>

namespace
{
	Fmatrix SetPosDirRelative(Fmatrix World, Fmatrix Local, const Fvector& Pos, const Fvector& Dir)
	{
		Local.c.mad(Local.k, Pos.z);
		Local.c.mad(Local.i, Pos.x);
		Local.c.mad(Local.j, Pos.y);

		const Fvector Center = Local.c;
		float X = 0.f;
		float Y = 0.f;
		float Z = 0.f;
		Local.getXYZ(X, Y, Z);
		X += Dir.x;
		Y += Dir.y;
		Z += Dir.z;
		Local.setXYZ(X, Y, Z);
		Local.c.set(Center);

		return Fmatrix().mul(World, Local);
	}
}

CCarUI3DManager::CCarUI3DManager()
{
	Device.seqDeviceReset.Add(this, REG_PRIORITY_NORMAL);
}

CCarUI3DManager::~CCarUI3DManager()
{
	Device.seqDeviceReset.Remove(this);
	ClearResources();
	Cars.clear();
}

void CCarUI3DManager::ClearResources()
{
	for (auto& FontPair : Fonts)
	{
		xr_delete(FontPair.second);
	}
	Fonts.clear();
	FrameFonts.clear();

	for (auto& ResourcePair : VideoResources)
	{
		if (ResourcePair.second)
		{
			ResourcePair.second->Stop();
			if (RenderFactory)
			{
				RenderFactory->DestroyVideoResource(ResourcePair.second);
			}
		}
	}
	VideoResources.clear();
}

void CCarUI3DManager::OnDeviceReset()
{
	ClearResources();
}

void CCarUI3DManager::RegisterCar(CCar* Car)
{
	if (!Car)
	{
		return;
	}

	auto It = std::find(Cars.begin(), Cars.end(), Car);
	if (Car->GetUI3D().Empty())
	{
		if (It != Cars.end())
		{
			UnregisterCar(Car);
		}
		return;
	}

	if (It == Cars.end())
	{
		Cars.push_back(Car);
	}
}

void CCarUI3DManager::UnregisterCar(CCar* Car)
{
	if (!Car)
	{
		return;
	}

	for (SCarUI3DItem& Item : Car->GetUI3D().GetItems())
	{
		if (Item.Video.Enabled)
		{
			if (IVideoResource* Resource = FindVideoResource(Item.Video))
			{
				Resource->Stop();
			}
		}
	}

	const auto It = std::find(Cars.begin(), Cars.end(), Car);
	if (It != Cars.end())
	{
		Cars.erase(It);
	}
}

CGameFont* CCarUI3DManager::GetFont(const shared_str& Section)
{
	if (!pSettings || !Section.size())
	{
		return nullptr;
	}

	auto It = Fonts.find(Section);
	if (It != Fonts.end())
	{
		return It->second;
	}

	string128 AtlasName = {};
	xr_sprintf(AtlasName, "ui3d_%s", Section.c_str());

	CGameFont* Font = new CGameFont(Section.c_str(), 0, AtlasName);
	Font->InitWorldSpace("ui_3d_font");
	Fonts.emplace(Section, Font);
	return Font;
}

void CCarUI3DManager::AddFrameFont(CGameFont* Font)
{
	if (Font && std::find(FrameFonts.begin(), FrameFonts.end(), Font) == FrameFonts.end())
	{
		FrameFonts.push_back(Font);
	}
}

xr_string CCarUI3DManager::MakeVideoKey(const SCarUI3DVideoDef& Def)
{
	xr_string Key = Def.Shader.c_str() ? Def.Shader.c_str() : "";
	Key += "|";
	Key += Def.Texture.c_str() ? Def.Texture.c_str() : "";
	return Key;
}

IVideoResource* CCarUI3DManager::FindVideoResource(const SCarUI3DVideoDef& Def) const
{
	const auto It = VideoResources.find(MakeVideoKey(Def));
	return It != VideoResources.end() ? It->second : nullptr;
}

IVideoResource* CCarUI3DManager::GetOrCreateVideoResource(const SCarUI3DVideoDef& Def)
{
	if (!RenderFactory || !Def.Shader.size() || !Def.Texture.size())
	{
		return nullptr;
	}

	const xr_string Key = MakeVideoKey(Def);
	auto It = VideoResources.find(Key);
	if (It != VideoResources.end())
	{
		return It->second;
	}

	IVideoResource* Resource = RenderFactory->CreateVideoResource();
	if (!Resource || !Resource->Initialize(Def.Shader.c_str(), Def.Texture.c_str()))
	{
		if (Resource)
		{
			RenderFactory->DestroyVideoResource(Resource);
		}
		Msg("! UI_3D: failed to initialize resource shader [%s] texture [%s]", Def.Shader.c_str(), Def.Texture.c_str());
		Resource = nullptr;
	}

	VideoResources.emplace(Key, Resource);
	return Resource;
}

void CCarUI3DManager::StopItemVideo(SCarUI3DItem& Item, bool bResetTimer)
{
	if (Item.VideoSound._p && Item.VideoSound.is_playing())
	{
		Item.VideoSound.stop();
	}

	if (Item.Video.Enabled)
	{
		if (IVideoResource* Resource = FindVideoResource(Item.Video))
		{
			Resource->Stop();
		}
	}

	if (bResetTimer)
	{
		Item.VideoTimerStarted = false;
		Item.VideoStartTime = 0;
		Item.VideoExpired = false;
	}
}

bool CCarUI3DManager::IsWithinDistance(const Fvector& Position, float Distance)
{
	if (Distance <= 0.f)
	{
		return true;
	}

	return Position.distance_to_sqr(Device.vCameraPosition) <= Distance * Distance;
}

bool CCarUI3DManager::IsVisible(const Fvector& Center, float Radius)
{
	if (!::Render)
	{
		return true;
	}

	return ::Render->ViewBase.testSphere_dirty(Center, Radius);
}

void CCarUI3DManager::OnRender()
{
	if (g_dedicated_server || !::Render || !RenderFactory)
	{
		return;
	}

	FrameFonts.clear();
	const u32 Now = Device.dwTimeContinual;

	for (size_t CarIndex = 0; CarIndex < Cars.size();)
	{
		CCar* Car = Cars[CarIndex];
		if (!Car || Car->getDestroy() || !Car->Visual())
		{
			Cars.erase(Cars.begin() + CarIndex);
			continue;
		}
		++CarIndex;

		if (Car->GetUI3D().Empty())
		{
			continue;
		}

		IKinematics* Kinematics = PKinematics(Car->Visual());
		if (!Kinematics)
		{
			continue;
		}

		const Fmatrix CarXform = Car->XFORM();
		const SCarTelemetry Telemetry = Car->GetTelemetry();
		const bool bEngineOn = Car->IsEngineOn();

		u16 CachedBoneId = BI_NONE;
		Fmatrix CachedBoneXform;
		auto GetBoneXform = [&](u16 BoneId) -> const Fmatrix&
		{
			if (BoneId != CachedBoneId)
			{
				Kinematics->Bone_GetAnimPos(CachedBoneXform, BoneId, u8(-1), false);
				CachedBoneId = BoneId;
			}
			return CachedBoneXform;
		};

		for (SCarUI3DItem& Item : Car->GetUI3D().GetItems())
		{
			// Text.
			if (Item.Text.Enabled && bEngineOn && Item.Text.BoneId != BI_NONE && Item.Text.BoneId < Kinematics->LL_BoneCount())
			{
				Fmatrix World = SetPosDirRelative(CarXform, GetBoneXform(Item.Text.BoneId), Item.Text.Pos, Item.Text.DirRad);

				const Fvector LastCenter = World.c;
				World.i.mul(Item.Text.Size.x);
				World.j.mul(Item.Text.Size.y);
				World.c = LastCenter;

				if (IsWithinDistance(World.c, Item.Text.ShowDistance))
				{
					const xr_string Value = Item.BuildText(Telemetry);
					if (!Value.empty())
					{
						CGameFont* Font = GetFont(Item.Text.FontSection);
						if (Font)
						{
							const float WidthPx = Font->WidthOf(Value.c_str());
							const float HeightPx = Font->GetHeight();
							const float WorldWidth = WidthPx * std::fabs(Item.Text.Size.x);
							const float WorldHeight = HeightPx * std::fabs(Item.Text.Size.y);

							Fvector Center = World.c;
							Center.mad(World.i, WidthPx * 0.5f);
							Center.mad(World.j, HeightPx * 0.5f);
							const float Radius = 0.5f * std::sqrt(WorldWidth * WorldWidth + WorldHeight * WorldHeight) + 0.05f;

							if (IsVisible(Center, Radius))
							{
								Font->Out3D(World, Item.Text.Color, CGameFont::alLeft, Value.c_str());
								AddFrameFont(Font);
							}
						}
					}
				}
			}

			// Video.
			if (!Item.Video.Enabled)
			{
				continue;
			}

			if (!bEngineOn || Item.Video.BoneId == BI_NONE || Item.Video.BoneId >= Kinematics->LL_BoneCount())
			{
				StopItemVideo(Item, true);
				continue;
			}

			const Fmatrix World = SetPosDirRelative(CarXform, GetBoneXform(Item.Video.BoneId), Item.Video.Pos, Item.Video.DirRad);
			const Fvector Center = World.c;
			const float Radius = std::sqrt(Item.Video.HalfSize.x * Item.Video.HalfSize.x + Item.Video.HalfSize.y * Item.Video.HalfSize.y) + 0.05f;

			if (!IsWithinDistance(Center, Item.Video.ShowDistance))
			{
				StopItemVideo(Item, true);
				continue;
			}

			if (Item.VideoExpired)
			{
				continue;
			}

			if (Item.VideoSound._p)
			{
				if (!Item.VideoSound.is_playing())
				{
					Item.VideoSound.play_at_pos(Car, Center, 0);
				}
				if (Item.VideoSound.is_playing())
				{
					Item.VideoSound.set_position(Center);
				}
			}

			const bool bSoundReady = !Item.VideoSound._p || Item.VideoSound.is_playing();
			if (!bSoundReady)
			{
				continue;
			}

			if (Item.Video.TimeTotal > 0)
			{
				if (!Item.VideoTimerStarted)
				{
					Item.VideoTimerStarted = true;
					Item.VideoStartTime = Now;
				}

				if (u32(Now - Item.VideoStartTime) >= Item.Video.TimeTotal)
				{
					StopItemVideo(Item, false);
					Item.VideoExpired = true;
					continue;
				}
			}

			IVideoResource* Resource = GetOrCreateVideoResource(Item.Video);
			if (!Resource)
			{
				continue;
			}

			if (!Resource->IsPlaying())
			{
				Resource->Play(true, 0xFFFFFFFF);
			}

			if (IsVisible(Center, Radius))
			{
				Resource->OnRender(World, Item.Video.HalfSize, Item.Video.Color);
			}
		}
	}

	for (CGameFont* Font : FrameFonts)
	{
		Font->OnRender3D();
	}
	FrameFonts.clear();
}
