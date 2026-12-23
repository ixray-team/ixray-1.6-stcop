
#include "StdAfx.h"
#include "pch_script.h"
#include "UIInventoryUtilities.h"
#include "../WeaponAmmo.h"
#include "../../../xrUI/Widgets/UIStaticItem.h"
#include "../../../xrUI/Widgets/UIStatic.h"
#include "../eatable_item.h"
#include "../Level.h"
#include "../date_time.h"
#include "../../xrEngine/string_table.h"
#include "../Inventory.h"
#include "../InventoryOwner.h"
#include "../InventoryVolumeSystem.h"
#include "../HudTorchLight.h"
#include "../Weapons/WeaponBoneVisibility.h"
#include "../../xrUI/Widgets/UI3dStatic.h"

#include "../InfoPortion.h"
#include "game_base_space.h"
#include "../Actor.h"

#include "../ai_space.h"
#include "../../xrScripts/script_engine.h"

#include "../../Include/xrRender/RenderVisual.h"
#include "../Include/xrRender/UIShader.h"

void InventoryUtilities::CopyItemIconBones(CUI3dStatic& Icon, CInventoryItem& Item)
{
	auto& Object = Item.object();
	auto* Source = Object.Visual();
	Icon.SetBonesVisible(Source ? Source->dcast_PKinematics() : nullptr);
	if (!Item.cast_weapon())
	{
		return;
	}

	const auto* Torch = Object.GetComponent<THudLightTorch>();
	const THudLightTorch* Laser = Object.GetComponent<THudLightLaser>();
	if (!Torch && !Laser)
	{
		return;
	}
	if (auto* Visual = Icon.GetVisual())
	{
		auto& Model = *Visual->dcast_PKinematics();
		for (const auto* Light : {Torch, Laser})
		{
			if (!Light)
			{
				continue;
			}
			for (const auto& Bone : Light->ConeBones)
			{
				WeaponBoneVisibility::SetBone(Model, Bone, false);
			}
		}
		Icon.CaptureIconBones();
	}
}

Fvector2 InventoryUtilities::CalcInvCellAnchorPos(const Fvector2& CellSize, const Fvector2& ChildSize,
	CInventoryItem::EInvCellAnchor Anchor, const Fvector2& Inset)
{
	using EAnchor = CInventoryItem::EInvCellAnchor;
	const bool Left = Anchor == EAnchor::TopLeft || Anchor == EAnchor::BottomLeft;
	const bool Top = Anchor == EAnchor::TopLeft || Anchor == EAnchor::TopRight;

	return Fvector2().set(Left ? Inset.x : CellSize.x - ChildSize.x - Inset.x,
		Top ? Inset.y : CellSize.y - ChildSize.y - Inset.y);
}

const char* relationsLtxSection	= "game_relations";
const char* ratingField			= "rating_names";
const char* reputationgField		= "reputation_names";
const char* goodwillField			= "goodwill_names";

const char* st_months[12]= // StringTable for GetDateAsString()
{
	"month_january",
	"month_february",
	"month_march",
	"month_april",
	"month_may",
	"month_june",
	"month_july",
	"month_august",
	"month_september",
	"month_october",
	"month_november",
	"month_december"
};

ui_shader	*g_BuyMenuShader			= nullptr;
ui_shader	*g_MPCharIconsShader		= nullptr;
ui_shader	*g_tmpWMShader				= nullptr;

xr_hash_map<xr_string, ui_shader*> _iconsShaders;
xr_hash_map<xr_string, ui_shader*> _outfitUpgradeIconsShaders;
xr_hash_map<xr_string, ui_shader*> _weaponUpgradeIconsShaders;

static CUIStatic*	GetUIStatic				();

typedef				std::pair<s32, shared_str>	CharInfoStringID;

using CharInfoStrings = xr_map<s32, shared_str>;
using CharInfoStrings_it = CharInfoStrings::iterator;

CharInfoStrings		*charInfoReputationStrings	= nullptr;
CharInfoStrings		*charInfoRankStrings		= nullptr;
CharInfoStrings		*charInfoGoodwillStrings	= nullptr;

void InventoryUtilities::CreateShaders()
{
	g_tmpWMShader = new ui_shader();
	(*g_tmpWMShader)->create("effects\\wallmark",  "wm\\wm_grenade");
	//g_tmpWMShader.create("effects\\wallmark",  "wm\\wm_grenade");
}

void InventoryUtilities::DestroyShaders()
{
	xr_delete(g_BuyMenuShader);
	g_BuyMenuShader = 0;

	xr_delete(g_MPCharIconsShader);
	g_MPCharIconsShader = 0;

	xr_delete(g_tmpWMShader);
	g_tmpWMShader = 0;

	for (auto& [name, shader] : _iconsShaders)
	{
		xr_delete(shader);
	}
	_iconsShaders.clear();

	for (auto& [name, shader] : _outfitUpgradeIconsShaders)
	{
		xr_delete(shader);
	}
	_outfitUpgradeIconsShaders.clear();

	for (auto& [name, shader] : _weaponUpgradeIconsShaders)
	{
		xr_delete(shader);
	}
	_weaponUpgradeIconsShaders.clear();
}

bool InventoryUtilities::GreaterRoomInRuck(PIItem item1, PIItem item2)
{
	Ivector2 r1,r2;
	r1				= item1->GetInvGridRect().rb;
	r2				= item2->GetInvGridRect().rb;

	if(r1.x > r2.x)			return true;
	
	if (r1.x == r2.x)
	{
		if(r1.y > r2.y)		return true;
		
		if (r1.y == r2.y){
			if(item1->object().cNameSect()==item2->object().cNameSect())
				return (item1->object().ID() > item2->object().ID());
			else
				return (item1->object().cNameSect()>item2->object().cNameSect());

		}

		return				false;
	}
	return					false;
}

bool InventoryUtilities::FreeRoom_inBelt	(TIItemContainer& item_list, PIItem _item, int width, int height)
{
	bool*				ruck_room	= (bool*)alloca(width*height);

	int		i,j,k,m;
	int		place_row = 0,  place_col = 0;
	bool	found_place;
	bool	can_place;


	for(i=0; i<height; ++i)
		for(j=0; j<width; ++j)
			ruck_room[i*width + j]	= false;

	item_list.push_back	(_item);
	std::sort			(item_list.begin(), item_list.end(),GreaterRoomInRuck);
	
	found_place			= true;

	for(xr_vector<PIItem>::iterator it = item_list.begin(); (item_list.end() != it) && found_place; ++it) 
	{
		PIItem pItem = *it;
		Ivector2 iWH = pItem->GetInvGridRect().rb; 
		//проверить можно ли разместить элемент,
		//проверяем последовательно каждую клеточку
		found_place = false;
	
		for(i=0; (i<height - iWH.y +1) && !found_place; ++i)
		{
			for(j=0; (j<width - iWH.x +1) && !found_place; ++j)
			{
				can_place = true;

				for(k=0; (k<iWH.y) && can_place; ++k)
				{
					for(m=0; (m<iWH.x) && can_place; ++m)
					{
						if(ruck_room[(i+k)*width + (j+m)])
								can_place =  false;
					}
				}
			
				if(can_place)
				{
					found_place=true;
					place_row = i;
					place_col = j;
				}

			}
		}

		//разместить элемент на найденном месте
		if(found_place)
		{
			for(k=0; k<iWH.y; ++k)
			{
				for(m=0; m<iWH.x; ++m)
				{
					ruck_room[(place_row+k)*width + place_col+m] = true;
				}
			}
		}
	}

	// remove
	item_list.erase	(std::remove(item_list.begin(),item_list.end(),_item),item_list.end());

	//для какого-то элемента места не нашлось
	if(!found_place) return false;

	return true;
}

const ui_shader& InventoryUtilities::GetBuyMenuShader()
{	
	if(!g_BuyMenuShader)
	{
		g_BuyMenuShader = new ui_shader();
		(*g_BuyMenuShader)->create("hud\\default", BUY_MENU_TEXTURE);
	}

	return *g_BuyMenuShader;
}

const ui_shader& InventoryUtilities::GetMPCharIconsShader()
{
	if (!g_MPCharIconsShader)
	{
		g_MPCharIconsShader = new ui_shader();
		(*g_MPCharIconsShader)->create("hud\\default", MP_CHAR_ICONS);
	}

	return *g_MPCharIconsShader;
}

const ui_shader& InventoryUtilities::GetIconsShader(const char* name,
	const char* defaultName,
	xr_hash_map<xr_string, ui_shader*>& shaders)
{
	if (name == nullptr)
	{
		name = defaultName;
	}

	auto it = shaders.find(name);
	if (it != shaders.end())
	{
		return *(it->second);
	}

	auto shader = new ui_shader();
	(*shader)->create("hud\\default", name);
	shaders[name] = shader;

	return *shader;
}

const ui_shader& InventoryUtilities::GetEquipmentIconsShader(const char* name)
{
	return GetIconsShader(name, "ui\\ui_icon_equipment", _iconsShaders);
}

const ui_shader& InventoryUtilities::GetOutfitUpgradeIconsShader(const char* name)
{
	return GetIconsShader(name, "ui\\ui_actor_armor", _outfitUpgradeIconsShaders);
}

const ui_shader& InventoryUtilities::GetWeaponUpgradeIconsShader(const char* name)
{
	return GetIconsShader(name, "ui\\ui_actor_weapons", _weaponUpgradeIconsShaders);
}

//////////////////////////////////////////////////////////////////////////

const shared_str InventoryUtilities::GetGameDateAsString(EDatePrecision datePrec, char dateSeparator)
{
	return GetDateAsString(Level().GetGameTime(), datePrec, dateSeparator);
}

//////////////////////////////////////////////////////////////////////////

const shared_str InventoryUtilities::GetGameTimeAsString(ETimePrecision timePrec, char timeSeparator)
{
	return GetTimeAsString(Level().GetGameTime(), timePrec, timeSeparator);
}

const shared_str InventoryUtilities::GetTimeAndDateAsString(ALife::_TIME_ID time, bool legacyMode)
{
	string256 buf;
	const shared_str TimeText = GetTimeAsString(time, etpTimeToMinutes);
	const shared_str DateText = legacyMode ? GetDateAsStringLegacy(time, edpDateToDay) : GetDateAsString(time, edpDateToDay);
	xr_strconcat(buf, TimeText.c_str(), ", ", DateText.c_str());
	return buf;
}

const shared_str InventoryUtilities::Get_GameTimeAndDate_AsString()
{
	return GetTimeAndDateAsString(Level().GetPdaTime());
}

//////////////////////////////////////////////////////////////////////////

const shared_str InventoryUtilities::GetTimeAsString(ALife::_TIME_ID time, ETimePrecision timePrec, char timeSeparator, bool full_mode )
{
	string32 bufTime;

	ZeroMemory(bufTime, sizeof(bufTime));

	u32 year = 0, month = 0, day = 0, hours = 0, mins = 0, secs = 0, milisecs = 0;

	split_time(time, year, month, day, hours, mins, secs, milisecs);

	// Time
	switch (timePrec)
	{
	case etpTimeToHours:
		xr_sprintf(bufTime, "%02i", hours);
		break;
	case etpTimeToMinutes:
		if ( full_mode || hours > 0 ) {
			xr_sprintf(bufTime, "%02i%c%02i", hours, timeSeparator, mins);
			break;
		}
		xr_sprintf(bufTime, "0%c%02i", timeSeparator, mins);
		break;
	case etpTimeToSeconds:
		if ( full_mode || hours > 0 ) {
			xr_sprintf(bufTime, "%02i%c%02i%c%02i", hours, timeSeparator, mins, timeSeparator, secs);
			break;
		}
		if ( mins > 0 ) {
			xr_sprintf(bufTime, "%02i%c%02i", mins, timeSeparator, secs);
			break;
		}
		xr_sprintf(bufTime, "0%c%02i", timeSeparator, secs);
		break;
	case etpTimeToMilisecs:
		xr_sprintf(bufTime, "%02i%c%02i%c%02i%c%02i", hours, timeSeparator, mins, timeSeparator, secs, timeSeparator, milisecs);
		break;
	case etpTimeToSecondsAndDay:
		{
			int total_day = (int)( time/(1000*60*60*24) );
			xr_sprintf(bufTime, sizeof(bufTime), "%dd %02i%c%02i%c%02i", total_day, hours, timeSeparator, mins, timeSeparator, secs);
			break;
		}
	default:
		R_ASSERT(!"Unknown type of date precision");
	}

	return bufTime;
}

const shared_str InventoryUtilities::GetDateAsString(ALife::_TIME_ID date, EDatePrecision datePrec, char dateSeparator)
{
	string64 bufDate;

	ZeroMemory(bufDate, sizeof(bufDate));

	u32 year = 0, month = 0, day = 0, hours = 0, mins = 0, secs = 0, milisecs = 0;

	split_time(date, year, month, day, hours, mins, secs, milisecs);
	VERIFY( 1 <= month && month <= 12 );
	const char* month_str = g_pStringTable->translate( st_months[month-1] ).c_str();

	// Date
	switch (datePrec)
	{
	case edpDateToYear:
		xr_sprintf(bufDate, "%04i", year);
		break;
	case edpDateToMonth:
		xr_sprintf(bufDate, "%s%c% 04i", month_str, dateSeparator, year);
		break;
	case edpDateToDay:
		xr_sprintf(bufDate, "%s %d%c %04i", month_str, day, dateSeparator, year);
		break;
	default:
		R_ASSERT(!"Unknown type of date precision");
	}

	return bufDate;
}

const shared_str InventoryUtilities::GetDateAsStringLegacy(ALife::_TIME_ID date, EDatePrecision datePrec, char dateSeparator)
{
	string32 bufDate;

	ZeroMemory(bufDate, sizeof(bufDate));

	u32 year = 0, month = 0, day = 0, hours = 0, mins = 0, secs = 0, milisecs = 0;

	split_time(date, year, month, day, hours, mins, secs, milisecs);

	// Date
	switch (datePrec)
	{
	case edpDateToYear:
		xr_sprintf(bufDate, "%04i", year);
		break;
	case edpDateToMonth:
		xr_sprintf(bufDate, "%02i%c%04i", month, dateSeparator, year);
		break;
	case edpDateToDay:
		xr_sprintf(bufDate, "%02i%c%02i%c%04i", day, dateSeparator, month, dateSeparator, year);
		break;
	default:
		R_ASSERT(!"Unknown type of date precision");
	}

	return bufDate;
}

const char* InventoryUtilities::GetTimePeriodAsString(LPSTR _buff, u32 buff_sz, ALife::_TIME_ID _from, ALife::_TIME_ID _to)
{
	u32 year1,month1,day1,hours1,mins1,secs1,milisecs1;
	u32 year2,month2,day2,hours2,mins2,secs2,milisecs2;
	
	split_time(_from, year1, month1, day1, hours1, mins1, secs1, milisecs1);
	split_time(_to, year2, month2, day2, hours2, mins2, secs2, milisecs2);
	
	int cnt		= 0;
	_buff[0]	= 0;

	if(month1!=month2)
		cnt = xr_sprintf(_buff+cnt,buff_sz-cnt,"%d %s ",month2-month1, *g_pStringTable->translate("ui_st_months"));

	if(!cnt && day1!=day2)
		cnt = xr_sprintf(_buff+cnt,buff_sz-cnt,"%d %s",day2-day1, *g_pStringTable->translate("ui_st_days"));

	if(!cnt && hours1!=hours2)
		cnt = xr_sprintf(_buff+cnt,buff_sz-cnt,"%d %s",hours2-hours1, *g_pStringTable->translate("ui_st_hours"));

	if(!cnt && mins1!=mins2)
		cnt = xr_sprintf(_buff+cnt,buff_sz-cnt,"%d %s",mins2-mins1, *g_pStringTable->translate("ui_st_mins"));

	if(!cnt && secs1!=secs2)
		cnt = xr_sprintf(_buff+cnt,buff_sz-cnt,"%d %s",secs2-secs1, *g_pStringTable->translate("ui_st_secs"));

	return _buff;
}

//////////////////////////////////////////////////////////////////////////

void InventoryUtilities::UpdateWeight(CUIStatic &wnd, bool withPrefix)
{
	CInventoryOwner *pInvOwner = smart_cast<CInventoryOwner*>(Level().CurrentEntity());
	R_ASSERT(pInvOwner);
	string256 buf;
	ZeroMemory(buf, sizeof(buf));

	float total = pInvOwner->inventory().CalcTotalWeight();
	float max	= pInvOwner->MaxCarryWeight();

	string16 cl;
	ZeroMemory(cl, sizeof(cl));

	if (total > max)
	{
		strcpy(cl, "%c[red]");
	}
	else
	{
		strcpy(cl, "%c[UI_orange]");
	}

	string32 prefix;
	ZeroMemory(prefix, sizeof(prefix));

	if (withPrefix)
	{
		xr_sprintf(prefix, "%%c[default]%s ", *g_pStringTable->translate("ui_inv_weight"));
	}
	else
	{
		strcpy(prefix, "");
	}

	xr_sprintf(buf, "%s%s%3.1f %s/%5.1f", prefix, cl, total, "%c[UI_orange]", max);
	wnd.SetText(buf);
	//	UIStaticWeight.ClipperOff();
}

void InventoryUtilities::UpdateWeightStr(CUIStatic* weightLabel, CUIStatic& wnd_max, CInventoryOwner* pInvOwner)
{
	R_ASSERT(pInvOwner);
	string256 buf;

	float total = pInvOwner->inventory().CalcTotalWeight();
	float max = pInvOwner->MaxCarryWeight();

	const char* kg_str = g_pStringTable->translate("st_kg").c_str();
	if (weightLabel != nullptr)
	{
		xr_sprintf(buf, "%.1f %s", total, kg_str);
		weightLabel->SetText(buf);
	}

	const char* max_str = g_pStringTable->translate("ui_inv_max_weight").c_str();
	xr_sprintf(buf, "(%s %.1f %s)", max_str, max, kg_str);
	wnd_max.SetText(buf);
}

void InventoryUtilities::UpdateVolumeStr(CUIStatic* volumeLabel, CUIStatic* volumeMax, CInventoryOwner* pInvOwner)
{
	R_ASSERT(pInvOwner);

	const CInventoryVolumeSystem& volumeSystem = CInventoryVolumeSystem::Get();
	const bool enabled = volumeSystem.IsEnabled();

	string64 buf = {};

	if (volumeLabel != nullptr)
	{
		if (enabled)
		{
			xr_sprintf(buf, "%.1f", volumeSystem.CalcRuckVolume(*pInvOwner));
			volumeLabel->SetText(buf);
		}
		else
		{
			volumeLabel->SetText("");
		}
	}

	if (volumeMax != nullptr)
	{
		if (enabled)
		{
			xr_sprintf(buf, "/ %.1f", volumeSystem.GetCapacity(*pInvOwner));
			volumeMax->SetText(buf);
		}
		else
		{
			volumeMax->SetText("");
		}
	}
}

//////////////////////////////////////////////////////////////////////////

void LoadStrings(CharInfoStrings *container, const char* section, const char* field)
{
	R_ASSERT(container);

	const char*				cfgRecord	= pSettings->r_string(section, field);
	u32					count		= _GetItemCount(cfgRecord);
	R_ASSERT3			(count%2, "there're must be an odd number of elements", field);
	string64			singleThreshold;
	ZeroMemory			(singleThreshold, sizeof(singleThreshold));
	int					upBoundThreshold	= 0;
	CharInfoStringID	id;

	for (u32 k = 0; k < count; k += 2)
	{
		_GetItem(cfgRecord, k, singleThreshold);
		id.second = singleThreshold;

		_GetItem(cfgRecord, k + 1, singleThreshold);
		if(k+1!=count)
			sscanf(singleThreshold, "%i", &upBoundThreshold);
		else
			upBoundThreshold	+= 1;

		id.first = upBoundThreshold;

		container->insert(id);
	}
}

//////////////////////////////////////////////////////////////////////////

void InitCharacterInfoStrings()
{
	if (charInfoReputationStrings && charInfoRankStrings) return;

	if (!charInfoReputationStrings)
	{
		// Create string->Id DB
		charInfoReputationStrings	= new CharInfoStrings();
		// Reputation
		LoadStrings(charInfoReputationStrings, relationsLtxSection, reputationgField);
	}

	if (!charInfoRankStrings)
	{
		// Create string->Id DB
		charInfoRankStrings			= new CharInfoStrings();
		// Ranks
		LoadStrings(charInfoRankStrings, relationsLtxSection, ratingField);
	}

	if (!charInfoGoodwillStrings)
	{
		// Create string->Id DB
		charInfoGoodwillStrings			= new CharInfoStrings();
		// Goodwills
		LoadStrings(charInfoGoodwillStrings, relationsLtxSection, goodwillField);
	}

}

//////////////////////////////////////////////////////////////////////////

void InventoryUtilities::ClearCharacterInfoStrings()
{
	xr_delete(charInfoReputationStrings);
	xr_delete(charInfoRankStrings);
	xr_delete(charInfoGoodwillStrings);
}

//////////////////////////////////////////////////////////////////////////

const char* InventoryUtilities::GetRankAsText(s32 rankID)
{
	InitCharacterInfoStrings();
	CharInfoStrings::const_iterator cit = charInfoRankStrings->upper_bound(rankID);
	if(charInfoRankStrings->end() == cit)
		return charInfoRankStrings->rbegin()->second.c_str();
	return cit->second.c_str();
}

//////////////////////////////////////////////////////////////////////////

const char* InventoryUtilities::GetReputationAsText(s32 rankID)
{
	InitCharacterInfoStrings();

	CharInfoStrings::const_iterator cit = charInfoReputationStrings->upper_bound(rankID);
	if(charInfoReputationStrings->end() == cit)
		return charInfoReputationStrings->rbegin()->second.c_str();

	return cit->second.c_str();
}

//////////////////////////////////////////////////////////////////////////

const char* InventoryUtilities::GetGoodwillAsText(s32 goodwill)
{
	InitCharacterInfoStrings();

	CharInfoStrings::const_iterator cit = charInfoGoodwillStrings->upper_bound(goodwill);
	if(charInfoGoodwillStrings->end() == cit)
		return charInfoGoodwillStrings->rbegin()->second.c_str();

	return cit->second.c_str();
}


//////////////////////////////////////////////////////////////////////////
// специальная функция для передачи info_portions при нажатии кнопок UI 
// (для tutorial)
void InventoryUtilities::SendInfoToActor(const char* info_id)
{
	if (!IsGameTypeSingle())
	{
		return;
	}

	if (!g_pGameLevel)
	{
		return;
	}

	CObject* entity = g_pGameLevel->CurrentEntity();
	if (CActor* actor = entity ? entity->cast_actor() : nullptr)
	{
		actor->TransferInfo(info_id, true);
	}
}

void InventoryUtilities::SendInfoToLuaScripts(shared_str info)
{
	if (!IsGameTypeSingle()) return;
	if ( info == shared_str("ui_talk_show") )
	{
		int mode = 10; // now Menu is Talk Dialog (show)
		luabind::functor<void>	funct;
		if (!ai().script_engine().functor("pda.actor_menu_mode", funct))
			return;
		funct( mode );
	}
	if ( info == shared_str("ui_talk_hide") )
	{
		int mode = 11; // Talk Dialog hide
		luabind::functor<void>	funct;
		if (!ai().script_engine().functor("pda.actor_menu_mode", funct))
			return;
		funct( mode );
	}
}

u32 InventoryUtilities::GetGoodwillColor(s32 gw)
{
	u32 res = 0xffc0c0c0;
	if(gw==0){
		res = 0xffc0c0c0;
	}else
	if(gw>1000){
		res = 0xff00ff00;
	}else
	if(gw<-1000){
		res = 0xffff0000;
	}
	return res;
}

u32 InventoryUtilities::GetReputationColor(s32 rv)
{
	u32 res = 0xffc0c0c0;
	if(rv==0){
		res = 0xffc0c0c0;
	}else
	if(rv>50){
		res = 0xff00ff00;
	}else
	if(rv<-50){
		res = 0xffff0000;
	}
	return res;
}

InventoryUtilities::InventoryIconParams InventoryUtilities::GetInventoryIconParams(const char* section)
{
	return GetInventoryIconParams(section, EngineExternal()[EEngineExternalGame::Enable3DIcons]);
}

InventoryUtilities::InventoryIconParams InventoryUtilities::GetInventoryIconParams(const char* section, bool Default3D)
{
	InventoryIconParams ret_struct;
	ret_struct.inv_grid_x = pSettings->r_float(section, "inv_grid_x");
	ret_struct.inv_grid_y = pSettings->r_float(section, "inv_grid_y");
	ret_struct.inv_grid_height = pSettings->r_float(section, "inv_grid_height");
	ret_struct.inv_grid_width = pSettings->r_float(section, "inv_grid_width");
	ret_struct.icons_texture = READ_IF_EXISTS(pSettings, r_string, section, "icons_texture", nullptr);
	ret_struct.scaleIcon = READ_IF_EXISTS(pSettings, r_float, section, "inv_scale", 1.0f);

	ret_struct._3d_static_visual = CInventoryItem::Read3DIconOverride(section).value_or(Default3D)
		? READ_IF_EXISTS(pSettings, r_string, section, "3d_static_visual_name", READ_IF_EXISTS(pSettings, r_string, section, "visual", nullptr))
		: nullptr;
	ret_struct._3d_static_rotate = READ_IF_EXISTS(pSettings, r_fvector3, section, "3d_static_rotate", ret_struct._3d_static_rotate.set(0, 0, 0));
	ret_struct._3d_static_rotate.mul(M_PI / 180.0f);
	ret_struct._3d_static_scale = READ_IF_EXISTS(pSettings, r_float, section, "3d_static_scale", 1.f);
	ret_struct.IconOffset = READ_IF_EXISTS(pSettings, r_fvector2, section, "3d_static_offset", Fvector2().set(0.0f, 0.0f));
	return ret_struct;
}

InventoryUtilities::ConditionDisplayParams InventoryUtilities::GetConditionDisplayParams(CInventoryItem* item)
{
	ConditionDisplayParams result = {};
	result.state = 0.0f;
	result.usePortion = false;
	result.portionCurrent = 0;
	result.portionMax = 0;
	result.hideBackground = false;

	if (item == nullptr)
	{
		return result;
	}

	if (!item->IsUsingCondition())
	{
		return result;
	}

	float condition = item->GetConditionToShow();

	CEatableItem* eatableItem = item->cast_eatable_item();
	if (eatableItem != nullptr)
	{
		u8 maxUses = eatableItem->GetMaxUses();
		if (maxUses > 0)
		{
			u8 remainingUses = eatableItem->GetRemainingUses();

			result.usePortion = true;
			result.portionCurrent = static_cast<int>(remainingUses);
			result.portionMax = static_cast<int>(maxUses);

			// Map the last portion to the minimum color and a full pack to the maximum.
			result.GradientPosition = maxUses > 1
				? static_cast<float>(std::max(0, remainingUses - 1)) / static_cast<float>(maxUses - 1)
				: static_cast<float>(remainingUses);

			if (maxUses < 8)
			{
				result.hideBackground = true;
			}

			if (remainingUses < 1)
			{
				condition = 0.0f;
			}
			else if (maxUses > 8)
			{
				condition = static_cast<float>(remainingUses) / static_cast<float>(maxUses);
			}
			else
			{
				condition = (static_cast<float>(remainingUses) * 0.125f) - 0.0625f;
			}
		}
	}

	result.state = condition;
	return result;
}

u32	InventoryUtilities::GetRelationColor(ALife::ERelationType relation)
{
	switch(relation) {
	case ALife::eRelationTypeFriend:
		return 0xff00ff00;
		break;
	case ALife::eRelationTypeNeutral:
		return 0xffc0c0c0;
		break;
	case ALife::eRelationTypeEnemy:
		return  0xffff0000;
		break;
	default:
		NODEFAULT;
	}
#ifdef DEBUG
	return 0xffffffff;
#endif
}
