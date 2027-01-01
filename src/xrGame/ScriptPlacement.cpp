#include "StdAfx.h"
#include "pch_script.h"
#include "ScriptPlacement.h"
#include "ImUtils/PlacementPanel.h"
#include "ScriptOgfPreview.h"
#include "Level.h"
#include "script_game_object.h"
#include "PhysicsShellHolder.h"
#include "../xrPhysics/ODE/PHShell.h"
#include "InventoryBox.h"
#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_object_registry.h"
#include "xrServer_Objects_ALife_Monsters.h"
#include "../xrEngine/xr_input.h"
#include "../xrUI/ui_defs.h"
#include "../Include/xrRender/RenderDeviceRender.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/PhysicsShell.h"

namespace ScriptPlacement
{
struct Primitive
{
	bool Visible = false;
	bool Marker = false;
	Fvector A{}, B{};
	Fmatrix Transform = Fidentity;
	Fcolor Color;
	ScriptOgfPreview::Mesh Mesh;
	xr_vector<ui_shader> Materials;
	Primitive() { Color.set(1.f, 1.f, 1.f, 1.f); }
};

// Lua handles do not retain geometry or renderer resources after teardown.
struct Handle
{
	std::weak_ptr<Primitive> Ref;
	bool Valid() const { return !Ref.expired(); }
	void Show(bool Value)
	{
		if (auto P = Ref.lock())
		{
			P->Visible = Value;
		}
	}
	void Tint(const Fcolor& Value)
	{
		if (auto P = Ref.lock(); P && _valid(Value.r) && _valid(Value.g) && _valid(Value.b) && _valid(Value.a))
		{
			P->Color = Value;
		}
	}
	void Move(const Fmatrix& Value)
	{
		if (auto P = Ref.lock(); P && _valid(Value))
		{
			P->Transform = Value;
		}
	}
	void Line(const Fvector& A, const Fvector& B, const Fcolor& Color)
	{
		if (auto P = Ref.lock(); P && _valid(A) && _valid(B))
		{
			P->A = A;
			P->B = B;
			Tint(Color);
			P->Visible = true;
		}
	}
};

class Session
{
public:
	xr_map<shared_str, xr_shared_ptr<Primitive>> Objects;
	luabind::functor<bool> Handler;
	u32 Token = 0;
	u32 Serial = 0;
	ui_shader Lines;
	Panel Browser;
};
static bool Available()
{
	return g_pGameLevel && UIRender && !g_dedicated_server && psDeviceFlags.test(rsR4) && !Level().IsParallel();
}
static Session& Current()
{
	auto& Active = Level().PlacementSession;
	if (!Active)
	{
		Active = xr_make_shared<Session>();
	}
	return *Active;
}
static bool Relative(const char* Path)
{
	return Path && *Path && xr_strlen(Path) < 240 && !strstr(Path, "..") && !strchr(Path, ':') && *Path != '/' && *Path != '\\';
}
static Handle Add(const char* Name, const char* Path, bool Marker)
{
	if (!Available() || !Name || !*Name || xr_strlen(Name) > 128 || Current().Objects.size() >= 1024)
	{
		return {};
	}
	auto Obj = xr_make_shared<Primitive>();
	Obj->Marker = Marker;
	if (Path)
	{
		if (!Relative(Path) || !FS.exist("$game_meshes$", Path))
		{
			return {};
		}
		CReaderGuarded File(FS.r_open("$game_meshes$", Path));
		if (!File || !ScriptOgfPreview::Load(*File, Obj->Mesh))
		{
			return {};
		}
		for (const auto& Group : Obj->Mesh.Groups)
		{
			if (!Relative(Group.Texture.c_str()))
			{
				return {};
			}
		}
	}
	Current().Objects[shared_str(Name)] = Obj;
	return {Obj};
}
static Handle Model(const char* Name, const char* Path)
{
	return Path ? Add(Name, Path, false) : Handle{};
}
static Handle Line(const char* Name)
{
	return Add(Name, nullptr, false);
}
static Handle Marker(const char* Name)
{
	return Add(Name, nullptr, true);
}
static void Clear(const char* Prefix)
{
	if (!g_pGameLevel || !Level().PlacementSession || !Prefix || !*Prefix)
	{
		return;
	}
	auto& Items = Current().Objects;
	const size_t Length = xr_strlen(Prefix);
	for (auto It = Items.begin(); It != Items.end();)
	{
		if (!strncmp(It->first.c_str(), Prefix, Length))
		{
			It = Items.erase(It);
		}
		else
		{
			++It;
		}
	}
}
static u32 Capture(const luabind::functor<bool>& Handler)
{
	if (!Available() || !Handler.is_valid())
	{
		return 0;
	}
	auto& Active = Current();
	if (Active.Token)
	{
		return 0;
	}
	Active.Handler = Handler;
	if (++Active.Serial == 0)
	{
		++Active.Serial;
	}
	Active.Token = Active.Serial;
	return Active.Token;
}
static bool Uncapture(u32 Token)
{
	if (!Token || !g_pGameLevel || !Level().PlacementSession || Current().Token != Token)
	{
		return false;
	}
	Current().Token = 0;
	Current().Handler = luabind::functor<bool>();
	return true;
}
static u32 OwnerToken()
{
	return g_pGameLevel && Level().PlacementSession ? Current().Token : 0;
}
static bool Held(int Key)
{
	return pInput && Key >= 0 && Key <= MOUSE_8 && pInput->iGetAsyncKeyState(Key);
}

bool Input(CLevel& Owner, EEvent Event, int Key, int Action, int Dx, int Dy)
{
	const auto Active = Owner.PlacementSession;
	if (!Active || !Active->Token || !Active->Handler.is_valid())
	{
		return false;
	}
	const auto Handler = Active->Handler;
	const auto Token = Active->Token;
	lua_State* Vm = Handler.lua_state();
	const int Top = lua_gettop(Vm);
	Handler.pushvalue();
	lua_pushinteger(Vm, int(Event));
	lua_pushinteger(Vm, Key);
	lua_pushinteger(Vm, Action);
	lua_pushinteger(Vm, Dx);
	lua_pushinteger(Vm, Dy);
	if (lua_pcall(Vm, 5, 1, 0) != 0)
	{
		Msg("! Placement input error: %s", lua_tostring(Vm, -1));
		lua_settop(Vm, Top);
		if (Active->Token == Token)
		{
			Active->Handler = luabind::functor<bool>();
			Active->Token = 0;
			Active->Objects.clear();
		}
		return true;
	}
	const bool Consumed = lua_toboolean(Vm, -1) != 0;
	lua_settop(Vm, Top);
	return Consumed;
}

static void DrawMesh(Primitive& Obj)
{
	if (Obj.Materials.empty())
	{
		Obj.Materials.resize(Obj.Mesh.Groups.size());
		for (size_t Index = 0; Index < Obj.Materials.size(); ++Index)
		{
			Obj.Materials[Index]->create("placement_model", Obj.Mesh.Groups[Index].Texture.c_str());
		}
	}
	UIRender->CacheSetXformWorld(Obj.Transform);
	for (size_t Index = 0; Index < Obj.Materials.size(); ++Index)
	{
		if (!Obj.Materials[Index]->inited())
		{
			continue;
		}
		UIRender->SetShader(*Obj.Materials[Index]);
		const auto& Points = Obj.Mesh.Groups[Index].Points;
		const u32 Color = Obj.Color.get();
		for (size_t Start = 0; Start < Points.size(); Start += 4095)
		{
			const u32 Count = std::min(4095u, u32(Points.size() - Start));
			UIRender->StartPrimitive(Count, IUIRender::ptTriList, IUIRender::pttLIT);
			for (size_t I = Start; I < Start + Count; ++I)
			{
				const auto& V = Points[I];
				UIRender->PushPoint(V.x, V.y, V.z, Color, V.u, V.v);
			}
			UIRender->FlushPrimitive();
		}
	}
}

void Draw(CLevel& Owner)
{
	auto* Active = Owner.PlacementSession.get();
	if (!Active || Active->Objects.empty() || !UIRender || !Device.m_pRender)
	{
		return;
	}
	Device.m_pRender->SetCacheXform(Device.mView, Device.mProject);
	UIRender->CacheSetCullMode(ERHI_CULLMODE::NONE);
	u32 Count = 0;
	for (const auto& [Name, Obj] : Active->Objects)
	{
		if (!Obj->Visible)
		{
			continue;
		}
		if (!Obj->Mesh.Groups.empty())
		{
			DrawMesh(*Obj);
		}
		else
		{
			Count += Obj->Marker ? 6 : 2;
		}
	}
	UIRender->CacheSetXformWorld(Fidentity);
	if (Count)
	{
		if (!Active->Lines->inited())
		{
			Active->Lines->create("placement_line");
		}
		if (Active->Lines->inited())
		{
			UIRender->SetShader(*Active->Lines);
			UIRender->StartPrimitive(Count, IUIRender::ptLineList, IUIRender::pttL);
			for (const auto& [Name, Obj] : Active->Objects)
			{
				if (!Obj->Visible || !Obj->Mesh.Groups.empty())
				{
					continue;
				}
				auto Push = [&](const Fvector& P)
				{ UIRender->PushPoint(P.x, P.y, P.z, Obj->Color.get(), 0.f, 0.f); };
				if (Obj->Marker)
				{
					const auto& M = Obj->Transform;
					for (const auto& Axis : {M.i, M.j, M.k})
					{
						Push(Fvector().sub(M.c, Axis));
						Push(Fvector().add(M.c, Axis));
					}
				}
				else
				{
					Push(Obj->A);
					Push(Obj->B);
				}
			}
			UIRender->FlushPrimitive();
		}
	}
	UIRender->CacheSetCullMode(ERHI_CULLMODE::BACK);
}
static bool Editable(CGameObject& Obj)
{
	return !Obj.getDestroy() && !Obj.H_Parent() && !Obj.cast_inventory_item() && !Obj.cast_entity() &&
		   pSettings->read_if_exists<bool>(Obj.cNameSect(), "placement_editable", false);
}
static Fvector Rotation(CScriptGameObject* Client)
{
	Fvector Angles{};
	if (Client)
	{
		Client->object().XFORM().getXYZ(Angles);
	}
	return Angles;
}
static bool SetVisible(CScriptGameObject* Client, bool Visible)
{
	if (!Client || !Editable(Client->object()))
	{
		return false;
	}
	Client->object().setVisible(Visible);
	return true;
}
static bool Visible(CScriptGameObject* Client)
{
	return Client && Client->object().getVisible();
}
static bool Move(CScriptGameObject* Client, const Fvector& Position, const Fvector& Rotation)
{
	if (!Client || !_valid(Position) || !_valid(Rotation) || !ai().get_alife())
	{
		return false;
	}
	auto& Obj = Client->object();
	if (!Editable(Obj))
	{
		return false;
	}
	auto* Server = ai().alife().objects().object(Obj.ID(), true);
	if (!Server || Server->ID_Parent != ALife::INVALID_OBJECT_ID || !Server->children.empty())
	{
		return false;
	}
	if (auto* Box = Obj.cast_inventory_box(); Box && !Box->IsEmpty())
	{
		return false;
	}
	auto* Holder = Obj.cast_physics_shell_holder();
	auto* Shell = Holder ? Holder->PPhysicsShell() : nullptr;
	if (Shell && !Shell->isActive())
	{
		return false;
	}
	Fmatrix Transform, Inverse, Delta;
	Transform.setXYZ(Rotation);
	Transform.c.set(Position);
	Inverse.invert(Obj.XFORM());
	Delta.mul(Transform, Inverse);
	if (!_valid(Delta))
	{
		return false;
	}
	if (Shell)
	{
		Shell->TransformPosition(Delta, mh_clear);
		// Refresh sleeping elements before the skeleton reads cached transforms.
		Fmatrix Refreshed;
		Shell->GetGlobalTransformDynamic(&Refreshed);
		Shell->mXFORM.set(Transform);
		const Fvector Zero = {0.f, 0.f, 0.f};
		Shell->set_LinearVel(Zero);
		Shell->set_AngularVel(Zero);
	}
	Obj.XFORM().set(Transform);
	if (auto* Bones = smart_cast<IKinematics*>(Obj.Visual()))
	{
		Bones->CalculateBones_Invalidate();
		Bones->CalculateBones(true);
	}
	Obj.spatial_move();
	Server->o_Position.set(Position);
	Server->o_Angle.set(Rotation);
	return true;
}
static bool ShowPanel(const luabind::object& Data)
{
	return Available() && !OwnerToken() && Current().Browser.Publish(Data);
}
static xr_shared_ptr<Panel> Menu;
static bool ShowMenu(const luabind::object& Data)
{
	if (g_dedicated_server || !psDeviceFlags.test(rsR4))
	{
		return false;
	}
	if (!Menu)
	{
		Menu = xr_make_shared<Panel>();
	}
	return Menu->Publish(Data);
}
static const char* PollMenu()
{
	return Menu ? Menu->Poll() : "";
}
static void CloseMenu()
{
	if (Menu)
	{
		Menu->Dismiss();
		Menu.reset();
	}
}
static bool ShowOverlay(const luabind::object& Data)
{
	return Available() && Current().Browser.Publish(Data, true);
}
static const char* PollPanel()
{
	return Available() ? Current().Browser.Poll() : "";
}
static void ClosePanel()
{
	if (g_pGameLevel && Level().PlacementSession)
	{
		Current().Browser.Dismiss();
	}
}

void Register(lua_State* State)
{
	using namespace luabind;
	module(State)[class_<Handle>("placement_handle")
					  .def("valid", &Handle::Valid)
					  .def("show", &Handle::Show)
					  .def("tint", &Handle::Tint)
					  .def("move", &Handle::Move)
					  .def("line", &Handle::Line)];
	module(State, "placement")[def("panel_show", &ShowPanel), def("overlay_show", &ShowOverlay), def("menu_show", &ShowMenu), def("menu_poll", &PollMenu), def("menu_close", &CloseMenu), def("panel_poll", &PollPanel), def("panel_close", &ClosePanel), def("available", &Available), def("add_ogf", &Model), def("add_line", &Line), def("add_marker", &Marker), def("clear_owner", &Clear), def("input_owner", &OwnerToken), def("capture_input", &Capture), def("release_input", &Uncapture), def("key_down", &Held), def("rotation", &Rotation), def("move", &Move), def("visible", &Visible), def("set_visible", &SetVisible)];
}
} // namespace ScriptPlacement
