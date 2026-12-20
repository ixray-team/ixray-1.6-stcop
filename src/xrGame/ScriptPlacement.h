#pragma once

struct lua_State;
class CLevel;
namespace ScriptPlacement
{
enum EEvent
{
	Press,
	Hold,
	Release,
	MouseMove,
	MouseWheel
};
void Register(lua_State* State);
void Draw(CLevel& Owner);
bool Input(CLevel& Owner, EEvent Event, int Key, int Action, int Dx = 0, int Dy = 0);
} // namespace ScriptPlacement
