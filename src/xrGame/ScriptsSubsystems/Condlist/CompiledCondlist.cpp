#include "StdAfx.h"
#include "pch_script.h"

#include "ai_space.h"
#include "alife_simulator.h"
#include "alife_registry_container.h"
#include "InfoPortionDefs.h"

namespace
{
	constexpr const char* MetatableName = "xr_condlist.compiled";
	constexpr const char* CacheName = "xr_condlist.cache";
	constexpr int NoSlot = 0;
	constexpr int PickCompiledIndex = 4;
	constexpr int PickAnchorIndex = 5;

	enum class EEntryKind : u8
	{
		Info,
		Probability,
		Function
	};

	struct SEntry
	{
		EEntryKind Kind = EEntryKind::Info;
		bool Flag = false;
		lua_Number Probability = 0;
		shared_str Info;
		int NameRef = NoSlot;
		int NamespaceRef = NoSlot;
		int ParamsRef = NoSlot;
	};

	struct SBranch
	{
		int SectionRef = NoSlot;
		bool Never = false;
		xr_vector<SEntry> Check;
		xr_vector<SEntry> Set;
	};

	struct SCompiled
	{
		xr_vector<SBranch> Branches;
		int AnchorIndex = 0;
		int Count = 0;

		int Store(lua_State* L, int Index)
		{
			lua_pushvalue(L, Index);
			return StoreTop(L);
		}

		int StoreTop(lua_State* L)
		{
			lua_rawseti(L, AnchorIndex, ++Count);
			return Count;
		}
	};

	bool IsSpace(char Char)
	{
		return std::isspace(static_cast<unsigned char>(Char)) != 0;
	}

	bool IsSign(char Char)
	{
		return Char == '-' || Char == '+' || Char == '~' || Char == '=' || Char == '!';
	}

	void Abort(lua_State* L, const char* Message)
	{
		lua_getglobal(L, "abort");
		if (lua_isfunction(L, -1))
		{
			lua_pushstring(L, "%s");
			lua_pushstring(L, Message);
			lua_call(L, 2, 0);
			return;
		}
		lua_pop(L, 1);
		luaL_error(L, "%s", Message);
	}

	template <typename Callback>
	void ForEachPiece(xr_string_view Text, char Delimiter, Callback&& OnPiece)
	{
		size_t Position = 0;
		while (Position < Text.size())
		{
			size_t Begin = Position;
			while (Begin < Text.size() && IsSpace(Text[Begin]))
			{
				++Begin;
			}

			if (Begin == Text.size() || Text[Begin] == Delimiter)
			{
				if (Begin == Position)
				{
					++Position;
					continue;
				}
				--Begin;
			}

			size_t End = Begin;
			while (End < Text.size() && Text[End] != Delimiter)
			{
				++End;
			}

			OnPiece(Text.substr(Begin, End - Begin));
			Position = End;
		}
	}

	bool FindEnclosed(xr_string_view Text, char Open, char Close, size_t& OpenAt, size_t& CloseAt, xr_string_view& Inner)
	{
		OpenAt = Text.find(Open);
		if (OpenAt == xr_string_view::npos)
		{
			return false;
		}

		CloseAt = Text.rfind(Close);
		if (CloseAt == xr_string_view::npos || CloseAt <= OpenAt)
		{
			return false;
		}

		size_t Begin = OpenAt + 1;
		while (Begin < CloseAt && IsSpace(Text[Begin]))
		{
			++Begin;
		}
		Inner = Text.substr(Begin, CloseAt - Begin);
		return true;
	}

	void PushString(lua_State* L, xr_string_view Text)
	{
		lua_pushlstring(L, Text.data(), Text.size());
	}

	void PushParams(lua_State* L, xr_string_view Text)
	{
		lua_newtable(L);
		int Index = 1;
		ForEachPiece(Text, ':', [L, &Index](xr_string_view Piece)
		{
			PushString(L, Piece);
			if (lua_isnumber(L, -1))
			{
				const lua_Number Number = lua_tonumber(L, -1);
				lua_pop(L, 1);
				lua_pushnumber(L, Number);
			}
			lua_rawseti(L, -2, Index++);
		});
	}

	void PushEntries(lua_State* L, const xr_string_view* Text)
	{
		lua_newtable(L);
		if (Text == nullptr)
		{
			return;
		}

		const xr_string_view Source = *Text;
		int Index = 1;
		size_t Position = 0;
		while (Position < Source.size())
		{
			size_t Begin = Position;
			while (Begin < Source.size() && IsSpace(Source[Begin]))
			{
				++Begin;
			}

			if (Begin + 1 >= Source.size() || !IsSign(Source[Begin]) || IsSign(Source[Begin + 1]) || IsSpace(Source[Begin + 1]))
			{
				++Position;
				continue;
			}

			size_t End = Begin + 1;
			while (End < Source.size() && !IsSign(Source[End]) && !IsSpace(Source[End]))
			{
				++End;
			}
			Position = End;

			const char Sign = Source[Begin];
			xr_string_view Name = Source.substr(Begin + 1, End - Begin - 1);
			bool HasParams = false;

			const size_t ParamsAt = Name.find('(');
			if (ParamsAt != xr_string_view::npos)
			{
				if (Name.back() != ')')
				{
					const xr_string Message = "wrong condlist " + xr_string(Source.data(), Source.size());
					Abort(L, Message.c_str());
				}

				if (ParamsAt + 2 < Name.size())
				{
					PushParams(L, Name.substr(ParamsAt + 1, Name.size() - ParamsAt - 2));
				}
				else
				{
					lua_newtable(L);
				}
				HasParams = true;
				Name = Name.substr(0, ParamsAt);
			}

			const int ParamsIndex = lua_gettop(L);
			lua_newtable(L);
			switch (Sign)
			{
			case '+':
			case '-':
				PushString(L, Name);
				lua_setfield(L, -2, "name");
				lua_pushboolean(L, Sign == '+');
				lua_setfield(L, -2, "required");
				break;
			case '~':
				PushString(L, Name);
				if (lua_isnumber(L, -1))
				{
					const lua_Number Number = lua_tonumber(L, -1);
					lua_pop(L, 1);
					lua_pushnumber(L, Number);
					lua_setfield(L, -2, "prob");
				}
				else
				{
					lua_pop(L, 1);
				}
				break;
			default:
				PushString(L, Name);
				lua_setfield(L, -2, "func");
				lua_pushboolean(L, Sign == '=');
				lua_setfield(L, -2, "expected");
				if (HasParams)
				{
					lua_pushvalue(L, ParamsIndex);
					lua_setfield(L, -2, "params");
				}
				break;
			}

			if (HasParams)
			{
				lua_remove(L, ParamsIndex);
			}
			lua_rawseti(L, -2, Index++);
		}
	}

	bool IsAllowed(char Char)
	{
		if ((Char >= 'a' && Char <= 'z') || (Char >= 'A' && Char <= 'Z') || (Char >= '0' && Char <= '9') || IsSpace(Char))
		{
			return true;
		}
		return std::strchr(".,{}%@-+=~!_():/\\", Char) != nullptr && Char != '\0';
	}

	void Validate(lua_State* L, xr_string_view Source)
	{
		const char* Error = nullptr;
		char Symbol = 0;
		bool InCheck = false;
		bool InSet = false;

		for (const char Char : Source)
		{
			if (!IsAllowed(Char))
			{
				Error = "symbol '%c' out of the mask [a-zA-Z0-9 .,{}%%@-+=~!_():/\\]";
				Symbol = Char;
				break;
			}

			if (Char == ',')
			{
				if (InCheck || InSet)
				{
					break;
				}
				continue;
			}

			if (Char == '{')
			{
				if (InSet)
				{
					Error = "'{' between the percents";
					break;
				}
				if (InCheck)
				{
					Error = "'{' inside {...}";
					break;
				}
				InCheck = true;
			}
			else if (Char == '}')
			{
				if (!InCheck)
				{
					Error = "'}' without '{'";
					break;
				}
				InCheck = false;
			}
			else if (Char == '%')
			{
				if (InCheck)
				{
					Error = "'%%' inside {...}";
					break;
				}
				InSet = !InSet;
			}
			else if (!InCheck && !InSet && IsSign(Char))
			{
				Error = "'%c' outside {...} and %%...%%: a bracket or a percent is missing";
				Symbol = Char;
				break;
			}
		}

		if (Error == nullptr)
		{
			if (InCheck)
			{
				Error = "'{' without '}'";
			}
			else if (InSet)
			{
				Error = "'%%' without the closing '%%'";
			}
		}

		if (Error == nullptr)
		{
			return;
		}

		string256 Reason;
		xr_sprintf(Reason, Error, Symbol);
		const xr_string Message = xr_string("xr_condlist: wrong condlist \"") + xr_string(Source.data(), Source.size()) + "\": " + Reason;
		Abort(L, Message.c_str());
	}

	void PushParsed(lua_State* L, xr_string_view Source)
	{
		lua_newtable(L);
		int Index = 1;
		ForEachPiece(Source, ',', [L, &Index](xr_string_view Field)
		{
			xr_string Remainings;
			xr_string_view Check;
			size_t OpenAt = 0;
			size_t CloseAt = 0;
			const bool HasCheck = FindEnclosed(Field, '{', '}', OpenAt, CloseAt, Check);
			if (HasCheck)
			{
				Remainings.append(Field.substr(0, OpenAt));
				Remainings.append(Field.substr(CloseAt + 1));
			}
			else
			{
				Remainings.assign(Field);
			}

			xr_string Section;
			xr_string_view Set;
			const bool HasSet = FindEnclosed(Remainings, '%', '%', OpenAt, CloseAt, Set);
			if (HasSet)
			{
				Section.append(xr_string_view(Remainings).substr(0, OpenAt));
				Section.append(xr_string_view(Remainings).substr(CloseAt + 1));
			}
			else
			{
				Section = Remainings;
			}

			size_t SectionBegin = 0;
			while (SectionBegin < Section.size() && IsSpace(Section[SectionBegin]))
			{
				++SectionBegin;
			}

			lua_newtable(L);
			PushString(L, xr_string_view(Section).substr(SectionBegin));
			lua_setfield(L, -2, "section");
			PushEntries(L, HasCheck ? &Check : nullptr);
			lua_setfield(L, -2, "infop_check");
			PushEntries(L, HasSet ? &Set : nullptr);
			lua_setfield(L, -2, "infop_set");
			lua_rawseti(L, -2, Index++);
		});
	}

	void CompileEntries(lua_State* L, SCompiled& Compiled, xr_vector<SEntry>& Entries)
	{
		if (!lua_istable(L, -1))
		{
			return;
		}

		const int Table = lua_gettop(L);
		lua_pushnil(L);
		while (lua_next(L, Table) != 0)
		{
			const int Item = lua_gettop(L);
			SEntry& Entry = Entries.emplace_back();

			lua_getfield(L, Item, "prob");
			const bool HasProbability = lua_toboolean(L, -1) != 0;
			if (HasProbability)
			{
				if (!lua_isnumber(L, -1))
				{
					luaL_error(L, "xr_condlist: the probability is not a number");
				}
				Entry.Kind = EEntryKind::Probability;
				Entry.Probability = lua_tonumber(L, -1);
			}
			lua_pop(L, 1);

			if (!HasProbability)
			{
				lua_getfield(L, Item, "func");
				if (lua_toboolean(L, -1))
				{
					Entry.Kind = EEntryKind::Function;
					size_t Size = 0;
					const char* Text = lua_tolstring(L, -1, &Size);
					if (Text == nullptr)
					{
						luaL_error(L, "xr_condlist: the function name is not a string");
					}

					const xr_string_view Name(Text, Size);
					const size_t Dot = Name.find('.');
					if (Dot == xr_string_view::npos)
					{
						Entry.NameRef = Compiled.Store(L, -1);
					}
					else
					{
						PushString(L, Name.substr(0, Dot));
						Entry.NamespaceRef = Compiled.StoreTop(L);
						const xr_string_view Rest = Name.substr(Dot + 1);
						PushString(L, Rest.substr(0, Rest.find('.')));
						Entry.NameRef = Compiled.StoreTop(L);
					}
					lua_pop(L, 1);

					lua_getfield(L, Item, "expected");
					Entry.Flag = lua_toboolean(L, -1) != 0;
					lua_pop(L, 1);

					lua_getfield(L, Item, "params");
					if (lua_toboolean(L, -1))
					{
						Entry.ParamsRef = Compiled.Store(L, -1);
					}
					lua_pop(L, 1);
				}
				else
				{
					lua_pop(L, 1);
					Entry.Kind = EEntryKind::Info;
					lua_getfield(L, Item, "name");
					if (const char* Name = lua_tostring(L, -1))
					{
						Entry.Info = Name;
						Entry.NameRef = Compiled.Store(L, -1);
					}
					lua_pop(L, 1);

					lua_getfield(L, Item, "required");
					Entry.Flag = lua_toboolean(L, -1) != 0;
					lua_pop(L, 1);
				}
			}

			lua_pop(L, 1);
		}
	}

	SCompiled* PushCompiled(lua_State* L, int Index)
	{
		if (Index < 0)
		{
			Index = lua_gettop(L) + 1 + Index;
		}

		void* Memory = lua_newuserdata(L, sizeof(SCompiled));
		SCompiled* Compiled = new (Memory) SCompiled();
		luaL_getmetatable(L, MetatableName);
		lua_setmetatable(L, -2);
		const int UserdataIndex = lua_gettop(L);
		lua_newtable(L);
		lua_pushvalue(L, -1);
		lua_setfenv(L, UserdataIndex);
		Compiled->AnchorIndex = lua_gettop(L);

		lua_pushnil(L);
		while (lua_next(L, Index) != 0)
		{
			const int Item = lua_gettop(L);
			if (!lua_istable(L, Item))
			{
				luaL_error(L, "xr_condlist: a branch of the condlist is not a table");
			}

			SBranch& Branch = Compiled->Branches.emplace_back();
			lua_getfield(L, Item, "section");
			const char* Section = lua_type(L, -1) == LUA_TSTRING ? lua_tostring(L, -1) : nullptr;
			Branch.Never = Section != nullptr && xr_strcmp(Section, "never") == 0;
			Branch.SectionRef = Compiled->StoreTop(L);

			lua_getfield(L, Item, "infop_check");
			CompileEntries(L, *Compiled, Branch.Check);
			lua_pop(L, 1);

			lua_getfield(L, Item, "infop_set");
			CompileEntries(L, *Compiled, Branch.Set);
			lua_pop(L, 1);

			lua_pop(L, 1);
		}

		lua_pop(L, 1);
		Compiled->AnchorIndex = 0;
		return Compiled;
	}

	SCompiled* TestCompiled(lua_State* L, int Index)
	{
		void* Data = lua_touserdata(L, Index);
		if (Data == nullptr || !lua_getmetatable(L, Index))
		{
			return nullptr;
		}
		luaL_getmetatable(L, MetatableName);
		const bool Same = lua_rawequal(L, -1, -2) != 0;
		lua_pop(L, 2);
		return Same ? static_cast<SCompiled*>(Data) : nullptr;
	}

	bool HasAlifeInfo(const shared_str& Info)
	{
		if (Info.size() == 0)
		{
			return false;
		}

		CALifeSimulator* Simulator = ai().get_alife();
		if (Simulator == nullptr)
		{
			return false;
		}

		const KNOWN_INFO_CONTAINER* Known = Simulator->registry().get<CInfoPortionRegistry>().object(0, true);
		return Known != nullptr && Known->HasInfo(Info);
	}

	void PushFunction(lua_State* L, const SEntry& Entry, const char* DefaultNamespace)
	{
		if (Entry.NamespaceRef == NoSlot)
		{
			lua_getglobal(L, DefaultNamespace);
		}
		else
		{
			lua_rawgeti(L, PickAnchorIndex, Entry.NamespaceRef);
			lua_gettable(L, LUA_GLOBALSINDEX);
		}

		if (lua_istable(L, -1))
		{
			lua_rawgeti(L, PickAnchorIndex, Entry.NameRef);
			lua_gettable(L, -2);
			lua_remove(L, -2);
		}
		else
		{
			lua_pop(L, 1);
			lua_pushnil(L);
		}

		if (!lua_isfunction(L, -1))
		{
			lua_rawgeti(L, PickAnchorIndex, Entry.NameRef);
			const char* Name = lua_tostring(L, -1);
			const char* Namespace = DefaultNamespace;
			if (Entry.NamespaceRef != NoSlot)
			{
				lua_rawgeti(L, PickAnchorIndex, Entry.NamespaceRef);
				Namespace = lua_tostring(L, -1);
			}

			string512 Message;
			xr_sprintf(Message, "pick_section_from_condlist: function '%s' is not defined in %s.script", Name ? Name : "?", Namespace ? Namespace : "?");
			Abort(L, Message);
			luaL_error(L, "%s", Message);
		}
	}

	void CallFunction(lua_State* L, const SEntry& Entry, const char* DefaultNamespace, int Results)
	{
		PushFunction(L, Entry, DefaultNamespace);
		lua_pushvalue(L, 1);
		lua_pushvalue(L, 2);
		int Arguments = 2;
		if (Entry.ParamsRef != NoSlot)
		{
			lua_rawgeti(L, PickAnchorIndex, Entry.ParamsRef);
			++Arguments;
		}
		lua_call(L, Arguments, Results);
	}

	lua_Number Random100(lua_State* L)
	{
		lua_getglobal(L, "math");
		lua_getfield(L, -1, "random");
		lua_remove(L, -2);
		lua_pushinteger(L, 100);
		lua_call(L, 1, 1);
		const lua_Number Value = lua_tonumber(L, -1);
		lua_pop(L, 1);
		return Value;
	}

	int CollectCompiled(lua_State* L)
	{
		SCompiled* Compiled = static_cast<SCompiled*>(luaL_checkudata(L, 1, MetatableName));
		Compiled->~SCompiled();
		return 0;
	}

	void PushCache(lua_State* L)
	{
		if (luaL_newmetatable(L, MetatableName))
		{
			lua_pushcfunction(L, CollectCompiled);
			lua_setfield(L, -2, "__gc");
		}
		lua_pop(L, 1);

		lua_getfield(L, LUA_REGISTRYINDEX, CacheName);
		if (lua_istable(L, -1))
		{
			return;
		}
		lua_pop(L, 1);

		lua_newtable(L);
		lua_newtable(L);
		lua_pushstring(L, "k");
		lua_setfield(L, -2, "__mode");
		lua_setmetatable(L, -2);
		lua_pushvalue(L, -1);
		lua_setfield(L, LUA_REGISTRYINDEX, CacheName);
	}

	luabind::object CallRaw(lua_CFunction Function, std::initializer_list<const luabind::object*> Arguments)
	{
		lua_State* L = (*Arguments.begin())->lua_state();
		lua_pushcfunction(L, Function);
		for (const luabind::object* Argument : Arguments)
		{
			Argument->pushvalue();
		}
		lua_call(L, static_cast<int>(Arguments.size()), 1);
		luabind::object Result(L);
		Result.set();
		return Result;
	}

	int Parse(lua_State* L)
	{
		PROF_EVENT("xr_condlist.parse");

		size_t Size = 0;
		const char* Source = luaL_checklstring(L, 1, &Size);
		Validate(L, xr_string_view(Source, Size));
		PushParsed(L, xr_string_view(Source, Size));
		const int Parsed = lua_gettop(L);

		PushCache(L);
		lua_pushvalue(L, Parsed);
		PushCompiled(L, Parsed);
		lua_rawset(L, -3);
		lua_pop(L, 1);

		return 1;
	}

	int Pick(lua_State* L)
	{
		PROF_EVENT("xr_condlist.pick");

		lua_settop(L, 3);
		luaL_checktype(L, 3, LUA_TTABLE);

		PushCache(L);
		lua_pushvalue(L, 3);
		lua_rawget(L, -2);
		lua_remove(L, -2);

		SCompiled* Compiled = TestCompiled(L, -1);
		if (Compiled == nullptr)
		{
			lua_pop(L, 1);
			Compiled = PushCompiled(L, 3);
		}

		lua_getfenv(L, PickCompiledIndex);
		lua_Number Random = -1;

		for (const SBranch& Branch : Compiled->Branches)
		{
			bool Met = true;
			for (const SEntry& Entry : Branch.Check)
			{
				if (Entry.Kind == EEntryKind::Probability)
				{
					if (Random < 0)
					{
						Random = Random100(L);
					}
					if (Entry.Probability < Random)
					{
						Met = false;
						break;
					}
				}
				else if (Entry.Kind == EEntryKind::Function)
				{
					CallFunction(L, Entry, "xr_conditions", 1);
					const bool Result = lua_toboolean(L, -1) != 0;
					lua_pop(L, 1);
					if (Result != Entry.Flag)
					{
						Met = false;
						break;
					}
				}
				else if (HasAlifeInfo(Entry.Info) != Entry.Flag)
				{
					Met = false;
					break;
				}
			}

			if (!Met)
			{
				continue;
			}

			for (const SEntry& Entry : Branch.Set)
			{
				bool HasActor = false;
				lua_getglobal(L, "db");
				if (lua_istable(L, -1))
				{
					lua_getfield(L, -1, "actor");
					HasActor = !lua_isnil(L, -1);
				}
				lua_settop(L, PickAnchorIndex);
				if (!HasActor)
				{
					Abort(L, "TRYING TO SET INFOS THEN ACTOR IS NIL");
				}

				if (Entry.Kind == EEntryKind::Function)
				{
					CallFunction(L, Entry, "xr_effects", 0);
				}
				else if (Entry.Kind == EEntryKind::Info && Entry.Info.size() != 0)
				{
					const bool Has = HasAlifeInfo(Entry.Info);
					if (Entry.Flag && !Has)
					{
						lua_pushvalue(L, 1);
						lua_getfield(L, -1, "give_info_portion");
						lua_insert(L, -2);
						lua_rawgeti(L, PickAnchorIndex, Entry.NameRef);
						lua_call(L, 2, 0);
					}
					else if (!Entry.Flag && Has)
					{
						lua_getglobal(L, "disable_info");
						lua_rawgeti(L, PickAnchorIndex, Entry.NameRef);
						lua_call(L, 1, 0);
					}
				}
			}

			if (Branch.Never)
			{
				lua_pushnil(L);
			}
			else
			{
				lua_rawgeti(L, PickAnchorIndex, Branch.SectionRef);
			}
			return 1;
		}

		lua_pushnil(L);
		return 1;
	}
}

XREFLECT(LuaExport, Name = "xr_condlist.parse")
luabind::object CondlistParse(luabind::object Source)
{
	return CallRaw(Parse, { &Source });
}

XREFLECT(LuaExport, Name = "xr_condlist.pick")
luabind::object CondlistPick(luabind::object Actor, luabind::object Npc, luabind::object Condlist)
{
	return CallRaw(Pick, { &Actor, &Npc, &Condlist });
}

#include "CompiledCondlist.reflect.inl"
