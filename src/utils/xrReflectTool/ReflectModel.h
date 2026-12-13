// Copyright (c) 2026 IX-Ray and contributors. All rights reserved.
//
// This file is part of the IX-Ray engine and is licensed for use only within
// the IX-Ray project (https://github.com/ixray-team). The project-wide license
// in LICENSE.md does not apply to this file.
//
// You may use, modify and distribute this file only as part of IX-Ray or of
// a game or modification built on IX-Ray. Using, copying or adapting this file,
// or any part of it, in any other project is prohibited without prior written
// permission from the IX-Ray team.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED. IN NO EVENT SHALL THE AUTHORS BE LIABLE FOR ANY CLAIM, DAMAGES OR
// OTHER LIABILITY ARISING FROM THE USE OF THIS FILE.

#pragma once

// Reflection model shared by the parser and the code generators.

#include <map>
#include <string>
#include <utility>
#include <vector>

namespace XReflectTool
{
	struct ParseError
	{
		std::string File;
		int Line;
		std::string Message;
	};

	struct Specifiers
	{
		std::map<std::string, std::string> Values;
		int Line = 0;
		std::string Condition;

		bool Has(const std::string& Key) const
		{
			return Values.contains(Key);
		}

		std::string Get(const std::string& Key, const std::string& Default = {}) const
		{
			auto It = Values.find(Key);
			return It == Values.end() || It->second.empty() ? Default : It->second;
		}
	};

	struct FunctionInfo
	{
		std::string CppName;
		std::string ReturnType;
		std::vector<std::string> ParamTypes;
		std::string Qualifiers;
		std::string OperatorSymbol;
		// Index of the first parameter with a default value, -1 when there is none.
		int FirstDefault = -1;
	};

	enum class EMemberKind
	{
		Method,
		Field,
		Property,
		Constructor,
		Operator,
		Enum,
		Extension
	};

	struct MemberInfo
	{
		EMemberKind Kind;
		std::string LuaName;
		FunctionInfo Function;
		bool ReadOnly = false;
		std::string Condition;
		std::string Policies;
		// Property: C++ name of the setter member; empty for a read-only property.
		std::string Setter;
		// Enum: qualified enumerator prefix, the enum type, and the enumerator names.
		std::string EnumScope;
		std::string EnumType;
		std::vector<std::pair<std::string, std::string>> Enumerators; // Lua name, C++ name
		// Extension: free function bound as a method, its qualified name.
		std::string QualifiedName;
		// Field: exported to Lua and/or read from ini by XReflect::IniReader.
		bool LuaExport = true;
		bool IniRead = false;
		// IniRead: CInifile::read, the key must exist. IniReadExist: read_if_exists.
		bool IniRequired = false;
		// Nested reflected struct read with IniPrefix prepended to its keys.
		bool IniNested = false;
		std::string IniKey;
		// Read only when this earlier IniRead field of the class is true.
		std::string IniIf;
		// C++ type as declared, for the ltx schema of the editor
		std::string IniType;
		// XPROPERTY(SoundParam): float parameter of a sound shader, LuaName is its script name
		bool SoundParam = false;
		std::string SoundMin;
		std::string SoundMax;
		// XPROPERTY(Debug): shown in the Components Viewer, Name is the label; IniType holds the C++ type
		bool Debug = false;
		std::string DebugLabel;
	};

	struct ClassInfo
	{
		std::string File;
		int Line = 0;
		std::string QualifiedName;
		std::string LuaName;
		std::string Condition;
		std::string RuntimeCondition;
		bool LuaExport = false;
		bool IniRead = false;
		// Object class that reads the section: the editor maps it to the CLSIDs of the sections
		std::string IniOwner;
		bool Constructible = false;
		bool ToString = false;
		// XREFLECT(SoundShader): sound shader class registered in SoundShaderType
		bool SoundShader = false;
		std::string SoundName;
		// XREFLECT(Component): object component drawn in the Components Viewer.
		// XREFLECT(Debug): plain struct drawn as a nested field of a component.
		bool Component = false;
		bool DebugView = false;
		// Public bases as declared, before ResolveModel keeps only the Lua ones
		std::vector<std::string> DeclaredBases;
		std::vector<std::string> PublicBases;
		std::vector<std::string> ExplicitBases;
		std::vector<MemberInfo> Members;
	};

	struct FreeFunctionInfo
	{
		std::string File;
		int Line = 0;
		std::string LuaName;
		std::string QualifiedName;
		std::string Condition;
		std::string RuntimeCondition;
		std::string SelfClass;
		std::string Policies;
		FunctionInfo Function;
	};

	struct FreeEnumInfo
	{
		std::string File;
		int Line = 0;
		std::string SelfClass;
		// Lua class that owns the enum, set for standalone enum exports.
		std::string LuaClass;
		MemberInfo Member;
	};

	struct FileInfo
	{
		std::string Path;
		bool IsSource = false;
		std::string Stem;
		std::vector<ClassInfo> Classes;
		std::vector<FreeFunctionInfo> Functions;
		std::vector<FreeEnumInfo> Enums;
	};

	std::string Trim(std::string Text);
	std::vector<std::string> SplitList(const std::string& Text, char Separator);
	std::string JoinList(const std::vector<std::string>& Items);

	// Emits Text under "#if Condition" unless the condition is empty or already in force.
	std::string Guard(const std::string& Condition, const std::string& Enclosing, const std::string& Text);

	std::string ReadFile(const std::string& Path);
	std::string ToCrlf(const std::string& Text);
	bool WriteIfChanged(const std::string& Path, const std::string& Content, std::vector<ParseError>& Errors);
}
