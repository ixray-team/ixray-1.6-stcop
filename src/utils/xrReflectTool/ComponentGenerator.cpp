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

#include "ComponentGenerator.h"

#include <algorithm>
#include <map>

namespace XReflectTool
{
	namespace
	{
		// Field widgets of the generated file. Every reflected field type needs an overload here,
		// a field of an XREFLECT(Debug) struct is drawn as a tree node instead.
		constexpr const char* Prelude = R"PRELUDE(namespace
{
	void DrawField(const char* Label, float Value) { ImGui::Text("%s: %.3f", Label, Value); }
	void DrawField(const char* Label, double Value) { ImGui::Text("%s: %.3f", Label, Value); }
	void DrawField(const char* Label, bool Value) { ImGui::Text("%s: %s", Label, Value ? "true" : "false"); }
	void DrawField(const char* Label, const char* Value) { ImGui::Text("%s: %s", Label, Value != nullptr ? Value : "(null)"); }
	void DrawField(const char* Label, const shared_str& Value) { DrawField(Label, Value.c_str()); }
	void DrawField(const char* Label, const xr_string& Value) { DrawField(Label, Value.c_str()); }
	void DrawField(const char* Label, const Fvector2& Value) { ImGui::Text("%s: %.3f %.3f", Label, Value.x, Value.y); }
	void DrawField(const char* Label, const Fvector& Value) { ImGui::Text("%s: %.3f %.3f %.3f", Label, Value.x, Value.y, Value.z); }
	void DrawField(const char* Label, const Fvector4& Value) { ImGui::Text("%s: %.3f %.3f %.3f %.3f", Label, Value.x, Value.y, Value.z, Value.w); }
	void DrawField(const char* Label, const Fcolor& Value) { ImGui::Text("%s: %.3f %.3f %.3f %.3f", Label, Value.r, Value.g, Value.b, Value.a); }

	template <typename T>
		requires(std::is_integral_v<T> && !std::is_same_v<T, bool>)
	void DrawField(const char* Label, T Value)
	{
		if constexpr (std::is_signed_v<T>)
		{
			ImGui::Text("%s: %lld", Label, static_cast<long long>(Value));
		}
		else
		{
			ImGui::Text("%s: %llu", Label, static_cast<unsigned long long>(Value));
		}
	}

	template <typename T>
		requires std::is_enum_v<T>
	void DrawField(const char* Label, T Value)
	{
		DrawField(Label, static_cast<std::underlying_type_t<T>>(Value));
	}

	template <typename T>
	void DrawField(const char* Label, T* Value)
	{
		ImGui::Text("%s: %p", Label, static_cast<const void*>(Value));
	}
}

)PRELUDE";

		bool Matches(const std::string& QualifiedName, const std::string& Type)
		{
			return QualifiedName == Type || (QualifiedName.size() > Type.size() && QualifiedName.ends_with("::" + Type));
		}

		// The XREFLECT(Debug)/(Component) class a type names: exact name first, then a nested or namespaced one,
		// preferring a class nested in Scope.
		const ClassInfo* FindDebugClass(const std::vector<ClassInfo*>& Classes, std::string Type, const ClassInfo& Scope)
		{
			if (Type.starts_with("const "))
			{
				Type.erase(0, 6);
			}
			if (Type.starts_with("::"))
			{
				Type.erase(0, 2);
			}

			const ClassInfo* Found = nullptr;
			for (const ClassInfo* Class : Classes)
			{
				if (!Class->DebugView || !Matches(Class->QualifiedName, Type))
				{
					continue;
				}
				if (Class->QualifiedName == Type || Class->QualifiedName == Scope.QualifiedName + "::" + Type)
				{
					return Class;
				}
				Found = Found != nullptr ? Found : Class;
			}
			return Found;
		}

		std::string Quote(const std::string& Text)
		{
			std::string Out = "\"";
			for (char Char : Text)
			{
				if (Char == '\\' || Char == '"')
				{
					Out += '\\';
				}
				Out += Char;
			}
			return Out + "\"";
		}
	}

	void GenerateComponents(const std::string& Module, const std::string& Pch, const std::string& OutputDir, const std::vector<FileInfo>& Files,
		const std::vector<ClassInfo*>& Classes, std::vector<ParseError>& Errors)
	{
		std::vector<const ClassInfo*> DebugClasses;
		std::vector<std::string> Headers;
		for (const ClassInfo* Class : Classes)
		{
			if (!Class->DebugView)
			{
				continue;
			}

			const FileInfo& Owner = *std::find_if(Files.begin(), Files.end(), [&](const FileInfo& File) { return File.Path == Class->File; });
			if (Owner.IsSource)
			{
				Errors.push_back({ Class->File, Class->Line, "declare XREFLECT(Component) and XREFLECT(Debug) classes in headers" });
				continue;
			}
			if (std::find(Headers.begin(), Headers.end(), Owner.Path) == Headers.end())
			{
				Headers.push_back(Owner.Path);
			}
			DebugClasses.push_back(Class);
		}

		std::map<std::string, size_t> Ids;
		for (const ClassInfo* Class : DebugClasses)
		{
			Ids.emplace(Class->QualifiedName, Ids.size());
		}
		auto FunctionName = [&](const ClassInfo& Class) { return "Draw" + std::to_string(Ids.at(Class.QualifiedName)); };

		std::string Functions;
		std::string Entries;
		for (const ClassInfo* Class : DebugClasses)
		{
			std::string Body;
			for (const std::string& Base : Class->DeclaredBases)
			{
				if (const ClassInfo* BaseClass = FindDebugClass(Classes, Base, *Class))
				{
					Body += "\t\t" + FunctionName(*BaseClass) + "(Component);\n";
				}
			}

			for (const MemberInfo& Member : Class->Members)
			{
				if (!Member.Debug)
				{
					continue;
				}

				const std::string Field = "Component." + Member.Function.CppName;
				std::string Line;
				if (const ClassInfo* Nested = FindDebugClass(Classes, Member.IniType, *Class); Nested && Nested != Class)
				{
					Line = "\t\tif (ImGui::TreeNode(" + Quote(Member.DebugLabel) + "))\n\t\t{\n\t\t\t" + FunctionName(*Nested) + "(" + Field +
						");\n\t\t\tImGui::TreePop();\n\t\t}\n";
				}
				else
				{
					Line = "\t\tDrawField(" + Quote(Member.DebugLabel) + ", " + Field + ");\n";
				}
				Body += Guard(Member.Condition, Class->Condition, Line);
			}

			// A component may add a hand-written part, e.g. for containers.
			Body += "\t\tCustomDraw(Component);\n";

			std::string Function = "\t// " + Class->File + "(" + std::to_string(Class->Line) + ")\n";
			Function += "\tstatic void " + FunctionName(*Class) + "(const " + Class->QualifiedName + "& Component)\n\t{\n" + Body + "\t}\n";
			if (Class->Component)
			{
				Function += "\tstatic void " + FunctionName(*Class) + "Erased(const void* Component)\n\t{\n\t\t" + FunctionName(*Class) + "(*static_cast<const " +
					Class->QualifiedName + "*>(Component));\n\t}\n";
				Entries += Guard(Class->Condition, {}, "\t{ " + Quote(Class->QualifiedName) + ", &ObjectComponents::DebugAccess::" + FunctionName(*Class) + "Erased },\n");
			}
			Functions += Guard(Class->Condition, {}, Function) + "\n";
		}

		std::string Out = "// Generated by xrReflectTool. Do not edit.\n\n";
		if (!Pch.empty())
		{
			Out += "#include \"" + Pch + "\"\n";
		}

		if (!DebugClasses.empty())
		{
			Out += "\n#ifdef DEBUG_DRAW\n\n";
			for (const std::string& Header : Headers)
			{
				Out += "#include \"" + Header + "\"\n";
			}
			Out += "\n";
			Out += Prelude;
			Out += "// Friend of every component and of the structs it draws (XCOMPONENT_BODY / XDEBUG_BODY).\n";
			// requires-expressions need a template context; as a member it also sees private DebugDraw.
			const std::string CustomDraw = "\ttemplate <typename T>\n\tstatic void CustomDraw(const T& Component)\n\t{\n\t\tif constexpr (requires { Component.DebugDraw(); })\n\t\t{\n\t\t\tComponent.DebugDraw();\n\t\t}\n\t}\n\n";
			Out += "struct ObjectComponents::DebugAccess\n{\n" + CustomDraw + Functions + "};\n\n";
			if (!Entries.empty())
			{
				Out += "static const ObjectComponents::DebugDrawEntry ComponentDebugDraws[] =\n{\n" + Entries + "};\n\n";
				Out += "static const ObjectComponents::DebugDrawRegistrar ComponentDebugDrawRegistrar(ComponentDebugDraws, std::size(ComponentDebugDraws));\n\n";
			}
			Out += "#endif\n";
		}

		if (Errors.empty())
		{
			WriteIfChanged(OutputDir + "/" + Module + ".component.gen.cpp", ToCrlf(Out), Errors);
		}
	}
}
