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

#include "ReflectParser.h"

#include <algorithm>
#include <map>
#include <set>
#include <sstream>

namespace XReflectTool
{
	namespace
	{
		enum class ETokenKind
		{
			Identifier,
			Number,
			String,
			Punct
		};

		struct Token
		{
			ETokenKind Kind;
			std::string Text;
			int Line;
			int Condition;
		};

		bool IsWordToken(const Token& Tok)
		{
			return Tok.Kind == ETokenKind::Identifier || Tok.Kind == ETokenKind::Number;
		}

		bool IsIdentStart(char C)
		{
			return (C >= 'a' && C <= 'z') || (C >= 'A' && C <= 'Z') || C == '_';
		}

		bool IsIdentChar(char C)
		{
			return IsIdentStart(C) || (C >= '0' && C <= '9');
		}

		// Tracks #if / #ifdef / #ifndef / #elif / #else / #endif so every token knows the
		// preprocessor condition it sits under. Include guards are dropped.
		class ConditionTracker
		{
		public:
			std::vector<std::string> Table = { "" };

			int Current() const
			{
				return CurrentIndex;
			}

			void OnDirective(const std::string& Directive, size_t TokenCount)
			{
				size_t KeyEnd = 0;
				while (KeyEnd < Directive.size() && IsIdentChar(Directive[KeyEnd]))
				{
					++KeyEnd;
				}
				std::string Key = Directive.substr(0, KeyEnd);
				std::string Arg = Trim(Directive.substr(KeyEnd));

				if (!Frames.empty() && Frames.back().GuardCandidate)
				{
					Frame& Top = Frames.back();
					Top.GuardCandidate = false;
					if (Key == "define" && TokenCount == Top.TokensAtOpen && Arg.substr(0, Arg.find_first_of(" \t(")) == Top.GuardName)
					{
						Top.Branches.clear();
						Top.Expression.clear();
						Rebuild();
						return;
					}
				}

				if (Key == "if" || Key == "ifdef" || Key == "ifndef")
				{
					Frame NewFrame;
					std::string Cond = Key == "if" ? "(" + Arg + ")" : (Key == "ifdef" ? "defined(" + Arg + ")" : "!defined(" + Arg + ")");
					NewFrame.Branches.push_back(Cond);
					NewFrame.Expression = Cond;
					NewFrame.GuardCandidate = Key == "ifndef" && Frames.empty();
					NewFrame.GuardName = Arg;
					NewFrame.TokensAtOpen = TokenCount;
					Frames.push_back(NewFrame);
				}
				else if ((Key == "elif" || Key == "elifdef" || Key == "elifndef") && !Frames.empty())
				{
					Frame& Top = Frames.back();
					std::string Cond = Key == "elif" ? "(" + Arg + ")" : (Key == "elifdef" ? "defined(" + Arg + ")" : "!defined(" + Arg + ")");
					Top.Expression = Negated(Top.Branches) + " && " + Cond;
					Top.Branches.push_back(Cond);
				}
				else if (Key == "else" && !Frames.empty())
				{
					Frame& Top = Frames.back();
					Top.Expression = Top.Branches.empty() ? std::string() : Negated(Top.Branches);
				}
				else if (Key == "endif" && !Frames.empty())
				{
					Frames.pop_back();
				}
				else
				{
					return;
				}
				Rebuild();
			}

		private:
			struct Frame
			{
				std::vector<std::string> Branches;
				std::string Expression;
				bool GuardCandidate = false;
				std::string GuardName;
				size_t TokensAtOpen = 0;
			};

			std::vector<Frame> Frames;
			std::map<std::string, int> Indices = { { "", 0 } };
			int CurrentIndex = 0;

			static std::string Negated(const std::vector<std::string>& Branches)
			{
				std::string Result;
				for (const std::string& Branch : Branches)
				{
					Result += (Result.empty() ? "!" : " && !") + (Branch.front() == '(' ? Branch : "(" + Branch + ")");
				}
				return Result;
			}

			void Rebuild()
			{
				std::string Joined;
				for (const Frame& Entry : Frames)
				{
					if (!Entry.Expression.empty())
					{
						Joined += (Joined.empty() ? "" : " && ") + Entry.Expression;
					}
				}

				auto [It, Inserted] = Indices.emplace(Joined, (int)Table.size());
				if (Inserted)
				{
					Table.push_back(Joined);
				}
				CurrentIndex = It->second;
			}
		};

		std::vector<Token> Tokenize(const std::string& Src, ConditionTracker& Conditions)
		{
			std::vector<Token> Tokens;
			size_t Pos = Src.starts_with("\xEF\xBB\xBF") ? 3 : 0; // UTF-8 BOM
			int Line = 1;
			bool LineStart = true;

			auto Push = [&](ETokenKind Kind, std::string Text)
			{
				Tokens.push_back({ Kind, std::move(Text), Line, Conditions.Current() });
			};

			while (Pos < Src.size())
			{
				char C = Src[Pos];
				if (C == '\n')
				{
					++Line;
					++Pos;
					LineStart = true;
					continue;
				}

				if (C == ' ' || C == '\t' || C == '\r' || C == '\f' || C == '\v')
				{
					++Pos;
					continue;
				}

				// Preprocessor directive: collect its text (with continuations, without comments).
				if (C == '#' && LineStart)
				{
					std::string Directive;
					++Pos;
					while (Pos < Src.size() && Src[Pos] != '\n')
					{
						if (Src[Pos] == '\\' && Pos + 1 < Src.size() && (Src[Pos + 1] == '\n' || Src[Pos + 1] == '\r'))
						{
							Pos += Src[Pos + 1] == '\r' ? 3 : 2;
							++Line;
							Directive += ' ';
							continue;
						}
						if (Src.compare(Pos, 2, "//") == 0)
						{
							while (Pos < Src.size() && Src[Pos] != '\n')
							{
								++Pos;
							}
							break;
						}
						if (Src.compare(Pos, 2, "/*") == 0)
						{
							size_t End = Src.find("*/", Pos + 2);
							End = End == std::string::npos ? Src.size() : End + 2;
							Line += (int)std::count(Src.begin() + Pos, Src.begin() + End, '\n');
							Pos = End;
							Directive += ' ';
							continue;
						}
						Directive += Src[Pos++];
					}
					Conditions.OnDirective(Trim(Directive), Tokens.size());
					continue;
				}

				LineStart = false;

				if (C == '/' && Pos + 1 < Src.size() && Src[Pos + 1] == '/')
				{
					while (Pos < Src.size() && Src[Pos] != '\n')
					{
						++Pos;
					}
					continue;
				}

				if (C == '/' && Pos + 1 < Src.size() && Src[Pos + 1] == '*')
				{
					size_t End = Src.find("*/", Pos + 2);
					End = End == std::string::npos ? Src.size() : End + 2;
					Line += (int)std::count(Src.begin() + Pos, Src.begin() + End, '\n');
					Pos = End;
					continue;
				}

				// Raw string literal: R"delim(...)delim"
				if (C == 'R' && Pos + 1 < Src.size() && Src[Pos + 1] == '"')
				{
					size_t Open = Src.find('(', Pos + 2);
					if (Open != std::string::npos)
					{
						std::string Close = ")" + Src.substr(Pos + 2, Open - Pos - 2) + "\"";
						size_t End = Src.find(Close, Open);
						End = End == std::string::npos ? Src.size() : End + Close.size();
						Push(ETokenKind::String, Src.substr(Pos, End - Pos));
						Line += (int)std::count(Src.begin() + Pos, Src.begin() + End, '\n');
						Pos = End;
						continue;
					}
				}

				if (C == '"' || C == '\'')
				{
					size_t Start = Pos++;
					while (Pos < Src.size() && Src[Pos] != C && Src[Pos] != '\n')
					{
						Pos += Src[Pos] == '\\' ? 2 : 1;
					}
					++Pos;
					Push(ETokenKind::String, Src.substr(Start, Pos - Start));
					continue;
				}

				if (IsIdentStart(C))
				{
					size_t Start = Pos;
					while (Pos < Src.size() && IsIdentChar(Src[Pos]))
					{
						++Pos;
					}
					Push(ETokenKind::Identifier, Src.substr(Start, Pos - Start));
					continue;
				}

				if (C >= '0' && C <= '9')
				{
					size_t Start = Pos;
					while (Pos < Src.size() && (IsIdentChar(Src[Pos]) || Src[Pos] == '.' || Src[Pos] == '\''))
					{
						++Pos;
					}
					Push(ETokenKind::Number, Src.substr(Start, Pos - Start));
					continue;
				}

				if (Src.compare(Pos, 3, "...") == 0)
				{
					Push(ETokenKind::Punct, "...");
					Pos += 3;
					continue;
				}

				if (Src.compare(Pos, 2, "::") == 0 || Src.compare(Pos, 2, "&&") == 0 || Src.compare(Pos, 2, "->") == 0 ||
					Src.compare(Pos, 2, "<=") == 0 || Src.compare(Pos, 2, ">=") == 0 || Src.compare(Pos, 2, "==") == 0 || Src.compare(Pos, 2, "!=") == 0)
				{
					Push(ETokenKind::Punct, Src.substr(Pos, 2));
					Pos += 2;
					continue;
				}

				Push(ETokenKind::Punct, std::string(1, C));
				++Pos;
			}

			return Tokens;
		}

		std::string JoinTokens(const std::vector<Token>& Tokens, size_t Begin, size_t End)
		{
			std::string Result;
			for (size_t Index = Begin; Index < End; ++Index)
			{
				if (Index > Begin && ((IsWordToken(Tokens[Index - 1]) && IsWordToken(Tokens[Index])) || Tokens[Index - 1].Text == ","))
				{
					Result += ' ';
				}
				Result += Tokens[Index].Text;
			}
			return Result;
		}

		std::string Unquote(const std::string& Text)
		{
			if (Text.size() >= 2 && Text.front() == '"' && Text.back() == '"')
			{
				std::string Result;
				for (size_t Index = 1; Index + 1 < Text.size(); ++Index)
				{
					if (Text[Index] == '\\' && Index + 2 < Text.size())
					{
						++Index;
					}
					Result += Text[Index];
				}
				return Result;
			}
			return Text;
		}

		const std::set<std::string> DeclSpecifiers = {
			"virtual", "inline", "constexpr", "consteval", "explicit", "friend", "extern",
			"IC", "ICF", "ICN", "__forceinline", "XR_NODISCARD", "mutable"
		};

		// Type keywords that can end a parameter type, so they are never taken for a parameter name.
		const std::set<std::string> TypeKeywords = {
			"int", "char", "float", "double", "long", "short", "unsigned", "signed", "bool", "void", "const", "volatile", "wchar_t", "auto"
		};

		const std::set<std::string> ClassSpecifiers = { "LuaExport", "IniRead", "Owner", "Name", "Constructible", "Bases", "LuaToString", "Condition", "SoundShader", "Component", "Debug" };
		const std::set<std::string> EnumSpecifiers = { "LuaEnum", "Self", "Class", "Name", "Prefix", "Exclude", "Names", "Scope" };
		const std::set<std::string> FunctionSpecifiers = { "LuaExport", "Name", "Condition", "Self", "Policies" };
		const std::set<std::string> MemberSpecifiers = { "LuaCallable", "LuaProperty", "LuaReadOnly", "LuaReadWrite", "LuaConstructor", "LuaOperator", "LuaEnum", "Name", "Setter", "Policies", "Prefix", "Exclude", "Names", "IniRead", "IniReadExist", "If", "SoundParam", "Min", "Max", "Debug" };

		// Lua-bindable operators and the luabind expression operator for each.
		const std::set<std::string> SupportedOperators = { "+", "-", "*", "/", "==", "<", "<=", ">", ">=" };

		enum class EScopeKind
		{
			Namespace,
			Class,
			Other
		};

		struct Scope
		{
			EScopeKind Kind;
			std::string Name;
			int ClassIndex = -1;
		};

		class SourceParser
		{
		public:
			SourceParser(FileInfo& InFile, std::vector<Token> InTokens, std::vector<std::string> InConditions, std::vector<ParseError>& InErrors)
				: File(InFile), Tokens(std::move(InTokens)), Conditions(std::move(InConditions)), Errors(InErrors)
			{
			}

			void Parse()
			{
				size_t Index = 0;
				while (Index < Tokens.size())
				{
					Index = Step(Index);
				}

				if (PendingClass)
				{
					Error(PendingSpecs.Line, "XREFLECT is not followed by a class definition");
				}
			}

		private:
			FileInfo& File;
			std::vector<Token> Tokens;
			std::vector<std::string> Conditions;
			std::vector<ParseError>& Errors;
			std::vector<Scope> Scopes;
			bool PendingClass = false;
			Specifiers PendingSpecs;

			void Error(int Line, const std::string& Message)
			{
				Errors.push_back({ File.Path, Line, Message });
			}

			const std::string& Text(size_t Index) const
			{
				static const std::string Empty;
				return Index < Tokens.size() ? Tokens[Index].Text : Empty;
			}

			int LineAt(size_t Index) const
			{
				return Index < Tokens.size() ? Tokens[Index].Line : (Tokens.empty() ? 0 : Tokens.back().Line);
			}

			size_t SkipBalanced(size_t Index, const std::string& Open, const std::string& Close) const
			{
				int Depth = 0;
				for (; Index < Tokens.size(); ++Index)
				{
					if (Text(Index) == Open)
					{
						++Depth;
					}
					else if (Text(Index) == Close && --Depth == 0)
					{
						return Index + 1;
					}
				}
				return Index;
			}

			std::string ScopePrefix(bool IncludeClasses) const
			{
				std::string Prefix;
				for (const Scope& Entry : Scopes)
				{
					if (Entry.Kind == EScopeKind::Namespace || (IncludeClasses && Entry.Kind == EScopeKind::Class))
					{
						if (!Entry.Name.empty())
						{
							Prefix += Entry.Name + "::";
						}
					}
				}
				return Prefix;
			}

			Scope* CurrentScope()
			{
				return Scopes.empty() ? nullptr : &Scopes.back();
			}

			size_t ParseSpecifiers(size_t Index, Specifiers& Out)
			{
				Out = {};
				Out.Line = LineAt(Index);
				Out.Condition = Conditions[Tokens[Index].Condition];
				size_t End = SkipBalanced(Index + 1, "(", ")");
				for (size_t Pos = Index + 2; Pos + 1 < End;)
				{
					if (Tokens[Pos].Kind != ETokenKind::Identifier)
					{
						Error(LineAt(Pos), "unexpected '" + Text(Pos) + "' in specifier list");
						return End;
					}

					std::string Key = Text(Pos++);
					std::string Value;
					if (Text(Pos) == "=")
					{
						// A signed number is two tokens
						if ((Text(Pos + 1) == "-" || Text(Pos + 1) == "+") && Pos + 2 < End)
						{
							Value = Text(Pos + 1) + Text(Pos + 2);
							Pos += 3;
						}
						else
						{
							Value = Unquote(Text(Pos + 1));
							Pos += 2;
						}
					}
					Out.Values[Key] = Value;

					if (Text(Pos) == ",")
					{
						++Pos;
					}
				}
				return End;
			}

			bool CheckSpecifiers(const Specifiers& Specs, const std::set<std::string>& Allowed)
			{
				bool Ok = true;
				for (const auto& [Key, Value] : Specs.Values)
				{
					if (!Allowed.contains(Key))
					{
						Error(Specs.Line, "unknown specifier '" + Key + "'");
						Ok = false;
					}
				}
				return Ok;
			}

			// Finds the end of a declaration: the index after ';' or after the body.
			// DeclEnd is the end of the declarator part (before '=', '{' or ';').
			size_t ScanDeclaration(size_t Index, size_t& DeclEnd) const
			{
				int Depth = 0;
				DeclEnd = std::string::npos;
				for (; Index < Tokens.size(); ++Index)
				{
					const std::string& Tok = Text(Index);
					if (Tok == "(" || Tok == "[")
					{
						++Depth;
					}
					else if (Tok == ")" || Tok == "]")
					{
						--Depth;
					}
					else if (Depth == 0)
					{
						if (Tok == "=" && DeclEnd == std::string::npos && Text(Index - 1) != "operator")
						{
							DeclEnd = Index;
						}
						else if (Tok == ";")
						{
							DeclEnd = std::min(DeclEnd, Index);
							return Index + 1;
						}
						else if (Tok == "{")
						{
							bool IsFunctionBody = DeclEnd == std::string::npos;
							DeclEnd = std::min(DeclEnd, Index);
							size_t After = SkipBalanced(Index, "{", "}");
							if (IsFunctionBody && Text(After) != ";")
							{
								return After;
							}
							Index = After - 1;
						}
						else if (Tok == ":" && DeclEnd == std::string::npos && Index > 0 && Text(Index - 1) == ")")
						{
							// Constructor initializer list: the body follows it.
							DeclEnd = Index;
							while (++Index < Tokens.size())
							{
								if (Text(Index) == "(")
								{
									Index = SkipBalanced(Index, "(", ")") - 1;
								}
								else if (Text(Index) == "{")
								{
									// Member brace-init "Value{}" follows a name; the body does not.
									bool IsMemberInit = Tokens[Index - 1].Kind == ETokenKind::Identifier || Text(Index - 1) == ">";
									size_t After = SkipBalanced(Index, "{", "}");
									if (!IsMemberInit)
									{
										return After;
									}
									Index = After - 1;
								}
							}
							return Index;
						}
					}
				}
				DeclEnd = std::min(DeclEnd, Index);
				return Index;
			}

			// Drops attributes, __declspec and declaration specifiers. Returns cleaned tokens.
			std::vector<Token> CleanDeclaration(size_t Begin, size_t End, bool& IsStatic) const
			{
				std::vector<Token> Out;
				IsStatic = false;
				for (size_t Index = Begin; Index < End; ++Index)
				{
					if (Text(Index) == "[" && Text(Index + 1) == "[")
					{
						Index = SkipBalanced(Index, "[", "]") - 1;
						continue;
					}
					if ((Text(Index) == "__declspec" || Text(Index) == "alignas") && Text(Index + 1) == "(")
					{
						Index = SkipBalanced(Index + 1, "(", ")") - 1;
						continue;
					}
					if (Text(Index) == "static")
					{
						IsStatic = true;
						continue;
					}
					if (DeclSpecifiers.contains(Text(Index)))
					{
						continue;
					}
					Out.push_back(Tokens[Index]);
				}
				return Out;
			}

			// Returns the index of the parameter list '(' or npos for a variable declaration.
			// OperatorAt receives the index of the 'operator' keyword, if any.
			static size_t FindFunctionParen(const std::vector<Token>& Decl, size_t& OperatorAt)
			{
				OperatorAt = std::string::npos;
				int AngleDepth = 0;
				for (size_t Index = 0; Index < Decl.size(); ++Index)
				{
					const std::string& Tok = Decl[Index].Text;
					if (Tok == "operator" && AngleDepth == 0)
					{
						OperatorAt = Index;
						// operator() has its symbol in parentheses: skip them.
						size_t Paren = Index + 1;
						if (Paren + 1 < Decl.size() && Decl[Paren].Text == "(" && Decl[Paren + 1].Text == ")")
						{
							Paren += 2;
						}
						for (; Paren < Decl.size() && Decl[Paren].Text != "("; ++Paren)
						{
						}
						return Paren < Decl.size() ? Paren : std::string::npos;
					}
					if (Tok == "<" && Index > 0 && Decl[Index - 1].Kind == ETokenKind::Identifier)
					{
						++AngleDepth;
					}
					else if (Tok == ">" && AngleDepth > 0)
					{
						--AngleDepth;
					}
					else if (Tok == "(" && AngleDepth == 0)
					{
						return Index > 0 && Decl[Index - 1].Kind == ETokenKind::Identifier ? Index : std::string::npos;
					}
				}
				return std::string::npos;
			}

			// Parameter type without its name: "const T& Value" -> "const T&".
			static std::string ParamType(const std::vector<Token>& Decl, size_t Begin, size_t End)
			{
				if (End - Begin >= 2 && Decl[End - 1].Kind == ETokenKind::Identifier && !TypeKeywords.contains(Decl[End - 1].Text) &&
					Decl[End - 2].Text != "::")
				{
					--End;
				}
				return JoinTokens(Decl, Begin, End);
			}

			bool BuildFunction(const std::vector<Token>& Decl, size_t ParenIndex, size_t OperatorAt, int Line, FunctionInfo& Out)
			{
				size_t NameIndex = OperatorAt == std::string::npos ? ParenIndex - 1 : OperatorAt;
				if (NameIndex > 0 && Decl[NameIndex - 1].Text == "::")
				{
					Error(Line, "reflected functions must be declared in their own scope");
					return false;
				}

				if (OperatorAt != std::string::npos)
				{
					Out.CppName = "operator" + JoinTokens(Decl, OperatorAt + 1, ParenIndex);
					Out.OperatorSymbol = JoinTokens(Decl, OperatorAt + 1, ParenIndex);
				}
				else
				{
					Out.CppName = Decl[NameIndex].Text;
				}
				Out.ReturnType = JoinTokens(Decl, 0, NameIndex);
				if (Out.ReturnType == "auto" || Out.ReturnType == "decltype(auto)")
				{
					Error(Line, "reflected functions need an explicit return type");
					return false;
				}

				size_t Close = ParenIndex;
				int Depth = 0;
				for (; Close < Decl.size(); ++Close)
				{
					if (Decl[Close].Text == "(")
					{
						++Depth;
					}
					else if (Decl[Close].Text == ")" && --Depth == 0)
					{
						break;
					}
				}

				// Split parameters at top-level commas and drop default arguments.
				size_t ParamBegin = ParenIndex + 1;
				Depth = 0;
				size_t DefaultAt = std::string::npos;
				for (size_t Index = ParamBegin; Index <= Close && Index < Decl.size(); ++Index)
				{
					const std::string& Tok = Decl[Index].Text;
					bool AtEnd = Index == Close;
					if (!AtEnd && (Tok == "(" || Tok == "[" || Tok == "{" || Tok == "<"))
					{
						++Depth;
					}
					else if (!AtEnd && (Tok == ")" || Tok == "]" || Tok == "}" || Tok == ">"))
					{
						--Depth;
					}
					else if (!AtEnd && Depth == 0 && Tok == "=" && DefaultAt == std::string::npos)
					{
						DefaultAt = Index;
					}

					if (AtEnd || (Depth == 0 && Tok == ","))
					{
						size_t ParamEnd = std::min(Index, DefaultAt);
						std::string Param = JoinTokens(Decl, ParamBegin, ParamEnd);
						if (!Param.empty() && Param != "void")
						{
							if (DefaultAt != std::string::npos && Out.FirstDefault < 0)
							{
								Out.FirstDefault = (int)Out.ParamTypes.size();
							}
							Out.ParamTypes.push_back(ParamType(Decl, ParamBegin, ParamEnd));
						}
						ParamBegin = Index + 1;
						DefaultAt = std::string::npos;
					}
				}

				for (size_t Index = Close + 1; Index < Decl.size(); ++Index)
				{
					const std::string& Tok = Decl[Index].Text;
					if (Tok == "const" || Tok == "volatile" || Tok == "&" || Tok == "&&")
					{
						Out.Qualifiers += (Out.Qualifiers.empty() || Tok[0] == '&' ? "" : " ") + Tok;
					}
					else if (Tok == "noexcept" && Index + 1 < Decl.size() && Decl[Index + 1].Text == "(")
					{
						break;
					}
				}
				if (!Out.Qualifiers.empty() && Out.Qualifiers[0] != '&')
				{
					Out.Qualifiers = " " + Out.Qualifiers;
				}
				return true;
			}

			size_t ParseClassHead(size_t Index)
			{
				// Index points at class/struct/union.
				bool IsStruct = Text(Index) != "class";
				size_t Pos = Index + 1;
				size_t Colon = std::string::npos;
				for (; Pos < Tokens.size(); ++Pos)
				{
					const std::string& Tok = Text(Pos);
					bool InHead = Colon == std::string::npos;
					if (Tok == ";" || (InHead && (Tok == "(" || Tok == "=" || Tok == ")" || Tok == ",")))
					{
						// Forward declaration or elaborated type specifier.
						if (PendingClass)
						{
							Error(PendingSpecs.Line, "XREFLECT is not followed by a class definition");
							PendingClass = false;
						}
						return Index + 1;
					}
					if (Tok == "{")
					{
						break;
					}
					if (Tok == ":" && Colon == std::string::npos)
					{
						Colon = Pos;
					}
				}

				size_t NameEnd = Colon == std::string::npos ? Pos : Colon;
				std::string Name;
				for (size_t NamePos = Index + 1; NamePos < NameEnd; ++NamePos)
				{
					if (Tokens[NamePos].Kind == ETokenKind::Identifier && Text(NamePos) != "final")
					{
						Name = Text(NamePos);
					}
				}

				Scope NewScope { EScopeKind::Class, Name };

				if (PendingClass)
				{
					PendingClass = false;
					if (CheckSpecifiers(PendingSpecs, ClassSpecifiers))
					{
						if (!PendingSpecs.Has("LuaExport") && !PendingSpecs.Has("IniRead") && !PendingSpecs.Has("SoundShader") && !PendingSpecs.Has("Component") &&
							!PendingSpecs.Has("Debug"))
						{
							Error(PendingSpecs.Line, "XREFLECT on a class requires LuaExport, IniRead, SoundShader, Component or Debug");
						}
						if (PendingSpecs.Has("Component") && PendingSpecs.Has("Debug"))
						{
							Error(PendingSpecs.Line, "use either Component or Debug: a component is already drawn in the viewer");
						}

						ClassInfo Class;
						Class.File = File.Path;
						Class.Line = PendingSpecs.Line;
						Class.QualifiedName = ScopePrefix(true) + Name;
						Class.LuaExport = PendingSpecs.Has("LuaExport");
						Class.IniRead = PendingSpecs.Has("IniRead");
						Class.IniOwner = PendingSpecs.Get("Owner");
						if (!Class.IniOwner.empty() && !Class.IniRead)
						{
							Error(PendingSpecs.Line, "Owner applies to XREFLECT(IniRead) classes only");
						}
						Class.LuaName = PendingSpecs.Get("Name", Name);
						Class.Condition = PendingSpecs.Condition;
						Class.RuntimeCondition = PendingSpecs.Get("Condition");
						Class.Constructible = PendingSpecs.Has("Constructible");
						Class.ToString = PendingSpecs.Has("LuaToString");
						Class.SoundShader = PendingSpecs.Has("SoundShader");
						Class.SoundName = PendingSpecs.Get("Name");
						if (Class.SoundShader && Class.SoundName.empty())
						{
							Error(PendingSpecs.Line, "XREFLECT(SoundShader) requires Name");
						}
						Class.Component = PendingSpecs.Has("Component");
						Class.DebugView = Class.Component || PendingSpecs.Has("Debug");
						Class.ExplicitBases = SplitList(PendingSpecs.Get("Bases"), ',');

						if (Colon != std::string::npos)
						{
							size_t BaseBegin = Colon + 1;
							int Depth = 0;
							for (size_t Base = BaseBegin; Base <= Pos; ++Base)
							{
								const std::string& Tok = Text(Base);
								if (Base < Pos && (Tok == "<" || Tok == "("))
								{
									++Depth;
								}
								else if (Base < Pos && (Tok == ">" || Tok == ")"))
								{
									--Depth;
								}
								else if (Base == Pos || (Depth == 0 && Tok == ","))
								{
									bool IsPublic = IsStruct;
									size_t TypeBegin = BaseBegin;
									for (; TypeBegin < Base; ++TypeBegin)
									{
										const std::string& Word = Text(TypeBegin);
										if (Word == "public")
										{
											IsPublic = true;
										}
										else if (Word == "private" || Word == "protected")
										{
											IsPublic = false;
										}
										else if (Word != "virtual")
										{
											break;
										}
									}
									if (IsPublic && TypeBegin < Base)
									{
										Class.PublicBases.push_back(JoinTokens(Tokens, TypeBegin, Base));
									}
									BaseBegin = Base + 1;
								}
							}
						}

						Class.DeclaredBases = Class.PublicBases;
						NewScope.ClassIndex = (int)File.Classes.size();
						File.Classes.push_back(std::move(Class));
					}
				}

				Scopes.push_back(NewScope);
				return Pos + 1;
			}

			size_t ParseMember(size_t Index, const Specifiers& Specs)
			{
				size_t DeclEnd = 0;
				size_t Next = ScanDeclaration(Index, DeclEnd);
				int Line = LineAt(Index);

				Scope* Owner = CurrentScope();
				if (!Owner || Owner->Kind != EScopeKind::Class || Owner->ClassIndex < 0)
				{
					Error(Specs.Line, "XPROPERTY must be inside a class marked with XREFLECT");
					return Next;
				}
				if (!CheckSpecifiers(Specs, MemberSpecifiers))
				{
					return Next;
				}

				ClassInfo& Class = File.Classes[Owner->ClassIndex];

				if (Specs.Has("SoundParam") || Specs.Has("Min") || Specs.Has("Max"))
				{
					return ParseSoundParam(Index, Next, DeclEnd, Specs, Class);
				}

				if (Specs.Has("Debug"))
				{
					return ParseDebugField(Index, Next, DeclEnd, Specs, Class);
				}

				if (Specs.Has("IniRead") && Specs.Has("IniReadExist"))
				{
					Error(Specs.Line, "use either IniRead or IniReadExist");
					return Next;
				}
				bool IsIniField = Specs.Has("IniRead") || Specs.Has("IniReadExist");
				if (IsIniField && !Class.IniRead)
				{
					Error(Specs.Line, "XPROPERTY(IniRead / IniReadExist) requires XREFLECT(IniRead) on the class");
					return Next;
				}
				if (!IsIniField && (Specs.Has("If") || (Specs.Has("Prefix") && !Specs.Has("LuaEnum"))))
				{
					Error(Specs.Line, "If and Prefix on a field apply to IniRead / IniReadExist only");
					return Next;
				}

				bool IsLuaMember = !IsIniField || Specs.Has("LuaReadOnly") || Specs.Has("LuaReadWrite");
				if (IsLuaMember && !Class.LuaExport)
				{
					Error(Specs.Line, "Lua members require XREFLECT(LuaExport) on the class");
					return Next;
				}

				if (Text(Index) == "enum")
				{
					if (!Specs.Has("LuaEnum"))
					{
						Error(Specs.Line, "XPROPERTY on an enum requires LuaEnum");
						return Next;
					}
					MemberInfo Member;
					if (ReadEnum(Index, Next, Specs, Class.QualifiedName + "::", Member))
					{
						Class.Members.push_back(std::move(Member));
					}
					return Next;
				}
				if (Specs.Has("LuaEnum"))
				{
					Error(Specs.Line, "LuaEnum applies to enums only");
					return Next;
				}

				bool IsStatic = false;
				std::vector<Token> Decl = CleanDeclaration(Index, DeclEnd, IsStatic);
				size_t OperatorAt = std::string::npos;
				size_t Paren = FindFunctionParen(Decl, OperatorAt);

				MemberInfo Member;
				Member.Condition = Specs.Condition;

				if (Paren != std::string::npos && IsIniField)
				{
					Error(Specs.Line, "IniRead / IniReadExist apply to fields only");
					return Next;
				}

				if (Paren != std::string::npos)
				{
					if (IsStatic)
					{
						Error(Specs.Line, "static methods are exported as free functions with XREFLECT");
						return Next;
					}

					bool IsConstructor = OperatorAt == std::string::npos && Paren == 1 && Decl[0].Text == Owner->Name;
					if (IsConstructor != Specs.Has("LuaConstructor"))
					{
						Error(Specs.Line, IsConstructor ? "XPROPERTY on a constructor requires LuaConstructor" : "LuaConstructor applies to constructors only");
						return Next;
					}
					if ((OperatorAt != std::string::npos) != Specs.Has("LuaOperator"))
					{
						Error(Specs.Line, OperatorAt != std::string::npos ? "XPROPERTY on an operator requires LuaOperator" : "LuaOperator applies to operators only");
						return Next;
					}
					if (!IsConstructor && OperatorAt == std::string::npos && !Specs.Has("LuaCallable") && !Specs.Has("LuaProperty"))
					{
						Error(Specs.Line, "XPROPERTY on a method requires LuaCallable or LuaProperty");
						return Next;
					}
					if (Specs.Has("LuaProperty") && Specs.Has("LuaCallable"))
					{
						Error(Specs.Line, "use either LuaCallable or LuaProperty");
						return Next;
					}

					if (IsConstructor)
					{
						// Constructor: the "return type" is empty and the name is the class name.
						std::vector<Token> AsFunction = Decl;
						if (!BuildFunction(AsFunction, Paren, std::string::npos, Line, Member.Function))
						{
							return Next;
						}
						Member.Kind = EMemberKind::Constructor;
						Class.Members.push_back(std::move(Member));
						return Next;
					}

					if (!BuildFunction(Decl, Paren, OperatorAt, Line, Member.Function))
					{
						return Next;
					}

					if (Specs.Has("LuaProperty"))
					{
						if (OperatorAt != std::string::npos)
						{
							Error(Specs.Line, "LuaProperty applies to methods only");
							return Next;
						}
						Member.Kind = EMemberKind::Property;
						Member.LuaName = Specs.Get("Name", Member.Function.CppName);
						Member.Setter = Specs.Get("Setter");
						Member.Policies = Specs.Get("Policies");
						Class.Members.push_back(std::move(Member));
						return Next;
					}

					if (OperatorAt != std::string::npos)
					{
						if (!SupportedOperators.contains(Member.Function.OperatorSymbol) || Member.Function.ParamTypes.size() != 1)
						{
							Error(Specs.Line, "only binary member operators + - * / == < <= > >= can be reflected");
							return Next;
						}
						Member.Kind = EMemberKind::Operator;
						Class.Members.push_back(std::move(Member));
						return Next;
					}

					Member.Kind = EMemberKind::Method;
					Member.LuaName = Specs.Get("Name", Member.Function.CppName);
					Member.Policies = Specs.Get("Policies");
					Class.Members.push_back(std::move(Member));
					return Next;
				}

				bool ReadOnly = Specs.Has("LuaReadOnly");
				if (!IsIniField && !ReadOnly && !Specs.Has("LuaReadWrite"))
				{
					Error(Specs.Line, "XPROPERTY on a field requires LuaReadOnly, LuaReadWrite or IniRead");
					return Next;
				}
				if (IsStatic)
				{
					Error(Specs.Line, "static fields can not be reflected");
					return Next;
				}
				if (Decl.empty() || Decl.back().Text == "]")
				{
					Error(Specs.Line, "array fields can not be reflected");
					return Next;
				}
				if (Decl.back().Kind != ETokenKind::Identifier || (Decl.size() > 1 && Decl[Decl.size() - 2].Text == ","))
				{
					Error(Specs.Line, "declare one reflected field per declaration");
					return Next;
				}

				Member.Kind = EMemberKind::Field;
				Member.Function.CppName = Decl.back().Text;
				Member.LuaName = Specs.Get("Name", Member.Function.CppName);
				Member.ReadOnly = ReadOnly;
				Member.LuaExport = IsLuaMember;
				Member.IniRead = IsIniField;
				Member.IniRequired = Specs.Has("IniRead");
				Member.IniNested = Specs.Has("Prefix");
				Member.IniKey = Member.IniNested ? Specs.Get("Prefix") : Member.LuaName;
				if (Member.IniNested && !Member.IniRequired)
				{
					Error(Specs.Line, "nested fields with Prefix use IniRead; the nested struct decides per field");
					return Next;
				}
				Member.IniIf = Specs.Get("If");
				for (size_t Part = 0; Part + 1 < Decl.size(); ++Part)
				{
					const bool Word = IsWordToken(Decl[Part]);
					if (Word && !Member.IniType.empty() && IsWordToken(Decl[Part - 1]))
					{
						Member.IniType += " ";
					}
					Member.IniType += Decl[Part].Text;
				}
				if (Specs.Has("If"))
				{
					auto Condition = std::find_if(Class.Members.begin(), Class.Members.end(), [&](const MemberInfo& Other)
					{
						return Other.Kind == EMemberKind::Field && Other.IniRead && !Other.IniNested && Other.Function.CppName == Member.IniIf;
					});
					if (Condition == Class.Members.end())
					{
						Error(Specs.Line, "If must name an IniRead field declared earlier in the class");
						return Next;
					}
				}
				Class.Members.push_back(std::move(Member));
				return Next;
			}

			// XPROPERTY(Debug, Name="Label") Type Field;
			size_t ParseDebugField(size_t Index, size_t Next, size_t DeclEnd, const Specifiers& Specs, ClassInfo& Class)
			{
				if (!Class.DebugView)
				{
					Error(Specs.Line, "XPROPERTY(Debug) requires XREFLECT(Component) or XREFLECT(Debug) on the class");
					return Next;
				}
				for (const auto& [Key, Value] : Specs.Values)
				{
					if (Key != "Debug" && Key != "Name")
					{
						Error(Specs.Line, "specifier '" + Key + "' can not be combined with Debug");
						return Next;
					}
				}

				bool IsStatic = false;
				std::vector<Token> Decl = CleanDeclaration(Index, DeclEnd, IsStatic);
				size_t OperatorAt = std::string::npos;
				if (IsStatic || FindFunctionParen(Decl, OperatorAt) != std::string::npos || Decl.size() < 2)
				{
					Error(Specs.Line, "XPROPERTY(Debug) applies to one non-static field");
					return Next;
				}
				if (Decl.back().Text == "]")
				{
					Error(Specs.Line, "array fields can not be reflected");
					return Next;
				}
				if (Decl.back().Kind != ETokenKind::Identifier || Decl[Decl.size() - 2].Text == ",")
				{
					Error(Specs.Line, "declare one reflected field per declaration");
					return Next;
				}

				MemberInfo Member;
				Member.Kind = EMemberKind::Field;
				Member.Condition = Specs.Condition;
				Member.Function.CppName = Decl.back().Text;
				Member.LuaName = Member.Function.CppName;
				Member.LuaExport = false;
				Member.Debug = true;
				Member.DebugLabel = Specs.Get("Name", Member.Function.CppName);
				for (size_t Part = 0; Part + 1 < Decl.size(); ++Part)
				{
					if (Part > 0 && IsWordToken(Decl[Part]) && IsWordToken(Decl[Part - 1]))
					{
						Member.IniType += " ";
					}
					Member.IniType += Decl[Part].Text;
				}
				Class.Members.push_back(std::move(Member));
				return Next;
			}

			// XPROPERTY(SoundParam, Name="script_name", Min=..., Max=...) float Field = Default;
			size_t ParseSoundParam(size_t Index, size_t Next, size_t DeclEnd, const Specifiers& Specs, ClassInfo& Class)
			{
				if (!Specs.Has("SoundParam") || !Class.SoundShader)
				{
					Error(Specs.Line, "Min and Max apply to XPROPERTY(SoundParam) in an XREFLECT(SoundShader) class");
					return Next;
				}
				for (const auto& [Key, Value] : Specs.Values)
				{
					if (Key != "SoundParam" && Key != "Name" && Key != "Min" && Key != "Max")
					{
						Error(Specs.Line, "specifier '" + Key + "' can not be combined with SoundParam");
						return Next;
					}
				}
				if (Specs.Get("Min").empty() || Specs.Get("Max").empty())
				{
					Error(Specs.Line, "XPROPERTY(SoundParam) requires Min and Max");
					return Next;
				}

				bool IsStatic = false;
				std::vector<Token> Decl = CleanDeclaration(Index, DeclEnd, IsStatic);
				size_t OperatorAt = std::string::npos;
				if (IsStatic || FindFunctionParen(Decl, OperatorAt) != std::string::npos || Decl.size() < 2 || Decl.back().Kind != ETokenKind::Identifier)
				{
					Error(Specs.Line, "XPROPERTY(SoundParam) applies to one non-static float field");
					return Next;
				}
				if (Decl[Decl.size() - 2].Text != "float")
				{
					Error(Specs.Line, "sound shader parameters must be float");
					return Next;
				}

				MemberInfo Member;
				Member.Kind = EMemberKind::Field;
				Member.Condition = Specs.Condition;
				Member.Function.CppName = Decl.back().Text;
				Member.LuaName = Specs.Get("Name", Member.Function.CppName);
				Member.LuaExport = false;
				Member.SoundParam = true;
				Member.SoundMin = Specs.Get("Min");
				Member.SoundMax = Specs.Get("Max");
				Class.Members.push_back(std::move(Member));
				return Next;
			}

			// enum [class] Name [: type] { A [= expr], ... };
			// Scope is the qualified prefix of the enum ("CFoo::" or "Ns::").
			bool ReadEnum(size_t Index, size_t Next, const Specifiers& Specs, const std::string& Scope, MemberInfo& Out)
			{
				size_t Pos = Index + 1;
				bool IsScoped = Text(Pos) == "class" || Text(Pos) == "struct";
				if (IsScoped)
				{
					++Pos;
				}
				if (Tokens[Pos].Kind != ETokenKind::Identifier)
				{
					Error(Specs.Line, "reflected enums need a name");
					return false;
				}

				Out.Kind = EMemberKind::Enum;
				Out.Condition = Specs.Condition;
				Out.LuaName = Specs.Get("Name", Text(Pos));
				Out.EnumScope = Scope + (IsScoped ? Text(Pos) + "::" : std::string());
				Out.EnumType = Scope + Text(Pos);

				std::string Prefix = Specs.Get("Prefix");
				std::vector<std::string> Exclude = SplitList(Specs.Get("Exclude"), ',');
				std::map<std::string, std::string> Names;
				for (const std::string& Pair : SplitList(Specs.Get("Names"), ','))
				{
					size_t Equals = Pair.find('=');
					if (Equals == std::string::npos)
					{
						Error(Specs.Line, "Names entries look like LuaName=CppName");
						continue;
					}
					std::string LuaName = Trim(Pair.substr(0, Equals));
					std::string CppName = Trim(Pair.substr(Equals + 1));
					if (LuaName.empty() || CppName.empty())
					{
						Error(Specs.Line, "Names entries look like LuaName=CppName");
						continue;
					}
					Names[CppName] = LuaName;
				}
				if (!Names.empty() && !Prefix.empty())
				{
					Error(Specs.Line, "use either Prefix or Names");
				}
				std::set<std::string> Named;
				bool ByName = !Names.empty();

				while (Pos < Next && Text(Pos) != "{")
				{
					++Pos;
				}

				bool ExpectName = true;
				int Depth = 0;
				for (++Pos; Pos < Next && !(Depth == 0 && Text(Pos) == "}"); ++Pos)
				{
					const std::string& Tok = Text(Pos);
					if (Tok == "(" || Tok == "{" || Tok == "[")
					{
						++Depth;
					}
					else if (Tok == ")" || Tok == "}" || Tok == "]")
					{
						--Depth;
					}
					else if (Depth == 0 && Tok == ",")
					{
						ExpectName = true;
					}
					else if (ExpectName && Tokens[Pos].Kind == ETokenKind::Identifier)
					{
						ExpectName = false;
						if (std::find(Exclude.begin(), Exclude.end(), Tok) != Exclude.end())
						{
							continue;
						}
						if (ByName)
						{
							auto It = Names.find(Tok);
							if (It == Names.end())
							{
								continue;
							}
							Named.insert(Tok);
							Out.Enumerators.push_back({ It->second, Tok });
							continue;
						}
						if (!Prefix.empty() && !Tok.starts_with(Prefix))
						{
							Error(LineAt(Pos), "enumerator '" + Tok + "' does not start with Prefix '" + Prefix + "'");
							continue;
						}
						Out.Enumerators.push_back({ Tok.substr(Prefix.size()), Tok });
					}
				}
				for (const auto& [CppName, LuaName] : Names)
				{
					if (!Named.contains(CppName))
					{
						Error(Specs.Line, "enumerator '" + CppName + "' from Names is not in the enum");
					}
				}
				return true;
			}

			size_t ParseFreeEnum(size_t Index, const Specifiers& Specs)
			{
				size_t DeclEnd = 0;
				size_t Next = ScanDeclaration(Index, DeclEnd);

				Scope* Owner = CurrentScope();
				if (Owner && Owner->Kind != EScopeKind::Namespace)
				{
					Error(Specs.Line, "use XPROPERTY(LuaEnum) for enums inside a class");
					return Next;
				}
				if (!CheckSpecifiers(Specs, EnumSpecifiers))
				{
					return Next;
				}
				const std::string Self = Specs.Get("Self");
				const std::string LuaClass = Specs.Get("Class");
				if (!Specs.Has("LuaEnum") || (Self.empty() && LuaClass.empty()))
				{
					Error(Specs.Line, "XREFLECT on an enum requires LuaEnum and Self or Class");
					return Next;
				}
				if (!Self.empty() && !LuaClass.empty())
				{
					Error(Specs.Line, "use either Self or Class on an enum");
					return Next;
				}

				FreeEnumInfo Info;
				Info.File = File.Path;
				Info.Line = Specs.Line;
				Info.SelfClass = Self;
				Info.LuaClass = LuaClass;
				std::string Scope = Specs.Get("Scope");
				if (!Scope.empty() && !Scope.ends_with("::"))
				{
					Scope += "::";
				}
				if (ReadEnum(Index, Next, Specs, Scope.empty() ? ScopePrefix(false) : Scope, Info.Member))
				{
					File.Enums.push_back(std::move(Info));
				}
				return Next;
			}

			size_t ParseFreeFunction(size_t Index, const Specifiers& Specs)
			{
				size_t DeclEnd = 0;
				size_t Next = ScanDeclaration(Index, DeclEnd);
				int Line = LineAt(Index);

				Scope* Owner = CurrentScope();
				if (Owner && Owner->Kind != EScopeKind::Namespace)
				{
					Error(Specs.Line, "XREFLECT functions must be declared at namespace scope");
					return Next;
				}
				if (!CheckSpecifiers(Specs, FunctionSpecifiers))
				{
					return Next;
				}
				if (!Specs.Has("LuaExport"))
				{
					Error(Specs.Line, "XREFLECT on a function requires LuaExport");
					return Next;
				}

				bool IsStatic = false;
				std::vector<Token> Decl = CleanDeclaration(Index, DeclEnd, IsStatic);
				size_t OperatorAt = std::string::npos;
				size_t Paren = FindFunctionParen(Decl, OperatorAt);
				if (Paren == std::string::npos || OperatorAt != std::string::npos)
				{
					Error(Specs.Line, "XREFLECT must be followed by a class or a function");
					return Next;
				}
				if (IsStatic && !File.IsSource)
				{
					Error(Specs.Line, "static functions in headers can not be reflected");
					return Next;
				}

				FreeFunctionInfo Info;
				Info.File = File.Path;
				Info.Line = Specs.Line;
				Info.Condition = Specs.Condition;
				Info.RuntimeCondition = Specs.Get("Condition");
				Info.SelfClass = Specs.Get("Self");
				Info.Policies = Specs.Get("Policies");
				if (!Info.SelfClass.empty() && !Info.RuntimeCondition.empty())
				{
					Error(Specs.Line, "Condition can not be used with Self");
					return Next;
				}
				if (BuildFunction(Decl, Paren, OperatorAt, Line, Info.Function))
				{
					Info.QualifiedName = ScopePrefix(false) + Info.Function.CppName;
					Info.LuaName = Specs.Get("Name", Info.Function.CppName);
					File.Functions.push_back(std::move(Info));
				}
				return Next;
			}

			size_t Step(size_t Index)
			{
				const std::string& Tok = Text(Index);

				if (Tok == "XREFLECT" && Text(Index + 1) == "(")
				{
					Specifiers Specs;
					size_t Next = ParseSpecifiers(Index, Specs);
					if (Text(Next) == "class" || Text(Next) == "struct")
					{
						PendingClass = true;
						PendingSpecs = Specs;
						return ParseClassHead(Next);
					}
					if (Text(Next) == "enum")
					{
						return ParseFreeEnum(Next, Specs);
					}
					return ParseFreeFunction(Next, Specs);
				}

				if (Tok == "XPROPERTY" && Text(Index + 1) == "(")
				{
					Specifiers Specs;
					size_t Next = ParseSpecifiers(Index, Specs);
					return ParseMember(Next, Specs);
				}

				if (Tok == "XGENERATED_BODY" && Text(Index + 1) == "(")
				{
					return SkipBalanced(Index + 1, "(", ")");
				}

				if (Tok == "template" && Text(Index + 1) == "<")
				{
					return SkipBalanced(Index + 1, "<", ">");
				}

				if (Tok == "namespace")
				{
					std::string Name;
					size_t Pos = Index + 1;
					for (; Pos < Tokens.size() && Text(Pos) != "{" && Text(Pos) != "=" && Text(Pos) != ";"; ++Pos)
					{
						Name += Text(Pos);
					}
					if (Text(Pos) == "{")
					{
						Scopes.push_back({ EScopeKind::Namespace, Name });
					}
					return Pos + 1;
				}

				if (Tok == "enum")
				{
					size_t Pos = Index + 1;
					while (Pos < Tokens.size() && Text(Pos) != "{" && Text(Pos) != ";")
					{
						++Pos;
					}
					return Text(Pos) == "{" ? SkipBalanced(Pos, "{", "}") : Pos + 1;
				}

				if (Tok == "class" || Tok == "struct" || Tok == "union")
				{
					const std::string& Prev = Index > 0 ? Text(Index - 1) : std::string();
					if (Index == 0 || Prev == ";" || Prev == "{" || Prev == "}" || Prev == ":" || Prev == ">" || Prev == ")")
					{
						return ParseClassHead(Index);
					}
					return Index + 1;
				}

				if (Tok == "{")
				{
					Scopes.push_back({ EScopeKind::Other, {} });
					return Index + 1;
				}

				if (Tok == "}")
				{
					if (!Scopes.empty())
					{
						Scopes.pop_back();
					}
					return Index + 1;
				}

				return Index + 1;
			}
		};

		void SortClasses(std::vector<ClassInfo*>& Classes, std::vector<ParseError>& Errors)
		{
			std::map<std::string, ClassInfo*> ByName;
			for (ClassInfo* Class : Classes)
			{
				ByName[Class->QualifiedName] = Class;
			}

			auto Resolve = [&](const ClassInfo* Owner, const std::string& Base) -> ClassInfo*
			{
				// Try the base relative to the owner's enclosing scopes, then as written.
				std::string Scope = Owner->QualifiedName;
				while (true)
				{
					size_t Cut = Scope.rfind("::");
					Scope = Cut == std::string::npos ? std::string() : Scope.substr(0, Cut);
					std::string Candidate = Scope.empty() ? Base : Scope + "::" + Base;
					if (auto It = ByName.find(Candidate); It != ByName.end())
					{
						return It->second;
					}
					if (Scope.empty())
					{
						break;
					}
				}
				std::string Trimmed = Base.starts_with("::") ? Base.substr(2) : Base;
				auto It = ByName.find(Trimmed);
				return It == ByName.end() ? nullptr : It->second;
			};

			std::vector<ClassInfo*> Sorted;
			std::set<ClassInfo*> Done;
			std::set<ClassInfo*> Visiting;

			auto Visit = [&](auto&& Self, ClassInfo* Class) -> void
			{
				if (Done.contains(Class))
				{
					return;
				}
				if (Visiting.contains(Class))
				{
					Errors.push_back({ Class->File, Class->Line, "inheritance cycle through '" + Class->QualifiedName + "'" });
					return;
				}
				Visiting.insert(Class);
				for (const std::string& Base : Class->PublicBases)
				{
					if (ClassInfo* BaseClass = Resolve(Class, Base))
					{
						Self(Self, BaseClass);
					}
				}
				Visiting.erase(Class);
				Done.insert(Class);
				Sorted.push_back(Class);
			};

			for (ClassInfo* Class : Classes)
			{
				Visit(Visit, Class);
			}

			// Keep only reflected bases plus explicit ones in the generated base list.
			for (ClassInfo* Class : Sorted)
			{
				std::vector<std::string> Bases;
				for (const std::string& Base : Class->PublicBases)
				{
					if (const ClassInfo* BaseClass = Resolve(Class, Base); BaseClass && BaseClass->LuaExport)
					{
						Bases.push_back(BaseClass->QualifiedName);
					}
				}
				for (const std::string& Base : Class->ExplicitBases)
				{
					if (std::find(Bases.begin(), Bases.end(), Base) == Bases.end())
					{
						Bases.push_back(Base);
					}
				}
				Class->PublicBases = std::move(Bases);
			}

			// luabind rejects a base that is already reachable through another base.
			// The sorted order is base-first, so the ancestor sets are complete here.
			std::map<std::string, std::set<std::string>> Ancestors;
			for (const ClassInfo* Class : Sorted)
			{
				std::set<std::string> Set;
				for (const std::string& Base : Class->PublicBases)
				{
					Set.insert(Base);
					if (auto It = Ancestors.find(Base); It != Ancestors.end())
					{
						Set.insert(It->second.begin(), It->second.end());
					}
				}
				Ancestors[Class->QualifiedName] = std::move(Set);
			}
			for (ClassInfo* Class : Sorted)
			{
				std::vector<std::string> Bases;
				for (const std::string& Base : Class->PublicBases)
				{
					bool Redundant = false;
					for (const std::string& Other : Class->PublicBases)
					{
						if (Other == Base)
						{
							continue;
						}
						auto It = Ancestors.find(Other);
						if (It != Ancestors.end() && It->second.contains(Base))
						{
							Redundant = true;
							break;
						}
					}
					if (!Redundant)
					{
						Bases.push_back(Base);
					}
				}
				Class->PublicBases = std::move(Bases);
			}

			Classes = std::move(Sorted);
		}
	}

	void ParseFile(FileInfo& File, const std::string& Source, std::vector<ParseError>& Errors)
	{
		ConditionTracker Conditions;
		std::vector<Token> Tokens = Tokenize(Source, Conditions);
		SourceParser Parser(File, std::move(Tokens), Conditions.Table, Errors);
		Parser.Parse();
	}

	std::vector<ClassInfo*> ResolveModel(std::vector<FileInfo>& Files, std::vector<ParseError>& Errors)
	{
		std::vector<ClassInfo*> Classes;
		for (FileInfo& File : Files)
		{
			for (ClassInfo& Class : File.Classes)
			{
				Classes.push_back(&Class);
			}
		}

		auto FindClass = [&](const std::string& Name) -> ClassInfo*
		{
			std::string Trimmed = Name.starts_with("::") ? Name.substr(2) : Name;
			auto It = std::find_if(Classes.begin(), Classes.end(), [&](const ClassInfo* Class) { return Class->QualifiedName == Trimmed; });
			return It == Classes.end() ? nullptr : *It;
		};

		// Enums with Self become enums of that class. The class registration must see the declaration.
		// Enums with Class stay standalone and are registered as their own Lua class.
		for (FileInfo& File : Files)
		{
			std::erase_if(File.Enums, [&](FreeEnumInfo& Enum)
			{
				if (Enum.SelfClass.empty())
				{
					return false;
				}

				ClassInfo* Class = FindClass(Enum.SelfClass);
				if (!Class)
				{
					Errors.push_back({ Enum.File, Enum.Line, "Self class '" + Enum.SelfClass + "' is not reflected" });
					return true;
				}
				if (File.IsSource && Class->File != File.Path)
				{
					Errors.push_back({ Enum.File, Enum.Line, "declare a Self enum in a header or in the file of its class" });
					return true;
				}

				Class->Members.push_back(std::move(Enum.Member));
				return true;
			});
		}

		// Standalone enum exports need a unique Lua class name.
		{
			std::map<std::string, std::string> Seen;
			for (const FileInfo& File : Files)
			{
				for (const FreeEnumInfo& Enum : File.Enums)
				{
					if (auto [It, Inserted] = Seen.emplace(Enum.LuaClass, Enum.File); !Inserted)
					{
						Errors.push_back({ Enum.File, Enum.Line, "standalone enum class '" + Enum.LuaClass + "' clashes with " + It->second });
					}
				}
			}
		}

		// Free functions with Self become methods of that class.
		for (FileInfo& File : Files)
		{
			std::erase_if(File.Functions, [&](const FreeFunctionInfo& Function)
			{
				if (Function.SelfClass.empty())
				{
					return false;
				}

				std::string SelfName = Function.SelfClass.starts_with("::") ? Function.SelfClass.substr(2) : Function.SelfClass;
				auto It = std::find_if(Classes.begin(), Classes.end(), [&](const ClassInfo* Class) { return Class->QualifiedName == SelfName; });
				if (It == Classes.end())
				{
					Errors.push_back({ Function.File, Function.Line, "Self class '" + SelfName + "' is not reflected" });
					return true;
				}

				// The class registration must see the function declaration.
				ClassInfo& Class = **It;
				if (File.IsSource && Class.File != File.Path)
				{
					Errors.push_back({ Function.File, Function.Line, "declare a Self function in a header or in the file of its class" });
					return true;
				}

				MemberInfo Member;
				Member.Kind = EMemberKind::Extension;
				Member.LuaName = Function.LuaName;
				Member.Function = Function.Function;
				Member.QualifiedName = Function.QualifiedName;
				Member.Policies = Function.Policies;
				Member.Condition = Function.Condition;
				Class.Members.push_back(std::move(Member));
				return true;
			});
		}

		SortClasses(Classes, Errors);
		return Classes;
	}
}
