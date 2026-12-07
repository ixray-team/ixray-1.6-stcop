/**************************************************************************************
* Copyright (C) 2026 IXRay-Team
* IX-Ray Renderer
***************************************************************************************
* Source code is licensed under the following terms:
*
* "Team" means the maintainers of the official IX-Ray repository.
*
* 1. IX-Ray Team License
*    The Team may copy, modify, merge, publish and distribute this Software
*    and its documentation, in source and binary form, without restriction.
*
* 2. Public Access License
*    Non-exclusive rights granted to everyone else.
*
*    Permitted rights:
*      a. Read and clone the source code.
*      b. Fork the repository and modify the source code for the sole purpose
*         of proposing the change to the official repository. By proposing it,
*         the author grants the Team a worldwide, perpetual, irrevocable,
*         royalty-free right to use, modify, relicense and distribute it.
*      c. Redistribute binaries built and published by the Team, unmodified
*         and together with this notice.
*
* Usage of this Software beyond the rights granted above is strictly prohibited,
* including distribution of the source code or of any modified version of it and
* distribution of binaries not built by the Team.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND. THE COPYRIGHT
* HOLDERS ARE NOT LIABLE FOR ANY CLAIM OR DAMAGE ARISING FROM IT.
*
* The above copyright notice and this license text must be included in all
* copies or substantial portions of the Software.
**************************************************************************************/
#include "stdafx.h"
#include "dx11XMLBlendCompiler.h"
#include "dxRenderDeviceRender.h"
#include "blenders/Blender_Recorder.h"
#include "xrRender_console.h"

namespace
{
	struct NamedValue
	{
		std::string_view Name;
		u32 Value;
	};

	constexpr NamedValue Blends[] =
	{
		{ "zero", D3DBLEND_ZERO }, { "one", D3DBLEND_ONE }, { "srccolor", D3DBLEND_SRCCOLOR }, { "invsrccolor", D3DBLEND_INVSRCCOLOR },
		{ "srcalpha", D3DBLEND_SRCALPHA }, { "invsrcalpha", D3DBLEND_INVSRCALPHA }, { "destalpha", D3DBLEND_DESTALPHA }, { "invdestalpha", D3DBLEND_INVDESTALPHA },
		{ "destcolor", D3DBLEND_DESTCOLOR }, { "invdestcolor", D3DBLEND_INVDESTCOLOR }, { "srcalphasat", D3DBLEND_SRCALPHASAT },
	};

	constexpr NamedValue Compares[] =
	{
		{ "never", D3DCMP_NEVER }, { "less", D3DCMP_LESS }, { "equal", D3DCMP_EQUAL }, { "lessequal", D3DCMP_LESSEQUAL },
		{ "greater", D3DCMP_GREATER }, { "notequal", D3DCMP_NOTEQUAL }, { "greaterequal", D3DCMP_GREATEREQUAL }, { "always", D3DCMP_ALWAYS },
	};

	constexpr NamedValue StencilOps[] =
	{
		{ "keep", D3DSTENCILOP_KEEP }, { "zero", D3DSTENCILOP_ZERO }, { "replace", D3DSTENCILOP_REPLACE }, { "incrsat", D3DSTENCILOP_INCRSAT },
		{ "decrsat", D3DSTENCILOP_DECRSAT }, { "invert", D3DSTENCILOP_INVERT }, { "incr", D3DSTENCILOP_INCR }, { "decr", D3DSTENCILOP_DECR },
	};

	constexpr NamedValue CullModes[] = { { "none", D3DCULL_NONE }, { "cw", D3DCULL_CW }, { "ccw", D3DCULL_CCW } };

	template<size_t Count>
	u32 Lookup(const NamedValue (&Table)[Count], std::string_view Name, const char* File)
	{
		for (const NamedValue& Item : Table)
		{
			if (Item.Name == Name)
			{
				return Item.Value;
			}
		}
		R_ASSERT4(false, "Unknown shader state value", xr_string(Name.data(), u32(Name.size())).c_str(), File);
		return 0;
	}

	bool ShaderOption(const char* Name)
	{
#if !defined(_EDITOR)
		if (!xr_strcmp(Name, "USE_SIMPLIFIED_LIGHTING"))
		{
			return true;
		}

		if (!xr_strcmp(Name, "USE_SURFACE_CLASSIC"))
		{
			return ForwardShadingQuality() == 0;
		}

		if (!xr_strcmp(Name, "ALLOW_WBOIT_TRANSPARENCY"))
		{
			return false;
		}

		if (!xr_strcmp(Name, "USE_SURFACE_WBOIT"))
		{
			return ForwardWboit();
		}
#endif
		return EngineExternal().ShadersOptions.contains(xr_string(Name));
	}

	xr_string ResolveTexture(const char* Source, const char* const (&Sources)[3])
	{
		static constexpr std::string_view Prefixes[] = { "@base", "@second", "@detail" };
		for (u32 Index = 0; Index < std::size(Prefixes); ++Index)
		{
			if (std::string_view(Source).starts_with(Prefixes[Index]))
			{
				if (std::string_view(Sources[Index]) == "$null")
				{
					return Sources[Index];
				}
				return xr_string(Sources[Index]) + (Source + Prefixes[Index].size());
			}
		}
		return Source;
	}

	// tinyxml2 decodes names and attributes in place on first read; decode them once so shared blends stay read-only while compiling.
	void DecodeStrings(const tinyxml2::XMLElement* Node)
	{
		for (; Node; Node = Node->NextSiblingElement())
		{
			Node->Value();
			for (const tinyxml2::XMLAttribute* Attribute = Node->FirstAttribute(); Attribute; Attribute = Attribute->Next())
			{
				Attribute->Name();
				Attribute->Value();
			}
			DecodeStrings(Node->FirstChildElement());
		}
	}
}

CXMLBlend::CXMLBlend(const char* FileName)
{
	xr_strcpy(File, FileName);
	string_path Path;
	RImplementation.ShaderPath(Path, File);

	if (!FS.exist(_game_shaders_, Path))
	{
		xr_strconcat(Path, "blends\\", File);
	}

	Parser.Load(_game_shaders_, "", Path);
	DecodeStrings(Parser.GetRoot() ? Parser.GetRoot()->ToElement() : nullptr);
}

bool CXMLBlend::IsSimplified()
{
	return Parser.ReadAttribBool(Parser.GetRoot(), "simplified", false);
}

XML_NODE* CXMLBlend::ActiveSet()
{
	XML_NODE* Root = Parser.GetRoot();
	R_ASSERT3(Root, "Can't load shader blend", File);
	for (XML_NODE* Option = Root->FirstChildElement("option"); Option; Option = Option->NextSiblingElement("option"))
	{
		if (ShaderOption(Parser.ReadAttrib(Option, "name", "")))
		{
			return Option;
		}
	}
	return Root;
}

ref_shader CXMLBlend::Compile(const char* Textures)
{
	XML_NODE* Set = ActiveSet();
	XML_NODE* Variants[] = { Set->FirstChildElement("normal_hq"), Set->FirstChildElement("normal"), Set->FirstChildElement("normal_ui"),
		Set->FirstChildElement("normal_hud"), Set->FirstChildElement("l_special") };
	auto [NormalHQ, Normal, NormalUI, NormalHUD, LSpecial] = Variants;
	if (!NormalHQ && !Normal && !LSpecial)
	{
		return nullptr;
	}

	CBlender_Compile C;
	C.BT = nullptr;
	C.bDetail = false;
	C.detail_texture = nullptr;
	C.detail_scaler = nullptr;
	DEV->_ParseList(C.L_textures, Textures);
	const bool Detail = (NormalHQ || Normal || NormalUI || NormalHUD) && DEV->m_textures_description.GetDetailTexture(C.L_textures[0], C.detail_texture, C.detail_scaler);

	const char* const Sources[3] =
	{
		*C.L_textures[0] ? *C.L_textures[0] : "null",
		C.L_textures.size() > 1 ? *C.L_textures[1] : "null",
		C.L_textures.size() > 2 && C.L_textures[2].size() ? *C.L_textures[2] : (C.detail_texture ? C.detail_texture : "null"),
	};
	auto Element = [&](XML_NODE* Node, int Index, bool UseDetail)
	{
		C.iElement = Index;
		C.bDetail = UseDetail && Detail;
		return CompileElement(C, Node, Sources);
	};

	Shader S;

	// A surface that says so (cluster="1") is drawn from the scene's clusters, or a moving object's from its model record:
	// its one pass compiled again with SURFACE_CLUSTER, its state as written. A sorted one keeps its blend
	const auto Cluster = [&](XML_NODE* Node, u32 From, u32 Into, int Index, bool UseDetail, bool IsSorted)
	{
		const ShaderElement* Own = S.E[From]._get();

		if (Device.IsEditorMode() || !Own || Own->passes.size() != 1 || !Parser.ReadAttribBool(Node, "cluster"))
		{
			return;
		}

		C.IsCluster = true;
		C.IsSortedCluster = IsSorted;
		S.E[Into] = Element(Node, Index, UseDetail);
		C.IsCluster = false;
		C.IsSortedCluster = false;
	};

	if (XML_NODE* First = NormalHQ && (Detail || !Normal) ? NormalHQ : Normal)
	{
		S.E[ShaderVariant::NormalHQ] = Element(First, ShaderVariant::NormalHQ, true);
		const bool IsSorted = S.E[ShaderVariant::NormalHQ] && S.E[ShaderVariant::NormalHQ]->flags.bStrictB2F;
		Cluster(First, ShaderVariant::NormalHQ, IsSorted ? ShaderVariant::ClusterSorted : ShaderVariant::Cluster, ShaderVariant::NormalHQ, true, IsSorted);

		// The level's surface without light on a moving object
		const ShaderElement* Own = S.E[ShaderVariant::NormalHQ]._get();
		const SPass* Pass = Own && !Own->passes.empty() ? Own->passes[0]._get() : nullptr;

		if (!IsSorted && Pass && Pass->vs && Pass->vs->cName.size() && !strncmp(*Pass->vs->cName, "r1_selflight", 12))
		{
			C.IsModelCluster = true;
			Cluster(First, ShaderVariant::NormalHQ, ShaderVariant::ClusterModel, ShaderVariant::NormalHQ, true, false);
			C.IsModelCluster = false;
		}
	}
	if (NormalUI)
	{
		// The scene draws a 3D icon only from its cluster pass, which takes the element's place
		S.E[ShaderVariant::UI] = Element(NormalUI, ShaderVariant::UI, true);
		Cluster(NormalUI, ShaderVariant::UI, ShaderVariant::UI, ShaderVariant::UI, true, true);
	}
	if (Normal)
	{
		S.E[ShaderVariant::NormalLQ] = Element(Normal, ShaderVariant::NormalLQ, true);
	}
	if (LSpecial)
	{
		S.E[ShaderVariant::Special] = Element(LSpecial, ShaderVariant::Special, false);
		// Distortion and the scope's mask, drawn by the scene in their lists' order
		Cluster(LSpecial, ShaderVariant::Special, ShaderVariant::ClusterModel, ShaderVariant::Special, false, true);
	}
	return DEV->_CreateShader(&S);
}

ref_selement CXMLBlend::CompileElement(CBlender_Compile& C, XML_NODE* Node, const char* const (&Sources)[3])
{
	ShaderElement Element;
	C.SH = &Element;
	C.RS.Invalidate();

	if (const int Sort = Parser.ReadAttribInt(Node, "sort", -1); Sort >= 0)
	{
		C.SetParams(Sort, Parser.ReadAttribBool(Node, "strict"));
	}
	Element.flags.bEmissive = Parser.ReadAttribBool(Node, "emissive");
	Element.flags.bDistort = Parser.ReadAttribBool(Node, "distort");
	Element.flags.bWmark = Parser.ReadAttribBool(Node, "wmark");
	Element.flags.bScopeMask = Parser.ReadAttribBool(Node, "scope");
	Element.flags.ScopePostprocess = Parser.ReadAttribBool(Node, "scope_postprocess");
	Element.flags.OrderIndependent = Parser.ReadAttribBool(Node, "oit");
	Element.flags.OwnMaps = true;

	for (XML_NODE* Pass = Node->FirstChildElement("pass"); Pass; Pass = Pass->NextSiblingElement("pass"))
	{
		CompilePass(C, Pass, Sources);
	}
	return DEV->_CreateElement(Element);
}

void CXMLBlend::SetBlend(CBlender_Compile& C, u32 Index, const char* Value)
{
	if (!Value)
	{
		return;
	}
	const char* Comma = strchr(Value, ',');
	if (!Comma)
	{
		C.PassSET_ablend_mode(Index, false, D3DBLEND_ONE, D3DBLEND_ZERO);
		return;
	}
	C.PassSET_ablend_mode(Index, true, Lookup(Blends, std::string_view(Value, Comma - Value), File), Lookup(Blends, Comma + 1, File));
}

void CXMLBlend::CompilePass(CBlender_Compile& C, XML_NODE* Node, const char* const (&Sources)[3])
{
	C.r_Pass(Parser.ReadAttrib(Node, "vs", "null"), Parser.ReadAttrib(Node, "gs", "null"), Parser.ReadAttrib(Node, "ps", "null"), true);

	if (const char* ZFunc = Parser.ReadAttrib(Node, "zfunc", nullptr))
	{
		C.RS.SetRS(D3DRS_ZFUNC, Lookup(Compares, ZFunc, File));
	}
	if (!Parser.ReadAttribBool(Node, "zwrite", true))
	{
		C.RS.SetRS(D3DRS_ZWRITEENABLE, FALSE);
	}

	SetBlend(C, u32(-1), Parser.ReadAttrib(Node, "blend", nullptr));
	for (u32 Index = 0; Index < 4; ++Index)
	{
		string16 Key;
		xr_sprintf(Key, "blend%u", Index);
		SetBlend(C, Index, Parser.ReadAttrib(Node, Key, nullptr));
	}

	if (const int Aref = Parser.ReadAttribInt(Node, "aref", -1); Aref >= 0)
	{
		C.PassSET_ablend_aref(true, u32(Aref));
	}
	if (const char* Color = Parser.ReadAttrib(Node, "color", nullptr))
	{
		C.r_ColorWriteEnable(strchr(Color, 'r'), strchr(Color, 'g'), strchr(Color, 'b'), strchr(Color, 'a'));
	}
	if (const char* Stencil = Parser.ReadAttrib(Node, "stencil", nullptr))
	{
		string256 Tokens[6] = {};
		const int Count = _GetItemCount(Stencil);
		for (int Index = 0; Index < Count && Index < 6; ++Index)
		{
			_GetItem(Stencil, Index, Tokens[Index]);
		}
		if (Count < 6)
		{
			C.r_Stencil(false);
		}
		else
		{
			C.r_Stencil(true, Lookup(Compares, Tokens[0], File), atoi(Tokens[1]), atoi(Tokens[2]), Lookup(StencilOps, Tokens[3], File), Lookup(StencilOps, Tokens[4], File), Lookup(StencilOps, Tokens[5], File));
		}
	}
	if (const int Ref = Parser.ReadAttribInt(Node, "stencil_ref", -1); Ref >= 0)
	{
		C.r_StencilRef(u32(Ref));
	}
	if (const char* Cull = Parser.ReadAttrib(Node, "cull", nullptr))
	{
		C.r_CullMode(D3DCULL(Lookup(CullModes, Cull, File)));
	}
	if (Parser.ReadAttribBool(Node, "atoc") && ForwardMsaa())
	{
		C.RS.SetRS(XRDX10RS_ALPHATOCOVERAGE, TRUE);
		C.AddDefine("USE_ALPHA_COVERAGE", "1");
	}

	for (XML_NODE* Texture = Node->FirstChildElement("texture"); Texture; Texture = Texture->NextSiblingElement("texture"))
	{
		C.r_dx10Texture(Parser.ReadAttrib(Texture, "name", ""), ResolveTexture(Parser.ReadAttrib(Texture, "src", "null"), Sources).c_str());
	}
	for (XML_NODE* Define = Node->FirstChildElement("define"); Define; Define = Define->NextSiblingElement("define"))
	{
		C.AddDefine(Parser.ReadAttrib(Define, "name", ""), Parser.ReadAttrib(Define, "value", ""));
	}

	// An opaque cluster pass draws its depth first, then its colour where the depth is equal, as the blenders' surfaces
	// of the level do (r_End): only one that leaves the depth, the blend and the colour mask as they are. A pass whose
	// pixel stage writes nothing but its colour says prepass="0": the depth pass writes the occlusion's normals too
	const char* const Kept[] = { "blend", "blend0", "blend1", "blend2", "blend3", "zfunc", "color", "aref" };
	C.IsCoveredPass = C.IsCluster && !C.IsSortedCluster && C.IsCoverCandidate && Parser.ReadAttribBool(Node, "zwrite", true) && Parser.ReadAttribBool(Node, "prepass", true) &&
		std::none_of(std::begin(Kept), std::end(Kept), [&](const char* Name) { return Parser.ReadAttrib(Node, Name, nullptr) != nullptr; });
	C.r_End();
}
