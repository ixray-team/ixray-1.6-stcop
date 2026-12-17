#include "stdafx.h"
#include "dxFontRender.h"
#include "dxRenderDeviceRender.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/GameFont.h"

extern ENGINE_API xr_atomic_bool g_bRendering;

dxFontRender::dxFontRender() {}

dxFontRender::~dxFontRender() {
	pShader3D.destroy();
	pShader.destroy();
	pGeom.destroy();
	pTexture.destroy();
}

void dxFontRender::Initialize(const char* cShader, const char* cTexture) {
	TextureName = cTexture;
	if(pTexture._get() == nullptr) {
		pTexture.create(cTexture);
	}

	pShader.create(cShader, cTexture);
	pGeom.create(FVF::F_TL, RCache.Vertex.Buffer(), RCache.QuadIB);
}

void dxFontRender::Initialize3D(const char* cShader) {
	if (!cShader || !cShader[0] || !TextureName.size())
	{
		return;
	}

	pShader3D.destroy();
	pShader3D.create(cShader, TextureName.c_str());
}

void dxFontRender::OnRender(CGameFont& owner)
{
	VERIFY(g_bRendering);

	RenderBase(owner);

	for (GamepadIcon s : IconsToRender)
	{
		RenderIcon(s);
	}
	IconsToRender.clear();
}

void dxFontRender::OnRender3D(CGameFont& owner)
{
	VERIFY(g_bRendering);
	RenderWorldBase(owner);
}

bool dxFontRender::GetAtlasTexSize(u32& outW, u32& outH) const
{
	if (!pTexture)
	{
		return false;
	}

	outW = pTexture->get_Width();
	outH = pTexture->get_Height();
	return outW > 0 && outH > 0;
}

void dxFontRender::CreateFontAtlas(u32 width, u32 height, const char* name, void* bitmap)
{
	PROF_EVENT("dxFontRender::CreateFontAtlas");

	// Заполняем описание текстуры
	RHITextureDesc rhiDesc = {};
	rhiDesc.Width = width;
	rhiDesc.Height = height;
	rhiDesc.Depth = 1;
	rhiDesc.MipLevels = 1;
	rhiDesc.Format = ERHI_FORMAT::B8G8R8A8_UNORM;
	rhiDesc.Usage = ERHI_USAGE::USAGE_DEFAULT;
	rhiDesc.BindFlags = ERHI_BIND_FLAG::SHADER_RESOURCE;
	rhiDesc.CPUAccessFlags = 0;
	rhiDesc.MiscFlags = 0;

	RHISubResource FontData;
	FontData.Data = bitmap;
	FontData.DataSize = width * 4;

	IRHISurface* rhiSurface = GRHI->CreateTexture2D(rhiDesc, FontData);
	if (!rhiSurface)
	{
		Msg("! Failed to create font atlas texture");
		return;
	}

	pTexture.create(name);
	pTexture->surface_set(rhiSurface);
}

void dxFontRender::RenderBase(CGameFont& owner)
{
	if(pShader != nullptr) {
		RCache.set_Shader(pShader);
	}

	auto fWidth = (float)std::max(pTexture->get_Width(), 4u);
	auto fHeight = (float)std::max(pTexture->get_Height(), 4u);

	//#TODO mb need use optimization for minimize vertexes allocations?
	for(CGameFont::String& str : owner.strings)
	{
		int length = xr_strlen(str.string);
		if(length)
		{
			// lock AGP memory
			u32	vOffset;
			struct TLF
			{
				struct
				{
					Fvector4 p; u32 color; Fvector2	uv;
				} buff[4];
			};
			TLF* vertexes = (TLF*)RCache.Vertex.Lock(length * 4, pGeom.stride(), vOffset);
			TLF* start = vertexes;

			float X = float(iFloor(str.x));
			float Y = float(iFloor(str.y));
			float Y2 = Y + str.height;
			const float xs = g_current_font_scale.x;

			if(str.align)
			{
				float width = (float)owner.WidthOf(str.string);

				switch(str.align) {
					case CGameFont::alCenter:
					X -= iFloor(width * 0.5f);
					break;
					case CGameFont::alRight:
					X -= iFloor(width);
					break;
				}
			}

			u32	clr, clr2;
			clr2 = clr = str.c;
			if(str.gradient) {;
				clr2 = str.gradientColor;
			}

			X -= 0.5f;
			Y -= 0.5f;
			Y2 -= 0.5f;

			bool IsUTF8Str = IsUTF8(str.string);
#ifdef IXR_APPLE_SERIES
			// HACK: TCHAR is char here; decode once and step one glyph at a time
			// (Windows walks wchar_t codepoints). See Platform::DecodeUtf8CodePoints.
			xr_vector<int> codePoints;
			Platform::DecodeUtf8CodePoints(IsUTF8Str ? str.string : str.string_utf8.c_str(), codePoints);
			const int* UniStr = codePoints.data();
			const int glyphCount = (int)codePoints.size();
#else
			const xr_special_char* UniStr = nullptr; 
			if (IsUTF8Str)
			{
				UniStr = Platform::ANSI_TO_TCHAR(str.string);
			}
			else
			{
				UniStr = Platform::ANSI_TO_TCHAR(str.string_utf8.c_str());
			}
			const int glyphCount = length;
#endif

			for(int i = 0; i < glyphCount; i++) 
			{
				CGameFont::Glyph* glyphInfo = nullptr;

				if (!IsUTF8Str)
				{
					const unsigned char* s = (const unsigned char*)&str.string[i];

					// проверка на UTF-8 PUA (EE 80 80–FF)
					if (s[0] == 0xEE && (s[1] >= 0x80 && s[1] <= 0x82) &&
						(s[2] >= 0x80 && s[2] <= 0xFF))
					{
						u32 cp = 0xE000 + (s[1] - 0x80 == 0 ? 0 : s[1] - 0x41) + (s[2] - 0x80);

						glyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo(cp));

						i += 2;
						if (shared_str texName = g_FontManager->GamepadButtonMappings[cp])
						{
							Frect rect;
							shared_str fileName;
							g_pGamePersistent->GetTextureParams(texName, rect, fileName);
							GamepadIcon icon;
							icon.texture_name = texName;
							icon.file_name = fileName;
							icon.rect = rect;
							icon.pos = {X, Y};
							icon.sz = owner.sizeOfImage(rect);
							icon.alpha = color_get_A(owner.dwCurrentColor);

							IconsToRender.push_back(icon);

							X += icon.sz.x + owner.GetLetterSpacing() * xs;
							continue;
						}
					}
					else
					{
						glyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo((u8)s[0]));
					}
				}

				if (glyphInfo == nullptr) 
				{
					glyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo(UniStr[i]));
					if (UniStr[i] >= GAMEPAD_GLYPH_START && UniStr[i] <= GAMEPAD_GLYPH_END)
					{
						if (shared_str texName = g_FontManager->GamepadButtonMappings[UniStr[i]])
						{
							Frect rect;
							shared_str fileName;
							g_pGamePersistent->GetTextureParams(texName, rect, fileName);
							GamepadIcon icon;
							icon.texture_name = texName;
							icon.file_name = fileName;
							icon.rect = rect;
							icon.pos = {X, Y};
							icon.sz = owner.sizeOfImage(rect);
							icon.alpha = color_get_A(owner.dwCurrentColor);

							IconsToRender.push_back(icon);

							X += icon.sz.x + owner.GetLetterSpacing() * xs;
							continue;
						}
					}
					if (glyphInfo == nullptr)
					{
						continue;
					}
				}

				if(i != 0) {
					X += glyphInfo->Abc.abcA * xs;
				}

				float GlyphY = Y + glyphInfo->yOffset;
				float GlyphY2 = Y2 + glyphInfo->yOffset;

				float X2 = X + glyphInfo->Abc.abcB * owner.GetWidthCoef() * xs;

				float u1 = float(glyphInfo->TextureCoord.left) / fWidth;
				float u2 = float(glyphInfo->TextureCoord.right) / fWidth;

				float v1 = float(glyphInfo->TextureCoord.top) / fHeight;
				float v2 = float(glyphInfo->TextureCoord.bottom) / fHeight;

				if (str.gradientMode == CGameFont::gm_horz)
				{ 
					*vertexes =
					{ 
						Fvector4{X, GlyphY2,.0001f,.9999f}, clr, Fvector2{u1, v2},
						Fvector4{X, GlyphY,.0001f,.9999f}, clr, Fvector2{u1, v1},
						Fvector4{X2, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u2, v2},
						Fvector4{X2, GlyphY,.0001f,.9999f}, clr2, Fvector2{u2, v1},
					};
				}
				else if (str.gradientMode == CGameFont::gm_back)
				{
					*vertexes =
					{
						Fvector4{X, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u1, v2},
						Fvector4{X, GlyphY,.0001f,.9999f}, clr2, Fvector2{u1, v1},
						Fvector4{X2, GlyphY2,.0001f,.9999f}, clr, Fvector2{u2, v2},
						Fvector4{X2, GlyphY,.0001f,.9999f}, clr, Fvector2{u2, v1}
					};
				}
				else if (str.gradientMode == CGameFont::gm_down)
				{
					*vertexes =
					{
						Fvector4{X, GlyphY2,.0001f,.9999f}, clr, Fvector2{u1, v2},
						Fvector4{X, GlyphY,.0001f,.9999f}, clr2, Fvector2{u1, v1},
						Fvector4{X2, GlyphY2,.0001f,.9999f}, clr, Fvector2{u2, v2},
						Fvector4{X2, GlyphY,.0001f,.9999f}, clr2, Fvector2{u2, v1}
					};
				}
				else
				{
					*vertexes =
					{
						Fvector4{X, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u1, v2},
						Fvector4{X, GlyphY,.0001f,.9999f}, clr, Fvector2{u1, v1},
						Fvector4{X2, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u2, v2},
						Fvector4{X2, GlyphY,.0001f,.9999f}, clr, Fvector2{u2, v1}
					};
				}
				++vertexes;
				X = X2 + glyphInfo->Abc.abcC * xs + owner.GetLetterSpacing() * xs;
			}

			// Unlock and draw
			u32 vertexesCount = (u32)(vertexes - start) * 4;
			RCache.Vertex.Unlock(vertexesCount, pGeom.stride());

			RCache.set_Geometry(pGeom);
			RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vOffset, 0, vertexesCount, 0, vertexesCount / 2);
		}
	}
}

void dxFontRender::RenderWorldBase(CGameFont& owner)
{
	if (!pShader3D || !pGeom || !pTexture || owner.world_strings.empty())
	{
		return;
	}

	struct WorldVertex
	{
		Fvector4 P;
		u32 Color;
		Fvector2 Uv;
	};

	const float fWidth = float(std::max(pTexture->get_Width(), 4u));
	const float fHeight = float(std::max(pTexture->get_Height(), 4u));

	const Fmatrix SavedWorld = RCache.get_xform_world();
	RCache.set_xform_world(Fidentity);
	RCache.set_Shader(pShader3D);

	constexpr u32 ChunkVertices = 4096;
	u32 VertexBase = 0;
	WorldVertex* BatchStart = nullptr;
	WorldVertex* Cursor = nullptr;

	auto FlushBatch = [&]()
	{
		if (!BatchStart)
		{
			return;
		}

		const u32 Count = u32(Cursor - BatchStart);
		RCache.Vertex.Unlock(Count, pGeom.stride());
		if (Count)
		{
			RCache.set_Geometry(pGeom);
			RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, VertexBase, 0, Count, 0, Count / 2);
		}
		BatchStart = nullptr;
		Cursor = nullptr;
	};

	auto BeginBatch = [&]()
	{
		Cursor = BatchStart = static_cast<WorldVertex*>(RCache.Vertex.Lock(ChunkVertices, pGeom.stride(), VertexBase));
	};

	auto EnsureBatch = [&]()
	{
		if (!BatchStart)
		{
			BeginBatch();
			return;
		}

		if (u32(Cursor - BatchStart) + 4 > ChunkVertices)
		{
			FlushBatch();
			BeginBatch();
		}
	};

	for (const CGameFont::WorldString& ws : owner.world_strings)
	{
		const CGameFont::String& str = ws.Str;
		const int Length = xr_strlen(str.string);
		if (Length == 0)
		{
			continue;
		}

		float X = float(iFloor(str.x));
		float Y = float(iFloor(str.y));
		float Y2 = Y + str.height;
		const float xs = g_current_font_scale.x;

		if (str.align)
		{
			const float Width = float(owner.WidthOf(str.string));
			switch (str.align)
			{
				case CGameFont::alCenter:
					X -= iFloor(Width * 0.5f);
					break;
				case CGameFont::alRight:
					X -= iFloor(Width);
					break;
				default:
					break;
			}
		}

		u32 Color = str.c;
		u32 Color2 = Color;
		if (str.gradient)
		{
			Color2 = str.gradientColor;
		}

		X -= 0.5f;
		Y -= 0.5f;
		Y2 -= 0.5f;

		const bool IsUtf8 = IsUTF8(str.string);
#ifdef IXR_APPLE_SERIES
		xr_vector<int> CodePoints;
		Platform::DecodeUtf8CodePoints(IsUtf8 ? str.string : str.string_utf8.c_str(), CodePoints);
		const int* UniStr = CodePoints.data();
		const int GlyphCount = int(CodePoints.size());
#else
		const xr_special_char* UniStr = IsUtf8 ? Platform::ANSI_TO_TCHAR(str.string) : Platform::ANSI_TO_TCHAR(str.string_utf8.c_str());
		const int GlyphCount = Length;
#endif

		for (int Index = 0; Index < GlyphCount; ++Index)
		{
			CGameFont::Glyph* GlyphInfo = nullptr;
			if (!IsUtf8)
			{
				const unsigned char* Chars = reinterpret_cast<const unsigned char*>(&str.string[Index]);
				if (Chars[0] == 0xEE && (Chars[1] >= 0x80 && Chars[1] <= 0x82) && (Chars[2] >= 0x80 && Chars[2] <= 0xFF))
				{
					const u32 CodePoint = 0xE000 + (Chars[1] - 0x80 == 0 ? 0 : Chars[1] - 0x41) + (Chars[2] - 0x80);
					GlyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo(CodePoint));
					Index += 2;
				}
				else
				{
					GlyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo((u8)Chars[0]));
				}
			}

			if (!GlyphInfo)
			{
				if (Index >= GlyphCount)
				{
					break;
				}
				GlyphInfo = const_cast<CGameFont::Glyph*>(owner.GetGlyphInfo(UniStr[Index]));
				if (!GlyphInfo)
				{
					continue;
				}
			}

			if (Index != 0)
			{
				X += GlyphInfo->Abc.abcA * xs;
			}

			const float GlyphY = Y + GlyphInfo->yOffset;
			const float GlyphY2 = Y2 + GlyphInfo->yOffset;
			const float X2 = X + GlyphInfo->Abc.abcB * owner.GetWidthCoef() * xs;

			const float u1 = float(GlyphInfo->TextureCoord.left) / fWidth;
			const float u2 = float(GlyphInfo->TextureCoord.right) / fWidth;
			const float v1 = float(GlyphInfo->TextureCoord.top) / fHeight;
			const float v2 = float(GlyphInfo->TextureCoord.bottom) / fHeight;

			const auto TransformPoint = [&ws](float LocalX, float LocalY)
			{
				Fvector Point = ws.World.c;
				Point.mad(ws.World.i, LocalX);
				Point.mad(ws.World.j, LocalY);
				return Point;
			};

			const Fvector P0 = TransformPoint(X, GlyphY2);
			const Fvector P1 = TransformPoint(X, GlyphY);
			const Fvector P2 = TransformPoint(X2, GlyphY2);
			const Fvector P3 = TransformPoint(X2, GlyphY);

			EnsureBatch();
			Cursor[0] = {Fvector4{P0.x, P0.y, P0.z, 1.f}, Color, Fvector2{u1, v2}};
			Cursor[1] = {Fvector4{P1.x, P1.y, P1.z, 1.f}, Color, Fvector2{u1, v1}};
			Cursor[2] = {Fvector4{P2.x, P2.y, P2.z, 1.f}, Color2, Fvector2{u2, v2}};
			Cursor[3] = {Fvector4{P3.x, P3.y, P3.z, 1.f}, Color2, Fvector2{u2, v1}};
			Cursor += 4;

			X = X2 + GlyphInfo->Abc.abcC * xs + owner.GetLetterSpacing() * xs;
		}
	}

	FlushBatch();
	RCache.set_xform_world(SavedWorld);
}

void dxFontRender::RenderIcon(GamepadIcon icon)
{
	if (!icon.shader)
	{
		icon.shader.create("hud\\default", icon.file_name.c_str());
	}
	RCache.set_Shader(icon.shader);

	float fWidth = RCache.get_ActiveTexture(0)->get_Width();
	float fHeight = RCache.get_ActiveTexture(0)->get_Height();

	// lock AGP memory
	u32	vOffset;
	struct TLF
	{
		struct
		{
			Fvector4 p; u32 color; Fvector2	uv;
		} buff[4];
	};
	TLF* vertexes = (TLF*)RCache.Vertex.Lock(4, pGeom.stride(), vOffset);
	TLF* start = vertexes;

	float Y2 = icon.pos.y + icon.sz.y;

	u32	clr = color_argb(icon.alpha, 255, 255, 255);

	float X2 = icon.pos.x + icon.sz.x;

	float u1 = float(icon.rect.left) / fWidth;
	float u2 = float(icon.rect.right) / fWidth;

	float v1 = float(icon.rect.top) / fHeight;
	float v2 = float(icon.rect.bottom) / fHeight;

	*vertexes =
	{
		Fvector4{icon.pos.x, Y2,.0001f,.9999f}, clr, Fvector2{u1, v2},
		Fvector4{icon.pos.x, icon.pos.y,.0001f,.9999f}, clr, Fvector2{u1, v1},
		Fvector4{X2, Y2,.0001f,.9999f}, clr, Fvector2{u2, v2},
		Fvector4{X2, icon.pos.y,.0001f,.9999f}, clr, Fvector2{u2, v1}
	};
	++vertexes;

	// Unlock and draw
	u32 vertexesCount = (u32)(vertexes - start) * 4;
	RCache.Vertex.Unlock(vertexesCount, pGeom.stride());

	RCache.set_Geometry(pGeom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vOffset, 0, vertexesCount, 0, vertexesCount / 2);
}