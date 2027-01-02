#include "stdafx.h"
#include "dxFontRender.h"
#include "dxRenderDeviceRender.h"
#include "../../xrEngine/IGame_Persistent.h"
#include "../../xrEngine/GameFont.h"

extern ENGINE_API xr_atomic_bool g_bRendering;

dxFontRender::dxFontRender() {}

dxFontRender::~dxFontRender() {
	pShader.destroy();
	pGeom.destroy();
	pTexture.destroy();
}

void dxFontRender::Initialize(const char* cShader, const char* cTexture) {
#ifdef XRRENDER_R4_EXPORTS
	// hud_font replaces RGB with vertex color. hud_font2 also reads atlas RGB.
	AlphaOnly = cShader && xr_string_view(cShader) == "hud\\font";
#endif
	if(pTexture._get() == nullptr) {
		pTexture.create(cTexture);
	}

	pShader.create(cShader, cTexture);
	pGeom.create(FVF::F_TL, RCache.Vertex.Buffer(), RCache.QuadIB);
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

#ifdef XRRENDER_R4_EXPORTS
	xr_vector<u8> Coverage;
	constexpr u32 Required = D3D11_FORMAT_SUPPORT_TEXTURE2D | D3D11_FORMAT_SUPPORT_SHADER_SAMPLE;
	u32 Support = 0;
	if (AlphaOnly && SUCCEEDED(RDevice->CheckFormatSupport(DXGI_FORMAT_A8_UNORM, &Support)) && (Support & Required) == Required)
	{
		const auto* Pixels = static_cast<const u32*>(bitmap);
		Coverage.resize(size_t(width) * height);
		size_t Index = 0;
		for (; Index < Coverage.size(); ++Index)
		{
			const u32 Alpha = Pixels[Index] >> 24;
			if (Pixels[Index] != Alpha * 0x01010101u)
			{
				break;
			}
			Coverage[Index] = u8(Alpha);
		}
		if (Index == Coverage.size())
		{
			rhiDesc.Format = ERHI_FORMAT::A8_UNORM;
			FontData.Data = Coverage.data();
			FontData.DataSize = width;
		}
	}
#endif

	IRHISurface* rhiSurface = GRHI->CreateTexture2D(rhiDesc, FontData);
	if (!rhiSurface)
	{
		Msg("! Failed to create font atlas texture");
		return;
	}

	pTexture.create(name);
	pTexture->surface_set(rhiSurface);

	_RELEASE(rhiSurface);
}

namespace
{
	u32 LerpColor(u32 From, u32 To, float Factor)
	{
		auto Channel = [Factor](u32 A, u32 B)
		{
			return u32(iFloor(float(A) + (float(B) - float(A)) * Factor + 0.5f));
		};

		return color_argb(
			Channel(color_get_A(From), color_get_A(To)),
			Channel(color_get_R(From), color_get_R(To)),
			Channel(color_get_G(From), color_get_G(To)),
			Channel(color_get_B(From), color_get_B(To)));
	}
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

			const xr_special_char* UniStr = nullptr; 
			bool IsUTF8Str = IsUTF8(str.string);
			if (IsUTF8Str)
			{
				UniStr = Platform::ANSI_TO_TCHAR(str.string);
			}
			else
			{
				UniStr = Platform::ANSI_TO_TCHAR(str.string_utf8.c_str());
			}

			for(int i = 0; i < length; i++) 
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
						glyphInfo = const_cast<CGameFont::Glyph*>(owner.GetLegacyGlyphInfo(s[0]));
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
				float GlyphY2 = GlyphY + float(glyphInfo->TextureCoord.bottom - glyphInfo->TextureCoord.top);

				const float GlyphWidth = glyphInfo->Abc.abcB * owner.GetWidthCoef() * xs;
				const float PenX2 = X + GlyphWidth;
				const float QuadX = float(iFloor(X + 0.5f)) - 0.5f;
				const float QuadX2 = QuadX + float(std::max(1, iFloor(GlyphWidth + 0.5f)));

				float u1 = float(glyphInfo->TextureCoord.left) / fWidth;
				float u2 = float(glyphInfo->TextureCoord.right) / fWidth;

				float v1 = float(glyphInfo->TextureCoord.top) / fHeight;
				float v2 = float(glyphInfo->TextureCoord.bottom) / fHeight;

				// Vertical gradients span a line-high cell that ends at the glyph bottom, as before glyph quads got their own height
				float TopFactor = 0.f;
				if (str.gradient && str.height > 0.f)
				{
					const float CellTop = GlyphY2 - str.height;
					TopFactor = clampr((GlyphY - CellTop) / str.height, 0.f, 1.f);
				}
				const u32 VertTopClr = LerpColor(clr, clr2, TopFactor);
				const u32 VertBottomClr = clr2;
				const u32 VertDownTopClr = LerpColor(clr2, clr, TopFactor);
				const u32 VertDownBottomClr = clr;

				if (str.gradientMode == CGameFont::gm_horz)
				{ 
					*vertexes =
					{ 
						Fvector4{QuadX, GlyphY2,.0001f,.9999f}, clr, Fvector2{u1, v2},
						Fvector4{QuadX, GlyphY,.0001f,.9999f}, clr, Fvector2{u1, v1},
						Fvector4{QuadX2, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u2, v2},
						Fvector4{QuadX2, GlyphY,.0001f,.9999f}, clr2, Fvector2{u2, v1},
					};
				}
				else if (str.gradientMode == CGameFont::gm_back)
				{
					*vertexes =
					{
						Fvector4{QuadX, GlyphY2,.0001f,.9999f}, clr2, Fvector2{u1, v2},
						Fvector4{QuadX, GlyphY,.0001f,.9999f}, clr2, Fvector2{u1, v1},
						Fvector4{QuadX2, GlyphY2,.0001f,.9999f}, clr, Fvector2{u2, v2},
						Fvector4{QuadX2, GlyphY,.0001f,.9999f}, clr, Fvector2{u2, v1}
					};
				}
				else if (str.gradientMode == CGameFont::gm_down)
				{
					*vertexes =
					{
						Fvector4{QuadX, GlyphY2,.0001f,.9999f}, VertDownBottomClr, Fvector2{u1, v2},
						Fvector4{QuadX, GlyphY,.0001f,.9999f}, VertDownTopClr, Fvector2{u1, v1},
						Fvector4{QuadX2, GlyphY2,.0001f,.9999f}, VertDownBottomClr, Fvector2{u2, v2},
						Fvector4{QuadX2, GlyphY,.0001f,.9999f}, VertDownTopClr, Fvector2{u2, v1}
					};
				}
				else
				{
					*vertexes =
					{
						Fvector4{QuadX, GlyphY2,.0001f,.9999f}, VertBottomClr, Fvector2{u1, v2},
						Fvector4{QuadX, GlyphY,.0001f,.9999f}, VertTopClr, Fvector2{u1, v1},
						Fvector4{QuadX2, GlyphY2,.0001f,.9999f}, VertBottomClr, Fvector2{u2, v2},
						Fvector4{QuadX2, GlyphY,.0001f,.9999f}, VertTopClr, Fvector2{u2, v1}
					};
				}
				++vertexes;
				X = PenX2 + glyphInfo->Abc.abcC * xs + owner.GetLetterSpacing() * xs;
			}

			// Unlock and draw
			u32 vertexesCount = (u32)(vertexes - start) * 4;
			RCache.Vertex.Unlock(vertexesCount, pGeom.stride());

			RCache.set_Geometry(pGeom);
			RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, vOffset, 0, vertexesCount, 0, vertexesCount / 2);
		}
	}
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