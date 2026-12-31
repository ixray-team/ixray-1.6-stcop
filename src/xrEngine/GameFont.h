#pragma once
#include "../Include/xrRender/FontRender.h"

struct FT_FaceRec_;
using FT_Face = FT_FaceRec_*;

#ifndef IXR_WINDOWS
struct ABC
{
    int abcA;
    u32 abcB;
    int abcC;
};
#endif
#define GAMEPAD_GLYPH_START 57344
#define GAMEPAD_GLYPH_END 57535

extern ENGINE_API Fvector2 g_current_font_scale;

class ENGINE_API CFontScaleScope final
{
public:
	explicit CFontScaleScope(float xScale, float yScale = 1.f)
		: m_prev(g_current_font_scale)
	{
		const float x = (xScale > 1e-6f) ? xScale : 1.f;
		const float y = (yScale > 1e-6f) ? yScale : 1.f;
		g_current_font_scale.set(x, y);
	}

	~CFontScaleScope()
	{
		g_current_font_scale = m_prev;
	}

	CFontScaleScope(const CFontScaleScope&) = delete;
	CFontScaleScope& operator=(const CFontScaleScope&) = delete;

private:
	Fvector2 m_prev;
};

class ENGINE_API CGameFont final
{
	friend class dxFontRender;
	friend class FontRender;

	enum EStyle : u64
	{
		eBold = 4196692,
		eStrike = 4196725,
		eUnderline = 4196715,
		eItalic = 4196708
	};
public:
	enum EAligment
	{
		alLeft = 0,
		alRight,
		alCenter,
		alJustify
	};
	enum EGradientMode
	{
		gm_vert = 0,
		gm_horz = 1,
		gm_back = 2,
		gm_down = 3,
		gm_count
	};

private:
	struct String
	{
		string2048 string;
		xr_string  string_utf8;
		float x, y;
		float height;
		u32 c;
		EAligment align;
		bool gradient;
		EGradientMode gradientMode;
		u32 gradientColor;
	};

	struct WorldString
	{
		String Str;
		Fmatrix World;
	};

public:
	struct SPendingState
	{
	private:
		xr_vector<String> Strings;
		xr_vector<WorldString> WorldStrings;
		friend class CGameFont;
	};

private:
	struct BaseData
	{
		bool OpenType = false;
		u16 Size;
		const char* Name;
		const char* Shader;
		const char* Style;
	};

	BaseData Data;
protected:
	float fCurrentHeight = 0.0f;
	float fCurrentX = 0.0f;
	float fCurrentY = 0.0f;
	bool fGradientEnabled = false;
	float fCurrentWidthCoef = 1.0f;
	EGradientMode fGradientMode = gm_vert;

	u32 uFlags;
	u32 dwCurrentColor;
	u32 dwGradientColor;
	bool fOutlineEnabled = false;
	u32 dwOutlineColor = color_rgba(0, 0, 0, 255);
	float fOutlineOffset = 1.f;

	EAligment eCurrentAlignment;
	xrCriticalSection s_cs;
	xr_vector<String> strings;
	xr_vector<WorldString> world_strings;
	IFontRender* pFontRender;

public:
	enum
	{
		fsDeviceIndependent = 1 << 0, //#DELETE_ME deprecated
		fsValid = 1 << 1,
		fsMultibyte = 1 << 2,
		fsForceDWORD = u32(-1)
	};
	
	CGameFont(const char* section, u32 flags = 0, const char* atlasName = nullptr);
	~CGameFont();

	void  ReInit();
	void  SetColor(u32 C) { dwCurrentColor = C; }
	void  SetGradientColor(u32 C) { dwGradientColor = C; }
	void  SetOutline(bool enable) { fOutlineEnabled = enable; }
	bool  IsOutlineEnabled() const { return fOutlineEnabled; }
	void  SetOutlineColor(u32 C) { dwOutlineColor = C; }
	u32   GetOutlineColor() const { return dwOutlineColor; }
	void  SetOutlineOffset(float offset) { fOutlineOffset = offset > 0.f || offset < 0.f ? offset : 0.f; }
	float GetOutlineOffset() const { return fOutlineOffset; }
	void  SetHeight(float S);
	float GetHeight() { return fCurrentHeight; }
	void  SetAligment(EAligment aligment) { eCurrentAlignment = aligment; }

	void SetWidthCoef(float S) { fCurrentWidthCoef = (S > 1e-6f) ? S : 1.f; }
	float GetWidthCoef() const { return fCurrentWidthCoef; }

	/**
	 * Извлекает ширину строки.
	 * @param s строка с текстом.
	 * @return количество пикселей.
	 */
	float SizeOf_(const char* s);

	/**
	 * Извлекает ширину символа.
	 * @param s строка, из которой будет извлечена ширина текста в пикселях.
	 * @return количество пикселей.
	 */
	float SizeOf_(int cChar);


	/**
	 * Извлекает высоту текста в пикселях.
	 * @param s строка, из которой будет извлечена высота текста в пикселях.
	 * @return количество пикселей.
	 */
	float CurrentHeight_();

	void OutSetI(float x, float y);
	void OutSet(float x, float y);

	void MasterOut(
			bool bCheckDevice,
			bool bUseCoords,
			bool bScaleCoords,
			bool bUseSkip,
			float _x,
			float _y,
			float _skip,
			const char* fmt,
			va_list p
		);

	bool IsMultibyte() { return uFlags & fsMultibyte;}
	u16 SplitByWidth(u16* puBuffer, u16 uBufferSize, float fTargetWidth, const char* pszText);
	u16 GetCutLengthPos(float fTargetWidth, const char* pszText);

	void SetGradient(bool val) { fGradientEnabled = val; }
	void SetGradientMode(EGradientMode mode) { fGradientMode = mode; }

	/**
	 * 
	 * Выводит на экран текст относительно указанных координат.
	 * @param _x - откуда рисуем по x
	 * @param _y - откуда рисуем по y
	 * @param fmt - форматированный текст для вывода.
	 */
	void OutI(float _x, float _y, const char* fmt, ...);
	
	/**
	 * Выводит на экран текст относительно указанных координат.
	 * @param _x откуда рисуем по x
	 * @param _y откуда рисуем по y
	 * @param fmt форматированный текст для вывода.
	 */
	void Out(float _x, float _y, const char* fmt, ...);
	
	/**
	 * Добавляет строку с текстом в поток вывода, относительно установленного SetOut(x, y).
	 * В последующем, относительно предыдущих строк.
	 * @param fmt форматированная строка.
	 */
	void OutNext(const char* fmt, ...);

	/**
	 * Устанавливает смещение вывода относительно левого края экрана.
	 * @param x сколько пикселей нужно отступить.
	 */
	void OutLeft(float x);

	/**
	 * Устанавливает смещение вывода относительно правого края экрана.
	 * @param x сколько пикселей нужно отступить.
	 */
	void OutRight(float y);

	/**
	 * Устанавливает смещение вывода относительно верхнего края экрана.
	 * @param y сколько пикселей нужно отступить.
	 */
	void OutTop(float y);

	/**
	 * Устанавливает смещение вывода относительно нижнего края экрана.
	 * @param y сколько пикселей нужно отступить.
	 */
	void OutBottom(float y);
	
	/**
	 * Пихает пустую строчку в поток вывода.
	 * @param val коэффициент, на который будет умножен размер шрифта в пикселях, определяя размер пустой строки.
	 */
	void OutSkip(float val = 1.f);
	
	/**
	 * Выводит шрифт на экран.
	 */
	void OnRender();
	void DetachPending(SPendingState& State);
	void RestorePending(SPendingState& State);
	void InitWorldSpace(const char* shader);
	void Out3D(const Fmatrix& world, u32 color, EAligment alignment, const char* text);
	void OnRender3D();
#if defined(IXRAY_UNIT_TEST)
	u32 PendingStringCountForTest() const { return static_cast<u32>(strings.size()); }
#endif

	void Clear()
	{
		xrCriticalSectionGuard g(&s_cs);
		strings.clear();
		world_strings.clear();
	}

	struct Style
	{
		u32 bold : 1;
		u32 italic : 1;
		u32 underline : 1;
		u32 strike : 1;
	};

	struct Glyph
	{
		Irect TextureCoord;
		ABC Abc;
		int yOffset;
	};

	IC u32 GetSize()
	{
		return Size;
	}

	IC float GetLetterSpacing()
	{
		return LetterSpacing;
	}

	IC void SetLetterSpacing(float spacing)
	{
		LetterSpacing = spacing;
	}

	IC float GetLineSpacing()
	{
		return LineSpacing;
	}

	IC void SetLineSpacing(float spacing)
	{
		LineSpacing = spacing;
	}

	IC Style GetStyle()
	{
		return Style;
	}

	IC const char* GetName()
	{
		return Name;
	}

	const Glyph* GetGlyphInfo(int ch);
	bool GetAtlasTexSize(u32& outW, u32& outH) const;

	// returns symbol width in pixels
	float WidthOf(int ch);
	float WidthOf(const char* str);

	inline Fvector2 sizeOfImage(Frect rect)
	{
		float sc = fCurrentHeight / rect.height();
		return {rect.width() * sc, rect.height() * sc};
	}

private:
	float LetterSpacing = 0; //that must be in CUIText from new font system
	float LineSpacing = 0; //that must be in CUIText from new font system

	const char* Name; //#TODO change type
	shared_str AtlasName;

	u32 Size;
	Style Style;
	FT_Face OurFont;

	xr_map<int, Glyph> GlyphData;

	void Prepare(const char* name, const char* shader, const char* style, u32 size);
	void Initialize(const char* name, const char* shader, const char* style, u32 size);
	void Initialize2(const char* name, const char* shader, const char* style, u32 size);

	static bool bFreetypeInitialized;

	static void InitializeFreetype();
};
