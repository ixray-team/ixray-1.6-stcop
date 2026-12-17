#include "stdafx.h"
#include "dxVideoResource.h"

dxVideoResource::dxVideoResource()
{
}

dxVideoResource::~dxVideoResource()
{
	Stop();
	Geom.destroy();
	Shader.destroy();
	Texture.destroy();
}

bool dxVideoResource::Initialize(const char* shader, const char* texture)
{
	if (!shader || !shader[0] || !texture || !texture[0])
	{
		return false;
	}

	Texture.create(texture);
	if (!Texture)
	{
		return false;
	}

	Texture->Load();
	if (!Texture->get_Width() || !Texture->get_Height())
	{
		Texture.destroy();
		return false;
	}

	bVideo = Texture->pTheora != nullptr;
	if (bVideo)
	{
		// CTexture starts Theora automatically on load; UI_3D owns playback state.
		Texture->video_Stop();
		Texture->video_Sync(0xFFFFFFFF);
	}

	const char* EffectiveShader = shader;
	if (bVideo)
	{
		if (_stricmp(shader, "ui_3d_video") == 0 || _stricmp(shader, "stub_default_ogm") == 0)
		{
			EffectiveShader = "ui_3d_video_yuv";
		}
	}
	else if (_stricmp(shader, "ui_3d_video_yuv") == 0 || _stricmp(shader, "stub_default_ogm") == 0)
	{
		EffectiveShader = "ui_3d_video";
	}

	Shader.create(EffectiveShader, texture);
	if (!Shader)
	{
		Texture.destroy();
		return false;
	}

	Geom.create(FVF::F_LIT, RCache.Vertex.Buffer(), RCache.QuadIB);
	bValid = true;
	return true;
}

void dxVideoResource::Play(bool looped, u32 startTime)
{
	if (!bValid || !bVideo)
	{
		return;
	}

	if (startTime == 0xFFFFFFFF)
	{
		Texture->video_Sync(0xFFFFFFFF);
	}
	Texture->video_Play(looped, startTime);
}

void dxVideoResource::Stop()
{
	if (bValid && bVideo)
	{
		Texture->video_Stop();
	}
}

void dxVideoResource::Sync(u32 time)
{
	if (bValid && bVideo)
	{
		Texture->video_Sync(time);
	}
}

void dxVideoResource::Reset()
{
	if (!bValid || !bVideo)
	{
		return;
	}

	Texture->video_Stop();
	Texture->video_Sync(0xFFFFFFFF);
}

bool dxVideoResource::IsPlaying() const
{
	return bValid && bVideo && Texture->video_IsPlaying();
}

u32 dxVideoResource::GetWidth() const
{
	return (bValid && Texture) ? Texture->get_Width() : 0;
}

u32 dxVideoResource::GetHeight() const
{
	return (bValid && Texture) ? Texture->get_Height() : 0;
}

void dxVideoResource::OnRender(const Fmatrix& world, const Fvector2& halfSize, u32 color)
{
	if (!bValid || !Shader || !Texture || !Geom)
	{
		return;
	}

	const Fvector& Center = world.c;
	Fvector Right = world.i;
	Fvector Top = world.j;
	Right.mul(halfSize.x);
	Top.mul(halfSize.y);

	const Fvector BottomLeft = Fvector().sub(Center, Right).sub(Top);
	const Fvector TopLeft = Fvector().sub(Center, Right).add(Top);
	const Fvector BottomRight = Fvector().add(Center, Right).sub(Top);
	const Fvector TopRight = Fvector().add(Center, Right).add(Top);

	const Fmatrix SavedWorld = RCache.get_xform_world();
	RCache.set_xform_world(Fidentity);
	RCache.set_Textures(static_cast<STextureList*>(nullptr));
	RCache.set_Shader(Shader);

	u32 VertexBase = 0;
	FVF::LIT* Vertices = static_cast<FVF::LIT*>(RCache.Vertex.Lock(4, Geom.stride(), VertexBase));
	Vertices[0].set(BottomLeft, color, 0.f, 1.f);
	Vertices[1].set(TopLeft, color, 0.f, 0.f);
	Vertices[2].set(BottomRight, color, 1.f, 1.f);
	Vertices[3].set(TopRight, color, 1.f, 0.f);
	RCache.Vertex.Unlock(4, Geom.stride());

	RCache.set_Geometry(Geom);
	RCache.Render(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, VertexBase, 0, 4, 0, 2);

	RCache.set_xform_world(SavedWorld);
}
