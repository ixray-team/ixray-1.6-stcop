#include "stdafx.h"
#include "XRayVideoResource.h"

CDS0_VideoResource::CDS0_VideoResource()
{
}

CDS0_VideoResource::~CDS0_VideoResource()
{
}

bool CDS0_VideoResource::Initialize(const char* shader, const char* texture)
{
	return false;
}

void CDS0_VideoResource::Play(bool looped, u32 startTime)
{
}

void CDS0_VideoResource::Stop()
{
}

void CDS0_VideoResource::Sync(u32 time)
{
}

void CDS0_VideoResource::Reset()
{
}

bool CDS0_VideoResource::IsPlaying() const
{
	return false;
}

bool CDS0_VideoResource::IsValid() const
{
	return false;
}

u32 CDS0_VideoResource::GetWidth() const
{
	return 0;
}

u32 CDS0_VideoResource::GetHeight() const
{
	return 0;
}

void CDS0_VideoResource::OnRender(const Fmatrix& world, const Fvector2& halfSize, u32 color)
{
}
