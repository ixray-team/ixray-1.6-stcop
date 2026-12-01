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
#include "../RHI.h"
#include "NriTarget.h"

IRHISurface::IRHISurface(const RHITextureDesc& Desc, NriTarget* Owner, nri::Descriptor* ReadView) : Owner(Owner), ReadView(ReadView), Desc(Desc)
{
}

IRHISurface::~IRHISurface()
{
	xr_delete(Owner);
}

void IRHISurface::AddRef()
{
	++References;
}

u32 IRHISurface::Release()
{
	const u32 Left = --References;

	if (!Left)
	{
		delete this;
	}

	return Left;
}

bool IRHISurface::Write(const void* Pixels, u32 RowPitch)
{
	return Owner && Owner->Fill(Pixels, RowPitch);
}

void* IRHISurface::Lock(u32, u32* Pitch)
{
	const u32 Row = Owner ? Owner->RowBytes() : 0;
	Locked.resize(size_t(Row) * Desc.Height);

	if (Pitch)
	{
		*Pitch = Row;
	}

	return Locked.empty() ? nullptr : Locked.data();
}

void IRHISurface::Unlock()
{
	if (!Locked.empty())
	{
		Write(Locked.data(), u32(Locked.size() / Desc.Height));
		xr_vector<u8>().swap(Locked);
	}
}

IRHIRenderTargetView::IRHIRenderTargetView(IRHISurface& Surface, u32 Mip, u32 Layer) : Mip(Mip), Layer(Layer), Surface(Surface)
{
	Surface.AddRef();
}

IRHIRenderTargetView::~IRHIRenderTargetView()
{
	Surface.Release();
}

void IRHIRenderTargetView::AddRef()
{
	++References;
}

u32 IRHIRenderTargetView::Release()
{
	const u32 Left = --References;

	if (!Left)
	{
		delete this;
	}

	return Left;
}

IRHIDepthStencilView::IRHIDepthStencilView(IRHISurface& Surface, u32 Layer) : Layer(Layer), Surface(Surface)
{
	Surface.AddRef();
}

IRHIDepthStencilView::~IRHIDepthStencilView()
{
	Surface.Release();
}

void IRHIDepthStencilView::AddRef()
{
	++References;
}

u32 IRHIDepthStencilView::Release()
{
	const u32 Left = --References;

	if (!Left)
	{
		delete this;
	}

	return Left;
}
