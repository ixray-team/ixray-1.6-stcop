/* Copyright (c) 2013  Julien Pommier ( pommier@modartt.com )

   Based on original fortran 77 code from FFTPACKv4 from NETLIB,
   authored by Dr Paul Swarztrauber of NCAR, in 1985.

   As confirmed by the NCAR fftpack software curators, the following
   FFTPACKv5 license applies to FFTPACKv4 sources. My changes are
   released under the same terms.

   FFTPACK license:

   http://www.cisl.ucar.edu/css/software/fftpack5/ftpk.html

   Copyright (c) 2004 the University Corporation for Atmospheric
   Research ("UCAR"). All rights reserved. Developed by NCAR's
   Computational and Information Systems Laboratory, UCAR,
   www.cisl.ucar.edu.

   Redistribution and use of the Software in source and binary forms,
   with or without modification, is permitted provided that the
   following conditions are met:

   - Neither the names of NCAR's Computational and Information Systems
   Laboratory, the University Corporation for Atmospheric Research,
   nor the names of its sponsors or contributors may be used to
   endorse or promote products derived from this Software without
   specific prior written permission.

   - Redistributions of source code must retain the above copyright
   notices, this list of conditions, and the disclaimer below.

   - Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions, and the disclaimer below in the
   documentation and/or other materials provided with the
   distribution.

   THIS SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
   EXPRESS OR IMPLIED, INCLUDING, BUT NOT LIMITED TO THE WARRANTIES OF
   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
   NONINFRINGEMENT. IN NO EVENT SHALL THE CONTRIBUTORS OR COPYRIGHT
   HOLDERS BE LIABLE FOR ANY CLAIM, INDIRECT, INCIDENTAL, SPECIAL,
   EXEMPLARY, OR CONSEQUENTIAL DAMAGES OR OTHER LIABILITY, WHETHER IN AN
   ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
   CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS WITH THE
   SOFTWARE.
*/
#pragma once

#include <cstddef>

// The part of PFFFT (a Pretty Fast FFT, https://bitbucket.org/jpommier/pffft) that xrSound uses:
// single precision real transforms (unordered and ordered), frequency-domain convolution and
// aligned buffers, SSE or NEON only. Complex transforms, radix 3, the scalar fallback, the public
// spectrum reorder and the FFTPACK of the original package (fftpack.c) are not included.
//
// Sizes: N = 2^a * 5^b, a multiple of 32 (256, 1024, 1280, 2048, 4096, ...).
// Every float buffer must come from AlignedMalloc. 'Work' holds N floats and is required.
namespace XRay::Sound::PFFFT
{
	// Precomputed twiddle factors, read-only after creation: one setup can be shared between threads.
	struct Setup;

	enum class Direction
	{
		Forward,
		Backward
	};

	// Real transform of size N; nullptr when N is not a supported size.
	Setup* CreateSetup(int N);
	void DestroySetup(Setup* FftSetup);

	// The spectrum is in the internal order, ready for ZConvolveAccumulate and the backward
	// transform. Not scaled: Backward(Forward(x)) = N * x. Input and Output may alias.
	void Transform(const Setup* FftSetup, const float* Input, float* Output, float* Work, Direction Dir);

	// Same, with the spectrum as interleaved complex numbers; bin 0 holds F(0) + i * F(N / 2).
	void TransformOrdered(const Setup* FftSetup, const float* Input, float* Output, float* Work, Direction Dir);

	// AB += A * B * Scaling for spectra from Transform (internal order, not reordered).
	void ZConvolveAccumulate(const Setup* FftSetup, const float* A, const float* B, float* AB, float Scaling);

	// 64-byte aligned buffers.
	void* AlignedMalloc(size_t Size);
	void AlignedFree(void* Ptr);
} // namespace XRay::Sound::PFFFT
