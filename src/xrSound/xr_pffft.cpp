/* Copyright (c) 2013  Julien Pommier ( pommier@modartt.com )

   Based on original fortran 77 code from FFTPACKv4 from NETLIB
   (http://www.netlib.org/fftpack), authored by Dr Paul Swarztrauber
   of NCAR, in 1985.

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


   PFFFT : a Pretty Fast FFT.

   This file is largerly based on the original FFTPACK implementation, modified in
   order to take advantage of SIMD instructions of modern CPUs.
*/

// Real-transform subset of pffft.c, ported to C++: SSE (x86/x64) or NEON (ARM64), radices 2, 4 and 5.
// The radix kernels keep the FFTPACK variable names so they can be compared with the original.

#include "xr_pffft.h"

#include <cassert>
#include <cmath>
#include <cstdint>
#include <cstdlib>

#if defined(__ARM_NEON) || defined(__aarch64__) || defined(__arm64) || defined(_M_ARM64) || defined(_M_ARM64EC)
// _M_ARM64EC is tested before _M_X64, which MSVC also defines for ARM64EC.
#define XR_PFFFT_SIMD_NEON
#elif defined(__x86_64__) || defined(__SSE__) || defined(_M_X64) || (defined(_M_IX86_FP) && _M_IX86_FP >= 1)
#define XR_PFFFT_SIMD_SSE
#else
#error "xr_pffft needs SSE or NEON"
#endif

#if defined(XR_PFFFT_SIMD_SSE)
#include <xmmintrin.h>
#elif defined(XR_PFFFT_SIMD_NEON)
#include <arm_neon.h>
#endif

namespace XRay::Sound::PFFFT
{
	namespace
	{
		constexpr float Pi = 3.14159265358979323846f;
		constexpr float Sqrt2 = 1.41421356237309504880f;
		constexpr float Sqrt1Div2 = 0.70710678118654752440f;

		// With a 64-byte alignment the buffers are even aligned on cache lines.
		constexpr size_t AlignedMallocAlignment = 64;

		// Max number of integer factors for the decomposition, +2.
		constexpr int IfacMaxSize = 25;

#if defined(XR_PFFFT_SIMD_SSE)
		using V4sf = __m128;
		// 4 floats per SIMD vector: this is hardcoded in the preprocess/finalize functions.
		constexpr int SimdSize = 4;

		inline V4sf VZero()
		{
			return _mm_setzero_ps();
		}

		inline V4sf VMul(V4sf A, V4sf B)
		{
			return _mm_mul_ps(A, B);
		}

		inline V4sf VAdd(V4sf A, V4sf B)
		{
			return _mm_add_ps(A, B);
		}

		inline V4sf VMadd(V4sf A, V4sf B, V4sf C)
		{
			return _mm_add_ps(_mm_mul_ps(A, B), C);
		}

		inline V4sf VSub(V4sf A, V4sf B)
		{
			return _mm_sub_ps(A, B);
		}

		inline V4sf LdPs1(float Value)
		{
			return _mm_set1_ps(Value);
		}

		inline void Interleave2(V4sf In1, V4sf In2, V4sf& Out1, V4sf& Out2)
		{
			V4sf Tmp = _mm_unpacklo_ps(In1, In2);
			Out2 = _mm_unpackhi_ps(In1, In2);
			Out1 = Tmp;
		}

		inline void Uninterleave2(V4sf In1, V4sf In2, V4sf& Out1, V4sf& Out2)
		{
			V4sf Tmp = _mm_shuffle_ps(In1, In2, _MM_SHUFFLE(2, 0, 2, 0));
			Out2 = _mm_shuffle_ps(In1, In2, _MM_SHUFFLE(3, 1, 3, 1));
			Out1 = Tmp;
		}

		inline void VTranspose4(V4sf& X0, V4sf& X1, V4sf& X2, V4sf& X3)
		{
			_MM_TRANSPOSE4_PS(X0, X1, X2, X3);
		}

		inline V4sf VSwapHL(V4sf A, V4sf B)
		{
			return _mm_shuffle_ps(B, A, _MM_SHUFFLE(3, 2, 1, 0));
		}

		inline bool VAligned(const void* Ptr)
		{
			return ((uintptr_t)Ptr & 0xF) == 0;
		}
#elif defined(XR_PFFFT_SIMD_NEON)
		using V4sf = float32x4_t;
		constexpr int SimdSize = 4;

		inline V4sf VZero()
		{
			return vdupq_n_f32(0.0f);
		}

		inline V4sf VMul(V4sf A, V4sf B)
		{
			return vmulq_f32(A, B);
		}

		inline V4sf VAdd(V4sf A, V4sf B)
		{
			return vaddq_f32(A, B);
		}

		inline V4sf VMadd(V4sf A, V4sf B, V4sf C)
		{
			return vmlaq_f32(C, A, B);
		}

		inline V4sf VSub(V4sf A, V4sf B)
		{
			return vsubq_f32(A, B);
		}

		inline V4sf LdPs1(float Value)
		{
			return vdupq_n_f32(Value);
		}

		inline void Interleave2(V4sf In1, V4sf In2, V4sf& Out1, V4sf& Out2)
		{
			float32x4x2_t Tmp = vzipq_f32(In1, In2);
			Out1 = Tmp.val[0];
			Out2 = Tmp.val[1];
		}

		inline void Uninterleave2(V4sf In1, V4sf In2, V4sf& Out1, V4sf& Out2)
		{
			float32x4x2_t Tmp = vuzpq_f32(In1, In2);
			Out1 = Tmp.val[0];
			Out2 = Tmp.val[1];
		}

		inline void VTranspose4(V4sf& X0, V4sf& X1, V4sf& X2, V4sf& X3)
		{
			float32x4x2_t T0 = vzipq_f32(X0, X2);
			float32x4x2_t T1 = vzipq_f32(X1, X3);
			float32x4x2_t U0 = vzipq_f32(T0.val[0], T1.val[0]);
			float32x4x2_t U1 = vzipq_f32(T0.val[1], T1.val[1]);
			X0 = U0.val[0];
			X1 = U0.val[1];
			X2 = U1.val[0];
			X3 = U1.val[1];
		}

		inline V4sf VSwapHL(V4sf A, V4sf B)
		{
			return vcombine_f32(vget_low_f32(B), vget_high_f32(A));
		}

		inline bool VAligned(const void* Ptr)
		{
			return ((uintptr_t)Ptr & 0x3) == 0;
		}
#endif

		// Complex multiplications
		inline void VCplxMul(V4sf& Ar, V4sf& Ai, V4sf Br, V4sf Bi)
		{
			V4sf Tmp = VMul(Ar, Bi);
			Ar = VMul(Ar, Br);
			Ar = VSub(Ar, VMul(Ai, Bi));
			Ai = VMul(Ai, Br);
			Ai = VAdd(Ai, Tmp);
		}

		inline void VCplxMulConj(V4sf& Ar, V4sf& Ai, V4sf Br, V4sf Bi)
		{
			V4sf Tmp = VMul(Ar, Bi);
			Ar = VMul(Ar, Br);
			Ar = VAdd(Ar, VMul(Ai, Bi));
			Ai = VMul(Ai, Br);
			Ai = VSub(Ai, Tmp);
		}

		// Multiplies a scalar with a vector
		inline V4sf SVMul(float F, V4sf V)
		{
			return VMul(LdPs1(F), V);
		}

		union V4sfUnion
		{
			V4sf V;
			float F[4];
		};

		void Radf2(int ido, int l1, const V4sf* __restrict cc, V4sf* __restrict ch, const float* wa1)
		{
			constexpr float MinusOne = -1.0f;
			int l1ido = l1 * ido;
			for (int k = 0; k < l1ido; k += ido)
			{
				V4sf a = cc[k], b = cc[k + l1ido];
				ch[2 * k] = VAdd(a, b);
				ch[2 * (k + ido) - 1] = VSub(a, b);
			}
			if (ido < 2)
			{
				return;
			}
			if (ido != 2)
			{
				for (int k = 0; k < l1ido; k += ido)
				{
					for (int i = 2; i < ido; i += 2)
					{
						V4sf tr2 = cc[i - 1 + k + l1ido], ti2 = cc[i + k + l1ido];
						V4sf br = cc[i - 1 + k], bi = cc[i + k];
						VCplxMulConj(tr2, ti2, LdPs1(wa1[i - 2]), LdPs1(wa1[i - 1]));
						ch[i + 2 * k] = VAdd(bi, ti2);
						ch[2 * (k + ido) - i] = VSub(ti2, bi);
						ch[i - 1 + 2 * k] = VAdd(br, tr2);
						ch[2 * (k + ido) - i - 1] = VSub(br, tr2);
					}
				}
				if (ido % 2 == 1)
				{
					return;
				}
			}
			for (int k = 0; k < l1ido; k += ido)
			{
				ch[2 * k + ido] = SVMul(MinusOne, cc[ido - 1 + k + l1ido]);
				ch[2 * k + ido - 1] = cc[k + ido - 1];
			}
		}

		void Radb2(int ido, int l1, const V4sf* cc, V4sf* ch, const float* wa1)
		{
			constexpr float MinusTwo = -2.0f;
			int l1ido = l1 * ido;
			V4sf a, b, c, d, tr2, ti2;
			for (int k = 0; k < l1ido; k += ido)
			{
				a = cc[2 * k];
				b = cc[2 * (k + ido) - 1];
				ch[k] = VAdd(a, b);
				ch[k + l1ido] = VSub(a, b);
			}
			if (ido < 2)
			{
				return;
			}
			if (ido != 2)
			{
				for (int k = 0; k < l1ido; k += ido)
				{
					for (int i = 2; i < ido; i += 2)
					{
						a = cc[i - 1 + 2 * k];
						b = cc[2 * (k + ido) - i - 1];
						c = cc[i + 0 + 2 * k];
						d = cc[2 * (k + ido) - i + 0];
						ch[i - 1 + k] = VAdd(a, b);
						tr2 = VSub(a, b);
						ch[i + 0 + k] = VSub(c, d);
						ti2 = VAdd(c, d);
						VCplxMul(tr2, ti2, LdPs1(wa1[i - 2]), LdPs1(wa1[i - 1]));
						ch[i - 1 + k + l1ido] = tr2;
						ch[i + 0 + k + l1ido] = ti2;
					}
				}
				if (ido % 2 == 1)
				{
					return;
				}
			}
			for (int k = 0; k < l1ido; k += ido)
			{
				a = cc[2 * k + ido - 1];
				b = cc[2 * k + ido];
				ch[k + ido - 1] = VAdd(a, a);
				ch[k + ido - 1 + l1ido] = SVMul(MinusTwo, b);
			}
		}

		void Radf4(int ido, int l1, const V4sf* __restrict cc, V4sf* __restrict ch, const float* __restrict wa1, const float* __restrict wa2, const float* __restrict wa3)
		{
			constexpr float minus_hsqt2 = -0.7071067811865475f;
			int l1ido = l1 * ido;
			{
				const V4sf* __restrict cc_ = cc;
				const V4sf* __restrict cc_end = cc + l1ido;
				V4sf* __restrict ch_ = ch;
				while (cc < cc_end)
				{
					// This loop represents between 25% and 40% of total Radf4 cost!
					V4sf a0 = cc[0], a1 = cc[l1ido];
					V4sf a2 = cc[2 * l1ido], a3 = cc[3 * l1ido];
					V4sf tr1 = VAdd(a1, a3);
					V4sf tr2 = VAdd(a0, a2);
					ch[2 * ido - 1] = VSub(a0, a2);
					ch[2 * ido] = VSub(a3, a1);
					ch[0] = VAdd(tr1, tr2);
					ch[4 * ido - 1] = VSub(tr2, tr1);
					cc += ido;
					ch += 4 * ido;
				}
				cc = cc_;
				ch = ch_;
			}
			if (ido < 2)
			{
				return;
			}
			if (ido != 2)
			{
				for (int k = 0; k < l1ido; k += ido)
				{
					const V4sf* __restrict pc = cc + 1 + k;
					for (int i = 2; i < ido; i += 2, pc += 2)
					{
						int ic = ido - i;
						V4sf wr, wi, cr2, ci2, cr3, ci3, cr4, ci4;
						V4sf tr1, ti1, tr2, ti2, tr3, ti3, tr4, ti4;

						cr2 = pc[1 * l1ido + 0];
						ci2 = pc[1 * l1ido + 1];
						wr = LdPs1(wa1[i - 2]);
						wi = LdPs1(wa1[i - 1]);
						VCplxMulConj(cr2, ci2, wr, wi);

						cr3 = pc[2 * l1ido + 0];
						ci3 = pc[2 * l1ido + 1];
						wr = LdPs1(wa2[i - 2]);
						wi = LdPs1(wa2[i - 1]);
						VCplxMulConj(cr3, ci3, wr, wi);

						cr4 = pc[3 * l1ido];
						ci4 = pc[3 * l1ido + 1];
						wr = LdPs1(wa3[i - 2]);
						wi = LdPs1(wa3[i - 1]);
						VCplxMulConj(cr4, ci4, wr, wi);

						tr1 = VAdd(cr2, cr4);
						tr4 = VSub(cr4, cr2);
						tr2 = VAdd(pc[0], cr3);
						tr3 = VSub(pc[0], cr3);
						ch[i - 1 + 4 * k] = VAdd(tr1, tr2);
						ch[ic - 1 + 4 * k + 3 * ido] = VSub(tr2, tr1);
						ti1 = VAdd(ci2, ci4);
						ti4 = VSub(ci2, ci4);
						ch[i - 1 + 4 * k + 2 * ido] = VAdd(ti4, tr3);
						ch[ic - 1 + 4 * k + 1 * ido] = VSub(tr3, ti4);
						ti2 = VAdd(pc[1], ci3);
						ti3 = VSub(pc[1], ci3);
						ch[i + 4 * k] = VAdd(ti1, ti2);
						ch[ic + 4 * k + 3 * ido] = VSub(ti1, ti2);
						ch[i + 4 * k + 2 * ido] = VAdd(tr4, ti3);
						ch[ic + 4 * k + 1 * ido] = VSub(tr4, ti3);
					}
				}
				if (ido % 2 == 1)
				{
					return;
				}
			}
			for (int k = 0; k < l1ido; k += ido)
			{
				V4sf a = cc[ido - 1 + k + l1ido], b = cc[ido - 1 + k + 3 * l1ido];
				V4sf c = cc[ido - 1 + k], d = cc[ido - 1 + k + 2 * l1ido];
				V4sf ti1 = SVMul(minus_hsqt2, VAdd(a, b));
				V4sf tr1 = SVMul(minus_hsqt2, VSub(b, a));
				ch[ido - 1 + 4 * k] = VAdd(tr1, c);
				ch[ido - 1 + 4 * k + 2 * ido] = VSub(c, tr1);
				ch[4 * k + 1 * ido] = VSub(ti1, d);
				ch[4 * k + 3 * ido] = VAdd(ti1, d);
			}
		}

		void Radb4(int ido, int l1, const V4sf* __restrict cc, V4sf* __restrict ch, const float* __restrict wa1, const float* __restrict wa2, const float* __restrict wa3)
		{
			constexpr float minus_sqrt2 = -1.414213562373095f;
			constexpr float two = 2.0f;
			int l1ido = l1 * ido;
			V4sf ci2, ci3, ci4, cr2, cr3, cr4, ti1, ti2, ti3, ti4, tr1, tr2, tr3, tr4;
			{
				const V4sf* __restrict cc_ = cc;
				const V4sf* __restrict ch_end = ch + l1ido;
				V4sf* ch_ = ch;
				while (ch < ch_end)
				{
					V4sf a = cc[0], b = cc[4 * ido - 1];
					V4sf c = cc[2 * ido], d = cc[2 * ido - 1];
					tr3 = SVMul(two, d);
					tr2 = VAdd(a, b);
					tr1 = VSub(a, b);
					tr4 = SVMul(two, c);
					ch[0 * l1ido] = VAdd(tr2, tr3);
					ch[2 * l1ido] = VSub(tr2, tr3);
					ch[1 * l1ido] = VSub(tr1, tr4);
					ch[3 * l1ido] = VAdd(tr1, tr4);

					cc += 4 * ido;
					ch += ido;
				}
				cc = cc_;
				ch = ch_;
			}
			if (ido < 2)
			{
				return;
			}
			if (ido != 2)
			{
				for (int k = 0; k < l1ido; k += ido)
				{
					const V4sf* __restrict pc = cc - 1 + 4 * k;
					V4sf* __restrict ph = ch + k + 1;
					for (int i = 2; i < ido; i += 2)
					{
						tr1 = VSub(pc[i], pc[4 * ido - i]);
						tr2 = VAdd(pc[i], pc[4 * ido - i]);
						ti4 = VSub(pc[2 * ido + i], pc[2 * ido - i]);
						tr3 = VAdd(pc[2 * ido + i], pc[2 * ido - i]);
						ph[0] = VAdd(tr2, tr3);
						cr3 = VSub(tr2, tr3);

						ti3 = VSub(pc[2 * ido + i + 1], pc[2 * ido - i + 1]);
						tr4 = VAdd(pc[2 * ido + i + 1], pc[2 * ido - i + 1]);
						cr2 = VSub(tr1, tr4);
						cr4 = VAdd(tr1, tr4);

						ti1 = VAdd(pc[i + 1], pc[4 * ido - i + 1]);
						ti2 = VSub(pc[i + 1], pc[4 * ido - i + 1]);

						ph[1] = VAdd(ti2, ti3);
						ph += l1ido;
						ci3 = VSub(ti2, ti3);
						ci2 = VAdd(ti1, ti4);
						ci4 = VSub(ti1, ti4);
						VCplxMul(cr2, ci2, LdPs1(wa1[i - 2]), LdPs1(wa1[i - 1]));
						ph[0] = cr2;
						ph[1] = ci2;
						ph += l1ido;
						VCplxMul(cr3, ci3, LdPs1(wa2[i - 2]), LdPs1(wa2[i - 1]));
						ph[0] = cr3;
						ph[1] = ci3;
						ph += l1ido;
						VCplxMul(cr4, ci4, LdPs1(wa3[i - 2]), LdPs1(wa3[i - 1]));
						ph[0] = cr4;
						ph[1] = ci4;
						ph = ph - 3 * l1ido + 2;
					}
				}
				if (ido % 2 == 1)
				{
					return;
				}
			}
			for (int k = 0; k < l1ido; k += ido)
			{
				int i0 = 4 * k + ido;
				V4sf c = cc[i0 - 1], d = cc[i0 + 2 * ido - 1];
				V4sf a = cc[i0 + 0], b = cc[i0 + 2 * ido + 0];
				tr1 = VSub(c, d);
				tr2 = VAdd(c, d);
				ti1 = VAdd(b, a);
				ti2 = VSub(b, a);
				ch[ido - 1 + k + 0 * l1ido] = VAdd(tr2, tr2);
				ch[ido - 1 + k + 1 * l1ido] = SVMul(minus_sqrt2, VSub(ti1, tr1));
				ch[ido - 1 + k + 2 * l1ido] = VAdd(ti2, ti2);
				ch[ido - 1 + k + 3 * l1ido] = SVMul(minus_sqrt2, VAdd(ti1, tr1));
			}
		}

		void Radf5(int ido, int l1, const V4sf* __restrict cc, V4sf* __restrict ch, const float* wa1, const float* wa2, const float* wa3, const float* wa4)
		{
			constexpr float tr11 = .309016994374947f;
			constexpr float ti11 = .951056516295154f;
			constexpr float tr12 = -.809016994374947f;
			constexpr float ti12 = .587785252292473f;

			V4sf ci2, di2, ci4, ci5, di3, di4, di5, ci3, cr2, cr3, dr2, dr3, dr4, dr5, cr5, cr4, ti2, ti3, ti5, ti4, tr2, tr3, tr4, tr5;

			// FFTPACK 1-based indexing, without moving the pointers out of their arrays.
			auto cc_ref = [&](int a_1, int a_2, int a_3) -> const V4sf& { return cc[((a_3 - 1) * l1 + (a_2 - 1)) * ido + (a_1 - 1)]; };
			auto ch_ref = [&](int a_1, int a_2, int a_3) -> V4sf& { return ch[((a_3 - 1) * 5 + (a_2 - 1)) * ido + (a_1 - 1)]; };

			for (int k = 1; k <= l1; ++k)
			{
				cr2 = VAdd(cc_ref(1, k, 5), cc_ref(1, k, 2));
				ci5 = VSub(cc_ref(1, k, 5), cc_ref(1, k, 2));
				cr3 = VAdd(cc_ref(1, k, 4), cc_ref(1, k, 3));
				ci4 = VSub(cc_ref(1, k, 4), cc_ref(1, k, 3));
				ch_ref(1, 1, k) = VAdd(cc_ref(1, k, 1), VAdd(cr2, cr3));
				ch_ref(ido, 2, k) = VAdd(cc_ref(1, k, 1), VAdd(SVMul(tr11, cr2), SVMul(tr12, cr3)));
				ch_ref(1, 3, k) = VAdd(SVMul(ti11, ci5), SVMul(ti12, ci4));
				ch_ref(ido, 4, k) = VAdd(cc_ref(1, k, 1), VAdd(SVMul(tr12, cr2), SVMul(tr11, cr3)));
				ch_ref(1, 5, k) = VSub(SVMul(ti12, ci5), SVMul(ti11, ci4));
			}
			if (ido == 1)
			{
				return;
			}
			int idp2 = ido + 2;
			for (int k = 1; k <= l1; ++k)
			{
				for (int i = 3; i <= ido; i += 2)
				{
					int ic = idp2 - i;
					dr2 = LdPs1(wa1[i - 3]);
					di2 = LdPs1(wa1[i - 2]);
					dr3 = LdPs1(wa2[i - 3]);
					di3 = LdPs1(wa2[i - 2]);
					dr4 = LdPs1(wa3[i - 3]);
					di4 = LdPs1(wa3[i - 2]);
					dr5 = LdPs1(wa4[i - 3]);
					di5 = LdPs1(wa4[i - 2]);
					VCplxMulConj(dr2, di2, cc_ref(i - 1, k, 2), cc_ref(i, k, 2));
					VCplxMulConj(dr3, di3, cc_ref(i - 1, k, 3), cc_ref(i, k, 3));
					VCplxMulConj(dr4, di4, cc_ref(i - 1, k, 4), cc_ref(i, k, 4));
					VCplxMulConj(dr5, di5, cc_ref(i - 1, k, 5), cc_ref(i, k, 5));
					cr2 = VAdd(dr2, dr5);
					ci5 = VSub(dr5, dr2);
					cr5 = VSub(di2, di5);
					ci2 = VAdd(di2, di5);
					cr3 = VAdd(dr3, dr4);
					ci4 = VSub(dr4, dr3);
					cr4 = VSub(di3, di4);
					ci3 = VAdd(di3, di4);
					ch_ref(i - 1, 1, k) = VAdd(cc_ref(i - 1, k, 1), VAdd(cr2, cr3));
					ch_ref(i, 1, k) = VSub(cc_ref(i, k, 1), VAdd(ci2, ci3));
					tr2 = VAdd(cc_ref(i - 1, k, 1), VAdd(SVMul(tr11, cr2), SVMul(tr12, cr3)));
					ti2 = VSub(cc_ref(i, k, 1), VAdd(SVMul(tr11, ci2), SVMul(tr12, ci3)));
					tr3 = VAdd(cc_ref(i - 1, k, 1), VAdd(SVMul(tr12, cr2), SVMul(tr11, cr3)));
					ti3 = VSub(cc_ref(i, k, 1), VAdd(SVMul(tr12, ci2), SVMul(tr11, ci3)));
					tr5 = VAdd(SVMul(ti11, cr5), SVMul(ti12, cr4));
					ti5 = VAdd(SVMul(ti11, ci5), SVMul(ti12, ci4));
					tr4 = VSub(SVMul(ti12, cr5), SVMul(ti11, cr4));
					ti4 = VSub(SVMul(ti12, ci5), SVMul(ti11, ci4));
					ch_ref(i - 1, 3, k) = VSub(tr2, tr5);
					ch_ref(ic - 1, 2, k) = VAdd(tr2, tr5);
					ch_ref(i, 3, k) = VAdd(ti2, ti5);
					ch_ref(ic, 2, k) = VSub(ti5, ti2);
					ch_ref(i - 1, 5, k) = VSub(tr3, tr4);
					ch_ref(ic - 1, 4, k) = VAdd(tr3, tr4);
					ch_ref(i, 5, k) = VAdd(ti3, ti4);
					ch_ref(ic, 4, k) = VSub(ti4, ti3);
				}
			}
		}

		void Radb5(int ido, int l1, const V4sf* __restrict cc, V4sf* __restrict ch, const float* wa1, const float* wa2, const float* wa3, const float* wa4)
		{
			constexpr float tr11 = .309016994374947f;
			constexpr float ti11 = .951056516295154f;
			constexpr float tr12 = -.809016994374947f;
			constexpr float ti12 = .587785252292473f;

			V4sf ci2, ci3, ci4, ci5, di3, di4, di5, di2, cr2, cr3, cr5, cr4, ti2, ti3, ti4, ti5, dr3, dr4, dr5, dr2, tr2, tr3, tr4, tr5;

			// FFTPACK 1-based indexing, without moving the pointers out of their arrays.
			auto cc_ref = [&](int a_1, int a_2, int a_3) -> const V4sf& { return cc[((a_3 - 1) * 5 + (a_2 - 1)) * ido + (a_1 - 1)]; };
			auto ch_ref = [&](int a_1, int a_2, int a_3) -> V4sf& { return ch[((a_3 - 1) * l1 + (a_2 - 1)) * ido + (a_1 - 1)]; };

			for (int k = 1; k <= l1; ++k)
			{
				ti5 = VAdd(cc_ref(1, 3, k), cc_ref(1, 3, k));
				ti4 = VAdd(cc_ref(1, 5, k), cc_ref(1, 5, k));
				tr2 = VAdd(cc_ref(ido, 2, k), cc_ref(ido, 2, k));
				tr3 = VAdd(cc_ref(ido, 4, k), cc_ref(ido, 4, k));
				ch_ref(1, k, 1) = VAdd(cc_ref(1, 1, k), VAdd(tr2, tr3));
				cr2 = VAdd(cc_ref(1, 1, k), VAdd(SVMul(tr11, tr2), SVMul(tr12, tr3)));
				cr3 = VAdd(cc_ref(1, 1, k), VAdd(SVMul(tr12, tr2), SVMul(tr11, tr3)));
				ci5 = VAdd(SVMul(ti11, ti5), SVMul(ti12, ti4));
				ci4 = VSub(SVMul(ti12, ti5), SVMul(ti11, ti4));
				ch_ref(1, k, 2) = VSub(cr2, ci5);
				ch_ref(1, k, 3) = VSub(cr3, ci4);
				ch_ref(1, k, 4) = VAdd(cr3, ci4);
				ch_ref(1, k, 5) = VAdd(cr2, ci5);
			}
			if (ido == 1)
			{
				return;
			}
			int idp2 = ido + 2;
			for (int k = 1; k <= l1; ++k)
			{
				for (int i = 3; i <= ido; i += 2)
				{
					int ic = idp2 - i;
					ti5 = VAdd(cc_ref(i, 3, k), cc_ref(ic, 2, k));
					ti2 = VSub(cc_ref(i, 3, k), cc_ref(ic, 2, k));
					ti4 = VAdd(cc_ref(i, 5, k), cc_ref(ic, 4, k));
					ti3 = VSub(cc_ref(i, 5, k), cc_ref(ic, 4, k));
					tr5 = VSub(cc_ref(i - 1, 3, k), cc_ref(ic - 1, 2, k));
					tr2 = VAdd(cc_ref(i - 1, 3, k), cc_ref(ic - 1, 2, k));
					tr4 = VSub(cc_ref(i - 1, 5, k), cc_ref(ic - 1, 4, k));
					tr3 = VAdd(cc_ref(i - 1, 5, k), cc_ref(ic - 1, 4, k));
					ch_ref(i - 1, k, 1) = VAdd(cc_ref(i - 1, 1, k), VAdd(tr2, tr3));
					ch_ref(i, k, 1) = VAdd(cc_ref(i, 1, k), VAdd(ti2, ti3));
					cr2 = VAdd(cc_ref(i - 1, 1, k), VAdd(SVMul(tr11, tr2), SVMul(tr12, tr3)));
					ci2 = VAdd(cc_ref(i, 1, k), VAdd(SVMul(tr11, ti2), SVMul(tr12, ti3)));
					cr3 = VAdd(cc_ref(i - 1, 1, k), VAdd(SVMul(tr12, tr2), SVMul(tr11, tr3)));
					ci3 = VAdd(cc_ref(i, 1, k), VAdd(SVMul(tr12, ti2), SVMul(tr11, ti3)));
					cr5 = VAdd(SVMul(ti11, tr5), SVMul(ti12, tr4));
					ci5 = VAdd(SVMul(ti11, ti5), SVMul(ti12, ti4));
					cr4 = VSub(SVMul(ti12, tr5), SVMul(ti11, tr4));
					ci4 = VSub(SVMul(ti12, ti5), SVMul(ti11, ti4));
					dr3 = VSub(cr3, ci4);
					dr4 = VAdd(cr3, ci4);
					di3 = VAdd(ci3, cr4);
					di4 = VSub(ci3, cr4);
					dr5 = VAdd(cr2, ci5);
					dr2 = VSub(cr2, ci5);
					di5 = VSub(ci2, cr5);
					di2 = VAdd(ci2, cr5);
					VCplxMul(dr2, di2, LdPs1(wa1[i - 3]), LdPs1(wa1[i - 2]));
					VCplxMul(dr3, di3, LdPs1(wa2[i - 3]), LdPs1(wa2[i - 2]));
					VCplxMul(dr4, di4, LdPs1(wa3[i - 3]), LdPs1(wa3[i - 2]));
					VCplxMul(dr5, di5, LdPs1(wa4[i - 3]), LdPs1(wa4[i - 2]));

					ch_ref(i - 1, k, 2) = dr2;
					ch_ref(i, k, 2) = di2;
					ch_ref(i - 1, k, 3) = dr3;
					ch_ref(i, k, 3) = di3;
					ch_ref(i - 1, k, 4) = dr4;
					ch_ref(i, k, 4) = di4;
					ch_ref(i - 1, k, 5) = dr5;
					ch_ref(i, k, 5) = di5;
				}
			}
		}

		// Returns the buffer that holds the result: work1 or work2.
		const V4sf* RfftF1(int n, const V4sf* input_readonly, V4sf* work1, V4sf* work2, const float* wa, const int* ifac)
		{
			const V4sf* in = input_readonly;
			V4sf* out = (in == work2 ? work1 : work2);
			int nf = ifac[1];
			int l2 = n;
			int iw = n - 1;
			assert(in != out && work1 != work2);
			for (int k1 = 1; k1 <= nf; ++k1)
			{
				int kh = nf - k1;
				int ip = ifac[kh + 2];
				int l1 = l2 / ip;
				int ido = n / l2;
				iw -= (ip - 1) * ido;
				switch (ip)
				{
				case 5:
				{
					int ix2 = iw + ido;
					int ix3 = ix2 + ido;
					int ix4 = ix3 + ido;
					Radf5(ido, l1, in, out, &wa[iw], &wa[ix2], &wa[ix3], &wa[ix4]);
				}
				break;
				case 4:
				{
					int ix2 = iw + ido;
					int ix3 = ix2 + ido;
					Radf4(ido, l1, in, out, &wa[iw], &wa[ix2], &wa[ix3]);
				}
				break;
				case 2:
					Radf2(ido, l1, in, out, &wa[iw]);
					break;
				default:
					assert(false);
					break;
				}
				l2 = l1;
				if (out == work2)
				{
					out = work1;
					in = work2;
				}
				else
				{
					out = work2;
					in = work1;
				}
			}
			return in;
		}

		// Returns the buffer that holds the result: work1 or work2.
		const V4sf* RfftB1(int n, const V4sf* input_readonly, V4sf* work1, V4sf* work2, const float* wa, const int* ifac)
		{
			const V4sf* in = input_readonly;
			V4sf* out = (in == work2 ? work1 : work2);
			int nf = ifac[1];
			int l1 = 1;
			int iw = 0;
			assert(in != out);
			for (int k1 = 1; k1 <= nf; k1++)
			{
				int ip = ifac[k1 + 1];
				int l2 = ip * l1;
				int ido = n / l2;
				switch (ip)
				{
				case 5:
				{
					int ix2 = iw + ido;
					int ix3 = ix2 + ido;
					int ix4 = ix3 + ido;
					Radb5(ido, l1, in, out, &wa[iw], &wa[ix2], &wa[ix3], &wa[ix4]);
				}
				break;
				case 4:
				{
					int ix2 = iw + ido;
					int ix3 = ix2 + ido;
					Radb4(ido, l1, in, out, &wa[iw], &wa[ix2], &wa[ix3]);
				}
				break;
				case 2:
					Radb2(ido, l1, in, out, &wa[iw]);
					break;
				default:
					assert(false);
					break;
				}
				l1 = l2;
				iw += (ip - 1) * ido;

				if (out == work2)
				{
					out = work1;
					in = work2;
				}
				else
				{
					out = work2;
					in = work1;
				}
			}
			return in;
		}

		// Returns false when n has a prime factor other than 2 or 5 or too many factors.
		bool Decompose(int n, int* ifac, const int* ntryh)
		{
			int nl = n, nf = 0;
			for (int j = 0; ntryh[j]; ++j)
			{
				int ntry = ntryh[j];
				while (nl != 1)
				{
					int nq = nl / ntry;
					int nr = nl - ntry * nq;
					if (nr != 0)
					{
						break;
					}
					if (2 + nf >= IfacMaxSize)
					{
						return false;
					}
					ifac[2 + nf++] = ntry;
					nl = nq;
					if (ntry == 2 && nf != 1)
					{
						for (int i = 2; i <= nf; ++i)
						{
							int ib = nf - i + 2;
							ifac[ib + 1] = ifac[ib];
						}
						ifac[2] = 2;
					}
				}
			}
			ifac[0] = n;
			ifac[1] = nf;
			return nl == 1;
		}

		bool Rffti1(int n, float* wa, int* ifac)
		{
			static const int ntryh[] = {4, 2, 5, 0};

			if (!Decompose(n, ifac, ntryh))
			{
				return false;
			}
			int nf = ifac[1];
			float argh = (2 * Pi) / n;
			int is = 0;
			int nfm1 = nf - 1;
			int l1 = 1;
			for (int k1 = 1; k1 <= nfm1; k1++)
			{
				int ip = ifac[k1 + 1];
				int ld = 0;
				int l2 = l1 * ip;
				int ido = n / l2;
				int ipm = ip - 1;
				for (int j = 1; j <= ipm; ++j)
				{
					int i = is, fi = 0;
					ld += l1;
					float argld = ld * argh;
					for (int ii = 3; ii <= ido; ii += 2)
					{
						i += 2;
						fi += 1;
						wa[i - 2] = cosf(fi * argld);
						wa[i - 1] = sinf(fi * argld);
					}
					is += ido;
				}
				l1 = l2;
			}
			return true;
		}
	} // namespace

	struct Setup
	{
		int N = 0;
		// Number of complex SIMD vectors: N / 8.
		int Ncvec = 0;
		// N, number of factors, factors (2, 4 or 5).
		int Ifac[IfacMaxSize] = {};
		// Twiddle coefficients.
		V4sf* Data = nullptr;
		// Points into Data, N / 4 * 3 elements.
		float* E = nullptr;
		// Points into Data, N / 4 elements.
		float* Twiddle = nullptr;
	};

	void* AlignedMalloc(size_t nb_bytes)
	{
		void* p0 = malloc(nb_bytes + AlignedMallocAlignment);
		if (p0 == nullptr)
		{
			return nullptr;
		}
		// The original pointer is stored just before the aligned block.
		void* p = (void*)(((char*)p0 + AlignedMallocAlignment) - (((uintptr_t)p0) & (AlignedMallocAlignment - 1)));
		*((void**)p - 1) = p0;
		return p;
	}

	void AlignedFree(void* p)
	{
		if (p != nullptr)
		{
			free(*((void**)p - 1));
		}
	}

	Setup* CreateSetup(int N)
	{
		// The real FFT size must be a multiple of 32: the finalize/preprocess steps work on 4x4 blocks.
		// Higher values than 2^26 overflow the int arithmetic.
		if (N <= 0 || N > (1 << 26) || (N % (2 * SimdSize * SimdSize)) != 0)
		{
			return nullptr;
		}

		Setup* s = new Setup();
		s->N = N;
		s->Ncvec = (N / 2) / SimdSize;
		s->Data = (V4sf*)AlignedMalloc(2 * (size_t)s->Ncvec * sizeof(V4sf));
		if (s->Data == nullptr)
		{
			delete s;
			return nullptr;
		}
		s->E = (float*)s->Data;
		s->Twiddle = (float*)(s->Data + (2 * s->Ncvec * (SimdSize - 1)) / SimdSize);

		for (int k = 0; k < s->Ncvec; ++k)
		{
			int i = k / SimdSize;
			int j = k % SimdSize;
			for (int m = 0; m < SimdSize - 1; ++m)
			{
				float A = -2 * Pi * (m + 1) * k / N;
				s->E[(2 * (i * 3 + m) + 0) * SimdSize + j] = cosf(A);
				s->E[(2 * (i * 3 + m) + 1) * SimdSize + j] = sinf(A);
			}
		}

		if (!Rffti1(N / SimdSize, s->Twiddle, s->Ifac))
		{
			DestroySetup(s);
			return nullptr;
		}

		return s;
	}

	void DestroySetup(Setup* s)
	{
		if (s == nullptr)
		{
			return;
		}
		AlignedFree(s->Data);
		delete s;
	}

	namespace
	{
		// [0 0 1 2 3 4 5 6 7 8] -> [0 8 7 6 5 4 3 2 1]
		void ReversedCopy(int N, const V4sf* in, int in_stride, V4sf* out)
		{
			V4sf g0, g1;
			Interleave2(in[0], in[1], g0, g1);
			in += in_stride;

			*--out = VSwapHL(g0, g1); // [g0l, g0h], [g1l g1h] -> [g1l, g0h]
			for (int k = 1; k < N; ++k)
			{
				V4sf h0, h1;
				Interleave2(in[0], in[1], h0, h1);
				in += in_stride;
				*--out = VSwapHL(g1, h0);
				*--out = VSwapHL(h0, h1);
				g1 = h1;
			}
			*--out = VSwapHL(g1, g0);
		}

		void UnreversedCopy(int N, const V4sf* in, V4sf* out, int out_stride)
		{
			V4sf g0, g1, h0, h1;
			g0 = g1 = in[0];
			++in;
			for (int k = 1; k < N; ++k)
			{
				h0 = *in++;
				h1 = *in++;
				g1 = VSwapHL(g1, h0);
				h0 = VSwapHL(h0, h1);
				Uninterleave2(h0, g1, out[0], out[1]);
				out += out_stride;
				g1 = h1;
			}
			h0 = *in++;
			h1 = g0;
			g1 = VSwapHL(g1, h0);
			h0 = VSwapHL(h0, h1);
			Uninterleave2(h0, g1, out[0], out[1]);
		}

		void ZReorder(const Setup* setup, const float* in, float* out, Direction direction)
		{
			int N = setup->N;
			const V4sf* vin = (const V4sf*)in;
			V4sf* vout = (V4sf*)out;
			assert(in != out);
			int dk = N / 32;
			if (direction == Direction::Forward)
			{
				for (int k = 0; k < dk; ++k)
				{
					Interleave2(vin[k * 8 + 0], vin[k * 8 + 1], vout[2 * (0 * dk + k) + 0], vout[2 * (0 * dk + k) + 1]);
					Interleave2(vin[k * 8 + 4], vin[k * 8 + 5], vout[2 * (2 * dk + k) + 0], vout[2 * (2 * dk + k) + 1]);
				}
				ReversedCopy(dk, vin + 2, 8, (V4sf*)(out + N / 2));
				ReversedCopy(dk, vin + 6, 8, (V4sf*)(out + N));
			}
			else
			{
				for (int k = 0; k < dk; ++k)
				{
					Uninterleave2(vin[2 * (0 * dk + k) + 0], vin[2 * (0 * dk + k) + 1], vout[k * 8 + 0], vout[k * 8 + 1]);
					Uninterleave2(vin[2 * (2 * dk + k) + 0], vin[2 * (2 * dk + k) + 1], vout[k * 8 + 4], vout[k * 8 + 5]);
				}
				UnreversedCopy(dk, (const V4sf*)(in + N / 4), (V4sf*)(out + N - 6 * SimdSize), -8);
				UnreversedCopy(dk, (const V4sf*)(in + 3 * N / 4), (V4sf*)(out + N - 2 * SimdSize), -8);
			}
		}

		inline void RealFinalize4x4(const V4sf* in0, const V4sf* in1, const V4sf* in, const V4sf* e, V4sf* out)
		{
			V4sf r0, i0, r1, i1, r2, i2, r3, i3;
			V4sf sr0, dr0, sr1, dr1, si0, di0, si1, di1;
			r0 = *in0;
			i0 = *in1;
			r1 = *in++;
			i1 = *in++;
			r2 = *in++;
			i2 = *in++;
			r3 = *in++;
			i3 = *in++;
			VTranspose4(r0, r1, r2, r3);
			VTranspose4(i0, i1, i2, i3);

			/*
			  transformation for each column is:

			  [1   1   1   1   0   0   0   0]   [r0]
			  [1   0  -1   0   0  -1   0   1]   [r1]
			  [1   0  -1   0   0   1   0  -1]   [r2]
			  [1  -1   1  -1   0   0   0   0]   [r3]
			  [0   0   0   0   1   1   1   1] * [i0]
			  [0  -1   0   1  -1   0   1   0]   [i1]
			  [0  -1   0   1   1   0  -1   0]   [i2]
			  [0   0   0   0  -1   1  -1   1]   [i3]
			*/

			VCplxMul(r1, i1, e[0], e[1]);
			VCplxMul(r2, i2, e[2], e[3]);
			VCplxMul(r3, i3, e[4], e[5]);

			sr0 = VAdd(r0, r2);
			dr0 = VSub(r0, r2);
			sr1 = VAdd(r1, r3);
			dr1 = VSub(r3, r1);
			si0 = VAdd(i0, i2);
			di0 = VSub(i0, i2);
			si1 = VAdd(i1, i3);
			di1 = VSub(i3, i1);

			r0 = VAdd(sr0, sr1);
			r3 = VSub(sr0, sr1);
			i0 = VAdd(si0, si1);
			i3 = VSub(si1, si0);
			r1 = VAdd(dr0, di1);
			r2 = VSub(dr0, di1);
			i1 = VSub(dr1, di0);
			i2 = VAdd(dr1, di0);

			*out++ = r0;
			*out++ = i0;
			*out++ = r1;
			*out++ = i1;
			*out++ = r2;
			*out++ = i2;
			*out++ = r3;
			*out++ = i3;
		}

		void RealFinalize(int Ncvec, const V4sf* in, V4sf* out, const V4sf* e)
		{
			// Number of 4x4 matrix blocks
			int dk = Ncvec / SimdSize;
			// fftpack order is f0r f1r f1i f2r f2i ... f(n-1)r f(n-1)i f(n)r

			V4sfUnion cr, ci;
			V4sfUnion* uout = (V4sfUnion*)out;
			V4sf save = in[7], zero = VZero();
			float xr0, xi0, xr1, xi1, xr2, xi2, xr3, xi3;
			constexpr float s = Sqrt1Div2;

			cr.V = in[0];
			ci.V = in[Ncvec * 2 - 1];
			assert(in != out);
			RealFinalize4x4(&zero, &zero, in + 1, e, out);

			/*
			  [cr0 cr1 cr2 cr3 ci0 ci1 ci2 ci3]

			  [Xr(1)]  ] [1   1   1   1   0   0   0   0]
			  [Xr(N/4) ] [0   0   0   0   1   s   0  -s]
			  [Xr(N/2) ] [1   0  -1   0   0   0   0   0]
			  [Xr(3N/4)] [0   0   0   0   1  -s   0   s]
			  [Xi(1)   ] [1  -1   1  -1   0   0   0   0]
			  [Xi(N/4) ] [0   0   0   0   0  -s  -1  -s]
			  [Xi(N/2) ] [0  -1   0   1   0   0   0   0]
			  [Xi(3N/4)] [0   0   0   0   0  -s   1  -s]
			*/

			xr0 = (cr.F[0] + cr.F[2]) + (cr.F[1] + cr.F[3]);
			uout[0].F[0] = xr0;
			xi0 = (cr.F[0] + cr.F[2]) - (cr.F[1] + cr.F[3]);
			uout[1].F[0] = xi0;
			xr2 = (cr.F[0] - cr.F[2]);
			uout[4].F[0] = xr2;
			xi2 = (cr.F[3] - cr.F[1]);
			uout[5].F[0] = xi2;
			xr1 = ci.F[0] + s * (ci.F[1] - ci.F[3]);
			uout[2].F[0] = xr1;
			xi1 = -ci.F[2] - s * (ci.F[1] + ci.F[3]);
			uout[3].F[0] = xi1;
			xr3 = ci.F[0] - s * (ci.F[1] - ci.F[3]);
			uout[6].F[0] = xr3;
			xi3 = ci.F[2] - s * (ci.F[1] + ci.F[3]);
			uout[7].F[0] = xi3;

			for (int k = 1; k < dk; ++k)
			{
				V4sf save_next = in[8 * k + 7];
				RealFinalize4x4(&save, &in[8 * k + 0], in + 8 * k + 1, e + k * 6, out + k * 8);
				save = save_next;
			}
		}

		inline void RealPreprocess4x4(const V4sf* in, const V4sf* e, V4sf* out, bool first)
		{
			V4sf r0 = in[0], i0 = in[1], r1 = in[2], i1 = in[3], r2 = in[4], i2 = in[5], r3 = in[6], i3 = in[7];
			/*
			  transformation for each column is:

			  [1   1   1   1   0   0   0   0]   [r0]
			  [1   0   0  -1   0  -1  -1   0]   [r1]
			  [1  -1  -1   1   0   0   0   0]   [r2]
			  [1   0   0  -1   0   1   1   0]   [r3]
			  [0   0   0   0   1  -1   1  -1] * [i0]
			  [0  -1   1   0   1   0   0   1]   [i1]
			  [0   0   0   0   1   1  -1  -1]   [i2]
			  [0   1  -1   0   1   0   0   1]   [i3]
			*/

			V4sf sr0 = VAdd(r0, r3), dr0 = VSub(r0, r3);
			V4sf sr1 = VAdd(r1, r2), dr1 = VSub(r1, r2);
			V4sf si0 = VAdd(i0, i3), di0 = VSub(i0, i3);
			V4sf si1 = VAdd(i1, i2), di1 = VSub(i1, i2);

			r0 = VAdd(sr0, sr1);
			r2 = VSub(sr0, sr1);
			r1 = VSub(dr0, si1);
			r3 = VAdd(dr0, si1);
			i0 = VSub(di0, di1);
			i2 = VAdd(di0, di1);
			i1 = VSub(si0, dr1);
			i3 = VAdd(si0, dr1);

			VCplxMulConj(r1, i1, e[0], e[1]);
			VCplxMulConj(r2, i2, e[2], e[3]);
			VCplxMulConj(r3, i3, e[4], e[5]);

			VTranspose4(r0, r1, r2, r3);
			VTranspose4(i0, i1, i2, i3);

			if (!first)
			{
				*out++ = r0;
				*out++ = i0;
			}
			*out++ = r1;
			*out++ = i1;
			*out++ = r2;
			*out++ = i2;
			*out++ = r3;
			*out++ = i3;
		}

		void RealPreprocess(int Ncvec, const V4sf* in, V4sf* out, const V4sf* e)
		{
			// Number of 4x4 matrix blocks
			int dk = Ncvec / SimdSize;
			// fftpack order is f0r f1r f1i f2r f2i ... f(n-1)r f(n-1)i f(n)r

			V4sfUnion Xr, Xi;
			V4sfUnion* uout = (V4sfUnion*)out;
			float cr0, ci0, cr1, ci1, cr2, ci2, cr3, ci3;
			constexpr float s = Sqrt2;
			assert(in != out);
			const float* fin = (const float*)in;
			for (int k = 0; k < 4; ++k)
			{
				Xr.F[k] = fin[8 * k];
				Xi.F[k] = fin[8 * k + 4];
			}

			// Writes only 6 values
			RealPreprocess4x4(in, e, out + 1, true);

			/*
			  [Xr0 Xr1 Xr2 Xr3 Xi0 Xi1 Xi2 Xi3]

			  [cr0] [1   0   2   0   1   0   0   0]
			  [cr1] [1   0   0   0  -1   0  -2   0]
			  [cr2] [1   0  -2   0   1   0   0   0]
			  [cr3] [1   0   0   0  -1   0   2   0]
			  [ci0] [0   2   0   2   0   0   0   0]
			  [ci1] [0   s   0  -s   0  -s   0  -s]
			  [ci2] [0   0   0   0   0  -2   0   2]
			  [ci3] [0  -s   0   s   0  -s   0  -s]
			*/
			for (int k = 1; k < dk; ++k)
			{
				RealPreprocess4x4(in + 8 * k, e + k * 6, out - 1 + k * 8, false);
			}

			cr0 = (Xr.F[0] + Xi.F[0]) + 2 * Xr.F[2];
			uout[0].F[0] = cr0;
			cr1 = (Xr.F[0] - Xi.F[0]) - 2 * Xi.F[2];
			uout[0].F[1] = cr1;
			cr2 = (Xr.F[0] + Xi.F[0]) - 2 * Xr.F[2];
			uout[0].F[2] = cr2;
			cr3 = (Xr.F[0] - Xi.F[0]) + 2 * Xi.F[2];
			uout[0].F[3] = cr3;
			ci0 = 2 * (Xr.F[1] + Xr.F[3]);
			uout[2 * Ncvec - 1].F[0] = ci0;
			ci1 = s * (Xr.F[1] - Xr.F[3]) - s * (Xi.F[1] + Xi.F[3]);
			uout[2 * Ncvec - 1].F[1] = ci1;
			ci2 = 2 * (Xi.F[3] - Xi.F[1]);
			uout[2 * Ncvec - 1].F[2] = ci2;
			ci3 = -s * (Xr.F[1] - Xr.F[3]) - s * (Xi.F[1] + Xi.F[3]);
			uout[2 * Ncvec - 1].F[3] = ci3;
		}

		void TransformInternal(const Setup* setup, const float* finput, float* foutput, V4sf* scratch, Direction direction, bool ordered)
		{
			int Ncvec = setup->Ncvec;
			int nf_odd = (setup->Ifac[1] & 1);

			const V4sf* vinput = (const V4sf*)finput;
			V4sf* voutput = (V4sf*)foutput;
			V4sf* buff[2] = {voutput, scratch};
			int ib = ((nf_odd ^ (ordered ? 1 : 0)) ? 1 : 0);

			assert(scratch != nullptr);
			assert(VAligned(finput) && VAligned(foutput) && VAligned(scratch));

			if (direction == Direction::Forward)
			{
				ib = !ib;
				ib = (RfftF1(Ncvec * 2, vinput, buff[ib], buff[!ib], setup->Twiddle, &setup->Ifac[0]) == buff[0] ? 0 : 1);
				RealFinalize(Ncvec, buff[ib], buff[!ib], (const V4sf*)setup->E);
				if (ordered)
				{
					ZReorder(setup, (const float*)buff[!ib], (float*)buff[ib], Direction::Forward);
				}
				else
				{
					ib = !ib;
				}
			}
			else
			{
				if (vinput == buff[ib])
				{
					// May happen when finput == foutput
					ib = !ib;
				}
				if (ordered)
				{
					ZReorder(setup, (const float*)vinput, (float*)buff[ib], Direction::Backward);
					vinput = buff[ib];
					ib = !ib;
				}
				RealPreprocess(Ncvec, vinput, buff[ib], (const V4sf*)setup->E);
				ib = (RfftB1(Ncvec * 2, buff[ib], buff[0], buff[1], setup->Twiddle, &setup->Ifac[0]) == buff[0] ? 0 : 1);
			}

			if (buff[ib] != voutput)
			{
				// Extra copy required: this should only happen when finput == foutput
				assert(finput == foutput);
				for (int k = 0; k < Ncvec; ++k)
				{
					V4sf a = buff[ib][2 * k], b = buff[ib][2 * k + 1];
					voutput[2 * k] = a;
					voutput[2 * k + 1] = b;
				}
				ib = !ib;
			}
			assert(buff[ib] == voutput);
		}
	} // namespace

	void ZConvolveAccumulate(const Setup* s, const float* a, const float* b, float* ab, float scaling)
	{
		int Ncvec = s->Ncvec;
		const V4sf* va = (const V4sf*)a;
		const V4sf* vb = (const V4sf*)b;
		V4sf* vab = (V4sf*)ab;

		V4sf vscal = LdPs1(scaling);

		assert(VAligned(a) && VAligned(b) && VAligned(ab));
		// The DC and Nyquist terms are real and packed into the first lanes; they are fixed up after the loop.
		float ar0 = a[0];
		float ai0 = a[SimdSize];
		float br0 = b[0];
		float bi0 = b[SimdSize];
		float abr0 = ab[0];
		float abi0 = ab[SimdSize];

		for (int i = 0; i < Ncvec; i += 2)
		{
			V4sf ar, ai, br, bi;
			ar = va[2 * i + 0];
			ai = va[2 * i + 1];
			br = vb[2 * i + 0];
			bi = vb[2 * i + 1];
			VCplxMul(ar, ai, br, bi);
			vab[2 * i + 0] = VMadd(ar, vscal, vab[2 * i + 0]);
			vab[2 * i + 1] = VMadd(ai, vscal, vab[2 * i + 1]);
			ar = va[2 * i + 2];
			ai = va[2 * i + 3];
			br = vb[2 * i + 2];
			bi = vb[2 * i + 3];
			VCplxMul(ar, ai, br, bi);
			vab[2 * i + 2] = VMadd(ar, vscal, vab[2 * i + 2]);
			vab[2 * i + 3] = VMadd(ai, vscal, vab[2 * i + 3]);
		}
		ab[0] = abr0 + ar0 * br0 * scaling;
		ab[SimdSize] = abi0 + ai0 * bi0 * scaling;
	}

	void Transform(const Setup* setup, const float* input, float* output, float* work, Direction direction)
	{
		TransformInternal(setup, input, output, (V4sf*)work, direction, false);
	}

	void TransformOrdered(const Setup* setup, const float* input, float* output, float* work, Direction direction)
	{
		TransformInternal(setup, input, output, (V4sf*)work, direction, true);
	}
} // namespace XRay::Sound::PFFFT
