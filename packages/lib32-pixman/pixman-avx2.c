/*
 * pixman-avx2.c — Production AVX2 backend for Pixman
 *
 * SPDX-License-Identifier: MIT
 *
 * Tuned for modern x86-64 (Intel Raptor Lake / Haswell+ AVX2):
 * - Direct vmovdqu (_mm256_loadu_si256 / _mm256_storeu_si256): zero penalty
 *   when 32-byte aligned on Haswell+/Raptor Lake, no alignment branches.
 * - No software _mm_prefetch spam: hardware stream prefetcher outperforms
 *   per-32B prefetcht0 on sequential scanlines without burning load ports.
 * - Masked 1..7 pixel tails via 32-byte aligned .rodata table (safe against
 *   page-boundary over-reads/writes).
 * - Safe a8 mask tails via stack staging (zero page-boundary over-reads).
 * - Fast 3-instruction a8 mask expansion (vpmovzxbd + 2x vpshufb) matching
 *   in-lane unpack_256_2x256 pixel layout bit-for-bit.
 * - Proper R/B swap in avx2_fetch_x8b8g8r8 (vpshufb + vpor) since Pixman
 *   ITER_NARROW iterators always output PIXMAN_a8r8g8b8.
 * - No `restrict` qualifiers so in-place (src == dst) and overlapping
 *   buffers remain strictly well-defined under ISO C.
 * - Full 32-bit Porter-Duff combiner suite (OVER, OVER_REVERSE, IN,
 *   IN_REVERSE, OUT, OUT_REVERSE, ADD) + hot desktop fast paths
 *   (src_x888_8888, over_8888_8888, over_n_8888, over_n_8_8888,
 *   over_8888_8_8888, over_reverse_n_8888, add_8888_8888, add_n_8_8888),
 *   32bpp avx2_fill, and x8r8g8b8/x8b8g8r8 iterators.
 */

#ifdef HAVE_CONFIG_H
#include <pixman-config.h>
#endif

#include "pixman-private.h"
#include "pixman-combine32.h"
#include "pixman-inlines.h"

#include <immintrin.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>
#include <assert.h>

/* ====================================================================
 *  Constants & static tail masks (1..7 pixels)
 * ==================================================================== */

#define MASK_0080_AVX2 _mm256_set1_epi16 (0x0080)
#define MASK_00FF_AVX2 _mm256_set1_epi16 (0x00FF)
#define MASK_0101_AVX2 _mm256_set1_epi16 (0x0101)

static const int32_t tail_masks_data[8][8] __attribute__((aligned(32))) =
{
    {  0,  0,  0,  0,  0,  0,  0,  0 }, /* [0] unused */
    { -1,  0,  0,  0,  0,  0,  0,  0 }, /* [1] */
    { -1, -1,  0,  0,  0,  0,  0,  0 }, /* [2] */
    { -1, -1, -1,  0,  0,  0,  0,  0 }, /* [3] */
    { -1, -1, -1, -1,  0,  0,  0,  0 }, /* [4] */
    { -1, -1, -1, -1, -1,  0,  0,  0 }, /* [5] */
    { -1, -1, -1, -1, -1, -1,  0,  0 }, /* [6] */
    { -1, -1, -1, -1, -1, -1, -1,  0 }, /* [7] */
};

/* ====================================================================
 *  Memory helpers (aliasing-safe, strict-aliasing-clean, branchless)
 * ==================================================================== */

static force_inline __m256i
load_256 (const uint32_t *src)
{
    return _mm256_loadu_si256 ((const __m256i *)src);
}

static force_inline void
save_256 (uint32_t *dst, __m256i data)
{
    _mm256_storeu_si256 ((__m256i *)dst, data);
}

static force_inline __m256i
load_tail_mask (int n_pixels)
{
    #ifdef DEBUG
    assert (n_pixels >= 1 && n_pixels <= 7);
    #endif
    return _mm256_load_si256 ((const __m256i *)tail_masks_data[n_pixels]);
}

static force_inline __m256i
load_256_partial (const uint32_t *src, int n_pixels)
{
    return _mm256_maskload_epi32 ((const int *)src, load_tail_mask (n_pixels));
}

static force_inline void
save_256_partial (uint32_t *dst, __m256i data, int n_pixels)
{
    _mm256_maskstore_epi32 ((int *)dst, load_tail_mask (n_pixels), data);
}

static force_inline uint64_t
load_mask8_full (const uint8_t *pm)
{
    uint64_t m64;
    memcpy (&m64, pm, sizeof (m64));
    return m64;
}

static force_inline uint64_t
load_mask8_partial (const uint8_t *pm, int n_pixels)
{
    uint8_t mbuf[8] = { 0, 0, 0, 0, 0, 0, 0, 0 };
    uint64_t m64;
    #ifdef DEBUG
    assert (n_pixels >= 1 && n_pixels <= 7);
    #endif
    memcpy (mbuf, pm, (size_t)n_pixels);
    memcpy (&m64, mbuf, sizeof (m64));
    return m64;
}

/* ====================================================================
 *  SIMD pixel math helpers (in-lane; unpack and pack are exact inverses)
 * ==================================================================== */

static force_inline void
unpack_256_2x256 (__m256i src, __m256i *lo, __m256i *hi)
{
    const __m256i zero = _mm256_setzero_si256 ();
    *lo = _mm256_unpacklo_epi8 (src, zero);
    *hi = _mm256_unpackhi_epi8 (src, zero);
}

static force_inline __m256i
pack_2x256_256 (__m256i lo, __m256i hi)
{
    return _mm256_packus_epi16 (lo, hi);
}

static force_inline void
negate_2x256 (__m256i lo, __m256i hi, __m256i *out_lo, __m256i *out_hi)
{
    const __m256i mask = MASK_00FF_AVX2;
    *out_lo = _mm256_xor_si256 (lo, mask);
    *out_hi = _mm256_xor_si256 (hi, mask);
}

static force_inline __m256i
expand_alpha_1x256 (__m256i data)
{
    return _mm256_shufflehi_epi16 (
        _mm256_shufflelo_epi16 (data, _MM_SHUFFLE (3, 3, 3, 3)),
                                   _MM_SHUFFLE (3, 3, 3, 3));
}

static force_inline void
expand_alpha_2x256 (__m256i lo, __m256i hi, __m256i *out_lo, __m256i *out_hi)
{
    *out_lo = expand_alpha_1x256 (lo);
    *out_hi = expand_alpha_1x256 (hi);
}

/*
 * Expand 8 packed a8 mask bytes [m0..m7] into 16-bit vectors matching the
 * in-lane layout of unpack_256_2x256(dst, &dst_lo, &dst_hi):
 *   dst_lo: lane 0 = [P0, P1], lane 1 = [P4, P5]
 *   dst_hi: lane 0 = [P2, P3], lane 1 = [P6, P7]
 */
static force_inline void
expand_mask_a8_2x256 (uint64_t m64, __m256i *m_lo, __m256i *m_hi)
{
    const __m256i shuf_lo = _mm256_setr_epi8 (
        0, -1, 0, -1, 0, -1, 0, -1,   4, -1, 4, -1, 4, -1, 4, -1,
        0, -1, 0, -1, 0, -1, 0, -1,   4, -1, 4, -1, 4, -1, 4, -1);
    const __m256i shuf_hi = _mm256_setr_epi8 (
        8, -1, 8, -1, 8, -1, 8, -1,  12, -1,12, -1,12, -1,12, -1,
        8, -1, 8, -1, 8, -1, 8, -1,  12, -1,12, -1,12, -1,12, -1);
    const __m128i m8  = _mm_loadl_epi64 ((const __m128i *)&m64);
    const __m256i m32 = _mm256_cvtepu8_epi32 (m8);

    *m_lo = _mm256_shuffle_epi8 (m32, shuf_lo);
    *m_hi = _mm256_shuffle_epi8 (m32, shuf_hi);
}

/* Exact DIV_UN8: result = (d * a + 0x80) * 0x0101 >> 16 */
static force_inline void
pix_multiply_2x256 (__m256i d_lo, __m256i d_hi,
                    __m256i a_lo, __m256i a_hi,
                    __m256i *r_lo, __m256i *r_hi)
{
    const __m256i m0080 = MASK_0080_AVX2;
    const __m256i m0101 = MASK_0101_AVX2;
    __m256i lo = _mm256_mullo_epi16 (d_lo, a_lo);
    __m256i hi = _mm256_mullo_epi16 (d_hi, a_hi);

    lo = _mm256_adds_epu16 (lo, m0080);
    hi = _mm256_adds_epu16 (hi, m0080);

    *r_lo = _mm256_mulhi_epu16 (lo, m0101);
    *r_hi = _mm256_mulhi_epu16 (hi, m0101);
}

/* Porter-Duff OVER: result = src + dst * (1 - src_alpha) */
static force_inline void
over_2x256 (__m256i s_lo, __m256i s_hi,
            __m256i a_lo, __m256i a_hi,
            __m256i *d_lo, __m256i *d_hi)
{
    __m256i n_lo, n_hi, p_lo, p_hi;

    negate_2x256 (a_lo, a_hi, &n_lo, &n_hi);
    pix_multiply_2x256 (*d_lo, *d_hi, n_lo, n_hi, &p_lo, &p_hi);

    *d_lo = _mm256_adds_epu8 (s_lo, p_lo);
    *d_hi = _mm256_adds_epu8 (s_hi, p_hi);
}

/* Porter-Duff (src IN mask) OVER dst */
static force_inline void
in_over_2x256 (__m256i s_lo, __m256i s_hi,
               __m256i a_lo, __m256i a_hi,
               __m256i m_lo, __m256i m_hi,
               __m256i *d_lo, __m256i *d_hi)
{
    __m256i sm_lo, sm_hi, am_lo, am_hi;

    pix_multiply_2x256 (s_lo, s_hi, m_lo, m_hi, &sm_lo, &sm_hi);
    pix_multiply_2x256 (a_lo, a_hi, m_lo, m_hi, &am_lo, &am_hi);

    over_2x256 (sm_lo, sm_hi, am_lo, am_hi, d_lo, d_hi);
}

/* ====================================================================
 *  Pixel property checks (full 8-pixel vectors)
 * ==================================================================== */

static force_inline int
is_opaque_256 (__m256i x)
{
    const __m256i ffs = _mm256_set1_epi8 (-1);
    return ((uint32_t)_mm256_movemask_epi8 (_mm256_cmpeq_epi8 (x, ffs))
    & 0x88888888u) == 0x88888888u;
}

static force_inline int
is_zero_256 (__m256i x)
{
    return _mm256_testz_si256 (x, x);
}

static force_inline int
is_transparent_256 (__m256i x)
{
    const __m256i zero = _mm256_setzero_si256 ();
    return ((uint32_t)_mm256_movemask_epi8 (_mm256_cmpeq_epi8 (x, zero))
    & 0x88888888u) == 0x88888888u;
}

static force_inline __m256i
expand_pixel_32_1x256 (uint32_t data)
{
    const __m256i pix = _mm256_set1_epi32 ((int32_t)data);
    return _mm256_unpacklo_epi8 (pix, _mm256_setzero_si256 ());
}

/* ====================================================================
 *  Mask combine helpers (32-bit unified alpha mask)
 * ==================================================================== */

static force_inline __m256i
combine8_full (const uint32_t *ps, const uint32_t *pm)
{
    __m256i src = load_256 (ps);
    __m256i mask, s_lo, s_hi, m_lo, m_hi;

    if (!pm)
        return src;

    mask = load_256 (pm);

    if (is_transparent_256 (mask))
        return _mm256_setzero_si256 ();

    if (is_opaque_256 (mask))
        return src;

    unpack_256_2x256 (src,  &s_lo, &s_hi);
    unpack_256_2x256 (mask, &m_lo, &m_hi);
    expand_alpha_2x256 (m_lo, m_hi, &m_lo, &m_hi);
    pix_multiply_2x256 (s_lo, s_hi, m_lo, m_hi, &s_lo, &s_hi);

    return pack_2x256_256 (s_lo, s_hi);
}

static force_inline __m256i
combine8_partial (const uint32_t *ps, const uint32_t *pm, int n_pixels)
{
    __m256i src = load_256_partial (ps, n_pixels);
    __m256i mask, s_lo, s_hi, m_lo, m_hi;

    if (!pm)
        return src;

    mask = load_256_partial (pm, n_pixels);

    if (is_transparent_256 (mask))
        return _mm256_setzero_si256 ();

    unpack_256_2x256 (src,  &s_lo, &s_hi);
    unpack_256_2x256 (mask, &m_lo, &m_hi);
    expand_alpha_2x256 (m_lo, m_hi, &m_lo, &m_hi);
    pix_multiply_2x256 (s_lo, s_hi, m_lo, m_hi, &s_lo, &s_hi);

    return pack_2x256_256 (s_lo, s_hi);
}

/* ====================================================================
 *  Core 32-bit combiners (static inline to avoid -Winline bloat warnings)
 * ==================================================================== */

static inline void
core_combine_over_u_avx2_mask (uint32_t       *pd,
                               const uint32_t *ps,
                               const uint32_t *pm,
                               int             w)
{
    while (w >= 8)
    {
        __m256i mask = load_256 (pm);

        if (!is_zero_256 (mask))
        {
            __m256i src = load_256 (ps);
            __m256i combined = _mm256_and_si256 (src, mask);

            if (is_opaque_256 (combined))
            {
                save_256 (pd, src);
            }
            else
            {
                __m256i dst = load_256 (pd);
                __m256i src_lo, src_hi, dst_lo, dst_hi;
                __m256i mask_lo, mask_hi, alpha_lo, alpha_hi;

                unpack_256_2x256 (mask, &mask_lo, &mask_hi);
                unpack_256_2x256 (src,  &src_lo,  &src_hi);
                expand_alpha_2x256 (mask_lo, mask_hi, &mask_lo, &mask_hi);
                pix_multiply_2x256 (src_lo, src_hi, mask_lo, mask_hi,
                                    &src_lo, &src_hi);

                unpack_256_2x256 (dst, &dst_lo, &dst_hi);
                expand_alpha_2x256 (src_lo, src_hi, &alpha_lo, &alpha_hi);
                over_2x256 (src_lo, src_hi, alpha_lo, alpha_hi,
                            &dst_lo, &dst_hi);

                save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));
            }
        }

        ps += 8;
        pd += 8;
        pm += 8;
        w  -= 8;
    }

    if (w > 0)
    {
        __m256i mask = load_256_partial (pm, w);

        if (!is_zero_256 (mask))
        {
            __m256i src = load_256_partial (ps, w);
            __m256i dst = load_256_partial (pd, w);
            __m256i src_lo, src_hi, dst_lo, dst_hi;
            __m256i mask_lo, mask_hi, alpha_lo, alpha_hi;

            unpack_256_2x256 (mask, &mask_lo, &mask_hi);
            unpack_256_2x256 (src,  &src_lo,  &src_hi);
            expand_alpha_2x256 (mask_lo, mask_hi, &mask_lo, &mask_hi);
            pix_multiply_2x256 (src_lo, src_hi, mask_lo, mask_hi,
                                &src_lo, &src_hi);

            unpack_256_2x256 (dst, &dst_lo, &dst_hi);
            expand_alpha_2x256 (src_lo, src_hi, &alpha_lo, &alpha_hi);
            over_2x256 (src_lo, src_hi, alpha_lo, alpha_hi,
                        &dst_lo, &dst_hi);

            save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
        }
    }
}

static inline void
core_combine_over_u_avx2_no_mask (uint32_t       *pd,
                                  const uint32_t *ps,
                                  int             w)
{
    while (w >= 8)
    {
        __m256i src = load_256 (ps);

        if (is_zero_256 (src))
        {
            /* Transparent: nothing to composite */
        }
        else if (is_opaque_256 (src))
        {
            save_256 (pd, src);
        }
        else
        {
            __m256i dst = load_256 (pd);
            __m256i src_lo, src_hi, dst_lo, dst_hi, a_lo, a_hi;

            unpack_256_2x256 (src, &src_lo, &src_hi);
            unpack_256_2x256 (dst, &dst_lo, &dst_hi);
            expand_alpha_2x256 (src_lo, src_hi, &a_lo, &a_hi);
            over_2x256 (src_lo, src_hi, a_lo, a_hi, &dst_lo, &dst_hi);

            save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));
        }

        ps += 8;
        pd += 8;
        w  -= 8;
    }

    if (w > 0)
    {
        __m256i src = load_256_partial (ps, w);

        if (!is_zero_256 (src))
        {
            __m256i dst = load_256_partial (pd, w);
            __m256i src_lo, src_hi, dst_lo, dst_hi, a_lo, a_hi;

            unpack_256_2x256 (src, &src_lo, &src_hi);
            unpack_256_2x256 (dst, &dst_lo, &dst_hi);
            expand_alpha_2x256 (src_lo, src_hi, &a_lo, &a_hi);
            over_2x256 (src_lo, src_hi, a_lo, a_hi, &dst_lo, &dst_hi);

            save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
        }
    }
}

static inline void
core_combine_add_u_avx2 (uint32_t       *dst,
                         const uint32_t *src,
                         const uint32_t *mask,
                         int             width)
{
    while (width >= 8)
    {
        __m256i s = combine8_full (src, mask);
        __m256i d = load_256 (dst);

        save_256 (dst, _mm256_adds_epu8 (s, d));

        src += 8;
        dst += 8;
        if (mask)
            mask += 8;
        width -= 8;
    }

    if (width > 0)
    {
        __m256i s = combine8_partial (src, mask, width);
        __m256i d = load_256_partial (dst, width);

        save_256_partial (dst, _mm256_adds_epu8 (s, d), width);
    }
}

static inline void
core_combine_over_reverse_u_avx2 (uint32_t       *pd,
                                  const uint32_t *ps,
                                  const uint32_t *pm,
                                  int             w)
{
    while (w >= 8)
    {
        __m256i src = combine8_full (ps, pm);
        __m256i dst = load_256 (pd);
        __m256i src_lo, src_hi, dst_lo, dst_hi, dsta_lo, dsta_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dsta_lo, &dsta_hi);
        over_2x256 (dst_lo, dst_hi, dsta_lo, dsta_hi, &src_lo, &src_hi);

        save_256 (pd, pack_2x256_256 (src_lo, src_hi));

        ps += 8;
        pd += 8;
        if (pm)
            pm += 8;
        w -= 8;
    }

    if (w > 0)
    {
        __m256i src = combine8_partial (ps, pm, w);
        __m256i dst = load_256_partial (pd, w);
        __m256i src_lo, src_hi, dst_lo, dst_hi, dsta_lo, dsta_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dsta_lo, &dsta_hi);
        over_2x256 (dst_lo, dst_hi, dsta_lo, dsta_hi, &src_lo, &src_hi);

        save_256_partial (pd, pack_2x256_256 (src_lo, src_hi), w);
    }
}

static inline void
core_combine_in_u_avx2 (uint32_t       *pd,
                        const uint32_t *ps,
                        const uint32_t *pm,
                        int             w)
{
    while (w >= 8)
    {
        __m256i src = combine8_full (ps, pm);
        __m256i dst = load_256 (pd);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        pix_multiply_2x256 (src_lo, src_hi, dst_lo, dst_hi,
                            &dst_lo, &dst_hi);

        save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));

        ps += 8;
        pd += 8;
        if (pm)
            pm += 8;
        w -= 8;
    }

    if (w > 0)
    {
        __m256i src = combine8_partial (ps, pm, w);
        __m256i dst = load_256_partial (pd, w);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        pix_multiply_2x256 (src_lo, src_hi, dst_lo, dst_hi,
                            &dst_lo, &dst_hi);

        save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
    }
}

static inline void
core_combine_in_reverse_u_avx2 (uint32_t       *pd,
                                const uint32_t *ps,
                                const uint32_t *pm,
                                int             w)
{
    while (w >= 8)
    {
        __m256i src = combine8_full (ps, pm);
        __m256i dst = load_256 (pd);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        pix_multiply_2x256 (dst_lo, dst_hi, src_lo, src_hi,
                            &dst_lo, &dst_hi);

        save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));

        ps += 8;
        pd += 8;
        if (pm)
            pm += 8;
        w -= 8;
    }

    if (w > 0)
    {
        __m256i src = combine8_partial (ps, pm, w);
        __m256i dst = load_256_partial (pd, w);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        pix_multiply_2x256 (dst_lo, dst_hi, src_lo, src_hi,
                            &dst_lo, &dst_hi);

        save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
    }
}

static inline void
core_combine_out_u_avx2 (uint32_t       *pd,
                         const uint32_t *ps,
                         const uint32_t *pm,
                         int             w)
{
    while (w >= 8)
    {
        __m256i src = combine8_full (ps, pm);
        __m256i dst = load_256 (pd);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        negate_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        pix_multiply_2x256 (src_lo, src_hi, dst_lo, dst_hi,
                            &dst_lo, &dst_hi);

        save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));

        ps += 8;
        pd += 8;
        if (pm)
            pm += 8;
        w -= 8;
    }

    if (w > 0)
    {
        __m256i src = combine8_partial (ps, pm, w);
        __m256i dst = load_256_partial (pd, w);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        negate_2x256 (dst_lo, dst_hi, &dst_lo, &dst_hi);
        pix_multiply_2x256 (src_lo, src_hi, dst_lo, dst_hi,
                            &dst_lo, &dst_hi);

        save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
    }
}

static inline void
core_combine_out_reverse_u_avx2 (uint32_t       *pd,
                                 const uint32_t *ps,
                                 const uint32_t *pm,
                                 int             w)
{
    while (w >= 8)
    {
        __m256i src = combine8_full (ps, pm);
        __m256i dst = load_256 (pd);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        negate_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        pix_multiply_2x256 (dst_lo, dst_hi, src_lo, src_hi,
                            &dst_lo, &dst_hi);

        save_256 (pd, pack_2x256_256 (dst_lo, dst_hi));

        ps += 8;
        pd += 8;
        if (pm)
            pm += 8;
        w -= 8;
    }

    if (w > 0)
    {
        __m256i src = combine8_partial (ps, pm, w);
        __m256i dst = load_256_partial (pd, w);
        __m256i src_lo, src_hi, dst_lo, dst_hi;

        unpack_256_2x256 (src, &src_lo, &src_hi);
        unpack_256_2x256 (dst, &dst_lo, &dst_hi);
        expand_alpha_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        negate_2x256 (src_lo, src_hi, &src_lo, &src_hi);
        pix_multiply_2x256 (dst_lo, dst_hi, src_lo, src_hi,
                            &dst_lo, &dst_hi);

        save_256_partial (pd, pack_2x256_256 (dst_lo, dst_hi), w);
    }
}

/* ====================================================================
 *  combine_32 entry points
 * ==================================================================== */

static void
avx2_combine_over_u (MAYBE_UNUSED pixman_implementation_t *imp,
                     MAYBE_UNUSED pixman_op_t              op,
                     uint32_t                             *pd,
                     const uint32_t                       *ps,
                     const uint32_t                       *pm,
                     int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    if (pm)
        core_combine_over_u_avx2_mask (pd, ps, pm, w);
    else
        core_combine_over_u_avx2_no_mask (pd, ps, w);
}

static void
avx2_combine_add_u (MAYBE_UNUSED pixman_implementation_t *imp,
                    MAYBE_UNUSED pixman_op_t              op,
                    uint32_t                             *dst,
                    const uint32_t                       *src,
                    const uint32_t                       *mask,
                    int                                   width)
{
    if (unlikely (width <= 0 || !dst || !src))
        return;

    core_combine_add_u_avx2 (dst, src, mask, width);
}

static void
avx2_combine_over_reverse_u (MAYBE_UNUSED pixman_implementation_t *imp,
                             MAYBE_UNUSED pixman_op_t              op,
                             uint32_t                             *pd,
                             const uint32_t                       *ps,
                             const uint32_t                       *pm,
                             int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    core_combine_over_reverse_u_avx2 (pd, ps, pm, w);
}

static void
avx2_combine_in_u (MAYBE_UNUSED pixman_implementation_t *imp,
                   MAYBE_UNUSED pixman_op_t              op,
                   uint32_t                             *pd,
                   const uint32_t                       *ps,
                   const uint32_t                       *pm,
                   int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    core_combine_in_u_avx2 (pd, ps, pm, w);
}

static void
avx2_combine_in_reverse_u (MAYBE_UNUSED pixman_implementation_t *imp,
                           MAYBE_UNUSED pixman_op_t              op,
                           uint32_t                             *pd,
                           const uint32_t                       *ps,
                           const uint32_t                       *pm,
                           int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    core_combine_in_reverse_u_avx2 (pd, ps, pm, w);
}

static void
avx2_combine_out_u (MAYBE_UNUSED pixman_implementation_t *imp,
                    MAYBE_UNUSED pixman_op_t              op,
                    uint32_t                             *pd,
                    const uint32_t                       *ps,
                    const uint32_t                       *pm,
                    int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    core_combine_out_u_avx2 (pd, ps, pm, w);
}

static void
avx2_combine_out_reverse_u (MAYBE_UNUSED pixman_implementation_t *imp,
                            MAYBE_UNUSED pixman_op_t              op,
                            uint32_t                             *pd,
                            const uint32_t                       *ps,
                            const uint32_t                       *pm,
                            int                                   w)
{
    if (unlikely (w <= 0 || !pd || !ps))
        return;

    core_combine_out_reverse_u_avx2 (pd, ps, pm, w);
}

/* ====================================================================
 *  32bpp solid fill
 * ==================================================================== */

static pixman_bool_t
avx2_fill (pixman_implementation_t *imp,
           uint32_t                *bits,
           int                      stride,
           int                      bpp,
           int                      x,
           int                      y,
           int                      width,
           int                      height,
           uint32_t                 filler)
{
    uint32_t *line;
    __m256i   vfill;

    if (bpp != 32 || unlikely (width <= 0 || height <= 0))
    {
        return _pixman_implementation_fill (
            imp->fallback, bits, stride, bpp, x, y, width, height, filler);
    }

    vfill = _mm256_set1_epi32 ((int32_t)filler);
    line  = bits + (ptrdiff_t)y * stride + x;

    while (height--)
    {
        uint32_t *dst = line;
        int       w   = width;

        while (w >= 8)
        {
            save_256 (dst, vfill);
            dst += 8;
            w   -= 8;
        }

        if (w > 0)
            save_256_partial (dst, vfill, w);

        line += stride;
    }

    return TRUE;
}

/* ====================================================================
 *  x8r8g8b8 & x8b8g8r8 iterators (both output PIXMAN_a8r8g8b8)
 * ==================================================================== */

static uint32_t *
avx2_fetch_x8r8g8b8 (pixman_iter_t *iter, MAYBE_UNUSED const uint32_t *mask)
{
    int             w   = iter->width;
    uint32_t       *dst = iter->buffer;
    const uint32_t *src = (const uint32_t *)iter->bits;
    const __m256i   alpha_mask = _mm256_set1_epi32 ((int32_t)0xFF000000u);

    if (unlikely (w <= 0 || !dst || !src))
        return iter->buffer;

    iter->bits += iter->stride;

    while (w >= 8)
    {
        save_256 (dst, _mm256_or_si256 (load_256 (src), alpha_mask));
        src += 8;
        dst += 8;
        w   -= 8;
    }

    if (w > 0)
    {
        save_256_partial (
            dst,
            _mm256_or_si256 (load_256_partial (src, w), alpha_mask),
                          w);
    }

    return iter->buffer;
}

static uint32_t *
avx2_fetch_x8b8g8r8 (pixman_iter_t *iter, MAYBE_UNUSED const uint32_t *mask)
{
    int             w   = iter->width;
    uint32_t       *dst = iter->buffer;
    const uint32_t *src = (const uint32_t *)iter->bits;
    /* Swap byte 0 (R) and byte 2 (B), zero byte 3 for OR with 0xFF000000u */
    const __m256i   rb_swap = _mm256_setr_epi8 (
        2,  1,  0, -1,   6,  5,  4, -1,  10,  9,  8, -1,  14, 13, 12, -1,
        2,  1,  0, -1,   6,  5,  4, -1,  10,  9,  8, -1,  14, 13, 12, -1);
    const __m256i   alpha_mask = _mm256_set1_epi32 ((int32_t)0xFF000000u);

    if (unlikely (w <= 0 || !dst || !src))
        return iter->buffer;

    iter->bits += iter->stride;

    while (w >= 8)
    {
        __m256i pix = _mm256_shuffle_epi8 (load_256 (src), rb_swap);
        save_256 (dst, _mm256_or_si256 (pix, alpha_mask));
        src += 8;
        dst += 8;
        w   -= 8;
    }

    if (w > 0)
    {
        __m256i pix = _mm256_shuffle_epi8 (load_256_partial (src, w), rb_swap);
        save_256_partial (dst, _mm256_or_si256 (pix, alpha_mask), w);
    }

    return iter->buffer;
}

/* ====================================================================
 *  High-value desktop composite fast paths
 * ==================================================================== */

/* SRC: x8r8g8b8 -> a8r8g8b8, x8b8g8r8 -> a8b8g8r8 (overlap-safe) */
static void
avx2_composite_src_x888_8888 (MAYBE_UNUSED pixman_implementation_t *imp,
                              pixman_composite_info_t              *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t     *dst_line;
    uint32_t     *src_line;
    int           dst_stride, src_stride;
    const __m256i alpha_mask = _mm256_set1_epi32 ((int32_t)0xFF000000u);

    if (unlikely (width <= 0 || height <= 0))
        return;

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);
    PIXMAN_IMAGE_GET_LINE (src_image,  src_x,  src_y,
                           uint32_t, src_stride, src_line, 1);

    if (unlikely (src_image->bits.bits == dest_image->bits.bits &&
        dst_line > src_line &&
        dst_line < src_line + width))
    {
        while (height--)
        {
            uint32_t       *dst = dst_line + width;
            const uint32_t *src = src_line + width;
            int             w   = width;

            while (w >= 8)
            {
                dst -= 8;
                src -= 8;
                save_256 (dst, _mm256_or_si256 (load_256 (src), alpha_mask));
                w -= 8;
            }
            if (w > 0)
            {
                dst -= w;
                src -= w;
                save_256_partial (
                    dst,
                    _mm256_or_si256 (load_256_partial (src, w), alpha_mask),
                                  w);
            }
            dst_line += dst_stride;
            src_line += src_stride;
        }
        return;
    }

    if (unlikely (src_image->bits.bits == dest_image->bits.bits &&
        dst_line > src_line))
    {
        dst_line += (ptrdiff_t)(height - 1) * dst_stride;
        src_line += (ptrdiff_t)(height - 1) * src_stride;
        dst_stride = -dst_stride;
        src_stride = -src_stride;
    }

    while (height--)
    {
        uint32_t       *dst = dst_line;
        const uint32_t *src = src_line;
        int             w   = width;

        while (w >= 8)
        {
            save_256 (dst, _mm256_or_si256 (load_256 (src), alpha_mask));
            src += 8;
            dst += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            save_256_partial (
                dst,
                _mm256_or_si256 (load_256_partial (src, w), alpha_mask),
                              w);
        }

        dst_line += dst_stride;
        src_line += src_stride;
    }
}

/* ADD: a8r8g8b8 -> a8r8g8b8, a8b8g8r8 -> a8b8g8r8 */
static void
avx2_composite_add_8888_8888 (MAYBE_UNUSED pixman_implementation_t *imp,
                              pixman_composite_info_t              *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t *dst_line, *src_line;
    int       dst_stride, src_stride;

    if (unlikely (width <= 0 || height <= 0))
        return;

    PIXMAN_IMAGE_GET_LINE (src_image,  src_x,  src_y,
                           uint32_t,   src_stride, src_line, 1);
    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t,   dst_stride, dst_line, 1);

    while (height--)
    {
        core_combine_add_u_avx2 (dst_line, src_line, NULL, width);
        dst_line += dst_stride;
        src_line += src_stride;
    }
}

/* ADD: solid, a8 mask -> a8r8g8b8 / a8b8g8r8 */
static void
avx2_composite_add_n_8_8888 (pixman_implementation_t *imp,
                             pixman_composite_info_t *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t  src_pixel;
    uint32_t *dst_line;
    uint8_t  *mask_line;
    int       dst_stride, mask_stride;
    __m256i   vsrc, vsrc_packed;

    if (unlikely (width <= 0 || height <= 0))
        return;

    src_pixel = _pixman_image_get_solid (imp, src_image,
                                         dest_image->bits.format);
    if (!src_pixel)
        return;

    vsrc        = expand_pixel_32_1x256 (src_pixel);
    vsrc_packed = _mm256_set1_epi32 ((int32_t)src_pixel);

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);
    PIXMAN_IMAGE_GET_LINE (mask_image, mask_x, mask_y,
                           uint8_t,  mask_stride, mask_line, 1);

    while (height--)
    {
        uint32_t      *dst = dst_line;
        const uint8_t *pm  = mask_line;
        int            w   = width;

        while (w >= 8)
        {
            uint64_t m64 = load_mask8_full (pm);

            if (m64 == 0)
            {
                /* Sparse mask: skip */
            }
            else if (m64 == UINT64_MAX)
            {
                save_256 (dst, _mm256_adds_epu8 (vsrc_packed, load_256 (dst)));
            }
            else
            {
                __m256i m_lo, m_hi, s_lo, s_hi;
                expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                pix_multiply_2x256 (vsrc, vsrc, m_lo, m_hi, &s_lo, &s_hi);
                save_256 (dst,
                          _mm256_adds_epu8 (pack_2x256_256 (s_lo, s_hi),
                                            load_256 (dst)));
            }

            dst += 8;
            pm  += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            uint64_t m64 = load_mask8_partial (pm, w);

            if (m64 != 0)
            {
                __m256i m_lo, m_hi, s_lo, s_hi;
                expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                pix_multiply_2x256 (vsrc, vsrc, m_lo, m_hi, &s_lo, &s_hi);
                save_256_partial (
                    dst,
                    _mm256_adds_epu8 (pack_2x256_256 (s_lo, s_hi),
                                      load_256_partial (dst, w)),
                                  w);
            }
        }

        dst_line  += dst_stride;
        mask_line += mask_stride;
    }
}

/* OVER: a8r8g8b8/a8b8g8r8 -> a8r8g8b8/x8r8g8b8/a8b8g8r8/x8b8g8r8 */
static void
avx2_composite_over_8888_8888 (MAYBE_UNUSED pixman_implementation_t *imp,
                               pixman_composite_info_t              *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t *dst_line, *src_line;
    int       dst_stride, src_stride;

    if (unlikely (width <= 0 || height <= 0))
        return;

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t,   dst_stride, dst_line, 1);
    PIXMAN_IMAGE_GET_LINE (src_image,  src_x,  src_y,
                           uint32_t,   src_stride, src_line, 1);

    while (height--)
    {
        core_combine_over_u_avx2_no_mask (dst_line, src_line, width);
        dst_line += dst_stride;
        src_line += src_stride;
    }
}

/* OVER: solid -> a8r8g8b8/x8r8g8b8/a8b8g8r8/x8b8g8r8 */
static void
avx2_composite_over_n_8888 (pixman_implementation_t *imp,
                            pixman_composite_info_t *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t  src_pixel;
    uint32_t *dst_line;
    int       dst_stride;
    __m256i   vsrc, vnalpha;

    if (unlikely (width <= 0 || height <= 0))
        return;

    src_pixel = _pixman_image_get_solid (imp, src_image,
                                         dest_image->bits.format);
    if (!src_pixel)
        return;

    if ((src_pixel >> 24) == 0xFFu)
    {
        avx2_fill (imp, dest_image->bits.bits, dest_image->bits.rowstride,
                   32, dest_x, dest_y, width, height, src_pixel);
        return;
    }

    vsrc    = expand_pixel_32_1x256 (src_pixel);
    vnalpha = _mm256_xor_si256 (expand_alpha_1x256 (vsrc), MASK_00FF_AVX2);

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);

    while (height--)
    {
        uint32_t *dst = dst_line;
        int       w   = width;

        while (w >= 8)
        {
            __m256i dst_lo, dst_hi, p_lo, p_hi;
            unpack_256_2x256 (load_256 (dst), &dst_lo, &dst_hi);
            pix_multiply_2x256 (dst_lo, dst_hi, vnalpha, vnalpha, &p_lo, &p_hi);
            dst_lo = _mm256_adds_epu8 (vsrc, p_lo);
            dst_hi = _mm256_adds_epu8 (vsrc, p_hi);
            save_256 (dst, pack_2x256_256 (dst_lo, dst_hi));

            dst += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            __m256i dst_lo, dst_hi, p_lo, p_hi;
            unpack_256_2x256 (load_256_partial (dst, w), &dst_lo, &dst_hi);
            pix_multiply_2x256 (dst_lo, dst_hi, vnalpha, vnalpha, &p_lo, &p_hi);
            dst_lo = _mm256_adds_epu8 (vsrc, p_lo);
            dst_hi = _mm256_adds_epu8 (vsrc, p_hi);
            save_256_partial (dst, pack_2x256_256 (dst_lo, dst_hi), w);
        }

        dst_line += dst_stride;
    }
}

/* OVER: solid, a8 mask -> a8r8g8b8/x8r8g8b8/a8b8g8r8/x8b8g8r8 (text/icons) */
static void
avx2_composite_over_n_8_8888 (pixman_implementation_t *imp,
                              pixman_composite_info_t *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t  src_pixel;
    int       src_opaque;
    uint32_t *dst_line;
    uint8_t  *mask_line;
    int       dst_stride, mask_stride;
    __m256i   vsrc, vsrca, vsrc_packed;

    if (unlikely (width <= 0 || height <= 0))
        return;

    src_pixel = _pixman_image_get_solid (imp, src_image,
                                         dest_image->bits.format);
    if (!src_pixel)
        return;

    src_opaque  = ((src_pixel >> 24) == 0xFFu);
    vsrc        = expand_pixel_32_1x256 (src_pixel);
    vsrca       = expand_alpha_1x256 (vsrc);
    vsrc_packed = _mm256_set1_epi32 ((int32_t)src_pixel);

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);
    PIXMAN_IMAGE_GET_LINE (mask_image, mask_x, mask_y,
                           uint8_t,  mask_stride, mask_line, 1);

    while (height--)
    {
        uint32_t      *dst = dst_line;
        const uint8_t *pm  = mask_line;
        int            w   = width;

        while (w >= 8)
        {
            uint64_t m64 = load_mask8_full (pm);

            if (m64 == 0)
            {
                /* Sparse glyph bitmap: skip completely */
            }
            else if (src_opaque && m64 == UINT64_MAX)
            {
                save_256 (dst, vsrc_packed);
            }
            else
            {
                __m256i m_lo, m_hi, dst_lo, dst_hi;
                expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                unpack_256_2x256 (load_256 (dst), &dst_lo, &dst_hi);
                in_over_2x256 (vsrc, vsrc, vsrca, vsrca, m_lo, m_hi,
                               &dst_lo, &dst_hi);
                save_256 (dst, pack_2x256_256 (dst_lo, dst_hi));
            }

            dst += 8;
            pm  += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            uint64_t m64 = load_mask8_partial (pm, w);

            if (m64 != 0)
            {
                __m256i m_lo, m_hi, dst_lo, dst_hi;
                expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                unpack_256_2x256 (load_256_partial (dst, w), &dst_lo, &dst_hi);
                in_over_2x256 (vsrc, vsrc, vsrca, vsrca, m_lo, m_hi,
                               &dst_lo, &dst_hi);
                save_256_partial (dst, pack_2x256_256 (dst_lo, dst_hi), w);
            }
        }

        dst_line  += dst_stride;
        mask_line += mask_stride;
    }
}

/* OVER: a8r8g8b8/a8b8g8r8, a8 mask -> a8r8g8b8/x8r8g8b8/a8b8g8r8/x8b8g8r8 */
static void
avx2_composite_over_8888_8_8888 (MAYBE_UNUSED pixman_implementation_t *imp,
                                 pixman_composite_info_t              *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t *dst_line, *src_line;
    uint8_t  *mask_line;
    int       dst_stride, src_stride, mask_stride;

    if (unlikely (width <= 0 || height <= 0))
        return;

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);
    PIXMAN_IMAGE_GET_LINE (src_image,  src_x,  src_y,
                           uint32_t, src_stride, src_line, 1);
    PIXMAN_IMAGE_GET_LINE (mask_image, mask_x, mask_y,
                           uint8_t,  mask_stride, mask_line, 1);

    while (height--)
    {
        uint32_t       *dst = dst_line;
        const uint32_t *src = src_line;
        const uint8_t  *pm  = mask_line;
        int             w   = width;

        while (w >= 8)
        {
            uint64_t m64 = load_mask8_full (pm);

            if (m64 != 0)
            {
                __m256i s = load_256 (src);
                if (m64 == UINT64_MAX && is_opaque_256 (s))
                {
                    save_256 (dst, s);
                }
                else if (!is_zero_256 (s))
                {
                    __m256i m_lo, m_hi, s_lo, s_hi, sa_lo, sa_hi, d_lo, d_hi;
                    expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                    unpack_256_2x256 (s, &s_lo, &s_hi);
                    expand_alpha_2x256 (s_lo, s_hi, &sa_lo, &sa_hi);
                    unpack_256_2x256 (load_256 (dst), &d_lo, &d_hi);
                    in_over_2x256 (s_lo, s_hi, sa_lo, sa_hi, m_lo, m_hi,
                                   &d_lo, &d_hi);
                    save_256 (dst, pack_2x256_256 (d_lo, d_hi));
                }
            }

            dst += 8;
            src += 8;
            pm  += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            uint64_t m64 = load_mask8_partial (pm, w);

            if (m64 != 0)
            {
                __m256i s = load_256_partial (src, w);
                if (!is_zero_256 (s))
                {
                    __m256i m_lo, m_hi, s_lo, s_hi, sa_lo, sa_hi, d_lo, d_hi;
                    expand_mask_a8_2x256 (m64, &m_lo, &m_hi);
                    unpack_256_2x256 (s, &s_lo, &s_hi);
                    expand_alpha_2x256 (s_lo, s_hi, &sa_lo, &sa_hi);
                    unpack_256_2x256 (load_256_partial (dst, w), &d_lo, &d_hi);
                    in_over_2x256 (s_lo, s_hi, sa_lo, sa_hi, m_lo, m_hi,
                                   &d_lo, &d_hi);
                    save_256_partial (dst, pack_2x256_256 (d_lo, d_hi), w);
                }
            }
        }

        dst_line  += dst_stride;
        src_line  += src_stride;
        mask_line += mask_stride;
    }
}

/* OVER_REVERSE: solid -> a8r8g8b8 / a8b8g8r8 */
static void
avx2_composite_over_reverse_n_8888 (pixman_implementation_t *imp,
                                    pixman_composite_info_t *info)
{
    PIXMAN_COMPOSITE_ARGS (info);
    uint32_t  src_pixel;
    uint32_t *dst_line;
    int       dst_stride;
    __m256i   vsrc;

    if (unlikely (width <= 0 || height <= 0))
        return;

    src_pixel = _pixman_image_get_solid (imp, src_image,
                                         dest_image->bits.format);
    if (!src_pixel)
        return;

    vsrc = expand_pixel_32_1x256 (src_pixel);

    PIXMAN_IMAGE_GET_LINE (dest_image, dest_x, dest_y,
                           uint32_t, dst_stride, dst_line, 1);

    while (height--)
    {
        uint32_t *dst = dst_line;
        int       w   = width;

        while (w >= 8)
        {
            __m256i dst_vec = load_256 (dst);
            __m256i dst_lo, dst_hi, dsta_lo, dsta_hi;
            __m256i tmp_lo = vsrc, tmp_hi = vsrc;

            unpack_256_2x256 (dst_vec, &dst_lo, &dst_hi);
            expand_alpha_2x256 (dst_lo, dst_hi, &dsta_lo, &dsta_hi);
            over_2x256 (dst_lo, dst_hi, dsta_lo, dsta_hi, &tmp_lo, &tmp_hi);

            save_256 (dst, pack_2x256_256 (tmp_lo, tmp_hi));

            dst += 8;
            w   -= 8;
        }

        if (w > 0)
        {
            __m256i dst_vec = load_256_partial (dst, w);
            __m256i dst_lo, dst_hi, dsta_lo, dsta_hi;
            __m256i tmp_lo = vsrc, tmp_hi = vsrc;

            unpack_256_2x256 (dst_vec, &dst_lo, &dst_hi);
            expand_alpha_2x256 (dst_lo, dst_hi, &dsta_lo, &dsta_hi);
            over_2x256 (dst_lo, dst_hi, dsta_lo, dsta_hi, &tmp_lo, &tmp_hi);

            save_256_partial (dst, pack_2x256_256 (tmp_lo, tmp_hi), w);
        }

        dst_line += dst_stride;
    }
}

/* ====================================================================
 *  Fast-path & iterator tables
 * ==================================================================== */

static const pixman_fast_path_t avx2_fast_paths[] =
{
    PIXMAN_STD_FAST_PATH (SRC, x8r8g8b8, null, a8r8g8b8,
                          avx2_composite_src_x888_8888),
                          PIXMAN_STD_FAST_PATH (SRC, x8b8g8r8, null, a8b8g8r8,
                                                avx2_composite_src_x888_8888),

                                                PIXMAN_STD_FAST_PATH (OVER, a8r8g8b8, null, a8r8g8b8,
                                                                      avx2_composite_over_8888_8888),
                                                                      PIXMAN_STD_FAST_PATH (OVER, a8r8g8b8, null, x8r8g8b8,
                                                                                            avx2_composite_over_8888_8888),
                                                                                            PIXMAN_STD_FAST_PATH (OVER, a8b8g8r8, null, a8b8g8r8,
                                                                                                                  avx2_composite_over_8888_8888),
                                                                                                                  PIXMAN_STD_FAST_PATH (OVER, a8b8g8r8, null, x8b8g8r8,
                                                                                                                                        avx2_composite_over_8888_8888),

                                                                                                                                        PIXMAN_STD_FAST_PATH (OVER, solid, null, a8r8g8b8,
                                                                                                                                                              avx2_composite_over_n_8888),
                                                                                                                                                              PIXMAN_STD_FAST_PATH (OVER, solid, null, x8r8g8b8,
                                                                                                                                                                                    avx2_composite_over_n_8888),
                                                                                                                                                                                    PIXMAN_STD_FAST_PATH (OVER, solid, null, a8b8g8r8,
                                                                                                                                                                                                          avx2_composite_over_n_8888),
                                                                                                                                                                                                          PIXMAN_STD_FAST_PATH (OVER, solid, null, x8b8g8r8,
                                                                                                                                                                                                                                avx2_composite_over_n_8888),

                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, solid, a8, a8r8g8b8,
                                                                                                                                                                                                                                                      avx2_composite_over_n_8_8888),
                                                                                                                                                                                                                                                      PIXMAN_STD_FAST_PATH (OVER, solid, a8, x8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_over_n_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, solid, a8, a8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_over_n_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, solid, a8, x8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_over_n_8_8888),

                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, a8r8g8b8, a8, a8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_over_8888_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, a8r8g8b8, a8, x8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_over_8888_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, a8b8g8r8, a8, a8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_over_8888_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER, a8b8g8r8, a8, x8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_over_8888_8_8888),

                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER_REVERSE, solid, null, a8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_over_reverse_n_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (OVER_REVERSE, solid, null, a8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_over_reverse_n_8888),

                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (ADD, a8r8g8b8, null, a8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_add_8888_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (ADD, a8b8g8r8, null, a8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_add_8888_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (ADD, solid, a8, a8r8g8b8,
                                                                                                                                                                                                                                                                avx2_composite_add_n_8_8888),
                                                                                                                                                                                                                                                                PIXMAN_STD_FAST_PATH (ADD, solid, a8, a8b8g8r8,
                                                                                                                                                                                                                                                                avx2_composite_add_n_8_8888),

                                                                                                                                                                                                                                                                { PIXMAN_OP_NONE },
};

#define IMAGE_FLAGS                                          \
(FAST_PATH_STANDARD_FLAGS | FAST_PATH_ID_TRANSFORM |     \
FAST_PATH_BITS_IMAGE | FAST_PATH_SAMPLES_COVER_CLIP_NEAREST)

static const pixman_iter_info_t avx2_iters[] =
{
    {
        PIXMAN_x8r8g8b8,
        IMAGE_FLAGS,
        ITER_NARROW,
        _pixman_iter_init_bits_stride,
        avx2_fetch_x8r8g8b8,
        NULL
    },
    {
        PIXMAN_x8b8g8r8,
        IMAGE_FLAGS,
        ITER_NARROW,
        _pixman_iter_init_bits_stride,
        avx2_fetch_x8b8g8r8,
        NULL
    },
    { PIXMAN_null },
};

/* ====================================================================
 *  Implementation factory
 * ==================================================================== */

#if defined(__GNUC__) && !defined(__x86_64__) && !defined(__amd64__)
__attribute__((__force_align_arg_pointer__))
#endif
pixman_implementation_t *
_pixman_implementation_create_avx2 (pixman_implementation_t *fallback)
{
    pixman_implementation_t *imp =
    _pixman_implementation_create (fallback, avx2_fast_paths);

    imp->combine_32[PIXMAN_OP_OVER]         = avx2_combine_over_u;
    imp->combine_32[PIXMAN_OP_OVER_REVERSE] = avx2_combine_over_reverse_u;
    imp->combine_32[PIXMAN_OP_IN]           = avx2_combine_in_u;
    imp->combine_32[PIXMAN_OP_IN_REVERSE]   = avx2_combine_in_reverse_u;
    imp->combine_32[PIXMAN_OP_OUT]          = avx2_combine_out_u;
    imp->combine_32[PIXMAN_OP_OUT_REVERSE]  = avx2_combine_out_reverse_u;
    imp->combine_32[PIXMAN_OP_ADD]          = avx2_combine_add_u;

    imp->fill      = avx2_fill;
    imp->iter_info = avx2_iters;

    return imp;
}
