// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.
//
// Compile-time 16-byte SIMD string and whitespace scanners:
// x86-64 SSE2, ARM64 NEON, and portable C99 fallback (or -DJIFFY_NO_SIMD).
// Unpadded tails (< 16B) use in-bounds 8/4/1B loads with 0x00 stop padding.

#ifndef JIFFY_SIMD_H
#define JIFFY_SIMD_H

#include <stddef.h>
#include <stdint.h>

#ifndef JIFFY_RESTRICT
#if defined(__STDC_VERSION__) && (__STDC_VERSION__ >= 199901L)
#define JIFFY_RESTRICT restrict
#else
#define JIFFY_RESTRICT
#endif
#endif
#if defined(_MSC_VER) && !defined(__clang__)
#define JIFFY_SIMD_INLINE static __forceinline
#elif defined(__GNUC__) || defined(__clang__)
#define JIFFY_SIMD_INLINE static inline __attribute__((always_inline))
#else
#define JIFFY_SIMD_INLINE static inline
#endif

JIFFY_SIMD_INLINE int jiffy_is_ws(unsigned char c)
{ return c == ' ' || c == '\n' || c == '\r' || c == '\t'; }

#if !defined(JIFFY_NO_SIMD) && (defined(__x86_64__) || defined(_M_X64) || \
    (!defined(__AARCH64EB__) && (defined(__aarch64__) || defined(_M_ARM64))))
#if defined(__GNUC__) || defined(__clang__)
#define jiffy_simd_memcpy __builtin_memcpy
#else
#include <string.h>
#define jiffy_simd_memcpy memcpy
#endif
#if defined(_MSC_VER) && !defined(__clang__)
#include <intrin.h>
#endif

#if defined(__x86_64__) || defined(_M_X64)
#include <emmintrin.h>

typedef __m128i jiffy_vec16;
typedef unsigned int jiffy_mask_t;
#define jiffy_load16(p) _mm_loadu_si128((const __m128i*)(const void*)(p))

JIFFY_SIMD_INLINE size_t
jiffy_mask_first(jiffy_mask_t mask)
{
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx;
    _BitScanForward(&idx, (unsigned long)mask);
    return (size_t)idx;
#else
    return (size_t)__builtin_ctz(mask);
#endif
}

// ASCII (!utf8): signed < 0x20 stops on both 0x00..0x1F and 0x80..0xFF.
// UTF-8 (utf8):  unsigned max_epu8(v, 0x1F) == 0x1F lets >= 0x80 pass.
JIFFY_SIMD_INLINE jiffy_mask_t
jiffy_str_stop_mask(jiffy_vec16 v, int utf8, int slashes)
{
    const __m128i c1f = _mm_set1_epi8(0x1F);
    __m128i ctrl = utf8 ? _mm_cmpeq_epi8(_mm_max_epu8(v, c1f), c1f)
                        : _mm_cmplt_epi8(v, _mm_set1_epi8(0x20));
    __m128i bad = _mm_or_si128(ctrl, _mm_or_si128(
            _mm_cmpeq_epi8(v, _mm_set1_epi8('"')),
            _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'))));
    if(slashes) bad = _mm_or_si128(bad, _mm_cmpeq_epi8(v, _mm_set1_epi8('/')));
    return (unsigned int)_mm_movemask_epi8(bad);
}

JIFFY_SIMD_INLINE jiffy_mask_t
jiffy_non_ws_mask(jiffy_vec16 v)
{
    __m128i ws = _mm_or_si128(
            _mm_or_si128(_mm_cmpeq_epi8(v, _mm_set1_epi8(' ')), _mm_cmpeq_epi8(v, _mm_set1_epi8('\n'))),
            _mm_or_si128(_mm_cmpeq_epi8(v, _mm_set1_epi8('\r')), _mm_cmpeq_epi8(v, _mm_set1_epi8('\t'))));
    return (unsigned int)_mm_movemask_epi8(ws) ^ 0xFFFFu;
}

#else // ARM64 NEON
#include <arm_neon.h>

typedef uint8x16_t jiffy_vec16;
typedef uint64_t jiffy_mask_t;
#define jiffy_load16(p) vld1q_u8(p)

JIFFY_SIMD_INLINE jiffy_mask_t
jiffy_neon_pack_mask(uint8x16_t cmp)
{
    return vget_lane_u64(vreinterpret_u64_u8(vshrn_n_u16(vreinterpretq_u16_u8(cmp), 4)), 0);
}

JIFFY_SIMD_INLINE size_t
jiffy_mask_first(jiffy_mask_t mask)
{
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx;
    _BitScanForward64(&idx, (unsigned __int64)mask);
    return (size_t)(idx >> 2);
#else
    return (size_t)(__builtin_ctzll(mask) >> 2);
#endif
}

JIFFY_SIMD_INLINE jiffy_mask_t
jiffy_str_stop_mask(jiffy_vec16 v, int utf8, int slashes)
{
    uint8x16_t ctrl = utf8 ? vcltq_u8(v, vdupq_n_u8(0x20))
                           : vcltq_s8(vreinterpretq_s8_u8(v), vdupq_n_s8(0x20));
    uint8x16_t bad = vorrq_u8(ctrl, vorrq_u8(
            vceqq_u8(v, vdupq_n_u8('"')), vceqq_u8(v, vdupq_n_u8('\\'))));
    if(slashes) bad = vorrq_u8(bad, vceqq_u8(v, vdupq_n_u8('/')));
    return jiffy_neon_pack_mask(bad);
}

JIFFY_SIMD_INLINE jiffy_mask_t
jiffy_non_ws_mask(jiffy_vec16 v)
{
    uint8x16_t ws = vorrq_u8(
            vorrq_u8(vceqq_u8(v, vdupq_n_u8(' ')), vceqq_u8(v, vdupq_n_u8('\n'))),
            vorrq_u8(vceqq_u8(v, vdupq_n_u8('\r')), vceqq_u8(v, vdupq_n_u8('\t'))));
    return jiffy_neon_pack_mask(vmvnq_u8(ws));
}
#endif // SSE2 vs NEON

JIFFY_SIMD_INLINE jiffy_vec16
jiffy_load_tail16(const unsigned char* p, size_t rem)
{
    uint64_t tail[2] = {0, 0};
    if(rem >= 8) {
        jiffy_simd_memcpy(&tail[0], p, 8);
        if(rem > 8) {
            jiffy_simd_memcpy(&tail[1], p + rem - 8, 8);
            tail[1] >>= (16 - rem) * 8;
        }
    } else if(rem >= 4) {
        uint32_t a = 0, b = 0;
        jiffy_simd_memcpy(&a, p, 4);
        jiffy_simd_memcpy(&b, p + rem - 4, 4);
        tail[0] = (uint64_t)a | (((uint64_t)b >> ((8 - rem) * 8)) << 32);
    } else {
        tail[0] = (uint64_t)p[0];
        if(rem >= 2) tail[0] |= (uint64_t)p[1] << 8;
        if(rem == 3) tail[0] |= (uint64_t)p[2] << 16;
    }
    return jiffy_load16((const unsigned char*)tail);
}

JIFFY_SIMD_INLINE size_t
jiffy_scan_str_impl(const unsigned char* JIFFY_RESTRICT p,
        size_t len, size_t i, int utf8, int slashes)
{
    if(i >= len) return i;
    while(len - i >= 16) {
        jiffy_mask_t mask = jiffy_str_stop_mask(jiffy_load16(p + i), utf8, slashes);
        if(mask != 0) return i + jiffy_mask_first(mask);
        i += 16;
    }
    if(i < len) {
        return i + jiffy_mask_first(
                jiffy_str_stop_mask(jiffy_load_tail16(p + i, len - i), utf8, slashes));
    }
    return len;
}

static inline size_t
jiffy_skip_whitespace(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if(i >= len || !jiffy_is_ws(p[i])) return i;
    i++;
    while(len - i >= 16) {
        jiffy_mask_t mask = jiffy_non_ws_mask(jiffy_load16(p + i));
        if(mask != 0) return i + jiffy_mask_first(mask);
        i += 16;
    }
    if(i < len) {
        return i + jiffy_mask_first(jiffy_non_ws_mask(jiffy_load_tail16(p + i, len - i)));
    }
    return len;
}

#else // Portable C99 scalar fallback

JIFFY_SIMD_INLINE size_t
jiffy_scan_str_impl(const unsigned char* JIFFY_RESTRICT p,
        size_t len, size_t i, int utf8, int slashes)
{
    while(i < len && p[i] >= 0x20 && (utf8 || p[i] < 0x80)
            && p[i] != '"' && p[i] != '\\' && (!slashes || p[i] != '/')) {
        i++;
    }
    return i;
}

static inline size_t jiffy_skip_whitespace(
        const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{ while(i < len && jiffy_is_ws(p[i])) i++; return i; }

#endif // SIMD vs scalar

static inline size_t jiffy_scan_ascii_string_body(
        const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{ return jiffy_scan_str_impl(p, len, i, 0, 0); }

static inline size_t jiffy_scan_ascii_string_body_slashes(
        const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{ return jiffy_scan_str_impl(p, len, i, 0, 1); }

static inline size_t jiffy_scan_utf8_string_body(
        const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{ return jiffy_scan_str_impl(p, len, i, 1, 0); }

static inline size_t jiffy_scan_utf8_string_body_slashes(
        const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{ return jiffy_scan_str_impl(p, len, i, 1, 1); }

#endif // JIFFY_SIMD_H
