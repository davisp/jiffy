// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#ifndef JIFFY_UTF8_H
#define JIFFY_UTF8_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#if defined(__x86_64__) || defined(_M_X64)
  #if defined(_MSC_VER)
    #include <intrin.h>
  #endif
  #include <immintrin.h>
#elif defined(__aarch64__) || defined(_M_ARM64)
  #include <arm_neon.h>
#endif

#ifndef JIFFY_RESTRICT
  #if defined(__STDC_VERSION__) && (__STDC_VERSION__ >= 199901L)
    #define JIFFY_RESTRICT restrict
  #else
    #define JIFFY_RESTRICT
  #endif
#endif

#ifndef JIFFY_LIKELY
  #if defined(__GNUC__) || defined(__clang__)
    #define JIFFY_LIKELY(x)   __builtin_expect(!!(x), 1)
    #define JIFFY_UNLIKELY(x) __builtin_expect(!!(x), 0)
  #else
    #define JIFFY_LIKELY(x)   (x)
    #define JIFFY_UNLIKELY(x) (x)
  #endif
#endif

#if defined(__GNUC__) || defined(__clang__)
  #define JIFFY_UTF8_TARGET_SSE42  __attribute__((target("sse4.2,ssse3")))
  #define JIFFY_UTF8_TARGET_AVX2   __attribute__((target("avx2")))
  #define JIFFY_UTF8_TARGET_AVX512 __attribute__((target("avx512f,avx512bw,avx512vl")))
  #define JIFFY_UTF8_UNUSED        __attribute__((unused))
  #if (defined(__clang__) && __clang_major__ >= 9) || (defined(__GNUC__) && __GNUC__ >= 8)
    #define JIFFY_UTF8_HAVE_AVX512 1
  #endif
#else
  #define JIFFY_UTF8_TARGET_SSE42
  #define JIFFY_UTF8_TARGET_AVX2
  #define JIFFY_UTF8_TARGET_AVX512
  #define JIFFY_UTF8_UNUSED
  #if defined(_MSC_VER) && (_MSC_VER >= 1920)
    #define JIFFY_UTF8_HAVE_AVX512 1
  #endif
#endif

static const unsigned char hexvals[256] = {
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
      0,   1,   2,   3,   4,   5,   6,   7,
      8,   9, 255, 255, 255, 255, 255, 255,
    255,  10,  11,  12,  13,  14,  15, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255,  10,  11,  12,  13,  14,  15, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,

    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255,
    255, 255, 255, 255, 255, 255, 255, 255
};

static const char hexdigits[16] = {
    '0', '1', '2', '3',
    '4', '5', '6', '7',
    '8', '9', 'A', 'B',
    'C', 'D', 'E', 'F'
};

static inline int
int_from_hex(const unsigned char* p)
{
    unsigned int d0 = hexvals[p[0]];
    unsigned int d1 = hexvals[p[1]];
    unsigned int d2 = hexvals[p[2]];
    unsigned int d3 = hexvals[p[3]];

    if(JIFFY_UNLIKELY((d0 | d1 | d2 | d3) >= 16u)) {
        return -1;
    }

    return (int)((d0 << 12) | (d1 << 8) | (d2 << 4) | d3);
}

static inline int
int_to_hex(int val, unsigned char* p)
{
    if(val < 0 || val > 65535)
        return -1;

    p[0] = (unsigned char)hexdigits[(val >> 12) & 0xF];
    p[1] = (unsigned char)hexdigits[(val >> 8) & 0xF];
    p[2] = (unsigned char)hexdigits[(val >> 4) & 0xF];
    p[3] = (unsigned char)hexdigits[val & 0xF];

    return 1;
}

static inline int
utf8_len(int c)
{
    if(c < 128) {
        return 1;
    } else if(c < 0x800) {
        return 2;
    } else if(c < 0x10000) {
        if(c < 0xD800 || (c > 0xDFFF)) {
            return 3;
        } else {
            return -1;
        }
    } else if(c <= 0x10FFFF) {
        return 4;
    } else {
        return -1;
    }
}

static inline int
utf8_esc_len(int c)
{
    if(c < 0x10000) {
        return 6;
    } else if(c <= 0x10FFFF) {
        return 12;
    } else {
        return -1;
    }
}

static inline int
utf8_to_unicode(unsigned char* buf, size_t size)
{
    int ret;
    if((buf[0] & 0x80) == 0x00) {
        // 0xxxxxxx
        ret = buf[0];
    } else if((buf[0] & 0xE0) == 0xC0 && size >= 2) {
        // 110xxxxy 10yyyyyy
        ret = ((buf[0] & 0x1F) << 6)
            | ((buf[1] & 0x3F));
    } else if((buf[0] & 0xF0) == 0xE0 && size >= 3) {
        // 1110xxxx 10xyyyyy 10yyyyyy
        ret = ((buf[0] & 0x0F) << 12)
            | ((buf[1] & 0x3F) << 6)
            | ((buf[2] & 0x3F));
        if(ret >= 0xD800 && ret <= 0xDFFF) {
            ret = -1;
        }
    } else if((buf[0] & 0xF8) == 0xF0 && size >= 4) {
        // 11110xxx 10xxyyyy 10yyyyyy 10yyyyyy
        ret = ((buf[0] & 0x07) << 18)
            | ((buf[1] & 0x3F) << 12)
            | ((buf[2] & 0x3F) << 6)
            | ((buf[3] & 0x3F));
    } else {
        ret = -1;
    }
    return ret;
}

// Lead-byte length table
//   0     : invalid lead byte, len 2 overlongs, > U+10FFFF [F5..FF]
//   1     : ASCII
//   2,3,4 : lead byte of that sequence
//
// Note: we mark some overlongs here right away (2 char ones and greater than
// F4). Below we'll only need continuation byte checks and two boundary checks
// (b0 and b1) for overlong 3 and 4, surrogate 3 and over-long 4.
//
// The idea is originally from https://arxiv.org/pdf/2010.03090 "Validating
// UTF-8 In Less Than One Instruction Per Byte" with an accompanying blog
// https://lemire.me/blog/2020/10/20/ridiculously-fast-unicode-utf-8-validation
//
static const unsigned char utf8_seq_len[256] = {
    /* 0x00 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x10 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x20 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x30 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x40 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x50 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x60 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x70 */ 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
    /* 0x80 */ 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    /* 0x90 */ 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    /* 0xA0 */ 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    /* 0xB0 */ 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    /* 0xC0 */ 0,0,2,2,2,2,2,2, 2,2,2,2,2,2,2,2,
    /* 0xD0 */ 2,2,2,2,2,2,2,2, 2,2,2,2,2,2,2,2,
    /* 0xE0 */ 3,3,3,3,3,3,3,3, 3,3,3,3,3,3,3,3,
    /* 0xF0 */ 4,4,4,4,4,0,0,0, 0,0,0,0,0,0,0,0
    /*         0 1 2 3 4 5 6 7  8 9 A B C D E F */
};

static inline size_t
utf8_validate(const unsigned char* JIFFY_RESTRICT data, size_t size)
{
    unsigned int b0 = data[0];
    unsigned int len = utf8_seq_len[b0];
    if(len == 0 || len > size) {
        return 0;
    }
    if(len == 1) {
        // We should never get here from dec_string since we pre-filter bytes < 0x80.
        return 1; // LCOV_EXCL_LINE
    }

    // This is the tricky bit: pack the 1 to 3 continuation bytes into an
    // unsigned int then do masked compares on all at the same time. I saw this
    // the first time in yyjson library.
    unsigned int cont = (unsigned int)data[1];
    if(len >= 3) {
        cont |= (unsigned int)data[2] << 8;
    }
    if(len == 4) {
        cont |= (unsigned int)data[3] << 16;
    }
    static const unsigned int CONT_MASK[5]   = {0, 0, 0x0000C0, 0x00C0C0, 0xC0C0C0};
    static const unsigned int CONT_EXPECT[5] = {0, 0, 0x000080, 0x008080, 0x808080};
    if((cont & CONT_MASK[len]) != CONT_EXPECT[len]) {
        return 0;
    }

    if(len == 2) {
        return 2;
    }

    // Boundary checks based on b0 and b1. The length table has already
    // filtered overlong 2-byte leads and leads > F4. (See table note)
    unsigned int b1 = cont & 0xFF;
    if(len == 3) {
        // E0 80..9F is overlong 3-byte
        if((b0 == 0xE0) & (b1 < 0xA0)) {
            return 0;
        }
        // ED A0..BF is a surrogate.
        if((b0 == 0xED) & (b1 >= 0xA0)) {
            return 0;
        }
        return 3;
    }
    // F0 80..8F overlong 4-byte
    if((b0 == 0xF0) & (b1 < 0x90)) {
        return 0;
    }
    // F4 90..BF these are invalid
    if((b0 == 0xF4) & (b1 >= 0x90)) {
        return 0;
    }
    return 4;
}

// ============================================================================
// Keiser-Lemire Multi-ISA SIMD UTF-8 Lookup Validation + Exact Error Offset
// Reference: John Keiser & Daniel Lemire, "Validating UTF-8 In Less Than One
// Instruction Per Byte", Software: Practice and Experience 51 (5), 2021.
// ============================================================================
//
// Error bit flags for 3-nibble-shuffle lookup over (prev1, curr):
//   0x01 TOO_SHORT      : lead byte (C0..FF) followed by non-continuation (00..7F, C0..FF)
//   0x02 TOO_LONG       : ASCII (00..7F) followed by continuation (80..BF)
//   0x04 OVERLONG_3     : E0 followed by 80..9F
//   0x08 TOO_LARGE      : F4..FF followed by 90..BF
//   0x10 SURROGATE      : ED followed by A0..BF
//   0x20 OVERLONG_2     : C0..C1 followed by 80..BF
//   0x40 OVERLONG_4     : F0 followed by 80..8F (also TOO_LARGE_1000: F5..FF followed by 80..8F)
//   0x80 TWO_CONTS      : 80..BF followed by 80..BF (must match prev2 >= 0xE0 || prev3 >= 0xF0)

// Given that all complete sequences ending before `block_start` validated cleanly,
// backtrack at most 3 bytes if an incomplete multibyte prefix straddled `block_start`,
// then walk forward with scalar `utf8_validate` to pinpoint the exact failing byte index.
static inline int
jiffy_utf8_find_err_offset(
    const unsigned char* data, size_t size, size_t block_start, size_t* err_offset)
{
    if(err_offset == NULL) {
        return 0;
    }
    size_t pos = block_start;
    if(pos >= 1 && data[pos - 1] >= 0xC0) {
        pos -= 1;
    } else if(pos >= 2 && data[pos - 2] >= 0xE0) {
        pos -= 2;
    } else if(pos >= 3 && data[pos - 3] >= 0xF0) {
        pos -= 3;
    }
    while(pos < size) {
        if(data[pos] < 0x80) {
            pos++;
            continue;
        }
        size_t ulen = utf8_validate(data + pos, size - pos);
        if(ulen == 0) {
            *err_offset = pos;
            return 0;
        }
        pos += ulen;
    }
    *err_offset = (size > 0) ? (size - 1) : 0; // LCOV_EXCL_LINE
    return 0; // LCOV_EXCL_LINE
}

// Tier 0: Portable 64-bit SWAR ASCII skip + scalar utf8_validate fallback
static JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_fallback(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    size_t i = 0;
    while(i + 8 <= size) {
        uint64_t w;
        memcpy(&w, data + i, 8);
        if((w & 0x8080808080808080ULL) == 0) {
            i += 8;
            continue;
        }
        while(i < size && data[i] < 0x80) {
            i++;
        }
        if(i >= size) {
            return 1;
        }
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) {
                *err_offset = i;
            }
            return 0;
        }
        i += ulen;
    }
    while(i < size) {
        if(data[i] < 0x80) {
            i++;
            continue;
        }
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) {
                *err_offset = i;
            }
            return 0;
        }
        i += ulen;
    }
    return 1;
}

#if defined(__x86_64__) || defined(_M_X64) || defined(__aarch64__) || defined(_M_ARM64)
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_arr_b1_hi[16] = {
    0x02, 0x02, 0x02, 0x02, 0x02, 0x02, 0x02, 0x02,
    0x80, 0x80, 0x80, 0x80, 0x21, 0x01, 0x15, 0x49
};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_arr_b1_lo[16] = {
    0xE7, 0xA3, 0x83, 0x83, 0x8B, 0xCB, 0xCB, 0xCB,
    0xCB, 0xCB, 0xCB, 0xCB, 0xCB, 0xDB, 0xCB, 0xCB
};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_arr_b2_hi[16] = {
    0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01,
    0xE6, 0xAE, 0xBA, 0xBA, 0x01, 0x01, 0x01, 0x01
};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_arr_max_inc16[16] = {
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xEF, 0xDF, 0xBF
};
#endif

#if defined(__x86_64__) || defined(_M_X64)

static inline unsigned int
jiffy_utf8_ctz32(unsigned int mask)
{
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx;
    _BitScanForward(&idx, (unsigned long)mask);
    return (unsigned int)idx;
#else
    return (unsigned int)__builtin_ctz(mask);
#endif
}

// Tier 1: x86-64 baseline SSE2 (16-byte _mm_movemask_epi8 + ctz ASCII skip + utf8_validate)
static JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_sse2(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    size_t i = 0;
    while(i + 16 <= size) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(data + i));
        int mask = _mm_movemask_epi8(v);
        if(mask == 0) {
            i += 16;
            continue;
        }
        i += (size_t)jiffy_utf8_ctz32((unsigned int)mask);
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) {
                *err_offset = i;
            }
            return 0;
        }
        i += ulen;
    }
    while(i < size) {
        if(data[i] < 0x80) {
            i++;
            continue;
        }
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) {
                *err_offset = i;
            }
            return 0;
        }
        i += ulen;
    }
    return 1;
}

// Tier 2: SSE4.2 + SSSE3 16-byte Keiser-Lemire 3-shuffle lookup validator
static JIFFY_UTF8_UNUSED JIFFY_UTF8_TARGET_SSE42 int
jiffy_utf8_validate_sse42(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    const __m128i tbl_b1_hi = _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_hi);
    const __m128i tbl_b1_lo = _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_lo);
    const __m128i tbl_b2_hi = _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b2_hi);
    const __m128i max_inc   = _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_max_inc16);
    const __m128i mask_0f   = _mm_set1_epi32(0x0F0F0F0F);
    const __m128i v_df      = _mm_set1_epi32((int)0xDFDFDFDFu);
    const __m128i v_ef      = _mm_set1_epi32((int)0xEFEFEFEFu);
    const __m128i v_7f      = _mm_set1_epi32(0x7F7F7F7F);
    const __m128i v_80      = _mm_set1_epi32((int)0x80808080u);

    __m128i prev_input      = _mm_setzero_si128();
    __m128i prev_incomplete = _mm_setzero_si128();
    size_t i = 0;

    while(i + 16 <= size) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(data + i));
        if(_mm_movemask_epi8(v) == 0) {
            if(JIFFY_UNLIKELY(!_mm_testz_si128(prev_incomplete, prev_incomplete))) {
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            }
            prev_incomplete = _mm_setzero_si128();
            do {
                prev_input = v;
                i += 16;
                if(i + 16 > size) {
                    goto tail;
                }
                v = _mm_loadu_si128((const __m128i*)(const void*)(data + i));
            } while(_mm_movemask_epi8(v) == 0);
        }

        __m128i prev1 = _mm_alignr_epi8(v, prev_input, 15);
        __m128i prev2 = _mm_alignr_epi8(v, prev_input, 14);
        __m128i prev3 = _mm_alignr_epi8(v, prev_input, 13);

        __m128i b1_hi = _mm_shuffle_epi8(tbl_b1_hi, _mm_and_si128(_mm_srli_epi16(prev1, 4), mask_0f));
        __m128i b1_lo = _mm_shuffle_epi8(tbl_b1_lo, _mm_and_si128(prev1, mask_0f));
        __m128i b2_hi = _mm_shuffle_epi8(tbl_b2_hi, _mm_and_si128(_mm_srli_epi16(v, 4), mask_0f));
        __m128i sc    = _mm_and_si128(_mm_and_si128(b1_hi, b1_lo), b2_hi);

        __m128i gt2    = _mm_subs_epu8(prev2, v_df);
        __m128i gt3    = _mm_subs_epu8(prev3, v_ef);
        __m128i must23 = _mm_and_si128(_mm_adds_epu8(_mm_or_si128(gt2, gt3), v_7f), v_80);
        __m128i err    = _mm_xor_si128(sc, must23);

        if(JIFFY_UNLIKELY(!_mm_testz_si128(err, err))) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }

        prev_input      = v;
        prev_incomplete = _mm_subs_epu8(v, max_inc);
        i += 16;
    }

tail:
    if(i < size) {
        unsigned char tail_buf[16];
        _mm_storeu_si128((__m128i*)(void*)tail_buf, _mm_setzero_si128());
        memcpy(tail_buf, data + i, size - i);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail_buf);

        __m128i prev1 = _mm_alignr_epi8(v, prev_input, 15);
        __m128i prev2 = _mm_alignr_epi8(v, prev_input, 14);
        __m128i prev3 = _mm_alignr_epi8(v, prev_input, 13);

        __m128i b1_hi = _mm_shuffle_epi8(tbl_b1_hi, _mm_and_si128(_mm_srli_epi16(prev1, 4), mask_0f));
        __m128i b1_lo = _mm_shuffle_epi8(tbl_b1_lo, _mm_and_si128(prev1, mask_0f));
        __m128i b2_hi = _mm_shuffle_epi8(tbl_b2_hi, _mm_and_si128(_mm_srli_epi16(v, 4), mask_0f));
        __m128i sc    = _mm_and_si128(_mm_and_si128(b1_hi, b1_lo), b2_hi);

        __m128i gt2    = _mm_subs_epu8(prev2, v_df);
        __m128i gt3    = _mm_subs_epu8(prev3, v_ef);
        __m128i must23 = _mm_and_si128(_mm_adds_epu8(_mm_or_si128(gt2, gt3), v_7f), v_80);
        __m128i err    = _mm_or_si128(_mm_xor_si128(sc, must23), _mm_subs_epu8(v, max_inc));

        if(JIFFY_UNLIKELY(!_mm_testz_si128(err, err))) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
        return 1;
    }

    if(JIFFY_UNLIKELY(!_mm_testz_si128(prev_incomplete, prev_incomplete))) {
        return jiffy_utf8_find_err_offset(data, size, i, err_offset);
    }
    return 1;
}

// Tier 3: AVX2 32-byte Keiser-Lemire 3-shuffle lookup validator
static JIFFY_UTF8_UNUSED JIFFY_UTF8_TARGET_AVX2 int
jiffy_utf8_validate_avx2(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    const __m256i tbl_b1_hi = _mm256_broadcastsi128_si256(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_hi));
    const __m256i tbl_b1_lo = _mm256_broadcastsi128_si256(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_lo));
    const __m256i tbl_b2_hi = _mm256_broadcastsi128_si256(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b2_hi));
    const __m256i max_inc = _mm256_setr_epi32(
        -1, -1, -1, -1, -1, -1, -1, (int)0xBFDFEFFFu);
    const __m256i mask_0f = _mm256_set1_epi32(0x0F0F0F0F);
    const __m256i v_df    = _mm256_set1_epi32((int)0xDFDFDFDFu);
    const __m256i v_ef    = _mm256_set1_epi32((int)0xEFEFEFEFu);
    const __m256i v_7f    = _mm256_set1_epi32(0x7F7F7F7F);
    const __m256i v_80    = _mm256_set1_epi32((int)0x80808080u);

    __m256i prev_input      = _mm256_setzero_si256();
    __m256i prev_incomplete = _mm256_setzero_si256();
    size_t i = 0;

    while(i + 32 <= size) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(data + i));
        if(_mm256_movemask_epi8(v) == 0) {
            if(JIFFY_UNLIKELY(!_mm256_testz_si256(prev_incomplete, prev_incomplete))) {
#if defined(_MSC_VER) && !defined(__clang__)
                _mm256_zeroupper();
#endif
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            }
            prev_incomplete = _mm256_setzero_si256();
            do {
                prev_input = v;
                i += 32;
                if(i + 32 > size) {
                    goto tail;
                }
                v = _mm256_loadu_si256((const __m256i*)(const void*)(data + i));
            } while(_mm256_movemask_epi8(v) == 0);
        }

        __m256i prev_cross = _mm256_permute2x128_si256(prev_input, v, 0x21);
        __m256i prev1 = _mm256_alignr_epi8(v, prev_cross, 15);
        __m256i prev2 = _mm256_alignr_epi8(v, prev_cross, 14);
        __m256i prev3 = _mm256_alignr_epi8(v, prev_cross, 13);

        __m256i b1_hi = _mm256_shuffle_epi8(tbl_b1_hi, _mm256_and_si256(_mm256_srli_epi16(prev1, 4), mask_0f));
        __m256i b1_lo = _mm256_shuffle_epi8(tbl_b1_lo, _mm256_and_si256(prev1, mask_0f));
        __m256i b2_hi = _mm256_shuffle_epi8(tbl_b2_hi, _mm256_and_si256(_mm256_srli_epi16(v, 4), mask_0f));
        __m256i sc    = _mm256_and_si256(_mm256_and_si256(b1_hi, b1_lo), b2_hi);

        __m256i gt2    = _mm256_subs_epu8(prev2, v_df);
        __m256i gt3    = _mm256_subs_epu8(prev3, v_ef);
        __m256i must23 = _mm256_and_si256(_mm256_adds_epu8(_mm256_or_si256(gt2, gt3), v_7f), v_80);
        __m256i err    = _mm256_xor_si256(sc, must23);

        if(JIFFY_UNLIKELY(!_mm256_testz_si256(err, err))) {
#if defined(_MSC_VER) && !defined(__clang__)
            _mm256_zeroupper();
#endif
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }

        prev_input      = v;
        prev_incomplete = _mm256_subs_epu8(v, max_inc);
        i += 32;
    }

tail:
    if(i < size) {
        unsigned char tail_buf[32];
        _mm256_storeu_si256((__m256i*)(void*)tail_buf, _mm256_setzero_si256());
        memcpy(tail_buf, data + i, size - i);
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)tail_buf);

        __m256i prev_cross = _mm256_permute2x128_si256(prev_input, v, 0x21);
        __m256i prev1 = _mm256_alignr_epi8(v, prev_cross, 15);
        __m256i prev2 = _mm256_alignr_epi8(v, prev_cross, 14);
        __m256i prev3 = _mm256_alignr_epi8(v, prev_cross, 13);

        __m256i b1_hi = _mm256_shuffle_epi8(tbl_b1_hi, _mm256_and_si256(_mm256_srli_epi16(prev1, 4), mask_0f));
        __m256i b1_lo = _mm256_shuffle_epi8(tbl_b1_lo, _mm256_and_si256(prev1, mask_0f));
        __m256i b2_hi = _mm256_shuffle_epi8(tbl_b2_hi, _mm256_and_si256(_mm256_srli_epi16(v, 4), mask_0f));
        __m256i sc    = _mm256_and_si256(_mm256_and_si256(b1_hi, b1_lo), b2_hi);

        __m256i gt2    = _mm256_subs_epu8(prev2, v_df);
        __m256i gt3    = _mm256_subs_epu8(prev3, v_ef);
        __m256i must23 = _mm256_and_si256(_mm256_adds_epu8(_mm256_or_si256(gt2, gt3), v_7f), v_80);
        __m256i err    = _mm256_or_si256(_mm256_xor_si256(sc, must23), _mm256_subs_epu8(v, max_inc));

        int bad = !_mm256_testz_si256(err, err);
#if defined(_MSC_VER) && !defined(__clang__)
        _mm256_zeroupper();
#endif
        if(JIFFY_UNLIKELY(bad)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
        return 1;
    }

    {
        int bad = !_mm256_testz_si256(prev_incomplete, prev_incomplete);
#if defined(_MSC_VER) && !defined(__clang__)
        _mm256_zeroupper();
#endif
        if(JIFFY_UNLIKELY(bad)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
    }
    return 1;
}

#ifdef JIFFY_UTF8_HAVE_AVX512
// Tier 4: AVX-512 (F + BW + VL) 64-byte Keiser-Lemire 3-shuffle lookup validator
static JIFFY_UTF8_UNUSED JIFFY_UTF8_TARGET_AVX512 int
jiffy_utf8_validate_avx512(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    const __m512i tbl_b1_hi = _mm512_broadcast_i32x4(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_hi));
    const __m512i tbl_b1_lo = _mm512_broadcast_i32x4(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b1_lo));
    const __m512i tbl_b2_hi = _mm512_broadcast_i32x4(
        _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_arr_b2_hi));
    const __m512i max_inc = _mm512_setr_epi32(
        -1, -1, -1, -1, -1, -1, -1, -1,
        -1, -1, -1, -1, -1, -1, -1, (int)0xBFDFEFFFu);
    const __m512i mask_0f = _mm512_set1_epi32(0x0F0F0F0F);
    const __m512i v_df    = _mm512_set1_epi32((int)0xDFDFDFDFu);
    const __m512i v_ef    = _mm512_set1_epi32((int)0xEFEFEFEFu);
    const __m512i v_7f    = _mm512_set1_epi32(0x7F7F7F7F);
    const __m512i v_80    = _mm512_set1_epi32((int)0x80808080u);

    __m512i prev_input      = _mm512_setzero_si512();
    __m512i prev_incomplete = _mm512_setzero_si512();
    size_t i = 0;

    while(i + 64 <= size) {
        __m512i v = _mm512_loadu_si512((const void*)(data + i));
        if(_mm512_test_epi8_mask(v, v_80) == 0) {
            if(JIFFY_UNLIKELY(_mm512_test_epi8_mask(prev_incomplete, prev_incomplete) != 0)) {
#if defined(_MSC_VER) && !defined(__clang__)
                _mm256_zeroupper();
#endif
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            }
            prev_incomplete = _mm512_setzero_si512();
            do {
                prev_input = v;
                i += 64;
                if(i + 64 > size) {
                    goto tail;
                }
                v = _mm512_loadu_si512((const void*)(data + i));
            } while(_mm512_test_epi8_mask(v, v_80) == 0);
        }

        __m512i prev_cross = _mm512_alignr_epi32(v, prev_input, 12);
        __m512i prev1 = _mm512_alignr_epi8(v, prev_cross, 15);
        __m512i prev2 = _mm512_alignr_epi8(v, prev_cross, 14);
        __m512i prev3 = _mm512_alignr_epi8(v, prev_cross, 13);

        __m512i b1_hi = _mm512_shuffle_epi8(tbl_b1_hi, _mm512_and_si512(_mm512_srli_epi16(prev1, 4), mask_0f));
        __m512i b1_lo = _mm512_shuffle_epi8(tbl_b1_lo, _mm512_and_si512(prev1, mask_0f));
        __m512i b2_hi = _mm512_shuffle_epi8(tbl_b2_hi, _mm512_and_si512(_mm512_srli_epi16(v, 4), mask_0f));
        __m512i sc    = _mm512_and_si512(_mm512_and_si512(b1_hi, b1_lo), b2_hi);

        __m512i gt2    = _mm512_subs_epu8(prev2, v_df);
        __m512i gt3    = _mm512_subs_epu8(prev3, v_ef);
        __m512i must23 = _mm512_and_si512(_mm512_adds_epu8(_mm512_or_si512(gt2, gt3), v_7f), v_80);
        __m512i err    = _mm512_xor_si512(sc, must23);

        if(JIFFY_UNLIKELY(_mm512_test_epi8_mask(err, err) != 0)) {
#if defined(_MSC_VER) && !defined(__clang__)
            _mm256_zeroupper();
#endif
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }

        prev_input      = v;
        prev_incomplete = _mm512_subs_epu8(v, max_inc);
        i += 64;
    }

tail:
    if(i < size) {
        __mmask64 tail_mask = (__mmask64)(((uint64_t)1 << (size - i)) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(tail_mask, (const void*)(data + i));

        __m512i prev_cross = _mm512_alignr_epi32(v, prev_input, 12);
        __m512i prev1 = _mm512_alignr_epi8(v, prev_cross, 15);
        __m512i prev2 = _mm512_alignr_epi8(v, prev_cross, 14);
        __m512i prev3 = _mm512_alignr_epi8(v, prev_cross, 13);

        __m512i b1_hi = _mm512_shuffle_epi8(tbl_b1_hi, _mm512_and_si512(_mm512_srli_epi16(prev1, 4), mask_0f));
        __m512i b1_lo = _mm512_shuffle_epi8(tbl_b1_lo, _mm512_and_si512(prev1, mask_0f));
        __m512i b2_hi = _mm512_shuffle_epi8(tbl_b2_hi, _mm512_and_si512(_mm512_srli_epi16(v, 4), mask_0f));
        __m512i sc    = _mm512_and_si512(_mm512_and_si512(b1_hi, b1_lo), b2_hi);

        __m512i gt2    = _mm512_subs_epu8(prev2, v_df);
        __m512i gt3    = _mm512_subs_epu8(prev3, v_ef);
        __m512i must23 = _mm512_and_si512(_mm512_adds_epu8(_mm512_or_si512(gt2, gt3), v_7f), v_80);
        __m512i err    = _mm512_or_si512(_mm512_xor_si512(sc, must23), _mm512_subs_epu8(v, max_inc));

        int bad = (_mm512_test_epi8_mask(err, err) != 0);
#if defined(_MSC_VER) && !defined(__clang__)
        _mm256_zeroupper();
#endif
        if(JIFFY_UNLIKELY(bad)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
        return 1;
    }

    {
        int bad = (_mm512_test_epi8_mask(prev_incomplete, prev_incomplete) != 0);
#if defined(_MSC_VER) && !defined(__clang__)
        _mm256_zeroupper();
#endif
        if(JIFFY_UNLIKELY(bad)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
    }
    return 1;
}
#endif // JIFFY_UTF8_HAVE_AVX512

#ifndef JIFFY_FORCE_ISA
typedef int (*jiffy_utf8_validate_fn)(const unsigned char*, size_t, size_t*);

static inline void
jiffy_utf8_cpuid(uint32_t leaf, uint32_t subleaf, uint32_t out[4])
{
#if defined(_MSC_VER)
    int info[4];
    __cpuidex(info, (int)leaf, (int)subleaf);
    out[0] = (uint32_t)info[0];
    out[1] = (uint32_t)info[1];
    out[2] = (uint32_t)info[2];
    out[3] = (uint32_t)info[3];
#else
    __asm__ volatile(
        "cpuid"
        : "=a"(out[0]), "=b"(out[1]), "=c"(out[2]), "=d"(out[3])
        : "a"(leaf), "c"(subleaf));
#endif
}

static inline uint64_t
jiffy_utf8_xgetbv0(void)
{
#if defined(_MSC_VER) && !defined(__clang__)
    return (uint64_t)_xgetbv(0);
#else
    uint32_t eax_val, edx_val;
    __asm__ volatile(
        ".byte 0x0f, 0x01, 0xd0"
        : "=a"(eax_val), "=d"(edx_val)
        : "c"(0));
    return ((uint64_t)edx_val << 32) | eax_val;
#endif
}

static int jiffy_utf8_validate_dispatch_init(
    const unsigned char* data, size_t size, size_t* err_offset);

static jiffy_utf8_validate_fn jiffy_utf8_validator_ptr = jiffy_utf8_validate_dispatch_init;

static int
jiffy_utf8_validate_dispatch_init(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    jiffy_utf8_validate_fn fn = jiffy_utf8_validate_sse2;
    uint32_t regs0[4];
    jiffy_utf8_cpuid(0, 0, regs0);
    uint32_t max_leaf = regs0[0];

    if(max_leaf >= 1) {
        uint32_t regs1[4];
        jiffy_utf8_cpuid(1, 0, regs1);
        uint32_t ecx1 = regs1[2];
        // SSSE3 (bit 9) + SSE4.1 (bit 19) + SSE4.2 (bit 20)
        const uint32_t sse42_req = (1u << 9) | (1u << 19) | (1u << 20);
        if((ecx1 & sse42_req) == sse42_req) {
            fn = jiffy_utf8_validate_sse42;
            // OSXSAVE (bit 27) + AVX (bit 28)
            const uint32_t osxsave_avx = (1u << 27) | (1u << 28);
            if(max_leaf >= 7 && (ecx1 & osxsave_avx) == osxsave_avx) {
                uint64_t xcr0 = jiffy_utf8_xgetbv0();
                if((xcr0 & 0x06ULL) == 0x06ULL) {
                    uint32_t regs7[4];
                    jiffy_utf8_cpuid(7, 0, regs7);
                    uint32_t ebx7 = regs7[1];
                    // AVX2 (bit 5)
                    if((ebx7 & (1u << 5)) != 0) {
                        fn = jiffy_utf8_validate_avx2;
#ifdef JIFFY_UTF8_HAVE_AVX512
                        // AVX-512F (16) + AVX-512BW (30) + AVX-512VL (31) + XCR0 ZMM/opmask (0xE6)
                        const uint32_t avx512_req = (1u << 16) | (1u << 30) | (1u << 31);
                        if((xcr0 & 0xE6ULL) == 0xE6ULL && (ebx7 & avx512_req) == avx512_req) {
                            fn = jiffy_utf8_validate_avx512;
                        }
#endif
                    }
                }
            }
        }
    }

    jiffy_utf8_validator_ptr = fn;
    return fn(data, size, err_offset);
}
#endif // !JIFFY_FORCE_ISA

#elif defined(__aarch64__) || defined(_M_ARM64)

// Tier 5: ARM64 NEON 16-byte Keiser-Lemire 3-shuffle lookup validator
static JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_neon(
    const unsigned char* data, size_t size, size_t* err_offset)
{
    const uint8x16_t tbl_b1_hi = vld1q_u8(jiffy_utf8_arr_b1_hi);
    const uint8x16_t tbl_b1_lo = vld1q_u8(jiffy_utf8_arr_b1_lo);
    const uint8x16_t tbl_b2_hi = vld1q_u8(jiffy_utf8_arr_b2_hi);
    const uint8x16_t max_inc   = vld1q_u8(jiffy_utf8_arr_max_inc16);
    const uint8x16_t mask_0f   = vdupq_n_u8(0x0F);
    const uint8x16_t v_df      = vdupq_n_u8(0xDF);
    const uint8x16_t v_ef      = vdupq_n_u8(0xEF);
    const uint8x16_t v_7f      = vdupq_n_u8(0x7F);
    const uint8x16_t v_80      = vdupq_n_u8(0x80);

    uint8x16_t prev_input      = vdupq_n_u8(0);
    uint8x16_t prev_incomplete = vdupq_n_u8(0);
    size_t i = 0;

    while(i + 16 <= size) {
        uint8x16_t v = vld1q_u8(data + i);
        if(vmaxvq_u8(v) < 0x80) {
            if(JIFFY_UNLIKELY(vmaxvq_u8(prev_incomplete) != 0)) {
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            }
            prev_incomplete = vdupq_n_u8(0);
            do {
                prev_input = v;
                i += 16;
                if(i + 16 > size) {
                    goto tail;
                }
                v = vld1q_u8(data + i);
            } while(vmaxvq_u8(v) < 0x80);
        }

        uint8x16_t prev1 = vextq_u8(prev_input, v, 15);
        uint8x16_t prev2 = vextq_u8(prev_input, v, 14);
        uint8x16_t prev3 = vextq_u8(prev_input, v, 13);

        uint8x16_t b1_hi = vqtbl1q_u8(tbl_b1_hi, vshrq_n_u8(prev1, 4));
        uint8x16_t b1_lo = vqtbl1q_u8(tbl_b1_lo, vandq_u8(prev1, mask_0f));
        uint8x16_t b2_hi = vqtbl1q_u8(tbl_b2_hi, vshrq_n_u8(v, 4));
        uint8x16_t sc    = vandq_u8(vandq_u8(b1_hi, b1_lo), b2_hi);

        uint8x16_t gt2    = vqsubq_u8(prev2, v_df);
        uint8x16_t gt3    = vqsubq_u8(prev3, v_ef);
        uint8x16_t must23 = vandq_u8(vqaddq_u8(vorrq_u8(gt2, gt3), v_7f), v_80);
        uint8x16_t err    = veorq_u8(sc, must23);

        if(JIFFY_UNLIKELY(vmaxvq_u8(err) != 0)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }

        prev_input      = v;
        prev_incomplete = vqsubq_u8(v, max_inc);
        i += 16;
    }

tail:
    if(i < size) {
        uint8_t tail_buf[16];
        vst1q_u8(tail_buf, vdupq_n_u8(0));
        memcpy(tail_buf, data + i, size - i);
        uint8x16_t v = vld1q_u8(tail_buf);

        uint8x16_t prev1 = vextq_u8(prev_input, v, 15);
        uint8x16_t prev2 = vextq_u8(prev_input, v, 14);
        uint8x16_t prev3 = vextq_u8(prev_input, v, 13);

        uint8x16_t b1_hi = vqtbl1q_u8(tbl_b1_hi, vshrq_n_u8(prev1, 4));
        uint8x16_t b1_lo = vqtbl1q_u8(tbl_b1_lo, vandq_u8(prev1, mask_0f));
        uint8x16_t b2_hi = vqtbl1q_u8(tbl_b2_hi, vshrq_n_u8(v, 4));
        uint8x16_t sc    = vandq_u8(vandq_u8(b1_hi, b1_lo), b2_hi);

        uint8x16_t gt2    = vqsubq_u8(prev2, v_df);
        uint8x16_t gt3    = vqsubq_u8(prev3, v_ef);
        uint8x16_t must23 = vandq_u8(vqaddq_u8(vorrq_u8(gt2, gt3), v_7f), v_80);
        uint8x16_t err    = vorrq_u8(veorq_u8(sc, must23), vqsubq_u8(v, max_inc));

        if(JIFFY_UNLIKELY(vmaxvq_u8(err) != 0)) {
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
        return 1;
    }

    if(JIFFY_UNLIKELY(vmaxvq_u8(prev_incomplete) != 0)) {
        return jiffy_utf8_find_err_offset(data, size, i, err_offset);
    }
    return 1;
}

#endif // arch selection

// Validates UTF-8 over data[0..size-1].
// Returns 1 if valid UTF-8.
// Returns 0 if invalid UTF-8, and sets *err_offset (if err_offset != NULL) to the
// EXACT byte index (0 <= *err_offset < size) where the first invalid UTF-8 sequence
// starts (identical to where a scalar loop calling utf8_validate() fails!).
static inline int
utf8_validate_range_errpos(
    const unsigned char* data, size_t size, size_t* err_offset)
{
#ifdef JIFFY_FORCE_ISA
  #if JIFFY_FORCE_ISA == 0
    return jiffy_utf8_validate_fallback(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 1) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_sse2(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 2) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_sse42(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 3) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_avx2(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 4) && (defined(__x86_64__) || defined(_M_X64)) && defined(JIFFY_UTF8_HAVE_AVX512)
    return jiffy_utf8_validate_avx512(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 4) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_avx2(data, size, err_offset);
  #elif (JIFFY_FORCE_ISA == 5) && (defined(__aarch64__) || defined(_M_ARM64))
    return jiffy_utf8_validate_neon(data, size, err_offset);
  #else
    return jiffy_utf8_validate_fallback(data, size, err_offset);
  #endif
#else
    if(size < 8) {
        size_t i = 0;
        while(i < size) {
            if(data[i] < 0x80) {
                i++;
                continue;
            }
            size_t ulen = utf8_validate(data + i, size - i);
            if(JIFFY_UNLIKELY(ulen == 0)) {
                if(err_offset != NULL) {
                    *err_offset = i;
                }
                return 0;
            }
            i += ulen;
        }
        return 1;
    }
  #if defined(__x86_64__) || defined(_M_X64)
    return jiffy_utf8_validator_ptr(data, size, err_offset);
  #elif defined(__aarch64__) || defined(_M_ARM64)
    return jiffy_utf8_validate_neon(data, size, err_offset);
  #else
    return jiffy_utf8_validate_fallback(data, size, err_offset);
  #endif
#endif
}

// Validate a whole range UTF-8 codepoints
static inline int
utf8_validate_range(const unsigned char* data, size_t size)
{
    return utf8_validate_range_errpos(data, size, NULL);
}

static inline int
unicode_to_utf8(int c, unsigned char* buf)
{
    if(c < 0x80) {
        buf[0] = (unsigned char)c;
        return 1;
    } else if(c < 0x800) {
        buf[0] = (unsigned char)(0xC0 + (c >> 6));
        buf[1] = (unsigned char)(0x80 + (c & 0x3F));
        return 2;
    } else if(c < 0x10000) {
        if(c < 0xD800 || (c > 0xDFFF)) {
            buf[0] = (unsigned char)(0xE0 + (c >> 12));
            buf[1] = (unsigned char)(0x80 + ((c >> 6) & 0x3F));
            buf[2] = (unsigned char)(0x80 + (c & 0x3F));
            return 3;
        } else {
            return -1;
        }
    } else if(c <= 0x10FFFF) {
        buf[0] = (unsigned char)(0xF0 + (c >> 18));
        buf[1] = (unsigned char)(0x80 + ((c >> 12) & 0x3F));
        buf[2] = (unsigned char)(0x80 + ((c >> 6) & 0x3F));
        buf[3] = (unsigned char)(0x80 + (c & 0x3F));
        return 4;
    }
    return -1;
}

static inline int
unicode_from_pair(int hi, int lo)
{
    if(hi < 0xD800 || hi >= 0xDC00) return -1;
    if(lo < 0xDC00 || lo > 0xDFFF) return -1;
    return ((hi & 0x3FF) << 10) + (lo & 0x3FF) + 0x10000;
}

static inline int
unicode_uescape(int val, unsigned char* p)
{
    int n;
    if(val < 0x10000) {
        p[0] = '\\';
        p[1] = 'u';
        if(int_to_hex(val, p+2) < 0) {
            return -1;
        }
        return 6;
    } else if (val <= 0x10FFFF) {
        n = val - 0x10000;
        p[0] = '\\';
        p[1] = 'u';
        if(int_to_hex((0xD800 | ((n >> 10) & 0x03FF)), p+2) < 0) {
            return -1;
        }
        p[6] = '\\';
        p[7] = 'u';
        if(int_to_hex((0xDC00 | (n & 0x03FF)), p+8) < 0) {
            return -1;
        }
        return 12;
    }
    return -1;
}

#endif // JIFFY_UTF8_H
