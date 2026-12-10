// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#ifndef JIFFY_UTF8_H
#define JIFFY_UTF8_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#if defined(__x86_64__) || defined(_M_X64)
  #ifdef _MSC_VER
    #include <intrin.h>
  #endif
  #include <immintrin.h>
#elif defined(__aarch64__) || defined(_M_ARM64)
  #include <arm_neon.h>
#endif

#ifndef JIFFY_RESTRICT
  #define JIFFY_RESTRICT
#endif
#ifndef JIFFY_LIKELY
  #define JIFFY_LIKELY(x)   (x)
  #define JIFFY_UNLIKELY(x) (x)
#endif
#if defined(__GNUC__) || defined(__clang__)
  #define JIFFY_UTF8_TARGET_SSSE3 __attribute__((target("ssse3")))
  #define JIFFY_UTF8_TARGET_AVX2  __attribute__((target("avx2")))
  #define JIFFY_UTF8_UNUSED       __attribute__((unused))
#else
  #define JIFFY_UTF8_TARGET_SSSE3
  #define JIFFY_UTF8_TARGET_AVX2
  #define JIFFY_UTF8_UNUSED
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
    unsigned char* h = (unsigned char*) p;
    int ret;

    if(hexvals[*(h+0)] == 255) return -1;
    if(hexvals[*(h+1)] == 255) return -1;
    if(hexvals[*(h+2)] == 255) return -1;
    if(hexvals[*(h+3)] == 255) return -1;

    ret = (hexvals[*(h+0)] << 12)
        + (hexvals[*(h+1)] << 8)
        + (hexvals[*(h+2)] << 4)
        + (hexvals[*(h+3)] << 0);

    return ret;
}

static inline int
int_to_hex(int val, unsigned char* p)
{
    if(val < 0 || val > 65535)
        return -1;

    p[0] = hexdigits[(val >> 12) & 0xF];
    p[1] = hexdigits[(val >> 8) & 0xF];
    p[2] = hexdigits[(val >> 4) & 0xF];
    p[3] = hexdigits[val & 0xF];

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

// Keiser-Lemire 3-nibble-shuffle SIMD UTF-8 validation with exact error offset.
static inline int
jiffy_utf8_validate_scalar(const unsigned char* data, size_t size, size_t i, size_t* err_offset)
{
    while(i < size) {
        if(data[i] < 0x80) { i++; continue; }
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) *err_offset = i;
            return 0;
        }
        i += ulen;
    }
    return 1;
}

static inline int
jiffy_utf8_find_err_offset(const unsigned char* data, size_t size, size_t pos, size_t* err_offset)
{
    if(err_offset == NULL) return 0;
    if(pos >= 1 && data[pos - 1] >= 0xC0) pos -= 1;
    else if(pos >= 2 && data[pos - 2] >= 0xE0) pos -= 2;
    else if(pos >= 3 && data[pos - 3] >= 0xF0) pos -= 3;
    if(!jiffy_utf8_validate_scalar(data, size, pos, err_offset)) return 0;
    *err_offset = (size > 0) ? (size - 1) : 0; // LCOV_EXCL_LINE
    return 0; // LCOV_EXCL_LINE
}

// Tier 0: Portable 8-byte SWAR ASCII skip + scalar utf8_validate
static inline JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_fallback(const unsigned char* data, size_t size, size_t* err_offset)
{
    size_t i = 0;
    while(i + 8 <= size) {
        uint64_t w;
        memcpy(&w, data + i, 8);
        if((w & 0x8080808080808080ULL) == 0) { i += 8; continue; }
        while(i < size && data[i] < 0x80) i++;
        if(i >= size) return 1;
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) *err_offset = i;
            return 0;
        }
        i += ulen;
    }
    return jiffy_utf8_validate_scalar(data, size, i, err_offset);
}

#if defined(__x86_64__) || defined(_M_X64) || defined(__aarch64__) || defined(_M_ARM64)
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_b1_hi[16] = {
    0x02,0x02,0x02,0x02,0x02,0x02,0x02,0x02, 0x80,0x80,0x80,0x80,0x21,0x01,0x15,0x49};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_b1_lo[16] = {
    0xE7,0xA3,0x83,0x83,0x8B,0xCB,0xCB,0xCB, 0xCB,0xCB,0xCB,0xCB,0xCB,0xDB,0xCB,0xCB};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_b2_hi[16] = {
    0x01,0x01,0x01,0x01,0x01,0x01,0x01,0x01, 0xE6,0xAE,0xBA,0xBA,0x01,0x01,0x01,0x01};
static const uint8_t JIFFY_UTF8_UNUSED jiffy_utf8_max_inc[16] = {
    0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF, 0xFF,0xFF,0xFF,0xFF,0xFF,0xEF,0xDF,0xBF};
#endif

#if defined(__x86_64__) || defined(_M_X64)
#if defined(_MSC_VER) && !defined(__clang__)
  #define JIFFY_UTF8_ZEROUPPER() _mm256_zeroupper()
#else
  #define JIFFY_UTF8_ZEROUPPER() ((void)0)
#endif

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

// Tier 1: x86-64 baseline SSE2 (16B movemask + ctz ASCII skip + utf8_validate)
static JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_sse2(const unsigned char* data, size_t size, size_t* err_offset)
{
    size_t i = 0;
    while(i + 16 <= size) {
        int mask = _mm_movemask_epi8(_mm_loadu_si128((const __m128i*)(const void*)(data + i)));
        if(mask == 0) { i += 16; continue; }
        i += (size_t)jiffy_utf8_ctz32((unsigned int)mask);
        size_t ulen = utf8_validate(data + i, size - i);
        if(JIFFY_UNLIKELY(ulen == 0)) {
            if(err_offset != NULL) *err_offset = i;
            return 0;
        }
        i += ulen;
    }
    return jiffy_utf8_validate_scalar(data, size, i, err_offset);
}

// Tier 2: SSSE3 16-byte Keiser-Lemire 3-nibble-shuffle validator
static inline JIFFY_UTF8_TARGET_SSSE3 __m128i
jiffy_utf8_ssse3_err(__m128i v, __m128i prev_in)
{
    const __m128i m0f = _mm_set1_epi32(0x0F0F0F0F);
    __m128i p1 = _mm_alignr_epi8(v, prev_in, 15);
    __m128i b1h = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b1_hi), _mm_and_si128(_mm_srli_epi16(p1, 4), m0f));
    __m128i b1l = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b1_lo), _mm_and_si128(p1, m0f));
    __m128i b2h = _mm_shuffle_epi8(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b2_hi), _mm_and_si128(_mm_srli_epi16(v, 4), m0f));
    __m128i gt2 = _mm_subs_epu8(_mm_alignr_epi8(v, prev_in, 14), _mm_set1_epi32((int)0xDFDFDFDFu));
    __m128i gt3 = _mm_subs_epu8(_mm_alignr_epi8(v, prev_in, 13), _mm_set1_epi32((int)0xEFEFEFEFu));
    __m128i must23 = _mm_and_si128(_mm_adds_epu8(_mm_or_si128(gt2, gt3), _mm_set1_epi32(0x7F7F7F7F)), _mm_set1_epi32((int)0x80808080u));
    return _mm_xor_si128(_mm_and_si128(_mm_and_si128(b1h, b1l), b2h), must23);
}

static JIFFY_UTF8_UNUSED JIFFY_UTF8_TARGET_SSSE3 int
jiffy_utf8_validate_ssse3(const unsigned char* data, size_t size, size_t* err_offset)
{
    const __m128i max_inc = _mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_max_inc);
    const __m128i zero = _mm_setzero_si128();
    __m128i prev_in = zero, prev_inc = zero;
    size_t i = 0;
    while(i + 16 <= size) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(data + i));
        if(_mm_movemask_epi8(v) == 0) {
            if(JIFFY_UNLIKELY(_mm_movemask_epi8(_mm_cmpeq_epi8(prev_inc, zero)) != 0xFFFF))
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            prev_in = v; prev_inc = zero; i += 16;
            continue;
        }
        if(JIFFY_UNLIKELY(_mm_movemask_epi8(_mm_cmpeq_epi8(jiffy_utf8_ssse3_err(v, prev_in), zero)) != 0xFFFF))
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        prev_in = v; prev_inc = _mm_subs_epu8(v, max_inc); i += 16;
    }
    if(i < size) {
        unsigned char tail[16];
        _mm_storeu_si128((__m128i*)(void*)tail, zero);
        memcpy(tail, data + i, size - i);
        __m128i err = jiffy_utf8_ssse3_err(_mm_loadu_si128((const __m128i*)(const void*)tail), prev_in);
        return (_mm_movemask_epi8(_mm_cmpeq_epi8(err, zero)) == 0xFFFF) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
    }
    return (_mm_movemask_epi8(_mm_cmpeq_epi8(prev_inc, zero)) == 0xFFFF) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
}

// Tier 3: AVX2 32-byte Keiser-Lemire 3-nibble-shuffle validator
static inline JIFFY_UTF8_TARGET_AVX2 __m256i
jiffy_utf8_avx2_err(__m256i v, __m256i prev_in)
{
    const __m256i m0f = _mm256_set1_epi32(0x0F0F0F0F);
    __m256i pc = _mm256_permute2x128_si256(prev_in, v, 0x21);
    __m256i p1 = _mm256_alignr_epi8(v, pc, 15);
    __m256i b1h = _mm256_shuffle_epi8(_mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b1_hi)), _mm256_and_si256(_mm256_srli_epi16(p1, 4), m0f));
    __m256i b1l = _mm256_shuffle_epi8(_mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b1_lo)), _mm256_and_si256(p1, m0f));
    __m256i b2h = _mm256_shuffle_epi8(_mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i*)(const void*)jiffy_utf8_b2_hi)), _mm256_and_si256(_mm256_srli_epi16(v, 4), m0f));
    __m256i gt2 = _mm256_subs_epu8(_mm256_alignr_epi8(v, pc, 14), _mm256_set1_epi32((int)0xDFDFDFDFu));
    __m256i gt3 = _mm256_subs_epu8(_mm256_alignr_epi8(v, pc, 13), _mm256_set1_epi32((int)0xEFEFEFEFu));
    __m256i must23 = _mm256_and_si256(_mm256_adds_epu8(_mm256_or_si256(gt2, gt3), _mm256_set1_epi32(0x7F7F7F7F)), _mm256_set1_epi32((int)0x80808080u));
    return _mm256_xor_si256(_mm256_and_si256(_mm256_and_si256(b1h, b1l), b2h), must23);
}

static JIFFY_UTF8_UNUSED JIFFY_UTF8_TARGET_AVX2 int
jiffy_utf8_validate_avx2(const unsigned char* data, size_t size, size_t* err_offset)
{
    const __m256i max_inc = _mm256_setr_epi32(-1, -1, -1, -1, -1, -1, -1, (int)0xBFDFEFFFu);
    const __m256i zero = _mm256_setzero_si256();
    __m256i prev_in = zero, prev_inc = zero;
    size_t i = 0;
    while(i + 32 <= size) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(data + i));
        if(_mm256_movemask_epi8(v) == 0) {
            if(JIFFY_UNLIKELY(!_mm256_testz_si256(prev_inc, prev_inc))) {
                JIFFY_UTF8_ZEROUPPER();
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            }
            prev_in = v; prev_inc = zero; i += 32;
            continue;
        }
        __m256i err = jiffy_utf8_avx2_err(v, prev_in);
        if(JIFFY_UNLIKELY(!_mm256_testz_si256(err, err))) {
            JIFFY_UTF8_ZEROUPPER();
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        }
        prev_in = v; prev_inc = _mm256_subs_epu8(v, max_inc); i += 32;
    }
    if(i < size) {
        unsigned char tail[32];
        _mm256_storeu_si256((__m256i*)(void*)tail, zero);
        memcpy(tail, data + i, size - i);
        __m256i err = jiffy_utf8_avx2_err(_mm256_loadu_si256((const __m256i*)(const void*)tail), prev_in);
        int ok = _mm256_testz_si256(err, err);
        JIFFY_UTF8_ZEROUPPER();
        return JIFFY_LIKELY(ok) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
    }
    int ok = _mm256_testz_si256(prev_inc, prev_inc);
    JIFFY_UTF8_ZEROUPPER();
    return JIFFY_LIKELY(ok) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
}

#ifndef JIFFY_UTF8_FORCE_TIER
typedef int (*jiffy_utf8_validate_fn)(const unsigned char*, size_t, size_t*);

static inline void jiffy_utf8_cpuid(uint32_t leaf, uint32_t subleaf, uint32_t out[4])
{
#ifdef _MSC_VER
    int info[4];
    __cpuidex(info, (int)leaf, (int)subleaf);
    memcpy(out, info, sizeof(info));
#else
    __asm__ volatile("cpuid" : "=a"(out[0]), "=b"(out[1]), "=c"(out[2]), "=d"(out[3]) : "a"(leaf), "c"(subleaf));
#endif
}

static int jiffy_utf8_validate_auto_init(const unsigned char*, size_t, size_t*);
static jiffy_utf8_validate_fn jiffy_utf8_validator_ptr = jiffy_utf8_validate_auto_init;

static inline void jiffy_utf8_init(void)
{
    jiffy_utf8_validate_fn fn = jiffy_utf8_validate_sse2;
    uint32_t r0[4], r1[4], r7[4];
    jiffy_utf8_cpuid(0, 0, r0);
    if(r0[0] >= 1) {
        jiffy_utf8_cpuid(1, 0, r1);
        if((r1[2] & (1u << 9)) != 0) {
            fn = jiffy_utf8_validate_ssse3;
            if(r0[0] >= 7 && (r1[2] & ((1u << 27) | (1u << 28))) == ((1u << 27) | (1u << 28))) {
#if defined(_MSC_VER) && !defined(__clang__)
                uint64_t xcr0 = (uint64_t)_xgetbv(0);
#else
                uint32_t eax_v, edx_v;
                __asm__ volatile(".byte 0x0f, 0x01, 0xd0" : "=a"(eax_v), "=d"(edx_v) : "c"(0));
                uint64_t xcr0 = ((uint64_t)edx_v << 32) | eax_v;
#endif
                if((xcr0 & 0x06ULL) == 0x06ULL) {
                    jiffy_utf8_cpuid(7, 0, r7);
                    if((r7[1] & (1u << 5)) != 0) fn = jiffy_utf8_validate_avx2;
                }
            }
        }
    }
    jiffy_utf8_validator_ptr = fn;
}

static int jiffy_utf8_validate_auto_init(const unsigned char* data, size_t size, size_t* err_offset)
{
    jiffy_utf8_init();
    return jiffy_utf8_validator_ptr(data, size, err_offset);
}
#else
static inline void jiffy_utf8_init(void) {}
#endif

#elif defined(__aarch64__) || defined(_M_ARM64)
static inline void jiffy_utf8_init(void) {}

// ARM64 compile-time inline 16-byte NEON Keiser-Lemire validator
static inline uint8x16_t jiffy_utf8_neon_err(uint8x16_t v, uint8x16_t prev_in)
{
    uint8x16_t p1 = vextq_u8(prev_in, v, 15);
    uint8x16_t b1h = vqtbl1q_u8(vld1q_u8(jiffy_utf8_b1_hi), vshrq_n_u8(p1, 4));
    uint8x16_t b1l = vqtbl1q_u8(vld1q_u8(jiffy_utf8_b1_lo), vandq_u8(p1, vdupq_n_u8(0x0F)));
    uint8x16_t b2h = vqtbl1q_u8(vld1q_u8(jiffy_utf8_b2_hi), vshrq_n_u8(v, 4));
    uint8x16_t gt2 = vqsubq_u8(vextq_u8(prev_in, v, 14), vdupq_n_u8(0xDF));
    uint8x16_t gt3 = vqsubq_u8(vextq_u8(prev_in, v, 13), vdupq_n_u8(0xEF));
    uint8x16_t must23 = vandq_u8(vqaddq_u8(vorrq_u8(gt2, gt3), vdupq_n_u8(0x7F)), vdupq_n_u8(0x80));
    return veorq_u8(vandq_u8(vandq_u8(b1h, b1l), b2h), must23);
}

static inline JIFFY_UTF8_UNUSED int
jiffy_utf8_validate_neon(const unsigned char* data, size_t size, size_t* err_offset)
{
    const uint8x16_t max_inc = vld1q_u8(jiffy_utf8_max_inc);
    const uint8x16_t zero = vdupq_n_u8(0);
    uint8x16_t prev_in = zero, prev_inc = zero;
    size_t i = 0;
    while(i + 16 <= size) {
        uint8x16_t v = vld1q_u8(data + i);
        if(vmaxvq_u8(v) < 0x80) {
            if(JIFFY_UNLIKELY(vmaxvq_u8(prev_inc) != 0))
                return jiffy_utf8_find_err_offset(data, size, i, err_offset);
            prev_in = v; prev_inc = zero; i += 16;
            continue;
        }
        if(JIFFY_UNLIKELY(vmaxvq_u8(jiffy_utf8_neon_err(v, prev_in)) != 0))
            return jiffy_utf8_find_err_offset(data, size, i, err_offset);
        prev_in = v; prev_inc = vqsubq_u8(v, max_inc); i += 16;
    }
    if(i < size) {
        uint8_t tail[16];
        vst1q_u8(tail, zero);
        memcpy(tail, data + i, size - i);
        return (vmaxvq_u8(jiffy_utf8_neon_err(vld1q_u8(tail), prev_in)) == 0) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
    }
    return (vmaxvq_u8(prev_inc) == 0) ? 1 : jiffy_utf8_find_err_offset(data, size, i, err_offset);
}
#else
static inline void jiffy_utf8_init(void) {}
#endif

static inline int
utf8_validate_range_errpos(const unsigned char* data, size_t size, size_t* err_offset)
{
#ifdef JIFFY_UTF8_FORCE_TIER
  #if JIFFY_UTF8_FORCE_TIER == 0
    return jiffy_utf8_validate_fallback(data, size, err_offset);
  #elif (JIFFY_UTF8_FORCE_TIER == 1) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_sse2(data, size, err_offset);
  #elif (JIFFY_UTF8_FORCE_TIER == 2) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_ssse3(data, size, err_offset);
  #elif (JIFFY_UTF8_FORCE_TIER == 3) && (defined(__x86_64__) || defined(_M_X64))
    return jiffy_utf8_validate_avx2(data, size, err_offset);
  #elif defined(__aarch64__) || defined(_M_ARM64)
    return jiffy_utf8_validate_neon(data, size, err_offset);
  #else
    return jiffy_utf8_validate_fallback(data, size, err_offset);
  #endif
#else
    if(size < 8) return jiffy_utf8_validate_scalar(data, size, 0, err_offset);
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
        buf[0] = c;
        return 1;
    } else if(c < 0x800) {
        buf[0] = 0xC0 + (c >> 6);
        buf[1] = 0x80 + (c & 0x3F);
        return 2;
    } else if(c < 0x10000) {
        if(c < 0xD800 || (c > 0xDFFF)) {
            buf[0] = 0xE0 + (c >> 12);
            buf[1] = 0x80 + ((c >> 6) & 0x3F);
            buf[2] = 0x80 + (c & 0x3F);
            return 3;
        } else {
            return -1;
        }
    } else if(c <= 0x10FFFF) {
        buf[0] = 0xF0 + (c >> 18);
        buf[1] = 0x80 + ((c >> 12) & 0x3F);
        buf[2] = 0x80 + ((c >> 6) & 0x3F);
        buf[3] = 0x80 + (c & 0x3F);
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
