// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.
//
// Structure the scan-ahead logic so it's both readable and so that Clang and
// GCC will auto-vectorize the code. For the auto-vectorizer we want to have a
// loop with a known bound and no early exit, which is a bit tricky, since the
// whole idea is to exit when we find a "stop" character. To get the best of
// both worlds, scan 32 bytes at a time and then have an outer loop around that
//
// We get auto-vectorization by default with Clang (MacOS 15+) and GCC (14+)
//
// Clang
// ===
// % cc -S -O3 -Rpass='.*vectoriz.*' -I "$ERL_INC" -I c_src  -c c_src/jiffy.c  -o jiffy.s 2>&1 | grep -i -w 'vectorized' | grep simd
// c_src/jiffy_simd.h:22:61: remark: Vectorized horizontal reduction with cost -112 and with tree size 3 [-Rpass=slp-vectorizer]
// c_src/jiffy_simd.h:22:61: remark: Vectorized horizontal reduction with cost -87 and with tree size 3 [-Rpass=slp-vectorizer]
//
// GCC
// ====
// % gcc-14 -S -O3 -fopt-info-vec-all -I "$ERL_INC" -I c_src  -c c_src/jiffy.c -o jiffy.s 2>&1 | grep -i -w 'optimized'| grep simd
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 16 byte vectors
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 16 byte vectors
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 16 byte vectors
//
// If we know we'll deploy on the same architecture we're compiling on we can
// use -march=native and get even better vectorization with 32 byte chunks at a
// time
//
// GCC /w -march=native
// ====
// % gcc-14 -march=native -S -O3 -fopt-info-vec-all -I "$ERL_INC" -I c_src  -c c_src/jiffy.c -o jiffy.s 2>&1 | grep -i -w 'optimized'| grep simd
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 32 byte vectors
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 32 byte vectors
// c_src/jiffy_simd.h:21:23: optimized: loop vectorized using 32 byte vectors

#ifndef JIFFY_SIMD_H
#define JIFFY_SIMD_H

#include <stddef.h>
#include <stdint.h>
#if !defined(__STDC_HOSTED__) || __STDC_HOSTED__
  #include <string.h>
  #define JIFFY_RAW_MEMCPY memcpy
  #define JIFFY_RAW_MEMSET memset
  #define JIFFY_RAW_MEMCMP memcmp
#else
  #define JIFFY_RAW_MEMCPY __builtin_memcpy
  #define JIFFY_RAW_MEMSET __builtin_memset
  #define JIFFY_RAW_MEMCMP __builtin_memcmp
#endif
#ifndef JIFFY_RESTRICT
  #define JIFFY_RESTRICT
#endif
#if defined(_MSC_VER) && !defined(inline) && !defined(__cplusplus)
  #define inline __inline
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

#define JIFFY_SIMD_BLOCK_SIZE 32

static inline unsigned int
jiffy_block_has_stop(const unsigned char* JIFFY_RESTRICT p)
{
    unsigned int bad = 0;
    for (int i = 0; i < JIFFY_SIMD_BLOCK_SIZE; i++) {
        unsigned char c = p[i];
        bad |= (unsigned)(c < 0x20) | (unsigned)(c >= 0x80) | (unsigned)(c == '"') | (unsigned)(c == '\\');
    }
    return bad;
}

static inline size_t
jiffy_scan_ascii_string_body(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + JIFFY_SIMD_BLOCK_SIZE <= len && !jiffy_block_has_stop(p + i)) {
        i += JIFFY_SIMD_BLOCK_SIZE;
    }
    while (i < len && p[i] >= 0x20 && p[i] < 0x80 && p[i] != '"' && p[i] != '\\') {
        i++;
    }
    return i;
}

// Variant of the scan which lets UTF-8 multi-byte sequences pass through. This
// so we can scan a whole block and then validate it as a block later.
static inline unsigned int
jiffy_block_has_utf8_stop(const unsigned char* JIFFY_RESTRICT p)
{
    unsigned int bad = 0;
    for (int i = 0; i < JIFFY_SIMD_BLOCK_SIZE; i++) {
        unsigned char c = p[i];
        bad |= (unsigned)(c < 0x20) | (unsigned)(c == '"') | (unsigned)(c == '\\');
    }
    return bad;
}

static inline size_t
jiffy_scan_utf8_string_body(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + JIFFY_SIMD_BLOCK_SIZE <= len && !jiffy_block_has_utf8_stop(p + i)) {
        i += JIFFY_SIMD_BLOCK_SIZE;
    }
    while (i < len && p[i] >= 0x20 && p[i] != '"' && p[i] != '\\') {
        i++;
    }
    return i;
}

// Stage-1 hardware-SIMD raw container fast-skip for {max_depth, N}:
//   - x86-64 AVX2 + BMI1 + PCLMULQDQ (runtime-dispatched via CPUID + XGETBV)
//   - x86-64 SSE2 baseline (4x16B movemask + 6-step GF(2) prefix-XOR)
//   - ARM64 NEON (4x16B pairwise bitmask + vmull_p64 / GF(2) prefix-XOR)
//   - Non-x86-64 / Non-ARM64 or JIFFY_NO_SIMD: zero-overhead return 0
#if defined(JIFFY_NO_SIMD) || \
    !(defined(__x86_64__) || defined(_M_X64) || defined(__aarch64__) || defined(_M_ARM64))

static inline void jiffy_simd_raw_init(void) {}
static inline int jiffy_skip_raw_container_fast(
    const unsigned char* p, size_t len, size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    (void)p; (void)len; (void)start; (void)limit; (void)out_close_idx; (void)out_is_empty;
    return 0;
}

#else

#if defined(__GNUC__) || defined(__clang__)
  #define JIFFY_SIMD_UNUSED __attribute__((unused))
#else
  #define JIFFY_SIMD_UNUSED
#endif

#if defined(__x86_64__) || defined(_M_X64)
  #define JIFFY_RAW_X86_64 1
  #if defined(_MSC_VER) && !defined(__clang__)
    #include <intrin.h>
    #include <immintrin.h>
    #define JIFFY_RAW_TARGET_AVX2
    #define JIFFY_RAW_VZEROUPPER() _mm256_zeroupper()
  #elif defined(_MSC_VER)
    #include <intrin.h>
    #include <immintrin.h>
    #define JIFFY_RAW_TARGET_AVX2 __attribute__((target("avx2,bmi,pclmul")))
    #define JIFFY_RAW_VZEROUPPER() ((void)0)
  #else
    #include <cpuid.h>
    #include <x86intrin.h>
    #define JIFFY_RAW_TARGET_AVX2 __attribute__((target("avx2,bmi,pclmul")))
    #define JIFFY_RAW_VZEROUPPER() ((void)0)
  #endif
#elif defined(__aarch64__) || defined(_M_ARM64)
  #define JIFFY_RAW_ARM64 1
  #include <arm_neon.h>
#endif

static inline size_t jiffy_raw_ctz64(uint64_t mask)
{
#if defined(_MSC_VER) && !defined(__clang__)
    unsigned long idx;
    _BitScanForward64(&idx, mask);
    return (size_t)idx;
#else
    return (size_t)__builtin_ctzll(mask);
#endif
}

static inline uint64_t jiffy_prefix_xor_swar(uint64_t m)
{
    m ^= m << 1; m ^= m << 2; m ^= m << 4;
    m ^= m << 8; m ^= m << 16; m ^= m << 32;
    return m;
}

static inline uint64_t jiffy_find_escaped(uint64_t bslash, uint64_t* prev_escaped)
{
    if (JIFFY_LIKELY((bslash | *prev_escaped) == 0)) return 0;
    const uint64_t odd_bits = 0xAAAAAAAAAAAAAAAAULL;
    uint64_t p = *prev_escaped, b = bslash & ~p, starts = b & ~(b << 1);
    uint64_t even_span = (b + (starts & ~odd_bits)) ^ b;
    uint64_t odd_sum   = b + (starts & odd_bits);
    *prev_escaped = (odd_sum < b) ? 1ULL : 0ULL;
    return p | (even_span & odd_bits) | ((odd_sum ^ b) & ~odd_bits);
}

enum {
    JIFFY_RAW_ST_OBJ_KEY_OR_END = 0, JIFFY_RAW_ST_OBJ_KEY = 1, JIFFY_RAW_ST_COLON = 2,
    JIFFY_RAW_ST_ARR_VAL_OR_END = 3, JIFFY_RAW_ST_VAL     = 4, JIFFY_RAW_ST_COMMA_OR_END = 5
};

typedef struct {
    uint64_t stack_bits, prev_in_string, prev_escaped;
    size_t   skip_bytes, close_idx;
    int      depth, state, outer_empty, awaiting_str_close, str_next_state;
} jiffy_raw_state_t;

typedef struct { uint64_t bad_str, ws, quote, bslash; } jiffy_raw_masks_t;

static inline size_t jiffy_raw_skip_digits(const unsigned char* p, size_t i, size_t limit)
{
    while (i + 8 <= limit) {
        uint64_t v;
        JIFFY_RAW_MEMCPY(&v, p + i, 8);
        if ((((v + 0x4646464646464646ULL) | (v - 0x3030303030303030ULL)) & 0x8080808080808080ULL) != 0) break;
        i += 8;
    }
    while (i < limit && (unsigned)(p[i] - '0') <= 9u) i++;
    return i;
}

static inline size_t jiffy_raw_scan_number(const unsigned char* p, size_t i, size_t limit)
{
    if (p[i] == '-' && ++i >= limit) return 0;
    if (p[i] == '0') {
        if (++i < limit && (unsigned)(p[i] - '0') <= 9u) return 0;
    } else if ((unsigned)(p[i] - '1') <= 8u) {
        i = jiffy_raw_skip_digits(p, i + 1, limit);
    } else {
        return 0;
    }
    if (i < limit && p[i] == '.') {
        if (++i >= limit || (unsigned)(p[i] - '0') > 9u) return 0;
        i = jiffy_raw_skip_digits(p, i + 1, limit);
    }
    if (i < limit && ((p[i] | 0x20) == 'e')) {
        i++;
        if (i < limit && (p[i] == '+' || p[i] == '-')) i++;
        if (i >= limit || (unsigned)(p[i] - '0') > 9u) return 0;
        i = jiffy_raw_skip_digits(p, i + 1, limit);
    }
    return (i < limit) ? i : 0;
}

static inline int jiffy_raw_consume_str(
    jiffy_raw_state_t* st, size_t bit, uint64_t str_close, uint64_t bad_str,
    uint64_t valid_mask, uint64_t* io_active, int next_state)
{
    uint64_t after_open = (bit == 63) ? 0ULL : (~0ULL << (bit + 1));
    uint64_t close_cand = str_close & after_open;
    if (JIFFY_LIKELY(close_cand != 0)) {
        size_t close_bit = jiffy_raw_ctz64(close_cand);
        if ((bad_str & (((1ULL << close_bit) - 1ULL) & after_open)) != 0) return 0;
        st->state = next_state;
        *io_active &= (close_bit == 63) ? 0ULL : (~0ULL << (close_bit + 1));
    } else {
        if ((bad_str & after_open & valid_mask) != 0) return 0;
        st->awaiting_str_close = 1;
        st->str_next_state = next_state;
        *io_active = 0;
    }
    return 1;
}

static inline int jiffy_raw_step_chunk(
    jiffy_raw_state_t* st, const unsigned char* p, size_t pos, size_t chunk_len, size_t limit,
    uint64_t valid_mask, const jiffy_raw_masks_t* m, uint64_t escaped, uint64_t clean_quotes, uint64_t pxor)
{
    uint64_t in_string_full = pxor ^ st->prev_in_string;
    st->prev_in_string = 0ULL - (in_string_full >> 63);

    uint64_t bad_esc = 0, esc_valid = escaped & valid_mask;
    while (JIFFY_UNLIKELY(esc_valid != 0)) {
        size_t eb = jiffy_raw_ctz64(esc_valid);
        unsigned char ec = p[pos + eb];
        if (ec != '"' && ec != '\\' && ec != '/' && ec != 'b' &&
            ec != 'f' && ec != 'n'  && ec != 'r' && ec != 't') {
            bad_esc |= (1ULL << eb);
        }
        esc_valid &= esc_valid - 1ULL;
    }

    uint64_t in_string = in_string_full & valid_mask;
    uint64_t str_open  = clean_quotes & in_string;
    uint64_t str_close = clean_quotes & (~in_string) & valid_mask;
    uint64_t bad_str   = m->bad_str | bad_esc;
    uint64_t active    = ((~(in_string | clean_quotes | m->ws)) | str_open | str_close) & valid_mask;

    if (JIFFY_UNLIKELY(st->skip_bytes > 0)) {
        active &= (~0ULL << st->skip_bytes);
        st->skip_bytes = 0;
    }
    if (st->awaiting_str_close) {
        if (str_close == 0) return ((bad_str & valid_mask) == 0) ? 2 : 0;
        size_t close_bit = jiffy_raw_ctz64(str_close);
        if ((bad_str & ((1ULL << close_bit) - 1ULL)) != 0) return 0;
        st->awaiting_str_close = 0;
        st->state = st->str_next_state;
        active &= (close_bit == 63) ? 0ULL : (~0ULL << (close_bit + 1));
    }

    while (active != 0) {
        size_t bit = jiffy_raw_ctz64(active), idx = pos + bit, span_end = 0;
        unsigned char c = p[idx];
        switch (st->state) {
            case JIFFY_RAW_ST_OBJ_KEY_OR_END:
                if (c == '}') {
                    if (--st->depth == 0) { st->close_idx = idx; return 1; }
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                if (st->depth == 1) st->outer_empty = 0;
                /* fallthrough */
            case JIFFY_RAW_ST_OBJ_KEY:
                if (c != '"' || !jiffy_raw_consume_str(st, bit, str_close, bad_str, valid_mask, &active, JIFFY_RAW_ST_COLON)) return 0;
                continue;
            case JIFFY_RAW_ST_COLON:
                if (c != ':') return 0;
                st->state = JIFFY_RAW_ST_VAL;
                active &= active - 1ULL;
                continue;
            case JIFFY_RAW_ST_ARR_VAL_OR_END:
                if (c == ']') {
                    if (--st->depth == 0) { st->close_idx = idx; return 1; }
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                /* fallthrough */
            case JIFFY_RAW_ST_VAL:
                if (st->depth == 1) st->outer_empty = 0;
                if (c == '"') {
                    if (!jiffy_raw_consume_str(st, bit, str_close, bad_str, valid_mask, &active, JIFFY_RAW_ST_COMMA_OR_END)) return 0;
                    continue;
                }
                if (c == '{' || c == '[') {
                    if (st->depth >= 64) return 0;
                    st->stack_bits = (c == '{') ? (st->stack_bits | (1ULL << st->depth)) : (st->stack_bits & ~(1ULL << st->depth));
                    st->state = (c == '{') ? JIFFY_RAW_ST_OBJ_KEY_OR_END : JIFFY_RAW_ST_ARR_VAL_OR_END;
                    st->depth++;
                    active &= active - 1ULL;
                    continue;
                }
                if ((unsigned)(c - '0') <= 9u || c == '-') {
                    span_end = jiffy_raw_scan_number(p, idx, limit);
                    if (span_end == 0) return 0;
                } else if (c == 't' || c == 'f' || c == 'n') {
                    const char* lit = (c == 't') ? "true" : ((c == 'f') ? "false" : "null");
                    size_t llen = (c == 'f') ? 5 : 4;
                    if (idx + llen > limit || JIFFY_RAW_MEMCMP(p + idx, lit, llen) != 0) return 0;
                    span_end = idx + llen;
                } else {
                    return 0;
                }
                st->state = JIFFY_RAW_ST_COMMA_OR_END;
                if (bit + (span_end - idx) < chunk_len) {
                    active &= (~0ULL << (bit + (span_end - idx)));
                } else {
                    active = 0;
                    st->skip_bytes = bit + (span_end - idx) - chunk_len;
                }
                continue;
            case JIFFY_RAW_ST_COMMA_OR_END: {
                int is_obj = (int)((st->stack_bits >> (st->depth - 1)) & 1ULL);
                if (c == ',') {
                    st->state = is_obj ? JIFFY_RAW_ST_OBJ_KEY : JIFFY_RAW_ST_VAL;
                    active &= active - 1ULL;
                    continue;
                }
                if (c == (is_obj ? '}' : ']')) {
                    if (--st->depth == 0) { st->close_idx = idx; return 1; }
                    active &= active - 1ULL;
                    continue;
                }
                return 0;
            }
            default:
                return 0;
        }
    }
    return 2;
}

#define JIFFY_RAW_DRIVER_LOOP(CLASSIFY_BLK64, PXOR_EXPR, CLEANUP_STMT) \
    jiffy_raw_state_t st = { (p[start] == '{') ? 1ULL : 0ULL, 0, 0, 0, 0, 1, \
        (p[start] == '{') ? JIFFY_RAW_ST_OBJ_KEY_OR_END : JIFFY_RAW_ST_ARR_VAL_OR_END, 1, 0, 0 }; \
    for (size_t pos = start + 1; pos < limit; ) { \
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos); \
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) { \
            st.skip_bytes -= chunk_len; pos += chunk_len; continue; \
        } \
        unsigned char tail[64]; \
        const unsigned char* blk = p + pos; \
        if (JIFFY_UNLIKELY(len - pos < 64)) { \
            JIFFY_RAW_MEMSET(tail, 0, 64); JIFFY_RAW_MEMCPY(tail, p + pos, chunk_len); blk = tail; \
        } \
        jiffy_raw_masks_t m = {0, 0, 0, 0}; \
        CLASSIFY_BLK64 \
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL); \
        uint64_t escaped = jiffy_find_escaped(m.bslash & valid_mask, &st.prev_escaped); \
        uint64_t clean_quotes = (m.quote & valid_mask) & ~escaped; \
        uint64_t pxor = (PXOR_EXPR); \
        int rc = jiffy_raw_step_chunk(&st, p, pos, chunk_len, limit, valid_mask, &m, escaped, clean_quotes, pxor); \
        if (rc != 2) { \
            if (rc == 1) { *out_close_idx = st.close_idx; if (out_is_empty) *out_is_empty = st.outer_empty; } \
            CLEANUP_STMT; return rc; \
        } \
        pos += chunk_len; \
    } \
    CLEANUP_STMT; return 0

#if defined(JIFFY_RAW_X86_64)

static inline void jiffy_sse2_classify16(
    const unsigned char* blk, unsigned int sh, __m128i v20, __m128i vq, __m128i vb,
    __m128i vnl, __m128i vcr, __m128i vtb, jiffy_raw_masks_t* m)
{
    __m128i v = _mm_loadu_si128((const __m128i*)(const void*)blk);
    __m128i ws = _mm_or_si128(_mm_or_si128(_mm_cmpeq_epi8(v, v20), _mm_cmpeq_epi8(v, vnl)),
                              _mm_or_si128(_mm_cmpeq_epi8(v, vcr), _mm_cmpeq_epi8(v, vtb)));
    m->bad_str |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmplt_epi8(v, v20)) << sh;
    m->ws      |= (uint64_t)(uint32_t)_mm_movemask_epi8(ws) << sh;
    m->quote   |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vq)) << sh;
    m->bslash  |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vb)) << sh;
}

static JIFFY_SIMD_UNUSED int jiffy_skip_raw_sse2(
    const unsigned char* p, size_t len, size_t start, size_t limit, size_t* out_close_idx, int* out_is_empty)
{
    const __m128i v20 = _mm_set1_epi8(0x20), vq = _mm_set1_epi8('"'), vb = _mm_set1_epi8('\\');
    const __m128i vnl = _mm_set1_epi8('\n'), vcr = _mm_set1_epi8('\r'), vtb = _mm_set1_epi8('\t');
    JIFFY_RAW_DRIVER_LOOP({
        jiffy_sse2_classify16(blk,      0,  v20, vq, vb, vnl, vcr, vtb, &m);
        jiffy_sse2_classify16(blk + 16, 16, v20, vq, vb, vnl, vcr, vtb, &m);
        jiffy_sse2_classify16(blk + 32, 32, v20, vq, vb, vnl, vcr, vtb, &m);
        jiffy_sse2_classify16(blk + 48, 48, v20, vq, vb, vnl, vcr, vtb, &m);
    }, jiffy_prefix_xor_swar(clean_quotes), (void)0);
}

JIFFY_RAW_TARGET_AVX2
static JIFFY_SIMD_UNUSED int jiffy_skip_raw_avx2(
    const unsigned char* p, size_t len, size_t start, size_t limit, size_t* out_close_idx, int* out_is_empty)
{
    const __m256i ws_lut = _mm256_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0,
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m256i v20 = _mm256_set1_epi8(0x20), vq = _mm256_set1_epi8('"'), vb = _mm256_set1_epi8('\\');
    const __m128i ones = _mm_set1_epi8((char)-1);
    JIFFY_RAW_DRIVER_LOOP({
        __m256i v0 = _mm256_loadu_si256((const __m256i*)(const void*)blk);
        __m256i v1 = _mm256_loadu_si256((const __m256i*)(const void*)(blk + 32));
        m.bad_str = ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpgt_epi8(v20, v1)) << 32) |
                     (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpgt_epi8(v20, v0));
        m.ws      = ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v1, _mm256_shuffle_epi8(ws_lut, v1))) << 32) |
                     (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v0, _mm256_shuffle_epi8(ws_lut, v0)));
        m.quote   = ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v1, vq)) << 32) |
                     (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v0, vq));
        m.bslash  = ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v1, vb)) << 32) |
                     (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v0, vb));
    }, (uint64_t)_mm_cvtsi128_si64(_mm_clmulepi64_si128(_mm_cvtsi64_si128((int64_t)clean_quotes), ones, 0)),
    JIFFY_RAW_VZEROUPPER());
}

typedef int (*jiffy_skip_raw_fn_t)(const unsigned char*, size_t, size_t, size_t, size_t*, int*);
static int jiffy_skip_raw_auto(const unsigned char*, size_t, size_t, size_t, size_t*, int*);
static JIFFY_SIMD_UNUSED jiffy_skip_raw_fn_t g_jiffy_skip_raw_fn = jiffy_skip_raw_auto;

static inline void jiffy_x86_cpuid(int leaf, int subleaf, uint32_t out[4])
{
#if defined(_MSC_VER)
    int info[4];
    __cpuidex(info, leaf, subleaf);
    for (int k = 0; k < 4; k++) out[k] = (uint32_t)info[k];
#else
    __cpuid_count(leaf, subleaf, out[0], out[1], out[2], out[3]);
#endif
}

static inline void jiffy_simd_raw_init(void)
{
#if !defined(JIFFY_RAW_FORCE_SSE2)
    uint32_t r0[4] = {0}, r1[4] = {0}, r7[4] = {0};
    jiffy_x86_cpuid(0, 0, r0);
    if (r0[0] >= 7) {
        jiffy_x86_cpuid(1, 0, r1);
        if ((r1[2] & ((1u << 1) | (1u << 27) | (1u << 28))) == ((1u << 1) | (1u << 27) | (1u << 28))) {
#if defined(_MSC_VER) && !defined(__clang__)
            uint64_t xcr0 = (uint64_t)_xgetbv(0);
#else
            uint32_t eax = 0, edx = 0;
            __asm__ __volatile__(".byte 0x0f, 0x01, 0xd0" : "=a"(eax), "=d"(edx) : "c"(0));
            uint64_t xcr0 = ((uint64_t)edx << 32) | (uint64_t)eax;
#endif
            jiffy_x86_cpuid(7, 0, r7);
            if ((xcr0 & 0x06ULL) == 0x06ULL && (r7[1] & ((1u << 3) | (1u << 5))) == ((1u << 3) | (1u << 5))) {
                g_jiffy_skip_raw_fn = jiffy_skip_raw_avx2;
                return;
            }
        }
    }
#endif
    g_jiffy_skip_raw_fn = jiffy_skip_raw_sse2;
}

static JIFFY_SIMD_UNUSED int jiffy_skip_raw_auto(
    const unsigned char* p, size_t len, size_t start, size_t limit, size_t* out_close_idx, int* out_is_empty)
{
    jiffy_simd_raw_init();
    return g_jiffy_skip_raw_fn(p, len, start, limit, out_close_idx, out_is_empty);
}

#elif defined(JIFFY_RAW_ARM64)

static inline void jiffy_simd_raw_init(void) {}

static inline uint64_t jiffy_neon_movemask64(uint8x16_t p0, uint8x16_t p1, uint8x16_t p2, uint8x16_t p3, uint8x16_t bm)
{
    uint8x16_t s0 = vpaddq_u8(vandq_u8(p0, bm), vandq_u8(p1, bm));
    uint8x16_t s1 = vpaddq_u8(vandq_u8(p2, bm), vandq_u8(p3, bm));
    uint8x16_t s2 = vpaddq_u8(s0, s1);
    return vgetq_lane_u64(vreinterpretq_u64_u8(vpaddq_u8(s2, s2)), 0);
}

static inline uint64_t jiffy_neon_prefix_xor(uint64_t q)
{
#if defined(__ARM_FEATURE_CRYPTO)
    return vgetq_lane_u64(vreinterpretq_u64_p128(vmull_p64((poly64_t)q, (poly64_t)~0ULL)), 0);
#else
    return jiffy_prefix_xor_swar(q);
#endif
}

static inline int jiffy_skip_raw_neon(
    const unsigned char* p, size_t len, size_t start, size_t limit, size_t* out_close_idx, int* out_is_empty)
{
    static const uint8_t ws_tbl[16] = { ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0 };
    static const uint8_t weights[16] = { 1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128 };
    const uint8x16_t ws_lut = vld1q_u8(ws_tbl), bm = vld1q_u8(weights), mask0f = vdupq_n_u8(0x0F);
    const int8x16_t v20s = vdupq_n_s8(0x20);
    const uint8x16_t vq = vdupq_n_u8('"'), vb = vdupq_n_u8('\\');
    JIFFY_RAW_DRIVER_LOOP({
        uint8x16_t v0 = vld1q_u8(blk);
        uint8x16_t v1 = vld1q_u8(blk + 16);
        uint8x16_t v2 = vld1q_u8(blk + 32);
        uint8x16_t v3 = vld1q_u8(blk + 48);
        m.bad_str = jiffy_neon_movemask64(
            vcltq_s8(vreinterpretq_s8_u8(v0), v20s), vcltq_s8(vreinterpretq_s8_u8(v1), v20s),
            vcltq_s8(vreinterpretq_s8_u8(v2), v20s), vcltq_s8(vreinterpretq_s8_u8(v3), v20s), bm);
        m.ws = jiffy_neon_movemask64(
            vceqq_u8(v0, vqtbl1q_u8(ws_lut, vandq_u8(v0, mask0f))), vceqq_u8(v1, vqtbl1q_u8(ws_lut, vandq_u8(v1, mask0f))),
            vceqq_u8(v2, vqtbl1q_u8(ws_lut, vandq_u8(v2, mask0f))), vceqq_u8(v3, vqtbl1q_u8(ws_lut, vandq_u8(v3, mask0f))), bm);
        m.quote  = jiffy_neon_movemask64(vceqq_u8(v0, vq), vceqq_u8(v1, vq), vceqq_u8(v2, vq), vceqq_u8(v3, vq), bm);
        m.bslash = jiffy_neon_movemask64(vceqq_u8(v0, vb), vceqq_u8(v1, vb), vceqq_u8(v2, vb), vceqq_u8(v3, vb), bm);
    }, jiffy_neon_prefix_xor(clean_quotes), (void)0);
}

#endif

#undef JIFFY_RAW_DRIVER_LOOP

static inline int jiffy_skip_raw_container_fast(
    const unsigned char* p, size_t len, size_t start, size_t limit, size_t* out_close_idx, int* out_is_empty)
{
    if (limit > len) limit = len;
    if (start + 1 >= limit) return 0;
    unsigned char open_c = p[start];
    if (open_c != '{' && open_c != '[') return 0;
    if (p[start + 1] == ((open_c == '{') ? '}' : ']')) {
        *out_close_idx = start + 1;
        if (out_is_empty) *out_is_empty = 1;
        return 1;
    }
#if defined(JIFFY_RAW_ARM64)
    return jiffy_skip_raw_neon(p, len, start, limit, out_close_idx, out_is_empty);
#else
    return g_jiffy_skip_raw_fn(p, len, start, limit, out_close_idx, out_is_empty);
#endif
}

#endif // !JIFFY_NO_SIMD && (x86_64 || ARM64)

#endif
