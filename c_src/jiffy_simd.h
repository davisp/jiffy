// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.
//
// Multi-ISA runtime-dispatched SIMD kernels inspired by simdjson:
//   - JIFFY_ISA_FALLBACK (0): Portable C99 / 64-bit SWAR (any endian/arch)
//   - JIFFY_ISA_SSE2     (1): x86-64 baseline 16-byte SSE2 movemask + ctz
//   - JIFFY_ISA_SSE42    (2): 16-byte SSE4.2 + SSSE3 pshufb + PCLMULQDQ
//   - JIFFY_ISA_AVX2     (3): 32-byte AVX2 + BMI1 + PCLMULQDQ
//   - JIFFY_ISA_AVX512   (4): 64-byte AVX-512F/BW/VL masked tail loads + PCLMULQDQ
//   - JIFFY_ISA_NEON     (5): ARM64 NEON vqtbl1q_u8 + vshrn_n_u16 + vmull_p64

#ifndef JIFFY_SIMD_H
#define JIFFY_SIMD_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

#define JIFFY_SIMD_BLOCK_SIZE 32

#ifndef JIFFY_RESTRICT
  #if defined(__STDC_VERSION__) && (__STDC_VERSION__ >= 199901L)
    #define JIFFY_RESTRICT restrict
  #elif defined(_MSC_VER)
    #define JIFFY_RESTRICT __restrict
  #else
    #define JIFFY_RESTRICT
  #endif
#endif

#if (defined(WINDOWS) || defined(WIN32)) && !defined(inline) && !defined(__cplusplus)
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

#if defined(__GNUC__) || defined(__clang__)
  #define JIFFY_SIMD_UNUSED __attribute__((unused))
#else
  #define JIFFY_SIMD_UNUSED
#endif

enum {
    JIFFY_ISA_FALLBACK = 0,
    JIFFY_ISA_SSE2     = 1,
    JIFFY_ISA_SSE42    = 2,
    JIFFY_ISA_AVX2     = 3,
    JIFFY_ISA_AVX512   = 4,
    JIFFY_ISA_NEON     = 5
};

void jiffy_simd_init(void);
int jiffy_simd_active_isa(void);

// ---------------------------------------------------------------------------
// Architecture & Compiler Feature Detection
// ---------------------------------------------------------------------------

#if defined(__x86_64__) || defined(_M_X64)
  #define JIFFY_ARCH_X86_64 1
  #if defined(_MSC_VER) && !defined(__clang__)
    #include <intrin.h>
    #include <immintrin.h>
    #define JIFFY_TARGET_SSE42
    #define JIFFY_TARGET_AVX2
    #define JIFFY_TARGET_AVX512
    #define JIFFY_VZEROUPPER() _mm256_zeroupper()
    #if _MSC_VER >= 1920
      #define JIFFY_HAVE_AVX512 1
    #endif
  #elif defined(__GNUC__) || defined(__clang__)
    #if defined(_MSC_VER)
      #include <intrin.h>
      #include <immintrin.h>
    #else
      #include <cpuid.h>
      #include <x86intrin.h>
    #endif
    #define JIFFY_TARGET_SSE42  __attribute__((target("sse4.2,ssse3,pclmul")))
    #define JIFFY_TARGET_AVX2   __attribute__((target("avx2,bmi,pclmul")))
    #define JIFFY_TARGET_AVX512 __attribute__((target("avx512f,avx512bw,avx512vl,bmi,bmi2,pclmul")))
    #define JIFFY_VZEROUPPER()  ((void)0)
    #if (defined(__clang__) && __clang_major__ >= 9) || (defined(__GNUC__) && __GNUC__ >= 8)
      #define JIFFY_HAVE_AVX512 1
    #endif
  #endif
#elif defined(__aarch64__) || defined(_M_ARM64)
  #define JIFFY_ARCH_ARM64 1
  #include <arm_neon.h>
#endif

// ---------------------------------------------------------------------------
// Portable Trailing-Zero Count (precondition: mask != 0) & Safe Small Tail I/O
// ---------------------------------------------------------------------------

#if defined(_MSC_VER) && !defined(__clang__)
static inline size_t
jiffy_ctz32(uint32_t mask)
{
    unsigned long idx;
    _BitScanForward(&idx, (unsigned long)mask);
    return (size_t)idx;
}

#if defined(_M_X64) || defined(_M_ARM64)
static inline size_t
jiffy_ctz64(uint64_t mask)
{
    unsigned long idx;
    _BitScanForward64(&idx, mask);
    return (size_t)idx;
}
#else
static inline size_t
jiffy_ctz64(uint64_t mask)
{
    unsigned long idx;
    if ((uint32_t)mask != 0) {
        _BitScanForward(&idx, (unsigned long)(uint32_t)mask);
        return (size_t)idx;
    }
    _BitScanForward(&idx, (unsigned long)(uint32_t)(mask >> 32));
    return (size_t)idx + 32;
}
#endif
#elif defined(__GNUC__) || defined(__clang__)
static inline size_t
jiffy_ctz32(uint32_t mask)
{
    return (size_t)__builtin_ctz(mask);
}

static inline size_t
jiffy_ctz64(uint64_t mask)
{
    return (size_t)__builtin_ctzll(mask);
}
#else
static inline size_t
jiffy_ctz64(uint64_t x)
{
    size_t n = 0;
    if ((x & 0xFFFFFFFFULL) == 0) { n += 32; x >>= 32; }
    if ((x & 0xFFFFULL) == 0)     { n += 16; x >>= 16; }
    if ((x & 0xFFULL) == 0)       { n += 8;  x >>= 8;  }
    if ((x & 0xFULL) == 0)        { n += 4;  x >>= 4;  }
    if ((x & 0x3ULL) == 0)        { n += 2;  x >>= 2;  }
    if ((x & 0x1ULL) == 0)        { n += 1; }
    return n;
}

static inline size_t
jiffy_ctz32(uint32_t mask)
{
    return jiffy_ctz64((uint64_t)mask);
}
#endif

// Zero-pads `tail[16]` with 0x00 and copies `rem` bytes (1 <= rem <= 15) from `src`
// using 8/4/2/1 register moves without reading past `src + rem` or calling memcpy.
static inline void
jiffy_load_tail16_zero(unsigned char tail[16], const unsigned char* src, size_t rem)
{
    memset(tail, 0, 16);
    unsigned char* dst = tail;
    if (rem & 8u) { memcpy(dst, src, 8); dst += 8; src += 8; }
    if (rem & 4u) { memcpy(dst, src, 4); dst += 4; src += 4; }
    if (rem & 2u) { memcpy(dst, src, 2); dst += 2; src += 2; }
    if (rem & 1u) { *dst = *src; }
}

// Copies `n` bytes (0 <= n <= 15) from `src` to `dst` without writing past `dst + n`.
static inline void
jiffy_copy_sub16(unsigned char* dst, const unsigned char* src, size_t n)
{
    if (n & 8u) { memcpy(dst, src, 8); dst += 8; src += 8; }
    if (n & 4u) { memcpy(dst, src, 4); dst += 4; src += 4; }
    if (n & 2u) { memcpy(dst, src, 2); dst += 2; src += 2; }
    if (n & 1u) { *dst = *src; }
}

// GF(2) prefix-XOR (carry-less multiply by ~0ULL) in pure 64-bit integer ops
static inline uint64_t
jiffy_prefix_xor_swar(uint64_t m)
{
    m ^= m << 1;
    m ^= m << 2;
    m ^= m << 4;
    m ^= m << 8;
    m ^= m << 16;
    m ^= m << 32;
    return m;
}

// ---------------------------------------------------------------------------
// Stage-1 Raw Container Fast-Path Grammar & Number Validator
// ---------------------------------------------------------------------------

enum {
    JIFFY_RAW_ST_OBJ_KEY_OR_END = 0,
    JIFFY_RAW_ST_OBJ_KEY        = 1,
    JIFFY_RAW_ST_COLON          = 2,
    JIFFY_RAW_ST_ARR_VAL_OR_END = 3,
    JIFFY_RAW_ST_VAL            = 4,
    JIFFY_RAW_ST_COMMA_OR_END   = 5
};

typedef struct {
    uint64_t stack_bits;
    uint64_t prev_in_string;
    uint64_t prev_escaped;
    size_t   skip_bytes;
    size_t   close_idx;
    int      depth;
    int      state;
    int      outer_empty;
    int      awaiting_str_close;
    int      str_next_state;
} jiffy_raw_state_t;

typedef struct {
    uint64_t non_ascii;
    uint64_t ctrl;
    uint64_t ws;
    uint64_t bslash;
    uint64_t quote;
} jiffy_raw_masks_t;

// Fast 8-digit SWAR check for number scanning
static inline int
jiffy_is_8_digits(const unsigned char* p)
{
    uint64_t v;
    memcpy(&v, p, 8);
    uint64_t t1 = v + 0x4646464646464646ULL;
    uint64_t t2 = v - 0x3030303030303030ULL;
    return ((t1 | t2) & 0x8080808080808080ULL) == 0;
}

// Validates strict RFC 8259 number grammar starting at p[idx] within p[0..limit-1].
// Returns index right past the number if valid, or 0 if invalid or hitting limit.
static inline size_t
jiffy_raw_scan_number(const unsigned char* p, size_t idx, size_t limit)
{
    size_t i = idx;
    if (p[i] == '-') {
        i++;
        if (i >= limit) {
            return 0;
        }
    }
    if (p[i] == '0') {
        i++;
        if (i < limit && p[i] >= '0' && p[i] <= '9') {
            return 0; // Leading zero (e.g. 01) is invalid JSON
        }
    } else if (p[i] >= '1' && p[i] <= '9') {
        i++;
        while (i + 8 <= limit && jiffy_is_8_digits(p + i)) {
            i += 8;
        }
        while (i < limit && p[i] >= '0' && p[i] <= '9') {
            i++;
        }
    } else {
        return 0;
    }

    if (i < limit && p[i] == '.') {
        i++;
        if (i >= limit || p[i] < '0' || p[i] > '9') {
            return 0;
        }
        i++;
        while (i + 8 <= limit && jiffy_is_8_digits(p + i)) {
            i += 8;
        }
        while (i < limit && p[i] >= '0' && p[i] <= '9') {
            i++;
        }
    }

    if (i < limit && (p[i] == 'e' || p[i] == 'E')) {
        i++;
        if (i < limit && (p[i] == '+' || p[i] == '-')) {
            i++;
        }
        if (i >= limit || p[i] < '0' || p[i] > '9') {
            return 0;
        }
        i++;
        while (i < limit && p[i] >= '0' && p[i] <= '9') {
            i++;
        }
    }

    // Because a valid container closes with '}' or ']' before `limit`,
    // a number reaching `limit` cannot be inside a container closing before `limit`.
    if (i >= limit) {
        return 0;
    }
    return i;
}

static inline int
jiffy_raw_init(
    jiffy_raw_state_t* st,
    const unsigned char* p, size_t len,
    size_t start, size_t* io_limit)
{
    size_t limit = *io_limit;
    if (limit > len) {
        limit = len;
        *io_limit = limit;
    }
    if (start + 1 >= limit) {
        return 0;
    }
    unsigned char open_c = p[start];
    if (open_c != '{' && open_c != '[') {
        return 0;
    }
    st->stack_bits = (open_c == '{') ? 1ULL : 0ULL;
    st->prev_in_string = 0ULL;
    st->prev_escaped = 0ULL;
    st->skip_bytes = 0;
    st->close_idx = 0;
    st->depth = 1;
    st->state = (open_c == '{') ? JIFFY_RAW_ST_OBJ_KEY_OR_END : JIFFY_RAW_ST_ARR_VAL_OR_END;
    st->outer_empty = 1;
    st->awaiting_str_close = 0;
    st->str_next_state = 0;
    return 1;
}

// Prepares unescaped quote mask & handles backslash escape verification for a chunk.
// Returns 1 to proceed, 0 to abort immediately (fallback to decoder.c).
static inline int
jiffy_raw_prepare_quotes(
    jiffy_raw_state_t* st,
    const unsigned char* p, size_t pos, size_t limit,
    size_t* io_chunk_len, uint64_t* io_valid_mask,
    const jiffy_raw_masks_t* m,
    uint64_t* out_clean_quotes, int* out_truncated)
{
    *out_truncated = 0;
    if (JIFFY_LIKELY(((m->bslash | st->prev_escaped) == 0))) {
        *out_clean_quotes = m->quote;
        return 1;
    }

    int in_str = (int)(st->prev_in_string & 1ULL);
    uint64_t qb = m->quote | m->bslash;
    uint64_t clean_quotes = 0;

    if (st->prev_escaped) {
        qb &= ~1ULL;
        st->prev_escaped = 0;
    }

    while (qb != 0) {
        size_t bit = jiffy_ctz64(qb);
        uint64_t bbit = 1ULL << bit;
        qb &= ~bbit;

        if (!in_str) {
            if (m->bslash & bbit) {
                if (bit == 0) {
                    return 0;
                }
                *io_chunk_len = bit;
                *io_valid_mask = (1ULL << bit) - 1ULL;
                *out_truncated = 1;
                break;
            }
            in_str = 1;
            clean_quotes |= bbit;
        } else {
            if (m->quote & bbit) {
                in_str = 0;
                clean_quotes |= bbit;
            } else {
                if (pos + bit + 1 >= limit) {
                    if (bit == 0) {
                        return 0;
                    }
                    *io_chunk_len = bit;
                    *io_valid_mask = (1ULL << bit) - 1ULL;
                    *out_truncated = 1;
                    break;
                }
                unsigned char esc = p[pos + bit + 1];
                if (esc != '"' && esc != '\\' && esc != '/' &&
                    esc != 'b' && esc != 'f' && esc != 'n' &&
                    esc != 'r' && esc != 't') {
                    if (bit == 0) {
                        return 0;
                    }
                    *io_chunk_len = bit;
                    *io_valid_mask = (1ULL << bit) - 1ULL;
                    *out_truncated = 1;
                    break;
                }
                if (bit == 63) {
                    st->prev_escaped = 1;
                } else {
                    qb &= ~(1ULL << (bit + 1));
                }
            }
        }
    }

    *out_clean_quotes = clean_quotes & (*io_valid_mask);
    return 1;
}

// Processes a classified chunk using the computed `pxor = clmul(clean_quotes, ~0ULL)`.
// Returns: 1 = container closed & valid, 0 = abort/fallback, 2 = continue next chunk.
static inline int
jiffy_raw_step_chunk(
    jiffy_raw_state_t* st,
    const unsigned char* p, size_t pos, size_t chunk_len, size_t limit,
    uint64_t valid_mask, const jiffy_raw_masks_t* m,
    uint64_t clean_quotes, uint64_t pxor, int truncated_chunk)
{
    uint64_t in_string_full = pxor ^ st->prev_in_string;
    st->prev_in_string = 0ULL - (in_string_full >> 63);

    if (JIFFY_UNLIKELY(st->skip_bytes >= chunk_len)) {
        if (truncated_chunk) {
            return 0;
        }
        st->skip_bytes -= chunk_len;
        return 2;
    }

    uint64_t in_string = in_string_full & valid_mask;
    uint64_t str_open  = clean_quotes & in_string;
    uint64_t str_close = clean_quotes & (~in_string) & valid_mask;
    uint64_t str_span  = in_string | clean_quotes;
    uint64_t bad_str   = m->non_ascii | m->ctrl;
    uint64_t active    = ((~(str_span | m->ws)) | str_open | str_close) & valid_mask;

    if (JIFFY_UNLIKELY(st->skip_bytes > 0)) {
        active &= (~0ULL << st->skip_bytes);
        st->skip_bytes = 0;
    }

    if (st->awaiting_str_close) {
        if (str_close == 0) {
            if ((bad_str & valid_mask) != 0 || truncated_chunk) {
                return 0;
            }
            return 2;
        }
        size_t close_bit = jiffy_ctz64(str_close);
        uint64_t body_mask = (close_bit == 0) ? 0ULL : ((1ULL << close_bit) - 1ULL);
        if ((bad_str & body_mask) != 0) {
            return 0;
        }
        st->awaiting_str_close = 0;
        st->state = st->str_next_state;
        active &= (close_bit == 63) ? 0ULL : (~0ULL << (close_bit + 1));
    }

    while (active != 0) {
        size_t bit = jiffy_ctz64(active);
        size_t idx = pos + bit;
        unsigned char c = p[idx];

        switch (st->state) {
            case JIFFY_RAW_ST_OBJ_KEY_OR_END:
                if (c == '}') {
                    st->depth--;
                    if (st->depth == 0) {
                        st->close_idx = idx;
                        return 1;
                    }
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                if (c != '"') {
                    return 0;
                }
                if (st->depth == 1) {
                    st->outer_empty = 0;
                }
                goto handle_obj_key_str;

            case JIFFY_RAW_ST_OBJ_KEY:
                if (c != '"') {
                    return 0;
                }
            handle_obj_key_str:
                {
                    uint64_t after_open = (bit == 63) ? 0ULL : (~0ULL << (bit + 1));
                    uint64_t close_cand = str_close & after_open;
                    if (JIFFY_LIKELY(close_cand != 0)) {
                        size_t close_bit = jiffy_ctz64(close_cand);
                        uint64_t body_mask = ((1ULL << close_bit) - 1ULL) & after_open;
                        if ((bad_str & body_mask) != 0) {
                            return 0;
                        }
                        st->state = JIFFY_RAW_ST_COLON;
                        active &= (close_bit == 63) ? 0ULL : (~0ULL << (close_bit + 1));
                    } else {
                        if ((bad_str & after_open & valid_mask) != 0) {
                            return 0;
                        }
                        st->awaiting_str_close = 1;
                        st->str_next_state = JIFFY_RAW_ST_COLON;
                        active = 0;
                    }
                }
                continue;

            case JIFFY_RAW_ST_COLON:
                if (c != ':') {
                    return 0;
                }
                st->state = JIFFY_RAW_ST_VAL;
                active &= active - 1ULL;
                continue;

            case JIFFY_RAW_ST_ARR_VAL_OR_END:
                if (c == ']') {
                    st->depth--;
                    if (st->depth == 0) {
                        st->close_idx = idx;
                        return 1;
                    }
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                goto handle_val;

            case JIFFY_RAW_ST_VAL:
            handle_val:
                if (st->depth == 1) {
                    st->outer_empty = 0;
                }
                if (c == '"') {
                    uint64_t after_open = (bit == 63) ? 0ULL : (~0ULL << (bit + 1));
                    uint64_t close_cand = str_close & after_open;
                    if (JIFFY_LIKELY(close_cand != 0)) {
                        size_t close_bit = jiffy_ctz64(close_cand);
                        uint64_t body_mask = ((1ULL << close_bit) - 1ULL) & after_open;
                        if ((bad_str & body_mask) != 0) {
                            return 0;
                        }
                        st->state = JIFFY_RAW_ST_COMMA_OR_END;
                        active &= (close_bit == 63) ? 0ULL : (~0ULL << (close_bit + 1));
                    } else {
                        if ((bad_str & after_open & valid_mask) != 0) {
                            return 0;
                        }
                        st->awaiting_str_close = 1;
                        st->str_next_state = JIFFY_RAW_ST_COMMA_OR_END;
                        active = 0;
                    }
                    continue;
                }
                if (c == '{') {
                    if (st->depth >= 64) {
                        return 0;
                    }
                    st->stack_bits |= (1ULL << st->depth);
                    st->depth++;
                    st->state = JIFFY_RAW_ST_OBJ_KEY_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                if (c == '[') {
                    if (st->depth >= 64) {
                        return 0;
                    }
                    st->stack_bits &= ~(1ULL << st->depth);
                    st->depth++;
                    st->state = JIFFY_RAW_ST_ARR_VAL_OR_END;
                    active &= active - 1ULL;
                    continue;
                }
                if ((c >= '0' && c <= '9') || c == '-') {
                    size_t num_end = jiffy_raw_scan_number(p, idx, limit);
                    if (num_end == 0) {
                        return 0;
                    }
                    size_t end_bit = bit + (num_end - idx);
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    if (end_bit < chunk_len) {
                        active &= (~0ULL << end_bit);
                    } else {
                        active = 0;
                        st->skip_bytes = end_bit - chunk_len;
                    }
                    continue;
                }
                if (c == 't') {
                    if (idx + 4 > limit || memcmp(p + idx, "true", 4) != 0) {
                        return 0;
                    }
                    size_t end_bit = bit + 4;
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    if (end_bit < chunk_len) {
                        active &= (~0ULL << end_bit);
                    } else {
                        active = 0;
                        st->skip_bytes = end_bit - chunk_len;
                    }
                    continue;
                }
                if (c == 'f') {
                    if (idx + 5 > limit || memcmp(p + idx, "false", 5) != 0) {
                        return 0;
                    }
                    size_t end_bit = bit + 5;
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    if (end_bit < chunk_len) {
                        active &= (~0ULL << end_bit);
                    } else {
                        active = 0;
                        st->skip_bytes = end_bit - chunk_len;
                    }
                    continue;
                }
                if (c == 'n') {
                    if (idx + 4 > limit || memcmp(p + idx, "null", 4) != 0) {
                        return 0;
                    }
                    size_t end_bit = bit + 4;
                    st->state = JIFFY_RAW_ST_COMMA_OR_END;
                    if (end_bit < chunk_len) {
                        active &= (~0ULL << end_bit);
                    } else {
                        active = 0;
                        st->skip_bytes = end_bit - chunk_len;
                    }
                    continue;
                }
                return 0;

            case JIFFY_RAW_ST_COMMA_OR_END:
                {
                    int is_obj = (int)((st->stack_bits >> (st->depth - 1)) & 1ULL);
                    if (c == ',') {
                        st->state = is_obj ? JIFFY_RAW_ST_OBJ_KEY : JIFFY_RAW_ST_VAL;
                        active &= active - 1ULL;
                        continue;
                    }
                    if (c == (is_obj ? '}' : ']')) {
                        st->depth--;
                        if (st->depth == 0) {
                            st->close_idx = idx;
                            return 1;
                        }
                        active &= active - 1ULL;
                        continue;
                    }
                    return 0;
                }

            default:
                return 0;
        }
    }

    if (truncated_chunk) {
        return 0;
    }
    return 2;
}

// ===========================================================================
// ISA 0: PORTABLE C99 / 64-BIT SWAR FALLBACK (Any Endian / Any Arch)
// ===========================================================================

#define JIFFY_SWAR_LO     0x0101010101010101ULL
#define JIFFY_SWAR_HI     0x8080808080808080ULL
#define JIFFY_SWAR_0X20   0x2020202020202020ULL
#define JIFFY_SWAR_QUOTE  0x2222222222222222ULL
#define JIFFY_SWAR_BSLASH 0x5C5C5C5C5C5C5C5CULL
#define JIFFY_SWAR_SLASH  0x2F2F2F2F2F2F2F2FULL
#define JIFFY_SWAR_NL     0x0A0A0A0A0A0A0A0AULL
#define JIFFY_SWAR_CR     0x0D0D0D0D0D0D0D0DULL
#define JIFFY_SWAR_TAB    0x0909090909090909ULL

#define JIFFY_SWAR_HAS_ZERO(x) (((x) - JIFFY_SWAR_LO) & ~(x) & JIFFY_SWAR_HI)
#define JIFFY_SWAR_HAS_BYTE(w, rep) JIFFY_SWAR_HAS_ZERO((w) ^ (rep))

// Loads 8 bytes into a uint64_t in little-endian byte order on any endianness.
static inline uint64_t
jiffy_load_u64_le(const unsigned char* p)
{
#if (defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)) || \
    defined(__x86_64__) || defined(_M_X64) || defined(__i386__) || defined(_M_IX86) || \
    defined(__aarch64__) || defined(_M_ARM64)
    uint64_t w;
    memcpy(&w, p, 8);
    return w;
#else
    return ((uint64_t)p[0])       | ((uint64_t)p[1] << 8)  |
           ((uint64_t)p[2] << 16) | ((uint64_t)p[3] << 24) |
           ((uint64_t)p[4] << 32) | ((uint64_t)p[5] << 40) |
           ((uint64_t)p[6] << 48) | ((uint64_t)p[7] << 56);
#endif
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_fallback(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 8 <= len) {
        uint64_t w = jiffy_load_u64_le(p + i);
        uint64_t m = ((w | (w - JIFFY_SWAR_0X20)) & JIFFY_SWAR_HI) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH);
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 3);
        }
        i += 8;
    }
    while (i < len) {
        unsigned char c = p[i];
        if (c < 0x20 || c >= 0x80 || c == '"' || c == '\\') {
            return i;
        }
        i++;
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_fallback(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 8 <= len) {
        uint64_t w = jiffy_load_u64_le(p + i);
        uint64_t m = ((w | (w - JIFFY_SWAR_0X20)) & JIFFY_SWAR_HI) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_SLASH);
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 3);
        }
        i += 8;
    }
    while (i < len) {
        unsigned char c = p[i];
        if (c < 0x20 || c >= 0x80 || c == '"' || c == '\\' || c == '/') {
            return i;
        }
        i++;
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_fallback(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 8 <= len) {
        uint64_t w = jiffy_load_u64_le(p + i);
        uint64_t m = ((w - JIFFY_SWAR_0X20) & ~w & JIFFY_SWAR_HI) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH);
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 3);
        }
        i += 8;
    }
    while (i < len) {
        unsigned char c = p[i];
        if (c < 0x20 || c == '"' || c == '\\') {
            return i;
        }
        i++;
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_fallback(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 8 <= len) {
        uint64_t w = jiffy_load_u64_le(p + i);
        uint64_t m = ((w - JIFFY_SWAR_0X20) & ~w & JIFFY_SWAR_HI) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH) |
                     JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_SLASH);
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 3);
        }
        i += 8;
    }
    while (i < len) {
        unsigned char c = p[i];
        if (c < 0x20 || c == '"' || c == '\\' || c == '/') {
            return i;
        }
        i++;
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_fallback(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    size_t i = 0;
    if (!escape_slashes) {
        while (i + 8 <= lim) {
            uint64_t w = jiffy_load_u64_le(src + i);
            uint64_t m = ((w | (w - JIFFY_SWAR_0X20)) & JIFFY_SWAR_HI) |
                         JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                         JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH);
            memcpy(dst + i, src + i, 8);
            if (m != 0) {
                return i + (jiffy_ctz64(m) >> 3);
            }
            i += 8;
        }
        while (i < lim) {
            unsigned char c = src[i];
            if (c < 0x20 || c >= 0x80 || c == '"' || c == '\\') {
                return i;
            }
            dst[i++] = c;
        }
    } else {
        while (i + 8 <= lim) {
            uint64_t w = jiffy_load_u64_le(src + i);
            uint64_t m = ((w | (w - JIFFY_SWAR_0X20)) & JIFFY_SWAR_HI) |
                         JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_QUOTE) |
                         JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_BSLASH) |
                         JIFFY_SWAR_HAS_BYTE(w, JIFFY_SWAR_SLASH);
            memcpy(dst + i, src + i, 8);
            if (m != 0) {
                return i + (jiffy_ctz64(m) >> 3);
            }
            i += 8;
        }
        while (i < lim) {
            unsigned char c = src[i];
            if (c < 0x20 || c >= 0x80 || c == '"' || c == '\\' || c == '/') {
                return i;
            }
            dst[i++] = c;
        }
    }
    return i;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_fallback(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 8 <= len) {
        uint64_t w = jiffy_load_u64_le(p + i);
        // Quick check if all 8 bytes are spaces (0x20)
        if ((w ^ JIFFY_SWAR_0X20) == 0) {
            i += 8;
            continue;
        }
        for (size_t k = 0; k < 8; k++) {
            unsigned char c = p[i + k];
            if (c != ' ' && c != '\n' && c != '\r' && c != '\t') {
                return i + k;
            }
        }
        i += 8;
    }
    while (i < len) {
        unsigned char c = p[i];
        if (c != ' ' && c != '\n' && c != '\r' && c != '\t') {
            return i;
        }
        i++;
    }
    return len;
}

static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_fallback(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        jiffy_raw_masks_t m = {0, 0, 0, 0, 0};
        for (size_t k = 0; k < chunk_len; k++) {
            unsigned char c = p[pos + k];
            uint64_t bit = 1ULL << k;
            if (c >= 0x80) {
                m.non_ascii |= bit;
            } else if (c < 0x20) {
                m.ctrl |= bit;
                if (c == '\n' || c == '\r' || c == '\t') {
                    m.ws |= bit;
                }
            } else if (c == ' ') {
                m.ws |= bit;
            } else if (c == '"') {
                m.quote |= bit;
            } else if (c == '\\') {
                m.bslash |= bit;
            }
        }
        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            return 0;
        }
        uint64_t pxor = jiffy_prefix_xor_swar(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            return 1;
        }
        if (rc == 0) {
            return 0;
        }
        pos += chunk_len;
    }
    return 0;
}

// ===========================================================================
// x86-64 SIMD KERNELS (SSE2, SSE4.2+PCLMUL, AVX2+BMI1+PCLMUL, AVX-512BW/VL)
// ===========================================================================
#if defined(JIFFY_ARCH_X86_64)

// ---------------------------------------------------------------------------
// ISA 1: SSE2 (16-byte baseline x86-64 — zero SSSE3/SSE4 instructions!)
// ---------------------------------------------------------------------------

static inline uint32_t
jiffy_sse2_ascii_stop_mask(__m128i v)
{
    // In signed int8_t: [0x80..0xFF] is [-128..-1] and [0x00..0x1F] is [0..31],
    // so signed (v < 0x20) matches (c < 0x20 || c >= 0x80) in ONE instruction!
    __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
    __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
    __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
    __m128i stop = _mm_or_si128(ctrl_or_hi, _mm_or_si128(eq_q, eq_b));
    return (uint32_t)_mm_movemask_epi8(stop);
}

static inline uint32_t
jiffy_sse2_ascii_slashes_stop_mask(__m128i v)
{
    __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
    __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
    __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
    __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
    __m128i stop = _mm_or_si128(_mm_or_si128(ctrl_or_hi, eq_q), _mm_or_si128(eq_b, eq_s));
    return (uint32_t)_mm_movemask_epi8(stop);
}

static inline uint32_t
jiffy_sse2_utf8_stop_mask(__m128i v)
{
    // Unsigned (c <= 0x1F) via pure SSE2 pmaxub + pcmpeqb
    __m128i v1f  = _mm_set1_epi8((char)0x1F);
    __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
    __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
    __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
    __m128i stop = _mm_or_si128(ctrl, _mm_or_si128(eq_q, eq_b));
    return (uint32_t)_mm_movemask_epi8(stop);
}

static inline uint32_t
jiffy_sse2_utf8_slashes_stop_mask(__m128i v)
{
    __m128i v1f  = _mm_set1_epi8((char)0x1F);
    __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
    __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
    __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
    __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
    __m128i stop = _mm_or_si128(_mm_or_si128(ctrl, eq_q), _mm_or_si128(eq_b, eq_s));
    return (uint32_t)_mm_movemask_epi8(stop);
}

static inline uint32_t
jiffy_sse2_ws_mask(__m128i v)
{
    __m128i sp = _mm_cmpeq_epi8(v, _mm_set1_epi8(' '));
    __m128i nl = _mm_cmpeq_epi8(v, _mm_set1_epi8('\n'));
    __m128i cr = _mm_cmpeq_epi8(v, _mm_set1_epi8('\r'));
    __m128i tb = _mm_cmpeq_epi8(v, _mm_set1_epi8('\t'));
    __m128i ws = _mm_or_si128(_mm_or_si128(sp, nl), _mm_or_si128(cr, tb));
    return (uint32_t)_mm_movemask_epi8(ws);
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_sse2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_ascii_stop_mask(v);
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_ascii_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_sse2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_sse2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_utf8_stop_mask(v);
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_utf8_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_sse2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_utf8_slashes_stop_mask(v);
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_utf8_slashes_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_sse2(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    size_t i = 0;
    if (!escape_slashes) {
        while (i + 16 <= lim) {
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(src + i));
            _mm_storeu_si128((__m128i*)(void*)(dst + i), v);
            uint32_t m = jiffy_sse2_ascii_stop_mask(v);
            if (m != 0) {
                return i + jiffy_ctz32(m);
            }
            i += 16;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, src + i, rem);
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
            uint32_t m = jiffy_sse2_ascii_stop_mask(v);
            size_t tz = jiffy_ctz32(m);
            if (dst_cap - i >= 16) {
                _mm_storeu_si128((__m128i*)(void*)(dst + i), v);
            } else {
                jiffy_copy_sub16(dst + i, tail, tz);
            }
            return i + tz;
        }
    } else {
        while (i + 16 <= lim) {
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(src + i));
            _mm_storeu_si128((__m128i*)(void*)(dst + i), v);
            uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
            if (m != 0) {
                return i + jiffy_ctz32(m);
            }
            i += 16;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, src + i, rem);
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
            uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
            size_t tz = jiffy_ctz32(m);
            if (dst_cap - i >= 16) {
                _mm_storeu_si128((__m128i*)(void*)(dst + i), v);
            } else {
                jiffy_copy_sub16(dst + i, tail, tz);
            }
            return i + tz;
        }
    }
    return i;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_sse2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t non_ws = (~jiffy_sse2_ws_mask(v)) & 0xFFFFu;
        if (non_ws != 0) {
            return i + jiffy_ctz32(non_ws);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t non_ws = ~jiffy_sse2_ws_mask(v);
        return i + jiffy_ctz32(non_ws);
    }
    return len;
}

static inline void
jiffy_sse2_classify16(__m128i v, unsigned int shift, jiffy_raw_masks_t* m)
{
    __m128i v1f = _mm_set1_epi8((char)0x1F);
    uint64_t hi   = (uint64_t)(uint32_t)_mm_movemask_epi8(v);
    uint64_t ctrl = (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f));
    uint64_t ws   = (uint64_t)jiffy_sse2_ws_mask(v);
    uint64_t q    = (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_set1_epi8('"')));
    uint64_t b    = (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_set1_epi8('\\')));

    m->non_ascii |= hi   << shift;
    m->ctrl      |= ctrl << shift;
    m->ws        |= ws   << shift;
    m->quote     |= q    << shift;
    m->bslash    |= b    << shift;
}

static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_sse2(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        jiffy_raw_masks_t m = {0, 0, 0, 0, 0};
        size_t off = 0;
        while (off + 16 <= chunk_len) {
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + pos + off));
            jiffy_sse2_classify16(v, (unsigned int)off, &m);
            off += 16;
        }
        if (off < chunk_len) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, p + pos + off, chunk_len - off);
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
            jiffy_sse2_classify16(v, (unsigned int)off, &m);
            m.non_ascii &= valid_mask;
            m.ctrl      &= valid_mask;
            m.ws        &= valid_mask;
            m.quote     &= valid_mask;
            m.bslash    &= valid_mask;
        }

        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            return 0;
        }
        uint64_t pxor = jiffy_prefix_xor_swar(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            return 1;
        }
        if (rc == 0) {
            return 0;
        }
        pos += chunk_len;
    }
    return 0;
}

// ---------------------------------------------------------------------------
// ISA 2: SSE4.2 + SSSE3 + PCLMULQDQ (16-byte pshufb + hardware clmul)
// ---------------------------------------------------------------------------

#define JIFFY_PCLMUL_PREFIX_XOR(q) \
    ((uint64_t)_mm_cvtsi128_si64( \
        _mm_clmulepi64_si128(_mm_cvtsi64_si128((int64_t)(q)), _mm_set1_epi8((char)-1), 0)))

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_sse42(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_or_si128(ctrl_or_hi, _mm_or_si128(eq_q, eq_b)));
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_or_si128(ctrl_or_hi, _mm_or_si128(eq_q, eq_b)));
        return i + jiffy_ctz32(m);
    }
    return len;
}

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_sse42(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(
            _mm_or_si128(_mm_or_si128(ctrl_or_hi, eq_q), _mm_or_si128(eq_b, eq_s)));
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        __m128i ctrl_or_hi = _mm_cmplt_epi8(v, _mm_set1_epi8((char)0x20));
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(
            _mm_or_si128(_mm_or_si128(ctrl_or_hi, eq_q), _mm_or_si128(eq_b, eq_s)));
        return i + jiffy_ctz32(m);
    }
    return len;
}

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_sse42(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    __m128i v1f = _mm_set1_epi8((char)0x1F);
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_or_si128(ctrl, _mm_or_si128(eq_q, eq_b)));
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_or_si128(ctrl, _mm_or_si128(eq_q, eq_b)));
        return i + jiffy_ctz32(m);
    }
    return len;
}

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_sse42(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    __m128i v1f = _mm_set1_epi8((char)0x1F);
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(
            _mm_or_si128(_mm_or_si128(ctrl, eq_q), _mm_or_si128(eq_b, eq_s)));
        if (m != 0) {
            return i + jiffy_ctz32(m);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        __m128i ctrl = _mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f);
        __m128i eq_q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
        __m128i eq_b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
        __m128i eq_s = _mm_cmpeq_epi8(v, _mm_set1_epi8('/'));
        uint32_t m = (uint32_t)_mm_movemask_epi8(
            _mm_or_si128(_mm_or_si128(ctrl, eq_q), _mm_or_si128(eq_b, eq_s)));
        return i + jiffy_ctz32(m);
    }
    return len;
}

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_sse42(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    return jiffy_encode_copy_ascii_sse2(dst, dst_cap, src, src_len, escape_slashes);
}

// simdjson single-pshufb 16-byte whitespace scan (' ', '\t', '\n', '\r')
JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_sse42(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m128i ws_lut = _mm_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    while (i + 16 <= len) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t ws_m = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut, v)));
        uint32_t non_ws = (~ws_m) & 0xFFFFu;
        if (non_ws != 0) {
            return i + jiffy_ctz32(non_ws);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t ws_m = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut, v)));
        uint32_t non_ws = ~ws_m;
        return i + jiffy_ctz32(non_ws);
    }
    return len;
}

JIFFY_TARGET_SSE42
static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_sse42(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    const __m128i ws_lut = _mm_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m128i v1f = _mm_set1_epi8((char)0x1F);
    const __m128i vq  = _mm_set1_epi8('"');
    const __m128i vb  = _mm_set1_epi8('\\');

    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        jiffy_raw_masks_t m = {0, 0, 0, 0, 0};
        size_t off = 0;
        while (off + 16 <= chunk_len) {
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + pos + off));
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= (uint64_t)(uint32_t)_mm_movemask_epi8(v) << sh;
            m.ctrl      |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f)) << sh;
            m.ws        |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut, v))) << sh;
            m.quote     |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vq)) << sh;
            m.bslash    |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vb)) << sh;
            off += 16;
        }
        if (off < chunk_len) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, p + pos + off, chunk_len - off);
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= (uint64_t)(uint32_t)_mm_movemask_epi8(v) << sh;
            m.ctrl      |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(_mm_max_epu8(v, v1f), v1f)) << sh;
            m.ws        |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut, v))) << sh;
            m.quote     |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vq)) << sh;
            m.bslash    |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vb)) << sh;
            m.non_ascii &= valid_mask;
            m.ctrl      &= valid_mask;
            m.ws        &= valid_mask;
            m.quote     &= valid_mask;
            m.bslash    &= valid_mask;
        }

        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            return 0;
        }
        uint64_t pxor = JIFFY_PCLMUL_PREFIX_XOR(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            return 1;
        }
        if (rc == 0) {
            return 0;
        }
        pos += chunk_len;
    }
    return 0;
}

// ---------------------------------------------------------------------------
// ISA 3: AVX2 + BMI1 + PCLMULQDQ (32-byte vectors + 16-byte step-down tail)
// ---------------------------------------------------------------------------

#if defined(_MSC_VER) && !defined(__clang__)
  #define JIFFY_AVX2_CTZ32(m) jiffy_ctz32(m)
#else
  #define JIFFY_AVX2_CTZ32(m) ((size_t)__builtin_ctz(m))
#endif

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_avx2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m256i v20 = _mm256_set1_epi8((char)0x20);
    const __m256i vq  = _mm256_set1_epi8('"');
    const __m256i vb  = _mm256_set1_epi8('\\');
    while (i + 32 <= len) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + i));
        __m256i ctrl_or_hi = _mm256_cmpgt_epi8(v20, v);
        __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
        __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
        uint32_t m = (uint32_t)_mm256_movemask_epi8(
            _mm256_or_si256(ctrl_or_hi, _mm256_or_si256(eq_q, eq_b)));
        if (m != 0) {
            size_t res = i + JIFFY_AVX2_CTZ32(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 32;
    }
    JIFFY_VZEROUPPER();
    return jiffy_scan_ascii_sse2(p, len, i);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_avx2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m256i v20 = _mm256_set1_epi8((char)0x20);
    const __m256i vq  = _mm256_set1_epi8('"');
    const __m256i vb  = _mm256_set1_epi8('\\');
    const __m256i vs  = _mm256_set1_epi8('/');
    while (i + 32 <= len) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + i));
        __m256i ctrl_or_hi = _mm256_cmpgt_epi8(v20, v);
        __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
        __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
        __m256i eq_s = _mm256_cmpeq_epi8(v, vs);
        uint32_t m = (uint32_t)_mm256_movemask_epi8(
            _mm256_or_si256(_mm256_or_si256(ctrl_or_hi, eq_q), _mm256_or_si256(eq_b, eq_s)));
        if (m != 0) {
            size_t res = i + JIFFY_AVX2_CTZ32(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 32;
    }
    JIFFY_VZEROUPPER();
    return jiffy_scan_ascii_slashes_sse2(p, len, i);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_avx2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m256i v1f = _mm256_set1_epi8((char)0x1F);
    const __m256i vq  = _mm256_set1_epi8('"');
    const __m256i vb  = _mm256_set1_epi8('\\');
    while (i + 32 <= len) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + i));
        __m256i ctrl = _mm256_cmpeq_epi8(_mm256_max_epu8(v, v1f), v1f);
        __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
        __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
        uint32_t m = (uint32_t)_mm256_movemask_epi8(
            _mm256_or_si256(ctrl, _mm256_or_si256(eq_q, eq_b)));
        if (m != 0) {
            size_t res = i + JIFFY_AVX2_CTZ32(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 32;
    }
    JIFFY_VZEROUPPER();
    return jiffy_scan_utf8_sse2(p, len, i);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_avx2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m256i v1f = _mm256_set1_epi8((char)0x1F);
    const __m256i vq  = _mm256_set1_epi8('"');
    const __m256i vb  = _mm256_set1_epi8('\\');
    const __m256i vs  = _mm256_set1_epi8('/');
    while (i + 32 <= len) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + i));
        __m256i ctrl = _mm256_cmpeq_epi8(_mm256_max_epu8(v, v1f), v1f);
        __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
        __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
        __m256i eq_s = _mm256_cmpeq_epi8(v, vs);
        uint32_t m = (uint32_t)_mm256_movemask_epi8(
            _mm256_or_si256(_mm256_or_si256(ctrl, eq_q), _mm256_or_si256(eq_b, eq_s)));
        if (m != 0) {
            size_t res = i + JIFFY_AVX2_CTZ32(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 32;
    }
    JIFFY_VZEROUPPER();
    return jiffy_scan_utf8_slashes_sse2(p, len, i);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_avx2(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    size_t i = 0;
    const __m256i v20 = _mm256_set1_epi8((char)0x20);
    const __m256i vq  = _mm256_set1_epi8('"');
    const __m256i vb  = _mm256_set1_epi8('\\');

    if (!escape_slashes) {
        while (i + 32 <= lim) {
            __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(src + i));
            _mm256_storeu_si256((__m256i*)(void*)(dst + i), v);
            __m256i ctrl_or_hi = _mm256_cmpgt_epi8(v20, v);
            __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
            __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
            uint32_t m = (uint32_t)_mm256_movemask_epi8(
                _mm256_or_si256(ctrl_or_hi, _mm256_or_si256(eq_q, eq_b)));
            if (m != 0) {
                size_t res = i + JIFFY_AVX2_CTZ32(m);
                JIFFY_VZEROUPPER();
                return res;
            }
            i += 32;
        }
    } else {
        const __m256i vs = _mm256_set1_epi8('/');
        while (i + 32 <= lim) {
            __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(src + i));
            _mm256_storeu_si256((__m256i*)(void*)(dst + i), v);
            __m256i ctrl_or_hi = _mm256_cmpgt_epi8(v20, v);
            __m256i eq_q = _mm256_cmpeq_epi8(v, vq);
            __m256i eq_b = _mm256_cmpeq_epi8(v, vb);
            __m256i eq_s = _mm256_cmpeq_epi8(v, vs);
            uint32_t m = (uint32_t)_mm256_movemask_epi8(
                _mm256_or_si256(_mm256_or_si256(ctrl_or_hi, eq_q), _mm256_or_si256(eq_b, eq_s)));
            if (m != 0) {
                size_t res = i + JIFFY_AVX2_CTZ32(m);
                JIFFY_VZEROUPPER();
                return res;
            }
            i += 32;
        }
    }
    JIFFY_VZEROUPPER();
    return i + jiffy_encode_copy_ascii_sse2(dst + i, dst_cap - i, src + i, src_len - i, escape_slashes);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_avx2(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m256i ws_lut = _mm256_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0,
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    while (i + 32 <= len) {
        __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + i));
        uint32_t ws_m = (uint32_t)_mm256_movemask_epi8(
            _mm256_cmpeq_epi8(v, _mm256_shuffle_epi8(ws_lut, v)));
        uint32_t non_ws = ~ws_m;
        if (non_ws != 0) {
            size_t res = i + JIFFY_AVX2_CTZ32(non_ws);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 32;
    }
    JIFFY_VZEROUPPER();
    return jiffy_skip_ws_sse2(p, len, i);
}

JIFFY_TARGET_AVX2
static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_avx2(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    const __m256i ws_lut256 = _mm256_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0,
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m256i v1f_256 = _mm256_set1_epi8((char)0x1F);
    const __m256i vq_256  = _mm256_set1_epi8('"');
    const __m256i vb_256  = _mm256_set1_epi8('\\');

    const __m128i ws_lut128 = _mm_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m128i v1f_128 = _mm_set1_epi8((char)0x1F);
    const __m128i vq_128  = _mm_set1_epi8('"');
    const __m128i vb_128  = _mm_set1_epi8('\\');

    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        jiffy_raw_masks_t m = {0, 0, 0, 0, 0};
        size_t off = 0;

        while (off + 32 <= chunk_len) {
            __m256i v = _mm256_loadu_si256((const __m256i*)(const void*)(p + pos + off));
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= (uint64_t)(uint32_t)_mm256_movemask_epi8(v) << sh;
            m.ctrl      |= (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(_mm256_max_epu8(v, v1f_256), v1f_256)) << sh;
            m.ws        |= (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v, _mm256_shuffle_epi8(ws_lut256, v))) << sh;
            m.quote     |= (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v, vq_256)) << sh;
            m.bslash    |= (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v, vb_256)) << sh;
            off += 32;
        }
        if (off + 16 <= chunk_len) {
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + pos + off));
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= (uint64_t)(uint32_t)_mm_movemask_epi8(v) << sh;
            m.ctrl      |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(_mm_max_epu8(v, v1f_128), v1f_128)) << sh;
            m.ws        |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut128, v))) << sh;
            m.quote     |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vq_128)) << sh;
            m.bslash    |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vb_128)) << sh;
            off += 16;
        }
        if (off < chunk_len) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, p + pos + off, chunk_len - off);
            __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= (uint64_t)(uint32_t)_mm_movemask_epi8(v) << sh;
            m.ctrl      |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(_mm_max_epu8(v, v1f_128), v1f_128)) << sh;
            m.ws        |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_shuffle_epi8(ws_lut128, v))) << sh;
            m.quote     |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vq_128)) << sh;
            m.bslash    |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, vb_128)) << sh;
            m.non_ascii &= valid_mask;
            m.ctrl      &= valid_mask;
            m.ws        &= valid_mask;
            m.quote     &= valid_mask;
            m.bslash    &= valid_mask;
        }

        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            JIFFY_VZEROUPPER();
            return 0;
        }
        uint64_t pxor = JIFFY_PCLMUL_PREFIX_XOR(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            JIFFY_VZEROUPPER();
            return 1;
        }
        if (rc == 0) {
            JIFFY_VZEROUPPER();
            return 0;
        }
        pos += chunk_len;
    }
    JIFFY_VZEROUPPER();
    return 0;
}

// ---------------------------------------------------------------------------
// ISA 4: AVX-512F + AVX-512BW + AVX-512VL + BMI1/BMI2 + PCLMULQDQ
//        (64-byte vectors + hardware fault-suppressing _mm512_maskz_loadu_epi8!)
// ---------------------------------------------------------------------------
#if defined(JIFFY_HAVE_AVX512)

#if defined(_MSC_VER) && !defined(__clang__)
  #define JIFFY_AVX512_CTZ64(m) jiffy_ctz64(m)
#else
  #define JIFFY_AVX512_CTZ64(m) ((size_t)__builtin_ctzll(m))
#endif

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_avx512(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m512i v20 = _mm512_set1_epi8((char)0x20);
    const __m512i vq  = _mm512_set1_epi8('"');
    const __m512i vb  = _mm512_set1_epi8('\\');
    while (i + 64 <= len) {
        __m512i v = _mm512_loadu_si512((const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epi8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb));
        if (m != 0) {
            size_t res = i + JIFFY_AVX512_CTZ64(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 64;
    }
    size_t rem = len - i;
    if (rem > 0) {
        __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epi8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb));
        size_t res = i + JIFFY_AVX512_CTZ64(m);
        JIFFY_VZEROUPPER();
        return res;
    }
    JIFFY_VZEROUPPER();
    return len;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_avx512(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m512i v20 = _mm512_set1_epi8((char)0x20);
    const __m512i vq  = _mm512_set1_epi8('"');
    const __m512i vb  = _mm512_set1_epi8('\\');
    const __m512i vs  = _mm512_set1_epi8('/');
    while (i + 64 <= len) {
        __m512i v = _mm512_loadu_si512((const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epi8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb)  |
            _mm512_cmpeq_epi8_mask(v, vs));
        if (m != 0) {
            size_t res = i + JIFFY_AVX512_CTZ64(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 64;
    }
    size_t rem = len - i;
    if (rem > 0) {
        __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epi8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb)  |
            _mm512_cmpeq_epi8_mask(v, vs));
        size_t res = i + JIFFY_AVX512_CTZ64(m);
        JIFFY_VZEROUPPER();
        return res;
    }
    JIFFY_VZEROUPPER();
    return len;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_avx512(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m512i v20 = _mm512_set1_epi8((char)0x20);
    const __m512i vq  = _mm512_set1_epi8('"');
    const __m512i vb  = _mm512_set1_epi8('\\');
    while (i + 64 <= len) {
        __m512i v = _mm512_loadu_si512((const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epu8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb));
        if (m != 0) {
            size_t res = i + JIFFY_AVX512_CTZ64(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 64;
    }
    size_t rem = len - i;
    if (rem > 0) {
        __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epu8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb));
        size_t res = i + JIFFY_AVX512_CTZ64(m);
        JIFFY_VZEROUPPER();
        return res;
    }
    JIFFY_VZEROUPPER();
    return len;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_avx512(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m512i v20 = _mm512_set1_epi8((char)0x20);
    const __m512i vq  = _mm512_set1_epi8('"');
    const __m512i vb  = _mm512_set1_epi8('\\');
    const __m512i vs  = _mm512_set1_epi8('/');
    while (i + 64 <= len) {
        __m512i v = _mm512_loadu_si512((const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epu8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb)  |
            _mm512_cmpeq_epi8_mask(v, vs));
        if (m != 0) {
            size_t res = i + JIFFY_AVX512_CTZ64(m);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 64;
    }
    size_t rem = len - i;
    if (rem > 0) {
        __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(p + i));
        uint64_t m = (uint64_t)(
            _mm512_cmplt_epu8_mask(v, v20) |
            _mm512_cmpeq_epi8_mask(v, vq)  |
            _mm512_cmpeq_epi8_mask(v, vb)  |
            _mm512_cmpeq_epi8_mask(v, vs));
        size_t res = i + JIFFY_AVX512_CTZ64(m);
        JIFFY_VZEROUPPER();
        return res;
    }
    JIFFY_VZEROUPPER();
    return len;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_avx512(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    size_t i = 0;
    const __m512i v20 = _mm512_set1_epi8((char)0x20);
    const __m512i vq  = _mm512_set1_epi8('"');
    const __m512i vb  = _mm512_set1_epi8('\\');

    if (!escape_slashes) {
        while (i + 64 <= lim) {
            __m512i v = _mm512_loadu_si512((const void*)(src + i));
            _mm512_storeu_si512((void*)(dst + i), v);
            uint64_t m = (uint64_t)(
                _mm512_cmplt_epi8_mask(v, v20) |
                _mm512_cmpeq_epi8_mask(v, vq)  |
                _mm512_cmpeq_epi8_mask(v, vb));
            if (m != 0) {
                size_t res = i + JIFFY_AVX512_CTZ64(m);
                JIFFY_VZEROUPPER();
                return res;
            }
            i += 64;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
            __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(src + i));
            uint64_t m = (uint64_t)(
                _mm512_cmplt_epi8_mask(v, v20) |
                _mm512_cmpeq_epi8_mask(v, vq)  |
                _mm512_cmpeq_epi8_mask(v, vb));
            size_t tz = JIFFY_AVX512_CTZ64(m);
            __mmask64 sk = (__mmask64)((1ULL << tz) - 1ULL);
            _mm512_mask_storeu_epi8((void*)(dst + i), sk, v);
            JIFFY_VZEROUPPER();
            return i + tz;
        }
    } else {
        const __m512i vs = _mm512_set1_epi8('/');
        while (i + 64 <= lim) {
            __m512i v = _mm512_loadu_si512((const void*)(src + i));
            _mm512_storeu_si512((void*)(dst + i), v);
            uint64_t m = (uint64_t)(
                _mm512_cmplt_epi8_mask(v, v20) |
                _mm512_cmpeq_epi8_mask(v, vq)  |
                _mm512_cmpeq_epi8_mask(v, vb)  |
                _mm512_cmpeq_epi8_mask(v, vs));
            if (m != 0) {
                size_t res = i + JIFFY_AVX512_CTZ64(m);
                JIFFY_VZEROUPPER();
                return res;
            }
            i += 64;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
            __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(src + i));
            uint64_t m = (uint64_t)(
                _mm512_cmplt_epi8_mask(v, v20) |
                _mm512_cmpeq_epi8_mask(v, vq)  |
                _mm512_cmpeq_epi8_mask(v, vb)  |
                _mm512_cmpeq_epi8_mask(v, vs));
            size_t tz = JIFFY_AVX512_CTZ64(m);
            __mmask64 sk = (__mmask64)((1ULL << tz) - 1ULL);
            _mm512_mask_storeu_epi8((void*)(dst + i), sk, v);
            JIFFY_VZEROUPPER();
            return i + tz;
        }
    }
    JIFFY_VZEROUPPER();
    return i;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_avx512(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    const __m128i lut128 = _mm_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m512i ws_lut = _mm512_broadcast_i32x4(lut128);
    while (i + 64 <= len) {
        __m512i v = _mm512_loadu_si512((const void*)(p + i));
        uint64_t ws_m = (uint64_t)_mm512_cmpeq_epi8_mask(v, _mm512_shuffle_epi8(ws_lut, v));
        uint64_t non_ws = ~ws_m;
        if (non_ws != 0) {
            size_t res = i + JIFFY_AVX512_CTZ64(non_ws);
            JIFFY_VZEROUPPER();
            return res;
        }
        i += 64;
    }
    size_t rem = len - i;
    if (rem > 0) {
        __mmask64 k = (__mmask64)((1ULL << rem) - 1ULL);
        __m512i v = _mm512_maskz_loadu_epi8(k, (const void*)(p + i));
        uint64_t ws_m = (uint64_t)_mm512_cmpeq_epi8_mask(v, _mm512_shuffle_epi8(ws_lut, v));
        uint64_t non_ws = ~ws_m;
        size_t res = i + JIFFY_AVX512_CTZ64(non_ws);
        JIFFY_VZEROUPPER();
        return res;
    }
    JIFFY_VZEROUPPER();
    return len;
}

JIFFY_TARGET_AVX512
static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_avx512(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    const __m128i lut128 = _mm_setr_epi8(
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0);
    const __m512i ws_lut = _mm512_broadcast_i32x4(lut128);
    const __m512i v20    = _mm512_set1_epi8((char)0x20);
    const __m512i v80    = _mm512_set1_epi8((char)-128);
    const __m512i vq     = _mm512_set1_epi8('"');
    const __m512i vb     = _mm512_set1_epi8('\\');

    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        __m512i v;
        if (JIFFY_LIKELY(chunk_len == 64)) {
            v = _mm512_loadu_si512((const void*)(p + pos));
        } else {
            v = _mm512_maskz_loadu_epi8((__mmask64)valid_mask, (const void*)(p + pos));
        }
        jiffy_raw_masks_t m;
        m.non_ascii = (uint64_t)_mm512_cmpge_epu8_mask(v, v80) & valid_mask;
        m.ctrl      = (uint64_t)_mm512_cmplt_epu8_mask(v, v20) & valid_mask;
        m.ws        = (uint64_t)_mm512_cmpeq_epi8_mask(v, _mm512_shuffle_epi8(ws_lut, v)) & valid_mask;
        m.quote     = (uint64_t)_mm512_cmpeq_epi8_mask(v, vq) & valid_mask;
        m.bslash    = (uint64_t)_mm512_cmpeq_epi8_mask(v, vb) & valid_mask;

        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            JIFFY_VZEROUPPER();
            return 0;
        }
        uint64_t pxor = JIFFY_PCLMUL_PREFIX_XOR(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            JIFFY_VZEROUPPER();
            return 1;
        }
        if (rc == 0) {
            JIFFY_VZEROUPPER();
            return 0;
        }
        pos += chunk_len;
    }
    JIFFY_VZEROUPPER();
    return 0;
}
#endif // JIFFY_HAVE_AVX512

#endif // JIFFY_ARCH_X86_64

// ===========================================================================
// ISA 5: ARM64 NEON (uint8x16_t, vqtbl1q_u8, vshrn_n_u16 nibble mask, vmull_p64)
// ===========================================================================
#if defined(JIFFY_ARCH_ARM64)

// Packs 16x 0xFF/0x00 comparison lanes into 16x 4-bit nibbles inside a uint64_t.
// Byte index k (0..15) occupies bits [4*k .. 4*k+3]; first match index is ctz64(bits) >> 2.
static inline uint64_t
jiffy_neon_nibble_mask(uint8x16_t cmp)
{
    uint8x8_t narrowed = vshrn_n_u16(vreinterpretq_u16_u8(cmp), 4);
    return vget_lane_u64(vreinterpret_u64_u8(narrowed), 0);
}

// 1-bit-per-byte 16-bit movemask for Stage-1 structural bitmasks on ARM64 NEON.
static inline uint64_t
jiffy_neon_movemask16(uint8x16_t cmp)
{
    static const uint8_t bit_weights[16] = {
        0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80,
        0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80
    };
    uint8x16_t t = vandq_u8(cmp, vld1q_u8(bit_weights));
    uint8_t lo = vaddv_u8(vget_low_u8(t));
    uint8_t hi = vaddv_u8(vget_high_u8(t));
    return (uint64_t)(((uint32_t)hi << 8) | (uint32_t)lo);
}

static inline uint8x16_t
jiffy_neon_ascii_stop_cmp(uint8x16_t v)
{
    uint8x16_t ctrl_or_hi = vcltq_s8(vreinterpretq_s8_u8(v), vdupq_n_s8(0x20));
    uint8x16_t eq_q = vceqq_u8(v, vdupq_n_u8('"'));
    uint8x16_t eq_b = vceqq_u8(v, vdupq_n_u8('\\'));
    return vorrq_u8(ctrl_or_hi, vorrq_u8(eq_q, eq_b));
}

static inline uint8x16_t
jiffy_neon_ascii_slashes_stop_cmp(uint8x16_t v)
{
    uint8x16_t ctrl_or_hi = vcltq_s8(vreinterpretq_s8_u8(v), vdupq_n_s8(0x20));
    uint8x16_t eq_q = vceqq_u8(v, vdupq_n_u8('"'));
    uint8x16_t eq_b = vceqq_u8(v, vdupq_n_u8('\\'));
    uint8x16_t eq_s = vceqq_u8(v, vdupq_n_u8('/'));
    return vorrq_u8(vorrq_u8(ctrl_or_hi, eq_q), vorrq_u8(eq_b, eq_s));
}

static inline uint8x16_t
jiffy_neon_utf8_stop_cmp(uint8x16_t v)
{
    uint8x16_t ctrl = vcltq_u8(v, vdupq_n_u8(0x20));
    uint8x16_t eq_q = vceqq_u8(v, vdupq_n_u8('"'));
    uint8x16_t eq_b = vceqq_u8(v, vdupq_n_u8('\\'));
    return vorrq_u8(ctrl, vorrq_u8(eq_q, eq_b));
}

static inline uint8x16_t
jiffy_neon_utf8_slashes_stop_cmp(uint8x16_t v)
{
    uint8x16_t ctrl = vcltq_u8(v, vdupq_n_u8(0x20));
    uint8x16_t eq_q = vceqq_u8(v, vdupq_n_u8('"'));
    uint8x16_t eq_b = vceqq_u8(v, vdupq_n_u8('\\'));
    uint8x16_t eq_s = vceqq_u8(v, vdupq_n_u8('/'));
    return vorrq_u8(vorrq_u8(ctrl, eq_q), vorrq_u8(eq_b, eq_s));
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_neon(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        uint8x16_t v = vld1q_u8(p + i);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_stop_cmp(v));
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 2);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        uint8x16_t v = vld1q_u8(tail);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_stop_cmp(v));
        return i + (jiffy_ctz64(m) >> 2);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_ascii_slashes_neon(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        uint8x16_t v = vld1q_u8(p + i);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_slashes_stop_cmp(v));
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 2);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        uint8x16_t v = vld1q_u8(tail);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_slashes_stop_cmp(v));
        return i + (jiffy_ctz64(m) >> 2);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_neon(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        uint8x16_t v = vld1q_u8(p + i);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_utf8_stop_cmp(v));
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 2);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        uint8x16_t v = vld1q_u8(tail);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_utf8_stop_cmp(v));
        return i + (jiffy_ctz64(m) >> 2);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_scan_utf8_slashes_neon(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (i + 16 <= len) {
        uint8x16_t v = vld1q_u8(p + i);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_utf8_slashes_stop_cmp(v));
        if (m != 0) {
            return i + (jiffy_ctz64(m) >> 2);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        uint8x16_t v = vld1q_u8(tail);
        uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_utf8_slashes_stop_cmp(v));
        return i + (jiffy_ctz64(m) >> 2);
    }
    return len;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_encode_copy_ascii_neon(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    size_t i = 0;
    if (!escape_slashes) {
        while (i + 16 <= lim) {
            uint8x16_t v = vld1q_u8(src + i);
            vst1q_u8(dst + i, v);
            uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_stop_cmp(v));
            if (m != 0) {
                return i + (jiffy_ctz64(m) >> 2);
            }
            i += 16;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, src + i, rem);
            uint8x16_t v = vld1q_u8(tail);
            uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_stop_cmp(v));
            size_t tz = jiffy_ctz64(m) >> 2;
            if (dst_cap - i >= 16) {
                vst1q_u8(dst + i, v);
            } else {
                jiffy_copy_sub16(dst + i, tail, tz);
            }
            return i + tz;
        }
    } else {
        while (i + 16 <= lim) {
            uint8x16_t v = vld1q_u8(src + i);
            vst1q_u8(dst + i, v);
            uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_slashes_stop_cmp(v));
            if (m != 0) {
                return i + (jiffy_ctz64(m) >> 2);
            }
            i += 16;
        }
        size_t rem = lim - i;
        if (rem > 0) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, src + i, rem);
            uint8x16_t v = vld1q_u8(tail);
            uint64_t m = jiffy_neon_nibble_mask(jiffy_neon_ascii_slashes_stop_cmp(v));
            size_t tz = jiffy_ctz64(m) >> 2;
            if (dst_cap - i >= 16) {
                vst1q_u8(dst + i, v);
            } else {
                jiffy_copy_sub16(dst + i, tail, tz);
            }
            return i + tz;
        }
    }
    return i;
}

static JIFFY_SIMD_UNUSED size_t
jiffy_skip_ws_neon(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    static const uint8_t ws_tbl[16] = {
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0
    };
    const uint8x16_t ws_lut = vld1q_u8(ws_tbl);
    const uint8x16_t mask0f = vdupq_n_u8(0x0F);
    while (i + 16 <= len) {
        uint8x16_t v = vld1q_u8(p + i);
        uint8x16_t ws_cmp = vceqq_u8(v, vqtbl1q_u8(ws_lut, vandq_u8(v, mask0f)));
        uint64_t non_ws = ~jiffy_neon_nibble_mask(ws_cmp);
        if (non_ws != 0) {
            return i + (jiffy_ctz64(non_ws) >> 2);
        }
        i += 16;
    }
    size_t rem = len - i;
    if (rem > 0) {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        uint8x16_t v = vld1q_u8(tail);
        uint8x16_t ws_cmp = vceqq_u8(v, vqtbl1q_u8(ws_lut, vandq_u8(v, mask0f)));
        uint64_t non_ws = ~jiffy_neon_nibble_mask(ws_cmp);
        return i + (jiffy_ctz64(non_ws) >> 2);
    }
    return len;
}

static inline uint64_t
jiffy_neon_prefix_xor(uint64_t q)
{
#if defined(__ARM_FEATURE_CRYPTO)
    poly128_t prod = vmull_p64((poly64_t)q, (poly64_t)~0ULL);
    return vgetq_lane_u64(vreinterpretq_u64_p128(prod), 0);
#else
    return jiffy_prefix_xor_swar(q);
#endif
}

static JIFFY_SIMD_UNUSED int
jiffy_skip_raw_neon(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_raw_state_t st;
    if (!jiffy_raw_init(&st, p, len, start, &limit)) {
        return 0;
    }
    static const uint8_t ws_tbl[16] = {
        ' ', 0, 0, 0, 0, 0, 0, 0, 0, '\t', '\n', 0, 0, '\r', 0, 0
    };
    const uint8x16_t ws_lut = vld1q_u8(ws_tbl);
    const uint8x16_t mask0f = vdupq_n_u8(0x0F);
    const uint8x16_t v20    = vdupq_n_u8(0x20);
    const uint8x16_t v80    = vdupq_n_u8(0x80);
    const uint8x16_t vq     = vdupq_n_u8('"');
    const uint8x16_t vb     = vdupq_n_u8('\\');

    size_t pos = start + 1;
    while (pos < limit) {
        size_t chunk_len = (limit - pos >= 64) ? 64 : (limit - pos);
        if (JIFFY_UNLIKELY(st.skip_bytes >= chunk_len)) {
            st.skip_bytes -= chunk_len;
            pos += chunk_len;
            continue;
        }
        uint64_t valid_mask = (chunk_len == 64) ? ~0ULL : ((1ULL << chunk_len) - 1ULL);
        jiffy_raw_masks_t m = {0, 0, 0, 0, 0};
        size_t off = 0;
        while (off + 16 <= chunk_len) {
            uint8x16_t v = vld1q_u8(p + pos + off);
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= jiffy_neon_movemask16(vcgeq_u8(v, v80)) << sh;
            m.ctrl      |= jiffy_neon_movemask16(vcltq_u8(v, v20)) << sh;
            m.ws        |= jiffy_neon_movemask16(vceqq_u8(v, vqtbl1q_u8(ws_lut, vandq_u8(v, mask0f)))) << sh;
            m.quote     |= jiffy_neon_movemask16(vceqq_u8(v, vq)) << sh;
            m.bslash    |= jiffy_neon_movemask16(vceqq_u8(v, vb)) << sh;
            off += 16;
        }
        if (off < chunk_len) {
            unsigned char tail[16];
            jiffy_load_tail16_zero(tail, p + pos + off, chunk_len - off);
            uint8x16_t v = vld1q_u8(tail);
            unsigned int sh = (unsigned int)off;
            m.non_ascii |= jiffy_neon_movemask16(vcgeq_u8(v, v80)) << sh;
            m.ctrl      |= jiffy_neon_movemask16(vcltq_u8(v, v20)) << sh;
            m.ws        |= jiffy_neon_movemask16(vceqq_u8(v, vqtbl1q_u8(ws_lut, vandq_u8(v, mask0f)))) << sh;
            m.quote     |= jiffy_neon_movemask16(vceqq_u8(v, vq)) << sh;
            m.bslash    |= jiffy_neon_movemask16(vceqq_u8(v, vb)) << sh;
            m.non_ascii &= valid_mask;
            m.ctrl      &= valid_mask;
            m.ws        &= valid_mask;
            m.quote     &= valid_mask;
            m.bslash    &= valid_mask;
        }

        uint64_t clean_quotes = 0;
        int truncated = 0;
        size_t eff_len = chunk_len;
        if (!jiffy_raw_prepare_quotes(&st, p, pos, limit, &eff_len, &valid_mask, &m, &clean_quotes, &truncated)) {
            return 0;
        }
        uint64_t pxor = jiffy_neon_prefix_xor(clean_quotes);
        int rc = jiffy_raw_step_chunk(&st, p, pos, eff_len, limit, valid_mask, &m, clean_quotes, pxor, truncated);
        if (rc == 1) {
            *out_close_idx = st.close_idx;
            *out_is_empty = st.outer_empty;
            return 1;
        }
        if (rc == 0) {
            return 0;
        }
        pos += chunk_len;
    }
    return 0;
}

#endif // JIFFY_ARCH_ARM64

// ===========================================================================
// Runtime CPUID + XGETBV(0) Dispatch & Auto-Initializing Function Pointers
// ===========================================================================

typedef size_t (*jiffy_scan_fn_t)(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
typedef size_t (*jiffy_encode_copy_fn_t)(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes);
typedef int (*jiffy_skip_raw_fn_t)(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty);

typedef struct {
    jiffy_scan_fn_t        scan_ascii;
    jiffy_scan_fn_t        scan_ascii_slashes;
    jiffy_scan_fn_t        scan_utf8;
    jiffy_scan_fn_t        scan_utf8_slashes;
    jiffy_encode_copy_fn_t encode_copy_ascii;
    jiffy_scan_fn_t        skip_ws;
    jiffy_skip_raw_fn_t    skip_raw;
} jiffy_simd_vtable_t;

static size_t jiffy_auto_scan_ascii(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
static size_t jiffy_auto_scan_ascii_slashes(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
static size_t jiffy_auto_scan_utf8(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
static size_t jiffy_auto_scan_utf8_slashes(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
static size_t jiffy_auto_encode_copy_ascii(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes);
static size_t jiffy_auto_skip_ws(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i);
static int jiffy_auto_skip_raw(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty);

static jiffy_simd_vtable_t g_jiffy_simd_vtable = {
    jiffy_auto_scan_ascii,
    jiffy_auto_scan_ascii_slashes,
    jiffy_auto_scan_utf8,
    jiffy_auto_scan_utf8_slashes,
    jiffy_auto_encode_copy_ascii,
    jiffy_auto_skip_ws,
    jiffy_auto_skip_raw
};

static int g_jiffy_active_isa = -1;

#if defined(JIFFY_ARCH_X86_64)
static inline void
jiffy_x86_cpuid(int leaf, int subleaf, uint32_t out[4])
{
#if defined(_MSC_VER)
    int info[4];
    __cpuidex(info, leaf, subleaf);
    out[0] = (uint32_t)info[0];
    out[1] = (uint32_t)info[1];
    out[2] = (uint32_t)info[2];
    out[3] = (uint32_t)info[3];
#else
    __cpuid_count(leaf, subleaf, out[0], out[1], out[2], out[3]);
#endif
}

// Must ONLY be called after verifying CPUID.1:ECX.OSXSAVE (bit 27) == 1!
static inline uint64_t
jiffy_x86_xgetbv0(void)
{
#if defined(_MSC_VER) && !defined(__clang__)
    return (uint64_t)_xgetbv(0);
#else
    uint32_t eax = 0, edx = 0;
    __asm__ __volatile__(".byte 0x0f, 0x01, 0xd0" : "=a"(eax), "=d"(edx) : "c"(0));
    return ((uint64_t)edx << 32) | (uint64_t)eax;
#endif
}

static inline int
jiffy_detect_x86_isa(void)
{
    uint32_t r0[4] = {0, 0, 0, 0};
    jiffy_x86_cpuid(0, 0, r0);
    uint32_t max_leaf = r0[0];
    if (max_leaf < 1) {
        return JIFFY_ISA_SSE2;
    }

    uint32_t r1[4] = {0, 0, 0, 0};
    jiffy_x86_cpuid(1, 0, r1);
    uint32_t ecx1 = r1[2];
    uint32_t edx1 = r1[3];

    if ((edx1 & (1u << 26)) == 0) {
        return JIFFY_ISA_FALLBACK;
    }

    int has_pclmul  = (ecx1 & (1u << 1))  != 0;
    int has_ssse3   = (ecx1 & (1u << 9))  != 0;
    int has_sse41   = (ecx1 & (1u << 19)) != 0;
    int has_sse42   = (ecx1 & (1u << 20)) != 0;
    int has_osxsave = (ecx1 & (1u << 27)) != 0;
    int has_avx     = (ecx1 & (1u << 28)) != 0;

    if (!(has_pclmul && has_ssse3 && has_sse41 && has_sse42)) {
        return JIFFY_ISA_SSE2;
    }

    if (has_osxsave && has_avx && max_leaf >= 7) {
        uint64_t xcr0 = jiffy_x86_xgetbv0();
        int os_ymm = (xcr0 & 0x06ULL) == 0x06ULL;
        if (os_ymm) {
            uint32_t r7[4] = {0, 0, 0, 0};
            jiffy_x86_cpuid(7, 0, r7);
            uint32_t ebx7 = r7[1];
            int has_bmi1    = (ebx7 & (1u << 3))  != 0;
            int has_avx2    = (ebx7 & (1u << 5))  != 0;
#if defined(JIFFY_HAVE_AVX512)
            int has_bmi2    = (ebx7 & (1u << 8))  != 0;
            int has_avx512f = (ebx7 & (1u << 16)) != 0;
            int has_avx512bw= (ebx7 & (1u << 30)) != 0;
            int has_avx512vl= (ebx7 & (1u << 31)) != 0;
            int os_zmm      = (xcr0 & 0xE6ULL) == 0xE6ULL;
            if (os_zmm && has_avx2 && has_bmi1 && has_bmi2 &&
                has_avx512f && has_avx512bw && has_avx512vl) {
                return JIFFY_ISA_AVX512;
            }
#endif
            if (has_avx2 && has_bmi1) {
                return JIFFY_ISA_AVX2;
            }
        }
    }

    return JIFFY_ISA_SSE42;
}
#endif // JIFFY_ARCH_X86_64

static inline void
jiffy_install_isa(int isa)
{
    switch (isa) {
#if defined(JIFFY_ARCH_X86_64)
#if defined(JIFFY_HAVE_AVX512)
        case JIFFY_ISA_AVX512:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_avx512;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_avx512;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_avx512;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_avx512;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_avx512;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_avx512;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_avx512;
            g_jiffy_active_isa = JIFFY_ISA_AVX512;
            return;
#endif
        case JIFFY_ISA_AVX2:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_avx2;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_avx2;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_avx2;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_avx2;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_avx2;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_avx2;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_avx2;
            g_jiffy_active_isa = JIFFY_ISA_AVX2;
            return;

        case JIFFY_ISA_SSE42:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_sse42;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_sse42;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_sse42;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_sse42;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_sse42;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_sse42;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_sse42;
            g_jiffy_active_isa = JIFFY_ISA_SSE42;
            return;

        case JIFFY_ISA_SSE2:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_sse2;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_sse2;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_sse2;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_sse2;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_sse2;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_sse2;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_sse2;
            g_jiffy_active_isa = JIFFY_ISA_SSE2;
            return;
#endif
#if defined(JIFFY_ARCH_ARM64)
        case JIFFY_ISA_NEON:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_neon;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_neon;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_neon;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_neon;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_neon;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_neon;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_neon;
            g_jiffy_active_isa = JIFFY_ISA_NEON;
            return;
#endif
        default:
            g_jiffy_simd_vtable.scan_ascii         = jiffy_scan_ascii_fallback;
            g_jiffy_simd_vtable.scan_ascii_slashes = jiffy_scan_ascii_slashes_fallback;
            g_jiffy_simd_vtable.scan_utf8          = jiffy_scan_utf8_fallback;
            g_jiffy_simd_vtable.scan_utf8_slashes  = jiffy_scan_utf8_slashes_fallback;
            g_jiffy_simd_vtable.encode_copy_ascii  = jiffy_encode_copy_ascii_fallback;
            g_jiffy_simd_vtable.skip_ws            = jiffy_skip_ws_fallback;
            g_jiffy_simd_vtable.skip_raw           = jiffy_skip_raw_fallback;
            g_jiffy_active_isa = JIFFY_ISA_FALLBACK;
            return;
    }
}

void
jiffy_simd_init(void)
{
#if defined(JIFFY_FORCE_ISA)
    jiffy_install_isa((int)(JIFFY_FORCE_ISA));
#elif defined(JIFFY_ARCH_X86_64)
    jiffy_install_isa(jiffy_detect_x86_isa());
#elif defined(JIFFY_ARCH_ARM64)
    jiffy_install_isa(JIFFY_ISA_NEON);
#else
    jiffy_install_isa(JIFFY_ISA_FALLBACK);
#endif
}

int
jiffy_simd_active_isa(void)
{
    if (JIFFY_UNLIKELY(g_jiffy_active_isa < 0)) {
        jiffy_simd_init();
    }
    return g_jiffy_active_isa;
}

static size_t
jiffy_auto_scan_ascii(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.scan_ascii(p, len, i);
}

static size_t
jiffy_auto_scan_ascii_slashes(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.scan_ascii_slashes(p, len, i);
}

static size_t
jiffy_auto_scan_utf8(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.scan_utf8(p, len, i);
}

static size_t
jiffy_auto_scan_utf8_slashes(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.scan_utf8_slashes(p, len, i);
}

static size_t
jiffy_auto_encode_copy_ascii(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.encode_copy_ascii(dst, dst_cap, src, src_len, escape_slashes);
}

static size_t
jiffy_auto_skip_ws(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.skip_ws(p, len, i);
}

static int
jiffy_auto_skip_raw(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
    jiffy_simd_init();
    return g_jiffy_simd_vtable.skip_raw(p, len, start, limit, out_close_idx, out_is_empty);
}

// ===========================================================================
// Public Inline API
// ===========================================================================

static inline size_t
jiffy_scan_ascii_string_body(
    const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.scan_ascii(p, len, i);
#elif defined(JIFFY_ARCH_X86_64)
    // Inline 16-byte SSE2 peel handles <=16B keys/strings with zero indirect call
    size_t rem = len - i;
    if (JIFFY_LIKELY(rem >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_ascii_stop_mask(v);
        if (JIFFY_LIKELY(m != 0)) {
            return i + jiffy_ctz32(m);
        }
        if (rem == 16) {
            return len;
        }
        return g_jiffy_simd_vtable.scan_ascii(p, len, i + 16);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_ascii_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_scan_ascii_neon(p, len, i);
#else
    return jiffy_scan_ascii_fallback(p, len, i);
#endif
}

static inline size_t
jiffy_scan_ascii_string_body_slashes(
    const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.scan_ascii_slashes(p, len, i);
#elif defined(JIFFY_ARCH_X86_64)
    size_t rem = len - i;
    if (JIFFY_LIKELY(rem >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
        if (JIFFY_LIKELY(m != 0)) {
            return i + jiffy_ctz32(m);
        }
        if (rem == 16) {
            return len;
        }
        return g_jiffy_simd_vtable.scan_ascii_slashes(p, len, i + 16);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_ascii_slashes_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_scan_ascii_slashes_neon(p, len, i);
#else
    return jiffy_scan_ascii_slashes_fallback(p, len, i);
#endif
}

static inline size_t
jiffy_scan_utf8_string_body(
    const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.scan_utf8(p, len, i);
#elif defined(JIFFY_ARCH_X86_64)
    size_t rem = len - i;
    if (JIFFY_LIKELY(rem >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_utf8_stop_mask(v);
        if (JIFFY_LIKELY(m != 0)) {
            return i + jiffy_ctz32(m);
        }
        if (rem == 16) {
            return len;
        }
        return g_jiffy_simd_vtable.scan_utf8(p, len, i + 16);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_utf8_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_scan_utf8_neon(p, len, i);
#else
    return jiffy_scan_utf8_fallback(p, len, i);
#endif
}

static inline size_t
jiffy_scan_utf8_string_body_slashes(
    const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.scan_utf8_slashes(p, len, i);
#elif defined(JIFFY_ARCH_X86_64)
    size_t rem = len - i;
    if (JIFFY_LIKELY(rem >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t m = jiffy_sse2_utf8_slashes_stop_mask(v);
        if (JIFFY_LIKELY(m != 0)) {
            return i + jiffy_ctz32(m);
        }
        if (rem == 16) {
            return len;
        }
        return g_jiffy_simd_vtable.scan_utf8_slashes(p, len, i + 16);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = jiffy_sse2_utf8_slashes_stop_mask(v);
        return i + jiffy_ctz32(m);
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_scan_utf8_slashes_neon(p, len, i);
#else
    return jiffy_scan_utf8_slashes_fallback(p, len, i);
#endif
}

static inline size_t
jiffy_encode_copy_ascii(
    unsigned char* JIFFY_RESTRICT dst, size_t dst_cap,
    const unsigned char* JIFFY_RESTRICT src, size_t src_len,
    int escape_slashes)
{
    if (JIFFY_UNLIKELY(src_len == 0 || dst_cap == 0)) {
        return 0;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.encode_copy_ascii(dst, dst_cap, src, src_len, escape_slashes);
#elif defined(JIFFY_ARCH_X86_64)
    size_t lim = src_len < dst_cap ? src_len : dst_cap;
    if (JIFFY_LIKELY(lim >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)src);
        _mm_storeu_si128((__m128i*)(void*)dst, v);
        uint32_t m = escape_slashes
            ? jiffy_sse2_ascii_slashes_stop_mask(v)
            : jiffy_sse2_ascii_stop_mask(v);
        if (m != 0) {
            return jiffy_ctz32(m);
        }
        if (lim == 16) {
            return 16;
        }
        return 16 + g_jiffy_simd_vtable.encode_copy_ascii(
            dst + 16, dst_cap - 16, src + 16, src_len - 16, escape_slashes);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, src, lim);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t m = escape_slashes
            ? jiffy_sse2_ascii_slashes_stop_mask(v)
            : jiffy_sse2_ascii_stop_mask(v);
        size_t tz = jiffy_ctz32(m);
        if (JIFFY_LIKELY(dst_cap >= 16)) {
            _mm_storeu_si128((__m128i*)(void*)dst, v);
        } else {
            jiffy_copy_sub16(dst, tail, tz);
        }
        return tz;
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_encode_copy_ascii_neon(dst, dst_cap, src, src_len, escape_slashes);
#else
    return jiffy_encode_copy_ascii_fallback(dst, dst_cap, src, src_len, escape_slashes);
#endif
}

static inline size_t
jiffy_skip_whitespace(
    const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
    // Fast 1-byte inline check: non-whitespace > 0x20 exits in a single compare
    unsigned char c = p[i];
    if (JIFFY_LIKELY(c > 0x20 || (c != ' ' && c != '\n' && c != '\r' && c != '\t'))) {
        return i;
    }
    i++;
    if (JIFFY_UNLIKELY(i >= len)) {
        return len;
    }
#if defined(JIFFY_FORCE_ISA)
    return g_jiffy_simd_vtable.skip_ws(p, len, i);
#elif defined(JIFFY_ARCH_X86_64)
    size_t rem = len - i;
    if (JIFFY_LIKELY(rem >= 16)) {
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)(p + i));
        uint32_t non_ws = (~jiffy_sse2_ws_mask(v)) & 0xFFFFu;
        if (JIFFY_LIKELY(non_ws != 0)) {
            return i + jiffy_ctz32(non_ws);
        }
        if (rem == 16) {
            return len;
        }
        return g_jiffy_simd_vtable.skip_ws(p, len, i + 16);
    } else {
        unsigned char tail[16];
        jiffy_load_tail16_zero(tail, p + i, rem);
        __m128i v = _mm_loadu_si128((const __m128i*)(const void*)tail);
        uint32_t non_ws = ~jiffy_sse2_ws_mask(v);
        return i + jiffy_ctz32(non_ws);
    }
#elif defined(JIFFY_ARCH_ARM64)
    return jiffy_skip_ws_neon(p, len, i);
#else
    return jiffy_skip_ws_fallback(p, len, i);
#endif
}

static inline int
jiffy_skip_raw_container_fast(
    const unsigned char* JIFFY_RESTRICT p, size_t len,
    size_t start, size_t limit,
    size_t* out_close_idx, int* out_is_empty)
{
#if !defined(JIFFY_FORCE_ISA) && defined(JIFFY_ARCH_ARM64)
    return jiffy_skip_raw_neon(p, len, start, limit, out_close_idx, out_is_empty);
#elif !defined(JIFFY_FORCE_ISA) && !defined(JIFFY_ARCH_X86_64)
    return jiffy_skip_raw_fallback(p, len, start, limit, out_close_idx, out_is_empty);
#else
    return g_jiffy_simd_vtable.skip_raw(p, len, start, limit, out_close_idx, out_is_empty);
#endif
}

#endif // JIFFY_SIMD_H
