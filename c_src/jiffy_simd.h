// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.
//
// Structure the scan-ahead logic so it's both readable and so that Clang and
// GCC will auto-vectorize the code. For the auto-vectorizer we want to have a
// loop with a known bound and no early exit, which is a bit tricky, since the
// whole idea is to exit when we find a "stop" character. To get the best of
// both worlds, scan fixed-size blocks then use just a single intrinsic ctz to
// get the exact position of the stop byte.
//
// GCC and Clang auto-vectorize both scans below at -O3
//
// ERL_INC="$(erl -noshell -eval 'io:format("~ts/erts-~ts/include", [code:root_dir(), erlang:system_info(version)]), halt().')"
//
// Clang
// ===
// % clang-22 -march=native -S -O3 -Rpass='.*vectoriz.*' -I "$ERL_INC" -I c_src  -c c_src/jiffy.c  -o jiffy.s 2>&1 | grep -i -w 'vectorized' | grep simd
//
//   c_src/jiffy_simd.h:87:5: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:87:5: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:87:5: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:87:5: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:107:5: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//
// GCC
// ====
// % gcc -march=native -S -O3 -fopt-info-vec-all -I "$ERL_INC" -I c_src  -c c_src/jiffy.c -o jiffy.s 2>&1 | grep -i -w 'optimized'| grep simd
//
//   c_src/jiffy_simd.h:130:20: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:92:17: optimized: basic block part vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:130:20: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:146:51: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:87:23: optimized: loop vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:92:17: optimized: basic block part vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:109:17: optimized: basic block part vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:92:17: optimized: basic block part vectorized using 16 byte vectors

#ifndef JIFFY_SIMD_H
#define JIFFY_SIMD_H

#include <stdint.h>
#include <string.h>

#if defined(__GNUC__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#define JIFFY_CTZ_SCAN 1
#endif

// The clever bit. Use ctz (num of trailing 0-bits, starting at the lsb) to
// count trailing zeros to get the position of the first stop. First stop is
// the lowest non-0 byte (little-endian). Returns 16 if there are no stops.
// Maybe some standard libc str or mem function can do this in the future
static inline int
jiffy_first_stop(const unsigned char* stop)
{
    uint64_t lo, hi;
    memcpy(&lo, stop, 8);
    memcpy(&hi, stop + 8, 8);
    if (!(lo | hi)) {
        return 16;
    }
#ifdef JIFFY_CTZ_SCAN
    return (lo ? __builtin_ctzll(lo) : 64 + __builtin_ctzll(hi)) / 8;
#else
    int n = 0;
    while (!stop[n]) {
        n++;
    }
    return n;
#endif
}

// Position of the first of 16 chars which isn't plain ASCII text, or 16
static inline int
jiffy_ascii_block(const unsigned char* JIFFY_RESTRICT p)
{
    unsigned char stop[16];
#ifdef __clang__
    // For some reason unrolling this loop stops it being
    // auto-vectorized by clang, so resort to ugly pragmas.
    // Checked on clang 22. Revisit in the future. maybe they'll
    // fix it
#pragma clang loop unroll(disable)
#endif
    // We rely on this being auto-vectorized to avoid writing a
    // goop of inline assembly. Let the compilers do the hard
    // part for us.
    for (int j = 0; j < 16; j++) {
        // Signed so comparisons will catch both ctrl char and
        // non-ascii bytes (non-ascii chars will have msb set
        // which becomes negative (-128 to -1))
        signed char c = p[j];
        stop[j] = (c < 0x20) | (c == '"') | (c == '\\');
    }
    return jiffy_first_stop(stop);
}

// Let utf8 multibyte chunks through. This is so we can scan a whole
// block and then validate as a block later.
static inline int
jiffy_utf8_block(const unsigned char* JIFFY_RESTRICT p)
{
    unsigned char stop[16];
#ifdef __clang__
    // See the note in jiffy_ascii_block
#pragma clang loop unroll(disable)
#endif
    for (int j = 0; j < 16; j++) {
        // Unsigned here, so non-ascii bytes don't stop the scan
        stop[j] = (p[j] < 0x20) | (p[j] == '"') | (p[j] == '\\');
    }
    return jiffy_first_stop(stop);
}

static inline int
jiffy_is_plain(unsigned char c)
{
    return c >= 0x20 && c < 0x80 && c != '"' && c != '\\';
}

static inline size_t
jiffy_scan_ascii_string_body(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (len - i >= 16) {
        int n = jiffy_ascii_block(p + i);
        i += n;
        if (n < 16) {
            return i;
        }
    }
    while (i < len && jiffy_is_plain(p[i])) {
        i++;
    }
    return i;
}

static inline size_t
jiffy_scan_utf8_string_body(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while (len - i >= 16) {
        int n = jiffy_utf8_block(p + i);
        i += n;
        if (n < 16) {
            return i;
        }
    }
    while (i < len && p[i] >= 0x20 && p[i] != '"' && p[i] != '\\') {
        i++;
    }
    return i;
}

// Return 0 when all 8 chars are plain ASCII
static inline uint64_t
jiffy_word_stops(uint64_t w)
{
    // Non ASCII chars have the top bit set then subtractions set the
    // top bit of a ctrl char, \ or quote
    const uint64_t ones = 0x0101010101010101ULL;
    return (w |
            (w - ones * 0x20) |
            ((w ^ ones * '"') - ones) |
            ((w ^ ones * '\\') - ones)) & ones * 0x80;
}

// Copy until first non-ASCII char. Last block/word overlaps the one
// before it, so the end doesn't have to go byte by byte.
static inline size_t
jiffy_copy_ascii(unsigned char* JIFFY_RESTRICT dst, const unsigned char* JIFFY_RESTRICT p, size_t len)
{
    uint64_t v, w;
    uint32_t a, b;
    size_t i = 0;

    if (len >= 16) {
        for (; i < len - 16; i += 16) {
            int n = jiffy_ascii_block(p + i);
            memcpy(dst + i, p + i, 16);
            if (n < 16) {
                return i + n;
            }
        }
        i = len - 16;
        memcpy(dst + i, p + i, 16);
        return i + jiffy_ascii_block(p + i);
    }
    if (len >= 8) {
        memcpy(&v, p, 8);
        memcpy(&w, p + len - 8, 8);
        memcpy(dst, &v, 8);
        memcpy(dst + len - 8, &w, 8);
        if (!(jiffy_word_stops(v) | jiffy_word_stops(w))) {
            return len;
        }
    } else if (len >= 4) {
        memcpy(&a, p, 4);
        memcpy(&b, p + len - 4, 4);
        memcpy(dst, &a, 4);
        memcpy(dst + len - 4, &b, 4);
        if (!jiffy_word_stops(a | (uint64_t) b << 32)) {
            return len;
        }
    }
    while (i < len && jiffy_is_plain(p[i])) {
        dst[i] = p[i];
        i++;
    }
    return i;
}

#endif
