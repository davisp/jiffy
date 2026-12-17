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
//   c_src/jiffy_simd.h:93:9: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:93:9: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//   c_src/jiffy_simd.h:140:9: remark: vectorized loop (vectorization width: 16, interleaved count: 1) [-Rpass=loop-vectorize]
//
// GCC
// ====
// % gcc -march=native -S -O3 -fopt-info-vec-all -I "$ERL_INC" -I c_src  -c c_src/jiffy.c -o jiffy.s 2>&1 | grep -i -w 'optimized'| grep simd
//
//   c_src/jiffy_simd.h:111:66: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:98:21: optimized: basic block part vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:111:66: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:156:51: optimized: loop vectorized using 32 byte vectors
//   c_src/jiffy_simd.h:143:21: optimized: basic block part vectorized using 16 byte vectors
//   c_src/jiffy_simd.h:98:21: optimized: basic block part vectorized using 16 byte vectors

#ifndef JIFFY_SIMD_H
#define JIFFY_SIMD_H

#include <stdint.h>
#include <string.h>

#define JIFFY_SIMD_BLOCK_SIZE 32

#if defined(__GNUC__) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#define JIFFY_CTZ_SCAN 1
#endif

#ifdef JIFFY_CTZ_SCAN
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
    if (lo | hi) {
        int bit = lo ? __builtin_ctzll(lo) : 64 + __builtin_ctzll(hi);
        return bit / 8;
    }
    return 16;
}
#endif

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
#ifdef JIFFY_CTZ_SCAN

    while (len - i >= 16) {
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
            signed char c = p[i + j];
            stop[j] = (c < 0x20) | (c == '"') | (c == '\\');
        }
        int n = jiffy_first_stop(stop);
        i += n;
        if (n < 16) {
            return i;
        }
    }
#else
    while (i + JIFFY_SIMD_BLOCK_SIZE <= len && !jiffy_block_has_stop(p + i)) {
        i += JIFFY_SIMD_BLOCK_SIZE;
    }
#endif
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
#ifdef JIFFY_CTZ_SCAN
    while (len - i >= 16) {
        unsigned char stop[16];
#ifdef __clang__
        // See the note in jiffy_scan_ascii_string_body
#pragma clang loop unroll(disable)
#endif
        for (int j = 0; j < 16; j++) {
            // Unsigned here, so non-ascii bytes don't stop the scan
            unsigned char c = p[i + j];
            stop[j] = (c < 0x20) | (c == '"') | (c == '\\');
        }
        int n = jiffy_first_stop(stop);
        i += n;
        if (n < 16) {
            return i;
        }
    }
#else
    while (i + JIFFY_SIMD_BLOCK_SIZE <= len && !jiffy_block_has_utf8_stop(p + i)) {
        i += JIFFY_SIMD_BLOCK_SIZE;
    }
#endif
    while (i < len && p[i] >= 0x20 && p[i] != '"' && p[i] != '\\') {
        i++;
    }
    return i;
}

#endif
