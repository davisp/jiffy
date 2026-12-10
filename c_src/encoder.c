// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#include <assert.h>
#include <limits.h>
#include <stdint.h>
#include <string.h>

#include "jiffy.h"
#include "jiffy_simd.h"
#include "jiffy_utf8.h"
#include "ryu/ryu.h"

#define BIN_INC_SIZE 2048

// How many bytes to count for {json,...} and bignums. These are shouldn't be
// proportional to the length as we just emit them to Erlang but they shouldn't
// be 0 either. Use 16 bytes for them.
#define UNKNOWN_BYTES 16

// When we flush output buffer to an iolist double the next chunk size so a
// large doc is emitted in O(log n) segments. But we also limit it at 64KB
// size. This should reduce total number of memory allocations (those can
// become a bottleneck).
#define MAX_CHUNK_SIZE (64 * 1024)

#define MIN(X, Y) ((X) < (Y) ? (X) : (Y))

#define SMALL_TERMSTACK_SIZE 16

// The first chunk of output is a buffer on stack to allow faster encoding
// of small json objects. We'll allocate the resource on the demand only if
// we have to yield
#define BUF_NONE 0
#define BUF_BIN 1
#define BUF_STACK 2

#define MAYBE_PRETTY(e)             \
do {                                \
    if(e->pretty) {                 \
        if(!enc_shift(e))           \
            return 0;               \
    }                               \
} while(0)

typedef struct {
    ERL_NIF_TERM* elements;
    size_t size;
    size_t top;

    ERL_NIF_TERM __default_elements[SMALL_TERMSTACK_SIZE];
} TermStack;

typedef struct {
    ErlNifEnv*      env;
    jiffy_st*       atoms;

    size_t          bytes_per_red;

    int             uescape;
    int             pretty;
    int             use_nil;
    int             escape_forward_slashes;

    int             shiftcnt;
    int             count;

    size_t          iosize;
    ERL_NIF_TERM    iolist;
    int             partial_output;

    ErlNifBinary    buffer;
    int             have_buffer;    // BUF_NONE | BUF_BIN | BUF_STACK
    size_t          chunk_size;

    unsigned char*  p;
    size_t          i;
    size_t          cap;

    int             top_is_value;
} Encoder;


// String constants for pretty printing.
// Every string starts with its length.
#define NUM_SHIFTS 8
static char* shifts[NUM_SHIFTS] = {
    "\x01\n",
    "\x03\n  ",
    "\x05\n    ",
    "\x07\n      ",
    "\x09\n        ",
    "\x0b\n          ",
    "\x0d\n            ",
    "\x0f\n              "
};


static inline ERL_NIF_TERM
termstack_save(ErlNifEnv* env, TermStack* stack)
{
    return enif_make_tuple_from_array(env, stack->elements, (unsigned int)stack->top);
}

static inline int
termstack_restore(ErlNifEnv* env, ERL_NIF_TERM from, TermStack* stack)
{
    const ERL_NIF_TERM* elements;
    int arity;

    if(enif_get_tuple(env, from, &arity, &elements)) {
        assert(arity > 0 && "Erlang bug: enif_get_tuple returned a negative arity");

        stack->top = arity;

        if(arity <= SMALL_TERMSTACK_SIZE) {
            stack->elements = &stack->__default_elements[0];
            stack->size = SMALL_TERMSTACK_SIZE;
        } else {
            size_t size = SMALL_TERMSTACK_SIZE;
            while(size < stack->top) {
                size *= 2;
            }
            stack->size = size;
            stack->elements = enif_alloc(size * sizeof(ERL_NIF_TERM));

            if(!stack->elements) {
                return 0;
            }
        }

        memcpy(stack->elements, elements, arity * sizeof(ERL_NIF_TERM));
        return 1;
    }

    return 0;
}

static inline void
termstack_destroy(TermStack* stack)
{
    if(stack->elements != &stack->__default_elements[0]) {
        enif_free(stack->elements);
    }
}

static inline void
termstack_push(TermStack* stack, ERL_NIF_TERM term)
{

    if(stack->top == stack->size) {
        size_t new_size = stack->size * 2;
        size_t num_bytes = new_size * sizeof(ERL_NIF_TERM);

        if (stack->elements == &stack->__default_elements[0]) {
            ERL_NIF_TERM* elems = enif_alloc(num_bytes);
            memcpy(elems, stack->elements, SMALL_TERMSTACK_SIZE * sizeof(ERL_NIF_TERM));
            stack->elements = elems;
        } else {
            stack->elements = enif_realloc(stack->elements, num_bytes);
        }

        stack->size = new_size;
    }

    assert(stack->top < stack->size);
    stack->elements[stack->top++] = term;
}

static inline ERL_NIF_TERM
termstack_pop(TermStack* stack)
{
    assert(stack->top > 0 && stack->top <= stack->size);
    return stack->elements[--stack->top];
}

static inline int
termstack_is_empty(TermStack* stack)
{
    return stack->top == 0;
}

static inline void
enc_push(Encoder* e, TermStack* stack,
         ERL_NIF_TERM rest, ERL_NIF_TERM marker, ERL_NIF_TERM value)
{
    termstack_push(stack, rest);
    termstack_push(stack, marker);
    termstack_push(stack, value);
    e->top_is_value = 1;
}

static void
enc_setup(Encoder* e, jiffy_st* st, unsigned char* buf, size_t size)
{
    memset(e, 0, sizeof(*e));

    e->atoms = st;
    e->bytes_per_red = DEFAULT_BYTES_PER_REDUCTION;
    e->chunk_size = BIN_INC_SIZE;
    e->top_is_value = 1;

    e->have_buffer = BUF_STACK;
    e->p = buf;
    e->cap = size;
}

static int
enc_init(Encoder* e, ErlNifEnv* env)
{
    e->env = env;
    return 1;
}

void
enc_destroy(ErlNifEnv* env, void* obj)
{
    Encoder* e = (Encoder*) obj;

    if(e->have_buffer == BUF_BIN) {
        enif_release_binary(&e->buffer);
    }
}

static ERL_NIF_TERM
make_error(jiffy_st* st, ErlNifEnv* env, const char* error)
{
    return enif_make_tuple2(env, st->atom_error, make_atom(env, error));
}

static ERL_NIF_TERM
enc_error(Encoder* e, const char* msg)
{
    //assert(0 && msg);
    return make_error(e->atoms, e->env, msg);
}

static ERL_NIF_TERM
make_obj_error(jiffy_st* st, ErlNifEnv* env,
        const char* error, ERL_NIF_TERM obj)
{
    ERL_NIF_TERM reason = enif_make_tuple2(env, make_atom(env, error), obj);
    return enif_make_tuple2(env, st->atom_error, reason);
}

static ERL_NIF_TERM
enc_obj_error(Encoder* e, const char* msg, ERL_NIF_TERM obj)
{
    return make_obj_error(e->atoms, e->env, msg, obj);
}

static int
enc_flush(Encoder* e)
{
    ERL_NIF_TERM bin;

    if(e->i == 0) {
        return 1;
    }

    if(e->have_buffer == BUF_STACK) {
        memcpy(enif_make_new_binary(e->env, e->i, &bin), e->p, e->i);
    } else {
        if(e->i < e->buffer.size) {
            if(!enif_realloc_binary(&e->buffer, e->i)) {
                return 0;
            }
        }
        bin = enif_make_binary(e->env, &e->buffer);
    }
    e->have_buffer = BUF_NONE;

    e->iolist = enif_make_list_cell(e->env, bin, e->iolist);
    e->iosize += e->i;
    e->i = 0;

    // Grow the next chunk geometrically so large outputs flush O(log n) times.
    if(e->chunk_size < MAX_CHUNK_SIZE) {
        e->chunk_size <<= 1;
    }

    return 1;
}

static inline int
enc_ensure(Encoder* e, size_t req)
{
    size_t new_size = BIN_INC_SIZE;

    if(JIFFY_LIKELY(e->have_buffer)) {
        if(JIFFY_LIKELY(req < (e->cap - e->i))) {
            return 1;
        }

        if(JIFFY_UNLIKELY(!enc_flush(e))) {
            return 0;
        }

        // If we have_buffer we don't want to short-cut return unless that
        // buffer size is big enough. If it isn't, release it and allocate a
        // newer one of the right size. Otherwise we could return a small
        // buffer then risk a memory overrwrite on a memcpy.
        if(e->have_buffer) {
            if(req < (e->cap - e->i)) {
                return 1;
            }
            if(e->have_buffer == BUF_BIN) {
                enif_release_binary(&e->buffer);
            }
            e->have_buffer = BUF_NONE;
        }
    }

    for(new_size = e->chunk_size; new_size < req; new_size <<= 1);

    if(!enif_alloc_binary(new_size, &e->buffer)) {
        return 0;
    }

    e->have_buffer = BUF_BIN;

    e->p = e->buffer.data;
    e->cap = e->buffer.size;
    e->i = 0;

    return 1;
}

// Before yielding keep encoder on the stack
static Encoder*
enc_to_resource(ErlNifEnv* env, Encoder* e, ERL_NIF_TERM* res)
{
    // enif_alloc_resource crashes the VM if it cannot allocate
    Encoder* r = enif_alloc_resource(e->atoms->res_enc, sizeof(Encoder));
    assert(r != NULL);

    // If we yielded means we should need more output buffer than the first
    // chunk holds, and enc_unknown() only keeps it while it can't fill up
    // past a yield, so we shouldn't have a stack buffer any longer
    assert(e->have_buffer != BUF_STACK);

    memcpy(r, e, sizeof(Encoder));
    // buffer belongs to the resource now
    e->have_buffer = BUF_NONE;

    *res = enif_make_resource(env, r);
    enif_release_resource(r);
    return r;
}

static inline int
enc_literal(Encoder* e, const char* literal, size_t len)
{
    if(!enc_ensure(e, len)) {
        return 0;
    }

    memcpy(&(e->p[e->i]), literal, len);
    e->i += len;
    e->count++;
    return 1;
}

static int
enc_unknown(Encoder* e, ERL_NIF_TERM value) {
    ERL_NIF_TERM bin;
    int keep;

    // Not output, it only counts towards reductions and yields
    e->iosize += UNKNOWN_BYTES;

    // Bignums are encoded in Erlang as the NIF API
    // does not have functions for dealing with them.
    //
    // See if we can copy a short run and keep teh buffer around. Otherwise if
    // we hand the buffer over it will cost a realloc and a new buffer for each
    // such unknown value. The stack buffer has to be gone before we yield,
    // so it's kept only if filling it up can't get us there.
    keep = e->have_buffer == BUF_BIN || (e->have_buffer == BUF_STACK
        && e->iosize + e->i + e->cap <= yield_threshold(e->bytes_per_red));

    if(keep && e->i > 0 && e->i <= BIN_INC_SIZE) {
        memcpy(enif_make_new_binary(e->env, e->i, &bin), e->p, e->i);
        e->iolist = enif_make_list_cell(e->env, bin, e->iolist);
        e->iosize += e->i;
        e->i = 0;
    } else if(!enc_flush(e)) {
        return 0;
    }

    e->iolist = enif_make_list_cell(e->env, value, e->iolist);
    e->partial_output = 1;

    return 1;
}

static inline int
enc_special_character(Encoder* e, int val) {
    switch(val) {
        case '\"':
        case '\\':
            e->p[e->i++] = '\\';
            e->p[e->i++] = val;
            return 1;
        case '\b':
            e->p[e->i++] = '\\';
            e->p[e->i++] = 'b';
            return 1;
        case '\f':
            e->p[e->i++] = '\\';
            e->p[e->i++] = 'f';
            return 1;
        case '\n':
            e->p[e->i++] = '\\';
            e->p[e->i++] = 'n';
            return 1;
        case '\r':
            e->p[e->i++] = '\\';
            e->p[e->i++] = 'r';
            return 1;
        case '\t':
            e->p[e->i++] = '\\';
            e->p[e->i++] = 't';
            return 1;
        case '/':
            if(!e->escape_forward_slashes) {
                return 0;
            }
            e->p[e->i++] = '\\';
            e->p[e->i++] = '/';
            return 1;
        default:
            if(val < 0x20) {
                e->i += unicode_uescape(val, &(e->p[e->i]));
                return 1;
            }

            return 0;
    }
}

// ERL_NIF_UTF8 was added in NIF 2.17 (OTP 26). We detect it to know
// if we can pass it to enif_get_atom()
#if ERL_NIF_MAJOR_VERSION > 2 \
        || (ERL_NIF_MAJOR_VERSION == 2 && ERL_NIF_MINOR_VERSION >= 17)
#define JIFFY_ENIF_HAS_UTF8 1
#endif

static inline int
enc_quoted(Encoder* e,
           const unsigned char* JIFFY_RESTRICT data,
           size_t size,
           int latin1_only)
{
    static const int MAX_ESCAPE_LEN = 12;
    size_t i = 0;
    size_t start;
    size_t ulen;
    int uval;
    int esc_len;

    if(!enc_ensure(e, size + MAX_ESCAPE_LEN + 1)) {
        return 0;
    }

    e->p[e->i++] = '\"';

    while(i < size) {
        if(!enc_ensure(e, MAX_ESCAPE_LEN)) {
            return 0;
        }

        if(JIFFY_UNLIKELY(enc_special_character(e, data[i]))) {
            i++;
        } else if(JIFFY_LIKELY(data[i] < 0x80)) {
            // Scan ahead for plain ASCII chars that don't need escaping.
            start = i;
            i++;
            if(e->escape_forward_slashes) {
                while(i < size
                        && data[i] >= 0x20
                        && data[i] < 0x80
                        && data[i] != '\"'
                        && data[i] != '\\'
                        && data[i] != '/') {
                    i++;
                }
            } else {
                i = jiffy_scan_ascii_string_body(data, size, i);
            }
            size_t run = i - start;
            if(!enc_ensure(e, run)) {
                return 0;
            }
            memcpy(&(e->p[e->i]), &data[start], run);
            e->i += run;
        } else if(latin1_only) {
            if(JIFFY_UNLIKELY(e->uescape)) {
                e->i += unicode_uescape((int)data[i], &(e->p[e->i]));
            } else {
                e->i += unicode_to_utf8((int)data[i], &(e->p[e->i]));
            }
            i++;
        } else if(JIFFY_UNLIKELY(e->uescape)) {
            ulen = utf8_validate((unsigned char*)&(data[i]), size - i);
            if(JIFFY_UNLIKELY(ulen == 0)) {
                return 0;
            }
            uval = utf8_to_unicode((unsigned char*)&(data[i]), size - i);
            if(uval < 0) {
                return 0;
            }
            esc_len = unicode_uescape(uval, &(e->p[e->i]));
            if(esc_len < 0) {
                return 0;
            }
            e->i += esc_len;
            i += ulen;
        } else {
            // Non-ASCII UTF-8 . Scan through the run first and then validate
            // the whole thing, kinda how we do it for ASCII only.
            start = i;
            i++;
            if(e->escape_forward_slashes) {
                while(i < size
                        && data[i] >= 0x20
                        && data[i] != '\"'
                        && data[i] != '\\'
                        && data[i] != '/') {
                    i++;
                }
            } else {
                i = jiffy_scan_utf8_string_body(data, size, i);
            }
            size_t run = i - start;
            if(JIFFY_UNLIKELY(!utf8_validate_range(&data[start], run))) {
                return 0;
            }
            if(JIFFY_UNLIKELY(!enc_ensure(e, run))) {
                return 0;
            }
            memcpy(&(e->p[e->i]), &data[start], run);
            e->i += run;
        }
    }

    if(!enc_ensure(e, 1)) {
        return 0;
    }

    e->p[e->i++] = '\"';
    e->count++;

    return 1;
}

static int
enc_atom(Encoder* e, ERL_NIF_TERM val)
{
    // 255 code points * max 4 UTF-8 bytes + NUL fits in 1024.
    unsigned char data[1024];
    int n;

#ifdef JIFFY_ENIF_HAS_UTF8
    n = enif_get_atom(e->env, val, (char*)data, sizeof(data), ERL_NIF_UTF8);
    if(n <= 0) {
        return 0;
    }
    return enc_quoted(e, data, (size_t)n - 1, 0);
#else
    n = enif_get_atom(e->env, val, (char*)data, sizeof(data), ERL_NIF_LATIN1);
    if(n <= 0) {
        return 0;
    }
    return enc_quoted(e, data, (size_t)n - 1, 1);
#endif
}

static int
enc_string(Encoder* e, ERL_NIF_TERM val)
{
    ErlNifBinary bin;

    if(!enif_inspect_binary(e->env, val, &bin)) {
        return 0;
    }

    return enc_quoted(e, bin.data, bin.size, 0);
}

// From https://www.slideshare.net/andreialexandrescu1/three-optimization-tips-for-c-15708507

#define P01 10
#define P02 100
#define P03 1000
#define P04 10000
#define P05 100000
#define P06 1000000
#define P07 10000000
#define P08 100000000
#define P09 1000000000
#define P10 10000000000
#define P11 100000000000L
#define P12 1000000000000L

static inline int
digits10(ErlNifUInt64 v)
{
    if (v < P01) return 1;
    if (v < P02) return 2;
    if (v < P03) return 3;
    if (v < P12) {
        if (v < P08) {
            if (v < P06) {
                if (v < P04) {
                    return 4;
                }
                return 5 + (v >= P05);
            }
            return 7 + (v >= P07);
        }
        if (v < P10) {
            return 9 + (v >= P09);
        }
        return 11 + (v >= P11);
    }
    return 12 + digits10(v / P12);
}

static inline unsigned int
u64ToAsciiTable(unsigned char *dst, ErlNifUInt64 value)
{
    static const char digits[201] =
        "0001020304050607080910111213141516171819"
        "2021222324252627282930313233343536373839"
        "4041424344454647484950515253545556575859"
        "6061626364656667686970717273747576777879"
        "8081828384858687888990919293949596979899";
    const int length = digits10(value);
    int next = length - 1;
    while (value >= 100) {
        const int i = (value % 100) * 2;
        value /= 100;
        dst[next] = digits[i + 1];
        dst[next - 1] = digits[i];
        next -= 2;
    }
    // Handle last 1-2 digits.
    if (value < 10) {
        dst[next] = '0' + (unsigned int) value;
    } else {
        const int i = (unsigned int) value * 2;
        dst[next] = digits[i + 1];
        dst[next - 1] = digits[i];
    }
    return length;
}

static inline unsigned
i64ToAsciiTable(unsigned char *dst, ErlNifSInt64 value)
{
    if (value < 0) {
        *dst++ = '-';
        // Negate as unsigned: -value overflows for the smallest 64 bit
        // integer, and signed overflow is undefined behavior
        return 1 + u64ToAsciiTable(dst, 0 - (ErlNifUInt64) value);
    } else {
        return u64ToAsciiTable(dst, value);
    }
}

static inline int
enc_long(Encoder* e, ErlNifSInt64 val)
{
    if(!enc_ensure(e, 32)) {
        return 0;
    }

    e->i += i64ToAsciiTable(&(e->p[e->i]), val);
    e->count++;

    return 1;
}

static inline int
enc_double(Encoder* e, double val)
{
    if(!enc_ensure(e, 32)) {
        return 0;
    }

    // Normalize -0.0 to 0.0 for JSON output
    if(val == 0.0) val = 0.0;

    e->i += d2s_buffered_n(val, (char*)&(e->p[e->i]));
    e->count++;
    return 1;
}

static inline int
enc_char(Encoder* e, char c)
{
    if(!enc_ensure(e, 1)) {
        return 0;
    }

    e->p[e->i++] = c;
    return 1;
}

static inline int
enc_object_key(ErlNifEnv *env, Encoder* e, ERL_NIF_TERM val)
{
    ErlNifSInt64 ival;
    double dval;

    switch(enif_term_type(env, val)) {
        case ERL_NIF_TERM_TYPE_BITSTRING:
            return enc_string(e, val);
        case ERL_NIF_TERM_TYPE_ATOM:
            return enc_atom(e, val);
        case ERL_NIF_TERM_TYPE_INTEGER:
            return enif_get_int64(env, val, &ival)
                && enc_char(e, '"') && enc_long(e, ival) && enc_char(e, '"');
        case ERL_NIF_TERM_TYPE_FLOAT:
            return enif_get_double(env, val, &dval)
                && enc_char(e, '"') && enc_double(e, dval) && enc_char(e, '"');
        default:
            return 0;
    }
}

static int
enc_shift(Encoder* e) {
    int i;
    char* shift;
    assert(e->shiftcnt >= 0 && "Invalid shift count.");
    shift = shifts[MIN(e->shiftcnt, NUM_SHIFTS-1)];

    if(!enc_literal(e, shift + 1, *shift))
        return 0;

    // Finish the rest of this shift it's it bigger than
    // our largest predefined constant.
    for(i = NUM_SHIFTS - 1; i < e->shiftcnt; i++) {
        if(!enc_literal(e, "  ", 2))
            return 0;
    }

    return 1;
}

static inline int
enc_start_object(Encoder* e)
{
    e->count++;
    e->shiftcnt++;
    if(!enc_char(e, '{'))
        return 0;
    MAYBE_PRETTY(e);
    return 1;
}

static inline int
enc_end_object(Encoder* e)
{
    e->shiftcnt--;
    MAYBE_PRETTY(e);
    return enc_char(e, '}');
}

static inline int
enc_start_array(Encoder* e)
{
    e->count++;
    e->shiftcnt++;
    if(!enc_char(e, '['))
        return 0;
    MAYBE_PRETTY(e);
    return 1;
}

static inline int
enc_end_array(Encoder* e)
{
    e->shiftcnt--;
    MAYBE_PRETTY(e);
    return enc_char(e, ']');
}

static inline int
enc_colon(Encoder* e)
{
    if(e->pretty)
        return enc_literal(e, " : ", 3);
    return enc_char(e, ':');
}

static inline int
enc_comma(Encoder* e)
{
    if(!enc_char(e, ','))
        return 0;
    MAYBE_PRETTY(e);
    return 1;
}

#if defined(_MSC_VER) && !defined(__clang__)
#define JIFFY_NOINLINE __declspec(noinline)
#elif defined(__GNUC__) || defined(__clang__)
#define JIFFY_NOINLINE __attribute__((noinline))
#else
#define JIFFY_NOINLINE
#endif

// Segmented C stack of active ErlNifMapIterators.
// Blocks are never relocated in memory once allocated so internal ERTS
// iterator pointers remain pinned for their entire lifetime, and map nesting
// up to depth 16 uses zero heap allocations.
#define MAPITER_BLOCK_SIZE 16

typedef struct MapIterBlock {
    ErlNifMapIterator iters[MAPITER_BLOCK_SIZE];
    size_t stack_pos[MAPITER_BLOCK_SIZE];
    struct MapIterBlock* prev;
} MapIterBlock;

typedef struct {
    MapIterBlock* curr_block;
    size_t top_in_block;
    size_t total_top;
    MapIterBlock first_block;
} MapIterStack;

static inline void
mapiter_init(MapIterStack* ms)
{
    ms->curr_block = &ms->first_block;
    ms->first_block.prev = NULL;
    ms->top_in_block = 0;
    ms->total_top = 0;
}

static inline ErlNifMapIterator*
mapiter_alloc_slot(MapIterStack* ms)
{
    if(JIFFY_UNLIKELY(ms->top_in_block == MAPITER_BLOCK_SIZE)) {
        MapIterBlock* blk = (MapIterBlock*) enif_alloc(sizeof(MapIterBlock));
        if(!blk) {
            return NULL;
        }
        blk->prev = ms->curr_block;
        ms->curr_block = blk;
        ms->top_in_block = 0;
    }
    return &ms->curr_block->iters[ms->top_in_block];
}

static inline void
mapiter_commit_slot(MapIterStack* ms)
{
    assert(ms->top_in_block < MAPITER_BLOCK_SIZE);
    ms->top_in_block++;
    ms->total_top++;
}

static inline ErlNifMapIterator*
mapiter_top(MapIterStack* ms)
{
    assert(ms->total_top > 0 && ms->top_in_block > 0);
    return &ms->curr_block->iters[ms->top_in_block - 1];
}

static inline void
mapiter_set_top_pos(MapIterStack* ms, size_t stack_pos)
{
    assert(ms->total_top > 0 && ms->top_in_block > 0);
    ms->curr_block->stack_pos[ms->top_in_block - 1] = stack_pos;
}

static inline void
mapiter_pop_destroy(ErlNifEnv* env, MapIterStack* ms)
{
    assert(ms->total_top > 0 && ms->top_in_block > 0);
    ms->top_in_block--;
    ms->total_top--;
    enif_map_iterator_destroy(env, &ms->curr_block->iters[ms->top_in_block]);
    if(JIFFY_UNLIKELY(ms->top_in_block == 0 && ms->curr_block != &ms->first_block)) {
        MapIterBlock* old_blk = ms->curr_block;
        ms->curr_block = old_blk->prev;
        ms->top_in_block = MAPITER_BLOCK_SIZE;
        enif_free(old_blk);
    }
}

static inline void
mapiter_destroy_all(ErlNifEnv* env, MapIterStack* ms)
{
    if(JIFFY_LIKELY(ms->total_top == 0 && ms->curr_block == &ms->first_block)) {
        return;
    }
    if(JIFFY_UNLIKELY(ms->top_in_block == 0 && ms->curr_block != &ms->first_block)) {
        MapIterBlock* empty_blk = ms->curr_block;
        ms->curr_block = empty_blk->prev;
        ms->top_in_block = (ms->total_top > 0) ? MAPITER_BLOCK_SIZE : 0;
        enif_free(empty_blk);
    }
    while(ms->total_top > 0) {
        mapiter_pop_destroy(env, ms);
    }
    assert(ms->curr_block == &ms->first_block && ms->top_in_block == 0);
}

// Materialize ONLY the remaining unencoded (key, val) pairs of an active C
// ErlNifMapIterator into a forward-ordered [k_rem1, v_rem1, ...] Erlang list
// when cooperative NIF yielding triggers.
static int
mapiter_materialize_one(ErlNifEnv* env, ErlNifMapIterator* iter, ERL_NIF_TERM* out)
{
    ERL_NIF_TERM inline_buf[128];
    ERL_NIF_TERM* buf = inline_buf;
    size_t cap = 128;
    size_t len = 0;

    do {
        ERL_NIF_TERM k;
        ERL_NIF_TERM v;
        if(!enif_map_iterator_get_pair(env, iter, &k, &v)) {
            if(buf != inline_buf) {
                enif_free(buf);
            }
            return 0;
        }
        if(JIFFY_UNLIKELY(len + 2 > cap)) {
            size_t new_cap;
            ERL_NIF_TERM* new_buf;
            if(cap > SIZE_MAX / (2 * sizeof(ERL_NIF_TERM))) {
                if(buf != inline_buf) {
                    enif_free(buf);
                }
                return 0;
            }
            new_cap = cap * 2;
            if(buf == inline_buf) {
                new_buf = (ERL_NIF_TERM*) enif_alloc(new_cap * sizeof(ERL_NIF_TERM));
                if(new_buf) {
                    memcpy(new_buf, inline_buf, len * sizeof(ERL_NIF_TERM));
                }
            } else {
                new_buf = (ERL_NIF_TERM*) enif_realloc(buf, new_cap * sizeof(ERL_NIF_TERM));
            }
            if(!new_buf) {
                if(buf != inline_buf) {
                    enif_free(buf);
                }
                return 0;
            }
            buf = new_buf;
            cap = new_cap;
        }
        buf[len++] = k;
        buf[len++] = v;
    } while(enif_map_iterator_prev(env, iter));

    if(JIFFY_LIKELY(len <= (size_t)UINT_MAX)) {
        *out = enif_make_list_from_array(env, buf, (unsigned int)len);
    } else {
        ERL_NIF_TERM list = enif_make_list(env, 0);
        size_t idx = len;
        while(idx > 0) {
            idx--;
            list = enif_make_list_cell(env, buf[idx], list);
        }
        *out = list;
    }

    if(buf != inline_buf) {
        enif_free(buf);
    }
    return 1;
}

static JIFFY_NOINLINE int
mapiter_materialize_all(ErlNifEnv* env, Encoder* e, MapIterStack* ms, TermStack* stack)
{
    (void)e;
    while(ms->total_top > 0) {
        size_t idx;
        ErlNifMapIterator* iter;
        size_t pos;
        ERL_NIF_TERM rem_list;

        assert(ms->top_in_block > 0);
        idx = ms->top_in_block - 1;
        iter = &ms->curr_block->iters[idx];
        pos = ms->curr_block->stack_pos[idx];

        assert(pos + 1 < stack->top);
        assert(enif_is_identical(stack->elements[pos + 1], e->atoms->ref_map));

        if(!mapiter_materialize_one(env, iter, &rem_list)) {
            return 0;
        }
        stack->elements[pos] = rem_list;
        mapiter_pop_destroy(env, ms);
    }
    return 1;
}

static ERL_NIF_TERM enc_run(ErlNifEnv* env, Encoder* e, ERL_NIF_TERM res,
        ERL_NIF_TERM terms, ERL_NIF_TERM iolist);

ERL_NIF_TERM
encode_init(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    jiffy_st* st = (jiffy_st*) enif_priv_data(env);
    Encoder enc;
    Encoder* e = &enc;
    unsigned char buf[BIN_INC_SIZE];

    ERL_NIF_TERM opts;
    ERL_NIF_TERM val;
    ERL_NIF_TERM ret;

    if(argc != 2) {
        return enif_make_badarg(env);
    }

    enc_setup(e, st, buf, sizeof(buf));

    opts = argv[1];
    if(!enif_is_list(env, opts)) {
        return enif_make_badarg(env);
    }

    while(enif_get_list_cell(env, opts, &val, &opts)) {
        if(enif_is_identical(val, e->atoms->atom_uescape)) {
            e->uescape = 1;
        } else if(enif_is_identical(val, e->atoms->atom_pretty)) {
            e->pretty = 1;
        } else if(enif_is_identical(val, e->atoms->atom_escape_forward_slashes)) {
            e->escape_forward_slashes = 1;
        } else if(enif_is_identical(val, e->atoms->atom_use_nil)) {
            e->use_nil = 1;
        } else if(enif_is_identical(val, e->atoms->atom_force_utf8)) {
            // Ignore, handled in Erlang
        } else if(get_bytes_per_iter(env, val, &(e->bytes_per_red))) {
            continue;
        } else if(get_bytes_per_red(env, val, &(e->bytes_per_red))) {
            continue;
        } else {
            return enif_make_badarg(env);
        }
    }

    ret = enc_run(env, e, 0, enif_make_tuple1(env, argv[0]),
            enif_make_list(env, 0));

    if(e->have_buffer == BUF_BIN) {
        enif_release_binary(&e->buffer);
    }

    return ret;
}

ERL_NIF_TERM
encode_iter(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    jiffy_st* st = (jiffy_st*) enif_priv_data(env);
    void* res;

    if(!enif_get_resource(env, argv[0], st->res_enc, &res)) {
        return enif_make_badarg(env);
    }

    return enc_run(env, (Encoder*) res, argv[0], argv[1], argv[2]);
}

// While we're on the stack only res is 0
static ERL_NIF_TERM
enc_run(ErlNifEnv* env, Encoder* e, ERL_NIF_TERM res, ERL_NIF_TERM terms,
        ERL_NIF_TERM iolist)
{
    TermStack stack;
    MapIterStack map_stack;

    ERL_NIF_TERM ret = 0;

    ERL_NIF_TERM curr;
    ERL_NIF_TERM item;
    ERL_NIF_TERM mkey;
    ERL_NIF_TERM mval;
    const ERL_NIF_TERM* tuple;
    ERL_NIF_TERM tmp_argv[3];
    int arity;
    ErlNifSInt64 lval;
    double dval;
    ErlNifBinary bin;
    ErlNifTermType type;

    size_t start;
    size_t bytes_processed = 0;

    if(!enc_init(e, env)) {
        return enif_make_badarg(env);
    }

    if(!termstack_restore(env, terms, &stack)) {
        return enif_make_badarg(env);
    }

    mapiter_init(&map_stack);

    e->iolist = iolist;

    start = e->iosize + e->i;

    const ERL_NIF_TERM empty_list = (res == 0) ? iolist : enif_make_list(env, 0);
    const ERL_NIF_TERM active_iter_tok = e->atoms->ref_map;
    const size_t yt = yield_threshold(e->bytes_per_red);

    while(!termstack_is_empty(&stack)) {
        bytes_processed = (e->iosize + e->i) - start;

        if(bytes_processed >= yt) {

            assert(enif_is_list(env, e->iolist));

            // ErlNifMapIterator is tied to the current NIF call's ErlNifEnv*.
            // Materialize only remaining unencoded map pairs into [k, v, ...]
            // lists on TermStack and destroy all C iterators before yielding.
            if(JIFFY_UNLIKELY(map_stack.total_top > 0)) {
                if(!mapiter_materialize_all(env, e, &map_stack, &stack)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
            }
            assert(map_stack.total_top == 0 && map_stack.curr_block == &map_stack.first_block);

            if(res == 0) {
                e = enc_to_resource(env, e, &res);
            }

            tmp_argv[0] = res;
            tmp_argv[1] = termstack_save(env, &stack);
            tmp_argv[2] = e->iolist;

            termstack_destroy(&stack);
            bump_used_reds(env, bytes_processed, e->bytes_per_red);

            return enif_schedule_nif(
                    env,
                    "nif_encode_iter",
                    0,
                    encode_iter,
                    3,
                    tmp_argv
                );

        }

        curr = termstack_pop(&stack);

        if(!e->top_is_value) {
            // A marker. We got an object or array then
            if(enif_is_identical(curr, e->atoms->ref_object)) {
                curr = termstack_pop(&stack);

                if(!enif_get_list_cell(env, curr, &item, &curr)) {
                    if(!enc_end_object(e)) {
                        ret = enc_error(e, "internal_error");
                        goto done;
                    }
                    continue;
                }
                if(!enif_get_tuple(env, item, &arity, &tuple)) {
                    ret = enc_obj_error(e, "invalid_object_member", item);
                    goto done;
                }
                if(arity != 2) {
                    ret = enc_obj_error(e, "invalid_object_member_arity", item);
                    goto done;
                }
                if(!enc_comma(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                if(!enc_object_key(env, e, tuple[0])) {
                    ret = enc_obj_error(e, "invalid_object_member_key", tuple[0]);
                    goto done;
                }
                if(!enc_colon(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }

                enc_push(e, &stack, curr, e->atoms->ref_object, tuple[1]);
            } else if(enif_is_identical(curr, e->atoms->ref_array)) {
                curr = termstack_pop(&stack);

                if(!enif_get_list_cell(env, curr, &item, &curr)) {
                    if(!enc_end_array(e)) {
                        ret = enc_error(e, "internal_error");
                        goto done;
                    }
                    continue;
                }
                if(!enc_comma(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }

                enc_push(e, &stack, curr, e->atoms->ref_array, item);
            } else {
                // Map continuation: `curr` is either `active_iter_tok`
                // referencing the top C ErlNifMapIterator on map_stack,
                // `empty_list` (close '}'), or a [k1, v1, ...] list
                // materialized across a cooperative yield.
                int update_iter_pos = 0;
                curr = termstack_pop(&stack);

                if(JIFFY_LIKELY(curr == active_iter_tok)) {
                    ErlNifMapIterator* iter = mapiter_top(&map_stack);

                    if(!enif_map_iterator_get_pair(env, iter, &mkey, &mval)) {
                        ret = enc_error(e, "internal_error");
                        goto done;
                    }
                    if(enif_map_iterator_prev(env, iter)) {
                        update_iter_pos = 1;
                    } else {
                        mapiter_pop_destroy(env, &map_stack);
                        curr = empty_list;
                    }
                } else if(curr == empty_list) {
                    if(!enc_end_object(e)) {
                        ret = enc_error(e, "internal_error");
                        goto done;
                    }
                    continue;
                } else {
                    if(!enif_get_list_cell(env, curr, &mkey, &curr)
                            || !enif_get_list_cell(env, curr, &mval, &curr)) {
                        ret = enc_error(e, "internal_error");
                        goto done;
                    }
                }

                if(!enc_comma(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                if(!enc_object_key(env, e, mkey)) {
                    ret = enc_obj_error(e, "invalid_object_member_key", mkey);
                    goto done;
                }
                if(!enc_colon(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }

                if(update_iter_pos) {
                    mapiter_set_top_pos(&map_stack, stack.top);
                }
                enc_push(e, &stack, curr, e->atoms->ref_map, mval);
            }
            continue;
        }

        // After a value we have a marker unless the value is an object or array with items
        e->top_is_value = 0;

        type = enif_term_type(env, curr);

        if(type == ERL_NIF_TERM_TYPE_ATOM) {
            if(enif_is_identical(curr, e->atoms->atom_null)) {
                if(!enc_literal(e, "null", 4)) {
                    ret = enc_error(e, "null");
                    goto done;
                }
            } else if(e->use_nil && enif_is_identical(curr, e->atoms->atom_nil)) {
                if(!enc_literal(e, "null", 4)) {
                    ret = enc_error(e, "null");
                    goto done;
                }
            } else if(enif_is_identical(curr, e->atoms->atom_true)) {
                if(!enc_literal(e, "true", 4)) {
                    ret = enc_error(e, "true");
                    goto done;
                }
            } else if(enif_is_identical(curr, e->atoms->atom_false)) {
                if(!enc_literal(e, "false", 5)) {
                    ret = enc_error(e, "false");
                    goto done;
                }
            } else if(!enc_atom(e, curr)) {
                ret = enc_obj_error(e, "invalid_string", curr);
                goto done;
            }
        } else if(type == ERL_NIF_TERM_TYPE_BITSTRING
                && enif_inspect_binary(env, curr, &bin)) {
            if(!enc_quoted(e, bin.data, bin.size, 0)) {
                ret = enc_obj_error(e, "invalid_string", curr);
                goto done;
            }
        } else if(type == ERL_NIF_TERM_TYPE_INTEGER
                && enif_get_int64(env, curr, &lval)) {
            if(!enc_long(e, lval)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
        } else if(type == ERL_NIF_TERM_TYPE_FLOAT
                && enif_get_double(env, curr, &dval)) {
            if(!enc_double(e, dval)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
        } else if(type == ERL_NIF_TERM_TYPE_TUPLE
                && enif_get_tuple(env, curr, &arity, &tuple)) {
            if(JIFFY_UNLIKELY(arity != 1)) {
                // Handle unknown or pre-encoded JSON in finish_encode/2
                if(!enc_unknown(e, curr)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                continue;
            }
            if(!enif_is_list(env, tuple[0])) {
                ret = enc_obj_error(e, "invalid_object", curr);
                goto done;
            }
            if(!enc_start_object(e)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
            if(!enif_get_list_cell(env, tuple[0], &item, &curr)) {
                if(!enc_end_object(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                continue;
            }
            if(!enif_get_tuple(env, item, &arity, &tuple)) {
                ret = enc_obj_error(e, "invalid_object_member", item);
                goto done;
            }
            if(arity != 2) {
                ret = enc_obj_error(e, "invalid_object_member_arity", item);
                goto done;
            }
            if(!enc_object_key(env, e, tuple[0])) {
                ret = enc_obj_error(e, "invalid_object_member_key", tuple[0]);
                goto done;
            }
            if(!enc_colon(e)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }

            enc_push(e, &stack, curr, e->atoms->ref_object, tuple[1]);
        } else if(type == ERL_NIF_TERM_TYPE_MAP) {
            size_t map_size;
            ERL_NIF_TERM next_rest;
            int update_iter_pos = 0;

            if(!enif_get_map_size(env, curr, &map_size)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
            if(map_size == 0) {
                if(!enc_start_object(e) || !enc_end_object(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                continue;
            }
            if(map_size == 1) {
                ErlNifMapIterator one_iter;
                int ok;
                if(!enif_map_iterator_create(env, curr, &one_iter, ERL_NIF_MAP_ITERATOR_TAIL)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                ok = enif_map_iterator_get_pair(env, &one_iter, &mkey, &mval);
                enif_map_iterator_destroy(env, &one_iter);
                if(!ok) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                next_rest = empty_list;
            } else {
                ErlNifMapIterator* iter = mapiter_alloc_slot(&map_stack);
                if(!iter || !enif_map_iterator_create(env, curr, iter, ERL_NIF_MAP_ITERATOR_TAIL)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                mapiter_commit_slot(&map_stack);

                if(!enif_map_iterator_get_pair(env, iter, &mkey, &mval)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                if(JIFFY_LIKELY(enif_map_iterator_prev(env, iter))) {
                    update_iter_pos = 1;
                    next_rest = active_iter_tok;
                } else {
                    mapiter_pop_destroy(env, &map_stack);
                    next_rest = empty_list;
                }
            }

            if(!enc_start_object(e)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
            if(!enc_object_key(env, e, mkey)) {
                ret = enc_obj_error(e, "invalid_object_member_key", mkey);
                goto done;
            }
            if(!enc_colon(e)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }

            if(update_iter_pos) {
                mapiter_set_top_pos(&map_stack, stack.top);
            }
            enc_push(e, &stack, next_rest, e->atoms->ref_map, mval);
        } else if(JIFFY_LIKELY(type == ERL_NIF_TERM_TYPE_LIST)) {
            if(!enc_start_array(e)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }

            if(!enif_get_list_cell(env, curr, &item, &curr)) {
                if(!enc_end_array(e)) {
                    ret = enc_error(e, "internal_error");
                    goto done;
                }
                continue;
            }

            enc_push(e, &stack, curr, e->atoms->ref_array, item);
        } else {
            if(!enc_unknown(e, curr)) {
                ret = enc_error(e, "internal_error");
                goto done;
            }
        }
    }

    if(!enc_flush(e)) {
        ret = enc_error(e, "internal_error");
        goto done;
    }

    assert(enif_is_list(env, e->iolist));

    if(e->partial_output) {
        ret = enif_make_tuple2(env, e->atoms->atom_partial, e->iolist);
    } else {
        ret = e->iolist;
    }

done:
    // Count the last term too
    bump_used_reds(env, (e->iosize + e->i) - start, e->bytes_per_red);
    mapiter_destroy_all(env, &map_stack);
    termstack_destroy(&stack);

    return ret;
}
