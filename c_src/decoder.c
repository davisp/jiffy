// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#include <assert.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "erl_nif.h"
#include "ffc.h"
#include "jiffy.h"
#include "jiffy_simd.h"
#include "jiffy_utf8.h"

#define STACK_SIZE_INC 64
#define FRAME_STACK_INC 64
#define ARENA_TERMS_SMALL 128
#define ARENA_KEYS_SMALL 64
#define ARENA_TUPLE_CHUNK (1u << 20)
#define FLATTEN_STACK_CAP 64
#define SHORT_RUN_SIZE 8

// The decoding position is managed via a stack (st_data) which keeps track of
// the container type and nesting (so it's either st_object or st_array), and
// the state variable which can be: st_value, st_key, st_colon, st_comma or
// st_done.
enum {
    st_value=0,
    st_object,
    st_array,
    st_key,
    st_colon,
    st_comma,
    st_done,
    st_invalid
};

typedef struct {
    uint32_t val_start;
    uint32_t key_start;
    uint32_t saved_val_total;
    uint32_t saved_key_total;
} DecFrame;

typedef struct {
    ERL_NIF_TERM* terms;
    size_t        terms_cap;
    size_t        terms_top;

    ERL_NIF_TERM* keys;
    size_t        keys_cap;
    size_t        keys_top;

    ERL_NIF_TERM  terms_small[ARENA_TERMS_SMALL];
    ERL_NIF_TERM  keys_small[ARENA_KEYS_SMALL];
} TermArena;

typedef struct {
    ErlNifEnv*      env;
    jiffy_st*       atoms;

    ERL_NIF_TERM    arg;
    ErlNifBinary    bin;

    size_t          bytes_per_red;
    int             is_partial;
    int             return_maps;
    int             return_trailer;
    int             dedupe_keys;
    int             copy_strings;
    ERL_NIF_TERM    null_term;

    ErlNifUInt64    ht_salt;
    int             has_ht_salt;

    unsigned char*  p;
    size_t          i;
    size_t          len;

    int             state;
    char*           st_data;
    size_t          st_size;
    size_t          st_top;

    DecFrame*       frames;
    size_t          frames_cap;
    size_t          frames_top;

    size_t          max_depth;
    size_t          raw_depth;  // raw container depth
    size_t          raw_start;  // raw container offset in input
    int             raw_empty;  // raw container is empty

    char            st_small[STACK_SIZE_INC];
    DecFrame        frames_small[FRAME_STACK_INC];
} Decoder;

static void
dec_setup(Decoder* d, jiffy_st* st)
{
    // Zero everything and only set non-0 fields
    memset(d, 0, sizeof(*d));

    d->atoms = st;
    d->bytes_per_red = DEFAULT_BYTES_PER_REDUCTION;
    d->null_term = d->atoms->atom_null;
    d->len = (size_t)-1;
    d->state = st_value;
    d->max_depth = SIZE_MAX;

    d->st_data = d->st_small;
    d->st_size = STACK_SIZE_INC;

    d->frames = d->frames_small;
    d->frames_cap = FRAME_STACK_INC;
}

// The decoder is on the C stack until it has to yield
static Decoder*
dec_to_resource(ErlNifEnv* env, Decoder* d, ERL_NIF_TERM* res)
{
    // enif_alloc_resource crashes on alloc failure
    Decoder* r = enif_alloc_resource(d->atoms->res_dec, sizeof(Decoder));
    assert(r != NULL);

    memcpy(r, d, sizeof(Decoder));
    if(d->st_data == d->st_small) {
        r->st_data = r->st_small;
    }
    // The stack belongs to the resource now
    d->st_data = d->st_small;

    if(d->frames == d->frames_small) {
        r->frames = r->frames_small;
    }
    // The frame stack belongs to the resource now
    d->frames = d->frames_small;

    *res = enif_make_resource(env, r);
    enif_release_resource(r);
    return r;
}

static void
dec_init(Decoder* d, ErlNifEnv* env, ERL_NIF_TERM arg, ErlNifBinary* bin)
{
    d->env = env;
    d->arg = arg;

    d->p = bin->data;
    d->len = bin->size;
}

void
dec_destroy(ErlNifEnv* env, void* obj)
{
    Decoder* d = (Decoder*) obj;
    (void)env;

    if(d->st_data != d->st_small) {
        enif_free(d->st_data);
    }
    if(d->frames != d->frames_small) {
        enif_free(d->frames);
    }
}

static ERL_NIF_TERM
dec_error(Decoder* d, const char* atom)
{
    ERL_NIF_TERM pos = enif_make_uint64(d->env, d->i + 1);
    ERL_NIF_TERM msg = make_atom(d->env, atom);
    ERL_NIF_TERM ret = enif_make_tuple2(d->env, pos, msg);
    return enif_make_tuple2(d->env, d->atoms->atom_error, ret);
}

static inline char
dec_curr(Decoder* d)
{
    assert(d->st_top > 0);
    return d->st_data[d->st_top - 1];
}

static inline size_t
dec_top(Decoder* d)
{
    return d->st_top;
}

static int
dec_grow(Decoder* d)
{
    size_t new_sz = d->st_size * 2;
    char* new_data;

    if(d->st_data == d->st_small) {
        new_data = (char*) enif_alloc(new_sz);
        if(new_data != NULL) {
            memcpy(new_data, d->st_small, d->st_size);
        }
    } else {
        new_data = (char*) enif_realloc(d->st_data, new_sz);
    }

    if(new_data == NULL) {
        return 0;
    }

    d->st_data = new_data;
    d->st_size = new_sz;
    return 1;
}

// Returns 0 if the stack could not be grown
static inline int
dec_push(Decoder* d, char val)
{
    if(JIFFY_UNLIKELY(d->st_top == d->st_size) && !dec_grow(d)) {
        return 0;
    }

    assert(d->st_top < d->st_size);
    d->st_data[d->st_top++] = val;
    return 1;
}

static inline char
dec_pop(Decoder* d)
{
    if(d->st_top > 0) {
        return d->st_data[--d->st_top];
    }

    return st_invalid;
}

static int
dec_frame_grow(Decoder* d)
{
    size_t new_cap = d->frames_cap * 2;
    DecFrame* new_frames;

    if(d->frames == d->frames_small) {
        new_frames = (DecFrame*) enif_alloc(new_cap * sizeof(DecFrame));
        if(new_frames != NULL) {
            memcpy(new_frames, d->frames_small,
                d->frames_cap * sizeof(DecFrame));
        }
    } else {
        new_frames = (DecFrame*) enif_realloc(
            d->frames, new_cap * sizeof(DecFrame));
    }

    if(new_frames == NULL) {
        return 0;
    }

    d->frames = new_frames;
    d->frames_cap = new_cap;
    return 1;
}

static inline int
dec_frame_push(Decoder* d, size_t val_start, size_t key_start)
{
    if(JIFFY_UNLIKELY(d->frames_top == d->frames_cap) && !dec_frame_grow(d)) {
        return 0;
    }

    assert(d->frames_top < d->frames_cap);
    d->frames[d->frames_top].val_start = (uint32_t)val_start;
    d->frames[d->frames_top].key_start = (uint32_t)key_start;
    d->frames[d->frames_top].saved_val_total = 0;
    d->frames[d->frames_top].saved_key_total = 0;
    d->frames_top++;
    return 1;
}

static inline DecFrame
dec_frame_pop(ErlNifEnv* env, Decoder* d,
        ERL_NIF_TERM* saved_frames,
        size_t* pre_depth,
        size_t* min_dirty,
        ERL_NIF_TERM* out_acc)
{
    assert(d->frames_top > 0);
    DecFrame f = d->frames[--d->frames_top];
    if(d->frames_top < *min_dirty) {
        *min_dirty = d->frames_top;
    }
    if(d->frames_top < *pre_depth) {
        *pre_depth = d->frames_top;
    }
    if(JIFFY_UNLIKELY((f.saved_val_total | f.saved_key_total) != 0)) {
        int ok = enif_get_list_cell(
            env, *saved_frames, out_acc, saved_frames);
        assert(ok);
        (void)ok;
    } else {
        *out_acc = 0;
    }
    return f;
}

static inline void
arena_init(TermArena* a)
{
    a->terms = a->terms_small;
    a->terms_cap = ARENA_TERMS_SMALL;
    a->terms_top = 0;

    a->keys = a->keys_small;
    a->keys_cap = ARENA_KEYS_SMALL;
    a->keys_top = 0;
}

static inline void
arena_destroy(TermArena* a)
{
    if(a->terms != a->terms_small) {
        enif_free(a->terms);
        a->terms = a->terms_small;
    }
    if(a->keys != a->keys_small) {
        enif_free(a->keys);
        a->keys = a->keys_small;
    }
}

static int
arena_grow_buf(ERL_NIF_TERM** buf_p, const ERL_NIF_TERM* small_buf,
        size_t* cap_p)
{
    size_t old_cap = *cap_p;
    if(JIFFY_UNLIKELY(old_cap >= (size_t)UINT32_MAX)) {
        return 0;
    }
    size_t new_cap = old_cap * 2;
    if(JIFFY_UNLIKELY(new_cap > (size_t)UINT32_MAX)) {
        new_cap = (size_t)UINT32_MAX;
    }
    ERL_NIF_TERM* next_buf;

    if(*buf_p == small_buf) {
        next_buf = (ERL_NIF_TERM*) enif_alloc(new_cap * sizeof(ERL_NIF_TERM));
        if(next_buf != NULL) {
            memcpy(next_buf, small_buf, old_cap * sizeof(ERL_NIF_TERM));
        }
    } else {
        next_buf = (ERL_NIF_TERM*) enif_realloc(
            *buf_p, new_cap * sizeof(ERL_NIF_TERM));
    }

    if(next_buf == NULL) {
        return 0;
    }

    *buf_p = next_buf;
    *cap_p = new_cap;
    return 1;
}

static inline int
arena_push_val(TermArena* a, ERL_NIF_TERM val)
{
    if(JIFFY_UNLIKELY(a->terms_top == a->terms_cap) &&
            !arena_grow_buf(&a->terms, a->terms_small, &a->terms_cap)) {
        return 0;
    }
    a->terms[a->terms_top++] = val;
    return 1;
}

static inline int
arena_push_key(TermArena* a, ERL_NIF_TERM key)
{
    if(JIFFY_UNLIKELY(a->keys_top == a->keys_cap) &&
            !arena_grow_buf(&a->keys, a->keys_small, &a->keys_cap)) {
        return 0;
    }
    a->keys[a->keys_top++] = key;
    return 1;
}

static inline ERL_NIF_TERM
prepend_tuple_chunks(ErlNifEnv* env, const ERL_NIF_TERM* arr, size_t count,
        ERL_NIF_TERM list)
{
    size_t offset = 0;
    while(offset < count) {
        size_t chunk_len = count - offset;
        if(JIFFY_UNLIKELY(chunk_len > ARENA_TUPLE_CHUNK)) {
            chunk_len = ARENA_TUPLE_CHUNK;
        }
        ERL_NIF_TERM tup = enif_make_tuple_from_array(
            env, arr + offset, (unsigned int)chunk_len);
        list = enif_make_list_cell(env, tup, list);
        offset += chunk_len;
    }
    return list;
}

// Build or update the saved_frames accumulator for a non-empty frame f, keyed
// directly on (saved_val_total, saved_key_total):
//   (0, 1)         -> bare key term    (0 extra heap words)
//   (1, 0)         -> bare value term  (0 extra heap words)
//   (>=2, 0)       -> vlist            (list of value chunk tuples)
//   all other      -> {vlist, klist}   (2-tuple of chunk lists)
static inline ERL_NIF_TERM
dec_build_saved_acc(ErlNifEnv* env, DecFrame* f,
        const TermArena* arena, size_t v_end, size_t k_end,
        ERL_NIF_TERM prev_acc, ERL_NIF_TERM empty_list)
{
    size_t v_start = (size_t)f->val_start;
    size_t k_start = (size_t)f->key_start;
    size_t v_cnt = v_end - v_start;
    size_t k_cnt = k_end - k_start;

    f->val_start = 0;
    f->key_start = 0;

    if(v_cnt == 0 && k_cnt == 0) {
        return prev_acc;
    }

    size_t old_sv = (size_t)f->saved_val_total;
    size_t old_sk = (size_t)f->saved_key_total;
    size_t new_sv = old_sv + v_cnt;
    size_t new_sk = old_sk + k_cnt;

    f->saved_val_total = (uint32_t)new_sv;
    f->saved_key_total = (uint32_t)new_sk;

    if(new_sv == 0 && new_sk == 1) {
        assert(k_cnt == 1);
        return arena->keys[k_start];
    }
    if(new_sv == 1 && new_sk == 0) {
        assert(v_cnt == 1);
        return arena->terms[v_start];
    }

    ERL_NIF_TERM vlist;
    ERL_NIF_TERM klist;
    if(old_sv == 0 && old_sk == 0) {
        vlist = empty_list;
        klist = empty_list;
    } else if(old_sv == 0 && old_sk == 1) {
        vlist = empty_list;
        klist = enif_make_list1(env, enif_make_tuple1(env, prev_acc));
    } else if(old_sv == 1 && old_sk == 0) {
        vlist = enif_make_list1(env, enif_make_tuple1(env, prev_acc));
        klist = empty_list;
    } else if(old_sk == 0) {
        vlist = prev_acc;
        klist = empty_list;
    } else {
        const ERL_NIF_TERM* pair;
        int arity = 0;
        int ok = enif_get_tuple(env, prev_acc, &arity, &pair);
        assert(ok && arity == 2);
        (void)ok;
        vlist = pair[0];
        klist = pair[1];
    }

    if(v_cnt > 0) {
        vlist = prepend_tuple_chunks(
            env, &arena->terms[v_start], v_cnt, vlist);
    }
    if(k_cnt > 0) {
        klist = prepend_tuple_chunks(
            env, &arena->keys[k_start], k_cnt, klist);
    }

    return (new_sk == 0) ? vlist : enif_make_tuple2(env, vlist, klist);
}

// On yield, move ONLY the newly parsed terms/keys from this timeslice onto
// sparse saved_frames. Empty open frames (saved_val_total == 0 &&
// saved_key_total == 0, e.g. deeply nested [[[...]]]) own zero ERL_NIF_TERMs
// and are omitted from saved_frames entirely, making yields across empty open
// frames O(1) with 0 BEAM heap allocations.
static void
dec_save_frames_on_yield(ErlNifEnv* env, Decoder* d, const TermArena* arena,
        ERL_NIF_TERM saved_frames, size_t pre_depth, size_t min_dirty,
        ERL_NIF_TERM empty_list, ERL_NIF_TERM* out_saved_frames)
{
    assert(min_dirty <= pre_depth);
    assert(pre_depth - min_dirty <= 1);
    assert(pre_depth <= d->frames_top);

    if(arena->terms_top == 0 && arena->keys_top == 0) {
#ifndef NDEBUG
        for(size_t k = min_dirty; k < d->frames_top; k++) {
            assert(d->frames[k].val_start == 0 &&
                   d->frames[k].key_start == 0);
        }
#endif
        *out_saved_frames = saved_frames;
        return;
    }

    assert(min_dirty < d->frames_top);
    assert(d->frames[min_dirty].val_start == 0 &&
           d->frames[min_dirty].key_start == 0);

    ERL_NIF_TERM cur = saved_frames;
    size_t idx = min_dirty;

    if(idx < pre_depth) {
        DecFrame* f = &d->frames[idx];
        ERL_NIF_TERM prev_acc = empty_list;
        if((f->saved_val_total | f->saved_key_total) != 0) {
            int ok = enif_get_list_cell(env, cur, &prev_acc, &cur);
            assert(ok);
            (void)ok;
        }

        size_t v_end = (idx + 1 < d->frames_top)
            ? (size_t)d->frames[idx + 1].val_start
            : arena->terms_top;
        size_t k_end = (idx + 1 < d->frames_top)
            ? (size_t)d->frames[idx + 1].key_start
            : arena->keys_top;

        ERL_NIF_TERM acc = dec_build_saved_acc(
            env, f, arena, v_end, k_end, prev_acc, empty_list);
        if((f->saved_val_total | f->saved_key_total) != 0) {
            cur = enif_make_list_cell(env, acc, cur);
        }
        idx++;
    }

    for(; idx < d->frames_top; idx++) {
        DecFrame* f = &d->frames[idx];
        size_t v_end = (idx + 1 < d->frames_top)
            ? (size_t)d->frames[idx + 1].val_start
            : arena->terms_top;
        size_t k_end = (idx + 1 < d->frames_top)
            ? (size_t)d->frames[idx + 1].key_start
            : arena->keys_top;

        if(v_end == (size_t)f->val_start &&
                k_end == (size_t)f->key_start) {
            f->val_start = 0;
            f->key_start = 0;
            continue;
        }

        ERL_NIF_TERM acc = dec_build_saved_acc(
            env, f, arena, v_end, k_end, empty_list, empty_list);
        assert((f->saved_val_total | f->saved_key_total) != 0);
        cur = enif_make_list_cell(env, acc, cur);
    }

    *out_saved_frames = cur;
}

static ERL_NIF_TERM*
dec_flatten_saved(ErlNifEnv* env, ERL_NIF_TERM saved_term,
        size_t saved_total, int is_bare_single,
        const ERL_NIF_TERM* tail, size_t tail_cnt,
        ERL_NIF_TERM* stack_buf, size_t stack_cap)
{
    size_t total = saved_total + tail_cnt;
    ERL_NIF_TERM* flat = (total <= stack_cap)
        ? stack_buf
        : (ERL_NIF_TERM*) enif_alloc(total * sizeof(ERL_NIF_TERM));
    if(JIFFY_UNLIKELY(flat == NULL)) {
        return NULL;
    }

    if(tail_cnt > 0) {
        memcpy(flat + saved_total, tail, tail_cnt * sizeof(ERL_NIF_TERM));
    }

    if(saved_total == 0) {
        return flat;
    }

    if(is_bare_single) {
        assert(saved_total == 1);
        flat[0] = saved_term;
        return flat;
    }

    size_t pos = saved_total;
    ERL_NIF_TERM cur = saved_term;
    ERL_NIF_TERM head;
    while(enif_get_list_cell(env, cur, &head, &cur)) {
        const ERL_NIF_TERM* elems;
        int arity = 0;
        int ok = enif_get_tuple(env, head, &arity, &elems);
        assert(ok && arity >= 0 && (size_t)arity <= pos);
        (void)ok;
        pos -= (size_t)arity;
        if(arity > 0) {
            memcpy(flat + pos, elems, (size_t)arity * sizeof(ERL_NIF_TERM));
        }
    }
    assert(pos == 0);
    return flat;
}

static inline int
dec_is_raw(Decoder* d)
{
    return JIFFY_UNLIKELY(d->raw_depth != 0);
}

static inline void
dec_raw_in(Decoder* d)
{
    if(JIFFY_UNLIKELY(dec_top(d) >= d->max_depth)) {
        if(!dec_is_raw(d)) {
            d->raw_depth = dec_top(d) + 1;
            d->raw_start = d->i;
        }
        d->raw_empty = 1;
    }
}

static void
dec_raw_out(Decoder* d, ERL_NIF_TERM* value)
{
    ERL_NIF_TERM bin;
    size_t len;

    assert(dec_is_raw(d) && dec_top(d) + 1 >= d->raw_depth);

    if(dec_top(d) + 1 != d->raw_depth) {
        return;
    }

    len = d->i + 1 - d->raw_start;
    if(d->copy_strings) {
        memcpy(
                enif_make_new_binary(d->env, len, &bin),
                &(d->p[d->raw_start]),
                len
            );
    } else {
        bin = enif_make_sub_binary(d->env, d->arg, d->raw_start, len);
    }

    *value = enif_make_tuple2(d->env, d->atoms->atom_json, bin);
    d->raw_depth = 0;
}

// Copy until the first backslash or len
static inline size_t
copy_to_escape(char* dst, const unsigned char* src, size_t len)
{
    const unsigned char* esc;
    size_t n = len < SHORT_RUN_SIZE ? len : SHORT_RUN_SIZE;
    size_t i = 0;

    // Escape often come a few bytes apart, so start byte by byte
    while(i < n && src[i] != '\\') {
        dst[i] = src[i];
        i++;
    }
    if(i < SHORT_RUN_SIZE || i == len || src[i] == '\\') {
        return i;
    }
    // Press the fast-forward button: memchr and memcpy
    esc = memchr(src + i, '\\', len - i);
    n = esc == NULL ? len : (size_t) (esc - src);
    memcpy(dst + i, src + i, n - i);
    return n;
}

static int
dec_string(Decoder* d, ERL_NIF_TERM* value)
{
    int has_escape = 0;
    size_t num_escapes = 0;
    size_t st;
    size_t ulen;
    size_t ui;
    int hi;
    int lo;
    char* chrbuf;
    size_t chrpos;

    if(d->p[d->i] != '\"') {
        return 0;
    }
    d->i++;

    st = d->i;

    while(d->i < d->len) {
        if(d->p[d->i] < 0x20) {
            return 0;
        } else if(d->p[d->i] == '\"') {
            d->i++;
            goto parse;
        } else if(d->p[d->i] == '\\') {
            if(d->i+1 >= d->len) {
                return 0;
            }
            has_escape = 1;
            num_escapes += 1;
            d->i++;
            switch(d->p[d->i]) {
                case '\"':
                case '\\':
                case '/':
                case 'b':
                case 'f':
                case 'n':
                case 'r':
                case 't':
                    d->i++;
                    break;
                case 'u':
                    hi = 0;
                    lo = 0;
                    d->i++;
                    if(d->i + 4 >= d->len) {
                        return 0;
                    }
                    hi = int_from_hex(&(d->p[d->i]));
                    if(hi < 0) {
                        return 0;
                    }
                    d->i += 4;
                    if(hi >= 0xD800 && hi < 0xDC00) {
                        if(d->i + 6 >= d->len) {
                            return 0;
                        }
                        if(d->p[d->i++] != '\\') {
                            return 0;
                        } else if(d->p[d->i++] != 'u') {
                            return 0;
                        }
                        lo = int_from_hex(&(d->p[d->i]));
                        if(lo < 0) {
                            return 0;
                        }
                        hi = unicode_from_pair(hi, lo);
                        if(hi < 0) {
                            return 0;
                        }
                    }
                    hi = utf8_len(hi);
                    if(hi < 0) {
                        return 0;
                    }
                    if(lo == 0) {
                        num_escapes += 5 - hi;
                    } else {
                        num_escapes += 11 - hi;
                    }
                    break;
                default:
                    return 0;
            }
        } else if(d->p[d->i] < 0x80) {
            // Scan ahead plain ASCII as an optimization. The first
            // byte has already been checked, so start at i+1.
            d->i = jiffy_scan_ascii_string_body(d->p, d->len, d->i + 1);
        } else {
            ulen = utf8_validate(&(d->p[d->i]), d->len - d->i);
            if(ulen == 0) {
                return 0;
            }
            d->i += ulen;
        }
    }

    // The goto above ensures that we only
    // hit this when a string is not terminated
    // correctly.
    return 0;

parse:
    if(dec_is_raw(d)) {
        // In raw mode validate only
        return 1;
    }

    if(!has_escape && !d->copy_strings) {
        *value = enif_make_sub_binary(d->env, d->arg, st, (d->i - st - 1));
        return 1;
    } else if(!has_escape) {
        ulen = d->i - 1 - st;
        chrbuf = (char*) enif_make_new_binary(d->env, ulen, value);
        memcpy(chrbuf, &(d->p[st]), ulen);
        return 1;
    }

    hi = 0;
    lo = 0;

    ulen = (d->i - 1) - st - num_escapes;
    chrbuf = (char*) enif_make_new_binary(d->env, ulen, value);
    chrpos = 0;
    ui = st;
    while(ui < d->i - 1) {
        if(d->p[ui] != '\\') {
            ulen = copy_to_escape(chrbuf + chrpos, d->p + ui, d->i - 1 - ui);
            chrpos += ulen;
            ui += ulen;
            continue;
        }
        ui++;
        switch(d->p[ui]) {
            case '\"':
            case '\\':
            case '/':
                chrbuf[chrpos++] = d->p[ui];
                ui++;
                break;
            case 'b':
                chrbuf[chrpos++] = '\b';
                ui++;
                break;
            case 'f':
                chrbuf[chrpos++] = '\f';
                ui++;
                break;
            case 'n':
                chrbuf[chrpos++] = '\n';
                ui++;
                break;
            case 'r':
                chrbuf[chrpos++] = '\r';
                ui++;
                break;
            case 't':
                chrbuf[chrpos++] = '\t';
                ui++;
                break;
            case 'u':
                ui++;
                hi = int_from_hex(&(d->p[ui]));
                if(hi < 0) {
                    return 0;
                }
                if(hi >= 0xD800 && hi < 0xDC00) {
                    lo = int_from_hex(&(d->p[ui+6]));
                    if(lo < 0) {
                        return 0;
                    }
                    hi = unicode_from_pair(hi, lo);
                    ui += 10;
                } else {
                    ui += 4;
                }
                hi = unicode_to_utf8(hi, (unsigned char*) chrbuf+chrpos);
                if(hi < 0) {
                    return 0;
                }
                chrpos += hi;
                break;
            default:
                return 0;
        }
    }

    return 1;
}

// In raw mode the number is only validated and value is not set
static int
dec_number(Decoder* d, ERL_NIF_TERM* value)
{
    // ffc validates, parses, and picks int-vs-double in a single call
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t start = d->i;
    const char* nstart = (const char*)&p[start];
    const char* nend_max = (const char*)&p[d->len];

    ffc_json_number jn;
    ffc_result r = ffc_parse_json_number(nstart, nend_max, &jn);

    // After parsing r.ptr point to where parsing stops:
    //   OK - first byte past the number
    //   OUT_OF_RANGE - first byte past the number (same span, just doesn't fit)
    //   INVALID - the offending byte
    d->i = start + (size_t)(r.ptr - nstart);

    if(r.outcome == FFC_OUTCOME_INVALID_INPUT) {
        return 0;
    }

    if(dec_is_raw(d)) {
        return 1;
    }

    if(r.outcome == FFC_OUTCOME_OK) {
        if(jn.kind == FFC_JSON_NUM_KIND_INT64) {
            *value = enif_make_int64(d->env, jn.value.i64);
        } else {
            *value = enif_make_double(d->env, jn.value.f64);
        }
        return 1;
    }

    ERL_NIF_TERM num_type = (jn.kind == FFC_JSON_NUM_KIND_INT64)
        ? d->atoms->atom_bignum
        : d->atoms->atom_bigdbl;

    d->is_partial = 1;
    const size_t num_len = (size_t)(r.ptr - nstart);
    *value = enif_make_sub_binary(d->env, d->arg, start, num_len);
    *value = enif_make_tuple2(d->env, num_type, *value);
    return 1;
}

static ERL_NIF_TERM
make_empty_object(ErlNifEnv* env, int ret_map)
{
    if(ret_map) {
        return enif_make_new_map(env);
    }

    return enif_make_tuple1(env, enif_make_list(env, 0));
}

// Scan ahead and look for whitespace. This is used when we saw at least one
// whitespace character and then expect to find more.
static inline size_t
skip_whitespace(const unsigned char* JIFFY_RESTRICT p, size_t len, size_t i)
{
    while(i < len && (
            p[i] == ' ' ||
            p[i] == '\n' ||
            p[i] == '\r' ||
            p[i] == '\t')) {
        i++;
    }
    return i;
}

static ERL_NIF_TERM dec_run(ErlNifEnv* env, Decoder* d, ERL_NIF_TERM res,
        ERL_NIF_TERM arg, ERL_NIF_TERM val, ERL_NIF_TERM saved_frames);

ERL_NIF_TERM
decode_init(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    Decoder dec;
    Decoder* d = &dec;
    jiffy_st* st = (jiffy_st*) enif_priv_data(env);
    ERL_NIF_TERM opts;
    ERL_NIF_TERM val;
    ERL_NIF_TERM ret;

    if(argc != 2) {
        return enif_make_badarg(env);
    }

    dec_setup(d, st);

    opts = argv[1];
    if(!enif_is_list(env, opts)) {
        return enif_make_badarg(env);
    }

    while(enif_get_list_cell(env, opts, &val, &opts)) {
        if(get_bytes_per_iter(env, val, &(d->bytes_per_red))) {
            continue;
        } else if(get_bytes_per_red(env, val, &(d->bytes_per_red))) {
            continue;
        } else if(enif_is_identical(val, d->atoms->atom_return_maps)) {
            d->return_maps = 1;
        } else if(enif_is_identical(val, d->atoms->atom_return_trailer)) {
            d->return_trailer = 1;
        } else if(enif_is_identical(val, d->atoms->atom_dedupe_keys)) {
            d->dedupe_keys = 1;
        } else if(enif_is_identical(val, d->atoms->atom_copy_strings)) {
            d->copy_strings = 1;
        } else if(enif_is_identical(val, d->atoms->atom_use_nil)) {
            d->null_term = d->atoms->atom_nil;
        } else if(get_null_term(env, val, &(d->null_term))) {
            continue;
        } else if(get_max_depth(env, val, &(d->max_depth))) {
            continue;
        } else {
            return enif_make_badarg(env);
        }
    }

    ret = dec_run(env, d, 0, argv[0], st->atom_error, enif_make_list(env, 0));

    if(d->st_data != d->st_small) {
        enif_free(d->st_data);
    }
    if(d->frames != d->frames_small) {
        enif_free(d->frames);
    }

    return ret;
}

ERL_NIF_TERM
decode_iter(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    jiffy_st* st = (jiffy_st*) enif_priv_data(env);
    void* res;

    if(argc != 4 || !enif_get_resource(env, argv[1], st->res_dec, &res)) {
        return enif_make_badarg(env);
    }

    return dec_run(env, (Decoder*) res, argv[1], argv[0], argv[2], argv[3]);
}

// When decode is on the stack (before first yield) res is 0
static ERL_NIF_TERM
dec_run(ErlNifEnv* env, Decoder* d, ERL_NIF_TERM res, ERL_NIF_TERM arg,
        ERL_NIF_TERM val, ERL_NIF_TERM saved_frames)
{
    ErlNifBinary bin;
    TermArena arena;

    ERL_NIF_TERM trailer;
    ERL_NIF_TERM ret;
    ERL_NIF_TERM tmp_argv[4];

    size_t start;
    size_t bytes_processed = 0;

    int state;

    if(!enif_inspect_binary(env, arg, &bin)) {
        return enif_make_badarg(env);
    }

    dec_init(d, env, arg, &bin);
    arena_init(&arena);

    const ERL_NIF_TERM empty_list = enif_make_list(env, 0);
    start = d->i;
    state = d->state;
    size_t pre_depth = d->frames_top;
    size_t min_dirty = pre_depth;

    const size_t yt = yield_threshold(d->bytes_per_red);
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;

    while(d->i < bin.size) {
        bytes_processed = d->i - start;

        if(JIFFY_UNLIKELY(bytes_processed >= yt)) {
            ERL_NIF_TERM next_saved_frames;

            dec_save_frames_on_yield(
                env, d, &arena, saved_frames, pre_depth, min_dirty,
                empty_list, &next_saved_frames);

            d->state = state;

            if(res == 0) {
                d = dec_to_resource(env, d, &res);
            }

            tmp_argv[0] = arg;
            tmp_argv[1] = res;
            tmp_argv[2] = val;
            tmp_argv[3] = next_saved_frames;

            arena_destroy(&arena);

            bump_used_reds(env, bytes_processed, d->bytes_per_red);

            return enif_schedule_nif(
                    env,
                    "nif_decode_iter",
                    0,
                    decode_iter,
                    4,
                    tmp_argv
                );
        }

        switch(state) {
            case st_value:
                switch(d->p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = skip_whitespace(p, len, d->i + 1);
                        continue;
                    case 'n':
                        if(d->i + 3 >= d->len) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        if(memcmp(&(d->p[d->i]), "null", 4) != 0) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->null_term;
                        d->i += 4;
                        break;
                    case 't':
                        if(d->i + 3 >= d->len) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        if(memcmp(&(d->p[d->i]), "true", 4) != 0) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->atoms->atom_true;
                        d->i += 4;
                        break;
                    case 'f':
                        if(d->i + 4 >= bin.size) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        if(memcmp(&(d->p[d->i]), "false", 5) != 0) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->atoms->atom_false;
                        d->i += 5;
                        break;
                    case '\"':
                        if(!dec_string(d, &val)) {
                            ret = dec_error(d, "invalid_string");
                            goto done;
                        }
                        break;
                    case '-':
                    case '0':
                    case '1':
                    case '2':
                    case '3':
                    case '4':
                    case '5':
                    case '6':
                    case '7':
                    case '8':
                    case '9':
                        if(!dec_number(d, &val)) {
                            ret = dec_error(d, "invalid_number");
                            goto done;
                        }
                        break;
                    case '{':
                        dec_raw_in(d);
                        if(!dec_push(d, st_object)) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        if(!dec_is_raw(d)) {
                            if(!dec_frame_push(
                                    d, arena.terms_top, arena.keys_top)) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                        }
                        state = st_key;
                        d->i++;
                        continue;
                    case '[':
                        dec_raw_in(d);
                        if(!dec_push(d, st_array)) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        if(!dec_is_raw(d)) {
                            if(!dec_frame_push(
                                    d, arena.terms_top, arena.keys_top)) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                        }
                        d->i++;
                        continue;
                    case ']':
                        if(dec_pop(d) != st_array) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            if(!d->raw_empty) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            dec_raw_out(d, &val);
                        } else {
                            ERL_NIF_TERM acc;
                            DecFrame f = dec_frame_pop(
                                env, d, &saved_frames, &pre_depth,
                                &min_dirty, &acc);
                            (void)acc;
                            if(f.saved_val_total != 0 ||
                                    arena.terms_top != (size_t)f.val_start) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            assert(f.saved_key_total == 0 &&
                                arena.keys_top == (size_t)f.key_start);
                            val = empty_list;
                        }
                        d->i++;
                        break;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
value_done:
                // Got a value: the result, or a member of the container
                if(dec_top(d) == 0) {
                    state = st_done;
                } else {
                    if(dec_is_raw(d)) {
                        d->raw_empty = 0;
                    } else {
                        if(d->frames_top - 1 < min_dirty) {
                            min_dirty = d->frames_top - 1;
                        }
                        if(JIFFY_UNLIKELY(!arena_push_val(&arena, val))) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                    }
                    state = st_comma;
                }
                break;

            case st_key:
                switch(d->p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = skip_whitespace(p, len, d->i + 1);
                        break;
                    case '\"':
                        if(!dec_string(d, &val)) {
                            ret = dec_error(d, "invalid_string");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            d->raw_empty = 0;
                        } else {
                            if(d->frames_top - 1 < min_dirty) {
                                min_dirty = d->frames_top - 1;
                            }
                            if(JIFFY_UNLIKELY(!arena_push_key(&arena, val))) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                        }
                        state = st_colon;
                        break;
                    case '}':
                        if(dec_pop(d) != st_object) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            if(!d->raw_empty) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            dec_raw_out(d, &val);
                        } else {
                            ERL_NIF_TERM acc;
                            DecFrame f = dec_frame_pop(
                                env, d, &saved_frames, &pre_depth,
                                &min_dirty, &acc);
                            (void)acc;
                            if(f.saved_key_total != 0 ||
                                    arena.keys_top != (size_t)f.key_start) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            assert(f.saved_val_total == 0 &&
                                arena.terms_top == (size_t)f.val_start);
                            val = make_empty_object(env, d->return_maps);
                        }
                        d->i++;
                        goto value_done;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                break;

            case st_colon:
                switch(d->p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = skip_whitespace(p, len, d->i + 1);
                        break;
                    case ':':
                        state = st_value;
                        d->i++;
                        break;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                break;

            case st_comma:
                switch(d->p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = skip_whitespace(p, len, d->i + 1);
                        break;
                    case ',':
                        switch(dec_curr(d)) {
                            case st_object:
                                state = st_key;
                                break;
                            case st_array:
                                state = st_value;
                                break;
                            default:
                                ret = dec_error(d, "internal_error");
                                goto done;
                        }
                        d->i++;
                        break;
                    case '}':
                        if(dec_pop(d) != st_object) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            ERL_NIF_TERM acc;
                            DecFrame f = dec_frame_pop(
                                env, d, &saved_frames, &pre_depth,
                                &min_dirty, &acc);
                            size_t k_start = (size_t)f.key_start;
                            size_t v_start = (size_t)f.val_start;
                            size_t sv = (size_t)f.saved_val_total;
                            size_t sk = (size_t)f.saved_key_total;
                            size_t tail_k = arena.keys_top - k_start;
                            size_t tail_v = arena.terms_top - v_start;
                            size_t total_k = sk + tail_k;
                            assert(total_k == sv + tail_v);

                            if(JIFFY_LIKELY(sk == 0 && sv == 0)) {
                                if(!make_object_from_arrays(env,
                                        &arena.keys[k_start],
                                        &arena.terms[v_start],
                                        total_k, &val,
                                        d->return_maps, d->dedupe_keys,
                                        &d->ht_salt, &d->has_ht_salt)) {
                                    ret = dec_error(d, "internal_object_error");
                                    goto done;
                                }
                            } else if(sv == 0 && sk == 1 && tail_k == 0) {
                                assert(tail_v == 1);
                                if(!make_object_from_arrays(env,
                                        &acc,
                                        &arena.terms[v_start],
                                        1, &val,
                                        d->return_maps, d->dedupe_keys,
                                        &d->ht_salt, &d->has_ht_salt)) {
                                    ret = dec_error(d, "internal_object_error");
                                    goto done;
                                }
                            } else {
                                ERL_NIF_TERM v_saved;
                                ERL_NIF_TERM k_saved;
                                int bare_k = (sv == 0 && sk == 1);
                                if(bare_k) {
                                    v_saved = 0;
                                    k_saved = acc;
                                } else {
                                    const ERL_NIF_TERM* pair;
                                    int arity = 0;
                                    int ok_tup = enif_get_tuple(
                                        env, acc, &arity, &pair);
                                    assert(ok_tup && arity == 2);
                                    (void)ok_tup;
                                    v_saved = pair[0];
                                    k_saved = pair[1];
                                }

                                ERL_NIF_TERM sflat_k[FLATTEN_STACK_CAP];
                                ERL_NIF_TERM sflat_v[FLATTEN_STACK_CAP];
                                ERL_NIF_TERM* flat_k = dec_flatten_saved(
                                    env, k_saved, sk, bare_k,
                                    &arena.keys[k_start], tail_k,
                                    sflat_k, FLATTEN_STACK_CAP);
                                ERL_NIF_TERM* flat_v = dec_flatten_saved(
                                    env, v_saved, sv, 0,
                                    &arena.terms[v_start], tail_v,
                                    sflat_v, FLATTEN_STACK_CAP);
                                if(JIFFY_UNLIKELY(
                                        flat_k == NULL || flat_v == NULL)) {
                                    if(flat_k != NULL && flat_k != sflat_k) {
                                        enif_free(flat_k);
                                    }
                                    if(flat_v != NULL && flat_v != sflat_v) {
                                        enif_free(flat_v);
                                    }
                                    ret = dec_error(d, "insufficient_memory");
                                    goto done;
                                }
                                int ok_obj = make_object_from_arrays(env,
                                    flat_k, flat_v, total_k, &val,
                                    d->return_maps, d->dedupe_keys,
                                    &d->ht_salt, &d->has_ht_salt);
                                if(flat_k != sflat_k) {
                                    enif_free(flat_k);
                                }
                                if(flat_v != sflat_v) {
                                    enif_free(flat_v);
                                }
                                if(!ok_obj) {
                                    ret = dec_error(d, "internal_object_error");
                                    goto done;
                                }
                            }
                            arena.keys_top = k_start;
                            arena.terms_top = v_start;
                        }
                        d->i++;
                        goto value_done;
                    case ']':
                        if(dec_pop(d) != st_array) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            ERL_NIF_TERM acc;
                            DecFrame f = dec_frame_pop(
                                env, d, &saved_frames, &pre_depth,
                                &min_dirty, &acc);
                            size_t v_start = (size_t)f.val_start;
                            size_t sv = (size_t)f.saved_val_total;
                            size_t tail_v = arena.terms_top - v_start;
                            assert(f.saved_key_total == 0 &&
                                arena.keys_top == (size_t)f.key_start);
                            if(JIFFY_LIKELY(sv == 0)) {
                                if(tail_v == 1) {
                                    val = enif_make_list_cell(
                                        env, arena.terms[v_start], empty_list);
                                } else {
                                    val = enif_make_list_from_array(
                                        env, &arena.terms[v_start],
                                        (unsigned int)tail_v);
                                }
                            } else {
                                ERL_NIF_TERM sflat_v[FLATTEN_STACK_CAP];
                                size_t total_v = sv + tail_v;
                                ERL_NIF_TERM* flat_v = dec_flatten_saved(
                                    env, acc, sv, (sv == 1),
                                    &arena.terms[v_start], tail_v,
                                    sflat_v, FLATTEN_STACK_CAP);
                                if(JIFFY_UNLIKELY(flat_v == NULL)) {
                                    ret = dec_error(d, "insufficient_memory");
                                    goto done;
                                }
                                val = enif_make_list_from_array(
                                    env, flat_v, (unsigned int)total_v);
                                if(flat_v != sflat_v) {
                                    enif_free(flat_v);
                                }
                            }
                            arena.terms_top = v_start;
                        }
                        d->i++;
                        goto value_done;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                break;

            case st_done:
                switch(d->p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = skip_whitespace(p, len, d->i + 1);
                        break;
                    default:
                        goto decode_done;
                }
                break;

            default:
                ret = dec_error(d, "invalid_internal_state");
                goto done;
        }
    }

decode_done:

    if(d->i < bin.size && d->return_trailer) {
        trailer = enif_make_sub_binary(env, arg, d->i, bin.size - d->i);
        val = enif_make_tuple3(env, d->atoms->atom_has_trailer, val, trailer);
    } else if(d->i < bin.size) {
        ret = dec_error(d, "invalid_trailing_data");
        goto done;
    }

    if(state != st_done) {
        ret = dec_error(d, "truncated_json");
    } else if(d->is_partial) {
        assert(enif_is_empty_list(env, saved_frames));
        ret = enif_make_tuple2(env, d->atoms->atom_partial, val);
    } else {
        assert(enif_is_empty_list(env, saved_frames));
        ret = val;
    }

done:
    arena_destroy(&arena);

    // Count the last token too
    bump_used_reds(env, d->i - start, d->bytes_per_red);

    return ret;
}
