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

#define STACK_SIZE_INC      64
#define FRAME_STACK_INC     64
#define ARENA_TERMS_SMALL   128
#define ARENA_KEYS_SMALL    64
#define ARENA_TUPLE_CHUNK   (1u << 20)
#define STRING_SCRATCH_SIZE 4096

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
    size_t val_start;
    size_t key_start;
    size_t saved_val_total;
    size_t saved_key_total;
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
    size_t          saved_depth;

    size_t          max_depth;
    size_t          raw_depth;  // raw container depth
    size_t          raw_start;  // raw container offset in input
    int             raw_empty;  // raw container is empty

    char            st_small[STACK_SIZE_INC];
    DecFrame        frames_small[FRAME_STACK_INC];
} Decoder;

// Lookup table for standard JSON number delimiters:
// ' ' (0x20), '\t' (0x09), '\n' (0x0A), '\r' (0x0D),
// ',' (0x2C), ']'  (0x5D), '}'  (0x7D)
static const unsigned char json_num_delim[256] = {
    0,0,0,0,0,0,0,0, 0,1,1,0,0,1,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    1,0,0,0,0,0,0,0, 0,0,0,0,1,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,1,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,1,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,
    0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0
};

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
    d->frames[d->frames_top].val_start = val_start;
    d->frames[d->frames_top].key_start = key_start;
    d->frames[d->frames_top].saved_val_total = 0;
    d->frames[d->frames_top].saved_key_total = 0;
    d->frames_top++;
    return 1;
}

static inline DecFrame
dec_frame_pop_with_acc(ErlNifEnv* env, Decoder* d,
        ERL_NIF_TERM* saved_frames,
        size_t* min_dirty,
        ERL_NIF_TERM* out_val_chunks,
        ERL_NIF_TERM* out_key_chunks)
{
    assert(d->frames_top > 0);
    DecFrame f = d->frames[--d->frames_top];
    if(d->frames_top < *min_dirty) {
        *min_dirty = d->frames_top;
    }
    if(JIFFY_UNLIKELY(d->frames_top < d->saved_depth)) {
        ERL_NIF_TERM acc_entry;
        const ERL_NIF_TERM* pair;
        int arity = 0;
        int ok;
        assert(d->frames_top + 1 == d->saved_depth);
        ok = enif_get_list_cell(env, *saved_frames, &acc_entry, saved_frames);
        assert(ok);
        (void)ok;
        if(enif_get_tuple(env, acc_entry, &arity, &pair)) {
            assert(arity == 2);
            *out_val_chunks = pair[0];
            *out_key_chunks = pair[1];
        } else {
            assert(enif_is_list(env, acc_entry));
            *out_val_chunks = acc_entry;
            *out_key_chunks = enif_make_list(env, 0);
        }
        d->saved_depth--;
    } else {
        *out_val_chunks = 0;
        *out_key_chunks = 0;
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
    size_t new_cap = old_cap * 2;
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

// On yield, move ONLY the newly parsed terms/keys from this timeslice into
// per-open-frame chunk lists on the Erlang heap, sharing the immutable tail of
// saved_frames for all outer frames < min_dirty that were untouched during
// this timeslice (so deep nesting is O(touched frames), never O(total depth)).
static int
dec_save_frames_on_yield(ErlNifEnv* env, Decoder* d, TermArena* arena,
        ERL_NIF_TERM saved_frames, size_t min_dirty,
        ERL_NIF_TERM* out_saved_frames)
{
    assert(min_dirty <= d->saved_depth);
    assert(d->saved_depth <= d->frames_top);

    size_t dirty_cnt = d->frames_top - min_dirty;
    if(dirty_cnt == 0) {
        assert(arena->terms_top == 0 && arena->keys_top == 0);
        *out_saved_frames = saved_frames;
        return 1;
    }

    assert(d->frames[min_dirty].val_start == 0 &&
           d->frames[min_dirty].key_start == 0);

    ERL_NIF_TERM empty_list = enif_make_list(env, 0);
    ERL_NIF_TERM stack_vlists[FRAME_STACK_INC];
    ERL_NIF_TERM stack_klists[FRAME_STACK_INC];
    ERL_NIF_TERM* vlists = stack_vlists;
    ERL_NIF_TERM* klists = stack_klists;

    if(JIFFY_UNLIKELY(dirty_cnt > FRAME_STACK_INC)) {
        vlists = (ERL_NIF_TERM*) enif_alloc(
            dirty_cnt * 2 * sizeof(ERL_NIF_TERM));
        if(vlists == NULL) {
            return 0;
        }
        klists = vlists + dirty_cnt;
    }

    size_t pop_cnt = d->saved_depth - min_dirty;
    ERL_NIF_TERM cur = saved_frames;
    for(size_t rel = pop_cnt; rel > 0; rel--) {
        ERL_NIF_TERM acc_entry;
        const ERL_NIF_TERM* pair;
        int arity = 0;
        int ok = enif_get_list_cell(env, cur, &acc_entry, &cur);
        assert(ok);
        (void)ok;
        if(enif_get_tuple(env, acc_entry, &arity, &pair)) {
            assert(arity == 2);
            vlists[rel - 1] = pair[0];
            klists[rel - 1] = pair[1];
        } else {
            assert(enif_is_list(env, acc_entry));
            vlists[rel - 1] = acc_entry;
            klists[rel - 1] = empty_list;
        }
    }

    for(size_t rel = pop_cnt; rel < dirty_cnt; rel++) {
        vlists[rel] = empty_list;
        klists[rel] = empty_list;
    }

    for(size_t rel = 0; rel < dirty_cnt; rel++) {
        size_t idx = min_dirty + rel;
        size_t v_start = d->frames[idx].val_start;
        size_t v_end = (idx + 1 < d->frames_top)
            ? d->frames[idx + 1].val_start
            : arena->terms_top;
        size_t k_start = d->frames[idx].key_start;
        size_t k_end = (idx + 1 < d->frames_top)
            ? d->frames[idx + 1].key_start
            : arena->keys_top;

        if(v_end > v_start) {
            size_t v_cnt = v_end - v_start;
            vlists[rel] = prepend_tuple_chunks(
                env, &arena->terms[v_start], v_cnt, vlists[rel]);
            d->frames[idx].saved_val_total += v_cnt;
        }
        if(k_end > k_start) {
            size_t k_cnt = k_end - k_start;
            klists[rel] = prepend_tuple_chunks(
                env, &arena->keys[k_start], k_cnt, klists[rel]);
            d->frames[idx].saved_key_total += k_cnt;
        }

        d->frames[idx].val_start = 0;
        d->frames[idx].key_start = 0;
    }

    ERL_NIF_TERM next_saved = cur;
    for(size_t rel = 0; rel < dirty_cnt; rel++) {
        ERL_NIF_TERM acc = enif_is_empty_list(env, klists[rel])
            ? vlists[rel]
            : enif_make_tuple2(env, vlists[rel], klists[rel]);
        next_saved = enif_make_list_cell(env, acc, next_saved);
    }

    if(JIFFY_UNLIKELY(vlists != stack_vlists)) {
        enif_free(vlists);
    }

    d->saved_depth = d->frames_top;
    *out_saved_frames = next_saved;
    return 1;
}

#define FLATTEN_STACK_CAP 64

static ERL_NIF_TERM*
dec_flatten_chunks(ErlNifEnv* env, ERL_NIF_TERM chunks_rev,
        size_t saved_total, const ERL_NIF_TERM* tail, size_t tail_cnt,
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

    size_t pos = saved_total;
    ERL_NIF_TERM cur = chunks_rev;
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

static inline ERL_NIF_TERM
dec_make_raw_term(Decoder* d, size_t raw_start, size_t close_idx)
{
    ERL_NIF_TERM bin;
    size_t raw_len = close_idx + 1 - raw_start;

    if(d->copy_strings) {
        memcpy(
                enif_make_new_binary(d->env, raw_len, &bin),
                &(d->p[raw_start]),
                raw_len
            );
    } else {
        bin = enif_make_sub_binary(d->env, d->arg, raw_start, raw_len);
    }

    return enif_make_tuple2(d->env, d->atoms->atom_json, bin);
}

static void
dec_raw_out(Decoder* d, ERL_NIF_TERM* value)
{
    assert(dec_is_raw(d) && dec_top(d) + 1 >= d->raw_depth);

    if(dec_top(d) + 1 != d->raw_depth) {
        return;
    }

    *value = dec_make_raw_term(d, d->raw_start, d->i);
    d->raw_depth = 0;
}

static int
scratch_grow(unsigned char** buf_p, const unsigned char* stack_buf,
        size_t* cap_p, size_t used, size_t need, size_t max_rem)
{
    size_t new_cap = (*cap_p) * 2;
    while(new_cap < used + need) {
        new_cap *= 2;
    }
    size_t max_possible = used + max_rem;
    if(new_cap > max_possible && max_possible >= used + need) {
        new_cap = max_possible;
    }

    unsigned char* next_buf;
    if(*buf_p == stack_buf) {
        next_buf = (unsigned char*) enif_alloc(new_cap);
        if(next_buf != NULL && used > 0) {
            memcpy(next_buf, stack_buf, used);
        }
    } else {
        next_buf = (unsigned char*) enif_realloc(*buf_p, new_cap);
    }

    if(next_buf == NULL) {
        return 0;
    }

    *buf_p = next_buf;
    *cap_p = new_cap;
    return 1;
}

// Slow path for dec_string when jiffy_scan_ascii_string_body stopped at a
// non-'"' byte (UTF-8 >= 0x80, backslash escape, control byte < 0x20, or EOF).
// Preserves zero-copy sub-binary construction when only UTF-8 (no escapes) is
// encountered, and decodes escapes in a single pass using a 4 KB C stack
// scratch buffer when '\\' is seen.
static int
dec_string_slow(Decoder* d, ERL_NIF_TERM* value, size_t st, size_t i)
{
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;

    // Phase 1: No escapes seen yet. Batch-scan and SIMD-validate UTF-8 runs
    // so unescaped UTF-8 strings remain 100% zero-copy!
    while(i < len) {
        unsigned char c = p[i];
        if(c == '\"') {
            d->i = i + 1;
            if(dec_is_raw(d)) {
                return 1;
            }
            size_t slen = i - st;
            if(!d->copy_strings) {
                *value = enif_make_sub_binary(d->env, d->arg, st, slen);
            } else {
                unsigned char* dst = enif_make_new_binary(d->env, slen, value);
                if(slen > 0) {
                    memcpy(dst, &p[st], slen);
                }
            }
            return 1;
        }
        if(c == '\\') {
            break;
        }
        if(JIFFY_UNLIKELY(c < 0x20)) {
            d->i = i;
            return 0;
        }
        if(c >= 0x80) {
            size_t run_end = jiffy_scan_utf8_string_body(p, len, i);
            size_t err_off = 0;
            if(JIFFY_UNLIKELY(!utf8_validate_range_errpos(
                    &p[i], run_end - i, &err_off))) {
                d->i = i + err_off;
                return 0;
            }
            i = run_end;
        } else {
            i = jiffy_scan_ascii_string_body(p, len, i);
        }
    }

    if(JIFFY_UNLIKELY(i >= len)) {
        d->i = i;
        return 0;
    }

    // Phase 2A: Raw mode ({max_depth, N}) validates escapes & UTF-8 in place
    // without touching any scratch buffer.
    if(dec_is_raw(d)) {
        while(i < len) {
            unsigned char c = p[i];
            if(c == '\"') {
                d->i = i + 1;
                return 1;
            }
            if(c == '\\') {
                if(JIFFY_UNLIKELY(i + 1 >= len)) {
                    d->i = i;
                    return 0;
                }
                i++;
                switch(p[i]) {
                    case '\"':
                    case '\\':
                    case '/':
                    case 'b':
                    case 'f':
                    case 'n':
                    case 'r':
                    case 't':
                        i++;
                        break;
                    case 'u': {
                        i++;
                        if(JIFFY_UNLIKELY(i + 4 >= len)) {
                            d->i = i;
                            return 0;
                        }
                        int hi = int_from_hex(&p[i]);
                        if(JIFFY_UNLIKELY(hi < 0)) {
                            d->i = i;
                            return 0;
                        }
                        i += 4;
                        if(hi >= 0xD800 && hi < 0xDC00) {
                            if(JIFFY_UNLIKELY(i + 6 >= len)) {
                                d->i = i;
                                return 0;
                            }
                            if(JIFFY_UNLIKELY(p[i++] != '\\')) {
                                d->i = i;
                                return 0;
                            }
                            if(JIFFY_UNLIKELY(p[i++] != 'u')) {
                                d->i = i;
                                return 0;
                            }
                            int lo = int_from_hex(&p[i]);
                            if(JIFFY_UNLIKELY(lo < 0)) {
                                d->i = i;
                                return 0;
                            }
                            hi = unicode_from_pair(hi, lo);
                            if(JIFFY_UNLIKELY(hi < 0)) {
                                d->i = i;
                                return 0;
                            }
                            i += 4;
                        } else if(JIFFY_UNLIKELY(utf8_len(hi) < 0)) {
                            d->i = i;
                            return 0;
                        }
                        break;
                    }
                    default:
                        d->i = i;
                        return 0;
                }
            } else if(JIFFY_UNLIKELY(c < 0x20)) {
                d->i = i;
                return 0;
            } else if(c < 0x80) {
                i = jiffy_scan_ascii_string_body(p, len, i);
            } else {
                size_t run_end = jiffy_scan_utf8_string_body(p, len, i);
                size_t err_off = 0;
                if(JIFFY_UNLIKELY(!utf8_validate_range_errpos(
                        &p[i], run_end - i, &err_off))) {
                    d->i = i + err_off;
                    return 0;
                }
                i = run_end;
            }
        }
        d->i = i;
        return 0;
    }

    // Phase 2B: Single-pass unescaping into 4 KB stack scratch buffer
    unsigned char stack_buf[STRING_SCRATCH_SIZE];
    unsigned char* out_buf = stack_buf;
    size_t out_cap = STRING_SCRATCH_SIZE;
    size_t out_len = i - st;

    if(JIFFY_UNLIKELY(out_len > out_cap)) {
        if(!scratch_grow(&out_buf, stack_buf, &out_cap, 0, out_len, len - st)) {
            d->i = i;
            return 0;
        }
    }
    if(out_len > 0) {
        memcpy(out_buf, &p[st], out_len);
    }

    while(i < len) {
        unsigned char c = p[i];
        if(c == '\"') {
            d->i = i + 1;
            unsigned char* dst = enif_make_new_binary(d->env, out_len, value);
            if(out_len > 0) {
                memcpy(dst, out_buf, out_len);
            }
            if(JIFFY_UNLIKELY(out_buf != stack_buf)) {
                enif_free(out_buf);
            }
            return 1;
        }
        if(c == '\\') {
            if(JIFFY_UNLIKELY(i + 1 >= len)) {
                goto str_err;
            }
            if(JIFFY_UNLIKELY(out_len + 4 > out_cap) &&
                    !scratch_grow(&out_buf, stack_buf, &out_cap,
                        out_len, 4, len - i)) {
                goto str_err;
            }
            i++;
            switch(p[i]) {
                case '\"':
                    out_buf[out_len++] = '\"';
                    i++;
                    break;
                case '\\':
                    out_buf[out_len++] = '\\';
                    i++;
                    break;
                case '/':
                    out_buf[out_len++] = '/';
                    i++;
                    break;
                case 'b':
                    out_buf[out_len++] = '\b';
                    i++;
                    break;
                case 'f':
                    out_buf[out_len++] = '\f';
                    i++;
                    break;
                case 'n':
                    out_buf[out_len++] = '\n';
                    i++;
                    break;
                case 'r':
                    out_buf[out_len++] = '\r';
                    i++;
                    break;
                case 't':
                    out_buf[out_len++] = '\t';
                    i++;
                    break;
                case 'u': {
                    i++;
                    if(JIFFY_UNLIKELY(i + 4 >= len)) {
                        goto str_err;
                    }
                    int hi = int_from_hex(&p[i]);
                    if(JIFFY_UNLIKELY(hi < 0)) {
                        goto str_err;
                    }
                    i += 4;
                    if(hi >= 0xD800 && hi < 0xDC00) {
                        if(JIFFY_UNLIKELY(i + 6 >= len)) {
                            goto str_err;
                        }
                        if(JIFFY_UNLIKELY(p[i++] != '\\')) {
                            goto str_err;
                        }
                        if(JIFFY_UNLIKELY(p[i++] != 'u')) {
                            goto str_err;
                        }
                        int lo = int_from_hex(&p[i]);
                        if(JIFFY_UNLIKELY(lo < 0)) {
                            goto str_err;
                        }
                        hi = unicode_from_pair(hi, lo);
                        if(JIFFY_UNLIKELY(hi < 0)) {
                            goto str_err;
                        }
                        i += 4;
                    }
                    int ulen = unicode_to_utf8(hi, &out_buf[out_len]);
                    if(JIFFY_UNLIKELY(ulen < 0)) {
                        goto str_err;
                    }
                    out_len += (size_t)ulen;
                    break;
                }
                default:
                    goto str_err;
            }
        } else if(JIFFY_UNLIKELY(c < 0x20)) {
            goto str_err;
        } else if(c < 0x80) {
            size_t run_end = jiffy_scan_ascii_string_body(p, len, i);
            size_t run_len = run_end - i;
            if(JIFFY_UNLIKELY(out_len + run_len > out_cap) &&
                    !scratch_grow(&out_buf, stack_buf, &out_cap,
                        out_len, run_len, len - i)) {
                goto str_err;
            }
            memcpy(&out_buf[out_len], &p[i], run_len);
            out_len += run_len;
            i = run_end;
        } else {
            size_t run_end = jiffy_scan_utf8_string_body(p, len, i);
            size_t run_len = run_end - i;
            size_t err_off = 0;
            if(JIFFY_UNLIKELY(!utf8_validate_range_errpos(
                    &p[i], run_len, &err_off))) {
                i += err_off;
                goto str_err;
            }
            if(JIFFY_UNLIKELY(out_len + run_len > out_cap) &&
                    !scratch_grow(&out_buf, stack_buf, &out_cap,
                        out_len, run_len, len - i)) {
                goto str_err;
            }
            memcpy(&out_buf[out_len], &p[i], run_len);
            out_len += run_len;
            i = run_end;
        }
    }

str_err:
    if(JIFFY_UNLIKELY(out_buf != stack_buf)) {
        enif_free(out_buf);
    }
    d->i = i;
    return 0;
}

static inline int
dec_string(Decoder* d, ERL_NIF_TERM* value)
{
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;
    size_t i = d->i;

    if(JIFFY_UNLIKELY(p[i] != '\"')) {
        return 0;
    }
    i++;
    const size_t st = i;

    // Scan immediately from st using SIMD movemask + ctz (no scalar peel).
    i = jiffy_scan_ascii_string_body(p, len, i);

    if(JIFFY_LIKELY(i < len && p[i] == '\"')) {
        d->i = i + 1;
        if(dec_is_raw(d)) {
            return 1;
        }
        size_t slen = i - st;
        if(!d->copy_strings) {
            *value = enif_make_sub_binary(d->env, d->arg, st, slen);
        } else {
            unsigned char* dst = enif_make_new_binary(d->env, slen, value);
            if(slen > 0) {
                memcpy(dst, &p[st], slen);
            }
        }
        return 1;
    }

    return dec_string_slow(d, value, st, i);
}

// In raw mode the number is only validated and value is not set
static inline int
dec_number(Decoder* d, ERL_NIF_TERM* value)
{
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;
    const size_t start = d->i;
    const char* nstart = (const char*)&p[start];
    const char* nend_max = (const char*)&p[len];

    if(dec_is_raw(d)) {
        ffc_result r = ffc_validate_json_number(nstart, nend_max);
        d->i = start + (size_t)(r.ptr - nstart);
        return r.outcome != FFC_OUTCOME_INVALID_INPUT;
    }

    // Inline fast path for common 1..16 digit JSON integers terminated by
    // standard JSON structural/whitespace delimiters or EOF.
    {
        size_t idx = start;
        int neg = 0;
        if(p[idx] == '-') {
            neg = 1;
            idx++;
        }
        if(JIFFY_LIKELY(idx < len)) {
            unsigned int d0 = (unsigned int)p[idx] - '0';
            if(d0 == 0) {
                idx++;
                if(idx == len || json_num_delim[p[idx]]) {
                    d->i = idx;
                    *value = enif_make_int64(d->env, 0);
                    return 1;
                }
            } else if(d0 <= 9) {
                uint64_t acc = d0;
                idx++;
                size_t max_fast = idx + 15; // up to 16 digits (< 10^16 < INT64_MAX)
                if(max_fast > len) {
                    max_fast = len;
                }
                while(idx < max_fast) {
                    unsigned int dg = (unsigned int)p[idx] - '0';
                    if(dg > 9) {
                        break;
                    }
                    acc = acc * 10 + dg;
                    idx++;
                }
                if(idx == len || json_num_delim[p[idx]]) {
                    d->i = idx;
                    *value = enif_make_int64(d->env,
                        neg ? -(ErlNifSInt64)acc : (ErlNifSInt64)acc);
                    return 1;
                }
            }
        }
    }

    ffc_json_number jn;
    ffc_result r = ffc_parse_json_number(nstart, nend_max, &jn);

    // After parsing r.ptr points to where parsing stops:
    //   OK - first byte past the number
    //   OUT_OF_RANGE - first byte past the number (same span, just doesn't fit)
    //   INVALID - the offending byte
    d->i = start + (size_t)(r.ptr - nstart);

    if(r.outcome == FFC_OUTCOME_INVALID_INPUT) {
        return 0;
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

static inline ERL_NIF_TERM
make_empty_object(ErlNifEnv* env, int ret_map)
{
    if(ret_map) {
        return enif_make_new_map(env);
    }

    return enif_make_tuple1(env, enif_make_list(env, 0));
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
    ERL_NIF_TERM empty_list;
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

    empty_list = enif_make_list(env, 0);
    ret = dec_run(env, d, 0, argv[0], st->atom_error, empty_list);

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

    start = d->i;
    state = d->state;
    size_t min_dirty = d->frames_top;

    const size_t yt = yield_threshold(d->bytes_per_red);
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;

    while(d->i < len) {
        bytes_processed = d->i - start;

        if(JIFFY_UNLIKELY(bytes_processed >= yt)) {
            ERL_NIF_TERM next_saved_frames;

            if(!dec_save_frames_on_yield(
                    env, d, &arena, saved_frames, min_dirty,
                    &next_saved_frames)) {
                ret = dec_error(d, "insufficient_memory");
                goto done;
            }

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
dispatch_value:
                switch(p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = jiffy_skip_whitespace(p, len, d->i + 1);
                        if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                            goto dispatch_value;
                        }
                        continue;
                    case 'n':
                        if(JIFFY_UNLIKELY(len - d->i < 4 ||
                                memcmp(&p[d->i], "null", 4) != 0)) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->null_term;
                        d->i += 4;
                        break;
                    case 't':
                        if(JIFFY_UNLIKELY(len - d->i < 4 ||
                                memcmp(&p[d->i], "true", 4) != 0)) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->atoms->atom_true;
                        d->i += 4;
                        break;
                    case 'f':
                        if(JIFFY_UNLIKELY(len - d->i < 5 ||
                                memcmp(&p[d->i], "false", 5) != 0)) {
                            ret = dec_error(d, "invalid_literal");
                            goto done;
                        }
                        val = d->atoms->atom_false;
                        d->i += 5;
                        break;
                    case '\"':
                        if(JIFFY_UNLIKELY(!dec_string(d, &val))) {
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
                        if(JIFFY_UNLIKELY(!dec_number(d, &val))) {
                            ret = dec_error(d, "invalid_number");
                            goto done;
                        }
                        break;
                    case '{':
                        if(JIFFY_UNLIKELY(dec_top(d) >= d->max_depth) &&
                                !dec_is_raw(d)) {
                            size_t used = d->i - start;
                            size_t rem = (used < yt) ? (yt - used) : 0;
                            size_t limit = (rem < len - d->i)
                                ? (d->i + rem) : len;
                            size_t close_idx = 0;
                            int raw_is_empty = 0;
                            if(jiffy_skip_raw_container_fast(
                                    p, len, d->i, limit,
                                    &close_idx, &raw_is_empty)) {
                                (void)raw_is_empty;
                                val = dec_make_raw_term(d, d->i, close_idx);
                                d->i = close_idx + 1;
                                break;
                            }
                        }
                        dec_raw_in(d);
                        if(JIFFY_UNLIKELY(!dec_push(d, st_object))) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        if(!dec_is_raw(d)) {
                            if(JIFFY_UNLIKELY(!dec_frame_push(
                                    d, arena.terms_top, arena.keys_top))) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                        }
                        state = st_key;
                        d->i++;
                        if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                            goto dispatch_key;
                        }
                        continue;
                    case '[':
                        if(JIFFY_UNLIKELY(dec_top(d) >= d->max_depth) &&
                                !dec_is_raw(d)) {
                            size_t used = d->i - start;
                            size_t rem = (used < yt) ? (yt - used) : 0;
                            size_t limit = (rem < len - d->i)
                                ? (d->i + rem) : len;
                            size_t close_idx = 0;
                            int raw_is_empty = 0;
                            if(jiffy_skip_raw_container_fast(
                                    p, len, d->i, limit,
                                    &close_idx, &raw_is_empty)) {
                                (void)raw_is_empty;
                                val = dec_make_raw_term(d, d->i, close_idx);
                                d->i = close_idx + 1;
                                break;
                            }
                        }
                        dec_raw_in(d);
                        if(JIFFY_UNLIKELY(!dec_push(d, st_array))) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        if(!dec_is_raw(d)) {
                            if(JIFFY_UNLIKELY(!dec_frame_push(
                                    d, arena.terms_top, arena.keys_top))) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                        }
                        d->i++;
                        if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                            goto dispatch_value;
                        }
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
                            ERL_NIF_TERM v_chunks;
                            ERL_NIF_TERM k_chunks;
                            DecFrame f = dec_frame_pop_with_acc(
                                env, d, &saved_frames, &min_dirty,
                                &v_chunks, &k_chunks);
                            (void)v_chunks;
                            (void)k_chunks;
                            if(f.saved_val_total != 0 ||
                                    arena.terms_top != f.val_start) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            assert(f.saved_key_total == 0 &&
                                arena.keys_top == f.key_start);
                            val = enif_make_list(env, 0);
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
                    // Fast-thread immediate ',' separator without bouncing
                    // through the outer switch.
                    if(JIFFY_LIKELY((d->i - start) < yt &&
                            d->i < len && p[d->i] == ',')) {
                        d->i++;
                        if(dec_curr(d) == st_object) {
                            state = st_key;
                            if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                                goto dispatch_key;
                            }
                        } else {
                            state = st_value;
                            if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                                goto dispatch_value;
                            }
                        }
                        continue;
                    }
                    state = st_comma;
                }
                break;

            case st_key:
dispatch_key:
                switch(p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = jiffy_skip_whitespace(p, len, d->i + 1);
                        if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                            goto dispatch_key;
                        }
                        break;
                    case '\"':
                        if(JIFFY_UNLIKELY(!dec_string(d, &val))) {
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
                        // Fast-thread immediate ':' (and optional single ' ')
                        // straight into st_value.
                        if(JIFFY_LIKELY((d->i - start) < yt &&
                                d->i < len && p[d->i] == ':')) {
                            d->i++;
                            if(d->i < len && p[d->i] == ' ') {
                                d->i++;
                            }
                            state = st_value;
                            if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                                goto dispatch_value;
                            }
                            continue;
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
                            ERL_NIF_TERM v_chunks;
                            ERL_NIF_TERM k_chunks;
                            DecFrame f = dec_frame_pop_with_acc(
                                env, d, &saved_frames, &min_dirty,
                                &v_chunks, &k_chunks);
                            (void)v_chunks;
                            (void)k_chunks;
                            if(f.saved_key_total != 0 ||
                                    arena.keys_top != f.key_start) {
                                ret = dec_error(d, "invalid_json");
                                goto done;
                            }
                            assert(f.saved_val_total == 0 &&
                                arena.terms_top == f.val_start);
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
                switch(p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = jiffy_skip_whitespace(p, len, d->i + 1);
                        break;
                    case ':':
                        state = st_value;
                        d->i++;
                        if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                            goto dispatch_value;
                        }
                        break;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                break;

            case st_comma:
                switch(p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = jiffy_skip_whitespace(p, len, d->i + 1);
                        break;
                    case ',':
                        switch(dec_curr(d)) {
                            case st_object:
                                state = st_key;
                                d->i++;
                                if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                                    goto dispatch_key;
                                }
                                break;
                            case st_array:
                                state = st_value;
                                d->i++;
                                if(JIFFY_LIKELY(d->i < len && (d->i - start) < yt)) {
                                    goto dispatch_value;
                                }
                                break;
                            default:
                                ret = dec_error(d, "internal_error");
                                goto done;
                        }
                        break;
                    case '}':
                        if(dec_pop(d) != st_object) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            ERL_NIF_TERM v_chunks;
                            ERL_NIF_TERM k_chunks;
                            DecFrame f = dec_frame_pop_with_acc(
                                env, d, &saved_frames, &min_dirty,
                                &v_chunks, &k_chunks);
                            size_t tail_k = arena.keys_top - f.key_start;
                            size_t tail_v = arena.terms_top - f.val_start;
                            size_t total_k = f.saved_key_total + tail_k;
                            size_t total_v = f.saved_val_total + tail_v;
                            assert(total_k == total_v);
                            (void)total_v;

                            if(JIFFY_LIKELY(f.saved_key_total == 0 &&
                                    f.saved_val_total == 0)) {
                                if(!make_object_from_arrays(env,
                                        &arena.keys[f.key_start],
                                        &arena.terms[f.val_start],
                                        total_k, &val,
                                        d->return_maps, d->dedupe_keys,
                                        &d->ht_salt, &d->has_ht_salt)) {
                                    ret = dec_error(d, "internal_object_error");
                                    goto done;
                                }
                            } else {
                                ERL_NIF_TERM sflat_k[FLATTEN_STACK_CAP];
                                ERL_NIF_TERM sflat_v[FLATTEN_STACK_CAP];
                                ERL_NIF_TERM* flat_k = dec_flatten_chunks(
                                    env, k_chunks, f.saved_key_total,
                                    &arena.keys[f.key_start], tail_k,
                                    sflat_k, FLATTEN_STACK_CAP);
                                ERL_NIF_TERM* flat_v = dec_flatten_chunks(
                                    env, v_chunks, f.saved_val_total,
                                    &arena.terms[f.val_start], tail_v,
                                    sflat_v, FLATTEN_STACK_CAP);
                                if(flat_k == NULL || flat_v == NULL) {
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
                            arena.keys_top = f.key_start;
                            arena.terms_top = f.val_start;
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
                            ERL_NIF_TERM v_chunks;
                            ERL_NIF_TERM k_chunks;
                            DecFrame f = dec_frame_pop_with_acc(
                                env, d, &saved_frames, &min_dirty,
                                &v_chunks, &k_chunks);
                            (void)k_chunks;
                            size_t tail_v = arena.terms_top - f.val_start;
                            assert(f.saved_key_total == 0 &&
                                arena.keys_top == f.key_start);
                            if(JIFFY_LIKELY(f.saved_val_total == 0)) {
                                val = enif_make_list_from_array(
                                    env, &arena.terms[f.val_start],
                                    (unsigned int)tail_v);
                            } else {
                                ERL_NIF_TERM sflat_v[FLATTEN_STACK_CAP];
                                size_t total_v = f.saved_val_total + tail_v;
                                ERL_NIF_TERM* flat_v = dec_flatten_chunks(
                                    env, v_chunks, f.saved_val_total,
                                    &arena.terms[f.val_start], tail_v,
                                    sflat_v, FLATTEN_STACK_CAP);
                                if(flat_v == NULL) {
                                    ret = dec_error(d, "insufficient_memory");
                                    goto done;
                                }
                                val = enif_make_list_from_array(
                                    env, flat_v, (unsigned int)total_v);
                                if(flat_v != sflat_v) {
                                    enif_free(flat_v);
                                }
                            }
                            arena.terms_top = f.val_start;
                        }
                        d->i++;
                        goto value_done;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                break;

            case st_done:
                switch(p[d->i]) {
                    case ' ':
                    case '\n':
                    case '\r':
                    case '\t':
                        d->i = jiffy_skip_whitespace(p, len, d->i + 1);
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
        ret = enif_make_tuple2(env, d->atoms->atom_partial, val);
    } else {
        ret = val;
    }

done:
    arena_destroy(&arena);

    // Count the last token too
    bump_used_reds(env, d->i - start, d->bytes_per_red);

    return ret;
}
