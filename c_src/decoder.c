// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#include <assert.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "erl_nif.h"
#include "ffc.h"
#include "jiffy.h"
#include "jiffy_simd.h"
#include "jiffy_utf8.h"

#define STACK_SIZE_INIT 64
#define TERMS_SAVE_MAX 256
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
} JsonState;

typedef struct {
    size_t          first; // where it starts in the term stack
    char            type;
} cont_t;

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

    unsigned char*  p;
    size_t          i;
    size_t          len;

    int             state;
    cont_t*         st_data;
    size_t          st_size;
    size_t          st_top;

    // open container bits, first ones could be saved on the heap
    ERL_NIF_TERM*   t_data;
    size_t          t_size;
    size_t          t_top;
    size_t          t_saved;

    size_t          max_depth;
    size_t          raw_depth;  // raw container depth
    size_t          raw_start;  // raw container offset in input
    int             raw_empty;  // raw container is empty

    cont_t          st_small[STACK_SIZE_INIT];
    ERL_NIF_TERM    t_small[STACK_SIZE_INIT];
} Decoder;

static void
dec_setup(Decoder* d, jiffy_st* st)
{
    // Zero everything and only set non-0 fields
    memset(d, 0, sizeof(*d));

    d->atoms = st;
    d->bytes_per_red = DEFAULT_BYTES_PER_REDUCTION;
    d->null_term = d->atoms->atom_null;
    d->len = -1;
    d->state = st_value;
    d->max_depth = SIZE_MAX;

    d->st_data = d->st_small;
    d->st_size = STACK_SIZE_INIT;
    d->t_data = d->t_small;
    d->t_size = STACK_SIZE_INIT;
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
    if(d->t_data == d->t_small) {
        r->t_data = r->t_small;
    }
    // The stacks belong to the resource now
    d->st_data = d->st_small;
    d->t_data = d->t_small;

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

    if(d->st_data != d->st_small) {
        enif_free(d->st_data);
    }
    if(d->t_data != d->t_small) {
        enif_free(d->t_data);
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
    return d->st_data[d->st_top - 1].type;
}

static inline size_t
dec_top(Decoder* d)
{
    return d->st_top;
}

static int
dec_grow(Decoder* d)
{
    size_t sz = d->st_size * 2;
    cont_t* data;

    if(sz > SIZE_MAX / sizeof(cont_t)) {
        return 0;
    }

    if(d->st_data == d->st_small) {
        data = (cont_t*) enif_alloc(sz * sizeof(cont_t));
        if(data != NULL) {
            memcpy(data, d->st_small, sizeof(d->st_small));
        }
    } else {
        data = (cont_t*) enif_realloc(d->st_data, sz * sizeof(cont_t));
    }

    if(data == NULL) {
        return 0;
    }

    d->st_data = data;
    d->st_size = sz;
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
    d->st_data[d->st_top].first = d->t_saved + d->t_top;
    d->st_data[d->st_top++].type = val;
    return 1;
}

static inline char
dec_pop(Decoder* d) {
    if(d->st_top > 0) {
        return d->st_data[--d->st_top].type;
    }

    return st_invalid;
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

// Making a list cell first reserves room for more terms
static inline unsigned char*
dec_new_binary(Decoder* d, size_t len, ERL_NIF_TERM* out)
{
    enif_make_list_cell(d->env, d->null_term, d->null_term);
    return enif_make_new_binary(d->env, len, out);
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
                dec_new_binary(d, len, &bin),
                &(d->p[d->raw_start]),
                len
            );
    } else {
        bin = enif_make_sub_binary(d->env, d->arg, d->raw_start, len);
    }

    *value = enif_make_tuple2(d->env, d->atoms->atom_json, bin);
    d->raw_depth = 0;
}

// Reserve space for n more terms
static int
dec_reserve(Decoder* d, size_t n)
{
    size_t sz = d->t_size;
    ERL_NIF_TERM* data;

    while(sz - d->t_top < n) {
        if(sz > UINT_MAX / sizeof(ERL_NIF_TERM) / 2) {
            return 0;
        }
        sz *= 2;
    }
    if(sz == d->t_size) {
        return 1;
    }

    if(d->t_data == d->t_small) {
        data = (ERL_NIF_TERM*) enif_alloc(sz * sizeof(ERL_NIF_TERM));
        if(data != NULL) {
            memcpy(data, d->t_small, sizeof(d->t_small));
        }
    } else {
        data = (ERL_NIF_TERM*) enif_realloc(d->t_data, sz * sizeof(ERL_NIF_TERM));
    }

    if(data == NULL) {
        return 0;
    }

    d->t_data = data;
    d->t_size = sz;
    return 1;
}

// If we cannot grow the term stack return 0
static inline int
dec_add(Decoder* d, ERL_NIF_TERM value)
{
    if(dec_is_raw(d)) {
        // In raw mode just note it's not empty
        d->raw_empty = 0;
        return 1;
    }
    if(JIFFY_UNLIKELY(d->t_top == d->t_size) && !dec_reserve(d, 1)) {
        return 0;
    }
    d->t_data[d->t_top++] = value;
    return 1;
}

static inline int
dec_is_empty(Decoder* d)
{
    if(dec_is_raw(d)) {
        return d->raw_empty;
    }
    return d->st_top == 0 || d->st_data[d->st_top - 1].first == d->t_saved + d->t_top;
}

// Before yielding move terms to a tuples in a list on the heap (last one first)
static ERL_NIF_TERM
dec_save(Decoder* d, ERL_NIF_TERM saved)
{
    ERL_NIF_TERM tuple;
    size_t n;

    for(size_t i = 0; i < d->t_top; i += n) {
        n = d->t_top - i < TERMS_SAVE_MAX ? d->t_top - i : TERMS_SAVE_MAX;
        tuple = enif_make_tuple_from_array(d->env, d->t_data + i, n);
        saved = enif_make_list_cell(d->env, tuple, saved);
    }
    d->t_saved += d->t_top;
    d->t_top = 0;
    return saved;
}

// Restore the saved terms back. Return 0 if no memory left for them.
static int
dec_restore(Decoder* d, size_t first, ERL_NIF_TERM* saved)
{
    const ERL_NIF_TERM* tuple;
    ERL_NIF_TERM tail = *saved;
    ERL_NIF_TERM head;
    size_t n = 0;
    int arity;

    while(d->t_saved - n > first
            && enif_get_list_cell(d->env, tail, &head, &tail)
            && enif_get_tuple(d->env, head, &arity, &tuple)) {
        n += arity;
    }
    if(!dec_reserve(d, n)) {
        return 0;
    }
    memmove(d->t_data + n, d->t_data, d->t_top * sizeof(ERL_NIF_TERM));
    d->t_top += n;
    d->t_saved -= n;
    while(n > 0
            && enif_get_list_cell(d->env, *saved, &head, saved)
            && enif_get_tuple(d->env, head, &arity, &tuple)) {
        n -= arity;
        memcpy(d->t_data + n, tuple, arity * sizeof(ERL_NIF_TERM));
    }
    return 1;
}

// Get members of container popped last off the term stack
static inline ERL_NIF_TERM*
dec_members(Decoder* d, ERL_NIF_TERM* saved, size_t* len)
{
    size_t first = d->st_data[d->st_top].first;

    if(JIFFY_UNLIKELY(first < d->t_saved) && !dec_restore(d, first, saved)) {
        return NULL;
    }

    first -= d->t_saved;
    *len = d->t_top - first;
    d->t_top = first;
    return d->t_data + first;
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
        chrbuf = (char*) dec_new_binary(d, ulen, value);
        memcpy(chrbuf, &(d->p[st]), ulen);
        return 1;
    }

    hi = 0;
    lo = 0;

    ulen = (d->i - 1) - st - num_escapes;
    chrbuf = (char*) dec_new_binary(d, ulen, value);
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

    // integers < 2^64-1 don't need finish_decode called. Also handle
    // a corner case where fcc misses the overflow of 20 digits
    // starting with a 1
    uint64_t uval;
    if(jn.kind == FFC_JSON_NUM_KIND_INT64
            && (r.ptr - nstart < 20 || *nstart == '1')
            && ffc_from_chars_u64(nstart, r.ptr, 10, &uval).outcome == FFC_OUTCOME_OK) {
        *value = enif_make_uint64(d->env, uval);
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
        ERL_NIF_TERM arg, ERL_NIF_TERM val, ERL_NIF_TERM saved);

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
    if(d->t_data != d->t_small) {
        enif_free(d->t_data);
    }

    return ret;
}

ERL_NIF_TERM
decode_iter(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    jiffy_st* st = (jiffy_st*) enif_priv_data(env);
    void* res;

    if(!enif_get_resource(env, argv[1], st->res_dec, &res)) {
        return enif_make_badarg(env);
    }

    return dec_run(env, (Decoder*) res, argv[1], argv[0], argv[2], argv[3]);
}

// When decode is on the stack (before first yield) res is 0
static ERL_NIF_TERM
dec_run(ErlNifEnv* env, Decoder* d, ERL_NIF_TERM res, ERL_NIF_TERM arg,
        ERL_NIF_TERM val, ERL_NIF_TERM saved)
{
    ErlNifBinary bin;

    ERL_NIF_TERM trailer;
    ERL_NIF_TERM ret;
    ERL_NIF_TERM tmp_argv[4];
    ERL_NIF_TERM* members;

    size_t start;
    size_t bytes_processed = 0;
    size_t count;

    int state;

    if(!enif_inspect_binary(env, arg, &bin)) {
        return enif_make_badarg(env);
    }

    dec_init(d, env, arg, &bin);

    start = d->i;
    state = d->state;

    const size_t yt = yield_threshold(d->bytes_per_red);
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;

    while(d->i < bin.size) {
        bytes_processed = d->i - start;

        if(bytes_processed >= yt) {
            assert(enif_is_list(env, saved));

            d->state = state;
            saved = dec_save(d, saved);

            if(res == 0) {
                d = dec_to_resource(env, d, &res);
            }

            tmp_argv[0] = arg;
            tmp_argv[1] = res;
            tmp_argv[2] = val;
            tmp_argv[3] = saved;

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
                        state = st_key;
                        d->i++;
                        continue;
                    case '[':
                        dec_raw_in(d);
                        if(!dec_push(d, st_array)) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        d->i++;
                        continue;
                    case ']':
                        if(!dec_is_empty(d)) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        goto close_array;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
            got_value:
                // Got a value: the result, or a member of the container
                if(dec_top(d) == 0) {
                    state = st_done;
                } else if(dec_add(d, val)) {
                    state = st_comma;
                } else {
                    ret = dec_error(d, "insufficient_memory");
                    goto done;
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
                        if(!dec_add(d, val)) {
                            ret = dec_error(d, "insufficient_memory");
                            goto done;
                        }
                        state = st_colon;
                        break;
                    case '}':
                        if(!dec_is_empty(d)) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        goto close_object;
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
                    close_object:
                        if(dec_pop(d) != st_object) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            members = dec_members(d, &saved, &count);
                            if(members == NULL) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                            if(!make_object(env, members, count, &val,
                                    d->return_maps, d->dedupe_keys)) {
                                ret = dec_error(d, "internal_object_error");
                                goto done;
                            }
                        }
                        d->i++;
                        goto got_value;
                    case ']':
                    close_array:
                        if(dec_pop(d) != st_array) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            members = dec_members(d, &saved, &count);
                            if(members == NULL) {
                                ret = dec_error(d, "insufficient_memory");
                                goto done;
                            }
                            val = enif_make_list_from_array(env, members,
                                    (unsigned int) count);
                        }
                        d->i++;
                        goto got_value;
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
        ret = enif_make_tuple2(env, d->atoms->atom_partial, val);
    } else {
        ret = val;
    }

done:
    // Count the last token too
    bump_used_reds(env, d->i - start, d->bytes_per_red);

    return ret;
}
