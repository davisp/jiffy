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
    char*           st_data;
    size_t          st_size;
    size_t          st_top;

    size_t          max_depth;
    size_t          raw_depth;  // raw container depth
    size_t          raw_start;  // raw container offset in input
    int             raw_empty;  // raw container is empty

    char            st_small[STACK_SIZE_INC];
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
    d->st_size = STACK_SIZE_INC;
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
    size_t new_sz = d->st_size + STACK_SIZE_INC;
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
dec_pop(Decoder* d) {
    if(d->st_top > 0) {
        return d->st_data[--d->st_top];
    }

    return st_invalid;
}

static void
dec_pop_assert(Decoder* d, char val)
{
    char current = dec_pop(d);
    assert(current == val && "popped invalid container.");
    (void)current;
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

static inline ERL_NIF_TERM
dec_add(Decoder* d, ERL_NIF_TERM value, ERL_NIF_TERM members)
{
    if(dec_is_raw(d)) {
        // In raw mode just note it's not empty
        d->raw_empty = 0;
        return members;
    }
    return enif_make_list_cell(d->env, value, members);
}

static inline int
dec_is_empty(Decoder* d, ERL_NIF_TERM members)
{
    if(dec_is_raw(d)) {
        return d->raw_empty;
    }
    return enif_is_empty_list(d->env, members);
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

static inline int
dec_is_digit(unsigned char c)
{
    return (unsigned int)(c - '0') <= 9;
}

static inline int
dec_is_int_delim(unsigned char c)
{
    return c == ',' || c == '}' || c == ']' ||
           c == ' ' || c == '\n' || c == '\r' || c == '\t';
}

// Validate RFC 8259 JSON number grammar in raw mode without float conversion:
//   -? (0 | [1-9][0-9]*) (\.[0-9]+)? ([eE][+-]?[0-9]+)?
static inline int
dec_validate_raw_number(const unsigned char* p, size_t len, size_t start,
        size_t* out_end)
{
    size_t i = start;

    if(i < len && p[i] == '-') {
        i++;
    }
    if(i == len || !dec_is_digit(p[i])) {
        *out_end = i;
        return 0;
    }
    if(p[i] == '0') {
        if(i + 1 < len && dec_is_digit(p[i + 1])) {
            *out_end = i;
            return 0;
        }
        i++;
    } else {
        do { i++; } while(i < len && dec_is_digit(p[i]));
    }
    if(i < len && p[i] == '.') {
        i++;
        if(i == len || !dec_is_digit(p[i])) {
            *out_end = i;
            return 0;
        }
        do { i++; } while(i < len && dec_is_digit(p[i]));
    }
    if(i < len && (p[i] == 'e' || p[i] == 'E')) {
        i++;
        if(i < len && (p[i] == '+' || p[i] == '-')) {
            i++;
        }
        if(i == len || !dec_is_digit(p[i])) {
            *out_end = i;
            return 0;
        }
        do { i++; } while(i < len && dec_is_digit(p[i]));
    }
    *out_end = i;
    return 1;
}

// In raw mode the number is only validated and value is not set
static int
dec_number(Decoder* d, ERL_NIF_TERM* value)
{
    const unsigned char* JIFFY_RESTRICT p = d->p;
    const size_t len = d->len;
    const size_t start = d->i;
    size_t idx = start;
    uint64_t neg = 0;
    const char* nstart;
    const char* nend_max;
    ffc_json_number jn;
    ffc_result r;

    if(dec_is_raw(d)) {
        return dec_validate_raw_number(p, len, start, &d->i);
    }

    if(idx < len && p[idx] == '-') {
        neg = 1;
        idx++;
    }
    if(idx < len) {
        if(p[idx] == '0') {
            idx++;
            if(idx == len || dec_is_int_delim(p[idx])) {
                d->i = idx;
                *value = enif_make_int64(d->env, 0);
                return 1;
            }
        } else if((unsigned int)(p[idx] - '1') <= 8) {
            uint64_t acc = (uint64_t)(p[idx] - '0');
            size_t fast_end;
            idx++;
            fast_end = (len - idx > 17) ? (idx + 17) : len;
            while(idx < fast_end) {
                unsigned int dval = (unsigned int)(p[idx] - '0');
                if(dval > 9) {
                    goto check_delim;
                }
                acc = acc * 10 + dval;
                idx++;
            }
            if(JIFFY_UNLIKELY(idx < len && dec_is_digit(p[idx]))) {
                acc = acc * 10 + (uint64_t)(p[idx] - '0');
                idx++;
                if(acc > 9223372036854775807ULL + neg) {
                    goto slow_path;
                }
            }
check_delim:
            if(idx == len || dec_is_int_delim(p[idx])) {
                int64_t sval = neg ? (int64_t)(~acc + 1ULL) : (int64_t)acc;
                d->i = idx;
                *value = enif_make_int64(d->env, sval);
                return 1;
            }
        }
    }

slow_path:
    // ffc validates, parses, and picks int-vs-double in a single call
    nstart = (const char*)&p[start];
    nend_max = (const char*)&p[len];
    r = ffc_parse_json_number(nstart, nend_max, &jn);

    // After parsing r.ptr point to where parsing stops:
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

static ERL_NIF_TERM
make_empty_object(ErlNifEnv* env, int ret_map)
{
    if(ret_map) {
        return enif_make_new_map(env);
    }

    return enif_make_tuple1(env, enif_make_list(env, 0));
}

static inline ERL_NIF_TERM
make_array(ErlNifEnv* env, ERL_NIF_TERM list)
{
    ERL_NIF_TERM ret;

    // We accumulated in reverse so we can use this handy-dandy call
    if(!enif_make_reverse_list(env, list, &ret)) {
        return enif_make_list(env, 0);
    }

    return ret;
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
        ERL_NIF_TERM arg, ERL_NIF_TERM val, ERL_NIF_TERM objs,
        ERL_NIF_TERM curr);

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

    ret = dec_run(env, d, 0, argv[0], st->atom_error,
            enif_make_list(env, 0), enif_make_list(env, 0));

    if(d->st_data != d->st_small) {
        enif_free(d->st_data);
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

    return dec_run(env, (Decoder*) res, argv[1], argv[0],
            argv[2], argv[3], argv[4]);
}

// When decode is on the stack (before first yield) res is 0
static ERL_NIF_TERM
dec_run(ErlNifEnv* env, Decoder* d, ERL_NIF_TERM res, ERL_NIF_TERM arg,
        ERL_NIF_TERM val, ERL_NIF_TERM objs, ERL_NIF_TERM curr)
{
    ErlNifBinary bin;

    ERL_NIF_TERM trailer;
    ERL_NIF_TERM ret;
    ERL_NIF_TERM tmp_argv[5];

    size_t start;
    size_t bytes_processed = 0;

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
            assert(enif_is_list(env, objs));
            assert(enif_is_list(env, curr));

            d->state = state;

            if(res == 0) {
                d = dec_to_resource(env, d, &res);
            }

            tmp_argv[0] = arg;
            tmp_argv[1] = res;
            tmp_argv[2] = val;
            tmp_argv[3] = objs;
            tmp_argv[4] = curr;

            bump_used_reds(env, bytes_processed, d->bytes_per_red);

            return enif_schedule_nif(
                    env,
                    "nif_decode_iter",
                    0,
                    decode_iter,
                    5,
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
                            objs = enif_make_list_cell(env, curr, objs);
                            curr = enif_make_list(env, 0);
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
                            objs = enif_make_list_cell(env, curr, objs);
                            curr = enif_make_list(env, 0);
                        }
                        d->i++;
                        continue;
                    case ']':
                        if(!dec_is_empty(d, curr)) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_pop(d) != st_array) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            val = curr; // curr is []
                            if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                                ret = dec_error(d, "internal_error");
                                goto done;
                            }
                        }
                        d->i++;
                        break;
                    default:
                        ret = dec_error(d, "invalid_json");
                        goto done;
                }
                // Got a value: the result, or a member of the container
                if(dec_top(d) == 0) {
                    state = st_done;
                } else {
                    state = st_comma;
                    curr = dec_add(d, val, curr);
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
                        state = st_colon;
                        curr = dec_add(d, val, curr);
                        break;
                    case '}':
                        if(!dec_is_empty(d, curr)) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        dec_pop_assert(d, st_object);
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            val = make_empty_object(env, d->return_maps);
                            if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                                ret = dec_error(d, "internal_error");
                                goto done;
                            }
                        }
                        if(dec_top(d) == 0) {
                            state = st_done;
                        } else {
                            state = st_comma;
                            curr = dec_add(d, val, curr);
                        }
                        d->i++;
                        break;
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
                            if(!make_object(env, curr, &val,
                                    d->return_maps, d->dedupe_keys)) {
                                ret = dec_error(d, "internal_object_error");
                                goto done;
                            }
                            if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                                ret = dec_error(d, "internal_error");
                                goto done;
                            }
                        }
                        if(dec_top(d) > 0) {
                            state = st_comma;
                            curr = dec_add(d, val, curr);
                        } else {
                            state = st_done;
                        }
                        d->i++;
                        break;
                    case ']':
                        if(dec_pop(d) != st_array) {
                            ret = dec_error(d, "invalid_json");
                            goto done;
                        }
                        if(dec_is_raw(d)) {
                            dec_raw_out(d, &val);
                        } else {
                            val = make_array(env, curr);
                            if(!enif_get_list_cell(env, objs, &curr, &objs)) {
                                ret = dec_error(d, "internal_error");
                                goto done;
                            }
                        }
                        if(dec_top(d) > 0) {
                            state = st_comma;
                            curr = dec_add(d, val, curr);
                        } else {
                            state = st_done;
                        }
                        d->i++;
                        break;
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
