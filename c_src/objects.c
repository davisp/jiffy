// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#include <assert.h>
#include <string.h>

#include "erl_nif.h"

// Must match MAP_SMALL_MAP_LIMIT in OTP's erts/emulator/beam/erl_map.h.
#define JIFFY_MAP_SMALL_MAP_LIMIT 32
// Limit up to when we'll allocate the hash table on the stack.
// Must be a power of 2, since we're using a bitmask. Also, we want
// to stay well below 4KB on the stack. That can be checked wit
// something like:
//  clang -O3 -S -fverbose-asm c_src/objects.c -I$(erlnif_include) -Ic_src && grep rsp objects.s
//    subq    $2680, %rsp
//
#define HT_STACK_SLOTS 128

typedef struct {
    ERL_NIF_TERM key;
    unsigned int hash;
} ht_slot;

// We're using masks, so get the next power of 2 starting with 16.
static unsigned int
ht_size_power_of_2(unsigned int count)
{
    unsigned int p = 16;
    unsigned int target = count * 2;
    while(p < target) {
        p <<= 1;
    }
    return p;
}

// Insert key into table. Returns 1 if inserted, 0 if duplicate. For the salt
// pass the monotonic nanosecond time or something like that.
static inline int
ht_insert(ErlNifEnv* env, ht_slot* table, unsigned int mask,  ERL_NIF_TERM key, ErlNifUInt64 salt)
{
    ErlNifBinary bin;
    unsigned int h = (unsigned int) salt;

    if(mask < HT_STACK_SLOTS && enif_inspect_binary(env, key, &bin) && bin.size <= 16) {
        // For small keys and small tables use a simpler FNV
        // hash. Shift per byte to mix higher bits into the table
        for(size_t i = 0; i < bin.size; i++) {
            h = (h ^ bin.data[i]) * 16777619;
            h ^= h >> 15;
        }
    } else {
        h = (unsigned int) enif_hash(ERL_NIF_INTERNAL_HASH, key, salt);
    }

    h |= 0x80000000;
    unsigned int idx = h & mask;
    while(table[idx].hash) {
        if(table[idx].hash == h && enif_compare(table[idx].key, key) == 0) {
            return 0;
        }
        idx = (idx + 1) & mask;
    }
    table[idx].key = key;
    table[idx].hash = h;
    return 1;
}


// Erlang/OTP sort keys for small maps but that's kinda slow (the
// comparison is). So we'll give a boost by presorting them a bit.  We
// just look at their first 8 bytes. If the first 4 keys are ordered
// we also skip this exercise altogether.
static void
presort_keys(ErlNifEnv* env, ERL_NIF_TERM* keys, ERL_NIF_TERM* vals,
    unsigned int count)
{
    ErlNifUInt64 prefixes[JIFFY_MAP_SMALL_MAP_LIMIT];
    ErlNifBinary bin;
    int in_order = 1;

    for(unsigned int i = 0; i < count; i++) {
        ERL_NIF_TERM key = keys[i];
        ERL_NIF_TERM val = vals[i];
        ErlNifUInt64 prefix = 0;
        unsigned int j;

        if(!enif_inspect_binary(env, key, &bin)) {
            return;
        }
        for(j = 0; j < 8; j++) {
            prefix = (prefix << 8) | (j < bin.size ? bin.data[j] : 0);
        }
        for(j = i; j > 0 && prefix < prefixes[j - 1]; j--) {
            prefixes[j] = prefixes[j - 1];
            keys[j] = keys[j - 1];
            vals[j] = vals[j - 1];
            in_order = 0;
        }
        prefixes[j] = prefix;
        keys[j] = key;
        vals[j] = val;

        if(i == 3 && in_order) {
            return;
        }
    }
}


static int
make_map(ErlNifEnv* env, ERL_NIF_TERM* pairs, size_t len, ERL_NIF_TERM* out)
{
    ERL_NIF_TERM ret;
    int rv;

    assert((len % 2) == 0 && "Unbalanced object pairs.");
    unsigned int count = (unsigned int) (len / 2);

    if(count == 0) {
        *out = enif_make_new_map(env);
        return 1;
    }

    // Stack allocation is a pointer bump. If we don't initialize and use
    // it, it should not be a performance hit. Using alloca is another
    // option, but that one is non-standard so avoid it for now.
    ERL_NIF_TERM small_keys[JIFFY_MAP_SMALL_MAP_LIMIT];
    ERL_NIF_TERM* keys = (count <= JIFFY_MAP_SMALL_MAP_LIMIT)
        ? small_keys
        : (ERL_NIF_TERM*) enif_alloc(count * sizeof(ERL_NIF_TERM));
    if(keys == NULL) {
        return 0;
    }
    // vals move down to start of pairs
    ERL_NIF_TERM* vals = pairs;

    for(unsigned int i = 0; i < count; i++) {
        keys[i] = pairs[2 * i];
        vals[i] = pairs[2 * i + 1];
    }

    if(count <= JIFFY_MAP_SMALL_MAP_LIMIT) {
        // Maps with up to 5 keys gain nothing
        if(count > 5) {
            presort_keys(env, keys, vals, count);
        }
        rv = enif_make_map_from_arrays(env, keys, vals, count, &ret);
    } else {
        // Before the fix for OTP issue #10975 the VM doesn't reject duplicate
        // keys in large maps, it drops them and may return a broken map
        size_t size;
        rv = enif_make_map_from_arrays(env, keys, vals, count, &ret)
            && enif_get_map_size(env, ret, &size) && size == count;
    }
    if(rv) {
        *out = ret;
        goto done;
    }
    // Found dups: fall through, dedup, and try again.

    // Build a hash table for dedup. Walk arrays from the back so the
    // last JSON value for each key is seen first (last-write-wins).
    unsigned int ht_size = ht_size_power_of_2(count);
    ht_slot stack_table[HT_STACK_SLOTS];
    ht_slot* table = (ht_size <= HT_STACK_SLOTS)
        ? stack_table
        : (ht_slot*) enif_alloc(ht_size * sizeof(ht_slot));
    if(table == NULL) {
        goto done;
    }
    memset(table, 0, ht_size * sizeof(ht_slot));
    unsigned int mask = ht_size - 1;
    ErlNifUInt64 salt = (ErlNifUInt64) enif_monotonic_time(ERL_NIF_NSEC);

    unsigned int unique = 0;
    for(int j = (int)count - 1; j >= 0; j--) {
        if(ht_insert(env, table, mask, keys[j], salt)) {
            unique++;
            keys[count - unique] = keys[j];
            vals[count - unique] = vals[j];
        }
    }

    if(table != stack_table) {
        enif_free(table);
    }

    rv = enif_make_map_from_arrays(env,
        keys + count - unique,
        vals + count - unique,
        unique, &ret);
    assert(rv && "enif_make_map_from_arrays failed after dedup");
    *out = ret;

done:
    if(keys != small_keys) {
        enif_free(keys);
    }
    return rv;
}


// Build an EJSON proplist {[{key, val}, ...]} from the interleaved pairs
//
// When dedupe_keys is set, only the last occurrence of each key is kept
// (last-wins).
//
static int
make_proplist(ErlNifEnv* env, ERL_NIF_TERM* pairs, size_t len,
    ERL_NIF_TERM* out, int dedupe_keys)
{
    ERL_NIF_TERM key;
    ERL_NIF_TERM val;

    assert((len % 2) == 0 && "Unbalanced object pairs.");
    unsigned int count = (unsigned int) (len / 2);

    if(count == 0) {
        *out = enif_make_tuple1(env, enif_make_list(env, 0));
        return 1;
    }

    ht_slot stack_table[HT_STACK_SLOTS];
    ht_slot* table = NULL;
    unsigned int mask = 0;
    ErlNifUInt64 salt = 0;

    dedupe_keys = dedupe_keys && count > 1;

    if(dedupe_keys) {
        unsigned int ht_size = ht_size_power_of_2(count);
        table = (ht_size <= HT_STACK_SLOTS)
            ? stack_table
            : (ht_slot*) enif_alloc(ht_size * sizeof(ht_slot));
        if(table == NULL) {
            return 0;
        }
        memset(table, 0, ht_size * sizeof(ht_slot));
        mask = ht_size - 1;
        // Readig the time is kinda expensive, relatively speakding,
        // so for small tables use the table address as the salt
        salt = (table == stack_table)
            ? (size_t) table
            : (ErlNifUInt64) enif_monotonic_time(ERL_NIF_NSEC);
    }

    // Go in reverse: so last value of duplictes keys wins
    size_t first = len;
    for(unsigned int i = count; i-- > 0;) {
        key = pairs[2 * i];
        val = pairs[2 * i + 1];
        if(!dedupe_keys || ht_insert(env, table, mask, key, salt)) {
            pairs[--first] = enif_make_tuple2(env, key, val);
        }
    }

    if(dedupe_keys && table != stack_table) {
        enif_free(table);
    }

    ERL_NIF_TERM list = enif_make_list_from_array(env, pairs + first,
        (unsigned int) (len - first));

    *out = enif_make_tuple1(env, list);
    return 1;
}


int
make_object(ErlNifEnv* env, ERL_NIF_TERM* pairs, size_t len,
    ERL_NIF_TERM* out, int ret_map, int dedupe_keys)
{
    if(ret_map) {
        return make_map(env, pairs, len, out);
    } else {
        return make_proplist(env, pairs, len, out, dedupe_keys);
    }
}
