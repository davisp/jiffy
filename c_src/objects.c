// This file is part of Jiffy released under the MIT license.
// See the LICENSE file for more information.

#include <assert.h>
#include <string.h>

#include "erl_nif.h"
#include "jiffy.h"

// Must match MAP_SMALL_MAP_LIMIT in OTP's erts/emulator/beam/erl_map.h.
// enif_make_map_from_arrays correctly rejects duplicate keys for
// flatmaps but not for hashmaps (see OTP issue #10975); we rely on
// detecting when we can skip deduplicating based on the small map
// size limit.
#define JIFFY_MAP_SMALL_MAP_LIMIT 32

// Limit up to when we'll allocate the hash table on the stack.
// Must be a power of 2, since we're using a bitmask. Also, we want
// to stay well below 4KB on the stack.
#define HT_STACK_SLOTS 128

typedef struct {
    ERL_NIF_TERM key;
    int used;
} ht_slot;

// We're using masks, so get the next power of 2 starting with 16.
static size_t
ht_size_power_of_2(size_t count)
{
    size_t p = 16;
    size_t target = count * 2;
    while(p < target) {
        p <<= 1;
    }
    return p;
}

// Insert key into table. Returns 1 if inserted, 0 if duplicate.
static inline int
ht_insert(ht_slot* table, size_t mask, ERL_NIF_TERM key, ErlNifUInt64 salt)
{
    ErlNifUInt64 h = enif_hash(ERL_NIF_INTERNAL_HASH, key, salt);
    size_t idx = (size_t)h & mask;
    while(table[idx].used) {
        if(enif_compare(table[idx].key, key) == 0) {
            return 0;
        }
        idx = (idx + 1) & mask;
    }
    table[idx].key = key;
    table[idx].used = 1;
    return 1;
}

static inline ErlNifUInt64
get_object_salt(ErlNifUInt64* salt_cache, int* has_salt)
{
    if(salt_cache != NULL && has_salt != NULL) {
        if(!(*has_salt)) {
            *salt_cache = (ErlNifUInt64) enif_monotonic_time(ERL_NIF_NSEC);
            *has_salt = 1;
        }
        return *salt_cache;
    }
    return (ErlNifUInt64) enif_monotonic_time(ERL_NIF_NSEC);
}

static int
make_map_from_arrays(ErlNifEnv* env, ERL_NIF_TERM* keys, ERL_NIF_TERM* vals,
        size_t count, ERL_NIF_TERM* out,
        ErlNifUInt64* salt_cache, int* has_salt)
{
    ERL_NIF_TERM ret;
    int rv;

    if(count == 0) {
        *out = enif_make_new_map(env);
        return 1;
    }

    // With OTP issue #10975 we know enif_make_map_from_arrays rejects
    // duplicate keys for small maps (<= 32 keys), so we can pass our
    // contiguous TermArena slices directly in place without deduping first.
    if(count <= JIFFY_MAP_SMALL_MAP_LIMIT) {
        if(enif_make_map_from_arrays(env, keys, vals, count, &ret)) {
            *out = ret;
            return 1;
        }
        // Found dups: fall through, dedup in place, and try again.
    }

    // Build a hash table for dedup. Walk arrays from the back so the
    // last JSON value for each key is seen first (last-write-wins).
    // Because unique <= (count - j) at every step, count - unique >= j,
    // so writing to [count - unique] never overwrites uninspected [0..j-1].
    size_t ht_size = ht_size_power_of_2(count);
    ht_slot stack_table[HT_STACK_SLOTS];
    ht_slot* table = (ht_size <= HT_STACK_SLOTS)
        ? stack_table
        : (ht_slot*) enif_alloc(ht_size * sizeof(ht_slot));
    if(JIFFY_UNLIKELY(table == NULL)) {
        return 0;
    }
    memset(table, 0, ht_size * sizeof(ht_slot));
    size_t mask = ht_size - 1;
    ErlNifUInt64 salt = get_object_salt(salt_cache, has_salt);

    size_t unique = 0;
    size_t j = count;
    while(j > 0) {
        j--;
        if(ht_insert(table, mask, keys[j], salt)) {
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
    (void)rv;

    *out = ret;
    return 1;
}

// Build an EJSON proplist {[{key, val}, ...]} directly in place from
// contiguous forward-ordered keys[0..count-1] and vals[0..count-1].
// When dedupe_keys is set, only the last occurrence of each key is kept
// (last-write-wins).
static int
make_proplist_from_arrays(ErlNifEnv* env, ERL_NIF_TERM* keys, ERL_NIF_TERM* vals,
        size_t count, ERL_NIF_TERM* out, int dedupe_keys,
        ErlNifUInt64* salt_cache, int* has_salt)
{
    if(count == 0) {
        *out = enif_make_tuple1(env, enif_make_list(env, 0));
        return 1;
    }

    if(!dedupe_keys || count == 1) {
        for(size_t i = 0; i < count; i++) {
            vals[i] = enif_make_tuple2(env, keys[i], vals[i]);
        }
        ERL_NIF_TERM list = enif_make_list_from_array(
            env, vals, (unsigned int)count);
        *out = enif_make_tuple1(env, list);
        return 1;
    }

    size_t ht_size = ht_size_power_of_2(count);
    ht_slot stack_table[HT_STACK_SLOTS];
    ht_slot* table = (ht_size <= HT_STACK_SLOTS)
        ? stack_table
        : (ht_slot*) enif_alloc(ht_size * sizeof(ht_slot));
    if(JIFFY_UNLIKELY(table == NULL)) {
        return 0;
    }
    memset(table, 0, ht_size * sizeof(ht_slot));
    size_t mask = ht_size - 1;
    ErlNifUInt64 salt = get_object_salt(salt_cache, has_salt);

    size_t unique = 0;
    size_t j = count;
    while(j > 0) {
        j--;
        if(ht_insert(table, mask, keys[j], salt)) {
            unique++;
            vals[count - unique] = enif_make_tuple2(env, keys[j], vals[j]);
        }
    }

    if(table != stack_table) {
        enif_free(table);
    }

    ERL_NIF_TERM list = enif_make_list_from_array(
        env, vals + count - unique, (unsigned int)unique);
    *out = enif_make_tuple1(env, list);
    return 1;
}

int
make_object_from_arrays(ErlNifEnv* env, ERL_NIF_TERM* keys, ERL_NIF_TERM* vals,
        size_t count, ERL_NIF_TERM* out, int ret_map, int dedupe_keys,
        ErlNifUInt64* salt_cache, int* has_salt)
{
    if(ret_map) {
        return make_map_from_arrays(env, keys, vals, count, out,
            salt_cache, has_salt);
    } else {
        return make_proplist_from_arrays(env, keys, vals, count, out,
            dedupe_keys, salt_cache, has_salt);
    }
}
