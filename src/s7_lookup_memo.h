/* s7_lookup_memo.h - per-symbol slow-path lookup memo for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Memoizes the slow path of symbol lookup (reached when symbol_id differs from
 * the ids of the active lexical environments, e.g. free variables of closures
 * looked up through outer library environments). Entries are keyed by symbol
 * and starting let, and validated by the identity of the cached lets and their
 * let_slots head pointers. Prepending a binding (`varlet`, `let`, `define`)
 * changes a slot-list head and invalidates matching entries. let_id/symbol_ctr
 * and slot_symbol are deliberately not re-checked: safe-closure parameter
 * updates change let_id without changing the slot list, unrelated same-name
 * parameters bump symbol_ctr, and slot symbols are not mutated in place on
 * ordinary heap-allocated lets. Only heap-allocated lets and slots (in_heap)
 * are memoized: pooled wrapper lets/slots (wrap_let/wrap_slot, T_UNHEAP) recycle
 * the same let/slot addresses with a different slot symbol every few calls.
 *
 * The table is invalidated at the start of every GC (before any cell can be
 * swept and reused) and on slot-list mutations that do not change the head
 * pointer (`cutlet`). Invalidation is O(1): the table carries an epoch counter
 * that is bumped instead of memsetting the whole table, and every entry records
 * the epoch it was written in, so stale entries (including ones whose symbol or
 * let pointers have since been recycled by the sweep) can never be consulted.
 * The full memset only happens when the counter wraps. Can be disabled with
 * GF_LOOKUP_CACHE=0 (or off/false).
 */

#ifndef S7_LOOKUP_MEMO_H
#define S7_LOOKUP_MEMO_H

#ifdef __cplusplus
extern "C" {
#endif

#define S7_LOOKUP_MEMO_SIZE 4096
#define S7_LOOKUP_MEMO_MASK (S7_LOOKUP_MEMO_SIZE - 1)
/* Free variables referenced from nested lambdas/`do` loops (e.g. simplex's `a`)
 * typically live ~10 lets above the query let. With MAX_INNER=2 every such
 * lookup missed cacheability and re-scanned the chain on each access. */
#define S7_LOOKUP_MEMO_MAX_INNER 10

typedef struct s7_lookup_memo_entry {
  s7_pointer symbol;      /* key symbol (NULL when empty) */
  s7_pointer start_let;   /* query let at lookup entry */
  s7_pointer slot;        /* binding slot */
  s7_pointer head;        /* binding_let's let_slots when cached */
  s7_pointer inner_lets[S7_LOOKUP_MEMO_MAX_INNER + 1];   /* [0..ic-1] inner lets, [ic] = binding_let */
  s7_pointer inner_heads[S7_LOOKUP_MEMO_MAX_INNER];      /* let_slots of inner_lets[i] */
  int inner_count;        /* number of lets strictly between start_let and binding_let, or -1 */
  uint32_t epoch;         /* table epoch this entry was written in; 0 = never valid */
} s7_lookup_memo_entry;

typedef struct s7_lookup_memo_table {
  uint32_t epoch;         /* bumped to invalidate every entry in O(1); never 0 after init */
  s7_lookup_memo_entry entries[S7_LOOKUP_MEMO_SIZE];
} s7_lookup_memo_table;

void s7_lookup_memo_init(s7_scheme *sc);
void s7_lookup_memo_free(s7_scheme *sc);
void s7_lookup_memo_gc_clear(s7_scheme *sc);
void s7_lookup_memo_invalidate_let(s7_scheme *sc, s7_pointer let);

/* declared here so s7i_lookup_inline does not rely on include order on non-GCC compilers */
s7_pointer unbound_variable(s7_scheme *sc, s7_pointer sym);

static inline s7_pointer
s7i_lookup_memo_scan (const s7_pointer symbol, s7_pointer let, s7_lookup_memo_entry *e, const uint32_t epoch) {
  for (s7_pointer cur = let; cur; cur = let_outlet(cur)) {
    for (s7_pointer s = let_slots(cur); is_not_slot_end(s); s = next_slot(s)) {
      if (slot_symbol(s) == symbol) {
        s7_pointer val = slot_value(s);
        if (e) {
          int ic = 0;
          bool cacheable = in_heap(s); /* binding slot is not a pooled wrapper slot */
          for (s7_pointer c = let; c && (c != cur); c = let_outlet(c)) {
            if ((ic >= S7_LOOKUP_MEMO_MAX_INNER) || (!in_heap(c))) {cacheable = false; break;}
            e->inner_lets[ic] = c;
            e->inner_heads[ic] = let_slots(c);
            ic++;
          }
          if (cacheable && (in_heap(cur))) {
            e->inner_count = ic;
            e->start_let = let;
            e->slot = s;
            e->head = let_slots(cur);
            e->inner_lets[ic] = cur; /* binding_let */
            e->epoch = epoch;
            e->symbol = symbol; /* set key last */
          }
          else
            {
              e->symbol = NULL; /* do not leave an older entry for this key behind */
              e->epoch = 0;
            }
        }
        return(val);
      }
    }
  }
  return(NULL);
}

/* Memo lookup for the slow path (after symbol_id fast paths). Returns NULL on miss/unbound. */
static inline s7_pointer
s7i_lookup_from_memo (s7_scheme *sc, const s7_pointer symbol, s7_pointer let) {
  s7_lookup_memo_table *t = (s7_lookup_memo_table *)sc->lookup_memo_table;
  if (t) {
    const uintptr_t slot_idx = (((uintptr_t)symbol >> 5) ^ ((uintptr_t)let >> 4)) & S7_LOOKUP_MEMO_MASK;
    s7_lookup_memo_entry *e = &t->entries[slot_idx];
    if ((e->epoch == t->epoch) && (e->symbol == symbol) && (e->start_let == let)) {
      const int ic = e->inner_count;
      if (ic == 0) {
        if (let_slots(let) == e->head)
          return(slot_value(e->slot));
      }
      else if (ic > 0) {
        s7_pointer cur = let;
        int i = 0;
        while (i < ic) {
          if ((cur != e->inner_lets[i]) || (let_slots(cur) != e->inner_heads[i])) goto memo_scan;
          cur = let_outlet(cur);
          i++;
        }
        if ((cur == e->inner_lets[ic]) && (let_slots(cur) == e->head))
          return(slot_value(e->slot));
      }
    }
  memo_scan:
    return(s7i_lookup_memo_scan(symbol, let, e, t->epoch));
  }
  return(s7i_lookup_memo_scan(symbol, let, NULL, 0));
}

/* Full lookup body shared by inline_lookup_from and lookup (inlinable at call sites). */
static inline s7_pointer
s7i_lookup_inline (s7_scheme *sc, const s7_pointer symbol, s7_pointer let) {
  if (let_id(let) == symbol_id(symbol))
    return(local_value(symbol));
  if (let_id(let) > symbol_id(symbol))
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
        return(local_value(symbol));
    }
  {
    /* Free variables of enclosing closures/loops usually sit 1-2 lets above the
     * current one: a short inline slot walk finds them without touching the memo
     * hash table. Deeper environments resume from cur (already-visited lets skipped). */
    s7_pointer cur = let;
    for (int d = 0; d < 2 && cur; d++)
      {
        for (s7_pointer slot = let_slots(cur); is_not_slot_end(slot); slot = next_slot(slot))
          if (slot_symbol(slot) == symbol)
            return(slot_value(slot));
        cur = let_outlet(cur);
      }
    if (cur) /* if cur is NULL the 2-step walk already exhausted the outlet chain */
      {
        const s7_pointer val = s7i_lookup_from_memo(sc, symbol, cur);
        if (val) return(val);
      }
  }
  if (is_slot(global_slot(symbol)))
    return(global_value(symbol));
#if WITH_GCC && ((!__cplusplus) || (!__clang__))
  return(NULL);
#else
  return(unbound_variable(sc, symbol));
#endif
}

#ifdef __cplusplus
}
#endif

#endif /* S7_LOOKUP_MEMO_H */
