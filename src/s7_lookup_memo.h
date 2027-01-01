/* s7_lookup_memo.h - per-symbol slow-path lookup memo for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Memoizes the slow path of symbol lookup (reached when symbol_id differs from
 * the ids of the active lexical environments, e.g. free variables of closures
 * looked up through outer library environments). Entries are keyed by symbol
 * and starting let, and validated by the identity of the cached lets, their
 * let_slots head pointers, and the slot symbol. Prepending a binding (`varlet`,
 * `let`, `define`) changes a slot-list head and invalidates matching entries.
 * let_id/symbol_ctr are deliberately not checked: safe-closure parameter
 * updates change let_id without changing the slot list, and unrelated same-name
 * lambda parameters bump symbol_ctr.
 *
 * The table is cleared at the start of every GC (before any cell can be swept
 * and reused) and on slot-list mutations that do not change the head pointer
 * (`cutlet`). Can be disabled with GF_LOOKUP_CACHE=0 (or off/false).
 */

#ifndef S7_LOOKUP_MEMO_H
#define S7_LOOKUP_MEMO_H

#ifdef __cplusplus
extern "C" {
#endif

#define S7_LOOKUP_MEMO_SIZE 8192
#define S7_LOOKUP_MEMO_MASK (S7_LOOKUP_MEMO_SIZE - 1)
#define S7_LOOKUP_MEMO_MAX_INNER 4

typedef struct s7_lookup_memo_entry {
  s7_pointer symbol;      /* key symbol (NULL when empty) */
  s7_pointer start_let;   /* query let at lookup entry */
  s7_pointer binding_let; /* let where symbol was found */
  s7_pointer slot;        /* binding slot */
  s7_pointer head;        /* binding_let's let_slots when cached */
  int inner_count;        /* number of lets strictly between start_let and binding_let, or -1 */
  s7_pointer inner_lets[S7_LOOKUP_MEMO_MAX_INNER];
  s7_pointer inner_heads[S7_LOOKUP_MEMO_MAX_INNER];
} s7_lookup_memo_entry;

typedef struct s7_lookup_memo_table {
  s7_lookup_memo_entry entries[S7_LOOKUP_MEMO_SIZE];
  bool enabled;
} s7_lookup_memo_table;

void s7_lookup_memo_init(s7_scheme *sc);
void s7_lookup_memo_free(s7_scheme *sc);
void s7_lookup_memo_gc_clear(s7_scheme *sc);
void s7_lookup_memo_invalidate_let(s7_scheme *sc, s7_pointer let);

/* declared here so s7i_lookup_inline does not rely on include order on non-GCC compilers */
s7_pointer unbound_variable(s7_scheme *sc, s7_pointer sym);

static inline s7_pointer
s7i_lookup_memo_scan (const s7_pointer symbol, s7_pointer let, s7_lookup_memo_entry *e) {
  for (s7_pointer cur = let; cur; cur = let_outlet(cur)) {
    for (s7_pointer s = let_slots(cur); is_not_slot_end(s); s = next_slot(s)) {
      if (slot_symbol(s) == symbol) {
        s7_pointer val = slot_value(s);
        if (e) {
          int ic = 0;
          for (s7_pointer c = let; c && (c != cur); c = let_outlet(c)) {
            if (ic >= S7_LOOKUP_MEMO_MAX_INNER) {ic = -1; break;}
            e->inner_lets[ic] = c;
            e->inner_heads[ic] = let_slots(c);
            ic++;
          }
          e->inner_count = ic;
          e->start_let = let;
          e->binding_let = cur;
          e->head = let_slots(cur);
          e->slot = s;
          e->symbol = symbol; /* set key last */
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
  if ((t) && (t->enabled)) {
    const uintptr_t slot_idx = (((uintptr_t)symbol >> 4) ^ ((uintptr_t)let >> 5)) & S7_LOOKUP_MEMO_MASK;
    s7_lookup_memo_entry *e = &t->entries[slot_idx];
    if ((e->symbol == symbol) && (e->start_let == let)) {
      s7_pointer cached_let = e->binding_let;
      int ic = e->inner_count;
      if (ic == 0) {
        if ((let == cached_let) &&
            (let_slots(cached_let) == e->head) &&
            (slot_symbol(e->slot) == symbol))
          return(slot_value(e->slot));
      }
      else if ((ic > 0) && (let_slots(cached_let) == e->head)) {
        /* On cache hit only the (at most MAX_INNER) inner lets are re-checked. */
        s7_pointer cur = let;
        int i = 0;
        while (i < ic) {
          if ((cur != e->inner_lets[i]) || (let_slots(cur) != e->inner_heads[i])) goto memo_scan;
          cur = let_outlet(cur);
          i++;
        }
        if ((cur == cached_let) && (slot_symbol(e->slot) == symbol))
          return(slot_value(e->slot));
      }
    }
  memo_scan:
    return(s7i_lookup_memo_scan(symbol, let, e));
  }
  return(s7i_lookup_memo_scan(symbol, let, NULL));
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
    s7_pointer val = s7i_lookup_from_memo(sc, symbol, let);
    if (val) return(val);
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
