/* s7_lookup_memo.c - per-symbol slow-path lookup memo lifecycle
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#include "s7_internal.h"
#include "s7_lookup_memo.h"

void
s7_lookup_memo_init(s7_scheme *sc)
{
  const char *env = getenv("GF_LOOKUP_CACHE");
  if (env && ((env[0] == '0' && env[1] == '\0') || strcmp(env, "off") == 0 || strcmp(env, "false") == 0)) {
    sc->lookup_memo_table = NULL;
    return;
  }
  sc->lookup_memo_table = calloc(1, sizeof(s7_lookup_memo_table));
  if (sc->lookup_memo_table)
    ((s7_lookup_memo_table *)sc->lookup_memo_table)->epoch = 1; /* 0 marks "never written" entries */
}

void
s7_lookup_memo_free(s7_scheme *sc)
{
  if (sc->lookup_memo_table) {
    free(sc->lookup_memo_table);
    sc->lookup_memo_table = NULL;
  }
}

void
s7_lookup_memo_gc_clear(s7_scheme *sc)
{
  s7_lookup_memo_table *t = (s7_lookup_memo_table *)sc->lookup_memo_table;
  if (!t) return;
  /* O(1) invalidation: entries are stamped with the epoch they were written in,
   * so bumping the counter retires the whole table without touching 4096 entries
   * (previously a ~327KB memset on every GC). The memset is only needed when the
   * counter wraps, since epoch 0 means "never valid". */
  t->epoch++;
  if (t->epoch == 0)
    {
      memset(t->entries, 0, sizeof(t->entries));
      t->epoch = 1;
    }
}

void
s7_lookup_memo_invalidate_let(s7_scheme *sc, s7_pointer let)
{
  (void)let;
  s7_lookup_memo_gc_clear(sc);
}
