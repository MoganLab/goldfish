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
  s7_lookup_memo_table *t = (s7_lookup_memo_table *)calloc(1, sizeof(s7_lookup_memo_table));
  if (!t) {
    sc->lookup_memo_table = NULL;
    return;
  }
  t->enabled = true;
  const char *env = getenv("GF_LOOKUP_CACHE");
  if (env) {
    if ((env[0] == '0' && env[1] == '\0') || strcmp(env, "off") == 0 || strcmp(env, "false") == 0)
      t->enabled = false;
  }
  sc->lookup_memo_table = t;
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
  memset(t->entries, 0, sizeof(t->entries));
}

void
s7_lookup_memo_invalidate_let(s7_scheme *sc, s7_pointer let)
{
  /* cutlet splices slot links without changing the slot-list head pointer;
   * conservatively clear the table (cutlet is rare). */
  (void)let;
  s7_lookup_memo_gc_clear(sc);
}
