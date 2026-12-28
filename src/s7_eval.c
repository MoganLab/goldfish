/* s7_eval.c - AST predicates for eval syntax analysis (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_eval.h"

bool is_fxable(s7_scheme *sc, s7_pointer expr);

bool tree_has_definer_or_binder(s7_scheme *sc, s7_pointer tree)
{
  for (s7_pointer p = tree; is_pair(p); p = cdr(p))
    if (tree_has_definer_or_binder(sc, car(p)))
      return(true);
  return((is_symbol(tree)) &&
	 (is_definer_or_binder(tree)));
}

bool is_undefined_feed_to(s7_scheme *sc, const s7_pointer sym)
{
  return((sym == sc->feed_to_symbol) &&
	 ((symbol_ctr(sc->feed_to_symbol) == 0) || (s7_symbol_value(sc, sc->feed_to_symbol) == sc->undefined)));
}

bool is_all_fxable(s7_scheme *sc, s7_pointer exprs)
{
  for (s7_pointer p = exprs; is_pair(p); p = cdr(p))
    if (!is_fxable(sc, car(p)))
      return(false);
  return(true);
}
