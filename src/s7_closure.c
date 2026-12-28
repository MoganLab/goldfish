/* s7_closure.c - closure optimization helpers (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_closure.h"

bool tree_has_escaper(s7_scheme *sc, s7_pointer tree, s7_pointer cc)
{
  if (is_pair(tree))
    {
      if (is_escaper(car(tree))) return(true);
      if ((is_pair(car(tree))) && (tree_has_escaper(sc, car(tree), cc))) return(true);
      for (s7_pointer p = cdr(tree); is_pair(p); p = cdr(p))
	{
	  if (car(p) == cc) return(true);
	  if ((is_pair(car(p))) && (tree_has_escaper(sc, car(p), cc))) return(true);
	}}
  else
    if (tree == cc) return(true);
  return(false);
}

bool is_ok_lambda(s7_scheme *sc, s7_pointer arg2)
{
  return((is_pair(arg2)) &&
	 (is_lambda(sc, car(arg2))) && /* must start (lambda ...) */
	 (is_pair(cdr(arg2))) &&       /* must have arg(s) */
	 (is_pair(cddr(arg2))) &&      /* must have body */
	 (s7_is_proper_list(sc, cdddr(arg2))));
}
