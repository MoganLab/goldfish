/* s7_iterator.c - iterator access for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * This module holds the read-only Iterator API (s7_is_iterator,
 * s7_iterator_is_at_end) and the Scheme primitives (iterator?,
 * iterator-at-end?, iterator-sequence).  The constructors (s7_make_iterator,
 * g_make_iterator), the per-type iterate functions (s7_iterate, g_iterate),
 * iterator copying, GC marking, weak-hash iterator management, the optimizer
 * hooks (is_iterator_b_7p, iterator_is_at_end_b_7p, iterate_p_p) and the
 * defun / H_* / Q_* registrations remain in s7.c because they depend on the
 * allocator and the optimizer.  The H_* / Q_* documentation/signature macros and
 * the defun/s7_set_*_function registrations also stay in s7.c, referencing the
 * symbols declared in s7_iterator.h.
 */

#include "s7_internal.h"
#include "s7_iterator.h"
#include "s7_internal_helpers.h"

/* -------------------------------- iterator? (C API) -------------------------------- */
bool s7_is_iterator(s7_pointer obj) {return(is_iterator(obj));}

/* -------------------------------- iterator-at-end? (C API) -------------------------------- */
bool s7_iterator_is_at_end(s7_scheme *sc, s7_pointer obj)
{
  if (!is_iterator(obj))
    sole_arg_wrong_type_error_nr(sc, sc->iterator_is_at_end_symbol, obj, sc->type_names[T_ITERATOR]);
  return(!iter_ok(obj));
}

/* -------------------------------- Scheme primitives (g_*) -------------------------------- */
/* g_is_iterator is now defined in s7_iterator.c (moved from s7_scheme_predicate.c) */
  #define H_is_iterator "(iterator? obj) returns #t if obj is an iterator."
  #define Q_is_iterator sc->pl_bt

s7_pointer g_is_iterator(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p = s7_car(args);
  if (s7_is_iterator(p)) return(s7_t(sc));
  if (!s7i_has_active_methods(sc, p)) return(s7_f(sc));
  return(s7i_apply_boolean_method(sc, p, sc->is_iterator_symbol));
}

/* -------------------------------- iterator-sequence -------------------------------- */
/* g_iterator_sequence is now defined in s7_iterator.c (moved from s7_scheme_predicate.c) */
  #define H_iterator_sequence "(iterator-sequence iterator) returns the sequence that iterator is traversing."
  #define Q_iterator_sequence s7_make_signature(sc, 2, sc->is_sequence_symbol, sc->is_iterator_symbol)

s7_pointer g_iterator_sequence(s7_scheme *sc, s7_pointer args)
{
  s7_pointer iter = s7_car(args);
  if (!s7_is_iterator(iter))
    return(s7i_sole_arg_method_or_bust(sc, iter, "iterator-sequence", args, "an iterator"));
  return(iterator_sequence(iter));
}

/* -------------------------------- iterator-at-end? (Scheme primitive) -------------------------------- */
/* g_iterator_is_at_end is now defined in s7_iterator.c (moved from s7.c) */
  #define H_iterator_is_at_end "(iterator-at-end? iter) returns #t if the iterator has reached the end of its sequence."
  #define Q_iterator_is_at_end s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_iterator_symbol)

s7_pointer g_iterator_is_at_end(s7_scheme *sc, s7_pointer args)
{
  s7_pointer iter = s7_car(args);
  if (!s7_is_iterator(iter))
    return(s7i_sole_arg_method_or_bust(sc, iter, "iterator-at-end?", args, "an iterator"));
  return(s7_make_boolean(sc, !iter_ok(iter)));
}
