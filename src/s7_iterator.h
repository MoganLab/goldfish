/* s7_iterator.h - iterator access declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * This module holds the read-only Iterator API (s7_is_iterator,
 * s7_iterator_is_at_end) and the Scheme primitives (iterator?,
 * iterator-at-end?, iterator-sequence).  The constructors
 * (s7_make_iterator, g_make_iterator), the per-type iterate functions
 * (s7_iterate, g_iterate), iterator copying, GC marking, weak-hash
 * iterator management, the optimizer hooks (is_iterator_b_7p,
 * iterator_is_at_end_b_7p, iterate_p_p) and the defun/H_* / Q_* registrations
 * remain in s7.c because they depend on the allocator and the optimizer.
 */

#ifndef S7_ITERATOR_H
#define S7_ITERATOR_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Scheme primitives (g_*): registered in s7.c via defun/bool_defun, implemented here. */
s7_pointer g_is_iterator(s7_scheme *sc, s7_pointer args);
s7_pointer g_iterator_sequence(s7_scheme *sc, s7_pointer args);
s7_pointer g_iterator_is_at_end(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#endif /* S7_ITERATOR_H */
