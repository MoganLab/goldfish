/* s7_object_equal.h - equality (eq?/eqv?/equal?/equivalent?) declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OBJECT_EQUAL_H
#define S7_OBJECT_EQUAL_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7.h"
#include "s7_internal.h"

#ifdef __cplusplus
extern "C" {
#endif

/* type dispatch tables for equal?/equivalent? (populated by init_equals,
 *   read by the hash-table lookup in s7.c).  Defined in s7_object_equal.c. */
extern bool (*equals[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
extern bool (*equivalents[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

void init_equals(void);

/* recursive equality helpers, used by the optimizer and the printer. */
bool is_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool is_equivalent_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

/* used by exact_complex_equal/equivalent (which stay in s7.c). */
bool floats_are_equivalent(s7_scheme *sc, s7_double x, s7_double y);

/* (equal?)/(equivalent?) Scheme entry points used by s7.c's function registration. */
s7_pointer is_equal_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equivalent_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);

/* (eq?)/(eqv?) p_pp entry points used by s7.c function registration and the optimizer. */
s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_eqv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);

bool c_function_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool c_objects_are_equal(s7_scheme *sc, s7_pointer a, s7_pointer b, shared_info_t *ci);
bool c_objects_are_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

/* shared/cycle-reference helpers used by both the moved equality functions and
 *   the hash-table/let equal functions that stay in s7.c.  Defined in s7.c. */
bool equal_ref(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool inline_equal_ref(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

/* these equality functions stay in s7.c because they depend on s7.c-private
 *   hash-table internals, the small-symbol-set machinery, or exact-complex
 *   helpers that are not exposed in any internal header.  They are declared
 *   here so s7_object_equal.c (via init_equals and the iterator/vector paths)
 *   can reference them. */
bool hash_table_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool hash_table_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool let_equal(s7_scheme *sc, s7_pointer x_let, s7_pointer y_let, shared_info_t *ci);
bool let_equivalent(s7_scheme *sc, s7_pointer x_let, s7_pointer y_let, shared_info_t *ci);
bool exact_complex_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool exact_complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

/* per-type numeric equivalents stay in s7.c (numeric region); used by init_equals. */
bool integer_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool fraction_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool real_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

#ifdef __cplusplus
}
#endif

#endif
