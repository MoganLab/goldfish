/* s7_iterator_core.h - internal declarations (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_ITERATOR_CORE_H
#define S7_ITERATOR_CORE_H

#include "s7_defs.h"

#ifdef __cplusplus
extern "C" {
#endif

bool is_iterator_b_7p(s7_scheme *sc, s7_pointer obj);
s7_pointer iterator_copy(s7_scheme *sc, s7_pointer old_iter);
s7_pointer iterator_quit(s7_scheme *sc, s7_pointer iterator);
s7_pointer hash_table_iterate(s7_scheme *sc, s7_pointer iterator);
s7_pointer string_iterate(s7_scheme *sc, s7_pointer iter);
s7_pointer s7_make_iterator(s7_scheme *sc, s7_pointer seq);
s7_pointer g_make_iterator(s7_scheme *sc, s7_pointer args);
s7_pointer g_iterate(s7_scheme *sc, s7_pointer args);
s7_pointer iterate_p_p(s7_scheme *sc, s7_pointer iter);
s7_pointer s7_iterate(s7_scheme *sc, s7_pointer obj);
bool op_implicit_iterate(s7_scheme *sc);
bool iterator_is_at_end_b_7p(s7_scheme *sc, s7_pointer obj);

#ifdef __cplusplus
}
#endif


s7_pointer g_is_iterator(s7_scheme *sc, s7_pointer args);
s7_pointer c_complex_to_s7(s7_scheme *sc, s7_complex z);
s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
s7_pointer funclet_entry(s7_scheme *sc, s7_pointer x, s7_pointer sym);
int32_t closure_length(s7_scheme *sc, s7_pointer clo);
extern s7_pointer a_sequence_string;

s7_pointer make_mutable_integer_1(s7_scheme *sc, s7_int n, const char *func, int line);
#endif /* S7_ITERATOR_CORE_H */
