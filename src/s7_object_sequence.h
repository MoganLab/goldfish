/* s7_object_sequence.h - generic length and copy declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OBJECT_SEQUENCE_H
#define S7_OBJECT_SEQUENCE_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"
#include "s7_internal.h"

#ifdef __cplusplus
extern "C" {
#endif

/* generic length (defined in s7_object_sequence.c) */
void init_length_functions(void);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
s7_pointer g_length(s7_scheme *sc, s7_pointer args);
s7_pointer pair_length(s7_scheme *sc, s7_pointer a);
s7_pointer str_length(s7_scheme *sc, s7_pointer str);

/* generic copy (defined in s7_object_sequence.c) */
s7_pointer s7_copy(s7_scheme *sc, s7_pointer args);
s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
s7_pointer s7i_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
s7_pointer copy_to_same_type(s7_scheme *sc, s7_pointer dest, s7_pointer source,
                             s7_int dest_start, s7_int dest_end, s7_int source_start);
s7_pointer copy_p_p(s7_scheme *sc, s7_pointer source);
s7_pointer c_object_getter(s7_scheme *sc, s7_pointer cobj, s7_int loc);

/* s7.c-private helpers used by the moved functions; defined in s7.c. */
s7_pointer c_object_length(s7_scheme *sc, s7_pointer obj);
s7_int c_object_length_to_int(s7_scheme *sc, s7_pointer obj);
int32_t closure_length(s7_scheme *sc, s7_pointer clo);
s7_int let_length(s7_scheme *sc, s7_pointer let);
s7_pointer copy_body(s7_scheme *sc, s7_pointer p);
s7_pointer copy_closure(s7_scheme *sc, s7_pointer fnc);
s7_pointer copy_hash_table_procedures(s7_scheme *sc, s7_pointer table);
s7_pointer hash_table_copy(s7_scheme *sc, s7_pointer old_table, s7_pointer new_table, s7_int start, s7_int end);
s7_pointer iterator_copy(s7_scheme *sc, s7_pointer old_iter);
s7_pointer make_slot(s7_scheme *sc, s7_pointer variable, s7_pointer value);
s7_pointer starlet_make_iterator(s7_scheme *sc, s7_pointer iter);
s7_pointer wrap_mutable_integer(s7_scheme *sc, s7_int x);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);

#ifdef __cplusplus
}
#endif

#endif
