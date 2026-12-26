/* s7_sort.h - internal declarations for s7_sort.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_SORT_H
#define S7_SORT_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer vector_into_list(s7_scheme *sc, s7_pointer vect, s7_pointer lst);
s7_pointer vector_into_fi_vector(s7_pointer source, s7_pointer dest);
s7_pointer vector_into_string(s7_pointer vect, s7_pointer dest);
s7_pointer op_heapsort(s7_scheme *sc);
void op_sort1(s7_scheme *sc);
bool op_sort2(s7_scheme *sc);
bool op_sort(s7_scheme *sc);
bool op_sort3(s7_scheme *sc);

s7_pointer g_sort(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#define H_sort "(sort! sequence less?) sorts a sequence using the function 'less?' to compare elements."
#define Q_sort s7_make_signature(sc, 3, sc->is_sequence_symbol, sc->is_sequence_symbol, sc->is_procedure_symbol)

#endif /* S7_SORT_H */
