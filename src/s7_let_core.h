/* s7_let_core.h - internal declarations for s7_let_core (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_LET_CORE_H
#define S7_LET_CORE_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer make_semipermanent_let(s7_scheme *sc, s7_pointer vars);
extern inline s7_pointer checked_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value);
s7_pointer let_fill(s7_scheme *sc, s7_pointer args);
s7_int let_length(s7_scheme *sc, s7_pointer let);
void slot_set_setter(s7_pointer slot, s7_pointer val);
void slot_set_value_with_hook_1(s7_scheme *sc, s7_pointer slot, s7_pointer value);
void remove_let_from_heap(s7_scheme *sc, s7_pointer let);
s7_pointer funclet_entry(s7_scheme *sc, s7_pointer x, s7_pointer sym);
void remove_function_from_heap(s7_scheme *sc, s7_pointer value);
void add_slot_to_rootlet(s7_scheme *sc, s7_pointer slot);
void add_to_unlet(s7_scheme *sc, s7_pointer symbol);
s7_pointer s7_make_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer make_slot(s7_scheme *sc, s7_pointer variable, s7_pointer value);
int32_t position_of(const s7_pointer p, s7_pointer args);
s7_int s7i_position_of(const s7_pointer p, s7_pointer args);
bool op_implicit_let_ref_c(s7_scheme *sc);
bool op_implicit_let_ref_a(s7_scheme *sc);
s7_pointer fx_implicit_let_ref_c(s7_scheme *sc, s7_pointer arg);

#ifdef __cplusplus
}
#endif

#endif /* S7_LET_CORE_H */
