#ifndef S7_PAIR34_H
#define S7_PAIR34_H
#include "s7_reader.h"

goto_t set_implicit_vector(s7_scheme *sc, s7_pointer vect, s7_pointer inds, s7_pointer val, s7_pointer form);
void setup_eval_args_pair(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val);
bool op_implicit_vector_ref_aa(s7_scheme *sc);
s7_pointer fx_implicit_vector_ref_a(s7_scheme *sc, s7_pointer arg);
bool inline_op_implicit_vector_ref_a(s7_scheme *sc);
void op_decrement_by_1(s7_scheme *sc);
void inline_op_increment_by_1(s7_scheme *sc);
bool op_set_normal(s7_scheme *sc);
bool op_set_with_let_2(s7_scheme *sc);
bool op_set_with_let_1(s7_scheme *sc);
#endif /* S7_PAIR34_H */
