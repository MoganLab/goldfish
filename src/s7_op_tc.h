#ifndef S7_OP_TC_H
#define S7_OP_TC_H

bool op_tc_cond_n(s7_scheme *sc, s7_pointer code);
bool op_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer code);
bool op_tc_let_cond(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_let_when_l2a(s7_scheme *sc, s7_pointer code);
bool op_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code);
bool op_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer code, bool zfirst);
bool op_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer code, bool z_first);
s7_pointer op_tc_or_a_and_a_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_a_and_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_la(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer code);
bool op_tc_if_a_z_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_when_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_when_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_when_la(s7_scheme *sc, s7_pointer code);
bool op_tc_case_la(s7_scheme *sc, s7_pointer code, int vars);
void tick_tc(s7_scheme *sc, int32_t op);
s7_pointer wrap_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value);
#endif /* S7_OP_TC_H */
