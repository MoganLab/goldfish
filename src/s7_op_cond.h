#ifndef S7_OP_COND_H
#define S7_OP_COND_H

bool op_cond_unchecked(s7_scheme *sc);
bool op_cond_simple(s7_scheme *sc);
bool op_cond_simple_o(s7_scheme *sc);
bool op_cond1(s7_scheme *sc);
bool op_cond1_simple(s7_scheme *sc);
bool op_cond1_simple_o(s7_scheme *sc);
bool op_cond_na_np(s7_scheme *sc);
bool op_cond_na_np_1(s7_scheme *sc);
bool inline_op_cond_na_np_o(s7_scheme *sc);
bool op_cond_na_2e(s7_scheme *sc);
bool op_cond_na_3e(s7_scheme *sc);
bool op_cond_feed(s7_scheme *sc);
void op_cond_feed_1(s7_scheme *sc);
#endif /* S7_OP_COND_H */
