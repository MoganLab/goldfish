#ifndef S7_OP_UNKNOWN_H
#define S7_OP_UNKNOWN_H

bool op_unknown_np(s7_scheme *sc);
bool op_unknown_na(s7_scheme *sc);
bool is_normal_happy_symbol(s7_scheme *sc, s7_pointer sym);
bool op_unknown_aa(s7_scheme *sc);
bool op_unknown_ns(s7_scheme *sc);
bool op_unknown_gg(s7_scheme *sc);
bool op_unknown_a(s7_scheme *sc);
bool op_unknown_s(s7_scheme *sc);
bool op_unknown_closure_s(s7_scheme *sc, s7_pointer clo, s7_pointer code);
bool fxify_closure_star_g(s7_scheme *sc, s7_pointer clo, s7_pointer code);
bool op_unknown(s7_scheme *sc);
bool is_immutable_and_stable(s7_scheme *sc, s7_pointer func);
bool unknown_unknown(s7_scheme *sc, s7_pointer code, opcode_t op);
bool fixup_unknown_op(s7_scheme *sc, s7_pointer code, s7_pointer func, opcode_t op);
void op_c_s(s7_scheme *sc);
void op_c_a(s7_scheme *sc);
#endif /* S7_OP_UNKNOWN_H */
