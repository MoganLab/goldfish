#ifndef S7_MACRO_EXEC_V2_H
#define S7_MACRO_EXEC_V2_H

void op_finish_expansion(s7_scheme *sc);
bool op_eval_macro_mv(s7_scheme *sc);
void op_eval_macro(s7_scheme *sc);
void macroexpand_c_macro(s7_scheme *sc);
void check_c_macro_args(s7_scheme *sc, s7_pointer mac, s7_pointer args);
bool op_macro_star_d(s7_scheme *sc);
bool op_macro_d(s7_scheme *sc, uint8_t typ);
void op_macro(s7_scheme *sc);
s7_pointer check_macro(s7_scheme *sc, opcode_t op, s7_pointer form);
void check_define(s7_scheme *sc);
#endif /* S7_MACRO_EXEC_V2_H */
