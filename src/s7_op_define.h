#ifndef S7_OP_DEFINE_H
#define S7_OP_DEFINE_H

void op_define_with_setter(s7_scheme *sc);
void set_let_file_and_line(s7_scheme *sc, s7_pointer new_let, s7_pointer new_func);
void op_define_macro(s7_scheme *sc);
s7_pointer check_define_macro(s7_scheme *sc, opcode_t op, s7_pointer form);
void op_define_constant1(s7_scheme *sc);
bool op_define_constant(s7_scheme *sc);
bool op_define_unchecked(s7_scheme *sc);
#endif /* S7_OP_DEFINE_H */
