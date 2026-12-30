#ifndef S7_LET_TEMP_H
#define S7_LET_TEMP_H

void op_let_temp_setter_unwind(s7_scheme *sc);
bool op_let_temp_setter(s7_scheme *sc);
s7_pointer fx_let_temp_a_a(s7_scheme *sc, s7_pointer code);
bool op_let_temp_a(s7_scheme *sc);
bool op_let_temp_na(s7_scheme *sc);
void op_let_temp_unwind(s7_scheme *sc);
void let_temp_unwind(s7_scheme *sc, s7_pointer slot, s7_pointer new_value);
void let_temp_done(s7_scheme *sc, s7_pointer args, s7_pointer let);
void op_let_temp_s7_openlets_unwind(s7_scheme *sc);
bool op_let_temp_s7_openlets(s7_scheme *sc);
void op_let_temp_s7_unwind(s7_scheme *sc);
bool op_let_temp_s7(s7_scheme *sc);
bool op_let_temp_init1(s7_scheme *sc);
void op_let_temp_init1_1(s7_scheme *sc);
void op_let_temp_unchecked(s7_scheme *sc);
#endif /* S7_LET_TEMP_H */