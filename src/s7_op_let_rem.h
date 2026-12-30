#ifndef S7_OP_LET_REM_H
#define S7_OP_LET_REM_H
#include "s7_reader.h"

s7_pointer make_funclet(s7_scheme *sc, s7_pointer new_func, s7_pointer func_name, s7_pointer outer_let);
bool op_let_temp_done1(s7_scheme *sc);
goto_t op_let_temp_init2(s7_scheme *sc);
bool op_letrec_unchecked(s7_scheme *sc);
void op_letrec2(s7_scheme *sc);
void letrec_setup_closures(s7_scheme *sc);
bool op_let_star1(s7_scheme *sc);
bool op_let(s7_scheme *sc);
bool op_let_1(s7_scheme *sc);
void op_named_let_1(s7_scheme *sc, s7_pointer args);
#endif /* S7_OP_LET_REM_H */
