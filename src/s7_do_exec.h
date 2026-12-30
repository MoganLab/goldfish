#ifndef S7_DO_EXEC_H
#define S7_DO_EXEC_H

bool op_dox_init(s7_scheme *sc);
goto_t op_dox(s7_scheme *sc);
bool op_dox_step_1(s7_scheme *sc);
void op_dox_step(s7_scheme *sc);
void op_dox_step_o(s7_scheme *sc);
void op_dox_no_body(s7_scheme *sc);
void op_dox_pending_no_body(s7_scheme *sc);
bool op_do_no_vars_no_opt_1(s7_scheme *sc);
bool op_do_no_vars(s7_scheme *sc);
void op_do_no_vars_no_opt(s7_scheme *sc);
void op_do_no_body_na_vars(s7_scheme *sc);
bool op_do_no_body_na_vars_step(s7_scheme *sc);
bool op_do_no_body_na_vars_step_1(s7_scheme *sc);
bool op_do_step2(s7_scheme *sc);
bool op_do_step(s7_scheme *sc);
goto_t do_end_code(s7_scheme *sc);
bool do_end_clauses(s7_scheme *sc);
bool op_simple_do(s7_scheme *sc);
bool op_simple_do_step(s7_scheme *sc);
bool op_safe_do_step(s7_scheme *sc);
bool op_safe_dotimes_step(s7_scheme *sc);
bool op_safe_dotimes_step_o(s7_scheme *sc);
bool op_dotimes_step_o(s7_scheme *sc);
goto_t op_safe_dotimes(s7_scheme *sc);
goto_t op_safe_do(s7_scheme *sc);
goto_t op_dotimes_p(s7_scheme *sc);
bool op_do_init(s7_scheme *sc);
void op_do_unchecked(s7_scheme *sc);
bool do_unchecked(s7_scheme *sc);
bool op_do_end(s7_scheme *sc);
goto_t op_do_end_false(s7_scheme *sc);
goto_t op_do_end_true(s7_scheme *sc);
#endif /* S7_DO_EXEC_H */
