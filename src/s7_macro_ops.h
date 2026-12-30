#ifndef S7_MACRO_OPS_H
#define S7_MACRO_OPS_H

bool op_set_opsaq_p(s7_scheme *sc);
bool op_set_opsaq_a(s7_scheme *sc);
bool op_set_opsq_a(s7_scheme *sc);
bool set_pair3(s7_scheme *sc, s7_pointer obj, s7_pointer arg, s7_pointer value);
bool pair3_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer arg, s7_pointer value);
void no_setter_error_nr(s7_scheme *sc, s7_pointer obj);
void op_increment_ss(s7_scheme *sc);
void op_increment_sa(s7_scheme *sc);
void op_increment_saa(s7_scheme *sc);
void op_set_cons(s7_scheme *sc);
void op_set_from_let_temp(s7_scheme *sc);
void op_set_safe(s7_scheme *sc);
void op_set_s_p(s7_scheme *sc);
void op_set_s_a(s7_scheme *sc);
void op_set_s_s(s7_scheme *sc);
void op_set_s_c(s7_scheme *sc);
bool feed_to(s7_scheme *sc);
bool fx_cond_value(s7_scheme *sc, s7_pointer args);
void activate_with_let(s7_scheme *sc, s7_pointer let);
void activate_starlet(s7_scheme *sc);
bool op_with_let_unchecked(s7_scheme *sc);
bool check_with_let(s7_scheme *sc);
s7_pointer fx_with_let_s(s7_scheme *sc, s7_pointer arg);
void op_finish_expansion(s7_scheme *sc);
#endif /* S7_MACRO_OPS_H */
