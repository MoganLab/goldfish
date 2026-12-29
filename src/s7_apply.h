/* s7_apply.h - quasiquote support (extracted from s7.c) */
#ifndef S7_APPLY_H
#define S7_APPLY_H
#include "s7_defs.h"
#ifdef __cplusplus
extern "C" {
#endif
bool is_simple_code(s7_scheme *sc, s7_pointer form);
s7_pointer g_quasiquote_1(s7_scheme *sc, s7_pointer form, bool check_cycles);
s7_pointer g_quasiquote(s7_scheme *sc, s7_pointer args);
s7_pointer g_qq_append(s7_scheme *sc, s7_pointer args);
#ifdef __cplusplus
}
#endif

/* Functions migrated from src/s7.c */
s7_pointer splice_in_values(s7_scheme *sc, s7_pointer args);
s7_pointer g_values(s7_scheme *sc, s7_pointer args);
s7_pointer s7_values(s7_scheme *sc, s7_pointer args);
s7_pointer values_p(s7_scheme *sc);
s7_pointer values_p_p(s7_scheme *unused_sc, s7_pointer p);
s7_pointer values_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
bool s7_is_multiple_value(s7_pointer obj);
s7_pointer g_simple_list_values(s7_scheme *sc, s7_pointer args);
s7_pointer list_values_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer g_apply_values(s7_scheme *sc, s7_pointer args);
s7_pointer g_list_values(s7_scheme *sc, s7_pointer args);

/* Functions migrated from src/s7.c */
s7_pointer s7_method(s7_scheme *sc, s7_pointer obj, s7_pointer method);
s7_pointer apply_boolean_method(s7_scheme *sc, s7_pointer obj, s7_pointer method);
s7_pointer s7i_apply_boolean_method(s7_scheme *sc, s7_pointer obj, s7_pointer method);
s7_pointer find_and_apply_method(s7_scheme *sc, s7_pointer obj, s7_pointer sym, s7_pointer args);
s7_pointer method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
s7_pointer mutable_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
s7_pointer method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ);
s7_pointer method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method1, s7_pointer method2, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ);
s7_pointer s7i_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name);
bool s7i_sole_arg_method_or_bust_bool(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name);
s7_pointer vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
s7_pointer s7i_vector_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name);
s7_pointer vector_method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ);
s7_pointer s7i_vector_method_or_bust_p(s7_scheme *sc, s7_pointer obj, const char *method_name, const char *type_name);
s7_pointer vector_method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_double s7i_default_rationalize_error(s7_scheme *sc) {return(sc->default_rationalize_error);

s7_pointer s7i_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name, s7_int arg_pos);
bool s7i_method_or_bust_bool(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name, s7_int arg_pos);
s7_pointer mutable_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
s7_pointer method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
s7_pointer method_or_bust_with_type_and_loc_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer s7i_vector_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name, s7_int arg_pos);
s7_pointer vector_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
#endif
