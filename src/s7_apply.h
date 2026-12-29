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
#endif
