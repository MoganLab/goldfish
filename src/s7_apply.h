/* s7_apply.h - quasiquote support (extracted from s7.c) */
#ifndef S7_APPLY_H
#define S7_APPLY_H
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
#endif
