/* s7_closure.h - closure optimization helpers (extracted from s7.c) */
#ifndef S7_CLOSURE_H
#define S7_CLOSURE_H
#ifdef __cplusplus
extern "C" {
#endif
bool tree_has_escaper(s7_scheme *sc, s7_pointer tree, s7_pointer cc);
bool is_ok_lambda(s7_scheme *sc, s7_pointer arg2);
#ifdef __cplusplus
}
#endif
#endif
