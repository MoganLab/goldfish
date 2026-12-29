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

/* Functions migrated from src/s7.c */
bool s7_is_dilambda(s7_pointer func);
int32_t closure_arity_to_int(s7_scheme *sc, s7_pointer clo);
int32_t closure_star_arity_to_int(s7_scheme *sc, s7_pointer clo);
s7_pointer s7_arity(s7_scheme *sc, s7_pointer obj);
bool closure_is_aritable(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args, int32_t args);
bool closure_star_is_aritable(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args, int32_t args);
bool s7_is_aritable(s7_scheme *sc, s7_pointer clo, s7_int args);
bool is_aritable_b_7pp(s7_scheme *sc, s7_pointer func, s7_pointer num_args);
int32_t arity_to_int(s7_scheme *sc, s7_pointer clo);
s7_pointer g_dilambda(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_aritable(s7_scheme *sc, s7_pointer args);
#endif
