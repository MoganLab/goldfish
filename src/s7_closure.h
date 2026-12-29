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

/* Functions migrated from src/s7.c */
s7_pointer s7_define_macro(s7_scheme *sc, const char *name, s7_function fnc, s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc);
s7_pointer s7_define_expansion(s7_scheme *sc, const char *name, s7_function fnc, s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc);
bool s7_is_macro(s7_scheme *sc, s7_pointer mac);
bool is_macro_b(s7_pointer mac);
s7_pointer s7_macroexpand(s7_scheme *sc, s7_pointer mac, s7_pointer args);
const char *s7_documentation(s7_scheme *sc, s7_pointer obj);
const char *s7_set_documentation(s7_scheme *sc, s7_pointer sym, const char *new_doc);
const char *s7_help(s7_scheme *sc, s7_pointer obj);
s7_pointer g_signature(s7_scheme *sc, s7_pointer args);
s7_pointer s7_signature(s7_scheme *sc, s7_pointer func);
void op_unwind_output(s7_scheme *sc);
void op_unwind_input(s7_scheme *sc);
s7_pointer g_documentation(s7_scheme *sc, s7_pointer args);

/* Functions migrated from src/s7.c */
s7_pointer s7_define_typed_function(s7_scheme *sc, const char *name, s7_function fnc, /* same as above, but include sig */ s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc, s7_pointer signature);
void s7_define_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc);
void s7_define_safe_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc);
void s7_define_typed_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc, s7_pointer signature);
s7_pointer apply_c_function(s7_scheme *sc, s7_pointer func, s7_pointer args);
s7_pointer apply_c_function_unopt(s7_scheme *sc, s7_pointer func, s7_pointer args);
void apply_c_rst_no_req_function(s7_scheme *sc);
void apply_c_macro(s7_scheme *sc);
void apply_syntax(s7_scheme *sc);
void apply_vector(s7_scheme *sc);
void apply_string(s7_scheme *sc);
bool apply_pair(s7_scheme *sc);
void apply_hash_table(s7_scheme *sc);
void apply_let(s7_scheme *sc);
void apply_iterator(s7_scheme *sc);
void inline_apply_lambda(s7_scheme *sc);
void op_f(s7_scheme *sc);
void op_f_a(s7_scheme *sc);
void op_f_aa(s7_scheme *sc);
void op_f_np(s7_scheme *sc);
#endif
