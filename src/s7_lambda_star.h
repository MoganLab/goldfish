#ifndef S7_LAMBDA_STAR_H
#define S7_LAMBDA_STAR_H

bool apply_closure_star(s7_scheme *sc);
void apply_closure(s7_scheme *sc);
void apply_bacro_star(s7_scheme *sc);
void apply_macro_star(s7_scheme *sc);
void apply_bacro(s7_scheme *sc);
void apply_macro(s7_scheme *sc);
void clear_matches(s7_pointer p);
void clear_absolutely_all_optimizations(s7_pointer p);
void apply_macro_star_1(s7_scheme *sc);
bool apply_unsafe_closure_star_1(s7_scheme *sc);
bool apply_safe_closure_star_1(s7_scheme *sc);
bool set_star_args(s7_scheme *sc, s7_pointer top);
bool op_lambda_star_default(s7_scheme *sc);
bool lambda_star_default(s7_scheme *sc);
s7_pointer lambda_star_set_args(s7_scheme *sc);
s7_pointer lambda_star_argument_set_value(s7_scheme *sc, const s7_pointer sym, s7_pointer val, s7_pointer slot, bool check_rest);
s7_pointer star_set(s7_scheme *sc, s7_pointer slot, s7_pointer val, bool check_rest);
void op_lambda_star_unchecked(s7_scheme *sc);
void op_lambda_star(s7_scheme *sc);
void transfer_macro_info(s7_scheme *sc, s7_pointer mac);
#endif /* S7_LAMBDA_STAR_H */
