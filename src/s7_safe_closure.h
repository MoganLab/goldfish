#ifndef S7_SAFE_CLOSURE_H
#define S7_SAFE_CLOSURE_H

void op_safe_closure_na(s7_scheme *sc);
void op_safe_closure_3a(s7_scheme *sc);
void op_safe_closure_ns(s7_scheme *sc);
void op_safe_closure_aa_o(s7_scheme *sc);
void op_safe_closure_aa(s7_scheme *sc);
void op_safe_closure_sc_o(s7_scheme *sc);
void op_safe_closure_sc(s7_scheme *sc);
void op_safe_closure_ss_o(s7_scheme *sc);
void op_safe_closure_ss(s7_scheme *sc);
void op_safe_closure_pp_1(s7_scheme *sc);
void op_safe_closure_pp(s7_scheme *sc);
void op_safe_closure_pa_1(s7_scheme *sc);
void op_safe_closure_pa(s7_scheme *sc);
void op_safe_closure_ap_1(s7_scheme *sc);
void op_safe_closure_ap(s7_scheme *sc);
void op_safe_closure_a_o(s7_scheme *sc);
void op_safe_closure_a(s7_scheme *sc);
void op_safe_closure_agg(s7_scheme *sc);
void op_safe_closure_saa(s7_scheme *sc);
void op_safe_closure_ssa(s7_scheme *sc);
void op_safe_closure_3s(s7_scheme *sc);
void op_safe_closure_p_a_1(s7_scheme *sc);
void op_safe_closure_p_a(s7_scheme *sc);
void op_safe_closure_p_1(s7_scheme *sc);
void op_safe_closure_p(s7_scheme *sc);
void op_safe_closure_s_o(s7_scheme *sc);
void op_safe_closure_s(s7_scheme *sc);
bool op_safe_closure_star_na(s7_scheme *sc, s7_pointer code);
bool op_safe_closure_star_na_2(s7_scheme *sc, s7_pointer code);
bool op_safe_closure_star_na_1(s7_scheme *sc, s7_pointer code);
bool op_safe_closure_star_na_0(s7_scheme *sc, s7_pointer code);
bool op_safe_closure_star_3a(s7_scheme *sc, s7_pointer code);
bool call_lambda_star(s7_scheme *sc, s7_pointer code, s7_pointer arglist);
void op_safe_closure_star_aa(s7_scheme *sc, s7_pointer code);
void op_safe_closure_star_ka(s7_scheme *sc, s7_pointer code);
void op_safe_closure_star_a(s7_scheme *sc, s7_pointer code);
s7_pointer op_safe_closure_star_a1(s7_scheme *sc, s7_pointer code);
#endif /* S7_SAFE_CLOSURE_H */
