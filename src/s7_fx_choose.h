#ifndef S7_FX_CHOOSE_H
#define S7_FX_CHOOSE_H

s7_pointer x_hash_table_ref_ss(s7_scheme *sc, s7_pointer table, s7_pointer key);
s7_pointer op_safe_closure_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer op_safe_closure_a_a(s7_scheme *sc, s7_pointer code);
s7_pointer op_safe_closure_ss_a(s7_scheme *sc, s7_pointer code);
s7_pointer op_safe_closure_3s_a(s7_scheme *sc, s7_pointer code);
bool is_fxable(s7_scheme *sc, s7_pointer expr);

#endif /* S7_FX_CHOOSE_H */
