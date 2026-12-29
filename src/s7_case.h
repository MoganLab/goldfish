#ifndef S7_CASE_H
#define S7_CASE_H


/* Functions migrated from src/s7.c */
s7_pointer check_case(s7_scheme *sc);
bool op_case_i_s(s7_scheme *sc);
s7_pointer fx_case_a_i_s_a(s7_scheme *sc, s7_pointer code) /* inline saves about 30 in tleft */;
bool op_case_e_g_1(s7_scheme *sc, const s7_pointer selector, bool ok);
s7_pointer fx_case_a_s_g_a(s7_scheme *sc, s7_pointer code);
bool op_case_g_g(s7_scheme *sc);
void op_case_e_s(s7_scheme *sc);
s7_pointer fx_case_a_e_s_a(s7_scheme *sc, s7_pointer code);
void op_case_g_s(s7_scheme *sc);
s7_pointer fx_case_a_g_s_a(s7_scheme *sc, s7_pointer code) /* split into int/any cases in g_g, via has_integer_keys(sc->code) */;
#endif /* S7_CASE_H */
