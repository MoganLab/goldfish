#ifndef S7_API_MORE_H
#define S7_API_MORE_H

bool xc_perfect_sqrt(s7_int n, s7_int *out);
s7_pointer g_symbol_set(s7_scheme *sc, s7_pointer args);
s7_pointer symbol_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val);
s7_pointer s7_set_setter(s7_scheme *sc, s7_pointer obj, s7_pointer setter);
void protect_setter(s7_scheme *sc, s7_pointer sym, s7_pointer setter);
s7_pointer s7_setter(s7_scheme *sc, s7_pointer obj);
double s7_round(double number);
s7_pointer s7_make_keyword(s7_scheme *sc, const char *key);
#endif /* S7_API_MORE_H */
