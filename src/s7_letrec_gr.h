#ifndef S7_LETREC_GR_H
#define S7_LETREC_GR_H

bool op_letrec_star1(s7_scheme *sc);
bool op_letrec_star_unchecked(s7_scheme *sc);
bool op_letrec1(s7_scheme *sc);
void op_let_star2(s7_scheme *sc);
void op_named_let_star(s7_scheme *sc);
void op_let_star_na_a(s7_scheme *sc);
void op_let_star_na(s7_scheme *sc);
bool op_let_star_shadowed(s7_scheme *sc);
#endif /* S7_LETREC_GR_H */
