#ifndef S7_CHECK_LET_H
#define S7_CHECK_LET_H

void check_let_temporarily(s7_scheme *sc);
void check_letrec(s7_scheme *sc, bool letrec);
bool check_let_star(s7_scheme *sc);
s7_pointer check_let(s7_scheme *sc);
#endif /* S7_CHECK_LET_H */
