#ifndef S7_CHECK_SPECIAL_H
#define S7_CHECK_SPECIAL_H

bool check_and(s7_scheme *sc, s7_pointer expr);
bool check_or(s7_scheme *sc, s7_pointer expr);
s7_pointer check_if(s7_scheme *sc, s7_pointer form);
void check_when(s7_scheme *sc);
void check_unless(s7_scheme *sc);
s7_pointer check_quote(s7_scheme *sc, s7_pointer code);
#endif /* S7_CHECK_SPECIAL_H */
