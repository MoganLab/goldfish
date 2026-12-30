#ifndef S7_COND_OPS_H
#define S7_COND_OPS_H

bool op_unless_pp(s7_scheme *sc);
void op_unless_p(s7_scheme *sc);
bool op_unless_a(s7_scheme *sc);
bool op_unless_s(s7_scheme *sc);
bool op_when_pp(s7_scheme *sc);
bool op_when_and_ap(s7_scheme *sc);
void op_when_p(s7_scheme *sc);
bool op_when_and_3a(s7_scheme *sc);
bool op_when_and_2a(s7_scheme *sc);
bool op_when_a(s7_scheme *sc);
bool op_when_s(s7_scheme *sc);
bool op_or_ap(s7_scheme *sc);
bool op_and_safe_p3(s7_scheme *sc);
bool op_and_safe_p2(s7_scheme *sc);
void op_and_safe_p1(s7_scheme *sc);
bool op_and_ap(s7_scheme *sc);
bool op_and_pair_p(s7_scheme *sc);
#endif /* S7_COND_OPS_H */
