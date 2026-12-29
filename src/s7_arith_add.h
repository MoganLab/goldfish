/* s7_arith_add.h - declarations for arithmetic add family */
#ifndef S7_ARITH_ADD_H
#define S7_ARITH_ADD_H

#include "s7_defs.h"

s7_pointer log_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer add_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer add_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_add_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer add_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer s7i_add_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer s7i_add_p_ppp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer g_add(s7_scheme *sc, s7_pointer args);
s7_pointer g_add_x1_1(s7_scheme *sc, s7_pointer x, int32_t pos);
s7_pointer g_add_x1(s7_scheme *sc, s7_pointer args);
s7_pointer g_add_1x(s7_scheme *sc, s7_pointer args);
s7_pointer g_add_xi(s7_scheme *sc, s7_pointer x, s7_int y, int32_t loc);
s7_pointer g_add_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t loc);
s7_pointer add_p_pi(s7_scheme *sc, s7_pointer p1, s7_int i1);
s7_pointer add_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer add_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_double add_d_d(s7_double x);
s7_double add_d_dd(s7_double x1, s7_double x2);
s7_double add_d_id(s7_int x1, s7_double x2);
s7_double add_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double add_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_int add_i_ii(s7_int i1, s7_int i2);
s7_int add_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_pointer argument_type(s7_scheme *sc, s7_pointer arg1);
s7_pointer add_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);


/* Functions migrated from src/s7.c */
s7_pointer invert_p_p(s7_scheme *sc, s7_pointer num);
s7_pointer s7i_invert_p_p(s7_scheme *sc, s7_pointer x);
s7_pointer divide_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_divide_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_divide_by_2(s7_scheme *sc, s7_pointer args);
s7_pointer g_invert_x(s7_scheme *sc, s7_pointer args);
s7_double divide_d_7d(s7_scheme *sc, s7_double x);
s7_double divide_d_7dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer divide_p_ii(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer divide_p_i(s7_scheme *sc, s7_int x);
s7_pointer divide_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_divide(s7_scheme *sc, s7_pointer args);
#endif /* S7_ARITH_ADD_H */
