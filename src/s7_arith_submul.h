/* s7_arith_submul.h - declarations for subtract and multiply families */
#ifndef S7_ARITH_SUBMUL_H
#define S7_ARITH_SUBMUL_H

#include "s7_defs.h"


/* Functions migrated from src/s7.c */
s7_pointer negate_p_p(s7_scheme *sc, s7_pointer x) /* can't use "negate" because it confuses C++! */;
s7_pointer s7i_negate_p_p(s7_scheme *sc, s7_pointer x);
s7_pointer subtract_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_negate_p_p_wrapped(s7_scheme *sc, s7_pointer x);
s7_pointer subtract_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_subtract_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer minus_c1(s7_scheme *sc, s7_pointer x);
s7_pointer g_subtract_x1(s7_scheme *sc, s7_pointer args);
s7_pointer g_subtract_2f(s7_scheme *sc, s7_pointer args) /* (- x f) */;
s7_pointer g_subtract_f2(s7_scheme *sc, s7_pointer args) /* (- f x) */;
s7_int subtract_i_ii(s7_int i1, s7_int i2);
s7_int subtract_i_i(s7_int x);
s7_int subtract_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_double subtract_d_d(s7_double x);
s7_double subtract_d_dd(s7_double x1, s7_double x2);
s7_double subtract_d_id(s7_int x1, s7_double x2);
s7_double subtract_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double subtract_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_pointer subtract_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer subtract_p_ii(s7_scheme *sc, s7_int i1, s7_int i2);
s7_pointer g_sub_xi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer subtract_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_if_overflow_to_real_wrapped(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer s7i_multiply_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer s7i_multiply_p_ppp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer g_multiply(s7_scheme *sc, s7_pointer args);
s7_pointer g_mul_xi(s7_scheme *sc, s7_pointer x, s7_int n, int32_t loc);
s7_pointer multiply_p_pi(s7_scheme *sc, s7_pointer p1, s7_int i1);
s7_pointer g_mul_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t num);
s7_int multiply_i_ii(s7_int i1, s7_int i2);
s7_int multiply_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_double multiply_d_d(s7_double x);
s7_double multiply_d_dd(s7_double x1, s7_double x2);
s7_double multiply_d_id(s7_int x1, s7_double x2);
s7_double multiply_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double multiply_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_pointer mul_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer multiply_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_subtract(s7_scheme *sc, s7_pointer args);
#endif /* S7_ARITH_SUBMUL_H */
