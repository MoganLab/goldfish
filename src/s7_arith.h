/* s7_arith.h - internal declarations for s7_arith (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_ARITH_H
#define S7_ARITH_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_int quotient_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer s7_truncate(s7_scheme *sc, s7_pointer caller, s7_double xf);
s7_int c_quo_dbl(s7_scheme *sc, s7_double x, s7_double y);
s7_pointer quotient_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer quotient_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_int remainder_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_double c_rem_dbl(s7_scheme *sc, s7_double x, s7_double y);
s7_double remainder_d_7dd(s7_scheme *sc, s7_double x, s7_double y);
s7_pointer remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer remainder_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_int modulo_i_ii(s7_int x, s7_int y);
s7_double modulo_d_7dd(s7_scheme *sc, s7_double x, s7_double y);
s7_pointer modulo_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer modulo_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);


/* Additional functions migrated from src/s7.c */
s7_pointer max_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer max_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_int max_i_ii(s7_int i1, s7_int i2);
s7_int max_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_double max_d_dd(s7_double x1, s7_double x2);
s7_double max_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double max_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_pointer min_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer min_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_int min_i_ii(s7_int i1, s7_int i2);
s7_int min_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_double min_d_dd(s7_double x1, s7_double x2);
s7_double min_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double min_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
bool num_eq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool s7i_num_eq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_num_eq(s7_scheme *sc, s7_pointer args);
bool num_eq_b_ii(s7_int i1, s7_int i2);
bool num_eq_b_dd(s7_double i1, s7_double i2);
s7_pointer num_eq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer num_eq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer num_eq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer num_eq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool num_eq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer s7i_num_eq_xx(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer num_eq_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool lt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_less(s7_scheme *sc, s7_pointer args);
s7_pointer g_less_x0(s7_scheme *sc, s7_pointer args);
s7_pointer g_less_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_less_xf(s7_scheme *sc, s7_pointer args);
s7_pointer lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool lt_b_ii(s7_int i1, s7_int i2);
bool lt_b_dd(s7_double i1, s7_double i2);
s7_pointer lt_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer lt_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
bool lt_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer lt_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool leq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_less_or_equal(s7_scheme *sc, s7_pointer args);
s7_pointer leq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool leq_b_ii(s7_int i1, s7_int i2);
bool leq_b_dd(s7_double i1, s7_double i2);
s7_pointer leq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer leq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer g_leq_xi(s7_scheme *sc, s7_pointer args);
bool leq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer leq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool s7i_leq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_leq_ixx(s7_scheme *sc, s7_pointer args);
s7_pointer leq_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool gt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_greater(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater_xi(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater_xf(s7_scheme *sc, s7_pointer args);
s7_pointer gt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool gt_b_ii(s7_int i1, s7_int i2);
bool gt_b_dd(s7_double i1, s7_double i2);
s7_pointer gt_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer gt_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
bool gt_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer gt_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer g_greater_2(s7_scheme *sc, s7_pointer args);
s7_pointer greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool geq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_greater_or_equal(s7_scheme *sc, s7_pointer args);
s7_pointer geq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool geq_b_ii(s7_int i1, s7_int i2);
bool geq_b_dd(s7_double i1, s7_double i2);
s7_pointer geq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer geq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
bool s7i_geq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_geq_xf(s7_scheme *sc, s7_pointer args);
s7_pointer g_geq_xi(s7_scheme *sc, s7_pointer args);
bool geq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer geq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer geq_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);

#ifdef __cplusplus
}
#endif

s7_int modulo_i_ii_unchecked(s7_int i1, s7_int i2);

bool is_real_via_method_1(s7_scheme *sc, s7_pointer p);
s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
bool is_negative(s7_scheme *sc, s7_pointer x);

s7_double s7_real_part(s7_pointer x);
s7_double s7_imag_part(s7_pointer x);
s7_int numerator_i_7p(s7_scheme *sc, s7_pointer x);
s7_int denominator_i_7p(s7_scheme *sc, s7_pointer x);
bool is_byte(s7_pointer x);
bool is_float_b(s7_pointer x);
bool is_nan_b_7p(s7_scheme *sc, s7_pointer x);
bool is_zero(s7_pointer x);
bool is_positive(s7_scheme *sc, s7_pointer x);
int32_t integer_length(s7_int a);
s7_int integer_length_i_i(s7_int x);
void init_uppers(void);
int digitp(int c);
void init_chars(void);
s7_pointer s7_make_character(s7_scheme *sc, uint32_t c);
bool s7_is_character(s7_pointer c);
uint32_t s7_character(s7_pointer c);
s7_pointer char_equal_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer char_less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer char_greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer char_position_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_integer_length(s7_scheme *sc, s7_pointer args);
s7_pointer g_integer_decode_float(s7_scheme *sc, s7_pointer args);
#endif /* S7_ARITH_H */
