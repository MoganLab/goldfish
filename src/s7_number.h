/* s7_number.h - internal declarations for s7_number (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_NUMBER_H
#define S7_NUMBER_H
typedef struct {s7_int num, den;} s7_rat;         /* den > 0, gcd(|num|, den) == 1 */
typedef struct {s7_rat rl, im;} s7_exact_cx;

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer make_simple_ratio(s7_scheme *sc, s7_int num, s7_int den);
s7_pointer make_simpler_ratio(s7_scheme *sc, s7_int num, s7_int den);
s7_pointer make_simpler_ratio_or_integer(s7_scheme *sc, s7_int num, s7_int den);
s7_pointer make_nan_with_payload(s7_scheme *sc, s7_int payload);
s7_pointer g_nan(s7_scheme *sc, s7_pointer args);
s7_pointer g_nan_payload(s7_scheme *sc, s7_pointer args);
s7_pointer s7_rationalize(s7_scheme *sc, s7_double x, s7_double error);
no_return void division_by_zero_error_1_nr(s7_scheme *sc, s7_pointer caller, s7_pointer x);
no_return void division_by_zero_error_2_nr(s7_scheme *sc, s7_pointer caller, s7_pointer x, s7_pointer y);
s7_pointer make_ratio(s7_scheme *sc, s7_int a, s7_int b);
s7_pointer s7_make_ratio(s7_scheme *sc, s7_int a, s7_int b);
s7_pointer make_ratio_with_div_check(s7_scheme *sc, s7_pointer caller, s7_int a, s7_int b);
bool s7i_xc_add_checked(s7_int a, s7_int b, s7_int *c);
bool s7i_xc_mul_checked(s7_int a, s7_int b, s7_int *c);
s7_uint xc_gcd(s7_uint a, s7_uint b);
bool xc_rat_normalize(s7_int num, s7_int den, s7_rat *out);
bool xc_rat_add(s7_rat a, s7_rat b, s7_rat *out);
bool xc_rat_neg(s7_rat a, s7_rat *out);
bool xc_rat_sub(s7_rat a, s7_rat b, s7_rat *out);
bool xc_rat_mul(s7_rat a, s7_rat b, s7_rat *out);
bool xc_rat_div(s7_rat a, s7_rat b, s7_rat *out);
bool xc_is_exact(s7_pointer x);
bool xc_involved(s7_pointer x, s7_pointer y);
void xc_parts(s7_pointer x, s7_exact_cx *out);
s7_pointer xc_make_rat(s7_scheme *sc, s7_rat r);
s7_pointer xc_make(s7_scheme *sc, s7_rat rl, s7_rat im);
s7_pointer xc_make_from_numbers(s7_scheme *sc, s7_pointer rl, s7_pointer im);
s7_pointer xc_to_inexact(s7_scheme *sc, s7_pointer x);
s7_pointer xc_operand_to_inexact(s7_scheme *sc, s7_pointer x);
bool xc_parts_equal(s7_pointer x, s7_pointer y);
s7_pointer xc_read_parts(s7_scheme *sc, const char *rl_str, const char *rl_slash, const char *im_str, const char *im_slash, int32_t radix, int32_t im_sign);
s7_pointer xc_arith(s7_scheme *sc, int op, s7_pointer x, s7_pointer y);
s7_double s7_number_to_real_with_caller(s7_scheme *sc, s7_pointer x, const char *caller);
s7_double s7_number_to_real_with_location(s7_scheme *sc, s7_pointer x, s7_pointer caller);
s7_int s7_number_to_integer_with_caller(s7_scheme *sc, s7_pointer x, const char *caller);
s7_int s7_numerator(s7_pointer x);
s7_int s7_denominator(s7_pointer x);
s7_int s7_integer(s7_pointer p);
s7_double s7_real(s7_pointer x);
bool is_one(s7_pointer x);
size_t integer_to_string_any_base(char *p, s7_int n, int32_t radix);
const char *integer_to_string(s7_scheme *sc, s7_int num, s7_int *nlen);
const char *integer_to_string_no_length(s7_scheme *sc, s7_int num);
char *floatify(char *str, s7_int *nlen);
void insert_spaces(s7_scheme *sc, const char *src, s7_int width, s7_int len);
char *number_to_string_base_10(s7_scheme *sc, s7_pointer obj, s7_int width, s7_int precision, char float_choice, s7_int *nlen, use_write_t choice);
block_t *number_to_string_with_radix(s7_scheme *sc, s7_pointer obj, int32_t radix, s7_int width, s7_int precision, char float_choice, s7_int *nlen);
char *s7_number_to_string(s7_scheme *sc, s7_pointer obj, s7_int radix);

#ifdef __cplusplus
}
#endif

#define H_nan "(nan (int 0)) returns a NaN with payload int"
#define Q_nan s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_integer_symbol)
#define H_nan_payload "(nan-payload x) returns the payload associated with the NaN x"
#define Q_nan_payload s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)

/* Functions migrated from src/s7.c */
bool s7_is_number(s7_pointer p);
bool s7_is_complex(s7_pointer p);
bool s7_is_real(s7_pointer p);
bool s7_is_rational(s7_pointer p);
bool s7_is_integer(s7_pointer p);
bool s7_is_ratio(s7_pointer p);
s7_pointer s7i_make_integer_unchecked(s7_scheme *sc, s7_int n);
s7_pointer s7i_make_real_unchecked(s7_scheme *sc, s7_double x);
s7_pointer s7_make_integer(s7_scheme *sc, s7_int n);
s7_pointer s7_make_real(s7_scheme *sc, s7_double n);
s7_pointer make_mutable_real_1(s7_scheme *sc, s7_double n, const char *func, int line);
s7_pointer s7_make_mutable_real(s7_scheme *sc, s7_double n);
s7_pointer s7_make_complex(s7_scheme *sc, s7_double a, s7_double b);
s7_pointer make_complex_raw(s7_scheme *sc, s7_double a, s7_double b);
s7_pointer make_mutable_complex(s7_scheme *sc, s7_double rl, s7_double im);
s7_complex s7_to_c_complex(s7_pointer z);
s7_uint xc_abs_u(s7_int x);
s7_double s7_number_to_real(s7_scheme *sc, s7_pointer x);
s7_int s7_number_to_integer(s7_scheme *sc, s7_pointer x);
void init_pows(void);
double dpow(int32_t x, int32_t y);
#endif /* S7_NUMBER_H */
