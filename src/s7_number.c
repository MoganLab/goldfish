/* s7_number.c - s7_number

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include <math.h>
static bool s7_num_is_inf(s7_double x) { return isinf(x) != 0; }
#define is_inf(x) s7_num_is_inf(x)
extern s7_pointer it_is_negative_string, it_is_too_large_string;
#define is_inf(x) s7_num_is_inf(x)
#ifndef WITH_DTOA
#define WITH_DTOA 1
#endif
#include "s7_number.h"
double **pepow = NULL;
#include "s7_dtoa.h"
#define MAX_POW 64 /* faster startup if 32, but much slower in tbig; also waiting until use to init_pows is faster at startup, but slower in tbig */

#define MAX_POW 64 /* faster startup if 32, but much slower in tbig; also waiting until use to init_pows is faster at startup, but slower in tbig */

enum {XC_OP_ADD, XC_OP_SUB, XC_OP_MUL, XC_OP_DIV};
void s7i_num_sole_arg_oor(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr);
s7_pointer s7i_wrap_integer(s7_scheme *sc, s7_int n);
s7_uint s7i_num_xc_abs_u(s7_int x);
void s7i_num_local_memset(void *s, uint8_t val, size_t n);
block_t *s7i_num_string_to_block(s7_scheme *sc, const char *p, s7_int len);
block_t *s7i_num_inline_mallocate(s7_scheme *sc, s7_int bytes);
double s7i_num_dpow(int32_t x, int32_t y);
block_t *reallocate(s7_scheme *sc, block_t *old_blk, size_t bytes);





/* inline */ s7_pointer make_simple_ratio(s7_scheme *sc, s7_int num, s7_int den) /* no gcd needed in this case */
{
  s7_pointer new_ratio;
  if (den < 0)
    {
      if ((num == S7_INT64_MIN) || (den == S7_INT64_MIN))  /* assume no gcd involved */
	return(make_real(sc, (long_double)num / (long_double)den));
      if (den == -1)
	return(make_integer(sc, -num));
      new_cell(sc, new_ratio, T_RATIO);
      set_numerator(new_ratio, -num);
      set_denominator(new_ratio, -den);
    }
  else
    {
      if (den == 1)
	return(make_integer(sc, num));
      new_cell(sc, new_ratio, T_RATIO);
      set_numerator(new_ratio, num);
      set_denominator(new_ratio, den);
    }
  return(new_ratio);
}

/* inline */ s7_pointer make_simpler_ratio(s7_scheme *sc, s7_int num, s7_int den) /* no gcd needed, and den > 1 */
{
  s7_pointer new_ratio;
  if ((S7_DEBUGGING) && (den < 2)) fprintf(stderr, "%s[%d]: denominator: %" ld64 "/n", __func__, __LINE__, den);
  new_cell(sc, new_ratio, T_RATIO);
  set_numerator(new_ratio, num);
  set_denominator(new_ratio, den);
  return(new_ratio);
}

s7_pointer make_simpler_ratio_or_integer(s7_scheme *sc, s7_int num, s7_int den) /* nom gcd needed and den > 0 (might be 1) */
{
  s7_pointer new_ratio;
  if ((S7_DEBUGGING) && (den <= 0)) fprintf(stderr, "%s[%d]: denominator: %" ld64 "/n", __func__, __LINE__, den);
  if (den == 1)
    return(make_integer(sc, num));
  new_cell(sc, new_ratio, T_RATIO);
  set_numerator(new_ratio, num);
  set_denominator(new_ratio, den);
  return(new_ratio);
}

s7_pointer make_nan_with_payload(s7_scheme *sc, s7_int payload)
{
  return(make_real(sc, nan_with_payload(payload)));
}

s7_pointer g_nan(s7_scheme *sc, s7_pointer args)
{
  #define H_nan "(nan (int 0)) returns a NaN with payload int"
  #define Q_nan s7_make_signature(sc, 2, sc->is_real_symbol, sc->is_integer_symbol)
  #define NAN_PAYLOAD_LIMIT (1LL << 51LL) /* 53 is probably ok, (nan (- (ash 1 53) 1)): +nan.9007199254740991 -- 52 bits available? */
  s7_pointer payload;
  if (is_null(args)) return(real_NaN);    /* payload defaults to 0 */
  payload = car(args);
  if (!is_t_integer(payload))
    return(method_or_bust_p(sc, payload, sc->nan_symbol, sc->type_names[T_INTEGER]));
  if (integer(payload) < 0)
    s7i_num_sole_arg_oor(sc, sc->nan_symbol, set_elist_1(sc, payload), it_is_negative_string);
  if (integer(payload) >= NAN_PAYLOAD_LIMIT)
    s7i_num_sole_arg_oor(sc, sc->nan_symbol, set_elist_1(sc, payload), it_is_too_large_string);
  return(make_nan_with_payload(sc, integer(payload)));
}

s7_pointer g_nan_payload(s7_scheme *sc, s7_pointer args)
{
  #define H_nan_payload "(nan-payload x) returns the payload associated with the NaN x"
  #define Q_nan_payload s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_real_symbol)
  s7_pointer nan = car(args);
  if (!is_t_real(nan))
    return(method_or_bust_p(sc, nan, sc->nan_payload_symbol, sc->type_names[T_REAL]));
  if (!is_NaN(real(nan))) /* for complex case, use real-part etc (see s7test.scm) */
    sole_arg_wrong_type_error_nr(sc, sc->nan_payload_symbol, nan, wrap_string(sc, "a NaN", 5));
  return(make_integer(sc, nan_payload(real(nan))));
}



s7_pointer s7_rationalize(s7_scheme *sc, s7_double x, s7_double error)
{
  s7_int numer = 0, denom = 1;
  if (c_rationalize(x, error, &numer, &denom))
    return(make_simpler_ratio_or_integer(sc, numer, denom));
  return(make_real(sc, x));
}

no_return void division_by_zero_error_1_nr(s7_scheme *sc, s7_pointer caller, s7_pointer x)
{
  error_nr(sc, sc->division_by_zero_symbol,
	   set_elist_4(sc, wrap_string(sc, "~A: division by zero, (~A ~S)", 29), caller, caller, x));
}

no_return void division_by_zero_error_2_nr(s7_scheme *sc, s7_pointer caller, s7_pointer x, s7_pointer y)
{
  error_nr(sc, sc->division_by_zero_symbol,
	   set_elist_5(sc, wrap_string(sc, "~A: division by zero, (~A ~S ~S)", 32), caller, caller, x, y));
}

s7_pointer make_ratio(s7_scheme *sc, s7_int a, s7_int b)
{
  if (b < 0)
    {
      if (b == S7_INT64_MIN)
	{
	  /* This should not trigger an error during reading -- we might have the
	   *   ratio on a switch with-bignums or whatever, so its mere occurrence is just an annoyance.
	   */
	  /* if (a == b) return(int_one); */
	  if (a & 1)
	    return(make_real(sc, (long_double)a / (long_double)b));
	  a /= 2;
	  b /= 2;
	}
      if (a == S7_INT64_MIN)
	{
	  if (b & 1)
	    return(make_real(sc, (long_double)a / (long_double)b));
	  a /= 2;
	  b /= 2;
	}
      a = -a;
      b = -b;
    }
  if (a == S7_INT64_MIN)
    {
      while (((a & 1) == 0) && ((b & 1) == 0))
	{
	  a /= 2;
	  b /= 2;
	}}
  else
    {
      s7_int b1 = b, divisor = s7_int_abs(a);
      do {
	s7_int temp = divisor % b1;
	divisor = b1;
	b1 = temp;
      } while (b1 != 0);
      if (divisor != 1)
	{
	  a /= divisor;
	  b /= divisor;
	}}
  if (b == 1)
    return(make_integer(sc, a));
  {
    s7_pointer x;
    new_cell(sc, x, T_RATIO);
    set_numerator(x, a);
    set_denominator(x, b);
    return(x);
  }
}

s7_pointer s7_make_ratio(s7_scheme *sc, s7_int a, s7_int b)
{
  if (b == 0)
    division_by_zero_error_2_nr(sc, wrap_string(sc, "s7_make_ratio", 13), s7i_wrap_integer(sc, a), int_zero);
  return(make_ratio(sc, a, b));
}

s7_pointer make_ratio_with_div_check(s7_scheme *sc, s7_pointer caller, s7_int a, s7_int b)
{
  if (b == 0)
    division_by_zero_error_2_nr(sc, caller, s7i_wrap_integer(sc, a), int_zero);
  return(make_ratio(sc, a, b));
}

bool s7i_xc_add_checked(s7_int a, s7_int b, s7_int *c)
{
  s7_uint ua = (s7_uint)a, ub = (s7_uint)b;
  s7_uint us = ua + ub;
  *c = (s7_int)us;
  /* overflow iff both operands share a sign that the wrapped result does not */
  return((((~(ua ^ ub)) & (ua ^ us)) >> 63) != 0);
}

bool s7i_xc_mul_checked(s7_int a, s7_int b, s7_int *c)
{
  s7_uint ua = (s7_uint)a, ub = (s7_uint)b;
  s7_uint up = ua * ub;
  *c = (s7_int)up;
  if ((a == 0) || (b == 0)) return(false);
  if (a > 0)
    {
      if (b > 0) {if (a > S7_INT64_MAX / b) return(true);}        /* a>0, b>0 */
      else       {if (b < S7_INT64_MIN / a) return(true);}        /* a>0, b<=0 */
    }
  else
    {
      if (b > 0) {if (a < S7_INT64_MIN / b) return(true);}        /* a<=0, b>0 */
      else       {if (b < S7_INT64_MAX / a) return(true);}        /* a<=0, b<=0 (a!=0 here) */
    }
  return(false);
}

s7_uint xc_gcd(s7_uint a, s7_uint b)
{
  while (b != 0)
    {
      s7_uint t = a % b;
      a = b;
      b = t;
    }
  return(a);
}

bool xc_rat_normalize(s7_int num, s7_int den, s7_rat *out)
{
  s7_uint g;
  if (den == 0) return(false);
  if ((num == S7_INT64_MIN) || (den == S7_INT64_MIN)) return(false);
  if (den < 0) {num = -num; den = -den;}
  if (num == 0) {out->num = 0; out->den = 1; return(true);}
  g = xc_gcd(s7i_num_xc_abs_u(num), (s7_uint)den);
  out->num = num / (s7_int)g;
  out->den = den / (s7_int)g;
  return(true);
}

bool xc_rat_add(s7_rat a, s7_rat b, s7_rat *out)
{
  s7_uint g = xc_gcd((s7_uint)a.den, (s7_uint)b.den);
  s7_int d1 = a.den / (s7_int)g, d2 = b.den / (s7_int)g;
  s7_int n1, n2, num, den;
  if (s7i_xc_mul_checked(a.num, d2, &n1)) return(false);
  if (s7i_xc_mul_checked(b.num, d1, &n2)) return(false);
  if (s7i_xc_add_checked(n1, n2, &num)) return(false);
  if (s7i_xc_mul_checked(d1, b.den, &den)) return(false);
  return(xc_rat_normalize(num, den, out));
}

bool xc_rat_neg(s7_rat a, s7_rat *out)
{
  if (a.num == S7_INT64_MIN) return(false);
  out->num = -a.num;
  out->den = a.den;
  return(true);
}

bool xc_rat_sub(s7_rat a, s7_rat b, s7_rat *out)
{
  s7_rat nb;
  if (!xc_rat_neg(b, &nb)) return(false);
  return(xc_rat_add(a, nb, out));
}

bool xc_rat_mul(s7_rat a, s7_rat b, s7_rat *out)
{
  s7_uint g1, g2;
  s7_int n1, n2, d1, d2, num, den;
  if ((a.num == 0) || (b.num == 0)) {out->num = 0; out->den = 1; return(true);}
  g1 = xc_gcd(s7i_num_xc_abs_u(a.num), (s7_uint)b.den);
  g2 = xc_gcd(s7i_num_xc_abs_u(b.num), (s7_uint)a.den);
  n1 = a.num / (s7_int)g1;
  d1 = a.den / (s7_int)g2;
  n2 = b.num / (s7_int)g2;
  d2 = b.den / (s7_int)g1;
  if (s7i_xc_mul_checked(n1, n2, &num)) return(false);
  if (s7i_xc_mul_checked(d1, d2, &den)) return(false);
  return(xc_rat_normalize(num, den, out));
}

bool xc_rat_div(s7_rat a, s7_rat b, s7_rat *out)      /* b must be non-zero */
{
  s7_rat inv;
  if ((b.num == 0) || (b.num == S7_INT64_MIN)) return(false);
  inv.num = b.den;
  inv.den = (b.num < 0) ? -b.num : b.num;
  return(xc_rat_mul(a, inv, out));
}

bool xc_is_exact(s7_pointer x)
{
  return(is_t_integer(x) || is_t_ratio(x) || is_t_exact_complex(x));
}

bool xc_involved(s7_pointer x, s7_pointer y)
{
  return(is_t_exact_complex(x) || is_t_exact_complex(y));
}

void xc_parts(s7_pointer x, s7_exact_cx *out)
{
  if (is_t_exact_complex(x))
    {
      out->rl.num = exact_complex_rl_num(x);
      out->rl.den = exact_complex_rl_den(x);
      out->im.num = exact_complex_im_num(x);
      out->im.den = exact_complex_im_den(x);
    }
  else
    {
      out->rl.num = is_t_integer(x) ? integer(x) : numerator(x);
      out->rl.den = is_t_integer(x) ? 1 : denominator(x);
      out->im.num = 0;
      out->im.den = 1;
    }
}

s7_pointer xc_make_rat(s7_scheme *sc, s7_rat r)
{
  s7_pointer x;
  if (r.den == 1) return(make_integer(sc, r.num));
  new_cell(sc, x, T_RATIO);
  set_numerator(x, r.num);
  set_denominator(x, r.den);
  return(x);
}

s7_pointer xc_make(s7_scheme *sc, s7_rat rl, s7_rat im)
{
  s7_pointer x;
  if (im.num == 0) return(xc_make_rat(sc, rl));
  new_cell(sc, x, T_EXACT_COMPLEX);
  exact_complex_rl_num(x) = rl.num;
  exact_complex_rl_den(x) = rl.den;
  exact_complex_im_num(x) = im.num;
  exact_complex_im_den(x) = im.den;
  return(x);
}

s7_pointer xc_make_from_numbers(s7_scheme *sc, s7_pointer rl, s7_pointer im)
{
  s7_rat r, i;
  if (((!is_t_integer(rl)) && (!is_t_ratio(rl))) ||
      ((!is_t_integer(im)) && (!is_t_ratio(im)))) return(NULL);
  if (!xc_rat_normalize(is_t_integer(rl) ? integer(rl) : numerator(rl),
			is_t_integer(rl) ? 1 : denominator(rl), &r)) return(NULL);
  if (!xc_rat_normalize(is_t_integer(im) ? integer(im) : numerator(im),
			is_t_integer(im) ? 1 : denominator(im), &i)) return(NULL);
  return(xc_make(sc, r, i));
}

s7_pointer xc_to_inexact(s7_scheme *sc, s7_pointer x)
{
  s7_double rl = (s7_double)exact_complex_rl_num(x) / (s7_double)exact_complex_rl_den(x);
  s7_double im = (s7_double)exact_complex_im_num(x) / (s7_double)exact_complex_im_den(x);
  return(make_complex(sc, rl, im));
}

s7_pointer xc_operand_to_inexact(s7_scheme *sc, s7_pointer x)
{
  return(is_t_exact_complex(x) ? xc_to_inexact(sc, x) : x);
}

bool xc_parts_equal(s7_pointer x, s7_pointer y)   /* both exact complex */
{
  return((exact_complex_rl_num(x) == exact_complex_rl_num(y)) &&
	 (exact_complex_rl_den(x) == exact_complex_rl_den(y)) &&
	 (exact_complex_im_num(x) == exact_complex_im_num(y)) &&
	 (exact_complex_im_den(x) == exact_complex_im_den(y)));
}

s7_pointer xc_read_parts(s7_scheme *sc, const char *rl_str, const char *rl_slash,
				const char *im_str, const char *im_slash, int32_t radix, int32_t im_sign)
{
  s7_rat rl, im;
  s7_int num, den;
  bool overflow = false;

  if (s7_string_to_integer_overflow(rl_str, radix)) return(NULL);
  num = s7_string_to_integer(rl_str, radix, &overflow);
  if (rl_slash)
    {
      if (s7_string_to_integer_overflow(rl_slash, radix)) return(NULL);
      den = s7_string_to_integer(rl_slash, radix, &overflow);
      if (den == 0) return(NULL);                       /* let the double path produce NaN as before */
      if (!xc_rat_normalize(num, den, &rl)) return(NULL);
    }
  else {rl.num = num; rl.den = 1;}

  if (s7_string_to_integer_overflow(im_str, radix)) return(NULL);
  num = s7_string_to_integer(im_str, radix, &overflow);
  if (im_slash)
    {
      if (s7_string_to_integer_overflow(im_slash, radix)) return(NULL);
      den = s7_string_to_integer(im_slash, radix, &overflow);
      if (den == 0) return(NULL);
      if (!xc_rat_normalize(num, den, &im)) return(NULL);
    }
  else {im.num = num; im.den = 1;}

  if ((im_sign < 0) && (im.num != 0))
    {
      if (im.num == S7_INT64_MIN) return(NULL);
      im.num = -im.num;
    }
  return(xc_make(sc, rl, im));
}

s7_pointer xc_arith(s7_scheme *sc, int op, s7_pointer x, s7_pointer y)
{
  s7_exact_cx a, b, r;
  if ((!xc_is_exact(x)) || (!xc_is_exact(y))) return(NULL);
  xc_parts(x, &a);
  xc_parts(y, &b);
  switch (op)
    {
    case XC_OP_ADD:
      if ((!xc_rat_add(a.rl, b.rl, &r.rl)) || (!xc_rat_add(a.im, b.im, &r.im))) return(NULL);
      break;

    case XC_OP_SUB:
      if ((!xc_rat_sub(a.rl, b.rl, &r.rl)) || (!xc_rat_sub(a.im, b.im, &r.im))) return(NULL);
      break;

    case XC_OP_MUL:
      {
	s7_rat ac, bd, ad, bc;
	if ((!xc_rat_mul(a.rl, b.rl, &ac)) || (!xc_rat_mul(a.im, b.im, &bd)) ||
	    (!xc_rat_mul(a.rl, b.im, &ad)) || (!xc_rat_mul(a.im, b.rl, &bc))) return(NULL);
	if ((!xc_rat_sub(ac, bd, &r.rl)) || (!xc_rat_add(ad, bc, &r.im))) return(NULL);
      }
      break;

    case XC_OP_DIV:
      {
	s7_rat rr, ii, den, t1, t2, nrl, nim;
	if ((b.rl.num == 0) && (b.im.num == 0)) return(NULL);      /* division by zero: caller reports it */
	if ((!xc_rat_mul(b.rl, b.rl, &rr)) || (!xc_rat_mul(b.im, b.im, &ii)) || (!xc_rat_add(rr, ii, &den))) return(NULL);
	if ((!xc_rat_mul(a.rl, b.rl, &t1)) || (!xc_rat_mul(a.im, b.im, &t2)) || (!xc_rat_add(t1, t2, &nrl))) return(NULL);
	if ((!xc_rat_mul(a.im, b.rl, &t1)) || (!xc_rat_mul(a.rl, b.im, &t2)) || (!xc_rat_sub(t1, t2, &nim))) return(NULL);
	if ((!xc_rat_div(nrl, den, &r.rl)) || (!xc_rat_div(nim, den, &r.im))) return(NULL);
      }
      break;

    default: return(NULL);
    }
  return(xc_make(sc, r.rl, r.im));
}

s7_double s7_number_to_real_with_caller(s7_scheme *sc, s7_pointer x, const char *caller)
{
  if (is_t_real(x)) return(real(x));
  switch (type(x))
    {
    case T_INTEGER:     return((s7_double)integer(x));
    case T_RATIO:       return(fraction(x));
    default:
      sole_arg_wrong_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), x, sc->type_names[T_REAL]);
    }
  return(0.0);
}

s7_double s7_number_to_real_with_location(s7_scheme *sc, s7_pointer x, s7_pointer caller)
{
  if (is_t_real(x)) return(real(x));
  switch (type(x))
    {
    case T_INTEGER:     return((s7_double)integer(x));
    case T_RATIO:       return(fraction(x));
    default:
      sole_arg_wrong_type_error_nr(sc, caller, x, sc->type_names[T_REAL]);
    }
  return(0.0);
}

s7_int s7_number_to_integer_with_caller(s7_scheme *sc, s7_pointer x, const char *caller)
{
  if (is_t_integer(x)) return(integer(x));
  sole_arg_wrong_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), x, sc->type_names[T_INTEGER]);
  return(0);
}

s7_int s7_numerator(s7_pointer x)
{
  switch (type(x))
    {
    case T_INTEGER:     return(integer(x));
    case T_RATIO:       return(numerator(x));
    }
  return(0);
}

s7_int s7_denominator(s7_pointer x)
{
  if (is_t_ratio(x)) return(denominator(x));
  return(1);
}

s7_int s7_integer(s7_pointer p)
{
  if (is_t_integer(p)) return(integer(p));
  return(0);
}

s7_double s7_real(s7_pointer x)
{
  if (is_t_real(x)) return(real(x));
  switch (type(x))
    {
    case T_RATIO:       return(fraction(x));
    case T_INTEGER:     return((s7_double)integer(x));
    }
  return(0.0);
}

bool is_one(s7_pointer x)
{
  return(((is_t_integer(x)) && (integer(x) == 1)) ||
	 ((is_t_real(x)) && (real(x) == 1.0)));
}





size_t integer_to_string_any_base(char *p, s7_int n, int32_t radix)  /* called by number_to_string_with_radix */
{
  s7_int i, len, end;
  const bool sign = (n < 0);
  s7_int pown;

  if ((radix < 2) || (radix > 16))
    return(0);
  if (sign)
    {
      if (n == S7_INT64_MIN) /* can't negate this, so do it by hand */
	{
	  static const char *mnfs[17] = {"","",
					 "-1000000000000000000000000000000000000000000000000000000000000000", "-2021110011022210012102010021220101220222",
					 "-20000000000000000000000000000000", "-1104332401304422434310311213", "-1540241003031030222122212",
					 "-22341010611245052052301", "-1000000000000000000000", "-67404283172107811828", "-9223372036854775808",
					 "-1728002635214590698", "-41a792678515120368", "-10b269549075433c38", "-4340724c6c71dc7a8", "-160e2ad3246366808",
					 "-8000000000000000"};
	  len = safe_strlen(mnfs[radix]);
	  memcpy((void *)p, (const void *)mnfs[radix], len);
	  p[len] = '\0';
	  return(len);
	}
      n = -n;
    }
  /* the previous version that counted up to n, rather than dividing down below n, as here, could be confused by large ints on 64 bit machines  */
  pown = n;
  for (i = 1; i < 100; i++)
    {
      if (pown < radix)
	break;
      pown /= (s7_int)radix;
    }
  len = i - 1;
  if (sign) len++;
  end = 0;
  if (sign)
    {
      p[0] = '-';
      end++;
    }
  for (i = len; i >= end; i--)
    {
      p[i] = dignum[n % radix];
      n /= radix;
    }
  p[len + 1] = '\0';
  return(len + 1);
}

const char *integer_to_string(s7_scheme *sc, s7_int num, s7_int *nlen) /* do not free the returned string */
{
  char *p, *op;
  bool sign = (num < 0);
  if (sign)
    {
      if (num == S7_INT64_MIN)
	{
	  (*nlen) = 20;
	  return((const char *)"-9223372036854775808");
	}
      num = -num;  /* we need a positive index below */
    }
  p = (char *)(sc->int_to_str1 + INT_TO_STR_SIZE - 1);
  op = p;
  *p-- = '\0';
  do {*p-- = "0123456789"[num % 10]; num /= 10;} while (num);
  if (sign)
    {
      *p = '-';
      (*nlen) = op - p;
      return(p);
    }
  (*nlen) = op - p - 1;
  return(++p);
}

const char *integer_to_string_no_length(s7_scheme *sc, s7_int num) /* do not free the returned string */
{
  char *p;
  const bool sign = (num < 0);
  if (sign)
    {
      if (num == S7_INT64_MIN)
	return("-9223372036854775808");
      num = -num;
    }
  p = (char *)(sc->int_to_str2 + INT_TO_STR_SIZE - 1);
  *p-- = '\0';
  do {*p-- = "0123456789"[num % 10]; num /= 10;} while (num);
  if (sign)
    {
      *p = '-';
      return(p);
    }
  return(++p);
}

char *floatify(char *str, s7_int *nlen)
{
  if ((!strchr(str, '.')) && (!strchr(str, 'e'))) /* faster than (strcspn(str, ".e") >= (size_t)(*nlen)) */
    {
      s7_int len = *nlen;
      /* snprintf returns "nan" and "inf" but we (stupidly) want "+nan.0" and "+inf.0"; "-nan" and "-inf" will be handled by the normal case */
      if (len == 3)
	{
	  if (str[0] == 'n')
	    {
	      str[0] = '+'; str[1] = 'n'; str[2] = 'a'; str[3] = 'n'; /* need to retain 'str' as output */
	      len = 4;
	    }
	  else
	    if (str[0] == 'i')
	      {
		str[0] = '+'; str[1] = 'i'; str[2] = 'n'; str[3] = 'f';
		len = 4;
	      }}
      str[len]='.';
      str[len + 1]='0';
      str[len + 2]='\0';
      (*nlen) = len + 2;
    }
  return(str);
}

void insert_spaces(s7_scheme *sc, const char *src, s7_int width, s7_int len)
{
  s7_int spaces = width - len;
  if ((spaces <= 0) || (len <= 0)) return;
  if (width >= sc->num_to_str_size)
    {
      sc->num_to_str_size = width + 1;
      sc->num_to_str = (char *)Realloc(sc->num_to_str, sc->num_to_str_size);
    }
  sc->num_to_str[width] = '\0';
  memmove((void *)(sc->num_to_str + spaces), (const void *)src, len);
  s7i_num_local_memset((void *)(sc->num_to_str), (int)' ', spaces);
}

char *number_to_string_base_10(s7_scheme *sc, s7_pointer obj, s7_int width, s7_int precision,
				      char float_choice, s7_int *nlen, use_write_t choice) /* don't free result */
{
  /* called by number_to_string_with_radix g_number_to_string, number_to_string_p_p number_to_port format_number */
  /* the rest of s7 assumes nlen is set to the correct length
   *   a tricky case: (format #f "~f" 1e308) -- tries to print 308 digits! so 256 as default len is too small.
   *   but then even worse: (format #f "~F" 1e308+1e308i)!
   */
  s7_int len = width + precision;
  len = (len > 512) ? (512 + 2 * len) : 1024;
  if (len > sc->num_to_str_size)
    {
      sc->num_to_str = (sc->num_to_str) ? (char *)Realloc(sc->num_to_str, len) : (char *)Malloc(len);
      sc->num_to_str_size = len;
    }

  /* bignums can't happen here */
  if (is_t_integer(obj))
    {
      const char *p;
      if (width == 0)
	return((char *)integer_to_string(sc, integer(obj), nlen));
      p = integer_to_string(sc, integer(obj), &len);
      if (width > len)
	{
	  insert_spaces(sc, p, width, len); /* writes sc->num_to_str */
	  (*nlen) = width;
	  return(sc->num_to_str);
	}
      (*nlen) = len;
      return((char *)p);
    }

  if (is_t_real(obj))
    {
      if (width == 0)
	{
#if WITH_DTOA
	  if ((float_choice == 'g') &&
	      (precision == WRITE_REAL_PRECISION)) /* set to 6 in format! need ~,16G to hit this code */
	    {
	      /* (number->string 0.0000001) is sensitive to (*s7* 'float-format-precision) and inconsistent: either 1e-7 or 0.0000001
	       *    because fpconv_dtoa has some complicated decision about 'g' vs 'f' -- not sure if this is a bug.
	       */
	      if (obj == real_pi)
		{
		  static const char pi_name[] = "3.141592653589793"; /* array form for ISO C++ */
		  (*nlen) = 17;
		  memcpy((void *)(sc->num_to_str), (void *)pi_name, 17);
		  return(sc->num_to_str); /* code below assumes we return sc->num_to_str in this case -- ugly! */
		}
	      len = fpconv_dtoa(real(obj), sc->num_to_str);
	      sc->num_to_str[len] = '\0';
	      (*nlen) = len;
	      return(sc->num_to_str);
	    }
#endif
	  len = snprintf(sc->num_to_str, sc->num_to_str_size - 4,
			 (float_choice == 'g') ? "%.*g" : ((float_choice == 'f') ? "%.*f" : "%.*e"),
			 (int32_t)precision, real(obj)); /* -4 for floatify */
	}
      else len = snprintf(sc->num_to_str, sc->num_to_str_size - 4,
			  (float_choice == 'g') ? "%*.*g" : ((float_choice == 'f') ? "%*.*f" : "%*.*e"),
			  (int32_t)width, (int32_t)precision, real(obj)); /* -4 for floatify */
      (*nlen) = len;
      floatify(sc->num_to_str, nlen);
      return(sc->num_to_str);
    }

  if (is_t_complex(obj))
    {
      char *imag;
      sc->num_to_str[0] = '\0';
      imag = copy_string(number_to_string_base_10(sc, wrap_real(sc, imag_part(obj)), 0, precision, float_choice, &len, choice));

      sc->num_to_str[0] = '\0';
      number_to_string_base_10(sc, wrap_real(sc, real_part(obj)), 0, precision, float_choice, &len, choice);

      sc->num_to_str[len] = '\0';
      len = catstrs(sc->num_to_str, sc->num_to_str_size, ((imag[0] == '+') || (imag[0] == '-')) ? "" : "+", imag, "i", (char *)NULL);
      free(imag);

      if (width > len)  /* (format #f "~20g" 1+i) */
	{
	  insert_spaces(sc, sc->num_to_str, width, len); /* this checks sc->num_to_str_size */
	  (*nlen) = width;
	}
      else (*nlen) = len;
      return(sc->num_to_str);
    }

  if (is_t_exact_complex(obj))
    {
      /* write the parts exactly: 1+2i, 1/2-3/4i -- both parts are copied since the part
       * converters share sc->num_to_str / sc->int_to_str1 */
      s7_rat rl_rat, im_rat;
      char *rl_str, *im_str;
      s7_int rl_len = 0, im_len = 0;
      rl_rat.num = exact_complex_rl_num(obj); rl_rat.den = exact_complex_rl_den(obj);
      im_rat.num = exact_complex_im_num(obj); im_rat.den = exact_complex_im_den(obj);

      rl_str = copy_string(number_to_string_base_10(sc, xc_make_rat(sc, rl_rat), 0, precision, float_choice, &rl_len, choice));
      im_str = copy_string(number_to_string_base_10(sc, xc_make_rat(sc, im_rat), 0, precision, float_choice, &im_len, choice));

      sc->num_to_str[0] = '\0';
      len = catstrs(sc->num_to_str, sc->num_to_str_size, rl_str,
		    ((im_str[0] == '+') || (im_str[0] == '-')) ? "" : "+", im_str, "i", (char *)NULL);
      free(rl_str);
      free(im_str);

      if (width > len)
	{
	  insert_spaces(sc, sc->num_to_str, width, len);
	  (*nlen) = width;
	}
      else (*nlen) = len;
      return(sc->num_to_str);
    }

  /* ratio */
  len = catstrs_direct(sc->num_to_str, integer_to_string_no_length(sc, numerator(obj)), "/", pos_int_to_str_direct(sc, denominator(obj)), (const char *)NULL);
  if (width > len)
    {
      insert_spaces(sc, sc->num_to_str, width, len);
      (*nlen) = width;
    }
  else (*nlen) = len;
  return(sc->num_to_str);
}

block_t *number_to_string_with_radix(s7_scheme *sc, s7_pointer obj, int32_t radix, s7_int width, s7_int precision, char float_choice, s7_int *nlen)
{
  /* called by s7_number_to_string (char*), g_number_to_string (strp), number_to_string_p_pp (strp), format_number (strp basically) */
  /* the rest of s7 assumes nlen is set to the correct length */
  block_t *b;
  char *p;
  s7_int len, str_len;

  if (radix == 10)
    {
      p = number_to_string_base_10(sc, obj, width, precision, float_choice, nlen, p_write);
      return(s7i_num_string_to_block(sc, p, *nlen));
    }

  switch (type(obj))
    {
    case T_INTEGER:
      {
	size_t len1;
	b = s7i_num_inline_mallocate(sc, (128 + width));
	p = (char *)block_data(b);
	len1 = integer_to_string_any_base(p, integer(obj), radix);
	if ((size_t)width > len1)
	  {
	    size_t start = width - len1;
	    memmove((void *)(p + start), (void *)p, len1);
	    s7i_num_local_memset((void *)p, (int)' ', start);
	    p[width] = '\0';
	    *nlen = width;
	  }
	else *nlen = len1;
	return(b);
      }
    case T_RATIO:
      {
	size_t len1, len2;
	str_len = 256 + width;
	b = s7i_num_inline_mallocate(sc, str_len);
	p = (char *)block_data(b);
	len1 = integer_to_string_any_base(p, numerator(obj), radix);
	p[len1] = '/';
	len2 = integer_to_string_any_base((char *)(p + len1 + 1), denominator(obj), radix);
        len = len1 + 1 + len2;
        p[len] = '\0';
      }
      break;
    case T_REAL:
      {
	int32_t i;
	s7_int int_part, nsize;
	s7_double x = real(obj), frac_part, min_frac, base;
	bool sign = false;
	char n[128], d[256];

	if (is_NaN(x))
	  return(s7i_num_string_to_block(sc, "+nan.0", *nlen = 6));
	if (is_inf(x))
	  {
	    if (x < 0.0)
	      return(s7i_num_string_to_block(sc, "-inf.0", *nlen = 6));
	    return(s7i_num_string_to_block(sc, "+inf.0", *nlen = 6));
	  }
	if (x < 0.0)
	  {
	    sign = true;
	    x = -x;
	  }
	if (x > 1.0e18) /* i.e. close to or greater than most-positive-fixnum (9.22e18), so the code below is unlikely to work, (format #f "~X" 1e19) */
	  {
	    int32_t ep = (int32_t)floor(log(x) / log((double)radix));
	    block_t *b1;
	    len = 0;
	    b = number_to_string_with_radix(sc, wrap_real(sc, x / pow((double)radix, (double)ep)), /* divide it down to one digit, then the fractional part */
					    radix, width, precision, float_choice, &len);
	    b1 = s7i_num_inline_mallocate(sc, len + 8);
	    p = (char *)block_data(b1);
	    p[0] = '\0';
	    (*nlen) = catstrs(p, len + 8, (sign) ? "-" : "", (char *)block_data(b), (radix == 16) ? "@" : "e", integer_to_string_no_length(sc, ep), (char *)NULL);
	    liberate(sc, b);
	    return(b1);
	  }
	int_part = (s7_int)floor(x);
	frac_part = x - int_part;
	nsize = integer_to_string_any_base(n, int_part, radix);
	min_frac = s7i_num_dpow(radix, -precision);

	/* doesn't this assume precision < 128/256 and that we can fit in 256 digits (1e308)? */
	for (i = 0, base = radix; (i < precision) && (frac_part > min_frac); i++, base *= radix)
	  {
	    s7_int ipart = (s7_int)(frac_part * base);
	    if (ipart >= radix)         /* rounding confusion */
	      ipart = radix - 1;
	    frac_part -= (ipart / base);
	    /* d[i] = ((const char *)"0123456789abcdef")[ipart]; */
	    d[i] = dignum[ipart];
	  }
	if (i == 0)
	  d[i++] = '0';
	d[i] = '\0';
	b = s7i_num_inline_mallocate(sc, 256);
        p = (char *)block_data(b);
	/* much faster than catstrs because we know the string lengths */
	{
	  char *pt = p;
	  if (sign) {pt[0] = '-'; pt++;}
	  memcpy(pt, n, nsize);
	  pt += nsize;
	  pt[0] = '.';
	  pt++;
	  memcpy(pt, d, i);
	  pt[i] = '\0';
	  /* len = ((sign) ? 1 : 0) + 1 + nsize + i; */
	  len = pt + i - p;
	}
	str_len = 256;
      }
      break;

    default:
      {
	char *pt;
	s7_int real_len = 0, imag_len = 0;
	block_t *n, *d;
	const char *dp;
	if (is_t_exact_complex(obj))
	  {
	    s7_rat rl_rat, im_rat;
	    rl_rat.num = exact_complex_rl_num(obj); rl_rat.den = exact_complex_rl_den(obj);
	    im_rat.num = exact_complex_im_num(obj); im_rat.den = exact_complex_im_den(obj);
	    n = number_to_string_with_radix(sc, xc_make_rat(sc, rl_rat), radix, 0, precision, float_choice, &real_len);
	    d = number_to_string_with_radix(sc, xc_make_rat(sc, im_rat), radix, 0, precision, float_choice, &imag_len);
	  }
	else
	  {
	    n = number_to_string_with_radix(sc, wrap_real(sc, real_part(obj)), radix, 0, precision, float_choice, &real_len); /* include floatify */
	    d = number_to_string_with_radix(sc, wrap_real(sc, imag_part(obj)), radix, 0, precision, float_choice, &imag_len);
	  }
	dp = (const char *)block_data(d);
	b = s7i_num_inline_mallocate(sc, 512);
	p = (char *)block_data(b);
	pt = p;
	memcpy(pt, (void *)block_data(n), real_len);
	pt += real_len;
	if ((dp[0] != '+') && (dp[0] != '-')) {pt[0] = '+'; pt++;}
	memcpy(pt, dp, imag_len);
	pt[imag_len] = 'i';
	pt[imag_len + 1] = '\0';
	len = pt + imag_len + 1 - p;
	str_len = 512;
	liberate(sc, n);
	liberate(sc, d);
      }
      break;
    }
  if (width > len)
    {
      s7_int spaces;
      if (width >= str_len)
	{
	  str_len = width + 1;
	  b = reallocate(sc, b, str_len);
	  p = (char *)block_data(b);
	}
      spaces = width - len;
      p[width] = '\0';
      memmove((void *)(p + spaces), (void *)p, len);
      s7i_num_local_memset((void *)p, (int)' ', spaces);
      (*nlen) = width;
    }
  else (*nlen) = len;
  return(b);
}

char *s7_number_to_string(s7_scheme *sc, s7_pointer obj, s7_int radix)
{
  s7_int nlen = 0;
  block_t *b = number_to_string_with_radix(sc, obj, radix, 0, sc->float_format_precision, 'g', &nlen);
  char *str = copy_string_with_length((char *)block_data(b), nlen);
  liberate(sc, b);
  return(str);
}

/* Functions migrated from src/s7.c */
bool s7_is_number(s7_pointer p)   {return(is_number(p));}

bool s7_is_complex(s7_pointer p)  {return(is_number(p));}

bool s7_is_real(s7_pointer p)     {return(is_real(p));}

bool s7_is_rational(s7_pointer p) {return(is_rational(p));}

bool s7_is_integer(s7_pointer p)
{
  return(is_t_integer(p));
}

bool s7_is_ratio(s7_pointer p)
{
  return(is_t_ratio(p));
}

s7_pointer s7i_make_integer_unchecked(s7_scheme *sc, s7_int n) { return(make_integer_unchecked(sc, n)); }

s7_pointer s7i_make_real_unchecked(s7_scheme *sc, s7_double x) { return(make_real_unchecked(sc, x)); }

s7_pointer s7_make_integer(s7_scheme *sc, s7_int n)
{
  s7_pointer new_int;
  if (is_small_int(n))
    return(small_int(n));
  new_cell(sc, new_int, T_INTEGER);
  set_integer(new_int, n);
  return(new_int);
}

s7_pointer s7_make_real(s7_scheme *sc, s7_double n)
{
  s7_pointer x;
  new_cell(sc, x, T_REAL);
  set_real(x, n);
  return(x);
}

s7_pointer make_mutable_real_1(s7_scheme *sc, s7_double n, const char *func, int line)
{
  s7_pointer x;
  new_cell(sc, x, T_REAL | T_MUTABLE);
  #if S7_DEBUGGING

  x->carrier_line = __LINE__;

  #endif
  #if S7_DEBUGGING

  x->gc_line = line;

  #endif
  #if S7_DEBUGGING

  x->gc_func = func;

  #endif
  set_real(x, n);
  return(x);
}

s7_pointer s7_make_mutable_real(s7_scheme *sc, s7_double n)
{
  s7_pointer x;
  new_cell(sc, x, T_REAL | T_MUTABLE);
  set_real(x, n);
  return(x);
}

s7_pointer s7_make_complex(s7_scheme *sc, s7_double a, s7_double b)
{
  s7_pointer x;
  if (b == 0.0)
    {
      new_cell(sc, x, T_REAL);
      set_real(x, a);
    }
  else
    {
      new_cell(sc, x, T_COMPLEX);
      set_real_part(x, a);
      set_imag_part(x, b);
    }
  return(x);
}

s7_pointer make_complex_raw(s7_scheme *sc, s7_double a, s7_double b)
{
  s7_pointer x;
  new_cell(sc, x, T_COMPLEX);
  set_real_part(x, a);
  set_imag_part(x, b);
  return(x);
}

s7_pointer make_mutable_complex(s7_scheme *sc, s7_double rl, s7_double im)
{
  s7_pointer x;
  new_cell(sc, x, T_COMPLEX | T_MUTABLE); /* do we need to change to real if imag==0? */
  set_real_part(x, rl);
  set_imag_part(x, im);
  return(x);
}

s7_complex s7_to_c_complex(s7_pointer z)
{
#if HAVE_COMPLEX_NUMBERS
  return(CMPLX(s7_real_part(z), s7_imag_part(z)));
#else
  return(0.0);
#endif
}


s7_uint xc_abs_u(s7_int x) {return((x < 0) ? (s7_uint)(0 - (s7_uint)x) : (s7_uint)x);}

s7_double s7_number_to_real(s7_scheme *sc, s7_pointer x) {return(s7_number_to_real_with_location(sc, x, sc->number_to_real_symbol));}

s7_int s7_number_to_integer(s7_scheme *sc, s7_pointer x) {return(s7_number_to_integer_with_caller(sc, x, "s7_number_to_integer"));}

void init_pows(void)
{
  pepow = (double **)Malloc(17 * sizeof(double *));
  pepow[0] = NULL;
  pepow[1] = NULL;
  for (int32_t i = 2; i < 17; i++) pepow[i] = (double *)Malloc((MAX_POW * 2) * sizeof(double));
  for (int32_t i = 2; i < 17; i++)               /* radix between 2 and 16 */
    for (int32_t j = -MAX_POW; j < MAX_POW; j++) /* saved exponent between 0 and +/- MAX_POW */
      pepow[i][j + MAX_POW] = pow((double)i, (double)j);
}

double dpow(int32_t x, int32_t y)
{
  if ((y >= MAX_POW) || (y < -MAX_POW)) /* this can happen */
    return(pow((double)x, (double)y));
  return(pepow[x][y + MAX_POW]);
}
