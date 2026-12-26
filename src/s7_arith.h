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

#ifdef __cplusplus
}
#endif

s7_int modulo_i_ii_unchecked(s7_int i1, s7_int i2);

#endif /* S7_ARITH_H */
