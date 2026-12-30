/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */

/* using make_ratio here is a desperate kludge trying to maintain backwards compatibility; internally we use make_ratio_with_div_check below */

/* -------------------------------- exact complex numbers -------------------------------- */
/* R7RS 6.2.1: an exact complex number has exact real and imaginary parts.  Both parts are stored
 * inline as exact rationals (num/den with den > 0 and gcd(|num|, den) == 1), so an exact complex
 * needs no gc-visible sub-objects.  An exact complex always has a non-zero imaginary part: when the
 * imaginary part is an exact zero the result collapses to an exact real, exactly as make-rectangular
 * already does for (make-rectangular 3 0).
 *
 * If an intermediate computation overflows s7_int we fall back to the inexact (double) result, which
 * R7RS 6.2.1 explicitly allows ("silently represent it by an inexact number").  In bignum mode the
 * Scheme-level (liii bignum) reader hook still takes precedence, so nothing changes there.
 */




/* Portable overflow-checked s7_int arithmetic, exported via s7_internal_helpers.h for the exact
 * complex bridges in the s7_scheme_*.c files.  These are intentionally self-contained: the
 * add_overflow/multiply_overflow macros above are gcc/clang builtins, and on MSVC (where xmake
 * defines HAVE_OVERFLOW_CHECKS=0) those names are not defined at all, so referencing them here
 * would be an unresolved external (LNK2019).  The unsigned-arithmetic add check and the
 * CERT INT32-C style multiply check below need no compiler builtins and work on every platform.
 */

