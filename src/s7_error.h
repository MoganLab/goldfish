/* s7_error.h - internal declarations for s7_error.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_ERROR_H
#define S7_ERROR_H

#include "s7_defs.h"
#include <stdbool.h>

#ifndef S7_CATCH_FUNCTION_T
#define S7_CATCH_FUNCTION_T
typedef bool (*catch_function_t)(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info);
#endif

#ifdef __cplusplus
extern "C" {
#endif
catch_function_t s7i_error_catcher(s7_int op);

no_return void error_nr(s7_scheme *sc, s7_pointer type, s7_pointer info);
s7_pointer s7_error(s7_scheme *sc, s7_pointer type, s7_pointer info);
no_return void read_error_nr(s7_scheme *sc, const char *errmsg);
no_return void string_read_error_nr(s7_scheme *sc, const char *errmsg);

#ifdef __cplusplus
}
#endif

#endif /* S7_ERROR_H */
