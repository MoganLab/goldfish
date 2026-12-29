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


/* Functions migrated from src/s7.c */
s7_pointer dynamic_unwind(s7_scheme *sc, s7_pointer func, s7_pointer args);
s7_pointer g_catch(s7_scheme *sc, s7_pointer args);
s7_pointer s7_call_with_catch(s7_scheme *sc, s7_pointer tag, s7_pointer body, s7_pointer error_handler);
void op_c_catch(s7_scheme *sc);
void op_c_catch_all(s7_scheme *sc);
void op_c_catch_all_a(s7_scheme *sc);
bool catch_let_temp_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info);
bool catch_dynamic_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info);
void init_catchers(void);
s7_pointer object_to_string_truncated(s7_scheme *sc, s7_pointer obj);
no_return void missing_close_paren_error_nr(s7_scheme *sc);
no_return void improper_arglist_error_nr(s7_scheme *sc);
void op_error_hook_quit(s7_scheme *sc);
s7_pointer g_dynamic_unwind(s7_scheme *sc, s7_pointer args);
s7_pointer g_throw(s7_scheme *sc, s7_pointer args);
#endif /* S7_ERROR_H */
