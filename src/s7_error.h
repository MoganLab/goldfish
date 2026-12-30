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

/* Functions migrated from src/s7.c */
const char *make_type_name(s7_scheme *sc, const char *name, article_t article);
const char *type_name_from_type(int32_t typ, article_t article);
s7_pointer find_let(s7_scheme *sc, s7_pointer obj);
s7_pointer s7_function_let(s7_scheme *sc, s7_pointer obj);
s7_pointer find_method(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
s7_pointer s7i_find_method_with_let(s7_scheme *sc, s7_pointer obj, s7_pointer method);
bool s7i_has_active_methods(s7_scheme *sc, s7_pointer obj);
s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol);
const char *type_name(s7_scheme *sc, s7_pointer arg, article_t article);
s7_pointer object_type_name(s7_scheme *sc, s7_pointer obj) /* used only by the error handlers */;
s7_pointer type_name_string(s7_scheme *sc, s7_pointer arg);
void sole_arg_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ);
void s7i_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_int arg_num, s7_pointer arg, s7_pointer typ);
void sole_arg_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ);
s7_pointer s7_type_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr);
s7_pointer s7_wrong_type_arg_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr);
s7_pointer s7_wrong_type_error(s7_scheme *sc, s7_pointer caller, s7_int arg_n, s7_pointer arg, s7_pointer descr);
no_return void sole_arg_out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr);
no_return void out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg_n, s7_pointer arg, s7_pointer descr);
s7_pointer s7_out_of_range_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr);
no_return void wrong_number_of_arguments_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer args);
s7_pointer s7_wrong_number_of_args_error(s7_scheme *sc, const char *caller, s7_pointer args);
void syntax_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer obj);
no_return void syntax_error_with_caller_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer obj);
no_return void syntax_error_with_caller2_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer name, s7_pointer obj);
no_return void missing_method_error_nr(s7_scheme *sc, s7_pointer method, s7_pointer obj);
void immutable_object_error_nr(s7_scheme *sc, s7_pointer info);
void unbound_variable_error_nr(s7_scheme *sc, s7_pointer sym);
void init_leven(void);
#endif /* S7_ERROR_H */
