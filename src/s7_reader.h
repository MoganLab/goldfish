/* s7_reader.h - internal declarations for s7_reader.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_READER_H
#define S7_READER_H

#include "s7_defs.h"
#include <stdbool.h>

#ifndef S7_GOTO_T_DEFINED
#define S7_GOTO_T_DEFINED
typedef enum {goto_start, goto_begin, fall_through, goto_do_end_clauses, goto_safe_do_end_clauses,
              goto_eval, goto_apply_lambda, goto_do_end, goto_top_no_pop, goto_apply,
              goto_eval_args, goto_eval_args_pair, goto_do_unchecked, goto_pop_read_list,
              goto_read_tok, goto_feed_to, goto_set_unchecked} goto_t;
#endif

#ifdef __cplusplus
extern "C" {
#endif

token_t token(s7_scheme *sc);
token_t read_block_comment(s7_scheme *sc, s7_pointer port);
token_t read_excl_comment(s7_scheme *sc, s7_pointer port);
token_t read_sharp(s7_scheme *sc, s7_pointer port);
token_t read_comma(s7_scheme *sc, s7_pointer port);
token_t read_dot(s7_scheme *sc, s7_pointer port);
int32_t read_x_char(s7_scheme *sc, int32_t i, s7_pointer port);
s7_pointer unknown_string_constant(s7_scheme *sc, int32_t c);
s7_pointer read_string_constant(s7_scheme *sc, s7_pointer port);
void read_double_quote(s7_scheme *sc);
bool read_sharp_const(s7_scheme *sc);
no_return void read_expression_read_error_nr(s7_scheme *sc);
void read_dot_and_expression(s7_scheme *sc);
void read_tok_default(s7_scheme *sc);
int32_t read_atom(s7_scheme *sc, s7_pointer port);
int32_t read_start_list(s7_scheme *sc, s7_pointer port, int32_t c);
void back_up_stack(s7_scheme *sc);
bool pop_read_list(s7_scheme *sc);
s7_pointer read_expression(s7_scheme *sc);
void op_read_internal(s7_scheme *sc);
void op_read_done(s7_scheme *sc);
void op_read_s(s7_scheme *sc);
bool op_read_quasiquote(s7_scheme *sc);
bool op_load_return_if_eof(s7_scheme *sc);
bool op_load_close_and_pop_if_eof(s7_scheme *sc);
bool op_read_apply_values(s7_scheme *sc);
goto_t op_read_dot(s7_scheme *sc);
bool op_read_quote(s7_scheme *sc);
bool op_read_unquote(s7_scheme *sc);
bool op_read_vector(s7_scheme *sc);
bool op_read_int_vector(s7_scheme *sc);
bool op_read_float_vector(s7_scheme *sc);
bool op_read_complex_vector(s7_scheme *sc);
bool op_read_byte_vector(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#endif /* S7_READER_H */
