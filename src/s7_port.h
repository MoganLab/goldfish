/* s7_port.h - port type and status query declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * This module holds the Port type predicates (s7_is_input_port,
 * s7_is_output_port) and the Scheme primitives input-port?, output-port?,
 * port-closed?, binary-port? and textual-port?.  Port construction, close,
 * current port management, low-level file/string/function port routines,
 * read/write functions, the binary marking primitive (g_mark_port_binary),
 * the line-number/filename accessors and the optimizer registrations remain
 * in their current files.
 */

#ifndef S7_PORT_H
#define S7_PORT_H

#include "s7_defs.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Scheme primitives (g_*): registered in s7.c via defun/s7_define_function. */
s7_pointer g_is_input_port(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_output_port(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_port_closed(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_binary_port(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_textual_port(s7_scheme *sc, s7_pointer args);

/* Line number and filename accessors (migrated from s7.c / s7_scheme_predicate.c). */
s7_pointer port_line_number_p_p(s7_scheme *sc, s7_pointer x);
s7_pointer port_filename_p_p(s7_scheme *sc, s7_pointer port);
s7_pointer g_port_line_number(s7_scheme *sc, s7_pointer args);
s7_pointer g_port_filename(s7_scheme *sc, s7_pointer args);


/* Port and I/O implementation (extracted from src/s7.c) */
block_t *inline_mallocate(s7_scheme *sc, s7_int bytes);
s7_pointer sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ);
s7_pointer make_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value);
bool is_port_closed_b_7p(s7_scheme *sc, s7_pointer port);
s7_pointer g_port_string(s7_scheme *sc, s7_pointer args);
s7_pointer set_input_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str);
s7_pointer set_output_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str);
s7_pointer g_set_port_string(s7_scheme *sc, s7_pointer args);
s7_pointer g_port_position(s7_scheme *sc, s7_pointer args);
s7_pointer g_set_port_position(s7_scheme *sc, s7_pointer args);
s7_pointer g_port_file(s7_scheme *sc, s7_pointer args);
s7_pointer g_set_port_line_number(s7_scheme *sc, s7_pointer args);
s7_pointer pair_line_number_p_p(s7_scheme *sc, s7_pointer p);
s7_pointer g_pair_filename(s7_scheme *sc, s7_pointer args);
bool is_input_port_b(s7_pointer p);
bool is_output_port_b(s7_pointer p);
s7_pointer s7_current_input_port(s7_scheme *sc);
s7_pointer s7i_loader_port(s7_scheme *sc);
s7_pointer g_set_current_input_port(s7_scheme *sc, s7_pointer args);
s7_pointer s7_set_current_input_port(s7_scheme *sc, s7_pointer port);
s7_pointer s7_current_output_port(s7_scheme *sc);
s7_pointer s7_set_current_output_port(s7_scheme *sc, s7_pointer port);
s7_pointer g_set_current_output_port(s7_scheme *sc, s7_pointer args);
s7_pointer s7_current_error_port(s7_scheme *sc);
s7_pointer s7_set_current_error_port(s7_scheme *sc, s7_pointer port);
s7_pointer g_set_current_error_port(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_char_ready(s7_scheme *sc, s7_pointer args);
void s7_close_input_port(s7_scheme *sc, s7_pointer port);
s7_pointer g_close_input_port(s7_scheme *sc, s7_pointer args);
bool s7_flush_output_port(s7_scheme *sc, s7_pointer port);
s7_pointer g_flush_output_port(s7_scheme *sc, s7_pointer args);
void close_output_port(s7_scheme *sc, s7_pointer port);
void s7_close_output_port(s7_scheme *sc, s7_pointer port);
s7_pointer g_close_output_port(s7_scheme *sc, s7_pointer args);
void resize_port_data(s7_scheme *sc, s7_pointer port, s7_int new_size);
void inline_file_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
void string_write_string_resized(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
int32_t s7i_token(s7_scheme *sc);
block_t *mallocate_port(s7_scheme *sc);
block_t *s7i_mallocate_port(s7_scheme *sc);
void s7i_port_set_filename(s7_scheme *sc, s7_pointer port, const char *name, s7_int len);
int32_t s7i_remember_file_name(s7_scheme *sc, const char *file);
void init_standard_ports(s7_scheme *sc);
void s7i_file_error_nr(s7_scheme *sc, const char *caller, const char *descr, const char *name);
s7_pointer open_input_string(s7_scheme *sc, const char *input_string, s7_int len);
s7_pointer open_and_protect_input_string(s7_scheme *sc, s7_pointer str);
s7_pointer s7_open_input_string(s7_scheme *sc, const char *input_string);
s7_pointer g_open_input_string(s7_scheme *sc, s7_pointer args);
s7_pointer s7_open_output_string(s7_scheme *sc);
s7_pointer s7_output_string(s7_scheme *sc, s7_pointer port);
s7_pointer g_get_output_string(s7_scheme *sc, s7_pointer args);
void op_get_output_string(s7_scheme *sc);
s7_pointer g_get_output_string_uncopied(s7_scheme *sc, s7_pointer args);
s7_pointer g_closed_input_function_port(s7_scheme *sc, s7_pointer unused_args);
void init_open_input_function_choices(s7_scheme *sc);
s7_pointer g_open_input_function(s7_scheme *sc, s7_pointer args);
s7_pointer g_closed_output_function_port(s7_scheme *sc, s7_pointer unused_args);
s7_pointer g_open_output_function(s7_scheme *sc, s7_pointer args);
void pop_input_port(s7_scheme *sc);
s7_pointer s7i_an_input_port_string_obj(void);
s7_pointer s7i_an_open_input_port_string_obj(void);
void port_write_unicode_char(s7_scheme *sc, uint32_t c, s7_pointer port);
s7_pointer s7i_eval(s7_scheme *sc, s7_int op);
s7_pointer g_call_with_input_string(s7_scheme *sc, s7_pointer args);
s7_pointer g_call_with_input_file(s7_scheme *sc, s7_pointer args);
s7_int procedure_required_args(s7_scheme *sc, s7_pointer x);
s7_pointer g_with_input_from_string(s7_scheme *sc, s7_pointer args);
s7_pointer g_with_input_from_file(s7_scheme *sc, s7_pointer args);
s7_pointer with_string_in(s7_scheme *sc, s7_pointer unused_args);
s7_pointer with_file_in(s7_scheme *sc, s7_pointer unused_args);
s7_pointer with_file_out(s7_scheme *sc, s7_pointer unused_args);
s7_pointer call_string_in(s7_scheme *sc, s7_pointer unused_args);
s7_pointer call_file_in(s7_scheme *sc, s7_pointer unused_args);
s7_pointer call_file_out(s7_scheme *sc, s7_pointer unused_args);
s7_pointer c_function_name_to_symbol(s7_scheme *sc, s7_pointer func);
void op_with_io_1_method(s7_scheme *sc);
bool op_with_io_op(s7_scheme *sc);
void op_with_output_to_string(s7_scheme *sc);
void op_call_with_output_string(s7_scheme *sc);
s7_pointer op_lambda(s7_scheme *sc, s7_pointer code);
s7_pointer eval(s7_scheme *sc, opcode_t first_op);

extern const port_functions_t output_string_functions;

#ifdef __cplusplus
}
#endif

s7_pointer g_get_output_string(s7_scheme *sc, s7_pointer args);

#endif /* S7_PORT_H */
