/* s7_port.c - port type and status query for s7 Scheme interpreter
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
 * in their current files because they depend on the allocator, port buffers
 * and the optimizer tables.
 */

#include "s7_internal.h"
#include "s7_gc.h"
#include "s7_reader.h"
#include "s7_scheme_file.h"
#include "s7_symbol.h"
#include "s7_scheme_base.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_port.h"
extern s7_pointer a_normal_procedure_string, an_open_input_port_string, an_input_port_string, it_is_negative_string, an_output_port_or_f_string, an_open_output_port_string, an_output_port_string;
#include "s7_internal_helpers.h"

/* -------------------------------- input-port? (C API) -------------------------------- */
bool s7_is_input_port(s7_scheme *sc, s7_pointer p) {return(is_input_port(p));}

/* -------------------------------- output-port? (C API) -------------------------------- */
bool s7_is_output_port(s7_scheme *sc, s7_pointer p) {return(is_output_port(p));}

/* -------------------------------- Scheme primitives (g_*) -------------------------------- */
s7_pointer g_is_input_port(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p = s7_car(args);
  if (s7_is_input_port(sc, p)) return(s7_t(sc));
  if (!s7i_has_active_methods(sc, p)) return(s7_f(sc));
  return(s7i_apply_boolean_method(sc, p, sc->is_input_port_symbol));
}

s7_pointer g_is_output_port(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p = s7_car(args);
  if (s7_is_output_port(sc, p)) return(s7_t(sc));
  if (!s7i_has_active_methods(sc, p)) return(s7_f(sc));
  return(s7i_apply_boolean_method(sc, p, sc->is_output_port_symbol));
}

s7_pointer g_is_port_closed(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port = s7_car(args);
  if (s7_is_input_port(sc, port) || s7_is_output_port(sc, port))
    return(s7_make_boolean(sc, port_is_closed(port)));
  if ((port == s7_current_output_port(sc)) && (port == s7_f(sc)))
    return(s7_f(sc));
  return(s7i_method_or_bust_p(sc, port, "port-closed?", "a port"));
}

s7_pointer g_is_binary_port(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port = s7_car(args);
  if (s7_is_input_port(sc, port) || s7_is_output_port(sc, port))
    return(s7_make_boolean(sc, port_is_binary(port)));
  return(s7_f(sc));
}

s7_pointer g_is_textual_port(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port = s7_car(args);
  if (s7_is_input_port(sc, port) || s7_is_output_port(sc, port))
    return(s7_make_boolean(sc, !port_is_binary(port)));
  return(s7_f(sc));
}

/* -------------------------------- port-line-number -------------------------------- */
/* port_line_number_p_p is now defined in s7_port.c (moved from s7.c, non-static for optimizer registration) */
  #define H_port_line_number "(port-line-number input-file-port) returns the current read line number of port"
  #define Q_port_line_number s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_input_port_symbol)

s7_pointer port_line_number_p_p(s7_scheme *sc, s7_pointer x)
{
  if (!is_input_port(x)) /* used to check port_is_closed? */
    return(method_or_bust_p(sc, x, sc->port_line_number_symbol, s7i_an_input_port_string_obj()));
  return(s7_make_integer(sc, port_line_number(x)));
}

s7_int s7_port_line_number(s7_scheme *sc, s7_pointer p)
{
  if (!is_input_port(p))
    sole_arg_wrong_type_error_nr(sc, sc->port_line_number_symbol, p, sc->type_names[T_INPUT_PORT]);
  return(port_line_number(p));
}

s7_pointer g_port_line_number(s7_scheme *sc, s7_pointer args)
{
  return(port_line_number_p_p(sc, (s7_is_null(sc, args)) ? s7_current_input_port(sc) : s7_car(args)));
}

/* -------------------------------- port-filename -------------------------------- */
const char *s7_port_filename(s7_scheme *sc, s7_pointer port)
{
  if (((is_input_port(port)) || (is_output_port(port))) &&
      (!port_is_closed(port)))
    return(port_filename(port));
  return(NULL);
}

/* port_filename_p_p is now defined in s7_port.c (moved from s7.c, non-static for optimizer registration) */
s7_pointer port_filename_p_p(s7_scheme *sc, s7_pointer port)
{
  if (((is_input_port(port)) || (is_output_port(port))) &&
      (!port_is_closed(port)))
    {
      if (port_filename(port))
	{
	  if (port_filename_length(port) > sc->max_string_length)
	    error_nr(sc, sc->out_of_range_symbol,
		     set_elist_3(sc, wrap_string(sc, "port-filename is too long (> ~D ~D) (*s7* 'max-string-length)", 61),
				 s7i_wrap_integer(sc, port_filename_length(port)), s7i_wrap_integer(sc, sc->max_string_length)));
	  return(make_string_with_length(sc, port_filename(port), port_filename_length(port))); /* not wrapper here! */
	}
      return(s7i_nil_string());
      /* otherwise (eval-string (port-filename)) and (string->symbol (port-filename)) segfault */
    }
  return(method_or_bust_p(sc, port, sc->port_filename_symbol, wrap_string(sc, "an open port", 12)));
}

s7_pointer g_port_filename(s7_scheme *sc, s7_pointer args)
{
  #define H_port_filename "(port-filename file-port) returns the filename associated with port"
  #define Q_port_filename s7_make_signature(sc, 2, sc->is_string_symbol, s7_make_signature(sc, 2, sc->is_input_port_symbol, sc->is_output_port_symbol))
  return(port_filename_p_p(sc, (is_null(args)) ? current_input_port(sc) : s7_car(args)));
}


/* ========================================================================
 * Port and I/O implementation (moved from src/s7.c)
 * ======================================================================== */

#define nil_string (s7i_nil_string())
#define op_with_io_1(Sc) (((s7_function)(opt1(Sc->code, OPT1_ANY)))(Sc, Sc->nil))
#define push_stack_no_args_direct(Sc, Op) push_stack(Sc, Op, Sc->unused, Sc->code)
static void resize_string_port_data(s7_scheme *sc, s7_pointer port, s7_int new_size);
static int32_t port_stack_find(s7_scheme *sc, bool find_loader);
static void close_closed_port(s7_scheme *sc, s7_pointer port);
static void close_input_file(s7_scheme *sc, s7_pointer port);
static void close_input_string(s7_scheme *sc, s7_pointer port);
static void close_simple_input_string(s7_scheme *sc, s7_pointer port);
static no_return void file_error_nr(s7_scheme *sc, const char *caller, const char *descr, const char *name);
static void close_output_file(s7_scheme *sc, s7_pointer port);
static void close_output_string(s7_scheme *sc, s7_pointer port);
static void string_write_char_resized(s7_scheme *sc, uint8_t c, s7_pointer port);
static void string_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void stdout_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void stderr_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void function_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void file_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void input_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void closed_port_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
static void input_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void closed_port_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void input_display(s7_scheme *sc, const char *s, s7_pointer port);
static void closed_port_display(s7_scheme *sc, const char *s, s7_pointer port);
static void stdout_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void stderr_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void string_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void file_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void string_display(s7_scheme *sc, const char *str, s7_pointer port);
static void file_display(s7_scheme *sc, const char *str, s7_pointer port);
static void function_display(s7_scheme *sc, const char *str, s7_pointer port);
static void function_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
static void stdout_display(s7_scheme *sc, const char *str, s7_pointer port);
static void stderr_display(s7_scheme *sc, const char *str, s7_pointer port);
static void port_set_filename(s7_scheme *sc, s7_pointer port, const char *name, size_t len);
static void close_stdin(s7_scheme *sc, s7_pointer port);
static void close_stdout(s7_scheme *sc, s7_pointer port);
static void close_stderr(s7_scheme *sc, s7_pointer port);
static s7_pointer alloc_standard_output_port(s7_scheme *sc);
static inline void check_get_output_string_port(s7_scheme *sc, s7_pointer port);
static void close_input_function_port(s7_scheme *sc, s7_pointer port);
static void function_port_set_defaults(s7_pointer port);
static s7_pointer input_scheme_function_wrapper(s7_scheme *sc, s7_read_t read_choice, s7_pointer port);
static void close_output_function_port(s7_scheme *sc, s7_pointer port);
static void output_scheme_function_wrapper(s7_scheme *sc, uint8_t c, s7_pointer port);
static s7_pointer call_with_input(s7_scheme *sc, s7_pointer port, s7_pointer args);
static s7_pointer with_input(s7_scheme *sc, s7_pointer port, s7_pointer args);

/* -------------------------------- port-closed? -------------------------------- */

bool is_port_closed_b_7p(s7_scheme *sc, s7_pointer port)
{
  if ((is_input_port(port)) || (is_output_port(port)))
    return(port_is_closed(port));
  if ((port == current_output_port(sc)) && (port == sc->F))
    return(false);
  return(method_or_bust_p(sc, port, sc->is_port_closed_symbol, wrap_string(sc, "a port", 6)) != sc->F);
}


/* -------------------------------- port-string -------------------------------- */
s7_pointer g_port_string(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if ((!is_input_port(port)) && (!is_output_port(port)))
    return(method_or_bust_p(sc, port, sc->port_string_symbol, wrap_string(sc, "a port", 6)));
  if (!is_string_port(port))
    wrong_type_error_nr(sc, wrap_string(sc, "port-string", 11), 1, port, wrap_string(sc, "a string port", 13));
  if ((port_is_closed(port)) || (is_function_port(port)))
    return(nil_string);
  if (is_output_port(port))
    return(s7_output_string(sc, port)); /* both here and below we copy the data, so the returned value can be mutated */
  return(make_string_with_length(sc, (const char *)port_data(port), port_data_size(port))); /* max_string_length? */
}

static void resize_string_port_data(s7_scheme *sc, s7_pointer port, s7_int new_size)
{
  const s7_int loc = port_data_size(port);
  block_t *new_b;

  if (new_size < loc) return;
  if (new_size > sc->max_string_port_length)
    error_nr(sc, make_symbol(sc, "port-too-big", 12),
	     set_elist_3(sc, wrap_string(sc, "string port length has grown past (*s7* 'max-string-port-length): ~D > ~D", 73),
			 wrap_integer(sc, new_size),
			 wrap_integer(sc, sc->max_string_port_length)));
  liberate(sc, port_data_block(port));  /* reallocate has an irrelevant memcpy */
  new_b = inline_mallocate(sc, new_size);
  port_data_block(port) = new_b;
  port_data(port) = (uint8_t *)(block_data(new_b));
  port_data_size(port) = new_size;
}


s7_pointer set_input_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str)
{ /*assume port is an input string port */
  s7_int str_len;
  if ((S7_DEBUGGING) && ((!is_input_port(port)) || (!is_string_port(port))))
    fprintf(stderr, "%s[%d]: %s should be an input string port\n", __func__, __LINE__, display(port));
  if (port_is_closed(port))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-string", 16), 1, port, wrap_string(sc, "an open port", 12));
  str_len = string_length(str);
  port_data(port) = (uint8_t *)string_value(str);
  port_data(port)[str_len] = '\0';
  port_data_size(port) = str_len;
  port_position(port) = 0;
  port_set_string_or_function(port, str);
  return(str);
}

s7_pointer set_output_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str)
{ /*assume port is an output string port */
  s7_int str_len;
  if ((S7_DEBUGGING) && ((!is_output_port(port)) || (!is_string_port(port))))
    fprintf(stderr, "%s[%d]: %s should be an output string port\n", __func__, __LINE__, display(port));
  if (port_is_closed(port))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-string", 16), 1, port, wrap_string(sc, "an open port", 12));
  str_len = string_length(str);
  if (port_data_size(port) <= str_len)  /* sc->initial_string_port_length is 128 */
    resize_string_port_data(sc, port, str_len * 2);
  memcpy((void *)port_data(port), (const void *)string_value(str), str_len);
  port_position(port) = str_len;
  port_data(port)[str_len] = '\0';
  return(str);
}

s7_pointer g_set_port_string(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer port = car(args);
  s7_pointer str;
  if ((!is_input_port(port)) && (!is_output_port(port)))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-string", 16), 1, port, wrap_string(sc, "an input or output port", 23));
  if (!is_string_port(port))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-string", 16), 1, port, wrap_string(sc, "a string port", 13));
  str = cadr(args);
  if (!is_string(str))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-string", 16), 2, str, sc->type_names[T_STRING]);
  if (is_input_port(port))
    set_input_port_string(sc, port, str);
  else set_output_port_string(sc, port, str);
  return(str);
}


/* -------------------------------- port-position -------------------------------- */
s7_pointer g_port_position(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if (!is_input_port(port))
    return(method_or_bust_p(sc, port, sc->port_position_symbol, sc->type_names[T_INPUT_PORT]));
  if (port_is_closed(port))
    sole_arg_wrong_type_error_nr(sc, sc->port_position_symbol, port, an_open_input_port_string);
  if (is_string_port(port))
    return(make_integer(sc, port_position(port)));
#if !MS_WINDOWS
  if (is_file_port(port))
    return(make_integer(sc, ftell(port_file(port))));
#endif
  return(int_zero);
}

s7_pointer g_set_port_position(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer port = car(args);
  s7_pointer pos;
  s7_int position;

  if (!is_input_port(port))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-position", 18), 1, port, an_input_port_string);
  if (port_is_closed(port))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-position", 18), 1, port, an_open_input_port_string);

  pos = cadr(args);
  if (!is_t_integer(pos))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-position", 18), 2, pos, sc->type_names[T_INTEGER]);
  position = s7_integer_clamped_if_gmp(sc, pos);
  if (position < 0)
    out_of_range_error_nr(sc, sc->port_position_symbol, int_two, pos, it_is_negative_string);
  if (is_string_port(port))
    port_position(port) = (position > port_data_size(port)) ? port_data_size(port) : position;
#if !MS_WINDOWS
  else
    if (is_file_port(port))
      {
	rewind(port_file(port));
	fseek(port_file(port), (long)position, SEEK_SET);
      }
#endif
  return(pos);
}


/* -------------------------------- port-file -------------------------------- */
s7_pointer g_port_file(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if ((!is_input_port(port)) && (!is_output_port(port)))
    return(method_or_bust_p(sc, port, sc->port_file_symbol, wrap_string(sc, "a port", 6)));
  if (port_is_closed(port))
    sole_arg_wrong_type_error_nr(sc, sc->port_file_symbol, port, wrap_string(sc, "an open port", 12));
#if !MS_WINDOWS
  if (is_file_port(port))
    return(s7_make_c_pointer_with_type(sc, (void *)(port_file(port)), sc->file__symbol, sc->F));
#endif
  return(s7_make_c_pointer(sc, NULL));
}


/* -------------------------------- port-line-number -------------------------------- */

s7_pointer g_set_port_line_number(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port, line;
  if ((is_null(car(args))) ||
      ((is_null(cdr(args))) && (is_t_integer(car(args)))))
    port = current_input_port(sc);
  else
    {
      port = car(args);
      if (!is_input_port(port))
	wrong_type_error_nr(sc, wrap_string(sc, "set! port-line-number", 21), 1, port, an_input_port_string);
    }
  line = (is_null(cdr(args)) ? car(args) : cadr(args));
  if (!is_t_integer(line))
    wrong_type_error_nr(sc, wrap_string(sc, "set! port-line-number", 21), 2, line, sc->type_names[T_INTEGER]);
  port_line_number(port) = integer(line);
  return(line);
}


/* -------------------------------- port-filename -------------------------------- */

/* -------------------------------- pair-line-number -------------------------------- */
s7_pointer pair_line_number_p_p(s7_scheme *sc, s7_pointer p)
{
  if (!is_pair(p))
    return(method_or_bust_p(sc, p, sc->pair_line_number_symbol, sc->type_names[T_PAIR]));
  return((has_location(p)) ? make_integer(sc, pair_line_number(p)) : sc->F);
}

/* -------------------------------- pair-filename -------------------------------- */
s7_pointer g_pair_filename(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer p = car(args);
  if (is_pair(p))
    return((has_location(p)) ? sc->file_names[pair_file_number(p)] : sc->F); /* maybe also pair_file_number(p) > 0 */
  if_method_exists_return_value(sc, p, sc->pair_filename_symbol, args);
  sole_arg_wrong_type_error_nr(sc, sc->pair_filename_symbol, p, sc->type_names[T_PAIR]);
  return(NULL);
}


/* -------------------------------- input-port? -------------------------------- */
bool is_input_port_b(s7_pointer p)          {return(is_input_port(p));}

/* -------------------------------- output-port? -------------------------------- */
bool is_output_port_b(s7_pointer p)          {return(is_output_port(p));}

/* -------------------------------- current-input-port -------------------------------- */

static int32_t port_stack_find(s7_scheme *sc, bool find_loader)
{
  for (int32_t i = (int32_t)sc->input_port_stack_loc - 1; i >= 0; --i)
    if (is_loader_port(sc->input_port_stack[i]) == find_loader)
      return(i);
  return(-1);
}

s7_pointer s7_current_input_port(s7_scheme *sc)
{
  s7_pointer p = current_input_port(sc);
  int32_t i;
  if (!is_loader_port(p)) return(p);
  i = port_stack_find(sc, false);
  return((i >= 0) ? sc->input_port_stack[i] : sc->standard_input);
}

s7_pointer s7i_loader_port(s7_scheme *sc)
{
  s7_pointer p = current_input_port(sc);
  int32_t i;
  if (is_loader_port(p)) return(p);
  i = port_stack_find(sc, true);
  return((i >= 0) ? sc->input_port_stack[i] : sc->nil);
}

s7_pointer g_set_current_input_port(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if ((is_input_port(port)) &&
      (!port_is_closed(port)))
    return(s7_set_current_input_port(sc, port));
  if_method_exists_return_value(sc, port, sc->set_current_input_port_symbol, args);
  sole_arg_wrong_type_error_nr(sc, sc->set_current_input_port_symbol, port, an_open_input_port_string);
  return(sc->F);
}

s7_pointer s7_set_current_input_port(s7_scheme *sc, s7_pointer port)
{
  s7_pointer old_port = s7_current_input_port(sc);
  if (is_loader_port(current_input_port(sc)))
    {
      int32_t i = port_stack_find(sc, false);
      if (i >= 0)
        sc->input_port_stack[i] = port;
      else sc->standard_input = port;
    }
  else set_current_input_port(sc, port);
  return(old_port);
}


/* -------------------------------- current-output-port -------------------------------- */
s7_pointer s7_current_output_port(s7_scheme *sc) {return(current_output_port(sc));}

s7_pointer s7_set_current_output_port(s7_scheme *sc, s7_pointer port)
{
  s7_pointer old_port = current_output_port(sc);
  set_current_output_port(sc, port);
  return(old_port);
}


s7_pointer g_set_current_output_port(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer port = car(args);
  const s7_pointer old_port = current_output_port(sc);
  if (((is_output_port(port)) &&
       (!port_is_closed(port))) || (port == sc->F))
    set_current_output_port(sc, port);
  else
    {
      if_method_exists_return_value(sc, port, sc->set_current_output_port_symbol, args);
      sole_arg_wrong_type_error_nr(sc, sc->set_current_output_port_symbol, port, an_output_port_or_f_string);
    }
  return(old_port);
}


/* -------------------------------- current-error-port -------------------------------- */
s7_pointer s7_current_error_port(s7_scheme *sc) {return(current_error_port(sc));}

s7_pointer s7_set_current_error_port(s7_scheme *sc, s7_pointer port)
{
  s7_pointer old_port = current_error_port(sc);
  set_current_error_port(sc, port);
  return(old_port);
}

s7_pointer g_set_current_error_port(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer port = car(args);
  const s7_pointer old_port = current_error_port(sc);
  if (((is_output_port(port)) &&
       (!port_is_closed(port))) ||
      (port == sc->F))
    set_current_error_port(sc, port);
  else
    {
      if_method_exists_return_value(sc, port, sc->set_current_error_port_symbol, args);
      sole_arg_wrong_type_error_nr(sc, sc->set_current_error_port_symbol, port, an_output_port_or_f_string);
    }
  return(old_port);
}


/* -------------------------------- char-ready? -------------------------------- */
#if !WITH_PURE_S7
s7_pointer g_is_char_ready(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port;

  if (is_null(args))
    return(make_boolean(sc, (is_input_port(current_input_port(sc))) && (is_string_port(current_input_port(sc)))));
  port = car(args);
  if (!is_input_port(port))
    return(method_or_bust_p(sc, port, sc->is_char_ready_symbol, an_input_port_string));
  if (port_is_closed(port))
    sole_arg_wrong_type_error_nr(sc, sc->is_char_ready_symbol, port, an_open_input_port_string);
  if (!is_function_port(port))
    return(make_boolean(sc, is_string_port(port)));
  {
    s7_pointer result = (*(port_input_function(port)))(sc, S7_IS_CHAR_READY, port);
    if (is_multiple_value(result))
      {
	clear_multiple_value(result);
	error_nr(sc, sc->bad_result_symbol, set_elist_2(sc, wrap_string(sc, "input-function-port char-ready? returned: ~S", 44), result));
      }
    return(make_boolean(sc, (result != sc->F))); /* char-ready? returns a boolean */
  }
}
#endif

/* -------- ports -------- */

static void close_closed_port(s7_scheme *sc, s7_pointer port) {return;}

static port_functions_t closed_port_functions =
  {closed_port_read_char, closed_port_write_char, closed_port_write_string, NULL, NULL, NULL, NULL,
   closed_port_read_line, closed_port_display, close_closed_port};


static void close_input_file(s7_scheme *sc, s7_pointer port)
{
  if (port_filename(port)) /* for string ports, this is the original input file name */
    {
      liberate(sc, port_filename_block(port));
      port_filename(port) = NULL;
    }
  if (port_file(port))
    {
      fclose(port_file(port));
      port_file(port) = NULL;
    }
  if (port_needs_free(port))
    free_port_data(sc, port);
  port_port(port)->pf = &closed_port_functions;
  port_set_closed(port, true);
  port_position(port) = 0;
}

static void close_input_string(s7_scheme *sc, s7_pointer port)
{
  if (port_filename(port)) /* for string ports, this is the original input file name */
    {
      liberate(sc, port_filename_block(port));
      port_filename(port) = NULL;
    }
  if (port_needs_free(port))
    free_port_data(sc, port);
  port_port(port)->pf = &closed_port_functions;
  port_set_closed(port, true);
  port_position(port) = 0;
}

static void close_simple_input_string(s7_scheme *sc, s7_pointer port)
{
#if S7_DEBUGGING
  if (port_filename(port)) fprintf(stderr, "%s: port has a filename\n", __func__);
  if (port_needs_free(port)) fprintf(stderr, "%s: port needs free\n", __func__);
#endif
  port_port(port)->pf = &closed_port_functions;
  port_set_closed(port, true);
  port_position(port) = 0;
}

void s7_close_input_port(s7_scheme *sc, s7_pointer port) {port_close(port)(sc, port);}


/* -------------------------------- close-input-port -------------------------------- */
s7_pointer g_close_input_port(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if (!is_input_port(port))
    return(method_or_bust_p(sc, port, sc->close_input_port_symbol, an_input_port_string));
  if ((!is_immutable_port(port)) &&  /* (close-input-port *stdin*) */
      (!is_loader_port(port)))       /* top-level unmatched (close-input-port (current-input-port)) should not clobber the loader's input port */
    s7_close_input_port(sc, port);
  return(sc->unspecified);
}


/* -------------------------------- flush-output-port -------------------------------- */
static no_return void file_error_nr(s7_scheme *sc, const char *caller, const char *descr, const char *name)
{
  error_nr(sc, sc->io_error_symbol,
	   set_elist_4(sc, wrap_string(sc, "~A: ~A ~S", 9),
		       s7_make_string_wrapper(sc, caller),
		       s7_make_string_wrapper(sc, descr),
		       s7_make_string_wrapper(sc, name)));
}

bool s7_flush_output_port(s7_scheme *sc, s7_pointer port)
{
  bool result = true;
  if ((is_output_port(port)) && /* type=T_OUTPUT_PORT, so this excludes #f */
      (is_file_port(port)) &&
      (!port_is_closed(port)) &&
      (port_file(port)))
    {
      if (port_position(port) > 0)
	{
	  result = (fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port)) == (size_t)port_position(port));
	  port_position(port) = 0;
	}
      if (fflush(port_file(port)) == -1)
	file_error_nr(sc, "flush-output-port", strerror(errno), port_filename(port));
    }
  return(result);
}

s7_pointer g_flush_output_port(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = (is_null(args)) ? current_output_port(sc) : car(args);
  if (!is_output_port(port))
    {
      if (port == sc->F) return(port);
      if_method_exists_return_value(sc, port, sc->flush_output_port_symbol, args);
      sole_arg_wrong_type_error_nr(sc, sc->flush_output_port_symbol, port, an_output_port_or_f_string);
    }
  if (!s7_flush_output_port(sc, port))
    error_nr(sc, sc->io_error_symbol, set_elist_2(sc, wrap_string(sc, "flush-output-port ~S failed", 27), port));
  return(port);
}


/* -------------------------------- close-output-port -------------------------------- */
static void close_output_file(s7_scheme *sc, s7_pointer port)
{
  if (port_filename(port)) /* only a file output port has a filename(?) */
    {
      /* type(port) might be T_FREE -- this is called in sweep if port is free_and_clear */
      if ((S7_DEBUGGING) && (!is_free(port)) && ((!is_output_port(port)) || (!is_file_port(port))))
	fprintf(stderr, "%s[%d]: unexpected port\n", __func__, __LINE__);
      liberate(sc, port_filename_block(port));
      port_filename(port) = NULL;
      port_filename_length(port) = 0;
    }
  if (port_file(port))
    {
#if WITH_WARNINGS
      if ((port_position(port) > 0) &&
	  (fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port)) != (size_t)port_position(port)))
	s7_warn(sc, 64, "fwrite trouble in close-output-port\n");
#else
      if (port_position(port) > 0)
	fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port));
#endif
      if (fflush(port_file(port)) == -1)
	s7_warn(sc, 64, "fflush in close-output-port: %s\n", strerror(errno));
      fclose(port_file(port));
      port_file(port) = NULL;
    }
  port_port(port)->pf = &closed_port_functions;
  port_set_closed(port, true);
  port_position(port) = 0;
}

static void close_output_string(s7_scheme *sc, s7_pointer port)
{
  if (port_data(port))
    {
      port_data(port) = NULL;
      port_data_size(port) = 0;
    }
  port_port(port)->pf = &closed_port_functions;
  port_set_closed(port, true);
  port_position(port) = 0;
}

void close_output_port(s7_scheme *sc, s7_pointer port) {port_close(port)(sc, port);}

void s7_close_output_port(s7_scheme *sc, s7_pointer port)
{
  if ((port == sc->F) || (is_immutable_port(port))) return; /* can these happen? */
  close_output_port(sc, port);
}

s7_pointer g_close_output_port(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer port = car(args);
  if (!is_output_port(port))
    {
      if (port == sc->F) return(sc->unspecified);
      if_method_exists_return_value(sc, port, sc->close_output_port_symbol, args);
      sole_arg_wrong_type_error_nr(sc, sc->close_output_port_symbol, port, an_output_port_or_f_string);
    }
  s7_close_output_port(sc, port);
  return(sc->unspecified);
}


/* -------- read character/line functions moved to s7_scheme_read.c -------- */


/* -------- write character functions -------- */

void resize_port_data(s7_scheme *sc, s7_pointer port, s7_int new_size)
{
  const s7_int loc = port_data_size(port);
  block_t *new_b;
  if (new_size < loc) return;
  if (new_size > sc->max_string_port_length)
    error_nr(sc, make_symbol(sc, "port-too-big", 12),
	     set_elist_3(sc, wrap_string(sc, "string port length has grown past (*s7* 'max-string-port-length): ~D > ~D", 73),
			 wrap_integer(sc, new_size),
			 wrap_integer(sc, sc->max_string_port_length)));
  new_b = reallocate(sc, port_data_block(port), new_size);
  port_data_block(port) = new_b;
  port_data(port) = (uint8_t *)(block_data(new_b));
  port_data_size(port) = new_size;
}

static void string_write_char_resized(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  /* this division looks repetitive, but it is much faster */
  resize_port_data(sc, port, port_data_size(port) * 2);
  port_data(port)[port_position(port)++] = c;
}

static void string_write_char(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  if (port_position(port) < port_data_size(port))
    port_data(port)[port_position(port)++] = c;
  else string_write_char_resized(sc, c, port);
}

static void stdout_write_char(s7_scheme *sc, uint8_t c, s7_pointer port) {fputc(c, stdout);}
static void stderr_write_char(s7_scheme *sc, uint8_t c, s7_pointer port) {fputc(c, stderr);}

static void function_write_char(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  push_stack_direct(sc, OP_NO_VALUES);
  /* sc->args = sc->nil; */
  (*(port_output_function(port)))(sc, c, port);
  unstack_with(sc, OP_NO_VALUES);
  memcpy((void *)sc, (void *)(sc->stack_end), 3 * sizeof(s7_pointer)); /* code/let/args */
}

#ifndef OUTPUT_FILE_PORT_LENGTH
  #define OUTPUT_FILE_PORT_LENGTH 2048
#endif

void inline_file_write_char(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  if (port_position(port) == sc->output_file_port_length)
    {
      fwrite((void *)(port_data(port)), 1, sc->output_file_port_length, port_file(port));
      port_position(port) = 0;
    }
  port_data(port)[port_position(port)++] = c;
}

void file_write_char(s7_scheme *sc, uint8_t c, s7_pointer port) {inline_file_write_char(sc, c, port);}

static void input_write_char(s7_scheme *sc, uint8_t c, s7_pointer port) /* not reachable I think */
{
  sole_arg_wrong_type_error_nr(sc, sc->write_char_symbol, port, an_output_port_string);
}

static void closed_port_write_char(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  sole_arg_wrong_type_error_nr(sc, sc->write_char_symbol, port, an_open_output_port_string);
}


/* -------- write string functions -------- */

static void input_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  sole_arg_wrong_type_error_nr(sc, sc->write_symbol, port, an_output_port_string);
}

static void closed_port_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  sole_arg_wrong_type_error_nr(sc, sc->write_symbol, port, an_open_output_port_string);
}

static void input_display(s7_scheme *sc, const char *s, s7_pointer port)
{
  sole_arg_wrong_type_error_nr(sc, sc->display_symbol, port, an_output_port_string);
}

static void closed_port_display(s7_scheme *sc, const char *s, s7_pointer port)
{
  sole_arg_wrong_type_error_nr(sc, sc->display_symbol, port, an_open_output_port_string);
}

static void stdout_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  if (str[len] == '\0')
    fputs(str, stdout);
  else
    for (s7_int i = 0; i < len; i++)
      fputc(str[i], stdout);
}

static void stderr_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  if (str[len] == '\0')
    fputs(str, stderr);
  else
    for (s7_int i = 0; i < len; i++)
      fputc(str[i], stderr);
}

void string_write_string_resized(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  s7_int new_len = port_position(port) + len;      /* len is known to be non-zero, str might not be 0-terminated */
  resize_port_data(sc, port, new_len * 2);
  memcpy((void *)(port_data(port) + port_position(port)), (const void *)str, len);
  port_position(port) = new_len;
}

static void string_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  if ((S7_DEBUGGING) && (len == 0)) {fprintf(stderr, "string_write_string len == 0\n"); abort();}
  if (port_position(port) + len < port_data_size(port))
    {
      memcpy((void *)(port_data(port) + port_position(port)), (const void *)str, len);
      /* memcpy is much faster than the equivalent while loop, and faster than using the 4-bytes-at-a-time shuffle */
      port_position(port) += len;
    }
  else string_write_string_resized(sc, str, len, port);
}

static void file_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  const s7_int new_len = port_position(port) + len;
  if (new_len >= sc->output_file_port_length)
    {
      if (port_position(port) > 0)
	{
#if WITH_WARNINGS
	  if (fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port)) != (size_t)port_position(port))
	    s7_warn(sc, 64, "fwrite trouble in write-string\n");
#else
	  fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port));
#endif
	  port_position(port) = 0;
	}
      fwrite((const void *)str, 1, len, port_file(port));
    }
  else
    {
      memcpy((void *)(port_data(port) + port_position(port)), (const void *)str, len);
      port_position(port) = new_len;
    }
}

static void string_display(s7_scheme *sc, const char *str, s7_pointer port)
{
  if (str) string_write_string(sc, str, safe_strlen(str), port);
}

static void file_display(s7_scheme *sc, const char *str, s7_pointer port)
{
  if (str)
    {
      if (port_position(port) > 0)
	{
#if WITH_WARNINGS
	  if (fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port)) != (size_t)port_position(port))
	    s7_warn(sc, 64, "fwrite trouble in display\n");
#else
	  fwrite((void *)(port_data(port)), 1, port_position(port), port_file(port));
#endif
	  port_position(port) = 0;
	}
#if WITH_WARNINGS
      if (fputs(str, port_file(port)) == EOF)
	s7_warn(sc, 64, "write to %s: %s\n", port_filename(port), strerror(errno));
#else
      fputs(str, port_file(port));
#endif
    }
}

static void function_display(s7_scheme *sc, const char *str, s7_pointer port)
{
  if (!str) return;
  push_stack_direct(sc, OP_NO_VALUES);
  for (; *str; str++)
    (*(port_output_function(port)))(sc, *str, port);
  unstack_with(sc, OP_NO_VALUES);
  memcpy((void *)sc, (void *)(sc->stack_end), 3 * sizeof(s7_pointer)); /* code/let/args */
}

static void function_write_string(s7_scheme *sc, const char *str, s7_int len, s7_pointer port)
{
  push_stack_direct(sc, OP_NO_VALUES);
  for (s7_int i = 0; i < len; i++)
    (*(port_output_function(port)))(sc, str[i], port);
  unstack_with(sc, OP_NO_VALUES);
  memcpy((void *)sc, (void *)(sc->stack_end), 3 * sizeof(s7_pointer)); /* code/let/args */
}

static void stdout_display(s7_scheme *sc, const char *str, s7_pointer port) {if (str) fputs(str, stdout);}
static void stderr_display(s7_scheme *sc, const char *str, s7_pointer port) {if (str) fputs(str, stderr);}


/* -------- skip-to-newline / white space / name readers moved to s7_scheme_read.c -------- */
token_t file_read_semicolon(s7_scheme *sc, s7_pointer port);
token_t string_read_semicolon(s7_scheme *sc, s7_pointer port);
int32_t s7i_token(s7_scheme *sc) {return(token(sc));}


static void port_set_filename(s7_scheme *sc, s7_pointer port, const char *name, size_t len)
{
  block_t *b = inline_mallocate(sc, len + 1);
  port_filename_block(port) = b;
  port_filename(port) = (char *)block_data(b);
  memcpy((void *)block_data(b), (const void *)name, len);
  port_filename(port)[len] = '\0';
}

block_t *mallocate_port(s7_scheme *sc)
{
  #define PORT_LIST 8 /* sizeof(port_t): 160 */
  block_t *blk = sc->block_lists[PORT_LIST];
  if (blk)
    sc->block_lists[PORT_LIST] = (block_t *)block_next(blk);
  else
    { /* this is mallocate without the index calc */
      blk = mallocate_block(sc);
      block_data(blk) = (void *)permalloc(sc, (size_t)(1 << PORT_LIST));
      block_set_index(blk, PORT_LIST);
    }
  block_set_size(blk, sizeof(port_t));
#if S7_DEBUGGING
  sc->blocks_mallocated[PORT_LIST]++;
#endif
  return(blk);
}

static port_functions_t input_file_functions =
  {file_read_char, input_write_char, input_write_string, file_read_semicolon, file_read_white_space,
   file_read_name, file_read_sharp, file_read_line, input_display, close_input_file};

static port_functions_t input_string_functions_1 =
  {string_read_char, input_write_char, input_write_string, string_read_semicolon, terminated_string_read_white_space,
   string_read_name, string_read_sharp, string_read_line, input_display, close_input_string};

const port_functions_t *s7i_input_file_functions(void) {return(&input_file_functions);}
const port_functions_t *s7i_input_string_functions_1(void) {return(&input_string_functions_1);}
block_t *s7i_mallocate_port(s7_scheme *sc) {return(mallocate_port(sc));}
void s7i_port_set_filename(s7_scheme *sc, s7_pointer port, const char *name, s7_int len) {port_set_filename(sc, port, name, (size_t)len);}


/* -------------------------------- open-input-file -------------------------------- */
int32_t s7i_remember_file_name(s7_scheme *sc, const char *file)
{
  for (int32_t i = 0; i <= sc->file_names_top; i++)
    if (safe_strcmp(file, string_value(sc->file_names[i])))
      return(i);

  sc->file_names_top++;
  if (sc->file_names_top >= sc->file_names_size)
    {
      int32_t old_size = 0;
      /* what if file_names_size is greater than file_bits in pair|profile_file? */
      if (sc->file_names_size == 0)
	{
	  sc->file_names_size = INITIAL_FILE_NAMES_SIZE;
	  sc->file_names = (s7_pointer *)Malloc(sc->file_names_size * sizeof(s7_pointer));
	}
      else
	{
	  old_size = sc->file_names_size;
	  sc->file_names_size *= 2;
	  sc->file_names = (s7_pointer *)Realloc(sc->file_names, sc->file_names_size * sizeof(s7_pointer));
	}
      for (int32_t i = old_size; i < sc->file_names_size; i++)
	sc->file_names[i] = sc->F;
    }
  sc->file_names[sc->file_names_top] = s7_make_semipermanent_string(sc, file);
  return(sc->file_names_top);
}

static void close_stdin(s7_scheme *sc, s7_pointer port) {return;}
static void close_stdout(s7_scheme *sc, s7_pointer port) {return;}
static void close_stderr(s7_scheme *sc, s7_pointer port) {return;}

static const port_functions_t stdin_functions =
  {file_read_char, input_write_char, input_write_string, file_read_semicolon, file_read_white_space,
   file_read_name, file_read_sharp, stdin_read_line, input_display, close_stdin};

static const port_functions_t stdout_functions =
  {output_read_char, stdout_write_char, stdout_write_string, NULL, NULL, NULL, NULL, output_read_line, stdout_display, close_stdout};

static const port_functions_t stderr_functions =
  {output_read_char, stderr_write_char, stderr_write_string, NULL, NULL, NULL, NULL, output_read_line, stderr_display, close_stderr};

static s7_pointer alloc_standard_output_port(s7_scheme *sc)
{
  const s7_pointer port = alloc_pointer(sc);
  set_full_type(port, T_OUTPUT_PORT | T_IMMUTABLE | T_UNHEAP);
  port_port(port) = (port_t *)Calloc(1, sizeof(port_t));
  port_type(port) = file_port;
  port_data(port) = NULL;
  port_data_block(port) = NULL;
  port_set_closed(port, false);
  port_line_number(port) = 0;
  port_needs_free(port) = false;
  return(port);
}

void init_standard_ports(s7_scheme *sc)
{
  s7_pointer port;
  /* standard output */
  port = alloc_standard_output_port(sc);
  port_filename_length(port) = 8;
  port_set_filename(sc, port, "*stdout*", 8);
  port_file_number(port) = s7i_remember_file_name(sc, port_filename(port)); /* these numbers need to be correct for the evaluator (*function* data) */
  port_file(port) = stdout;
  port_port(port)->pf = &stdout_functions;
  sc->standard_output = port;

  /* standard error */
  port = alloc_standard_output_port(sc);
  port_filename_length(port) = 8;
  port_set_filename(sc, port, "*stderr*", 8);
  port_file_number(port) = s7i_remember_file_name(sc, port_filename(port));
  port_file(port) = stderr;
  port_port(port)->pf = &stderr_functions;
  sc->standard_error = port;

  /* standard input */
  port = alloc_pointer(sc);
  set_full_type(port, T_INPUT_PORT | T_IMMUTABLE | T_UNHEAP);
  port_port(port) = (port_t *)Calloc(1, sizeof(port_t));
  port_type(port) = file_port;
  port_set_closed(port, false);
  port_set_string_or_function(port, sc->nil);
  port_filename_length(port) = 7;
  port_set_filename(sc, port, "*stdin*", 7);
  port_file_number(port) = s7i_remember_file_name(sc, port_filename(port));
  port_line_number(port) = 0;
  port_file(port) = stdin;
  port_data_block(port) = NULL;
  port_needs_free(port) = false;
  port_port(port)->pf = &stdin_functions;
  sc->standard_input = port;

  s7_define_variable_with_documentation(sc, "*stdin*", sc->standard_input, "*stdin* is the built-in input port, C's stdin");
  s7_define_variable_with_documentation(sc, "*stdout*", sc->standard_output, "*stdout* is the built-in buffered output port, C's stdout");
  s7_define_variable_with_documentation(sc, "*stderr*", sc->standard_error, "*stderr* is the built-in unbuffered output port, C's stderr");

  set_current_input_port(sc, sc->standard_input);
  set_current_output_port(sc, sc->standard_output);
  set_current_error_port(sc, sc->standard_error);
  sc->current_file = NULL;
  sc->current_line = -1;
}


/* -------------------------------- open-output-file -------------------------------- */
static const port_functions_t output_file_functions =
  {output_read_char, file_write_char, file_write_string, NULL, NULL, NULL, NULL, output_read_line, file_display, close_output_file};

const port_functions_t *s7i_output_file_functions(void) {return(&output_file_functions);}
void s7i_file_error_nr(s7_scheme *sc, const char *caller, const char *descr, const char *name) {file_error_nr(sc, caller, descr, name);}

/* -------------------------------- open-input-string -------------------------------- */

/* a version of string ports using a pointer to the current location and a pointer to the end
 *   (rather than an integer for both, indexing from the base string) was not faster.
 */

static const port_functions_t input_string_functions =
  {string_read_char, input_write_char, input_write_string, string_read_semicolon, terminated_string_read_white_space,
   string_read_name_no_free, string_read_sharp,	string_read_line, input_display, close_simple_input_string};

s7_pointer open_input_string(s7_scheme *sc, const char *input_string, s7_int len)
{
  s7_pointer port;
  block_t *b = mallocate_port(sc);
  new_cell(sc, port, T_INPUT_PORT);
  port_block(port) = b;
  port_port(port) = (port_t *)block_data(b);
  port_type(port) = string_port;
  port_set_binary(port, false);
  port_set_closed(port, false);
  port_set_string_or_function(port, sc->nil);
  port_data(port) = (uint8_t *)input_string;
  port_data_block(port) = NULL;
  port_data_size(port) = len;
  port_position(port) = 0;
  port_filename_block(port) = NULL;
  port_filename_length(port) = 0;
  port_filename(port) = NULL;
  port_file_number(port) = 0;
  port_line_number(port) = 0;
  port_file(port) = NULL;
  port_needs_free(port) = false;
#if S7_DEBUGGING
  if ((len > 0) && (input_string[len] != '\0'))
    {
      fprintf(stderr, "%s%s[%d]: input_string is not terminated: len: %" ld64 ", at end: %c%c, str: %s%s\n",
	      bold_text, __func__, __LINE__, len, input_string[len - 1], input_string[len], input_string, unbold_text);
      if (sc->stop_at_error) abort();
    }
#endif
  port_port(port)->pf = &input_string_functions;
  add_input_string_port(sc, port);
  return(port);
}

/* inline */ s7_pointer open_and_protect_input_string(s7_scheme *sc, s7_pointer str)
{
  s7_pointer port = open_input_string(sc, string_value(str), string_length(str));
  port_set_string_or_function(port, str);
  return(port);
}

s7_pointer s7_open_input_string(s7_scheme *sc, const char *input_string)
{
  return(open_input_string(sc, input_string, safe_strlen(input_string)));
}

s7_pointer g_open_input_string(s7_scheme *sc, s7_pointer args)
{
  s7_pointer input_string = car(args);
  if (!is_string(input_string))
    return(sole_arg_method_or_bust(sc, input_string, sc->open_input_string_symbol, args, sc->type_names[T_STRING]));
  return(open_and_protect_input_string(sc, input_string));
}


/* -------------------------------- open-output-string -------------------------------- */
/* the large majority (> 99% in my tests) of the output strings have less than 128 chars when the port is finally closed
 *   256 is slightly slower (the calloc time below dominates the realloc time in string_write_string)
 *   64 is much slower (realloc dominates)
 */

const port_functions_t output_string_functions =
  {output_read_char, string_write_char, string_write_string, NULL, NULL, NULL, NULL, output_read_line, string_display, close_output_string};

s7_pointer s7_open_output_string(s7_scheme *sc)
{
  s7_pointer port;
  block_t *b = mallocate_port(sc);
  block_t *block = inline_mallocate(sc, sc->initial_string_port_length);
  new_cell(sc, port, T_OUTPUT_PORT);
  port_block(port) = b;
  port_port(port) = (port_t *)block_data(b);
  port_type(port) = string_port;
  port_set_binary(port, false);
  port_set_closed(port, false);
  port_data_size(port) = sc->initial_string_port_length;
  port_data_block(port) = block;
  port_data(port) = (uint8_t *)(block_data(block));
  port_data(port)[0] = '\0';        /* in case s7_get_output_string before any output */
  port_position(port) = 0;
  port_needs_free(port) = true;
  port_filename_block(port) = NULL;
  port_filename_length(port) = 0;   /* protect against (port-filename (open-output-string)) */
  port_filename(port) = NULL;
  port_port(port)->pf = &output_string_functions;
  add_output_port(sc, port);
  return(port);
}

/* -------------------------------- get-output-string -------------------------------- */
const char *s7_get_output_string(s7_scheme *sc, s7_pointer port)
{
  port_data(port)[port_position(port)] = '\0';
  return((const char *)port_data(port));
}

s7_pointer s7_output_string(s7_scheme *sc, s7_pointer port)
{
  port_data(port)[port_position(port)] = '\0';
  if (port_position(port) == 0) return(nil_string);
  return(make_string_with_length(sc, (const char *)port_data(port), port_position(port)));
}

static inline void check_get_output_string_port(s7_scheme *sc, s7_pointer port)
{
  if (port_is_closed(port))
    wrong_type_error_nr(sc, sc->get_output_string_symbol, 1, port, wrap_string(sc, "an active (open) string port", 28));
  if (port_position(port) > sc->max_string_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "get-output-string port-position ~D is greater than (*s7* 'max-string-length), ~D", 80),
			 wrap_integer(sc, port_position(port)), wrap_integer(sc, sc->max_string_length)));
}
/* if pos>max and clear, where should the clear be?  Not here because we might want to see output in error handler.
 *   similarly below if pos>size how can we call make_string (out-of-bounds) and ignore error?
 *   if pos>size shouldn't we raise an error somewhere?
 */

s7_pointer g_get_output_string(s7_scheme *sc, s7_pointer args)
{
  s7_pointer port;
  bool clear_port = false;
  port = car(args);
  if (port == sc->F)
    {
      s7_pointer clear;
      if ((is_null(cdr(args))) || (is_boolean(cadr(args)))) return(nil_string);
      clear = cadr(args);
      if_method_exists_return_value(sc, clear, sc->get_output_string_symbol, set_mlist_2(sc, port, clear));
      wrong_type_error_nr(sc, sc->get_output_string_symbol, 2, clear, sc->type_names[T_BOOLEAN]);
    }
  if ((!is_output_port(port)) || (!is_string_port(port)))
    {
      if_method_exists_return_value(sc, port, sc->get_output_string_symbol, args);
      wrong_type_error_nr(sc, sc->get_output_string_symbol, 1, port, wrap_string(sc, "an open string output port or #f", 32));
    }
  check_get_output_string_port(sc, port);
  if (is_pair(cdr(args)))
    {
      s7_pointer clear = cadr(args);
      if (!is_boolean(clear))
	{
	  if_method_exists_return_value(sc, clear, sc->get_output_string_symbol, set_mlist_2(sc, port, clear));
	  wrong_type_error_nr(sc, sc->get_output_string_symbol, 2, clear, sc->type_names[T_BOOLEAN]);
	}
      clear_port = (clear == sc->T);
    }
  if ((clear_port) &&
      (port_position(port) < port_data_size(port)))
    {
      block_t *block;
      s7_pointer result = block_to_string(sc, port_data_block(port), port_position(port));
      /* this is slightly faster than make_string_with_length(sc, (char *)(port_data(port)), port_position(port)): we're trading a mallocate for a memcpy */
      port_data_size(port) = sc->initial_string_port_length;
      block = inline_mallocate(sc, port_data_size(port));
      port_data_block(port) = block;
      port_data(port) = (uint8_t *)(block_data(block));
      port_position(port) = 0;
      port_data(port)[0] = '\0';
      return(result);
    }
  if (port_position(port) == 0) return(nil_string);
  return(make_string_with_length(sc, (const char *)port_data(port), port_position(port)));
}

void op_get_output_string(s7_scheme *sc)
{
  const s7_pointer port = sc->code;
  if (!is_output_port(port))
    wrong_type_error_nr(sc, sc->with_output_to_string_symbol, 1, port, wrap_string(sc, "an open string output port", 26));
  check_get_output_string_port(sc, port);

  /* nil_string here is tricky (need liberate etc) */
  if (port_position(port) >= port_data_size(port)) /* can the > part happen? */
    sc->value = block_to_string(sc, reallocate(sc, port_data_block(port), port_position(port) + 1), port_position(port));
  else sc->value = block_to_string(sc, port_data_block(port), port_position(port));
  /* block_to_string attaches the port's data_block to the string for later free */
  port_data(port) = NULL;
  port_data_size(port) = 0;
  port_data_block(port) = NULL;
  port_needs_free(port) = false;
}

s7_pointer g_get_output_string_uncopied(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer port = car(args);
  if ((!is_output_port(port)) || (!is_string_port(port)))
    {
      if (port == sc->F) return(nil_string);
      return(method_or_bust_p(sc, port, sc->get_output_string_symbol, wrap_string(sc, "an output string port", 21)));
    }
  check_get_output_string_port(sc, port);
  port_data(port)[port_position(port)] = '\0'; /* wrap_string can't do this, and (for example) open_input_string wants terminated strings */
  if (port_position(port) == 0) return(nil_string);
  return(wrap_string(sc, (const char *)port_data(port), port_position(port)));
}


/* -------------------------------- open-input-function -------------------------------- */
s7_pointer g_closed_input_function_port(s7_scheme *sc, s7_pointer unused_args)
{
  error_nr(sc, sc->wrong_type_arg_symbol,
	   set_elist_1(sc, wrap_string(sc, "attempt to read from a closed input-function port", 49)));
  return(NULL);
}

static void close_input_function_port(s7_scheme *sc, s7_pointer port)
{
  port_port(port)->pf = &closed_port_functions;
  port_set_string_or_function(port, sc->closed_input_function); /* from s7_make_function so it is GC-protected */
  port_set_closed(port, true);
}

static const port_functions_t input_function_functions =
  {function_read_char, input_write_char, input_write_string, NULL, NULL, NULL, NULL, function_read_line, input_display, close_input_function_port};

static void function_port_set_defaults(s7_pointer port)
{
  port_type(port) = function_port;
  port_set_binary(port, false);
  port_data(port) = NULL;
  port_data_block(port) = NULL;
  port_set_closed(port, false);
  port_needs_free(port) = false;
  port_filename_block(port) = NULL; /* next three protect against port-filename misunderstandings */
  port_filename(port) = NULL;
  port_filename_length(port) = 0;
  port_file_number(port) = 0;
  port_line_number(port) = 0;
  port_file(port) = NULL;
  port_buf_pos(port) = 0;
  port_buf_len(port) = 0;
}

s7_pointer s7_open_input_function(s7_scheme *sc, s7_pointer (*function)(s7_scheme *sc, s7_read_t read_choice, s7_pointer port))
{
  s7_pointer port;
  block_t *b = mallocate_port(sc);
  new_cell(sc, port, T_INPUT_PORT);
  port_block(port) = b;
  port_port(port) = (port_t *)block_data(b);
  function_port_set_defaults(port);
  port_set_string_or_function(port, sc->nil);
  port_input_function(port) = function;
  port_port(port)->pf = &input_function_functions;
  add_input_port(sc, port);
  return(port);
}

void init_open_input_function_choices(s7_scheme *sc)
{
  sc->open_input_function_choices[S7_READ] = sc->read_symbol;
  sc->open_input_function_choices[S7_READ_CHAR] = sc->read_char_symbol;
  sc->open_input_function_choices[S7_READ_LINE] = sc->read_line_symbol;
  sc->open_input_function_choices[S7_PEEK_CHAR] = sc->peek_char_symbol;
#if !WITH_PURE_S7
  sc->open_input_function_choices[S7_IS_CHAR_READY] = sc->is_char_ready_symbol;
#endif
}

static s7_pointer input_scheme_function_wrapper(s7_scheme *sc, s7_read_t read_choice, s7_pointer port)
{
  return(s7_apply_function(sc, port_string_or_function(port), set_plist_1(sc, sc->open_input_function_choices[(int)read_choice])));
}

s7_pointer g_open_input_function(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer func = car(args);
  if (!is_any_procedure(func)) /* is_procedure is too lenient: we need to flag (open-input-function (block)) for example */
    return(method_or_bust_p(sc, func, sc->open_input_function_symbol, a_procedure_string));
  if (!s7_is_aritable(sc, func, 1))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "input-function-port function, ~A, should take one argument", 58), func));
  {
    s7_pointer port = s7_open_input_function(sc, input_scheme_function_wrapper);
    port_set_string_or_function(port, func);
    return(port);
  }
}


/* -------------------------------- open-output-function -------------------------------- */
s7_pointer g_closed_output_function_port(s7_scheme *sc, s7_pointer unused_args)
{
  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_1(sc, wrap_string(sc, "attempt to write to a closed output-function port", 49)));
  return(NULL);
}

static void close_output_function_port(s7_scheme *sc, s7_pointer port)
{
  port_port(port)->pf = &closed_port_functions;
  port_set_string_or_function(port, sc->closed_output_function);
  port_set_closed(port, true);
}

static const port_functions_t output_function_functions =
  {output_read_char, function_write_char, function_write_string, NULL, NULL, NULL, NULL, output_read_line, function_display, close_output_function_port};

s7_pointer s7_open_output_function(s7_scheme *sc, void (*function)(s7_scheme *sc, uint8_t c, s7_pointer port))
{
  s7_pointer port;
  block_t *b = mallocate_port(sc);
  new_cell(sc, port, T_OUTPUT_PORT);
  port_block(port) = b;
  port_port(port) = (port_t *)block_data(b);
  function_port_set_defaults(port);
  port_output_function(port) = function;
  port_set_string_or_function(port, sc->nil);
  port_port(port)->pf = &output_function_functions;
  add_output_port(sc, port);
  return(port);
}

static void output_scheme_function_wrapper(s7_scheme *sc, uint8_t c, s7_pointer port)
{
  s7_apply_function(sc, port_string_or_function(port), set_plist_1(sc, make_integer(sc, c)));
}

s7_pointer g_open_output_function(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer func = car(args);
  if (!is_any_procedure(func))
    return(method_or_bust_p(sc, func, sc->open_output_function_symbol, a_procedure_string));
  if (!s7_is_aritable(sc, func, 1))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "output-function-port function, ~A, should take one argument", 59), func));
  {
    s7_pointer port = s7_open_output_function(sc, output_scheme_function_wrapper);
    port_set_string_or_function(port, func);
    mark_function[T_OUTPUT_PORT] = mark_output_port;
    return(port);
  }
}


/* -------- current-input-port stack -------- */
#define INPUT_PORT_STACK_INITIAL_SIZE 4

/* inline */ void push_input_port(s7_scheme *sc, s7_pointer new_port)
{
  if (sc->input_port_stack_loc >= sc->input_port_stack_size)
    {
      sc->input_port_stack_size *= 2;
      sc->input_port_stack = (s7_pointer *)Realloc(sc->input_port_stack, sc->input_port_stack_size * sizeof(s7_pointer));
    }
  sc->input_port_stack[sc->input_port_stack_loc++] = current_input_port(sc);
  set_current_input_port(sc, new_port);
}

void pop_input_port(s7_scheme *sc)
{
  set_current_input_port(sc, (sc->input_port_stack_loc > 0) ? sc->input_port_stack[--(sc->input_port_stack_loc)] : sc->standard_input);
}

/* Export helper functions for s7_scheme_base.c */
const char *s7i_an_input_port_string(void) {return("an input port");}
const char *s7i_a_boolean_string(void) {return("a boolean");}

s7_pointer s7i_an_input_port_string_obj(void) {return(an_input_port_string);}
s7_pointer s7i_an_open_input_port_string_obj(void) {return(an_open_input_port_string);}

/* their H_/Q_ doc/signature macros stay here: defun() in init_s7 references them below */

/* -------------------------------- write-char -------------------------------- */
void port_write_unicode_char(s7_scheme *sc, uint32_t c, s7_pointer port)
{
  if (c < 0x80)
    port_write_character(port)(sc, (uint8_t)c, port);
  else if (c < 0x800)
    {
      char buf[2];
      buf[0] = 0xC0 | (c >> 6);
      buf[1] = 0x80 | (c & 0x3F);
      port_write_string(port)(sc, buf, 2, port);
    }
  else if (c < 0x10000)
    {
      char buf[3];
      buf[0] = 0xE0 | (c >> 12);
      buf[1] = 0x80 | ((c >> 6) & 0x3F);
      buf[2] = 0x80 | (c & 0x3F);
      port_write_string(port)(sc, buf, 3, port);
    }
  else
    {
      char buf[4];
      buf[0] = 0xF0 | (c >> 18);
      buf[1] = 0x80 | ((c >> 12) & 0x3F);
      buf[2] = 0x80 | ((c >> 6) & 0x3F);
      buf[3] = 0x80 | (c & 0x3F);
      port_write_string(port)(sc, buf, 4, port);
    }
}

/* (with-output-to-string (lambda () (write-char #\space))) -> " "
 * (with-output-to-string (lambda () (write #\space))) -> "#\\space"
 * (with-output-to-string (lambda () (display #\space))) -> " "
 * is this correct?  It's what Guile does.  write-char is actually display-char.
 */
/* should write-char, write, write-string, display, and newline count newlines for port-line-number?  Currently we only accept input ports */

/* -------------------------------- read -------------------------------- */




s7_pointer s7i_eval(s7_scheme *sc, s7_int op) {return(eval(sc, (opcode_t)op));}  /* bridge for s7_scheme_read.c */

/* -------------------------------- call-with-input-string -------------------------------- */
static s7_pointer call_with_input(s7_scheme *sc, s7_pointer port, s7_pointer args)
{
  const s7_pointer proc = cadr(args);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  call_with_input %s %s\n", display(car(args)), display(proc));
  port_set_string_or_function(port, car(args));
  push_stack(sc, OP_UNWIND_INPUT, sc->unused, port); /* #<unused> here is a marker (needed) */
  push_stack(sc, OP_APPLY, list_1(sc, port), proc);
  return(sc->F);
}

s7_pointer g_call_with_input_string(s7_scheme *sc, s7_pointer args)
{
  /* (call-with-input-string "44" (lambda (p) (+ 1 (read p)))) -> 45 */

  const s7_pointer str = car(args), proc = cadr(args);
  if (!is_string(str))
    return(method_or_bust(sc, str, sc->call_with_input_string_symbol, args, sc->type_names[T_STRING], 1));
  if (!is_procedure(proc))
    if_method_exists_return_value(sc, proc, sc->call_with_input_string_symbol, args);
  if (!s7_is_aritable(sc, proc, 1))
    wrong_type_error_nr(sc, sc->call_with_input_string_symbol, 2, proc,
			wrap_string(sc, "a procedure of one argument (the port)", 38));
  if ((s7i_is_continuation(proc)) || (s7i_is_goto(proc)))
    wrong_type_error_nr(sc, sc->call_with_input_string_symbol, 2, proc, a_normal_procedure_string);
  return(call_with_input(sc, open_and_protect_input_string(sc, str), args));
}


/* -------------------------------- call-with-input-file -------------------------------- */
s7_pointer g_call_with_input_file(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer str = car(args), proc = cadr(args);
  if (!is_string(str))
    return(method_or_bust(sc, str, sc->call_with_input_file_symbol, args, sc->type_names[T_STRING], 1));
  if (!is_procedure(proc))
    if_method_exists_return_value(sc, proc, sc->call_with_input_file_symbol, args);
  if (!s7_is_aritable(sc, proc, 1))
    wrong_type_error_nr(sc, sc->call_with_input_file_symbol, 2, proc,
			wrap_string(sc, "a procedure of one argument (the port)", 38));
  if ((s7i_is_continuation(proc)) || (s7i_is_goto(proc)))
    wrong_type_error_nr(sc, sc->call_with_input_file_symbol, 2, proc, a_normal_procedure_string);
  return(call_with_input(sc, open_input_file_1(sc, string_value(str), "r", "call-with-input-file"), args));
}


/* -------------------------------- with-input-from-string -------------------------------- */
static s7_pointer with_input(s7_scheme *sc, s7_pointer port, s7_pointer args)
{
  const s7_pointer old_input_port = current_input_port(sc);
  set_current_input_port(sc, port);
  port_set_string_or_function(port, car(args));
  push_stack(sc, OP_UNWIND_INPUT, old_input_port, port);
  push_stack(sc, OP_APPLY, sc->nil, cadr(args));
  return(sc->F);
}

s7_int procedure_required_args(s7_scheme *sc, s7_pointer x)
{
  switch (type(x))
    {
    case T_C_FUNCTION: return(c_function_min_args(x));
    case T_C_MACRO:    return(c_macro_min_args(x));
    case T_CLOSURE: case T_MACRO: case T_BACRO:
      if (closure_arity_unknown(x))
	closure_set_arity(x, s7_list_length(sc, closure_pars(x)));
      return(s7_int_abs(closure_arity(x)));
    }
  return(0);
}

s7_pointer g_with_input_from_string(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer str = car(args), proc = cadr(args);
  if (!is_string(str))
    return(method_or_bust(sc, str, sc->with_input_from_string_symbol, args, sc->type_names[T_STRING], 1));
  if (is_eq_initial_c_function_data(sc->read_symbol, proc)) /* was global_value 11-June-24 */
    {
      if (string_length(str) == 0) return(eof_object);
      push_input_port(sc, current_input_port(sc));
      set_current_input_port(sc, open_and_protect_input_string(sc, str));
      port_set_string_or_function(current_input_port(sc), str);
      push_stack(sc, OP_UNWIND_INPUT, sc->unused, current_input_port(sc));
      push_stack_op_let(sc, OP_READ_DONE);
      push_stack_op_let(sc, OP_READ_INTERNAL);
      return(current_input_port(sc));
    }
  if (!is_thunk(sc, proc))
    {
      if (is_any_procedure(proc))        /* i.e. c_function, lambda, macro, etc */
	{
	  s7_pointer req_args = wrap_integer(sc, procedure_required_args(sc, proc));
	  error_nr(sc, sc->wrong_type_arg_symbol,
		   set_elist_4(sc, wrap_string(sc, "~A requires ~D argument~P, but with-input-from-string's second argument should be a thunk", 89),
			       proc, req_args, req_args));
	}
      else return(method_or_bust(sc, proc, sc->with_input_from_string_symbol, args, a_thunk_string, 2));
    }
  /* since the arguments are evaluated before we get here, we can get some confusing situations:
   *   (with-input-from-string "#x2.1" (read))
   *     (read) -> whatever it can get from the current input port!
   *     ";with-input-from-string argument 2, #<eof>, is untyped but should be a thunk"
   *   (with-input-from-string "" (read-line)) -> hangs awaiting stdin input
   * also this can't be split into wifs and wifs_read because we need the runtime value of 'read
   */
  return(with_input(sc, open_and_protect_input_string(sc, str), args));
}


/* -------------------------------- with-input-from-file -------------------------------- */
s7_pointer g_with_input_from_file(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer str = car(args), proc = cadr(args);
  if (!is_string(str))
    return(method_or_bust(sc, str, sc->with_input_from_file_symbol, args, sc->type_names[T_STRING], 1));
  if (!is_thunk(sc, proc))
    {
      if (is_any_procedure(proc))        /* i.e. c_function, lambda, macro, etc */
	{
	  s7_pointer req_args = wrap_integer(sc, procedure_required_args(sc, proc));
	  error_nr(sc, sc->wrong_type_arg_symbol,
		   set_elist_4(sc, wrap_string(sc, "~A requires ~D argument~P, but with-input-from-file's second argument should be a thunk", 87),
			       proc, req_args, req_args));
	}
      else return(method_or_bust(sc, proc, sc->with_input_from_file_symbol, args, a_thunk_string, 2));
    }
  return(with_input(sc, open_input_file_1(sc, string_value(str), "r", "with-input-from-file"), args));
}

s7_pointer with_string_in(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer old_port = current_input_port(sc);
  set_current_input_port(sc, open_and_protect_input_string(sc, sc->value));
  push_stack(sc, OP_UNWIND_INPUT, old_port, current_input_port(sc));
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  return(opt2_pair(sc->code));
}

s7_pointer with_file_in(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer old_port = current_input_port(sc);
  set_current_input_port(sc, open_input_file_1(sc, string_value(sc->value), "r", "with-input-from-file"));
  push_stack(sc, OP_UNWIND_INPUT, old_port, current_input_port(sc));
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  return(opt2_pair(sc->code));
}

s7_pointer with_file_out(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer old_port = current_output_port(sc);
  set_current_output_port(sc, s7_open_output_file(sc, string_value(sc->value), "w"));
  push_stack(sc, OP_UNWIND_OUTPUT, old_port, current_output_port(sc));
  set_curlet(sc, make_let(sc, sc->curlet));
  return(opt2_pair(sc->code));
}

s7_pointer call_string_in(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer port = open_and_protect_input_string(sc, sc->value);
  push_stack(sc, OP_UNWIND_INPUT, sc->unused, port);
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt3_sym(sc->code), port));
  return(opt2_pair(sc->code));
}

s7_pointer call_file_in(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer port = open_input_file_1(sc, string_value(sc->value), "r", "with-input-from-file");
  push_stack(sc, OP_UNWIND_INPUT, sc->unused, port);
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt3_sym(sc->code), port));
  return(opt2_pair(sc->code));
}

s7_pointer call_file_out(s7_scheme *sc, s7_pointer unused_args)
{
  const s7_pointer port = s7_open_output_file(sc, string_value(sc->value), "w");
  push_stack(sc, OP_UNWIND_OUTPUT, sc->unused, port);
  set_curlet(sc, make_let_with_slot(sc, sc->curlet, opt3_sym(sc->code), port));
  return(opt2_pair(sc->code));
}

s7_pointer c_function_name_to_symbol(s7_scheme *sc, s7_pointer func)
{
  if ((is_c_function(func)) || (is_c_macro(func)))
    return(c_function_symbol(func));  /* c_function* uses c_sym slot for arg_names */
  if ((S7_DEBUGGING) && (!is_c_function_star(func))) fprintf(stderr, "%s[%d]: %s is not a c-function-star\n", __func__, __LINE__, display(func));
  return(make_symbol(sc, c_function_name(func), c_function_name_length(func))); /* c_function* */
}


void op_with_io_1_method(s7_scheme *sc)
{
  const s7_pointer let = sc->value;
  if (has_active_methods(sc, let))
    {
      s7_pointer method = car(sc->code);
      if (is_c_function(method))            /* #_call-with-input-string et al */
	method = c_function_symbol(method);
      push_stack(sc, OP_GC_PROTECT, let, sc->code);
      sc->code = caddr(sc->code);
      sc->value = op_lambda(sc, sc->code);  /* don't unstack */
      sc->value = find_and_apply_method(sc, let, method, list_2(sc, let, sc->value));
    }
  else
    if (is_symbol(car(sc->code)))           /* might be e.g. #_call-with-input-string so use c_function_name */
      wrong_type_error_nr(sc, car(sc->code), 1, let, sc->type_names[T_STRING]);
    else wrong_type_error_nr(sc, wrap_string(sc, c_function_name(car(sc->code)), c_function_name_length(car(sc->code))), 1, let, sc->type_names[T_STRING]);
}

bool op_with_io_op(s7_scheme *sc)
{
  sc->value = cadr(sc->code);
  if (is_string(sc->value))
    {
      sc->code = op_with_io_1(sc);
      return(false);
    }
  push_stack_no_args_direct(sc, OP_WITH_IO_1);
  sc->code = sc->value;
  return(true);
}

void op_with_output_to_string(s7_scheme *sc)
{
  const s7_pointer old_port = current_output_port(sc);
  set_current_output_port(sc, s7_open_output_string(sc));
  push_stack(sc, OP_UNWIND_OUTPUT, old_port, current_output_port(sc));
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  push_stack(sc, OP_GET_OUTPUT_STRING, old_port, current_output_port(sc));
  sc->code = opt2_pair(sc->code);
}

void op_call_with_output_string(s7_scheme *sc)
{
  s7_pointer port = s7_open_output_string(sc);
  push_stack(sc, OP_UNWIND_OUTPUT, sc->unused, port);
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt3_sym(sc->code), port));
  push_stack(sc, OP_GET_OUTPUT_STRING, sc->unused, port);
  sc->code = opt2_pair(sc->code);
}

