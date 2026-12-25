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
#include "s7_port.h"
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
