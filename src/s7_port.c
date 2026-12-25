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
