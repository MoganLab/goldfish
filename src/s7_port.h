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

#include "s7.h"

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

s7_pointer g_get_output_string(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#endif /* S7_PORT_H */
