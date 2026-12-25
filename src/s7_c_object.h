/* s7_c_object.h - C Object access declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef S7_C_OBJECT_H
#define S7_C_OBJECT_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Scheme primitives (g_*): registered in s7.c via defun/bool_defun, implemented here. */
s7_pointer g_is_c_object(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_object_type(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_object_let(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#endif /* S7_C_OBJECT_H */
