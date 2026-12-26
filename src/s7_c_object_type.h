/* s7_c_object_type.h - c-object type system declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_C_OBJECT_TYPE_H
#define S7_C_OBJECT_TYPE_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

void fallback_free(void *value);
void fallback_mark(void *value);
s7_pointer fallback_ref(s7_scheme *sc, s7_pointer args);
s7_pointer fallback_set(s7_scheme *sc, s7_pointer args);
s7_pointer fallback_length(s7_scheme *sc, s7_pointer obj);
void apply_c_object(s7_scheme *sc);
bool op_implicit_c_object_ref_a(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#endif
