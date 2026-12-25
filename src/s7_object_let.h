/* s7_object_let.h - object->let and object->list declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OBJECT_LET_H
#define S7_OBJECT_LET_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer object_to_list(s7_scheme *sc, s7_pointer obj);
s7_pointer object_to_let_p_p(s7_scheme *sc, s7_pointer obj);

#ifdef __cplusplus
}
#endif

#endif
