/* s7_object_seq_ops.h - generic reverse, fill! and append declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OBJECT_SEQ_OPS_H
#define S7_OBJECT_SEQ_OPS_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer reverse_p_p(s7_scheme *sc, s7_pointer obj);
s7_pointer s7_fill(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_vector_append(s7_scheme *sc, s7_pointer args, uint8_t typ, s7_pointer caller);
s7_pointer s7_append(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer append_p_ppp(s7_scheme *sc, s7_pointer p1, s7_pointer p2, s7_pointer p3);
s7_pointer append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);

#ifdef __cplusplus
}
#endif

#endif
