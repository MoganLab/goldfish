/* s7_optimizer.h - internal optimizer declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OPTIMIZER_H
#define S7_OPTIMIZER_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef struct opt_funcs_t opt_funcs_t;

opt_funcs_t *s7i_alloc_semipermanent_opt_func(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#endif
