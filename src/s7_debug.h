/* s7_debug.h - internal declarations for s7_debug (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_DEBUG_H
#define S7_DEBUG_H

#include "s7.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer g_profile_out(s7_scheme *sc, s7_pointer args);
s7_pointer g_profile_in(s7_scheme *sc, s7_pointer args);
s7_pointer profile_info_out(s7_scheme *sc);
s7_pointer clear_profile_info(s7_scheme *sc);
s7_pointer make_profile_info(s7_scheme *sc);

#ifdef __cplusplus
}
#endif

#endif /* S7_DEBUG_H */
