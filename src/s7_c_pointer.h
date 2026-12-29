/* s7_c_pointer.h - C Pointer access declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef S7_C_POINTER_H
#define S7_C_POINTER_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

/* Scheme primitives (g_*): registered in s7.c via defun, implemented here. */
s7_pointer g_is_c_pointer(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_pointer_info(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_pointer_type(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_pointer_weak1(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_pointer_weak2(s7_scheme *sc, s7_pointer args);

/* Optimized p_p accessors: registered in s7.c via s7_set_p_p_function.
 * method_or_bust_lp is the special low-overhead method dispatch variant kept in s7.c
 * (see comment there: "overhead goes berserk in callgrind if using the simpler method_or_bust_p"). */
s7_pointer c_pointer_info_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer c_pointer_type_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer c_pointer_weak1_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer c_pointer_weak2_p_p(s7_scheme *sc, s7_pointer cptr);

#ifdef __cplusplus
}
#endif


/* Functions migrated from src/s7.c */
void *s7_c_pointer_with_type(s7_scheme *sc, s7_pointer cptr, s7_pointer expected_type, const char *caller, s7_int argnum);
s7_pointer s7_make_c_pointer_with_type(s7_scheme *sc, void *ptr, s7_pointer type, s7_pointer info);
s7_pointer s7_make_c_pointer(s7_scheme *sc, void *ptr);
s7_pointer s7_make_c_pointer_wrapper_with_type(s7_scheme *sc, void *ptr, s7_pointer type, s7_pointer info);
s7_pointer method_or_bust_lp(s7_scheme *sc, s7_pointer obj, s7_pointer method, uint8_t typ);
s7_pointer g_c_pointer(s7_scheme *sc, s7_pointer args);
s7_pointer g_c_pointer_to_list(s7_scheme *sc, s7_pointer args);
#endif /* S7_C_POINTER_H */
