/* s7_c_pointer.c - C Pointer access for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * This module holds the read-only C Pointer API (s7_is_c_pointer,
 * s7_is_c_pointer_of_type, s7_c_pointer, s7_c_pointer_type), the Scheme
 * primitives (c-pointer?, c-pointer-info, c-pointer-type, c-pointer-weak1,
 * c-pointer-weak2) and the optimized p_p field accessors.  The constructors
 * (s7_make_c_pointer*, g_c_pointer, g_c_pointer_to_list), GC marking, hashing
 * and equality remain in s7.c because they depend on the allocator, the
 * c_pointer wrapper pool and the optimizer.  The H_xxx/Q_xxx documentation/signature
 * macros and the defun/s7_set_p_p_function registrations also stay in s7.c,
 * referencing the symbols declared in s7_c_pointer.h.
 */

#include "s7_internal.h"
#include "s7_c_pointer.h"
#include "s7_internal_helpers.h"

/* -------------------------------- c-pointer? (C API) -------------------------------- */
bool s7_is_c_pointer(s7_pointer arg) {return(is_c_pointer(arg));}

bool s7_is_c_pointer_of_type(s7_pointer arg, s7_pointer type) {return((is_c_pointer(arg)) && (c_pointer_type(arg) == type));}

/* -------------------------------- c-pointer (C API) -------------------------------- */
void *s7_c_pointer(s7_pointer p) {return(c_pointer(p));}

s7_pointer s7_c_pointer_type(s7_pointer cptr) {return((is_c_pointer(cptr)) ? c_pointer_type(cptr) : NULL);}

/* -------------------------------- c-pointer-info (p_p) -------------------------------- */
s7_pointer c_pointer_info_p_p(s7_scheme *sc, s7_pointer cptr)
{
  if (!is_c_pointer(cptr))
    return(method_or_bust_p(sc, cptr, sc->c_pointer_info_symbol, sc->type_names[T_C_POINTER]));
  return(c_pointer_info(cptr));
}

/* -------------------------------- c-pointer-type (p_p) -------------------------------- */
s7_pointer c_pointer_type_p_p(s7_scheme *sc, s7_pointer cptr)
{
  return((is_c_pointer(cptr)) ? c_pointer_type(cptr) : method_or_bust_lp(sc, cptr, sc->c_pointer_type_symbol, T_C_POINTER));
}

/* -------------------------------- c-pointer-weak1/2 (p_p) -------------------------------- */
s7_pointer c_pointer_weak1_p_p(s7_scheme *sc, s7_pointer cptr)
{
  return((is_c_pointer(cptr)) ? c_pointer_weak1(cptr) : method_or_bust_lp(sc, cptr, sc->c_pointer_weak1_symbol, T_C_POINTER));
}

s7_pointer c_pointer_weak2_p_p(s7_scheme *sc, s7_pointer cptr)
{
  return((is_c_pointer(cptr)) ? c_pointer_weak2(cptr) : method_or_bust_lp(sc, cptr, sc->c_pointer_weak2_symbol, T_C_POINTER));
}

/* -------------------------------- Scheme primitives (g_*) -------------------------------- */
s7_pointer g_is_c_pointer(s7_scheme *sc, s7_pointer args)
{
  s7_pointer obj = s7_car(args);
  if (s7_is_c_pointer(obj))
    return((s7_is_pair(s7_cdr(args))) ? s7_make_boolean(sc, c_pointer_type(obj) == s7_cadr(args)) : s7_t(sc));
  if (!s7i_has_active_methods(sc, obj)) return(s7_f(sc));
  return(s7i_apply_boolean_method(sc, obj, sc->is_c_pointer_symbol));
}

s7_pointer g_c_pointer_info(s7_scheme *sc, s7_pointer args)
{
  return(c_pointer_info_p_p(sc, s7_car(args)));
}

s7_pointer g_c_pointer_type(s7_scheme *sc, s7_pointer args)
{
  return(c_pointer_type_p_p(sc, s7_car(args)));
}

s7_pointer g_c_pointer_weak1(s7_scheme *sc, s7_pointer args)
{
  return(c_pointer_weak1_p_p(sc, s7_car(args)));
}

s7_pointer g_c_pointer_weak2(s7_scheme *sc, s7_pointer args)
{
  return(c_pointer_weak2_p_p(sc, s7_car(args)));
}
