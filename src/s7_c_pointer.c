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
#include "s7_gc.h"
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)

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

/* Functions migrated from src/s7.c */
void *s7_c_pointer_with_type(s7_scheme *sc, s7_pointer cptr, s7_pointer expected_type, const char *caller, s7_int argnum)
{
  if (!is_c_pointer(cptr))
    wrong_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), argnum, cptr, sc->type_names[T_C_POINTER]);
  if ((c_pointer(cptr) != NULL) &&
      (c_pointer_type(cptr) != expected_type))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     (argnum == 0) ?
	     set_elist_4(sc, wrap_string(sc, "~S argument is a pointer of type ~S, but expected ~S", 52),
			 wrap_string(sc, caller, safe_strlen(caller)), c_pointer_type(cptr), expected_type) :
	     set_elist_5(sc, wrap_string(sc, "~S ~:D argument got a pointer of type ~S, but expected ~S", 57),
			 wrap_string(sc, caller, safe_strlen(caller)),
			 wrap_integer(sc, argnum), c_pointer_type(cptr), expected_type));
  return(c_pointer(cptr));
}

s7_pointer s7_make_c_pointer_with_type(s7_scheme *sc, void *ptr, s7_pointer type, s7_pointer info)
{
  s7_pointer new_cptr;
  new_cell(sc, new_cptr, T_C_POINTER);
  c_pointer(new_cptr) = ptr;
  c_pointer_type(new_cptr) = type;
  c_pointer_info(new_cptr) = info;
  c_pointer_weak1(new_cptr) = sc->F;
  c_pointer_weak2(new_cptr) = sc->F;
  return(new_cptr);
}

s7_pointer s7_make_c_pointer(s7_scheme *sc, void *ptr) {return(s7_make_c_pointer_with_type(sc, ptr, sc->F, sc->F));}

s7_pointer s7_make_c_pointer_wrapper_with_type(s7_scheme *sc, void *ptr, s7_pointer type, s7_pointer info)
{
  s7_pointer new_cptr = car(sc->c_pointer_wrappers);
#if S7_DEBUGGING
  if ((full_type(new_cptr) & (~T_GC_MARK)) != (T_C_POINTER | T_UNHEAP)) fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, new_cptr));
  sc->c_pointer_wrapper_allocs++;
#endif
  sc->c_pointer_wrappers = cdr(sc->c_pointer_wrappers);
  c_pointer(new_cptr) = ptr;
  c_pointer_type(new_cptr) = type;
  c_pointer_info(new_cptr) = info;
  c_pointer_weak1(new_cptr) = sc->F;
  c_pointer_weak2(new_cptr) = sc->F;
  return(new_cptr);
}

s7_pointer g_c_pointer(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer ptr_as_int = car(args);
  s7_pointer type = sc->F, info = sc->F, weak1 = sc->F, weak2 = sc->F;
  intptr_t cptr;

  if (!s7_is_integer(ptr_as_int))
    return(method_or_bust(sc, ptr_as_int, sc->c_pointer_symbol, args, sc->type_names[T_INTEGER], 1));
  cptr = (intptr_t)s7_integer_clamped_if_gmp(sc, ptr_as_int);     /* (c-pointer (bignum "1234")) */
  args = cdr(args);
  if (is_pair(args))
    {
      type = car(args);
      args = cdr(args);
      if (is_pair(args))
	{
	  info = car(args);
	  args = cdr(args);
	  if (is_pair(args))
	    {
	      weak1 = car(args);
	      args = cdr(args);
	      if (is_pair(args))
		weak2 = car(args);
	    }}}
  {
    s7_pointer cp = s7_make_c_pointer_with_type(sc, (void *)cptr, type, info);
    c_pointer_set_weak1(cp, weak1);
    c_pointer_set_weak2(cp, weak2);
    if ((weak1 != sc->F) || (weak2 != sc->F))
      add_weak_ref(sc, cp);
    return(cp);
  }
}

s7_pointer method_or_bust_lp(s7_scheme *sc, s7_pointer obj, s7_pointer method, uint8_t typ)
{ /* weird -- overhead goes berserk in callgrind if using the simpler method_or_bust_p! */
  if (!has_active_methods(sc, obj))
    wrong_type_error_nr(sc, method, 1, obj, sc->type_names[typ]);
  return(find_and_apply_method(sc, obj, method, set_plist_1(sc, obj)));
}

s7_pointer g_c_pointer_to_list(s7_scheme *sc, s7_pointer args)
{

  s7_pointer cptr = car(args);
  if (!is_c_pointer(cptr))
    return(method_or_bust(sc, cptr, sc->c_pointer_to_list_symbol, args, sc->type_names[T_C_POINTER], 1));
  return(list_3(sc, make_integer(sc, (s7_int)((intptr_t)c_pointer(cptr))), c_pointer_type(cptr), c_pointer_info(cptr)));
}
