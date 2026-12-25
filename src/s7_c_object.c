/* s7_c_object.c - C Object access for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * This module holds the read-only C Object API (s7_is_c_object,
 * s7_c_object_type, s7_c_object_let, s7_c_object_value,
 * s7_c_object_value_checked) and the Scheme primitives (c-object?,
 * c-object-type, c-object-let).  The type registration (s7_make_c_type,
 * s7_c_type_set_*), the constructors (s7_make_c_object*), the setter
 * (s7_c_object_set_let, g_c_object_set_let, g_c_object_set), the applicable
 * c-object machinery, the sequence operations and GC marking/freeing remain in
 * s7.c because they depend on the allocator, the c_object_types table and the
 * optimizer.  The H_xxx/Q_xxx documentation/signature macros and the
 * defun/bool_defun registrations also stay in s7.c, referencing the symbols
 * declared in s7_c_object.h.
 */

#include "s7_internal.h"
#include "s7_c_object.h"
#include "s7_internal_helpers.h"

/* -------------------------------- c-object? (C API) -------------------------------- */
bool s7_is_c_object(s7_pointer p) {return(is_c_object(p));}

/* -------------------------------- c-object-type (C API) -------------------------------- */
s7_int s7_c_object_type(s7_pointer obj) {return((is_c_object(obj)) ? c_object_type(obj) : -1);}

/* -------------------------------- c-object-let (C API) -------------------------------- */
s7_pointer s7_c_object_let(s7_pointer obj) {return(c_object_let(obj));}

/* -------------------------------- c-object-value (C API) -------------------------------- */
void *s7_c_object_value(s7_pointer obj) {return(c_object_value(obj));}

void *s7_c_object_value_checked(s7_pointer obj, s7_int type)
{
  if ((is_c_object(obj)) && (c_object_type(obj) == type))
    return(c_object_value(obj));
  return(NULL);
}

/* -------------------------------- Scheme primitives (g_*) -------------------------------- */
s7_pointer g_is_c_object(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p = s7_car(args);
  if (s7_is_c_object(p)) return(s7_t(sc));
  if (!s7i_has_active_methods(sc, p)) return(s7_f(sc));
  return(s7i_apply_boolean_method(sc, p, sc->is_c_object_symbol));
}

s7_pointer g_c_object_type(s7_scheme *sc, s7_pointer args)
{
  s7_pointer cobj = s7_car(args);
  if (!s7_is_c_object(cobj))
    return(s7i_sole_arg_method_or_bust(sc, cobj, "c-object-type", args, "a c-object"));
  return(s7_make_integer(sc, s7_c_object_type(cobj)));
}

s7_pointer g_c_object_let(s7_scheme *sc, s7_pointer args)
{
  s7_pointer cobj = s7_car(args);
  if (!s7_is_c_object(cobj))
    return(s7i_sole_arg_method_or_bust(sc, cobj, "c-object-let", args, "a c-object"));
  return(s7_c_object_let(cobj));
}
