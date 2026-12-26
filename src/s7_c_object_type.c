/* s7_c_object_type.c - c-object type system implementation for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"
#include "s7_internal.h"
#include "s7_internal_helpers.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_scheme_let.h"
#include "s7_scheme_base.h"
#include "s7_scheme_complex.h"

#include "s7_c_object_type.h"

#ifndef S7_DEBUGGING
  #define S7_DEBUGGING 0
#endif

#define add_c_object(sc, p)          add_to_gc_list(sc, sc->c_objects, p)
#define c_object_sc(p)                 (T_Obj(p))->object.c_obj.sc
#define c_object_set_let(p, L)         (T_Obj(p))->object.c_obj.let = T_Let(L)
#define c_object_ref(Sc, p)            c_object_info(Sc, p)->ref
#define c_object_len(Sc, p)            c_object_info(Sc, p)->length
#define c_object_copy(Sc, p)           c_object_info(Sc, p)->copy
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args) { s7_pointer _Func_; if ((has_active_methods(Sc, T_Obj(C_Obj))) && ((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) return(s7_apply_function(Sc, _Func_, Args)); }

s7_pointer make_permanent_string(const char *str, s7_int len);
s7_pointer set_clist_1(s7_scheme *sc, s7_pointer x1);
void apply_error_nr(s7_scheme *sc, s7_pointer obj, s7_pointer args);
void missing_method_error_nr(s7_scheme *sc, s7_pointer method, s7_pointer obj);
s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol);

void fallback_free(void *value) {}
void fallback_mark(void *value) {}

s7_pointer fallback_ref(s7_scheme *sc, s7_pointer args)   {apply_error_nr(sc, car(args), cdr(args)); return(NULL);}
s7_pointer fallback_set(s7_scheme *sc, s7_pointer args)   {syntax_error_nr(sc, "attempt to set ~S?", 18, car(args)); return(NULL);}
s7_pointer fallback_length(s7_scheme *sc, s7_pointer obj) {return(sc->F);}


/* -------------------------------- c-object-type -------------------------------- */
/* s7_c_object_type migrated to s7_c_object.c */

s7_int s7_make_c_type(s7_scheme *sc, const char *name) /* shouldn't this be s7_make_c_object_type? */
{
  c_object_t *c_type;
  const s7_int tag = sc->num_c_object_types++;
  if (tag >= sc->c_object_types_size)
    {
      if (sc->c_object_types_size == 0)
	{
	  sc->c_object_types_size = 8;
	  sc->c_object_types = (c_object_t **)Calloc(sc->c_object_types_size, sizeof(c_object_t *));
	}
      else
	{
	  sc->c_object_types_size = tag * 2;
	  sc->c_object_types = (c_object_t **)Realloc((void *)(sc->c_object_types), sc->c_object_types_size * sizeof(c_object_t *));
	}}
  c_type = (c_object_t *)Calloc(1, sizeof(c_object_t)); /* Malloc+field=NULL is slightly faster here */
  sc->c_object_types[tag] = c_type;
  c_type->type = tag;
  c_type->scheme_name = make_permanent_string(name, safe_strlen(name));
  c_type->getter = sc->F;
  c_type->setter = sc->F;
  c_type->free = fallback_free;
  c_type->mark = fallback_mark;
  c_type->ref = fallback_ref;
  c_type->set = fallback_set;
  c_type->outer_type = T_C_OBJECT;
  c_type->length = fallback_length;
  /* all other fields are NULL */
  return(tag);
}

void s7_c_type_set_gc_free(s7_scheme *sc, s7_int tag, s7_pointer (*gc_free)(s7_scheme *sc, s7_pointer obj))      {sc->c_object_types[tag]->gc_free = gc_free;}
void s7_c_type_set_gc_mark(s7_scheme *sc, s7_int tag, s7_pointer (*marker)(s7_scheme *sc, s7_pointer obj))       {sc->c_object_types[tag]->gc_mark = marker;}
void s7_c_type_set_is_equal(s7_scheme *sc, s7_int tag, s7_pointer (*is_equal)(s7_scheme *sc, s7_pointer args))   {sc->c_object_types[tag]->equal = is_equal;}
void s7_c_type_set_copy(s7_scheme *sc, s7_int tag, s7_pointer (*copy)(s7_scheme *sc, s7_pointer args))           {sc->c_object_types[tag]->copy = copy;}
void s7_c_type_set_fill(s7_scheme *sc, s7_int tag, s7_pointer (*fill)(s7_scheme *sc, s7_pointer args))           {sc->c_object_types[tag]->fill = fill;}
void s7_c_type_set_reverse(s7_scheme *sc, s7_int tag, s7_pointer (*reverse)(s7_scheme *sc, s7_pointer args))     {sc->c_object_types[tag]->reverse = reverse;}
void s7_c_type_set_to_list(s7_scheme *sc, s7_int tag, s7_pointer (*to_list)(s7_scheme *sc, s7_pointer args))     {sc->c_object_types[tag]->to_list = to_list;}
void s7_c_type_set_to_string(s7_scheme *sc, s7_int tag, s7_pointer (*to_string)(s7_scheme *sc, s7_pointer args)) {sc->c_object_types[tag]->to_string = to_string;}

void s7_c_type_set_length(s7_scheme *sc, s7_int tag, s7_pointer (*length)(s7_scheme *sc, s7_pointer args))
{
  sc->c_object_types[tag]->length = (length) ? length : fallback_length; /* is_sequence(c_obj) is #t so we need a length method */
}

void s7_c_type_set_is_equivalent(s7_scheme *sc, s7_int tag, s7_pointer (*is_equivalent)(s7_scheme *sc, s7_pointer args))
{
  sc->c_object_types[tag]->equivalent = is_equivalent;
}

/* the next three functions would ideally be deprecated, but much old code depends on them (they were accidentally documented forever) */
void s7_c_type_set_equal(s7_scheme *sc, s7_int tag, bool (*equal)(void *value1, void *value2))
{
  sc->c_object_types[tag]->eql = equal;
}

void s7_c_type_set_free(s7_scheme *sc, s7_int tag, void (*gc_free)(void *value))
{
  sc->c_object_types[tag]->free = (gc_free) ? gc_free : fallback_free;
}

void s7_c_type_set_mark(s7_scheme *sc, s7_int tag, void (*mark)(void *value))
{
  sc->c_object_types[tag]->mark = (mark) ? mark : fallback_mark;
}

void s7_c_type_set_ref(s7_scheme *sc, s7_int tag, s7_pointer (*ref)(s7_scheme *sc, s7_pointer args))
{
  sc->c_object_types[tag]->ref = (ref) ? ref : fallback_ref;
  sc->c_object_types[tag]->outer_type = (sc->c_object_types[tag]->ref == fallback_ref) ? T_C_OBJECT : (T_C_OBJECT | T_SAFE_PROCEDURE);
}

void s7_c_type_set_getter(s7_scheme *sc, s7_int tag, s7_pointer getter)
{
  sc->c_object_types[tag]->getter = (getter) ? T_Fnc(getter) : sc->F;
}

void s7_c_type_set_set(s7_scheme *sc, s7_int tag, s7_pointer (*set)(s7_scheme *sc, s7_pointer args))
{
  sc->c_object_types[tag]->set = (set) ? set : fallback_set;
}

void s7_c_type_set_setter(s7_scheme *sc, s7_int tag, s7_pointer setter)
{
  sc->c_object_types[tag]->setter = (setter) ? T_Fnc(setter) : sc->F;
}


/* -------------------------------- c-object-let -------------------------------- */
/* s7_c_object_let migrated to s7_c_object.c */

s7_pointer s7_c_object_set_let(s7_scheme *sc, s7_pointer cobj, s7_pointer let)
{
  if ((!is_immutable(cobj)) && (is_let(let)))
    c_object_set_let(cobj, let);
  return(let);
}

s7_pointer g_c_object_set_let(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer cobj = car(args), let = cadr(args);
  if (is_immutable(cobj))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set ~S's let: it is immutable", 35), cobj));
  if (!is_let(let))
    wrong_type_error_nr(sc, make_symbol(sc, "#<c-object-set-let>", 19), 2, let, sc->type_names[T_LET]);
  c_object_set_let(cobj, let);
  return(let);
}


/* -------------------------------- c-object-set -------------------------------- */
s7_pointer g_c_object_set(s7_scheme *sc, s7_pointer args) /* called in sc->c_object_set_function */
{
  s7_pointer obj = car(args);
  if (!is_c_object(obj))        /* (call/cc (setter (block))) will call c-object-set! with the continuation as the argument! */
    wrong_type_error_nr(sc, make_symbol(sc, "c-object-set!", 13), 1, obj, sc->type_names[T_C_OBJECT]);
  return((*(c_object_set(sc, obj)))(sc, args));
}

/* -------------------------------- c-object-value -------------------------------- */
/* s7_c_object_value, s7_c_object_value_checked migrated to s7_c_object.c */

s7_pointer make_c_object_with_let(s7_scheme *sc, s7_int type, void *value, s7_pointer let, bool with_gc)
{
  s7_pointer obj;
  new_cell(sc, obj, sc->c_object_types[type]->outer_type);
  /* c_object_info(obj) = &(sc->c_object_types[type]); */
  /* that won't work because c_object_types can move when it is realloc'd and the old stuff is freed by realloc
   *   and since we're checking (for example) ref_2 existence as not null, we can't use a table of c_object_t's!
   * Using mallocate (s7_make_c_object_with_data) is faster, but not enough to warrant the code.
   */
  c_object_type(obj) = type;
  c_object_value(obj) = value;
  c_object_set_let(obj, T_Let(let));
  c_object_sc(obj) = sc;
  if (with_gc) add_c_object(sc, obj);
  return(obj);
}

s7_pointer s7_make_c_object_with_let(s7_scheme *sc, s7_int type, void *value, s7_pointer let)
{
  return(make_c_object_with_let(sc, type, value, let, true));
}

s7_pointer s7_make_c_object(s7_scheme *sc, s7_int type, void *value)
{
  return(make_c_object_with_let(sc, type, value, sc->rootlet, true));
}

s7_pointer s7_make_c_object_without_gc(s7_scheme *sc, s7_int type, void *value)
{
  return(make_c_object_with_let(sc, type, value, sc->rootlet, false));
}

s7_pointer c_object_length(s7_scheme *sc, s7_pointer obj)
{
  return((*(c_object_len(sc, obj)))(sc, set_clist_1(sc, obj)));
}

s7_int c_object_length_to_int(s7_scheme *sc, s7_pointer obj)
{
  s7_pointer result = (*(c_object_len(sc, obj)))(sc, set_clist_1(sc, obj));
  if (s7_is_integer(result))
    return(s7_integer_clamped_if_gmp(sc, result));
  return(-1);
}

s7_pointer copy_c_object(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer obj = car(args);
  if_c_object_method_exists_return_value(sc, obj, sc->copy_symbol, args);
  if (!c_object_copy(sc, obj))
    missing_method_error_nr(sc, sc->copy_symbol, obj);
  return((*(c_object_copy(sc, obj)))(sc, args));
}

s7_pointer c_object_type_to_let(s7_scheme *sc, s7_pointer cobj)
{
  const s7_int type = c_object_type(cobj);
  c_object_t *c_type = sc->c_object_types[type];
  return(internal_inlet(sc, 6,
			sc->name_symbol, c_type->scheme_name,
			make_symbol(sc, "getter", 6), s7_object_to_string(sc, c_type->getter, false),
			sc->setter_symbol, s7_object_to_string(sc, c_type->setter, false)));
  /* can't display equal et al in c_types -- maybe sc->F or the pointer? or add getter equivalent fields for equal et al? */
}

void apply_c_object(s7_scheme *sc)  /* -------- applicable c_object -------- */
{
  sc->value = (*(c_object_ref(sc, sc->code)))(sc, set_ulist_1(sc, sc->code, sc->args));
  set_car(sc->u1_1, sc->F);
}

bool op_implicit_c_object_ref_a(s7_scheme *sc)
{
  const s7_pointer cobj = lookup_checked(sc, car(sc->code));
  if (!is_c_object(cobj)) {sc->last_function = cobj; return(false);}
  set_car(sc->t2_2, fx_call(sc, cdr(sc->code)));
  set_car(sc->t2_1, cobj);        /* fx_call above might use sc->t2* */
  sc->value = (*(c_object_ref(sc, cobj)))(sc, sc->t2_1);
  return(true);
}

s7_pointer fx_implicit_c_object_ref_a(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer cobj = lookup_checked(sc, car(arg));
  if (!is_c_object(cobj))
    return(s7_apply_function(sc, cobj, list_1(sc, fx_call(sc, cdr(arg)))));
  set_car(sc->t2_2, fx_call(sc, cdr(arg)));
  set_car(sc->t2_1, cobj);        /* fx_call above might use sc->t2* */
  return((*(c_object_ref(sc, cobj)))(sc, sc->t2_1));
}
