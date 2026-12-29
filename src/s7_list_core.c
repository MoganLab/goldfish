/* s7_list_core.c - list core functions

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include "s7_list_core.h"
#include "s7_optimizer_internal.h"
#ifndef s7_integer_clamped_if_gmp
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#endif
s7_cell *s7i_lc_alloc_pointer(s7_scheme *sc);
void s7i_lc_check_free_heap_size(s7_scheme *sc, s7_int sz);
s7_pointer method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer s7i_lc_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
s7_pointer s7i_lc_mutable_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
s7_pointer s7i_lc_methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer m1, s7_pointer m2, s7_pointer x1, s7_pointer x2, s7_pointer typ, s7_int num);
bool s7i_lc_scheme_strings_are_equal(s7_pointer x, s7_pointer y);
s7_pointer s7i_lc_make_let_two_slots(s7_scheme *sc, s7_pointer ol, s7_pointer s1, s7_pointer v1, s7_pointer s2, s7_pointer v2);
void s7i_lc_clear_all_optimizations(s7_scheme *sc, s7_pointer p);
bool s7i_lc_xc_parts_equal(s7_pointer x, s7_pointer y);
s7_pointer s7i_lc_find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer sym);
s7_int s7i_lc_sequence_length(s7_scheme *sc, s7_pointer obj);
bool s7i_lc_sequence_is_empty(s7_scheme *sc, s7_pointer obj);
s7_pointer s7i_lc_wrong_num_args(s7_scheme *sc, const char *msg, s7_int len, s7_pointer args);
s7_pointer s7i_lc_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
const char *s7i_lc_ordinal(int i);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);

s7_pointer s7_cons(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  s7_pointer p;
  new_cell(sc, p, T_PAIR | T_SAFE_PROCEDURE);
  set_car(p, a);
  set_cdr(p, b);
  return(p);
}

s7_pointer cons_unchecked(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  /* apparently slightly faster as a function? */
  s7_pointer p;
  new_cell_unchecked(sc, p, T_PAIR | T_SAFE_PROCEDURE);
  set_car(p, a);
  set_cdr(p, b);
  return(p);
}

s7_pointer semipermanent_cons(s7_scheme *sc, s7_pointer a, s7_pointer b, s7_uint type)
{
  s7_pointer p = s7i_lc_alloc_pointer(sc);
  set_full_type(p, type | T_UNHEAP);
  set_car(p, a);
  set_cdr_unchecked(p, b);
  return(p);
}

s7_pointer semipermanent_list(s7_scheme *sc, s7_int len)
{
  s7_pointer p = sc->nil;
  for (s7_int j = 0; j < len; j++)
    p = semipermanent_cons(sc, sc->unused, p, T_PAIR | T_IMMUTABLE);
  return(p);
}

s7_pointer s7_make_signature(s7_scheme *sc, s7_int len, ...)
{
  va_list ap;
  s7_int i;
  s7_pointer result = sc->nil;

  for (i = 0; i < len; i++)
    result = semipermanent_cons(sc, sc->unused, result, T_PAIR | T_IMMUTABLE);
  va_start(ap, len);
  i = 0; /* or 1? */
  for (s7_pointer p = result; is_pair(p); p = cdr(p), i++)
    {
      set_car(p, va_arg(ap, s7_pointer));
      if ((!is_normal_symbol(car(p))) && (!is_boolean(car(p))) && (!is_pair(car(p))))
	s7_warn(sc, 512, "s7_make_signature got an invalid entry %s at position %" ld64, display(car(p)), i);
    }
  va_end(ap);
  return(result);
}

s7_pointer s7_make_circular_signature(s7_scheme *sc, s7_int cycle_point, s7_int len, ...)
{
  va_list ap;
  s7_int i;
  s7_pointer result = sc->nil, back = NULL, end = NULL;

  for (i = 0; i < len; i++)
    result = semipermanent_cons(sc, sc->nil, result, T_PAIR | T_IMMUTABLE);
  va_start(ap, len);
  i = 0;
  for (s7_pointer p = result; is_pair(p); p = cdr(p), i++)
    {
      set_car(p, va_arg(ap, s7_pointer));
      if ((!is_normal_symbol(car(p))) && (!is_boolean(car(p))) && (!is_pair(car(p))))
	s7_warn(sc, 512, "s7_make_circular_signature got an invalid entry %s at position %" ld64, display(car(p)), i);
      if (i == cycle_point) back = p;
      if (i == (len - 1)) end = p;
    }
  va_end(ap);
  if (end) set_cdr_unchecked(end, back);
  if (i < len)
    s7_warn(sc, 256, "s7_make_circular_signature got too few entries: %s\n", display(result));
  return(result);
}

void s7_list_to_array(s7_scheme *sc, s7_pointer list, s7_pointer *array, int32_t len)
{
  int32_t i = 0;
  for (s7_pointer p = list; is_pair(p); p = cdr(p), i++) array[i] = car(p);
  for (; i < len; i++) array[i] = sc->undefined;
}

s7_int proper_list_length(s7_pointer a)
{
  s7_int i = 0;
  for (s7_pointer b = a; is_pair(b); i++, b = cdr(b)) {};
  return(i);
}

s7_int proper_list_length_with_end(s7_pointer a, s7_pointer *c)
{
  s7_int i = 0;
  s7_pointer b;
  for (b = a; is_pair(b); i++, b = cdr(b)) {};
  *c = b;
  return(i);
}

s7_int s7_list_length(s7_scheme *sc, s7_pointer a) /* returns -len if list is dotted, 0 if it's (directly) circular */
{
  s7_pointer slow = a, fast = a;
  for (s7_int i = 0; ; i += 2)
    {
      if (!is_pair(fast)) return((is_null(fast)) ? i : -i);
      fast = cdr(fast);
      if (!is_pair(fast)) return((is_null(fast)) ? (i + 1) : (-i - 1)); /* if unrolled further, it's a lot slower? */
      fast = cdr(fast);
      slow = cdr(slow);
      if (fast == slow)	return(0);
    }
  return(0);
}

s7_pointer copy_proper_list(s7_scheme *sc, s7_pointer lst)
{
  s7_pointer tp;
  if (!is_pair(lst)) return(sc->nil);
  begin_temp(sc->x, lst);
  tp = list_1(sc, car(lst));
  begin_temp(sc->temp6, tp);
  for (s7_pointer p = cdr(lst), np = tp; is_pair(p); p = cdr(p), np = cdr(np))
    {
      set_cdr(np, list_1_unchecked(sc, car(p)));
      p = cdr(p);
      if (is_pair(p)) {np = cdr(np); set_cdr(np, list_1_unchecked(sc, car(p)));} else break;
      p = cdr(p);
      if (is_pair(p)) {np = cdr(np); set_cdr(np, list_1(sc, car(p)));} else break;
    }
  end_temp(sc->temp6);
  end_temp(sc->x);
  return(tp);
}

s7_pointer s7i_copy_proper_list(s7_scheme *sc, s7_pointer lst)
{
  return(copy_proper_list(sc, lst));
}

bool s7_is_proper_list(s7_scheme *sc, s7_pointer lst)
{
  /* #t if () or undotted/non-circular pair */
  s7_pointer slow = lst, fast = lst;
  while (true)
    {
      if (!is_pair(fast))
	return(is_null(fast)); /* else it's an improper list */
      LOOP_4(fast = cdr(fast); if (!is_pair(fast)) return(is_null(fast)));
      fast = cdr(fast);
      slow = cdr(slow);
      if (fast == slow) return(false);
    }
  return(true);
}

s7_pointer make_big_list(s7_scheme *sc, s7_int len, s7_pointer init)
{
  s7i_lc_check_free_heap_size(sc, len + 1); /* using cons_unchecked below, +1 in case we are on the trigger at the end */
  begin_temp(sc->x, sc->nil);
  for (s7_int i = 0; i < len; i++) sc->x = cons_unchecked(sc, init, sc->x);
  return_with_end_temp(sc->x);
}

s7_pointer s7_list_ref(s7_scheme *sc, s7_pointer lst, s7_int num)
{
  s7_pointer p = lst;
  for (s7_int i = 0; (i < num) && (is_pair(p)); i++, p = cdr(p)) {}
  if (is_pair(p)) return(car(p));
  return(sc->nil);
}

s7_pointer list_ref_1(s7_scheme *sc, s7_pointer lst, s7_pointer ind)
{
  s7_int index;
  s7_pointer p = lst;

  if (!s7_is_integer(ind))
    return(method_or_bust_pp(sc, ind, sc->list_ref_symbol, lst, ind, sc->type_names[T_INTEGER], 2));
  index = s7_integer_clamped_if_gmp(sc, ind);
  if ((index < 0) || (index > sc->max_list_length)) /* max-list-length check for circular list-ref? */
    out_of_range_error_nr(sc, sc->list_ref_symbol, int_two, ind, (index < 0) ? it_is_negative_string : it_is_too_large_string);
  for (s7_int i = 0; (i < index) && is_pair(p); i++, p = cdr(p)) {}
  if (is_pair(p)) return(car(p));
  if (is_null(p))
    out_of_range_error_nr(sc, sc->list_ref_symbol, int_two, ind, it_is_too_large_string);
  wrong_type_error_nr(sc, sc->list_ref_symbol, 1, lst, a_proper_list_string);
  return(NULL);
}

s7_pointer s7i_ref_index_checked(s7_scheme *sc, s7_pointer caller, s7_pointer in_obj, s7_pointer args)
{
  if (!is_applicable(in_obj)) /* let implicit_index shuffle syntax and closures */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_4(sc, wrap_string(sc, "~$ becomes ~$, but ~S can't take arguments", 42),
			 set_ulist_1(sc, caller, args), cons(sc, in_obj, cddr(args)), in_obj));
  /* perhaps first $s -> "(~S ~{~$~^ ~})..." and we can pass the symbol rather than the global value as "caller" */
  return(implicit_index(sc, in_obj, cddr(args)));
}

bool op_implicit_pair_ref_a(s7_scheme *sc)
{
  s7_pointer lst = lookup_checked(sc, car(sc->code));
  if (!is_pair(lst)) {sc->last_function = lst; return(false);}
  sc->value = list_ref_1(sc, lst, fx_call(sc, cdr(sc->code)));
  return(true);
}

s7_pointer fx_implicit_pair_ref_a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer lst = lookup_checked(sc, car(arg));
  if (!is_pair(lst))
    return(s7_apply_function(sc, lst, list_1(sc, fx_call(sc, cdr(arg)))));
  return(list_ref_1(sc, lst, fx_call(sc, cdr(arg))));
}

s7_pointer implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices)
{
  if (!is_applicable(in_obj))
    {
      sc->temp9 = indices; /* ulist_1 below is not GC protected */
      error_nr(sc, sc->syntax_error_symbol,
	       set_elist_4(sc, wrap_string(sc, "~$ becomes (apply ~$ ...), but ~$ can't take arguments", 54),
			   set_ulist_1(sc, obj, sc->temp9), in_obj, in_obj));
    }
  return(implicit_index(sc, in_obj, cdr(indices)));
}

bool op_implicit_pair_ref_aa(s7_scheme *sc)
{
  s7_pointer index;
  s7_pointer lst = lookup_checked(sc, car(sc->code));
  if (!is_pair(lst)) {sc->last_function = lst; return(false);}
  sc->args = fx_call(sc, cddr(sc->code));
  index = fx_call(sc, cdr(sc->code));
  sc->value = implicit_pair_index_checked(sc, lst, list_ref_1(sc, lst, index), set_plist_2(sc, index, sc->args));
  return(true);
}

s7_pointer list_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if (args == 2)
    {
      s7_pointer index = caddr(expr);
      if (is_t_integer(index))
	{
	  if (integer(index) == 0) return(sc->list_ref_at_0);
	  if (integer(index) == 1) return(sc->list_ref_at_1);
	  if (integer(index) == 2) return(sc->list_ref_at_2);
	}}
  return(func);
}

s7_pointer s7_list_set(s7_scheme *sc, s7_pointer lst, s7_int num, s7_pointer val)
{
  s7_pointer p = lst;
  for (s7_int i = 0; (i < num) && (is_pair(p)); i++, p = cdr(p)) {}
  if (is_pair(p))
    set_car(p, T_Ext(val));
  return(val);
}

s7_pointer list_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if ((args == 3) &&
      (s7_is_integer(caddr(expr))) &&
      (s7_integer_clamped_if_gmp(sc, caddr(expr)) >= 0) &&
      (s7_integer_clamped_if_gmp(sc, caddr(expr)) < sc->max_list_length))
    return(sc->list_set_i);
  return(func);
}

s7_pointer inline_set_car(s7_scheme *sc, s7_pointer lst, s7_pointer value)
{
  if (!is_mutable_pair(lst))
    return(s7i_lc_mutable_method_or_bust(sc, lst, sc->set_car_symbol, set_plist_2(sc, lst, value), sc->type_names[T_PAIR], 1));
  set_car(lst, value);
  return(value);
}

s7_pointer inline_set_cdr(s7_scheme *sc, s7_pointer lst, s7_pointer value)
{
  if (!is_mutable_pair(lst))
    return(s7i_lc_mutable_method_or_bust(sc, lst, sc->set_cdr_symbol, set_plist_2(sc, lst, value), sc->type_names[T_PAIR], 1));
  set_cdr(lst, value);
  return(value);
}

s7_pointer s7_assq(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  s7_pointer slow = lst;
  while (true)
    {
      /* we can blithely take the car of anything, since we're not treating it as an object,
       *   then if we get a bogus match, the following check that caar made sense ought to catch it.
       * if car(#<unspecified>) = #<unspecified> (initialization time), then cdr(nil)->unspec
       *   and subsequent caar(unspec)->unspec so we could forgo half the is_pair checks below.
       *   This breaks if "x" is a dotted list -- the last cdr is not nil, so we lose.
       */
      LOOP_8(if ((obj == car_unchecked(car(lst))) && (is_pair(car(lst)))) return(car(lst)); lst = cdr(lst); if (!is_pair(lst)) return(sc->F));
      slow = cdr(slow);
      if (lst == slow) return(sc->F);
    }
  return(sc->F); /* not reached */
}

s7_pointer s7i_assq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  return(assq_p_pp(sc, a, b));
}

s7_pointer s7i_assv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  return(assv_p_pp(sc, a, b));
}

s7_pointer s7_assoc(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  s7_pointer slow;
  if (!is_pair(lst))
    return(sc->F);
  slow = lst;
  while (true)
    {
      if ((is_pair(car(lst))) && (s7_is_equal(sc, obj, caar(lst)))) return(car(lst));
      lst = cdr(lst);
      if (!is_pair(lst)) return(sc->F);

      if ((is_pair(car(lst))) && (s7_is_equal(sc, obj, caar(lst)))) return(car(lst));
      lst = cdr(lst);
      if (!is_pair(lst)) return(sc->F);

      slow = cdr(slow);
      if (lst == slow) return(sc->F);
    }
  return(sc->F);
}

s7_pointer assoc_1(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  s7_pointer slow = lst;
  if (is_string(obj))
    {
      while (true)
	{
	  if (is_pair(car(lst)))
	    {
	      s7_pointer val = caar(lst);
	      if ((val == obj) ||
		  ((is_string(val)) &&
		   (s7i_lc_scheme_strings_are_equal(obj, val))))
		return(car(lst));
	    }
	  lst = cdr(lst);
	  if (!is_pair(lst)) return(sc->F);

	  if (is_pair(car(lst)))
	    {
	      s7_pointer val = caar(lst);
	      if ((val == obj) ||
		  ((is_string(val)) &&
		   (s7i_lc_scheme_strings_are_equal(obj, val))))
		return(car(lst));
	    }
	  lst = cdr(lst);
	  if (!is_pair(lst)) return(sc->F);
	  slow = cdr(slow);
	  if (lst == slow) return(sc->F);
	}
      return(sc->F);
    }
  while (true)
    {
      if ((is_pair(car(lst))) && (s7_is_equal(sc, obj, caar(lst)))) return(car(lst));
      lst = cdr(lst);
      if (!is_pair(lst)) return(sc->F);

      if ((is_pair(car(lst))) && (s7_is_equal(sc, obj, caar(lst)))) return(car(lst));
      lst = cdr(lst);
      if (!is_pair(lst)) return(sc->F);
      slow = cdr(slow);
      if (lst == slow) return(sc->F);
    }
  return(sc->F); /* not reached */
}

bool closure_has_two_normal_args(s7_scheme *sc, s7_pointer eq_func) /* sc for is_null */
{
  return((is_closure(eq_func)) &&
	 (is_pair(closure_pars(eq_func))) &&
	 (is_pair(cdr(closure_pars(eq_func)))) && /* not dotted arg list */
	 (is_null(cddr(closure_pars(eq_func)))));  /* arity == 2 */
}

s7_pointer g_assoc(s7_scheme *sc, s7_pointer args)
{
  #define H_assoc "(assoc obj alist func) returns the key-value pair associated (via equal?) with the key obj in the association list alist.\
If 'func' is a function of 2 arguments, it is used for the comparison instead of 'equal?"
  #define Q_assoc s7_make_signature(sc, 4, \
                    s7_make_signature(sc, 2, sc->is_pair_symbol, sc->is_boolean_symbol), \
                    sc->T, sc->is_list_symbol, sc->is_procedure_symbol)

  s7_pointer lst = cadr(args);
  if (!is_null(lst))
    {
      if (!is_pair(lst))
	return(method_or_bust(sc, lst, sc->assoc_symbol, args, an_association_list_string, 2));
      if (!is_pair(car(lst)))
	wrong_type_error_nr(sc, sc->assoc_symbol, 2, lst, an_association_list_string); /* we're assuming caar below so it better exist */
    }
  if (is_pair(cddr(args)))
    {
      const s7_pointer eq_func = caddr(args);
      /* here we know lst is a pair, but need to protect against circular lists */
      /* I wonder if the assoc equality function should get the cons, not just caar? */

      if (is_safe_c_function(eq_func))
	{
	  const s7_function func = c_function_call(eq_func);
	  if (func == g_is_eq) return(is_null(lst) ? sc->F : s7_assq(sc, car(args), lst));
	  if (func == g_is_eqv) return(assv_p_pp(sc, car(args), lst));
	  if (!s7_is_aritable(sc, eq_func, 2))
	    wrong_type_error_nr(sc, sc->assoc_symbol, 3, eq_func, an_eq_func_string);
	  set_car(sc->t2_1, car(args));
	  for (s7_pointer slow = lst; is_pair(lst); lst = cdr(lst), slow = cdr(slow))
	    {
	      if (!is_pair(car(lst))) wrong_type_error_nr(sc, sc->assoc_symbol, 2, cadr(args), an_association_list_string); /* not p */
	      set_car(sc->t2_2, caar(lst));
	      if (is_true(sc, func(sc, sc->t2_1))) return(car(lst));
	      lst = cdr(lst);
	      if ((!is_pair(lst)) || (lst == slow)) return(sc->F);
	      if (!is_pair(car(lst))) wrong_type_error_nr(sc, sc->assoc_symbol, 2, cadr(args), an_association_list_string);
	      set_car(sc->t2_2, caar(lst));
	      if (is_true(sc, func(sc, sc->t2_1))) return(car(lst));
	    }
	  return(sc->F);
	}
      if (closure_has_two_normal_args(sc, eq_func))
	{
	  const s7_pointer body = closure_body(eq_func);
	  if (is_null(lst)) return(sc->F);
	  if (is_null(cdr(body)))
	    {
	      s7_pfunc func;
	      set_curlet(sc, s7i_lc_make_let_two_slots(sc, sc->curlet, car(closure_pars(eq_func)), car(args), cadr(closure_pars(eq_func)), sc->F));
	      func = s7_bool_optimize(sc, body);
	      if (func)
		{
		  s7_pointer slowp = lst;
		  opt_info *o = sc->opts[0];
		  s7_pointer slot = next_slot(let_slots(sc->curlet));
		  while (true)
		    {
		      if (!is_pair(car(lst))) wrong_type_error_nr(sc, sc->assoc_symbol, 2, cadr(args), an_association_list_string);
		      slot_set_value(slot, caar(lst));
		      if (q_call(o).fb(o)) return(car(lst));
		      lst = cdr(lst);
		      if (!is_pair(lst)) return(sc->F);
		      if (!is_pair(car(lst))) wrong_type_error_nr(sc, sc->assoc_symbol, 2, cadr(args), an_association_list_string);
		      slot_set_value(slot, caar(lst));
		      if (q_call(o).fb(o)) return(car(lst));
		      lst = cdr(lst);
		      if (!is_pair(lst)) return(sc->F);
		      slowp = cdr(slowp);
		      if (lst == slowp) return(sc->F);
		    }
		  return(sc->F);
		}}}

      /* member_if is similar.  Do not call eval here with op_eval_done to return!  An error will longjmp past the
       *   assoc point, leaving the op_eval_done on the stack, causing s7 to quit.
       */
      if (type(eq_func) < T_CONTINUATION)
	return(s7i_lc_method_or_bust_ppp(sc, eq_func, sc->assoc_symbol, car(args), lst, eq_func, a_procedure_string, 3));
      if (!s7_is_aritable(sc, eq_func, 2))
	wrong_type_error_nr(sc, sc->assoc_symbol, 3, eq_func, an_eq_func_string);
      if (is_null(lst)) return(sc->F);
      if ((is_any_macro(eq_func)) && (!is_c_macro(eq_func)))
	s7i_lc_clear_all_optimizations(sc, closure_body(eq_func));
      {
	s7_pointer func_args = list_1(sc, copy_proper_list(sc, args));
	set_opt1_fast(func_args, lst);
	set_opt2_slow(func_args, lst);
	push_stack(sc, OP_ASSOC_IF, list_1_unchecked(sc, func_args), eq_func);
      }
      if (needs_copied_args(eq_func))
	push_stack(sc, OP_APPLY, list_2_unchecked(sc, car(args), caar(lst)), eq_func);
      else
	{
	  set_car(sc->t2_1, car(args));
	  set_car(sc->t2_2, caar(lst));
	  push_stack(sc, OP_APPLY, sc->t2_1, eq_func);
	}
      return(sc->unspecified);
    }
  if (is_null(lst)) return(sc->F);
  {
    s7_pointer obj = car(args);
    if (is_simple(obj))
      return(s7_assq(sc, obj, lst));
    return(assoc_1(sc, obj, lst));
  }
}

bool op_assoc_if(s7_scheme *sc)
{
  const s7_pointer orig_args = car(sc->args);
  /* code=func, args=(list (list args)) with f/opt1_fast=list, value=result of comparison
   *   (assoc 3 '((1 . a) (2 . b) (3 . c) (4 . d)) =)
   */
  if (sc->value != sc->F)            /* previous comparison was not #f -- return (car list) */
    {
      sc->value = car(opt1_fast(orig_args));
      return(true);
    }
  if (!is_pair(cdr(opt1_fast(orig_args))))             /* (assoc 3 '((1 . 2) . 3) =) or nil */
    {
      sc->value = sc->F;
      return(true);
    }
  set_opt1_fast(orig_args, cdr(opt1_fast(orig_args)));  /* cdr down arg list */

  if (sc->cur_op == OP_ASSOC_IF1)
    {
      /* circular list check */
      if (opt1_fast(orig_args) == opt2_slow(orig_args))
	{
	  sc->value = sc->F;
	  return(true);
	}
      set_opt2_slow(orig_args, cdr(opt2_slow(orig_args))); /* cdr down the slow list */
      push_stack_direct(sc, OP_ASSOC_IF);
    }
  else push_stack_direct(sc, OP_ASSOC_IF1);

  if (!is_pair(car(opt1_fast(orig_args))))     /* (assoc 1 '((2 . 2) 3) =) -- we access caaadr below */
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "assoc: second argument is not an alist: ~S", 42), orig_args));
  /* not sure about this -- we could simply skip the entry both here and in g_assoc
   *   (assoc 1 '((2 . 2) 3)) -> #f
   *   (assoc 1 '((2 . 2) 3) =) -> error currently
   */
  if (needs_copied_args(sc->code))
    sc->args = list_2(sc, caar(orig_args), caar(opt1_fast(orig_args)));
  else sc->args = set_plist_2(sc, caar(orig_args), caar(opt1_fast(orig_args)));
  return(false);
}

s7_pointer assoc_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if ((args == 3) && (is_normal_symbol(cadddr(expr))))
    {
      if (cadddr(expr) == sc->is_eq_symbol) return(global_value(sc->assq_symbol));
      if (cadddr(expr) == sc->is_eqv_symbol) return(global_value(sc->assv_symbol));
    }
  return(func);
}

s7_pointer memq_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr)
{
  s7_pointer lst = caddr(expr);
  if ((is_proper_quote(sc, lst)) &&
      (is_pair(cadr(lst))))
    {
      s7_int len = s7_list_length(sc, cadr(lst));
      if (len > 0)
	{
	  if (len == 2) /* this used to set opt3_any to cadr, but that doesn't survive call/cc's copy_stack */
	    return(sc->memq_2);
	  if ((len % 4) == 0)
	    return(sc->memq_4);
	  return(((len % 3) == 0) ? sc->memq_3 : sc->memq_any);
	}}
  return(func);
}

bool numbers_are_eqv(s7_scheme *sc, s7_pointer x, s7_pointer y)
{
  /* if (type(x) != type(y)) return(false); */   /* (eqv? 1 1.0) -> #f! but assume that we've checked types already */
  /* switch is apparently as expensive as 3-4 if's! so this only loses if every call involves complex numbers? */
  if (is_t_integer(x)) return(integer(x) == integer(y));
  if (is_t_real(x)) return((real(x) == real(y)) && (!signbit(real(x)) == !signbit(real(y))));  /* NaNs are not equal to anything including themselves */
  if (is_t_ratio(x)) return((numerator(x) == numerator(y)) && (denominator(x) == denominator(y)));
  if (is_t_exact_complex(x)) return((is_t_exact_complex(y)) && (s7i_lc_xc_parts_equal(x, y)));
  if (!is_t_complex(x)) return(false);
  return((real_part(x) == real_part(y)) && (!signbit(real_part(x)) == !signbit(real_part(y))) &&
         (imag_part(x) == imag_part(y)) && (!signbit(imag_part(x)) == !signbit(imag_part(y))));
}

s7_pointer memv_number(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  s7_pointer slow = lst;
  uint8_t obj_type = type(obj);
  while (true)
    {
      LOOP_4(if ((type(car(lst)) == obj_type) && (numbers_are_eqv(sc, obj, car(lst)))) return(lst); lst = cdr(lst); if (!is_pair(lst)) return(sc->F));
      slow = cdr(slow);
      if (lst == slow) return(sc->F);
    }
  return(sc->F);
}

s7_pointer s7i_memv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  return(memv_p_pp(sc, a, b));
}

s7_pointer s7_member(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  for (s7_pointer p = lst; is_pair(p); p = cdr(p))
    if (s7_is_equal(sc, obj, car(p)))
      return(p);
  return(sc->F);
}

s7_pointer member(s7_scheme *sc, s7_pointer obj, s7_pointer lst)
{
  s7_pointer slow = lst;
  if (is_string(obj))
    while (true)
      {
	if ((obj == car(lst)) ||
	    ((is_string(car(lst))) &&
	     (s7i_lc_scheme_strings_are_equal(obj, car(lst)))))
	  return(lst);
	lst = cdr(lst);
	if (!is_pair(lst)) return(sc->F);

	if ((obj == car(lst)) ||
	    ((is_string(car(lst))) &&
	     (s7i_lc_scheme_strings_are_equal(obj, car(lst)))))
	  return(lst);
	lst = cdr(lst);
	if (!is_pair(lst)) return(sc->F);
	slow = cdr(slow);
	if (lst == slow) return(sc->F);
      }
  else
    while (true)
      {
	LOOP_4(if (s7_is_equal(sc, obj, car(lst))) return(lst); lst = cdr(lst); if (!is_pair(lst)) return(sc->F));
	slow = cdr(slow);
	if (lst == slow) return(sc->F);
      }
  return(sc->F);
}

s7_pointer s7i_cons_safe(s7_scheme *sc, s7_pointer p1, s7_pointer p2)
{
  s7_pointer p;
  new_cell(sc, p, T_PAIR | T_SAFE_PROCEDURE);
  set_car(p, p1);
  set_cdr(p, p2);
  return(p);
}

s7_pointer s7i_methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, const char *method_name1, const char *method_name2,
                                  s7_pointer x1, s7_pointer x2, s7_pointer typ, s7_int num)
{
  return(s7i_lc_methods_or_bust_pp(sc, obj, s7_make_symbol(sc, method_name1), s7_make_symbol(sc, method_name2), x1, x2, typ, (int32_t)num));
}

s7_pointer g_member(s7_scheme *sc, s7_pointer args)
{
  #define H_member "(member obj list func) looks for obj in list and returns the list from that point if it is found, otherwise #f. \
member uses equal?  If 'func' is a function of 2 arguments, it is used for the comparison instead of 'equal?"
  #define Q_member s7_make_signature(sc, 4, s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol), sc->T, sc->is_list_symbol, sc->is_procedure_symbol)

  /* this could be extended to accept sequences:
   *    (member #\a "123123abnfc" char=?) -> "abnfc"
   *    (member "abc" "123abc321" string=?) -> "abc321" but there's the string length complication
   *    (member 1 #(0 1 2) =) -> #(1 2) etc but what would it do for a hash-table?
   * the third arg can be weird: (member #f (list #t) cons) -> (#t) -- cons returns '(#f . #t) which is true, so we get '(#t)
   * should this be an error: (member '(1 2 3) () '(1 . 2)) -- the third arg is bogus, but the second is nil
   *
   * here as in assoc, sort, and make-hash-table we accept macros, but I can't think of a good reason to do so.
   */
  s7_pointer lst = cadr(args);
  if ((!is_pair(lst)) && (!is_null(lst)))
    return(method_or_bust(sc, lst, sc->member_symbol, args, a_list_string, 2));

  if (is_pair(cddr(args)))
    {
      const s7_pointer eq_func = caddr(args);
      s7_pointer y;
      if (is_safe_c_function(eq_func))
	{
	  s7_function func = c_function_call(eq_func);
	  if (func == g_is_eq) return(is_null(lst) ? sc->F : s7_memq(sc, car(args), lst));
	  if (func == g_is_eqv) return(g_memv(sc, args));
	  if (func == g_less)
	    func = g_less_2;
	  else
	    if (func == g_greater)
	      func = g_greater_2;
	  else
	    if (!s7_is_aritable(sc, eq_func, 2))
	      wrong_type_error_nr(sc, sc->member_symbol, 3, eq_func, an_eq_func_string);
	  set_car(sc->t2_1, car(args));
	  for (s7_pointer slow = lst; is_pair(lst); lst = cdr(lst), slow = cdr(slow))
	    {
	      set_car(sc->t2_2, car(lst));
	      if (is_true(sc, func(sc, sc->t2_1))) return(lst);
	      if (!is_pair(cdr(lst))) return(sc->F);
	      lst = cdr(lst);
	      if (lst == slow) return(sc->F);
	      set_car(sc->t2_2, car(lst));
	      if (is_true(sc, func(sc, sc->t2_1))) return(lst);
	    }
	  return(sc->F);
	}
      if (closure_has_two_normal_args(sc, eq_func))
	{
	  const s7_pointer body = closure_body(eq_func);
	  if (is_null(lst)) return(sc->F);
	  if ((!no_bool_opt(body)) &&
	      (is_null(cdr(body))))
	    {
	      s7_pfunc func;
	      set_curlet(sc, s7i_lc_make_let_two_slots(sc, sc->curlet, car(closure_pars(eq_func)), car(args), cadr(closure_pars(eq_func)), sc->F));
	      func = s7_bool_optimize(sc, body);
	      if (func)
		{
		  opt_info *o = sc->opts[0];
		  s7_pointer slot = next_slot(let_slots(sc->curlet));
		  if (q_call(o).fb == p_to_b)
		    {
		      s7_pointer (*fp)(opt_info *o) = q_temp(o).fp;
		      for (s7_pointer slow = lst; is_pair(lst); lst = cdr(lst), slow = cdr(slow))
			{
			  slot_set_value(slot, car(lst));
			  if (fp(o) != sc->F) return(lst);
			  if (!is_pair(cdr(lst))) return(sc->F);
			  lst = cdr(lst);
			  if (lst == slow) return(sc->F);
			  slot_set_value(slot, car(lst));
			  if (fp(o) != sc->F) return(lst);
			}}
		  else
		    for (s7_pointer slow = lst; is_pair(lst); lst = cdr(lst), slow = cdr(slow))
		      {
			slot_set_value(slot, car(lst));
			if (q_call(o).fb(o)) return(lst);
			if (!is_pair(cdr(lst))) return(sc->F);
			lst = cdr(lst);
			if (lst == slow) return(sc->F);
			slot_set_value(slot, car(lst));
			if (q_call(o).fb(o)) return(lst);
		      }
		  return(sc->F);
		}
	      set_no_bool_opt(body);
	    }}
      if (type(eq_func) < T_CONTINUATION)
	return(method_or_bust(sc, eq_func, sc->member_symbol, args, a_procedure_string, 3));
      if (!s7_is_aritable(sc, eq_func, 2))
	wrong_type_error_nr(sc, sc->member_symbol, 3, eq_func, an_eq_func_string);
      if (is_null(lst)) return(sc->F);
      if ((is_any_macro(eq_func)) && (!is_c_macro(eq_func)))
	s7i_lc_clear_all_optimizations(sc, closure_body(eq_func));
      y = list_1(sc, sc->temp9 = copy_proper_list(sc, args)); /* this could probably be handled with a counter cell (cdr here is unused) */
      sc->temp9 = y;
      set_opt1_fast(y, lst);
      set_opt2_slow(y, lst);
      begin_temp(sc->x, y);
      push_stack(sc, OP_MEMBER_IF, list_1(sc, y), eq_func);
      end_temp(sc->x);
      sc->temp9 = sc->unused;
      if (needs_copied_args(eq_func))
	push_stack(sc, OP_APPLY, list_2_unchecked(sc, car(args), car(lst)), eq_func);
      else
	{
	  set_car(sc->t2_1, car(args));
	  set_car(sc->t2_2, car(lst));
	  push_stack(sc, OP_APPLY, sc->t2_1, eq_func);
	}
      return(sc->unspecified);
    }
  if (is_null(lst)) return(sc->F);
  {
    s7_pointer obj = car(args);
    if (is_simple(obj))
      return(s7_memq(sc, obj, lst));
    /* the only things that aren't simply == here are c_object, string, number, vector, hash-table, pair, and c_pointer, but all the other cases are unlikely */
    if (is_number(obj))
      return(memv_number(sc, obj, lst));
    return(member(sc, obj, lst));
  }
}

s7_pointer member_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if ((args == 3) && (is_normal_symbol(cadddr(expr))))
    {
      if (cadddr(expr) == sc->is_eq_symbol) return(memq_chooser(sc, global_value(sc->memq_symbol), 2, expr));
      if (cadddr(expr) == sc->is_eqv_symbol) return(global_value(sc->memv_symbol));
    }
  return(func);
}

bool op_member_if(s7_scheme *sc)
{
  const s7_pointer orig_args = car(sc->args);
  /* code=func, args = (list (list original args)) with opt1_fast->position in cadr (the list),
   *   the extra indirection (list (list...)) is needed because call/cc copies arg lists
   * value = result of comparison
   */
  if (sc->value != sc->F)                      /* previous comparison was not #f -- return list */
    {
      sc->value = opt1_fast(orig_args);
      return(true);
    }
  if (!is_pair(cdr(opt1_fast(orig_args))))      /* no more args -- return #f */
    {
      sc->value = sc->F;
      return(true);
    }
  set_opt1_fast(orig_args, cdr(opt1_fast(orig_args))); /* cdr down arg list */

  if (sc->cur_op == OP_MEMBER_IF1)
    {
      /* circular list check */
      if (opt1_fast(orig_args) == opt2_slow(orig_args))
	{
	  sc->value = sc->F;
	  return(true);
	}
      set_opt2_slow(orig_args, cdr(opt2_slow(orig_args))); /* cdr down the slow list (check for circular list) */
      push_stack_direct(sc, OP_MEMBER_IF);
    }
  else push_stack_direct(sc, OP_MEMBER_IF1);

  if (needs_copied_args(sc->code))
    sc->args = list_2(sc, caar(orig_args), car(opt1_fast(orig_args)));
  else sc->args = set_plist_2(sc, caar(orig_args), car(opt1_fast(orig_args)));
  return(false);
}

s7_pointer list_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args == 0) return(sc->list_0);
  if (args == 1) return(sc->list_1);
  if (args == 2) return(sc->list_2);
  if (args == 3) return(sc->list_3);
  return((args == 4) ? sc->list_4 : func);
}

void check_list_validity(s7_scheme *sc, const char *caller, s7_pointer lst)
{
  s7_pointer p = lst;
  for (int32_t i = 1; is_pair(p); p = cdr(p), i++)
    if (!s7_is_valid(sc, car(p)))
      {
	if (i < 11)
	  s7_warn(sc, 256, "the %s argument to %s: %p, is not an s7 object\n", s7i_lc_ordinal(i), caller, car(p));
	else s7_warn(sc, 256, "%s: argument number %d is not an s7 object: %p\n", caller, i, car(p));
      }
}

s7_pointer s7_list(s7_scheme *sc, s7_int num_values, ...)
{
  va_list ap;
  s7_pointer p;
  if (num_values == 0) return(sc->nil);
  begin_temp(sc->v, p = make_list(sc, num_values, sc->unused));
  va_start(ap, num_values);
  for (s7_int i = 0; i < num_values; i++, p = cdr(p))
    set_car(p, va_arg(ap, s7_pointer));
  va_end(ap);
  if (sc->safety > no_safety)
    check_list_validity(sc, __func__, sc->v);
  return_with_end_temp(sc->v);
}

s7_pointer s7_list_nl(s7_scheme *sc, s7_int num_values, ...) /* arglist should be NULL terminated */
{
  s7_int i = 0;
  va_list ap;
  s7_pointer p;

  if (num_values == 0) return(sc->nil);
  begin_temp(sc->v, make_list(sc, num_values, sc->unused));
  va_start(ap, num_values);
  for (s7_pointer q = sc->v; i < num_values; i++, q = cdr(q))
    {
      p = va_arg(ap, s7_pointer);
      if (!p)
	{
	  va_end(ap);
	  s7i_lc_wrong_num_args(sc, "not enough arguments for s7_list_nl: ~S", 39, sc->v); /* ideally we'd sublist this and append extra below */
	}
      set_car(q, p);
    }
  p = va_arg(ap, s7_pointer);
  va_end(ap);
  if (p) s7i_lc_wrong_num_args(sc, "too many arguments for s7_list_nl: ~S", 37, sc->v);

  if (sc->safety > no_safety)
    check_list_validity(sc, __func__, sc->v);
  return_with_end_temp(sc->v);
}

s7_pointer safe_list_1(s7_scheme *sc)
{
  if (!safe_list_is_in_use(sc->safe_lists[1]))
    {
      sc->current_safe_list = 1;
      set_safe_list_in_use(sc->safe_lists[1]);
#if S7_DEBUGGING
      sc->safe_list_uses[1]++;
#endif
      return(sc->safe_lists[1]);
    }
  return(cons(sc, sc->nil, sc->nil));
}

s7_pointer safe_list_2(s7_scheme *sc)
{
  if (!safe_list_is_in_use(sc->safe_lists[2]))
    {
      sc->current_safe_list = 2;
      set_safe_list_in_use(sc->safe_lists[2]);
#if S7_DEBUGGING
      sc->safe_list_uses[2]++;
#endif
      return(sc->safe_lists[2]);
    }
  return(cons_unchecked(sc, sc->nil, list_1(sc, sc->nil)));
}

s7_pointer make_safe_list(s7_scheme *sc, s7_int num_args)
{
  if (num_args < NUM_SAFE_LISTS)
    {
      if (!is_pair(sc->safe_lists[num_args]))
	sc->safe_lists[num_args] = semipermanent_list(sc, num_args);
      if (!safe_list_is_in_use(sc->safe_lists[num_args]))
	{
	  sc->current_safe_list = num_args;
	  set_safe_list_in_use(sc->safe_lists[num_args]);
#if S7_DEBUGGING
	  sc->safe_list_uses[num_args]++;
#endif
	  return(sc->safe_lists[num_args]);
	}}
  return(make_big_list(sc, num_args, sc->nil));
}

s7_pointer safe_list_if_possible(s7_scheme *sc, s7_int num_args)
{
  if (num_args < NUM_SAFE_PRELISTS)
    {
      if (safe_list_is_in_use(sc->safe_lists[num_args]))
	return(make_list(sc, num_args, sc->nil));

      sc->current_safe_list = num_args;
      set_safe_list_in_use(sc->safe_lists[num_args]);
#if S7_DEBUGGING
      sc->safe_list_uses[num_args]++;
#endif
      return(sc->safe_lists[num_args]);
    }
  return(make_safe_list(sc, num_args));
}

s7_pointer g_list_append(s7_scheme *sc, s7_pointer args)
{
  s7_pointer tp = sc->nil, np = NULL, pp;

  /* we know here that car(args) is a list and cdr(args) is not nil; this function does not check sc->max_list_length; called only in g_append */
  gc_protect_via_stack(sc, args);
  for (s7_pointer arglist = args; is_pair(arglist); arglist = cdr(arglist)) /* not dotted */
    {
      const s7_pointer p = car(arglist);
      s7_pointer func;
      if ((has_active_methods(sc, p)) &&
	  ((func = s7i_lc_find_method_with_let(sc, p, sc->append_symbol)) != sc->undefined))
	{
	  unstack_gc_protect(sc);
	  return(s7_apply_function(sc, func, (is_null(tp)) ? arglist : set_ulist_1(sc, tp, arglist)));
	}
      if (is_null(cdr(arglist)))
	{
	  if (is_null(tp))
	    {
	      /* Guile: (append '() 1): 1, r7rs claims an improper list is the result, yet its own examples contradict that */
	      unstack_gc_protect(sc);
	      return(p);
	    }
	  if (is_list(p))
	    set_cdr(np, p);
	  else
	    {
	      s7_int len = s7i_lc_sequence_length(sc, p);
	      if (len > 0)
		set_cdr(np, s7i_lc_copy_1(sc, sc->append_symbol, set_plist_2(sc, p, make_list(sc, len, sc->unused))));
	      else
		if (len < 0)
		  set_cdr(np, p);
	    }
	  sc->temp8 = sc->unused;
	  unstack_gc_protect(sc);
	  return(tp);
	}
      if (!is_sequence(p))
	{
	  unstack_gc_protect(sc);
	  wrong_type_error_nr(sc, sc->append_symbol, position_of(arglist, args), p, a_sequence_string);
	}
      if (!s7i_lc_sequence_is_empty(sc, p))
	{
	  if (is_pair(p))
	    {
	      if (!s7_is_proper_list(sc, p))
		{
		  sc->temp8 = sc->unused;
		  unstack_gc_protect(sc);
		  wrong_type_error_nr(sc, sc->append_symbol, position_of(arglist, args), p, a_proper_list_string);
		}
	      if (is_null(tp))
		{
		  tp = list_1(sc, car(p));
		  np = tp;
		  sc->temp8 = tp; /* GC protect? */
		  pp = cdr(p);
		}
	      else pp = p;
	      for (; is_pair(pp); pp = cdr(pp), np = cdr(np))
		set_cdr(np, list_1(sc, car(pp)));
	    }
	  else
	    {
	      const s7_int len = s7i_lc_sequence_length(sc, p);
	      if (len > 0)
		{
		  if (is_null(tp))
		    {
		      tp = s7i_lc_copy_1(sc, sc->append_symbol, set_plist_2(sc, p, make_list(sc, len, sc->unused)));
		      np = tp;
		      sc->temp8 = tp;
		    }
		  else set_cdr(np, s7i_lc_copy_1(sc, sc->append_symbol, set_plist_2(sc, p, make_list(sc, len, sc->unused))));
		  for (; is_pair(cdr(np)); np = cdr(np));
		}
	      else
		if (len < 0)
		  {
		    unstack_gc_protect(sc);
		    wrong_type_error_nr(sc, sc->append_symbol, position_of(arglist, args), p, a_sequence_string);
		  }}}}
  unstack_gc_protect(sc);
  return(tp);
}

/* Functions migrated from src/s7.c */
s7_pointer set_elist_1(s7_scheme *sc, s7_pointer x1)
{
  set_car(sc->elist_1, x1);
  return(sc->elist_1);
}

s7_pointer set_elist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2)
{
  set_car(sc->elist_2, x1);
  set_cadr(sc->elist_2, x2);
  return(sc->elist_2);
}

s7_pointer set_elist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3)
{
  s7_pointer p = sc->elist_3;
  set_car(p, x1); p = cdr(p);
  set_car(p, x2); p = cdr(p);
  set_car(p, x3);
  return(sc->elist_3);
}

s7_pointer set_elist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4)
{
  s7_pointer p = sc->elist_4;
  set_car(p, x1); p = cdr(p);
  set_car(p, x2); p = cdr(p);
  set_car(p, x3); p = cdr(p);
  set_car(p, x4);
  return(sc->elist_4);
}

s7_pointer set_elist_5(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5)
{
  set_car(sc->elist_5, x1);
  set_elist_4(sc, x2, x3, x4, x5);
  return(sc->elist_5);
}

s7_pointer set_elist_6(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5, s7_pointer x6)
{
  set_car(sc->elist_6, x1);
  set_elist_5(sc, x2, x3, x4, x5, x6);
  return(sc->elist_6);
}

s7_pointer set_elist_7(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5, s7_pointer x6, s7_pointer x7)
{
  set_car(sc->elist_7, x1);
  set_elist_6(sc, x2, x3, x4, x5, x6, x7);
  return(sc->elist_7);
}

s7_pointer set_wlist_3(s7_pointer lst, s7_pointer x1, s7_pointer x2, s7_pointer x3)
{
  s7_pointer p = lst;
  set_car(p, x1); p = cdr(p);
  set_car(p, x2); p = cdr(p);
  set_car(p, x3);
  return(lst);
}

s7_pointer set_wlist_4(s7_pointer lst, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4)
{
  s7_pointer p = lst;
  set_car(p, x1); p = cdr(p);
  set_car(p, x2); p = cdr(p);
  set_car(p, x3); p = cdr(p);
  set_car(p, x4);
  return(lst);
}

s7_pointer set_mlist_1(s7_scheme *sc, s7_pointer x1)
{
  set_car(sc->mlist_1, x1);
  return(sc->mlist_1);
}

s7_pointer set_mlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* mlist_3 saves 3 in tmock -- see ~/old/s7-mlist_3.c */
{
  set_car(sc->mlist_2, x1);
  set_cadr(sc->mlist_2, x2);
  return(sc->mlist_2);
}

s7_pointer set_plist_1(s7_scheme *sc, s7_pointer x1)
{
  set_car(sc->plist_1, x1);
  return(sc->plist_1);
}

s7_pointer set_plist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2)
{
  set_car(sc->plist_2, x1);
  set_car(sc->plist_2_2, x2);
  return(sc->plist_2);
}

s7_pointer set_plist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3)
{
  return(set_wlist_3(sc->plist_3, x1, x2, x3));
}

s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4)
{
  return(set_wlist_4(sc->plist_4, x1, x2, x3, x4));
}

s7_pointer set_qlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* let_ref_fallback */
{
  set_car(sc->qlist_2, x1);
  set_cadr(sc->qlist_2, x2);
  return(sc->qlist_2);
}

s7_pointer set_qlist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3) /* let_set_fallback */
{
  return(set_wlist_3(sc->qlist_3, x1, x2, x3));
}

s7_pointer set_clist_1(s7_scheme *sc, s7_pointer x1) /* for c_object length method etc, a "weak" list */
{
  set_car(sc->clist_1, x1);
  return(sc->clist_1);
}

s7_pointer set_clist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* for c_object equal method etc, a "weak" list */
{
  set_car(sc->clist_2, x1);
  set_cadr(sc->clist_2, x2);
  return(sc->clist_2);
}

s7_pointer set_dlist_1(s7_scheme *sc, s7_pointer x1) /* another like clist: temp usage, "weak" (not gc_marked), but semipermanent list */
{
  set_car(sc->dlist_1, x1);
  return(sc->dlist_1);
}

s7_pointer set_ulist_1(s7_scheme *sc, s7_pointer x1, s7_pointer x2)
{
  set_car(sc->u1_1, x1);
  set_cdr_unchecked(sc->u1_1, x2);
  return(sc->u1_1);
}
