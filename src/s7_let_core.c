/* s7_let_core.c - s7_let_core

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
#include "s7_let_core.h"
#include "s7_symbol.h"
#include "s7_starlet.h"
s7_pointer s7i_letc_alloc_pointer(s7_scheme *sc);
void s7i_letc_add_semipermanent_let_or_slot(s7_scheme *sc, s7_pointer obj);
void s7i_letc_remove_from_heap(s7_scheme *sc, s7_pointer x);
s7_pointer s7i_letc_petrify(s7_scheme *sc, s7_pointer x);
void *s7i_sym_permalloc(s7_scheme *sc, s7_int bytes);
void s7i_letc_remove_gensym_from_heap(s7_scheme *sc, s7_pointer x);
no_return void wrong_number_of_arguments_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer args);

s7_pointer make_semipermanent_let(s7_scheme *sc, s7_pointer vars)
{
  s7_pointer slot;
  const s7_pointer let = s7i_letc_alloc_pointer(sc);
  set_full_type(let, T_LET | T_SAFE_PROCEDURE | T_UNHEAP);
  let_set_id(let, ++sc->let_number);
  let_set_outlet(let, sc->curlet);
  slot = make_semipermanent_slot(sc, caar(vars), sc->F);
  s7i_letc_add_semipermanent_let_or_slot(sc, slot);
  symbol_set_local_slot(caar(vars), sc->let_number, slot);
  let_set_slots(let, slot);
  for (s7_pointer var = cdr(vars); is_pair(var); var = cdr(var))
    {
      s7_pointer last_slot = slot;
      slot = make_semipermanent_slot(sc, caar(var), sc->F);
      s7i_letc_add_semipermanent_let_or_slot(sc, slot);
      symbol_set_local_slot(caar(var), sc->let_number, slot);
      slot_set_next(last_slot, slot);
    }
  slot_set_next(slot, slot_end);
  s7i_letc_add_semipermanent_let_or_slot(sc, let); /* need to mark outlet and maybe slot values */
  return(let);
}

extern inline s7_pointer checked_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value)
{
  if (slot_has_setter(slot))
    slot_set_value(slot, call_setter(sc, slot, value));
  else
    {
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_set_symbol, slot_symbol(slot)));
      slot_set_value(slot, value);
    }
  return(slot_value(slot));
}

s7_pointer let_fill(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer let = car(args);
  s7_pointer val;
  if (let == sc->rootlet)
    out_of_range_error_nr(sc, sc->fill_symbol, int_one, let, wrap_string(sc, "can't fill! rootlet", 19));
  if (let == sc->starlet)
    out_of_range_error_nr(sc, sc->fill_symbol, int_one, let, wrap_string(sc, "can't fill! *s7*", 16));
  /* (owlet) copies sc->owlet, so let can't be sc->owlet */
  if (is_funclet(let))
    out_of_range_error_nr(sc, sc->fill_symbol, int_one, let, wrap_string(sc, "can't fill! a funclet", 21));
  val = cadr(args);
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    checked_slot_set_value(sc, slot, val);
  return(val);
}

s7_int let_length(s7_scheme *sc, s7_pointer let)
{
  /* used by length, applicable_length, copy, and some length optimizations */
  if (let == sc->rootlet)
    {
      s7_int i = 0;
      for (s7_pointer slot = sc->rootlet_slots; is_not_slot_end(slot); i++, slot = next_slot(slot));
      return(i);
    }
  if (let == sc->starlet)
    return(starlet_length());
  if (has_active_methods(sc, let))
    {
      s7_pointer length_func = find_method(sc, let, sc->length_symbol);
      if (length_func != sc->undefined)
	{
	  s7_pointer num = s7_apply_function(sc, length_func, set_plist_1(sc, let));
	  return((s7_is_integer(num)) ? s7_integer(num) : -1); /* ?? */
	}}
  {
    s7_int i = 0;
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); i++, slot = next_slot(slot));
    return(i);
  }
}

void slot_set_setter(s7_pointer slot, s7_pointer val)
{
  if ((type(val) == T_C_FUNCTION) &&
      (c_function_has_bool_setter(val)))
    slot_set_setter_1(slot, c_function_bool_setter(val));
  else slot_set_setter_1(slot, val);
}

void slot_set_value_with_hook_1(s7_scheme *sc, s7_pointer slot, s7_pointer value)
{
  /* (set! (hook-functions *rootlet-redefinition-hook*) (list (lambda (hook) (format *stderr* "~A ~A~%" (hook 'name) (hook 'value))))) */
  s7_pointer symbol = slot_symbol(slot);
  if ((global_slot(symbol) == slot) &&
      (value != slot_value(slot)))
    s7_call(sc, sc->rootlet_redefinition_hook, set_plist_2(sc, symbol, value));
  slot_set_value(slot, value);
}

void remove_let_from_heap(s7_scheme *sc, s7_pointer let)
{
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    {
      s7_pointer val = slot_value(slot);
      if ((has_closure_let(val)) &&
	  (in_heap(closure_pars(val))))
	remove_function_from_heap(sc, val);
    }
  let_set_removed(let);
}

s7_pointer funclet_entry(s7_scheme *sc, s7_pointer x, s7_pointer sym)
{
  if ((has_closure_let(x)) && (is_let(closure_let(x))) && (closure_let(x) != sc->rootlet))
    {
      s7_pointer val = symbol_to_local_slot(sc, sym, closure_let(x));
      if ((!is_slot(val)) && (let_outlet(closure_let(x)) != sc->rootlet))
	val = symbol_to_local_slot(sc, sym, let_outlet(closure_let(x)));
      if (is_slot(val))
	return(slot_value(val));
    }
  return(NULL);
}

void remove_function_from_heap(s7_scheme *sc, s7_pointer value)
{
  s7i_letc_remove_from_heap(sc, closure_pars(value));
  s7i_letc_remove_from_heap(sc, closure_body(value)); /* this is where the compute time goes */
  /* remove closure if it's local to current func (meaning (define f (let ...) (lambda ...)) removes the enclosing let) */

  { /* not sure this is worth the effort (finds 46 strings during s7test, checks 407 functions) */
    s7_pointer val = funclet_entry(sc, value, sc->local_documentation_symbol);
    if ((val) && (is_string(val)) && (in_heap(val))) s7i_letc_petrify(sc, val);
  }
  {
    s7_pointer let = closure_let(value);
    if ((is_let(let)) && (!let_removed(let)) && (let != sc->shadow_rootlet))
      {
	let = let_outlet(let);
	if ((is_let(let)) && (!let_removed(let)) && (let != sc->shadow_rootlet))
	  {
	    remove_let_from_heap(sc, let);
	    let = let_outlet(let);
	    if ((is_let(let)) && (!let_removed(let)) && (let != sc->shadow_rootlet))
	      remove_let_from_heap(sc, let);
	  }}}
}

void add_slot_to_rootlet(s7_scheme *sc, s7_pointer slot)
{
  set_in_rootlet(slot);
  slot_set_next(slot, sc->rootlet_slots);
  sc->rootlet_slots = slot;
}

void add_to_unlet(s7_scheme *sc, s7_pointer symbol)
{
  unlet_entry_t *new_entry = (unlet_entry_t *)s7i_sym_permalloc(sc, sizeof(unlet_entry_t));
  new_entry->symbol = symbol;
  new_entry->next = sc->unlet_entries;
  sc->unlet_entries = new_entry;
}

s7_pointer s7_make_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value)
{
  if ((!is_let(let)) || (let == sc->rootlet))
    {
      s7_pointer slot;
      if (is_immutable(sc->rootlet))
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't define '~S; rootlet is immutable", 38), symbol));
      if ((sc->safety <= no_safety) &&
	  (has_closure_let(value)))
	remove_function_from_heap(sc, value); /* optimization of access pointers happens later so presumably this is safe */

      /* first look for existing slot -- this is not always checked before calling s7_make_slot */
      if (is_slot(global_slot(symbol)))
	{
	  slot = global_slot(symbol);
	  if (is_immutable_slot(slot))        /* 2-Oct-23: (immutable! 'abs) (set! abs 3) */
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->set_symbol, symbol));
	  symbol_increment_ctr(symbol);
	  slot_set_value_with_hook(slot, value);
	  return(slot);
	}

      slot = make_semipermanent_slot(sc, symbol, value);
      add_slot_to_rootlet(sc, slot);
      set_global_slot(symbol, slot);
      if (is_global(symbol))                  /* never defined locally (symbol_id tracks let_id) */
	{
	  if ((!is_gensym(symbol)) &&
	      (!initial_value_is_defined(sc, symbol)) &&
	      (!in_heap(value)) &&         /* else initial_value can be GC'd if symbol set! (initial != global, initial unprotected) */
	       ((!sc->string_signature) || /* from init_signatures -- maybe need a boolean for this */
	       (is_c_function(value))))    /* || (is_syntax(value)) -- we need 'else as a special case? */
	    /* the string_signature business means only the initial rootlet c_functions take part in unlet.  It would be neat if any
	     *   cload library's c_functions could be there as well, but then (unlet) needs to know which lets are in the chain.
	     *   The current shadow_rootlet could be saved in each initial_value, these could be marked in some way, then the chain
	     *   searched in (unlet) to get the currently active lets -- maybe too complex?  We could also provide a way to overrule
	     *   the string_signature check, but then symbol collisions would probably be resolved as the last loaded (which might not
	     *   be in the active chain).
	     * Also, the c_function check is overly paranoid -- all we need is that the value is semipermanent (T_UNHEAP?).
	     * But I don't see any interesting omissions.
	     */
	    {
	      set_initial_value(symbol, value);
	      if ((!sc->string_signature) && ((is_c_function(value)) || (is_syntax(value)))) /* syntax probably can't happen here (handled explicitly in syntax procedure) */
		add_to_unlet(sc, symbol);
	    }
	  set_local_slot(symbol, slot);
	}
      symbol_increment_ctr(symbol);
      if ((is_gensym(symbol)) && (in_heap(symbol)))
	s7i_letc_remove_gensym_from_heap(sc, symbol);
      return(slot);
    }
  return(add_slot_checked_with_id(sc, let, symbol, value));
  /* there are about as many lets as local variables -- this strikes me as surprising, but it holds up across a lot of code */
}

s7_pointer make_slot(s7_scheme *sc, s7_pointer variable, s7_pointer value)
{
  s7_pointer slot;
  new_cell(sc, slot, T_SLOT);
  slot_set_symbol_and_value(slot, variable, value);
  return(slot);
}

int32_t position_of(const s7_pointer p, s7_pointer args)
{
  int32_t i;
  for (i = 1; p != args; i++, args = cdr(args));
  return(i);
}

s7_int s7i_position_of(const s7_pointer p, s7_pointer args)
{
  return((s7_int)position_of(p, args));
}

bool op_implicit_let_ref_c(s7_scheme *sc)
{
  s7_pointer let = lookup_checked(sc, car(sc->code));
  if (!is_let(let)) {sc->last_function = let; return(false);}
  sc->value = let_ref_p_pp(sc, let, opt3_con(sc->code));
  return(true);
}

bool op_implicit_let_ref_a(s7_scheme *sc)
{
  s7_pointer sym, let = lookup_checked(sc, car(sc->code));
  if (!is_let(let)) {sc->last_function = let; return(false);}
  sym = fx_call(sc, cdr(sc->code));
  if (is_symbol(sym))
    sc->value = let_ref_p_pp(sc, let, (is_keyword(sym)) ? keyword_symbol(sym) : sym);
  else sc->value = let_ref(sc, let, sym);
  return(true);
}

s7_pointer fx_implicit_let_ref_c(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer let = lookup_checked(sc, car(arg)); /* the let */
  if (!is_let(let))
    return(s7_apply_function(sc, let, list_1(sc, opt3_con(arg))));
  return(let_ref_p_pp(sc, let, opt3_con(arg)));
}
