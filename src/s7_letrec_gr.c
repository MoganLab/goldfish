#include "s7_internal.h"
#include "s7_letrec_gr.h"
#include "s7_op_let_rem.h"
#include "s7_scheme_let.h"
s7_pointer add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);



/* Functions migrated from src/s7.c */
bool op_let_star_shadowed(s7_scheme *sc)
{
  while (true)
    {
      set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caar(sc->code), sc->value));
      sc->code = cdr(sc->code);
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      push_stack_direct(sc, OP_LET_STAR_SHADOWED);
	      sc->code = car(val);
	      return(true);
	    }}
      else break;
    }
  sc->code = cdr(sc->args); /* original sc->code set in push_stack above */
  return(false);
}

void op_let_star_na(s7_scheme *sc)
{
  /* fx safe does not mean we can dispense with the inner lets (curlet is safe for example) */
  s7_uint let_counter = S7_INT64_MAX;
  sc->code = cdr(sc->code);
  for (s7_pointer last_slot = NULL, vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer binding = car(vars);
      const s7_pointer val = fx_call(sc, cdr(binding)); /* eval in outer let */
      if (let_counter == sc->capture_let_counter)
	{
	  if (!last_slot)
	    {
	      add_slot_checked(sc, sc->curlet, car(binding), val);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(binding), val);
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(binding), val));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}}
  sc->code = T_Pair(cdr(sc->code));
}

void op_let_star_na_a(s7_scheme *sc)
{
  s7_uint let_counter = S7_INT64_MAX;
  sc->code = cdr(sc->code);
  for (s7_pointer last_slot = NULL, vars = car(sc->code); is_pair(vars); vars = cdr(vars))
    {
      const s7_pointer binding = car(vars);
      const s7_pointer val = fx_call(sc, cdr(binding));
      if (let_counter == sc->capture_let_counter)
	{
	  if (!last_slot)
	    {
	      add_slot_checked(sc, sc->curlet, car(binding), val);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_at_end(sc, let_id(sc->curlet), last_slot, car(binding), val);
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, car(binding), val));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}}
  sc->value = fx_call(sc, cdr(sc->code));
}

void op_named_let_star(s7_scheme *sc)
{
  s7_pointer code = cdr(sc->code); /* code: (name vars ...) */
  set_curlet(sc, make_let(sc, sc->curlet));
  push_stack(sc, OP_LET_STAR1, code, cadr(code));
  sc->code = opt2_con(code);
}

void op_let_star2(s7_scheme *sc)
{
  s7_pointer code = cdr(sc->code);
  /* check_stack_size(sc); */ /* t101-42 but commented out */
  push_stack(sc, OP_LET_STAR1, code, car(code));
  sc->code = opt2_con(code);
}

bool op_letrec1(s7_scheme *sc)
{
  s7_pointer slot;
  slot_set_pending_value(sc->args, sc->value);
  for (slot = next_slot(sc->args); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
    slot_set_pending_value(slot, fx_call(sc, slot_expression(slot)));
  if (is_not_slot_end(slot))
    {
      push_stack(sc, OP_LETREC1, slot, sc->code);
      sc->code = car(slot_expression(slot));
      return(true);
    }
  op_letrec2(sc);
  sc->code = T_Pair(cdr(sc->code));
  return(false);
}

bool op_letrec_star_unchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /* get all local vars and set to #<undefined>
   * eval each member of values list and assign immediately, as in let*
   * eval body
   */
  set_curlet(sc, make_let(sc, sc->curlet));
  if (is_pair(car(code)))
    {
      s7_pointer slot;
      for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
	{
	  slot = add_slot_checked(sc, sc->curlet, caar(vars), sc->undefined);
	  slot_set_expression(slot, cdar(vars));
	}
      let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));

      for (slot = let_slots(sc->curlet); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
	slot_set_value(slot, fx_call(sc, slot_expression(slot)));
      if (is_not_slot_end(slot))
	{
	  push_stack(sc, OP_LETREC_STAR1, slot, code);
	  sc->code = car(slot_expression(slot));
	  return(true);
	}}
  sc->code = T_Pair(cdr(code));
  return(false);
}

bool op_letrec_star1(s7_scheme *sc)
{
  s7_pointer slot = sc->args;
  slot_set_value(slot, sc->value);

  for (slot = next_slot(slot); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
    slot_set_value(slot, fx_call(sc, slot_expression(slot)));
  if (is_not_slot_end(slot))
    {
      push_stack(sc, OP_LETREC_STAR1, slot, sc->code);
      sc->code = car(slot_expression(slot));
      return(true);
    }
  letrec_setup_closures(sc);
  sc->code = T_Pair(cdr(sc->code));
  return(false);
}
