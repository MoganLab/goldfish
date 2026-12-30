#include "s7_internal.h"
typedef enum {unsafe_body=0, recur_body, safe_body, very_safe_body} body_t;
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
#include "s7_op_let_rem.h"
#include "s7_scheme_let.h"
#include "s7_check_let.h"
#include "s7_optimize_core.h"
#include "s7_error.h"
#include "s7_let_core.h"
#define add_slot(Sc, Let, Symbol, Value) add_slot_unchecked(Sc, Let, Symbol, Value, let_id(Let))
s7_pointer add_slot_unchecked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)



/* Functions migrated from src/s7.c */
void op_named_let_1(s7_scheme *sc, s7_pointer args) /* sc->code = (name vars . body), args = vals in decl order */
{
  const s7_pointer body = cddr(sc->code);
  const s7_int n = opt2_int(sc->code); /* num pars, see check_named_let called in check_let, normally 1, sometimes 2..4 */
  if (n == 1)
    begin_temp(sc->y, list_1(sc, caaadr(sc->code)));
  else
    {
      begin_temp(sc->y, sc->nil);
      for (s7_pointer vars = cadr(sc->code); is_pair(vars); vars = cdr(vars))
	{
	  sc->y = cons(sc, caar(vars), sc->y); /* this consing is not completely wasted -- it becomes the closure arg list below (why is this needed?)  */
	  vars = cdr(vars);
	  if (!is_pair(vars)) break;
	  sc->y = cons_unchecked(sc, caar(vars), sc->y);
	}
      sc->y = proper_list_reverse_in_place(sc, sc->y); /* needed for closure_pars */
    }
  set_curlet(sc, make_let(sc, sc->curlet));
  begin_temp(sc->v, make_closure_unchecked(sc, sc->y, body, T_CLOSURE, n)); /* n = num pars */
  add_slot(sc, sc->curlet, car(sc->code), sc->v);
  set_curlet(sc, make_let(sc, sc->curlet)); /* inner let */
  for (s7_pointer vars = sc->y; is_not_null(args); vars = cdr(vars), args = cdr(args))
    {
      add_slot_unchecked_with_id(sc, sc->curlet, car(vars), car_unchecked(args));
      vars = cdr(vars); args = cdr(args);
      if (is_null(args)) break;
      add_slot_checked_with_id(sc, sc->curlet, car(vars), car_unchecked(args));
    }
  closure_set_let(sc->v, sc->curlet);
  let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));
  end_temp(sc->y);
  end_temp(sc->v);
  sc->code = T_Pair(body);
}

bool op_let_1(s7_scheme *sc)
{ /* op_let form: (let ((i 0) (j 1)) (+ i j)), code: ((i 0) (j 1)), value: (((i 0) (j 1)) (+ i j)), args: ()
   * op_named_let: (let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i)), code: ((i 0)), value: (loop ((i 0)) (if (< i 3) (loop (+ i 1)) i)), args: ()
   * eval->op_let_unchecked: (let ((i (catch #t (lambda () 1) (lambda (t i) 'error))) (j 2)) (+ i j))) (in a function),
   *    code: ((j 2)), value: 1, args: ((((i (catch #t (lambda () 1) (lambda (t i) 'error))) (j 2)) (+ i j)))
   */
  /* true -> BEGIN, false -> EVAL */
  while (true)
    {
      sc->args = cons(sc, sc->value, sc->args); /* sc->value can be a mutable number here */
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      check_stack_size(sc);
	      push_stack(sc, OP_LET1, sc->args, cdr(sc->code)); /* come back here */
	      sc->code = car(val);
	      return(false); /* goto EVAL */
	    }
	  sc->code = cdr(sc->code);
	}
      else break;
    }
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = car(sc->args); /* restore the original form */
  {
    s7_pointer vals = cdr(sc->args); /* car=form */
    s7_int id;
    sc->temp8 = vals;
    set_curlet(sc, make_let(sc, T_Let(sc->curlet)));
    if (is_symbol(car(sc->code)))
      {
	op_named_let_1(sc, vals); /* inner let here */
	sc->temp8 = sc->unused;
	return(true);
      }
    id = let_id(sc->curlet);
    if (is_pair(vals))
      {
	s7_pointer vars = car(sc->code);
	s7_pointer last_slot = add_slot_unchecked_with_id(sc, sc->curlet, caar(vars), car_unchecked(vals));
	for (vars = cdr(vars), vals = cdr(vals); is_not_null(vals); vars = cdr(vars), vals = cdr(vals))
	  last_slot = add_slot_checked_at_end(sc, id, last_slot, caar(vars), car_unchecked(vals)); /* not unchecked -- tlimit.scm */
      }}
  sc->code = T_Pair(cdr(sc->code));
  sc->temp8 = sc->unused;
  return(true); /* goto BEGIN */
}

bool op_let(s7_scheme *sc) /* from OP_LET */
{
  /* sc->code is everything after the let: (let ((a 1)) a) so sc->code is (((a 1)) a) */
  /*   car can be either a list or a symbol ("named let") */
  bool named_let;

  sc->code = check_let(sc);
  sc->value = sc->code;
  named_let = is_symbol(car(sc->code));
  sc->code = (named_let) ? cadr(sc->code) : car(sc->code);
  if (is_null(sc->code))                    /* (let [name] () ...):  no bindings, so skip that step */
    {
      sc->code = sc->value;
      set_curlet(sc, make_let(sc, sc->curlet));
      if (named_let)  /* see also below -- there are 3 cases */
	{
	  const s7_pointer body = cddr(sc->code);
	  set_opt2_int(cdr(sc->code), 0);
	  begin_temp(sc->y, make_closure_unchecked(sc, sc->nil, body, T_CLOSURE, 0));
	  /* args = () in new closure, see NAMED_LET_NO_VARS above */
	  /* if this is a safe closure, we can build its let in advance and name it (a thunk in this case) */
	  set_funclet(closure_let(sc->y));
	  funclet_set_function(closure_let(sc->y), car(sc->code));
	  add_slot_checked(sc, sc->curlet, car(sc->code), sc->y);
	  set_curlet(sc, make_let(sc, sc->curlet)); /* inner let */
	  sc->code = T_Pair(body);
	  end_temp(sc->y);
	}
      else sc->code = T_Pair(cdr(sc->code));
      return(true); /* goto BEGIN */
    }
  sc->args = sc->nil;
  /* value: (((i 0)) (+ i 1)), code: ((i 0)) */
  return(op_let_1(sc));  /* sc->code == vars, sc->value = original sc->code */
}

/* */ bool op_let_star1(s7_scheme *sc)
{
  s7_uint let_counter = S7_INT64_MAX;
  s7_pointer last_slot = NULL;
  while (true)
    {
      if (let_counter == sc->capture_let_counter)
	{
	  if (last_slot == NULL)
	    {
	      add_slot_checked(sc, sc->curlet, caar(sc->code), sc->value);
	      last_slot = let_slots(sc->curlet);
	    }
	  else last_slot = add_slot_checked_at_end(sc, let_id(sc->curlet), last_slot, caar(sc->code), sc->value); /* was unchecked */
	}
      else
	{
	  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, caar(sc->code), sc->value));
	  last_slot = let_slots(sc->curlet);
	  let_counter = sc->capture_let_counter;
	}
      sc->code = cdr(sc->code);
      if (is_pair(sc->code))
	{
	  const s7_pointer val = cdar(sc->code);
	  if (has_fx(val))
	    sc->value = fx_call(sc, val);
	  else
	    {
	      push_stack_direct(sc, OP_LET_STAR1);
	      sc->code = car(val);
	      return(true);
	    }}
      else break;
    }
  sc->code = sc->args; /* original sc->code set in push_stack above */
  if (is_symbol(car(sc->code)))
    {
      const s7_pointer name = car(sc->code), body = cddr(sc->code), args = cadr(sc->code);
      /* now we need to declare the new function (in the outer let) -- must delay this because init might reference same-name outer func */
      /*   but the let name might be shadowed by a variable: (let* x ((x 1))...) so the name's symbol_id can be incorrect */
      begin_temp(sc->x, make_closure_unchecked(sc, args, body, T_CLOSURE_STAR, (is_null(args)) ? 0 : CLOSURE_ARITY_NOT_SET));
      if (symbol_id(name) > let_id(let_outlet(sc->curlet)))
	{
	  const s7_int cur_id = symbol_id(name);
	  const s7_pointer cur_slot = local_slot(name);
	  symbol_set_id_unchecked(name, let_id(let_outlet(sc->curlet)));
	  add_slot_checked(sc, let_outlet(sc->curlet), name, sc->x);
	  symbol_set_id_unchecked(name, cur_id);
	  set_local_slot(name, cur_slot);
	}
      else add_slot_checked(sc, let_outlet(sc->curlet), name, sc->x);
      end_temp(sc->x);
      sc->code = body;
    }
  else sc->code = T_Pair(cdr(sc->code));
  return(false);
}

void letrec_setup_closures(s7_scheme *sc)
{
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (is_closure(slot_value(slot)))
      {
	const s7_pointer func = slot_value(slot);
	if ((!is_safe_closure(func)) ||
	    (!is_optimized(car(closure_body(func)))))
	  optimize_lambda(sc, true, slot_symbol(slot), closure_pars(func), closure_body(func));
	if (is_safe_closure_body(closure_body(func)))
	  {
	    set_safe_closure(func);
	    if (is_very_safe_closure_body(closure_body(func)))
	      set_very_safe_closure(func);
	  }
	make_funclet(sc, func, slot_symbol(slot), closure_let(func));
      }
}

void op_letrec2(s7_scheme *sc)
{
  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
    if (is_checked_slot(slot))
      slot_set_value(slot, slot_pending_value(slot));
  letrec_setup_closures(sc);
}

bool op_letrec_unchecked(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /*   get all local vars and set to #<undefined>
   *   get parallel list of values
   *   eval each member of values list with let still full of #<undefined>'s
   *   assign each value to its variable
   *   eval body
   * which means that (letrec ((x x)) x) is not an error -- it is #<undefined>.
   * but this assumes the environment is not changed by evaluating the exprs?
   * (letrec ((a (define b 1))) b) -- if let, the define takes place in the calling let, not the current let
   * (letrec ((f1 (lambda (x) (f2 (* 2 x))))) (define (f2 y) (- y 1)) (f1 3)) -> 5 (Guile says unbound f2)
   * I think I need to check here that slot_pending_value is set (using the is_checked bit below):
   *   (letrec ((i (begin (define xyz 37) 0))) (curlet)): (inlet 'i 0 'xyz 37)
   */
  set_curlet(sc, make_let(sc, sc->curlet));
  if (is_pair(car(code)))
    {
      s7_pointer slot;
      for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
	{
	  slot = add_slot_checked(sc, sc->curlet, caar(vars), sc->undefined);
	  slot_set_pending_value(slot, sc->undefined);
	  slot_set_expression(slot, cdar(vars));
	  set_checked_slot(slot);
	}
      for (slot = let_slots(sc->curlet); is_not_slot_end(slot) && (has_fx(slot_expression(slot))); slot = next_slot(slot))
	slot_set_pending_value(slot, fx_call(sc, slot_expression(slot)));
      if (is_not_slot_end(slot))
	{
	  push_stack(sc, OP_LETREC1, slot, code);
	  sc->code = car(slot_expression(slot));
	  return(true);
	}
      op_letrec2(sc);
    }
  sc->code = T_Pair(cdr(code));
  return(false);
}

goto_t op_let_temp_init2(s7_scheme *sc)
{
  /* now eval set car new-val, cadr=settees, cadddr=new_values */
  while (is_pair(car(sc->args)))
    {
      const s7_pointer settee = caar(sc->args), p = cdddr(sc->args);
      s7_pointer slot, new_value = caar(p);
      set_car(p, cdar(p));
      set_car(sc->args, cdar(sc->args));
      if ((!is_symbol(settee)) || (is_pair(new_value)))
	{
	  if (is_symbol(settee))
	    {
	      push_stack_direct(sc, OP_LET_TEMP_INIT2);          /* (let-temporarily (((*s7* 'print-length) 32)) ...) */
	      push_stack_no_args(sc, OP_SET_FROM_LET_TEMP, settee);
	      sc->code = new_value;
	      return(goto_eval);
	    }
	  sc->code = set_plist_3(sc, sc->set_symbol, settee, new_value);
	  push_stack_direct(sc, OP_LET_TEMP_INIT2);
	  return(goto_set_unchecked);
	}
      slot = s7_t_slot(sc, settee);
      if (!is_slot(slot))
	unbound_variable_error_nr(sc, settee);
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
      if (is_symbol(new_value))
	new_value = lookup_checked(sc, new_value);
      slot_set_value(slot, (slot_has_setter(slot)) ? call_setter(sc, slot, new_value) : new_value);
    }
  set_car(sc->args, cadr(sc->args));
  /* pop_stack(sc); */ /* this clobbers sc->args! 7-May-22 */
  unstack_gc_protect(sc);         /* pop_stack_no_args(sc) in effect */
  sc->code = cdr(stack_end_code(sc));
  if (is_pair(sc->code))
    {
      push_stack_direct(sc, OP_LET_TEMP_DONE);
      return(goto_begin);
    }
  sc->value = sc->nil; /* so (let-temporarily (<vars)) -> () like begin I guess */
  return(fall_through);
}

bool op_let_temp_done1(s7_scheme *sc)
{
  while (is_pair(car(sc->args)))
    {
      const s7_pointer settee = caar(sc->args), p = cddr(sc->args);
      /* fprintf(stderr, "args: %s\n", display(sc->args)); */
      sc->value = caar(p);
      set_car(p, cdar(p));
      set_car(sc->args, cdar(sc->args));
      /* fprintf(stderr, "  args: %s\n", display(sc->args)); */

      if ((is_pair(settee)) && (car(settee) == sc->starlet_symbol) &&  /* (let-temporarily (((*s7* (symbol "print-length")) 43))...) */
	  ((is_symbol_and_keyword(cadr(settee))) ||
	   (is_quoted_symbol(sc, cadr(settee)))))
	{
	  s7_pointer sym = cadr(settee);
	  if (is_pair(sym)) sym = cadr(sym); else sym = keyword_symbol(sym);
	  starlet_set_1(sc, T_Sym(sym), sc->value);
	  /* fprintf(stderr, "sym: %s, val: %s, args: %s\n", display(sym), display(sc->value), display(sc->args)); */
	}
      else
	{
	  s7_pointer slot;
	  if (!is_symbol(settee))
	    {
	      push_stack_direct(sc, OP_LET_TEMP_DONE1); /* save args and (pending) body value==sc->code */
	      if ((is_pair(sc->value)) || (is_symbol(sc->value)))
		sc->code = set_plist_3(sc, sc->set_symbol, settee, set_plist_2(sc, sc->quote_function, sc->value));
	      else sc->code = set_plist_3(sc, sc->set_symbol, settee, sc->value);
	      return(false); /* goto set_unchecked */
	    }
	  slot = s7_t_slot(sc, settee);
	  if (is_immutable_slot(slot))
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, settee));
	  if (slot_has_setter(slot))             /* maybe setter changed in let-temp body? else setter has already checked the init value */
	    slot_set_value(slot, call_setter(sc, slot, sc->value));
	  else slot_set_value(slot, sc->value);
	}}
  pop_stack(sc); /* not unstack */
  sc->value = sc->code;
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(true);          /* goto start */
}

s7_pointer make_funclet(s7_scheme *sc, s7_pointer new_func, s7_pointer func_name, s7_pointer outer_let)
{
  s7_pointer new_let, pars;
  new_cell_unchecked(sc, new_let, T_LET | T_FUNCLET);
  let_set_id(new_let, ++sc->let_number);
  let_set_outlet(new_let, outer_let);
  closure_set_let(new_func, new_let);
  funclet_set_function(new_let, func_name); /* *function* returns at least funclet_function */
  let_set_slots(new_let, slot_end);

  pars = closure_pars(new_func);
  if (is_null(pars))
    {
      let_set_slots(new_let, slot_end);
      return(new_let);
    }
  if (is_safe_closure(new_func))
    {
      s7_pointer last_slot = NULL;
      if (is_closure(new_func))
	{
	  if (is_pair(pars))
	    {
	      last_slot = make_slot(sc, car(pars), sc->nil);
	      slot_set_next(last_slot, slot_end);
	      let_set_slots(new_let, last_slot);
	      symbol_set_local_slot(car(pars), let_id(new_let), last_slot);
	      for (pars = cdr(pars); is_pair(pars); pars = cdr(pars))
		last_slot = add_slot_at_end(sc, let_id(new_let), last_slot, car(pars), sc->nil);
	    }
	  if (is_symbol(pars))
	    {
	      if (last_slot)
		last_slot = add_slot_checked_at_end(sc, let_id(new_let), last_slot, pars, sc->nil);
	      else
		{
		  last_slot = make_slot(sc, pars, sc->nil);
		  slot_set_next(last_slot, slot_end);
		  let_set_slots(new_let, last_slot);
		  symbol_set_local_slot(pars, let_id(new_let), last_slot);
		}
	      set_is_rest_slot(last_slot);
	    }}
      else /* closure_star */
	{
	  s7_pointer slot, first_default = sc->nil;
	  let_set_slots(new_let, slot_end);
	  for (; is_pair(pars); pars = cdr(pars))
	    {
	      s7_pointer par = car(pars);
	      if (is_pair(par))
		{
		  const s7_pointer val = cadr(par);
		  slot = add_slot_checked(sc, new_let, car(par), sc->nil);
		  slot_set_expression(slot, val);
		  if ((is_symbol(val)) || (is_pair(val)))
		    {
		      if (is_null(first_default))
			first_default = slot;
		      set_slot_defaults(slot);
		    }}
	      else
		if (is_keyword(par))
		  {
		    if (par == sc->rest_keyword)
		      {
			pars = cdr(pars);
			slot = add_slot_checked(sc, new_let, car(pars), sc->nil);
			slot_set_expression(slot, sc->nil);
		      }}
		else
		  {
		    slot = add_slot_checked(sc, new_let, par, sc->nil);
		    slot_set_expression(slot, sc->F);
		  }}
	  if (is_symbol(pars))
	    {
	      slot = add_slot_checked(sc, new_let, pars, sc->nil);     /* set up rest pars */
	      set_is_rest_slot(slot);
	      slot_set_expression(slot, sc->nil);
	    }
	  if (is_not_slot_end(let_slots(new_let)))
	    {
	      let_set_slots(new_let, reverse_slots(let_slots(new_let)));
	      slot_set_pending_value(let_slots(new_let), first_default);
	    }}
      set_immutable_let(new_let);
    }
  else let_set_slots(new_let, slot_end); /* if unsafe closure, parameter-holding-let will be created on each call */
  return(new_let);
}
