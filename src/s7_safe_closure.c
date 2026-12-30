#include "s7_internal.h"
#include "s7_safe_closure.h"
#include "s7_lambda_star.h"
#include "s7_list_core.h"
#define stack_top_code(Sc) (Sc->stack_end[-4])
#undef set_stack_protected2
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = Val

s7_pointer update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val);
s7_pointer update_let_with_two_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2);
#define set_gc_protected2(Sc, Val) set_stack_protected2(Sc, Val, OP_GC_PROTECT)
s7_pointer update_let_with_three_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3);
#define if_pair_set_up_begin_unchecked(Sc) if (is_pair(cdr(Sc->code))) push_stack_no_args(Sc, Sc->begin_op, cdr(Sc->code)); Sc->code = car(Sc->code);
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)
#define push_stack_no_args_direct(Sc, Op)       push_stack(Sc, Op, Sc->unused, Sc->code)



/* Functions migrated from src/s7.c */
s7_pointer op_safe_closure_star_a1(s7_scheme *sc, s7_pointer code) /* called in eval and below, tlamb */
{
  const s7_pointer func = opt1_lambda(code);
  const s7_pointer val = fx_call(sc, cdr(code));
  if ((is_symbol_and_keyword(val)) &&
      (!sc->accept_all_keyword_arguments))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, keyword_value_missing_string, closure_name(sc, func), val, sc->args));
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), val));
  sc->code = T_Pair(closure_body(func));
  return(func);
}

void op_safe_closure_star_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = op_safe_closure_star_a1(sc, code);
  s7_pointer p = cdr(closure_pars(func));
  if (is_pair(p))
    for (s7_pointer slot = next_slot(let_slots(closure_let(func))); is_pair(p); p = cdr(p), slot = next_slot(slot))
      {
	if (is_pair(car(p)))
	  {
	    s7_pointer defval = cadar(p);
	    slot_set_value(slot, (is_pair(defval)) ? cadr(defval) : defval);
	  }
	else slot_set_value(slot, sc->F);
	symbol_set_local_slot(slot_symbol(slot), let_id(sc->curlet), slot);
      }
}

void op_safe_closure_star_ka(s7_scheme *sc, s7_pointer code) /* two args, but k=arg key, key has been checked. no trailing pars */
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cddr(code))));
  sc->code = T_Pair(closure_body(func));
}

void op_safe_closure_star_aa(s7_scheme *sc, s7_pointer code)
{
  /* here closure_arity == 2 and we have 2 args and those args' defaults are simple (no eval or lookup needed) */
  const s7_pointer func = opt1_lambda(code);
  s7_pointer arg2, arg1 = fx_call(sc, cdr(code));
  sc->w = arg1; /* weak GC protection */
  arg2 = fx_call(sc, cddr(code));

  if (is_symbol_and_keyword(arg1))
    {
      if (keyword_symbol(arg1) == slot_symbol(let_slots(closure_let(func))))
	{
	  arg1 = arg2;
	  arg2 = cadr(closure_pars(func));
	  if (is_pair(arg2)) arg2 = (is_pair(cadr(arg2))) ? cadadr(arg2) : cadr(arg2); else arg2 = sc->F;
	}
      else
	if (keyword_symbol(arg1) == slot_symbol(next_slot(let_slots(closure_let(func)))))
	  {
	    arg1 = car(closure_pars(func));
	    if (is_pair(arg1)) arg1 = (is_pair(cadr(arg1))) ? cadadr(arg1) : cadr(arg1); else arg1 = sc->F;
	  }
	else
	  if (!sc->accept_all_keyword_arguments)
	    error_nr(sc, sc->wrong_type_arg_symbol,
		     set_elist_4(sc, wrap_string(sc, "~A: unknown keyword argument: ~S in ~S", 38),
				 closure_name(sc, func), arg1, code));  /* arg1 is already the value */
    }
  else
    if ((is_symbol_and_keyword(arg2)) &&
	(!sc->accept_all_keyword_arguments))
      error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, keyword_value_missing_string, closure_name(sc, func), arg2, code));
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), arg1, arg2));
  sc->code = T_Pair(closure_body(func));
}

bool call_lambda_star(s7_scheme *sc, s7_pointer code, s7_pointer arglist)
{
  bool target;
  sc->code = opt1_lambda(code);
  target = apply_safe_closure_star_1(sc);
  if (!in_heap(arglist)) clear_safe_list_in_use(sc, arglist);
  return(target);
}

bool op_safe_closure_star_3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code), arg1 = fx_call(sc, cdr(code));
  s7_pointer arg2, arg3;
  gc_protect_via_stack(sc, arg1);
  arg2 = fx_call(sc, cddr(code));
  set_gc_protected2(sc, arg2);
  arg3 = fx_call(sc, cdddr(code));
  if ((is_symbol_and_keyword(arg1)) || (is_symbol_and_keyword(arg2)) || (is_symbol_and_keyword(arg3)))
    {
      s7_pointer arglist = make_safe_list(sc, 3);
      sc->args = arglist;
      set_car(arglist, arg1);
      set_cadr(arglist, arg2);
      set_caddr(arglist, arg3);
      unstack_gc_protect(sc);
      return(call_lambda_star(sc, code, arglist));       /* this clears safe_list_in_use */
    }
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), arg1, arg2, arg3));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
  return(true);
}

bool op_safe_closure_star_na_0(s7_scheme *sc, s7_pointer code)
{
  sc->args = sc->nil;
  sc->code = opt1_lambda(code);
  return(apply_safe_closure_star_1(sc));
}

bool op_safe_closure_star_na_1(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arglist = safe_list_1(sc);
  sc->args = arglist;
  set_car(arglist, fx_call(sc, cdr(code)));
  return(call_lambda_star(sc, code, arglist));  /* clears safe_list_in_use */
}

bool op_safe_closure_star_na_2(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arglist = safe_list_2(sc);
  sc->args = arglist;
  set_car(arglist, fx_call(sc, cdr(code)));
  set_cadr(arglist, fx_call(sc, cddr(code)));
  return(call_lambda_star(sc, code, arglist));  /* clears safe_list_in_use */
}

bool op_safe_closure_star_na(s7_scheme *sc, s7_pointer code) /* called once in eval, clo */
{
  s7_pointer arglist = safe_list_if_possible(sc, opt3_arglen(cdr(code)));
  sc->args = arglist;
  for (s7_pointer p = arglist, old_args = cdr(code); is_pair(p); p = cdr(p), old_args = cdr(old_args))
    set_car(p, fx_call(sc, old_args));
  return(call_lambda_star(sc, code, arglist));   /* clears safe_list_in_use */
}

void op_safe_closure_s(s7_scheme *sc)          /* sc->code: (close1 x) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_s_o(s7_scheme *sc)        /* sc->code: (op2 lst) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

void op_safe_closure_p(s7_scheme *sc)          /* sc->code: (close1 ((lambda () (cs11 x)))) */
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_SAFE_CLOSURE_P_1, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

void op_safe_closure_p_1(s7_scheme *sc)        /* sc->code: close1 */
{
  set_curlet(sc, update_let_with_slot(sc, closure_let(sc->code), sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}

void op_safe_closure_p_a(s7_scheme *sc)        /* sc->code: (char->digit (str j)) */
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_CLOSURE_P_A_1);
  sc->code = cadr(sc->code);
}

void op_safe_closure_p_a_1(s7_scheme *sc)      /* sc->code: (identity (if (= state 0) (call/cc... */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), sc->value));
  sc->value = fx_call(sc, closure_body(func));
}

void op_safe_closure_3s(s7_scheme *sc)         /* sc->code: (number-ok? otst result oexp) */
{
  const s7_pointer args = cddr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, car(args)), lookup(sc, cadr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_ssa(s7_scheme *sc)        /* possibly b, sc->code: (transparent-memq sym var (outlet e)) */
{ /* ssa_a is hit once, but is only about 3/4% faster -- there's the fx overhead, etc */
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), lookup(sc, car(args)), lookup(sc, cadr(args)), fx_call(sc, cddr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_saa(s7_scheme *sc)        /* (not called in s7test) cb.scm: sc->code: (loop a (+ b 1) parts) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer args = cddr(sc->code);
  const s7_pointer arg2 = lookup(sc, cadr(sc->code)); /* I don't see fx_t|u here? */
  sc->code = fx_call(sc, args);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), arg2, sc->code, fx_call(sc, cdr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_agg(s7_scheme *sc)       /* possibly tleft, sc->code: (fx2 3 #t #t) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), fx_call(sc, args), fx_call(sc, cdr(args)), fx_call(sc, cddr(args))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_a(s7_scheme *sc)        /* sc->code: (loop (+ index 1)) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

void op_safe_closure_a_o(s7_scheme *sc)      /* sc->code: (butlast (cdr (car (cdr (cdr old))))) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(sc->code))));
  sc->code = car(closure_body(func));
}

void op_safe_closure_ap(s7_scheme *sc)     /* sc->code: (somefunc (call/cc (lambda (c1)... */
{
  check_stack_size(sc);
  sc->args = fx_call(sc, cdr(sc->code));
  push_stack(sc, OP_SAFE_CLOSURE_AP_1, sc->args, opt1_lambda(sc->code));
  sc->code = caddr(sc->code);
}

void op_safe_closure_ap_1(s7_scheme *sc)   /* sc->code: somefunc */
{
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(sc->code), sc->args, sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}

void op_safe_closure_pa(s7_scheme *sc)    /* sc->code: (string-wi=? (object->string (append...) :readable)) */
{
  check_stack_size(sc);
  sc->args = fx_call(sc, cddr(sc->code));
  push_stack(sc, OP_SAFE_CLOSURE_PA_1, sc->args, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

void op_safe_closure_pa_1(s7_scheme *sc)  /* sc->code: string-wi=? */
{
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(sc->code), sc->value, sc->args));
  sc->code = T_Pair(closure_body(sc->code));
}

void op_safe_closure_pp(s7_scheme *sc)    /* sc->code: (somefunc (call/cc (lambda (c1)... */
{
  check_stack_size(sc);
  push_stack(sc, OP_SAFE_CLOSURE_PP_1, opt1_lambda(sc->code), sc->code);
  sc->code = cadr(sc->code);
}

void op_safe_closure_pp_1(s7_scheme *sc)  /* sc->code as above */
{
  push_stack(sc, OP_SAFE_CLOSURE_AP_1, sc->value, sc->args);
  sc->code = caddr(sc->code);
}

void op_safe_closure_ss(s7_scheme *sc)        /* sc->code: (g x y) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

void op_safe_closure_ss_o(s7_scheme *sc)      /* sc->code: (_f_aq p e) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}

void op_safe_closure_sc(s7_scheme *sc)           /* sc->code: (close3 x 2) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), opt2_con(sc->code)));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

void op_safe_closure_sc_o(s7_scheme *sc)         /* sc->code: (tree-member? c d) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(sc->code)), opt2_con(sc->code)));
  sc->code = car(closure_body(func));
}

void op_safe_closure_aa(s7_scheme *sc)             /* sc->code: (close3 1 2) */
{
  s7_pointer args = cdr(sc->code), body;
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args)); /* fx_call can affect sc->value, but not sc->code, I think */
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), fx_call(sc, args), sc->code));
  body = T_Pair(closure_body(func));
  /* check_stack_size(sc); */ /* pretty-print if cycles=#f? */
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(body)));
  sc->code = car(body);
}

void op_safe_closure_aa_o(s7_scheme *sc)    /* sc->code: (tree-member? 1 '(2 3 (4 1) 5)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), fx_call(sc, args), sc->code));
  sc->code = car(closure_body(func));
  /* (let values ((x 1) (y 2)) (values 1 2)): sc->code incoming is 0x7fffbf681c98 (values 1 2), car(closure_body) out is the same -> infinite loop! */
}

void op_safe_closure_ns(s7_scheme *sc)          /* sc->code: (slot var expr env expr-env) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer let = closure_let(func);
  const s7_int id = ++sc->let_number;
  let_set_id(let, id);
  for (s7_pointer args = cdr(sc->code), slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot), args = cdr(args))
    {
      slot_set_value(slot, lookup(sc, car(args)));
      symbol_set_local_slot(slot_symbol(slot), id, slot);
    }
  set_curlet(sc, let);
  sc->code = closure_body(func);
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_3a(s7_scheme *sc)   /* sc->code: (f8 0 0 (list 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));   /* fx_call can affect sc->value, but not sc->code, I think */
  sc->args = fx_call(sc, cddr(args));  /* is sc->args safe here? */
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), fx_call(sc, args), sc->code, sc->args));
  sc->code = closure_body(func);
  if_pair_set_up_begin_unchecked(sc);
}

void op_safe_closure_na(s7_scheme *sc)          /* sc->code: (hi 1 2 3 4) */
{
  s7_pointer let;
  s7_int id;
  sc->args = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  for (s7_pointer args = cdr(sc->code), p = sc->args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->code = opt1_lambda(sc->code);
  id = ++sc->let_number;
  let = closure_let(sc->code);
  let_set_id(let, id);
  for (s7_pointer slot = let_slots(let), vals = sc->args; is_not_slot_end(slot); slot = next_slot(slot), vals = cdr(vals))
    {
      slot_set_value(slot, car(vals));
      symbol_set_local_slot(slot_symbol(slot), id, slot);
    }
  if (!in_heap(sc->args)) clear_safe_list_in_use(sc, sc->args);
  set_curlet(sc, let);
  sc->code = closure_body(sc->code);
  if_pair_set_up_begin_unchecked(sc);
}
