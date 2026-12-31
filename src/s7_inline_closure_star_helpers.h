/* Inline translation-unit fragment: s7_inline_closure_star_helpers.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 7756
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  make_let_with_three_slots(sc, func, fx_call(sc, args), lookup(sc, cadr(args)), lookup(sc, caddr(args)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_aas(s7_scheme *sc) /* possibly inline b, sc->code: (recur-cond-a-a-a-a-opl3a-l3aq-23 (- x 1) (+ y 1) z) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, args);
  make_let_with_three_slots(sc, func, sc->z, fx_call(sc, cdr(args)), lookup(sc, caddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_saa(s7_scheme *sc)              /* sc->code: (f h1 b1 :a) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, cdr(args));
  make_let_with_three_slots(sc, func, lookup(sc, car(args)), sc->z, fx_call(sc, cddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_asa(s7_scheme *sc)              /* sc->code: (recompose 12 char-downcase #\A) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->z = fx_call(sc, args);
  make_let_with_three_slots(sc, func, sc->z, lookup(sc, cadr(args)), fx_call(sc, cddr(args)));
  sc->z = sc->unused;
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_sas(s7_scheme *sc)               /* sc->code: (parse-clauses forms () ops) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  make_let_with_three_slots(sc, func, lookup(sc, car(args)), fx_call(sc, cdr(args)), lookup(sc, caddr(args)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_3a(s7_scheme *sc) /* if inlined, tlist -60, sc->code: (func (- a 1) (- b 1) (- c 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  gc_protect_2_via_stack(sc, fx_call(sc, args), fx_call(sc, cdr(args)));
  make_let_with_three_slots(sc, func, gc_protected1(sc), gc_protected2(sc), fx_call(sc, cddr(args)));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_4a(s7_scheme *sc)               /* sass, sc->code: (reinvert 12 vector->list... */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  gc_protect_2_via_stack(sc, fx_call(sc, args), fx_call(sc, cddr(args)));
  args = cdr(args);
  set_gc_protected3(sc, fx_call(sc, args));
  make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected3(sc), gc_protected2(sc), fx_call(sc, cddr(args)));
  unstack_gc_protect(sc);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_na(s7_scheme *sc)             /* sc->code: (f1 0 "a" L1 V1 S1 H1 E1) */
{
  const s7_pointer exprs = cdr(sc->code);         /* "n" = opt3_arglen(exprs), mostly 5 in lt, 6 in tlet */
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer pars = closure_pars(func);
  const s7_pointer let = inline_make_let(sc, closure_let(func));
  s7_pointer slot, last_slot;
  sc->z = let;
  sc->value = fx_call(sc, exprs);
  new_cell_unchecked(sc, last_slot, T_SLOT);
  slot_set_symbol_and_value(last_slot, car(pars), sc->value);
  slot_set_next(last_slot, let_slots(let));   /* i.e. slot_end */
  let_set_slots(let, last_slot);
  for (s7_pointer par = cdr(pars), expr = cdr(exprs); is_pair(par); par = cdr(par), expr = cdr(expr))
    {
      sc->value = fx_call(sc, expr);        /* before new_cell since it might call the GC */
      new_cell(sc, slot, T_SLOT);           /* args < GC_TRIGGER checked in optimizer, but we're calling fx_call? */
      slot_set_symbol_and_value(slot, car(par), sc->value);
      /* setting up the let might use unrelated-but-same-name symbols, so wait to set the symbol ids */
      slot_set_next(slot, slot_end);
      slot_set_next(last_slot, slot);
      last_slot = slot;
    }
  set_curlet(sc, let);
  sc->z = sc->unused;
  let_set_id(let, ++sc->let_number);
  for (s7_pointer slot1 = let_slots(let); is_not_slot_end(slot1); slot1 = next_slot(slot1))
    {
      symbol_set_local_slot(slot_symbol(slot1), let_id(let), slot1);
      set_local(slot_symbol(slot1));
    }
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static bool check_closure_sym(s7_scheme *sc, int32_t args)
{
  /* can't use closure_is_fine -- (lambda args 1) and (lambda (name . args) 1) are both arity -1 for the internal arity checkers! */
  if ((symbol_ctr(car(sc->code)) != 1) ||
      (local_value_unchecked(car(sc->code)) != opt1_lambda_unchecked(sc->code)))
    {
      const s7_pointer func = lookup_unexamined(sc, car(sc->code));
      if ((func != opt1_lambda_unchecked(sc->code)) &&
	  ((!func) ||
	   ((low_type_bits(func) & (TYPE_MASK | T_SAFE_CLOSURE)) != T_CLOSURE) ||
	   (((args == 1) && (!is_symbol(closure_pars(func)))) ||
	    ((args == 2) && ((!is_pair(closure_pars(func))) || (!is_symbol(cdr(closure_pars(func)))))))))
	{
	  sc->last_function = func;
	  return(false);
	}
      set_opt1_lambda(sc->code, func);
    }
  return(true);
}

static void op_any_closure_sym(s7_scheme *sc) /* for (lambda a ...) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  s7_pointer old_args = cdr(sc->code); /* args aren't evaluated yet */
  const s7_int num_args = opt3_arglen(old_args);

  if (num_args == 1)
    set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func),
					     ((is_safe_closure(func)) && (!sc->debug_or_profile)) ?
					     set_plist_1(sc, fx_call(sc, old_args)) : list_1(sc, sc->value = fx_call(sc, old_args))));
  else
    if (num_args == 2)
      {
	gc_protect_via_stack(sc, fx_call(sc, old_args)); /* not sc->value as GC protection! -- fx_call below can clobber it */
	sc->args = fx_call(sc, cdr(old_args));
	set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func),
					         ((is_safe_closure(func)) && (!sc->debug_or_profile)) ?
					         set_plist_2(sc, gc_protected1(sc), sc->args) : list_2(sc, gc_protected1(sc), sc->args)));
	unstack_gc_protect(sc);
      }
    else
      if (num_args == 0)
	set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->nil));
      else
	{
	  sc->args = make_list(sc, num_args, sc->unused);
	  for (s7_pointer p = sc->args; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	    set_car(p, fx_call(sc, old_args));
	  set_curlet(sc, make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->args));
	}
  sc->code = T_Pair(closure_body(func));
}

static void op_any_closure_a_sym(s7_scheme *sc) /* for (lambda (a . b) ...) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  s7_pointer old_args = cdr(sc->code);
  const s7_int num_args = opt3_arglen(old_args);
  const s7_pointer func_pars = closure_pars(func);

  if (num_args == 1)
    set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(func_pars), sc->value = fx_call(sc, old_args), cdr(func_pars), sc->nil));
  else
    {
      gc_protect_via_stack(sc, fx_call(sc, old_args)); /* not sc->value as GC protection! -- fx_call below can clobber it */
      if (num_args == 2)
	{
	  sc->args = fx_call(sc, cdr(old_args));
	  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(func_pars), gc_protected1(sc), cdr(func_pars), list_1(sc, sc->args)));
	}
      else
	{
	  sc->args = make_list(sc, num_args - 1, sc->unused);
	  old_args = cdr(old_args);
	  for (s7_pointer p = sc->args; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	    set_car(p, fx_call(sc, old_args));
	  set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(func_pars), gc_protected1(sc), cdr(func_pars), sc->args));
	}
      unstack_gc_protect(sc);
    }
  sc->code = T_Pair(closure_body(func));
}


/* ---------------- tc/rec ---------------- */

#if S7_DEBUGGING
#define TC_REC_SIZE NUM_OPS
#define TC_REC_LOW_OP OP_TC_AND_A_OR_A_LA

static void init_tc_rec(s7_scheme *sc)
{
  sc->tc_rec_calls = (int *)Calloc(TC_REC_SIZE, sizeof(int));
  add_saved_pointer(sc, sc->tc_rec_calls);
}

static s7_pointer g_report_missed_calls(s7_scheme *sc, s7_pointer args)
{
  for (int32_t i = TC_REC_LOW_OP; i < NUM_OPS; i++)
    if (sc->tc_rec_calls[i] == 0)
      fprintf(stderr, "%s missed\n", op_names[i]);
  return(sc->F);
}


#else
#define tick_tc(Sc, Op)
#endif
#include "s7_macro_part2_25.h"
#line 8083 "s7.c"
#ifndef INITIAL_RECUR_STACK_SIZE
  #define INITIAL_RECUR_STACK_SIZE 1024  /* stack max size 39 in s7test.scm, 1001 trec, 513 c, 100 b */
#endif







 /* macro is not faster */






void initialize_recur_stack(s7_scheme *sc)
