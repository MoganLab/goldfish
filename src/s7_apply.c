/* s7_apply.c - quasiquote support (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_list_core.h"
s7_int proper_list_length(s7_pointer a);
s7_pointer safe_list_if_possible(s7_scheme *sc, s7_int num_args);
#include "s7_continuation.h"
#include "s7_internal_helpers.h"
#include "s7_number.h"
#include "s7_debug.h"
#define pop_op_stack(Sc)      (*(--(Sc->op_stack_now)))
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define stack_top_op_unchecked(Sc)   ((opcode_t)(Sc->stack_end[-1]))
#define set_stack_top_args(Sc, Args) Sc->stack_end[-2] = Args
#define stack_top_args(Sc)           (Sc->stack_end[-2])
#define stack_top_code(Sc)           (Sc->stack_end[-4])
#define set_stack_top_code(Sc, Code) Sc->stack_end[-4] = Code
#define set_stack_top_op(Sc, Op)     Sc->stack_end[-1] = (s7_pointer)(opcode_t)(Op)
#define stack_top4_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-5]))
#define stack_top4_args(Sc)           (Sc->stack_end[-6])
#define pop_stack_no_op(Sc) do {Sc->stack_end -= 4; memcpy((void *)Sc, (void *)(Sc->stack_end), 3 * sizeof(s7_pointer));} while (0)
#define push_stack(Sc, Op, Args, Code) do { stack_end_code(Sc) = Code; stack_end_let(Sc) = Sc->curlet; stack_end_args(Sc) = Args; stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); Sc->stack_end += 4; } while (0)
#define push_stack_op(Sc, Op) push_stack(Sc, Op, Sc->unused, Sc->unused)
#define push_stack_no_args_direct(Sc, Op) push_stack(Sc, Op, Sc->unused, Sc->code)
#define safe_print(Code) do { Code; } while (0)
#define display_truncated(Obj) "..."
s7_pointer apply_c_function_unopt(s7_scheme *sc, s7_pointer func, s7_pointer args) /* an experiment -- callgrind says this saves time */;
void apply_c_rst_no_req_function(s7_scheme *sc) /* -------- C-based function that can take any number of arguments -------- */;
s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
no_return void syntax_error_with_caller_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer obj);
no_return void syntax_error_with_caller2_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer name, s7_pointer obj);
no_return void apply_list_error_nr(s7_scheme *sc, s7_pointer lst);
s7_pointer copy_tree_with_type(s7_scheme *sc, s7_pointer tree);
s7_pointer copy_tree(s7_scheme *sc, s7_pointer tree);

#include "s7_apply.h"
s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
s7_pointer apply_method_closure(s7_scheme *sc, s7_pointer func, s7_pointer args);
no_return void missing_method_error_nr(s7_scheme *sc, s7_pointer method, s7_pointer obj);
void s7i_check_free_heap_size(s7_scheme *sc, s7_int size);
#define check_free_heap_size(Sc, Size) s7i_check_free_heap_size((Sc), (Size))

bool vector_is_simple_code(s7_scheme *sc, s7_pointer vec)
{
  s7_int len = vector_length(vec);
  for (s7_int i = 0; i < len; i++)
    {
      s7_pointer elt = vector_element(vec, i);
      if (is_pair(elt))
	{
	  if (!is_simple_code(sc, elt))
	    return(false);
	}
      else if (is_t_vector(elt))
	{
	  if (!vector_is_simple_code(sc, elt))
	    return(false);
	}
      else if (elt == sc->unquote_symbol)
	return(false);
    }
  return(true);
}

bool is_simple_code(s7_scheme *sc, s7_pointer form)
{
  /* if nested with quasiquotes say 20 levels, this is really slow, but to tag intermediate results burns up 2 type bits */
  s7_pointer lst, slow;
  for (lst = form, slow = form; is_pair(lst); lst = cdr(lst), slow = cdr(slow))
    {
      if (is_pair(car(lst)))
	{
	  if (!is_simple_code(sc, car(lst)))
	    return(false);
	}
      else if (is_t_vector(car(lst)))
	{
	  if (!vector_is_simple_code(sc, car(lst)))
	    return(false);
	}
      else
	if (car(lst) == sc->unquote_symbol)
	  return(false);
      lst = cdr(lst);
      if (!is_pair(lst))
	{
	  if (is_null(lst)) return(true);
	  if (is_t_vector(lst)) return(vector_is_simple_code(sc, lst));
	  return(false);
	}
      if (lst == slow) return(false);
      if (is_pair(car(lst)))
	{
	  if (!is_simple_code(sc, car(lst)))
	    return(false);
	}
      else if (is_t_vector(car(lst)))
	{
	  if (!vector_is_simple_code(sc, car(lst)))
	    return(false);
	}
      else
	if (car(lst) == sc->unquote_symbol)
	  return(false);
    }
  if (is_null(lst)) return(true);
  if (is_t_vector(lst)) return(vector_is_simple_code(sc, lst));
  return(false);
}

s7_pointer g_quasiquote_1(s7_scheme *sc, s7_pointer form, bool check_cycles)
{
  if ((check_cycles) && (tree_is_cyclic(sc, form)))
    return(list_2(sc, reader_quote_head(sc), form));

  if (is_t_vector(form))
    {
      if (vector_is_simple_code(sc, form))
	return(form);
      {
	s7_pointer lst, qq_lst, result;
	gc_protect_via_stack(sc, form);
	lst = s7_vector_to_list(sc, form);
	gc_protect_via_stack(sc, lst);
	qq_lst = g_quasiquote_1(sc, lst, false);
	gc_protect_via_stack(sc, qq_lst);
	result = list_2(sc, initial_value(sc->list_to_vector_symbol), qq_lst);
	unstack_gc_protect(sc); /* qq_lst */
	unstack_gc_protect(sc); /* lst */
	unstack_gc_protect(sc); /* form */
	return(result);
      }
    }

  if (!is_pair(form))
    {
      if (is_normal_symbol(form))
        return(list_2(sc, reader_quote_head(sc), form));
      /* things that evaluate to themselves don't need to be quoted */
      return(form);
    }
  if (car(form) == sc->unquote_symbol)
    {
      if (!is_pair(cdr(form)))             /* (unquote) or (unquote . 1) */
	{
	  if (is_null(cdr(form)))
	    syntax_error_nr(sc, "unquote: no argument, ~S", 24, form);
	  syntax_error_nr(sc, "unquote: stray dot, ~S", 22, form);
	}
      if (is_not_null(cddr(form)))
	syntax_error_nr(sc, "unquote: too many arguments, ~S", 31, form);
      return(cadr(form));
    }

  /* it's a list, so return the list with each element handled as above.
   *    we try to support dotted lists which makes the code much messier.
   * if no element of the list is a list or unquote, just return the original quoted
   */
  if (is_simple_code(sc, form))
    return(list_2(sc, reader_quote_head(sc), form));

  {
    s7_pointer orig, bq;
    const s7_pointer old_scw = sc->w; /* very often, sc->w is in use here */
    bool dotted = false;
    s7_int len = s7_list_length(sc, form);
    if (len < 0)
      {
	len = -len;
	dotted = true;
      }
    gc_protect_via_stack(sc, sc->w);

    check_free_heap_size(sc, len + 1);
    sc->w = sc->nil; /* temp6? */
    for (s7_int i = 0; i <= len; i++)
      sc->w = cons_unchecked(sc, sc->nil, sc->w);

    set_car(sc->w, initial_value(sc->list_values_symbol));
    if (!dotted)
      {
	s7_int i = 0;
	for (orig = form, bq = cdr(sc->w); i < len; i++, orig = cdr(orig), bq = cdr(bq))
	  if ((is_pair(cdr(orig))) &&             /* this was is_pair(orig) which seems to be always the case */
	      (cadr(orig) == sc->unquote_symbol)) /* `(1 . ,(+ 1 1)) -> '(1 unquote (+ 1 1)) -> '(1 . 2) etc */
	    {
	      if (!is_pair(cddr(orig)))
		{
		  sc->w = old_scw;
		  unstack_gc_protect(sc);
		  syntax_error_nr(sc, "unquote: no argument, ~S", 24, form);
		}
	      set_car(bq, g_quasiquote_1(sc, car(orig), false));
	      set_cdr(bq, sc->nil);
	      sc->w = list_3(sc, initial_value(sc->qq_append_symbol), sc->w, caddr(orig)); /* `(f . ,(string-append "h" "i")) */
	      break;
	    }
	  else set_car(bq, g_quasiquote_1(sc, car(orig), false));
      }
    else /* `(1 2 . 3) */
      {
	s7_int i = 0;
	len--;
	for (orig = form, bq = cdr(sc->w); i < len; i++, orig = cdr(orig), bq = cdr(bq))
	  set_car(bq, g_quasiquote_1(sc, car(orig), false));
	set_car(bq, g_quasiquote_1(sc, car(orig), false));
	sc->w = list_3(sc, initial_value(sc->qq_append_symbol), sc->w, g_quasiquote_1(sc, cdr(orig), false));
	/* quasiquote might quote a symbol in cdr(orig), so it's not completely pointless */
      }
    bq = sc->w;
    sc->w = old_scw;
    unstack_gc_protect(sc);
    return(bq);
  }
}

s7_pointer g_quasiquote(s7_scheme *sc, s7_pointer args) /* this is for explicit quasiquote support, not the backquote stuff in macros */
{
  return(g_quasiquote_1(sc, car(args), true));
}

s7_pointer g_qq_append(s7_scheme *sc, s7_pointer args)
{
  #define H_qq_append "<list*>: CL list* (I think) for quasiquote's internal use"
  #define Q_qq_append s7_make_signature(sc, 3, sc->is_list_symbol, sc->is_list_symbol, sc->T)

  const s7_pointer a = car(args), b = cadr(args);
  s7_pointer p, tp, np;
  if (is_null(a)) return(b);
  if (!is_pair(a)) /* (apply ``(x . 1) '(0 1 2)) so a=1, b=2 */
    wrong_type_error_nr(sc, sc->quasiquote_symbol, 1, a, a_list_string);
  p = cdr(a);
  if (is_null(p)) return(cons(sc, car(a), b));
  tp = list_1(sc, car(a));
  gc_protect_via_stack(sc, tp);
  for (np = tp; is_pair(p); p = cdr(p), np = cdr(np))
    set_cdr(np, list_1(sc, car(p)));
  set_cdr(np, b);
  unstack_gc_protect(sc);
  return(tp);
}

/* Functions migrated from src/s7.c */
static Inline s7_pointer apply_mv(s7_scheme *sc, bool use_safe)
{
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
  if (use_safe) clear_safe_list_in_use(sc, sc->args);
  return(sc->value);
}

static Inline s7_pointer apply_mv_no_safe_list(s7_scheme *sc)
{
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
  return(sc->value);
}

static s7_pointer op_safe_c_p_mv(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p;
  bool use_safe = false;
  sc->value = args;
  pop_stack_no_op(sc);
  p = cddr(sc->value);
  if (is_null(p))
    sc->args = set_plist_2(sc, car(sc->value), cadr(sc->value));
  else
    if (is_null(cdr(p)))
      sc->args = set_plist_3(sc, car(sc->value), cadr(sc->value), car(p));
    else
      {
	s7_pointer lst;
	const s7_int len = proper_list_length(p) + 2;
	sc->args = safe_list_if_possible(sc, len);
	use_safe = (!in_heap(sc->args));
	lst = sc->args;
	for (s7_pointer p1 = sc->value; is_pair(p1); p1 = cdr(p1), lst = cdr(lst)) set_car(lst, car(p1));
      }
  return(apply_mv(sc, use_safe));
}

static s7_pointer op_safe_c_pc_mv(s7_scheme *sc, s7_pointer args)
{
  /* sc->value = mv vals from e.g. safe_c_pc_1 below, fn_proc = splice_in_values via values chooser synonym sc->values_uncopied */
  /* sc->args is the trailing constant arg (the "c" in "pc") */
  s7_pointer p;
  bool use_safe = false;
  sc->value = args;
  pop_stack_no_op(sc);
  p = cddr(sc->value);
  if (is_null(p))
    sc->args = set_plist_3(sc, car(sc->value), cadr(sc->value), sc->args);
  else
    if (is_null(cdr(p)))
      sc->args = set_plist_4(sc, car(sc->value), cadr(sc->value), car(p), sc->args);
    else             /* sc->args = pair_append(sc, sc->value, list_1(sc, sc->args)); */ /* not plist! sc->value is not reusable */
      {
	s7_pointer lst;
	const s7_pointer val = sc->args;
	const s7_int len = proper_list_length(p);
	sc->args = safe_list_if_possible(sc, len + 3);
	use_safe = (!in_heap(sc->args));
	lst = sc->args;
	for (s7_pointer p1 = sc->value; is_pair(p1); p1 = cdr(p1), lst = cdr(lst)) set_car(lst, car(p1));
	set_car(lst, val);
      }
  return(apply_mv(sc, use_safe));
}

static s7_pointer op_safe_c_ps_mv(s7_scheme *sc, s7_pointer args)  /* (define (hi a) (+ (values 1 2) a))  from safe_c_ps_1 */
{
  /* old form: sc->args = pair_append(sc, sc->value, list_1(sc, lookup(sc, caddr(sc->code)))); */ /* don't assume sc->value can be used as sc->args here! */
  s7_pointer p, val;
  bool use_safe = false;
  sc->value = args;
  pop_stack_no_op(sc);
  p = cddr(sc->value);
  val = lookup(sc, caddr(sc->code));
  if (is_null(p))
    sc->args = set_plist_3(sc, car(sc->value), cadr(sc->value), val);
  else
    if (is_null(cdr(p)))
      sc->args = set_plist_4(sc, car(sc->value), cadr(sc->value), car(p), val);
    else                   /* sc->args = pair_append(sc, sc->value, list_1(sc, val)); */
      {
	s7_pointer lst;
	const s7_int len = proper_list_length(p);
	sc->args = safe_list_if_possible(sc, len + 3); /* sc->args is not clobbered by fx_call (below) */
	use_safe = (!in_heap(sc->args));
	lst = sc->args;
	for (s7_pointer p1 = sc->value; is_pair(p1); p1 = cdr(p1), lst = cdr(lst)) set_car(lst, car(p1));
	set_car(lst, val);
      }
  return(apply_mv(sc, use_safe));
}

static s7_pointer op_safe_c_pa_mv(s7_scheme *sc, s7_pointer args)
{ /* (let () (define (func) (do ((x 0.0 (+ x 0.1)) (i 0 (+ i 1))) ((>= x 0.1) (#_with-baffle (inlet (values 1 2) (symbol? x)))))) (func)) */
  s7_pointer p;
  bool use_safe = false;
  sc->value = args;
  pop_stack_no_op(sc);
  p = cddr(sc->value);
  if (is_null(p))
    {
      s7_pointer val1 = car(sc->value), val2 = cadr(sc->value);
      s7_pointer val3 = fx_call(sc, cddr(sc->code)); /* is plist_3 ever clobbered by fx_call? plist_1|2 are set */
      sc->args = set_plist_3(sc, val1, val2, val3);
    }
  else
    if (is_null(cdr(p)))
      {
	s7_pointer val1 = car(sc->value), val2 = cadr(sc->value), val3 = car(p);
	s7_pointer val4 = fx_call(sc, cddr(sc->code));
	sc->args = set_plist_4(sc, val1, val2, val3, val4);
      }
    else
      {
	s7_pointer lst;
	const s7_int len = proper_list_length(p);
	sc->args = safe_list_if_possible(sc, len + 3); /* sc->args is not clobbered by fx_call (below) */
	use_safe = (!in_heap(sc->args));
	lst = sc->args;
	for (s7_pointer p1 = sc->value; is_pair(p1); p1 = cdr(p1), lst = cdr(lst)) set_car(lst, car(p1));
	set_car(lst, fx_call(sc, cddr(sc->code)));
      }
  return(apply_mv(sc, use_safe));
}

static s7_pointer op_safe_c_sp_mv(s7_scheme *sc, s7_pointer args)
{ /* (let () (define (ho a) (+ a 2)) (define (hi) (+ (ho 1) (values 3 4))) (hi)) safe_add_sp_1 */
  s7_pointer p;
  sc->value = args;
  clear_multiple_value(args); /* see op_safe_c_sp_mv in s7test */
  pop_stack_no_op(sc);
  p = cddr(sc->value);
  if (is_null(p))
    sc->args = set_plist_3(sc, sc->args, car(sc->value), cadr(sc->value));
  else
    if (is_null(cdr(p)))
      sc->args = set_plist_4(sc, sc->args, car(sc->value), cadr(sc->value), car(p));
    else sc->args = cons(sc, sc->args, sc->value); /* not ulist */
  return(apply_mv_no_safe_list(sc));
}

static s7_pointer op_safe_c_ssp_mv(s7_scheme *sc, s7_pointer args) /*sc->code: (+ pi pi (values 1 2))  sc->value: '(1 2) */
{
  sc->value = args;
  pop_stack_no_op(sc);
  if (is_null(cddr(sc->value)))
    sc->args = set_plist_4(sc, lookup(sc, cadr(sc->code)), lookup(sc, caddr(sc->code)), car(sc->value), cadr(sc->value));
  else sc->args = cons_unchecked(sc, lookup(sc, cadr(sc->code)), cons(sc, lookup(sc, caddr(sc->code)), sc->value)); /* not ulist here */
  return(apply_mv_no_safe_list(sc));
}

static s7_pointer op_safe_c_3p_mv(s7_scheme *sc, s7_pointer args)
{
  begin_temp(sc->x, copy_proper_list(sc, args));
  sc->x = cons(sc, sc->unused, sc->x);
  return_with_end_temp(sc->x);
}

static s7_pointer op_c_p_mv(s7_scheme *sc, s7_pointer args) /* (values (values 1 2)) or (apply (values + '(2))) */
{
  sc->value = args;
  pop_stack_no_op(sc);
  sc->code = c_function_base(opt1_cfunc(sc->code));
  sc->args = copy_proper_list(sc, sc->value);
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
  return(sc->value);
}

static s7_pointer op_c_ap_mv(s7_scheme *sc, s7_pointer args) /* (values 2 (values 3 4)) or (apply + (values 5 '(1 2))) */
{
  sc->value = args;
  pop_stack_no_op(sc);
  clear_multiple_value(sc->value); /* sc->value not copied? */
  sc->args = cons(sc, sc->args, sc->value);
  return(apply_mv_no_safe_list(sc));
}

static s7_pointer op_safe_c_pp_6_mv(s7_scheme *sc, s7_pointer args) /* both args mv */
{
  s7_pointer p;
  sc->value = args;
  pop_stack_no_op(sc);
  for (p = cdr(sc->args); is_pair(cdr(p)); p = cdr(p)); /* we used to copy here: sc->args = pair_append(sc, sc->args, sc->value); */
  set_cdr(p, sc->value);
  /* fn_proc(sc->code) here is g_add_2, but we have any number of args from a values call
   *   the original (unoptimized) function is c_function_base(opt1_cfunc(sc->code))
   *   (let () (define (hi) (+ (values 1 2) (values 3 4))) (hi)) -> 10
   */
  return(apply_mv_no_safe_list(sc));
}

s7_pointer splice_in_values(s7_scheme *sc, s7_pointer args)
{
  s7_pointer arglist;
  if (SHOW_EVAL_OPS)
    safe_print(fprintf(stderr, "  %s[%d]: splice %s %s\n", __func__, __LINE__,
		       (sc->stack_end > sc->stack_start) ? op_names[stack_top_op(sc)] : "no stack!", display_truncated(args)));
  if ((S7_DEBUGGING) && ((is_null(args)) || (is_null(cdr(args))))) fprintf(stderr, "%s: %s\n", __func__, display(args));

  switch (stack_top_op_unchecked(sc)) /* unchecked for C s7_values call at top-level -- see ffitest.c */
    {
      /* the normal case -- splice values into caller's args */
    case OP_EVAL_ARGS1: case OP_EVAL_ARGS2: case OP_EVAL_ARGS3: case OP_EVAL_ARGS4:
      /* code = args yet to eval in order, args = evalled args reversed.
       * it is not safe to simply reverse args and tack the current stacked args onto its (new) end,
       *   setting stacked args to cdr of reversed-args and returning car because the list (args)
       *   can be some variable's value in a macro expansion via ,@ and reversing it in place
       *   (all this to avoid consing), clobbers the variable's value.
       * (let ((g-1 (lambda (x a b c) (x (+ a 1) (- b 1) (values c 2))))) (g-1 (lambda (b c d e) (+ b c d e)) 2 3 5)) eval_args2
       */
      begin_temp(sc->y, args);
      for (arglist = args; is_pair(cdr(arglist)); arglist = cdr(arglist))
	set_stack_top_args(sc, cons(sc, car(arglist), stack_top_args(sc)));
      end_temp(sc->y);
      return(car(arglist));

    case OP_EVAL_ARGS5:
      /* (let ((g-1 (lambda (x a b c) (x (+ a 1) (- b 1) 2 (values c 2))))) (g-1 (macro (x y z w) (list-values '+ x y z w)) 2 3 5)) */
      /* code = previous arg saved, args = ante-previous args reversed, we'll take value->code->args and reverse in args5 */
      if (is_null(args))
	return(sc->unspecified);
      if (is_null(cdr(args)))
	return(car(args));
      set_stack_top_args(sc, cons(sc, stack_top_code(sc), stack_top_args(sc)));
      for (arglist = args; is_pair(cddr(arglist)); arglist = cdr(arglist))
	set_stack_top_args(sc, cons(sc, car(arglist), stack_top_args(sc)));
      set_stack_top_code(sc, car(arglist));
      return(cadr(arglist));

      /* handle implicit set! */
    case OP_EVAL_SET1_NO_MV: /* (set! (fnc) <val>) where evaluation of <val> returned multiple values */
    case OP_EVAL_SET2_NO_MV: /* (set! (fnc <ind...>) <val>), <val> = mv */
    case OP_EVAL_SET3_NO_MV: /* (define f (dilambda (lambda () 1) (lambda (x) x))) (define (f2) (values 1 2 3)) (set! (f) (f2)) */
      syntax_error_nr(sc, "too many arguments to set!: ~S", 30, set_ulist_1(sc, sc->values_symbol, args));
    case OP_EVAL_SET2:       /* here <ind> = args is mv */
      set_stack_top_op(sc, OP_EVAL_SET2_MV);
      return(args); /* ?? */
    case OP_EVAL_SET3:       /* here <ind> = args is mv */
      set_stack_top_op(sc, OP_EVAL_SET3_MV);
      return(args); /* ?? */

    case OP_ANY_CLOSURE_NP_1: case OP_ANY_CLOSURE_NP_2:
      {
	s7_pointer func = pop_op_stack(sc);
	pop_op_stack(sc); /* original call code, saved below the closure */
	/* to s7test some rainy day: (fop24 (fop24-1 x) (fop24-1 (+ x 1)) x x (values x x)) (128 128) */
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, too_many_arguments_string, closure_name(sc, func), set_ulist_1(sc, sc->value_symbol, args)));
      }
    case OP_ANY_C_NP_2:
      set_stack_top_op(sc, OP_ANY_C_NP_MV);
      goto FP_MV;

    case OP_ANY_C_NP_1:      /* ((eval-string (object->string mac5 :readable)) 1 5 3 4) */
      set_stack_top_op(sc, OP_ANY_C_NP_MV); /* ?? */
    case OP_ANY_C_NP_MV:
    FP_MV:
      if ((is_immutable(args)) || /* (let () (define (func) (with-output-to-string (lambda () (apply-values (write '(1 2)))))) (func) (func)) */
	  (needs_copied_args(args)))
	{
	  clear_needs_copied_args(args);
	  args = copy_proper_list(sc, args);
	}
      set_multiple_value(args);
      return(args);

      /* in the next set, the main evaluator branches blithely assume no multiple-values, and if it happens anyway, we go to a different branch here */
    case OP_SAFE_C_SP_1: case OP_SAFE_CONS_SP_1: case OP_SAFE_ADD_SP_1: case OP_SAFE_MULTIPLY_SP_1:
      /* (let () (define (ho a) (+ a 2)) (define (hi) (+ (ho 1) (values 3 4))) (hi)) from safe_c_pp->h_c_aa? */
      return(op_safe_c_sp_mv(sc, args));

    case OP_SAFE_C_PS_1:  return(op_safe_c_ps_mv(sc, args));    /* (define (f) (let ((d #\d)) (string (values #\a #\b #\c) d))) (f) */
    case OP_SAFE_C_PC_1:  return(op_safe_c_pc_mv(sc, args));    /* (define (f) (string (values #\a #\b #\c) #\d)) (f) */
    case OP_SAFE_C_PA_1:  return(op_safe_c_pa_mv(sc, args));
    case OP_SAFE_C_SSP_1: return(op_safe_c_ssp_mv(sc, args));
    case OP_SAFE_C_P_1:   return(op_safe_c_p_mv(sc, args));     /* (string (values #\a #\b #\c)) */
    case OP_C_P_1:        return(op_c_p_mv(sc, args));          /* (let () (define (ho a) (values a 1)) (define (hi) (- (ho 2))) (hi)) */
    case OP_C_AP_1:       return(op_c_ap_mv(sc, args));
    case OP_SAFE_C_PP_5:  return(op_safe_c_pp_6_mv(sc, args));  /* (let () (define (hi) (+ (values 1 2) (values 3 4))) (hi)) (also safe_c_pp_1) */

    case OP_SAFE_C_PP_1:                                        /* (define (f) (list (values 1 2) (values 3 4))) (f): args='(1 2), top_args=#<unused> */
      set_stack_top_op(sc, OP_SAFE_C_PP_3_MV);
      return(args);

    case OP_SAFE_C_3P_1: case OP_SAFE_C_3P_2: case OP_SAFE_C_3P_3:          /* (let ((g-1 (lambda (x a b c) (x (+ a 1) (- b 1) (values c 2))))) (g-1 + 2 3 5)) */
      set_stack_top_op(sc, stack_top_op(sc) +  3); /* change op to parallel mv case */
    case OP_SAFE_C_3P_1_MV: case OP_SAFE_C_3P_2_MV: case OP_SAFE_C_3P_3_MV: /* (list-values '+ 1 (apply-values (list 2 3))) */
      return(op_safe_c_3p_mv(sc, args));

    case OP_SAFE_CLOSURE_P_1:  case OP_CLOSURE_P_1: case OP_SAFE_CLOSURE_P_A_1:
    case OP_SAFE_CLOSURE_AP_1: case OP_CLOSURE_AP_1:
    case OP_SAFE_CLOSURE_PP_1: case OP_CLOSURE_PP_1:
    case OP_SAFE_CLOSURE_PA_1: case OP_CLOSURE_PA_1:      /* arity is 2, we have 2 args, this has to be an error (see optimize_closure_sym) */
    case OP_ANY_CLOSURE_3P_1: case OP_ANY_CLOSURE_3P_2: case OP_ANY_CLOSURE_3P_3:
    case OP_ANY_CLOSURE_4P_1: case OP_ANY_CLOSURE_4P_2: case OP_ANY_CLOSURE_4P_3: case OP_ANY_CLOSURE_4P_4:
      /* (let () (define (func) (do ((x 0.0 (+ x 0.1)) (i 0 (+ i 1))) ((>= x 0.1) (#_with-baffle (inlet (values 1 2) (symbol? x)))))) (func)) */
      if (is_multiple_value(sc->value)) clear_multiple_value(sc->value);
      error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, too_many_arguments_string, stack_top_code(sc), sc->value));

      /* look for errors here rather than glomming up the set! and let code */
    case OP_SET_SAFE:                         /* symbol is sc->code after pop */
    case OP_SET1:
    case OP_SET_FROM_LET_TEMP:                /* (let-temporarily ((var (values 1 2 3))) var) */
    case OP_SET_FROM_SETTER:                  /* stack_top_code(sc) is slot if (set! x (set! (setter 'x) g)) s7test.scm */
      syntax_error_with_caller_nr(sc, "set!: can't set ~A to ~S", 24,
				  (is_slot(stack_top_code(sc))) ? slot_symbol(stack_top_code(sc)) : stack_top_code(sc),
				  set_ulist_1(sc, sc->values_symbol, args));

    case OP_SET_opSAq_P_1: case OP_SET_opSAAq_P_1:
      /* we can assume here that we're dealing with the section after the target, (set! (target...) arg) where arg can't be (values...)
       *   (define (a3 x) x)
       *   (set! (setter a3) (lambda (x y z) (list x y z)))
       *   <11> (set! (a3 1) 2)
       *   error: <10>: not enough arguments: ((lambda (x y z) ...) 1 2)
       *   <12> (set! (a3 1) 2 3)
       *   error: (set! (a3 1) 2 3): too many arguments to set!
       *   <13> (set! (a3 1) (values 2 3))
       *   (set! (a3 1) (values 2 3)): too many arguments to set!
       * but (set! (a3 1 2) 3) is ok, also (set! (a3 (values 1 2)) 3)
       */
      syntax_error_nr(sc, "too many arguments to set! ~S", 29, set_ulist_1(sc, sc->values_symbol, args));

    case OP_LET1:                         /* (let ((var (values 1 2 3))) ...) */
      {
	/* (let () (define (hi) (let ((x (values 1 2))) (if x (list x)))) (define (ho) (hi)) (catch #t (lambda () (ho)) (lambda args #f)) (ho)) */
	/* this code assumes op_let_1 is building a list of values stored in sc->args etc */
	s7_pointer let_code, vars, sym, p = stack_top_args(sc);
	for (let_code = p; is_pair(cdr(let_code)); let_code = cdr(let_code));
	for (vars = caar(let_code); is_pair(cdr(p)); p = cdr(p), vars = cdr(vars));
	sym = caar(vars);
	syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->let_symbol, sym, set_ulist_1(sc, sc->values_symbol, args));
	/* stack_args: ((((x (values 1 2))) x)) in (let ((x (values 1 2))) x)
	 *             (1 (((x 1) (y (values 1 2))) x)) in (let ((x 1) (y (values 1 2))) x)
	 */
      }

    case OP_LET_ONE_NEW_1: case OP_LET_ONE_P_NEW_1:
      /* (let () (define (hi) (let ((x (values 1 2))) (display x) (if x (list x)))) (define (ho) (hi)) (catch #t (lambda () (ho)) (lambda args #f)) (ho)) */
      syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->let_symbol,
			      opt2_sym(stack_top_code(sc)), set_ulist_1(sc, sc->values_symbol, args));

    case OP_LET_ONE_OLD_1: case OP_LET_ONE_P_OLD_1:
      syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->let_symbol,
			      slot_symbol(let_slots(opt3_let(stack_top_code(sc)))), set_ulist_1(sc, sc->values_symbol, args));

    case OP_LET_STAR1:             /* here caar(sc->code) is bound to sc->value */
      syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->let_star_symbol,
			      caar(stack_top_code(sc)), set_ulist_1(sc, sc->values_symbol, args));

    case OP_LETREC1:               /* here sc->args is the slot about to receive a value */
      syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->letrec_symbol,
			      slot_symbol(stack_top_args(sc)), set_ulist_1(sc, sc->values_symbol, args));

    case OP_LETREC_STAR1:
      syntax_error_with_caller2_nr(sc, "~A: can't bind ~A to ~S", 23, sc->letrec_star_symbol,
			      slot_symbol(stack_top_args(sc)), set_ulist_1(sc, sc->values_symbol, args));

    case OP_AND_P1:
    case OP_AND_SAFE_P_REST:       /* from OP_AND_SAFE_P1 or P2 */
      for (arglist = args; is_pair(cdr(arglist)); arglist = cdr(arglist))
	if (car(arglist) == sc->F)
	  return(sc->F);
      return(car(arglist));

    case OP_OR_P1:
      for (arglist = args; is_pair(cdr(arglist)); arglist = cdr(arglist))
	if (car(arglist) != sc->F)
	  return(car(arglist));
      return(car(arglist));

    case OP_IF1:    /* (if (values ...) ...) -- see s7.html at the end of the values writeup for explanation (we're following CL here) */
    case OP_IF_PP: case OP_IF_PPP: case OP_IF_PR: case OP_IF_PRR:
    case OP_WHEN_PP: case OP_UNLESS_PP: case OP_WITH_LET1:
    case OP_CASE_G_G: case OP_CASE_G_S: case OP_CASE_E_G: case OP_CASE_E_S: case OP_CASE_I_S:
    case OP_COND1: case OP_COND1_SIMPLE:
      /* (if (values 1 2) 3) */
      return(car(args));

    case OP_IF_PN: /* (if|when (not (values...)) ...) as opposed to (if|unless (values...)...) which follows CL and drops trailing values */
      /* doesn't this error check happen elsewhere? */
      syntax_error_nr(sc, "too many arguments to not: ~S", 29, set_ulist_1(sc, sc->values_symbol, args));

    case OP_DYNAMIC_UNWIND: case OP_DYNAMIC_UNWIND_PROFILE:
      {
	const s7_pointer old_value = sc->value;
	const bool mv = is_multiple_value(args);
	if (mv) clear_multiple_value(args);
	sc->value = cons(sc, sc->values_symbol, args);
	dynamic_unwind(sc, stack_top_code(sc), stack_top_args(sc)); /* position (curlet), this applies code to sc->value */
	sc->value = old_value;
	if (mv) set_multiple_value(args);
	sc->stack_end -= 4; /* either op is possible I think */
	return(splice_in_values(sc, args));
      }

    case OP_DEACTIVATE_GOTO:  /* (+ (call-with-exit (lambda (ret) (values 1 2 3)))) */
      call_exit_active(stack_top_args(sc)) = false; /* stack_top_args(sc) is the goto */
      /* fall through */
    case OP_CATCH: case OP_CATCH_1: case OP_CATCH_2: case OP_CATCH_ALL: /* (+ (catch #t (lambda () (values 3 4)) (lambda args args))) */
    case OP_BARRIER:
      pop_stack_no_op(sc);
      return(splice_in_values(sc, args));

    case OP_GC_PROTECT:
      /* (test (+ (let ((x 0)) (do ((i (values 0) (+ i 1))) (((values = i 10)) (values x 2 3)) (set! x (+ x i)))) 4) 54) ; (+ 45 2 3 4) = 54
	 stack:
	   gc_protect, sc->code: (values x 2 3), args (the "c" in c_pc_1): '(45 2 3), sc->value: #t
	   safe_c_pc_1
	   catch
	   let_one_p_old_1
       */
      sc->stack_end -= 4;
      return(splice_in_values(sc, args));

    case OP_BEGIN_HOOK: case OP_BEGIN_NO_HOOK: case OP_BEGIN_2_UNCHECKED:
    case OP_SIMPLE_DO_STEP: case OP_DOX_STEP_O: case OP_DOX_STEP:
      /* here we have a values call with nothing to splice into.  So flush it...
       *   otherwise the multiple-values bit gets set in some innocent list and never unset:
       *     (let ((x '((1 2)))) (eval `(apply apply values x)) x) -> ((values 1 2))
       * other cases: (+ 1 (begin (values 5 6) (values 2 3)) 4) -> 10 -- the (5 6) is dropped
       *              (let () (values 1 2 3) 4) but (+ (let () (values 1 2))) -> 3
       */
      return(args);

    case OP_EVAL_MACRO_MV: /* perhaps reader-cond expansion at eval-time (not at run-time) via ((let () reader-cond) ...)? */
      {
	const opcode_t s_op = stack_top4_op(sc);
	if ((S7_DEBUGGING) && (SHOW_EVAL_OPS == 1)) /* the == 1 business is for clang++ */
	  fprintf(stderr, "  eval_macro_mv splice %s with %s, code: %s, args: %s, value: %s\n",
		  display_truncated(args), op_names[s_op], display_truncated(sc->code), display_truncated(sc->args), display_truncated(sc->value));
	if ((s_op == OP_DO_STEP) || (s_op == OP_DEACTIVATE_GOTO) || (s_op == OP_LET1))
	  return(args); /* tricky reader-cond as macro in do body returning values... or call-with-exit */

	/* if eval_args2 here, how to maintain the current evaluation?
	 *   (+ (reader-cond (#t 1 (values 2 3) 4))) -> 10
         *   (+ (((vector reader-cond) 0) (#t 1 (values 2 3) 4))) -> 5 [10 if this block of code is included, s7test is ok with this code]
	 */
	if (s_op == OP_EVAL_ARGS2)
	  {
	    begin_temp(sc->y, args);
	    for (arglist = args; is_pair(cdr(arglist)); arglist = cdr(arglist))
	      stack_top4_args(sc) = cons(sc, car(arglist), stack_top4_args(sc));
	    end_temp(sc->y);
	    if (SHOW_EVAL_OPS)
	      fprintf(stderr, "  eval_macro splice %s with %s, code: %s, args: %s, value: %s -> %s %s\n",
		      display_truncated(args), op_names[s_op], display_truncated(sc->code), display_truncated(sc->args),
		      display_truncated(sc->value), display_truncated(stack_top4_args(sc)), display_truncated(car(arglist)));
	    return(car(arglist));
	  }
	/* else fall through */
	/* safe_c_p_1 also happens and currently drops trailing arg: ((let () reader-cond) (#t (values 1 2) (iv)))
	 *   op_eval_macro (not op_expansion) is called and can be included below (except it segfaults in s7test...), but trailing arg
	 *   is still dropped because optimizer sees (reader-cond ...) -- one arg!
	 *   (define iv (int-vector 1 2)) (define (func) (eof-object? ((let () reader-cond) (#t (values 1 2) (iv))))) (func)
	 */
      }

    case OP_EXPANSION:
      /* we get here if a reader-macro (define-expansion) returns multiple values.
       *    these need to be read in order into the current reader lists (we'll assume OP_READ_LIST is next in the stack,
       *    and that it will be expecting the next arg entry in sc->value; but it could be OP_LOAD_RETURN_IF_EOF if the expansion is at top level).
       * (+ (reader-cond (#t 1 (values 2 3) 4)))
       */
      if (SHOW_EVAL_OPS)
	{
	  s7_int old_print_length = sc->print_length;
	  if (old_print_length > 40) sc->print_length = 40;
	  fprintf(stderr, "  %s[%d]: %s stack top: %" ld64 ", op: %s, args: %s\n", __func__, __LINE__,
		  op_names[stack_top_op(sc)], (s7_int)(intptr_t)stack_top(sc), op_names[stack_top4_op(sc)], display_truncated(args));
	  sc->print_length = old_print_length;
	}
      if (stack_top4_op(sc) == OP_LOAD_RETURN_IF_EOF)
	{
	  /* expansion at top-level returned values, eval args in order */
	  sc->code = args;
	  push_stack_no_args_direct(sc, sc->begin_op);
	  return(sc->code);
	}
      for (arglist = args; is_pair(cdr(arglist)); arglist = cdr(arglist))
	stack_top4_args(sc) = cons(sc, car(arglist), stack_top4_args(sc));
      pop_stack_no_op(sc);         /* need GC protection in loop above, so do this afterwards */
      return(car(arglist));              /* sc->value from OP_READ_LIST point of view */

    case OP_EVAL_DONE:    /* ((lambda (w) 1) (char-ready? (open-input-function (lambda (x) (values 1 2 3 4 5 6 7))))) */
      if (stack_top4_op(sc) == OP_NO_VALUES)
 	error_nr(sc, sc->error_symbol,
		 set_elist_1(sc, wrap_string(sc, "function-port should not return multiple-values", 47)));
      set_stack_top_op(sc, OP_SPLICE_VALUES); /* tricky -- continue from eval_done with the current splice */
      set_stack_top_args(sc, args);
      push_stack_op(sc, OP_EVAL_DONE);
      return(args);

    default:
      /* (let () (define (f1) (do ((i 0 (+ i 1))) ((= i 1)) (values (append "" (block)) 1))) (f1)) safe_dotimes_step_o */
      /* ((values memq (values #\a '(#\A 97 #\a)))) eval_args */
      if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: splice gives up: %s\n", __func__, __LINE__, op_names[stack_top_op(sc)]);
      break;
    }

  /* let it meander back up the call chain until someone knows where to splice it
   *   the is_immutable check protects against setting the multiple value bit on (say) sc->hash_table_signature
   */
  if (is_immutable(args))
    args = copy_proper_list(sc, args); /* copy needed else (apply values x) where x is a list can leave the mv bit on for x's value */
  if (needs_copied_args(args))
    {
      clear_needs_copied_args(args);
      args = copy_proper_list(sc, args);
    }
  set_multiple_value(args);
  return(args);
}

s7_pointer g_values(s7_scheme *sc, s7_pointer args)
{

  if (is_null(args))         /* ((lambda () (let ((x 1)) (set! x (boolean? (values)))))) */
    return(sc->no_value);
  if (is_null(cdr(args)))
    return(car(args));
  set_needs_copied_args(args);
  /* copy needed: see s7test (test `(,x ,@y ,x) '(3 a b c 3)) -> (append (list-values x (#_apply-values y)) x), and #_apply_values calls s7_values directly */
  return(splice_in_values(sc, args));
}

s7_pointer s7_values(s7_scheme *sc, s7_pointer args)
{
  if (is_null(args))
    return(sc->no_value);
  if (is_null(cdr(args)))
    return(car(args));
 if (sc->stack_start >= sc->stack_end) /* s7_values called when no s7 stack (ffitest.c for example) */
    {
      set_multiple_value(args);
      return(args);
    }
 return(splice_in_values(sc, args));
}

s7_pointer values_p(s7_scheme *sc) {return(sc->no_value);}

s7_pointer values_p_p(s7_scheme *unused_sc, s7_pointer p) {return(p);}

s7_pointer values_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args > 1) return(sc->values_uncopied); /* splice_in_values */
  return(func);
}

bool s7_is_multiple_value(s7_pointer obj) {return(is_multiple_value(obj));}

static s7_pointer splice_out_values(s7_scheme *sc, s7_pointer args)
{ /* (list-values ... (values) ... ) removes the (values) */
  s7_pointer tp;
  while (car(args) == sc->no_value) {args = cdr(args); if (is_null(args)) return(sc->nil);}
  tp = list_1(sc, car(args));
  if (is_null(cdr(args))) return(tp);
  begin_temp(sc->x, tp);
  for (s7_pointer p = cdr(args), np = tp; is_pair(p); p = cdr(p))
    if (car(p) != sc->no_value)
      {
	set_cdr(np, list_1(sc, car(p)));
	np = cdr(np);
      }
  end_temp(sc->x);
  return(tp);
}

s7_pointer g_list_values(s7_scheme *sc, s7_pointer args)
{

  /* list-values can't be replaced by list(-n) because (list-values (values)) -> () and anything can be #<no-values> (see s7test) */
  /* but (list-values <circular-list>) will complain or get into an infinite recursion in copy_tree, so it should not use copy_tree */

  s7_pointer arglist;
  bool checked = false;
  for (arglist = args; is_pair(arglist); arglist = cdr(arglist))
    if (is_pair(car(arglist)))
      {
	if (is_checked(car(arglist)))
	  checked = true;
      }
    else
      if (car(arglist) == sc->no_value) /* car_unchecked|cdr unrolled here is not faster */
	break;
  if (is_null(arglist))
    {
      if (!checked) /* (!tree_has_definer(sc, args)) seems to work, reduces copy_tree calls slightly, but costs more than it saves in tgen */
	{
	  for (s7_pointer p = args; is_pair(p); p = cdr(p)) /* embedded list can be immutable, so we need to copy (sigh) */
	    if (is_immutable_pair(p))                       /* immutable if unheaped sometimes! (tset.scm typed-let) */
	      return(copy_proper_list(sc, args));
	  return(args);
	}
      begin_temp(sc->temp6, args);
      check_free_heap_size(sc, 8192);
      if (sc->safety > no_safety)
	{
	  if (!tree_is_cyclic(sc, args))  /* we're copying to clear optimizations I think, and a cyclic list here can't be optimized */
	    args = cons_unchecked(sc,     /* since list-values is a safe function, args can be immutable, which should not be passed through the copy */
				  (is_unquoted_pair(sc, car(args))) ? copy_tree_with_type(sc, car(args)) : car(args),
				  (is_unquoted_pair(sc, cdr(args))) ? copy_tree_with_type(sc, cdr(args)) : cdr(args));
	}
      else args = copy_tree(sc, args);    /* not copy_any_list here -- see comment below */
      end_temp(sc->temp6);
      return(args);
    }
  /* if a macro expands into a recursive function with a macro argument as its body (or reasonable facsimile thereof),
   *   and the safety (as in safe_closure) of the body changes from safe to unsafe, then (due to the checked bits
   *   protecting against cycles in optimize_expression|syntax), the possible safe_closure call will not be fixed,
   *   the safe_closure's assumption about the saved local let will be violated, and we'll get "<arg> unbound" (see tgen.scm).
   * clear_all_optimizations assumes its argument has no cycles, and automatically calling copy_tree slows
   *   everything down intolerably, so if the checked bit is on in a macro expansion, that means we're re-expanding this macro,
   *   and therefore have to copy the tree.  But isn't that only the case if the macro expands into closures?
   */
  return(splice_out_values(sc, args));
}

s7_pointer g_simple_list_values(s7_scheme *sc, s7_pointer args)
{
  /* if just (code-)constant/symbol, symbol->pair won't be checked (not optimized/re-expanded code), but might be no-values */
  for (s7_pointer p = args; is_pair(p); p = cdr(p))
    if (car(p) == sc->no_value)
      return(splice_out_values(sc, args));
  if (is_immutable(args))
    return(copy_proper_list(sc, args));
  return(args);
}

s7_pointer list_values_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr)
{
  for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
    if (is_unquoted_pair(sc, car(p)))
      return(func);
  return(sc->simple_list_values);
}

s7_pointer g_apply_values(s7_scheme *sc, s7_pointer args)
{
  s7_pointer arg;     /* apply-values takes 1 arg: ,@a -> (apply-values a) */
  if (is_null(args)) return(sc->no_value);
  arg = car(args);
  if (is_null(arg)) return(sc->no_value);
  if (!s7_is_proper_list(sc, arg)) apply_list_error_nr(sc, arg);
  if (is_null(cdr(arg))) return(car(arg)); /* needs to follow previous because it might not be a pair: (apply-values 2) */
  set_needs_copied_args(arg);
  return(splice_in_values(sc, arg));
  /* return(s7_values(sc, x)); *//* g_values == s7_values */
}

/* Functions migrated from src/s7.c */
s7_pointer s7_method(s7_scheme *sc, s7_pointer obj, s7_pointer method)
{
  if (has_active_methods(sc, obj)) return(find_method_with_let(sc, obj, method));
  return(sc->undefined);
}

s7_pointer apply_boolean_method(s7_scheme *sc, s7_pointer obj, s7_pointer method)
{
  s7_pointer func = find_method_with_let(sc, obj, method);
  if (func == sc->undefined) return(sc->F);
  return(s7_apply_function(sc, func, set_mlist_1(sc, obj))); /* plist here and below will probably not work (_pp case known bad) */
}

s7_pointer s7i_apply_boolean_method(s7_scheme *sc, s7_pointer obj, s7_pointer method)
{
  return apply_boolean_method(sc, obj, method);
}

s7_pointer find_and_apply_method(s7_scheme *sc, s7_pointer obj, s7_pointer sym, s7_pointer args) /* slower if inline */
{
  s7_pointer func = find_method_with_let(sc, obj, sym); /* perhaps find_and_apply_c_object_method for g_c_object_let */
  /* fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, display(args)); */
  if (is_closure(func)) return(apply_method_closure(sc, func, args));
  if (func == sc->undefined) missing_method_error_nr(sc, sym, obj);
  if ((S7_DEBUGGING) && (func == global_value(sym))) {fprintf(stderr, "loop in %s?\n", __func__); if (sc->stop_at_error) abort();}
  return(s7_apply_function(sc, func, args));
}

s7_pointer method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) wrong_type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, args));
}

s7_pointer s7i_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name,
			      s7_pointer args, const char *type_name, s7_int arg_pos)
{
  return(method_or_bust(sc, obj,
			s7_make_symbol(sc, method_name),
			args,
			wrap_string(sc, type_name, safe_strlen(type_name)),
			(int32_t)arg_pos));
}

bool s7i_method_or_bust_bool(s7_scheme *sc, s7_pointer obj, const char *method_name,
			     s7_pointer args, const char *type_name, s7_int arg_pos)
{
  return(s7i_method_or_bust(sc, obj, method_name, args, type_name, arg_pos) != sc->F);
}

s7_pointer mutable_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num)
{
  if (has_active_methods(sc, obj)) return(find_and_apply_method(sc, obj, method, args));
  if (sc->type_names[type(obj)] != typ) wrong_type_error_nr(sc, method, num, obj, typ);
  if (!is_immutable(obj)) wrong_type_error_nr(sc, method, num, obj, typ);
  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, method, obj));
  return(NULL);
}

s7_pointer mutable_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method,
					     s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num)
{
  return(mutable_method_or_bust(sc, obj, method, set_qlist_3(sc, x1, x2, x3), typ, num)); /* was list_3, plist_3 not safe */
}

s7_pointer method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ)
{
  if (!has_active_methods(sc, obj)) sole_arg_wrong_type_error_nr(sc, method, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_mlist_1(sc, obj)));
}

s7_pointer method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) wrong_type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_mlist_2(sc, x1, x2)));
}

s7_pointer methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method1, s7_pointer method2, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num)
{ /* this is for the memq/memv and assq/assv equivalence in r7rs */
  s7_pointer func;
  if (!has_active_methods(sc, obj)) wrong_type_error_nr(sc, method1, num, obj, typ);
  func = find_method_with_let(sc, obj, method1);
  if (func == sc->undefined) func = find_method_with_let(sc, obj, method2);
  if (func == sc->undefined) missing_method_error_nr(sc, method1, obj);
  return(s7_apply_function(sc, func, set_mlist_2(sc, x1, x2)));
}

s7_pointer method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method,
				     s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) wrong_type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_qlist_3(sc, x1, x2, x3))); /* was list_3, plist not safe */
}

s7_pointer method_or_bust_with_type_and_loc_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method,
						      s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num)
{
  int32_t loc = sc->error_argnum + num;
  sc->error_argnum = 0;
  if (!has_active_methods(sc, obj)) wrong_type_error_nr(sc, method, loc, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_mlist_2(sc, x1, x2)));
}

s7_pointer sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ)
{
  if (!has_active_methods(sc, obj))  sole_arg_wrong_type_error_nr(sc, method, obj, typ);
  return(find_and_apply_method(sc, obj, method, args));
}

s7_pointer s7i_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name)
{
  return(sole_arg_method_or_bust(sc, obj, s7_make_symbol(sc, method_name), args, wrap_string(sc, type_name, safe_strlen(type_name))));
}

bool s7i_sole_arg_method_or_bust_bool(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name)
{
  return s7i_sole_arg_method_or_bust(sc, obj, method_name, args, type_name) != sc->F;
}

s7_pointer vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, args));
}

s7_pointer s7i_vector_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name,
                                     s7_pointer args, const char *type_name, s7_int arg_pos)
{
  return(vector_method_or_bust(sc, obj,
                               s7_make_symbol(sc, method_name),
                               args,
                               wrap_string(sc, type_name, safe_strlen(type_name)),
                               (int32_t)arg_pos));
}

static s7_pointer vector_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ)
{
  if (!has_active_methods(sc, obj)) sole_arg_type_error_nr(sc, method, obj, typ);
  return(find_and_apply_method(sc, obj, method, args));
}

s7_pointer s7i_vector_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, const char *method_name, s7_pointer args, const char *type_name)
{
  return(vector_sole_arg_method_or_bust(sc, obj, s7_make_symbol(sc, method_name), args, wrap_string(sc, type_name, safe_strlen(type_name))));
}

s7_pointer vector_method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ)
{
  if (!has_active_methods(sc, obj)) sole_arg_type_error_nr(sc, method, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_mlist_1(sc, obj)));
}

s7_pointer s7i_vector_method_or_bust_p(s7_scheme *sc, s7_pointer obj, const char *method_name, const char *type_name)
{
  return(vector_method_or_bust_p(sc, obj, s7_make_symbol(sc, method_name), wrap_string(sc, type_name, safe_strlen(type_name))));
}

s7_pointer vector_method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_mlist_2(sc, x1, x2)));
}

s7_pointer vector_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method,
					     s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num)
{
  if (!has_active_methods(sc, obj)) type_error_nr(sc, method, num, obj, typ);
  return(find_and_apply_method(sc, obj, method, set_qlist_3(sc, x1, x2, x3)));
}

s7_double s7i_default_rationalize_error(s7_scheme *sc) {return(sc->default_rationalize_error);}
