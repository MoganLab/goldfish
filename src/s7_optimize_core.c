#include "s7_internal.h"
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
typedef enum {unsafe_body=0, recur_body, safe_body, very_safe_body} body_t;
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_optimize_core.h"
#include "s7_error.h"
#include "s7_fx.h"
#include "s7_safe.h"
#include "s7_check_recur.h"
#include "s7_check_tc.h"
#include "s7_fx_tree.h"
#include "s7_eval.h"
#include "s7_list_core.h"
#include "s7_gc.h"
#include "s7_optimize_func.h"
#include "s7_fx_choose.h"
#include "s7_optimizer_internal.h"



















s7_pointer add_symbol_to_big_symbol_set(s7_scheme *sc, s7_pointer sym);
#define symbol_is_in_big_symbol_set(Sc, Sym) (big_symbol_tag(Sym) == Sc->big_symbol_tag)
#define symbol_to_keyword(Sc, Sym) s7_make_keyword(Sc, symbol_name(Sym))
#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))
s7_pointer collect_parameters(s7_scheme *sc, s7_pointer lst, s7_pointer var_list);
#define clear_big_symbol_set(Sc) Sc->big_symbol_tag++
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);
int32_t fx_count(s7_scheme *sc, s7_pointer expr);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
void set_rec_tc_args(s7_scheme *sc, s7_int args);
void clear_all_optimizations(s7_scheme *sc, s7_pointer p);
s7_pointer fx_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_s(s7_scheme *sc, s7_pointer arg);
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) s7i_add_symbol_to_small_symbol_set(Sc, Sym)
#undef begin_small_symbol_set
#define begin_small_symbol_set(Sc) s7i_begin_small_symbol_set(Sc)
#undef end_small_symbol_set
#define end_small_symbol_set(Sc) s7i_end_small_symbol_set(Sc)
#undef symbol_is_in_small_symbol_set
#define symbol_is_in_small_symbol_set(Sc, Sym) s7i_symbol_is_in_small_symbol_set(Sc, Sym)

static s7_pointer collect_variables(s7_scheme *sc, s7_pointer lst, s7_pointer var_list)
{
  /* collect local variable names from let/do (pre-error-check), 20 overhead in tgen -> 14 if cons_unchecked below */
  begin_temp(sc->y, var_list);
  for (s7_pointer p = lst; is_pair(p); p = cdr(p))
    sc->y = cons(sc, add_symbol_to_big_symbol_set(sc, caar(p)), sc->y);
  return_with_end_temp(sc->y);
}

s7_pointer find_uncomplicated_symbol(s7_scheme *sc, s7_pointer symbol, s7_pointer symbols)
{
  if ((symbol_is_in_big_symbol_set(sc, symbol)) &&
      (direct_memq(symbol, symbols)))   /* it's probably a local variable reference */
    return(sc->nil);
  /* ((!symbol_is_in_big_symbol_set(sc, symbol)) && (direct_memq(symbol, symbols))) can happen if there's an intervening lambda:
   *   (let loop () (with-let (for-each (lambda (a) a) (list))) (loop))
   * misses 'loop (it's not in big_symbol_set when recursive call is encountered) -- tricky to fix
   */
  if (is_defined_global(symbol))
    return(global_slot(symbol));
  /* see 59108 (OP_DEFINE_* in optimize_syntax) -- keyword version of name is used if a definition is
   *   contingent on some run-time decision, so we're looking here for local defines that might not happen.
   *   s7test.scm has a test case using acos.
   */
  if ((has_keyword(symbol)) &&
      (symbol_is_in_big_symbol_set(sc, symbol_to_keyword(sc, symbol))))
    return(sc->nil);
  {
    s7_pointer let = sc->curlet;
    s7_int id = symbol_id(symbol);
    for (; let_id(let) > id; let = let_outlet(let));
    for (; let; let = let_outlet(let))
      {
	if (let_id(let) == id) return(local_slot(symbol));
	for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
	  if (slot_symbol(slot) == symbol)
	    return(slot);
      }}
  return(global_slot(symbol)); /* it's no longer global perhaps (local definition now inaccessible) */
}

static bool vars_syntax_ok(s7_pointer vars)
{
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer var = car(p);
      if ((!is_pair(var)) ||
	  (!is_normal_symbol(car(var))) ||
	  (!is_pair(cdr(var))) ||
	  (is_pair(cddr(var))))
	return(false);
    }
  return(true);
}

static bool vars_opt_ok(s7_scheme *sc, s7_pointer vars, int32_t hop, s7_pointer let_or_list)
{
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer init = cadar(p);
      const s7_pointer var = caar(p);  /* (define (f) (let ((+ -)) (with-let (curlet) (#_integer? (+))))) (f) */
      if ((initial_value_is_defined(sc, var)) &&  /* is_normal_symbol is checked above in vars_syntax_ok */
	  (is_slot(global_slot(var))) && (is_c_function(global_value(var))))
	{ /* this is ridiculous. vars_opt_ok needs to be smarter! */
	  return(false);
	}
      if ((is_pair(init)) &&
	  (!is_checked(init)) &&
	  (optimize_expression(sc, init, hop, let_or_list, false) == opt_oops))
	return(false);
    }
  return(true);
}

static void cleanup_big_symbol_set(s7_scheme *sc, s7_pointer orig_e, s7_pointer var_list)
{
  for (s7_pointer p = var_list; ((is_pair(p)) && (p != orig_e)); p = cdr(p))
    {
      s7_pointer sym = car(p);
      if (is_symbol(sym))
	{
	  if (symbol_shadows(sym) > 0)
	    symbol_shadows(sym)--;
	  else set_big_symbol_tag(sym, 0);
	}}
}

static opt_t optimize_syntax(s7_scheme *sc, s7_pointer expr, s7_pointer func, int32_t hop, s7_pointer let_or_list, bool export_ok)
{
  const opcode_t op = syntax_opcode(func);
  s7_pointer body = cdr(expr), vars;
  const s7_pointer init_let_or_list = let_or_list;
  bool body_export_ok = true;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: expr: %s, func: %s, let_or_list: %s, op: %s, hop: %d, export_ok: %d\n", __func__, __LINE__,
			     display_truncated(expr), display(func), display(let_or_list), op_names[op], hop, export_ok);
  sc->w = let_or_list;
  switch (op)
    {
    case OP_QUOTE:
    case OP_MACROEXPAND:
      if (is_proper_list_1(sc, body))
	{
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_bad);
	}
      return(opt_oops);

    case OP_LET: case OP_LETREC:
    case OP_LET_STAR: case OP_LETREC_STAR:
      if (is_symbol(cadr(expr)))
	{
	  if (!is_pair(cddr(expr))) /* (let name . x) */
	    {
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	      return(opt_bad);
	    }
	  vars = caddr(expr);
	  if (!is_list(vars)) return(opt_oops);
	  body = cdddr(expr);
	}
      else
	{
	  vars = cadr(expr);
	  body = cddr(expr);
	  if (is_null(vars))
	    let_or_list = cons(sc, sc->nil, let_or_list); /* () in let_or_list = empty let */
	  else
	    if (!is_pair(vars))
	      return(opt_oops);
	}
      if (!is_pair(body)) return(opt_oops);

      if (!vars_syntax_ok(vars))
	return(opt_oops);

      if ((op == OP_LETREC) || (op == OP_LETREC_STAR))
	{
	  let_or_list = collect_variables(sc, vars, let_or_list);
	  if (!vars_opt_ok(sc, vars, hop, let_or_list))
	    return(opt_oops);
	}
      else
	if (op == OP_LET)
	  {
	    if (!vars_opt_ok(sc, vars, hop, let_or_list))
	      return(opt_oops);
	    let_or_list = collect_variables(sc, vars, let_or_list);
	  }
	else
	  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	    {
	      s7_pointer var = car(p);
	      if ((is_pair(cadr(var))) &&
		  (!is_checked(cadr(var))) &&
		  (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops))
		return(opt_oops);
	      let_or_list = cons(sc, add_symbol_to_big_symbol_set(sc, car(var)), let_or_list);
	      sc->w = let_or_list;
	    }
      if (is_symbol(cadr(expr)))
	{
	  let_or_list = cons(sc, add_symbol_to_big_symbol_set(sc, cadr(expr)), let_or_list);
	  sc->w = let_or_list;
	}
      break;

    case OP_LET_TEMPORARILY:
      vars = cadr(expr);
      if (!is_list(vars)) return(opt_oops);
      body = cddr(expr);
      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  s7_pointer var = car(vars);
	  if ((is_pair(var)) &&
	      (is_pair(cdr(var))) &&
	      (is_pair(cadr(var))) &&
	      (!is_checked(cadr(var))) &&
	      (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops))
	    return(opt_oops);
	}
      /* let_or_list = cons(sc, sc->nil, let_or_list); */ /* !? currently let-temporarily does not make a new let, so it is like begin? */
      body_export_ok = export_ok;     /* (list x (let-temporarily () (define x 0))) just as in begin */
      break;

    case OP_DO:
      vars = cadr(expr);
      if (is_null(vars))
	let_or_list = cons(sc, sc->nil, let_or_list);
      else
	if (!is_pair(vars))
	  return(opt_oops);
      body = cddr(expr);

      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  const s7_pointer var = car(p);
	  if ((!is_pair(var)) ||
	      (!is_symbol(car(var))) ||
	      (!is_pair(cdr(var))))
	    return(opt_oops);
	  if ((is_pair(cadr(var))) &&
	      (!is_checked(cadr(var))) &&
	      (optimize_expression(sc, cadr(var), hop, let_or_list, false) == opt_oops)) /* the init field -- locals are not defined yet */
	    return(opt_oops);
	}
      let_or_list = collect_variables(sc, vars, let_or_list);
      for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	{
	  const s7_pointer var = cddar(p);
	  if ((is_pair(var)) &&
	      (is_pair(car(var))) &&
	      (!is_checked(car(var))) &&
	      (optimize_expression(sc, car(var), hop, let_or_list, false) == opt_oops)) /* the step field -- locals are defined */
	    return(opt_oops);
	}
      break;

    case OP_BEGIN:
      body_export_ok = export_ok; /* (list x (begin (define x 0))) */
      break;

    case OP_WITH_BAFFLE:
      let_or_list = cons(sc, sc->nil, let_or_list);
      break;

    case OP_DEFINE_BACRO: case OP_DEFINE_BACRO_STAR:
    case OP_BACRO:  case OP_BACRO_STAR:
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_DEFINE_MACRO:    case OP_DEFINE_MACRO_STAR:
    case OP_DEFINE_CONSTANT: case OP_DEFINE_EXPANSION: case OP_DEFINE_EXPANSION_STAR:
    case OP_DEFINE:          case OP_DEFINE_STAR:
      /* define adds a name to the incoming let (let_or_list), the added name is inserted into let_or_list after the first, so the caller
       *   can flush added symbols by maintaining its own pointer into the list if blockers set the car.
       * the list is used both to see local symbols and to catch "complicated" functions (find_uncomplicated_symbol).
       * In cases like (if expr (define...)) we can't tell at this level whether the define takes place, so
       *   its name should not be in "let_or_list", but it needs to be marked for find_uncomplicated_symbol in a way
       *   that can be distinguished from members of "let_or_list".  So in that (rare) case, we use the associated keyword.
       *   Then find_uncomplicated_symbol can use has_keyword to tell if the keyword search is needed.
       * export_ok is trying to protect against optimizing (list x (define x 0)) as op_safe_c_sp and all related cases
       * define et al here can be #_define, not the symbol 'define
       */
      vars = cadr(expr);
      body = cddr(expr);
      if (is_pair(vars))
	{
	  if ((export_ok) &&
	      (is_symbol(car(vars))))
	    {
	      add_symbol_to_big_symbol_set(sc, car(vars));
	      if ((is_pair(let_or_list)) && (car(let_or_list) != sc->if_keyword))
		set_cdr(let_or_list, cons(sc, car(vars), cdr(let_or_list))); /* export it */
	      else let_or_list = cons(sc, car(vars), let_or_list);
	    }
	  let_or_list = collect_parameters(sc, cdr(vars), let_or_list);
	  body_export_ok = export_ok;
	}
      else /* vars must be a symbol */
	{
	  if (!is_symbol(vars)) return(opt_oops); /* (define 1 2) */

	  /* actually if this is defining a function, the name should probably be included in the local let
	   *   but that's next-to-impossible to guarantee unless it's (define x (lambda...)) of course.
	   */
	  if (initial_value_is_defined(sc, vars))
	    {
	      if ((SHOW_EVAL_OPS) && (!is_maybe_shadowed(vars))) fprintf(stderr, "  %s set maybe shadowed\n", display(vars));
	      set_is_maybe_shadowed(vars);
	    }
	  sc->temp7 = let_or_list;
	  for (s7_pointer p = body; is_pair(p); p = cdr(p))
	    if ((is_pair(car(p))) &&
		(!is_checked(car(p))) && /* ((full_type(p) & (TYPE_MASK | T_CHECKED)) == T_PAIR) is not faster */
		(optimize_expression(sc, car(p), hop, let_or_list, false) == opt_oops)) /* "body" here is not body in terms of export_ok */
	      {
		sc->temp7 = sc->unused;
		return(opt_oops);
	      }
	  sc->temp7 = sc->unused;
	  if (export_ok)
	    {
	      if ((is_pair(let_or_list)) && (car(let_or_list) != sc->if_keyword))
		set_cdr(let_or_list, cons(sc, vars, cdr(let_or_list)));     /* export it */
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	    }
	  return(opt_bad);
	}
      break;

    case OP_LAMBDA: case OP_LAMBDA_STAR:
    case OP_MACRO:  case OP_MACRO_STAR:
      vars = cadr(expr);
      if (is_null(vars))
	let_or_list = cons(sc, sc->nil, let_or_list);
      else
	if ((!is_pair(vars)) && (!is_symbol(vars)))
	  return(opt_oops);
      let_or_list = collect_parameters(sc, vars, let_or_list);
      body = cddr(expr);
      break;

    case OP_SET:
      if ((is_pair(cadr(expr))) && (caadr(expr) == sc->outlet_symbol))
	return(opt_oops);
      if (!is_pair(cddr(expr)))
	return(opt_oops);
      if ((is_pair(cadr(expr))) &&
	  (!is_checked(cadr(expr))))
	{
	  const bool old_in_with_let = sc->in_with_let;
	  set_checked(cadr(expr));
	  if (caadr(expr) == sc->with_let_symbol) sc->in_with_let = true;
	  for (s7_pointer lp = cdadr(expr); is_pair(lp); lp = cdr(lp))
	    if ((is_pair(car(lp))) &&
		(!is_checked(car(lp))) &&
		(optimize_expression(sc, car(lp), hop, let_or_list, body_export_ok) == opt_oops))
	      {
		sc->in_with_let = old_in_with_let;
		return(opt_oops);
	      }
	  sc->in_with_let = old_in_with_let;
	}
      if ((is_pair(caddr(expr))) &&
	  (!is_checked(caddr(expr))) &&
	  (optimize_expression(sc, caddr(expr), hop, let_or_list, body_export_ok) == opt_oops))
	return(opt_oops);

      if ((is_pair(cadr(expr))) && (caadr(expr) == sc->starlet_symbol))
	{
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_ok);
	}
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_WITH_LET:
      /* we usually can't trust anything here, so hop ought to be off.  For example,
       *   (define (hi) (let ((e (sublet (curlet) :abs (lambda (a) (- a 1))))) (with-let e (abs -1))))
       * returns 1 if hop is 1, but -2 otherwise.  (with-let (unlet)...) is safe however.
       */
      {
	const bool old_with_let = sc->in_with_let;
	sc->temp9 = let_or_list;
	clear_big_symbol_set(sc);
	sc->in_with_let = (old_with_let) || (!is_pair(body)) || (!is_pair(car(body))) ||
	                  ((caar(body) != sc->unlet_symbol) && /* (caar(body) != sc->rootlet_symbol) && */ (caar(body) != sc->curlet_symbol));
	/* not rootlet here: (let ((i 0)) (_rd3_ (with-let (rootlet) ((null? i) i)))) */
	for (s7_pointer p = body; is_pair(p); p = cdr(p))
	  if ((is_pair(car(p))) &&
	      (!is_checked(car(p))) &&
	      (optimize_expression(sc, car(p), 0, sc->nil, body_export_ok) == opt_oops))
	    {
	      sc->in_with_let = old_with_let;
	      sc->temp9 = sc->unused;
	      return(opt_oops);
	    }
	sc->in_with_let = old_with_let;
	cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	sc->temp9 = sc->unused;
	return(opt_bad);
      }

    case OP_CASE:
      if ((is_pair(cadr(expr))) &&
	  (!is_checked(cadr(expr))) &&
	  (optimize_expression(sc, cadr(expr), hop, let_or_list, false) == opt_oops))
	return(opt_oops);
      for (s7_pointer p = cddr(expr); is_pair(p); p = cdr(p))
	if ((is_pair(car(p))) &&
	    (is_pair(cdar(p))))
	  for (s7_pointer rst = cdar(p); is_pair(rst); rst = cdr(rst))
	    if ((is_pair(car(rst))) &&
		(!is_checked(car(rst))) &&
		(optimize_expression(sc, car(rst), hop, let_or_list, false) == opt_oops))
	      return(opt_oops);
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_bad);

    case OP_COND: /* split opt is necessary: (cond (lambda (x) ...)) */
      for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
	if (is_pair(car(p)))
	  {
	    const s7_pointer test = caar(p);
	    let_or_list = cons(sc, sc->if_keyword, let_or_list);  /* I think this is a marker in case define is encountered? (see above) */
	    if ((is_pair(test)) &&
		(!is_checked(test)) &&
		(optimize_expression(sc, test, hop, let_or_list, false) == opt_oops))
	      return(opt_oops);
	    for (s7_pointer rst = cdar(p); is_pair(rst); rst = cdr(rst))
	      if ((is_pair(car(rst))) &&
		  (!is_checked(car(rst))) &&
		  (optimize_expression(sc, car(rst), hop, let_or_list, false) == opt_oops))
		return(opt_oops);
	  }
      {
	s7_pointer p;
	for (p = cdr(expr); is_pair(p); p = cdr(p))
	  {
	    s7_pointer q;
	    if ((!is_pair(car(p))) || (!is_fxable(sc, caar(p))))
	      break;
	    if (!is_pair(cdar(p)))
	      break;
	    for (q = cdar(p); is_pair(q); q = cdr(q))
	      if ((car(q) == sc->feed_to_symbol) || (!is_fxable(sc, car(q))))
		break;
	    if (!is_null(q)) break;
	  }
	if (!is_null(p)) {cleanup_big_symbol_set(sc, init_let_or_list, let_or_list); return(opt_bad);}
	set_safe_optimize_op(expr, OP_COND_NA_NA);
      }
      for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
	{
	  set_fx_direct(car(p), fx_choose(sc, car(p), let_or_list, pair_symbol_is_safe));
	  for (s7_pointer q = cdar(p); is_pair(q); q = cdr(q))
	    set_fx_direct(q, fx_choose(sc, q, let_or_list, pair_symbol_is_safe));
	}
      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
      return(opt_ok);

    case OP_IF: case OP_WHEN: case OP_UNLESS:
      if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))
	return(opt_oops);
    case OP_OR: case OP_AND:
      let_or_list = cons(sc, sc->if_keyword, let_or_list);
      break;

    default: break;
    }

  sc->temp7 = let_or_list;
  for (s7_pointer p = body; is_pair(p); p = cdr(p))
    if ((is_pair(car(p))) &&
	(!is_checked(car(p))) && /* ((full_type(p) & (TYPE_MASK | T_CHECKED)) == T_PAIR) is not faster */
	(optimize_expression(sc, car(p), hop, let_or_list, body_export_ok) == opt_oops))
      {
	sc->temp7 = sc->unused;
	return(opt_oops);
      }
  sc->temp7 = sc->unused;

  if ((hop == 1) &&
      ((is_syntax(car(expr))) ||
       (is_global(car(expr)))))
    {
      if (op == OP_IF)
	{
	  const s7_pointer test = cdr(expr);
	  const s7_pointer b1 = cdr(test);
	  const s7_pointer b2 = cdr(b1);
	  s7_pointer p;
	  for (p = cdr(expr); is_pair(p); p = cdr(p))
	    if (!is_fxable(sc, car(p)))
	      {
		cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		return(opt_bad);
	      }
	  if (!is_null(p)) return(opt_oops);
	  if ((is_pair(cdr(test))) && (is_pair(cddr(test))) && (!is_null(cdddr(test))))
	    return(opt_oops);

	  for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
	    set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));

	  if ((fx_proc(b1) == fx_q) && (is_pair(b2)))
	    {
	      set_opt3_con(test, cadar(b1));
	      if (fx_proc(b2) == fx_q)
		{
		  set_safe_optimize_op(expr, OP_IF_A_C_C);
		  set_opt1_con(expr, cadar(b1));
		  set_opt2_con(expr, cadar(b2));
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}
	      set_opt1_pair(expr, b1);
	      set_opt2_pair(expr, b2);
	      set_safe_optimize_op(expr, OP_IF_A_A_A);
	    }
	  else
	    {
	      if ((is_pair(car(test))) &&
		  (caar(test) == sc->not_symbol) &&
		  (is_fxable(sc, cadar(test))))
		{
		  set_fx_direct(cdar(test), fx_choose(sc, cdar(test), let_or_list, pair_symbol_is_safe));
		  set_opt1_pair(expr, cdar(test));
		  set_opt2_pair(expr, b1);
		  if (is_pair(b2)) set_opt3_pair(expr, b2);
		  set_safe_optimize_op(expr, (is_null(b2)) ? OP_IF_NOT_A_A : OP_IF_NOT_A_A_A);
		}
	      else
		{
		  if ((is_pair(b2)) && (fx_proc(b1) == fx_c) && (fx_proc(b2) == fx_c))
		    {
		      set_safe_optimize_op(expr, OP_IF_A_C_C);
		      set_opt1_con(expr, car(b1));
		      set_opt2_con(expr, car(b2));
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_ok);
		    }
		  if ((fx_proc(test) == fx_and_2a) && (fx_proc(b1) == fx_s))
		    {
		      set_opt1_pair(expr, cdadr(expr));
		      set_opt2_pair(expr, cddadr(expr));
		      set_opt3_sym(expr, car(b1));
		      set_safe_optimize_op(expr, OP_IF_AND2_S_A);
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_ok);
		    }
		  set_opt1_pair(expr, b1);
		  if (is_pair(b2)) set_opt2_pair(expr, b2);
		  set_safe_optimize_op(expr, (is_null(b2)) ? OP_IF_A_A : ((fx_proc(test) == fx_s) ? OP_IF_S_A_A : OP_IF_A_A_A));
		}}
	  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	  return(opt_ok);
	}
      else
	{
	  if ((op == OP_OR) || (op == OP_AND))
	    {
	      int32_t args = 0, pairs = 0;
	      bool c_s_is_ok = true;
	      {
		s7_pointer p;
		for (p = cdr(expr); is_pair(p); p = cdr(p))
		  if (!is_fxable(sc, car(p)))
		    {
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_bad);
		    }
		if (!is_null(p)) return(opt_oops);
	      }
	      for (s7_pointer p1 = cdr(expr), sym = NULL; is_pair(p1); p1 = cdr(p1), args++) /* this only applies to or/and */
		if (is_pair(car(p1)))
		  {
		    pairs++;
		    if ((c_s_is_ok) &&
			((!is_h_safe_c_s(car(p1))) ||
			 ((sym) && (sym != cadar(p1)))))
		      c_s_is_ok = false;
		    else sym = (is_pair(cdar(p1))) ? cadar(p1) : sc->unspecified;
		  }

	      if ((c_s_is_ok) && (args == 2) && (pairs == 2))
		{
		  if (op == OP_OR)
		    {
		      set_opt3_sym(cdr(expr), cadadr(expr));
		      if ((is_symbol(caadr(expr))) && (symbol_type(caadr(expr)) > 0) && (is_defined_global(caadr(expr))) &&
			  ((is_symbol(caaddr(expr))) && (symbol_type(caaddr(expr)) > 0) && (is_defined_global(caaddr(expr)))))
			{
			  set_opt3_int(expr, symbol_type(caadr(expr)));
			  set_opt2_int(cdr(expr), symbol_type(caaddr(expr)));
			  set_safe_optimize_op(expr, OP_OR_S_TYPE_2);
			}
		      else set_safe_optimize_op(expr, OP_OR_S_2);
		    }
		  else
		    {
		      set_opt3_sym(cdr(expr), cadadr(expr));
		      set_safe_optimize_op(expr, OP_AND_S_2);
		    }
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}

	      for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
		set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));
	      if (op == OP_OR)
		{
		  if (args == 2)
		    set_safe_optimize_op(expr, OP_OR_2A);
		  else
		    {
		      if (args == 3)
			set_safe_optimize_op(expr, OP_OR_3A);
		      else set_safe_optimize_op(expr, OP_OR_N);
		    }
		  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		  return(opt_ok);
		}
	      if (args == 2)
		set_safe_optimize_op(expr, OP_AND_2A);
	      else set_safe_optimize_op(expr, (args == 3) ? OP_AND_3A : OP_AND_N);
	      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
	      return(opt_ok);
	    }
	  else
	    if (op == OP_BEGIN)
	      {
		s7_pointer p;
		if (!is_pair(cdr(expr))) {cleanup_big_symbol_set(sc, init_let_or_list, let_or_list); return(opt_bad);}
		for (p = cdr(expr); is_pair(p); p = cdr(p))
		  if (!is_fxable(sc, car(p)))
		    {
		      cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		      return(opt_bad);
		    }
		if (!is_null(p)) return(opt_oops);
		for (s7_pointer p1 = cdr(expr); is_pair(p1); p1 = cdr(p1))
		  set_fx_direct(p1, fx_choose(sc, p1, let_or_list, pair_symbol_is_safe));
		set_safe_optimize_op(expr, ((is_pair(cddr(expr))) && (is_null(cdddr(expr)))) ? OP_BEGIN_AA : OP_BEGIN_NA);
		cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
		return(opt_ok);
	      }}}   /* fully fxable lets don't happen much: even let-2a-a is scarcely used */
  cleanup_big_symbol_set(sc, init_let_or_list, let_or_list);
  return(opt_bad);
}

opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok)
{
  const s7_pointer head = car(expr), args = cdr(expr);
  const int32_t orig_hop = hop;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s, let_or_list: %s, hop: %d\n", __func__, __LINE__, display_truncated(expr), display(let_or_list), hop);
  set_checked(expr);

  if (is_symbol(head))
    {
      s7_pointer slot;
      if (is_syntactic_symbol(head))
	{
	  if (!is_pair(args))
	    return(opt_oops);
	  return(optimize_syntax(sc, expr, T_Syn(global_value(head)), hop, let_or_list, export_ok));
	}
      slot = find_uncomplicated_symbol(sc, head, let_or_list);     /* local vars (recursive calls too??) are considered complicated */
      if (is_slot(slot))
	{
	  const s7_pointer func = slot_value(slot);
	  if (is_syntax(func))                           /* not is_syntactic -- here we have the value */
	    return((is_pair(args)) ? optimize_syntax(sc, expr, func, hop, let_or_list, export_ok) : opt_oops);  /* e can be extended via set-cdr! here */

	  if (is_any_macro(func))
	    return(opt_bad);

	  /* we miss implicit indexing here because at this time, the data are not set */
	  if ((is_t_procedure(func)) ||                  /* t_procedure_p: c_funcs, closures, etc */
	      ((is_applicable(func)) &&
	       (is_safe_procedure(func))))               /* built-in applicable objects like vectors */
	    {
	      /* if (is_maybe_shadowed(head)) fprintf(stderr, "%d: is_maybe_shadowed: %s in %s\n", __LINE__, display(head), display(expr)); */
	      if ((hop != 0) &&
		  ((is_maybe_shadowed(head)) ||          /* for globals that are possibly clobbered at run-time (i.e. not yet) */
		   (((is_any_closure(func)) ||           /* see use-redef in s7test -- I'm not sure about this */
		     ((!is_global(head)) &&
		      ((!is_slot(global_slot(head))) ||
		       (global_value(head) != func)))) &&
		    (!is_immutable(head)) && /* list|apply-values -- can't depend on opt1 here because it might not be global, or might be redefined locally */
		    (!is_immutable_slot(slot)))))        /* (define-constant...) */
		{
		  /* (let () (define (f2 a) (+ a 1)) (define (f1 a) (f2 a)) (define (f2 a) (- a)) (f1 12))
		   * (let () (define (f2 a) (+ a 1)) (define (f1 a) (f2 a)) (define (f2 a) (- a 1)) (f1 12))
		   * and similar define* cases
		   */
		  hop = 0;
		  /* this is very tricky!  See s7test for some cases.  Basically, we need to protect a recursive call
		   *   of the current function being optimized from being confused with some previous definition
		   *   of the same name.  But method lists have global names so the global bit is off even though the
		   *   thing is actually a safe global.  But no closure can be considered safe in the hop sense --
		   *   even a global function might be redefined at any time, and previous uses of it in other functions
		   *   need to reflect its new value.
		   *   So, closures are always checked, but built-in functions are used as if never redefined until that redefinition.
		   * Syntax handling is already impure in s7, so the special handling of built-in functions doesn't
		   *   offend me much.  Consider each a sort of reader macro until someone redefines it -- previous
		   *   uses might not be affected because they might have been optimized away -- the result depends on the
		   *   current optimizer.
		   * Another case (from K Matheussen):
		   *   (define (call-func func arg1 arg2) (define (call) (func arg1 arg2)) (call)) (call-func + 1 2.5) (call-func - 5 2)
		   *   when we get here originally "func" is +, hop=1, but just checking for !is_defined_global(head) is
		   *   not good enough -- if we load mockery.scm, nothing is global!
		   * Yet another case (define (test-abs) (define (abs x) (+ x 1)) (format *stderr* "abs ~A~%" (abs -1)))
		   *   when optimize_syntax sees the (define abs ...), it inserts abs into e so that the caller's e is extended (set-cdr!)
		   *   so that find_uncomplicated_symbol above will be unhappy when we reach (abs -1) as the format arg.
		   *   This can be confused if lambda is redefined at some point, but...
		   */
		}
	      return(optimize_funcs(sc, expr, func, hop, orig_hop, let_or_list));
	    }}
      else
	if ((sc->undefined_identifier_warnings) &&
	    (slot == sc->undefined) &&           /* head is not in let_or_list or global */
	    (big_symbol_tag(head) == 0))         /*    and we haven't looked it up earlier */
	  {
	    const s7_pointer port = current_input_port(sc);
	    if ((is_input_port(port)) &&
		(port_file(port) != stdin) &&
		(!port_is_closed(port)) &&
		(port_filename(port)))
	      s7_warn(sc, 1024, "%s might be undefined (%s %u)\n", display(head), port_filename(port), port_line_number(port));
	    else s7_warn(sc, 1024, "; %s might be undefined\n", display(head));
	    set_big_symbol_tag(head, 1);        /* one warning is enough */
	  }

      /* head is a symbol but it's not a built-in procedure or a safe case = vector etc */
      {
	/* else maybe it's something like a let variable binding: (sqrtfreq (sqrt frequency)) */
	s7_pointer p;
	int32_t len = 0, pairs = 0, symbols = 0;

	for (p = args; is_pair(p); p = cdr(p), len++)
	  {
	    const s7_pointer arg = car(p);
	    if (is_pair(arg))
	      {
		pairs++;
		if ((!is_checked(arg)) &&
		    (optimize_expression(sc, arg, hop, let_or_list, false) == opt_oops))
		  return(opt_oops);
	      }
	    else
	      if (is_symbol(arg))
		symbols++;
	  }
	if ((is_null(p)) &&              /* (+ 1 . 2) */
	    (!is_optimized(expr)))
	  {
	    /* len=0 case is almost entirely arglists */
	    set_opt1_con(expr, sc->unused);
	    if (pairs == 0)
	      {
		if (len == 0)
		  {
		    /* hoping to catch object application here, as in readers in Snd */
		    set_unsafe_optimize_op(expr, OP_UNKNOWN);
		    return(opt_bad);
		  }
		if (len == 1)
		  {
		    if (!is_quote(sc, head)) /* !! quote can be redefined locally, unsetting the T_SYNTACTIC flag -- can this happen elsewhere? */
		      set_unsafe_optimize_op(expr, (is_normal_symbol(cadr(expr))) ? OP_UNKNOWN_S : OP_UNKNOWN_A);
		    fx_annotate_arg(sc, args, let_or_list); /* g->a later if closure */
		    return(opt_bad);
		  }
		if (len == 2)
		  {
		    set_unsafely_optimized(expr);
		    set_optimize_op(expr, OP_UNKNOWN_GG);
		    return(opt_bad);
		  }
		if (len >= 3)
		  {
		    if (len == symbols)
		      {
			set_unsafe_optimize_op(expr, OP_UNKNOWN_NS);
			set_opt3_arglen(args, len);
			return(opt_bad);
		      }
		    if (fx_count(sc, expr) == len)
		      {
			set_unsafe_optimize_op(expr, OP_UNKNOWN_NA);
			set_opt3_arglen(args, len);
			return(opt_bad);
		      }}}
	    else /* pairs != 0 */
	      {
		const s7_pointer arg1 = cadr(expr);
		if ((pairs == 1) && (len == 1))
		  {
		    if ((is_quote(sc, head)) &&
			(direct_memq(sc->quote_symbol, let_or_list)))
		      return(opt_oops);
		    if (is_fxable(sc, arg1))
		      {
			set_opt3_arglen(args, 1);
			fx_annotate_arg(sc, args, let_or_list);
			set_unsafe_optimize_op(expr, OP_UNKNOWN_A);
			return(opt_bad);
		      }}
		if (fx_count(sc, expr) == len)
		  {
		    set_unsafe_optimize_op(expr, (len == 1) ? OP_UNKNOWN_A : ((len == 2) ? OP_UNKNOWN_AA : OP_UNKNOWN_NA));
		    set_opt3_arglen(args, len);
		    if (len <= 2) fx_annotate_args(sc, args, let_or_list);
		    return(opt_bad);
		  }
		set_unsafe_optimize_op(expr, OP_UNKNOWN_NP);
		set_opt3_arglen(args, len);
		return(opt_bad);
	      }}}}
  else
    {
      /* car(expr) is not a symbol, but there might be interesting stuff here */
      /* (define (hi a) (case 1 ((1) (if (> a 2) a 2)))) */

      if ((head == sc->quote_function) && (is_pair(args))) /* very common */
	return(optimize_syntax(sc, expr, sc->quote_function, hop, let_or_list, export_ok));

      if (is_c_function(head)) /* (#_abs x) etc */
	return(optimize_funcs(sc, expr, head, /* (direct_memq(c_function_symbol(head), let_or_list)) ? 0 : */ 1, orig_hop, let_or_list));

      if (is_syntax(head))     /* (#_cond...) etc */
	{
	  if (!is_pair(args))
	    return(opt_oops);
	  return(optimize_syntax(sc, expr, head, orig_hop, let_or_list, export_ok));
	}
      if (is_any_macro(head))
	return(opt_bad);

      /* if car is a pair, we can't easily tell whether its value is (say) + or cond, so we need to catch this case and fixup fx settings */
      for (s7_pointer p = expr; is_pair(p); p = cdr(p))
	if (((is_symbol(car(p))) && (is_syntactic_symbol(car(p)))) ||
	    ((is_pair(car(p))) && (!is_checked(car(p))) &&
	     (optimize_expression(sc, car(p), hop, let_or_list, false) == opt_oops)))
	  return(opt_oops);
      /* here we get for example:
       *  ((if (not (let? p)) write write-to-vector) obj p) ; not uncomplicated/c-function [((if 3d fourth third) p) in index]
       *  ((if (symbol? (cadr f)) cadr (if (pair? (cadr f)) caadr not)) f) ; fx not symbol -- opif_a_aaq_a
       *  ((if (input-port? port) call-with-input-file call-with-output-file) port proc) ; not safe I guess
       */
    }
  return(opt_bad);
}

opt_t optimize(s7_scheme *sc, s7_pointer code, int32_t hop, s7_pointer let_or_list)
{
  s7_pointer expr;
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s, let_or_list: %s, hop: %d\n", __func__, __LINE__, display_truncated(code), display(let_or_list), hop);
  for (expr = code; (is_pair(expr)) && (!is_checked(expr)); expr = cdr(expr))
    {
      const s7_pointer obj = car(expr);
      set_checked(expr);
      if (is_pair(obj))
	{
	  if ((!is_checked(obj)) &&
	      (optimize_expression(sc, obj, hop, let_or_list, true) == opt_oops))
	    {
	      s7_pointer p;
	      for (p = cdr(expr); is_pair(p); p = cdr(p));
	      if (!is_null(p))
		syntax_error_nr(sc, "stray dot in function body: ~S", 30, code);
	      return(opt_oops);
	    }}
      else
	if (is_symbol(obj))
	  set_optimize_op(obj, (is_keyword(obj)) ? OP_CONSTANT : OP_SYMBOL);
	else set_optimize_op(obj, OP_CONSTANT);
    }
  if (!is_list(expr))
    syntax_error_nr(sc, "stray dot in function body: ~S", 30, code);
  return(opt_bad);
}

static body_t min_body(body_t b1, body_t b2) {return((b1 < b2) ? b1 : b2);}

static body_t form_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer form, bool at_end) /* called only from body_is_safe */
{
  const s7_pointer expr = car(form);
  body_t result = very_safe_body;

  if (is_symbol_and_syntactic(expr))
    {
      if (!is_pair(cdr(form))) return(unsafe_body);
      switch (symbol_syntax_op_checked(form))
	/* symbol_syntax_op(expr) here gets tangled in fx_annotation order problems! -- fix this?!?
	 *   it appears that safe bodies are marked unsafe because the opts are out-of-order?
	 */
	{
	case OP_OR: case OP_AND: case OP_BEGIN:	case OP_WITH_BAFFLE:
	  return(body_is_safe(sc, func, cdr(form), at_end));

	case OP_MACROEXPAND:
	  return(unsafe_body);

	case OP_QUOTE: case OP_QUOTE_UNCHECKED:
	  return(((!is_pair(cdr(form))) || (!is_null(cddr(form)))) ? unsafe_body : very_safe_body);  /* (quote . 1) or (quote 1 2) etc */

	case OP_IF:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      result = form_is_safe(sc, func, cadr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  if (is_pair(caddr(form)))
	    {
	      result = min_body(result, form_is_safe(sc, func, caddr(form), at_end));
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  if ((is_pair(cdddr(form))) &&
	      (is_pair(cadddr(form))))
	    return(min_body(result, form_is_safe(sc, func, cadddr(form), at_end)));
	  return(result);

	case OP_WHEN: case OP_UNLESS:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      result = form_is_safe(sc, func, cadr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  return(min_body(result, body_is_safe(sc, func, cddr(form), at_end)));

	case OP_COND:
	  {
	    bool follow = false;
	    s7_pointer clauses = cdr(form);
	    for (s7_pointer sp = form; is_pair(clauses); clauses = cdr(clauses))
	      {
		const s7_pointer clause = car(clauses);
		if (!is_pair(clause)) return(unsafe_body);
		if (is_pair(car(clause)))
		  {
		    result = min_body(result, form_is_safe(sc, func, car(clause), false));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (is_pair(cdr(clause)))
		  {
		    result = min_body(result, body_is_safe(sc, func, cdr(clause), at_end));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (follow) {sp = cdr(sp); if (clauses == sp) return(unsafe_body);}
		follow = (!follow);
	      }
	    return((is_null(clauses)) ? result : unsafe_body);
	  }

	case OP_CASE:
	  {
	    bool follow = false;
	    s7_pointer sp;
	    if (!is_pair(cddr(form))) return(unsafe_body);
	    if (is_pair(cadr(form)))
	      {
		result = form_is_safe(sc, func, cadr(form), false);
		if (result == unsafe_body) return(unsafe_body);
	      }
	    sp = cdr(form);
	    for (s7_pointer clauses = cdr(sp); is_pair(clauses); clauses = cdr(clauses))
	      {
		if (!is_pair(car(clauses))) return(unsafe_body);
		if (is_pair(cdar(clauses)))
		  {
		    result = min_body(result, body_is_safe(sc, func, cdar(clauses), at_end)); /* null cdar(p) ok here */
		    if (result == unsafe_body) return(unsafe_body);
		  }
		if (follow) {sp = cdr(sp); if (clauses == sp) return(unsafe_body);}
		follow = (!follow);
	      }
	    return(result);
	  }

	case OP_SET:
	  /* if we set func, we have to abandon the tail call scan: (let () (define (hi a) (let ((v (vector 1 2 3))) (set! hi v) (hi a))) (hi 1)) */
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (cadr(form) == func) return(unsafe_body);

	  /* car(form) is set!, cadr(form) is settee or obj, caddr(form) is val */
	  if (is_pair(caddr(form)))
	    {
	      result = form_is_safe(sc, func, caddr(form), false);
	      if (result == unsafe_body) return(unsafe_body);
	    }
	  return((is_pair(cadr(form))) ? min_body(result, form_is_safe(sc, func, cadr(form), false)) : result);
	  /* not OP_DEFINE even in simple cases (safe_closure assumes constant funclet) */

	case OP_WITH_LET:
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  return((is_pair(cadr(form))) ? unsafe_body : min_body(body_is_safe(sc, sc->F, cddr(form), at_end), safe_body));
	  /* shadowing can happen in with-let -- symbols are global so local_slots are shadowable */

	case OP_LET_TEMPORARILY:
	  if (!is_pair(cadr(form))) return(unsafe_body);
	  for (s7_pointer vars = cadr(form); is_pair(vars); vars = cdr(vars))
	    {
	      if ((!is_pair(car(vars))) ||
		  (!is_pair(cdar(vars))))
		return(unsafe_body);
	      if (is_pair(cadar(vars)))
		{
		  result = min_body(result, form_is_safe(sc, sc->F, cadar(vars), false));
		  if (result == unsafe_body) return(unsafe_body);
		}}
	  return(min_body(result, body_is_safe(sc, sc->F, cddr(form), at_end)));

	  /* in the name binders, we first have to check that "func" actually is the same thing as the caller's func */
	case OP_LET: case OP_LET_STAR: case OP_LETREC: case OP_LETREC_STAR:
	  {
	    bool follow = false;
	    s7_pointer let_name, vars = cadr(form), body = cddr(form);
	    if (is_symbol(vars))
	      {
		if (!is_pair(body)) return(unsafe_body);        /* (let name . res) */
		if (vars == func) return(unsafe_body);          /* named let shadows caller */
		let_name = vars;
		vars = caddr(form);
		body = cdddr(form);
		if (is_symbol(func))
		  add_symbol_to_small_symbol_set(sc, func);
	      }
	    else let_name = func;

	    for (s7_pointer sp = NULL; is_pair(vars); vars = cdr(vars))
	      {
		const s7_pointer let_var = car(vars);
		s7_pointer var_name;
		if ((!is_pair(let_var)) ||
		    (!is_pair(cdr(let_var))))
		  return(unsafe_body);
		var_name = car(let_var);
		if ((!is_symbol(var_name)) ||
		    (var_name == let_name) || /* let var shadows caller */
		    (var_name == func))
		  return(unsafe_body);
		add_symbol_to_small_symbol_set(sc, var_name);

		if (is_pair(cadr(let_var)))
		  {
		    result = min_body(result, form_is_safe(sc, let_name, cadr(let_var), false));
		    if (result == unsafe_body) return(unsafe_body);
		  }
		follow = (!follow);
		if (follow)
		  {
		    if (!sp)
		      sp = vars;
		    else
		      {
			sp = cdr(sp);
			if (vars == sp) return(unsafe_body);
		      }}}
	    return(min_body(result, body_is_safe(sc, let_name, body, (let_name != func) || at_end)));
	  }

	case OP_DO:	  /* (do (...) (...) ...) */
	  if (!is_pair(cddr(form))) return(unsafe_body);
	  if (is_pair(cadr(form)))
	    {
	      s7_pointer vars = cadr(form);
	      s7_pointer slow_vars = vars;
	      for (bool follow = false; is_pair(vars); vars = cdr(vars))
		{
		  const s7_pointer do_var = car(vars);
		  if ((!is_pair(do_var)) ||
		      (!is_pair(cdr(do_var))) ||   /* (do ((a . 1) (b . 2)) ...) */
		      (car(do_var) == func) ||
		      (!is_symbol(car(do_var))))
		    return(unsafe_body);

		  add_symbol_to_small_symbol_set(sc, car(do_var));

		  if (is_pair(cadr(do_var)))
		    result = min_body(result, form_is_safe(sc, func, cadr(do_var), false));
		  if ((is_pair(cddr(do_var))) && (is_pair(caddr(do_var))))
		    result = min_body(result, form_is_safe(sc, func, caddr(do_var), false));
		  if (result == unsafe_body)
		    return(unsafe_body);
		  if (slow_vars != vars)
		    {
		      if (follow) {slow_vars = cdr(slow_vars); if (vars == slow_vars) return(unsafe_body);}
		      follow = (!follow);
		    }}}
	  if (is_pair(caddr(form)))
	    result = min_body(result, body_is_safe(sc, func, caddr(form), at_end));
	  return(min_body(result, body_is_safe(sc, func, cdddr(form), false)));

	  /* define and friends are not safe: (define (a) (define b 3)...) tries to put b in the current let,
	   *   but in a safe func, that's a constant.  See s7test L 1865 for an example.
	   */
	default:
	  /* OP_LAMBDA is major case here */
	  /* try to catch weird cases like:
	   * (let () (define (hi1 a) (define (hi1 b) (+ b 1)) (hi1 a)) (hi1 1))
	   * (let () (define (hi1 a) (define (ho1 b) b) (define (hi1 b) (+ b 1)) (hi1 a)) (hi1 1))
	   */
	  return(unsafe_body);
	}}
  else /* car(form) is not syntactic */
    {
      if (expr == func) /* try to catch tail call, expr is car(form) */
	{
	  bool follow = false;
	  s7_pointer slow_form = form, p;
	  sc->got_rec = true; /* (walk (car tree)) lint and almost all others in s7test */
	  set_rec_tc_args(sc, proper_list_length(cdr(form)));
	  if (!at_end) {result = recur_body; sc->not_tc = true;}
	  for (p = cdr(form); is_pair(p); p = cdr(p))
	    {
	      if (is_pair(car(p)))
		{
		  if (caar(p) == func)    /* func called as arg, so not tail call */
		    {
		      sc->not_tc = true;
		      result = recur_body;
		    }
		  result = min_body(result, form_is_safe(sc, func, car(p), false));
		  if (result == unsafe_body) return(unsafe_body);
		}
	      else
		if (car(p) == func) /* func itself as arg */
		  return(unsafe_body);

	      if (follow) {slow_form = cdr(slow_form); if (p == slow_form) return(unsafe_body);}
	      follow = (!follow);
	    }
	  if ((at_end) && (!sc->not_tc) && (is_null(p))) /* tail call, so safe */
	    {
	      sc->got_tc = true;
	      set_rec_tc_args(sc, proper_list_length(cdr(form)));
	      return(result);
	    }
	  if (result != unsafe_body) result = recur_body;
	  return(result);
	}
      if (is_symbol(expr)) /* expr=car(form) */
	{
	  s7_pointer head_f, f_slot;
	  bool c_safe;

	  if (symbol_is_in_small_symbol_set(sc, expr)) return(unsafe_body);
	  if ((is_slot(global_slot(expr))) && (is_syntax(global_value(expr))))
	    return(unsafe_body); /* syntax hidden behind some other name */

	  f_slot = s7_slot(sc, expr);
	  if (!is_slot(f_slot)) return(unsafe_body);

	  head_f = slot_value(f_slot);
	  if (is_c_function(head_f))
	    {
	      if ((expr == sc->apply_symbol) && (is_pair(cdr(form))) && (is_symbol(cadr(form)))) /* (apply <safe_c_function> ...) */
		{
		  s7_pointer apply_f = lookup_unexamined(sc, cadr(form)); /* "unexamined" to skip unbound_variable */
		  c_safe = ((apply_f) && /* (apply_f != sc->undefined) && */
			    ((is_safe_c_function(apply_f)) ||
			     ((is_closure(apply_f)) && (is_very_safe_closure(apply_f)))));
		}
	      else c_safe = (is_safe_or_scope_safe_procedure(head_f));
	    }
	  else c_safe = false;

	  result = ((is_simple_sequence(head_f)) || /* was is_sequence? */
		    ((is_closure(head_f)) && (is_very_safe_closure(head_f))) ||
		    ((c_safe) && ((is_immutable_slot(f_slot)) || (is_defined_global(expr))))) ? very_safe_body : safe_body;

	  if ((c_safe) ||
	      ((is_any_closure(head_f)) && (is_safe_closure(head_f))) ||
	      (is_simple_sequence(head_f)))  /* was is_sequence? */
	    {
	      bool follow = false;
	      s7_pointer slow_form = form, p = cdr(form);
	      for (; is_pair(p); p = cdr(p))
		{
		  if (is_unquoted_pair(sc, car(p)))
		    {
		      if (caar(p) == func)
			{
			  sc->got_rec = true; /* (+ 1 (recur (- x 1))) t123 (and others) */
			  set_rec_tc_args(sc, proper_list_length(cdar(p)));
			  return(recur_body);
			}
		      if ((is_c_function(head_f)) && (is_scope_safe(head_f)) &&
			  (caar(p) == sc->lambda_symbol))
			{
			  s7_pointer argp, lbody;
			  body_t lresult;

			  if (!is_pair(cdar(p))) /* (lambda . /) */
			    return(unsafe_body);
			  argp = cadar(p);
			  lbody = cddar(p);
			  for (s7_pointer q = argp; is_pair(q); q = cdr(q))
			    {
			      if (!is_symbol(car(q)))
				return(unsafe_body);
			      add_symbol_to_small_symbol_set(sc, car(q));
			    }
			  lresult = body_is_safe(sc, func, lbody, false);
			  result = min_body(result, lresult);
			}
		      else result = min_body(result, form_is_safe(sc, func, car(p), false));
		      if (result == unsafe_body) return(unsafe_body);
		    }
		  else
		    if (car(p) == func)          /* the current function passed as an argument to something */
		      return(unsafe_body);

		  if (follow) {slow_form = cdr(slow_form); if (p == slow_form) return(unsafe_body);}
		  follow = (!follow);
		}
	      return((is_null(p)) ? result : unsafe_body);
	    }
	  if ((is_safe_quote(sc, expr)) &&
	      (is_proper_list_1(sc, cdr(form))))
	    return(result);

	  if (expr == sc->values_symbol)      /* (values) is safe, as is (values x) if x is: (values (define...)) */
	    {
	      if (is_null(cdr(form))) return(result);
	      if ((is_pair(cdr(form))) && (is_null(cddr(form))))
		return((is_pair(cadr(form))) ? min_body(result, form_is_safe(sc, func, cadr(form), false)) : result);
	    }}
      else
	if (expr == sc->quote_function)
	  return(((!is_pair(cdr(form))) || (!is_null(cddr(form)))) ? unsafe_body : very_safe_body);  /* (#_quote . 1) or (#_quote 1 2) etc */

      return(unsafe_body); /* not recur_body here if at_end -- possible defines in body etc */
    }
  return(result);
}

body_t body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end)
{
  bool follow = false;
  s7_pointer forms = body;
  body_t result = very_safe_body;
  for (s7_pointer slow_body = body; is_pair(forms); forms = cdr(forms))
    {
      if (is_pair(car(forms)))
	{
	  result = min_body(result, form_is_safe(sc, func, car(forms), (at_end) && (is_null(cdr(forms)))));
	  if (result == unsafe_body) return(unsafe_body);
	}
      if (forms != body) /* checking for cycles -- this can happen (t101-1.scm) */
	{
	  if (follow) {slow_body = cdr(slow_body); if (forms == slow_body) return(unsafe_body);}
	  follow = (!follow);
	}}
  return((is_null(forms)) ? result : unsafe_body);
}

body_t wrapped_body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end)
{
  body_t result;
  begin_small_symbol_set(sc);
  result = body_is_safe(sc, func, body, at_end);
  end_small_symbol_set(sc);
  return(result);
}

static void mark_fx_treeable(s7_scheme *sc, s7_pointer body)
{ /* it is possible to encounter a cyclic body here -- need s7test example! */
  if (is_pair(body)) /* slightly faster than the other way of writing this, checking treeable (to catch cyclic trees) slows us down by a lot! */
    {
      if ((S7_DEBUGGING) && (s7_list_length(sc, body) == 0)) {fprintf(stderr, "body: %s\n", display(body)); abort();}
      if (is_pair(car(body)))
	{
	  set_is_fx_treeable(body);
	  mark_fx_treeable(sc, car(body));
	}
      mark_fx_treeable(sc, cdr(body));
    }
}

bool let_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool is_proper_list_2(s7_scheme *sc, s7_pointer p);
static bool tail_let_no_env_obs(s7_scheme *sc, s7_pointer t)
{
  for (s7_pointer p = t; is_pair(p); p = cdr(p))
    if (tail_let_no_env_obs(sc, car(p)))
      return(true);
  if (is_symbol(t))
    return((t == sc->curlet_symbol) || (t == sc->funclet_symbol) || (t == sc->with_let_symbol) ||
	   (t == sc->call_cc_symbol) || (t == sc->call_with_exit_symbol) || (t == sc->apply_symbol));
  return(false);
}

void optimize_lambda(s7_scheme *sc, bool unstarred_lambda, s7_pointer func, s7_pointer pars, s7_pointer body)
{                                                                 /* func is either sc->unused or a symbol */
  const s7_int len = s7_list_length(sc, body);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s %s\n", __func__, __LINE__, display(func), display(pars), display_truncated(body));
  if (len < 0)                /* (define (hi) 1 . 2) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "~A: function body messed up, ~A", 31),
			 (unstarred_lambda) ? sc->lambda_symbol : sc->lambda_star_symbol,
			 sc->code));
  if (len > 0)  /* i.e. not circular */
    {
      body_t result;
      s7_pointer p, lst, cleared_pars;

      begin_small_symbol_set(sc);
      for (p = pars; is_pair(p); p = cdr(p))
	add_symbol_to_small_symbol_set(sc, (is_symbol(car(p))) ? car(p) : caar(p));
      if (!is_null(p))
	add_symbol_to_small_symbol_set(sc, p);
      sc->got_tc = false;
      sc->not_tc = false;
      sc->got_rec = false;
      sc->rec_tc_args = -1;
      /* I think cyclic code has already been caught in check_lambda et al */
      result = ((is_symbol(func)) && (symbol_is_in_small_symbol_set(sc, func))) ? unsafe_body : body_is_safe(sc, func, body, true);  /* (define (f f)...) */
      end_small_symbol_set(sc);

      /* if the body is safe, we can optimize the calling sequence */
      if (!unstarred_lambda)
	{
	  bool happy = true;
	  /* check default vals -- if none is an expression or symbol, set simple args */
	  for (s7_pointer p1 = pars; is_pair(p1); p1 = cdr(p1))
	    {
	      const s7_pointer par = car(p1);
	      if ((is_pair(par)) &&                /* has default value */
		  (is_pair(cdr(par))) &&           /*   is not a ridiculous improper list */
		  ((is_symbol(cadr(par))) ||       /*   if default value might involve eval in any way, it isn't simple */
		   (is_unquoted_pair(sc, cadr(par))))) /*   pair as default only ok if it is (quote ...) */
		{
		  happy = false;
		  if ((result > unsafe_body) &&
		      (tree_has_definer_or_binder(sc, cadr(par)))) /* if the default has a definer, body is not safe (funclet is not stable) */
		    result = unsafe_body;
		  break;
		}}
	  if (happy)
	    lambda_set_simple_defaults(body);
	}
      if (result >= safe_body) /* not recur_body here (need new let for cons-r in s7test) */
	{
	  set_safe_closure_body(body);
	  if (result == very_safe_body)
	    set_very_safe_closure_body(body);
	}
      if (is_symbol(func))
	{
	  lst = list_1(sc, add_symbol_to_big_symbol_set(sc, func));
	  sc->temp1 = lst;
	}
      else lst = sc->nil;

      if (optimize(sc, body, 1, cleared_pars = collect_parameters(sc, pars, lst)) == opt_oops)
	clear_all_optimizations(sc, body);
      else
	if (result >= recur_body)
	  {
	    int32_t npars;
	    mark_fx_treeable(sc, body);
	    if ((!unstarred_lambda) && (is_pair(cleared_pars)))
	      {
		cleared_pars = proper_list_reverse_in_place(sc, cleared_pars);
		/* we need pars in decl order below, else (e.g.) fx_o out-of-date because pars does not represent lambda pars (as in its let) */
		if (car(cleared_pars) == func) cleared_pars = cdr(cleared_pars);
	      }
	    else cleared_pars = pars;
	    for (npars = 0, p = pars; (is_pair(p)) && (!is_symbol_and_keyword(car(p))); npars++, p = cdr(p)); /* npars should not include a dotted (rest) arg */
	    if ((is_null(p)) &&
		(npars > 0))
	      {
		fx_annotate_args(sc, body, cleared_pars); /* almost useless -- we need a recursive traversal here but that collides with check_if et al */
		fx_tree(sc, body, /* this usually costs more than it saves! */
			car(cleared_pars),
			(npars > 1) ? cadr(cleared_pars) : NULL,
			(npars > 2) ? caddr(cleared_pars) : NULL,
			npars > 3);
	      }
	    if (((unstarred_lambda) || ((is_null(p)) && (npars == sc->rec_tc_args))) &&
		(is_null(cdr(body))))
	      { /* (if <a> #t|#f...) happens only rarely */
		if (sc->got_tc)
		  {
		    if (check_tc(sc, func, npars, cleared_pars, car(body)))
		      set_safe_closure_body(body);	      /* (very_)safe_closure set above if > recur_body */
		    /* if not check_tc, car(body) is either not a tc op or it is not optimized so that is_fxable will return false */
		  }
		if ((sc->got_rec) &&
		    (!is_tc_op(optimize_op(car(body)))) &&
		    (check_recur(sc, func, npars, cleared_pars, car(body))))
		  set_safe_closure_body(body);
	      }}
      if ((result >= safe_body) && (is_pair(body)) && (is_null(cdr(body))))
	{
	  const s7_pointer form = car(body);
	  if (is_pair(form) && (car(form) == sc->let_symbol))
	    {
	      const s7_pointer vars = cadr(form);
	      if (is_proper_list_1(sc, vars) && is_pair(car(vars)) && is_proper_list_2(sc, car(vars)) &&
		  is_pair(cddr(form)) && is_null(cdddr(form)) && (!tail_let_no_env_obs(sc, form)))
		{
		  const s7_pointer binding = car(vars);
		  const s7_pointer sym = car(binding);
		  bool is_par = false;
		  for (s7_pointer pp = pars; is_pair(pp); pp = cdr(pp))
		    if (is_pair(pp) && (car(pp) == sym)) { is_par = true; break; }
		  if (is_par)
		    {
		      s7_function f_init = fx_choose(sc, cdr(binding), sc->curlet, let_symbol_is_safe);
		      if (f_init)
			{
			  set_fx_direct(cdr(binding), f_init);
			  pair_set_syntax_op(form, OP_LET_FUNCLET_TAIL_A);
			  set_opt2_pair(cdr(form), binding);
			}
		    }
		}
	    }
	}
      clear_big_symbol_set(sc);
      if (is_symbol(func)) sc->temp1 = sc->unused;
      sc->got_tc = false;
      sc->not_tc = false;
      sc->got_rec = false;
    }
}
