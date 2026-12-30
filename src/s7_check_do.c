#include "s7_internal.h"
#include "s7_check_do.h"
#include "s7_internal_helpers.h"
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok);
s7_pointer add_symbol_to_big_symbol_set(s7_scheme *sc, s7_pointer sym);
bool do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set);
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)
#include "s7_fx.h"
#include "s7_safe.h"
#include "s7_let_core.h"
#include "s7_fx_tree.h"
#include "s7_gc.h"
#include "s7_fx_choose.h"
#include "s7_optimizer_internal.h"
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) s7i_add_symbol_to_small_symbol_set(Sc, Sym)
#undef begin_small_symbol_set
#define begin_small_symbol_set(Sc) s7i_begin_small_symbol_set(Sc)
#undef end_small_symbol_set
#define end_small_symbol_set(Sc) s7i_end_small_symbol_set(Sc)
#undef symbol_is_in_small_symbol_set
#define symbol_is_in_small_symbol_set(Sc, Sym) s7i_symbol_is_in_small_symbol_set(Sc, Sym)









s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok);
void fx_tree(s7_scheme *sc, s7_pointer tree, s7_pointer var1, s7_pointer var2, s7_pointer var3, bool more_vars);
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define stack_top_code(Sc)           (Sc->stack_end[-4])
bool do_passes_safety_check(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer step_vars, bool *has_set);
bool fx_tree_in(s7_scheme *sc, const s7_pointer tree, const s7_pointer var1, const s7_pointer var2, const s7_pointer var3, bool more_vars);
#define DO_PRINT 0
bool let_symbol_is_safe_or_listed(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
s7_pointer fx_num_eq_si(s7_scheme *sc, s7_pointer arg);
bool let_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);

bool tree_match(s7_pointer tree)
{
  if (is_symbol(tree))
    return(is_matched_symbol(tree));
  return((is_pair(tree)) &&
	 ((tree_match(car(tree))) || (tree_match(cdr(tree)))));
}

bool preserves_type(s7_scheme *sc, uint32_t ctype)
{
  return((ctype == sc->add_class) ||
	 (ctype == sc->subtract_class) ||
	 (ctype == sc->multiply_class));
}

s7_pointer simple_stepper(s7_scheme *sc, s7_pointer var)
{
  if ((is_proper_list_3(sc, var)) &&
      (is_fxable(sc, cadr(var))))
    {
      const s7_pointer step_expr = caddr(var);
      if ((is_optimized(step_expr)) &&
	  (((optimize_op(step_expr) == HOP_SAFE_C_SC) && (car(var) == cadr(step_expr))) ||
	   ((is_h_safe_c_nc(step_expr)) &&       /* replace with is_fxable? */
	    (is_pair(cdr(step_expr))) &&         /* ((v 0 (+))) */
	    (car(var) == cadr(step_expr)) &&
	    ((opt1_cfunc(step_expr) == sc->add_x1) || (opt1_cfunc(step_expr) == sc->subtract_x1))) ||
	   ((optimize_op(step_expr) == HOP_SAFE_C_CS) && (car(var) == caddr(step_expr)))))
	return(step_expr);
    }
  return(NULL);
}

bool is_simple_end(s7_scheme *sc, s7_pointer end)
{
  return((is_optimized(end)) &&
	 (is_safe_c_op(optimize_op(end))) &&
	 (is_pair(cddr(end))) &&      /* end: (zero? n) */
	 (cadr(end) != caddr(end)) &&
	 ((opt1_cfunc(end) == sc->num_eq_xi) ||
	  (optimize_op(end) == HOP_SAFE_C_SS) || (optimize_op(end) == HOP_SAFE_C_SC)));
}

s7_pointer fxify_step_exprs(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer vars = car(code);
  const s7_pointer pre_var_list = cons(sc, sc->nil, sc->nil);
  gc_protect_via_stack(sc, pre_var_list);

  /* clear_big_symbol_set(sc); */ /* an experiment -- slightly slower than pre_var_list? */
  for (s7_pointer p = vars, var_list = NULL; is_pair(p); p = cdr(p))
    {
      s7_function callee = NULL;
      s7_pointer expr = cdar(p);    /* init */
      /* add_symbol_to_big_symbol_set(sc, caar(p)); */
      if (is_pair(expr))
	{
	  callee = fx_choose(sc, expr, sc->nil, do_symbol_is_safe); /* not vars -- they aren't defined yet */
	  if (callee) set_fx(expr, callee);
	}
      expr = cdr(expr); /* cddar(p): step */
      if (is_pair(expr))
	{
	  if ((is_pair(car(expr))) &&
	      (!is_checked(car(expr))))
	    {
	      if (!var_list)
		{
		  begin_temp(sc->y, sc->nil);
		  for (var_list = vars; is_pair(var_list); var_list = cdr(var_list)) sc->y = cons(sc, caar(var_list), sc->y);
		  var_list = sc->y; /* only valid in step exprs, not in inits; also all vars are valid at any point in step exprs */
		  end_temp(sc->y);
		  set_cdr(pre_var_list, var_list); /* we'll put each current var at top of this list to speed up the most likely search (arg_findable -> pair_symbol_is_safe) */
		}
	      set_car(pre_var_list, caar(p)); /* caar(p) == current var, highly likely it's in the step expr */
	      optimize_expression(sc, car(expr), 0, pre_var_list, false);
	    }
	  callee = fx_choose(sc, expr, vars, do_symbol_is_safe);  /* fx_proc can be nil! */
	  if (callee) set_fx(expr, callee);
	}}
  unstack_gc_protect(sc);
  /* clear_big_symbol_set(sc); */

  if ((is_pair(cdr(code))) &&
      (is_pair(cadr(code))))
    {
      s7_pointer result = cdadr(code);
      if ((is_pair(result)) &&
	  (is_fxable(sc, car(result))))
	set_fx_direct(result, fx_choose(sc, result, vars, do_symbol_is_safe));
    }
  if (DO_PRINT) fprintf(stderr, "  op: %s\n", op_names[optimize_op(sc->code)]);
  return(code);
}

bool do_vector_has_definer(s7_pointer vec)
{
  s7_pointer *els = vector_elements(vec);
  for (s7_int i = 0, len = vector_length(vec); i < len; i++)
    if ((is_pair(els[i])) &&
	(is_symbol(car(els[i]))) &&
	(is_definer(car(els[i])))) /* this is a desperate kludge */
      return(true);
  return(false);
}

static /* inline */ bool do_tree_has_definer(s7_scheme *sc, s7_pointer tree)
{
  /* we can't be very fancy here because quote gloms up everything: (cond '(define x 0) ...) etc, and the tree here can
   *   be arbitrarily messed up, and we need to be reasonably fast.  So we accept some false positives: (case ((define)...)...) or '(define...)
   * but what about ((f...)...) where (f...) returns a macro that defines something? Or (for-each or ...) where for-each and or might be
   * obfuscated and the args might contain a definer?
   */
#if CYCLE_DEBUGGING
  char x;
  if (!base) base = &x;
  else
    {
      if (&x > base) base = &x;
      else
	{
	  if ((!min_char) || (&x < min_char))
	    {
	      min_char = &x;
	      if ((base - min_char) > 10000)
		{
		  fprintf(stderr, "infinite recursion? %s\n", display(tree));
		  abort();
		}}}}
#endif
  s7_int i = 0;
  for (s7_pointer p = tree; is_pair(p); p = cdr(p), i++)
    {
      s7_pointer pp = car(p);
      if (is_symbol(pp))
	{
	  if (is_definer(pp))
	    {
	      if (pp == sc->apply_symbol)
		{
		  s7_pointer val;
		  if ((!is_pair(cdr(p))) || (!is_symbol(cadr(p)))) return(true);
		  val = lookup_unexamined(sc, cadr(p));
		  if ((!val) || (!is_c_function(val))) return(true);
		}
	      else return(true);
	    }}
      else
	if (is_pair(pp))
	  {
	    if (do_tree_has_definer(sc, pp))
	      return(true);
	  }
	else
	  if ((is_applicable(pp)) &&
	      (((is_t_vector(pp)) && (do_vector_has_definer(pp))) ||
	       ((is_c_function(pp)) && (is_func_definer(pp))) ||
	       ((is_syntax(pp)) && (is_syntax_definer(pp)))))
	    return(true);
    }
  return(false);
}

void check_do_for_obvious_errors(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer code = cdr(form);

  if ((!is_pair(code)) ||                             /* (do . 1) */
      ((!is_pair(car(code))) &&                       /* (do 123) */
       (is_not_null(car(code)))))                     /* (do () ...) is ok */
    syntax_error_nr(sc, "do: variable list is not a list: ~S", 35, form);

  if (!is_pair(cdr(code)))                            /* (do () . 1) */
    syntax_error_nr(sc, "do body is messed up: ~A", 24, form);

  if ((!is_pair(cadr(code))) &&                       /* (do ((i 0)) 123) */
      (is_not_null(cadr(code))))                      /* no end-test? */
    syntax_error_nr(sc, "do: end-test and end-value list is not a list: ~A", 49, form);

  if (is_pair(car(code)))
    {
      s7_pointer vars;
      begin_small_symbol_set(sc);
      for (vars = car(code); is_pair(vars); vars = cdr(vars))
	{
	  const s7_pointer var = car(vars);
	  if (!is_pair(var))                            /* (do (4) (= 3)) */
	    syntax_error_nr(sc, "do: variable name missing? ~A", 29, form);

	  if (!is_symbol(car(var)))                     /* (do ((3 2)) ()) */
	    syntax_error_nr(sc, "do step variable: ~S is not a symbol?", 37, var);

	  if (is_constant_symbol(sc, car(var)))         /* (do ((pi 3 (+ pi 1))) ((= pi 4)) pi) */
	    syntax_error_nr(sc, "do step variable: ~S is immutable", 33, var);

	  if (!is_pair(cdr(var)))
	    syntax_error_nr(sc, "do: step variable has no initial value: ~A", 42, vars);
	  if (!is_pair(cddr(var)))
	    {
	      if (is_not_null(cddr(var)))               /* (do ((i 0 . 1)) ...) */
		syntax_error_nr(sc, "do: step variable info is an improper list?: ~A", 47, vars);
	    }
	  else
	    if (is_not_null(cdddr(var)))                /* (do ((i 0 1 (+ i 1))) ...) */
	      syntax_error_nr(sc, "do: step variable info has extra stuff after the increment: ~A", 62, vars);
	  set_local(car(var));

	  if (symbol_is_in_small_symbol_set(sc, car(var))) /* (do ((i 0 (+ i 1)) (i 2))...) */
	    syntax_error_nr(sc, "duplicate identifier in do: ~A", 30, vars);
	  add_symbol_to_small_symbol_set(sc, car(var));
	}
      if (is_not_null(vars))                             /* (do ((i 0 i) . 1) ((= i 1))) */
	syntax_error_nr(sc, "do: list of variables is improper: ~A", 37, form);
      end_small_symbol_set(sc);
    }
  if (is_pair(cadr(code)))
    {
      s7_pointer p;
      for (p = cadr(code); is_pair(p); p = cdr(p));
      if (is_not_null(p))                                /* (do ((i 0 (+ i 1))) ((= i 2) . 3) */
	syntax_error_nr(sc, "stray dot in do end section? ~A", 31, form);
    }
  {
    s7_pointer p;
    for (p = cddr(code); is_pair(p); p = cdr(p));        /* body */
    if (is_not_null(p))
      syntax_error_nr(sc, "stray dot in do body? ~A", 24, form);
  }
}

s7_pointer do_end_bad(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer code = cdr(form);
  if (is_null(cddr(code)))
    {
      /* no body, end not fxable (if eval car(end) might be unopt) */
      for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))  /* gather var names */
	{
	  s7_pointer var = car(vars);
	  if (is_pair(cddr(var)))                  /* if no step expr it's safe in other step exprs 16-Apr-19 */
	    set_match_symbol(car(var));
	}
      for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))  /* look for stuff like (do ((i 0 j) (j 0 (+ j 1))) ((= j 3) i)) */
	{
	  s7_pointer var = car(vars);
	  s7_pointer val = cddr(var);
	  if (is_pair(val))
	    {
	      clear_match_symbol(car(var));        /* ignore current var */
	      if (tree_match(car(val)))
		{
		  for (s7_pointer q = car(code); is_pair(q); q = cdr(q))
		    clear_match_symbol(caar(q));
		  if (DO_PRINT) fprintf(stderr, "  %s[%d]: bad stepper %s\n", __func__, __LINE__, display(code));
		  return(code);
		}}
	  set_match_symbol(car(var));
	}
      {
	s7_pointer vars;
	for (vars = car(code); is_pair(vars); vars = cdr(vars))  /* clear var names */
	  clear_match_symbol(caar(vars));
	if (is_null(vars))
	  {
	    if ((is_null(cadr(code))) && /* (do () ()) or (do (fxable vars) ()) */
		(is_null(cddr(code))))
	      {
		if (sc->safety > no_safety)
		  s7_warn(sc, 256, "%s: infinite do loop: %s\n", __func__, display(form));
		if (DO_PRINT) fprintf(stderr, "  %s[%d]: infinite loop %s\n", __func__, __LINE__, display(form));
		return(code);
	      }
	    fxify_step_exprs(sc, code);
	    for (s7_pointer vars1 = car(code); is_pair(vars1); vars1 = cdr(vars1))
	      {
		s7_pointer var = car(vars1);
		if ((!has_fx(cdr(var))) ||
		    ((is_pair(cddr(var))) && (!has_fx(cddr(var)))))
		  {
		    if (DO_PRINT) fprintf(stderr, "  %s[%d]: bad stepper %s\n", __func__, __LINE__, display(code));
		    return(code);
		  }}
	    pair_set_syntax_op(form, OP_DO_NO_BODY_NA_VARS);
	    if (DO_PRINT) fprintf(stderr, "  %s[%d]: ok %s %s\n", __func__, __LINE__, display(form), op_names[optimize_op(form)]);
	    return(sc->nil);
	  }}}
  return(fxify_step_exprs(sc, code));
}

s7_pointer check_do(s7_scheme *sc)
{
  /* returns nil if optimizable, code if not(?) */
  const s7_pointer form = sc->code;
  s7_pointer body, end, vars, code;

  check_do_for_obvious_errors(sc, form);
  pair_set_syntax_op(form, OP_DO_UNCHECKED);
  code = cdr(form); /* ok here, since check_do_for_obvious_errors will call error_nr otherwise */
  end = cadr(code);

  if ((!is_pair(end)) || (!is_fxable(sc, car(end))))
    {
      if (DO_PRINT) fprintf(stderr, "%s[%d]: return do_end_bad for %s\n", __func__, __LINE__, display(form));
      return(do_end_bad(sc, form)); /* can return code (not sc->nil) */
    }
  /* sc->curlet is the outer environment, local vars are in the big_symbol_set via check_do_for_obvious_errors(???), and it's only needed for fx_unsafe_s */
  set_fx_direct(end, fx_choose(sc, end, sc->curlet, let_symbol_is_safe_or_listed));
  if ((is_pair(cdr(end))) &&
      (is_fxable(sc, cadr(end))))
    set_fx_direct(cdr(end), fx_choose(sc, cdr(end), sc->curlet, let_symbol_is_safe_or_listed));

  vars = car(code);
  if (is_null(vars))
    {
      pair_set_syntax_op(form, OP_DO_NO_VARS);
      if (is_fx_treeable(end))
	{
	  if ((is_pair(car(end))) && /* this code is repeated below */
	      (has_fx(end)) &&
	      (!is_syntax(caar(end))) &&
	      (!((is_symbol(caar(end))) && (is_definer_or_binder(caar(end))))))
	    {
	      s7_pointer v1 = NULL, v2 = NULL, v3 = NULL;
	      bool more_vs = false;
	      if (curlet_has_slots(sc)) /* outer vars */
		{
		  s7_pointer slot = let_slots(sc->curlet);
		  v1 = slot_symbol(slot);
		  slot = next_slot(slot);
		  if (is_not_slot_end(slot))
		    {
		      v2 = slot_symbol(slot);
		      slot = next_slot(slot);
		      if (is_not_slot_end(slot))
			{
			  v3 = slot_symbol(slot);
			  more_vs = is_not_slot_end(next_slot(slot));
			}}}
	      if (v1) fx_tree_outer(sc, end, v1, v2, v3, more_vs);
	    }}
      if (DO_PRINT) fprintf(stderr, "%s[%d]: optimizable %s\n", __func__, __LINE__, display(form));
      return(sc->nil);
    }

  if ((sc->safety > no_safety) && (tree_is_cyclic(sc, form)))
    {
      if (DO_PRINT) fprintf(stderr, "%s[%d]: bad: cyclic for %s\n", __func__, __LINE__, display(form));
      return(form);
    }
  if (do_tree_has_definer(sc, form))         /* we don't want definers in body, vars, or end test */
    {
      if (DO_PRINT) fprintf(stderr, "%s[%d]: return fxify_step_exprs for %s\n", __func__, __LINE__, display(form));
      return(fxify_step_exprs(sc, code));
    }

  body = cddr(code);
  if ((is_pair(end)) && (is_pair(car(end))) &&   /* end test is a pair */
      (is_pair(vars)) && (is_null(cdr(vars))) && /* one stepper */
      (is_pair(body)) && (is_pair(car(body))) && /* body is normal-looking */
      ((is_symbol(caar(body))) || (is_safe_c_function(caar(body)))))
    {
      /* loop has one step variable, and normal-looking end test */
      const s7_pointer var = car(vars);
      s7_pointer step_expr;

      fx_tree(sc, end, car(var), NULL, NULL, false);
      if (is_fx_treeable(body)) /* this is thwarted by gotos */
	fx_tree(sc, body, car(var), NULL, NULL, false);

      step_expr = simple_stepper(sc, var);
      if (step_expr)
	{
	  const s7_pointer orig_end = end;
	  set_fx(cdr(var), fx_choose(sc, cdr(var), vars, do_symbol_is_safe)); /* v is (i 0 (+ i 1)) or the like */

	  /* step var is (var const|symbol (op var const)|(op const var)) */
	  end = car(end);
	  if ((is_simple_end(sc, end)) &&
	      (car(var) == cadr(end)))
	    {
	      /* end var is (op var const|symbol) using same var as step so at least we can use SIMPLE_DO */
	      bool has_set = false;
	      const bool one_line = ((is_null(cdr(body))) && (is_pair(car(body))));
	      if ((car(end) == sc->num_eq_symbol) && (is_symbol(cadr(end))) && (is_t_integer(caddr(end))))
		{
		  set_class_and_fn_proc(end, sc->num_eq_2);
		  set_opt2_con(cdr(end), caddr(end));
		  set_fx_direct(orig_end, (integer(caddr(end)) == 0) ? fx_num_eq_s0 : fx_num_eq_si);
		}
	      set_opt1_any(code, caddr(end)); /* symbol or int(?) */
	      set_opt2_pair(code, step_expr); /* caddr(caar(code)) */
	      pair_set_syntax_op(form, OP_SIMPLE_DO);              /* simple_do: 1 var easy step/end */

	      if ((c_function_class(opt1_cfunc(step_expr)) == sc->add_class) &&  /* we check above that (car(var) == cadr(step_expr)) and (car(var) == cadr(end)) */
		  ((c_function_class(opt1_cfunc(end)) == sc->num_eq_class) ||
		   (opt1_cfunc(end) == sc->geq_2)))
		{
		  if ((one_line) &&
		      ((!is_optimized(car(body))) || (op_no_hop(car(body)) != OP_SAFE_C_NC)) && /* this does happen: (if (= i 3) (vector-set! j 0 i)) */
		      (is_symbol_and_syntactic(caar(body))) &&
		      (s7_is_integer(caddr(step_expr))) && /* this currently blocks s7_optimize of float steppers */
		      (s7_integer_clamped_if_gmp(sc, caddr(step_expr)) == 1))
		    {
		      pair_set_syntax_op(car(body), symbol_syntax_op_checked(car(body)));
		      pair_set_syntax_op(form, OP_DOTIMES_P);          /* dotimes_p: simple + syntax body + 1 expr */
		    }
		  if (((caddr(step_expr) == int_one) || (cadr(step_expr) == int_one)) &&
		      (do_is_safe(sc, body, car(var), sc->nil, vars, &has_set)))
		    {
		      const opcode_t op = optimize_op(car(body));
		      pair_set_syntax_op(form, OP_SAFE_DO);             /* safe_do: body is safe, step by 1 */
		      /* no semipermanent let here because apparently do_is_safe accepts recursive calls? */

		      /* this code sets the hop bit in any outer safe function call.  I tried a procedure (leaf_hopper in tmp) that
		       *   walked the body setting all the hop bits; this worked in all tests, but cost as much as it saved.
		       *   this was in the inner block below originally.
		       */
		      if ((is_optimized(car(body))) &&
			  ((is_safe_c_op(op)) || (is_safe_closure_op(op)) || (is_safe_closure_star_op(op))) &&
			  (!op_has_hop(car(body))))
			set_optimize_op(car(body), op + 1); /* set hop bit if it's a safe_closure call in a safe do loop */

		      if ((!has_set) &&
			  (c_function_class(opt1_cfunc(end)) == sc->num_eq_class))
			{
			  /* vars is of the form ((i 0 (+ i 1))) -- 1 var etc */
			  pair_set_syntax_op(form, OP_SAFE_DOTIMES);   /* safe_dotimes: end is = */
			  if (is_fxable(sc, car(body)))
			    fx_annotate_arg(sc, body, set_plist_1(sc, caar(vars))); /* if _args, fxification ignored? (need safe_closure_s_na etc) */
			  /* is this redundant? safe_closure_s_a must already have fx, and otherwise it is ignored */
			}
		      fx_tree(sc, body, car(var), NULL, NULL, false);
		      if (stack_top_op(sc) == OP_SAFE_DO_STEP)
			fx_tree_outer(sc, body, caaar(stack_top_code(sc)), NULL, NULL, true);
		    }}
	      if (DO_PRINT) fprintf(stderr, "%s[%d]: optimizable %s\n", __func__, __LINE__, display(form));
	      return(sc->nil);
	    }}}

  /* we get here if there is more than one local var or anything "non-simple" about the rest */
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer var = car(p);
      if ((!is_fxable(sc, cadr(var))) ||
	  ((is_pair(cddr(var))) && (!is_fxable(sc, caddr(var)))) ||
	  ((is_symbol(cadr(var))) && (is_definer_or_binder(cadr(var)))))
	{
	  for (s7_pointer q = vars; q != p; q = cdr(q))
	    clear_match_symbol(caar(q));
	  if (DO_PRINT) fprintf(stderr, "%s[%d]: return fxify_step_exprs for %s\n", __func__, __LINE__, display(form));
	  return(fxify_step_exprs(sc, code));
	}
      if (is_pair(cddr(var))) /* if no step expr it's safe in other step exprs 16-Apr-19 */
	set_match_symbol(car(var));
    }

  {
    s7_pointer stepper0 = NULL, stepper1 = NULL, stepper2 = NULL, stepper3 = NULL;
    bool got_pending = false, outer_shadowed = false;

    for (s7_pointer p = vars; is_pair(p); p = cdr(p))
      {
	s7_pointer var = car(p);
	const s7_pointer val = cddr(var);
	stepper3 = stepper2;
	stepper2 = stepper1;
	stepper1 = stepper0;
	stepper0 = car(var);
	if (is_pair(val))
	  {
	    var = car(var);
	    clear_match_symbol(var); /* ignore current var */
	    if (tree_match(car(val)))
	      {
		for (s7_pointer q = vars; is_pair(q); q = cdr(q))
		  clear_match_symbol(caar(q));
		if (is_null(body))
		  got_pending = true;
		else
		  {
		    if (DO_PRINT) fprintf(stderr, "%s[%d]: return fxify_step_exprs for %s\n", __func__, __LINE__, display(form));
		    return(fxify_step_exprs(sc, code));
		  }}
	    set_match_symbol(var);
	  }}

    for (s7_pointer p = vars; is_pair(p); p = cdr(p))
      set_match_symbol(caar(p));
    for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); slot = next_slot(slot))
      if (is_matched_symbol(slot_symbol(slot)))
	{
	  outer_shadowed = true;
	  break;
	}
    for (s7_pointer p = vars; is_pair(p); p = cdr(p))
      clear_match_symbol(caar(p));

    /* end and steps look ok! */
    for (s7_pointer p = vars; is_pair(p); p = cdr(p))
      {
	const s7_pointer var = car(p);
	set_fx_direct(cdr(var), fx_choose(sc, cdr(var), sc->curlet, let_symbol_is_safe)); /* init val */
	if (is_pair(cddr(var)))
	  {
	    const s7_pointer step_expr = caddr(var);
	    set_fx_direct(cddr(var), fx_choose(sc, cddr(var), vars, do_symbol_is_safe)); /* sets opt2(cddr(var)), not opt1 */
	    if (!is_pair(step_expr))                /* (i 0 0) */
	      {
		if (cadr(var) == caddr(var))        /* not types match: (i x y) etc */
		  set_safe_stepper_expr(cddr(var));
	      }
	    else
	      {
		const s7_pointer endp = car(end);
		const s7_pointer var1 = car(var);
		if ((!is_quote(sc, car(step_expr))) &&     /* opt1_cfunc(==opt1) might not be set in this case (sigh) */
		    (is_safe_c_op(optimize_op(step_expr))) &&
		    ((preserves_type(sc, c_function_class(opt1_cfunc(step_expr)))) || /* add etc */
		     (car(step_expr) == sc->cdr_symbol) ||
		     (car(step_expr) == sc->cddr_symbol) ||
		     ((is_pair(cadr(var))) &&
		      (is_pair(c_function_signature(c_function_base(opt1_cfunc(step_expr))))) &&
		      (car(c_function_signature(c_function_base(opt1_cfunc(step_expr)))) != sc->T) &&
		      (caadr(var) == car(step_expr)))))	       /* i.e. accept char-position as init/step, but not iterate */
		  set_safe_stepper_expr(cddr(var));

		if ((is_proper_list_3(sc, endp)) && (is_proper_list_3(sc, step_expr)) &&
		    ((car(endp) == sc->num_eq_symbol) || (car(endp) == sc->geq_symbol)) &&
		    (is_symbol(cadr(endp))) &&
		    ((is_t_integer(caddr(endp))) || (is_symbol(caddr(endp)))) &&
		    (car(step_expr) == sc->add_symbol) &&
		    (var1 == cadr(endp)) && (var1 == cadr(step_expr)) &&
		    ((car(endp) != sc->num_eq_symbol) || ((caddr(step_expr) == int_one))))
		  set_loop_end_possible(end);
	      }}}
    pair_set_syntax_op(form, (got_pending) ? OP_DOX_PENDING_NO_BODY : OP_DOX);
    /* there are only a couple of cases in snd-test where a multi-statement do body is completely fx-able */

    if ((is_null(body)) &&
	(is_null(cdr(vars))) &&
	(is_pair(cdr(end))) &&
	(is_null(cddr(end))) &&
	(has_fx(cdr(end))) &&
	(is_pair(cdar(vars))) &&
	(is_pair(cddar(vars))))
      {
	const s7_pointer var = caar(vars);
	s7_pointer step = cddar(vars);
	set_opt3_any(code, (in_heap(code)) ? sc->F : make_semipermanent_let(sc, vars));
	if (!got_pending)
	  pair_set_syntax_op(form, OP_DOX_NO_BODY);
	if (is_safe_stepper_expr(step))
	  {
	    step = car(step);
	    if ((is_pair(step)) && (is_proper_list_3(sc, step)))
	      {
		if ((car(step) == sc->add_symbol) &&
		    (((cadr(step) == var) && (caddr(step) == int_one)) ||
		     (caddr(step) == var)) && (cadr(step) == int_one))
		  set_opt2_con(code, int_one);
		else
		  if ((car(step) == sc->subtract_symbol) &&
		      (cadr(step) == var) &&
		      (caddr(step) == int_one))
		    set_opt2_con(code, minus_one);
		  else set_opt2_con(code, int_zero);
	      }
	    else set_opt2_con(code, int_zero);
	  }
	else set_opt2_con(code, int_zero);
      }
    if (do_passes_safety_check(sc, body, sc->nil, vars, NULL))
      {
	s7_pointer var1 = NULL, var2 = NULL, var3 = NULL;
	bool more_vars = false;
	if (curlet_has_slots(sc)) /* outer vars */
	  {
	    s7_pointer slot = let_slots(sc->curlet);
	    var1 = slot_symbol(slot);
	    slot = next_slot(slot);
	    if (is_not_slot_end(slot))
	      {
		var2 = slot_symbol(slot);
		slot = next_slot(slot);
		if (is_not_slot_end(slot))
		  {
		    var3 = slot_symbol(slot);
		    more_vars = is_not_slot_end(next_slot(slot));
		  }}}
	for (s7_pointer p = vars; is_pair(p); p = cdr(p))
	  {
	    const s7_pointer var = car(p);
	    if (is_pair(cdr(var)))
	      {
		if (var1) fx_tree_in(sc, cdr(var), var1, var2, var3, more_vars); /* init vals, more_vars refers to outer let, stepper3 == local let more_vars */
		if (is_pair(cddr(var)))
		  {
		    if (stepper0) fx_tree(sc, cddr(var), stepper0, stepper1, stepper2, stepper3);
		    if ((var1) && (!outer_shadowed) && (!stepper3)) fx_tree_outer(sc, cddr(var), var1, var2, var3, more_vars);
		  }}}

	if ((is_pair(cdr(end))) &&
	    (is_null(cddr(end))) &&
	    (has_fx(cdr(end))))
	  {
	    if (!fx_tree_in(sc, cdr(end), stepper0, stepper1, stepper2, stepper3))
	      fx_tree(sc, cadr(end), stepper0, stepper1, stepper2, stepper3);
	    if ((var1) && (!outer_shadowed) && (!stepper3)) fx_tree_outer(sc, cdr(end), var1, var2, var3, more_vars);
	  }

	if ((is_pair(car(end))) &&
	    (has_fx(end)) &&
	    (!is_syntax(caar(end))) &&
	    (!((is_symbol(caar(end))) && (is_definer_or_binder(caar(end))))))
	  {
	    if (!fx_tree_in(sc, end, stepper0, stepper1, stepper2, stepper3)) /* just the end-test, not the results */
	      fx_tree(sc, car(end), stepper0, stepper1, stepper2, stepper3);    /* car(end) might be (or ...) */
	    if ((var1) && (!outer_shadowed) && (!stepper3)) fx_tree_outer(sc, end, var1, var2, var3, more_vars);
	  }

	if ((is_pair(body)) && (is_null(cdr(body))) &&
	    (is_fxable(sc, car(body))))
	  {
	    s7_pointer var_list;
	    begin_temp(sc->y, sc->nil);
	    for (s7_pointer e1 = vars; is_pair(e1); e1 = cdr(e1)) sc->y = cons(sc, caar(e1), sc->y);
	    var_list = sc->y;
	    end_temp(sc->y);
	    fx_annotate_arg(sc, body, var_list);
	    if (stepper0) fx_tree(sc, body, stepper0, stepper1, stepper2, stepper3);
	    if ((var1) && (!outer_shadowed) && (!stepper3)) fx_tree_outer(sc, body, var1, var2, var3, more_vars);
	  }}}
  if (DO_PRINT) fprintf(stderr, "%s[%d]: optimizable %s %s %s\n", __func__, __LINE__, display(form), op_names[optimize_op(form)], op_names[optimize_op(sc->code)]);
  return(sc->nil);
}
