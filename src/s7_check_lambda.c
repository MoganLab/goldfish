#include "s7_internal.h"
#include "s7_check_lambda.h"
#include "s7_safe.h"
#include "s7_list_core.h"
#include "s7_fx_tree.h"
#include "s7_optimizer_internal.h"
#include "s7_fx_choose.h"
#include "s7_internal_helpers.h"
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) s7i_add_symbol_to_small_symbol_set(Sc, Sym)
#define begin_small_symbol_set(Sc) s7i_begin_small_symbol_set(Sc)
#define end_small_symbol_set(Sc) s7i_end_small_symbol_set(Sc)
#undef symbol_is_in_small_symbol_set
#define symbol_is_in_small_symbol_set(Sc, Sym) s7i_symbol_is_in_small_symbol_set(Sc, Sym)









#define is_constant(sc, p) ((type(p) != T_SYMBOL) || (is_constant_symbol(sc, p)))
#define clear_big_symbol_set(Sc) Sc->big_symbol_tag++
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define stack_top4_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-5])) /* top4 == top - 4 */
void optimize_lambda(s7_scheme *sc, bool unstarred_lambda, s7_pointer func, s7_pointer pars, s7_pointer body);
opt_t optimize(s7_scheme *sc, s7_pointer code, int32_t hop, s7_pointer let_or_list);
s7_pointer collect_parameters(s7_scheme *sc, s7_pointer lst, s7_pointer var_list);
void clear_all_optimizations(s7_scheme *sc, s7_pointer p);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);

s7_pointer key_or_constant_arg(s7_scheme *sc, s7_pointer arg)
{
  bool key = is_symbol_and_keyword(arg);
  return(wrap_string(sc, (key) ? "keyword" : "constant", (key) ? 7 : 8));
  /* maybe better, but there is no sc->keyword_symbol: return((is_symbol_and_keyword(arg)) ? sc->keyword_symbol : sc->constant_symbol); */
}

void check_lambda_args(s7_scheme *sc, s7_pointer args, int32_t *arity, s7_pointer form)
{
  int32_t i;
  if (!is_list(args))
    {
      if (is_constant(sc, args))                       /* (lambda :a ...) or (define (f :a) ...) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_5(sc, wrap_string(sc, "~A parameter is a ~A: (~S ~S ...)", 33),
			     car(form), key_or_constant_arg(sc, args), car(form), cadr(form)));
      /* we currently accept (lambda i i . i) (lambda quote i)  (lambda : : . #()) (lambda : 1 . "")
       *   at this level, but when the lambda form is evaluated, it will trigger an error.
       */
      if (is_symbol(args)) set_local(args);
      if (arity) (*arity) = -1;
      return;
    }
  begin_small_symbol_set(sc);
  for (i = 0; is_pair(args); i++, args = cdr(args))
    {
      const s7_pointer arg = car(args);
      if (is_constant(sc, arg))                      /* (lambda (pi) pi), constant here means not a symbol */
	{
	  if (is_pair(arg))                          /* (lambda ((:hi . "hi") . "hi") 1) */
	    error_nr(sc, sc->syntax_error_symbol,    /* don't use ~A here or below, (lambda #\null do) for example */
		     set_elist_5(sc, wrap_string(sc, "~A parameter ~S is a pair (perhaps use lambda*?): (~S ~S ...)", 61),
				 car(form), arg, car(form), cadr(form)));
	  if ((arg == sc->rest_keyword) &&
	      ((car(form) == sc->define_symbol) || (car(form) == sc->lambda_symbol)))
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_6(sc, wrap_string(sc, "~A parameter is ~S? (~S ~S ...), perhaps use ~S", 47),
				 car(form), arg, car(form), cadr(form),
				 (car(form) == sc->define_symbol) ? sc->define_star_symbol : sc->lambda_star_symbol));
	  error_nr(sc, sc->syntax_error_symbol,        /* (lambda (a :b c) 1) */
		   set_elist_6(sc, wrap_string(sc, "~A parameter ~S is a ~A: (~S ~S ...)", 36),
			       car(form), arg, key_or_constant_arg(sc, arg), car(form), cadr(form)));
	}
      if (symbol_is_in_small_symbol_set(sc, arg))
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_5(sc, wrap_string(sc, "~A parameter ~S is used twice in the parameter list, (~S ~S ...)", 64),
			     car(form), arg, car(form), cadr(form)));
      add_symbol_to_small_symbol_set(sc, arg);
      set_local(arg);
    }
  if (is_not_null(args))
    {
      if ((is_symbol(args)) && (symbol_is_in_small_symbol_set(sc, args)))
	error_nr(sc, sc->syntax_error_symbol, set_elist_3(sc, wrap_string(sc, "~A :rest parameter ~S is used earlier in the parameter list", 59), car(form), args));
      if (is_constant(sc, args))                         /* (lambda (a . 0.0) a) or (lambda (a . :b) a) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_6(sc, wrap_string(sc, "~A :rest parameter ~S is a ~A in (~S ~S ...)", 44),
			     car(form), args, key_or_constant_arg(sc, args), car(form), cadr(form)));
      i = -i - 1;
    }
  end_small_symbol_set(sc);
  if (arity) (*arity) = i;
}

s7_pointer check_lambda_star_args(s7_scheme *sc, s7_pointer args, s7_pointer body, s7_pointer form) /* checks closure*, macro*, and bacro* */
{
  const s7_pointer top = args;
  s7_pointer pars = args;
  bool has_defaults = false;

  if (!is_list(args))
    {
      if (is_constant(sc, args))                                /* (lambda* :a ...) or (define* (f . :a) ...) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_5(sc, wrap_string(sc, "~A parameter is a ~A: (~S ~S ...)", 33),
			     car(form), key_or_constant_arg(sc, args), car(form), cadr(form)));
      if (is_symbol(args)) set_local(args);
      return(args);
    }

  begin_small_symbol_set(sc);
  for (s7_pointer last_pars = args; is_pair(pars); last_pars = pars, pars = cdr(pars))
    {
      const s7_pointer cur_par = car(pars);
      if (is_pair(cur_par))
	{
	  has_defaults = true;
	  if (is_constant(sc, car(cur_par)))                      /* (lambda* ((:a 1)) ...) */
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_6(sc, wrap_string(sc, "~A parameter ~S is a ~A: (~S ~S ...)", 36),
				 car(form), car(cur_par), key_or_constant_arg(sc, car(cur_par)), car(form), cadr(form)));
	  if (symbol_is_in_small_symbol_set(sc, car(cur_par)))
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_5(sc, wrap_string(sc, "~A parameter ~S is used twice in the parameter list, (~S ~S ...)", 64),
				 car(form), car(cur_par), car(form), cadr(form)));
	  add_symbol_to_small_symbol_set(sc, car(cur_par));
	  if (!is_pair(cdr(cur_par)))
	    {
	      if (is_null(cdr(cur_par)))                          /* (lambda* ((a)) ...) */
		error_nr(sc, sc->syntax_error_symbol,
			 set_elist_5(sc, wrap_string(sc, "~A parameter ~S default value missing in (~S ~S ...)", 52),
				     car(form), cur_par, car(form), cadr(form)));
	      error_nr(sc, sc->syntax_error_symbol,             /* (lambda* ((a . 0.0)) a) */
		       set_elist_5(sc, wrap_string(sc, "~A parameter ~S is a dotted pair in (~S ~S ...)", 47),
				   car(form), cur_par, car(form), cadr(form)));
	    }
	  if ((is_pair(cadr(cur_par))) &&                         /* (lambda* ((a (quote . -1))) ...) */
	      (s7_list_length(sc, cadr(cur_par)) < 0))
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_5(sc, wrap_string(sc, "~A parameter ~S default value is not a proper list in (~S ~S ...)", 65),
				 car(form), cur_par, car(form), cadr(form)));
	  if (is_not_null(cddr(cur_par)))                         /* (lambda* ((a 0.0 'hi)) a) */
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_5(sc, wrap_string(sc, "~A parameter ~S has multiple default values in (~S ~S ...)", 58),
				 car(form), cur_par, car(form), cadr(form)));
	  set_local(car(cur_par));
	}
      else
	if (cur_par != sc->rest_keyword)
	  {
	    if (is_constant(sc, cur_par))
	      {
		if (cur_par != sc->allow_other_keys_keyword)
		  error_nr(sc, sc->syntax_error_symbol,         /* (lambda* (pi) ...) */
			   set_elist_6(sc, wrap_string(sc, "~A parameter ~S is a ~A: (~S ~S ...)", 36),
				       car(form), cur_par, key_or_constant_arg(sc, cur_par), car(form), cadr(form)));
		if (is_not_null(cdr(pars)))                     /* (lambda* (:allow-other-keys x) x) */
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_3(sc, wrap_string(sc, ":allow-other-keys should be the last parameter: (~S ~S ...)", 59),
				       car(form), cadr(form)));
		if (pars == top)                                /* (lambda* (:allow-other-keys) 1) */
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_3(sc, wrap_string(sc, ":allow-other-keys can't be the only parameter: (~S ~S ...)", 58),
				       car(form), cadr(form)));
		set_allow_other_keys(top);
		set_cdr(last_pars, sc->nil);                    /* last_pars is '(<par> :allow-other-keys) so this chops off the trailing keyword */
	      }
	    if (symbol_is_in_small_symbol_set(sc, cur_par))
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_5(sc, wrap_string(sc, "~A parameter ~S is used twice in the parameter list, (~S ~S ...)", 64),
				   car(form), cur_par, car(form), cadr(form)));
	    add_symbol_to_small_symbol_set(sc, cur_par);
	    if (!is_keyword(cur_par)) set_local(cur_par);
	  }
	else
	  {
	    has_defaults = true;
	    if (!is_pair(cdr(pars)))                            /* (lambda* (:rest) ...) */
	      error_nr(sc, sc->syntax_error_symbol,
		       set_elist_4(sc, wrap_string(sc, "~A :rest parameter missing in (~S ~S ...)", 41),
				   car(form), car(form), cadr(form)));
	    if (!is_symbol(cadr(pars)))                         /* (lambda* (:rest (a 1)) ...) */
	      {
		if (!is_pair(cadr(pars)))                       /* (lambda* (:rest 1) ...) */
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_5(sc, wrap_string(sc, "~A :rest parameter is not a symbol: ~S in (~S ~S ...)", 53),
				       car(form), pars, car(form), cadr(form)));
		error_nr(sc, sc->syntax_error_symbol,           /* (lambda* (:rest '(1 2)) 1) */
			 set_elist_5(sc, wrap_string(sc, "~A :rest parameter can't have a default value: ~S in (~S ~S ...)", 64),
				     car(form), pars, car(form), cadr(form)));
	      }
	    if (is_constant(sc, cadr(pars)))                    /* (lambda* (a :rest x) ...) where x is locally a constant */
	      error_nr(sc, sc->wrong_type_arg_symbol,
		       set_elist_5(sc, wrap_string(sc, "~A: ~S is immutable, so it can't be the :rest parameter name: (~S ~S ...)", 73),
				   car(form), cadr(pars), car(form), cadr(form)));
	    set_local(cadr(pars));
	  }}
  if (is_not_null(pars))
    {
      if ((is_symbol(pars)) && (symbol_is_in_small_symbol_set(sc, pars)))
	error_nr(sc, sc->syntax_error_symbol, set_elist_3(sc, wrap_string(sc, "~A :rest parameter ~S is used earlier in the parameter list", 59), car(form), pars));
      if (is_constant(sc, pars))                                   /* (lambda* (a 0.0) a) or (lambda* (a :b) a) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_6(sc, wrap_string(sc, "~A :rest parameter ~S is a ~A, (~S ~S ...)", 42),
			     car(form), pars, key_or_constant_arg(sc, pars), car(form), cadr(form)));
      if (is_symbol(pars))
	set_local(pars);
    }
  else
    if ((body) && (!has_defaults) && (is_pair(args)))
      set_has_no_defaults(body);
  end_small_symbol_set(sc);
  return(top);
}

int32_t check_lambda(s7_scheme *sc, s7_pointer form, bool opt)
{
  /* code is a lambda form: (lambda (a b) (+ a b)) */
  /* this includes unevaluated symbols (direct symbol table refs) in macro arg list */
  s7_pointer code, body;
  int32_t arity = 0;

  if ((sc->safety > no_safety) && (tree_is_cyclic(sc, form))) /* this can happen (3 examples in s7test) */
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "lambda: body is cyclic: ~S", 26), form));

  code = cdr(form);
  if (!is_pair(code))                                 /* (lambda) or (lambda . 1) */
    syntax_error_nr(sc, "lambda: no arguments? ~A", 24, form);

  body = cdr(code);
  if (!is_pair(body))                                 /* (lambda #f) */
    syntax_error_nr(sc, "lambda: no body? ~A", 19, form);

  /* in many cases, this is a no-op -- we already checked at define */
  check_lambda_args(sc, car(code), &arity, sc->code);

  /* look for (define f (let (...) (lambda ...))) and treat as equivalent to (define (f ...)...)
   *   one problem the hop=0 fixes is that safe closures assume the old let exists, so we need to check for define below
   *   I wonder about apply define...
   */
  /* OP_LET1 should work here also, (let ((f (lambda...)))), but subsequent calls assume a saved let if safe
   *   to mimic define, we need to parallel op_define_with_setter + make_funclet, I think
   */
  clear_big_symbol_set(sc);
  if ((opt) ||
      (stack_top_op(sc) == OP_DEFINE1) ||
      (((sc->stack_end - sc->stack_start) > 4) &&
       (stack_top4_op(sc) == OP_DEFINE1) &&  /* surely if define is ok, so is define dilambda? 16-Apr-16 */
       (sc->op_stack_now > sc->op_stack) &&
       ((*(sc->op_stack_now - 1)) == (s7_pointer)global_value(sc->dilambda_symbol))))
    optimize_lambda(sc, true, sc->unused, car(code), body);
  else
    {
      if (optimize(sc, body, 0,
		   /* ((sc->op_stack_now > sc->op_stack) && (is_c_function((*(sc->op_stack_now - 1)))) && (is_scope_safe((*(sc->op_stack_now - 1))))) ? 1 : 0, */
		   /* this works except when someone resets outlet(curlet) after defining a local function! */
		   collect_parameters(sc, car(code), sc->nil)) == opt_oops)
	clear_all_optimizations(sc, body);
    }
  clear_big_symbol_set(sc);
  pair_set_syntax_op(form, OP_LAMBDA_UNCHECKED);
  if (arity < -1) arity++; /* confusing! at least 0 = (), but (lambda arg...) has same "arity" here as (lambda (a . b)...)? */
  set_opt3_any(code, (s7_pointer)((intptr_t)arity));
  return(arity);
}

void check_lambda_star(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  if ((sc->safety > no_safety) && (tree_is_cyclic(sc, sc->code)))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "lambda*: body is cyclic: ~S", 27), sc->code));
  if ((!is_pair(code)) ||
      (!is_pair(cdr(code))))                                          /* (lambda*) or (lambda* #f) */
    syntax_error_nr(sc, "lambda*: no arguments or no body? ~A", 36, sc->code);

  set_car(code, check_lambda_star_args(sc, car(code), NULL, sc->code));

  clear_big_symbol_set(sc);
  if ((sc->safety > no_safety) ||
      (stack_top_op(sc) != OP_DEFINE1))
    {
      if (optimize(sc, cdr(code), 0, collect_parameters(sc, car(code), sc->nil)) == opt_oops)
	clear_all_optimizations(sc, cdr(code));
    }
  else optimize_lambda(sc, false, sc->unused, car(code), cdr(code));
  clear_big_symbol_set(sc);
  pair_set_syntax_op(sc->code, OP_LAMBDA_STAR_UNCHECKED);
  sc->code = code;
}

void check_let_a_body(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer code = cdr(form);
  if (is_fxable(sc, cadr(code)))
    {
      fx_annotate_arg(sc, cdr(code), set_plist_1(sc, caaar(code))); /* was sc->curlet) ? */
      fx_tree(sc, cdr(code), caaar(code), NULL, NULL, false);
      pair_set_syntax_op(form, OP_LET_A_A_OLD);
    }
  else
    if (is_pair(cadr(code)))
      {
	pair_set_syntax_op(form, OP_LET_A_P_OLD);
	if (is_fx_treeable(cdaar(code))) fx_tree(sc, cdr(code), caaar(code), NULL, NULL, false);
      }
}

void check_let_one_var(s7_scheme *sc, s7_pointer form, s7_pointer start) /* not a named let */
{
  const s7_pointer binding = car(start), code = cdr(form); /* i.e. form=(let ((x '(1 2))) (list x x)), start=((x '(1 2))) */
  const s7_pointer variable = car(binding), value = cadr(binding);
  if (is_pair(value))
    {
      pair_set_syntax_op(form, ((is_pair(cdr(code))) && (is_null(cddr(code)))) ? OP_LET_ONE_P_OLD : OP_LET_ONE_OLD);
      set_opt2_sym(cdr(code), variable); /* these don't collide -- cdr(code) and code */
      set_opt2_pair(code, value);
      if (is_optimized(value))
	{
	  if ((optimize_op(value) == HOP_SAFE_C_SS) &&
	      (fn_proc(value) == g_assq))
	    {
	      set_opt2_sym(code, cadr(value));
	      pair_set_syntax_op(form, OP_LET_opaSSq_OLD);
	      set_opt3_sym(cdr(code), caddr(value));
	      set_opt1_sym(code, variable);
	    }
	  else
	    if (is_fxable(sc, value))
	      {
		set_opt2_pair(code, binding);
		pair_set_syntax_op(form, OP_LET_A_OLD);
		fx_annotate_arg(sc, cdr(binding), sc->curlet);
		if (is_null(cddr(code)))
		  check_let_a_body(sc, form);
		else
		  {
		    s7_pointer p;
		    for (p = cdr(code); is_pair(p); p = cdr(p))
		      if (!is_fxable(sc, car(p)))
			break;
		    if (is_null(p))
		      {
			pair_set_syntax_op(form, OP_LET_A_NA_OLD); /* let_a_aa_old|new is not worth the code (30 in tgc, nothing elsewhere) */
			fx_annotate_args(sc, cdr(code), set_plist_1(sc, variable));
			fx_tree(sc, cdr(code), variable, NULL, NULL, false);
			return;
		      }
		    if (is_fx_treeable(cdr(code))) fx_tree(sc, cdr(code), variable, NULL, NULL, false);
		  }}}}
  else
    {
      set_opt2_pair(code, binding);
      pair_set_syntax_op(form, OP_LET_A_OLD);
      fx_annotate_arg(sc, cdr(binding), sc->curlet);
      if (is_null(cddr(code)))
	check_let_a_body(sc, form);
      else
	{
	  fx_annotate_args(sc, cdr(code), set_plist_1(sc, variable)); /* no effect if not syntactic -- how to fix? plist is the "let" = local varname */
	  if (is_fx_treeable(cdr(code))) fx_tree(sc, cdr(code), variable, NULL, NULL, false);
	}}
  if ((optimize_op(form) == OP_LET_A_OLD) &&
      (is_pair(cddr(code))) && (is_null(cdddr(code))))
    pair_set_syntax_op(form, OP_LET_A_OLD_2); /* not fxable body, goto eval on each */
}

s7_pointer check_named_let(s7_scheme *sc, int32_t vars)
{
  const s7_pointer code = cdr(sc->code);
  set_opt2_int(code, vars);
  if (vars == 0)
    {
      pair_set_syntax_op(sc->code, OP_NAMED_LET_NO_VARS);
      set_opt1_pair(sc->code, cddr(code));
      optimize_lambda(sc, true, car(code), sc->nil, cddr(code));
    }
  else
    {
      bool fx_ok = true;
      pair_set_syntax_op(sc->code, OP_NAMED_LET);
      /* this is (let name ...) so the initial values need to be removed from the (implicit) lambda arg list */

      sc->args = T_Pair(safe_list_if_possible(sc, vars));
      for (s7_pointer ex = cadr(code), exp = sc->args; is_pair(ex); ex = cdr(ex), exp = cdr(exp))
	{
	  const s7_pointer val = cdar(ex);
	  s7_function fx = fx_choose(sc, val, sc->curlet, let_symbol_is_safe);
	  if (fx) set_fx_direct(val, fx); else fx_ok = false;
	  set_car(exp, caar(ex));
	}
      if (fx_ok)
	{
	  set_opt1_pair(code, caadr(code));
	  if (vars == 2) set_opt3_pair(code, cadadr(code));
	  pair_set_syntax_op(sc->code, (vars == 1) ? OP_NAMED_LET_A : ((vars == 2) ? OP_NAMED_LET_AA : OP_NAMED_LET_NA));
	}
      optimize_lambda(sc, true, car(code), sc->args, cddr(code)); /* car(code) is the name */
      if (!in_heap(sc->args)) clear_safe_list_in_use(sc, sc->args);
      sc->args = sc->nil;
    }
  return(code);
}
