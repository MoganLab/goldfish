#include "s7_internal.h"
#include "s7_check_let.h"
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
typedef enum {unsafe_body=0, recur_body, safe_body, very_safe_body} body_t;
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_safe.h"
#include "s7_optimizer_internal.h"
#include "s7_fx_tree.h"
#include "s7_let_core.h"
#include "s7_fx_choose.h"
#include "s7_check_lambda.h"
#include "s7_error.h"
#include "s7_optimize_core.h"



















void check_let_one_var(s7_scheme *sc, s7_pointer form, s7_pointer start);
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
s7_pointer add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
void syntax_error_with_caller_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer obj);
void fx_curlet_tree(s7_scheme *sc, s7_pointer code);
void fx_curlet_tree_in(s7_scheme *sc, s7_pointer code);
opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
bool let_star_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool let_symbol_is_safe_or_listed(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) s7i_add_symbol_to_small_symbol_set(Sc, Sym)
#undef begin_small_symbol_set
#define begin_small_symbol_set(Sc) s7i_begin_small_symbol_set(Sc)
#undef end_small_symbol_set
#define end_small_symbol_set(Sc) s7i_end_small_symbol_set(Sc)
#undef symbol_is_in_small_symbol_set
#define symbol_is_in_small_symbol_set(Sc, Sym) s7i_symbol_is_in_small_symbol_set(Sc, Sym)

s7_pointer check_let(s7_scheme *sc) /* called only from op_let */
{
  s7_pointer start;
  const s7_pointer code = cdr(sc->code), form = sc->code;
  bool named_let;

  if (!is_pair(code))               /* (let . 1) */
    {
      if (is_null(code))            /* (let) */
	syntax_error_nr(sc, "let has no variables or body: ~A", 32, form);
      syntax_error_nr(sc, "let form is an improper list? ~A", 32, form);
    }

  if (!is_pair(cdr(code)))          /* (let () ) or (let () . 1) */
    syntax_error_nr(sc, "let has no body: ~A", 19, form);

  if ((!is_list(car(code))) &&      /* (let 1 ...) */
      (!is_normal_symbol(car(code))))
    syntax_error_nr(sc, "let variable list is messed up or missing: ~A", 45, form);

  named_let = (is_symbol(car(code)));
  if (named_let)
    {
      if (!is_list(cadr(code)))             /* (let hi #t) */
	syntax_error_nr(sc, "let variable list is messed up: ~A", 34, form);
      if (!is_pair(cddr(code)))             /* (let hi () . =>) or (let hi () ) */
	{
	  if (is_null(cddr(code)))
	    syntax_error_nr(sc, "named let has no body: ~A", 25 , form);
	  syntax_error_nr(sc, "named let stray dot? ~A", 23, form);
	}
      if (is_constant_symbol(sc, car(code)))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_symbol, form));
      set_local(car(code));
      start = cadr(code);
    }
  else start = car(code);

  begin_small_symbol_set(sc);
  {
    s7_pointer vars;
    int32_t num_vars;
    for (num_vars = 0, vars = start; is_pair(vars); num_vars++, vars = cdr(vars))
      {
	s7_pointer sym;
	const s7_pointer var = car(vars);

	if ((!is_pair(var)) || (is_null(cdr(var))))  /* (let ((x)) ...) or (let ((x 1) . (y 2)) ...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, but no value?: ~A in ~A", 49),
			       vars, object_to_string_truncated(sc, form)));

	if (!is_pair(cdr(var)))                       /* (let ((x . 1))...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, ~A, is not a proper list in ~A", 56),
			       vars, object_to_string_truncated(sc, form)));

	if (is_not_null(cddr(var)))                   /* (let ((x 1 2 3)) ...) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let variable declaration, ~A, has more than one value in ~A", 59),
			       vars, object_to_string_truncated(sc, form)));
	sym = car(var);
	if (!is_symbol(sym))
	  {
	    if (is_c_function(sym))                   /* (let ((#_abs 3)) ...) */
	      {
		s7_pointer fsym = c_function_symbol(sym);
		if (initial_value_is_defined(sc, fsym))
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_2(sc, wrap_string(sc, "variable name #_~S in let is a function, not a symbol", 53), fsym));
	      }
	    error_nr(sc, sc->syntax_error_symbol,      /* (let ('1) quote) -> bad variable name #_quote in let (it is syntactic, not a symbol) */
		     set_elist_4(sc, wrap_string(sc, "bad variable name ~W in let (it is ~A, not a symbol) in ~A", 58),
				 sym, object_type_name(sc, sym),
				 object_to_string_truncated(sc, form)));
	  }
	if (is_constant_symbol(sc, sym))               /* let ((pi 3)) ...) */
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_symbol, vars));

	/* check for name collisions -- not sure this is required by Scheme */
	if (symbol_is_in_small_symbol_set(sc, sym))
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "duplicate identifier in let: ~S in ~S", 37), sym, form));
	add_symbol_to_small_symbol_set(sc, sym);
	set_local(sym);
      }
    end_small_symbol_set(sc);

    if (is_not_null(vars))                     /* (let* ((a 1) . b) a) */
      syntax_error_nr(sc, "let variable list improper?: ~A", 31, form);

    if (!s7_is_proper_list(sc, cdr(code))) /* (let ((a 1)) a . 1) */
      syntax_error_nr(sc, "stray dot in let body: ~S", 25, cdr(code));

    if (named_let)
      return(check_named_let(sc, num_vars));
    /* set_opt2_int(code, num_vars); */ /* maybe set on vars? */

    if (num_vars == 0)        /* !in_heap does not happen much here */
      pair_set_syntax_op(form, OP_LET_NO_VARS);
    else
      {
	pair_set_syntax_op(form, OP_LET_UNCHECKED);
	if (num_vars == 1)
	  check_let_one_var(sc, form, start);
	else
	  {
	    /* this used to check that num_vars < gc_trigger_size, but I can't see why */
	    opcode_t opt = OP_UNOPT;
	    for (vars = start; is_pair(vars); vars = cdr(vars))
	      {
		s7_pointer var = car(vars);
		if (is_fxable(sc, cadr(var)))
		  {
		    set_fx_direct(cdr(var), fx_choose(sc, cdr(var), sc->curlet, let_symbol_is_safe));
		    if (opt == OP_UNOPT)
		      opt = OP_LET_NA_OLD;
		  }
		else opt = OP_LET_UNCHECKED;
	      }
	    pair_set_syntax_op(form, opt);
	    if ((opt == OP_LET_NA_OLD) &&
		(is_null(cddr(code))))        /* 1 form in body */
	      {
		if (num_vars == 2)
		  {
		    pair_set_syntax_op(form, OP_LET_2A_OLD);
		    set_opt1_pair(code, caar(code));
		    set_opt2_pair(code, cadar(code));
		  }
		else
		  if (num_vars == 3)
		    {
		      pair_set_syntax_op(form, OP_LET_3A_OLD);
		      set_opt1_pair(code, cadar(code));
		      set_opt2_pair(code, caddar(code));
		    }}}}}

  /* if safe_c or safe_closure as car(body), null cdr(body), see if only vars as args */
  if (optimize_op(form) >= OP_LET_NA_OLD)
    {
      if ((!in_heap(form)) &&
	  (wrapped_body_is_safe(sc, sc->unused, cdr(code), true) >= safe_body)) /* recur_body is apparently never hit */
	set_opt3_let(code, make_semipermanent_let(sc, car(code)));
      else
	{
	  set_optimize_op(form, optimize_op(form) + 1); /* *_old -> *_new */
	  set_opt3_let(code, sc->rootlet);
	}}

  /* fx_tree inits */
  if ((is_pair(code)) &&
      (is_fx_treeable(code)) &&      /* was is_funclet(sc->curlet) 27-Sep-21, but that seems too restrictive */
      (curlet_has_slots(sc)))
    {
      s7_pointer slot1 = let_slots(sc->curlet), slot2 = next_slot(slot1), slot3 = NULL;
      bool more_vars = false;
      if (is_not_slot_end(slot2))
	{
	  if (is_not_slot_end(next_slot(slot2)))
	    {
	      slot3 = next_slot(slot2);
	      more_vars = is_not_slot_end(next_slot(slot3));
	      slot3 = slot_symbol(slot3);
	    }
	  slot2 = slot_symbol(slot2);
	}
      slot1 = slot_symbol(slot1);
      for (s7_pointer p = car(code); is_pair(p); p = cdr(p)) /* var list */
	{
	  s7_pointer init = cdar(p);
	  fx_tree(sc, init, slot1, slot2, slot3, more_vars);
	}}
  return(code);
}

bool check_let_star(s7_scheme *sc)
{
  s7_pointer vars;
  const s7_pointer form = sc->code, code = cdr(sc->code);
  bool named_let, fxable = true, shadowing = false;

  if (!is_pair(code))                           /* (let* . 1) */
    syntax_error_nr(sc, "let* variable list is messed up: ~A", 35, form);
  if (!is_pair(cdr(code)))                      /* (let* ()) */
    syntax_error_nr(sc, "let* has no body: ~A", 20, form);

  named_let = (is_symbol(car(code)));
  if (named_let)
    {
      if (!is_list(cadr(code)))                 /* (let* hi #t) */
	syntax_error_nr(sc, "let* variable list is messed up: ~A", 35, form);
      if (!is_pair(cddr(code)))                 /* (let* hi () . =>) or (let* hi () ) */
	{
	  if (is_null(cddr(code)))
	    syntax_error_nr(sc, "named let* has no body: ~A", 26, form);
	  syntax_error_nr(sc, "named let* stray dot? ~A", 24, form);
	}
      if (is_constant_symbol(sc, car(code)))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_star_symbol, form));
      set_local(car(code));
    }
  else
    if (!is_list(car(code)))                        /* (let* x ... ) */
      syntax_error_nr(sc, "let* variable declaration value is missing: ~A", 46, form);

  begin_small_symbol_set(sc);
  for (vars = ((named_let) ? cadr(code) : car(code)); is_pair(vars); vars = cdr(vars))
    {
      s7_pointer var;
      const s7_pointer var_and_val = car(vars);
      if (!is_pair(var_and_val))                    /* (let* (3) ... */
	{
	  /* does (let* loop ((i 0) :allow-other-keys) i) make sense?
	   *
	   * (let* name ((i 0) :allow-other-keys) i)
	   *   check_let_star[79760]: got :allow-other-keys
	   *   let* variable list, :allow-other-keys, is messed up in (let* name ((i 0) :allow-other-keys) i)
	   *
	   * (let* name ((i 0) . others) i)
	   *   79802(9):  let* variable list is not a proper list: others in (let* name ((i 0) . others) i)
	   *
	   * (let* name others others)
	   *   79738: let* variable list is messed up: (let* name others others)
	   *
	   * (let* name ((i 0) :rest b) b)
	   *   check_let_star[79760]: got :rest
	   *   let* variable list, :rest, is messed up in (let* name ((i 0) :rest b) b)
	   *
	   * what about (let* name ((i 0) :allow-other-keys) ... (name :x 2 3)) -- is i=3? (it is in define*:
	   *   (define* (f (i 0) :allow-other-keys) i) (f :x 2 3): 3) -- so other-keys are completely ignored?
	   *   but (define* (f (a 1) (b 2)) (list a b)), (f :b 12 3): parameter set twice, b in (:b 12 3)
	   * t_allow_other_keys is set on arglists and c_function_star (? clo*?) -- let* makes t_closure_star
	   */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "let* variable list, ~A, is messed up in ~A", 42),
			     var_and_val, object_to_string_truncated(sc, form)));
	}
      if (!is_pair(cdr(var_and_val)))               /* (let* ((x . 1))...) */
	{
	  if (is_null(cdr(var_and_val)))
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_3(sc, wrap_string(sc, "let* variable declaration, but no value?: ~A in ~A", 50),
				 var_and_val, object_to_string_truncated(sc, form)));
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "let* variable declaration is not a proper list: ~A in ~A", 56),
			       var_and_val, object_to_string_truncated(sc, form)));
	}
      if (!is_null(cddr(var_and_val)))              /* (let* ((c 1 2)) ...) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "let* variable declaration has more than one value?: ~A in ~A", 60),
			     var_and_val, object_to_string_truncated(sc, form)));
      var = car(var_and_val);
      if (!is_symbol(var))                          /* (let* ((3 1)) 1) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_4(sc, wrap_string(sc, "bad variable name ~W in let* (it is ~A, not a symbol) in ~A", 59),
			     var, object_type_name(sc, var),
			     object_to_string_truncated(sc, form)));
      if (is_constant_symbol(sc, var))              /* (let* ((pi 3)) ...) */
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_star_symbol, var_and_val));

      if (symbol_is_in_small_symbol_set(sc, var))
	{
	  if (named_let) /* (let* loop ((a 1) (a 2)) ...) -- added 2-Dec-19 */
	    error_nr(sc, sc->syntax_error_symbol,
		     set_elist_3(sc, wrap_string(sc, "named let* parameter, ~A, is used twice in the parameter list in ~A", 67),
				 var, object_to_string_truncated(sc, form)));
	  /* currently (let* ((a 1) (a (+ a 1))) a) is 2, not an error */
	  shadowing = true;
	}
      add_symbol_to_small_symbol_set(sc, var);
      set_local(var);
    }
  end_small_symbol_set(sc);
  if (!is_null(vars))
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "let* variable list is not a proper list: ~A in ~A", 49),
			 vars, object_to_string_truncated(sc, form)));
  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_nr(sc, "stray dot in let* body: ~S", 26, cdr(code));

  if (shadowing)
    fxable = false;
  else
    for (vars = (named_let) ? cadr(code) : car(code); is_pair(vars); vars = cdr(vars))
      if (is_fxable(sc, cadar(vars)))
	set_fx_direct(cdar(vars), fx_choose(sc, cdar(vars), sc->curlet, let_star_symbol_is_safe));
      else fxable = false;

  if (named_let)
    {
      if (is_null(cadr(code)))
	{
	  pair_set_syntax_op(form, OP_NAMED_LET_NO_VARS);
	  set_opt1_pair(form, cdddr(form));
	}
      else
	{
	  pair_set_syntax_op(form, OP_NAMED_LET_STAR);
	  set_opt2_con(code, cadr(caadr(code)));
	}
      sc->value = cdr(code);
      if (is_null(car(sc->value)))                   /* (let* name () ... */
	{
	  const s7_pointer let_sym = car(code);
	  set_curlet(sc, make_let(sc, sc->curlet));
	  sc->code = T_Pair(cdr(sc->value));
	  add_slot_checked(sc, sc->curlet, let_sym, make_closure_unchecked(sc, sc->nil, sc->code, T_CLOSURE_STAR, 0));
	  set_curlet(sc, make_let(sc, sc->curlet));  /* inner let */
	  return(false);
	}
      set_curlet(sc, make_let(sc, sc->curlet));
      push_stack(sc, OP_LET_STAR1, code, cadr(code));
      sc->code = cadr(caadr(code));               /* first var val */
      return(true);
    }
  if (is_null(car(code)))
    {
      pair_set_syntax_op(form, OP_LET_NO_VARS);   /* (let* () ...) */
      set_curlet(sc, make_let(sc, sc->curlet));
      sc->code = T_Pair(cdr(code));
      return(false);
    }
  else
    if (is_null(cdar(code)))
      {
	check_let_one_var(sc, form, car(code));   /* (let* ((var...))...) -> (let ((var...))...) */
	if (optimize_op(form) >= OP_LET_NA_OLD)
	  {
	    if ((!in_heap(form)) &&
		(wrapped_body_is_safe(sc, sc->unused, cdr(code), true) >= safe_body))
	      set_opt3_let(code, make_semipermanent_let(sc, car(code)));
	    else
	      {
		set_optimize_op(form, optimize_op(form) + 1); /* *_old -> *_new */
		set_opt3_let(code, sc->rootlet);
	      }}}
    else  /* multiple variables */
      {
	if (fxable)
	  {
	    pair_set_syntax_op(form, OP_LET_STAR_NA);
	    if ((is_null(cddr(code))) &&
		(is_fxable(sc, cadr(code))))
	      {
		fx_annotate_arg(sc, cdr(code), sc->curlet);
		pair_set_syntax_op(form, OP_LET_STAR_NA_A);
	      }}
	else pair_set_syntax_op(form, OP_LET_STAR2);
	set_opt2_con(code, cadaar(code));
      }
  push_stack(sc, ((intptr_t)((shadowing) ? OP_LET_STAR_SHADOWED : OP_LET_STAR1)), code, car(code));
  /* args is the let body, saved for later, code is the list of vars+initial-values */
  sc->code = cadr(caar(code));
  /* caar(code) = first var/val pair, we've checked that all these guys are legit, so cadr of that is the value */
  return(true);
}

void check_letrec(s7_scheme *sc, bool letrec)
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer caller = (letrec) ? sc->letrec_symbol : sc->letrec_star_symbol;

  if ((!is_pair(code)) ||                     /* (letrec . 1) */
      (!is_list(car(code))))                  /* (letrec 1 ...) */
    syntax_error_with_caller_nr(sc, "~A: variable list is messed up: ~A", 34, caller, sc->code);

  if (!is_pair(cdr(code)))                    /* (letrec ()) */
    syntax_error_with_caller_nr(sc, "~A has no body: ~A", 18, caller, sc->code);

  begin_small_symbol_set(sc);
  for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
    {
      s7_pointer sym, var;
      if (!is_pair(vars))                     /* (letrec ((a 1) . 2) ...) */
	syntax_error_with_caller_nr(sc, "~A: improper list of variables? ~A", 34, caller, sc->code);

      var = car(vars);
      if (!is_pair(var))                     /* (letrec (1 2) #t) */
	syntax_error_with_caller_nr(sc, "~A: bad variable ~S (should be a pair (name value))", 51, caller, var);

      sym = car(var);
      if (!is_symbol(sym))
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_5(sc, wrap_string(sc, "bad variable name ~W in ~A (it is ~A, not a symbol) in ~A", 57),
			     sym, caller, object_type_name(sc, sym),
			     object_to_string_truncated(sc, sc->code)));
      if (is_constant_symbol(sc, sym))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, caller, vars));

      if (!is_pair(cdr(var)))                /* (letrec ((x . 1))...) */
	{
	  if (is_null(cdr(var)))             /* (letrec ((x)) x) */
	    syntax_error_with_caller_nr(sc, "~A: variable declaration has no value?: ~A", 42, caller, var);
	  syntax_error_with_caller_nr(sc, "~A: variable declaration is not a proper list?: ~A", 50, caller, var);
	}
      if (is_not_null(cddr(var)))            /* (letrec ((x 1 2 3)) ...) */
	syntax_error_with_caller_nr(sc, "~A: variable declaration has more than one value?: ~A", 53, caller, var);

      /* check for name collisions -- this is needed in letrec* else which of the two legit values does our "rec" refer to, so to speak */
      if (symbol_is_in_small_symbol_set(sc, sym))
	syntax_error_with_caller_nr(sc, "~A: duplicate identifier: ~A", 28, caller, sym);
      add_symbol_to_small_symbol_set(sc, sym);
      set_local(sym);
    }
  end_small_symbol_set(sc);

  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_with_caller_nr(sc, "stray dot in ~A body: ~S", 24, caller, cdr(code));

  for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
    if (is_fxable(sc, cadar(vars)))
      set_fx_direct(cdar(vars), fx_choose(sc, cdar(vars), sc->curlet, let_symbol_is_safe_or_listed));

  pair_set_syntax_op(sc->code, (letrec) ? OP_LETREC_UNCHECKED : OP_LETREC_STAR_UNCHECKED);
}

void check_let_temporarily(s7_scheme *sc)
{
  const s7_pointer form = sc->code, code = cdr(sc->code);
  bool all_fx, all_s7;

  if ((!is_pair(code)) ||                 /* (let-temporarily . 1) */
      (!is_list(car(code))))              /* (let-temporarily 1 ...) */
    syntax_error_nr(sc, "let-temporarily: variable list is messed up: ~A", 47, form);
  /* cdr(code) = body can be nil */

  all_fx = is_pair(car(code));
  all_s7 = all_fx;

  for (s7_pointer vars = car(code); is_not_null(vars); vars = cdr(vars))
    {
      s7_pointer var, sym;
      if (!is_pair(vars))                 /* (let-temporarily ((a 1) . 2) ...) */
	syntax_error_nr(sc, "let-temporarily: improper list of variables? ~A", 47, form);

      var = car(vars);
      if (!is_pair(var))                  /* (let-temporarily (1 2) #t) */
	syntax_error_nr(sc, "let-temporarily: bad variable ~S (it should be a pair (name value))", 67, var);

      sym = car(var);
      if (is_symbol(sym))
	{
	  if (is_constant_symbol(sc, sym)) /* (let-temporarily ((pi 3)) ...) */
	    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_3(sc, cant_bind_immutable_string, sc->let_temporarily_symbol, vars));
	}
      else
	if (!is_pair(sym))               /* (let-temporarily ((1 2)) ...) */
	  syntax_error_nr(sc, "let-temporarily: bad variable ~S (it should be a symbol or a pair)", 66, sym);

      if (!is_pair(cdr(var)))            /* (let-temporarily ((x . 1))...) */
	syntax_error_nr(sc, "let-temporarily: variable declaration value is messed up: ~S", 60, var);

      if (is_not_null(cddr(var)))        /* (let-temporarily ((x 1 2 3)) ...) */
	syntax_error_nr(sc, "let-temporarily: variable declaration has more than one value?: ~A", 66, var);

      if ((all_fx) &&
	  ((!is_symbol(sym)) || (!is_fxable(sc, cadr(var))))) /* if all_fx, each var is (symbol fxable-expr) */
	all_fx = false;
      if ((all_s7) &&
	  ((!is_pair(sym)) || (car(sym) != sc->starlet_symbol) ||
	   (!is_quoted_symbol(sc, cadr(sym))) || (is_keyword(cadr(cadr(sym)))) ||
	   (!is_fxable(sc, cadr(var)))))
	all_s7 = false;
    }
  if (!s7_is_proper_list(sc, cdr(code)))
    syntax_error_nr(sc, "stray dot in let-temporarily body: ~S", 37, cdr(code));

  if ((all_fx) || (all_s7))
    {
      pair_set_syntax_op(form, (all_fx) ? ((is_null(cdar(code))) ? OP_LET_TEMP_A : OP_LET_TEMP_NA) : OP_LET_TEMP_S7);
      for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
	fx_annotate_arg(sc, cdar(vars), sc->curlet);

      if ((optimize_op(form) == OP_LET_TEMP_A) && (is_pair(cdr(code))) && (is_null(cddr(code))) && (is_fxable(sc, cadr(code))))
	{
	  fx_annotate_arg(sc, cdr(code), sc->curlet);
	  pair_set_syntax_op(form, OP_LET_TEMP_A_A);
	}
      else
	if (all_s7) /* not OP_LET_TEMP_NA */
	  {
	    const s7_pointer var = caar(code);
	    if ((is_fxable(sc, cadr(var))) &&  /* code: ((((*s7* 'openlets) fxable-expr)) ...) */
		(is_null(cdar(code))))
	      {
		if ((is_quoted_symbol(sc, cadar(var))) &&
		    (starlet_symbol_id(cadr(cadar(var))) == sl_openlets)) /* (cadr(cadar(var)) == make_symbol_with_strlen(sc, "openlets"))) */
		  {
		    pair_set_syntax_op(form, OP_LET_TEMP_S7_OPENLETS);
		    set_opt1_pair(form, cdr(var));
		  }}}
      if ((is_fx_treeable(code)) && (curlet_has_slots(sc)))
	{
	  fx_curlet_tree(sc, code);
	  fx_curlet_tree_in(sc, code);
	}}
  else
    {
      pair_set_syntax_op(form, OP_LET_TEMP_UNCHECKED);
      if ((is_pair(car(code))) && (is_null(cdar(code))) && (is_pair(caar(code))))
	{
	  s7_pointer var = caar(code);
	  const s7_pointer val = cadr(var);
	  var = car(var);
	  if ((is_pair(var)) && (car(var) == sc->setter_symbol) && (is_pair(cdr(var))) && (is_pair(cddr(var))) && (val == sc->F))
	    {
	      /* (let-temporarily (((setter (slot-symbol cp) (slot-env cp)) #f)) ...) reactive.scm */
	      optimize_expression(sc, cadr(var), 0, sc->curlet, false);
	      optimize_expression(sc, caddr(var), 0, sc->curlet, false);
	      if ((is_fxable(sc, cadr(var))) && (is_fxable(sc, caddr(var))))
		{
		  fx_annotate_args(sc, cdr(var), sc->curlet);
		  pair_set_syntax_op(form, OP_LET_TEMP_SETTER);
		}}}}
}
