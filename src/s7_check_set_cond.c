#include "s7_internal.h"
#include "s7_check_set_cond.h"
#include "s7_fx.h"
#include "s7_safe.h"
#include "s7_optimizer_internal.h"
#include "s7_fx_choose.h"
#include "s7_eval.h"
#include "s7_error.h"









typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker);
void fx_curlet_tree(s7_scheme *sc, s7_pointer code);
bool is_proper_list_3(s7_scheme *sc, s7_pointer p);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
bool is_h_optimized(s7_pointer p);
s7_pointer fx_multiply_sa_wrapped(s7_scheme *sc, s7_pointer arg);

void check_cond(s7_scheme *sc)
{
  bool has_feed_to = false, result_fx = true, result_single = true;
  s7_pointer clauses;
  const s7_pointer code = cdr(sc->code), form = sc->code;

  if (!is_pair(code))                                           /* (cond) or (cond . 1) */
    syntax_error_nr(sc, "cond, but no body: ~A", 21, form);

  for (clauses = code; is_pair(clauses); clauses = cdr(clauses))
    if (!is_pair(car(clauses)))                                 /* (cond 1) or (cond (#t 1) 3) */
      error_nr(sc, sc->syntax_error_symbol,
	       set_elist_3(sc, wrap_string(sc, "every clause in cond must be a pair: ~S in ~A", 45),
			   car(clauses), object_to_string_truncated(sc, form)));
    else
      {
	const s7_pointer clause = car(clauses);
	if (!s7_is_proper_list(sc, cdr(clause)))                /* (cond (xxx . 1)) */
	  error_nr(sc, sc->syntax_error_symbol,
		   set_elist_3(sc, wrap_string(sc, "stray dot? ~S in ~A", 19),
			       clause, object_to_string_truncated(sc, form)));
	if (is_pair(cdr(clause)))
	  {
	    if (is_pair(cddr(clause))) result_single = false;
	    if (is_undefined_feed_to(sc, cadr(clause)))
	      {
		has_feed_to = true;
		if (!is_pair(cddr(clause)))                    /* (cond (#t =>)) or (cond (#t => . 1)) */
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_3(sc, wrap_string(sc, "cond: '=>' target missing?  ~S in ~A", 36),
				       clauses, object_to_string_truncated(sc, form)));
		if (is_pair(cdddr(clause)))                    /* (cond (1 => + abs)) */
		  error_nr(sc, sc->syntax_error_symbol,
			   set_elist_3(sc, wrap_string(sc, "cond: '=>' has too many targets: ~S in ~A", 41),
				       clauses, object_to_string_truncated(sc, form)));
	      }}
	else result_single = false;
      }
  if (is_not_null(clauses))                                     /* (cond ((1 2)) . 1) */
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond: stray dot? ~S", 19), form));

  for (clauses = code; is_pair(clauses); clauses = cdr(clauses))
    {
      s7_pointer clause = car(clauses);
      /* clear_has_fx(clause); */ /* a kludge -- if has_fx here (and not re-fx'd below), someone messed up earlier -- but was fx_treeable set? */
      if (is_fxable(sc, car(clause)))
	fx_annotate_arg(sc, clause, sc->curlet);
      for (clause = cdr(clause); is_pair(clause); clause = cdr(clause))
	if (!has_fx(clause))
	  {
	    s7_function func = fx_choose(sc, clause, sc->curlet, let_symbol_is_safe);
	    if (func) set_fx_direct(clause, func); else result_fx = false;
	  }}
  if ((is_fx_treeable(code)) && (curlet_has_slots(sc))) fx_curlet_tree(sc, code);

  if (has_feed_to)
    {
      pair_set_syntax_op(form, OP_COND_UNCHECKED);
      if (is_null(cdr(code)))
	{
	  const s7_pointer arg2 = caddar(code);
	  if ((is_proper_list_3(sc, arg2)) &&
	      (car(arg2) == sc->lambda_symbol))
	    {
	      const s7_pointer arg = cadr(arg2);
	      if ((is_pair(arg)) &&
		  (is_null(cdr(arg))) &&
		  (is_symbol(car(arg)))) /* (define (hi) (cond (#t => (lambda (s) s)))) looking at (s) */
		{
		  set_opt2_lambda(code, arg2);  /* (lambda ...) above */
		  pair_set_syntax_op(form, OP_COND_FEED);
		}}}}
  else
    {
      s7_pointer clause;
      bool xopt = true;
      int32_t i;
      pair_set_syntax_op(form, OP_COND_SIMPLE);
      for (i = 0, clause = code; xopt && (is_pair(clause)); i++, clause = cdr(clause))
	xopt = ((has_fx(car(clause))) && (is_pair(cdar(clause))));
      if (xopt)
	{
	  pair_set_syntax_op(form, (result_fx) ? OP_COND_NA_NA : ((result_single) ? OP_COND_NA_NP_O : OP_COND_NA_NP));
          if (result_single)
	    {
	      if (i == 2)
		{
		  s7_pointer p = caadr(code);
		  if ((p == sc->T) || ((p == sc->else_symbol) && (is_global(sc->else_symbol))))
		    pair_set_syntax_op(form, OP_COND_NA_2E);
		}
	      else
		if (i == 3)
		  {
		    s7_pointer p = caaddr(code);
		    if ((p == sc->T) || ((p == sc->else_symbol) && (is_global(sc->else_symbol))))
		      pair_set_syntax_op(form, OP_COND_NA_3E);
		  }}}
      else
	if (result_single)
	  pair_set_syntax_op(form, OP_COND_SIMPLE_O);
    }
  set_opt3_any(code, caar(code));
}

void check_set(s7_scheme *sc)
{
  const s7_pointer form = sc->code, code = cdr(sc->code);
  s7_pointer settee, value;
  if (!is_pair(code))
    {
      if (is_null(code))                                             /* (set!) */
	syntax_error_nr(sc, "set!: not enough arguments: ~A", 30, form);
      syntax_error_nr(sc, "set!: stray dot? ~A", 19, form);          /* (set! . 1) */
    }
  settee = car(code);

  if (!is_pair(cdr(code)))
    {
      if (is_null(cdr(code)))                                        /* (set! var) */
	syntax_error_nr(sc, "set!: not enough arguments: ~A", 30, form);
      syntax_error_nr(sc, "set!: stray dot? ~A", 19, form);          /* (set! var . 1) */
    }
  value = cadr(code);                                                /* the value has not yet been evaluated */

  if ((is_not_null(cddr(code))) ||                                   /* (set! var 1 2) */
      ((is_pair(value)) &&
       (car(value) == sc->values_symbol) &&                          /* (set! var (values...) but 0 or 1 arg is ok */
       (is_pair(cdr(value))) &&                                      /*    this can be fooled if we rename values, etc */
       (is_pair(cddr(value)))))
    syntax_error_nr(sc, "~A: too many arguments to set!", 30, form);

  if (is_pair(settee))
    {
      if ((is_pair(car(settee))) &&
	  (!is_list(cdr(settee))))                                   /* (set! ('(1 2) . 0) 1) */
	syntax_error_nr(sc, "improper list of arguments to set!: ~A", 38, form);
      if (!s7_is_proper_list(sc, settee))                            /* (set! ("hi" . 1) #\a) or (set! (#(1 2) . 1) 0) */
	syntax_error_nr(sc, "set! target is an improper list: (set! ~A ...)", 46, settee);
    }
  else
    if (!is_symbol(settee))                                          /* (set! 12345 1) */
      error_nr(sc, sc->syntax_error_symbol,                          /* (set! #_abs 32) -> "error: set! can't change #_abs (a c-function)" */
	       (is_c_function(settee)) ? set_elist_2(sc, wrap_string(sc, "set! can't change ~S (a c-function)", 35), settee) :
	       set_elist_4(sc, wrap_string(sc, "set! can't change ~S (~A), ~S", 29), settee, sc->type_names[type(settee)], form));

    else
      if (is_keyword(settee))                                        /* (set! :hi 3) */
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "set!: can't change keyword's value: ~S in ~S", 44), settee, form));

  if (is_pair(settee))                                               /* here we have (set! (...) ...) */
    {
      pair_set_syntax_op(form, OP_SET_UNCHECKED); /* if not pair car, op_set_normal below */
      if (is_symbol(car(settee)))
	{
	  if (is_null(cdr(settee)))                                  /* (set! (symbol) ...) */
	    {
	      if (is_fxable(sc, value))
		{
		  pair_set_syntax_op(form, OP_SET_opSq_A);           /* (set! (symbol) fxable) */
		  fx_annotate_arg(sc, cdr(code), sc->curlet);        /* cdr(code) = value */
		}}
	  else
	    if (is_null(cddr(settee))) /* we check cddr(code) above */  /* this leaves (set! (vect i j) 1) unhandled so we go to OP_SET_UNCHECKED */
	      {
		const s7_pointer index = cadr(settee);
		if (is_fxable(sc, index))
		  {
		    if ((car(settee) == sc->let_ref_symbol) && (!is_pair(cddr(settee)))) /* perhaps also check for hash-table-ref */
		      /* (let () (define (func) (catch #t (lambda () (set! (let-ref (list 1)) 1)) (lambda args 'error))) (func) (func)) */
		      error_nr(sc, sc->wrong_number_of_args_symbol,
			       set_elist_2(sc, wrap_string(sc, "set!: not enough arguments for let-ref: ~S", 42), sc->code));
		    fx_annotate_arg(sc, cdr(settee), sc->curlet);    /* cdr(settee) -> index */
		    if (is_fxable(sc, value))
		      {
			pair_set_syntax_op(form, OP_SET_opSAq_A);   /* (set! (symbol fxable) fxable) */
			/* perhaps: if "S" is a known function (etc), split this -- the runtime check for a macro here is very expensive
			 *   fprintf(stderr, "(set! %s %s)\n", display(settee), display(value));
			 *   S=vector[tnum]/hash-table/c_func/s7/setter[tset]/var-*[lt]/c-obj[tobj]/dilambda[tstar]
			 * so, if not any_macro OP_SET_opFAq_A else OP_SET_opMAq_A? or just the latter
			 * also (set! (car a) b) -> (set-car! a b), (set! (cfunc a) b) -> ((setter cfunc) a b)
			 * set_opsaq_a as "unknown" equivalent -> all the special cases which check just their case, maybe a no-parcel option
                         */
			fx_annotate_arg(sc, cdr(code), sc->curlet); /* cdr(code) -> value */

			if (car(settee) == sc->starlet_symbol)      /* (set! (*s7* 'field) value) */
			  {
			    s7_pointer sym = (is_symbol(index)) ?
			                       ((is_keyword(index)) ? keyword_symbol(index) : index) :
                                               ((is_quoted_symbol(sc, index)) ? cadr(index) : index);
			    if ((is_symbol(sym)) && (starlet_symbol_id(sym) != sl_no_field))
			      {
				/* perhaps preset field -> op_print_length_set[misc?]|safety[tstar] etc */
				set_safe_optimize_op(form, OP_IMPLICIT_STARLET_SET_S);
				set_opt3_sym(form, sym);
			      }}}
		    else pair_set_syntax_op(form, OP_SET_opSAq_P);  /* (set! (symbol fxable) any) */
		  }}
	    else
	      if ((is_null(cdddr(settee))) &&
		  (car(settee) != sc->with_let_symbol))             /* (set! (with-let lt a) 32) needs to be handled by op_set_with_let_1 */
		{
		  const s7_pointer index1 = cadr(settee), index2 = caddr(settee);
		  if ((is_fxable(sc, index1)) && (is_fxable(sc, index2)))
		    {
		      fx_annotate_args(sc, cdr(settee), sc->curlet);   /* cdr(settee) -> index1 and 2 */
		      if (is_fxable(sc, value))
			{
			  pair_set_syntax_op(form, OP_SET_opSAAq_A);   /* (set! (symbol fxable fxable) fxable) */
			  fx_annotate_arg(sc, cdr(code), sc->curlet);  /* cdr(code) -> value */
			}
		      else pair_set_syntax_op(form, OP_SET_opSAAq_P);  /* (set! (symbol fxable fxable) any) */
		    }}}
      return;
    }
  pair_set_syntax_op(form, OP_SET_NORMAL);
  if (is_symbol(settee))
    {
      const s7_pointer slot = s7_slot(sc, settee);
      if ((is_slot(slot)) &&
	  (!slot_has_setter(slot)) &&
	  (!is_immutable(slot)) &&
	  (!is_syntactic_symbol(settee)) &&
	  (!s7_tree_memq(sc, sc->setter_symbol, value))) /* (set! x (set! (setter 'x) ...) ...)! */
	{
	  if (is_normal_symbol(value))
	    {
	      const s7_pointer slot1 = s7_slot(sc, value);
	      if ((is_slot(slot1)) && (!slot_has_setter(slot1)))
		{
		  pair_set_syntax_op(form, OP_SET_S_S);
		  set_opt2_sym(code, value);
		}}
	  else
	    if ((!is_pair(value)) ||
		((is_quote(sc, car(value))) && (is_pair(cdr(value))))) /* (quote . 1) ? */
	      {
		pair_set_syntax_op(form, OP_SET_S_C);
		set_opt1_con(code, (is_pair(value)) ? cadr(value) : value); /* collision if ((values set!) x 32) code: (x 32) value: 32, opt2: fx_s, opt1|3 is free */
	      }
	    else
	      {
		const s7_pointer cddr_value = (is_pair(cdr(value))) ? cddr(value) : NULL;
		pair_set_syntax_op(form, OP_SET_S_P);
		if (is_optimized(value))
		  {
		    if (optimize_op(value) == HOP_SAFE_C_SS)
		      {
			if (settee == cadr(value))
			  {
			    pair_set_syntax_op(form, OP_INCREMENT_SS);
			    /* fx_annotate_arg(sc, cddr_value, sc->curlet); */ /* this sets fx_proc(cddr_value) */
			    set_opt2_pair(code, cddr_value);
			  }
			else
			  {
			    pair_set_syntax_op(form, OP_SET_S_A);
			    fx_annotate_arg(sc, cdr(code), sc->curlet);
			  }}
		    else
		      {
			if (is_fxable(sc, value))
			  {
			    pair_set_syntax_op(form, OP_SET_S_A);
			    fx_annotate_arg(sc, cdr(code), sc->curlet);
			  }
			if ((is_safe_c_op(optimize_op(value))) &&
			    (is_pair(cdr(value))) &&
			    (settee == cadr(value)) &&
			    (!is_null(cddr_value)))
			  {
			    if (is_null(cdddr(value)))
			      {
				if (is_fxable(sc, caddr(value)))
				  { /* a=symbol case does happen here */
				    pair_set_syntax_op(form, (is_symbol(caddr(value))) ? OP_INCREMENT_SS : OP_INCREMENT_SA);
				    fx_annotate_arg(sc, cddr_value, sc->curlet); /* this sets fx_proc(arg) -- usually set much earlier in optimize_lambda? */

				    /* an experiment */
				    if ((has_fx(cddr_value)) && (fx_proc(cddr_value) == fx_multiply_sa))
				      set_fx_direct(cddr_value, fx_multiply_sa_wrapped);

				    set_opt2_pair(code, cddr_value);
				  }}
			    else
			      if ((is_null(cddddr(value))) &&
				  (is_fxable(sc, caddr(value))) &&
				  (is_fxable(sc, cadddr(value))))
				{
				  pair_set_syntax_op(form, OP_INCREMENT_SAA);
				  fx_annotate_args(sc, cddr_value, sc->curlet);
				  /* fx_annotate_arg(sc, cdddr(value), sc->curlet); */
				  set_opt2_pair(code, cddr_value);
				}}}}
		if ((is_h_optimized(value)) &&
		    (is_safe_c_op(optimize_op(value))) &&    /* else might not be opt1_cfunc? (opt1_lambda probably) */
		    (!is_unsafe(value)) &&                   /* is_unsafe(value) can happen! */
		    (!is_null(cdr(value))))                  /* (set! x (y)) */
		  {
		    if (is_not_null(cddr_value))
		      {
			if ((caddr(value) == int_one) &&
			    (cadr(value) == settee))
			  {
			    if (opt1_cfunc(value) == sc->add_x1)
			      pair_set_syntax_op(form, OP_INCREMENT_BY_1);
			    else
			      if (opt1_cfunc(value) == sc->subtract_x1)
				pair_set_syntax_op(form, OP_DECREMENT_BY_1);
			  }
			else
			  if ((cadr(value) == int_one) &&
			      (caddr(value) == settee) &&
			      (opt1_cfunc(value) == sc->add_1x))
			    pair_set_syntax_op(form, OP_INCREMENT_BY_1);
			  else
			    if ((settee == caddr(value)) &&
				(is_safe_symbol(sc, cadr(value))) &&
				(car(value) == sc->cons_symbol))
			      {
				pair_set_syntax_op(form, OP_SET_CONS);
				set_opt2_sym(code, cadr(value));
			      }}}}}}
}
