#include "s7_internal.h"
typedef enum {opt_bad, opt_ok, opt_oops} opt_t;
#include "s7_op_unknown.h"
#include "s7_error.h"
#include "s7_fx_choose.h"
#include "s7_optimizer_internal.h"
#include "s7_fx.h"
#include "s7_eval_args.h"
#include "s7_closure.h"
#include "s7_tvec_ops.h"
#include "s7_optimize_func.h"
#include "s7_fx_tree.h"
#include "s7_safe.h"
#include "s7_apply.h"
#include "s7_gc.h"







#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
void fx_curlet_tree(s7_scheme *sc, s7_pointer code);



/* Functions migrated from src/s7.c */
void op_c_a(s7_scheme *sc)
{
  sc->value = fx_call(sc, cdr(sc->code)); /* gc protect result before list_1 */
  sc->args = list_1(sc, sc->value);
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

void op_c_s(s7_scheme *sc)
{
  sc->args = list_1(sc, lookup_checked(sc, cadr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

bool fixup_unknown_op(s7_scheme *sc, s7_pointer code, s7_pointer func, opcode_t op)
{
  set_optimize_op(code, op);
  if (is_any_closure(func))
    set_opt1_lambda_add(code, func);
  return(true); /* for easier break from switch */
}

bool unknown_unknown(s7_scheme *sc, s7_pointer code, opcode_t op)
{
  if ((is_symbol(car(code))) &&
      (!is_bound_symbol(sc, car(code))))
    unbound_variable_error_nr(sc, car(code));
  set_optimize_op(code, op);
  return(true);
}

bool is_immutable_and_stable(s7_scheme *sc, s7_pointer func)
{
  if (symbol_ctr(func) != 1) /* protect against (define-constant (p) (define-constant (p) ...)) */
    return(false);
  if ((is_defined_global(func)) && (is_immutable_slot(global_slot(func))))
    return(true);
  for (s7_pointer let = sc->curlet; let; let = let_outlet(let))
    if ((is_funclet(let)) && (funclet_function(let) != func))
      return(false);
  return(is_immutable_slot(s7_t_slot(sc, func)));
}

bool op_unknown(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) /* can be NULL if unbound variable */
    unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s %s\n", __func__, display_truncated(func), s7_type_names[type(func)]);

  switch (type(func))
    {
    case T_CLOSURE:
    case T_CLOSURE_STAR:
      if (!has_methods(func))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  if (is_null(closure_pars(func)))
	    {
	      const s7_pointer body = closure_body(func);
	      const bool one_form = is_null(cdr(body));
	      const bool safe_case = is_safe_closure(func);
	      set_opt1_lambda_add(code, func);
	      if (one_form)
		{
		  if ((safe_case) && (is_fxable(sc, car(body))))
		    {
		      set_safe_closure(func);   /* safe because no args so no reference to funclet? needed because op_safe_thunk_a will check for it */
		      fx_annotate_arg(sc, body, sc->curlet);
		      set_safe_optimize_op(code, hop + OP_SAFE_THUNK_A);
		      set_closure_one_form_fx_arg(func);
		      sc->value = fx_safe_thunk_a(sc, sc->code);
		      return(false);
		    }
		  clear_has_fx(code);
		}
	      set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_THUNK : ((one_form) ? OP_THUNK_O : OP_THUNK)));
	      return(true);
	    }
	  if (is_closure_star(func))
	    {
	      set_safe_optimize_op(code, hop + ((is_safe_closure(func)) ? OP_SAFE_CLOSURE_STAR_NA_0 : OP_CLOSURE_STAR_NA));
	      set_opt1_lambda_add(code, func);
	      return(true);
	    }}
      break;

    case T_GOTO:                          return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO));
    case T_ITERATOR:                      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_ITERATE));
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default:
      if ((is_symbol(car(code))) &&
	  (!is_bound_symbol(sc, car(code))))
	unbound_variable_error_nr(sc, car(code));
    }
  return(fixup_unknown_op(sc, code, func, OP_S));
}

bool fxify_closure_star_g(s7_scheme *sc, s7_pointer clo, s7_pointer code)
{
  if ((!has_methods(clo)) &&
      (closure_star_arity_to_int(sc, clo) != 0))
    {
      const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
      const bool safe_case = is_safe_closure(clo);
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      set_opt3_arglen(cdr(code), 1);
      if ((safe_case) && (is_null(cdr(closure_pars(clo)))))
	set_optimize_op(code, hop + OP_SAFE_CLOSURE_STAR_A1);
      else
	if (lambda_has_simple_defaults(clo))
	  {
	    if (arglist_has_rest(sc, closure_pars(clo)))
	      fixup_unknown_op(sc, code, clo, hop + ((safe_case) ? OP_SAFE_CLOSURE_STAR_NA_1 : OP_CLOSURE_STAR_NA));
	    else fixup_unknown_op(sc, code, clo, hop + ((safe_case) ?
							((is_null(cdr(closure_pars(clo)))) ? OP_SAFE_CLOSURE_STAR_A1 : OP_SAFE_CLOSURE_STAR_A) : OP_CLOSURE_STAR_A));
	    return(true);
	  }
      fixup_unknown_op(sc, code, clo, hop + ((safe_case) ? OP_SAFE_CLOSURE_STAR_NA_1 : OP_CLOSURE_STAR_NA));
      return(true);
    }
  return(false);
}

bool op_unknown_closure_s(s7_scheme *sc, s7_pointer clo, s7_pointer code)
{
  const s7_pointer body = closure_body(clo);
  const bool one_form = is_null(cdr(body));
  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
  clear_has_fn(code);
  set_opt2_sym(code, cadr(code));

  /* code here might be (clo x) where clo is passed elsewhere as a function parameter,
   *   first time through we look it up, find a safe-closure and optimize as (say) safe_closure_s_a,
   *   next time it is something else, etc.  Rather than keep optimizing it locally, we need to
   *   back out: safe_closure_s_* -> safe_closure_s -> closure_s -> op_s_g.  Ideally we'd know
   *   this was a parameter or whatever.  The tricky case is local letrec(f) calling clo which initially
   *   thinks it is not safe, then later is set safe correctly, now outer func is called again,
   *   this time clo is safe, and we're ok from then on.
   */
  if (is_unknopt(code))
    {
      switch (op_no_hop(code))
	{
	case OP_CLOSURE_S:
	  set_optimize_op(code, (is_safe_closure(clo)) ? ((one_form) ? OP_SAFE_CLOSURE_S_O : OP_SAFE_CLOSURE_S) :  OP_S_G); break;
	case OP_CLOSURE_S_O:
	case OP_SAFE_CLOSURE_S:
	  set_optimize_op(code, ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S)); break;
	case OP_SAFE_CLOSURE_S_O:
	case OP_SAFE_CLOSURE_S_A:
	case OP_SAFE_CLOSURE_S_TO_S:
	case OP_SAFE_CLOSURE_S_TO_SC:
	  set_optimize_op(code, (is_safe_closure(clo)) ?
			  ((one_form) ? OP_SAFE_CLOSURE_S_O : OP_SAFE_CLOSURE_S) :
			  ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S));
	  break;
	default:
	  set_optimize_op(code, OP_S_G); break;
	}
      set_opt1_lambda_add(code, clo);
      return(true);
    }
  if (!is_safe_closure(clo))
    set_optimize_op(code, hop + ((one_form) ? OP_CLOSURE_S_O : OP_CLOSURE_S));
  else
    if (!is_null(cdr(body)))
      set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_S);
    else
      if (is_fxable(sc, car(body)))
	fxify_closure_s(sc, clo, code, sc->curlet, hop);
      else set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_S_O);
  /* hop if is_constant(sc, car(code)) is not foolproof here (see t967.scm):
   *    (define (f) (define-constant (f1) ... (f1))...) where each call on f makes a different f1
   */
  set_is_unknopt(code);
  set_opt1_lambda_add(code, clo);
  return(true);
}

bool op_unknown_s(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));
  if ((S7_DEBUGGING) && (!is_normal_symbol(cadr(code)))) fprintf(stderr, "%s[%d]: not a symbol: %s\n", __func__, __LINE__, display(code));
  if ((!is_any_macro(func)) &&   /* if func is a macro, its argument can be unbound legitimately */
      (!is_bound_symbol(sc, cadr(code))))
    return(unknown_unknown(sc, sc->code, (is_normal_symbol(cadr(sc->code))) ? OP_CLEAR_OPTS : OP_S_G));
  if ((is_unknopt(code)) && (!is_closure(func)))
    return(fixup_unknown_op(sc, code, func, OP_S_G));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 1)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      set_class_and_fn_proc(code, func);
      if ((is_safe_procedure(func)) || (c_function_call(func) == g_values))
	{
	  set_optimize_op(code, OP_SAFE_C_S);
	  sc->value = fx_c_s(sc, sc->code);
	}
      else
	{
	  set_optimize_op(code, OP_C_S);
	  op_c_s(sc);
	}
      return(false);

    case T_CLOSURE:
      if ((!has_methods(func)) && (closure_arity_to_int(sc, func) == 1))
	return(op_unknown_closure_s(sc, func, code));
      break;

    case T_CLOSURE_STAR:
      if (fxify_closure_star_g(sc, func, code)) return(true);
      break;

    case T_GOTO:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      set_opt3_arglen(cdr(code), 1);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO_A));

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_A));

    case T_STRING:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_STRING_REF_A));

    case T_PAIR:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_A));

    case T_C_OBJECT:
      if (s7_is_aritable(sc, func, 1))
	{
	  fx_annotate_arg(sc, cdr(code), sc->curlet);
	  return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_C_OBJECT_REF_A));
	}
      break;

    case T_LET:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_A));

    case T_HASH_TABLE:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_A));

    case T_CONTINUATION:
      fx_annotate_arg(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_CONTINUATION_A));

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_slot(s7_t_slot(sc, car(code)))))
    unbound_variable_error_nr(sc, car(code));
  return(fixup_unknown_op(sc, code, func, OP_S_G));
}

bool op_unknown_a(s7_scheme *sc)
{
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 1)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      clear_has_fx(code);
      set_class_and_fn_proc(code, func);
      if (is_safe_procedure(func))
	{
	  set_optimize_op(code, OP_SAFE_C_A);
	  sc->value = fx_c_a(sc, code);
	}
      else
	{
	  set_optimize_op(code, OP_C_A);
	  op_c_a(sc);
	}
      return(false);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == 1))
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));

	  fxify_closure_a(sc, func, one_form, safe_case, hop, code, sc->curlet);
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if (fxify_closure_star_g(sc, func, code)) return(true);
      break;

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_A));

    case T_STRING:       return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_STRING_REF_A));
    case T_PAIR:         return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_A));
    case T_C_OBJECT:     return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_C_OBJECT_REF_A));
    case T_HASH_TABLE:   return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_A));
    case T_GOTO:         return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_GOTO_A));
    case T_CONTINUATION: return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_CONTINUATION_A));
    case T_BACRO:
    case T_MACRO:        return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR:
    case T_MACRO_STAR:   return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    case T_LET:
      {
	const s7_pointer arg1 = cadr(code);
	if ((is_quoted_symbol(sc, arg1)) || (is_symbol_and_keyword(arg1)))
	  {
	    s7_pointer sym = (is_pair(arg1)) ? cadr(arg1) : arg1;
	    if (is_keyword(sym)) sym = keyword_symbol(sym);
	    set_opt3_con(code, sym);
	    return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_C));
	  }
	return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_LET_REF_A)); /* "A" might be a symbol */
      }

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_bound_symbol(sc, car(code))))
    unbound_variable_error_nr(sc, car(code));
  return(fixup_unknown_op(sc, code, func, OP_S_A)); /* closure with methods etc */
}

bool op_unknown_gg(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  bool s1, s2;
  const s7_pointer code = sc->code, func = sc->last_function;
  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  s1 = is_normal_symbol(cadr(code));
  if ((s1) &&
      (!is_bound_symbol(sc, cadr(code))))
    return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
  s2 = is_normal_symbol(caddr(code));
  if ((s2) &&
      (!is_bound_symbol(sc, caddr(code))))
    return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 2)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (s1)
	    {
	      set_optimize_op(code, (s2) ? OP_SAFE_C_SS : OP_SAFE_C_SC);
	      if (s2)
		set_opt1_sym(cdr(code), caddr(code));
	      else set_opt1_con(cdr(code), caddr(code));
	    }
	  else
	    {
	      set_optimize_op(code, (s2) ? OP_SAFE_C_CS : OP_SAFE_C_NC);
	      if (s2)
		set_opt1_con(cdr(code), (is_pair(cadr(code))) ? cadadr(code) : cadr(code)); /* set_opt2_sym(cdr(code), caddr(code)); */
	    }}
      else
	{
	  set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	}
      set_opt3_arglen(cdr(code), 2);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if (has_methods(func)) break;
      if (closure_arity_to_int(sc, func) == 2)
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));

	  if ((s1) && (s2))
	    {
	      set_opt2_sym(code, caddr(code));
	      if (!one_form)
		set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SS : OP_CLOSURE_SS));
	      else
		if (!safe_case)
		  set_optimize_op(code, hop + OP_CLOSURE_SS_O);
		else
		  if (!is_fxable(sc, car(body)))
		    set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_SS_O);
		  else
		    {
		      fx_annotate_arg(sc, body, sc->curlet);
		      fx_tree(sc, body, car(closure_pars(func)), cadr(closure_pars(func)), NULL, false);
		      set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_SS_A);
		      set_closure_one_form_fx_arg(func);
		    }}
	  else
	    if (s1)
	      {
		set_opt2_con(code, caddr(code));
		if (one_form)
		  set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SC_O : OP_CLOSURE_SC_O));
		else set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_SC : OP_CLOSURE_SC));
	      }
	    else
	      {
		set_opt3_arglen(cdr(code), 2);
		fx_annotate_args(sc, cdr(code), sc->curlet);
		if (safe_case)
		  set_safe_optimize_op(code, hop + ((one_form) ? OP_SAFE_CLOSURE_AA_O : OP_SAFE_CLOSURE_AA));
		else set_safe_optimize_op(code, hop + ((one_form) ? OP_CLOSURE_AA_O : OP_CLOSURE_AA));
	      }
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if ((closure_star_arity_to_int(sc, func) != 0) &&
	  (closure_star_arity_to_int(sc, func) != 1))
	{
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if (!has_methods(func))
	    {
	      fixup_closure_star_aa(sc, func, code, (is_immutable_and_stable(sc, car(code))) ? 1 : 0);
	      set_opt1_lambda_add(code, func);
	    }
	  else set_optimize_op(code, OP_S_AA);
	  return(true);
	}
      break;

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_PAIR: case T_COMPLEX_VECTOR:
      set_opt3_arglen(cdr(code), 2);
      fx_annotate_args(sc, cdr(code), sc->curlet);
      if ((!is_pair(func)) && (vector_rank(func) != 2))
	return(fixup_unknown_op(sc, code, func, OP_S_AA));
      return(fixup_unknown_op(sc, code, func, (is_pair(func)) ? OP_IMPLICIT_PAIR_REF_AA : OP_IMPLICIT_VECTOR_REF_AA));

    case T_HASH_TABLE:
      fx_annotate_args(sc, cdr(code), sc->curlet);
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_AA));

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(car(code))) &&
      (!is_slot(s7_t_slot(sc, car(code)))))
    unbound_variable_error_nr(sc, car(code));
  fx_annotate_args(sc, cdr(code), sc->curlet);
  return(fixup_unknown_op(sc, code, func, OP_S_AA));
}

bool op_unknown_ns(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function;
  const int32_t num_args = opt3_arglen(cdr(code));

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  for (s7_pointer arg = cdr(code); is_pair(arg); arg = cdr(arg))
    if (!is_bound_symbol(sc, car(arg)))
      unbound_variable_error_nr(sc, car(arg));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (num_args == 3)
	    {
	      set_safe_optimize_op(code, OP_SAFE_C_SSS);
	      set_opt1_sym(cdr(code), caddr(code));
	      set_opt2_sym(cdr(code), cadddr(code));
	    }
	  else set_safe_optimize_op(code, OP_SAFE_C_NS);
	}
      else
	{
	  set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	}
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  const bool one_form = is_null(cdr(closure_body(func)));
	  const bool safe_case = is_safe_closure(func);
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if (num_args == 3)
	    return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_3S : ((one_form) ? OP_CLOSURE_3S_O : OP_CLOSURE_3S))));
	  if (num_args == 4)
	    return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_NS : ((one_form) ? OP_CLOSURE_4S_O : OP_CLOSURE_4S))));
	  return(fixup_unknown_op(sc, code, func, hop + ((safe_case) ? OP_SAFE_CLOSURE_NS : ((num_args == 5) ? OP_CLOSURE_5S : OP_CLOSURE_NS))));
	}
      break;

    case T_CLOSURE_STAR:
      if ((!has_methods(func)) &&
	  ((closure_star_arity_to_int(sc, func) < 0) || ((closure_star_arity_to_int(sc, func) * 2) >= num_args)))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if ((is_safe_closure(func)) && (num_args == 3) && (closure_star_arity_to_int(sc, func) == 3))
	    return(fixup_unknown_op(sc, code, func, OP_SAFE_CLOSURE_STAR_3A));
	  return(fixup_unknown_op(sc, code, func, hop + ((is_safe_closure(func)) ? OP_SAFE_CLOSURE_STAR_NA : OP_CLOSURE_STAR_NA)));
	}
      break;

    case T_BACRO: case T_MACRO:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR:
      return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

      /* PERHAPS: vector, but need op_implicit_vector_ns? */
    default: break;
    }
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}

bool op_unknown_aa(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function, head = car(sc->code);

  if (!func) unbound_variable_error_nr(sc, head);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s %s\n", __func__, display_truncated(func));

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, 2)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func)) /* why is this different from unknown_a and unknown_na? */
	{
	  if (!safe_c_aa_to_ag_ga(sc, code, 0))
	    {
	      set_safe_optimize_op(code, OP_SAFE_C_AA);
	      set_opt3_pair(code, cddr(code));
	    }}
      else set_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == 2))
	{
	  const s7_pointer body = closure_body(func);
	  const bool safe_case = is_safe_closure(func);
	  const int32_t hop = (is_immutable_and_stable(sc, head)) ? 1 : 0;
	  const bool one_form = is_null(cdr(body));
	  if (!one_form)
	    set_safe_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_AA : OP_CLOSURE_AA));
	  else
	    if (!safe_case)
	      set_optimize_op(code, hop + OP_CLOSURE_AA_O);
	    else
	      if (!is_fxable(sc, car(body)))
		set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_AA_O);
	      else
		{
		  fx_annotate_arg(sc, body, sc->curlet);
		  set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_AA_A);
		  set_closure_one_form_fx_arg(func);
		}
	  if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if (!has_methods(func))
	{
	  fixup_closure_star_aa(sc, func, code, (is_immutable_and_stable(sc, head)) ? 1 : 0);
	  set_opt1_lambda_add(code, func);
	}
      else set_optimize_op(code, OP_S_AA);
      return(true);

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      if (vector_rank(func) != 2)
	return(fixup_unknown_op(sc, code, func, OP_S_AA));
      return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_VECTOR_REF_AA));

    case T_PAIR:       return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_PAIR_REF_AA));
    case T_HASH_TABLE: return(fixup_unknown_op(sc, code, func, OP_IMPLICIT_HASH_TABLE_REF_AA));
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));

    default: break;
    }
  if ((is_symbol(head)) &&
      (!is_bound_symbol(sc, head)))
    unbound_variable_error_nr(sc, head);
  return(fixup_unknown_op(sc, code, func, OP_S_AA));
}

bool is_normal_happy_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (!is_normal_symbol(sym))
    return(false);
  if (!is_bound_symbol(sc, sym)) unbound_variable_error_nr(sc, sym);
  return(true);
}

bool op_unknown_na(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function;
  const int32_t num_args = (is_pair(cdr(code))) ? opt3_arglen(cdr(code)) : 0;

  if (!func) unbound_variable_error_nr(sc, car(sc->code));
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s\n", __func__, __LINE__, display_truncated(func), display_truncated(sc->code));
  if (num_args == 0) return(fixup_unknown_op(sc, code, func, OP_S));  /* via op_closure*-fx where original had 0 args, safe case -> op_safe_closure*_0 */

  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (is_safe_procedure(func))
	{
	  if (num_args == 3)
	    {
	      int32_t pairs = 0, symbols = 0, quotes = 0; /* specialize aaa->ssc etc, this makes less difference than I expected */
	      for (s7_pointer p = cdr(code); is_pair(p); p = cdr(p))
		{
		  const s7_pointer arg = car(p);
		  if (is_normal_happy_symbol(sc, arg))
		    symbols++;
		  else
		    if (is_pair(arg))
		      {
			pairs++;
			if (is_proper_quote(sc, arg))
			  quotes++;
		      }}
	      if (optimize_safe_c_func_three_args(sc, code, func, 0 /* hop */, pairs, symbols, quotes, sc->curlet) == opt_ok)
		return(true);
	      set_opt3_pair(cdr(code), cdddr(code));
	      set_opt3_pair(code, cddr(code));
	      set_safe_optimize_op(code, OP_SAFE_C_AAA);
	    }
	  else set_safe_optimize_op(code, (num_args == 4) ? OP_SAFE_C_4A : OP_SAFE_C_NA);
	}
      else set_safe_optimize_op(code, (is_semisafe(func)) ? OP_CL_NA : OP_C_NA);
      fx_annotate_args(sc, cdr(code), sc->curlet);
      set_class_and_fn_proc(code, func);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	  if (is_safe_closure(func))
	    {
	      if (num_args != 3)
		set_safe_optimize_op(code, hop + OP_SAFE_CLOSURE_NA);
	      else
		if (is_normal_happy_symbol(sc, cadr(code)))
		  set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, caddr(code))) ? OP_SAFE_CLOSURE_SSA : OP_SAFE_CLOSURE_SAA));
		else set_safe_optimize_op(code, hop + (((!is_pair(caddr(code))) && (!is_pair(cadddr(code)))) ? OP_SAFE_CLOSURE_AGG : OP_SAFE_CLOSURE_3A));
	    }
	  else
	    if (num_args != 3)
	      set_safe_optimize_op(code, hop + ((num_args == 4) ? OP_CLOSURE_4A : OP_CLOSURE_NA));
	    else
	      if ((is_normal_happy_symbol(sc, caddr(code))) && (is_normal_happy_symbol(sc, cadddr(code))))
		set_safe_optimize_op(code, hop + OP_CLOSURE_ASS);
	      else
		if (is_normal_happy_symbol(sc, cadr(code)))
		  set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, cadddr(code))) ? OP_CLOSURE_SAS : OP_CLOSURE_SAA));
		else
		  if (is_normal_happy_symbol(sc, caddr(code)))
		    set_safe_optimize_op(code, hop + OP_CLOSURE_ASA);
		  else set_safe_optimize_op(code, hop + ((is_normal_happy_symbol(sc, cadddr(code))) ? OP_CLOSURE_AAS : OP_CLOSURE_3A));
	  set_opt1_lambda_add(code, func);
	  return(true);
	}
      if (is_symbol(closure_pars(func)))
	{
	  optimize_closure_sym(sc, code, func, 0, num_args, sc->curlet);
	  if (optimize_op(code) == OP_ANY_CLOSURE_SYM) return(true);
	}
      break;

    case T_CLOSURE_STAR:
      if ((!has_methods(func)) &&
	  ((closure_star_arity_to_int(sc, func) < 0) || ((closure_star_arity_to_int(sc, func) * 2) >= num_args)))
	{
	  const int32_t hop = (is_immutable_and_stable(sc, car(code))) ? 1 : 0;
	  if (num_args > 0)
	    {
	      set_opt3_arglen(cdr(code), num_args);
	      fx_annotate_args(sc, cdr(code), sc->curlet);
	      if ((is_fx_treeable(cdr(code))) && (curlet_has_slots(sc))) fx_curlet_tree(sc, cdr(code));
	    }
	  if (is_safe_closure(func))
	    switch (num_args)
	      {
	      case 0: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_0));
	      case 1: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_1));
	      case 2: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA_2));
	      case 3: if (closure_star_arity_to_int(sc, func) == 3) return(fixup_unknown_op(sc, code, func, OP_SAFE_CLOSURE_STAR_3A));
	      default: return(fixup_unknown_op(sc, code, func, hop + OP_SAFE_CLOSURE_STAR_NA));
	      }
	  return(fixup_unknown_op(sc, code, func, hop + OP_CLOSURE_STAR_NA));
	}
      break;

    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));
      /* implicit vector doesn't happen */

    default: break;
    }
  /* closure happens if wrong-number-of-args passed -- probably no need for op_s_na */
  /* PERHAPS: vector */
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}

bool op_unknown_np(s7_scheme *sc) /* we assume in eval that this always returns true */
{
  const s7_pointer code = sc->code, func = sc->last_function, head = car(sc->code);
  const int32_t num_args = (is_pair(cdr(code))) ? opt3_arglen(cdr(code)) : 0;

  if (!func) unbound_variable_error_nr(sc, head);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: %s %s %s\n",
			     __func__, __LINE__, display_truncated(func), type_name(sc, func, no_article), display_truncated(sc->code));
  switch (type(func))
    {
    case T_C_FUNCTION:
      if (!c_function_is_aritable(func, num_args)) break;
    case T_C_RST_NO_REQ_FUNCTION:
      if (num_args == 1)
	set_any_c_np(sc, func, code, sc->curlet, num_args, (is_safe_procedure(func)) ? OP_SAFE_C_P : OP_C_P);
      else
	if ((num_args == 2) && (is_safe_procedure(func)))
	  {
	    set_any_c_np(sc, func, code, sc->curlet, 2, OP_SAFE_C_PP);
	    opt_sp_1(sc, c_function_call(func), code);
	  }
	else
	  if ((num_args == 3) &&
	      ((is_safe_procedure(func)) ||
	       ((is_semisafe(func)) &&
		(((head != sc->assoc_symbol) && (head != sc->member_symbol)) ||
		 (unsafe_is_safe(sc, cadddr(code), sc->curlet))))))
	    set_any_c_np(sc, func, code, sc->curlet, 3, OP_SAFE_C_3P);
	  else set_any_c_np(sc, func, code, sc->curlet, num_args, OP_ANY_C_NP);
      return(true);

    case T_CLOSURE:
      if ((!has_methods(func)) &&
	  (closure_arity_to_int(sc, func) == num_args)) /* if values clo as arg, we need to know how many values etc */
	{
	  const int32_t hop = (is_immutable_and_stable(sc, head)) ? 1 : 0;
	  const bool safe_case = is_safe_closure(func);
	  switch (num_args)
	    {
	    case 1:
	      if (safe_case)
		{
		  const s7_pointer body = closure_body(func);
		  if ((is_null(cdr(body))) && (is_fxable(sc, car(body))))
		    {
		      set_optimize_op(code, hop + OP_SAFE_CLOSURE_P_A);
		      fx_annotate_arg(sc, body, sc->curlet);
		    }
		  else set_optimize_op(code, hop + OP_SAFE_CLOSURE_P);
		}
	      else set_optimize_op(code, hop + OP_CLOSURE_P);
	      set_opt1_lambda_add(code, func); /* added 8-Jun-22 */
	      set_opt3_arglen(cdr(code), 1);
	      set_unsafely_optimized(code);
	      break;

	    case 2:
	      if (is_fxable(sc, cadr(code)))
		{
		  fx_annotate_arg(sc, cdr(code), sc->curlet);
		  set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_AP : OP_CLOSURE_AP));
		}
	      else
		if (is_fxable(sc, caddr(code)))
		  {
		    fx_annotate_arg(sc, cddr(code), sc->curlet);
		    set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_PA : OP_CLOSURE_PA));
		  }
		else set_optimize_op(code, hop + ((safe_case) ? OP_SAFE_CLOSURE_PP : OP_CLOSURE_PP));
	      set_opt1_lambda_add(code, func);  /* added 8-Jun-22 */
	      set_opt3_arglen(cdr(code), 2);    /* for later op_unknown_np */
	      set_unsafely_optimized(code);
	      break;

	    case 3:  set_any_closure_np(sc, func, code, sc->curlet, 3, hop + OP_ANY_CLOSURE_3P);        break;
	    case 4:  set_any_closure_np(sc, func, code, sc->curlet, 4, hop + OP_ANY_CLOSURE_4P);        break;
	    default: set_any_closure_np(sc, func, code, sc->curlet, num_args, hop + OP_ANY_CLOSURE_NP); break;
	    }
	  return(true);
	}
      break;

      /* PERHAPS: T_CLOSURE_STAR? */
    case T_BACRO: case T_MACRO:           return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_D, func)));
    case T_BACRO_STAR: case T_MACRO_STAR: return(fixup_unknown_op(sc, code, func, fixup_macro_d(sc, OP_MACRO_STAR_D, func)));
    }
  return(unknown_unknown(sc, sc->code, OP_CLEAR_OPTS));
}
