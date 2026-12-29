#include "s7_internal.h"
#include "s7_check_tc.h"
#include "s7_fx_choose.h"
#include "s7_fx_tree.h"
#include "s7_port.h"
#include "s7_list_core.h"







void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);
#define rec_set_test_clause(p, c) set_opt2_pair(p, T_Pair(c))
#define rec_set_done_clause(p, c) set_opt1_pair(p, T_Pair(c))
#define rec_set_call_clause(p, c) set_opt3_pair(p, T_Pair(c))

bool is_safe_fxable(s7_scheme *sc, s7_pointer p);
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
bool check_tc_when(s7_scheme *sc, const s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  const s7_pointer test_expr = cadr(body);    /* car(body) == sc->when_symbol or sc->unless_symbol */
  if (is_fxable(sc, test_expr))
    {
      s7_pointer p;
      for (p = cddr(body); is_pair(cdr(p)); p = cdr(p))
	if (!is_fxable(sc, car(p)))
	  break;
      if ((is_proper_list_1(sc, p)) &&     /* i.e. p is the last form in the when body */
	  (is_pair(car(p))) &&
	  (caar(p) == name))
	{
	  const s7_pointer l2a = car(p);
	  set_opt3_pair(body, p);
	  if ((is_pair(cdr(l2a))) && (is_fxable(sc, cadr(l2a))))
	    {
	      if (is_null(cddr(l2a)))
		{
		  if (pars != 1) return(false);
		  set_safe_optimize_op(body, OP_TC_WHEN_LA);
		}
	      else
		if (is_fxable(sc, caddr(l2a)))
		  {
		    if (is_null(cdddr(l2a)))
		      {
			if (pars != 2) return(false);
			set_safe_optimize_op(body, OP_TC_WHEN_L2A);
		      }
		    else
		      if ((pars == 3) && (is_fxable(sc, cadddr(l2a))) && (is_null(cddddr(l2a))))
			set_safe_optimize_op(body, OP_TC_WHEN_L3A);
		      else return(false);
		  }
	      if (car(body) == sc->unless_symbol) set_true_is_done(body);
	      fx_annotate_arg(sc, cdr(body), args);
	      for (s7_pointer p1 = cddr(body); is_pair(cdr(p1)); p1 = cdr(p1))
		fx_annotate_arg(sc, p1, args);
	      fx_annotate_args(sc, cdr(l2a), args);
	      fx_tree(sc, cdr(body), car(args), (pars > 1) ? cadr(args) : NULL, (pars > 2) ? caddr(args) : NULL, false);
	      return(true);
	    }}}
  return(false);
}

bool check_tc_case(s7_scheme *sc, s7_pointer name, s7_pointer arg_names, s7_pointer body)
{
  /* pars == 1|2|3, opt1_any(clause) = key, has_tc(arg) = is tc call, opt2_any(clause) = result: has_tc(la arg) has_fx(val) or ((...)...) */
  /*   it might be useful to add int keys and no-else-clause */
  s7_pointer clauses;
  s7_int len;
  const s7_int pars = proper_list_length(arg_names);
  bool got_else = false, results_fxable = true;
  for (clauses = cddr(body), len = 0; is_pair(clauses); clauses = cdr(clauses), len++)
    {
      s7_pointer clause = car(clauses), result;
      if (is_proper_list_1(sc, car(clause))) /* one key */
	{
	  if (!is_simple(caar(clause)))             /* || (is_t_integer(caar(clause))))) need eqv here for ints */
	    return(false);
	  set_opt1_any(clauses, caar(clause)); /* save clause key as opt1_any */
	}
      else
	{
	  if ((car(clause) != sc->else_symbol) ||
	      (!is_null(cdr(clauses))))
	    return(false);
	  got_else = true;
	}
      set_opt2_any(clauses, NULL);
      result = cdr(clause);
      if (is_null(result))
	return(false);
      if (is_proper_list_1(sc, result))
	{
	  if (is_fxable(sc, car(result)))
	    {
	      fx_annotate_arg(sc, result, arg_names);
	      set_opt2_any(clauses, result); /* fx'd result expr is opt2_any */
	    }
	  else
	    {
	      const s7_int local_pars = proper_list_length(cdar(result));
	      if ((caar(result) == name) &&
		  (((pars == 1) && (local_pars == 1)) || ((pars == 2) && (local_pars == 2)) || ((pars == 3) && (local_pars == 3))) &&
		  (is_fxable(sc, cadar(result))) &&
		  ((pars == 1) || (is_fxable(sc, caddar(result)))) &&
		  ((pars <= 2) || (is_fxable(sc, car(cdddar(result))))))
		{
		  set_has_tc(car(result));
		  set_opt2_any(clauses, car(result));
		  fx_annotate_args(sc, cdar(result), arg_names);
		}
	      else results_fxable = false;
	    }}
      else results_fxable = false;
      if (!opt2_any(clauses))
	{
	  if (car(result) == sc->feed_to_symbol)
	    return(false);
	  if (tree_count(sc, name, result, 0) != 0)
	    return(false);
	  set_opt2_any(clauses, result);
	}}
  if ((!got_else) || (!is_null(clauses)))
    return(false);
  set_optimize_op(body, (pars == 1) ? OP_TC_CASE_LA : ((pars == 2) ? OP_TC_CASE_L2A : OP_TC_CASE_L3A));
  set_opt3_arglen(cdr(body), len);
  fx_annotate_arg(sc, cdr(body), arg_names);
  fx_tree(sc, cdr(body), car(arg_names), (pars == 1) ? NULL : cadr(arg_names), (pars <= 2) ? NULL : caddr(arg_names), false); /* check_tc limits pars to <= 3 */
  if (results_fxable) set_optimized(body);
  return(results_fxable);
}

bool check_tc_cond_n(s7_scheme *sc, const s7_pointer name, int32_t pars, s7_pointer args, s7_pointer cond_form)
{
  bool all_fxable = true;
  for (s7_pointer p = cdr(cond_form); is_pair(p); p = cdr(p))
    {
      const s7_pointer clause = car(p);
      if ((is_proper_list_2(sc, clause)) &&
	  (is_fxable(sc, car(clause)))) /* test is ok */
	{
	  s7_pointer result;
	  if (((!is_pair(cdr(p))) &&
	       (car(clause) != sc->T) &&
	       ((car(clause) != sc->else_symbol) || (!is_global(sc->else_symbol)))) ||
	      ((tree_count(sc, name, clause, 0) == 1) &&
	       (name != caadr(clause))))
	    return(false);
	  result = cadr(clause);
	  if ((is_pair(result)) &&
	      (car(result) == name))    /* result is recursive call */
	    {
	      s7_int i = 0;
	      for (s7_pointer arg = cdr(result); is_pair(arg); i++, arg = cdr(arg))
		if (!is_fxable(sc, car(arg)))
		  return(false);
	      if (i != pars)
		return(false);
	    }}
      else return(false);
    }
  set_optimize_op(cond_form, OP_TC_COND_N); /* body=cond_form?? */
  set_opt3_arglen(cdr(cond_form), pars);  /* same */
  for (s7_pointer p = cdr(cond_form); is_pair(p); p = cdr(p))
    {
      const s7_pointer clause = car(p);
      const s7_pointer result = cadr(clause);
      fx_annotate_arg(sc, clause, args);
      if ((is_pair(result)) && (car(result) == name)) /* pars = args checked above */
	{
	  set_has_tc(cdr(clause));
	  fx_annotate_args(sc, cdr(result), args);
	}
      else
	if (is_fxable(sc, result))
	  fx_annotate_arg(sc, cdr(clause), args);
	else all_fxable = false;
      if (pars > 0)
	fx_tree(sc, clause, car(args), (pars > 1) ? cadr(args) : NULL, (pars > 2) ? caddr(args) : NULL, pars > 3);
    }
  if (all_fxable) set_optimized(cond_form);
  return(all_fxable);
}

bool check_tc_cond(s7_scheme *sc, s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  s7_pointer p = cdr(body);
  const s7_pointer clause1 = car(p);
  const s7_int names = tree_count(sc, name, body, 0);
  const s7_int body_len = proper_list_length(body);

  if ((!is_proper_list_2(sc, clause1)) || (!is_fxable(sc, car(clause1)))) /* cond_a... */
    return(false);

  p = cdr(p);
  if ((pars < 4) && (names == 1) && (body_len == 3))
    {
      if (((caar(p) == sc->T) || ((caar(p) == sc->else_symbol) && (is_global(sc->else_symbol)))))
	{ /* body len=3, (cond clause1 else */
	  const s7_pointer else_clause = cdar(p);
	  if (tree_count(sc, name, body, 0) != 1) return(false);
	  if (is_proper_list_1(sc, else_clause))
	    {
	      s7_pointer la = car(else_clause);
	      fx_annotate_arg(sc, clause1, args);
	      if ((is_pair(la)) && (car(la) == name) && (is_pair(cdr(la))))
		{
		  if ((is_fxable(sc, cadr(la))) &&
		      (((pars == 1) && (is_null(cddr(la)))) ||
		       ((pars == 2) && (is_pair(cddr(la))) && (is_null(cdddr(la))) && (is_fxable(sc, caddr(la)))) ||
		       ((pars == 3) && (is_pair(cddr(la))) && (is_pair(cdddr(la))) && (is_null(cdr(cdddr(la)))) &&
			(is_fxable(sc, caddr(la))) && (is_fxable(sc, cadddr(la))))))
		    {
		      const bool zs_fxable = is_fxable(sc, cadr(clause1));
		      set_optimize_op(body, (pars == 1) ? OP_TC_IF_A_Z_LA : ((pars == 2) ? OP_TC_IF_A_Z_L2A : OP_TC_IF_A_Z_L3A));
		      if (zs_fxable) fx_annotate_arg(sc, cdr(clause1), args);
		      fx_annotate_args(sc, cdr(la), args);
		      fx_tree(sc, cdr(body), car(args), (pars < 2) ? NULL : cadr(args), (pars < 3) ? NULL : caddr(args), false);
		      if (zs_fxable) set_optimized(body);
		      rec_set_test_clause(body, cadr(body));
		      rec_set_done_clause(body, cdadr(body));
		      rec_set_call_clause(body, cdadr(caddr(body)));
		      set_true_is_done(body);
		      return(zs_fxable);
		    }}
	      else
		{
		  la = cadr(clause1);
		  if ((is_pair(la)) && (car(la) == name) && (is_pair(cdr(la))))
		    {
		      if ((is_fxable(sc, cadr(la))) &&
			  (((pars == 1) && (is_null(cddr(la)))) ||
			   ((pars == 2) && (is_pair(cddr(la))) && (is_null(cdddr(la))) && (is_fxable(sc, caddr(la)))) ||
			   ((pars == 3) && (is_pair(cddr(la))) && (is_pair(cdddr(la))) && (is_null(cdr(cdddr(la)))) &&
			    (is_fxable(sc, caddr(la))) && (is_fxable(sc, cadddr(la))))))
			{
			  const bool zs_fxable = is_fxable(sc, car(else_clause));
			  set_optimize_op(body, (pars == 1) ? OP_TC_IF_A_Z_LA : ((pars == 2) ? OP_TC_IF_A_Z_L2A : OP_TC_IF_A_Z_L3A));
			  if (zs_fxable) fx_annotate_arg(sc, else_clause, args);
			  fx_annotate_args(sc, cdr(la), args);
			  fx_tree(sc, cdr(body), car(args), (pars < 2) ? NULL : cadr(args), (pars < 3) ? NULL : caddr(args), false);
			  if (zs_fxable) set_optimized(body);
			  rec_set_test_clause(body, cadr(body));
			  rec_set_done_clause(body, cdaddr(body));
			  rec_set_call_clause(body, cdadr(cadr(body)));
			  return(zs_fxable);
			}}}}
	  return(false);
	}}  /* end body len=3, (cond clause1 else */

  if ((pars < 4) && (body_len == 4))
    {
      const s7_pointer clause2 = car(p);
      if ((is_proper_list_2(sc, clause2)) &&
	  (is_fxable(sc, car(clause2))))
	{
	  const s7_pointer else_p = cdr(p);
	  const s7_pointer else_clause = car(else_p);

	  if ((is_proper_list_2(sc, else_clause)) &&
	      ((car(else_clause) == sc->T) || ((car(else_clause) == sc->else_symbol) && (is_global(sc->else_symbol)))))
	    {
	      bool zs_fxable = true;
	      if ((pars == 2) && /* ...l2a_l2a case */
		  (is_proper_list_3(sc, cadr(clause2))) && (caadr(clause2) == name) &&
		  (is_fxable(sc, cadadr(clause2))) && (is_safe_fxable(sc, caddadr(clause2))) &&
		  (is_proper_list_3(sc, cadr(else_clause))) && (caadr(else_clause) == name) &&
		  (is_fxable(sc, cadadr(else_clause))) && (is_safe_fxable(sc, caddadr(else_clause))))
		{
		  set_optimize_op(body, OP_TC_COND_A_Z_A_L2A_L2A);
		  if (is_fxable(sc, cadr(clause1)))
		    fx_annotate_args(sc, clause1, args);
		  else
		    {
		      fx_annotate_arg(sc, clause1, args);
		      zs_fxable = false;
		    }
		  fx_annotate_arg(sc, clause2, args);
		  fx_annotate_args(sc, cdadr(clause2), args);
		  fx_annotate_args(sc, cdadr(else_clause), args);
		  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
		  set_opt3_pair(body, cadr(else_clause)); /* done_clause?? */
		  if (zs_fxable) set_optimized(body);
		  return(zs_fxable);
		}

	      if ((names == 1) && /* needed to filter out cond_a_a_a_l2a_opa_l2a */

		  (((is_pair(cadr(else_clause))) && (caadr(else_clause) == name) &&
		    (is_pair(cdadr(else_clause))) && (is_fxable(sc, cadadr(else_clause))) &&
		    (((pars == 1) && (is_null(cddadr(else_clause)))) ||
		     ((pars == 2) && (is_proper_list_3(sc, cadr(else_clause))) && (is_fxable(sc, caddadr(else_clause)))))) ||

		   ((is_pair(cadr(clause2))) && (caadr(clause2) == name) &&
		    (is_pair(cdadr(clause2))) && (is_fxable(sc, cadadr(clause2))) &&
		    (((pars == 1) && (is_null(cddadr(clause2)))) ||
		     ((pars == 2) && (is_pair(cddadr(clause2))) && (is_fxable(sc, caddadr(clause2))) && (is_null(cdddr(cadr(clause2)))))))))
		{
		  s7_pointer test2 = clause2;
		  s7_pointer la_test = else_clause;
		  if (pars == 1)
		    {
		      if ((is_pair(cadr(else_clause))) && (caadr(else_clause) == name))
			set_optimize_op(body, OP_TC_IF_A_Z_IF_A_Z_LA);
		      else
			{
			  set_optimize_op(body, OP_TC_IF_A_Z_IF_A_LA_Z);
			  test2 = else_clause;
			  la_test = clause2;
			  fx_annotate_arg(sc, clause2, args);
			}}
		  else
		    if ((is_pair(cadr(else_clause))) && (caadr(else_clause) == name))
		      {
			set_opt3_pair(body, cdadr(else_clause));
			set_optimize_op(body, OP_TC_IF_A_Z_IF_A_Z_L2A);
		      }
		    else
		      {
			set_optimize_op(body, OP_TC_IF_A_Z_IF_A_L2A_Z);
			test2 = else_clause;
			la_test = clause2;
			set_opt3_pair(body, cdadr(la_test));
			fx_annotate_arg(sc, clause2, args);
		      }
		  if (is_fxable(sc, cadr(clause1)))
		    fx_annotate_args(sc, clause1, args);
		  else
		    {
		      fx_annotate_arg(sc, clause1, args);
		      zs_fxable = false;
		    }
		  if (is_fxable(sc, cadr(test2)))
		    fx_annotate_args(sc, test2, args);
		  else
		    {
		      fx_annotate_arg(sc, test2, args);
		      zs_fxable = false;
		    }
		  fx_annotate_args(sc, cdadr(la_test), args);
		  fx_tree(sc, cdr(body), car(args), (pars == 2) ? cadr(args) : NULL, NULL, false);
		  if (zs_fxable) set_optimized(body);
		  return(zs_fxable);
		}}}}
  return(check_tc_cond_n(sc, name, pars, args, body));
}

bool check_tc_let(s7_scheme *sc, const s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  const s7_pointer let_body = caddr(body); /* body: (let ((x (- y 1))) (if (<= x 0) 0 (f1 (- x 1)))) etc */
  if (((pars == 2) && ((car(let_body) == sc->if_symbol) || (car(let_body) == sc->when_symbol) || (car(let_body) == sc->unless_symbol))) ||
      ((pars == 1) && (car(let_body) == sc->if_symbol)))
    {
      const s7_pointer test_expr = cadr(let_body);
      if (is_fxable(sc, test_expr))
	{
	  if ((car(let_body) == sc->if_symbol) && (is_pair(cdddr(let_body))))
	    {
	      const s7_pointer l2a = cadddr(let_body);
	      if ((is_pair(l2a)) && /* else caddr is l2a and cadddr is z */
		  (car(l2a) == name) &&
		  (((pars == 1) && (is_proper_list_2(sc, l2a))) ||
		   ((pars == 2) && (is_proper_list_3(sc, l2a)) && (is_safe_fxable(sc, caddr(l2a))))) &&
		  (is_fxable(sc, cadr(l2a))))
		{
		  bool z_fxable;
		  set_optimize_op(body, (pars == 1) ? OP_TC_LET_IF_A_Z_LA : OP_TC_LET_IF_A_Z_L2A);
		  fx_annotate_arg(sc, cdaadr(body), args);  /* let var binding, caadr: (x (- y 1)) etc */
		  fx_tree(sc, cdaadr(body), car(args), (pars == 1) ? NULL : cadr(args), NULL, false); /* these are references to l2a args, applied to the let var binding */
		  fx_annotate_arg(sc, cdr(let_body), args); /* test_expr */
		  fx_annotate_args(sc, cdr(l2a), args);
		  z_fxable = is_fxable(sc, caddr(let_body));
		  if (z_fxable) fx_annotate_arg(sc, cddr(let_body), args);
		  fx_tree(sc, cdr(let_body), car(caadr(body)), NULL, NULL, false);
		  fx_tree_outer(sc, cdr(let_body), car(args), (pars == 1) ? NULL : cadr(args), NULL, false);
		  if (z_fxable) set_optimized(body);
		  return(z_fxable);
		}}
	  else
	    {
	      s7_pointer p;
	      for (p = cddr(let_body); is_pair(cdr(p)); p = cdr(p))
		if (!is_fxable(sc, car(p)))
		  break;
	      if ((is_proper_list_1(sc, p)) &&
		  (is_proper_list_3(sc, car(p))) &&
		  (caar(p) == name))
		{
		  const s7_pointer l2a = car(p);
		  if ((is_fxable(sc, cadr(l2a))) &&
		      (is_safe_fxable(sc, caddr(l2a))))
		    {
		      set_optimize_op(body, OP_TC_LET_WHEN_L2A);
		      fx_annotate_arg(sc, cdaadr(body), args);  /* outer var */
		      fx_annotate_arg(sc, cdr(let_body), args); /* test */
		      for (s7_pointer p1 = cddr(let_body); is_pair(cdr(p1)); p1 = cdr(p1))
			fx_annotate_arg(sc, p1, args);
		      fx_annotate_args(sc, cdr(l2a), args);
		      fx_tree(sc, cdaadr(body), car(args), cadr(args), NULL, false); /* these are references to the outer let */
		      fx_tree(sc, cdr(let_body), car(caadr(body)), NULL, NULL, false);
		      fx_tree_outer(sc, cdr(let_body), car(args), cadr(args), NULL, false);
		      set_optimized(body);
		      return(true);
		    }}}}}
  else
    if (car(let_body) == sc->cond_symbol) /* pars=#loop pars, args=names thereof (arglist) */
      {
	s7_pointer var_name;
	bool all_fxable = true;
	for (s7_pointer p = cdr(let_body); is_pair(p); p = cdr(p))
	  {
	    const s7_pointer clause = car(p);
	    if ((is_proper_list_2(sc, clause)) &&
		(is_fxable(sc, car(clause)))) /* test is ok */
	      {
		s7_pointer result;
		if ((!is_pair(cdr(p))) &&
		    (car(clause) != sc->T) &&
		    ((car(clause) != sc->else_symbol) || (!is_global(sc->else_symbol))))
		  return(false);
		result = cadr(clause);
		if ((is_pair(result)) &&
		    (car(result) == name))    /* result is recursive call */
		  {
		    s7_int i = 0;
		    for (s7_pointer arg = cdr(result); is_pair(arg); i++, arg = cdr(arg))
		      if (!is_fxable(sc, car(arg)))
			return(false);
		    if (i != pars)
		      return(false);
		  }}
	    else return(false);
	  }
	/* cond form looks ok, body here is the let form */
	set_optimize_op(body, OP_TC_LET_COND);
	set_opt3_arglen(cdr(body), pars);
	fx_annotate_arg(sc, cdaadr(body), args);   /* let var */
	if (pars > 0)
	  fx_tree(sc, cdaadr(body), car(args), (pars > 1) ? cadr(args) : NULL, (pars > 2) ? caddr(args) : NULL, pars > 3);
	var_name = caaadr(body);
	for (s7_pointer p = cdr(let_body); is_pair(p); p = cdr(p))
	  {
	    const s7_pointer clause = car(p);
	    const s7_pointer result = cadr(clause);
	    fx_annotate_arg(sc, clause, args);
	    if ((is_pair(result)) && (car(result) == name))
	      {
		set_has_tc(cdr(clause));
		fx_annotate_args(sc, cdr(result), args);
	      }
	    else
	      if (is_fxable(sc, result))
		fx_annotate_arg(sc, cdr(clause), args);
	      else all_fxable = false;
	    fx_tree(sc, clause, var_name, NULL, NULL, false); /* just 1 let var */
	    if (pars > 0)
	      fx_tree_outer(sc, clause, car(args), (pars > 1) ? cadr(args) : NULL, (pars > 2) ? caddr(args) : NULL, pars > 3);
	  }
	if (all_fxable) set_optimized(body);
	return(all_fxable);
      }
  return(false);
}

bool check_tc(s7_scheme *sc, s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  if (!is_pair(body)) return(false);

  if (((pars == 1) || (pars == 2) || (pars == 3)) &&
      ((car(body) == sc->and_symbol) || (car(body) == sc->or_symbol)) &&
      (is_pair(cdr(body))) &&
      (is_fxable(sc, cadr(body))) &&
      (is_pair(cddr(body))))
    {
      const s7_pointer orx = caddr(body);
      if (((car(orx) == sc->or_symbol) || (car(orx) == sc->and_symbol)) &&
	  (car(body) != car(orx)) &&
	  (is_fxable(sc, cadr(orx))))
	{
	  const s7_int len = proper_list_length(orx);
	  if ((len == 3) ||
	      ((pars == 1) && (len == 4) && (tree_count(sc, name, orx, 0) == 1) && (is_fxable(sc, caddr(orx))))) /* the ...or|and_a_a_la case below? */
	    {
	      const s7_pointer tc = (len == 3) ? caddr(orx) : cadddr(orx);
	      if ((is_pair(tc)) &&
		  (car(tc) == name) &&
		  (is_pair(cdr(tc))) &&
		  (is_fxable(sc, cadr(tc))) &&
		  (((pars == 1) && (is_null(cddr(tc)))) ||
		   ((pars == 2) && (is_pair(cddr(tc))) && (is_null(cdddr(tc))) && (is_safe_fxable(sc, caddr(tc)))) ||
		   ((pars == 3) && (is_pair(cddr(tc))) && (is_pair(cdddr(tc))) && (is_null(cddddr(tc))) &&
		    (is_safe_fxable(sc, caddr(tc))) && (is_safe_fxable(sc, cadddr(tc))))))
		{
		  if (pars == 1)
		    set_safe_optimize_op(body, (car(body) == sc->and_symbol) ?
					 ((len == 3) ? OP_TC_AND_A_OR_A_LA : OP_TC_AND_A_OR_A_A_LA) :
					 ((len == 3) ? OP_TC_OR_A_AND_A_LA : OP_TC_OR_A_AND_A_A_LA));
		  else
		    if (pars == 2)
		      set_safe_optimize_op(body, (car(body) == sc->and_symbol) ? OP_TC_AND_A_OR_A_L2A : OP_TC_OR_A_AND_A_L2A);
		    else set_safe_optimize_op(body, (car(body) == sc->and_symbol) ? OP_TC_AND_A_OR_A_L3A : OP_TC_OR_A_AND_A_L3A);
		  fx_annotate_arg(sc, cdr(body), args);
		  fx_annotate_arg(sc, cdr(orx), args);
		  if (len == 4) fx_annotate_arg(sc, cddr(orx), args);
		  fx_annotate_args(sc, cdr(tc), args);
		  /* if ((fx_proc(cdr(tc)) == fx_c_sca) && (fn_proc(cadr(tc)) == g_substring)) -> g_substring_uncopied); */
		  /*   for that to be safe we need to be sure nothing in the body looks for null-termination (e.g.. string->number) */
		  fx_tree(sc, cdr(body), car(args), (pars == 1) ? NULL : cadr(args), (pars == 3) ? caddr(args) : NULL, false);
		  return(true);
		}}}
      else
	{
	  if ((pars == 1) &&
	      (car(body) == sc->or_symbol) &&
	      (is_fxable(sc, orx)) &&
	      (is_pair(cdddr(body))) &&
	      (is_pair(cadddr(body))))
	    {
	      const s7_pointer and_p = cadddr(body);
	      if ((is_proper_list_4(sc, and_p)) &&
		  (car(and_p) == sc->and_symbol) &&
		  (is_fxable(sc, cadr(and_p))) &&
		  (is_fxable(sc, caddr(and_p))))
		{
		  const s7_pointer la = cadddr(and_p);
		  if ((is_proper_list_2(sc, la)) &&
		      (car(la) == name) &&
		      (is_fxable(sc, cadr(la))))
		    {
		      set_safe_optimize_op(body, OP_TC_OR_A_A_AND_A_A_LA);
		      fx_annotate_arg(sc, cdr(body), args);
		      fx_annotate_arg(sc, cddr(body), args);
		      fx_annotate_arg(sc, cdr(and_p), args);
		      fx_annotate_arg(sc, cddr(and_p), args);
		      fx_annotate_args(sc, cdr(la), args);
		      fx_tree(sc, cdr(body), car(args), NULL, NULL, false);
		      return(true);
		    }}}
	  else
 	    {
 	      if ((pars == 1) && (car(body) == sc->and_symbol) && (car(orx) == sc->if_symbol) &&
 		  (is_proper_list_4(sc, orx)) && (is_fxable(sc, cadr(orx))) && (tree_count(sc, name, orx, 0) == 1))
 		{
		  const bool z_first = ((is_pair(cadddr(orx))) && (car(cadddr(orx)) == name));
 		  const s7_pointer la = (z_first) ? cadddr(orx) : caddr(orx);
 		  if ((car(la) == name) && (is_proper_list_2(sc, la)) && (is_fxable(sc, cadr(la))))
 		    {
		      bool z_fxable = true;
		      const s7_pointer z = (z_first) ? cddr(orx) : cdddr(orx);
 		      set_optimize_op(body, (z_first) ? OP_TC_AND_A_IF_A_Z_LA : OP_TC_AND_A_IF_A_LA_Z);
 		      fx_annotate_arg(sc, cdr(body), args);
 		      fx_annotate_arg(sc, cdr(orx), args);
 		      fx_annotate_arg(sc, cdr(la), args);
 		      if (is_fxable(sc, car(z))) fx_annotate_arg(sc, z, args); else z_fxable = false;
 		      fx_tree(sc, cdr(body), car(args), NULL, NULL, false);
		      if (z_fxable) set_optimized(body);
 		      return(z_fxable);
		    }}}}}

  if ((pars == 3) &&
      (((car(body) == sc->or_symbol) && (is_proper_list_2(sc, cdr(body)))) ||
       ((car(body) == sc->if_symbol) && (is_proper_list_3(sc, cdr(body))) && (caddr(body) == sc->T))) &&
      (is_fxable(sc, cadr(body))))
    {
      const s7_pointer and_p = (car(body) == sc->or_symbol) ? caddr(body) : cadddr(body);
      if ((is_proper_list_4(sc, and_p)) &&
	  (car(and_p) == sc->and_symbol) &&
	  (is_fxable(sc, cadr(and_p))) &&
	  (is_fxable(sc, caddr(and_p))))
	{
	  const s7_pointer la = cadddr(and_p);
	  if ((is_proper_list_4(sc, la)) &&
	      (car(la) == name) &&
	      (is_fxable(sc, cadr(la))) &&
	      (is_safe_fxable(sc, caddr(la))) &&
	      (is_safe_fxable(sc, cadddr(la))))
	    {
	      set_safe_optimize_op(body, OP_TC_OR_A_AND_A_A_L3A);
	      set_opt3_pair(cdr(body), (car(body) == sc->or_symbol) ? cdaddr(body) : cdr(cadddr(body)));
	      fx_annotate_arg(sc, cdr(body), args);
	      fx_annotate_arg(sc, cdr(and_p), args);
	      fx_annotate_arg(sc, cddr(and_p), args);
	      fx_annotate_args(sc, cdr(la), args);
	      fx_tree(sc, cdr(body), car(args), cadr(args), caddr(args), false);
	      return(true);
	    }}}

  if (((pars >= 1) && (pars <= 3)) &&
      (car(body) == sc->if_symbol) &&
      (proper_list_length(body) == 4))
    {
      const s7_pointer test = cadr(body);
      if (is_fxable(sc, test))
	{
	  const s7_pointer true_p = caddr(body);
	  const s7_pointer false_p = cadddr(body);
	  const s7_int true_len = proper_list_length(true_p);
	  const s7_int false_len = proper_list_length(false_p);

	  fx_annotate_arg(sc, cdr(body), args);

	  if (pars == 1)
	    {
	      if ((false_len == 2) &&
		  (car(false_p) == name) &&
		  (is_fxable(sc, true_p)) && (is_fxable(sc, cadr(false_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_LA);
		  fx_annotate_arg(sc, cdr(false_p), args);  /* arg */
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cddr(body));
		  rec_set_call_clause(body, cdar(cdddr(body)));
		  set_true_is_done(body);
		  fx_annotate_arg(sc, cddr(body), args);    /* result */
		  fx_tree(sc, cdr(body), car(args), NULL, NULL, false);
		  set_optimized(body); /* split here and elsewhere from set_optimize_op is deliberate */
		  return(true);
		}
	      if ((true_len == 2) &&
		  (car(true_p) == name) &&
		  (is_fxable(sc, false_p)) && (is_fxable(sc, cadr(true_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_LA);
		  fx_annotate_arg(sc, cdr(true_p), args);   /* arg */
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cdddr(body));
		  rec_set_call_clause(body, cdar(cddr(body)));
		  fx_annotate_arg(sc, cdddr(body), args);    /* result */
		  fx_tree(sc, cdr(body), car(args), NULL, NULL, false);
		  set_optimized(body);
		  return(true);
		}}

	  if (pars == 2)
	    {
	      if ((false_len == 3) &&
		  (car(false_p) == name) &&
		  (is_fxable(sc, cadr(false_p))) &&
		  (is_fxable(sc, true_p)) && (is_safe_fxable(sc, caddr(false_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_L2A);
		  fx_annotate_args(sc, cdr(false_p), args);
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cddr(body)); /* body == code in op, if_true */
		  rec_set_call_clause(body, cdar(cdddr(body))); /* la */
		  set_true_is_done(body);
		  fx_annotate_arg(sc, cddr(body), args);
		  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
		  set_optimized(body);
		  return(true);
		}
	      if ((true_len == 3) &&
		  (car(true_p) == name) &&
		  (is_fxable(sc, cadr(true_p))) &&
		  (is_fxable(sc, false_p)) && (is_safe_fxable(sc, caddr(true_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_L2A);
		  fx_annotate_args(sc, cdr(true_p), args);
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cdddr(body));
		  rec_set_call_clause(body, cdar(cddr(body)));
		  fx_annotate_arg(sc, cdddr(body), args);
		  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
		  set_optimized(body);
		  return(true);
		}}

	  if (pars == 3)
	    {
	      if ((false_len == 4) &&
		  (car(false_p) == name) &&
		  (is_fxable(sc, true_p)) && (is_fxable(sc, cadr(false_p))) && (is_safe_fxable(sc, caddr(false_p))) && (is_safe_fxable(sc, cadddr(false_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_L3A);
		  fx_annotate_args(sc, cdr(false_p), args);
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cddr(body));
		  rec_set_call_clause(body, cdar(cdddr(body)));
		  set_true_is_done(body);
		  fx_annotate_arg(sc, cddr(body), args);
		  fx_tree(sc, cdr(body), car(args), cadr(args), caddr(args), false);
		  set_optimized(body);
		  return(true);
		}
	      if ((true_len == 4) &&
		  (car(true_p) == name) &&
		  (is_fxable(sc, false_p)) && (is_fxable(sc, cadr(true_p))) && (is_safe_fxable(sc, caddr(true_p))) && (is_safe_fxable(sc, cadddr(true_p))))
		{
		  set_optimize_op(body, OP_TC_IF_A_Z_L3A);
		  fx_annotate_args(sc, cdr(true_p), args);
		  rec_set_test_clause(body, cdr(body));
		  rec_set_done_clause(body, cdddr(body));
		  rec_set_call_clause(body, cdar(cddr(body)));
		  fx_annotate_arg(sc, cdddr(body), args);
		  fx_tree(sc, cdr(body), car(args), cadr(args), caddr(args), false);
		  set_optimized(body);
		  return(true);
		}}

 	  if ((false_len == 4) &&
 	      (car(false_p) == sc->if_symbol))
 	    {
 	      const s7_pointer in_test = cadr(false_p);
	      const s7_pointer in_true = caddr(false_p);
	      const s7_pointer in_false = cadddr(false_p);
 	      if (is_fxable(sc, in_test))
		{
		  s7_pointer la = NULL, z = NULL;
		  if ((is_pair(in_false)) &&
		      (car(in_false) == name) &&
		      (is_pair(cdr(in_false))) &&
		      (is_fxable(sc, cadr(in_false))))
		    {
		      la = in_false;
		      z = cddr(false_p);
		    }
		  else
		    if ((is_pair(in_true)) &&
			(car(in_true) == name) &&
			(is_pair(cdr(in_true))) &&
			(is_fxable(sc, cadr(in_true))))
		      {
			la = in_true;
			z = cdddr(false_p);
		      }
		  if ((la) && ((pars == 3) || (!s7_tree_memq(sc, name, car(z)))))
		    {
		      if (((pars == 1) && (is_null(cddr(la)))) ||
			  ((pars == 2) && (is_pair(cddr(la))) && (is_null(cdddr(la))) && (is_safe_fxable(sc, caddr(la)))) ||
			  ((pars == 3) &&
			   ((is_proper_list_4(sc, in_false)) || (is_proper_list_4(sc, in_true))) &&
			   (is_safe_fxable(sc, caddr(la))) && (is_safe_fxable(sc, cadddr(la))) &&
			   (((is_proper_list_4(sc, in_true)) && (car(in_true) == name) &&
			     (is_fxable(sc, cadr(in_true))) && (is_safe_fxable(sc, caddr(in_true))) && (is_safe_fxable(sc, cadddr(in_true)))) ||
			    (!s7_tree_memq(sc, name, in_true)))))
			{
			  bool zs_fxable = true;
			  if (pars == 1)
			    set_optimize_op(body, (la == in_false) ? OP_TC_IF_A_Z_IF_A_Z_LA : OP_TC_IF_A_Z_IF_A_LA_Z);
			  else
			    if (pars == 2)
			      set_optimize_op(body, (la == in_false) ? OP_TC_IF_A_Z_IF_A_Z_L2A : OP_TC_IF_A_Z_IF_A_L2A_Z);
			    else
			      if (la == in_false)
				set_optimize_op(body, ((is_pair(in_true)) && (car(in_true) == name)) ? OP_TC_IF_A_Z_IF_A_L3A_L3A : OP_TC_IF_A_Z_IF_A_Z_L3A);
			      else set_optimize_op(body, OP_TC_IF_A_Z_IF_A_L3A_Z);

			  if (is_fxable(sc, true_p))             /* outer (z) result */
			    fx_annotate_arg(sc, cddr(body), args);
			  else zs_fxable = false;
			  fx_annotate_arg(sc, cdr(false_p), args);  /* inner test */
			  fx_annotate_args(sc, cdr(la), args);      /* la arg(s) */
			  if (pars == 3)
			    {
			      if (optimize_op(body) != OP_TC_IF_A_Z_IF_A_L3A_Z)
				fx_annotate_args(sc, cdr(in_false), args);
			      if (optimize_op(body) != OP_TC_IF_A_Z_IF_A_Z_L3A)
				fx_annotate_args(sc, cdr(in_true), args);
			    }
			  if (optimize_op(body) != OP_TC_IF_A_Z_IF_A_L3A_L3A)
			    {
			      if (is_fxable(sc, car(z)))
				fx_annotate_arg(sc, z, args);       /* inner (z) result */
			      else zs_fxable = false;
			    }
			  if ((has_fx(cddr(body))) && (has_fx(z)))
			    fx_tree(sc, cdr(body), car(args), (pars > 1) ? cadr(args) : NULL, (pars > 2) ? caddr(args) : NULL, false);
			  if (zs_fxable) set_optimized(body);
			  return(zs_fxable);
			}}}}

	  if ((pars == 2) &&
	      (false_len == 3) &&
	      (car(false_p) == sc->let_star_symbol))
	    {
	      const s7_pointer letv = cadr(false_p);
	      s7_pointer letb;
	      if (!is_pair(letv)) return(false);
	      letb = caddr(false_p);
	      for (s7_pointer var = letv; is_pair(var); var = cdr(var))
		if (!is_fxable(sc, cadar(var)))
		  return(false);
	      if ((is_proper_list_4(sc, letb)) &&
		  (car(letb) == sc->if_symbol) &&
		  (is_fxable(sc, cadr(letb))))
		{
		  const s7_pointer l2a = cadddr(letb);
		  if ((car(l2a) == name) &&
		      (is_proper_list_3(sc, l2a)) &&
		      (is_fxable(sc, cadr(l2a))) &&
		      (is_safe_fxable(sc, caddr(l2a))))
		    {
		      bool zs_fxable;
		      set_safe_optimize_op(body, OP_TC_IF_A_Z_LET_IF_A_Z_L2A);
		      fx_annotate_args(sc, cdr(l2a), args);
		      zs_fxable = is_fxable(sc, caddr(letb));
		      fx_annotate_args(sc, cdr(letb), args);
		      for (s7_pointer var = letv; is_pair(var); var = cdr(var))
			fx_annotate_arg(sc, cdar(var), args);
		      fx_tree(sc, cdar(letv), car(args), cadr(args), NULL, true); /* first var of let*, second var of let* can't be fx_treed */
		      fx_tree(sc, cdr(body), car(args), cadr(args), NULL, true);  /* these are references to the outer let */
		      fx_tree(sc, cdr(l2a), caar(letv), (is_pair(cdr(letv))) ? caadr(letv) : NULL, NULL, true);
		      fx_tree(sc, cdr(letb), caar(letv), (is_pair(cdr(letv))) ? caadr(letv) : NULL, NULL, true);
		      fx_tree_outer(sc, cddr(letb), car(args), cadr(args), NULL, true);
		      if (!is_fxable(sc, caddr(body)))
			return(false);
		      fx_annotate_arg(sc, cddr(body), args);
		      return(zs_fxable);
		    }}}}}

  /* let */
  if ((is_proper_list_3(sc, body)) &&
      (car(body) == sc->let_symbol) &&
      (is_proper_list_1(sc, cadr(body))) &&
      (is_fxable(sc, cadr(caadr(body)))) && /* let one var is fxable */
      (is_pair(caddr(body))))
    return(check_tc_let(sc, name, pars, args, body));

  /* cond */
  if (car(body) == sc->cond_symbol)
    return(check_tc_cond(sc, name, pars, args, body));

  /* case */
  if (((pars >= 1) && (pars <= 3)) &&
      (car(body) == sc->case_symbol) &&
      (is_pair(cdr(body))) &&
      (is_fxable(sc, cadr(body))))
    return(check_tc_case(sc, name, args, body));

  /* when */
  if ((pars >= 1) && (pars <= 3) &&
      ((car(body) == sc->when_symbol) || (car(body) == sc->unless_symbol)) &&
      (is_fxable(sc, cadr(body))))
    return(check_tc_when(sc, name, pars, args, body));
  return(false);
}
