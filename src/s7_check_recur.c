#include "s7_internal.h"
#include "s7_check_recur.h"
#include "s7_list_core.h"
#include "s7_fx_tree.h"
#include "s7_port.h"
#include "s7_optimizer_internal.h"
#include "s7_fx_choose.h"
bool is_proper_list_3(s7_scheme *sc, s7_pointer p);
bool is_h_optimized(s7_pointer p);
#define rec_set_test_clause(p, c) set_opt2_pair(p, T_Pair(c)) /* these check T_Lst in set_opt2_pair, but here we want pairs */
#define rec_set_done_clause(p, c) set_opt1_pair(p, T_Pair(c))
#define rec_set_call_clause(p, c) set_opt3_pair(p, T_Pair(c))
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);
#define rec_test_clause(p)        opt2_pair(p)
#define rec_done_clause(p)        opt1_pair(p)
#define rec_call_clause(p)        opt3_pair(p)
bool is_proper_list_1(s7_scheme *sc, s7_pointer p);

bool check_recur_if_and_cond(s7_scheme *sc, const s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  const bool if_case = car(body) == sc->if_symbol;
  const s7_pointer test = (if_case) ? cadr(body) : caadr(body); /* (if test...) or (cond ((test...))) */
  /* if ((S7_DEBUGGING) && ((pars < 1) || (pars > 3))) fprintf(stderr, "%s[%d]: pars: %d\n", __func__, __LINE__, pars); */
  if (is_fxable(sc, test)) /* pars prechecked to be 1 <= pars <= 3 */
    {
      const s7_pointer true_p = (if_case) ? caddr(body) : cadr(cadr(body));
      const s7_pointer false_p = (if_case) ? cadddr(body) : cadr(caddr(body));
      int true_case = -1;
      if ((!if_case) &&
	  ((!is_proper_list_2(sc, cadr(body))) || /* if !if_case, we want (cond (a b) (else|#t c)) */
	   (!is_proper_list_2(sc, caddr(body)))))
	return(false);
      if ((is_fxable(sc, true_p)) && (is_proper_list_3(sc, false_p)) && (is_h_optimized(false_p)))  /* the c-op -- true_p is done*/
	true_case = 0;
      else
	if ((is_fxable(sc, false_p)) && (is_proper_list_3(sc, true_p)) && (is_h_optimized(true_p))) /* true_p is call */
	  true_case = 1;
      if (true_case >= 0) /* (if expr z (op (name x) (name y))) or (if expr (op (name...)...) z */
	{
	  const bool true_quits = (true_case == 0);
	  const s7_pointer calls = true_quits ? cdr(false_p) : cdr(true_p);
	  const s7_pointer call1 = car(calls);
	  const s7_pointer call2 = cadr(calls);
	  bool call1_fxable;

	  if ((((pars == 1) && (is_proper_list_2(sc, call1)) && (is_proper_list_2(sc, call2))) ||
	       ((pars == 2) && (is_proper_list_3(sc, call1)) && (is_proper_list_3(sc, call2))) ||
	       ((pars == 3) && (is_proper_list_4(sc, call1)) && (is_proper_list_4(sc, call2)))) &&
	      (car(call1) == name) && (car(call2) == name) &&
	      (is_fxable(sc, cadr(call1))) && (is_fxable(sc, cadr(call2))) &&
	      ((pars == 1) || ((is_fxable(sc, caddr(call1))) && (is_fxable(sc, caddr(call2))))) &&
	      ((pars <= 2) || ((is_fxable(sc, cadddr(call1))) && (is_fxable(sc, cadddr(call2))))))
	    {
	      rec_set_test_clause(body, (if_case) ? cdr(body) : cadr(body));
	      rec_set_done_clause(body, (true_quits) ? ((if_case) ? cddr(body) : cdadr(body)) : ((if_case) ? cdddr(body) : cdaddr(body)));
	      rec_set_call_clause(body, car((true_quits) ? ((if_case) ? cdddr(body) : cdaddr(body)) : ((if_case) ? cddr(body) : cdadr(body))));
	      if (true_quits) set_true_is_done(body);
	      set_safe_optimize_op(body, (pars == 1) ? OP_RECUR_IF_A_A_opLA_LAq :
				           ((pars == 2) ? OP_RECUR_IF_A_A_opL2A_L2Aq : OP_RECUR_IF_A_A_opL3A_L3Aq));
	      fx_annotate_args(sc, cdr(call1), args);
	      fx_annotate_args(sc, cdr(call2), args);
	      fx_annotate_arg(sc, rec_test_clause(body), args);
	      fx_annotate_arg(sc, rec_done_clause(body), args);
	      fx_tree(sc, cdr(body), car(args), (pars >= 2) ? cadr(args) : NULL, (pars == 3) ? caddr(args) : NULL, false);
	      return(true);
	    }

	  call1_fxable = is_fxable(sc, call1);
	  if (((call1_fxable) &&
	       (((pars == 1) && (is_proper_list_2(sc, call2))) ||
		((pars == 2) && (is_proper_list_3(sc, call2))) ||
		((pars == 3) && (is_proper_list_4(sc, call2)))) &&
	       (car(call2) == name) && (is_fxable(sc, cadr(call2))) &&
	       ((pars == 1) || (is_fxable(sc, caddr(call2)))) &&
	       ((pars <= 2) || (is_fxable(sc, cadddr(call2))))) ||
	      ((is_fxable(sc, call2)) &&
	       (((pars == 1) && (is_proper_list_2(sc, call1))) ||
		((pars == 2) && (is_proper_list_3(sc, call1))) ||
		((pars == 3) && (is_proper_list_4(sc, call1)))) &&
	       (car(call1) == name) && (is_fxable(sc, cadr(call1))) &&
	       ((pars == 1) || (is_fxable(sc, caddr(call1)))) &&
	       ((pars <= 2) || (is_fxable(sc, cadddr(call1))))))
	    {
	      rec_set_test_clause(body, (if_case) ? cdr(body) : cadr(body));
	      rec_set_done_clause(body, (true_quits) ? ((if_case) ? cddr(body) : cdadr(body)) : ((if_case) ? cdddr(body) : cdaddr(body)));
	      rec_set_call_clause(body, car((true_quits) ? ((if_case) ? cdddr(body) : cdaddr(body)) : ((if_case) ? cddr(body) : cdadr(body))));
	      rec_set_call_clause(rec_call_clause(body), (call1_fxable) ? caddr(rec_call_clause(body)) : cadr(rec_call_clause(body)));
	      if (call1_fxable) set_a_is_cadr(rec_call_clause(body));
	      if (true_quits) set_true_is_done(body);
	      set_safe_optimize_op(body, (pars == 1) ? OP_RECUR_IF_A_A_opA_LAq :
				           ((pars == 2) ? OP_RECUR_IF_A_A_opA_L2Aq : OP_RECUR_IF_A_A_opA_L3Aq));
	      fx_annotate_arg(sc, (call1_fxable) ? calls : cdr(calls), args); /* call1 == car(calls) */
	      fx_annotate_args(sc, (call1_fxable) ? cdr(call2) : cdr(call1), args);
	      fx_annotate_arg(sc, rec_test_clause(body), args);
	      fx_annotate_arg(sc, rec_done_clause(body), args);
	      fx_tree(sc, cdr(body), car(args), (pars >= 2) ? cadr(args) : NULL, (pars == 3) ? caddr(args) : NULL, false);
	      return(true);
	    }}}
  return(false);
}

bool check_recur_if(s7_scheme *sc, const s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  const s7_pointer test = cadr(body);
  if (is_fxable(sc, test))                   /* if_(A)... */
    {
      const s7_pointer obody = cddr(body);
      s7_pointer call = NULL;
      const s7_pointer true_p = car(obody);        /* if_a_(A)... */
      const s7_pointer false_p = cadr(obody);      /* if_a_a_(A) */

      if ((pars <= 3) &&
	  (is_fxable(sc, true_p)) &&
	  (is_proper_list_4(sc, false_p)))
	{
	  if (car(false_p) == sc->if_symbol) /* if_a_a_(if...) */
	    {
	      const s7_pointer test2 = cadr(false_p);
	      const s7_pointer true2 = caddr(false_p);
	      const s7_pointer false2 = cadddr(false_p);
	      if ((is_fxable(sc, test2)) &&
		  (is_proper_list_3(sc, false2)) &&  /* opa_l2aq or opl2a_l2aq */
		  (is_h_optimized(false2)))          /* the c-op */
		{
		  const s7_pointer la1 = cadr(false2);
		  const s7_pointer la2 = caddr(false2);
		  if ((is_fxable(sc, true2)) &&
		      (((pars == 1) && (is_proper_list_2(sc, la1)) && (is_proper_list_2(sc, la2))) ||
		       ((pars == 2) && (is_proper_list_3(sc, la1)) && (is_proper_list_3(sc, la2))) ||
		       ((pars == 3) && (is_proper_list_4(sc, la1)) && (is_proper_list_4(sc, la2)))) &&
		      (car(la1) == name) && (car(la2) == name) &&
		      (is_fxable(sc, cadr(la1))) &&  (is_fxable(sc, cadr(la2))) &&
		      ((pars == 1) || ((is_fxable(sc, caddr(la1))) && (is_fxable(sc, caddr(la2))))) &&
		      ((pars <= 2) || ((is_fxable(sc, cadddr(la1))) && (is_fxable(sc, cadddr(la2))))))
		    {
		      set_safe_optimize_op(body, (pars == 1) ? OP_RECUR_IF_A_A_IF_A_A_opLA_LAq :
					           ((pars == 2) ? OP_RECUR_IF_A_A_IF_A_A_opL2A_L2Aq : OP_RECUR_IF_A_A_IF_A_A_opL3A_L3Aq));
		      fx_annotate_arg(sc, cdr(body), args);
		      fx_annotate_arg(sc, obody, args);
		      fx_annotate_args(sc, cdr(false_p), args);
		      fx_annotate_args(sc, cdr(la1), args);
		      fx_annotate_args(sc, cdr(la2), args);
		      fx_tree(sc, cdr(body), car(args), (pars >= 2) ? cadr(args) : NULL, (pars == 3) ? caddr(args) : NULL, false);

		      rec_set_done_clause(body, cdr(false_p)); /* opt1 */
		      rec_set_test_clause(body, cdr(body));    /* opt2 */
		      rec_set_call_clause(body, false2);       /* opt3 */
		      rec_set_call_clause(false2, cdr(la2));

		      return(true);
		    }
		  if ((pars == 2) && (is_fxable(sc, cadr(false2))) &&
		      (is_proper_list_3(sc, true2)) && (car(true2) == name) && (is_fxable(sc, cadr(true2))) && (is_fxable(sc, caddr(true2))) &&
		      (is_proper_list_3(sc, la2)) && (car(la2) == name) && (is_fxable(sc, cadr(la2))) && (is_fxable(sc, caddr(la2))))
		    {
		      set_safe_optimize_op(body, OP_RECUR_IF_A_A_IF_A_L2A_opA_L2Aq);
		      fx_annotate_arg(sc, cdr(body), args);       /* if_(A)... */
		      fx_annotate_arg(sc, obody, args);           /* if_a_(A)... */
		      fx_annotate_arg(sc, cdr(false_p), args);    /* if_a_a_if_(A)... */
		      fx_annotate_args(sc, cdr(true2), args);     /* if_a_a_if_a_l(AA)... */
		      fx_annotate_arg(sc, cdr(false2), args);     /* if_a_a_if_a_l2a_op(A).. */
		      fx_annotate_args(sc, cdr(la2), args);       /* if_a_a_if_a_l2a_opa_l(AA)q */
		      fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
		      rec_set_call_clause(body, false2);
		      rec_set_call_clause(false2, la2);
		      rec_set_test_clause(body, cdr(body));
		      rec_set_done_clause(body, cddr(body));
		      rec_set_done_clause(cdr(body), cdr(cadddr(body)));
		      return(true);
		    }}}

	  if (car(false_p) == sc->and_symbol)
	    {
	      const s7_pointer a1 = cadr(false_p);
	      const s7_pointer a2 = caddr(false_p);
	      const s7_pointer a3 = cadddr(false_p);
	      if ((is_fxable(sc, a1)) &&
		  (is_proper_list_3(sc, a2)) && (is_proper_list_3(sc, a3)) &&
		  (car(a2) == name) && (car(a3) == name) &&
		  (is_fxable(sc, cadr(a2))) && (is_fxable(sc, cadr(a3))) &&
		  (is_fxable(sc, caddr(a2))) && (is_fxable(sc, caddr(a3))))
		{
		  set_safe_optimize_op(body, OP_RECUR_IF_A_A_AND_A_L2A_L2A);
		  fx_annotate_arg(sc, cdr(body), args);       /* if_(A)... */
		  fx_annotate_arg(sc, cddr(body), args);      /* if_a_(A)... */
		  fx_annotate_arg(sc, cdr(false_p), args);    /* if_a_a_and_(A)... */
		  fx_annotate_args(sc, cdr(a2), args);        /* if_a_a_and_a_l(AA)... */
		  fx_annotate_args(sc, cdr(a3), args);        /* if_a_a_and_a_l2a_l(AA) */
		  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
		  rec_set_call_clause(body, false_p);
		  return(true);
		}}}

      /* this is ok, but no cond */
      if ((is_fxable(sc, true_p)) &&
	  (is_pair(false_p)) &&
	  (is_h_optimized(false_p)) &&
	  (is_pair(cdr(false_p))) &&
	  (is_pair(cddr(false_p))))
	call = false_p; /* if_a_a_call */
      else
	if ((is_fxable(sc, false_p)) &&
	    (is_pair(true_p)) &&
	    (is_h_optimized(true_p)) &&
	    (is_pair(cdr(true_p))) &&
	    (is_pair(cddr(true_p))))
	  call = true_p; /* if_a_call_a */

      if ((call) && (pars == 1) && (is_pair(cdddr(call))) && (is_null(cddddr(call)))) /* 3 args */
	{
	  const s7_pointer la1 = cadr(call);
	  const s7_pointer la2 = caddr(call);
	  const s7_pointer la3 = cadddr(call);
	  if ((is_proper_list_2(sc, la2)) && (is_proper_list_2(sc, la3)) &&
	      (car(la2) == name) && (car(la3) == name) &&
	      (is_fxable(sc, cadr(la2))) && (is_fxable(sc, cadr(la3))))
	    {
	      if ((is_proper_list_2(sc, la1)) && (car(la1) == name) && (is_fxable(sc, cadr(la1))))
		{
		  set_safe_optimize_op(body, OP_RECUR_IF_A_A_opLA_LA_LAq); /* these two need cond? */
		  fx_annotate_arg(sc, cdr(la1), args);
		}
	      else
		if (is_fxable(sc, la1))
		  {
		    set_safe_optimize_op(body, OP_RECUR_IF_A_A_opA_LA_LAq);
		    fx_annotate_arg(sc, cdr(call), args);
		  }
		else return(false);
	      fx_annotate_arg(sc, cdr(body), args);      /* test */
	      if (call == cadddr(body))
		{
		  set_true_is_done(body);
		  fx_annotate_arg(sc, cddr(body), args); /* result */
		}
	      else fx_annotate_arg(sc, cdddr(body), args);
	      fx_annotate_arg(sc, cdr(la2), args);       /* call args 2 and 3 */
	      fx_annotate_arg(sc, cdr(la3), args);
	      fx_tree(sc, cdr(body), car(args), NULL, NULL, false);
	      rec_set_call_clause(body, call);
	      rec_set_call_clause(call, la3);
	      rec_set_test_clause(body, cdr(body));
	      rec_set_done_clause(body, (true_is_done(body)) ? cddr(body) : cdddr(body));
	      return(true);
	    }}} /* if (is_fxable(sc, test)) at top */
  return(false);
}

bool check_recur(s7_scheme *sc, s7_pointer name, int32_t pars, s7_pointer args, s7_pointer body)
{
  /* if (proper_list_length(args) != pars) return(false); */
  if ((((car(body) == sc->if_symbol) && (proper_list_length(body) == 4)) ||   /* (if a a opla) */
       ((car(body) == sc->cond_symbol) && (proper_list_length(body) == 3) &&
	((caaddr(body) == sc->else_symbol) || (caaddr(body) == sc->T)))) &&    /* (cond ((a a)) (else|#t opla)) */
      (pars > 0) && (pars <= 3) &&
      (check_recur_if_and_cond(sc, name, pars, args, body)))
    return(true);

  if ((car(body) == sc->if_symbol) &&
      (proper_list_length(body) == 4))
    return(check_recur_if(sc, name, pars, args, body));

  if ((car(body) == sc->and_symbol) &&
      (pars == 2) &&
      (proper_list_length(body) == 3) &&
      (proper_list_length(caddr(body)) == 4) &&
      (caaddr(body) == sc->or_symbol) &&
      (is_fxable(sc, cadr(body))))
    {
      const s7_pointer or_p = caddr(body);
      const s7_pointer la1 = caddr(or_p);
      const s7_pointer la2 = cadddr(or_p);
      if ((is_fxable(sc, cadr(or_p))) &&
	  (proper_list_length(la1) == 3) &&
	  (proper_list_length(la2) == 3) &&
	  (car(la1) == name) &&
	  (car(la2) == name) &&
	  (is_fxable(sc, cadr(la1))) &&
	  (is_fxable(sc, caddr(la1))) &&
	  (is_fxable(sc, cadr(la2))) &&
	  (is_fxable(sc, caddr(la2))))
	{
	  set_safe_optimize_op(body, OP_RECUR_AND_A_OR_A_L2A_L2A);
	  fx_annotate_args(sc, cdr(la1), args);
	  fx_annotate_args(sc, cdr(la2), args);
	  fx_annotate_arg(sc, cdr(body), args);
	  fx_annotate_arg(sc, cdr(or_p), args);
	  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
	  rec_set_call_clause(body, or_p);
	  return(true);
	}}

  if (car(body) == sc->cond_symbol)
    {
      const s7_pointer clause = cadr(body);
      s7_pointer clause2 = NULL;
      if ((is_proper_list_1(sc, (cdr(clause)))) &&
	  (is_fxable(sc, car(clause))) &&
	  (is_fxable(sc, cadr(clause))))
	{
	  s7_pointer la_clause = caddr(body);
	  const s7_int len = proper_list_length(body);
	  if (len == 4)
	    {
	      if ((is_proper_list_2(sc, la_clause)) &&
		  (is_fxable(sc, car(la_clause))))
		{
		  clause2 = la_clause;
		  la_clause = cadddr(body);
		}
	      else return(false);
	    }
	  if ((is_proper_list_2(sc, la_clause)) &&
	      ((car(la_clause) == sc->T) ||
	       ((car(la_clause) == sc->else_symbol) && (is_global(sc->else_symbol)))) &&
	      (is_pair(cadr(la_clause))))
	    {
	      la_clause = cadr(la_clause); /* (c_op arg (recur par)) or (c_op (recur) (recur)) or (op|l a l2a) */
	      if (is_proper_list_2(sc, cdr(la_clause)))
		{
		  if (is_h_optimized(la_clause))
		    {
		      if ((is_fxable(sc, cadr(la_clause))) &&
			  (len == 4) && (pars == 2) &&
			  (is_proper_list_3(sc, cadr(clause2))) &&
			  (caadr(clause2) == name))
			{
			  const s7_pointer la = caddr(la_clause);
			  if ((is_pair(la)) && (car(la) == name) && (is_pair(cdr(la))) && (is_fxable(sc, cadr(la))) &&
			      (is_pair(cddr(la))) && (is_fxable(sc, caddr(la))) && (is_null(cdddr(la))))
			    {
			      const s7_pointer l2a = cadr(clause2);
			      if ((is_fxable(sc, cadr(l2a))) && /* args to first l2a */
				  (is_fxable(sc, caddr(l2a))))
				{
				  set_safe_optimize_op(body, OP_RECUR_IF_A_A_IF_A_L2A_opA_L2Aq);
				  fx_annotate_arg(sc, clause2, args);
				  fx_annotate_args(sc, cdr(l2a), args);
				  rec_set_call_clause(body, la_clause);
				  rec_set_test_clause(body, cadr(body));
				  rec_set_done_clause(body, cdadr(body));
				  rec_set_done_clause(cdr(body), caddr(body));
				}
			      else return(false);
			      fx_annotate_args(sc, clause, args);
			      fx_annotate_arg(sc, cdr(la_clause), args);
			      fx_annotate_args(sc, cdr(la), args);
			      fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
			      rec_set_call_clause(la_clause, la);
			      return(true);
			    }}
		      else
			{
			  if ((len == 4) &&
			      (is_fxable(sc, cadr(clause2))))
			    {
			      const s7_pointer la1 = cadr(la_clause);
			      const s7_pointer la2 = caddr(la_clause);
			      bool happy = false;
			      /* following 9 lines are copied from check_recur_if 77378 (len=body length) -- combine? */
			      if ((((pars == 1) && (is_proper_list_2(sc, la1)) && (is_proper_list_2(sc, la2))) ||
				   ((pars == 2) && (is_proper_list_3(sc, la1)) && (is_proper_list_3(sc, la2))) ||
				   ((pars == 3) && (is_proper_list_4(sc, la1)) && (is_proper_list_4(sc, la2)))) &&
				  (car(la1) == name) && (car(la2) == name) &&
				  (is_fxable(sc, cadr(la1))) &&  (is_fxable(sc, cadr(la2))) &&
				  ((pars == 1) || ((is_fxable(sc, caddr(la1))) && (is_fxable(sc, caddr(la2))))) &&
				  ((pars <= 2) || ((is_fxable(sc, cadddr(la1))) && (is_fxable(sc, cadddr(la2))))))
				{
				  set_safe_optimize_op(body, (pars == 1) ? OP_RECUR_IF_A_A_IF_A_A_opLA_LAq :
						               ((pars == 2) ? OP_RECUR_IF_A_A_IF_A_A_opL2A_L2Aq : OP_RECUR_IF_A_A_IF_A_A_opL3A_L3Aq));
				  fx_annotate_args(sc, cdr(la1), args);
				  rec_set_done_clause(body, caddr(body)); /* opt1 -- not "done" */
				  rec_set_test_clause(body, cadr(body));  /* opt2 */
				  happy = true;
				}
			      else
				if ((pars == 2) && (is_fxable(sc, la1)) &&
				    (is_proper_list_3(sc, la2)) && (car(la2) == name) && (is_fxable(sc, cadr(la2))) && (is_fxable(sc, caddr(la2))))
				  {
				    set_safe_optimize_op(body, OP_RECUR_COND_A_A_A_A_opA_L2Aq); /* see if_a_a_if_a_l2a_opa_l2a, first l2a->a */
				    fx_annotate_arg(sc, cdr(la_clause), args);
				    happy = true;
				  }
			      if (happy)
				{
				  fx_annotate_args(sc, clause, args);
				  fx_annotate_args(sc, clause2, args);
				  fx_annotate_args(sc, cdr(la2), args);
				  fx_tree(sc, cdr(body), car(args), (pars > 1) ? cadr(args) : NULL, (pars == 3) ? caddr(args) : NULL, false);
				  rec_set_call_clause(body, la_clause); /* opt3 */
				  rec_set_call_clause(la_clause, cdr(la2));
				  return(true);
				}}}}
		  else
		    {
		      if (clause2)
			{
			  const s7_pointer l2a = cadr(clause2);
			  if ((pars == 2) && (len == 4) &&
			      (is_proper_list_3(sc, l2a)) && (car(l2a) == name) && (is_fxable(sc, cadr(l2a))) && (is_fxable(sc, caddr(l2a))))
			    {
			      const s7_pointer la1 = cadr(la_clause);
			      const s7_pointer la2 = caddr(la_clause);
			      if ((is_fxable(sc, la1)) &&
				  (is_proper_list_3(sc, la2)) && (car(la2) == name) && (is_fxable(sc, cadr(la2))) && (is_fxable(sc, caddr(la2))))
				{
				  set_safe_optimize_op(body, OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq);
				  fx_annotate_args(sc, clause, args);
				  fx_annotate_arg(sc, clause2, args);
				  fx_annotate_args(sc, cdr(l2a), args);
				  fx_annotate_arg(sc, cdr(la_clause), args);
				  fx_annotate_args(sc, cdr(la2), args);
				  fx_tree(sc, cdr(body), car(args), cadr(args), NULL, false);
				  rec_set_call_clause(body, la_clause);
				  rec_set_call_clause(la_clause, cdr(la2));
				  return(true);
				}}}}}}}}
  return(false);
}
