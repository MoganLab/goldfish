#include "s7_internal.h"
#include "s7_cond_expand.h"
#include "s7_apply.h"
#include "s7_load.h"



/* Functions migrated from src/s7.c */
s7_pointer g_reader_cond(s7_scheme *sc, s7_pointer args) /* (reader-cond clause . clauses) */
{
  for (s7_pointer clauses = args; is_pair(clauses); clauses = cdr(clauses))
    {
      const s7_pointer clause = car(clauses);
      s7_pointer val;
      if (!is_pair(clause))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "reader-cond: clause is not a pair, ~S", 37), clause));
      val = s7_eval(sc, car(clause), sc->rootlet);
      if (val != sc->F)
	{
	  if (is_null(cdr(clause)))
	    return(val);
	  if (cadr(clause) == sc->feed_to_symbol)
	    {
	      s7_pointer func = s7_eval(sc, caddr(clause), sc->rootlet);
	      return(s7_apply_function(sc, func, list_1(sc, val)));
	    }
	  if (is_null(cddr(clause)))
	    return(cadr(clause));
	  return(g_apply_values(sc, list_1(sc, cdr(clause))));
	}}
  return(sc->no_value);
}

s7_pointer cond_expand_clause_to_tree(s7_scheme *sc, s7_pointer clause)
{
  if (is_symbol(clause))
    {
      if ((clause == sc->or_symbol) || (clause == sc->and_symbol) || (clause == sc->not_symbol))
	return(clause);
      return(make_boolean(sc, is_a_feature(clause, global_value(sc->features_symbol))));
    }
  if (!is_pair(clause))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand car(clause) entry is unexpected: ~S", 47), clause));
  return(cons(sc, cond_expand_clause_to_tree(sc, car(clause)),
	      (is_null(cdr(clause))) ? sc->nil : cond_expand_clause_to_tree(sc, cdr(clause))));
}

s7_pointer g_cond_expand(s7_scheme *sc, s7_pointer args) /* (reader-cond clause . clauses) */
{
  if (!is_pair(args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_1(sc, wrap_string(sc, "cond-expand has no clauses?", 27)));
  for (s7_pointer clauses = args; is_pair(clauses); clauses = cdr(clauses))
    {
      const s7_pointer clause = car(clauses);
      if (!is_pair(clause))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand clause is not a pair: ~S", 36), clause));
      if (((is_symbol(car(clause))) &&
	   ((car(clause) == sc->else_symbol) ||
	    (is_a_feature(car(clause), global_value(sc->features_symbol))))) ||
	  ((is_pair(car(clause))) &&
	   (s7_eval(sc, cond_expand_clause_to_tree(sc, car(clause)), sc->rootlet) == sc->T)))
	{
	  if (is_null(cddr(clause)))
	    return(cadr(clause));
	  return(g_apply_values(sc, list_1(sc, cdr(clause))));
	}
      else
	if ((!is_pair(car(clause))) && (!is_symbol(car(clause))))
	  error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "cond-expand car(clause) is not a symbol or a pair: ~S", 53), clause));
    }
  return(sc->no_value);
}
