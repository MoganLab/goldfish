/* s7_apply.c - quasiquote support (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_apply.h"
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
