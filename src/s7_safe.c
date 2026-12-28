/* s7_safe.c - symbol safety analysis helpers (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_safe.h"
s7_pointer s7i_safe_find_uncomplicated_symbol(s7_scheme *sc, s7_pointer s, s7_pointer l);
bool s7i_safe_arg_findable(s7_scheme *sc, s7_pointer a, s7_pointer l);
#define symbol_is_in_big_symbol_set(Sc, Sym) (big_symbol_tag(Sym) == (Sc)->big_symbol_tag)
static bool direct_assq(s7_pointer symbol, s7_pointer symbols) { for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms)) if (caar(syms) == symbol) return true; return false; }


bool do_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list)
{
  return((is_slot(global_slot(sym))) ||
	 (direct_assq(sym, var_list)) ||
	 (is_bound_symbol(sc, sym)));
}

bool let_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list)
{
  if (is_slot(global_slot(sym)))
    return(true);
  if (var_list == sc->rootlet)
    return(false);
  return((!is_with_let_let(var_list)) && (is_bound_symbol(sc, sym)));
}

bool let_symbol_is_safe_or_listed(s7_scheme *sc, s7_pointer sym, s7_pointer var_list)
{
  return((symbol_is_in_big_symbol_set(sc, sym)) ||
	 (let_symbol_is_safe(sc, sym, var_list)));
}

bool let_star_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list)
{
  return((symbol_is_in_big_symbol_set(sc, sym)) ||
	 (is_slot(global_slot(sym))) ||
	 ((is_let(var_list)) && (!is_with_let_let(var_list)) && (is_bound_symbol(sc, sym))));
}

bool pair_symbol_is_safe(s7_scheme *unused_sc, s7_pointer sym, s7_pointer symbols)
{
  return((is_slot(global_slot(sym))) ||
	 (direct_memq(sym, symbols)));  /* optimize_syntax pushes :if (and others like () I think) on this list */
}

bool symbol_is_safe(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list)
{
  if (is_symbol(arg)) /* maybe normal here but check clo* key (see below) */
    {
      if (is_keyword(arg)) return(true);
      if (sc->in_with_let) return(pair_symbol_is_safe(sc, arg, let_or_list));
      if (is_slot(global_slot(arg))) return(true);
      if ((!symbol_is_in_big_symbol_set(sc, arg)) &&
	  (!s7i_safe_arg_findable(sc, arg, let_or_list)))
	return(false);
    }
  return(true);
}

bool unsafe_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer symbols)
{
  s7_pointer slot;
  if (!is_symbol(sym)) return(false);
  slot = s7i_safe_find_uncomplicated_symbol(sc, sym, symbols); /* how to catch local c-funcs here? */
  if (!is_slot(slot)) return(false);
  return(is_safe_c_function(slot_value(slot)));
}

bool symbols_are_safe(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list)
{
  for (s7_pointer p = args; is_pair(p); p = cdr(p))
    {
      s7_pointer arg = car(p);
      if ((is_normal_symbol(arg)) &&
	  (!symbol_is_in_big_symbol_set(sc, arg)) &&
	  (!s7i_safe_arg_findable(sc, arg, let_or_list)))
	return(false);
    }
  return(true);
}
