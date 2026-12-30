#include "s7_internal.h"
#include "s7_slot_lookup.h"


/* Functions migrated from src/s7.c */
bool is_proper_quote(s7_scheme *sc, s7_pointer p)
{
  return((is_safe_quoted_pair(sc, p)) &&
	 (is_pair(cdr(p))) &&
	 (is_null(cddr(p))));
}

 s7_pointer inline_lookup_from(s7_scheme *sc, const s7_pointer symbol, s7_pointer let)
{
  /* splitting out the no-sc WITH_GCC case made no difference in speed, same if using s7_int id = symbol_id(symbol) */
  if (let_id(let) == symbol_id(symbol))
    return(local_value(symbol));
  if (let_id(let) > symbol_id(symbol)) /* let is newer so look back in the outlet chain */
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
	return(local_value(symbol));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(slot_value(slot));

  if (is_slot(global_slot(symbol)))
    return(global_value(symbol));
#if WITH_GCC && ((!__cplusplus) || (!__clang__))
  return(NULL); /* much faster than various alternatives */
#else
  return(unbound_variable(sc, symbol)); /* only use of sc */
#endif
}

s7_pointer s7i_lookup_p_p(s7_scheme *sc, s7_pointer symbol) {return(lookup(sc, symbol));}

s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let)
{
  if (let_id(let) == symbol_id(symbol))
    return(T_Slt(local_slot(symbol)));
  if (let_id(let) > symbol_id(symbol))
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
	return(T_Slt(local_slot(symbol)));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(T_Slt(slot));
  return(T_Sld(global_slot(symbol))); /* #<undefined> when (define x ...) and x is not yet defined */
}

s7_pointer s7_slot(s7_scheme *sc, s7_pointer symbol) {return(lookup_slot_from(symbol, sc->curlet));}

s7_pointer lookup_slot_with_let(s7_scheme *sc, s7_pointer symbol, s7_pointer let) {return(lookup_slot_from(symbol, let));}

s7_pointer s7_slot_value(s7_pointer slot) {return(slot_value(slot));}

s7_pointer s7_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value) {slot_set_value(slot, value); return(value);}

void s7_slot_set_real_value(s7_scheme *sc, s7_pointer slot, s7_double value) {set_real(slot_value(slot), value);}

s7_pointer symbol_to_local_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer let) /* assumes e is a let */
{
  if (T_Let(let) == sc->rootlet)
    return(global_slot(symbol));
  if (!is_global(symbol))  /* i.e. rootlet is not the desired let, and the symbol might have a local value */
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(slot);
  return(sc->undefined);
}

s7_pointer s7_symbol_value(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer slot = s7_slot(sc, sym);
  return((is_slot(slot)) ? slot_value(slot) : sc->undefined);
}

s7_pointer s7_symbol_local_value(s7_scheme *sc, s7_pointer sym, s7_pointer let)
{
  if (let_id(let) == symbol_id(sym))
    return(local_value(sym));
  if (let_id(let) > symbol_id(sym))
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(sym));
      if (let_id(let) == symbol_id(sym))
	return(local_value(sym));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == sym)
	return(slot_value(slot));

  /* maybe let is local but sym is global but previously shadowed */
  if (is_slot(global_slot(sym)))
    return(global_value(sym));

  /* (let ((e (curlet))) (let ((a 1)) (symbol->value 'a e))) -> #<undefined> not 1 */
  return(sc->undefined); /* 29-Nov-17 */
}

s7_pointer s7_symbol_set_value(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  s7_pointer slot = s7_slot(sc, sym);   /* if immutable should this return an error? */
  if (is_slot(slot))
    slot_set_value(slot, val); /* with_hook? */
  return(val);
}

bool direct_memq(const s7_pointer symbol, s7_pointer symbols) /* also used in s7_stacktrace.c */
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    if (car(syms) == symbol)
      return(true);
  return(false);
}

bool direct_translucent_member(const s7_pointer symbol, s7_pointer symbols)
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    {
      if (car(syms) == symbol) return(true);
      if ((is_pair(car(syms))) && (is_translucent(caar(syms))) && (is_pair(cdar(syms))) && (cadar(syms) == symbol)) return(true);
    }
  return(false);
}

bool direct_assq(const s7_pointer symbol, s7_pointer symbols) /* used only below in do_symbol_is_safe */
{
  for (s7_pointer syms = symbols; is_pair(syms); syms = cdr(syms))
    if (caar(syms) == symbol)
      return(true);
  return(false);
}
