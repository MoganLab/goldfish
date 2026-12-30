#include "s7_internal.h"
#include "s7_api_more.h"
#include "s7_symbol.h"
#include "s7_setters.h"
#include "s7_list_core.h"
#undef inline_mallocate
#define inline_mallocate(Sc, Sz) s7i_inline_mallocate(Sc, Sz)










/* Functions migrated from src/s7.c */
s7_pointer s7_make_keyword(s7_scheme *sc, const char *key)
{
  const size_t slen = (size_t)safe_strlen(key);
  block_t *b = inline_mallocate(sc, slen + 2);
  char *name = (char *)block_data(b);
  name[0] = ':';
  memcpy((void *)(name + 1), (const void *)key, slen);
  name[slen + 1] = '\0';
  {
    s7_pointer sym = inline_make_symbol(sc, name, slen + 1); /* keyword slot etc taken care of here (in new_symbol actually) */
    liberate(sc, b);
    return(sym);
  }
}

double s7_round(double number) {return((number < 0.0) ? ceil(number - 0.5) : floor(number + 0.5));}

s7_pointer s7_setter(s7_scheme *sc, s7_pointer obj) {return(setter_p_pp(sc, obj, sc->curlet));}

void protect_setter(s7_scheme *sc, s7_pointer sym, s7_pointer setter)
{
  if (sc->protected_setters_size == sc->protected_setters_loc)
    {
      const s7_int size = sc->protected_setters_size;
      const s7_int new_size = 2 * size;
      block_t *old_b = vector_block(sc->protected_setters);    /* old_b is liberated by reallocate below */
      block_t *new_b = reallocate(sc, old_b, new_size * sizeof(s7_pointer));
      block_info(new_b) = NULL;
      vector_block(sc->protected_setters) = new_b;
      vector_elements(sc->protected_setters) = (s7_pointer *)block_data(new_b);
      vector_length(sc->protected_setters) = new_size;

      old_b = vector_block(sc->protected_setter_symbols);      /* old_b is liberated by reallocate below */
      new_b = reallocate(sc, old_b, new_size * sizeof(s7_pointer));
      vector_block(sc->protected_setter_symbols) = new_b;
      vector_elements(sc->protected_setter_symbols) = (s7_pointer *)block_data(new_b);
      vector_length(sc->protected_setter_symbols) = new_size;

      for (s7_int i = size; i < new_size; i++)
	{
	  vector_element(sc->protected_setters, i) = sc->unused;
	  vector_element(sc->protected_setter_symbols, i) = sc->unused;
	}
      sc->protected_setters_size = new_size;
    }
  {
    s7_int loc = sc->protected_setters_loc++;
    vector_element(sc->protected_setters, loc) = setter; /* has_closure => T_Prc[Clo?](setter) checked earlier */
    vector_element(sc->protected_setter_symbols, loc) = sym;
  }
}

s7_pointer s7_set_setter(s7_scheme *sc, s7_pointer obj, s7_pointer setter)
{
  if (is_symbol(obj))
    {
      if (slot_has_setter(global_slot(obj)))
	for (s7_int index = 0; index < sc->protected_setters_loc; index++)
	  if (vector_element(sc->protected_setter_symbols, index) == obj)
	    {
	      const s7_pointer old_func = vector_element(sc->protected_setters, index);
	      if ((is_any_procedure(old_func)) && /* i.e. not #f! */
		  (is_immutable(old_func)))
		return(setter);
	      vector_element(sc->protected_setters, index) = setter;
	      slot_set_setter(global_slot(obj), setter);
	      if ((setter != sc->F) && (s7_is_aritable(sc, setter, 3)))
		set_has_let_arg(setter);
	      return(setter);
	    }
      if (setter != sc->F)
	{
	  slot_set_has_setter(global_slot(obj));
	  if (!is_c_function(setter)) protect_setter(sc, obj, T_Clo(setter)); /* c_functions don't need GC protection */
	  slot_set_setter(global_slot(obj), setter);
	  if (s7_is_aritable(sc, setter, 3))
	    set_has_let_arg(setter);
	  return(setter);
	}
      slot_set_setter(global_slot(obj), sc->F);
      return(sc->F);
    }
  return(g_set_setter(sc, set_plist_2(sc, obj, setter))); /* if T_Clo(setter), doesn't it need GC protection as above? */
}

s7_pointer symbol_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_pointer slot = s7_slot(sc, sym);
  if (!is_slot(slot))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "set!: '~S is unbound", 20), sym));
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->symbol_symbol, sym));
  slot_set_value(slot, val);
  return(val);
}

s7_pointer g_symbol_set(s7_scheme *sc, s7_pointer args) /* (set! (symbol <lst>) <val>) */
{
  s7_int len;
  s7_pointer lst;
  if (is_null(cddr(args)))
    return(symbol_set_1(sc, g_symbol(sc, set_plist_1(sc, car(args))), cadr(args)));
  len = proper_list_length(args) - 1;
  lst = safe_list_if_possible(sc, len);
  if (in_heap(lst)) gc_protect_via_stack(sc, lst);
  {
    s7_int i = 0;
    for (s7_pointer ap = args, lp = lst; i < len; ap = cdr(ap), lp = cdr(lp), i++) set_car(lp, car(ap));
  }
  {
    s7_pointer val = symbol_set_1(sc, g_symbol(sc, lst), s7_list_ref(sc, args, len));
    if (in_heap(lst)) unstack_gc_protect(sc); else clear_safe_list_in_use(sc, lst);
    return(val);
  }
}

bool xc_perfect_sqrt(s7_int n, s7_int *out)      /* n >= 0 */
{
  s7_int r, sq, r1, sq1;
  if (n < 0) return(false);
  if (n == 0) {*out = 0; return(true);}
  r = (s7_int)sqrt((s7_double)n);
  if (r < 0) return(false);
  if (s7i_xc_mul_checked(r, r, &sq)) return(false);
  while (sq > n)
    {
      r--;
      if (r < 0) return(false);
      if (s7i_xc_mul_checked(r, r, &sq)) return(false);
    }
  while (true)
    {
      r1 = r + 1;
      if (s7i_xc_mul_checked(r1, r1, &sq1)) break;
      if (sq1 > n) break;
      r = r1;
      sq = sq1;
    }
  if (sq == n) {*out = r; return(true);}
  return(false);
}
