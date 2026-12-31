#include "s7_internal.h"
#include "s7_cl_meta.h"


/* Functions migrated from src/s7.c */
bool is_h_optimized(s7_pointer p)
{
  return((is_optimized(p)) &&
	 (op_has_hop(p)) &&
	 (optimize_op(p) < first_unhoppable_op) &&  /* was OP_S? */
	 (optimize_op(p) > OP_GC_PROTECT));
}

s7_pointer make_closure_unchecked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity)
{
  s7_pointer new_func;
  new_cell_unchecked(sc, new_func, (type | closure_bits(code)));
  closure_set_pars(new_func, args);
  closure_set_let(new_func, sc->curlet);
  closure_set_setter(new_func, sc->F);
  closure_set_arity(new_func, arity);
  closure_set_body(new_func, code);
  if (is_pair(cdr(code))) set_closure_has_multiform(new_func); else set_closure_has_one_form(new_func);
  sc->capture_let_counter++;
  return(new_func);
}

int32_t closure_length(s7_scheme *sc, s7_pointer clo)
{
  /* we can't use let_length(sc, closure_let(clo)) because the closure_let(closure)
   *   changes.  So the open bit is not always on.  Besides, the fallbacks need to be for closures, not lets.
   */
  s7_pointer length_func = find_method(sc, closure_let(clo), sc->length_symbol);
  if (length_func != sc->undefined)
    return((int32_t)s7_integer(s7_apply_function(sc, length_func, set_plist_1(sc, clo))));
  /* there are cases where this should raise a wrong-type-arg error, but for now... */
  return(-1);
}