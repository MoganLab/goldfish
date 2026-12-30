#include "s7_internal.h"
#define symbol_is_in_small_symbol_set(Sc, Sym) s7i_symbol_is_in_small_symbol_set(Sc, Sym)
#include "s7_dilambda.h"
#include "s7_list_core.h"
static bool pair_set_memq(s7_scheme *sc, s7_pointer tree)
{
  while (true)
    {
      s7_pointer p = car(tree);
      if (is_symbol(p))
	{
	  if (symbol_is_in_small_symbol_set(sc, p))
	    return(true);
	}
      else
	if ((is_unquoted_pair(sc, p)) &&
	    (pair_set_memq(sc, p)))
	  return(true);
      tree = cdr(tree);
      if (!is_pair(tree)) break;
    }
  return((is_symbol(tree)) && (symbol_is_in_small_symbol_set(sc, tree)));
}







#undef begin_small_symbol_set
#define begin_small_symbol_set(Sc) s7i_begin_small_symbol_set(Sc)
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) s7i_add_symbol_to_small_symbol_set(Sc, Sym)
#undef end_small_symbol_set
#define end_small_symbol_set(Sc) s7i_end_small_symbol_set(Sc)



/* Functions migrated from src/s7.c */
s7_pointer s7_dilambda_with_environment(s7_scheme *sc, s7_pointer let,
					const char *name,
					s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
					s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
					const char *documentation)
{
  s7_pointer get_func, set_func;
  char *internal_set_name;
  s7_int len, name_len;
  if (!name) return(sc->F);
  name_len = safe_strlen(name);
  len = 16 + name_len;
  internal_set_name = (char *)permalloc(sc, len);
  internal_set_name[0] = '\0';
  catstrs_direct(internal_set_name, "#<set-", name, ">", (const char *)NULL); /* was using #\[, 4-June-25 */
  get_func = s7_make_safe_function(sc, name, getter, get_req_args, get_opt_args, false, documentation);
  s7_define(sc, T_Let(let), make_symbol(sc, name, name_len), get_func);
  set_func = s7_make_safe_function(sc, internal_set_name, setter, set_req_args, set_opt_args, false, documentation);
  c_function_set_setter(get_func, set_func);
  return(get_func);
}

s7_pointer s7_dilambda(s7_scheme *sc,
		       const char *name,
		       s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
		       s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
		       const char *documentation)
{
  return(s7_dilambda_with_environment(sc, sc->rootlet, name, getter, get_req_args, get_opt_args, setter, set_req_args, set_opt_args, documentation));
}

s7_pointer s7_typed_dilambda(s7_scheme *sc,
			     const char *name,
			     s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args,
			     s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args,
			     const char *documentation,
			     s7_pointer get_sig, s7_pointer set_sig)
{
  s7_pointer get_func = s7_dilambda(sc, name, getter, get_req_args, get_opt_args, setter, set_req_args, set_opt_args, documentation);
  s7_pointer set_func = c_function_setter(get_func);
  if (get_sig) c_function_set_signature(get_func, get_sig);
  if (set_sig) c_function_set_signature(set_func, set_sig);
  return(get_func);
}

s7_pointer s7_add_to_history(s7_scheme *sc, s7_pointer entry)
{
#if WITH_HISTORY
  set_current_code(sc, entry);
#endif
  return(entry);
}

s7_pointer s7_history(s7_scheme *sc)
{
#if WITH_HISTORY
  if (sc->cur_code == sc->history_sink)
    return(sc->old_cur_code);
#endif
  return(sc->cur_code);
}

bool s7_history_enabled(s7_scheme *sc)
{
#if WITH_HISTORY
  return(sc->cur_code != sc->history_sink);
#else
  return(false);
#endif
}

bool s7_set_history_enabled(s7_scheme *sc, bool enabled)
{
#if WITH_HISTORY
  const bool old_enabled = (sc->cur_code == sc->history_sink);
  if (enabled) /* this needs to restore the old cur_code (saving its position in the history_buffer) */
    sc->cur_code = sc->old_cur_code;
  else
    if (sc->cur_code != sc->history_sink)
      {
	sc->old_cur_code = sc->cur_code;
	sc->cur_code = sc->history_sink;
      }
  return(old_enabled);
#else
  return(false);
#endif
}

s7_pointer sanitize_history(s7_scheme *sc, s7_pointer code)
{
  begin_small_symbol_set(sc); /* make a list of words banned from the history */
  add_symbol_to_small_symbol_set(sc, sc->starlet_symbol);
  add_symbol_to_small_symbol_set(sc, sc->eval_symbol);
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "debug", 5));
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "trace-in", 8));
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "trace-out", 9));
  add_symbol_to_small_symbol_set(sc, sc->dynamic_unwind_symbol);
  add_symbol_to_small_symbol_set(sc, make_symbol(sc, "history-enabled", 15));
  for (s7_pointer p = code; is_pair(p); p = cdr(p))
    {
      if ((is_pair(car(p))) && (!is_quote(sc, car(p))) && (pair_set_memq(sc, car(p))))
	set_car(p, sc->nil);
      if (cdr(p) == code) break;
    }
  end_small_symbol_set(sc);
  return(code);
}
