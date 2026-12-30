#include "s7_internal.h"
#include "s7_hooks_eval.h"
#include "s7_scheme_let.h"
#undef pop_stack_no_op
#define pop_stack_no_op(Sc) do {Sc->stack_end -= 4; memcpy((void *)(Sc), (void *)(Sc->stack_end), 3 * sizeof(s7_pointer));} while (0)







s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))



/* Functions migrated from src/s7.c */
s7_pointer s7_hook_functions(s7_scheme *sc, s7_pointer hook)
{
  return(s7_symbol_local_value(sc, sc->body_symbol, closure_let(hook)));
}

s7_pointer s7_hook_set_functions(s7_scheme *sc, s7_pointer hook, s7_pointer functions)
{
  if (is_list(functions))
    let_set_2(sc, closure_let(hook), sc->body_symbol, functions);
  return(functions);
}

s7_pointer g_hook_functions(s7_scheme *sc, s7_pointer args)
{
  s7_pointer hook = car(args), slot;
  if (!is_any_closure(hook)) /* closure* -> closure if no args */
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "hook-functions hook must be a procedure created by make-hook: ~S", 64), hook));
  slot = lookup_slot_from(sc->body_symbol, closure_let(hook));
  return((is_slot(slot)) ? slot_value(slot) : sc->nil);
}

s7_pointer g_hook_set_functions(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer hook = car(args);
  s7_pointer lst, p;
  if (!is_any_closure(hook)) /* closure* -> closure if no args */
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "set! hook-functions hook must be a procedure created by make-hook: ~S", 69), hook));
  lst = cadr(args);
  for (p = lst; is_pair(p); p = cdr(p))
    if ((!is_any_procedure(car(p))) || (!s7_is_aritable(sc, car(p), 1)))
      error_nr(sc, sc->wrong_type_arg_symbol,
	       set_elist_2(sc, wrap_string(sc, "new hook-functions value must be nil or a list of functions, each accepting one argument: ~S", 92), lst));
  if (!is_null(p))
      error_nr(sc, sc->wrong_type_arg_symbol,
	       set_elist_2(sc, wrap_string(sc, "new hook-functions value must be nil or a a proper list: ~S", 59), lst));
  {
    s7_pointer slot = lookup_slot_from(sc->body_symbol, closure_let(hook));
    if (is_slot(slot)) slot_set_value(slot, lst);
  }
  return(lst);
}

void s7_set_begin_hook(s7_scheme *sc, void (*hook)(s7_scheme *sc, bool *val))
{
  sc->begin_hook = hook;
  sc->begin_op = (hook) ? OP_BEGIN_HOOK : OP_BEGIN_NO_HOOK;
}

bool call_begin_hook(s7_scheme *sc)
{
  bool result = false;
  /* originally begin_hook was bool (*hook)(s7_scheme *sc): the value was returned directly,
   *   rather than going through a *bool arg (&result below).  That works in gcc (Linux/OSX),
   *   but does not work in MS Visual C++.  In the latter, the compiler apparently completely
   *   eliminates any local, returning (for example) a thread-relative stack-allocated value
   *   directly, but then by the time we get here, that variable has vanished, and we get
   *   garbage.  We had to thwart the optimization by adding if ((flag) && (!flag)) fprintf(...);
   *   So, in the new form (26-Jun-13), the value is passed directly into an s7 variable
   *   that I hope can't be optimized out of existence.
   *
   * cm/src/Scheme.cpp, used in Snd (listener looking for C-g I think)
   *   originally this facility was aimed at interrupting infinite loops, and the expected usage was:
   *     set begin_hook, eval-string(...), unset begin_hook
   */
  const opcode_t op = sc->cur_op;
  const s7_pointer saved_value = sc->value;
  push_stack_direct(sc, OP_BARRIER);
  gc_protect_via_stack(sc, saved_value); /* the hook can clobber sc->value and trigger GC, so saved_value needs GC protection */
  sc->begin_hook(sc, &result);
  if (result)
    {
      const s7_pointer cur_code = current_code(sc);
      /* set (owlet) in case we were interrupted and need to see why something was hung */
      slot_set_value(sc->error_type, sc->F);
      slot_set_value(sc->error_data, sc->value); /* was sc->F but we now clobber this below */
      slot_set_value(sc->error_code, cur_code);
      if (has_location(cur_code))
	{
	  set_integer(slot_value(sc->error_line), (s7_int)pair_line_number(cur_code));
	  slot_set_value(sc->error_file, sc->file_names[pair_file_number(cur_code)]);
	  set_integer(slot_value(sc->error_position), (s7_int)pair_position(cur_code));
	}
      else
	{
	  set_integer(slot_value(sc->error_line), 0);
	  set_integer(slot_value(sc->error_position), 0);
	  slot_set_value(sc->error_file, sc->F);
	}
#if WITH_HISTORY
      slot_set_value(sc->error_history, sc->F);
#endif
      let_set_outlet(sc->owlet, sc->curlet);
      sc->value = make_symbol(sc, "begin-hook-interrupt", 20);
      /* otherwise the evaluator returns whatever random thing is in sc->value (normally #<closure>)
       *   which makes debugging unnecessarily difficult. ?? why not return something useful? make return s7_pointer*, not bool*
       */
      s7_quit(sc);     /* don't call gc here -- eval_c_string is the context -- allows interrupt of infinite loop */
      return(true);
    }
  if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
  pop_stack_no_op(sc);
  sc->cur_op = op;     /* for better error handling.  otherwise we get "barrier" as the offending function name in syntax_error */
  sc->value = saved_value;
  return(false);
}
