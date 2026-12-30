#include "s7_internal.h"
void call_c_object_frees(s7_scheme *sc);
#include "s7_exit_quit.h"
#include "s7_stacktrace.h"
#include "s7_gc.h"







#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)



/* Functions migrated from src/s7.c */
s7_pointer s7_type_of(s7_scheme *sc, s7_pointer arg) {return(sc->type_to_typers[type(arg)]);}

void s7_quit(s7_scheme *sc)
{
  sc->longjmp_ok = false;
  pop_input_port(sc);
  stack_reset(sc);
  push_stack_op_let(sc, OP_EVAL_DONE);
}

s7_pointer g_emergency_exit(s7_scheme *sc, s7_pointer args)
{

  s7_pointer obj;
  if (is_null(args)) _exit(EXIT_SUCCESS);  /* r7rs spec says use _exit here (which does not call any functions registered with atexit or on_exit */
  obj = car(args);
  if (obj == sc->F) _exit(EXIT_FAILURE);
  if ((obj == sc->T) || (!s7_is_integer(obj))) _exit(EXIT_SUCCESS);
  _exit((int)s7_integer_clamped_if_gmp(sc, obj));
  return(sc->F);
}

s7_pointer g_exit(s7_scheme *sc, s7_pointer args)
{

  /* calling s7_eval_c_string in an atexit function seems to be problematic -- it works, but args can be changed? */
  /* r7rs.pdf says exit checks the stack for dynamic-winds and runs the "after" functions, if any,
   *   and that it allows atexit functions to be called, so we need to use libc's exit, not _exit --
   *   there's an example C program at the end of s7test.scm.
   */
  for (s7_int op_loc = stack_top(sc) - 1; op_loc > 0; op_loc -= 4)
    if (stack_op(sc->stack, op_loc) == OP_DYNAMIC_WIND)
      {
	s7_pointer dwind = T_Dyn(stack_code(sc->stack, op_loc));
	if (dynamic_wind_state(dwind) == dwind_body) /* otherwise init func never ran? */
	  {
	    dynamic_wind_state(dwind) = dwind_finish;
	    if (dynamic_wind_out(dwind) != sc->F)
	      s7_call(sc, dynamic_wind_out(dwind), sc->nil);
	  }}
  /* another case that Victor Lazzarini mentioned: there's no easy way in s7 to ask that all c-object free methods be run before exiting.
   *   I think I'll add that code here under an optional second argument.
   */
  if ((is_pair(args)) && (is_pair(cdr(args))))
    {
      s7_pointer cobj = cadr(args);
      if (!is_boolean(cobj))
	wrong_type_error_nr(sc, sc->exit_symbol, 2, cobj, a_boolean_string);
      if (cobj == sc->T)
	call_c_object_frees(sc);
    }
  if (hook_has_functions(sc->exit_hook))
    {
      s7_pointer exit_code;
      if (is_null(args))
	exit_code = s7_make_integer(sc, EXIT_SUCCESS);
      else
	{
	  s7_pointer obj = car(args);
	  if (obj == sc->F)
	    exit_code = s7_make_integer(sc, EXIT_FAILURE);
	  else if ((obj == sc->T) || (!s7_is_integer(obj)))
	    exit_code = s7_make_integer(sc, EXIT_SUCCESS);
	  else
	    exit_code = obj;
	}
      s7_apply_function(sc, sc->exit_hook, set_plist_1(sc, exit_code));
    }

  s7_quit(sc);
  if (show_gc_stats(sc))
    s7_warn(sc, 256, "gc calls %" ld64 " total time: %f\n", sc->gc_calls, (double)(sc->gc_total_time) / ticks_per_second());

  if (is_null(args)) exit(EXIT_SUCCESS); /* allow atexit functions etc */
  {
    s7_pointer obj = car(args);
    if (obj == sc->F) exit(EXIT_FAILURE);
    if ((obj == sc->T) || (!s7_is_integer(obj))) exit(EXIT_SUCCESS);
    exit((int)s7_integer_clamped_if_gmp(sc, obj));
  }
#if __TINYC__
  return(sc->F); /* never reached, but tcc complains */
#endif
}
