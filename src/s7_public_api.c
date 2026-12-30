#include "s7_internal.h"

#define TRACK(Sc) do {} while (0)
void call_c_object_frees(s7_scheme *sc);
#include "s7_public_api.h"
#include "s7_gc.h"
#include "s7_port.h"
#include "s7_object_sequence.h"
#include "s7_list_core.h"
#include "s7_stacktrace.h"
#include "s7_error.h"
#if WITH_HISTORY
s7_pointer history_cons(s7_scheme *sc_, s7_pointer code_, s7_pointer args_);
#else
#define history_cons(Sc, Code, Args) Code
#endif







void clear_all_optimizations(s7_scheme *sc, s7_pointer p);
#define push_stack_op(Sc, Op)                   push_stack(Sc, Op, Sc->unused, Sc->unused)
#undef safe_print
#define safe_print(Code) do { \
  bool _Old_Open_ = sc->has_openlets, _Old_Stop_ = sc->stop_at_error; \
  sc->has_openlets = false; sc->stop_at_error = false; \
  Code; \
  sc->stop_at_error = _Old_Stop_; sc->has_openlets = _Old_Open_; \
} while (0)
#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)
void remove_from_heap(s7_scheme *sc, s7_pointer x);



/* Functions migrated from src/s7.c */
s7_pointer s7_eval(s7_scheme *sc, s7_pointer code, s7_pointer let)
{
  declare_jump_info();
  TRACK(sc);
  if (sc->safety > no_safety)
    {
      if (!s7_is_valid(sc, code))
	s7_warn(sc, 256, "the second argument to %s (the code to be evaluated): %p, is not an s7 object\n", __func__, code);
      if (!s7_is_valid(sc, let))
	s7_warn(sc, 256, "the third argument to %s (the environment): %p, is not an s7 object\n", __func__, let);
    }
  store_jump_info(sc);
  set_jump_info(sc, eval_set_jump);
  if (jump_loc != no_jump)
    {
      if (jump_loc != error_jump)
	eval(sc, sc->cur_op);
    }
  else
    {
      push_stack_direct(sc, OP_EVAL_DONE);
      sc->code = code;
      set_curlet(sc, (is_let(let)) ? let : sc->rootlet);
      eval(sc, OP_EVAL);
    }
  restore_jump_info(sc);

  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(sc->value);
}

s7_pointer s7_eval_with_location(s7_scheme *sc, s7_pointer code, s7_pointer let, const char *caller, const char *file, s7_int line)
{
  s7_pointer result;
  if (caller)
    {
      sc->s7_call_name = caller;
      sc->s7_call_file = file;
      sc->s7_call_line = line;
    }
  result = s7_eval(sc, code, (let == sc->nil) ? sc->rootlet : let);
  if (caller)
    {
      sc->s7_call_name = NULL;
      sc->s7_call_file = NULL;
      sc->s7_call_line = -1;
    }
  return(result);
}

s7_pointer g_eval(s7_scheme *sc, s7_pointer args)
{

  if (is_pair(cdr(args)))
    {
      s7_pointer let = cadr(args);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if (!is_let(new_let))
	    find_let_error_nr(sc, sc->eval_symbol, let, new_let, 2, args);
	  let = new_let;
	}
      set_curlet(sc, let);
    }
  sc->code = car(args);
  if ((sc->safety > no_safety) &&
      (is_pair(sc->code)))
    {
      check_free_heap_size(sc, 8192);
      sc->code = copy_body(sc, sc->code);
    }
  else
    if (is_optimized(sc->code))
      clear_all_optimizations(sc, sc->code); /* clears "unsafe" ops, not all ops */
  set_current_code(sc, sc->code);
  if (stack_top(sc) < 12)
    push_stack_op(sc, OP_BARRIER);
  push_stack_direct(sc, OP_EVAL);
  return(sc->nil);
}

s7_pointer s7_call(s7_scheme *sc, s7_pointer func, s7_pointer args)
{
  if (is_c_function(func))
    return(c_function_call(func)(sc, args));         /* no check for wrong-number-of-args -- is that reasonable? maybe use apply_c_function(sc, func, args) */
  {
    declare_jump_info();
    TRACK(sc);
    set_current_code(sc, history_cons(sc, func, args));
    if (SHOW_EVAL_OPS) safe_print(fprintf(stderr, "%s: %s %s\n", __func__, display_truncated(func), display_truncated(args)));

    sc->temp4 = T_App(func);                           /* this is feeble GC protection */
    sc->temp2 = T_Lst(args);                           /* only use of temp2 */
    store_jump_info(sc);
    set_jump_info(sc, s7_call_set_jump);
    if (jump_loc != no_jump)
      {
	if (jump_loc != error_jump)
	  eval(sc, sc->cur_op);
	if ((jump_loc == catch_jump) &&                /* we're returning (back to eval) from an error in catch */
	    (sc->stack_end == sc->stack_start))
	  push_stack_op(sc, OP_ERROR_QUIT);
      }
    else
      {
	if (sc->safety > no_safety)
	  check_list_validity(sc, __func__, args);
	push_stack_direct(sc, OP_EVAL_DONE); /* this saves the current evaluation and will eventually finish this (possibly) nested call */
	sc->code = func;
	sc->args = (needs_copied_args(func)) ? copy_proper_list(sc, args) : args;
	eval(sc, OP_APPLY);
      }
    restore_jump_info(sc);
    /* don't clear temp4 or temp2 here -- lots of (Snd) code calls s7_call repeatedly and assumes the "func" arg is protected between calls */
    return(sc->value);
  }
}

s7_pointer s7_call_with_location(s7_scheme *sc, s7_pointer func, s7_pointer args, const char *caller, const char *file, s7_int line)
{
  s7_pointer result;
  if (caller)
    {
      sc->s7_call_name = caller;
      sc->s7_call_file = file;
      sc->s7_call_line = line;
    }
  result = s7_call(sc, func, args);
  if (caller)
    {
      sc->s7_call_name = NULL;
      sc->s7_call_file = NULL;
      sc->s7_call_line = -1;
    }
  return(result);
}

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

s7_pointer s7_make_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  const s7_int len = safe_strlen(arglist);
  s7_pointer local_args;
  s7_int gc_loc, n_args;
  {
    block_t *b = inline_mallocate(sc, len + 4);
    char *internal_arglist = (char *)block_data(b);
    internal_arglist[0] = '\'';
    internal_arglist[1] = '(';
    memcpy((void *)(internal_arglist + 2), (const void *)arglist, len);
    internal_arglist[len + 2] = ')';
    internal_arglist[len + 3] = '\0';
    local_args = s7_eval_c_string(sc, internal_arglist);
    gc_loc = gc_protect_1(sc, local_args);
    liberate(sc, b);
  }
  n_args = s7_list_length(sc, local_args);
  if (n_args < 0)
    {
      s7_warn(sc, 256, "%s rest argument is not supported in C-side define*: %s\n", name, arglist);
      n_args = -n_args;
    }
  {
    const s7_pointer func = s7_make_function(sc, NULL, fnc, 0, n_args, false, doc); /* null name to turn off the c_function_symbol stuff */
    c_function_name(func) = name;            /* (procedure-name proc) => (format #f "~A" proc) */
    c_function_name_length(func) = safe_strlen(name);

    if (n_args > 0)
      {
	s7_pointer p = local_args;
	s7_pointer *names = (s7_pointer *)permalloc(sc, n_args * sizeof(s7_pointer));
	s7_pointer *defaults = (s7_pointer *)permalloc(sc, n_args * sizeof(s7_pointer));

	set_full_type(func, T_C_FUNCTION_STAR | T_UNHEAP); /* unheap from s7_make_function */
	c_function_call_args(func) = NULL;
	c_function_par_names(func) = names;
	c_function_arg_defaults(func) = defaults;
	c_func_set_simple_defaults(func);                  /* mark that the defaults need GC protection */
	/* (define* (f :allow-other-keys) 32) -> :allow-other-keys can't be the only parameter: (:allow-other-keys) */

	for (s7_int i = 0; i < n_args; p = cdr(p), i++)
	  {
	    const s7_pointer arg = car(p);
	    if (arg == sc->allow_other_keys_keyword)
	      {
		if (is_not_null(cdr(p)))
		  s7_warn(sc, 256, "%s :allow-other-keys should be the last parameter: %s\n", name, arglist);
		if (p == local_args)
		  s7_warn(sc, 256, "%s :allow-other-keys can't be the only parameter: %s\n", name, arglist);
		c_function_set_allow_other_keys(func); /* local_args is local, so it can't carry the bit */
		n_args--;
		c_function_optional_args(func) = n_args;
		c_function_max_args(func) = n_args;    /* apparently not counting keywords */
	      }
	    else
	      if (is_pair(arg))                        /* there is a default */
		{
		  names[i] = car(arg);                 /* key can be passed at runtime as :key or key: so we need both or the symbol */
		  defaults[i] = cadr(arg);
		  remove_from_heap(sc, cadr(arg)); /* ?? this is the default expr */
		  if ((is_pair(defaults[i])) ||
		      (is_normal_symbol(defaults[i])))
		    {
		      c_func_clear_simple_defaults(func);
		      mark_function[T_C_FUNCTION_STAR] = mark_c_proc_star;
		    }}
	      else
		{
		  if (arg == sc->rest_keyword)
		    s7_warn(sc, 256, "%s :rest is not supported in C-side define*: %s\n", name, arglist);
		  names[i] = arg;
		  defaults[i] = sc->F;
		}}}
    else set_full_type(func, T_C_FUNCTION | T_UNHEAP);
    s7_gc_unprotect_at(sc, gc_loc);
    return(func);
  }
}

s7_pointer s7_make_safe_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  s7_pointer func = s7_make_function_star(sc, name, fnc, arglist, doc);
  set_full_type(func, full_type(func) | T_SAFE_PROCEDURE); /* don't step on the c_func_has_simple_defaults flag */
  if (is_c_function_star(func))                            /* thunk -> c_function */
    c_function_call_args(func) = semipermanent_list(sc, c_function_optional_args(func));
  return(func);
}
