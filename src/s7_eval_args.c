#include "s7_internal.h"
#include "s7_load.h"
#include "s7_eval_args.h"
#include "s7_scheme_let.h"
#include "s7_error.h"
#include "s7_fx_choose.h"
#include "s7_check_special.h"















void pair_set_current_input_location(s7_scheme *sc, s7_pointer p);
#define lookup_global(Sc, Sym) ((is_defined_global(Sym)) ? global_value(Sym) : lookup_checked(Sc, Sym))
#define is_constant(sc, p) ((type(p) != T_SYMBOL) || (is_constant_symbol(sc, p)))
void fx_annotate_args(s7_scheme *sc, s7_pointer args, s7_pointer let_or_list);
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)



/* Functions migrated from src/s7.c */
#ifndef FX_FUNCTION_DECLARED_GUARD_L
extern s7_function *fx_function;
#endif
#define op_stack_entry(Sc) (*(Sc->op_stack_now - 1))
#define pop_op_stack(Sc) (*(--(Sc->op_stack_now)))
s7_pointer loaded_library(s7_scheme *sc, const char *file)
{
  for (s7_pointer libs = global_value(sc->libraries_symbol); is_pair(libs); libs = cdr(libs))
    if (local_strcmp(file, string_value(caar(libs))))
      return(cdar(libs));
  return(sc->nil);
}

s7_pointer check_autoload_and_error_hook(s7_scheme *sc, s7_pointer sym)
{
  /* this always occurs in a context where we're trying to find anything, so I'll move a couple of those checks here */
  if ((sc->curlet != sc->nil) &&
      (has_let_ref_fallback(sc->curlet))) /* an experiment -- see s7test (with-let *db* (+ int32_t (length str))) */
    return(call_let_ref_fallback(sc, sc->curlet, sym));
  /* but if the thing we want to hit this fallback happens to exist at a higher level, oops... */

  if (sym == sc->unquote_symbol)
    syntax_error_nr(sc, "unquote (',') occurred outside quasiquote: ~S", 45, current_code(sc));

  if (safe_strcmp(symbol_name(sym), "|#"))
    read_error_nr(sc, "unmatched |#");

  /* check *autoload*, autoload_names, then *unbound-variable-hook* */
  if ((sc->autoload_names) ||
      (is_hash_table(sc->autoload_table)) ||
      ((is_procedure(sc->unbound_variable_hook)) &&
       (hook_has_functions(sc->unbound_variable_hook))))
    {
      s7_pointer cur_code = current_code(sc);
      const s7_pointer value = sc->value;
      const s7_pointer code = sc->code;
      const s7_pointer current_let = sc->curlet;
      /* sc->args and sc->code are pushed on the stack by s7_call, then
       *   restored by eval, so they are normally protected, but sc->value and current_code(sc) are
       *   not protected.  We need current_code(sc) so that the possible eventual error
       *   call can tell where the error occurred, and we need sc->value because it might
       *   be awaiting addition to sc->args in e.g. OP_EVAL_ARGS5, and then be clobbered
       *   by the hook function.  (+ 1 asdf) will end up evaluating (+ asdf asdf) if sc->value
       *   is not protected.  We also need to save/restore sc->curlet in case s7_load is called.
       */
      const s7_pointer args = (sc->args) ? sc->args : sc->nil;
      s7_pointer result = sc->undefined;
      sc->temp9 = cur_code;
      sc->temp7 = cons_unchecked(sc, current_let, cons_unchecked(sc, code,    /* perhaps elist_7 except we use elist_3 above? */
                    cons_unchecked(sc, args, list_2(sc, value, cur_code))));  /* not s7_list (debugger checks) */
      sc->temp9 = sc->unused;
      if (!is_pair(cur_code))
	{
	  /* isolated typo perhaps -- no pair to hold the position info, so make one. current_code(sc) is GC-protected, so this should be safe */
	  cur_code = list_1(sc, sym);     /* the error will say "(sym)" which is not too misleading */
	  pair_set_current_input_location(sc, cur_code);
	}
#if !DISABLE_AUTOLOAD
      if ((sc->is_autoloading) &&
	  (sc->autoload_names)) /* created by s7_autoload_set_names which requires alphabetization by the caller (e.g. snd-xref.c) */
	{
	  bool loaded = false;
	  const char *file = find_autoload_name(sc, sym, &loaded, true);
	  if ((file) && (!loaded))
	    {
	      /* if we've already loaded this file, we can get the library (let) from a table [(file lib) ...]
	       * here it was possible to get caught in a loop:
	       *   change file, reload, unbound var seen, check autoload, it says "load file"... (where file does not get added to *libraries*)
	       *   so the "loaded" arg tries to catch such cases
	       */
	      s7_pointer let = loaded_library(sc, file);
	      if ((!let) || (!is_let(let)))
		{
		  if (hook_has_functions(sc->autoload_hook))
		    s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, s7_make_string(sc, file)));
		  let = s7_load(sc, file);         /* s7_load can return NULL */
		}
	      result = s7_symbol_value(sc, sym); /* calls lookup, does not trigger unbound_variable search */
	      if ((result == sc->undefined) && (let) && (is_let(let)))
		{
		  /* the current_let refs here are trying to handle local autoloads, but that is problematic -- we'd need to
		   *   save the autoload curlet when autoload is called, and hope the current reference can still access that let?
		   *   but if the same symbol is autloaded in several lets, we are in trouble, and how to handle a function that
		   *   has an autoload?  I think I'll just assume rootlet, even though that is not very elegant.  Actually in the
		   *   libgsl case, we're trying to export a name from *libgsl* -- should that be done with define rather than autoload?
		   */
		  result = let_ref_p_pp(sc, let, sym);  /* add '(sym . result) to current_let (was sc->nil, s7_load can set sc->curlet to sc->nil) */
		  if (result != sc->undefined)
		    s7_define(sc, sc->rootlet, sym, result);
		}}}
#endif
      if (result == sc->undefined)
	{
#if !DISABLE_AUTOLOAD
	  /* check the *autoload* hash table */
	  if ((sc->is_autoloading) &&
	      (is_hash_table(sc->autoload_table)))
	    {
	      /* it was possible to get in a loop here: missing paren in x.scm, checks last symbol, sees
	       *   autoload sym -> x.scm, loads x.scm, missing paren...
	       */
	      const s7_pointer val = s7_hash_table_ref(sc, sc->autoload_table, sym);
	      s7_pointer let = NULL;
	      if (is_string(val))       /* val should be a filename. *load-path* is searched if necessary */
		{
		  if (hook_has_functions(sc->autoload_hook))
		    s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, val));
		  let = s7_load(sc, string_value(val));
		}
	      else
		if (is_closure(val))   /* val should be a function of one argument, the current (calling) environment */
		  {
		    if (hook_has_functions(sc->autoload_hook))
		      s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, val));
		    let = s7_call(sc, val, set_ulist_1(sc, sc->curlet, sc->nil));
		  }
	      result = s7_symbol_value(sc, sym);                       /* calls lookup, does not trigger unbound_variable search */
	      if ((result == sc->undefined) && (let) && (is_let(let))) /* added 31-Mar-23 to match sc->autoload_names case above */
		{
		  result = let_ref_p_pp(sc, let, sym);
		  if (result != sc->undefined)
		    s7_define(sc, sc->rootlet, sym, result); /* as above, was sc->nil -- s7_load above can set sc->curlet to sc->nil */
		}}
#endif
	  /* check *unbound-variable-hook* */
	  if ((result == sc->undefined) &&
	      (is_procedure(sc->unbound_variable_hook)) &&
	      (hook_has_functions(sc->unbound_variable_hook)))
	    {
	      /* (let () (set! (hook-functions *unbound-variable-hook*) (list (lambda (v) _asdf_))) _asdf_) */
	      const s7_pointer old_hook = sc->unbound_variable_hook;
	      const bool old_history_enabled = s7_set_history_enabled(sc, false);
	      gc_protect_via_stack(sc, old_hook);
	      sc->unbound_variable_hook = sc->nil;
	      result = s7_call(sc, old_hook, set_plist_1(sc, sym)); /* not s7_apply_function */
	      if (result == sc->unspecified) result = sc->undefined;
	      sc->unbound_variable_hook = old_hook;
	      s7_set_history_enabled(sc, old_history_enabled);
	      unstack_gc_protect(sc);
	    }}
      sc->value = T_Ext(value);
      sc->args = T_Pos(args); /* can be #<unused> or #<counter>! */
      sc->code = code;
      set_curlet(sc, current_let);
      sc->temp7 = sc->unused;
      return(result);
    }
  return(sc->undefined);
}

opcode_t fixup_macro_d(s7_scheme *sc, opcode_t op, s7_pointer mac)
{
  if (closure_arity_unknown(mac))
    closure_set_arity(mac, s7_list_length(sc, closure_pars(mac)));
  return(op);
}

void check_for_cyclic_code(s7_scheme *sc, s7_pointer code)
{
  if (tree_is_cyclic(sc, code))
    {
      /* sc->stack_resize_trigger = (s7_pointer *)(sc->stack_start + (sc->stack_size - ((STACK_RESIZE_TRIGGER) / 2))); */
      syntax_error_nr(sc, "attempt to evaluate a circular list: ~A", 39, code);
    }
  resize_stack(sc); /* we've already checked that resize_stack is needed */
}

bool eval_args_no_eval_args(s7_scheme *sc)
{
  if (is_any_macro(sc->value))
    {
      if (!s7_is_proper_list(sc, cdr(sc->code)))
	error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "improper list of arguments: ~S", 30), sc->code));
      sc->args = cdr(sc->code);
      if (is_symbol(car(sc->code))) /* not ((f p) args...) where (f p) has returned a macro, op_macro_d assumes car is a symbol */
	{
	  if (is_macro(sc->value))
	    set_optimize_op(sc->code, fixup_macro_d(sc, OP_MACRO_D, sc->value));
	  else
	    if (is_macro_star(sc->value))
	      set_optimize_op(sc->code, fixup_macro_d(sc, OP_MACRO_STAR_D, sc->value));
	}
      sc->code = sc->value;
      return(true);
    }
  if (is_syntactic_pair(sc->code)) /* (define progn begin) (progn (display "hi") (+ 1 23)) */
    sc->cur_op = optimize_op(sc->code);
  else
    {
      sc->cur_op = syntax_opcode(sc->value);
      if ((is_symbol(car(sc->code))) &&  /* don't opt pair to syntax op if sc->value is actually an arg not the op! ((write and)) should not be op_and */
	  ((car(sc->code) == syntax_symbol(sc->value)) || (lookup_global(sc, car(sc->code)) == sc->value)))
	pair_set_syntax_op(sc->code, sc->cur_op);
      /* weird that sc->cur_op setting above seems ok, but OP_PAIR_PAIR hangs?? */
    }
  return(false);
}

s7_pointer unbound_last_arg(s7_scheme *sc, s7_pointer head)
{
  /* save call-state before autoload/error-hook invocations */
  const s7_int loc = port_location(current_input_port(sc));
  const s7_pointer ops = op_stack_entry(sc);
  const s7_pointer args = sc->args; /* maybe GC protect? */
  const s7_pointer val = check_autoload_and_error_hook(sc, head);
  if (val == sc->undefined)
    {
      const bool probably_in_repl = ((location_to_line(loc) == 0) || (safe_strcmp("*stdin*", string_value(sc->file_names[location_to_file(loc)]))));
      sc->w = (is_null(sc->args)) ? list_1(sc, head) : proper_list_reverse_in_place(sc, cons(sc, head, args));
      sc->w = cons_unchecked(sc, ops, sc->w);
      error_nr(sc, sc->unbound_variable_symbol,
	       (probably_in_repl) ?
	       set_elist_3(sc, wrap_string(sc, "'~S is unbound in ~S", 20), head, sc->w) :
	       set_elist_5(sc, wrap_string(sc, "'~S is unbound in ~S (~A[~D])", 29), head, sc->w,
			   sc->file_names[location_to_file(loc)],
			   wrap_integer(sc, location_to_line(loc))));
    }
  return(val);
}

void eval_last_arg(s7_scheme *sc, s7_pointer head) /* one call, eval 91557 */
{
  /* here we've reached the last arg, it is not a pair */
  if (!is_null(cdr(sc->code)))
    improper_arglist_error_nr(sc);
  if (is_symbol(head))
    {
      s7_pointer val = lookup_unexamined(sc, head);
      sc->code = (val) ? val : unbound_last_arg(sc, head);
    }
  else sc->code = head;
  sc->args = (is_null(sc->args)) ? list_1(sc, sc->code) : proper_list_reverse_in_place(sc, cons(sc, sc->code, sc->args));
  sc->code = pop_op_stack(sc);
}

s7_pointer unbound_args_last_arg(s7_scheme *sc, s7_pointer head)
{
  /* save call-state before autoload/error-hook invocations */
  const s7_int loc = port_location(current_input_port(sc));
  const s7_pointer ops = op_stack_entry(sc);
  const s7_pointer args = sc->args; /* maybe GC protect? */
  const s7_pointer value = sc->value;
  const s7_pointer val = check_autoload_and_error_hook(sc, head);
  if (val == sc->undefined)
    {
      const bool probably_in_repl = ((location_to_line(loc) == 0) || (safe_strcmp("*stdin*", string_value(sc->file_names[location_to_file(loc)]))));
      sc->w = cons(sc, value, args); /* GC protect this info */
      sc->w = cons_unchecked(sc, head, sc->w);
      sc->w = cons_unchecked(sc, ops, proper_list_reverse_in_place(sc, sc->w));
      error_nr(sc, sc->unbound_variable_symbol,
	       (probably_in_repl) ?
	       set_elist_3(sc, wrap_string(sc, "'~S is unbound in ~S", 20), head, sc->w) :
	       set_elist_5(sc, wrap_string(sc, "'~S is unbound in ~S (~A[~D])", 29), head, sc->w,
			   sc->file_names[location_to_file(loc)], wrap_integer(sc, location_to_line(loc))));
    }
  return(val);
}

/* */ bool eval_args_last_arg(s7_scheme *sc) /* inline: no diff tmisc, small diff tmac (3) */
{
  const s7_pointer head = car(sc->code);  /* we're at the last arg, sc->value is the previous one, not yet saved in the args list */
  if (is_pair(head))
    {
      if (sc->stack_end >= sc->stack_resize_trigger)
	check_for_cyclic_code(sc, sc->code);
      push_stack(sc, OP_EVAL_ARGS5, sc->args, sc->value);
      sc->code = head;
      return(true);
    }
  /* get the last arg */
  if (is_symbol(head))
    {
      s7_pointer val = lookup_unexamined(sc, head);
      sc->code = (val) ? val : unbound_args_last_arg(sc, head);
    }
  else sc->code = head;
  /* get the current arg, which is not a list */
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, sc->code, cons(sc, sc->value, sc->args)));
  sc->code = pop_op_stack(sc);
  return(false);
}

void eval_args_pair_car(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  if (sc->stack_end >= sc->stack_resize_trigger)
    check_for_cyclic_code(sc, sc->code); /* calls resize_stack */
  if (is_null(code))
    push_stack_no_code(sc, OP_EVAL_ARGS2, sc->args);
  else
    {
      if (!is_pair(code))            /* (= 0 '(1 . 2) . 3) */
	improper_arglist_error_nr(sc);
      if ((is_null(cdr(code))) &&
	  (!is_pair(car(code))))
	push_stack(sc, OP_EVAL_ARGS3, sc->args, car(code));
      else push_stack(sc, OP_EVAL_ARGS4, sc->args, code);
    }
  sc->code = car(sc->code);
}

bool eval_car_pair(s7_scheme *sc)
{
  const s7_pointer code = sc->code, head = car(sc->code);

  /* evaluate the inner list but that list can be circular: head: #1=(#1# #1#)! and the cycle can be well-hidden -- #1=((#1 2) . 2) and other such stuff */
  if (sc->stack_end >= sc->stack_resize_trigger)
    check_for_cyclic_code(sc, code);

  if (is_symbol_and_syntactic(car(head)))
    /* was checking for is_syntactic (pair or symbol) here but that can be confused by successive optimizer passes: (define (hi) (((lambda () list)) 1 2 3)) etc */
    {
      if (!no_int_opt(code))
	{
	  /* lambda */
	  if ((car(head) == sc->lambda_symbol) &&           /* ((lambda ...) expr) */
	      (is_pair(cddr(head))) && (s7_is_proper_list(sc, cddr(head)))) /* not dotted! */
	    {
	      const s7_pointer args = cadr(head);
	      set_opt3_pair(code, cddr(head));              /* lambda body */
	      if ((is_null(args)) && (is_null(cdr(code))))
		{
		  set_optimize_op(code, OP_F);    	    /* ((lambda () ...)) */
		  return(false);
		}
	      if (is_pair(args))
		{
		  if ((is_normal_symbol(car(args))) && (!is_constant(sc, car(args))) &&
		      (is_pair(cdr(code))) && (is_fxable(sc, cadr(code))))
		    {
		      set_opt3_sym(cdr(code), car(args));   /* new curlet symbol #1 (first arg of lambda) */
		      if ((is_null(cdr(args))) && (is_null(cddr(code))))
			{
			  fx_annotate_args(sc, cdr(code), sc->curlet); /* ((lambda (x) ...) expr) */
			  set_optimize_op(code, OP_F_A);
			  return(false);
			}
		      if ((is_pair(cdr(args))) && (is_pair(cddr(code))) && (is_fxable(sc, caddr(code))) &&
			  (is_null(cddr(args))) && (is_null(cdddr(code))) &&
			  (is_normal_symbol(cadr(args))) && (!is_constant(sc, cadr(args))) && (car(args) != cadr(args)))
			{
			  fx_annotate_args(sc, cdr(code), sc->curlet);
			  set_optimize_op(code, OP_F_AA);              /* ((lambda (x y) ...) expr expr) */
			  return(false);
			}}
		  set_optimize_op(code, OP_F_NP);
		}}
	  set_no_int_opt(code);
	}
      /* ((if op1 op2) args...) is another somewhat common case */
      push_stack_no_args(sc, OP_EVAL_ARGS, code);
      sc->code = head;
      if (!no_cell_opt(head))
	{
	  /* if */
	  if ((car(head) == sc->if_symbol) &&
	      (is_pair(cdr(code))) &&       /* check that we got one or two args */
	      ((is_null(cddr(code))) ||
	       ((is_pair(cddr(code))) && (is_null(cdddr(code))))))
	    {
	      check_if(sc, head);
	      if ((fx_function[optimize_op(head)]) &&
		  (is_fxable(sc, cadr(code))) &&
		  ((is_null(cddr(code))) || (is_fxable(sc, caddr(code))))) /* checked cdddr above */
		{
		  fx_annotate_args(sc, cdr(code), sc->curlet);
		  set_fx_direct(code, fx_function[optimize_op(head)]);
		  if (is_null(cddr(code)))
		    set_optimize_op(code, OP_A_A);
		  else set_optimize_op(code, ((is_symbol(cadr(code))) && (!is_pair(caddr(code))) && (!is_normal_symbol(caddr(code)))) ? OP_A_SC : OP_A_AA);
		  return(false);  /* goto eval in trailers */
		}}
	  set_no_cell_opt(head);
	}
      sc->cur_op = (opcode_t)symbol_syntax_op_checked(sc->code);
      pair_set_syntax_op(sc->code, sc->cur_op);
      return(true);
    }
  push_stack_no_args(sc, OP_EVAL_ARGS, code);
  if ((is_pair(cdr(code))) && (is_optimized(head)))
    {
      if ((fx_function[optimize_op(head)]) &&
	  (is_fxable(sc, cadr(code))) &&
	  ((is_null(cddr(code))) ||
	   ((is_fxable(sc, caddr(code))) && (is_null(cdddr(code))))))
	{
	  fx_annotate_args(sc, cdr(code), sc->curlet);
	  set_fx_direct(code, fx_function[optimize_op(head)]);
	  if (is_null(cddr(code)))
	    set_optimize_op(code, OP_A_A);
	  else set_optimize_op(code, ((is_symbol(cadr(code))) && (!is_pair(caddr(code))) && (!is_normal_symbol(caddr(code)))) ? OP_A_SC : OP_A_AA);
	  sc->code = head;
	  return(false);  /* goto eval in trailers */
	}
      if ((is_null(cddr(code))) && (is_symbol(cadr(code))))
	{
	  set_optimize_op(code, OP_P_S);
	  set_opt3_sym(code, cadr(code));
	}
      /* possible op OP_P_ALL_A runs into opt2 fx overwrites in a case like ((values set!) x 32) */
      else set_optimize_op(code, OP_PAIR_PAIR);
    }
  else set_optimize_op(code, OP_PAIR_PAIR);
  push_stack_no_args(sc, OP_EVAL_ARGS, head);
  sc->code = car(head);
  return(false);
}
