/* s7_error.c - error handling for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_error.h"
#include "s7_list_core.h"
#include "s7_port.h"
#include "s7_continuation.h"
#include "s7_internal_helpers.h"
extern catch_function_t catchers[NUM_OPS];
#define pop_op_stack(Sc)      (*(--(Sc->op_stack_now)))
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define push_stack_op(Sc, Op)                   push_stack(Sc, Op, Sc->unused, Sc->unused)
#define push_stack_no_args_direct(Sc, Op)       push_stack(Sc, Op, Sc->unused, Sc->code)
s7_pointer make_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value);
s7_pointer lookup_slot_with_let(s7_scheme *sc, s7_pointer symbol, s7_pointer let);
s7_pointer make_empty_string(s7_scheme *sc, s7_int len, char fill);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
s7_pointer eval(s7_scheme *sc, opcode_t first_op);
#include "s7_error.h"
#include "s7_continuation.h"
#include "s7_liii_tree.h"
#include "s7_internal_helpers.h"
extern const char *jump_string[6];
extern s7_pointer something_applicable_string;
int32_t closure_arity_to_int(s7_scheme *sc, s7_pointer clo);
int32_t closure_star_arity_to_int(s7_scheme *sc, s7_pointer clo);
void swap_stack(s7_scheme *sc, opcode_t new_op, s7_pointer new_code, s7_pointer new_args);
s7_pointer make_permanent_integer(s7_int i);
no_return void wrong_number_of_arguments_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer args);
s7_int max_i_ii(s7_int i1, s7_int i2);
void stack_reset(s7_scheme *sc);
s7_pointer add_slot_unchecked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
void add_saved_pointer(s7_scheme *sc, void *p);
#include "s7_error.h"
#include "s7_stacktrace.h"
#include "s7_internal_helpers.h"
s7_pointer s7i_err_eval(s7_scheme *sc, int32_t first_op);
void s7i_err_show_stack(s7_scheme *sc);
s7_pointer s7i_err_object_to_string_truncated(s7_scheme *sc, s7_pointer obj);
#include "s7_scheme_format.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* -------------------------------- error -------------------------------- */
void fill_error_location(s7_scheme *sc)
{
  if (((is_input_port(current_input_port(sc))) && (is_loader_port(current_input_port(sc)))) ||
      (((sc->cur_op >= OP_READ_LIST) && (sc->cur_op <= OP_READ_DONE))))
    {
      set_integer(slot_value(sc->error_line), port_line_number(current_input_port(sc)));
      set_integer(slot_value(sc->error_position), port_position(current_input_port(sc)));
      slot_set_value(sc->error_file, wrap_string(sc, port_filename(current_input_port(sc)), port_filename_length(current_input_port(sc))));
    }
  else
    {
      set_integer(slot_value(sc->error_line), 0);
      set_integer(slot_value(sc->error_position), 0);
      slot_set_value(sc->error_file, sc->F);
    }
}

void format_to_error_port(s7_scheme *sc, const char *str, s7_pointer args, s7_int len)
{
  if (current_error_port(sc) != sc->F)
    format_to_port_1(sc, current_error_port(sc), str, args, NULL, false, true /* is_columnizing(str) */, len, NULL);
  /* is_columnizing on every call is much slower than ignoring the issue */
}

no_return void error_nr(s7_scheme *sc, s7_pointer type, s7_pointer info)
{ /* half the reported compute time here is in the longjmp after the catcher runs */
  s7_pointer cur_code = current_code(sc);
#if WITH_HISTORY
  if ((is_free(cur_code)) || (cur_code == sc->unused)) cur_code = sc->F;
#endif

  sc->format_depth = -1;
  sc->object_out_locked = false;  /* possible error in obj->str method after object_out has set this flag */
  sc->has_openlets = true;        /*   same problem -- we need a cleaner way to handle this, op_?_unwind */
  sc->do_body_p = NULL;
#if S7_DEBUGGING
  sc->small_symbol_set_state = set_ignore;
  sc->big_symbol_set_state = set_ignore;
  sc->v = sc->unused;
  sc->x = sc->unused;
  sc->y = sc->unused;
  sc->temp3 = sc->unused;
  sc->temp6 = sc->unused;
  sc->temp7 = sc->unused;
  sc->temp9 = sc->unused;
#endif
  sc->value = info;               /* feeble GC protection (otherwise info is sometimes freed in this function), throw also protects type */

  if (sc->current_safe_list > 0)
    clear_safe_list_in_use(sc, sc->safe_lists[sc->current_safe_list]); /* clears current_safe_list */
  slot_set_value(sc->error_type, type);
  slot_set_value(sc->error_data, info);
  if (type_unchecked(sc->curlet) != T_LET)
    set_curlet(sc, sc->rootlet);      /* in the reader, the sc->curlet stack entry is mostly ignored, so it can be (and usually is) garbage */
  let_set_outlet(sc->owlet, sc->curlet);
  slot_set_value(sc->error_code, cur_code); /* if mv here, evalable code has the mv bit set, maybe from c-macro that uses s7_values */

#if WITH_HISTORY
  slot_set_value(sc->error_history, sc->cur_code);
  if (sc->cur_code != sc->history_sink)
    {
      int32_t i = 0;
      sc->cur_code = (sc->using_history1) ? sc->eval_history2 : sc->eval_history1;
      sc->using_history1 = (!sc->using_history1);
      for (s7_pointer p = sc->cur_code; i < sc->history_size; i++, p = cdr(p)) car(p) = sc->nil;
    }
#endif
  {
    s7_int line, file, position;
    if (s7i_find_error_location(sc, cur_code, &line, &file, &position))
      {
	set_integer(slot_value(sc->error_line), line);
	set_integer(slot_value(sc->error_position), position);
	slot_set_value(sc->error_file, sc->file_names[file]);
      }
    else fill_error_location(sc);
  }

  /* look for a catcher, call catch*function in the error context (before unwinding the stack), outlet(owlet) is curlet */
  /* top is 1 past actual top, top - 1 is op, if op = OP_CATCH, top - 4 is the cell containing the catch struct */
  for (s7_int op_loc = stack_top(sc) - 1; op_loc >= 3; op_loc -= 4)
    {
      catch_function_t catcher = s7i_error_catcher(stack_op(sc->stack, op_loc));
      if ((SHOW_EVAL_OPS) && (catcher)) {fprintf(stderr, "before catch:\n"); s7i_err_show_stack(sc);}
      if ((catcher) &&
	  (catcher(sc, op_loc, type, info)))
	{
	  if (SHOW_EVAL_OPS) {fprintf(stderr, "  after catch: \n"); s7i_err_show_stack(sc);}
	  if ((S7_DEBUGGING) && (!sc->longjmp_ok)) fprintf(stderr, "s7_error jump not available?\n");
	  LongJmp(*(sc->goto_start), catch_jump);
	}}
  /* error not caught (but catcher might have been called and returned false) */

  if ((!(sc->reset_error_hook)) &&
      (hook_has_functions(sc->error_hook)))
    {
      const s7_pointer error_hook_funcs = s7_hook_functions(sc, sc->error_hook);
      /* (set! (hook-functions *error-hook*) (list (lambda (h) (format *stderr* "got error ~A~%" (h 'data))))) */
      let_set_2(sc, closure_let(sc->error_hook), sc->body_symbol, sc->nil);
      let_set_2(sc, closure_let(sc->temp_error_hook), sc->body_symbol, error_hook_funcs);
      /* if the *error-hook* functions trigger an error, we had better not have hook_functions(*error-hook*) still set! */

      /* here we have no catcher (anywhere!), we're headed back to the top-level(?), so error_hook_quit can call reset_stack? */
      push_stack(sc, OP_ERROR_HOOK_QUIT, sc->nil, error_hook_funcs); /* restore *error-hook* upon successful (or any!) evaluation */
      sc->code = sc->temp_error_hook;
      sc->args = list_2(sc, type, info);
      /* if we drop into the longjmp below, the hook functions are not called!
       *   OP_ERROR_HOOK_QUIT performs the longjmp, so it should be safe to go to eval.
       */
      set_curlet(sc, make_let(sc, closure_let(sc->code)));
      s7i_err_eval(sc, OP_APPLY_LAMBDA);
      /* we'll longjmp below -- is that really what we want? */
    }
  else
    {
      const s7_int op = sc->print_length;
      if (op < 32) sc->print_length = 32;

      if ((!is_output_port(current_error_port(sc))) || /* error-port can be #f */
	  (port_is_closed(current_error_port(sc))))
	set_current_error_port(sc, sc->standard_error);
      /* if info is not a list, send object->string to current error port,
       *   else assume car(info) is a format control string, and cdr(info) are its args
       * if at all possible, get some indication of where we are!
       */

      if ((!is_pair(info)) ||
	  (!is_string(car(info))))
	format_to_error_port(sc, "\n;~S ~S", set_plist_2(sc, type, info), 7);
      else
	{
	  /* it's possible that the error string is just a string -- not intended for format */
	  if ((type != sc->format_error_symbol) &&      /* avoid an infinite loop of format errors */
	      (strchr(string_value(car(info)), '~')))
	    {
	      const s7_int len = string_length(car(info)) + 8;
	      block_t *b = s7i_mallocate(sc, len);
	      char *errstr = (char *)block_data(b);
	      s7_int str_len = catstrs_direct(errstr, "\n;", string_value(car(info)), (const char *)NULL);
	      format_to_error_port(sc, errstr, cdr(info), str_len);
	      liberate(sc, b);
	    }
	  else format_to_error_port(sc, "\n;~S ~S", set_plist_2(sc, type, info), 7); /* 7 = ctrl str len */
	}
      if (op < 32) sc->print_length = op;

      /* now display location at end */
      if (is_string(slot_value(sc->error_file)))
	{
	  s7_newline(sc, current_error_port(sc));
	  format_to_error_port(sc, ";    ~A\n", set_plist_1(sc, s7i_err_object_to_string_truncated(sc, cur_code)), 8);
	  format_to_error_port(sc, ";    ~A, line ~D, position: ~D\n",
			 set_plist_3(sc, slot_value(sc->error_file), slot_value(sc->error_line), slot_value(sc->error_position)), 31);
	}
      else
	{
	  if ((is_input_port(current_input_port(sc))) &&
	      (port_file(current_input_port(sc)) != stdin) &&
	      (!port_is_closed(current_input_port(sc))))
	    {
	      const char *filename = port_filename(current_input_port(sc));
	      int32_t line = port_line_number(current_input_port(sc));

	      if (filename)
		format_to_error_port(sc, "\n;  ~A[~D]",
			       set_plist_2(sc, wrap_string(sc, filename, port_filename_length(current_input_port(sc))),
					   s7i_wrap_integer(sc, line)), 10);
	      else
		if ((line > 0) &&
		    (integer(slot_value(sc->error_line)) > 0))
		  format_to_error_port(sc, "\n;  line ~D", set_plist_1(sc, s7i_wrap_integer(sc, line)), 11);
		else
		  if (sc->input_port_stack_loc > 0)
		    {
		      s7_pointer port = sc->input_port_stack[sc->input_port_stack_loc - 1];
		      if ((is_input_port(port)) &&
			  (port_file(port) != stdin) &&
			  (!port_is_closed(port)))
			{
			  filename = port_filename(port);
			  line = port_line_number(port);
			  if (filename)
			    format_to_error_port(sc, "\n;  ~A[~D]",
					   set_plist_2(sc, wrap_string(sc, filename, port_filename_length(current_input_port(sc))),
						       s7i_wrap_integer(sc, line)), 10);
			}}}
	  else
	    {
	      const char *call_name = sc->s7_call_name;
	      if (call_name)
		{
		  sc->s7_call_name = NULL;
		  if ((sc->s7_call_file) &&
		      (sc->s7_call_line >= 0))
		    format_to_error_port(sc, "\n;  ~A ~A[~D]",
				   set_plist_3(sc,
					       s7_make_string_wrapper(sc, call_name),
					       s7_make_string_wrapper(sc, sc->s7_call_file),
					       s7i_wrap_integer(sc, sc->s7_call_line)), 13);
		}}
	  s7_newline(sc, current_error_port(sc));
	}
      /* look for __func__ in the error environment etc */
      if (current_error_port(sc) != sc->F)
	{
	  s7_pointer errp = s7_stacktrace(sc);
	  if (string_length(errp) > 0)
	    {
	      format_to_error_port(sc, "\nStack trace:\n~A\n", set_plist_1(sc, errp), 16);
	    }}
      else
	if (is_pair(slot_value(sc->error_code)))
	  {
	    format_to_error_port(sc, ";    ~S", set_plist_1(sc, slot_value(sc->error_code)), 7);
	    s7_newline(sc, current_error_port(sc));
	  }
      /* if (is_continuation(type))
       *   go into repl here with access to continuation?  Or expect *error-handler* to deal with it?
       */
      sc->value = type;
      sc->cur_op = OP_ERROR_QUIT;
      sc->reset_error_hook = false; /* ?? */
    }
  LongJmp(*(sc->goto_start), error_jump);
}

s7_pointer s7_error(s7_scheme *sc, s7_pointer type, s7_pointer info) /* s7.h backwards compatibility */
{
  error_nr(sc, type, info);
  /* info is a temporary value -- do not expect it to be useful beyond the error handler procedure itself */
  return(type);
}

no_return void read_error_1_nr(s7_scheme *sc, const char *errmsg, bool string_error)
{
  /* read errors happen before the evaluator gets involved, so forms such as:
   *   (catch #t (lambda () (car '( . ))) (lambda arg 'error))
   * do not catch the error if we simply signal an error when we encounter it.
   */
  const s7_pointer port = current_input_port(sc);

  if (!string_error)
    {
      /* make an heroic effort to find where we slid off the tracks */
      if (is_string_port(current_input_port(sc)))
	{
          #define QUOTE_SIZE 40
	  s7_int start, end, slen, size;
	  char *recent_input = NULL;

	  /* we can run off the end in cases like (eval-string "(. . ,.)") or (eval-string " (@ . ,.)") */
	  if (port_position(port) >= port_data_size(port))
	    port_position(port) = port_data_size(port) - 1;

	  /* start at current position and look back a few chars */
	  start = port_position(port);
	  for (s7_int j = 0; (start > 0) && (j < QUOTE_SIZE); start--, j++)
	    if ((port_data(port)[start] == '\0') || (port_data(port)[start] == '\n') || (port_data(port)[start] == '\r'))
	      break;

	  /* start at current position and look ahead a few chars */
	  size = port_data_size(port);
	  end = port_position(port);
	  for (s7_int j = 0; (end < size) && (j < QUOTE_SIZE); end++, j++)
	    if ((port_data(port)[end] == '\0') || (port_data(port)[end] == '\n') || (port_data(port)[end] == '\r'))
	      break;

	  slen = end - start;  /* hopefully this is more or less the current line where the read error happened */
	  if (slen > 0)
	    {
	      recent_input = (char *)Calloc(slen + 9, 1);
	      for (s7_int i = 0; i < (slen + 8); i++) recent_input[i] = '.';
	      recent_input[3] = ' ';
	      recent_input[slen + 4] = ' ';
	      for (s7_int i = 0; i < slen; i++) recent_input[i + 4] = port_data(port)[start + i];
	    }

	  if ((port_line_number(port) > 0) &&
	      (port_filename(port)))
	    {
	      const s7_int len = safe_strlen(recent_input) + safe_strlen(errmsg) + port_filename_length(port) + safe_strlen(sc->current_file) + 64;
	      const s7_pointer str = s7i_make_empty_string(sc, len, '\0');
	      char *msg = string_value(str);
	      string_length(str) = snprintf(msg, len, "%s: %s %s[%u], last top-level form at: %s[%" ld64 "]",
					    errmsg, (recent_input) ? recent_input : "", port_filename(port), port_line_number(port),
					    sc->current_file, sc->current_line);
	      if (recent_input) free(recent_input);
	      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
	    }
	  else
	    {
	      const s7_int len = safe_strlen(recent_input) + safe_strlen(errmsg) + safe_strlen(sc->current_file) + 64;
	      const s7_pointer str = s7i_make_empty_string(sc, len, '\0');
	      char *msg = string_value(str);
	      if ((sc->current_file) &&
		  (sc->current_line >= 0))
		string_length(str) = snprintf(msg, len, "%s: %s, last top-level form at %s[%" ld64 "]",
					      errmsg, (recent_input) ? recent_input : "",
					      sc->current_file, sc->current_line);
	      else string_length(str) = snprintf(msg, len, "%s: %s", errmsg, (recent_input) ? recent_input : "");
	      if (recent_input) free(recent_input);
	      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
	    }}}

  if ((port_line_number(port) > 0) &&
      (port_filename(port)))
    {
      s7_int nlen;
      const s7_int len = safe_strlen(errmsg) + port_filename_length(port) + safe_strlen(sc->current_file) + 128;
      const s7_pointer str = s7i_make_empty_string(sc, len, '\0');
      char *msg = string_value(str);
      if (string_error)
	nlen = snprintf(msg, len, "%s %s[%u],\n;  possible culprit: \"%s...\"\n;  last top-level form at %s[%" ld64 "]",
		       errmsg, port_filename(port), port_line_number(port),
		       sc->strbuf, sc->current_file, sc->current_line);
      else nlen = snprintf(msg, len, "%s %s[%u], last top-level form at %s[%" ld64 "]",
			  errmsg, port_filename(port), port_line_number(port),
			  sc->current_file, sc->current_line);
      string_length(str) = nlen;
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
    }
  error_nr(sc, (string_error) ? sc->string_read_error_symbol : sc->read_error_symbol,
	   set_elist_1(sc, s7_make_string_wrapper(sc, errmsg)));
}

no_return void read_error_nr(s7_scheme *sc, const char *errmsg) {read_error_1_nr(sc, errmsg, false);}
no_return void string_read_error_nr(s7_scheme *sc, const char *errmsg) {read_error_1_nr(sc, errmsg, true);}

/* Functions migrated from src/s7.c */
s7_pointer dynamic_unwind(s7_scheme *sc, s7_pointer func, s7_pointer args)
{
  return(s7_apply_function(sc, func, set_plist_2(sc, args, sc->value))); /* s7_apply_function returns sc->value */
}

s7_pointer g_dynamic_unwind(s7_scheme *sc, s7_pointer args) /* not fool-proof!! */
{

  const s7_pointer func = car(args);
  const s7_pointer dw_call = (is_pair(cddr(args))) ? caddr(args) : sc->F;
  if (!is_boolean(dw_call))
    wrong_type_error_nr(sc, sc->dynamic_unwind_symbol, 2, dw_call, a_boolean_string);
  if (((is_closure(func)) && (closure_arity_to_int(sc, func) == 2))           ||
      ((is_c_function(func)) && (c_function_is_aritable(func, 2)))            ||
      ((is_closure_star(func)) && (closure_star_arity_to_int(sc, func) == 2)) ||
      ((is_c_function_star(func)) && (c_function_max_args(func) == 2)))
    swap_stack(sc, OP_DYNAMIC_UNWIND, func, copy_proper_list(sc, cdr(args)));
  else wrong_type_error_nr(sc, sc->dynamic_unwind_symbol, 1, func, wrap_string(sc, "a procedure of two arguments", 28));
  return(cadr(args)); /* ?? */
}

s7_pointer g_catch(s7_scheme *sc, s7_pointer args)
{
  s7_pointer proc, err;

  /* Guile sets up the catch before looking for arg errors: (catch #t log (lambda args "hiho")) -> "hiho"
   *   which is consistent in that (catch #t (lambda () (log))...) should probably be the same as (catch #t log ...)
   *   but what if the error handler arg is messed up?  Seems weird to handle args in reverse order with an intervening let etc.
   *   I think log as the second arg is an outer error (we don't wait until the catch is called, then fall into
   *   the local error handler).
   */
  /* if ((is_let(err)) && (is_openlet(err))) if_let_method_exists_return_value(sc, err, sc->catch_symbol, args); */ /* causes exit from s7! */
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]\n", __func__, __LINE__);

  if (!is_pair(cdr(args))) /* (let ((mlet (openlet (inlet 'abs catch)))) (abs mlet)) -- this is a special case, avoid calling this everywhere */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_2(sc, wrap_string(sc, "catch: function missing: ~S", 27), set_ulist_1(sc, sc->catch_symbol, args)));
  proc = cadr(args);
  if (!is_thunk(sc, proc))
    {
      if (is_any_procedure(proc))        /* i.e. c_function, lambda, macro, etc */
	{
	  s7_pointer req_args = wrap_integer(sc, procedure_required_args(sc, proc));
	  error_nr(sc, sc->wrong_type_arg_symbol,
		   set_elist_4(sc, wrap_string(sc, "~A requires ~D argument~P, but catch's second argument should be a thunk", 72), proc, req_args, req_args));
	}
      else wrong_type_error_nr(sc, sc->catch_symbol, 2, proc, a_thunk_string);
    }
  if (!is_pair(cddr(args)))
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_2(sc, wrap_string(sc, "catch: error handler missing: ~S", 32), set_ulist_1(sc, sc->catch_symbol, args)));
  err = caddr(args);
  if (!is_applicable(err))
    wrong_type_error_nr(sc, sc->catch_symbol, 3, err, something_applicable_string);
  /* should we check here for (aritable? err 2)?  (catch #t (lambda () 1) "hiho") -> 1
   * currently this is checked only if the error handler is called
   */
  {
    s7_pointer new_catch;
    new_cell(sc, new_catch, T_CATCH);
    catch_tag(new_catch) = car(args);
    catch_goto_loc(new_catch) = stack_top(sc);
    catch_op_loc(new_catch) = (int32_t)(sc->op_stack_now - sc->op_stack);
    catch_set_handler(new_catch, err);
    catch_cstack(new_catch) = sc->goto_start;
    push_stack(sc, (intptr_t)((is_any_macro(err)) ? OP_CATCH_2 : OP_CATCH), args, new_catch);
  }
  if (is_closure(proc))                        /* not also lambda* here because we need to handle the arg defaults */
    {
      /* is_thunk above checks is_aritable(proc, 0), but if it's (lambda args ...) we have to set up the let with args=()
       *    the case that caught this: (catch #t make-hook ...)
       */
      sc->code = closure_body(proc);
      if (is_symbol(closure_pars(proc)))
	set_curlet(sc, make_let_with_slot(sc, closure_let(proc), closure_pars(proc), sc->nil));
      else set_curlet(sc, inline_make_let(sc, closure_let(proc)));
      push_stack_no_args_direct(sc, sc->begin_op);
    }
  else push_stack(sc, OP_APPLY, sc->nil, proc);
  return(sc->F);
}

s7_pointer s7_call_with_catch(s7_scheme *sc, s7_pointer tag, s7_pointer body, s7_pointer error_handler)
{
  s7_pointer new_catch, result;
  if (sc->stack_end == sc->stack_start) /* no stack! */
    push_stack_direct(sc, OP_EVAL_DONE);

  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]\n", __func__, __LINE__);
  new_cell(sc, new_catch, T_CATCH);
  catch_tag(new_catch) = tag;
  catch_goto_loc(new_catch) = stack_top(sc);
  catch_op_loc(new_catch) = (int32_t)(sc->op_stack_now - sc->op_stack);
  catch_set_handler(new_catch, error_handler);
  catch_cstack(new_catch) = sc->goto_start;
  {
    declare_jump_info();
    
    store_jump_info(sc);
    set_jump_info(sc, s7_call_set_jump);

    if (SHOW_EVAL_OPS) fprintf(stderr, "jump_loc: %s\n", jump_string[(int)jump_loc]);
    if (jump_loc == no_jump)
      {
	catch_cstack(new_catch) = &new_goto_start;
	if (SHOW_EVAL_OPS) fprintf(stderr, "  longjmp call %s\n", "...");
	push_stack(sc, OP_CATCH, error_handler, new_catch);
	result = s7_call(sc, body, sc->nil);
	if (stack_top_op(sc) == OP_CATCH) sc->stack_end -= 4;
      }
    else
      {
	if (SHOW_EVAL_OPS) fprintf(stderr, "  jump back with %s (%d)\n", jump_string[(int)jump_loc], (sc->stack_end == sc->stack_start));
	if (jump_loc != error_jump)
	  eval(sc, sc->cur_op);
	if ((jump_loc == catch_jump) &&    /* we're returning from an error in catch */
	    ((sc->stack_end == sc->stack_start) ||
	     (((sc->stack_end - 4) == sc->stack_start) && (stack_top_op(sc) == OP_GC_PROTECT)))) /* s7_apply_function probably */
	  push_stack_op(sc, OP_ERROR_QUIT);
	result = sc->value;
      }
    restore_jump_info(sc);
  }
  return(result);
}

void op_c_catch(s7_scheme *sc)
{
  /* (catch #t (lambda () (set! ("hi") #\a)) (lambda args args))
   *    code is (catch #t (lambda () ....) (lambda args ....))
   */
  s7_pointer new_catch, tag;
  const s7_pointer ptag = cadr(sc->code), args = cddr(sc->code);

  /* defer making the error lambda */
  if (!is_pair(ptag))                      /* (catch #t ...) or (catch sym ...) */
    tag = (is_symbol(ptag)) ? lookup_checked(sc, ptag) : ptag;
  else tag = cadr(ptag);                   /* (catch 'sym ...) */

  new_cell(sc, new_catch, T_CATCH);                /* the catch object sitting on the stack */
  catch_tag(new_catch) = tag;
  catch_goto_loc(new_catch) = stack_top(sc);
  catch_op_loc(new_catch) = sc->op_stack_now - sc->op_stack;
  catch_set_handler(new_catch, cdadr(args));       /* not yet a closure... */
  catch_cstack(new_catch) = sc->goto_start;
  push_stack(sc, OP_CATCH_1, sc->code, new_catch); /* code ignored here, except by GC */
  set_curlet(sc, inline_make_let(sc, sc->curlet));
  sc->code = T_Pair(cddar(args));
}

void op_c_catch_all(s7_scheme *sc)
{
  s7_pointer new_catch;
  new_cell(sc, new_catch, T_CATCH);
  catch_tag(new_catch) = sc->T;
  catch_goto_loc(new_catch) = stack_top(sc);
  catch_op_loc(new_catch) = sc->op_stack_now - sc->op_stack;
  catch_set_handler(new_catch, sc->nil);
  catch_cstack(new_catch) = sc->goto_start;
  push_stack(sc, OP_CATCH_ALL, opt2_con(sc->code), new_catch);  /* push_stack: op args code */
  sc->code = T_Pair(opt1_pair(cdr(sc->code)));                  /* the body of the first lambda (or car of it if catch_all_o) */
}

void op_c_catch_all_a(s7_scheme *sc)
{
  op_c_catch_all(sc);
  sc->value = fx_call(sc, sc->code);
}

static void load_catch_cstack(s7_scheme *sc, s7_pointer catcher)
{
  if (catch_cstack(catcher))
    sc->goto_start = catch_cstack(catcher);
}

static bool catch_all_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  const s7_pointer catcher = T_Cat(stack_code(sc->stack, catch_loc));
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  sc->value = stack_args(sc->stack, catch_loc);      /* error result, optimize_func_three_args -> op_c_catch_all etc */
  if (sc->value == sc->unused) sc->value = type;
  sc->op_stack_now = (s7_pointer *)(sc->op_stack + catch_op_loc(catcher));
  sc->stack_end = (s7_pointer *)(sc->stack_start + catch_goto_loc(catcher));
  load_catch_cstack(sc, catcher);
  pop_stack(sc);
  return(true);
}

static bool catch_2_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  /* this is the macro-error-handler case from g_catch
   *    (let () (define-macro (m . args) (apply (car args) (cadr args))) (catch #t (lambda () (error abs -1)) m))
   */
  const s7_pointer cat = T_Cat(stack_code(sc->stack, catch_loc));
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  if ((catch_tag(cat) == sc->T) || (catch_tag(cat) == type) || (type == sc->T))
    {
      sc->op_stack_now = (s7_pointer *)(sc->op_stack + catch_op_loc(cat));
      sc->stack_end = (s7_pointer *)(sc->stack_start + catch_goto_loc(cat));
      sc->code = catch_handler(cat);
      load_catch_cstack(sc, cat);
      if (needs_copied_args(sc->code))
	sc->args = list_2(sc, type, info);
      else sc->args = with_list_t2(sc, type, info); /* very unlikely: need c_macro as error catcher: (catch #t (lambda () (error 'oops)) require) */
      sc->cur_op = OP_APPLY;
      return(true);
    }
  return(false);
}

static bool catch_1_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  const s7_pointer catcher = T_Cat(stack_code(sc->stack, catch_loc));
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  if ((catch_tag(catcher) == sc->T) ||  /* the normal case */
      (catch_tag(catcher) == type) ||
      (type == sc->T))
    {
      const opcode_t op = stack_op(sc->stack, catch_loc);
      const s7_pointer error_func = catch_handler(catcher);
      const s7_uint loc = catch_goto_loc(catcher);
      s7_pointer error_body, error_pars;

      begin_temp(sc->y, type);
      sc->value = info;
      sc->temp4 = stack_let(sc->stack, catch_loc); /* GC protect this, since we're moving the stack top below */
      sc->op_stack_now = (s7_pointer *)(sc->op_stack + catch_op_loc(catcher));
      sc->stack_end = (s7_pointer *)(sc->stack_start + loc);
      load_catch_cstack(sc, catcher);

      /* very often the error handler just returns either a constant ('error or #f), or
       *   the args passed to it, so there's no need to laboriously make a closure,
       *   and apply it -- just set sc->value to the closure body (or the args) and return.
       * so first examine closure_body(error_func)
       *   if it is a constant, or quoted symbol, return that,
       *   if it is the args symbol, return (list type info)
       */

      /* if OP_CATCH_1, we deferred making the error handler until it is actually needed */
      if (op == OP_CATCH_1)
	{
	  error_body = cdr(error_func);
	  error_pars = car(error_func);
	}
      else
	if (is_closure(error_func))
	  {
	    error_body = closure_body(error_func);
	    error_pars = closure_pars(error_func);
	  }
	else
	  {
	    error_body = NULL;
	    error_pars = NULL;
	  }
      if ((error_body) && (is_null(cdr(error_body))))
	{
	  s7_pointer val = NULL;
	  error_body = car(error_body);
	  if (is_pair(error_body))
	    {
	      if (is_quote(sc, car(error_body)))
		val = cadr(error_body);
	      else
		if ((car(error_body) == sc->car_symbol) &&
		    (is_pair(cdr(error_body))) &&            /* catch: (lambda args (car args)) */
		    (cadr(error_body) == error_pars))
		  val = type;
	    }
	  else
	    if (!is_symbol(error_body))
	      val = error_body; /* not pair or symbol */
	    else
	      if (error_body == error_pars)
		val = list_2(sc, type, info);
	      else
		if (is_keyword(error_body))
		  val = error_body;
		else
		  if ((is_pair(error_pars)) &&
		      (error_body == car(error_pars)))
		    val = type;
	  if (val)
	    {
	      if ((SHOW_EVAL_OPS) && (loc > 4)) {fprintf(stderr, "  about to pop_stack: \n"); s7i_show_op_stack(sc);}
	      if (loc > 4)
		pop_stack(sc);
	      /* we're at OP_CATCH, normally we want to pop that away, but (handwaving...) if we're coming
	       *   from s7_eval (indirectly perhaps through s7_eval_c_string), we might push the OP_EVAL_DONE
	       *   to end that call, but it's pushed at the precatch stack end (far beyond the catch loc).
	       *   If we catch an error, catch unwinds to its starting point, and the pop_stack above
	       *   puts us at the bottom of the stack (i.e. stack_end == stack_start), OP_EVAL_DONE.
	       *   Now we return true, ending up back in eval, because the error handler jumped out of eval,
	       *   back to wherever we were in eval when we hit the error.  eval jumps back to the start
	       *   of its loop, and pops the stack to see what to do next!  So the (loc > 4) at least
	       *   protects against stack underflow, but ideally we'd know we came from OP_CATCH+s7_eval.
	       *   We can't do anything fancy here because we have to unwind the C stack as well as s7's stack.
	       *   s7_eval doesn't know anything about the catches on the stack.  We can't look back for
	       *   OP_EVAL_DONE -- segfault in OP_BEGIN.  Hmmmm.  Perhaps catch should not unwind until the
	       *   end?  But we want the error handler to run as a part of the calling expression, and
	       *   in any case the OP_EVAL_DONE is not useful (it marks the end of the no-error case).
	       */
	      sc->value = val;
	      end_temp(sc->y);
	      sc->temp4 = sc->unused;
	      sc->w = sc->unused;
	      if (loc == 4)
		sc->code = cons(sc, sc->value, sc->nil); /* if we end up at op_begin, give it something it can handle */
	      return(true);
	    }}
      /* here type and info need to be GC protected (new_cell below), g_throw and error_nr, throw sc->w for type, but error_nr nothing currently */
      if (op == OP_CATCH_1)
	{
	  s7_pointer new_func;
	  new_cell(sc, new_func, T_CLOSURE);
	  closure_set_pars(new_func, car(error_func));
	  closure_set_body(new_func, cdr(error_func));
	  closure_set_setter(new_func, sc->F);
	  closure_set_arity(new_func, CLOSURE_ARITY_NOT_SET);
	  closure_set_let(new_func, sc->temp4);
	  sc->code = new_func;
	  if ((S7_DEBUGGING) && (!s7_is_aritable(sc, sc->code, 2))) fprintf(stderr, "%s[%d]: errfunc not aritable(2)!\n", __func__, __LINE__);
	}
      else
	{
	  sc->code = error_func;
	  end_temp(sc->y);
	  if (!s7_is_aritable(sc, sc->code, 2)) /* op_catch_1 from op_c_catch already checks this */
	    wrong_number_of_arguments_error_nr(sc, "catch error handler should accept two arguments: ~S", 51, sc->code);
	}
      sc->temp4 = sc->unused;
      /* if user (i.e. yers truly!) copies/pastes the preceding lambda () into the
       *   error handler portion of the catch, he gets the inexplicable message:
       *       ;(): too many arguments: (a1 ())
       *   when this apply tries to call the handler.  So, we need a special case error check here!
       */
      sc->args = list_2(sc, type, info); /* almost never able to skip this -- costs more to check! */
      sc->w = sc->unused;
      end_temp(sc->y);
      sc->cur_op = OP_APPLY;
      /* explicit eval needed if s7_call called into scheme where a caught error occurred (ex6 in exs7.c)
       *  but putting it here (via eval(sc, OP_APPLY)) means the C stack is not cleared correctly in non-s7-call cases,
       *  so defer it until s7_call
       */
      return(true);
    }
  return(false);
}

static bool catch_dynamic_wind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  const s7_pointer dw = T_Dyn(stack_code(sc->stack, catch_loc));
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  if (dynamic_wind_state(dw) == dwind_body)
    {
      dynamic_wind_state(dw) = dwind_finish;    /* make sure an uncaught error in the exit thunk doesn't cause us to loop */
      if (dynamic_wind_out(dw) != sc->F)
	sc->value = s7_call(sc, dynamic_wind_out(dw), sc->nil);
    }
  return(false);
}

static bool catch_out_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  s7_pointer port = T_Pro(stack_code(sc->stack, catch_loc));   /* "code" = port that we opened */
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  s7_close_output_port(sc, port);
  port = stack_args(sc->stack, catch_loc);                     /* "args" = port that we shadowed, if not #<unused> */
  if (port != sc->unused)
    set_current_output_port(sc, port);
  return(false);
}

static bool catch_in_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  s7_pointer port = T_Pri(stack_code(sc->stack, catch_loc));   /* "code" = port that we opened */
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  s7_close_input_port(sc, port);
  port = stack_args(sc->stack, catch_loc);                     /* "args" = port that we shadowed, if not #<unused> */
  if (port != sc->unused)
    set_current_input_port(sc, port);
  return(false);
}

static bool catch_read_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  pop_input_port(sc);
  return(false);
}

static bool catch_eval_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  s7_close_input_port(sc, current_input_port(sc));
  pop_input_port(sc);
  return(false);
}

static bool catch_barrier_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{ /* can this happen? is it doing the right thing? read/eval/call_begin_hook push_stack op_barrier but only s7_read includes a port (this is not hit in s7test.scm) */
  if (SHOW_EVAL_OPS || S7_DEBUGGING) fprintf(stderr, "catcher: %s\n", __func__);
  if (is_input_port(stack_args(sc->stack, catch_loc)))
    {
      if (current_input_port(sc) == stack_args(sc->stack, catch_loc))
	pop_input_port(sc);
      s7_close_input_port(sc, stack_args(sc->stack, catch_loc));
    }
  return(false);
}

static bool catch_error_hook_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{ /* from op_error_hook_quit */
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  let_set_2(sc, closure_let(sc->error_hook), sc->body_symbol, stack_code(sc->stack, catch_loc));
  /* apparently there was an error during *error-hook* evaluation, but Rick wants the hook re-established anyway */
  sc->reset_error_hook = true;
  /* avoid infinite loop -- don't try to (re-)evaluate (buggy) *error-hook*! */
  return(false);
}

static bool catch_goto_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  call_exit_active(stack_args(sc->stack, catch_loc)) = false;
  return(false);
}

static bool catch_map_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  sc->map_call_ctr--;
  if ((S7_DEBUGGING) && (sc->map_call_ctr < 0)) {fprintf(stderr, "%s[%d]: map ctr: %" ld64 "\n", __func__, __LINE__, sc->map_call_ctr); sc->map_call_ctr = 0;}
  return(false);
}

static bool catch_let_temporarily_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  let_temp_done(sc, stack_args(sc->stack, catch_loc), T_Let(stack_let(sc->stack, catch_loc)));
  return(false);
}

bool catch_let_temp_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  const s7_pointer slot = stack_code(sc->stack, catch_loc);
  const s7_pointer val = stack_args(sc->stack, catch_loc);
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s, unwind setting %s to %s\n", __func__, "...", "...");
  if (is_immutable_slot(slot)) /* we're already in an error/throw situation, so raising an error here leads to an infinite loop */
    s7_warn(sc, 512, "let-temporarily can't reset %s to %s: it is immutable!", symbol_name(slot_symbol(slot)), display(val));
  else slot_set_value(slot, val);
  return(false);
}

static bool catch_let_temp_s7_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  const s7_pointer symbol = stack_code(sc->stack, catch_loc);
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  if (starlet_symbol_id(symbol) != sl_no_field) /* we could be unwinding from an error that the symbol is not defined in *s7*! */
    starlet_set_1(sc, symbol, stack_args(sc->stack, catch_loc));
  return(false);
}

static bool catch_let_temp_s7_openlets_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  sc->has_openlets = (stack_args(sc->stack, catch_loc) != sc->F);
  return(false);
}

bool catch_dynamic_unwind_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  /* if func has an error, s7_error will call it as it unwinds the stack -- an infinite loop. So, cancel the unwind first */
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  set_stack_op(sc->stack, catch_loc, OP_GC_PROTECT);

  /* we're in an error or throw, so there is no return value to report, but we need to decrement *debug-spaces* (if in debug)
   *    stack_let is the trace-in let at the point of the dynamic_unwind call
   */
  if (sc->debug > 0)
    {
      s7_pointer spaces = lookup_slot_with_let(sc, make_symbol(sc, "*debug-spaces*", 14), T_Let(stack_let(sc->stack, catch_loc)));
      if (is_slot(spaces))
	slot_set_value(spaces, make_integer(sc, max_i_ii(0LL, integer(slot_value(spaces)) - 2))); /* should involve only small_ints */
    }
  return(false);
}

static bool catch_load_close_function(s7_scheme *sc, s7_int catch_loc, s7_pointer type, s7_pointer info)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "catcher: %s\n", __func__);
  if ((S7_DEBUGGING) && (!is_loader_port(current_input_port(sc)))) fprintf(stderr, "%s[%d]: %s not loading?\n", __func__, __LINE__, display(current_input_port(sc)));
  if (SHOW_EVAL_OPS) fprintf(stderr, "%s closing %s\n", __func__, display(current_input_port(sc)));

  /* this looks like catch_eval_function */
  s7_close_input_port(sc, current_input_port(sc));
  pop_input_port(sc);
  /* sc->current_file = NULL; */
  return(false);
}

catch_function_t s7i_error_catcher(s7_int op) { return catchers[op]; }

void init_catchers(void)
{
  for (int32_t i = 0; i < NUM_OPS; i++) catchers[i] = NULL;
  catchers[OP_BARRIER] =            catch_barrier_function;
  catchers[OP_CATCH] =              catch_1_function;
  catchers[OP_CATCH_1] =            catch_1_function;
  catchers[OP_CATCH_2] =            catch_2_function;
  catchers[OP_CATCH_ALL] =          catch_all_function;
  catchers[OP_DEACTIVATE_GOTO] =    catch_goto_function;
  catchers[OP_DYNAMIC_UNWIND] =     catch_dynamic_unwind_function;
  catchers[OP_DYNAMIC_WIND] =       catch_dynamic_wind_function;
  catchers[OP_ERROR_HOOK_QUIT] =    catch_error_hook_function;
  catchers[OP_EVAL_STRING] =        catch_eval_function;
  catchers[OP_GET_OUTPUT_STRING] =  catch_out_function;
  catchers[OP_LET_TEMP_DONE] =      catch_let_temporarily_function;
  catchers[OP_LET_TEMP_S7_OPENLETS_UNWIND] = catch_let_temp_s7_openlets_unwind_function;
  catchers[OP_LET_TEMP_S7_UNWIND] = catch_let_temp_s7_unwind_function;
  catchers[OP_LET_TEMP_UNWIND] =    catch_let_temp_unwind_function;
  catchers[OP_MAP_UNWIND] =         catch_map_unwind_function;
  catchers[OP_READ_DONE] =          catch_read_function;      /* perhaps an error during (read) */
  catchers[OP_UNWIND_INPUT] =       catch_in_function;
  catchers[OP_UNWIND_OUTPUT] =      catch_out_function;
  catchers[OP_LOAD_CLOSE_AND_POP_IF_EOF] = catch_load_close_function;
  /* do we need one for load_return_if_eof? */
}

s7_pointer g_throw(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer type = car(args), info = cdr(args);
  gc_protect_via_stack(sc, args);
  /* type can be anything: (throw (list 1 2 3) (make-list 512)), sc->w and sc->value not good here for gc protection */

  for (s7_int op_loc = stack_top(sc) - 5; op_loc >= 3; op_loc -= 4) /* look for a catcher */
    {
      catch_function_t catcher = catchers[stack_op(sc->stack, op_loc)];
      if ((catcher) &&
	  (catcher(sc, op_loc, type, info)))
	{
	  if (sc->longjmp_ok) LongJmp(*(sc->goto_start), throw_jump);
	  return(sc->value);
	}}
  if (is_let(car(args)))
    if_let_method_exists_return_value(sc, car(args), sc->throw_symbol, args);
  error_nr(sc, make_symbol(sc, "uncaught-throw", 14),
	   set_elist_3(sc, wrap_string(sc, "no catch found for (throw ~W~{~^ ~S~})", 38), type, info));
  return(sc->F);
}

static char *truncate_string(char *form, s7_int len, use_write_t use_write)
{
  const uint8_t *f = (uint8_t *)form;
  s7_int i;
  if (use_write != p_display)
    {
      /* I guess we need to protect the outer double quotes in this case */
      for (i = len - 5; i >= (len / 2); i--)
	if (s7i_white_space()[(uint8_t)f[i]])
	  return(form);
      i = len - 5;
      if (i > 0) {form[i] = '.'; form[i + 1] = '.'; form[i + 2] = '.'; form[i + 3] = '"'; form[i + 4] = '\0';}
      else
	if (len >= 2)
	  {
	    form[len - 1] = '"';
	    form[len] = '\0';
	  }}
  else
    {
      for (i = len - 4; i >= (len / 2); i--)
	if (s7i_white_space()[(uint8_t)f[i]])
	  {
	    form[i] = '.'; form[i + 1] = '.'; form[i + 2] = '.'; form[i + 3] = '\0';
	    return(form);
	  }
      i = len - 4;
      if (i >= 0) {form[i] = '.'; form[i + 1] = '.'; form[i + 2] = '.'; form[i + 3] = '\0';}
      else form[len] = '\0';
    }
  return(form);
}

s7_pointer object_to_string_truncated(s7_scheme *sc, s7_pointer obj)
{
  const s7_int len = sc->print_length;
  const s7_int old_max_len = sc->objstr_max_len;
  sc->objstr_max_len = len + 2;
  {
    s7_pointer result = s7_object_to_string(sc, obj, false);
    sc->objstr_max_len = old_max_len;
    if (string_length(result) > len)
      {
	truncate_string(string_value(result), len, p_display); /* only use of truncate_string */
	string_length(result) = strlen(string_value(result));
      }
    return(result);
  }
}

static s7_pointer tree_descend(s7_scheme *sc, s7_pointer tree, uint32_t line)
{
  s7_pointer tp;
  if (!is_pair(tree)) return(NULL);
  if (has_location(tree))
    {
      uint32_t cur_line = (uint32_t)pair_line_number(tree);
      if (cur_line > 0)
	{
	  if (line == 0) /* first line number we encounter will be the current reader location (i.e. the end of the form) */
	    line = cur_line;
	  else
	    if (cur_line < line)
	      return(tree);
	}}
  tp = tree_descend(sc, car(tree), line);
  return((tp) ? tp : tree_descend(sc, cdr(tree), line));
}

no_return void missing_close_paren_error_nr(s7_scheme *sc)
{
  char *syntax_msg = NULL;
  const s7_pointer port = current_input_port(sc);

  if (type_unchecked(sc->curlet) != T_LET)
    set_curlet(sc, sc->rootlet);

  /* check *missing-close-paren-hook* */
  if (hook_has_functions(sc->missing_close_paren_hook))
    {
      s7_pointer result;
      if ((port_line_number(port) > 0) &&
	  (port_filename(port)))
	{
	  set_integer(slot_value(sc->error_line), port_line_number(port));
	  set_integer(slot_value(sc->error_position), port_position(port));
	  slot_set_value(sc->error_file, wrap_string(sc, port_filename(port), port_filename_length(port)));
	}
      result = s7_call(sc, sc->missing_close_paren_hook, sc->nil);
      if (result != sc->unspecified)
	g_throw(sc, list_1(sc, result));
    }
  if (is_pair(sc->args))
    {
      const s7_pointer p = tree_descend(sc, sc->args, 0);
      if ((p) && (is_pair(p)) &&
	  (has_location(p)))
	{
	  const s7_pointer strp = object_to_string_truncated(sc, p);
	  const char *form = string_value(strp);
	  const s7_int form_len = string_length(strp);
	  const s7_int msg_len = form_len + 128;
	  syntax_msg = (char *)Malloc(msg_len);
	  snprintf(syntax_msg, msg_len, ";  current form awaiting a close paren starts around line %u: %s", (uint32_t)pair_line_number(p), form);
	}}
  if ((port_line_number(port) > 0) &&
      (port_filename(port)))
    {
      s7_int nlen;
      const s7_int len = port_filename_length(port) + safe_strlen(sc->current_file) + safe_strlen(syntax_msg) + 128;
      const s7_pointer str = make_empty_string(sc, len, '\0');
      char *msg = string_value(str);
      if (syntax_msg)
	{
	  nlen = snprintf(msg, len, "missing close paren, %s[%u], last top-level form at %s[%" ld64 "]\n%s",
			 port_filename(port), port_line_number(port),
			 sc->current_file, sc->current_line, syntax_msg);
	  free(syntax_msg);
	}
      else nlen = snprintf(msg, len, "missing close paren, %s[%u], last top-level form at %s[%" ld64 "]",
			  port_filename(port), port_line_number(port),
			  sc->current_file, sc->current_line);
      string_length(str) = nlen;
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
    }
  if (syntax_msg)
    {
      s7_int len = safe_strlen(syntax_msg) + 128;
      const s7_pointer str = make_empty_string(sc, len, '\0');
      char *msg = string_value(str);
      len = catstrs(msg, len, "missing close paren\n", syntax_msg, "\n", (char *)NULL);
      free(syntax_msg);
      string_length(str) = len;
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
    }
  if ((is_input_port(port)) &&
      (!port_is_closed(port)) &&
      (port_data(port)) &&
      (port_position(port) > 0))
    {
      const s7_pointer str = make_empty_string(sc, 128, '\0');
      const s7_int pos = port_position(port);
      s7_int start = pos - 40;
      char *msg = string_value(str);
      memcpy((void *)msg, (const void *)"missing close paren: ", 21);
      if (start < 0) start = 0;
      memcpy((void *)(msg + 21), (void *)(port_data(port) + start), pos - start);
      string_length(str) = 21 + pos - start;
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
    }
  error_nr(sc, sc->read_error_symbol, set_elist_1(sc, wrap_string(sc, "missing close paren", 19)));
}

no_return void improper_arglist_error_nr(s7_scheme *sc)
{
  /* sc->code is the last (dotted) arg, sc->args is the arglist reversed not including sc->code
   *   the original was `(func ,@(reverse args) . ,code) essentially where func is sc->value or pop_op_stack(sc)
   */
  s7_pointer func = pop_op_stack(sc);
  if (sc->args == sc->nil)               /* (abs . 1) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "attempt to evaluate (~S . ~S)?", 30), func, sc->code));
  error_nr(sc, sc->syntax_error_symbol,
	   set_elist_4(sc, wrap_string(sc, "attempt to evaluate (~S ~S . ~S)?", 33),
		       func, sc->args = proper_list_reverse_in_place(sc, sc->args), sc->code));
}

void op_error_hook_quit(s7_scheme *sc)
{
  let_set_2(sc, closure_let(sc->error_hook), sc->body_symbol, sc->code);  /* restore old value */
  let_set_2(sc, closure_let(sc->temp_error_hook), sc->body_symbol, sc->nil);
  /* now mimic the end of the normal error handler.  Since this error hook evaluation can happen
   *   in an arbitrary s7_call nesting, we can't just return from the current evaluation --
   *   we have to jump to the original (top-level) call.  Otherwise '#<unspecified> or whatever
   *   is simply treated as the (non-error) return value, and the higher level evaluations
   *   get confused.
   */
  stack_reset(sc);                                 /* is this necessary? is it a good idea?? */
  push_stack_op(sc, OP_ERROR_QUIT);                /* added 3-Dec-16: try to make sure we actually exit! */
  sc->cur_op = OP_ERROR_QUIT;
  if (sc->longjmp_ok)
    LongJmp(*(sc->goto_start), error_quit_jump);
}
