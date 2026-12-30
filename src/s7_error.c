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
#define LEVEN_MIN_LEN 2
#define LEVEN_MAX_LEN 23
static int32_t **original_distance;
static int32_t levenshtein(s7_scheme *sc, const char *s1, int32_t len1, const char *s2, int32_t len2);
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
s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);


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
	      if ((SHOW_EVAL_OPS) && (loc > 4)) {fprintf(stderr, "  about to pop_stack: \n"); }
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

/* Functions migrated from src/s7.c */
const char *make_type_name(s7_scheme *sc, const char *name, article_t article)
{
  s7_int i;
  const s7_int slen = safe_strlen(name);
  const s7_int len = slen + 8;
  if (len > sc->typnam_len)
    {
      if (sc->typnam) free(sc->typnam);
      sc->typnam = (char *)Malloc(len);
      sc->typnam_len = len;
    }
  if (article == indefinite_article)
    {
      i = 1;
      sc->typnam[0] = 'a';
      if ((name[0] == 'a') || (name[0] == 'e') || (name[0] == 'i') || (name[0] == 'o') || (name[0] == 'u'))
	sc->typnam[i++] = 'n';
      sc->typnam[i++] = ' ';
    }
  else i = 0;
  memcpy((void *)(sc->typnam + i), (const void *)name, slen);
  sc->typnam[i + slen] = '\0';
  return(sc->typnam);
}

const char *type_name_from_type(int32_t typ, article_t article)
{
  /* if the type enum never changed, this could just be an array lookup, but it doesn't matter -- this function isn't called much */
  const bool not_articled = (article == no_article);
  switch (typ)
    {
    case T_BACRO:           return((not_articled) ? "bacro"             : "a bacro");
    case T_BACRO_STAR:      return((not_articled) ? "bacro*"            : "a bacro*");
    case T_BOOLEAN:         return("boolean");
    case T_BYTE_VECTOR:     return((not_articled) ? "byte-vector"       : "a byte-vector");
    case T_CATCH:           return((not_articled) ? "catch"             : "a catch");
    case T_CHARACTER:       return((not_articled) ? "character"         : "a character");
    case T_CLOSURE:         return((not_articled) ? "function"          : "a function");
    case T_CLOSURE_STAR:    return((not_articled) ? "function*"         : "a function*");
    case T_COMPLEX:         return((not_articled) ? "complex-number"    : "a complex number");
    case T_EXACT_COMPLEX:   return((not_articled) ? "exact-complex-number" : "an exact complex number");
    case T_COMPLEX_VECTOR:  return((not_articled) ? "complex-vector"    : "a complex-vector");
    case T_CONTINUATION:    return((not_articled) ? "continuation"      : "a continuation");
    case T_COUNTER:         return((not_articled) ? "internal-counter"  : "an internal counter");
    case T_C_FUNCTION:      return((not_articled) ? "c-function"        : "a c-function");
    case T_C_FUNCTION_STAR: return((not_articled) ? "c-function*"       : "a c-function*");
    case T_C_MACRO:         return((not_articled) ? "c-macro"           : "a c-macro");
    case T_C_OBJECT:        return((not_articled) ? "c-object"          : "a c_object");
    case T_C_POINTER:       return((not_articled) ? "c-pointer"         : "a c-pointer");
    case T_C_RST_NO_REQ_FUNCTION: return((not_articled) ? "c-function"  : "a c-function");
    case T_DYNAMIC_WIND:    return((not_articled) ? "dynamic-wind"      : "a dynamic-wind");
    case T_EOF:             return((not_articled) ? "#<eof>"            : "the end-of-file object");
    case T_FLOAT_VECTOR:    return((not_articled) ? "float-vector"      : "a float-vector");
    case T_FREE:            return((not_articled) ? "free-cell"         : "a free cell");
    case T_GOTO:            return((not_articled) ? "goto"              : "a goto (from call-with-exit)");
    case T_HASH_TABLE:      return((not_articled) ? "hash-table"        : "a hash-table");
    case T_INPUT_PORT:      return((not_articled) ? "input-port"        : "an input port");
    case T_INTEGER:         return((not_articled) ? "integer"           : "an integer");
    case T_INT_VECTOR:      return((not_articled) ? "int-vector"        : "an int-vector");
    case T_ITERATOR:        return((not_articled) ? "iterator"          : "an iterator");
    case T_LET:             return((not_articled) ? "let"               : "a let");
    case T_MACRO:           return((not_articled) ? "macro"             : "a macro");
    case T_MACRO_STAR:      return((not_articled) ? "macro*"            : "a macro*");
    case T_NIL:             return("nil");
    case T_OUTPUT_PORT:     return((not_articled) ? "output-port"       : "an output port");
    case T_PAIR:            return((not_articled) ? "pair"              : "a pair");
    case T_RANDOM_STATE:    return((not_articled) ? "random-state"      : "a random-state");
    case T_RATIO:           return((not_articled) ? "ratio"             : "a ratio");
    case T_REAL:            return((not_articled) ? "real"              : "a real");
    case T_SLOT:            return((not_articled) ? "slot"              : "a slot (variable binding)");
    case T_STACK:           return((not_articled) ? "stack"             : "a stack");
    case T_STRING:          return((not_articled) ? "string"            : "a string");
    case T_SYMBOL:          return((not_articled) ? "symbol"            : "a symbol");
    case T_SYNTAX:          return((not_articled) ? "syntax"            : "syntactic");
    case T_UNDEFINED:       return((not_articled) ? "undefined"         : "an undefined object");
    case T_UNSPECIFIED:     return((not_articled) ? "#<unspecified>"    : "the unspecified object");
    case T_UNUSED:          return((not_articled) ? "#<unused>"         : "the unused object");
    case T_VECTOR:          return((not_articled) ? "vector"            : "a vector");
    }
  return(NULL);
}

s7_pointer find_let(s7_scheme *sc, s7_pointer obj)
{
  if ((S7_DEBUGGING) && (is_let(obj))) {fprintf(stderr, "let passed to find_let: %s\n", display(obj)); if (sc->stop_at_error) abort();}
  if (has_closure_let(obj)) return(closure_let(obj)); /* some of these are immutable -- they hold the parameter names */
  switch (type(obj))
    {
    case T_C_OBJECT:
      if (is_let(c_object_let(obj))) return(c_object_let(obj));
      return(sc->rootlet);
    case T_C_POINTER:
      if (is_let(c_pointer_info(obj))) return(c_pointer_info(obj));
      return(sc->rootlet);
    case T_C_MACRO: case T_C_FUNCTION_STAR: case T_C_FUNCTION: case T_C_RST_NO_REQ_FUNCTION:
      return(c_function_let(obj));
    }
  return(sc->nil);
}

s7_pointer s7_function_let(s7_scheme *sc, s7_pointer obj) {return(c_function_let(obj));}

s7_pointer find_method(s7_scheme *sc, s7_pointer let, s7_pointer symbol)
{
  s7_pointer slot;
  if (is_global(symbol)) /* this means the symbol has never been bound locally, so how can it be a method? */
    return(sc->undefined);
  slot = lookup_slot_from(symbol, let);
  if (slot != global_slot(symbol))
    return(slot_value(slot));
  return(sc->undefined);
}

s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol)
{
  if (!is_let(let)) let = find_let(sc, let);
  return(find_method(sc, let, symbol));
}

s7_pointer s7i_find_method_with_let(s7_scheme *sc, s7_pointer obj, s7_pointer method)
{
  return(find_method_with_let(sc, obj, method));
}

bool s7i_has_active_methods(s7_scheme *sc, s7_pointer obj)
{
  return(has_active_methods(sc, obj));
}

s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol)
{
  s7_pointer let = c_object_let(c_obj);
  return(find_method(sc, (is_let(let)) ? let : sc->rootlet, symbol));
}

const char *type_name(s7_scheme *sc, s7_pointer arg, article_t article)
{
  switch (type_unchecked(arg))
    {
    case T_C_OBJECT:    return(make_type_name(sc, string_value(c_object_scheme_name(sc, arg)), article));
    case T_INPUT_PORT:  return(make_type_name(sc, (is_file_port(arg)) ? "input file port" : ((is_string_port(arg)) ? "input string port" : "input port"), article));
    case T_OUTPUT_PORT: return(make_type_name(sc, (is_file_port(arg)) ? "output file port" : ((is_string_port(arg)) ? "output string port" : "output port"), article));
    case T_LET:
      if (has_active_methods(sc, arg))
	{
	  s7_pointer class_name = find_method(sc, arg, sc->class_name_symbol);
	  if (is_symbol(class_name))
	    return(make_type_name(sc, symbol_name(class_name), article));
	}
    default:
      {
	const char *str = type_name_from_type(type_unchecked(arg), article);
	if (str) return(str);
      }}
  return("messed up object");
}

s7_pointer object_type_name(s7_scheme *sc, s7_pointer obj) /* used only by the error handlers */
{
  uint8_t typ;
  if (has_active_methods(sc, obj))
    {
      s7_pointer func = find_method_with_let(sc, obj, sc->class_name_symbol);
      if (func != sc->undefined)
	return(s7_apply_function(sc, func, set_plist_1(sc, obj)));
      if (is_symbol(func))
	return(symbol_name_cell(func));
    }
  typ = type(obj);
  if (typ < NUM_TYPES)
    {
      if (typ == T_C_OBJECT) return(c_object_scheme_name(sc, obj));
      return(sc->type_names[typ]);
    }
  return(wrap_string(sc, "unknown type!", 13));
}

s7_pointer type_name_string(s7_scheme *sc, s7_pointer arg)
{
  if (type(arg) < NUM_TYPES)
    {
      s7_pointer p = sc->type_names[type(arg)]; /* these use indefinite_article */
      if (is_string(p)) return(p);
    }
  return(s7_make_string_wrapper(sc, type_name(sc, arg, indefinite_article)));
}

void sole_arg_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ)
{
  set_wlist_4(cdr(sc->sole_arg_wrong_type_info), caller, arg, object_type_name(sc, arg), typ);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->sole_arg_wrong_type_info);
}

void s7i_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_int arg_num, s7_pointer arg, s7_pointer typ)
{
  wrong_type_error_nr(sc, caller, arg_num, arg, typ);
}

void sole_arg_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ)
{
  set_wlist_4(cdr(sc->sole_arg_wrong_type_info), caller, arg, object_type_name(sc, arg), typ);
  error_nr(sc, sc->type_error_symbol, sc->sole_arg_wrong_type_info);
}

s7_pointer s7_type_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr)
{
  if (arg_n > 0)
    type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), arg_n, arg, wrap_string(sc, descr, safe_strlen(descr)));
  sole_arg_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), arg, wrap_string(sc, descr, safe_strlen(descr)));
  return(sc->type_error_symbol);
}

s7_pointer s7_wrong_type_arg_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr)
{
  if (arg_n > 0)
    wrong_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), arg_n, arg, wrap_string(sc, descr, safe_strlen(descr)));
  sole_arg_wrong_type_error_nr(sc, wrap_string(sc, caller, safe_strlen(caller)), arg, wrap_string(sc, descr, safe_strlen(descr)));
  return(sc->wrong_type_arg_symbol);
}

s7_pointer s7_wrong_type_error(s7_scheme *sc, s7_pointer caller, s7_int arg_n, s7_pointer arg, s7_pointer descr)
{
  if (arg_n > 0) wrong_type_error_nr(sc, caller, arg_n, arg, descr);
  sole_arg_wrong_type_error_nr(sc, caller, arg, descr);
  return(sc->wrong_type_arg_symbol); /* never happens */
}

no_return void sole_arg_out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr)
{
  set_wlist_3(cdr(sc->sole_arg_out_of_range_info), caller, arg, descr);
  error_nr(sc, sc->out_of_range_symbol, sc->sole_arg_out_of_range_info);
}

no_return void out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg_n, s7_pointer arg, s7_pointer descr)
{
  set_wlist_4(cdr(sc->out_of_range_info), caller, arg_n, arg, descr);
  error_nr(sc, sc->out_of_range_symbol, sc->out_of_range_info);
}

s7_pointer s7_out_of_range_error(s7_scheme *sc, const char *caller, s7_int arg_n, s7_pointer arg, const char *descr)
{
  if (arg_n > 0)
    {
      set_wlist_4(cdr(sc->out_of_range_info), wrap_string(sc, caller, safe_strlen(caller)),
		  wrap_integer(sc, arg_n), arg, wrap_string(sc, descr, safe_strlen(descr)));
      error_nr(sc, sc->out_of_range_symbol, sc->out_of_range_info);
    }
  set_wlist_3(cdr(sc->sole_arg_out_of_range_info), wrap_string(sc, caller, safe_strlen(caller)),
	      arg, wrap_string(sc, descr, safe_strlen(descr)));
  error_nr(sc, sc->out_of_range_symbol, sc->sole_arg_out_of_range_info);
  return(sc->out_of_range_symbol);
}

no_return void wrong_number_of_arguments_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer args)
{
  error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_2(sc, wrap_string(sc, errmsg, len), args));
}

s7_pointer s7_wrong_number_of_args_error(s7_scheme *sc, const char *caller, s7_pointer args)
{
  error_nr(sc, sc->wrong_number_of_args_symbol,
	   set_elist_2(sc, wrap_string(sc, caller, safe_strlen(caller)), args)); /* "caller" includes the format directives */
  return(sc->wrong_number_of_args_symbol);
}

void syntax_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer obj)
{
  error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, errmsg, len), obj));
}

no_return void syntax_error_with_caller_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer obj)
{
  error_nr(sc, sc->syntax_error_symbol, set_elist_3(sc, wrap_string(sc, errmsg, len), caller, obj));
}

no_return void syntax_error_with_caller2_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer caller, s7_pointer name, s7_pointer obj)
{
  error_nr(sc, sc->syntax_error_symbol, set_elist_4(sc, wrap_string(sc, errmsg, len), caller, name, obj));
}

static s7_pointer missing_method_class_name(s7_scheme *sc, s7_pointer obj)
{
  s7_pointer class_name = find_method(sc, obj, sc->class_name_symbol);
  if (is_symbol(class_name)) return(class_name);
  return(sc->is_openlet_symbol);
}

no_return void missing_method_error_nr(s7_scheme *sc, s7_pointer method, s7_pointer obj)
{
  error_nr(sc, sc->missing_method_symbol,
	   set_elist_4(sc, wrap_string(sc, "~S method is not defined in ~A ~A", 33), method,
		       (is_c_object(obj)) ? c_object_scheme_name(sc, obj) :
                         (((is_let(obj)) && (is_openlet(obj))) ? missing_method_class_name(sc, obj) :
                          s7_make_string_wrapper(sc, type_name(sc, obj, no_article))),
		       object_to_string_truncated(sc, obj)));
}

void immutable_object_error_nr(s7_scheme *sc, s7_pointer info) {error_nr(sc, sc->immutable_error_symbol, info);}


void init_leven(void)
{
  int32_t i, j;
  original_distance = (int32_t **)malloc((LEVEN_MAX_LEN + 1) * sizeof(int32_t *));
  for (i = 0; i <= LEVEN_MAX_LEN; i++) original_distance[i] = (int32_t *)calloc(LEVEN_MAX_LEN + 1, sizeof(int32_t));
  for (j = 0; j <= LEVEN_MAX_LEN; j++) original_distance[0][j] = j;
  for (i = 0; i <= LEVEN_MAX_LEN; i++) original_distance[i][0] = i;
}

static int32_t levenshtein(s7_scheme *sc, const char *s1, int32_t len1, const char *s2, int32_t len2)
{
  int32_t i, j;
  int32_t mx = (len1 > len2) ? len1 : len2;
  if ((mx > LEVEN_MAX_LEN) || (mx < LEVEN_MIN_LEN)) return(100);
  for (i = 0; i <= mx; i++)
    memcpy((void *)(sc->current_distance[i]), (void *)(original_distance[i]), mx * sizeof(int32_t)); /* TODO: (mx+1?) */
  for (i = 1; i <= len2; i++)
    for (j = 1; j <= len1; j++)
      {
	int32_t c1, c2, c3;
	c1 = sc->current_distance[i][j - 1] + 1;
	c2 = sc->current_distance[i - 1][j] + 1;
	c3 = sc->current_distance[i - 1][j - 1] + ((s2[i - 1] == s1[j - 1]) ? 0 : 1);
	if (c1 > c2) c1 = c2;
	if (c1 > c3) c1 = c3;
	sc->current_distance[i][j] = c1;
      }
  return(sc->current_distance[len2][len1]);
}

void unbound_variable_error_nr(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer err_code = NULL;
  if ((is_pair(current_code(sc))) && (s7_tree_memq(sc, sym, current_code(sc))))
    err_code = current_code(sc);
  else
    if ((is_pair(sc->code)) && (s7_tree_memq(sc, sym, sc->code)))
      err_code = sc->code;
#if WITH_HISTORY
  else
    {
      s7_pointer p;
      for (p = cdr(sc->cur_code); cdr(p) != sc->cur_code; p = cdr(p));
      if ((is_pair(car(p))) && (s7_tree_memq(sc, sym, car(p)))) err_code = car(p);
    }
#endif

  if (starlet_symbol_id(T_Sym(sym)) != sl_no_field)
    {
      if (err_code)
	error_nr(sc, sc->unbound_variable_symbol,
		 set_elist_4(sc, wrap_string(sc, "unbound variable ~S in ~S, perhaps you meant (*s7* '~S)?", 56), sym, err_code, sym));
      error_nr(sc, sc->unbound_variable_symbol,
	       set_elist_3(sc, wrap_string(sc, "unbound variable ~S, perhaps you meant (*s7* '~S)?", 50), sym, sym));
    }
  /* fprintf(stderr, "%s: %s in %s %" ld64 "\n", __func__, display(sym), (err_code) ? display(err_code) : "no code", (err_code && (has_location(err_code))) ? pair_line_number(err_code) : -1); */
  {
    const s7_int sym_len = symbol_name_length(sym);
    int32_t min_diff = (sym_len == 1) ? 0 : ((sym_len == 2) ? 2 : 3);
    if (min_diff > 0)
      {
	/* check let chain */
	const char *sym_name = symbol_name(sym);
	s7_pointer min_sym = NULL;
	for (s7_pointer let = sc->curlet; let; let = let_outlet(let))
	  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
	    {
	      const s7_pointer cur_sym = slot_symbol(slot);
	      if (s7_int_abs(sym_len - symbol_name_length(cur_sym)) < 2)
		{
		  int32_t diff = levenshtein(sc, sym_name, sym_len, symbol_name(cur_sym), symbol_name_length(cur_sym));
		  if (sym_name[0] != symbol_name(cur_sym)[0]) diff++;
		  if (diff < min_diff)
		    {
		      min_diff = diff;
		      min_sym = cur_sym;
		    }}}
	/* fprintf(stderr, "min_sym: %s, err_code: %s\n", (min_sym) ? display(min_sym) : "none", display(err_code)); */
	if ((!min_sym) && (err_code) && (is_pair(err_code)) &&
	    (sym == car(err_code)) && (sym_len < 24))     /* don't treat these as common variables */
	  {         /* perhaps also check that the suggested new name actually fits the rest of err_code!: "char -> caar (char #\a)" */
	    /* check main symbols, from t865.scm */
	    #define MAIN_NAMES_SIZE 443
	    static const char *main_names[MAIN_NAMES_SIZE] = {
      "<=", ">=", "do", "gc", "if", "or", "pi", "abs", "and", "ash", "car", "cdr", "cos", "eq?", "exp", "gcd",
        "lcm", "let", "log", "map", "s7-max", "s7-min", "nan", "not", "sin", "sym", "tan", "*s7*", "acos", "asin",
        "assq", "assv", "atan", "caar", "cadr", "case", "cdar", "cddr", "cond", "cons", "copy", "cosh", "else",
        "eqv?", "eval", "exit", "expt", "help", "let*", "let?", "list", "load", "memq", "memv", "nan?", "odd?",
        "read", "set!", "sinh", "sqrt", "tanh", "when", "abort", "acosh", "angle", "apply", "arity", "asinh",
        "assoc", "atanh", "bacro", "begin", "byte?", "caaar", "caadr", "cadar", "caddr", "catch", "cdaar",
        "cdadr", "cddar", "cdddr", "char?", "error", "even?", "fill!", "floor", "goto?", "index", "inlet",
        "list?", "macro", "null?", "owlet", "pair?", "quote", "real?", "s7-round", "sort!", "throw", "unlet",
        "write", "zero?", "append", "bacro*", "bignum", "caaaar", "caaadr", "caadar", "caaddr", "cadaar",
        "cadadr", "caddar", "cadddr", "cdaaar", "cdaadr", "cdadar", "cdaddr", "cddaar", "cddadr", "cdddar",
        "cddddr", "char<?", "char=?", "char>?", "curlet", "cutlet", "define", "equal?", "exact?", "float?",
        "format", "gensym", "getenv", "lambda", "length", "letrec", "logand", "logior", "lognot", "logxor",
        "macro*", "macro?", "member", "s7-modulo", "outlet", "random", "setter", "string", "sublet", "symbol",
        "system", "unless", "values", "varlet", "vector", "bignum?", "call/cc", "s7-ceiling", "char<=?",
        "char>=?", "complex", "define*", "display", "funclet", "gensym?", "iterate", "lambda*", "let-ref",
        "letrec*", "logbit?", "newline", "number?", "openlet", "provide", "require", "reverse", "rootlet",
        "string?", "symbol?", "syntax?", "type-of", "unquote", "vector?", "boolean?", "complex?", "coverlet",
        "defined?", "dilambda", "for-each", "funclet?", "inexact?", "integer?", "keyword?", "let-set!",
        "list-ref", "openlet?", "quotient", "reverse!", "set-car!", "set-cdr!", "string<?", "string=?",
        "string>?", "s7-truncate", "with-let", "aritable?", "c-object?", "c-pointer", "constant?", "dilambda?",
        "hash-code", "imag-part", "infinite?", "iterator?", "let->list",
        "list-set!", "list-tail", "magnitude", "make-hook", "make-list", "negative?", "numerator", "peek-char",
        "port-file", "positive?", "provided?", "rational?", "read-byte", "read-char", "read-line", "real-part",
        "remainder", "sequence?", "signature", "string<=?", "string>=?", "substring", "subvector",
        "*function*", "c-pointer?", "directory?", "file-mtime", "hash-table",
        "immutable!", "immutable?", "int-vector", "make-polar", "procedure?", "profile-in", "quasiquote",
        "stacktrace", "string-ref", "subvector?", "tree-count", "tree-memq?", "undefined?", "vector-ref", "write-byte",
        "write-char", "byte-vector", "char-ready?", "char-upcase", "cond-expand", "delete-file", "denominator",
        "eof-object?", "equivalent?", "eval-string", "hash-table?", "input-port?", "int-vector?",
        "list-values", "macroexpand", "make-string", "make-vector", "nan-payload", "object->let",
        "port-string", "rationalize", "read-string", "reader-cond", "string-copy", "string-set!",
        "tree-leaves", "vector-rank", "vector-set!",
        "with-baffle", "apply-values", "byte-vector?", "c-object-let", "define-bacro", "define-macro",
        "dynamic-wind", "file-exists?", "float-vector", "list->string", "list->vector", "output-port?",
        "port-closed?", "proper-list?", "random-state", "string->list",
        "string-fill!", "symbol-table", "tree-cyclic?", "tree-member?", "unspecified?", "vector->list", "vector-fill!",
        "vector-typer", "write-string", "c-object-type", "char->integer", "char-downcase", "char-numeric?",
        "char-position", "continuation?", "define-bacro*", "define-macro*", "documentation", "float-vector?",
        "integer->char", "make-iterator", "pair-filename", "port-filename", "port-position", "random-state?",
        "string-append", "string-length", "symbol->value", "tree-set-memq", "vector-append",
        "vector-length", "c-pointer-info", "c-pointer-type", "call-with-exit", "complex-vector",
        "dynamic-unwind", "emergency-exit", "exact->inexact", "hash-table-ref", "hook-functions",
        "inexact->exact", "int-vector-ref", "integer-length", "number->string", "object->string",
        "string->number", "string->symbol", "symbol->string", "byte-vector-ref", "c-pointer->list",
        "c-pointer-weak1", "c-pointer-weak2", "complex-vector?", "define-constant", "directory->list",
        "int-vector-set!", "keyword->symbol", "let-temporarily", "make-int-vector", "open-input-file",
        "string->keyword", "string-position", "symbol->keyword", "weak-hash-table",
        "byte-vector-set!", "call-with-values", "char-alphabetic?", "char-upper-case?", "char-whitespace?",
        "close-input-port", "cyclic-sequences", "define-expansion", "float-vector-ref", "iterator-at-end?",
        "make-byte-vector", "make-rectangular", "open-output-file", "pair-line-number", "port-line-number",
        "procedure-source", "subvector-vector", "vector-dimension", "weak-hash-table?", "close-output-port",
        "define-expansion*", "float-vector-set!", "flush-output-port", "get-output-string",
        "iterator-sequence", "make-float-vector", "open-input-string", "procedure-arglist",
        "vector-dimensions", "complex-vector-ref", "current-error-port", "current-input-port",
        "hash-table-entries", "open-output-string", "random-state->list", "s7-hash-table-set!",
        "s7-make-hash-table", "substring-uncopied", "subvector-position", "byte-vector->string",
        "complex-vector-set!", "current-output-port", "make-complex-vector", "multiple-value-bind",
        "open-input-function", "string->byte-vector", "with-output-to-file", "call-with-input-file",
        "hash-table-key-typer", "integer-decode-float", "make-weak-hash-table", "open-output-function",
        "symbol-initial-value", "with-input-from-file", "call-with-output-file", "symbol->dynamic-value",
        "with-output-to-string", "call-with-input-string", "hash-table-value-typer", "set-current-error-port",
        "set-current-input-port", "with-input-from-string", "call-with-output-string",
        "set-current-output-port"
      };

	    static const int32_t main_names_index[LEVEN_MAX_LEN] = {0, 7, 27, 62, 103, 156, 184, 206, 243, 265, 296, 321, 344, 361,
							 378, 397, 407, 417, 425, 432, 435, 440, 442}; /* 443==NULL, 7858 - 3576 bytes */
	    const int32_t start = main_names_index[sym_len - 2], end = main_names_index[sym_len - 1];
#if 0
	    { /* if above list changed, this might help: */
	      const char *starts[22] = {"<=", "cos", "acos", "error", "define", "letrec*", "quotient", "substring",
					"int-vector", "object->let", "float-vector", "string-append",
					"hook-functions", "c-pointer-weak2", "iterator-at-end?", "open-input-string",
					"open-output-string", "string->byte-vector", "with-input-from-file",
					"with-output-to-string", "set-current-error-port", "set-current-output-port"};
	      fprintf(stderr, "starts[22] = {");
	      for (int32_t i = 0; i < 22; i++)
		for (int32_t j = 0; j < MAIN_NAMES_SIZE; j++)
		  if (strcmp(main_names[j], starts[i]) == 0)
		    {
		      fprintf(stderr, "%d, ", j);
		      break;
		    }}
	    for (int32_t i = 0; i < LEVEN_MAX_LEN; i++) fprintf(stderr, "%s\n", main_names[main_names_index[i]]);
#endif
	    for (int32_t i = start; i < end; i++)
	      {
		/* main_names has only 430 entries but main_names_index is sized
		   for 443, so the length-20..23 buckets run into trailing NULL
		   slots; skip NULLs to avoid dereferencing them in levenshtein. */
		if (main_names[i] == NULL) continue;
		int32_t diff = levenshtein(sc, sym_name, sym_len, main_names[i], sym_len) + 1; /* perhaps same but i+/-1 as well */
		if (sym_name[0] != main_names[i][0]) diff++;
		if (diff < min_diff)
		  {
		    min_diff = diff;
		    min_sym = make_symbol(sc, main_names[i], sym_len);
		  }}}
	if (min_sym)
	  {
	    if (err_code)
	      error_nr(sc, sc->unbound_variable_symbol, set_elist_4(sc, wrap_string(sc, "unbound variable ~S in ~S, perhaps ~S?", 38), sym, err_code, min_sym));
	    error_nr(sc, sc->unbound_variable_symbol, set_elist_3(sc, wrap_string(sc, "unbound variable ~S, perhaps ~S?", 32), sym, min_sym));
	  }}}

  if (err_code) /* these cases look ok */
    error_nr(sc, sc->unbound_variable_symbol, set_elist_3(sc, wrap_string(sc, "unbound variable ~S in ~S", 25), sym, err_code));
  if ((symbol_name(sym)[symbol_name_length(sym) - 1] == ',') &&
      (lookup_unexamined(sc, make_symbol(sc, symbol_name(sym), symbol_name_length(sym) - 1))))
    error_nr(sc, sc->unbound_variable_symbol, set_elist_2(sc, wrap_string(sc, "unbound variable ~S (perhaps a stray comma?)", 44), sym));
  error_nr(sc, sc->unbound_variable_symbol, set_elist_2(sc, wrap_string(sc, "unbound variable ~S", 19), sym));
}
