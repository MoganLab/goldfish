/* s7_iterator_core.c - extracted from s7.c

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_gc.h"
#if S7_DEBUGGING
s7_pointer make_mutable_integer_1(s7_scheme *sc, s7_int n, const char *func, int line);
#define iter_make_mutable_int(sc, n) make_mutable_integer_1(sc, n, __func__, __LINE__)
#else
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
#define iter_make_mutable_int(sc, n) make_mutable_integer(sc, n)
#endif
#define make_mutable_real(Sc, N) s7_make_mutable_real(Sc, N)
#include "s7_internal_helpers.h"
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
#include "s7_iterator_core.h"

s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
s7_pointer sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ);
s7_pointer make_mutable_complex(s7_scheme *sc, s7_double a, s7_double b);

static s7_pointer titr_let(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line);
static s7_pointer titr_pair(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line);
static s7_pointer titr_hash(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line);
static s7_pointer titr_len(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line);
static s7_pointer titr_pos(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line);
static s7_pointer iterator_finished(s7_scheme *sc, s7_pointer iterator);
static s7_pointer let_iterate_uncarried(s7_scheme *sc, s7_pointer iterator);
static s7_pointer let_iterate_carried(s7_scheme *sc, s7_pointer iterator);
static s7_pointer hash_entry_to_cons(s7_scheme *sc, hash_entry_t *entry, s7_pointer p);
static s7_pointer byte_vector_iterate(s7_scheme *sc, s7_pointer iter);
static s7_pointer float_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter);
static s7_pointer float_vector_iterate_carried(s7_scheme *sc, s7_pointer iter);
static s7_pointer complex_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter);
static s7_pointer complex_vector_iterate_carried(s7_scheme *sc, s7_pointer iter);
static s7_pointer int_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter);
static s7_pointer int_vector_iterate_carried(s7_scheme *sc, s7_pointer iter);
static s7_pointer vector_iterate(s7_scheme *sc, s7_pointer iter);
static s7_pointer closure_iterate(s7_scheme *sc, s7_pointer iter);
static s7_pointer c_object_iterate(s7_scheme *sc, s7_pointer iter);
static s7_pointer pair_iterate(s7_scheme *sc, s7_pointer iter);
static s7_pointer pair_iterate_1(s7_scheme *sc, s7_pointer iter);
static s7_pointer find_make_iterator_method(s7_scheme *sc, s7_pointer let, s7_pointer iter);
static bool is_iterable_closure(s7_scheme *sc, s7_pointer x);

/* -------------------------------- iterators -------------------------------- */
#if S7_DEBUGGING
static s7_pointer titr_let(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line)
{
  if (!is_let(iterator_sequence(iter)))
    {
      fprintf(stderr, "%s%s[%d]: let iterator sequence is %s%s\n",
	      bold_text, func, line, checked_type_name(sc, type_unchecked(iterator_sequence(iter))), unbold_text);
      if (sc->stop_at_error) abort();
    }
  return(iter);
}

static s7_pointer titr_pair(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line)
{
  if (!is_pair(iterator_sequence(iter)))
    {
      fprintf(stderr, "%s%s[%d]: pair iterator sequence is %s%s\n",
	      bold_text, func, line, checked_type_name(sc, type_unchecked(iterator_sequence(iter))), unbold_text);
      if (sc->stop_at_error) abort();
    }
  return(iter);
}

static s7_pointer titr_hash(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line)
{
  if (!is_hash_table(iterator_sequence(iter)))
    {
      fprintf(stderr, "%s%s[%d]: hash iterator sequence is %s%s\n",
	      bold_text, func, line, checked_type_name(sc, type_unchecked(iterator_sequence(iter))), unbold_text);
      if (sc->stop_at_error) abort();
    }
  return(iter);
}

static s7_pointer titr_len(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line)
{
  if ((is_hash_table(iterator_sequence(iter))) || (is_pair(iterator_sequence(iter))))
    {
      fprintf(stderr, "%s%s[%d]: iterator length sequence is %s%s\n",
	      bold_text, func, line, checked_type_name(sc, type_unchecked(iterator_sequence(iter))), unbold_text);
      if (sc->stop_at_error) abort();
    }
  return(iter);
}

static s7_pointer titr_pos(s7_scheme *sc, s7_pointer iter, const char *func, int32_t line)
{
  if (((is_let(iterator_sequence(iter))) && (iterator_sequence(iter) != sc->rootlet) && (iterator_sequence(iter) != sc->starlet)) ||
      (is_pair(iterator_sequence(iter))))
    {
      fprintf(stderr, "%s%s[%d]: iterator-position sequence is %s%s\n",
	      bold_text, func, line, checked_type_name(sc, type_unchecked(iterator_sequence(iter))), unbold_text);
      if (sc->stop_at_error) abort();
    }
  return(iter);
}
#endif


/* -------------------------------- iterator? -------------------------------- */

bool is_iterator_b_7p(s7_scheme *sc, s7_pointer obj) {return(g_is_iterator(sc, set_plist_1(sc, obj)) != sc->F);}


s7_pointer iterator_copy(s7_scheme *sc, s7_pointer old_iter)
{
  s7_pointer iter;
  new_cell(sc, iter, T_ITERATOR | T_SAFE_PROCEDURE);
  memcpy((void *)iter, (void *)old_iter, sizeof(s7_cell)); /* picks up ITER_OK I hope */
  return(iter);
}

static s7_pointer iterator_finished(s7_scheme *sc, s7_pointer iterator) {return(sc->iterator_at_end_value);}

s7_pointer iterator_quit(s7_scheme *sc, s7_pointer iterator)
{
  iterator_next(iterator) = iterator_finished;
  clear_iter_ok(iterator);
  return(sc->iterator_at_end_value);
}

static s7_pointer let_iterate_uncarried(s7_scheme *sc, s7_pointer iterator)
{
  s7_pointer slot = let_iterator_slot(iterator);
  if (!is_not_slot_end(slot))
    return(iterator_quit(sc, iterator));
  let_iterator_set_slot(iterator, next_slot(slot));
  return(cons(sc, slot_symbol(slot), slot_value(slot)));
}

static s7_pointer let_iterate_carried(s7_scheme *sc, s7_pointer iterator)
{
  s7_pointer result, slot = let_iterator_slot(iterator);
  if (!is_not_slot_end(slot))
    return(iterator_quit(sc, iterator));
  let_iterator_set_slot(iterator, next_slot(slot));
  result = iterator_carrier(iterator);
  set_car(result, slot_symbol(slot));
  set_cdr(result, slot_value(slot));
  return(result);
}

static s7_pointer hash_entry_to_cons(s7_scheme *sc, hash_entry_t *entry, s7_pointer p)
{
  if (!p)
    return(cons(sc, hash_entry_key(entry), hash_entry_value(entry)));
  set_car(p, hash_entry_key(entry));
  set_cdr(p, hash_entry_value(entry));
  return(p);
}

s7_pointer hash_table_iterate(s7_scheme *sc, s7_pointer iterator)
{
  s7_pointer table;
  hash_entry_t **elements;
  hash_entry_t *lst = hash_iterator_entry(iterator);

  if (lst)
    {
      hash_iterator_entry(iterator) = hash_entry_next(lst);
      return(hash_entry_to_cons(sc, lst, iterator_carrier(iterator)));
    }
  table = iterator_sequence(iterator); /* using iterator_length and hash_table_entries here was slightly slower */
  elements = hash_table_elements(table);
  for (s7_int len = (s7_int)hash_table_size(table), loc = iterator_position(iterator) + 1; loc < len;  loc++)
    {
      hash_entry_t *x = elements[loc];
      if (x)
	{
	  iterator_position(iterator) = loc;
	  hash_iterator_entry(iterator) = hash_entry_next(x);
	  return(hash_entry_to_cons(sc, x, iterator_carrier(iterator)));
	}}
  if (is_weak_hash_table(table))
    {
      clear_weak_hash_iterator(iterator);
      weak_hash_iters(table)--;
    }
  return(iterator_quit(sc, iterator));
}

s7_pointer string_iterate(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(chars[(uint8_t)(string_value(iterator_sequence(iter))[iterator_position(iter)++])]);
  return(iterator_quit(sc, iter));
}

static s7_pointer byte_vector_iterate(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(small_int(byte_vector(iterator_sequence(iter), iterator_position(iter)++)));
  return(iterator_quit(sc, iter));
}

static s7_pointer float_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(make_real(sc, float_vector(iterator_sequence(iter), iterator_position(iter)++)));
  return(iterator_quit(sc, iter));
}

static s7_pointer float_vector_iterate_carried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    {
      set_real(iterator_carrier(iter), float_vector(iterator_sequence(iter), iterator_position(iter)++));
      return(iterator_carrier(iter));
    }
  clear_mutable_number(iterator_carrier(iter));
  return(iterator_quit(sc, iter));
}

static s7_pointer complex_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(c_complex_to_s7(sc, complex_vector(iterator_sequence(iter), iterator_position(iter)++)));
  return(iterator_quit(sc, iter));
}

static s7_pointer complex_vector_iterate_carried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    {
#if WITH_CLANG_PP
      return(c_complex_to_s7(sc, complex_vector(iterator_sequence(iter), iterator_position(iter)++)));
#else
      set_a_bi(iterator_carrier(iter), complex_vector(iterator_sequence(iter), iterator_position(iter)++));
      return(iterator_carrier(iter));
#endif
    }
  clear_mutable_number(iterator_carrier(iter));
  return(iterator_quit(sc, iter));
}

static s7_pointer int_vector_iterate_uncarried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(make_integer(sc, int_vector(iterator_sequence(iter), iterator_position(iter)++)));
  return(iterator_quit(sc, iter));
}

static s7_pointer int_vector_iterate_carried(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    {
      set_integer(iterator_carrier(iter), int_vector(iterator_sequence(iter), iterator_position(iter)++));
      return(iterator_carrier(iter));
    }
  clear_mutable_integer(iterator_carrier(iter));
  return(iterator_quit(sc, iter));
}

static s7_pointer vector_iterate(s7_scheme *sc, s7_pointer iter)
{
  if (iterator_position(iter) < iterator_length(iter))
    return(vector_element(iterator_sequence(iter), iterator_position(iter)++));
  return(iterator_quit(sc, iter));
}

static s7_pointer closure_iterate(s7_scheme *sc, s7_pointer iter)
{
  /* this can be confusing: below a hash-table is the "function", and a function is the "iterator" only because with-let exports +iterator+=#t -> infinite loop!
       (with-let
         (let ((+iterator+ #t))
           (lambda () #<eof>))    ; this works because a function has an associated let??  with-let first arg should be a let.
         (for-each
          (make-hash-table)       ; (hash-table) -- ((hash-table) ()) is #f (not an error)
             ;(vector 1)          ; error: vector-ref second argument, (), is nil but should be an integer
             ;(vector)            ; error: for-each first argument #() called with 1 argument?
             ;(list)              ; for-each first argument, (), is nil but should be a procedure or something applicable
          (lambda args args)      ; function as iterator because local +iterator+ above is #t, never returns #<eof> (always () because iterator func takes no args)
             ;(lambda (asd) ())   ; error: make-iterator argument, #<lambda (asd)>, is a function but should be a thunk
          ))
   * similarly:
       (with-let
         (let ((+documentation+ "hiho")) (curlet))
         (define (f) 1)                         ; (define (f) "a string" 1) would return doc as "a string"
         (display (documentation f)) (newline)) ; "hiho" -- should we block +documentation+ in with-let?
   */
  s7_pointer result = s7_call(sc, iterator_sequence(iter), sc->nil);
  /* this can't use s7_apply_function -- we need to catch the error handler's longjmp here */
  if (result == sc->iterator_at_end_value)
    {
      iterator_next(iter) = iterator_finished;
      clear_iter_ok(iter);
    }
  return(result);
}

static s7_pointer c_object_iterate(s7_scheme *sc, s7_pointer iter)
{
  s7_pointer result, p, cur;
  if (iterator_position(iter) >= iterator_length(iter))
    return(iterator_quit(sc, iter));
  p = iterator_sequence(iter);
  cur = iterator_carrier(iter);
  set_car(cur, p);
  set_car(cdr(cur), wrap_integer(sc, iterator_position(iter))); /* was make_integer 7-May-25, c_object_ref->c_object_getter is c_function in scheme? */
  result = (*(c_object_ref(sc, p)))(sc, cur);
  iterator_position(iter)++;
  if (result == sc->iterator_at_end_value)
    {
      iterator_next(iter) = iterator_finished;
      clear_iter_ok(iter);
    }
  return(result);
}

static s7_pointer pair_iterate(s7_scheme *sc, s7_pointer iter)
{
  s7_pointer result;
  if (!is_pair(iterator_current(iter))) return(iterator_quit(sc, iter));
  result = car(iterator_current(iter));
  iterator_current(iter) = cdr(iterator_current(iter));
  if (iterator_current(iter) == pair_iterator_slow(iter))
    iterator_current(iter) = sc->nil;
  iterator_next(iter) = pair_iterate_1;
  return(result);
}

static s7_pointer pair_iterate_1(s7_scheme *sc, s7_pointer iter)
{
  s7_pointer result;
  if (!is_pair(iterator_current(iter))) return(iterator_quit(sc, iter));
  result = car(iterator_current(iter));
  iterator_current(iter) = cdr(iterator_current(iter));
  if (iterator_current(iter) == pair_iterator_slow(iter))
    iterator_current(iter) = sc->nil;
  else pair_iterator_set_slow(iter, cdr(pair_iterator_slow(iter)));
  iterator_next(iter) = pair_iterate;
  return(result);
}

static s7_pointer find_make_iterator_method(s7_scheme *sc, s7_pointer let, s7_pointer iter)
{
  s7_pointer func;
  if ((has_active_methods(sc, let)) &&
      ((func = find_method_with_let(sc, let, sc->make_iterator_symbol)) != sc->undefined))
    {
      s7_pointer it;
      gc_protect_via_stack(sc, iter);
      it = s7_apply_function(sc, func, set_plist_1(sc, let));
      unstack_gc_protect(sc);
      if (!is_iterator(it))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_2(sc, wrap_string(sc, "make-iterator method must return an iterator: ~S", 48), it));
      return(it);
    }
  return(NULL);
}


/* -------------------------------- make-iterator -------------------------------- */
static bool is_iterable_closure(s7_scheme *sc, s7_pointer x)
{
  s7_pointer iter;
  if (!is_thunk(sc, x))
    sole_arg_wrong_type_error_nr(sc, sc->make_iterator_symbol, x, a_thunk_string);
  iter = funclet_entry(sc, x, sc->local_iterator_symbol);
  return((iter) && (iter != sc->F));
}

s7_pointer starlet_make_iterator(s7_scheme *sc, s7_pointer iter);
s7_int c_object_length_to_int(s7_scheme *sc, s7_pointer obj);

s7_pointer s7_make_iterator(s7_scheme *sc, s7_pointer seq)
{
  s7_pointer iter;
  new_cell(sc, iter, T_ITERATOR | T_SAFE_PROCEDURE | T_ITER_OK);
  iterator_sequence(iter) = seq;
  if (is_pair(seq)) /* by far the most common case */
    {
      iterator_current(iter) = seq;
      iterator_next(iter) = pair_iterate;
      pair_iterator_set_slow(iter, seq);
      return(iter);
    }
  iterator_carrier(iter) = NULL;
  if (!is_let(seq))
    iterator_position(iter) = 0;

  switch (type(seq))
    {
    case T_LET:
      if (seq == sc->rootlet)
	{
	  let_iterator_set_slot(iter, sc->rootlet_slots);
	  iterator_next(iter) = let_iterate_uncarried;
	  return(iter);
	}
      if (seq == sc->starlet)
	return(starlet_make_iterator(sc, iter));
      {
	s7_pointer func = find_make_iterator_method(sc, seq, iter);
	if (func) return(func);
      }
      let_iterator_set_slot(iter, let_slots(seq));
      iterator_next(iter) = let_iterate_uncarried;
      break;

    case T_HASH_TABLE:
      hash_iterator_entry(iter) = NULL;
      iterator_position(iter) = -1;
      iterator_next(iter) = hash_table_iterate;
      if (is_weak_hash_table(seq))
	{
	  set_weak_hash_iterator(iter);
	  weak_hash_iters(seq)++;
	  add_weak_hash_iterator(sc, iter);
	}
      break;

    case T_STRING:
      iterator_length(iter) = string_length(seq);
      iterator_next(iter) = string_iterate;
      break;

    case T_BYTE_VECTOR:
      iterator_length(iter) = byte_vector_length(seq);
      iterator_next(iter) = byte_vector_iterate;
      break;

    case T_VECTOR:
      iterator_length(iter) = vector_length(seq);
      iterator_next(iter) = vector_iterate;
      break;

    case T_INT_VECTOR:
      iterator_length(iter) = vector_length(seq);
      iterator_next(iter) = int_vector_iterate_uncarried;
      break;

    case T_FLOAT_VECTOR:
      iterator_length(iter) = vector_length(seq);
      iterator_next(iter) = float_vector_iterate_uncarried;
      break;

    case T_COMPLEX_VECTOR:
      iterator_length(iter) = vector_length(seq);
      iterator_next(iter) = complex_vector_iterate_uncarried;
      break;

    case T_NIL: /* (make-iterator #()) -> #<iterator: vector>, so I guess () should also work */
      iterator_length(iter) = 0;
      iterator_next(iter) = iterator_finished;
      clear_iter_ok(iter);
      break;

    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (is_iterable_closure(sc, seq))
	{
	  iterator_carrier(iter) = list_1_unchecked(sc, int_zero);
	  set_has_carrier(iter);
	  iterator_next(iter) = closure_iterate;
	  iterator_length(iter) = (has_active_methods(sc, seq)) ? closure_length(sc, seq) : S7_INT64_MAX;
	}
      else
	sole_arg_wrong_type_error_nr(sc, sc->make_iterator_symbol, seq,
				     wrap_string(sc, "a function or macro with a '+iterator+ local that is not #f", 59));
      break;

    case T_C_OBJECT:
      iterator_length(iter) = c_object_length_to_int(sc, seq);
      {
	s7_pointer func = find_make_iterator_method(sc, seq, iter);
	if (func) return(func);
      }
      iterator_carrier(iter) = list_2_unchecked(sc, seq, int_zero); /* if not unchecked, gc protect iter */
      set_has_carrier(iter);
      iterator_next(iter) = c_object_iterate;
      break;

    default:
      sole_arg_wrong_type_error_nr(sc, sc->make_iterator_symbol, seq, a_sequence_string);
    }
  return(iter);
}

s7_pointer g_make_iterator(s7_scheme *sc, s7_pointer args)
{

  /* we need to call s7_make_iterator before fixing up the optional second arg in case let->method */
  const s7_pointer seq = car(args);
  const s7_pointer carrier = (is_pair(cdr(args))) ? cadr(args) : NULL;
  s7_pointer iter = s7_make_iterator(sc, seq);

  if (carrier)
    {
      /* no carrier needed if seq is t_vector, byte_vector, string, c-object, nil or list, else cons for hash/let,
       *   mutable int|float|complex if int|byte|float|complex-vector, but scheme code can't create a mutable number, so use #t as carrier arg.
       */
      if (carrier == sc->T)  /* #t = conjure up an appropriate carrier */
	{
	  switch (type(seq)) /* all types that have carriers use iterator_carrier */
	    {
	    case T_INT_VECTOR:
	      iterator_carrier(iter) = iter_make_mutable_int(sc, 0);
	      iterator_next(iter) = int_vector_iterate_carried;
	      break;
	    case T_FLOAT_VECTOR:
	      iterator_carrier(iter) = make_mutable_real(sc, 0.0);
	      iterator_next(iter) = float_vector_iterate_carried;
	      break;
	    case T_COMPLEX_VECTOR:
	      iterator_carrier(iter) = make_mutable_complex(sc, 0.0, 0.0);
	      iterator_next(iter) = complex_vector_iterate_carried;
	      break;
	    case T_HASH_TABLE:
	      iterator_carrier(iter) = cons(sc, sc->F, sc->F);
	      break;
	    case T_LET:
	      iterator_carrier(iter) = cons(sc, sc->F, sc->F);
	      if (seq != sc->starlet)
		{
		  s7_pointer func = find_make_iterator_method(sc, seq, iter); /* (iterate (make-iterator (mock-string #\h #\i) #t)) */
		  if (func) iter = func; /* should this free the previous iterator? */
		  if (iterator_next(iter) == let_iterate_uncarried)
		    iterator_next(iter) = let_iterate_carried;
		  else
		    if (!iterator_carrier(iter))
		      return(iter); /* don't set has_carrier because GC will segfault upon gc_mark(iterator_carrier(iter)) */
		}
	      break;
	    default:
	      return(iter);
	    }
	  set_has_carrier(iter);
	}
      else
	{
	  if (!is_pair(carrier))
	    sole_arg_wrong_type_error_nr(sc, sc->make_iterator_symbol, carrier, sc->type_names[T_PAIR]);
	  if (is_immutable_pair(carrier))
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->make_iterator_symbol, carrier));
	  if ((!is_hash_table(seq)) && (!is_let(seq)))
	    error_nr(sc, sc->wrong_type_arg_symbol,
		     set_elist_4(sc, wrap_string(sc, "make-iterator carrier argument ~S is a pair, but ~S is ~S, not a hash-table or let", 79),
				 carrier, seq, object_type_name(sc, seq)));
	  if (seq != sc->rootlet)
	    {
	      iterator_carrier(iter) = carrier;
	      if ((is_let(seq)) && (seq != sc->starlet))
		{
		  s7_pointer func = find_make_iterator_method(sc, seq, iter); /* mock-hash-table for example */
		  if (func) iter = func;                                         /*   (iterate (make-iterator (mock-hash-table 'b 2) (list #f))) */
		  if (iterator_next(iter) == let_iterate_uncarried)
		    iterator_next(iter) = let_iterate_carried;
		  else
		    if (!iterator_carrier(iter))
		      return(iter); /* don't set has_carrier because GC will segfault upon gc_mark(iterator_carrier(iter)) */
		}
	      set_has_carrier(iter);
	    }}}
  return(iter);
}


/* -------------------------------- iterate -------------------------------- */
s7_pointer g_iterate(s7_scheme *sc, s7_pointer args)
{
  s7_pointer iter = car(args);
  if (!is_iterator(iter))
    return(sole_arg_method_or_bust(sc, iter, sc->iterate_symbol, args, sc->type_names[T_ITERATOR]));
  return((iterator_next(iter))(sc, iter));
}

s7_pointer iterate_p_p(s7_scheme *sc, s7_pointer iter)
{
  if (!is_iterator(iter))
    return(method_or_bust_p(sc, iter, sc->iterate_symbol, sc->type_names[T_ITERATOR]));
  return((iterator_next(iter))(sc, iter));
}

s7_pointer s7_iterate(s7_scheme *sc, s7_pointer obj) {return((iterator_next(obj))(sc, obj));}

bool op_implicit_iterate(s7_scheme *sc)
{
  s7_pointer iter = lookup_checked(sc, car(sc->code));
  if (!is_iterator(iter)) {sc->last_function = iter; return(false);}
  sc->value = (iterator_next(iter))(sc, iter);
  return(true);
}


/* -------------------------------- iterator-at-end? -------------------------------- */

bool iterator_is_at_end_b_7p(s7_scheme *sc, s7_pointer obj)
{
  if (!is_iterator(obj))
    sole_arg_wrong_type_error_nr(sc, sc->iterator_is_at_end_symbol, obj, sc->type_names[T_ITERATOR]);
  return(!iter_ok(obj));
}

/* -------------------------------- iterator-sequence -------------------------------- */

/* iterator-length and iterator-position run up against the function iterator */
