#include "s7_internal.h"
#include "s7_macro_ops.h"
#include "s7_object_sequence.h"
#include "s7_scheme_let.h"
#include "s7_optimizer_internal.h"
#include "s7_error.h"
#include "s7_gc.h"
#include "s7_vector_core.h"
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))
#define set_stack_top_op(Sc, Op)     Sc->stack_end[-1] = (s7_pointer)(opcode_t)(Op)
#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)
#define gc_protect_2_via_stack(Sc, X, Y) do {gc_protect_via_stack(Sc, X); set_gc_protected2(Sc, Y);} while (0)
#define lookup_global(Sc, Sym) ((is_defined_global(Sym)) ? global_value(Sym) : lookup_checked(Sc, Sym))
s7_pointer complex_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value);
s7_pointer setter_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer let);
#define set_gc_protected2(Sc, Val) set_stack_protected2(Sc, Val, OP_GC_PROTECT)



/* Functions migrated from src/s7.c */
void op_finish_expansion(s7_scheme *sc)
{
  /* after the expander has finished, if a list was returned, we need to add some annotations.
   *   if the expander returned (values), the list-in-progress vanishes! (This mimics map and *#readers*).
   */
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: op: %s, value: %s\n", __func__, __LINE__, op_names[stack_top_op(sc)], display_truncated(sc->value));
  if (sc->value == sc->no_value)
    {
      if (stack_top_op(sc) != OP_LOAD_RETURN_IF_EOF) /* latter op if empty expansion at top-level */
	{
	  if (stack_top_op(sc) != OP_READ_LIST)      /* OP_EVAL_STRING: (eval-string "(reader-cond...)") where reader-cond returns (values) */
	    sc->value = sc->F;                       /* (eval-string "") -> #f, was nil_string for awhile */
	  else set_stack_top_op(sc, OP_READ_NEXT);
	  /* OP_READ_DONE: (eval-string (object->string (with-input-from-string "(reader-cond ((provided? 'surreals) 123))" read))) */
	}}
  else
    if (is_pair(sc->value))
      sc->value = copy_body(sc, sc->value);
}

s7_pointer fx_with_let_s(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer code = cdr(arg);
  s7_pointer let = lookup_checked(sc, car(code));
  const s7_pointer sym = cadr(code);
  s7_pointer val;
  if (!is_let(let))
    {
      let = find_let(sc, let);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if ((!is_let(new_let)) || (new_let == sc->rootlet))
	    find_let_error_nr(sc, sc->with_let_symbol, let, new_let, 1, set_mlist_1(sc, let));
	  let = new_let;
	}}
  /* let here if mock-hash can be (for example) (inlet 'value (hash-table 'b 2) 'mock-type mock-hash-table?)
   *   mock-hash has let-ref-fallback which calls (#_hash-table-ref (env 'value) sym) -> (env 'value) is a hash-table, so returns #f (missing-key-value?) if not in table
   *   we go directly to this function in check_with_let to avoid this ambiguity
   */
  val = let_ref(sc, let, sym); /* (with-let env s) -> (let-ref env s), "s" unevalled */
  if (val == sc->undefined)    /*   but sym can have the value #<undefined>: (with-let (inlet 'x #<undefined>) x) */
    {
      if (is_slot(global_slot(sym)))                    /* (let () (define (func) (with-let *s7* letrec*)) (func) (func)), .5 tlet */
	return(global_value(sym));                      /* used to check also that e=*s7* */
      if (is_slot(lookup_slot_with_let(sc, sym, let)))  /* check for explicit #<undefined> value! */
	return(sc->undefined);
      unbound_variable_error_nr(sc, sym);
    }
  return(val);
}

bool check_with_let(s7_scheme *sc)
{
  const s7_pointer form = cdr(sc->code);
  if (SHOW_EVAL_OPS) fprintf(stderr, "  %s[%d]: op: %s, form: %s\n", __func__, __LINE__, op_names[stack_top_op(sc)], display_truncated(form));
  if (!is_pair(form))                            /* (with-let . "hi") */
    syntax_error_nr(sc, "with-let takes a let (an environment) argument: ~A", 50, sc->code);
  if (is_null(cdr(form)))                        /* (with-let e) */
    syntax_error_nr(sc, "with-let has no body: ~A", 24, sc->code);
  if (!s7_is_proper_list(sc, cdr(form)))         /* (with-let e . 3) */
    syntax_error_nr(sc, "stray dot in with-let body: ~S", 30, sc->code);
  if ((sc->safety > 1) && (is_symbol(car(form))) && (is_c_function(initial_value(car(form)))))
    s7_warn(sc, 256, "%s is a strange first argument to with-let\n", display(car(form)));  /* (with-let curlet ...) where they probably meant (with-let (curlet) ...) */
  set_current_code(sc, sc->code);
  if ((is_normal_symbol(car(form))) &&
      (is_normal_symbol(cadr(form))) && /* (with-let lt a) is not the same as (with-let lt :a) */
      (is_null(cddr(form))))
    {
      pair_set_syntax_op(sc->code, OP_WITH_LET_S);
      sc->value = fx_with_let_s(sc, sc->code);
      return(false);
    }
  else pair_set_syntax_op(sc->code, OP_WITH_LET_UNCHECKED);
  return(true);
}

bool op_with_let_unchecked(s7_scheme *sc)
{
  sc->code = cdr(sc->code);
  sc->value = car(sc->code);
  if (!is_pair(sc->value))
    {
      if (is_symbol(sc->value))
	sc->value = lookup_checked(sc, sc->value);
      sc->code = cdr(sc->code);
      return(false);
    }
  push_stack_no_args(sc, OP_WITH_LET1, cdr(sc->code));
  sc->code = sc->value;   /* eval let arg */
  return(true);
}

void activate_starlet(s7_scheme *sc)
{
  const s7_pointer new_let = let_copy(sc, sc->starlet); /* get fallback methods */
  const s7_pointer iter = s7_make_iterator(sc, sc->starlet);
  gc_protect_2_via_stack(sc, new_let, iter);
  iterator_carrier(iter) = cons_unchecked(sc, sc->F, sc->F);
  set_has_carrier(iter);
  while (true)
    {
      const s7_pointer field = s7_iterate(sc, iter); /* next *s7* field as '(symbol . value) */
      if (iterator_is_at_end(iter)) break;
      if (lookup_unexamined(sc, car(field)))
	add_slot_checked_with_id(sc, new_let, car(field), cdr(field));
    }
  set_curlet(sc, new_let);
  set_immutable_let(new_let);
  unstack_gc_protect(sc);
}

void activate_with_let(s7_scheme *sc, s7_pointer let)
{
  if (!is_let(let)) /* (with-let . "hi") */
    {
      const s7_pointer new_let = find_let(sc, let); /* sc->nil/rootlet here means no let found */
      if (!is_let(new_let))
	error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "with-let takes a let (an environment) argument: ~A", 50), let));
      let = new_let;
    }
  if (let == sc->rootlet)
    set_curlet(sc, let);         /* (with-let (rootlet) ...) */
  else
    if (let == sc->starlet)
      activate_starlet(sc);
    else
      {
	set_with_let_let(let);
	let_set_id(let, ++sc->let_number);
	set_curlet(sc, let);
	update_symbol_ids(sc, let);
      }
}

bool fx_cond_value(s7_scheme *sc, s7_pointer args)
{
  if (has_fx(args))
    {
      sc->value = fx_call(sc, args);
      return(true);
    }
  sc->code = car(args);
  return(false);
}

bool feed_to(s7_scheme *sc)
{
  if (is_multiple_value(sc->value))  /* (... ((values 1 2) => +)) more or less s7test.scm 29539 */
    {
      sc->args = multiple_value(sc->value);
      clear_multiple_value(sc->args);
      if (is_symbol(cadr(sc->code)))
	{
	  sc->code = lookup_global(sc, cadr(sc->code));  /* car is => */
	  return(true); /* goto APPLY */
	}}
  else
    {
      if (is_symbol(cadr(sc->code)))
	{
	  sc->code = lookup_global(sc, cadr(sc->code));  /* car is => */
	  sc->args = (needs_copied_args(sc->code)) ? list_1(sc, sc->value) : set_plist_1(sc, sc->value);
	  /* it would be nice to see T_C_FUNCTION here and call apply_c_function_unopt, but that requires either a switch (to continue) or putting this in the eval function */
	  return(true); /* goto APPLY */
	}
      sc->args = list_1(sc, sc->value);                 /* not plist here */
    }
  push_stack_direct(sc, OP_FEED_TO_1);
  sc->code = cadr(sc->code);                            /* need to evaluate the target function */
  return(false); /* goto EVAL */
}

void op_set_s_c(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = opt1_con(cdr(sc->code)));
}

void op_set_s_s(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = lookup(sc, opt2_sym(cdr(sc->code))));
}

 void op_set_s_a(s7_scheme *sc)
{
  s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  if (is_immutable(slot))
    immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "~S, but ~S is immutable", 23), sc->code, cadr(sc->code)));
  slot_set_value(slot, sc->value = fx_call(sc, cddr(sc->code)));
}

void op_set_s_p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_SET_SAFE, cadr(sc->code)); /* only path to op_set_safe, but we're not safe! cadr(sc->code) might be immutable */
  sc->code = caddr(sc->code);
}

void op_set_safe(s7_scheme *sc) /* name is misleading -- we need to check for immutable slot, but no setter */
{
  s7_pointer slot = s7_t_slot(sc, sc->code);
  if (is_slot(slot))
    {
      if (is_immutable_slot(slot))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->set_symbol, sc->code));
      slot_set_value(slot, sc->value);
    }
  else
    if ((is_let(sc->curlet)) && (has_let_set_fallback(sc->curlet)))
      sc->value = call_let_set_fallback(sc, sc->curlet, sc->code, sc->value);
    else unbound_variable_error_nr(sc, sc->code);
}

void op_set_from_let_temp(s7_scheme *sc)
{
  s7_pointer settee = sc->code;
  s7_pointer slot = s7_t_slot(sc, settee);
  if (!is_slot(slot)) unbound_variable_error_nr(sc, settee);
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "let-temporarily can't reset ~S: it is immutable!", 48), settee));
  slot_set_value(slot, (slot_has_setter(slot)) ? call_setter(sc, slot, sc->value) : sc->value);
}

void op_set_cons(s7_scheme *sc)
{
  s7_pointer slot = s7_t_slot(sc, cadr(sc->code));
  slot_set_value(slot, sc->value = cons(sc, lookup(sc, opt2_sym(cdr(sc->code))), slot_value(slot)));  /* ([set!] bindings (cons v bindings)) */
}

void op_increment_saa(s7_scheme *sc)
{
  s7_pointer slot, arg, val;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  val = fx_call(sc, cdr(arg));
  set_car(sc->t3_2, fx_call(sc, arg));
  set_car(sc->t3_3, val);
  set_car(sc->t3_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t3_1));
}

void op_increment_sa(s7_scheme *sc)
{
  s7_pointer slot, arg;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  set_car(sc->t2_2, fx_call(sc, arg));
  set_car(sc->t2_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t2_1));
}

void op_increment_ss(s7_scheme *sc)
{
  s7_pointer slot, arg;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  set_car(sc->t2_2, lookup(sc, car(arg)));
  set_car(sc->t2_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t2_1));
}

no_return void no_setter_error_nr(s7_scheme *sc, s7_pointer obj)
{
  /* sc->code here is form without set!: ((abs 1) 2) from (set! (abs 1) 2)
   *   but in implicit case, (let ((L (list 0))) (set! (L 0 0) 2)), code is ((0 0) 2)
   *   at entry to s7_error: ((0 0 2)??  but we print something from define-hook-function if in the repl
   *   add indices and new-value args, is unevaluated code always available?
   */
  const int32_t typ = type(obj);
  if (!is_pair(car(sc->code))) sc->code = cdr(sc->code);

  if (is_any_c_function(caar(sc->code)))
    error_nr(sc, sc->no_setter_symbol,
	     set_elist_6(sc, wrap_string(sc, "~W (~A) does not have a setter: (set! (~W~{~^ ~S~}) ~S)", 55),
			 caar(sc->code), sc->type_names[typ], caar(sc->code), cdar(sc->code), cadr(sc->code)));
  error_nr(sc, sc->no_setter_symbol,
	   set_elist_5(sc, wrap_string(sc, "~A (~A) does not have a setter: (set! ~S ~S)", 44),
		       caar(sc->code), sc->type_names[typ],
		       (is_pair(car(sc->code))) ? copy_any_list(sc, car(sc->code)) : car(sc->code),
		       (is_pair(cadr(sc->code))) ? sc->z = copy_any_list(sc, cadr(sc->code)) : cadr(sc->code)));
  /* copy is necessary due to the way quoted lists|symbols are handled in op_set_with_let_1|2 and copy_tree
   *   copy_proper_list can fail: (let ((x #f)) (map set! `((set! x (+ x 1)) (* x 2)) (hash-table 'a 1)))
   */
}

bool pair3_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer arg, s7_pointer value)
{
  if (!c_function_is_aritable(setf, 2))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_6(sc, wrap_string(sc, "set!: two arguments? (~A ~S ~S), ~A is (setter ~A)", 50), setf, arg, value, setf, obj));
  if (!is_safe_procedure(setf))
    sc->args = list_2(sc, arg, value);
  else sc->args = with_list_t2(sc, arg, value);
  sc->value = c_function_call(setf)(sc, sc->args);
  return(false);
}

bool set_pair3(s7_scheme *sc, s7_pointer obj, s7_pointer arg, s7_pointer value)
{
  switch (type(obj))
    {
    case T_C_OBJECT:
      sc->value = (*(c_object_set(sc, obj)))(sc, with_list_t3(sc, obj, arg, value));
      break;

    case T_FLOAT_VECTOR:
      sc->value = g_fv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_COMPLEX_VECTOR: /* cfft in tcomplex hits this */
      sc->value = complex_vector_set_p_ppp(sc, obj, arg, value);
      break;
    case T_INT_VECTOR:
      sc->value = g_iv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_BYTE_VECTOR:
      sc->value = g_bv_set_3(sc, with_list_t3(sc, obj, arg, value));
      break;
    case T_VECTOR:
      if (vector_rank(obj) > 1)
	sc->value = g_vector_set(sc, with_list_t3(sc, obj, arg, value));
      else
	{
	  s7_int index;
	  if (!is_t_integer(arg))
	    error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), sc->code));
	  index = integer(arg);
	  if (index < 0)
	    error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must not be negative: ~S", 43), sc->code));
	  if (index >= vector_length(obj))
	    error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be less than vector length: ~S", 54), sc->code));
	  if (is_immutable_vector(obj))
	    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->vector_set_symbol, obj));
	  if (is_typed_vector(obj))
	    value = typed_vector_setter(sc, obj, index, value);
	  else vector_element(obj, index) = value;
	  sc->value = T_Ext(value);
	}
      break;

    case T_STRING:
      {
	s7_int index;
	if (!is_t_integer(arg))
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "index must be an integer: ~S", 28), sc->code));
	index = integer(arg);
	if (index < 0)
	  error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "index must not be negative: ~S", 30), sc->code));
	if (index >= string_length(obj))
	  error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "index must be less than sequence length: ~S", 43), sc->code));
	if (is_immutable_string(obj))
	  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->string_set_symbol, obj));
	if (!is_character(value))
	  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "string-set!: value must be a character: ~S", 42), sc->code));
	string_value(obj)[index] = (char)s7_character(value);
	sc->value = value;
      }
      break;

    case T_PAIR:
      sc->value = g_list_set(sc, with_list_t3(sc, obj, arg, value));
      break;

    case T_HASH_TABLE:
      if (is_immutable_hash_table(obj))  /* not checked in s7_hash_table_set */
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->hash_table_set_symbol, obj));
      sc->value = s7_hash_table_set(sc, obj, arg, value);
      break;

    case T_LET:
      sc->value = let_set_2(sc, obj, arg, value); /* this checks immutable */
      break;

    case T_C_RST_NO_REQ_FUNCTION: case T_C_FUNCTION:
    case T_C_FUNCTION_STAR:      /* obj here is a c_function, but its setter could be a closure and vice versa below */
      if (is_c_function(c_function_setter(obj)))
	return(pair3_cfunc(sc, obj, c_function_setter(obj), arg, value));
      sc->code = c_function_setter(obj); /* closure/macro */
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; not redundant -- setter type might not match getter type */

    case T_C_MACRO: /* (set! (setter quasiquote) (lambda args args)) (define (f) (set! (quasiquote 1) (setter 'i))) (f) (f) */
      if (is_c_function(c_macro_setter(obj)))
	return(pair3_cfunc(sc, obj, c_macro_setter(obj), arg, value));
      sc->code = c_macro_setter(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; */

    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (is_c_function(closure_setter_or_map_list(obj)))
	return(pair3_cfunc(sc, obj, closure_setter(obj), arg, value));
      sc->code = closure_setter_or_map_list(obj);
      sc->args = (needs_copied_args(sc->code)) ? list_2(sc, arg, value) : set_plist_2(sc, arg, value);
      return(true); /* goto APPLY; */

    default:
      no_setter_error_nr(sc, obj); /* possibly a continuation/goto? */
    }
  return(false);
}

bool op_set_opsq_a(s7_scheme *sc)        /* (set! (symbol) fxable) */
{
  s7_pointer setf, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));

  if ((is_sequence(obj)) && (!is_c_object(obj)))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, wrap_string(sc, "set!: not enough arguments for ~S: ~S", 37), caar(code), sc->code));

  setf = setter_p_pp(sc, obj, sc->curlet);
  if (is_any_macro(setf))
    {
      sc->code = setf;
      sc->args = cdr(code);
      return(true);
    }
  value = fx_call(sc, cdr(code));
  if (is_c_function(setf))
    {
      if (c_function_min_args(setf) > 1)
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "set!: not enough arguments: (~A ~S)", 35), setf, value));
      sc->value = c_function_call(setf)(sc, with_list_t1(sc, value));
      return(false);
    }
  sc->code = setf;
  sc->args = list_1(sc, value);
  return(true);
}

bool op_set_opsaq_a(s7_scheme *sc)        /* (set! (symbol fxable) fxable) */
{
  s7_pointer index, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true); /* goto APPLY (if false, continue) */
	}}
  value = fx_call(sc, cdr(code));
  gc_protect_via_stack(sc, value);
  if (dont_eval_args(obj)) /* this check is expensive, 8 in tstar, similar lg, but it's faster than is_any_macro */
    index = cadar(code);   /* if obj is a c_macro, surely we don't want to evaluate cdar(code)? */
  else index = fx_call(sc, cdar(code));
  set_gc_protected2(sc, index);
  return(set_pair3(sc, obj, index, value));
  /* set_pair3 can assume goto apply as above, and can push the setter on the stack preparing to goto apply, but that means
   *   we can't blithely unstack_gc_protect.
   *   (set! (setter for-each) map) (define (func) (set! (for-each (make-vector '(2 3 4) 1)) (vector-append))) (func) (func)
   *   set_pair3 -> pair3_cfunc which returns false even if it invokes map so we have no way to tell whether we can unstack.
   */
}

bool op_set_opsaq_p(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  /* ([set!] (car a) (cadr a)) */
  /* here the pair can't generate multiple values, or if it does, it's an error (caught below)
   *  splice_in_values will notice the OP_SET_opSAq_P_1 and complain.
   * (let () (define (hi) (let ((str "123")) (set! (str 0) (values #\a)) str)) (hi) (hi)) is "a23"
   * (let ((v (make-vector '(2 3) 0))) (set! (v (values 0 1)) 23) v) -> #2D((0 23 0) (0 0 0))
   */
  const s7_pointer obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true); /* goto APPLY */
	}}
  push_stack(sc, OP_SET_opSAq_P_1, obj, code);
  sc->code = cadr(code);
  return(false);        /* goto EVAL */
}
