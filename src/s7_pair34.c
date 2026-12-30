#include "s7_internal.h"
#include "s7_pair34.h"
#include "s7_scheme_let.h"
#include "s7_arith_add.h"
#include "s7_stacktrace.h"
#include "s7_error.h"
#include "s7_list_core.h"
#include "s7_vector_core.h"
#undef set_stack_protected2
#define stack_top_code(Sc) (Sc->stack_end[-4])
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = Val
#define stack_top_code(Sc) (Sc->stack_end[-4])
#undef set_stack_protected2
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = Val

#define push_stack_no_args(Sc, Op, Code)        push_stack(Sc, Op, Sc->unused, Code)
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)
#define set_gc_protected2(Sc, Val) set_stack_protected2(Sc, Val, OP_GC_PROTECT)
goto_t call_set_implicit(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val, s7_pointer form);



/* Functions migrated from src/s7.c */
bool op_set_with_let_1(s7_scheme *sc)
{
  s7_pointer arg1, settee;
  const s7_pointer val = sc->value;
  /* from the T_SYNTAX branch of op_set_pair: (set! (with-let arg1 settee) val) as in let-temporarily
   *   here sc->value is the new value for the settee = val, args has the (as yet unevaluated) let and settee-expression.
   *   'settee above can be a pair = generalized set in the 'arg1 environment.
   */
  if (!is_pair(sc->args))                /* (set! (with-let) ...) */
    syntax_error_nr(sc, "with-let needs a let and a symbol: (set! (with-let) ~$)", 55, sc->value);
  if (!is_pair(cdr(sc->args)))           /* (set! (with-let e) ...) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "with-let in (set! (with-let ~S) ~$) has no symbol to set?", 57), car(sc->args), sc->value));

  arg1 = car(sc->args);
  settee = cadr(sc->args);
  if (is_multiple_value(val))            /* (set! (with-let lt) (values 1 2)) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_4(sc, wrap_string(sc, "can't (set! (with-let ~S ~S) (values ~{~S~^ ~})): too many values", 65), arg1, settee, val));
  if (is_symbol(arg1))
    {
      if (is_symbol(settee))
	{
	  s7_pointer let = lookup_checked(sc, arg1);
	  if (!is_let(let))
	    wrong_type_error_nr(sc, sc->let_set_symbol, 1, let, a_let_string);
	  sc->value = let_set_1(sc, let, settee, val);
	  pop_stack(sc);
	  return(true);
	}
      sc->value = lookup_checked(sc, arg1);
      sc->code = set_plist_3(sc, sc->set_symbol, settee, ((is_symbol(val)) || (is_pair(val))) ? set_plist_2(sc, sc->quote_function, val) : val);
      /* (let* ((x (vector 1 2)) (lt (curlet))) (set! (with-let lt (x 0)) 32) x) here: (set! (x 0) 32) */
      return(false); /* goto SET_WITH_LET */
    }
  sc->code = arg1;                              /* 'arg1 above, an expression we need to evaluate */
  sc->args = set_plist_2(sc, settee, val);      /* can't reuse sc->args here via set-car! etc */
  push_stack_direct(sc, OP_SET_WITH_LET_2);
  sc->cur_op = optimize_op(sc->code);
  return(true); /* goto top_no_pop */
}

bool op_set_with_let_2(s7_scheme *sc)
{
  s7_pointer settee, val;
  /* here sc->value = let, args = '(settee val) where 'settee might be a pair */
  if (!is_let(sc->value))
    wrong_type_error_nr(sc, sc->let_set_symbol, 1, sc->value, a_let_string);
  settee = car(sc->args);
  if ((!is_symbol(settee)) && (!is_pair(settee)))
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_3(sc, wrap_string(sc, "can't set ~S in ~$", 18), settee, set_ulist_1(sc, global_value(sc->set_symbol), sc->args)));
  val = cadr(sc->args);
  if (is_symbol(settee))   /* settee is a symbol -- everything else is ready so call let-set! */
    {
      sc->value = let_set_1(sc, sc->value, settee, val);
      return(true); /* continue */
    }
  if ((is_symbol(val)) || (is_pair(val)))                  /* (set! (with-let (inlet :v (vector 1 2)) (v 0)) 'a) */
    sc->code = list_3(sc, sc->set_symbol, settee,
		      ((is_symbol(val)) || (is_pair(val))) ? list_2(sc, sc->quote_function, val) : val);
  else sc->code = cons(sc, sc->set_symbol, sc->args);      /* (set! (with-let (curlet) (*s7* 'print-length)) 16), val=16 b=(*s7* 'print-length) */
  return(false); /* fall into SET_WITH_LET */
}

bool op_set_normal(s7_scheme *sc)
{
  s7_pointer val;
  sc->code = cdr(sc->code);
  val = cadr(sc->code);
  if (is_pair(val))
    {
      push_stack_no_args(sc, OP_SET1, car(sc->code));
      sc->code = val;
      return(true);
    }
  sc->value = (is_symbol(val)) ? lookup_checked(sc, val) : T_Ext(val);
  sc->code = car(sc->code);
  return(false);
}

 void inline_op_increment_by_1(s7_scheme *sc)  /* ([set!] ctr (+ ctr 1)) -- why is this always inlined? saves 22 in concordance */
{
  const s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  const s7_pointer val = slot_value(slot);
  if (is_t_integer(val))
    sc->value = make_integer(sc, integer(val) + 1);
  else
    switch (type(val))
      {
      case T_RATIO:
	new_cell(sc, sc->value, T_RATIO);
	set_numerator(sc->value, numerator(val) + denominator(val));
	set_denominator(sc->value, denominator(val));
	break;
      case T_REAL:
	sc->value = make_real(sc, real(val) + 1.0);
	break;
      case T_COMPLEX:
	new_cell(sc, sc->value, T_COMPLEX);
	set_real_part(sc->value, real_part(val) + 1.0);
	set_imag_part(sc->value, imag_part(val));
	break;
      default:
	sc->value = add_p_pp(sc, val, int_one);
	break;
      }
  slot_set_value(slot, sc->value);
}

void op_decrement_by_1(s7_scheme *sc)  /* ([set!] ctr (- ctr 1)) */
{
  const s7_pointer slot = T_Slt(s7_t_slot(sc, cadr(sc->code)));
  const s7_pointer val = slot_value(slot);
  if (is_t_integer(val))
    sc->value = make_integer(sc, integer(val) - 1); /* increment (set!) returns the new value in sc->value */
  else
    switch (type(val))
      {
      case T_RATIO:
	new_cell(sc, sc->value, T_RATIO);
	set_numerator(sc->value, numerator(val) - denominator(val));
	set_denominator(sc->value, denominator(val));
	break;
      case T_REAL:
	sc->value = make_real(sc, real(val) - 1.0);
	break;
      case T_COMPLEX:
	new_cell(sc, sc->value, T_COMPLEX);
	set_real_part(sc->value, real_part(val) - 1.0);
	set_imag_part(sc->value, imag_part(val));
	break;
      default:
	sc->value = g_subtract_2(sc, set_plist_2(sc, val, int_one));
	break;
      }
  slot_set_value(slot, sc->value);
}

 bool inline_op_implicit_vector_ref_a(s7_scheme *sc) /* called once in eval,  because tnum/tmat get ridiculous call overhead (70!) */
{
  s7_pointer ind;
  const s7_pointer vec = lookup_checked(sc, car(sc->code));
  if (!is_any_vector(vec)) {sc->last_function = vec; return(false);}
  ind = fx_call(sc, cdr(sc->code));
  if ((s7_is_integer(ind)) && (vector_rank(vec) == 1))
    {
      s7_int index = s7_integer_clamped_if_gmp(sc, ind);
      if ((index < vector_length(vec)) && (index >= 0))
	{
	  sc->value = (is_float_vector(vec)) ? make_real(sc, float_vector(vec, index)) : vector_getter(vec)(sc, vec, index);
	  return(true);
	}}
  sc->value = s7i_vector_ref_1(sc, vec, set_plist_1(sc, ind));
  return(true);
}

s7_pointer fx_implicit_vector_ref_a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer ind;
  const s7_pointer vec = lookup_checked(sc, car(arg));
  if (!is_any_vector(vec))
    return(s7_apply_function(sc, vec, list_1(sc, fx_call(sc, cdr(arg)))));
  ind = fx_call(sc, cdr(arg));
  if ((s7_is_integer(ind)) && (vector_rank(vec) == 1))
    {
      s7_int index = s7_integer_clamped_if_gmp(sc, ind);
      if ((index < vector_length(vec)) && (index >= 0))
	return(vector_getter(vec)(sc, vec, index));
    }
  return(s7i_vector_ref_1(sc, vec, set_plist_1(sc, ind)));
}

bool op_implicit_vector_ref_aa(s7_scheme *sc) /* tnum/tmat, neither uses fx case if available (see tmp) */
{
  s7_pointer ind1, ind2, code;
  const s7_pointer vec = lookup_checked(sc, car(sc->code));
  if (!is_any_vector(vec)) {sc->last_function = vec; return(false);}
  code = cdr(sc->code);
  ind1 = fx_call(sc, code);
  gc_protect_via_stack(sc, ind1);
  ind2 = fx_call(sc, cdr(code));
  set_gc_protected2(sc, ind2);
  if ((s7_is_integer(ind1)) && (s7_is_integer(ind2)) && (vector_rank(vec) == 2))
    {
      s7_int i1 = s7_integer_clamped_if_gmp(sc, ind1);
      s7_int i2 = s7_integer_clamped_if_gmp(sc, ind2);
      if ((i1 >= 0) && (i2 >= 0) &&
	  (i1 < vector_dimension(vec, 0)) && (i2 < vector_dimension(vec, 1)))
	{
	  s7_int index = (i1 * vector_offset(vec, 0)) + i2;
	  sc->value = (is_float_vector(vec)) ? make_real(sc, float_vector(vec, index)) : vector_getter(vec)(sc, vec, index); /* check for normal vector saves in some cases, costs in others */
	  unstack_gc_protect(sc);
	  return(true);
	}}
  sc->value = s7i_vector_ref_1(sc, vec, set_plist_2(sc, ind1, ind2));
  unstack_gc_protect(sc);
  return(true);
}

void setup_eval_args_pair(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val)
{
  push_stack(sc, OP_SET2, cdr(inds), val);
  sc->code = list_2(sc, obj, car(inds));
  set_optimize_op(sc->code, OP_PAIR_ANY);        /* usually an error: (#\a) etc, might be (#(0) 0) */
  sc->value = obj;
  sc->code = cdr(sc->code);
  push_op_stack(sc, sc->value);
  if (sc->op_stack_now >= sc->op_stack_end)
    resize_op_stack(sc);
  sc->args = sc->nil;
}

goto_t set_implicit_vector(s7_scheme *sc, s7_pointer vect, s7_pointer inds, s7_pointer val, s7_pointer form)
{
  /* vect is the vector, sc->code is expr without the set!, form is the full expr, args have not been evaluated! */
  s7_pointer index;
  s7_int argnum;

  if (!is_pair(inds))
    wrong_number_of_arguments_error_nr(sc, "no index for implicit vector-set!: ~S", 37, form);
  if (is_immutable_vector(vect))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->vector_set_symbol, vect));

  argnum = proper_list_length(inds);
  if ((argnum > 1) &&
      (is_t_vector(vect)) &&
      (argnum != vector_rank(vect)))
    {
      /* this block needs to be first to handle (eg):
       *   (let ((v (vector (inlet 'a 0)))) (set! (v 0 'a) 32) v): #((inlet 'a 32))
       *   sc->code here: ((v 0 'a) 32)
       */
      if (vector_rank(vect) == 1)
	{
	  s7_pointer ind = car(inds);
	  if (is_symbol(ind)) ind = lookup_checked(sc, ind);
	  if (is_t_integer(ind))
	    {
	      s7_pointer obj;
	      const s7_int index1 = integer(ind);
	      if ((index1 < 0) || (index1 >= vector_length(vect)))
		out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, car(inds), (index1 < 0) ? it_is_negative_string : it_is_too_large_string);
	      obj = vector_element(vect, index1);
	      if (!is_applicable(obj))
		error_nr(sc, sc->no_setter_symbol,
			 set_elist_5(sc, wrap_string(sc, "in ~S, (~S ~S) is ~S which can't take arguments", 47), form, vect, car(inds), obj));
	      return(call_set_implicit(sc, obj, cdr(inds), val, form));
	    }}
	  /* PERHAPS: do the loop here to collect the evaluated args, then call apply_vector */
      setup_eval_args_pair(sc, vect, inds, val);
      return(goto_eval_args_pair);
    }
  if ((argnum > 1) || (vector_rank(vect) > 1))
    {
      if ((argnum == vector_rank(vect)) &&
	  (!is_pair(car(val))))
	{
	  s7_pointer p;
	  for (p = inds; is_pair(p); p = cdr(p))
	    if (is_pair(car(p))) break;
	  if (is_null(p))
	    {
	      s7_pointer pa;
	      const s7_pointer args = safe_list_if_possible(sc, argnum + 2);
	      if (in_heap(args)) gc_protect_via_stack(sc, args);
	      set_car(args, vect);
	      for (p = inds, pa = cdr(args); is_pair(p); p = cdr(p), pa = cdr(pa))
		{
		  index = car(p);
		  if (is_symbol(index))
		    index = lookup_checked(sc, index);
		  if (!s7_is_integer(index))
		    {
		      if (in_heap(args)) unstack_gc_protect(sc);
		      error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), form));
		    }
		  set_car(pa, index);
		}
	      set_car(pa, car(val));
	      if (is_symbol(car(pa)))
		set_car(pa, lookup_checked(sc, car(pa)));
	      sc->value = g_vector_set(sc, args);
	      if (in_heap(args)) unstack_gc_protect(sc);
	      else clear_safe_list_in_use(sc, args);
	      return(goto_start);
	    }}
      push_op_stack(sc, sc->vector_set_function); /* vector_setter(vect) has wrong args */
      sc->code = (is_null(cdr(inds))) ? val : ((is_null(cddr(inds))) ? cons(sc, cadr(inds), val) : pair_append(sc, cdr(inds), T_Lst(val))); /* i.e. rest(args) + val */
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, vect), sc->code);
      sc->code = car(inds);
      sc->cur_op = optimize_op(sc->code);
      return(goto_top_no_pop);
    }
  /* one index, rank == 1 */
  index = car(inds);
  if (!is_pair(index))
    {
      s7_int ind;
      s7_pointer value;
      if (is_symbol(index))
	index = lookup_checked(sc, index);
      if (!s7_is_integer(index))
	error_nr(sc, sc->type_error_symbol, set_elist_2(sc, wrap_string(sc, "vector-set!: index must be an integer: ~S", 41), sc->code));
      ind = s7_integer_clamped_if_gmp(sc, index);
      if ((ind < 0) || (ind >= vector_length(vect)))
	out_of_range_error_nr(sc, sc->vector_set_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
      value = car(val);
      if (!is_pair(value))
	{
	  if (is_symbol(value))
	    value = lookup_checked(sc, value);
	  if (is_typed_t_vector(vect))
	    typed_vector_setter(sc, vect, ind, value);
	  else vector_setter(vect)(sc, vect, ind, value);
	  sc->value = T_Ext(value);
	  return(goto_start);
	}
      push_op_stack(sc, sc->vector_set_function);
      sc->args = list_2(sc, index, vect);
      sc->code = val;
      return(goto_eval_args);
    }
  /* here the index calc might be trivial -- (+ i 1) or (- j 1) but this branch hardly ever happens */
  push_stack(sc, OP_EVAL_ARGS4, list_1(sc, vect), val);
  push_op_stack(sc, sc->vector_set_function);
  sc->code = car(inds);
  sc->cur_op = optimize_op(sc->code);
  return(goto_top_no_pop);
}
