/* Inline translation-unit fragment: s7_inline_set_closure_exec.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 5828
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

static void op_set_from_let_temp(s7_scheme *sc)
{
  s7_pointer settee = sc->code;
  s7_pointer slot = s7_t_slot(sc, settee);
  if (!is_slot(slot)) unbound_variable_error_nr(sc, settee);
  if (is_immutable_slot(slot))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "let-temporarily can't reset ~S: it is immutable!", 48), settee));
  slot_set_value(slot, (slot_has_setter(slot)) ? call_setter(sc, slot, sc->value) : sc->value);
}

static inline void op_set_cons(s7_scheme *sc)
{
  s7_pointer slot = s7_t_slot(sc, cadr(sc->code));
  slot_set_value(slot, sc->value = cons(sc, lookup(sc, opt2_sym(cdr(sc->code))), slot_value(slot)));  /* ([set!] bindings (cons v bindings)) */
}

static void op_increment_saa(s7_scheme *sc)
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

static void op_increment_sa(s7_scheme *sc)
{
  s7_pointer slot, arg;
  sc->code = cdr(sc->code);
  slot = s7_t_slot(sc, car(sc->code));
  arg = opt2_pair(sc->code);               /* cddr(value) */
  set_car(sc->t2_2, fx_call(sc, arg));
  set_car(sc->t2_1, slot_value(slot));
  slot_set_value(slot, sc->value = fn_proc(cadr(sc->code))(sc, sc->t2_1));
}

static void op_increment_ss(s7_scheme *sc)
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


static bool op_set_opsq_a(s7_scheme *sc)        /* (set! (symbol) fxable) */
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

static bool op_set_opsaq_a(s7_scheme *sc)        /* (set! (symbol fxable) fxable) */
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

static inline bool op_set_opsaq_p(s7_scheme *sc)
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

static inline bool op_set_opsaq_p_1(s7_scheme *sc)
{
  s7_pointer value = sc->value;
  s7_pointer index;
  if (dont_eval_args(sc->args)) /* see above */
    index = cadar(sc->code);
  else index = fx_call(sc, cdar(sc->code));
  return(set_pair3(sc, sc->args, index, value)); /* not lookup, (set! (_!asdf!_ 3) 'a) -> unbound_variable */
}


static bool op_set_opsaaq_a(s7_scheme *sc)        /* (set! (symbol fxable fxable) fxable) */
{
  s7_pointer index1, value;
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true);
	}}
  value = fx_call(sc, cdr(code));
  gc_protect_via_stack(sc, value);
  index1 = fx_call(sc, cdar(code));
  set_gc_protected2(sc, index1);
  {
    bool result = set_pair4(sc, obj, index1, fx_call(sc, cddar(code)), value);
    if (!result) unstack_gc_protect(sc); /* see comment under op_set_opsaq_a above */
    return(result);
  }
}

static bool op_set_opsaaq_p(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code), obj = lookup_checked(sc, caar(code));
  if (could_be_macro_setter(obj))
    {
      const s7_pointer setf = setter_p_pp(sc, obj, sc->curlet);
      if (is_any_macro(setf))
	{
	  sc->code = setf;
	  sc->args = pair_append(sc, cdar(code), cdr(code));
	  return(true);
	}}
  push_stack(sc, OP_SET_opSAAq_P_1, obj, code);
  sc->code = cadr(code);
  return(false);
}

static bool op_set_opsaaq_p_1(s7_scheme *sc)
{
  const s7_pointer value = sc->value;
  bool result;
  s7_pointer index1 = fx_call(sc, cdar(sc->code));
  gc_protect_via_stack(sc, index1);
  result = set_pair4(sc, sc->args, index1, fx_call(sc, cddar(sc->code)), value);
  if (!result) unstack_gc_protect(sc);
  return(result);
}

static bool op_set1(s7_scheme *sc)
{
  const s7_pointer sym = T_Sym(sc->code);    /* protect from sc->code possible change in call_c_function_setter below */
  const s7_pointer slot = s7_slot(sc, sym);  /* if unbound variable hook here, we need the binding, not the current value */
  if (is_slot(slot))
    {
      if (is_immutable_slot(slot))
	{
	  if (s7_is_eqv(sc, slot_value(slot), sc->value)) return(true); /* (set! pi pi) -- this can be confusing! */
	  /* eqv? needed here because 0 != 0 if one is int_zero and the other a mutable_integer from a loop, etc */
	  immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->set_symbol, sym));
	}
      if (slot_has_setter(slot))
	{
	  const s7_pointer setter = slot_setter(slot);
	  if (is_c_function(setter))
	    sc->value = call_c_function_setter(sc, setter, sym, sc->value); /* perhaps better: apply_c_function -- has argnum error checks */
	  else
	    if (is_any_procedure(setter))
	      {
		/* don't push OP_EVAL_DONE here and call eval(sc, OP_APPLY) below -- setter might hit an error */
		/* 41297 (set! (v) val) where v=vector gets the setter, but calls vector-set! with no args */
		push_stack_no_args(sc, OP_SET_FROM_SETTER, slot);
		if (has_let_arg(setter))
		  sc->args = list_3(sc, sym, sc->value, sc->curlet);
		else sc->args = list_2(sc, sym, sc->value);   /* these lists are reused as the closure_let slots in apply_lambda via apply_closure */
		sc->code = setter;
		return(false); /* goto APPLY */
	      }}
      slot_set_value(slot, sc->value);
      symbol_increment_ctr(sym);            /* see define setfib example in s7test.scm -- I'm having second thoughts about this... */
      return(true); /* continue */
    }
  if ((!is_let(sc->curlet)) ||              /* (with-let (rootlet) (set! undef 3)) */
      (!has_let_set_fallback(sc->curlet)))  /* (with-let (mock-hash-table 'b 2) (set! b 3)) */
    {
      if (starlet_symbol_id(sym) != sl_no_field)
	error_nr(sc, sc->unbound_variable_symbol,
		 set_elist_5(sc, wrap_string(sc, "unbound variable ~S in (set! ~S ~S), perhaps you meant (*s7* '~S)?", 66), sym, sym, sc->value, sym));
      error_nr(sc, sc->unbound_variable_symbol, set_elist_4(sc, wrap_string(sc, "~S is unbound in (set! ~S ~S)", 29), sym, sym, sc->value));
    }
  sc->value = call_let_set_fallback(sc, sc->curlet, sym, sc->value);
  return(true);
}

static bool op_set_with_let_1(s7_scheme *sc)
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

static bool op_set_with_let_2(s7_scheme *sc)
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

static bool op_set_normal(s7_scheme *sc)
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

static Inline void inline_op_increment_by_1(s7_scheme *sc)  /* ([set!] ctr (+ ctr 1)) -- why is this always inlined? saves 22 in concordance */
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

static void op_decrement_by_1(s7_scheme *sc)  /* ([set!] ctr (- ctr 1)) */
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


/* ---------------- implicit ref/set ---------------- */
static Inline bool inline_op_implicit_vector_ref_a(s7_scheme *sc) /* called once in eval, Inline because tnum/tmat get ridiculous call overhead (70!) */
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


goto_t call_set_implicit(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val, s7_pointer form);


static no_return void set_with_let_error_nr(s7_scheme *sc)
{
  s7_pointer target = cadr(sc->code), value = caddr(sc->code);
  error_nr(sc, sc->no_setter_symbol,
	   set_elist_3(sc, wrap_string(sc, "can't set ~A in ~S", 18), target,
		       list_3(sc, sc->set_symbol,
			      (is_pair(target)) ? copy_proper_list(sc, target) : target,
			      (is_pair(value)) ? copy_proper_list(sc, value) : value)));
}

static goto_t op_set2(s7_scheme *sc)
{
  if (is_pair(sc->value))
    {
      /* (let ((L '((1 2 3)))) (set! ((L 0) 1) 32) L), (let ((L '(((1 2 3))))) (set! ((L 0) 0 1) 32) L)
       * any deeper nesting was handled already by the first eval
       *   set! looks at its first argument, if it's a symbol, it sets the associated value,
       *   if it's a list, it looks at the car of that list to decide which setter to call,
       *   if it's a list of lists, it passes the embedded lists to eval, then looks at the
       *   car of the result.  This means that we can do crazy things like:
       *   (let ((x '(1)) (y '(2))) (set! ((if #t x y) 0) 32) x)
       * the other args need to be evaluated (but not the list as if it were code):
       *   (let ((L '((1 2 3))) (index 1)) (set! ((L 0) index) 32) L)
       */
      if (!s7_is_proper_list(sc, sc->args))        /* (set! ('(1 2) 1 . 2) 1) */
	syntax_error_nr(sc, "set! target arguments are an improper list: ~A", 46, sc->args);
      if (is_multiple_value(sc->value))            /* (set! ((values fnc 0)) 32) etc */
	{
	  if (is_null(sc->args))
	    { /* can't assume we're in list-set! here -- first value is target */
	      sc->code = list_3(sc, sc->set_symbol, multiple_value(sc->value), car(sc->code));
	      return(goto_eval);
	    }
	  else   /* this has to be at least 2 args, sc->args and sc->code make 2 more, so... */
	    syntax_error_nr(sc, "set!: too many arguments: ~S", 28,
			    set_ulist_1(sc, sc->set_symbol, pair_append(sc, multiple_value(sc->value), pair_append(sc, sc->args, T_Lst(sc->code)))));
	}
      if (is_null(sc->args))
	syntax_error_nr(sc, "list set!: not enough arguments: ~S", 35, sc->code);
      push_op_stack(sc, sc->list_set_function);
      if (!is_null(cdr(sc->args))) sc->code = pair_append(sc, cdr(sc->args), T_Lst(sc->code));
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, sc->value), T_Pair(sc->code));
      sc->code = car(sc->args);
      return(goto_eval);
    }
  if ((is_any_vector(sc->value)) &&
      (vector_rank(sc->value) == proper_list_length(sc->args))) /* sc->code == new value? */
    {
      /* (let ((L #(#(1 2 3) #(4 5 6)))) (set! ((L 1) 0) 32) L)
       * bad case when args is nil: (let ((L #(#(1 2 3) #(4 5 6)))) (set! ((L 1)) 32) L)
       */
      if (sc->args == sc->nil)
	syntax_error_nr(sc, "vector set!: not enough arguments: ~S", 37, sc->code);
      push_op_stack(sc, sc->vector_set_function);
      if (!is_null(cdr(sc->args))) sc->code = pair_append(sc, cdr(sc->args), T_Lst(sc->code));
      push_stack(sc, OP_EVAL_ARGS4, list_1(sc, sc->value), T_Pair(sc->code));
      sc->code = car(sc->args);
      return(goto_eval);
    }
  sc->code = cons_unchecked(sc, sc->set_symbol, cons(sc, set_ulist_1(sc, sc->value, sc->args), sc->code)); /* (let ((x 32)) (set! ((curlet) 'x) 3) x) */
  return(set_implicit(sc));
}


/* -------------------------------- do -------------------------------- */
static bool safe_stepper_expr(s7_scheme *sc, s7_pointer expr, const s7_pointer var)
{
  /* for now, just look for stepper as last element of any list
   *    any embedded set is handled by do_is_safe, so we don't need to descend into the depths
   */
  s7_pointer p;
  if (cadr(expr) == var) return(false);
  for (p = cdr(expr); is_pair(cdr(p)); p = cdr(p));
  if (is_pair(p))
    {
      if ((is_optimized(p)) &&
	  (op_has_hop(p)) &&
	  (is_safe_c_op(optimize_op(p))))
	return(true);
      if ((car(p) == var) && ((car(expr) != sc->set_symbol) || (!is_symbol(cadr(expr))))) return(false);
    }
  else
    if (p == var) return(false);
  return(true);
}



#if DO_PRINT
#define all_ints_here(Sc, Settee, Expr, Step_vars) all_ints_here_1(Sc, Settee, Expr, Step_vars, __func__, __LINE__)
#define do_return_false(body) do {if (DO_PRINT) fprintf(stderr, "  %s[%d] from %s[%d]: %s\n", __func__, __LINE__, funcly, linely, display(body)); return(false);} while (0)
static bool all_ints_here_1(s7_scheme *sc, s7_pointer settee, s7_pointer expr, s7_pointer step_vars, const char *funcly, int linely) /* see also all_integers above */
#else
#define do_return_false(body) return(false)
static bool all_ints_here(s7_scheme *sc, s7_pointer settee, s7_pointer expr, s7_pointer step_vars) /* see also all_integers above */
#endif
{
  /* since any type change causes false return, we can accept inits across step-vars */
  s7_pointer func, sig;
  if (is_number(expr))
    return(is_t_integer(expr));
  if (is_symbol(expr))
    {
      if (expr == settee) return(true);
      for (s7_pointer step = step_vars; is_pair(step); step = cdr(step))
	if (caar(step) == expr)
	  {
	    if (!all_ints_here(sc, caar(step), cadar(step), step_vars))
	      do_return_false(expr);
	    if (is_pair(cddar(step)))
	      return(all_ints_here(sc, caar(step), caddar(step), step_vars));
	    return(true);
	  }
      {
	s7_pointer val = lookup_unexamined(sc, expr);
	return((val) && (is_t_integer(val)));
      }}
  if (!is_pair(expr)) return(false);
  if (!is_symbol(car(expr)))
    do_return_false(expr);
  func = lookup_unexamined(sc, car(expr));
  if (!func) do_return_false(expr);
  if ((is_int_vector(func)) || (is_byte_vector(func))) return(true);

  if (is_either_macro(func))
    {
      if (tree_memq_1(sc, car(step_vars), expr))
	do_return_false(expr);
      if (tree_including_quote_memq(sc, car(step_vars), closure_body(func)))
	do_return_false(expr);
      return(true);
    }
  if (!is_any_c_function(func))
    do_return_false(expr);

  if ((car(expr) == sc->vector_ref_symbol) && (is_pair(cdr(expr))) && (is_symbol(cadr(expr))))
    {
      s7_pointer vec = lookup_unexamined(sc, cadr(expr));
      if ((vec) && ((is_int_vector(vec)) || (is_byte_vector(vec)))) return(true);
    }
  sig = c_function_signature(func);
#if 0
  if ((is_pair(sig)) &&
      ((car(sig) == sc->is_integer_symbol) || (car(sig) == sc->is_byte_symbol)))
#else
    /* tvect tshoot tbig */
  if ((is_pair(sig)) &&
      ((car(sig) == sc->is_integer_symbol) || (car(sig) == sc->is_byte_symbol) ||
       ((is_pair(car(sig))) &&
	((direct_memq(sc->is_integer_symbol, car(sig))) || (direct_memq(sc->is_byte_symbol, car(sig)))))))
    /* maybe make int|byte_vector_ref|set explicit, or check indices=rank?
     *   or just use (func == sc->int_vector_ref) etc
     */
#endif
    return(true);
  if (!is_all_integer(car(expr)))
    do_return_false(expr);
  for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
    if (!all_ints_here(sc, settee, car(p), step_vars))
      do_return_false(expr);
  return(true);
}

#if DO_PRINT
#define do_is_safe(Sc, Body, Stepper, Var_list, Step_vars, Has_set) do_is_safe_1(Sc, Body, Stepper, Var_list, Step_vars, Has_set, __func__, __LINE__)
static bool do_is_safe_1(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set, const char *funcly, int linely)
#else
bool do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set)
#endif
{
  /* here any (unsafe?) closure or jumping-op (call/cc) or shadowed variable is trouble
   *   we can free var_list if return(false) not after (!do_is_safe...), but it seems to make no difference, or be slightly slower
   */
  const s7_pointer code = sc->code; /* only used once, but I worry about sc->code changing */
  for (s7_pointer exprs = body; is_pair(exprs); exprs = cdr(exprs))
    {
      const s7_pointer expr = car(exprs);
      if (is_pair(expr))
	{
	  const s7_pointer head = car(expr);
	  /* this used to be if (is_pair(head)) continue; */
	  if ((!is_symbol(head)) && (!is_safe_c_function(head)) && (head != sc->quote_function) && (!is_pair(head)))
	    do_return_false(expr);
	  /* car(expr) ("head") is not a symbol: ((mus-data loc) chan) for example, but that's actually safe since it's
	   * just in effect vector-ref, there are several examples in dlocsig: ((group-speakers group) i) etc
	   */
	  if (is_symbol_and_syntactic(head))
	    {
	      const opcode_t op = syntax_opcode(global_value(head));
	      switch (op)
		{
		case OP_MACROEXPAND:
		  do_return_false(expr);

		case OP_QUOTE:
		  if ((!is_pair(cdr(expr))) || (!is_null(cddr(expr))))  /* (quote . 1) or (quote 1 2) etc */
		    do_return_false(expr);
		  break;

		case OP_LET:    case OP_LET_STAR:
		case OP_LETREC: case OP_LETREC_STAR:
		  {
		    s7_pointer cp;
		    if ((!is_pair(cdr(expr))) || (!is_list(cadr(expr))) || (!is_pair(cddr(expr))))
		      do_return_false(expr);
		    cp = var_list;
		    begin_temp(sc->y, sc->nil);
		    for (s7_pointer vars = cadr(expr); is_pair(vars); vars = cdr(vars))
		      {
			s7_pointer var;
			if (!is_pair(car(vars))) {end_temp(sc->y); do_return_false(expr);}
			var = caar(vars);
			if (direct_memq(var, ((op == OP_LET) || (op == OP_LETREC)) ? cp : var_list)) {end_temp(sc->y); do_return_false(expr);}
			if ((!is_symbol(var)) || (is_keyword(var))) {end_temp(sc->y); do_return_false(expr);}
			cp = cons(sc, var, cp);
			sc->y = cp;
		      }
		    end_temp(sc->y);
		    if (!do_is_safe(sc, cddr(expr), stepper, cp, step_vars, has_set))
		      do_return_false(expr);
		  }
		  break;

		case OP_DO:
		  {
		    s7_pointer combined_vars, cp;
		    if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))  /* (do) or (do (...)) */
		      do_return_false(expr);
		    cp = var_list;
		    sc->temp5 = cp; /* this can be stepped on -- t101-12..16 */
		    combined_vars = (is_pair(cadr(expr))) ? pair_append(sc, cadr(expr), step_vars) : step_vars;
		    sc->w = combined_vars;
		    for (s7_pointer vars = cadr(expr); is_pair(vars); vars = cdr(vars))
		      {
			s7_pointer var;
			if (!is_pair(car(vars))) {end_temp(sc->w); end_temp(sc->temp5); do_return_false(expr);}
			var = caar(vars);
			if ((direct_memq(var, cp)) || (var == stepper)) {end_temp(sc->w); end_temp(sc->temp5); do_return_false(expr);}
			cp = cons(sc, var, cp);
			sc->temp5 = cp;
			if ((is_pair(cdar(vars))) &&
			    (!do_is_safe(sc, cdar(vars), stepper, cp, combined_vars, has_set)))
			  {end_temp(sc->temp5); end_temp(sc->w); do_return_false(expr);}
		      }
		    end_temp(sc->temp5);
		    end_temp(sc->w);
#if 0
		    if (!do_is_safe(sc, cddr(expr), stepper, cp, combined_vars, has_set))
		      do_return_false(expr);
#endif
		    if ((is_pair(cdddr(expr))) &&
			(!do_is_safe(sc, cdddr(expr), stepper, cp, combined_vars, has_set)))
		      do_return_false(expr);
		  }
		  break;

		case OP_SET:
		  {
		    s7_pointer settee;
		    if ((!is_pair(cdr(expr))) || (!is_pair(cddr(expr))))  /* (set!) or (set! x) */
		      do_return_false(expr);
		    settee = cadr(expr);
		    if (!is_symbol(settee))             /* (set! (...) ...) which is tricky due to setter functions/macros */
		      {
			if ((!is_pair(settee)) || (!is_symbol(car(settee))))
			  do_return_false(expr);
			if (!direct_memq(car(settee), var_list)) /* is it a local var */
			  {
			    const s7_pointer setv = lookup_unexamined(sc, car(settee));
			    if (!((setv) &&
				  ((is_sequence(setv)) ||
				   ((is_c_function(setv)) && (is_safe_procedure(c_function_setter(setv)))))))
			      do_return_false(expr);
			    /* if ((has_set) && (!is_sequence(setv))) (*has_set) = true; */
			    /*    ^ trouble in tmock.scm (opt2_fn not set) -- apparently op_simple_do assumes has_fn which set! lacks */
			  }
			if (has_set) (*has_set) = true;
		      }
		    else
		      {
			const s7_pointer end_and_result = caddr(code); /* sc->code */
			/* I think this is trying to catch (set! end i) [do-test-20 s7test] etc and needs the end-and-result form to check that */
#if 1
			if ((is_pair(end_and_result)) &&
			    (is_pair(car(end_and_result))) &&
			    (!is_syntax(caar(end_and_result))))  /* 10-Jan-24 but why? */
			  {
			    bool result;
			    set_match_symbol(settee);
			    result = tree_match(car(end_and_result));  /* (set! end ...) in some fashion */
			    clear_match_symbol(settee);
			    if (result)
			      {
				if (DO_PRINT)
				  fprintf(stderr, "%s[%d]: %s in %s\n", __func__, __LINE__, display(settee), display_truncated(end_and_result));
				do_return_false(expr);
			      }}
#endif
			if (!direct_memq(settee, var_list)) /* is some local variable being set? */
			  {
			    const s7_pointer val = lookup_unexamined(sc, settee);
			    if (has_set) (*has_set) = true;
			    if ((val) && (is_t_integer(val)) && (!all_ints_here(sc, settee, caddr(expr), step_vars)))
			      {
				if (DO_PRINT)
				  fprintf(stderr, "%s[%d]: %s (%s) not all_ints_here in %s with %s\n", __func__, __LINE__,
					  display(settee), display(val), display_truncated(caddr(expr)), display(step_vars));
				do_return_false(expr);
			      }}}
		    if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		      {
			if (DO_PRINT)
			  fprintf(stderr, "%s[%d]: !do_is_safe %s %s %s %s\n", __func__, __LINE__,
				  display(expr), display(stepper), display(var_list), display(step_vars));
			do_return_false(expr);
		      }
		    if (!safe_stepper_expr(sc, expr, stepper))     /* is step var's value used as the stored value by set!? */
		      { /* but this is safe if (set! loc i) where i is int because it checks and copies */
			if (DO_PRINT)
			  fprintf(stderr, "  %s%s[%d]: !safe_stepper_expr %s with %s%s\n",
				  bold_text, __func__, __LINE__, display(expr), display(stepper), unbold_text);
			do_return_false(expr);
		      }}
		  break;

		case OP_LET_TEMPORARILY:
		  if ((!is_pair(cdr(expr))) ||
		      (!is_pair(cadr(expr))) ||
		      (!is_pair(cddr(expr))))
		    do_return_false(expr);
		  for (s7_pointer cp = cadr(expr); is_pair(cp); cp = cdr(cp))
		    if ((!is_pair(car(cp))) ||
			(!is_pair(cdar(cp))) ||
			(!do_is_safe(sc, cdar(cp), stepper, var_list, step_vars, has_set)))
		      do_return_false(expr);
		  if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		    do_return_false(expr);
		  break;

		case OP_COND:
		  for (s7_pointer cp = cdr(expr); is_pair(cp); cp = cdr(cp))
		    if (!do_is_safe(sc, car(cp), stepper, var_list, step_vars, has_set))
		      do_return_false(expr);
		  break;

		case OP_CASE:
		  if ((!is_pair(cdr(expr))) ||
		      (!do_is_safe(sc, cadr(expr), stepper, var_list, step_vars, has_set)))
		    do_return_false(expr);
		  for (s7_pointer cp = cddr(expr); is_pair(cp); cp = cdr(cp))
		    if ((!is_pair(car(cp))) ||      /* (case x #(123)...) */
			(!do_is_safe(sc, cdar(cp), stepper, var_list, step_vars, has_set)))
		      do_return_false(expr);
		  break;

		case OP_IF: case OP_WHEN: case OP_UNLESS:
		case OP_AND: case OP_OR: case OP_BEGIN:
		case OP_WITH_BAFFLE:
		  if (!do_is_safe(sc, cdr(expr), stepper, var_list, step_vars, has_set))
		    do_return_false(expr);
		  break;

		case OP_WITH_LET:
		  do_return_false(expr); /* 11-Jan-24, this was true!? */

		default:
		  do_return_false(expr);
		}} /* is_syntax(head=car(expr)) */
	  else
	    if (head == sc->quote_function)
	      {
		if ((!is_pair(cdr(expr))) || (!is_null(cddr(expr))))  /* (#_quote . 1) or (#_quote 1 2) etc */
		  do_return_false(expr);
	      }
	    else
	      {
		if ((is_pair(expr)) && (is_pair(cdr(expr))))
		  {
		    if ((is_saver(head)) && (direct_translucent_member(stepper, cdr(expr))))
		      do_return_false(expr);
		    if (is_setter(head)) /* tree_inspect_stepper in tmp? */
		      {
			s7_pointer arg;
			for (arg = cdr(expr); is_pair(cdr(arg)); arg = cdr(arg));
			if ((car(arg) == stepper) ||
			    ((is_pair(car(arg))) &&
			     (((is_saver(caar(arg))) && (direct_memq(stepper, cdar(arg)))) ||
			      ((is_translucent(caar(arg))) && (is_pair(cdar(arg))) && (cadar(arg) == stepper))))) /* is_pair for (write) etc */
			  do_return_false(expr);
		      }}

		if ((is_pair(expr)) && (is_pair(cdr(expr))) &&
		    (is_symbol(head)) &&
		    (!initial_value_is_defined(sc, head)) &&
		    (direct_memq(stepper, cdr(expr))))
		  {
		    const s7_pointer slot = s7_slot(sc, head);
		    if ((!is_slot(slot)) || (!is_applicable(slot_value(slot)))) /* expr: '(=> () ...) */
		      do_return_false(expr);
		    if ((is_saver(slot_value(slot))) && /* || (is_translucent(slot_value(slot)))) && */
			(direct_translucent_member(stepper, cdr(expr))))
		      do_return_false(expr);
		  }

		{ /* if a macro check both expr and the macro body for the stepper */
		  const s7_pointer val = (is_symbol(head)) ? lookup_unexamined(sc, head) : head; /* head is car(expr) 200 lines back (!) */
		  if ((val) && (is_either_macro(val)) && (!is_setter(val)))
		    {
		      if (tree_memq_1(sc, stepper, expr))
			do_return_false(expr);
		      if (tree_including_quote_memq(sc, stepper, closure_body(val)))
			do_return_false(expr);
		      return(true);
		    }}

		if (!is_optimized(expr))
		  do_return_false(expr);
		if (optimize_op(expr) == OP_UNKNOWN_NP) /* tmac, (mx 1 (3 4 5)) */
		  do_return_false(expr);
		if (!do_is_safe(sc, cdr(expr), stepper, var_list, step_vars, has_set))
		  do_return_false(expr);

		if (is_setter(head))
		  {
		    /* (hash-table-set! ht i 0): caddr is being saved, so this is not safe; similarly (vector-set! v 0 i) etc */
		    if ((has_set) &&
			(!direct_memq(cadr(expr), var_list)) &&   /* non-local is being changed */
			((cadr(expr) == stepper) ||               /* stepper is being set? */
			 (!is_pair(cddr(expr))) ||
			 (!is_pair(cdddr(expr))) ||
			 (is_pair(cddddr(expr))) ||
			 ((head == sc->hash_table_set_symbol) && (caddr(expr) == stepper)) ||
			 (cadddr(expr) == stepper) ||             /* used to check is_symbol here and above but that's unnecessary */
			 ((is_pair(cadddr(expr))) && (s7_tree_memq(sc, stepper, cadddr(expr))))))
		      (*has_set) = true;
		    /* and also set stepper unsafe? and also any other steppers */
		    /* need a way to lock unsafe_stepper -- maybe set safe, clear here, do not set elsewhere */

		    if (!do_is_safe(sc, cddr(expr), stepper, var_list, step_vars, has_set))
		      do_return_false(expr);
		    if (!safe_stepper_expr(sc, expr, stepper))
		      do_return_false(expr);
		  }}}}
  return(true);
}











#if CYCLE_DEBUGGING
  static char *base = NULL, *min_char = NULL;
#endif









bool has_safe_steppers(s7_scheme *sc, s7_pointer let)
{
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    {
      const s7_pointer val = slot_value(slot);
      if (slot_has_expression(slot))
	{
	  const s7_pointer step_expr = T_Pair(slot_expression(slot));
	  if (is_safe_stepper_expr(step_expr))
	    {
	      if (is_t_integer(val))
		{
		  if (is_int_optable(step_expr))
		    set_safe_stepper(slot);
		  else
		    if (no_int_opt(step_expr))
		      clear_safe_stepper(slot);
		    else
		      {
			sc->pc = 0;
			if (int_optimize(sc, step_expr))
			  {
			    set_safe_stepper(slot);
			    set_is_int_optable(step_expr);
			  }
			else
			  {
			    clear_safe_stepper(slot);
			    set_no_int_opt(step_expr);
			  }}}
	      else
		if (is_small_real(val))
		  {
		    if (is_float_optable(step_expr))
		      set_safe_stepper(slot);
		    else
		      if (no_float_opt(step_expr))
			clear_safe_stepper(slot);
		      else
			{
			  sc->pc = 0;
			  if (float_optimize(sc, step_expr))
			    {
			      set_safe_stepper(slot);
			      set_is_float_optable(step_expr);
			    }
			  else
			    {
			      clear_safe_stepper(slot);
			      set_no_float_opt(step_expr);
			    }}}
		else set_safe_stepper(slot);  /* ?? shouldn't this check types ?? */
	    }}
      else
	{
	  if (is_t_real(val))
	    slot_set_value(slot, make_real(sc, real(val)));         /* 2-Mar-25 was mutable?  this is not a stepper, just a do local with no step expr */
	  else
	    if (is_t_integer(val))
	      slot_set_value(slot, make_integer(sc, integer(val))); /* same as above */
	  set_safe_stepper(slot);
	}
      if (!is_safe_stepper(slot))
	return(false);
    }
  return(true);
}

bool copy_if_end_ok(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int i, s7_pointer endp, s7_pointer stepper)
{
  if ((fn_proc(endp) == g_num_eq_2) && (is_symbol(cadr(endp))) && (is_symbol(caddr(endp))))
    {
      s7_pointer end_slot = s7_t_slot(sc, (cadr(endp) == slot_symbol(stepper)) ? caddr(endp) : cadr(endp));
      if ((is_slot(end_slot)) && (is_t_integer(slot_value(end_slot))))
	{
	  copy_to_same_type(sc, dest, source, i, integer(slot_value(end_slot)), i);
	  return(true);
	}}
  return(false);
}
#include "s7_macro_part2_24.h"
#line 7161 "s7.c"
static bool op_f_np_1(s7_scheme *sc)
{
  s7_pointer slot = gc_protected1(sc);
  if (is_multiple_value(sc->value))
    {
      s7_pointer p, last_slot = slot;
      for (p = sc->value; (is_pair(p)) && (is_not_slot_end(slot)); p = cdr(p), last_slot = slot, slot = next_slot(slot))
	if (is_rest_slot(slot))
	  {
	    if (slot_value(slot) == sc->undefined)
	      slot_set_value(slot, copy_proper_list(sc, p));
	    else slot_set_value(slot, pair_append(sc, slot_value(slot), copy_proper_list(sc, p)));
	    p = sc->nil;
	    break;
	  }
	else slot_set_value(slot, car(p));
      if (is_pair(p))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "not enough arguments: ((lambda ~S ...)~{~^ ~S~})", 48),
			     cadar(sc->code), cdr(sc->code)));
      slot = last_slot; /* snd-test 22 grani */
    }
  else /* not mv */
    if (!is_rest_slot(slot))
      slot_set_value(slot, sc->value);
    else
      if (slot_value(slot) == sc->undefined)
	slot_set_value(slot, list_1(sc, sc->value));
      else slot_set_value(slot, pair_append(sc, slot_value(slot), list_1(sc, sc->value)));
  {
    const s7_pointer arg = gc_protected2(sc);
    if (is_pair(arg))
      {
	if ((!is_not_slot_end(next_slot(slot))) && (!is_rest_slot(slot)))
	  error_nr(sc, sc->wrong_number_of_args_symbol,
		   set_elist_3(sc, wrap_string(sc, "too many arguments: ((lambda ~S ...)~{~^ ~S~})", 46),
			       cadar(sc->code), cdr(sc->code)));
	set_gc_protected1(sc, (is_rest_slot(slot)) ? slot : next_slot(slot));
	set_gc_protected2(sc, cdr(arg));
	push_stack_direct(sc, OP_F_NP_1); /* sc->args=e, sc->code from start */
	sc->code = car(arg);
	return(true);
      }}
  if (is_not_slot_end(next_slot(slot)))
    {
      if (!is_rest_slot(next_slot(slot)))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "not enough arguments: ((lambda ~S ...)~{~^ ~S~})", 48),
			     cadar(sc->code), cdr(sc->code)));
      if (slot_value(next_slot(slot)) == sc->undefined)
	slot_set_value(next_slot(slot), sc->nil);
    }
  {
    s7_pointer let = sc->args;
    let_set_id(let, ++sc->let_number);
    set_curlet(sc, let);
    update_symbol_ids(sc, let);
  }
  sc->code = cddar(sc->code);
  unstack_gc_protect(sc);
  return(false);
}



static void op_closure_star_ka(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  const s7_pointer par = car(closure_pars(func));
  sc->value = fx_call(sc, cddr(code));
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), (is_pair(par)) ? car(par) : par, sc->value));
  sc->code = T_Pair(closure_body(func));
}

static void op_closure_star_a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer par1;
  const s7_pointer func = opt1_lambda(code);
  sc->value = fx_call(sc, cdr(code));
  if ((is_symbol_and_keyword(sc->value)) &&
      (!sc->accept_all_keyword_arguments))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_4(sc, keyword_value_missing_string, closure_name(sc, opt1_lambda(code)), sc->value, code));
  par1 = car(closure_pars(func));
  set_curlet(sc, make_let_with_slot(sc, closure_let(func), (is_pair(par1)) ? car(par1) : par1, sc->value));
  if (closure_star_arity_to_int(sc, func) > 1)
    {
      s7_pointer last_slot = let_slots(sc->curlet);
      const s7_int id = let_id(sc->curlet);
      for (s7_pointer p1 = cdr(closure_pars(func)); is_pair(p1); p1 = cdr(p1))
	{
	  s7_pointer par = car(p1);
	  if (is_pair(par))
	    last_slot = add_slot_checked_at_end(sc, id, last_slot, car(par), (is_pair(cadr(par))) ? cadadr(par) : cadr(par)); /* possible quoted list as default value */
	  else last_slot = add_slot_checked_at_end(sc, id, last_slot, par, sc->F);
	}}
  sc->code = T_Pair(closure_body(func));
}

static inline bool op_closure_star_na(s7_scheme *sc, s7_pointer code)
{
  /* check_stack_size(sc); */
  if (is_pair(cdr(code)))
    {
      sc->w = cdr(code);               /* args aren't evaluated yet */
      sc->args = make_list(sc, opt3_arglen(cdr(code)), sc->unused);
      for (s7_pointer p = sc->args, old_args = sc->w; is_pair(p); p = cdr(p), old_args = cdr(old_args))
	set_car(p, fx_call(sc, old_args));
      sc->w = sc->unused;
    }
  else sc->args = sc->nil;
  sc->code = opt1_lambda(code);
  set_curlet(sc, inline_make_let(sc, closure_let(sc->code)));
  return(apply_unsafe_closure_star_1(sc));
}


/* -------------------------------- eval -------------------------------- */

static void op_thunk(s7_scheme *sc)                  /* sc->code: (generate-leaves) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let(sc, closure_let(func)));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_thunk_o(s7_scheme *sc)                /* sc->code: (h) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let(sc, closure_let(func)));
  sc->code = car(closure_body(func));
}

static void op_safe_thunk(s7_scheme *sc)             /* no let needed, sc->code: (fc) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, closure_let(func));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static s7_pointer op_safe_thunk_a(s7_scheme *sc, s7_pointer code) /* sc->code: (get-ds) */
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, closure_let(func));
  return(fx_call(sc, closure_body(func)));
}

static void op_thunk_any(s7_scheme *sc)              /* sc->code: (make-hook) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, make_let_with_slot(sc, closure_let(func), closure_pars(func), sc->nil));
  sc->code = closure_body(func);
}

static void op_safe_thunk_any(s7_scheme *sc)         /* sc->code: (m3) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, closure_let(func));
  slot_set_value(let_slots(sc->curlet), sc->nil);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static void op_closure_s(s7_scheme *sc)              /* sc->code: (func hook) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin_unchecked(sc);
}

static inline void op_closure_s_o(s7_scheme *sc)      /* sc->code: (recompose-1 n) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}


static Inline void inline_op_closure_a(s7_scheme *sc) /* used twice in eval, sc->code: (recompose-1 (- n 1)) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  sc->value = fx_call(sc, cdr(sc->code));
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(func), car(closure_pars(func)), sc->value));
  sc->code = T_Pair(closure_body(func));
}


static void op_closure_p(s7_scheme *sc)             /* sc->code: (uncaller (hook 'code)) */
{
  check_stack_size(sc);
  push_stack_no_args(sc, OP_CLOSURE_P_1, opt1_lambda(sc->code));
  sc->code = cadr(sc->code);
}

static void op_closure_p_1(s7_scheme *sc)           /* sc->code: symbol->object */
{
  set_curlet(sc, inline_make_let_with_slot(sc, closure_let(sc->code), car(closure_pars(sc->code)), sc->value));
  sc->code = T_Pair(closure_body(sc->code));
}


static void op_closure_ap(s7_scheme *sc)            /* sc->code: (ack1 (- m 1) (ack1 m (- n 1))) */
{
  const s7_pointer code = sc->code;
  sc->args = fx_call(sc, cdr(code));
  /* (hook-push (undo-hook ind 0) (lambda (hook) (set! u0 #t))) -> #<unused>
   *    g_undo_hook calls s7_eval_c_string so it obviously should be declared unsafe!
   */
  push_stack(sc, OP_CLOSURE_AP_1, opt1_lambda(sc->code), sc->args);
  sc->code = caddr(code);
}

static void op_closure_ap_1(s7_scheme *sc)          /* sc->code: 1 */
{
  /* sc->value is presumably the "P" argument value, "A" is sc->args->sc->code above (sc->args here is opt1_lambda(original sc->code)) */
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(sc->args), car(closure_pars(sc->args)), sc->code, cadr(closure_pars(sc->args)), sc->value));
  sc->code = T_Pair(closure_body(sc->args));
}

static void op_closure_pa(s7_scheme *sc)            /* sc->code: (f-1 (lambda (b) (+ b 1)) 2) */
{
  const s7_pointer code = sc->code;
  sc->args = fx_call(sc, cddr(code));
  check_stack_size(sc);
  push_stack(sc, OP_CLOSURE_PA_1, sc->args, opt1_lambda(sc->code)); /* "p" can be self-call changing func locally! so pass opt1_lambda(sc->code), not sc->code */
  sc->code = cadr(code);
}

static void op_closure_pa_1(s7_scheme *sc)         /* sc->code: #<lambda (x a)> */
{
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(sc->code), car(closure_pars(sc->code)), sc->value, cadr(closure_pars(sc->code)), sc->args));
  sc->code = T_Pair(closure_body(sc->code));
}

static void op_closure_pp(s7_scheme *sc)           /* sc->code: (loop (xf) (yf)) */
{
  check_stack_size(sc);
  push_stack(sc, OP_CLOSURE_PP_1, opt1_lambda(sc->code), sc->code);
  sc->code = cadr(sc->code);
}

static void op_closure_pp_1(s7_scheme *sc)         /* sc->code: as above */
{
  push_stack(sc, OP_CLOSURE_AP_1, sc->args, sc->value);
  sc->code = caddr(sc->code);
}


static void op_any_closure_3p(s7_scheme *sc)     /* sc->code: (g-1 (lambda (b c) (+ b c)) 2 3) */
{
  s7_pointer args = cdr(sc->code); /* sc->code: e.g. s7test (recompose 32 (lambda (a) (cons 1 a)) ()) */
  if (has_fx(args))
    {
      sc->args = fx_call(sc, args);
      args = cdr(args);
      if (has_fx(args))
	{
	  stack_end_code(sc) = opt1_lambda(sc->code); /* save func before arg evaluation: a recursive call can overwrite opt1 */
	  stack_end_args(sc) = sc->args; /* stack[args] == arg1 to closure) */
	  stack_end_op(sc) = (s7_pointer)(opcode_t)(OP_ANY_CLOSURE_3P_3);
	  sc->stack_end += 4;
	  set_stack_protected3(sc, fx_call(sc, args), OP_ANY_CLOSURE_3P_3); /* set stack_let */
	  /* (i.e. stack[curlet] == arg2 of closure), fx_call might push_stack gc_protect etc, so push_stack via +4 before it */
	  sc->code = cadr(args);
	}
      else
	{
	  push_stack_direct(sc, OP_ANY_CLOSURE_3P_2); /* arg1 == stack[args] */
	  sc->code = car(args);
	}}
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_3P_1);
      sc->code = car(args);
    }
}

static bool closure_3p_end(s7_scheme *sc, s7_pointer args) /* sc->code: (dpb (byte 4 5) (byte 6 7) (byte 8 9)) */
{
  if (has_fx(args))
    {
      const s7_pointer func = opt1_lambda(sc->code);
      gc_protect_2_via_stack(sc, sc->args, sc->value); /* sc->args == arg1, sc->value == arg2 */
      set_gc_protected3(sc, fx_call(sc, args));
      if (is_safe_closure(func))
	set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc)));
      else make_let_with_three_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc));
      unstack_gc_protect(sc);
      sc->code = T_Pair(closure_body(func));
      return(true);
    }
  push_stack(sc, OP_ANY_CLOSURE_3P_3, sc->args, opt1_lambda(sc->code)); /* save func before arg evaluation */
  set_stack_protected3(sc, sc->value, OP_ANY_CLOSURE_3P_3); /* set stack_let, arg2 == curlet stack loc */
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_3p_1(s7_scheme *sc) /* sc->code: as above */
{
  const s7_pointer args = cddr(sc->code);
  sc->args = sc->value; /* (arg1 of closure) sc->value can be clobbered by fx_call? */
  if (has_fx(args))
    {
      sc->value = fx_call(sc, args);
      return(closure_3p_end(sc, cdr(args)));
    }
  push_stack_direct(sc, OP_ANY_CLOSURE_3P_2);
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_3p_2(s7_scheme *sc) {return(closure_3p_end(sc, cdddr(sc->code)));}

static void op_any_closure_3p_3(s7_scheme *sc) /* sc->code: as above */
{
  /* display(obj) will not work here because sc->curlet is being used as arg2 of the closure3 */
  const s7_pointer func = sc->code;  /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  if (is_safe_closure(func))
    set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), sc->args, sc->curlet, sc->value));
  else make_let_with_three_slots(sc, func, sc->args, sc->curlet, sc->value);
  sc->code = T_Pair(closure_body(func));
}

static void op_any_closure_4p(s7_scheme *sc)  /* sc->code: (lpb -1 1 (byte 4 5) 3) */
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  if (has_fx(args))
    {
      gc_protect_via_stack(sc, fx_call(sc, args));
      args = cdr(args);
      if (has_fx(args))
	{
	  set_gc_protected2(sc, fx_call(sc, args));
	  args = cdr(args);
	  if (has_fx(args))
	    {
	      set_gc_protected3(sc, fx_call(sc, args));
	      push_stack(sc, OP_ANY_CLOSURE_4P_4, sc->unused, opt1_lambda(sc->code)); /* save func before arg evaluation */
	      sc->code = cadr(args);
	    }
	  else
	    {
	      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
	      sc->code = car(args);
	    }}
      else
	{
	  stack_end_args(sc) = sc->unused; /* copy_stack dangling pair */
	  push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_2);
	  sc->code = car(args);
	}}
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_1);
      sc->code = car(args);
    }
}

static bool closure_4p_end(s7_scheme *sc, s7_pointer args) /* sc->code: as above */
{
  if (has_fx(args))
    {
      const s7_pointer func = opt1_lambda(sc->code);
      sc->args = fx_call(sc, args);
      if (is_safe_closure(func))
	set_curlet(sc, update_let_with_four_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->args));
      else make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->args);
      sc->code = T_Pair(closure_body(func));
      unstack_gc_protect(sc);
      return(true);
    }
  push_stack(sc, OP_ANY_CLOSURE_4P_4, sc->unused, opt1_lambda(sc->code)); /* save func before arg evaluation */
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_4p_1(s7_scheme *sc) /* sc->code: as above */
{
  s7_pointer args = cddr(sc->code);
  gc_protect_via_stack(sc, sc->value);
  if (has_fx(args))
    {
      set_gc_protected2(sc, fx_call(sc, args));
      args = cdr(args);
      if (has_fx(args))
	{
	  set_gc_protected3(sc, fx_call(sc, args));
	  return(closure_4p_end(sc, cdr(args)));
	}
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
      sc->code = car(args);
    }
  else
    {
      push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_2);
      sc->code = car(args);
    }
  return(false);
}

static bool op_any_closure_4p_2(s7_scheme *sc)         /* sc->code: as above */
{
  const s7_pointer args = cdddr(sc->code);
  set_gc_protected2(sc, sc->value);
  if (has_fx(args))
    {
      set_gc_protected3(sc, fx_call(sc, args));
      return(closure_4p_end(sc, cdr(args)));
    }
  push_stack_no_args_direct(sc, OP_ANY_CLOSURE_4P_3);
  sc->code = car(args);
  return(false);
}

static bool op_any_closure_4p_3(s7_scheme *sc)        /* sc->code: as above */
{
  set_gc_protected3(sc, sc->value);
  return(closure_4p_end(sc, cddddr(sc->code)));
}

static inline void op_any_closure_4p_4(s7_scheme *sc) /* sc->code: saved closure */
{
  const s7_pointer func = sc->code;  /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  if (is_safe_closure(func))
    set_curlet(sc, update_let_with_four_slots(sc, closure_let(func), gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->value));
  else make_let_with_four_slots(sc, func, gc_protected1(sc), gc_protected2(sc), gc_protected3(sc), sc->value);
  sc->code = T_Pair(closure_body(func));
  unstack_gc_protect(sc);
}


static inline void op_closure_ss(s7_scheme *sc)      /* sc->code: (A k B) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func),
					        car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					        cadr(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static inline void op_closure_ss_o(s7_scheme *sc)       /* sc->code: (c1 s i) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func),
					        car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					        cadr(closure_pars(func)), lookup(sc, opt2_sym(sc->code))));
  sc->code = car(closure_body(func));
}


static void op_closure_sc(s7_scheme *sc)                /* sc->code: (read-in-radix str 32) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), lookup(sc, cadr(sc->code)),
					 cadr(closure_pars(func)), opt2_con(sc->code)));
  sc->code = T_Pair(closure_body(func));
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(sc->code)));
  sc->code = car(sc->code);
}

static inline void op_closure_sc_o(s7_scheme *sc)       /* sc->code: (f-1 abs 2) */
{
  const s7_pointer func = opt1_lambda(sc->code);
  check_stack_size(sc);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), lookup(sc, cadr(sc->code)),
						cadr(closure_pars(func)), opt2_con(sc->code)));
  sc->code = car(closure_body(func));
}

static void op_closure_3s(s7_scheme *sc)                /* sc->code: (walk-rest caller form let) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cdr(args);
  make_let_with_three_slots(sc, func, arg1_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_3s_o(s7_scheme *sc)       /* sc->code: (pretty-print-1 obj port column) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cdr(args);
  make_let_with_three_slots(sc, func, arg1_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = car(closure_body(func));
}

static void op_closure_4s(s7_scheme *sc)               /* sc->code: (Cholesky:add-element P L i j) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_four_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static inline void op_closure_4s_o(s7_scheme *sc)           /* sc->code: (make-collector into oper tail head) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_four_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args))); /* sets sc->curlet */
  sc->code = car(closure_body(func));
}

static void op_closure_5s(s7_scheme *sc) /* .1 in lg but this is marginal -- adds two ops etc, sc->code: (key-parse-clause d mode args argn user) */
{
  s7_pointer args = cdr(sc->code);
  const s7_pointer arg1_val = lookup(sc, car(args)), arg2_val = lookup(sc, cadr(args));
  const s7_pointer func = opt1_lambda(sc->code);
  args = cddr(args);
  make_let_with_five_slots(sc, func, arg1_val, arg2_val, lookup(sc, car(args)), lookup(sc, cadr(args)), lookup(sc, caddr(args))); /* sets sc->curlet */
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}


static void op_closure_aa(s7_scheme *sc)                 /* sc->code: (substring? "hiho" "test hih") */
{
  s7_pointer args = cdr(sc->code), body;
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  sc->value = fx_call(sc, args);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), sc->value, cadr(closure_pars(func)), sc->code));
  body = T_Pair(closure_body(func));
  check_stack_size(sc);
  push_stack_no_args(sc, sc->begin_op, T_Pair(cdr(body)));
  sc->code = car(body);
}

static Inline void inline_op_closure_aa_o(s7_scheme *sc) /* called once in eval, b cb left lg list, sc->code: (ack1 m (- n 1)) */
{
  const s7_pointer args = cdr(sc->code);
  const s7_pointer func = opt1_lambda(sc->code);
  sc->code = fx_call(sc, cdr(args));
  sc->value = fx_call(sc, args);
  set_curlet(sc, inline_make_let_with_two_slots(sc, closure_let(func), car(closure_pars(func)), sc->value, cadr(closure_pars(func)), sc->code));
  sc->code = car(closure_body(func));
}

static /* inline */ void op_closure_fa(s7_scheme *sc) /* "inline" matters perhaps in texit.scm, sc->code: (f8 (lambda (x) (+ x 1)) 1) */
{
  s7_pointer new_clo;
  const s7_pointer code = sc->code;
  const s7_pointer farg = opt2_pair(code);             /* cdadr(code), '((a . b) (cons a b)) for (lambda (a . b) (cons a b)) */
  const s7_pointer aarg = fx_call(sc, cddr(code));
  const s7_pointer func = opt1_lambda(code);           /* outer func */
  const s7_pointer func_pars = closure_pars(func);     /* outer func pars (not the arglist of the applied func) */
  sc->value = inline_make_let_with_two_slots(sc, closure_let(func), car(func_pars), sc->F, cadr(func_pars), aarg);
  new_clo = make_closure_unchecked(sc, car(farg), cdr(farg), T_CLOSURE | ((!s7_is_proper_list(sc, car(farg))) ? T_COPY_ARGS : 0), CLOSURE_ARITY_NOT_SET);
  /* this is checking the called closure arglist (see op_lambda), arity<0 probably not usable since "f" in "fa" is a parameter */
  slot_set_value(let_slots(sc->value), new_clo);       /* this order allows us to use make_closure_unchecked */
  set_curlet(sc, sc->value);
  sc->code = car(closure_body(func));
}


static /* inline */ void op_closure_ns(s7_scheme *sc) /* called once in eval, lg?, sc->code: (A k B x1 x2 x3 x4 x5) */
{
  /* in this case, we have just lambda (not lambda*), and no dotted arglist,
   *   and no accessed symbols in the arglist, and we know the arglist matches the parameter list.
   */
  s7_pointer args = cdr(sc->code), last_slot;
  const s7_pointer func = opt1_lambda(sc->code);
  const s7_pointer pars = closure_pars(func);
  const s7_pointer let = inline_make_let(sc, closure_let(func));
  const s7_int id = let_id(let);
  begin_temp(sc->y, let);
  add_slot_unchecked(sc, let, car(pars), lookup(sc, car(args)), id);
  last_slot = let_slots(let);
  args = cdr(args);
  for (s7_pointer p1 = cdr(pars); is_pair(p1); p1 = cdr(p1), args = cdr(args))
    last_slot = add_slot_at_end(sc, id, last_slot, car(p1), lookup(sc, car(args))); /* main such call in lt (fx_s is 1/2, this is 1/5 of all calls) */
  set_curlet(sc, let);
  end_temp(sc->y);
  sc->code = T_Pair(closure_body(func));
  if_pair_set_up_begin(sc);
}

static void op_closure_ass(s7_scheme *sc) /* possibly inline b, sc->code: (recompose 32 reverse x) */
