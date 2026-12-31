/* Inline translation-unit fragment: s7_inline_rec_exec.h (moved verbatim from src/s7.c).
 * Included at original position; single translation unit and symbol linkage preserved. */
#line 8108
#line 8140 "s7.c"
s7_pointer op_recur_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  const opt_pid_t choice = opinit_if_a_a_opla_laq(sc, code);
  const bool a_op = true_is_done(code);
  tick_tc(sc, OP_RECUR_IF_A_A_opLA_LAq);
  if ((choice == opt_int) || (choice == opt_int_0))
    {
      if (choice == opt_int_0)
	return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opla_laq_0(sc) : oprec_i_if_a_opla_laq_a_0(sc)));
      return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opla_laq(sc) : oprec_i_if_a_opla_laq_a(sc)));
    }
  if (choice == opt_ptr)
    return((a_op) ? oprec_if_a_a_opla_laq(sc) : oprec_if_a_opla_laq_a(sc));
  return(make_real(sc, (a_op) ? oprec_d_if_a_a_opla_laq(sc) : oprec_d_if_a_opla_laq_a(sc)));
}


/* -------- if_a_a_opl2a_l2aq -------- */




s7_pointer op_recur_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opl2a_l2aq(sc, code);
  return(oprec_if_a_a_opl2a_l2aq(sc));
}


/* -------- if_a_a_opl3a_l3aq -------- */




s7_pointer op_recur_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opl3a_l3aq(sc, code);
  return(oprec_if_a_a_opl3a_l3aq(sc));
}


/* -------- if_a_a_if_a_a_opla_laq -------- */



s7_pointer op_recur_if_a_a_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opla_laq(sc, code);
  return(oprec_if_a_a_if_a_a_opla_laq(sc));
}


/* -------- if_a_a_if_a_a_opl2a_l2aq -------- */



s7_pointer op_recur_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opl2a_l2aq(sc, code);
  return(oprec_if_a_a_if_a_a_opl2a_l2aq(sc));
}


/* -------- if_a_a_if_a_a_opl3a_l3aq -------- */



s7_pointer op_recur_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_if_a_a_opl3a_l3aq(sc, code);
  return(oprec_if_a_a_if_a_a_opl3a_l3aq(sc));
}


/* -------- if_a_a_opa_laq and if_a_opa_laq_a -------- */













s7_pointer op_recur_if_a_a_opa_laq(s7_scheme *sc, s7_pointer code)
{
  const bool a_op = true_is_done(code);
  const bool la_op = a_is_cadr(rec_call_clause(code));
  opt_pid_t choice = opinit_if_a_a_opa_laq(sc, code);
  tick_tc(sc, OP_RECUR_IF_A_A_opA_LAq);
  if (choice == opt_int)
    return(make_integer(sc, (a_op) ? oprec_i_if_a_a_opa_laq(sc) : oprec_i_if_a_opa_laq_a(sc)));
  if (a_op)
    return((la_op) ? oprec_if_a_a_opa_laq(sc) : oprec_if_a_a_opla_aq(sc));
  return((la_op) ? oprec_if_a_opa_laq_a(sc) : oprec_if_a_opla_aq_a(sc));
}


/* -------- if_a_a_opa_l2aq -------- */



s7_pointer op_recur_if_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_l2aq(sc, code);
  return(oprec_if_a_a_opa_l2aq(sc));
}


/* -------- if_a_a_opa_l3aq -------- */



s7_pointer op_recur_if_a_a_opa_l3aq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_l3aq(sc, code);
  return(oprec_if_a_a_opa_l3aq(sc));
}


/* -------- if_a_a_opa_la_laq -------- */



s7_pointer op_recur_if_a_a_opa_la_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opa_la_laq(sc, code);
  return(oprec_if_a_a_opa_la_laq(sc));
}


/* -------- if_a_a_opla_la_laq -------- */



s7_pointer op_recur_if_a_a_opla_la_laq(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_opla_la_laq(sc, code);
  return(oprec_if_a_a_opla_la_laq(sc));
}

/* -------- if_a_a_and_a_l2a_l2a -------- */



s7_pointer op_recur_if_a_a_and_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  opinit_if_a_a_and_a_l2a_l2a(sc, code);
  return(oprec_if_a_a_and_a_l2a_l2a(sc));
}


/* -------- cond_a_a_a_a_opa_l2aq -------- */



s7_pointer op_recur_cond_a_a_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opinit_cond_a_a_a_a_opa_l2aq(sc, code);
  return(oprec_cond_a_a_a_a_opa_l2aq(sc));
}


/* -------- cond_a_a_a_l2a_opa_l2aq -------- */



s7_pointer op_recur_if_a_a_if_a_l2a_opa_l2aq(s7_scheme *sc, s7_pointer code) /* if version, same logic as cond above */
{
  opinit_cond_a_a_a_l2a_opa_l2aq(sc, code);
  return(oprec_cond_a_a_a_l2a_opa_l2aq(sc));
}

/* -------- cond_a_a_a_l2a_lopa_l2aq -------- */








s7_pointer op_recur_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc, s7_pointer code)
{
  opt_pid_t choice = opinit_cond_a_a_a_l2a_lopa_l2aq(sc, code);
  tick_tc(sc, OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq);
  if (choice != opt_ptr)
    return(make_integer(sc, (choice == opt_int) ? oprec_i_cond_a_a_a_l2a_lopa_l2aq(sc) : oprec_i_cond_a_a_a_l2a_lopa_l2aq_0(sc)));
  return(oprec_cond_a_a_a_l2a_lopa_l2aq(sc));
}

/* -------- and_a_or_a_l2a_l2a -------- */



s7_pointer op_recur_and_a_or_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  opinit_and_a_or_a_l2a_l2a(sc, code);
  return(oprec_and_a_or_a_l2a_l2a(sc));
}


/* -------------------------------- */
static void op_safe_c_p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_P_1);
  sc->code = T_Pair(cadr(sc->code));
}

static void op_safe_c_p_1(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, sc->value));}

static void op_safe_c_ssp(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_SSP_1);
  sc->code = opt3_pair(sc->code);
}

static void op_safe_c_ssp_1(s7_scheme *sc)
{
  set_car(sc->t3_3, sc->value);
  set_car(sc->t3_1, lookup(sc, cadr(sc->code)));
  set_car(sc->t3_2, lookup(sc, caddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static void op_s(s7_scheme *sc)
{
  sc->code = lookup(sc, car(sc->code));
  if (!is_applicable(sc->code))
    apply_error_nr(sc, sc->code, sc->nil);
  sc->args = sc->nil; /* op_s -> apply, so we'll apply sc->code to sc->args */
}

static bool op_s_g(s7_scheme *sc)
{
  const s7_pointer code = sc->code;
  sc->code = lookup_checked(sc, car(code));
  if ((is_c_function(sc->code)) &&
      (c_function_min_args(sc->code) == 1) &&
      (!needs_copied_args(sc->code)))
    {
      sc->value = c_function_call(sc->code)(sc, with_list_t1(sc, (is_symbol(cadr(code))) ? lookup_checked(sc, cadr(code)) : cadr(code)));
      return(true); /* continue */
    }
  if (!is_applicable(sc->code))
    apply_error_nr(sc, sc->code, cdr(code));
  if (dont_eval_args(sc->code))
    sc->args = cdr(code);
  else
    {
      const s7_pointer val = (is_symbol(cadr(code))) ? lookup_checked(sc, cadr(code)) : cadr(code);
      sc->args = (needs_copied_args(sc->code)) ? list_1(sc, val) : set_plist_1(sc, val);
    }
  return(false);
}

static bool op_x_a(s7_scheme *sc, s7_pointer func)
{
  if ((((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 1))) ||
       ((type(func) == T_C_RST_NO_REQ_FUNCTION) && (!has_even_args(func)))) &&
      (!needs_copied_args(func)))
    {
      sc->value = c_function_call(func)(sc, with_list_t1(sc, fx_call(sc, cdr(sc->code))));
      return(true);
    }
  if (is_any_vector(func))
    {
      sc->args = set_plist_1(sc, fx_call(sc, cdr(sc->code)));
      sc->code = func;
      apply_vector(sc);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(sc->code));
  if (dont_eval_args(func))
    sc->args = cdr(sc->code); /* list_1(sc, cadr(sc->code)); */
  else
    if (!needs_copied_args(func))
      sc->args = set_plist_1(sc, fx_call(sc, cdr(sc->code)));
    else
      {
	sc->args = fx_call(sc, cdr(sc->code));
	sc->args = list_1(sc, sc->args);
      }
  sc->code = func;
  return(false); /* goto APPLY */
}

static bool op_x_sc(s7_scheme *sc, s7_pointer func)
{
  const s7_pointer code = sc->code;
  if (((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 2))) ||
      (type(func) == T_C_RST_NO_REQ_FUNCTION)) /* ((L 'abs) x 0.0001) where 'abs is '* in timp.scm */
    {
      if (!needs_copied_args(func))
	{
	  sc->value = c_function_call(func)(sc, set_plist_2(sc, lookup_checked(sc, cadr(code)), caddr(code)));
	  return(true);
	}
      sc->args = list_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
      sc->value = c_function_call(func)(sc, sc->args);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(code));
  if (dont_eval_args(func))
    sc->args = list_2(sc, cadr(code), caddr(code));
  else
    if (!needs_copied_args(func))
      sc->args = set_plist_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
    else sc->args = list_2(sc, lookup_checked(sc, cadr(code)), caddr(code));
  sc->code = func;
  return(false); /* goto APPLY */
}

static bool op_x_aa(s7_scheme *sc, s7_pointer func)
{
  const s7_pointer code = sc->code;
  if (((type(func) == T_C_FUNCTION) && (c_function_is_aritable(func, 2))) ||
      (type(func) == T_C_RST_NO_REQ_FUNCTION))
    {
      if (!needs_copied_args(func))
	{
	  set_car(sc->elist_7, fx_call(sc, cdr(code))); /* heh heh... (I'm going to regret this someday) */
	  sc->value = fx_call(sc, cddr(code));
	  sc->value = c_function_call(func)(sc, with_list_t2(sc, car(sc->elist_7), sc->value));
	  set_car(sc->elist_7, sc->F);
	  return(true);
	}
      sc->args = fx_call(sc, cddr(code));
      sc->args = list_2(sc, sc->value = fx_call(sc, cdr(code)), sc->args);
      sc->value = c_function_call(func)(sc, sc->args);
      return(true);
    }
  if (!is_applicable(func))
    apply_error_nr(sc, func, cdr(code));
  if (dont_eval_args(func))
    sc->args = list_2(sc, cadr(code), caddr(code));
  else
    {
      sc->args = fx_call(sc, cddr(code));
      if (!needs_copied_args(func))
	sc->args = set_plist_2(sc, fx_call(sc, cdr(code)), sc->args);
      else sc->args = list_2(sc, sc->value = fx_call(sc, cdr(code)), sc->args);
    }
  sc->code = func;
  return(false); /* goto APPLY */
}

static void op_p_s_1(s7_scheme *sc)
{
  /* we get multiple values here (from op calc = "p" not "s") but don't need to handle it ourselves:
   *   let v be #(#_abs), so ((v 0) -2), (v 0 -2), ((values v 0) -2), and (((values v 0)) -2) are all 2
   *      or: (define (f1) (values vector-ref (vector 1 2 3))) (define arg 1) (define (f2) ((f1) arg)) (f2) (f2)
   *   so apply calls apply_pair which handles multiple values explicitly.
   */
  if (dont_eval_args(sc->value))
    sc->args = cdr(sc->code);
  else
    {
      sc->args = lookup_checked(sc, cadr(sc->code));
      sc->args = (needs_copied_args(sc->value)) ? list_1(sc, sc->args) : set_plist_1(sc, sc->args);
    }
  sc->code = sc->value; /* goto APPLY */
}

static void op_safe_c_star_na(s7_scheme *sc)
{
  sc->args = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  for (s7_pointer args = cdr(sc->code), p = sc->args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star(sc);
  if (!in_heap(sc->args)) clear_safe_list_in_use(sc, sc->args);
}

static void op_safe_c_star(s7_scheme *sc)
{
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star_fill_defaults(sc, 0);
}

static void op_safe_c_star_a(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  if (is_symbol_and_keyword(sc->args))               /* (blocks3 (car (list :asdf))) */
    error_nr(sc, sc->syntax_error_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: keyword ~S, but no value: ~S", 32), car(sc->code), sc->args, sc->code));
  /* scheme-level define* here also gives "not a parameter name" */
  sc->args = list_1(sc, sc->args);
  sc->code = opt1_cfunc(sc->code);
  /* one arg, so it's not a keyword; all we need to do is fill in the defaults */
  apply_c_function_star_fill_defaults(sc, 1);
}

static void op_safe_c_star_aa(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, sc->args);
  sc->args = sc->t2_1;
  sc->code = opt1_cfunc(sc->code);
  apply_c_function_star(sc);
}


static void op_safe_c_ps(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_SAFE_C_PS_1); /* got to wait in this case */
  sc->code = cadr(sc->code);
}

static void op_safe_c_ps_1(s7_scheme *sc)
{
  set_car(sc->t2_2, lookup(sc, caddr(sc->code)));
  set_car(sc->t2_1, sc->value);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_safe_c_sp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack(sc, (opcode_t)T_Op(opt1_any(args)), lookup(sc, car(args)), sc->code);
  sc->code = cadr(args);
}

static void op_safe_c_sp_1(s7_scheme *sc)
{
  /* we get here from many places (op_safe_c_sp for example), but all are safe */
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, sc->args, sc->value));
}

static void op_safe_add_sp_1(s7_scheme *sc)
{
  if ((is_t_integer(sc->args)) && (is_t_integer(sc->value)))
    sc->value = add_if_overflow_to_real_or_big_integer(sc, integer(sc->args), integer(sc->value));
  else sc->value = add_p_pp(sc, sc->args, sc->value);
}

static void op_safe_multiply_sp_1(s7_scheme *sc)
{
  if ((is_t_real(sc->args)) && (is_t_real(sc->value)))
    sc->value = make_real(sc, real(sc->args) * real(sc->value));
  else sc->value = multiply_p_pp(sc, sc->args, sc->value);
}

static void op_safe_c_pc(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc); /* b dyn */
  push_stack(sc, OP_SAFE_C_PC_1, opt3_con(args), sc->code);
  sc->code = car(args);
}

static void op_safe_c_pc_1(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, sc->value, sc->args));}

static void op_safe_c_cp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  /* it's possible in a case like this to overflow the stack -- s7test has a deeply
   *   nested expression involving (+ c (+ c (+ ... ))) all opt'd as safe_c_cp -- if we're close
   *   to the stack end at the start, it runs off the end.  Normally the stack increase in
   *   the reader protects us, but a call/cc can replace the original stack with a much smaller one.
   */
  check_stack_size(sc);
  push_stack(sc, (opcode_t)T_Op(opt1_any(args)), opt3_any(args), sc->code); /* to safe_add_sp_1 for example */
  sc->code = cadr(args);
}

static Inline void inline_op_safe_c_s(s7_scheme *sc) /* called twice in eval c/cl_s many hits */
{
  sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, lookup(sc, cadr(sc->code))));
}
/* if op_safe_c_t added and set in fx_tree_in, we get a few hits, but nothing significant.
 *   if that had worked, it would be interesting to set opt1(cdr) to the fx_tree fx_proc, (init to fx_c_s), then call that here.
 *   opt1(cdr) is not used here, opt3_byte happens a few times, but opt2_direct clobbers opt2_fx sometimes
 *   (also need fx_annotate cdr(expr) in optimize_c_function_one_arg)
 */

static Inline void inline_op_safe_c_ss(s7_scheme *sc) /* called twice in eval c/cl_ss many hits */
{
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, lookup(sc, cadr(sc->code)), lookup(sc, opt1_sym(cdr(sc->code)))));
}

static void op_safe_c_sc(s7_scheme *sc)
{
  sc->value = fn_proc(sc->code)(sc, with_list_t2(sc, lookup(sc, cadr(sc->code)), opt1_con(cdr(sc->code))));
}

static void op_cl_a(s7_scheme *sc) {sc->value = fn_proc(sc->code)(sc, with_list_t1(sc, fx_call(sc, cdr(sc->code))));}

static inline void op_cl_aa(s7_scheme *sc)
{
  gc_protect_via_stack(sc, fx_call(sc, cdr(sc->code)));
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, T_Ext(gc_protected1(sc)));
  unstack_gc_protect(sc);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_cl_fa(s7_scheme *sc)
{
  const s7_pointer code = cdadr(sc->code);
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, make_closure_gc_checked(sc, car(code), cdr(code), T_CLOSURE | ((!s7_is_proper_list(sc, car(sc->code))) ? T_COPY_ARGS : 0), CLOSURE_ARITY_NOT_SET));
  /* arg1 lambda can be any arity, but it must be applicable to one arg (the "a" above) */
  /* was checking is_symbol(car(sc->code) i.e. is arglist a symbol, but we need T_COPY_ARGS if arglist is '(a . b) as well (can this happen here?) */
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static inline void op_map_for_each_fa(s7_scheme *sc)
{
  const s7_pointer code = sc->code;
  sc->value = fx_call(sc, cddr(code));
  if (is_null(sc->value))
    sc->value = (fn_proc_unchecked(code)) ? sc->unspecified : sc->nil;
  else
    {
      sc->code = opt3_pair(code); /* cdadr(code); */
      sc->temp8 = make_closure_gc_checked(sc, car(sc->code), cdr(sc->code), T_CLOSURE, 1); /* arity=1 checked in optimizer */
      sc->value = (fn_proc_unchecked(code)) ? g_for_each_closure(sc, sc->temp8, sc->value) : g_map_closure(sc, sc->temp8, sc->value);
      sc->temp8 = sc->unused;
    }
}

static void op_map_for_each_faa(s7_scheme *sc)
{
  const s7_pointer arg2p = cddr(sc->code), code = sc->code;
  sc->value = fx_call(sc, arg2p);
  sc->args = fx_call(sc, cdr(arg2p));
  if ((is_null(sc->value)) || (is_null(sc->args)))
    sc->value = (fn_proc_unchecked(code)) ? sc->unspecified : sc->nil;
  else
    {
      sc->code = opt3_pair(code); /* cdadr(code); */
      sc->temp8 = make_closure_gc_checked(sc, car(sc->code), cdr(sc->code), T_CLOSURE, 2); /* arity=2 checked in optimizer */
      sc->value = (fn_proc_unchecked(code)) ? g_for_each_closure_2(sc, sc->temp8, sc->value, sc->args) : g_map_closure_2(sc, sc->temp8, sc->value, sc->args);
      sc->temp8 = sc->unused;
    }
}

static void op_cl_na(s7_scheme *sc)
{
  const s7_pointer val = safe_list_if_possible(sc, opt3_arglen(cdr(sc->code)));
  if (in_heap(val)) gc_protect_via_stack(sc, val);
  for (s7_pointer args = cdr(sc->code), p = val; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  sc->value = fn_proc(sc->code)(sc, val);
  if (!in_heap(val))
    clear_safe_list_in_use(sc, val);
  else
    /* the fn_proc call might push its own op (e.g. for-each/map) so we have to check for that */
    if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
}

static void op_cl_sas(s7_scheme *sc)
{
  set_car(sc->t3_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t3_1, lookup(sc, cadr(sc->code)));
  set_car(sc->t3_3, lookup(sc, cadddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static inline void op_safe_c_pp(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_PP_1); /* first arg = p, if mv -> op_safe_c_pp_3 */
  sc->code = car(args);
}

static void op_safe_c_pp_1(s7_scheme *sc)
{
  push_stack(sc, (opcode_t)T_Op(opt1_any(cdr(sc->code))), sc->value, sc->code); /* args[i.e. sc->value] = first value, func(args, value) if no mv */
  sc->code = caddr(sc->code);
}

static void op_safe_c_pp_3_mv(s7_scheme *sc)
{
  /* we get here if the first arg returned multiple values */
  push_stack(sc, OP_SAFE_C_PP_5, copy_proper_list(sc, sc->value), sc->code); /* copy is needed here */
  sc->code = caddr(sc->code);
}

static void op_safe_c_pp_5(s7_scheme *sc)
{
  /* 1 mv, 2 normal (else mv->6), sc->args was copied above (and this is a safe c function so its args are in no danger) */
  if (is_null(sc->args))
    sc->args = list_1(sc, sc->value); /* plist here and below, but this is almost never called */
  else
    {
      s7_pointer p;
      for (p = sc->args; is_pair(cdr(p)); p = cdr(p));
      set_cdr(p, list_1(sc, sc->value));
    }
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
}

static void op_safe_c_3p(s7_scheme *sc)
{
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_3P_1);
  sc->code = cadr(sc->code);
}

static void op_safe_c_3p_1(s7_scheme *sc)
{
  sc->args = sc->value;                      /* possibly fx/gx? and below */
  push_stack_direct(sc, OP_SAFE_C_3P_2);
  sc->code = caddr(sc->code);
}

static void op_safe_c_3p_1_mv(s7_scheme *sc) /* here only if sc->value is mv */
{
  sc->args = sc->value;
  push_stack_direct(sc, OP_SAFE_C_3P_2_MV);
  sc->code = caddr(sc->code);
}

static void op_safe_c_3p_2(s7_scheme *sc)
{
  gc_protect_via_stack(sc, sc->value);
  check_stack_size(sc);
  push_stack_direct(sc, OP_SAFE_C_3P_3);
  sc->code = cadddr(sc->code);
}

static void op_safe_c_3p_2_mv(s7_scheme *sc) /* here from 1 + 2mv, or 1_mv with 2 or 2mv */
{
  gc_protect_via_stack(sc, sc->value);
  push_stack_direct(sc, OP_SAFE_C_3P_3_MV);
  sc->code = cadddr(sc->code);
}

static void op_safe_c_3p_3(s7_scheme *sc)
{
  set_car(sc->t3_3, sc->value);
  set_car(sc->t3_1, sc->args);
  set_car(sc->t3_2, gc_protected1(sc));
  unstack_gc_protect(sc);
  sc->value = fn_proc(sc->code)(sc, sc->t3_1);
}

static void op_safe_c_3p_3_mv(s7_scheme *sc)
{
  s7_pointer p;
  const s7_pointer p1 = ((is_pair(sc->args)) && (car(sc->args) == sc->unused)) ? cdr(sc->args) : list_1(sc, sc->args);
  const s7_pointer ps1 = gc_protected1(sc);
  const s7_pointer p2 = ((is_pair(ps1)) && (car(ps1) == sc->unused)) ? cdr(ps1) : list_1(sc, ps1);
  const s7_pointer p3 = ((is_pair(sc->value)) && (car(sc->value) == sc->unused)) ? cdr(sc->value) : list_1(sc, sc->value);
  unstack_gc_protect(sc);
  for (p = p1; is_pair(cdr(p)); p = cdr(p));
  set_cdr(p, p2);
  for (p = cdr(p); is_pair(cdr(p)); p = cdr(p));
  set_cdr(p, p3);
  sc->args = p1;
  sc->code = c_function_base(opt1_cfunc(sc->code));
  if (type(sc->code) == T_C_FUNCTION)
    sc->value = apply_c_function_unopt(sc, sc->code, sc->args);
  else apply_c_rst_no_req_function(sc);
}

static Inline bool inline_collect_np_args(s7_scheme *sc, opcode_t op, s7_pointer args) /* called (all hits:)op_any_c_np_1/mv and eval, tlet (cb/set) */
{
  sc->args = args;
  for (s7_pointer p = sc->code; is_pair(p); p = cdr(p))
    if (has_fx(p))
      sc->args = cons(sc, sc->value = fx_call(sc, p), sc->args); /* reversed before apply in OP_ANY_C_NP_1 */
    else
      {
	push_stack(sc, op, sc->args, cdr(p));
	sc->code = T_Pair(car(p));
	return(true);
      }
  return(false);
}

static bool collect_np_args(s7_scheme *sc, opcode_t op, s7_pointer args) {return(inline_collect_np_args(sc, op, args));}

static /* inline */ bool op_any_c_np(s7_scheme *sc) /* code: (func . args) where at least one arg is not fxable */
{
  sc->args = sc->nil;
  for (s7_pointer args = cdr(sc->code); is_pair(args); args = cdr(args))
    if (has_fx(args))
      sc->args = cons(sc, sc->value = fx_call(sc, args), sc->args); /* reversed before apply in OP_ANY_C_NP_1 */
    else
      {
	if (sc->op_stack_now >= sc->op_stack_end)
	  resize_op_stack(sc);
	push_op_stack(sc, sc->code);
	check_stack_size(sc);
	push_stack(sc, ((intptr_t)((is_pair(cdr(args))) ? OP_ANY_C_NP_1 : OP_ANY_C_NP_2)), sc->args, cdr(args));
	sc->code = T_Pair(car(args));
	return(true); /* goto EVAL */
      }
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  return(false); /* continue */
}

static Inline bool inline_op_any_c_np_1(s7_scheme *sc) /* called once in eval, tlet (cb/set) */
{
  /* in-coming sc->value has the current arg value, sc->args is all previous args, sc->code is on op-stack */
  if (inline_collect_np_args(sc, OP_ANY_C_NP_1, cons(sc, sc->value, sc->args)))
    return(true);  /* goto EVAL */
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = pop_op_stack(sc);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  return(false);  /* continue?? */
}

static void op_any_c_np_2(s7_scheme *sc)
{
  sc->args = proper_list_reverse_in_place(sc, sc->args = cons(sc, sc->value, sc->args));
  sc->code = pop_op_stack(sc);
  sc->value = fn_proc(sc->code)(sc, sc->args);
  /* continue */
}

static bool op_any_c_np_mv(s7_scheme *sc)
{
  /* we're looping through fp cases here, so sc->value can be non-mv after the first */
  if (collect_np_args(sc, OP_ANY_C_NP_MV, (is_multiple_value(sc->value)) ? revappend(sc, sc->value, sc->args) : cons(sc, sc->value, sc->args)))
    return(true); /* goto EVAL */
  sc->args = proper_list_reverse_in_place(sc, sc->args);
  sc->code = c_function_base(opt1_cfunc(pop_op_stack(sc)));
  return(false); /* goto APPLY */
}

static void op_any_closure_np(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  if (sc->op_stack_end - sc->op_stack_now < 2)
    resize_op_stack(sc);
  push_op_stack(sc, sc->code);
  push_op_stack(sc, opt1_lambda(sc->code)); /* save func before arg evaluation: a recursive call can overwrite opt1 */
  if (has_fx(args))
    {
      sc->args = fx_call(sc, args);
      sc->args = list_1(sc, sc->args);
      for (args = cdr(args); (is_pair(args)) && (has_fx(args)); args = cdr(args))
	sc->args = cons_unchecked(sc, fx_call(sc, args), sc->args);
    }
  else sc->args = sc->nil;
  push_stack(sc, ((intptr_t)((is_pair(cdr(args))) ? OP_ANY_CLOSURE_NP_1 : OP_ANY_CLOSURE_NP_2)), sc->args, cdr(args));
  sc->code = T_Pair(car(args));
}

static void op_any_closure_np_end(s7_scheme *sc)
{
  s7_pointer args, func;
  sc->args = proper_list_reverse_in_place(sc, sc->args); /* needed in either case -- closure_pars(func) is not reversed */
  func = pop_op_stack(sc);       /* saved before arg evaluation; opt1 can be overwritten by a recursive call */
  sc->code = pop_op_stack(sc);
  if (is_safe_closure(func))
    {
      s7_pointer slot;
      const s7_int id = ++sc->let_number;
      set_curlet(sc, closure_let(func));
      let_set_id(sc->curlet, id);
      for (slot = let_slots(sc->curlet), args = sc->args; is_not_slot_end(slot); slot = next_slot(slot), args = cdr(args))
	{
	  slot_set_value(slot, car(args));
	  symbol_set_local_slot(slot_symbol(slot), id, slot);
	  /* don't free sc->args -- it might be needed in the error below */
	}
      if (is_not_slot_end(slot))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, not_enough_arguments_string, sc->code, sc->args));
    }
  else
    {
      s7_pointer pars = closure_pars(func), last_slot;
      const s7_pointer let = inline_make_let(sc, closure_let(func));
      const s7_int id = let_id(let);

      begin_temp(sc->y, let);
      last_slot = make_slot(sc, car(pars), car(sc->args));
      slot_set_next(last_slot, slot_end);
      let_set_slots(let, last_slot);
      symbol_set_local_slot(car(pars), id, last_slot);
      for (pars = cdr(pars), args = cdr(sc->args); is_pair(pars); pars = cdr(pars), args = cdr(args))
	last_slot = add_slot_at_end(sc, id, last_slot, car(pars), car(args)); /* sets last_slot, don't free sc->args -- used below */
      set_curlet(sc, let);
      end_temp(sc->y);
#if S7_DEBUGGING
      if ((is_pair(pars)) || (is_pair(args)))
	fprintf(stderr, "%s[%d]: p: %s, args: %s\n", __func__, __LINE__, display(pars), display(args));
      if (is_pair(pars))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, not_enough_arguments_string, sc->code, sc->args));
#endif
    }
  if (is_pair(args))  /* these checks are needed because multiple-values might evade earlier arg num checks */
    error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, too_many_arguments_string, sc->code, sc->args));
  sc->code = closure_body(func);
  if_pair_set_up_begin(sc);
}

static void op_safe_c_ap(s7_scheme *sc)
{
  const s7_pointer code = cdr(sc->code);
  const s7_pointer val = cdr(code);
  check_stack_size(sc);
  sc->args = fx_call(sc, code);
  push_stack_direct(sc, (opcode_t)T_Op(opt1_any(code))); /* safe_c_sp cases, mv->safe_c_sp_mv */
  sc->code = car(val);
}

static void op_safe_c_pa(s7_scheme *sc)
{
  const s7_pointer args = cdr(sc->code);
  check_stack_size(sc);
  push_stack_no_args_direct(sc, OP_SAFE_C_PA_1);
  sc->code = car(args);
}

static void op_safe_c_pa_1(s7_scheme *sc)
{
  sc->args = sc->value;                                /* fx* might change sc->value */
  set_car(sc->t2_2, fx_call(sc, cddr(sc->code)));
  set_car(sc->t2_1, sc->args);
  sc->value = fn_proc(sc->code)(sc, sc->t2_1);
}

static void op_c_nc(s7_scheme *sc)
{
  if (car(sc->code) != sc->values_symbol) /* (define (f) (let ((val (catch #t (lambda () (error 1 2 3)) (lambda args (list 2 3 4))))) val)) (f) */
    {
      const s7_pointer new_args = make_list(sc, opt3_arglen(cdr(sc->code)), sc->unused);
      for (s7_pointer args = cdr(sc->code), p = new_args; is_pair(args); args = cdr(args), p = cdr(p)) set_car(p, car(args));
      sc->temp3 = new_args; /* desperation? */
      sc->value = fn_proc(sc->code)(sc, new_args);
      sc->temp3 = sc->unused;
    }
  else
    { /* opt2 = splice_in_values */
      set_needs_copied_args(cdr(sc->code)); /* needed, see s7test, set_multiple_value which currently aborts if not a heap pointer */
      sc->value = splice_in_values(sc, cdr(sc->code));
    }
}

static void op_c_na(s7_scheme *sc)  /* (set-cdr! lst ()) */
{
  const s7_pointer new_args = make_list(sc, opt3_arglen(cdr(sc->code)), sc->unused);
  gc_protect_via_stack(sc, new_args);
  for (s7_pointer args = cdr(sc->code), p = new_args; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  unstack_gc_protect(sc);
  sc->temp3 = new_args; /* desperation? */
  sc->value = fn_proc(sc->code)(sc, new_args);
  sc->temp3 = sc->unused;
}


static void op_c_p(s7_scheme *sc)
{
  push_stack_no_args_direct(sc, OP_C_P_1);
  sc->code = T_Pair(cadr(sc->code));
}

static inline void op_c_ss(s7_scheme *sc)
{
  sc->args = list_2(sc, lookup(sc, cadr(sc->code)), lookup(sc, caddr(sc->code)));
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static void op_c_sc(s7_scheme *sc)
{
  sc->args = list_2(sc, lookup(sc, cadr(sc->code)), opt3_con(cdr(sc->code))); /* caddr(sc->code)) */
  sc->value = fn_proc(sc->code)(sc, sc->args);
}

static void op_c_ap(s7_scheme *sc)
{
  sc->args = fx_call(sc, cdr(sc->code));
  push_stack_direct(sc, OP_C_AP_1);                   /* op_c_ap_1 sends us to apply which calls check_stack_size I think */
  sc->code = caddr(sc->code);
}

static void op_c_aa(s7_scheme *sc)
{
  gc_protect_via_stack(sc, fx_call(sc, cdr(sc->code)));
  set_gc_protected2(sc, fx_call(sc, cddr(sc->code)));
  sc->value = list_2(sc, gc_protected1(sc), gc_protected2(sc));
  unstack_gc_protect(sc);                             /* fn_proc here is unsafe so clear stack first */
  sc->value = fn_proc(sc->code)(sc, sc->value);
}


static Inline void inline_op_apply_ss(s7_scheme *sc)  /* called once in eval, sg: all time spent in proper_list check */
{
  sc->args = lookup(sc, opt2_sym(sc->code));
  if (!s7_is_proper_list(sc, sc->args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "apply: improper list of arguments: ~S", 37), sc->args));
  sc->code = lookup(sc, cadr(sc->code));              /* global search here was slower (e.g. tauto) */
  if (needs_copied_args(sc->code))
    sc->args = copy_proper_list(sc, sc->args);
}

static void op_apply_sa(s7_scheme *sc)
{
  const s7_pointer args = cdr(sc->code);
  sc->args = fx_call(sc, cdr(args));
  if (!s7_is_proper_list(sc, sc->args))
    error_nr(sc, sc->syntax_error_symbol, set_elist_2(sc, wrap_string(sc, "apply: improper list of arguments: ~S", 37), sc->args));
  sc->code = lookup_global(sc, car(args));
  if (needs_copied_args(sc->code))
    sc->args = copy_proper_list(sc, sc->args);
}

static void op_apply_sl(s7_scheme *sc)
{
  s7_pointer args = cdr(sc->code);
  sc->args = fx_call(sc, cdr(args));
  sc->code = lookup_global(sc, car(args));
}

static bool op_pair_pair(s7_scheme *sc)
{
  if (!is_pair(car(sc->code))) /* (for-each (macro* (a . b) `(cons ,a ,b)) #(0 1) (list '(values +) -1)) sc->code is (-1) */
    {
      clear_optimize_op(sc->code);
      return(false);
    }
  if (sc->stack_end >= sc->stack_resize_trigger - 8) /* -8 so the next two push_stacks don't hit the resize_trigger before we can check for cyclic code */
    check_for_cyclic_code(sc, sc->code);             /* calls resize_stack */
  push_stack_no_args_direct(sc, OP_EVAL_ARGS);       /* eval args goes immediately to cdr(sc->code) */
  /* don't put check_stack_size here! */
  push_stack_no_args(sc, OP_EVAL_ARGS, car(sc->code));
  sc->code = caar(sc->code);
  return(true);
}

static bool op_pair_sym(s7_scheme *sc)
{
  if (!is_symbol(car(sc->code)))  /* (for-each (macro* (a . b) `(cons ,a ,b)) #(0 1) (list `+ -1)) ! sc->code is (-1) */
    {
      clear_optimize_op(sc->code);
      return(false);
    }
  sc->value = lookup_global(sc, car(sc->code));
  return(true);
}

static void op_eval_set3(s7_scheme *sc)
{
  push_stack(sc, is_null(cdr(sc->code)) ? OP_EVAL_SET3_NO_MV : OP_EVAL_SET3, sc->args, cdr(sc->code));
  sc->code = car(sc->code);
  sc->cur_op = optimize_op(sc->code);
}

static void op_eval_set3_no_mv(s7_scheme *sc)
{
  sc->args = pair_append(sc, sc->args, list_1(sc, sc->value));
  sc->code = pop_op_stack(sc);    /* args = (ind... val), code = setter */
}

static void op_eval_args1(s7_scheme *sc)
{
  /* implicit_iterator and implicit_c_object, sc->code is ignored, so we can skip to apply in eval */
  sc->code = pop_op_stack(sc);
  sc->args = cons(sc, sc->value, sc->args);
  sc->args = proper_list_reverse_in_place(sc, sc->args);
}

static void op_eval_args2(s7_scheme *sc)
{
  sc->code = pop_op_stack(sc);
  sc->args = (is_null(sc->args)) ? list_1(sc, sc->value) : proper_list_reverse_in_place(sc, cons(sc, sc->value, sc->args));
  /* there's only one push of eval_args2; we could check sc->args==sc->nil there and push eval_args6, timp mv misc ? but we have to check somewhere */
}

static void op_eval_args3(s7_scheme *sc)
{
  s7_pointer val = sc->code;
  if (is_symbol(val))
    val = lookup_checked(sc, val);
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, val, cons(sc, sc->value, sc->args)));
  sc->code = pop_op_stack(sc);
}

static void op_eval_args5(s7_scheme *sc)      /* sc->value is the last arg, sc->code is the previous */
{
  sc->args = proper_list_reverse_in_place(sc, cons_unchecked(sc, sc->value, cons(sc, sc->code, sc->args)));
  sc->code = pop_op_stack(sc);
}


/* ---------------- reader funcs for eval ---------------- */

/* safety check is at read time, so (immutable? (let-temporarily (((*s7* 'safety) 2)) #(1 2 3))) is #f
 *    but (immutable? (let-temporarily (((*s7* 'safety) 2)) (eval-string "#(1 2 3)"))) is #t
 */

/* ---------------- unknown ops ---------------- */

       bool unknown_any(s7_scheme *sc, s7_pointer func, s7_pointer code)
{
  sc->last_function = func;
  if (is_null(cdr(code))) return(op_unknown(sc));
  if ((is_null(cddr(code))) && (is_normal_symbol(cadr(code)))) return(op_unknown_s(sc));
  set_opt3_arglen(cdr(code), proper_list_length(cdr(code)));
  return(op_unknown_np(sc));
}


/* ---------------- eval type checkers ---------------- */

#if WITH_GCC
#define h_c_function_is_ok(Sc, P) ({s7_pointer _P_; _P_ = P; ((op_has_hop(_P_)) || (c_function_is_ok(Sc, _P_)));})
#else
#define h_c_function_is_ok(Sc, P) ((op_has_hop(P)) || (c_function_is_ok(Sc, P)))
#endif

#define c_function_is_ok_cadr(Sc, P) ((c_function_is_ok(Sc, P)) && (h_c_function_is_ok(Sc, cadr(P))))
#define c_function_is_ok_caddr(Sc, P) ((c_function_is_ok(Sc, P)) && (h_c_function_is_ok(Sc, caddr(P))))

static bool c_function_is_ok_cadr_caddr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, caddr(p))));
}

static bool c_function_is_ok_cadr_cadadr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, opt3_pair(p))));  /* cadadr(P) */
}

static bool c_function_is_ok_cadr_caddadr(s7_scheme *sc, s7_pointer p)
{
  return((c_function_is_ok(sc, p)) && (h_c_function_is_ok(sc, cadr(p))) && (h_c_function_is_ok(sc, opt3_pair(p)))); /* caddadr(p) */
}

/* closure_is_ok_1 checks the type and the body length indications
 * closure_is_fine_1 just checks the type (safe or unsafe closure)
 * closure_is_ok calls _ok_1, closure_is_fine calls _fine_1
 * closure_np_is_ok accepts safe/unsafe etc
 */

static /* inline */ bool closure_is_ok_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) && /* this fixup check does save time (e.g. cb) */
       (low_type_bits(clo) == type) &&
       ((closure_arity(clo) == args) || (closure_arity_to_int(sc, clo) == args)) && /* 3 type bits to replace this but not hit enough to warrant them */
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

static /* inline */ bool closure_is_fine_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) &&
       ((low_type_bits(clo) & (TYPE_MASK | T_SAFE_CLOSURE)) == type) &&
       ((closure_arity(clo) == args) || (closure_arity_to_int(sc, clo) == args)) &&
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

static bool closure_np_is_ok_1(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer clo = lookup_unexamined(sc, car(code));
  if ((clo == opt1_lambda_unchecked(code)) ||
      ((clo) &&
       (is_closure(clo)) &&
       (set_opt1_lambda(code, clo))))
    return(true);
  sc->last_function = clo;
  return(false);
}

/* 20-Jun-24 calls=closure_is_*, misses=symbol_ctr != 1
   s7test: calls: 974814,   misses: 550785
   full:   calls: 11433106, misses: 6406461
   tlet:   calls: 3600032,  misses: 1900012
   tlamb:  calls: 33000005, misses: 11999999
   tset:   calls: 1329500,  misses: 998
   lt:     calls: 1374000,  misses: 232936
   tmat:   calls: 222206,   misses: 0 (tobj, tsort, tform, tread, tfft, thash, etc)
   so symbol_ctr==1 is valuable
 */

#define closure_is_ok(Sc, Code, Type, Args)        ((symbol_ctr(car(Code)) == 1) || (closure_is_ok_1(Sc, Code, Type, Args)))
#define closure_np_is_ok(Sc, Code)                 ((symbol_ctr(car(Code)) == 1) || (closure_np_is_ok_1(Sc, Code)))
#define closure_is_fine(Sc, Code, Type, Args)      ((symbol_ctr(car(Code)) == 1) || (closure_is_fine_1(Sc, Code, Type, Args)))
#define closure_star_is_fine(Sc, Code, Type, Args) ((symbol_ctr(car(Code)) == 1) || (closure_star_is_fine_1(Sc, Code, Type, Args)))

static /* inline */ bool closure_is_eq(s7_scheme *sc)
{
  sc->last_function = lookup_unexamined(sc, car(sc->code));
  return(sc->last_function == opt1_lambda_unchecked(sc->code));
}

static bool star_arity_is_ok(s7_scheme *sc, s7_pointer val, int32_t args)
{
  int32_t arity = closure_star_arity_to_int(sc, val);
  return((arity < 0) || ((arity * 2) >= args));
}

static bool closure_star_is_fine_1(s7_scheme *sc, s7_pointer code, uint16_t type, int32_t args)
{
  const s7_pointer val = lookup_unexamined(sc, car(code));
  if ((val == opt1_lambda_unchecked(code)) ||
      ((val) &&
       ((low_type_bits(val) & (T_SAFE_CLOSURE | TYPE_MASK)) == type) &&
       (star_arity_is_ok(sc, val, args)) &&
       (set_opt1_lambda(code, val))))
    return(true);
  sc->last_function = val;
  return(false);
}

/* closure_is_fine: */
#include "s7_internal_macros.h"
static no_return void eval_apply_error_nr(s7_scheme *sc)
{
  error_nr(sc, sc->syntax_error_symbol, /* apply_error_nr expanded */
	   set_elist_4(sc, wrap_string(sc, "attempt to apply ~A ~$ in ~$?", 29),
		       ((is_symbol_and_keyword(sc->code)) ? wrap_string(sc, "a keyword", 9) : type_name_string(sc, sc->code)),
		       sc->code,
		       cons(sc, sc->code, sc->args)));
}

/* ---------------- eval ---------------- */
s7_pointer eval(s7_scheme *sc, opcode_t first_op)
