/* Pure preprocessor macro blocks moved verbatim from src/s7.c.
 * Included inline at their original locations so macro expansion order is identical. */

/* from s7.c lines 2737-2862 */
#define is_real_via_method(sc, p) ((is_real(p)) || ((has_active_methods(sc, p)) && (is_real_via_method_1(sc, p))))

#define max_out_x(Sc, X, Y) method_or_bust_pp(Sc, X, Sc->max_symbol, X, Y, Sc->type_names[T_REAL], 1)
#define max_out_y(Sc, X, Y) method_or_bust_pp(Sc, Y, Sc->max_symbol, X, Y, Sc->type_names[T_REAL], 2)





/* ---------------------------------------- min ---------------------------------------- */
#define min_out_x(Sc, X, Y) method_or_bust_pp(Sc, X, Sc->min_symbol, X, Y, Sc->type_names[T_REAL], 1)
#define min_out_y(Sc, X, Y) method_or_bust_pp(Sc, Y, Sc->min_symbol, X, Y, Sc->type_names[T_REAL], 2)





/* ---------------------------------------- = ---------------------------------------- */













/* ---------------------------------------- < ---------------------------------------- */















/* ---------------------------------------- <= ---------------------------------------- */









/* bridge for g_leq_2 migration */




/* ---------------------------------------- > ---------------------------------------- */












/* ---------------------------------------- >= ---------------------------------------- */





/* bridge for g_geq_2 migration */







/* ---------------------------------------- real-part ---------------------------------------- */

/* ---------------------------------------- imag-part ---------------------------------------- */

/* ---------------------------------------- numerator denominator ---------------------------------------- */



/* ---------------------------------------- number? bignum? complex? integer? byte? rational? real?  ---------------------------------------- */




/* ---------------------------------------- nan? ---------------------------------------- */


/* ---------------------------------------- zero? ---------------------------------------- */




#if !WITH_PURE_S7
/* ---------------------------------------- exact<->inexact exact? inexact? ---------------------------------------- */


/* ---------------------------------------- integer-length ---------------------------------------- */


#endif /* !pure s7 */


/* ---------------------------------------- integer-decode-float ---------------------------------------- */


/* random-state and random moved to library_liii_random.c */



/* from s7.c lines 4861-4980 */
#define backup_pc(sc) sc->pc--
#define return_false(Sc, Expr) return(return_false_1(Sc, Expr, __func__, __LINE__))
#define return_true(Sc, Expr) return(return_true_1(Sc, Expr, __func__, __LINE__))
#define return_success(Sc, P, Expr) return(return_success_1(Sc, P, Expr, __func__, __LINE__))
#define return_null(Sc, Expr) return(return_null_1(Sc, Expr, __func__, __LINE__))
#define return_bool(Sc, Bool, Expr) return(return_bool_1(Sc, Bool, Expr, __func__, __LINE__))
#define return_false(Sc, Expr) return(false)
#define return_true(Sc, Expr) return(true)
#define return_success(Sc, P, Expr) return(P)
#define return_null(Sc, Expr) return(NULL)
#define return_bool(Sc, Bool, Expr) return(Bool)
#define q_arg1(o)      o->v[1]
#define q_arg2(o)      o->v[2]
#define q_arg3(o)      o->v[12]
#define q_arg4(o)      o->v[13]
#define q_arg5(o)      o->v[14] /* 14 shared with q_temp, q_sort maybe others */
#define q_func(o)      o->v[3]
#define q_func1(o)     o->v[5]
#define q_func1_arg(o) o->v[4]
#define q_func2(o)     o->v[11]
#define q_func2_arg(o) o->v[10]
#define q_func3(o)     o->v[9]
#define q_func3_arg(o) o->v[8]
#define q_func4(o)     o->v[7]
#define q_func4_arg(o) o->v[6]
#define q_i_func1_call(o) q_func1(o).fi(q_func1_arg(o).o1)
#define q_d_func1_call(o) q_func1(o).fd(q_func1_arg(o).o1)
#define q_b_func1_call(o) q_func1(o).fb(q_func1_arg(o).o1)
#define q_p_func1_call(o) q_func1(o).fp(q_func1_arg(o).o1)
#define q_i_func2_call(o) q_func2(o).fi(q_func2_arg(o).o1)
#define q_d_func2_call(o) q_func2(o).fd(q_func2_arg(o).o1)
#define q_b_func2_call(o) q_func2(o).fb(q_func2_arg(o).o1)
#define q_p_func2_call(o) q_func2(o).fp(q_func2_arg(o).o1)
#define q_i_func3_call(o) q_func3(o).fi(q_func3_arg(o).o1)
#define q_d_func3_call(o) q_func3(o).fd(q_func3_arg(o).o1)
#define q_b_func3_call(o) q_func3(o).fb(q_func3_arg(o).o1) /* none?? */
#define q_p_func3_call(o) q_func3(o).fp(q_func3_arg(o).o1)
#define q_i_func4_call(o) q_func4(o).fi(q_func4_arg(o).o1)
#define q_d_func4_call(o) q_func4(o).fd(q_func4_arg(o).o1)
#define q_b_func4_call(o) q_func4(o).fb(q_func4_arg(o).o1) /* none?? */
#define q_p_func4_call(o) q_func4(o).fp(q_func4_arg(o).o1)
#define q_i_am_args(o)      o->v[1]
#define q_i_am_arg(o, i)    o->v[i + 2]
#define q_i_am_func(o, i)   o->v[i + 6] /* the following are for the special cases (2-4 args), not i_add_any_f */
#define q_i_am_func1_arg(o) o->v[2]
#define q_i_am_func1(o)     o->v[6]
#define q_i_am_func2_arg(o) o->v[3]
#define q_i_am_func2(o)     o->v[7]
#define q_i_am_func3_arg(o) o->v[4]
#define q_i_am_func3(o)     o->v[8]
#define q_i_am_func4_arg(o) o->v[5]
#define q_i_am_func4(o)     o->v[9]
#define q_i_am_func1_call(o) q_i_am_func1(o).fi(q_i_am_func1_arg(o).o1)
#define q_i_am_func2_call(o) q_i_am_func2(o).fi(q_i_am_func2_arg(o).o1)
#define q_i_am_func3_call(o) q_i_am_func3(o).fi(q_i_am_func3_arg(o).o1)
#define q_i_am_func4_call(o) q_i_am_func4(o).fi(q_i_am_func4_arg(o).o1)
#define check_mutability(Sc, O, Func, Line)
#define q_d_am_arg(o, i) o->v[i + 2]
#define q_bool_call(o, i) o->v[i + 3]
#define is_opt_safe(P) ((optimize_op(P) >= OP_SAFE_C_S) && (!is_unknown_op(optimize_op(P))))
#define cf_call(Sc, expr, S_func, Num) \
   (((is_optimized(expr)) && (is_opt_safe(expr))) ? fn_proc(expr) : c_function_call(c_function_chooser(S_func)(Sc, S_func, Num, expr))) /* was ops=false 19-Mar-24 */
#define loop_end(A) denominator(check_loop_end_ref(sc, A, __func__, __LINE__))
#define loop_end(A) denominator(T_Int(slot_value(A)))
#define set_loop_end(A, B) set_denominator(T_Int(slot_value(A)), B)
#define p_call_o1 3
#define q_p_call_f(o)      o->v[2]
#define q_p_call_arg(o, i) o->v[i]
#define q_begin_arg(o, i) o->v[i + 2]
#define q_when_body_len(o) o->v[1]
#define q_when_test_arg(o) o->v[3]
#define q_when_test_func(o) o->v[4]
#define q_when_test_call(o) o->v[4].fb(o->v[3].o1)
#define q_when_body(o, i) o->v[i + 5]
#define q_when_p1_call(o) o->v[6].fp(o->v[5].o1)
#define q_when_p1_func(o) o->v[6]
#define q_when_p1_arg(o) o->v[5]
#define q_when_p2_call(o) o->v[8].fp(o->v[7].o1)
#define q_when_p2_func(o) o->v[8]
#define q_when_p2_arg(o) o->v[7]
#define q_cond_o1 3
#define q_cond_clause_o1 5
#define q_cond_val1(o) o->v[6]
#define q_cond_val2(o) o->v[7]
#define q_cond_clause(o, i) o->v[i + q_cond_clause_o1]
#define q_cond(o, i) o->v[i + q_cond_o1]
#define q_or_clause(o, i) o->v[i + 3]
#define q_case_start 3
#define q_max_case_clauses (num_vunions - 4)
#define q_case_selector(o)    o->v[2]
#define q_case_clause(o, i)   o->v[i + 4]
#define q_case(o, i)          o->v[i]
#define q_case_clause_keys(o) o->v[2]
#define q_let_temp_o1 5
#define q_let_temp(o, i)        o->v[i + q_let_temp_o1]
#define q_let_temp_old_value(o) o->v[3]
#define q_let_temp_new_value(o) o->v[4]
#define do_curlet(o)           T_Let(q_arg2(o).p)
#define do_curlet_unchecked(o) o->v[2].p
#define do_body_length(o)      o->v[3].i
#define do_result_length(o)    o->v[4].i
#define do_any_inits(o)        o->v[7].o1
#define do_any_body(o)         o->v[10].o1
#define do_any_results(o)      o->v[11].o1
#define do_any_test(o)         o->v[12].o1
#define do_any_steps(o)        o->v[13].o1
#define do_stepper_opt(o)      o->v[9].o1
#define do_expr(o, i)          o->v[i]
#define do_no_vars_test(o) o->v[6].o1
#define do_no_vars_body(o) o->v[7].o1
#define do_stepper_init(o) o->v[11].o1
#define do_stepper_safe(o) o->v[8].i
#define do_n_body(o) o->v[7].o1
#define do_times_end(o) o->v[6]
#define do_end(o) o->v[3]
#define do_prepack_end(o)     o->v[1].i
#define do_prepack_stepper(o) o->v[6].p
#define do_dpnr_func(o)       o->v[7]
#define DO_PRINT 0


/* from s7.c lines 2979-3076 */
#if !WITH_PURE_S7



#endif /* pure s7 */


/* -------------------------------- string-fill! -------------------------------- */

/* -------------------------------- string -------------------------------- */




/* -------------------------------- list->string -------------------------------- */
#if !WITH_PURE_S7
#define H_list_to_string "(list->string lst) appends all the list's characters into one string; (apply string lst)"
#define Q_list_to_string s7_make_signature(sc, 2, sc->is_string_symbol, sc->is_proper_list_symbol)
#endif


/* -------------------------------- string->list -------------------------------- */

#if !WITH_PURE_S7
#define H_string_to_list "(string->list str start end) returns the elements of the string str in a list; (map values str)"
#define Q_string_to_list s7_make_circular_signature(sc, 2, 3, sc->is_proper_list_symbol, sc->is_string_symbol, sc->is_integer_symbol)

#endif


/* Port and I/O functions moved to src/s7_port.c */
  #define H_is_char_ready "(char-ready? (port (current-input-port))) returns #t if a character is ready for input on the given port"
  #define Q_is_char_ready s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_input_port_symbol)
/* Port and I/O functions moved to src/s7_port.c */
#define FORMAT_PORT_LENGTH 128
/* Port and I/O functions moved to src/s7_port.c */
#define declare_jump_info() bool old_longjmp; setjmp_loc_t old_jump_loc; jump_loc_t jump_loc; Jmp_Buf *old_goto_start; Jmp_Buf new_goto_start
/* Port and I/O functions moved to src/s7_port.c */
#define store_jump_info(Sc)			\
  do {						\
      old_longjmp = Sc->longjmp_ok;		\
      old_jump_loc = Sc->setjmp_loc;		\
      old_goto_start = Sc->goto_start;		\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
#define restore_jump_info(Sc)			\
  do {						\
    Sc->longjmp_ok = old_longjmp;		\
    Sc->setjmp_loc = old_jump_loc;		\
    Sc->goto_start = old_goto_start;		\
    if ((jump_loc == error_jump) &&		\
	(Sc->longjmp_ok))			\
      LongJmp(*(Sc->goto_start), error_jump);	\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
#define set_jump_info(Sc, Tag)			\
  do {						\
    Sc->longjmp_ok = true;			\
    Sc->setjmp_loc = Tag;			\
    jump_loc = (jump_loc_t)SetJmp(new_goto_start, 1);	\
    Sc->goto_start = &new_goto_start;		\
  } while (0)
/* Port and I/O functions moved to src/s7_port.c */
/* Port and I/O functions moved to src/s7_port.c */
#define op_with_io_1(Sc) (((s7_function)(opt1(Sc->code, OPT1_ANY)))(Sc, Sc->nil))
/* Port and I/O functions moved to src/s7_port.c */

/* -------------------------------- iterators -------------------------------- */
#if S7_DEBUGGING




#endif


/* -------------------------------- iterator? -------------------------------- */






















/* from s7.c lines 1108-1151 */
#define make_symbol_with_strlen(Sc, Name) make_symbol(Sc, Name, safe_strlen(Name))





/* -------- method handlers -------- */

/* if a method is shadowing a built-in like abs, it should expect the same args as abs and behave the same -- no multiple values etc */
#define if_method_exists_return_value(Sc, Obj, Method, Args)		\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, Obj)) &&				\
	((_Func_ = find_method_with_let(Sc, Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }

#define if_let_method_exists_return_value(Sc, Let, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Let(Let))) &&				\
	((_Func_ = find_method(Sc, Let, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }

#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Obj(C_Obj))) &&				\
	((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }



/* this is a macro mainly to simplify the Checker handling */
#define check_boolean_method(Sc, Checker, Method, Args)	       \
  {							       \
    s7_pointer _P_ = car(Args);				       \
    if (Checker(_P_)) return(Sc->T);			       \
    if (!has_active_methods(Sc, _P_)) return(Sc->F);	       \
    return(apply_boolean_method(Sc, _P_, Method));	       \
  }


/* from s7.c lines 1308-1348 */
#define OP_STACK_INITIAL_SIZE 64

#define op_stack_entry(Sc) (*(Sc->op_stack_now - 1))

#if S7_DEBUGGING

#else
#define push_op_stack(Sc, Op) (*Sc->op_stack_now++) = Op
#define pop_op_stack(Sc)      (*(--(Sc->op_stack_now)))
#endif




/* -------- main stack -------- */
/* stack_top_code changes.  If a function has a tail-call, the stack_top_code that form sees
 *   if stack_top_op==op-begin1 can change from call to call -- the begin actually refers
 *   to the caller, which is dependent on where the current function was called, so we can't hard-wire
 *   any optimizations based on that sequence.
 */

#define stack_op(Stack, Loc)         ((opcode_t)T_Op(stack_element(Stack, Loc)))
#define stack_args(Stack, Loc)       stack_element(Stack, Loc - 1)
#define stack_let(Stack, Loc)        stack_element(Stack, Loc - 2)
#define stack_code(Stack, Loc)       stack_element(Stack, Loc - 3)
#define set_stack_op(Stack, Loc, Op) stack_element(Stack, Loc) = (s7_pointer)(opcode_t)(Op)

#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#define stack_top_op_unchecked(Sc)   ((opcode_t)(Sc->stack_end[-1]))
#define stack_top_args(Sc)           (Sc->stack_end[-2])
#define stack_top_let(Sc)            (Sc->stack_end[-3])
#define stack_top_code(Sc)           (Sc->stack_end[-4])
#define set_stack_top_op(Sc, Op)     Sc->stack_end[-1] = (s7_pointer)(opcode_t)(Op)
#define set_stack_top_args(Sc, Args) Sc->stack_end[-2] = Args
#define set_stack_top_code(Sc, Code) Sc->stack_end[-4] = Code

#define stack_end_code(Sc) Sc->stack_end[0]
#define stack_end_let(Sc)  Sc->stack_end[1]
#define stack_end_args(Sc) Sc->stack_end[2]
#define stack_end_op(Sc)   Sc->stack_end[3]


/* from s7.c lines 5604-5636 */
#define rec_test_clause(p)        opt2_pair(p)
#define rec_done_clause(p)        opt1_pair(p)
#define rec_call_clause(p)        opt3_pair(p)
#define rec_set_test_clause(p, c) set_opt2_pair(p, T_Pair(c)) /* these check T_Lst in set_opt2_pair, but here we want pairs */
#define rec_set_done_clause(p, c) set_opt1_pair(p, T_Pair(c))
#define rec_set_call_clause(p, c) set_opt3_pair(p, T_Pair(c))

















/* tc lets can be let* or let+pars that don't refer to previous names, and there are more cond/if choices */










/* from s7.c lines 15737-15769 */
#if !WITH_PURE_S7

#endif


/* moved to src/s7_debug.c */

#define NUM_INTEGER_WRAPPERS 4
#define NUM_REAL_WRAPPERS 4
#define NUM_COMPLEX_WRAPPERS 4
#define NUM_LET_WRAPPERS 4
#define NUM_SLOT_WRAPPERS 4

/* moved to src/s7_debug.c */


/* -------------------------------- initialization -------------------------------- */

















/* from s7.c lines 1589-1615 */
#if S7_DEBUGGING
#define symbol_is_in_small_symbol_set(Sc, Sym) symbol_is_in_small_symbol_set_1(Sc, Sym, __func__, __LINE__)

#define add_symbol_to_small_symbol_set(Sc, Sym) add_symbol_to_small_symbol_set_1(Sc, Sym, __func__, __LINE__)

#define clear_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_ignore, __func__, __LINE__)

#define begin_small_symbol_set(Sc) clear_small_symbol_set_1(Sc, set_begin, __func__, __LINE__)
#define end_small_symbol_set(Sc)   clear_small_symbol_set_1(Sc, set_end, __func__, __LINE__)

#else

#define symbol_is_in_small_symbol_set(Sc, Sym) (small_symbol_tag(Sym) == Sc->small_symbol_tag)



#define begin_small_symbol_set(Sc) clear_small_symbol_set(Sc)
#define end_small_symbol_set(Sc)
#endif


/* -------- big symbol set -------- */
#define symbol_is_in_big_symbol_set(Sc, Sym) (big_symbol_tag(Sym) == Sc->big_symbol_tag)
#define clear_big_symbol_set(Sc) Sc->big_symbol_tag++




/* from s7.c lines 2553-2579 */
#define WITH_OVERFLOW_ERROR true
#define WITHOUT_OVERFLOW_ERROR false

#define INT64_TO_DOUBLE_LIMIT (1LL << 53)
#define DOUBLE_TO_INT64_LIMIT (1LL << 53)

/* 9007199254740991LL is where a truncated double starts to skip integers (expt 2 53) = ca 1e16
 *   (ceiling (+ 1e16 1)) -> 10000000000000000
 *   (> 9007199254740993.0 9007199254740992.0) -> #f ; in non-gmp 64-bit doubles
 * but we can't fix this except in the gmp case because:
 *   (integer-decode-float (+ (expt 2.0 62) 100)) -> (4503599627370496 10 1)
 *   (integer-decode-float (+ (expt 2.0 62) 500)) -> (4503599627370496 10 1)
 *   (> (+ (expt 2.0 62) 500) (+ (expt 2.0 62) 100)) -> #f ; non-gmp again
 * i.e. the bits are identical.  We can't even detect when it has happened (without tedious effort), so should
 *   we just give an error for any floor (or whatever) of an arg>1e16?  (sin has a similar problem)?
 *   I think in the non-gmp case I'll throw an error in these cases because the results are bogus:
 *   (floor (+ (expt 2.0 62) 512)) -> 4611686018427387904
 *   (floor (+ (expt 2.0 62) 513)) -> 4611686018427388928
 * another case at the edge: (round 9007199254740992.51) -> 9007199254740992
 * This spells trouble for normal arithmetic in this range.  If no gmp,
 *    (- (+ (expt 2.0 62) 512) (+ (expt 2.0 62) 513)) = -1024.0 (should be -1.0)
 *    but we don't currently give an error in this case -- not sure what the right thing is.
 */

/* -------- optimize exponents -------- */

#define MAX_POW 64 /* faster startup if 32, but much slower in tbig; also waiting until use to init_pows is faster at startup, but slower in tbig */

/* from s7.c lines 13851-13865 */
#define FINE_UNSAFE_CLOSURE      (T_CLOSURE)
#define FINE_SAFE_CLOSURE        (T_CLOSURE      | T_SAFE_CLOSURE)

/* closure_star_is_fine: */
#define FINE_UNSAFE_CLOSURE_STAR (T_CLOSURE_STAR)
#define FINE_SAFE_CLOSURE_STAR   (T_CLOSURE_STAR | T_SAFE_CLOSURE)

/* closure_is_ok: */
#define OK_UNSAFE_CLOSURE_P      (T_CLOSURE                       | T_ONE_FORM)
#define OK_SAFE_CLOSURE_P        (T_CLOSURE      | T_SAFE_CLOSURE | T_ONE_FORM)
#define OK_UNSAFE_CLOSURE_M      (T_CLOSURE                       | T_MULTIFORM)
#define OK_SAFE_CLOSURE_M        (T_CLOSURE      | T_SAFE_CLOSURE | T_MULTIFORM)
#define OK_SAFE_CLOSURE_A        (T_CLOSURE      | T_SAFE_CLOSURE | T_ONE_FORM_FX_ARG)
/* since T_HAS_METHODS is on if there might be methods, this can protect us from that case */


/* from s7.c lines 15850-15864 */
#define H_integer_length "(integer-length arg) returns the number of bits required to represent the integer arg"
#define Q_integer_length sc->pcl_i
  #define defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define unsafe_defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_unsafe_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define semisafe_defun(Scheme_Name, C_Name, Req, Opt, Rst) \
    s7_define_semisafe_typed_function(sc, Scheme_Name, g_ ## C_Name, Req, Opt, Rst, H_ ## C_Name, Q_ ## C_Name)

  #define bool_defun(Scheme_Name, C_Name, Opt, SymId, Marker, Simple) \
    define_bool_function(sc, Scheme_Name, g_ ## C_Name, Opt, H_ ## C_Name, Q_ ## C_Name, SymId, Marker, Simple, b_ ## C_Name ## _setter)

  /* we need the sc->is_* symbols first for the procedure signature lists */
