/* s7_tc.c - tail-recursive conditional optimization initializers (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_optimizer_internal.h"
#include "s7_tc.h"

#define tick_tc(Sc, Op)
#define rec_test_clause(p) opt2_pair(p)
#define rec_done_clause(p) opt1_pair(p)
#define rec_call_clause(p) opt3_pair(p)
static inline void rec_set_test(s7_scheme *sc, s7_pointer p) { sc->rec_testf = fx_proc(p); sc->rec_testp = car(p); }
static inline void rec_set_res(s7_scheme *sc, s7_pointer p) { sc->rec_resf = fx_proc(p); sc->rec_resp = car(p); }
static inline void rec_set_f1(s7_scheme *sc, s7_pointer p) { sc->rec_f1f = fx_proc(p); sc->rec_f1p = car(p); }
static inline void rec_set_f2(s7_scheme *sc, s7_pointer p) { sc->rec_f2f = fx_proc(p); sc->rec_f2p = car(p); }
static inline void rec_set_f3(s7_scheme *sc, s7_pointer p) { sc->rec_f3f = fx_proc(p); sc->rec_f3p = car(p); }
static inline void rec_set_f4(s7_scheme *sc, s7_pointer p) { sc->rec_f4f = fx_proc(p); sc->rec_f4p = car(p); }
static inline void rec_set_f5(s7_scheme *sc, s7_pointer p) { sc->rec_f5f = fx_proc(p); sc->rec_f5p = car(p); }
static inline void rec_set_f6(s7_scheme *sc, s7_pointer p) { sc->rec_f6f = fx_proc(p); sc->rec_f6p = car(p); }
static inline void rec_set_f7(s7_scheme *sc, s7_pointer p) { sc->rec_f7f = fx_proc(p); sc->rec_f7p = car(p); }
static inline void rec_set_f8(s7_scheme *sc, s7_pointer p) { sc->rec_f8f = fx_proc(p); sc->rec_f8p = car(p); }


opt_pid_t opinit_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  const s7_pointer call1 = cadr(caller);
  const s7_pointer call2 = caddr(caller);

  const s7_pointer c_op = car(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_opLA_LAq);
  if ((is_symbol(c_op)) &&
      ((is_slot(global_slot(c_op))) &&
       ((is_global(c_op)) ||
	(s7_t_slot(sc, c_op) == global_slot(c_op)))))
    {
      const s7_pointer s_func = global_value(c_op);
      const s7_pointer slot = let_slots(sc->curlet);
      if (is_c_function(s_func))
	{
	  sc->pc = 0;
	  sc->rec_test_o = sc->opts[0];
	  if (bool_optimize(sc, rec_test_clause(code)))
	    {
	      const int32_t start_pc = sc->pc;
	      sc->rec_result_o = sc->opts[start_pc];
	      if (is_t_integer(slot_value(slot)))
		{
		  sc->rec_i_ii_f = s7_i_ii_function(s_func);
		  if ((sc->rec_i_ii_f) &&
		      (int_optimize(sc, rec_done_clause(code))))
		    {
		      sc->rec_a1_o = sc->opts[sc->pc];
		      if (int_optimize(sc, cdr(call1)))
			{
			  sc->rec_a2_o = sc->opts[sc->pc];
			  if (int_optimize(sc, cdr(call2)))
			    {
			      sc->rec_bool = a_is_cadr(code);
			      sc->rec_val1 = make_mutable_integer(sc, integer(slot_value(slot)));
			      slot_set_value(slot, sc->rec_val1);
			      if (sc->pc != 4) return(opt_int); /* call1/call2 above are more complicated than (- n 1) or the like */
			      sc->rec_fb1 = q_call(sc->rec_test_o).fb;
			      sc->rec_fi1 = q_call(sc->rec_result_o).fi;
			      sc->rec_fi2 = q_call(sc->rec_a1_o).fi;
			      sc->rec_fi3 = q_call(sc->rec_a2_o).fi;
			      return(opt_int_0);
			    }}}}
	      if (is_t_real(slot_value(slot)))
		{
		  sc->rec_d_dd_f = s7_d_dd_function(s_func);
		  if (sc->rec_d_dd_f)
		    {
		      sc->pc = start_pc;
		      sc->rec_result_o = sc->opts[start_pc];
		      if (float_optimize(sc, rec_done_clause(code)))
			{
			  sc->rec_a1_o = sc->opts[sc->pc];
			  if (float_optimize(sc, cdr(call1)))
			    {
			      sc->rec_a2_o = sc->opts[sc->pc];
			      if (float_optimize(sc, cdr(call2)))
				{
				  sc->rec_bool = a_is_cadr(code);
				  sc->rec_val1 = make_mutable_real(sc, real(slot_value(slot)));
				  slot_set_value(slot, sc->rec_val1);
				  return(opt_dbl);
				}}}}}}}}
  tick_tc(sc, OP_RECUR_IF_A_A_opLA_LAq);
  sc->rec_bool = a_is_cadr(code);
  sc->rec_fn = fn_proc(caller);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, cdr(call1));
  rec_set_f2(sc, cdr(call2));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_loc = 0;
  return(opt_ptr);
}

void opinit_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code); /* cdddr(code) */
  const s7_pointer call1 = cadr(caller);
  const s7_pointer call2 = caddr(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_opL2A_L2Aq);
  sc->rec_fn = fn_proc(caller);
  rec_set_test(sc, rec_test_clause(code));  /* cdr(code) */
  rec_set_res(sc, rec_done_clause(code));   /* cddr(code) or cdddr(code) */
  sc->rec_bool = true_is_done(code);
  rec_set_f1(sc, cdr(call1));
  rec_set_f2(sc, cddr(call1));
  rec_set_f3(sc, cdr(call2));
  rec_set_f4(sc, cddr(call2));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_loc = 0;
}

void opinit_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code); /* rec call */
  const s7_pointer call1 = cadr(caller);
  const s7_pointer call2 = caddr(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_opL3A_L3Aq);
  sc->rec_fn = fn_proc(caller);
  rec_set_test(sc, rec_test_clause(code));  /* cdr(code) */
  rec_set_res(sc, rec_done_clause(code));   /* cddr(code) or cdddr(code) */
  sc->rec_bool = true_is_done(code);
  rec_set_f1(sc, cdr(call1));
  rec_set_f2(sc, cddr(call1));
  rec_set_f3(sc, cdddr(call1));
  rec_set_f4(sc, cdr(call2));
  rec_set_f5(sc, cddr(call2));
  rec_set_f6(sc, cdddr(call2));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_slot3 = next_slot(sc->rec_slot2);
  sc->rec_loc = 0;
}

void opinit_if_a_a_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  tick_tc(sc, OP_RECUR_IF_A_A_IF_A_A_opLA_LAq);
  rec_set_f1(sc, rec_done_clause(code));
  rec_set_f2(sc, cdr(rec_done_clause(code)));
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, cdr(rec_test_clause(code)));
  rec_set_f3(sc, cdadr(caller));
  rec_set_f4(sc, rec_call_clause(caller));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
}

void opinit_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  s7_pointer p;
  tick_tc(sc, OP_RECUR_IF_A_A_IF_A_A_opL2A_L2Aq);
  rec_set_f1(sc, rec_done_clause(code));
  rec_set_f2(sc, cdr(rec_done_clause(code)));
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, cdr(rec_test_clause(code)));
  p = cdadr(caller);
  rec_set_f3(sc, p);
  rec_set_f4(sc, cdr(p));
  p = rec_call_clause(caller);
  rec_set_f5(sc, p);
  rec_set_f6(sc, cdr(p));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
}

void opinit_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  s7_pointer p;
  rec_set_f1(sc, rec_done_clause(code));
  rec_set_f2(sc, cdr(rec_done_clause(code)));
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, cdr(rec_test_clause(code)));
  tick_tc(sc, OP_RECUR_IF_A_A_IF_A_A_opL3A_L3Aq);

  p = cdadr(caller);
  rec_set_f3(sc, p);
  rec_set_f4(sc, cdr(p));
  rec_set_f5(sc, cddr(p));
  p = rec_call_clause(caller);
  rec_set_f6(sc, p);
  rec_set_f7(sc, cdr(p));
  rec_set_f8(sc, cddr(p));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_slot3 = next_slot(sc->rec_slot2);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
}

opt_pid_t opinit_if_a_a_opa_laq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  const bool la_op = a_is_cadr(caller);
  const s7_pointer c_op = car(caller);
  if ((is_symbol(c_op)) &&
      ((is_slot(global_slot(c_op))) &&
       ((is_global(c_op)) ||
	(s7_t_slot(sc, c_op) == global_slot(c_op)))))
    {
      const s7_pointer s_func = global_value(c_op), slot = let_slots(sc->curlet);
      if (is_c_function(s_func))
	{
	  sc->pc = 0;
	  sc->rec_test_o = sc->opts[0];
	  if (bool_optimize(sc, rec_test_clause(code))) /* (zero? x) */
	    {
	      const int32_t start_pc = sc->pc;
	      sc->rec_result_o = sc->opts[start_pc];
	      if (is_t_integer(slot_value(slot)))
		{
		  sc->rec_i_ii_f = s7_i_ii_function(s_func);
		  if ((sc->rec_i_ii_f) &&
		      (int_optimize(sc, rec_done_clause(code)))) /* x as return */
		    {
		      sc->rec_a1_o = sc->opts[sc->pc];
		      if (int_optimize(sc, (la_op) ? cdr(caller) : cddr(caller))) /* x in (+ x ...) */
			{
			  sc->rec_a2_o = sc->opts[sc->pc];
			  if (int_optimize(sc, cdr(rec_call_clause(caller)))) /* arg of recur call: (- x 1) */
			    {
			      sc->rec_val1 = make_mutable_integer(sc, integer(slot_value(slot)));
			      slot_set_value(slot, sc->rec_val1);
			      return(opt_int);
			    }}}}}}}
  /* not int: a_op: (lis (cons (car lis) (copy-list-1 (cdr lis)))),
   *         la_op: ((car lis) (copy-list-1 (cdr lis))),
   *         opt3: ((cdr lis))
   * (if (not (pair? lis)) lis (cons (car lis) (copy-list (cdr lis))))
   *
   * not int: a_op: (1 (lcm n (flcm (- n 1)))),
   *         la_op: (n (flcm (- n 1))),
   *         opt3: ((- n 1))
   * (if (<= n 1) 1 (lcm n (flcm (- n 1)))) 1 1
   */
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, (la_op) ? cdr(caller) : cddr(caller));  /* a arg */
  rec_set_f2(sc, cdr(rec_call_clause(caller)));          /* la arg */
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
  return(opt_ptr);
}

void opinit_if_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  const bool la_op = a_is_cadr(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_opA_L2Aq);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, (la_op) ? cdr(caller) : cddr(caller));
  rec_set_f2(sc, cdr(rec_call_clause(caller)));
  rec_set_f3(sc, cddr(rec_call_clause(caller)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_fn = fn_proc(caller);
  sc->rec_bool = true_is_done(code);
  sc->rec_loc = 0;
  if (la_op) {sc->rec_p1 = sc->t2_1; sc->rec_p2 = sc->t2_2;} else {sc->rec_p1 = sc->t2_2; sc->rec_p2 = sc->t2_1;}
}

void opinit_if_a_a_opa_l3aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  const bool la_op = a_is_cadr(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_opA_L3Aq);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, (la_op) ? cdr(caller) : cddr(caller));
  rec_set_f2(sc, cdr(rec_call_clause(caller)));
  rec_set_f3(sc, cddr(rec_call_clause(caller)));
  rec_set_f4(sc, cdddr(rec_call_clause(caller)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_slot3 = next_slot(sc->rec_slot2);
  sc->rec_fn = fn_proc(caller);
  sc->rec_bool = true_is_done(code);
  sc->rec_loc = 0;
  if (la_op) {sc->rec_p1 = sc->t2_1; sc->rec_p2 = sc->t2_2;} else {sc->rec_p1 = sc->t2_2; sc->rec_p2 = sc->t2_1;}
}

void opinit_if_a_a_opa_la_laq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  tick_tc(sc, OP_RECUR_IF_A_A_opA_LA_LAq);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, cdr(caller));
  rec_set_f2(sc, cdaddr(caller));
  rec_set_f3(sc, cdr(rec_call_clause(caller)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
  sc->rec_bool = true_is_done(code);
}

void opinit_if_a_a_opla_la_laq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  tick_tc(sc, OP_RECUR_IF_A_A_opLA_LA_LAq);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  rec_set_f1(sc, cdadr(caller));
  rec_set_f2(sc, cdaddr(caller));
  rec_set_f3(sc, cdr(rec_call_clause(caller)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
  sc->rec_bool = true_is_done(code);
}

void opinit_if_a_a_and_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  const s7_pointer la1 = caddr(caller);
  const s7_pointer la2 = cadddr(caller);
  tick_tc(sc, OP_RECUR_IF_A_A_AND_A_L2A_L2A);
  rec_set_test(sc, cdr(code));
  rec_set_res(sc, cddr(code));
  rec_set_f1(sc, cdr(caller));
  rec_set_f2(sc, cdr(la1));
  rec_set_f3(sc, cddr(la1));
  rec_set_f4(sc, cdr(la2));
  rec_set_f5(sc, cddr(la2));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_loc = 0;
}

void opinit_cond_a_a_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  s7_pointer p;
  tick_tc(sc, OP_RECUR_COND_A_A_A_A_opA_L2Aq);
  rec_set_test(sc, cadr(code));
  rec_set_res(sc, cdadr(code));
  p = caddr(code);
  rec_set_f1(sc, p);
  rec_set_f2(sc, cdr(p));
  rec_set_f3(sc, cdr(caller));
  rec_set_f4(sc, rec_call_clause(caller));
  rec_set_f5(sc, cdr(rec_call_clause(caller)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_fn = fn_proc(caller);
  sc->rec_loc = 0;
}

void opinit_cond_a_a_a_l2a_opa_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);           /* opA_L2A */
  s7_pointer p;
  tick_tc(sc, OP_RECUR_IF_A_A_IF_A_L2A_opA_L2Aq);
  rec_set_test(sc, rec_test_clause(code));
  rec_set_res(sc, rec_done_clause(code));
  p = rec_done_clause(cdr(code)); /* (cond) ? caddr(code) : cdr(cadddr(code)); */
  rec_set_f1(sc, p);
  p = cdadr(p);
  rec_set_f2(sc, p);
  rec_set_f3(sc, cdr(p));
  rec_set_f4(sc, cdr(caller));
  p = cdr(rec_call_clause(caller));  /* (L)AA */
  rec_set_f5(sc, p);
  rec_set_f6(sc, cdr(p));
  sc->rec_fn = fn_proc(caller);
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_loc = 0;
}

opt_pid_t opinit_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer caller = rec_call_clause(code);
  tick_tc(sc, OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq);
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);

  if ((is_t_integer(slot_value(sc->rec_slot1))) &&
      (is_t_integer(slot_value(sc->rec_slot2))))
    {
      sc->pc = 0;
      sc->rec_test_o = sc->opts[0];
      if (bool_optimize(sc, cadr(code)))
	{
	  sc->rec_result_o = sc->opts[sc->pc];
	  if (int_optimize(sc, cdadr(code)))
	    {
	      const s7_pointer l2a1 = caddr(code);
	      sc->rec_a1_o = sc->opts[sc->pc];
	      if (bool_optimize(sc, l2a1))
		{
		  sc->rec_a2_o = sc->opts[sc->pc];
	  	  if (int_optimize(sc, cdadr(l2a1)))
		    {
		      sc->rec_a3_o = sc->opts[sc->pc];
		      if (int_optimize(sc, cddadr(l2a1)))
			{
			  const s7_pointer l2a2 = cadr(cadddr(code)), l2a3 = caddr(l2a2);
			  sc->rec_a4_o = sc->opts[sc->pc];
			  if (int_optimize(sc, cdr(l2a2)))
			    {
			      sc->rec_a5_o = sc->opts[sc->pc];
			      if (int_optimize(sc, cdr(l2a3)))
				{
				  sc->rec_a6_o = sc->opts[sc->pc];
				  if (int_optimize(sc, cddr(l2a3)))
				    {
				      sc->rec_val1 = make_mutable_integer(sc, integer(slot_value(sc->rec_slot1)));
				      slot_set_value(sc->rec_slot1, sc->rec_val1);
				      sc->rec_val2 = make_mutable_integer(sc, integer(slot_value(sc->rec_slot2)));
				      slot_set_value(sc->rec_slot2, sc->rec_val2);
				      if (sc->pc != 8)
					return(opt_int);
				      sc->rec_fb1 = q_call(sc->rec_test_o).fb;
				      sc->rec_fb2 = q_call(sc->rec_a1_o).fb;
				      sc->rec_fi1 = q_call(sc->rec_result_o).fi;
				      sc->rec_fi2 = q_call(sc->rec_a2_o).fi;
				      sc->rec_fi3 = q_call(sc->rec_a3_o).fi;
				      sc->rec_fi4 = q_call(sc->rec_a4_o).fi;
				      sc->rec_fi5 = q_call(sc->rec_a5_o).fi;
				      sc->rec_fi6 = q_call(sc->rec_a6_o).fi;
				      return(opt_int_0);
				    }}}}}}}}}
  rec_set_test(sc, cadr(code));
  rec_set_res(sc, cdadr(code));
  {
    s7_pointer p = caddr(code);
    rec_set_f1(sc, p);
    p = cdadr(p);      /* not sc->rec_f1p = car(caddr(code)) */
    rec_set_f2(sc, p);
    rec_set_f3(sc, cdr(p));
    rec_set_f4(sc, cdr(caller));
    p = rec_call_clause(caller);
    rec_set_f5(sc, p);
    rec_set_f6(sc, cdr(p));
  }
  sc->rec_loc = 0;
  return(opt_ptr);
}

void opinit_and_a_or_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer orp = cdr(rec_call_clause(code));
  tick_tc(sc, OP_RECUR_AND_A_OR_A_L2A_L2A);
  rec_set_test(sc, cdr(code));
  rec_set_res(sc, orp);
  rec_set_f1(sc, cdr(cadr(orp)));
  rec_set_f2(sc, cddr(cadr(orp)));
  rec_set_f3(sc, cdr(caddr(orp)));
  rec_set_f4(sc, cddr(caddr(orp)));
  sc->rec_slot1 = let_slots(sc->curlet);
  sc->rec_slot2 = next_slot(sc->rec_slot1);
  sc->rec_loc = 0;
}
