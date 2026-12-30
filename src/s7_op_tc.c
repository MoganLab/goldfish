#include "s7_internal.h"
#include "s7_op_tc.h"
#include "s7_fx.h"
#include "s7_let_core.h"
#include "s7_scheme_read.h"
#include "s7_port.h"
#include "s7_object_sequence.h"
#include "s7_optimizer_internal.h"
#define make_mutable_real(Sc, N) s7_make_mutable_real(Sc, N)

s7_pointer wrap_let(s7_scheme *sc, s7_pointer old_let);
s7_pointer wrap_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value);
#define rec_test_clause(p)        opt2_pair(p)
#define rec_done_clause(p)        opt1_pair(p)
#define rec_call_clause(p)        opt3_pair(p)
bool int_optimize(s7_scheme *sc, s7_pointer expr);
#define q_call(o) o->v[0]
#define q_arg2(o)      o->v[2]
#define q_arg1(o)      o->v[1]
bool float_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize_nw(s7_scheme *sc, s7_pointer expr);
void inline_file_write_char(s7_scheme *sc, uint8_t c, s7_pointer port);
void let_set_has_pending_value(s7_pointer let);
void let_clear_has_pending_value(s7_scheme *sc, s7_pointer let);
bool opt_b_ii_sc_lt(opt_info *o);
bool opt_b_ii_sc_lt_0(opt_info *o);
s7_int opt_i_ii_sc_sub(opt_info *o);
bool opt_b_dd_sc_lt(opt_info *o);
s7_double opt_d_dd_sc_sub(opt_info *o);
s7_pointer fx_subtract_u1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_null_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tU_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer read_char_p_p(s7_scheme *sc, s7_pointer port);
s7_pointer fx_is_eof_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_direct(s7_scheme *sc, s7_pointer arg);

s7_pointer wrap_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value)
{
  s7_pointer let = wrap_let(sc, old_let); /* increments let_number */
  s7_pointer slot = wrap_slot(sc, symbol, value);
  symbol_set_local_slot(symbol, sc->let_number, slot);
  slot_set_next(slot, slot_end);
  let_set_slots(let, slot);
  return(let);
}

#if S7_DEBUGGING
void tick_tc(s7_scheme *sc, int32_t op)
{
  sc->tc_rec_calls[op]++;
}
#else
#define tick_tc(Sc, Op)
#endif

bool op_tc_case_la(s7_scheme *sc, s7_pointer code, int vars)
{
  /* opt1_any(clause) = key, has_tc(arg) = is tc call, opt2_any(clause) = result: has_tc(la arg) has_fx(val) or ((...)...) */
  #define case_clause_key(p) opt1_any(p)
  #define case_clause_result(p) opt2_any(p)
  const s7_pointer clauses = cddr(code), la_slot = let_slots(sc->curlet), selp = cdr(code);
  s7_pointer endp;
  const s7_pointer l2a_slot = (vars == 1) ? NULL : next_slot(la_slot);
  const s7_pointer l3a_slot = (vars <= 2) ? NULL : next_slot(l2a_slot);
  const s7_int len = opt3_arglen(cdr(code));
  tick_tc(sc, (vars == 1) ? OP_TC_CASE_LA : ((vars == 2) ? OP_TC_CASE_L2A : OP_TC_CASE_L3A));

  if (len == 3)
    {
      while (true)
	{
	  const s7_pointer selector = fx_call(sc, selp);
	  if (selector == case_clause_key(clauses))
	    endp = case_clause_result(clauses);
	  else
	    {
	      s7_pointer p = cdr(clauses);
	      endp = (selector == case_clause_key(p)) ? case_clause_result(p) : case_clause_result(cdr(p)); /* there's always an else */
	    }
	  if (has_tc(endp))
	    {
	      slot_set_value(la_slot, fx_call(sc, cdr(endp)));
	      if (vars > 1) slot_set_value(l2a_slot, fx_call(sc, cddr(endp)));
	      if (vars > 2) slot_set_value(l3a_slot, fx_call(sc, cdddr(endp)));
	    }
	  else break;
	}}
  else
    while (true)
      {
	const s7_pointer selector = fx_call(sc, selp);
	s7_pointer p;
	for (p = clauses; is_pair(cdr(p)); p = cdr(p))
	  if (selector == case_clause_key(p)) {endp = case_clause_result(p); goto CASE_ALA_END;}
	endp = case_clause_result(p); /* else clause */
      CASE_ALA_END:
	if (has_tc(endp))
	  {
	    slot_set_value(la_slot, fx_call(sc, cdr(endp)));
	    if (vars > 1) slot_set_value(l2a_slot, fx_call(sc, cddr(endp)));
	    if (vars > 2) slot_set_value(l3a_slot, fx_call(sc, cdddr(endp)));
	  }
	else break;
      }
  if (has_fx(endp))
    {
      sc->value = fx_call(sc, endp);
      return(true); /* continue */
    }
  sc->code = endp;
  return(false);    /* goto BEGIN (not like op_tc_z below) */
}

s7_pointer op_tc_when_la(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  tick_tc(sc, OP_TC_WHEN_LA);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      slot_set_value(la_slot, fx_call(sc, la));
    }
  return(sc->unspecified);
}

s7_pointer op_tc_when_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_WHEN_L2A);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  sc->rec_p1 = sc->unused;
  return(sc->unspecified);
}

s7_pointer op_tc_when_l3a(s7_scheme *sc, s7_pointer code)
{
  const bool when_case = (!true_is_done(code));
  const s7_pointer if_test = cadr(code), body = cddr(code), la_slot = let_slots(sc->curlet);
  const s7_function tf = fx_proc(cdr(code));
  const s7_pointer la_call = opt3_pair(code);
  const s7_pointer la = cdar(la_call);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l3a = cdr(l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_WHEN_L3A);
  while ((tf(sc, if_test) != sc->F) == when_case)
    {
      for (s7_pointer p = body; p != la_call; p = cdr(p)) fx_call(sc, p);
      sc->rec_p1 = fx_call(sc, la);
      sc->rec_p2 = fx_call(sc, l2a);
      slot_set_value(l3a_slot, fx_call(sc, l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  sc->rec_p1 = sc->unused;
  return(sc->unspecified);
}

static bool op_tc_z(s7_scheme *sc, s7_pointer expr)
{
  if (has_fx(expr))
    {
      sc->value = fx_call(sc, expr);
      return(true);
    }
  sc->code = car(expr);
  return(false);
}

bool op_tc_if_a_z_la(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  tick_tc(sc, OP_TC_IF_A_Z_LA);
  if (is_t_integer(slot_value(la_slot)))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0], *o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, la))
	    {
	      s7_pointer val = make_mutable_integer(sc, integer(slot_value(la_slot)));
	      slot_set_value(la_slot, val);
	      while (q_call(o).fb(o) != true_quits) {set_integer(val, q_call(o1).fi(o1));}
	      return(op_tc_z(sc, if_done));
	    }}}
  if (fx_proc(la) == fx_cdr_t)
    while ((fx_call(sc, if_test) != sc->F) != true_quits)
      {
	if (!is_pair(slot_value(la_slot)))
	  sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, slot_value(la_slot), sc->type_names[T_PAIR]);
	slot_set_value(la_slot, cdr(slot_value(la_slot)));
      }
  else while ((fx_call(sc, if_test) != sc->F) != true_quits) {slot_set_value(la_slot, fx_call(sc, la));}
  return(op_tc_z(sc, if_done));
}

bool op_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  s7_function tf;
  s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_IF_A_Z_L2A);
  if (!no_bool_opt(code))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0], *o1 = sc->opts[sc->pc], *o2;
	  const int32_t start_pc = sc->pc;
	  if ((is_t_integer(slot_value(la_slot))) &&
	      (is_t_integer(slot_value(l2a_slot))))
	    {
	      if (int_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (int_optimize(sc, l2a))
		    {
		      s7_int (*fi1)(opt_info *o) = q_call(o1).fi;
		      s7_int (*fi2)(opt_info *o) = q_call(o2).fi;
		      bool (*fb)(opt_info *o) = q_call(o).fb;
		      const s7_pointer val1 = make_mutable_integer(sc, integer(slot_value(la_slot)));
		      s7_pointer val2;
		      slot_set_value(la_slot, val1);
		      slot_set_value(l2a_slot, val2 = make_mutable_integer(sc, integer(slot_value(l2a_slot))));
		      if ((true_quits) &&
			  ((fb == opt_b_ii_sc_lt) || (fb == opt_b_ii_sc_lt_0)) &&
			  (fi1 == opt_i_ii_sc_sub))
			{ /* trclo: (if (< i 0) sum (loop (- i 1) (+ i sum))) */
			  s7_int lim = q_arg2(o).i, m = q_arg2(o1).i;
			  s7_pointer slot1 = q_arg1(o).p, slot2 = q_arg1(o1).p;
			  while (integer(slot_value(slot1)) >= lim)
			    {
			      s7_int i1 = integer(slot_value(slot2)) - m;
			      set_integer(val2, fi2(o2));
			      set_integer(val1, i1);
			    }}
		      else /* s7test: (let facter ((n n0) (result 1)) (if (= n 0) result (facter (- n 1) (* n result))) */
			while (fb(o) != true_quits)
			  {
			    s7_int i1 = fi1(o1);
			    set_integer(val2, fi2(o2));
			    set_integer(val1, i1);
			  }
		      return(op_tc_z(sc, if_done));
		    }}}

	  if ((is_t_real(slot_value(la_slot))) &&
	      (is_t_real(slot_value(l2a_slot))))
	    {
	      sc->pc = start_pc;
	      if (float_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (float_optimize(sc, l2a))
		    {
		      s7_double (*fd1)(opt_info *o) = q_call(o1).fd;
		      s7_double (*fd2)(opt_info *o) = q_call(o2).fd;
		      bool (*fb)(opt_info *o) = q_call(o).fb;
		      const s7_pointer val1 = make_mutable_real(sc, real(slot_value(la_slot)));
		      const s7_pointer val2 = make_mutable_real(sc, real(slot_value(l2a_slot)));
		      slot_set_value(la_slot, val1);
		      slot_set_value(l2a_slot, val2);
		      if ((true_quits) &&
			  (fb == opt_b_dd_sc_lt) &&
			  (fd1 == opt_d_dd_sc_sub))
			{ /* trclo: (if (< i 0.0) sum (loop (- i 1.0) (+ i sum))) */
			  s7_double lim = q_arg2(o).x;
			  s7_double m = q_arg2(o1).x;
			  s7_pointer slot1 = q_arg1(o).p;
			  s7_pointer slot2 = q_arg1(o1).p;
			  while (real(slot_value(slot1)) >= lim)
			    {
			      s7_double x1 = real(slot_value(slot2)) - m;
			      set_real(val2, fd2(o2));
			      set_real(val1, x1);
			    }}
		      else /* trclo: (if (>= i 0.0) (loop (- i 1.0) (+ i sum)) sum) */
			while (fb(o) != true_quits)
			  {
			    s7_double x1 = fd1(o1);
			    set_real(val2, fd2(o2));
			    set_real(val1, x1);
			  }
		      clear_mutable_number(val1);
		      clear_mutable_number(val2);
		      return(op_tc_z(sc, if_done));
		    }}}}
      set_no_bool_opt(code);
    }
  tf = fx_proc(if_test);
  if_test = car(if_test);
  if (true_quits)
    {
      if ((fx_proc(la) == fx_cdr_t) && (is_pair(slot_value(la_slot))))
	{
	  if ((fx_proc(l2a) == fx_subtract_u1) && (fn_proc(if_test) == g_num_eq_xi) &&  /* was also (fx_proc(if_test) == fx_num_eq_ui) but we cloberred if_test above */
	      (is_t_integer(slot_value(l2a_slot))))
	    { /* list-tail ferchrissake */
	      const s7_int end = integer(caddr(if_test));
	      s7_pointer lst = slot_value(la_slot);
	      for (s7_int start = integer(slot_value(l2a_slot)); start > end; start--)
		lst = cdr(lst);
	      slot_set_value(la_slot, lst);
	      return(op_tc_z(sc, if_done));
	    }
	  if (tf == fx_is_null_t)
	    {
	      do {
		s7_pointer p;
		if (is_pair(slot_value(la_slot))) /* needed if improper list passed here */
		  p = cdr(slot_value(la_slot));
		else sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, slot_value(la_slot), sc->type_names[T_PAIR]);
		slot_set_value(l2a_slot, fx_call(sc, l2a));
		slot_set_value(la_slot, p);
	      } while (!is_null(slot_value(la_slot)));
	      return(op_tc_z(sc, if_done));
	    }}
      while (tf(sc, if_test) == sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  else
    {
      if ((tf == fx_is_pair_t) && (fx_proc(la) == fx_cdr_t) && (is_pair(slot_value(la_slot))))
	{
	  /* we need to save la new value before getting the new l2a value since l2a might refer to the current la value or vice versa */
	  do {
	    s7_pointer p = cdr(slot_value(la_slot));
	    slot_set_value(l2a_slot, fx_call(sc, l2a));
	    slot_set_value(la_slot, p);
	  } while (is_pair(slot_value(la_slot)));
	  return(op_tc_z(sc, if_done));
	}
      while (tf(sc, if_test) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  return(op_tc_z(sc, if_done));
}

bool op_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer code)
{
  const bool true_quits = true_is_done(code);
  const s7_pointer la_slot = let_slots(sc->curlet);
  s7_pointer if_test = rec_test_clause(code);
  const s7_pointer if_done = rec_done_clause(code);
  const s7_pointer la = rec_call_clause(code);
  const s7_pointer l2a = cdr(la);
  const s7_pointer l3a = cdr(l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  const s7_function tf = fx_proc(if_test);
  tick_tc(sc, OP_TC_IF_A_Z_L3A);
  if_test = car(if_test);
  while ((tf(sc, if_test) != sc->F) != true_quits)
    {
      sc->rec_p1 = fx_call(sc, la);
      sc->rec_p2 = fx_call(sc, l2a);
      slot_set_value(l3a_slot, fx_call(sc, l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, if_done));
}

s7_pointer op_tc_and_a_or_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  tick_tc(sc, OP_TC_AND_A_OR_A_LA);  /* cell_optimize here is slower! */
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  tick_tc(sc, OP_TC_OR_A_AND_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or1 = cdadr(fx_and);
  const s7_pointer fx_or2 = cdr(fx_or1);
  const s7_pointer fx_la = cdadr(fx_or2);
  tick_tc(sc, OP_TC_AND_A_OR_A_A_LA);
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or1);
      if (p != sc->F) return(p);
      p = fx_call(sc, fx_or2);
      if (p != sc->F) return(p);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and1 = cdadr(fx_or);
  const s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  tick_tc(sc, OP_TC_OR_A_AND_A_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if ((fx_call(sc, fx_and1) == sc->F) ||
	  (fx_call(sc, fx_and2) == sc->F))
	return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_a_and_a_a_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or1 = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or2 = cdr(fx_or1);
  const s7_pointer fx_and1 = cdadr(fx_or2);
  const s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  tick_tc(sc, OP_TC_OR_A_A_AND_A_A_LA);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or1);
      if (result != sc->F) return(result);
      result = fx_call(sc, fx_or2);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and1) == sc->F) return(sc->F);
      if (fx_call(sc, fx_and2) == sc->F) return(sc->F);
      slot_set_value(la_slot, fx_call(sc, fx_la));
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_AND_A_OR_A_L2A);

  if ((fx_proc(fx_and) == fx_not_is_null_u) && (fx_proc(fx_or) == fx_is_null_t) &&
      (fx_proc(fx_la) == fx_cdr_t) && (fx_proc(fx_l2a) == fx_cdr_u))
    {
      s7_pointer la_val = slot_value(la_slot), l2a_val = slot_value(l2a_slot);
      while (true)
	{
	  if (is_null(l2a_val)) return(sc->F);
	  if (is_null(la_val)) return(sc->T);
	  if (!is_pair(l2a_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, l2a_val, sc->type_names[T_PAIR]);
	  if (!is_pair(la_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, la_val, sc->type_names[T_PAIR]);
	  la_val = cdr(la_val);
	  l2a_val = cdr(l2a_val);
	}}
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      sc->rec_p1 = fx_call(sc, fx_la);
      slot_set_value(l2a_slot, fx_call(sc, fx_l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_L2A);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      slot_set_value(l2a_slot, fx_call(sc, fx_l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_and_a_or_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_and = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_or = cdadr(fx_and);
  const s7_pointer fx_la = cdadr(fx_or);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_AND_A_OR_A_L3A);
  while (true)
    {
      s7_pointer p;
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      p = fx_call(sc, fx_or);
      if (p != sc->F) return(p);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer fx_and = cdadr(fx_or);
  const s7_pointer fx_la = cdadr(fx_and);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_L3A);
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if (fx_call(sc, fx_and) == sc->F) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(sc->F);
}

s7_pointer op_tc_or_a_and_a_a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer fx_or = cdr(code), la_slot = let_slots(sc->curlet);
  s7_pointer fx_and1 = opt3_pair(fx_or); /* (or_case) ? cdadr(fx_or) : cdaddr(fx_or); */
  s7_pointer fx_and2 = cdr(fx_and1);
  const s7_pointer fx_la = cdadr(fx_and2);
  const s7_pointer fx_l2a = cdr(fx_la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer fx_l3a = cdr(fx_l2a);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_OR_A_AND_A_A_L3A);
  if ((fx_proc(fx_and1) == fx_not_a) && (fx_proc(fx_and2) == fx_not_a))
    {
      fx_and1 = cdar(fx_and1);
      fx_and2 = cdar(fx_and2);
      while (true)
	{
	  s7_pointer result = fx_call(sc, fx_or);
	  if (result != sc->F) return(result);
	  if ((fx_call(sc, fx_and1) != sc->F) || (fx_call(sc, fx_and2) != sc->F)) return(sc->F);
	  sc->rec_p1 = fx_call(sc, fx_la);
	  sc->rec_p2 = fx_call(sc, fx_l2a);
	  slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
	  slot_set_value(la_slot, sc->rec_p1);
	  slot_set_value(l2a_slot, sc->rec_p2);
	}}
  while (true)
    {
      s7_pointer result = fx_call(sc, fx_or);
      if (result != sc->F) return(result);
      if ((fx_call(sc, fx_and1) == sc->F) || (fx_call(sc, fx_and2) == sc->F)) return(sc->F);
      sc->rec_p1 = fx_call(sc, fx_la);
      sc->rec_p2 = fx_call(sc, fx_l2a);
      slot_set_value(l3a_slot, fx_call(sc, fx_l3a));
      slot_set_value(la_slot, sc->rec_p1);
      slot_set_value(l2a_slot, sc->rec_p2);
    }
  return(sc->F);
}

bool op_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer code, bool z_first)
{
  s7_pointer if1_test, if1_true, if1_false, if2_test, if2_z, la, endp, la_slot = let_slots(sc->curlet);
  bool tc_and = (car(code) == sc->and_symbol);
  bool tc_cond = (car(code) == sc->cond_symbol);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_Z_LA);
  if (!tc_cond)                 /* code: (if a1 z1 (if a2 z2 la) or (and a1 (if a2 z la))? */
    {
      if1_test = cdr(code);
      if1_true = (!tc_and) ? cdr(if1_test) : sc->F;
      if1_false = (!tc_and) ? cadr(if1_true) : cadr(if1_test);
      if2_test = cdr(if1_false);
      if2_z = (z_first) ? cdr(if2_test) : cddr(if2_test);
      la = (z_first) ? cdaddr(if2_test) : cdadr(if2_test);
    }
  else
    {
      if1_test = cadr(code);    /* code: (cond (a1 z1) (a2 z2|la) (else la|z3)) */
      if1_true = cdr(if1_test);
      if1_false = caddr(code);  /* (a2 z2|la) */
      if2_test = if1_false;
      if2_z = (z_first) ? cdr(if2_test) : cdr(cadddr(code));
      la = (z_first) ? cdadr(cadddr(code)) : cdadr(caddr(code));
    }
  if (is_t_integer(slot_value(la_slot)))
    {
      opt_info *o = sc->opts[0];
      sc->pc = 0;
      if (bool_optimize_nw(sc, if1_test))
 	{
	  opt_info *o1 = sc->opts[sc->pc];
  	  if (bool_optimize_nw(sc, if2_test))
  	    {
  	      opt_info *o2 = sc->opts[sc->pc];
  	      if (int_optimize(sc, la))
  		{
  		  s7_pointer val = make_mutable_integer(sc, integer(slot_value(la_slot)));
  		  slot_set_value(la_slot, val);
  		  if (tc_and)
  		    while (true)
  		      {
 			if (!q_call(o).fb(o)) {sc->value = sc->F; return(true);}
 			if (q_call(o1).fb(o1) == z_first) {endp = if2_z; break;}
 			set_integer(val, q_call(o2).fi(o2));
 		      }
  		  else
  		    while (true)
  		      {
 			if (q_call(o).fb(o)) {endp = if1_true; break;}
 			if (q_call(o1).fb(o1) == z_first) {endp = if2_z; break;}
 			set_integer(val, q_call(o2).fi(o2));
 		      }
  		  return(op_tc_z(sc, endp));
  		}}}}
  while (true)
    {
      if ((fx_call(sc, if1_test) == sc->F) == tc_and) {if (tc_and) {sc->value = sc->F; return(true);} else {endp = if1_true; break;}}
      if ((fx_call(sc, if2_test) == sc->F) != z_first) {endp = if2_z; break;}
      slot_set_value(la_slot, fx_call(sc, la));
    }
  return(op_tc_z(sc, endp));
}

bool op_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const bool cond = (car(code) == sc->cond_symbol);
  s7_pointer if2_test, if2_true, la, l2a, l2a_slot, endp, slot1;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_test = (cond) ? cadr(code) : cdr(code);
  const s7_pointer if1_true = cdr(if1_test);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_Z_L2A);
  if2_test = (cond) ? caddr(code) : cdadr(if1_true);
  if2_true = cdr(if2_test);
  la = (cond) ? opt3_pair(code) : cdadr(if2_true);  /* cdadr(cadddr(code)) */
  l2a = cdr(la);
  l2a_slot = next_slot(la_slot);
  slot1 = (fx_proc(if1_test) == fx_is_null_t) ? la_slot : ((fx_proc(if1_test) == fx_is_null_u) ? l2a_slot : NULL);
  if (slot1)
    {
      if ((slot1 == l2a_slot) && (fx_proc(if2_test) == fx_is_null_t) && (fx_proc(la) == fx_cdr_t) && (fx_proc(l2a) == fx_cdr_u) &&
	  (is_boolean(car(if1_true))) && (is_boolean(car(if2_true))))
	{ /* ugly... */
	  s7_pointer la_val = slot_value(la_slot), l2a_val = slot_value(l2a_slot);
	  while (true)
	    {
	      if (is_null(l2a_val)) {sc->value = car(if1_true); return(true);}
	      if (is_null(la_val)) {sc->value = car(if2_true); return(true);}
	      if (!is_pair(l2a_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, l2a_val, sc->type_names[T_PAIR]);
	      if (!is_pair(la_val)) sole_arg_wrong_type_error_nr(sc, sc->cdr_symbol, la_val, sc->type_names[T_PAIR]);
	      la_val = cdr(la_val);
	      l2a_val = cdr(l2a_val);
	    }}
      while (true)
	{
	  if (is_null(slot_value(slot1))) {endp = if1_true; break;}
	  if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	}}
  else
    while (true)
      {
	if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
	if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
	sc->rec_p1 = fx_call(sc, la);
	slot_set_value(l2a_slot, fx_call(sc, l2a));
	slot_set_value(la_slot, sc->rec_p1);
      }
  return(op_tc_z(sc, endp));
}

bool op_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer code)
{
  bool cond = car(code) == sc->cond_symbol;
  s7_pointer if2_test, if2_true, if2_false, la, l2a, l2a_slot, endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_test = (cond) ? cadr(code) : cdr(code);
  const s7_pointer if1_true = cdr(if1_test);
  if2_test = (cond) ? caddr(code) : cdadr(if1_true);
  if2_true = cdr(if2_test);
  if2_false = (cond) ? cdr(cadddr(code)) : cdr(if2_true);
  la = (cond) ? opt3_pair(code) : cdar(if2_true); /* cdadr(caddr(code)) */
  l2a = cdr(la);
  l2a_slot = next_slot(la_slot);
  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if (fx_call(sc, if2_test) == sc->F) {endp = if2_false; break;}
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

bool op_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer if1_test = cdr(code);
  s7_pointer endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer if1_true = cdr(if1_test);
  const s7_pointer if1_false = cadr(if1_true);
  const s7_pointer if2_test = cdr(if1_false);
  const s7_pointer if2_true = cdr(if2_test);
  const s7_pointer if2_false = cdr(if2_true);
  const s7_pointer la1 = cdar(if2_true);
  const s7_pointer la2 = cdar(if2_false);
  const s7_pointer l2a1 = cdr(la1);
  const s7_pointer l2a2 = cdr(la2);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a1 = cdr(l2a1);
  const s7_pointer l3a2 = cdr(l2a2);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  tick_tc(sc, OP_TC_IF_A_Z_IF_A_L3A_L3A);
  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if (fx_call(sc, if2_test) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la1);
	  sc->rec_p2 = fx_call(sc, l2a1);
	  slot_set_value(l3a_slot, fx_call(sc, l3a1));
	}
      else
	{
	  sc->rec_p1 = fx_call(sc, la2);
	  sc->rec_p2 = fx_call(sc, l2a2);
	  slot_set_value(l3a_slot, fx_call(sc, l3a2));
	}
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

bool op_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer code, bool zfirst) /* zfirst: z_l3a rather than l3a_z */
{
  const s7_pointer if1_test = cdr(code);
  s7_pointer endp;
  const s7_pointer la_slot = let_slots(sc->curlet);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer l3a_slot = next_slot(l2a_slot);
  const s7_pointer if1_true = cdr(if1_test);
  const s7_pointer if1_false = cadr(if1_true);
  const s7_pointer if2_test = cdr(if1_false);
  const s7_pointer if2_true = cdr(if2_test);
  const s7_pointer if2_false = cdr(if2_true);
  const s7_pointer zendp = (zfirst) ? if2_true : if2_false;
  const s7_pointer la2 = (zfirst) ? cdar(if2_false) : cdar(if2_true);
  const s7_pointer l2a2 = cdr(la2);
  const s7_pointer l3a2 = cdr(l2a2);
  tick_tc(sc, (zfirst) ? OP_TC_IF_A_Z_IF_A_Z_L3A : OP_TC_IF_A_Z_IF_A_L3A_Z);

  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      if ((fx_call(sc, if2_test) != sc->F) == zfirst) {endp = zendp; break;}
      sc->rec_p1 = fx_call(sc, la2);
      sc->rec_p2 = fx_call(sc, l2a2);
      slot_set_value(l3a_slot, fx_call(sc, l3a2));
      slot_set_value(l2a_slot, sc->rec_p2);
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, endp));
}

bool op_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer body = caddr(code);
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer la_slot = let_slots(outer_let);
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  const bool wrappable = has_fx(if_true);
  const s7_pointer if_false = cadddr(body);
  const s7_pointer la = cdr(if_false);
  s7_pointer let_var = caadr(code);
  const s7_pointer inner_let = (wrappable) ? wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var))) :
                                       make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_IF_A_Z_LA);
  set_curlet(sc, inner_let);
  if (!wrappable) gc_protect_via_stack(sc, inner_let);
  let_var = cdr(let_var);

  while (fx_call(sc, if_test) == sc->F)
    {
      slot_set_value(la_slot, fx_call(sc, la));
      set_curlet(sc, outer_let);
      slot_set_value(let_slot, fx_call(sc, let_var));
      set_curlet(sc, inner_let);
    }
  if (!wrappable) unstack_gc_protect(sc);
  if (!op_tc_z(sc, if_true)) return(false);
  let_set_slots(inner_let, slot_end);
  return(true);
}

bool op_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer body = caddr(code);
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer la_slot = let_slots(outer_let);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  const bool wrappable = has_fx(if_true);
  const s7_pointer if_false = cadddr(body);
  const s7_pointer la = cdr(if_false);
  const s7_pointer l2a = cddr(if_false);
  s7_pointer let_var = caadr(code);
  s7_pointer inner_let = (wrappable) ? wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var))) :
                                       make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_IF_A_Z_L2A);
  set_curlet(sc, inner_let);
  if (!wrappable) gc_protect_via_stack(sc, inner_let);
  let_var = cdr(let_var);
  if (!no_bool_opt(code))
    {
      sc->pc = 0;
      if (bool_optimize(sc, if_test))
	{
	  opt_info *o = sc->opts[0];
	  opt_info *o1 = sc->opts[sc->pc], *o2, *o3;
	  if ((is_t_integer(slot_value(la_slot))) &&
	      (is_t_integer(slot_value(l2a_slot))))
	    {
	      if (int_optimize(sc, la))
		{
		  o2 = sc->opts[sc->pc];
		  if (int_optimize(sc, l2a))
		    {
		      o3 = sc->opts[sc->pc];
		      set_curlet(sc, outer_let);
		      if (int_optimize(sc, let_var))
			{
			  s7_pointer val1 = make_mutable_integer(sc, integer(slot_value(la_slot)));
			  s7_pointer val2 = make_mutable_integer(sc, integer(slot_value(l2a_slot)));
			  s7_pointer val3 = make_mutable_integer(sc, integer(slot_value(let_slot)));
			  set_curlet(sc, inner_let);
			  slot_set_value(la_slot, val1);
			  slot_set_value(l2a_slot, val2);
			  slot_set_value(let_slot, val3);
			  while (!(q_call(o).fb(o)))
			    {
			      s7_int i1 = q_call(o1).fi(o1);
			      set_integer(val2, q_call(o2).fi(o2));
			      set_integer(val1, i1);
			      set_integer(val3, q_call(o3).fi(o3));
			    }
			  if (!wrappable) unstack_gc_protect(sc);
			  if (!op_tc_z(sc, if_true)) return(false);
			  let_set_slots(inner_let, slot_end);
			  return(true);
			}}}}}
      set_no_bool_opt(code);
    }
  while (fx_call(sc, if_test) == sc->F)
    {
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
      set_curlet(sc, outer_let);
      slot_set_value(let_slot, fx_call(sc, let_var));
      set_curlet(sc, inner_let);
    }
  if (!wrappable) unstack_gc_protect(sc);
  if (!op_tc_z(sc, if_true)) return(false);
  let_set_slots(inner_let, slot_end);
  return(true);
}

s7_pointer op_tc_let_when_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer p, la, l2a, let_var = caadr(code);
  const s7_pointer body = caddr(code), outer_let = sc->curlet;
  const bool when = (car(body) != sc->unless_symbol); /* can also be when or if */
  const s7_pointer if_test = cdr(body);
  const s7_pointer if_true = cddr(body);
  s7_pointer inner_let = wrap_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_WHEN_L2A);

  set_curlet(sc, inner_let);
  let_var = cdr(let_var);
  for (p = if_true; is_pair(cdr(p)); p = cdr(p));
  la = cdar(p);
  l2a = cddar(p);
  if ((car(la) == slot_symbol(let_slots(outer_let))) &&
      (car(l2a) == slot_symbol(next_slot(let_slots(outer_let)))))
    {
      if ((cdr(if_true) == p) && (!when))
	{
	  s7_pointer a1 = slot_value(let_slots(outer_let));
	  s7_pointer a2 = slot_value(next_slot(let_slots(outer_let)));
	  if ((is_input_port(a1)) && (is_output_port(a2)) && (is_string_port(a1)) && (is_file_port(a2)) &&
	      (!port_is_closed(a1)) && (!port_is_closed(a2)) && (fx_proc(if_true) == fx_c_tU_direct) &&
	      (fx_proc(let_var) == fx_c_t_direct) && (((s7_p_pp_t)opt3_direct(cdar(if_true))) == write_char_p_pp) &&
	      (((s7_p_p_t)opt2_direct(cdar(let_var))) == read_char_p_p) && (fx_proc(if_test) == fx_is_eof_t))
	    {
	      int32_t c = (int32_t)s7_character(slot_value(let_slots(inner_let)));
	      a1 = slot_value(let_slots(outer_let));
	      a2 = slot_value(next_slot(let_slots(outer_let)));
	      while (c != EOF)
		{
		  inline_file_write_char(sc, (uint8_t)c, a2);
		  c = string_read_char(sc, a1);
		}}
	  else
	    while (fx_call(sc, if_test) == sc->F)
	      {
		fx_call(sc, if_true);
		set_curlet(sc, outer_let);
		slot_set_value(let_slot, fx_call(sc, let_var));
		set_curlet(sc, inner_let);
	      }}
      else
	while (true)
	  {
	    s7_pointer p2 = fx_call(sc, if_test);
	    if (when) {if (p2 == sc->F) break;} else {if (p2 != sc->F) break;}
	    for (s7_pointer p1 = if_true; is_pair(cdr(p1)); p1 = cdr(p1))
	      fx_call(sc, p1);
	    set_curlet(sc, outer_let);
	    slot_set_value(let_slot, fx_call(sc, let_var));
	    set_curlet(sc, inner_let);
	  }}
  else
    {
      s7_pointer la_slot = let_slots(outer_let);
      s7_pointer l2a_slot = next_slot(la_slot);
      while (true)
	{
	  s7_pointer p2 = fx_call(sc, if_test);
	  if (when) {if (p2 == sc->F) break;} else {if (p2 != sc->F) break;}
	  for (s7_pointer p1 = if_true; is_pair(cdr(p1)); p1 = cdr(p1))
	    fx_call(sc, p1);
	  sc->rec_p1 = fx_call(sc, la);
	  slot_set_value(l2a_slot, fx_call(sc, l2a));
	  slot_set_value(la_slot, sc->rec_p1);
	  set_curlet(sc, outer_let);
	  slot_set_value(let_slot, fx_call(sc, let_var));
	  set_curlet(sc, inner_let);
	}}
  return(sc->unspecified);
}

bool op_tc_if_a_z_let_if_a_z_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer endp, slot;
  const s7_pointer if1_test = cdr(code), outer_let = sc->curlet, la_slot = let_slots(sc->curlet);
  const s7_pointer if1_true = cdr(if1_test);  /*   cddr(code) */
  const s7_pointer let_expr = cadr(if1_true); /* cadddr(code) */
  const s7_pointer let_vars = cadr(let_expr);
  const s7_pointer if2 = caddr(let_expr);
  const s7_pointer if2_test = cdr(if2);
  const s7_pointer if2_true = cdr(if2_test);  /*       cddr(if2) */
  const s7_pointer la = cdadr(if2_true);      /* cdr(cadddr(if2)) */
  const s7_pointer l2a = cdr(la);
  const s7_pointer l2a_slot = next_slot(la_slot);
  const s7_pointer inner_let = inline_make_let(sc, sc->curlet);
  tick_tc(sc, OP_TC_IF_A_Z_LET_IF_A_Z_L2A);

  gc_protect_via_stack(sc, inner_let);
  slot = make_slot(sc, caar(let_vars), sc->F);
  slot_set_next(slot, slot_end);
  let_set_slots(inner_let, slot);
  symbol_set_local_slot_unincremented(caar(let_vars), let_id(inner_let), slot);
  for (s7_pointer var = cdr(let_vars); is_pair(var); var = cdr(var))
    slot = add_slot_at_end(sc, let_id(inner_let), slot, caar(var), sc->F);

  while (true)
    {
      if (fx_call(sc, if1_test) != sc->F) {endp = if1_true; break;}
      slot = let_slots(inner_let);
      slot_set_value(slot, fx_call(sc, cdar(let_vars)));
      set_curlet(sc, inner_let);
      for (s7_pointer var = cdr(let_vars), slot1 = next_slot(slot); is_pair(var); var = cdr(var), slot1 = next_slot(slot1))
	slot_set_value(slot1, fx_call(sc, cdar(var)));

      if (fx_call(sc, if2_test) != sc->F) {endp = if2_true; break;}
      sc->rec_p1 = fx_call(sc, la);
      slot_set_value(l2a_slot, fx_call(sc, l2a));
      slot_set_value(la_slot, sc->rec_p1);
      set_curlet(sc, outer_let);
    }
  sc->rec_p1 = sc->unused;
  unstack_gc_protect(sc);
  return(op_tc_z(sc, endp)); /* might refer to inner_let slots */
}

bool op_tc_let_cond(s7_scheme *sc, s7_pointer code)
{
  const s7_int args = opt3_arglen(cdr(code));
  s7_pointer result;
  const s7_pointer outer_let = sc->curlet;
  const s7_pointer slots = let_slots(outer_let);
  const s7_pointer cond_body = cdaddr(code);  /* code here == body in check_tc */
  s7_pointer let_var = caadr(code);
  s7_function letf = fx_proc(cdr(let_var));
  const s7_pointer inner_let = make_let_with_slot(sc, sc->curlet, car(let_var), fx_call(sc, cdr(let_var)));
  const s7_pointer let_slot = let_slots(inner_let);
  tick_tc(sc, OP_TC_LET_COND);

  set_curlet(sc, inner_let);
  gc_protect_via_stack(sc, inner_let);
  let_var = cadr(let_var);
  if ((letf == fx_c_s_direct) &&
      (symbol_id(cadr(let_var)) != let_id(outer_let))) /* i.e. not an argument to the recursive function, and not set! (safe closure body) */
    {
      letf = (s7_p_p_t)opt2_direct(cdr(let_var));
      let_var = lookup(sc, cadr(let_var));
    }
  /* in the named let no-var case slots may contain the let name (it's the funclet) */
  if (args < 2)
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F)
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_LET_COND_DONE;
	    if (args == 1)
	      slot_set_value(slots, fx_call(sc, cdar(result))); /* arg to recursion */
	    set_curlet(sc, outer_let);
	    slot_set_value(let_slot, letf(sc, let_var));   /* inner let var */
	    set_curlet(sc, inner_let);
	    break;
	  }
  let_set_has_pending_value(outer_let);
  {
    bool read_case = ((letf == read_char_p_p) && (is_input_port(let_var)) && (is_string_port(let_var)) && (!port_is_closed(let_var)));
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F)
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_LET_COND_DONE;
	    for (s7_pointer slot = slots, arg = cdar(result); is_pair(arg); slot = next_slot(slot), arg = cdr(arg))
	      slot_simply_set_pending_value(slot, fx_call(sc, arg));
	    for (s7_pointer slot = slots; is_not_slot_end(slot); slot = next_slot(slot)) /* using two swapping lets instead is slightly slower */
	      slot_set_value(slot, slot_pending_value(slot));
	    if (read_case)
	      slot_set_value(let_slot, chars[string_read_char(sc, let_var)]);
	    else
	      {
		set_curlet(sc, outer_let);
		slot_set_value(let_slot, letf(sc, let_var));
		set_curlet(sc, inner_let);
	      }
	    break;
	  }}
  let_clear_has_pending_value(sc, outer_let);

 TC_LET_COND_DONE:
  unstack_gc_protect(sc);
  if (has_fx(result))
    {
      sc->value = fx_call(sc, result);
      return(true);
    }
  sc->code = car(result);
  return(false);
}

bool op_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer c1 = cadr(code);
  const s7_pointer c2 = caddr(code), la_slot = let_slots(sc->curlet);
  const s7_pointer la1 = cdadr(c2);
  const s7_pointer l2a1 = cddadr(c2);
  const s7_pointer c3 = opt3_pair(code);  /* cadr(cadddr(code)) = cadr(else_clause) */
  const s7_pointer la2 = cdr(c3);
  const s7_pointer l2a2 = cddr(c3);
  const s7_pointer l2a_slot = next_slot(la_slot);
  tick_tc(sc, OP_TC_COND_A_Z_A_L2A_L2A);
  while (true)
    {
      if (fx_call(sc, c1) != sc->F) {c1 = cdr(c1); break;}
      if (fx_call(sc, c2) != sc->F)
	{
	  sc->rec_p1 = fx_call(sc, la1);
	  slot_set_value(l2a_slot, fx_call(sc, l2a1));
	}
      else
	{
	  sc->rec_p1 = fx_call(sc, la2);
	  slot_set_value(l2a_slot, fx_call(sc, l2a2));
	}
      slot_set_value(la_slot, sc->rec_p1);
    }
  return(op_tc_z(sc, c1));
}

bool op_tc_cond_n(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer let = sc->curlet;
  const s7_pointer slots = let_slots(let);
  const s7_int args = opt3_arglen(cdr(code));
  const s7_pointer cond_body = cdr(code);
  s7_pointer result = sc->unspecified;
  tick_tc(sc, OP_TC_COND_N);

  if (args < 2)
    while (true)
      for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
	if (fx_call(sc, car(p)) != sc->F) /* we got true car(clause) */
	  {
	    result = cdar(p);
	    if (!has_tc(result))
	      goto TC_COND_N_DONE;
	    if (args == 1)
	      slot_set_value(slots, fx_call(sc, cdar(result))); /* arg to recursion */
	    break; /* tc call */
	  }
  let_set_has_pending_value(let);
  while (true)
    for (s7_pointer p = cond_body; is_pair(p); p = cdr(p))
      if (fx_call(sc, car(p)) != sc->F)
	{
	  result = cdar(p);
	  if (!has_tc(result))
	    goto TC_COND_N_DONE;
	  for (s7_pointer slot = slots, arg = cdar(result); is_pair(arg); slot = next_slot(slot), arg = cdr(arg))
	    slot_simply_set_pending_value(slot, fx_call(sc, arg));
	  for (s7_pointer slot = slots; is_not_slot_end(slot); slot = next_slot(slot)) /* using two swapping lets instead is slightly slower */
	    slot_set_value(slot, slot_pending_value(slot));
	  break;
	}
  let_clear_has_pending_value(sc, let);

 TC_COND_N_DONE:
  if (has_fx(result))
    {
      sc->value = fx_call(sc, result);
      return(true);
    }
  sc->code = car(result);
  return(false);
}
