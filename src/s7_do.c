/* s7_do.c - s7_do

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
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
#include "s7_do.h"
#include "s7_optimizer_internal.h"
s7_pointer s7i_it_is_negative_string(void); s7_pointer s7i_it_is_too_large_string_obj(void);
s7_pointer s7i_do_add_slot_checked(s7_scheme *sc, s7_pointer let, s7_pointer sym, s7_pointer val);
s7_pointer s7i_do_t_lookup(s7_scheme *sc, s7_pointer sym, s7_pointer expr);
// placeholder

bool opt_do_copy(s7_scheme *sc, opt_info *o, s7_int start, s7_int stop)
{
  s7_pointer (*fp)(opt_info *o) = q_call(o).fp; /* o-[6].p_pi_f (q_func3) is getter, o-v[5].p_pip_f (q_func) is setter */
  if (start >= stop) return(true);
  if ((fp == opt_p_pip_sso) &&
      (type(slot_value(q_arg1(o).p)) == type(slot_value(q_arg3(o).p))) &&
      (q_arg2(o).p == q_arg4(o).p))
    {
      s7_pointer caller = NULL;
      const s7_pointer dest = slot_value(q_arg1(o).p);
      const s7_pointer source = slot_value(q_arg3(o).p);
      if ((is_t_vector(dest)) &&
	  (((q_func(o).p_pip_f == vector_set_p_pip_unchecked) || (q_func(o).p_pip_f == t_vector_set_p_pip_direct)) &&
	   ((q_func3(o).p_pi_f == t_vector_ref_p_pi_unchecked) || (q_func3(o).p_pi_f == vector_ref_p_pi_unchecked) ||
	    (q_func3(o).p_pi_f == t_vector_ref_p_pi_direct))))
	caller = sc->vector_set_symbol;
      else
	if ((is_string(dest)) &&
	    (((q_func(o).p_pip_f == string_set_p_pip_unchecked) || (q_func(o).p_pip_f == string_set_p_pip_direct)) &&
	     ((q_func3(o).p_pi_f == string_ref_p_pi_unchecked) || (q_func3(o).p_pi_f == string_ref_p_pi_direct))))
	  caller = sc->string_set_symbol;
	else
	  if ((is_pair(dest)) &&
	      ((q_func(o).p_pip_f == list_set_p_pip_unchecked) && (q_func3(o).p_pi_f == list_ref_p_pi_unchecked)))
	    caller = sc->list_set_symbol;
	  else return(false);
      if (start < 0)
	out_of_range_error_nr(sc, caller, wrap_integer(sc, 2), wrap_integer(sc, start), s7i_it_is_negative_string());
      if ((stop > integer(s7_length(sc, source))) || (stop > integer(s7_length(sc, dest))))
	out_of_range_error_nr(sc, caller, wrap_integer(sc, 2), wrap_integer(sc, stop), s7i_it_is_too_large_string_obj());
      if ((caller) && (copy_to_same_type(sc, dest, source, start, stop, start)))
	return(true);
    }
  return(false);
}

bool opt_dotimes(s7_scheme *sc, s7_pointer code, s7_pointer scc, bool loop_end_ok)
{
  if (loop_end_ok)
    set_safe_stepper(sc->args);
  else set_safe_stepper(let_dox_slot1(sc->curlet));

  if (is_null(cdr(code)))
    {
      s7_pfunc func;
      if (no_cell_opt(code)) return_false(sc, code);
      sc->do_body_p = car(code);
      func = s7_optimize_nv(sc, code);
      if (!func)
	{
	  set_no_cell_opt(code);
	  return_false(sc, code);
	}
      if (loop_end_ok)
	{
	  const s7_int end = loop_end(sc->args);
	  const s7_pointer stepper = make_mutable_integer(sc, integer(slot_value(sc->args)));
	  slot_set_value(sc->args, stepper);
	  if ((func == opt_float_any_nv) ||
	      (func == opt_cell_any_nv))
	    {
	      opt_info *o = sc->opts[0];
	      if (func == opt_float_any_nv)
		{
		  s7_double (*fd)(opt_info *o) = q_call(o).fd;
		  if ((fd == opt_d_id_sf) && /* by far the most common case in clm: (outa i ...) etc */
		      (is_slot(q_arg1(o).p)) &&
		      (stepper == slot_value(q_arg1(o).p)))
		    { /* (do ((i 0 (+ i 1))) ((= i len) (set! *output* #f) v1) (outa i (- (* i incr) 0.5))) */
		      opt_info *o1 = sc->opts[1];
		      s7_int end8 = end - 8;
		      s7_d_id_t f0 = q_func(o).d_id_f;
		      fd = q_call(o1).fd;
		      while (integer(stepper) < end8)
			LOOP_8(f0(integer(stepper), fd(o1)); integer(stepper)++);
		      while (integer(stepper) < end)
			{
   			  f0(integer(stepper), fd(o1));
			  integer(stepper)++;
			}}
		  else
		    if ((q_call(o).fd == opt_d_7pid_ss_ss) && (q_func(o).d_7pid_f == float_vector_set_d_7pid_direct) &&
			((q_func1(o).d_7pi_f == float_vector_ref_d_7pi) || (q_func1(o).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
			(q_arg2(o).p == q_arg4(o).p))
		      copy_to_same_type(sc, slot_value(q_arg1(o).p), slot_value(q_arg3(o).p), integer(stepper), end, integer(stepper));
		    else
		      if ((q_call(o).fd == opt_d_7pid_ssc) &&
			  (q_func(o).d_7pid_f == float_vector_set_d_7pid_direct) &&
			  (stepper == slot_value(q_arg2(o).p)))
			s7_fill(sc, set_plist_4(sc, slot_value(q_arg1(o).p), wrap_real(sc, q_arg3(o).x), stepper, wrap_integer(sc, end))); /* wrapped 16-Nov-23 */
		      else
			{ /* (do ((i 0 (+ i 1))) ((= i 2) fv) (float-vector-set! fv (+ i 0) (+ i 1) (* 2.0 3.0))) */
			  s7_int end4 = end - 4;
			  while (integer(stepper) < end4)
			    LOOP_4(fd(o); integer(stepper)++);
			  for (; integer(stepper) < end; integer(stepper)++)
			    fd(o);
			}}
	      else
		{
		  s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
		  if ((fp == opt_p_pip_ssc) &&
		      (stepper == slot_value(q_arg2(o).p)) &&        /* i.e. index by do counter */
		      ((q_func(o).p_pip_f == string_set_p_pip_direct) ||
		       (q_func(o).p_pip_f == t_vector_set_p_pip_direct) ||
		       (q_func(o).p_pip_f == list_set_p_pip_unchecked)))
		    s7_fill(sc, set_plist_4(sc, slot_value(q_arg1(o).p), q_arg3(o).p, stepper, wrap_integer(sc, end)));  /* wrapped 16-Nov-23 */
		  else
		    if (fp == opt_if_bp)
		      {      /* (do ((i 0 (+ i 1))) ((= i 3) y) (if (= (+ z 1) 2.2) (display (+ z 1)))) */
			for (; integer(stepper) < end; integer(stepper)++)
			  if (q_func(o).fb(q_arg2(o).o1)) q_p_func1_call(o);
		      }
		    else
		      if (fp == opt_if_nbp_fs)
			{    /* (do ((i 0 (+ i 1))) ((= i len)) (if (not (= (list-ref lst i) i)) (display "oops"))) */
			  for (; integer(stepper) < end; integer(stepper)++)
			    if (!(q_func4(o).b_pi_f(sc, q_p_func1_call(o), integer(slot_value(q_arg1(o).p))))) q_p_func2_call(o);
			}
		      else
			if (fp == opt_unless_p_1)
			  {  /* (do ((i 0 (+ i 1))) ((= i size)) (unless (= (hash-table-ref vct-hash (float-vector i)) i) (display "oops"))) */
			    opt_info *o1 = q_when_body(o, 0).o1;
			    for (; integer(stepper) < end; integer(stepper)++)
			      if (!(q_when_test_call(o))) q_call(o1).fp(o1);
			  }
			else /* (do ((i 0 (+ i 1))) ((= i size) (vector-ref v 0)) (vector-set! v i 2)) */
			  for (; integer(stepper) < end; integer(stepper)++) fp(o);
		}}
	  else
	    if (func == opt_int_any_nv)
	      {
		opt_info *o = sc->opts[0];
		s7_int (*fi)(opt_info *o) = q_call(o).fi;
		if ((fi == opt_i_7pii_ssc) && (stepper == slot_value(q_arg2(o).p)) && (q_func(o).i_7pii_f == int_vector_set_i_7pii_direct))
		  s7_fill(sc, set_plist_4(sc, slot_value(q_arg1(o).p), wrap_integer(sc, q_arg3(o).i), stepper, wrap_integer(sc, end)));  /* wrapped 16-Nov-23 */
		else
		  if ((q_func(o).i_7pii_f == int_vector_set_i_7pii_direct) && (q_func1(o).fi == opt_i_pi_ss_ivref) && (q_arg2(o).p == q_func1_arg(o).q_arg2(o1).p))
		    copy_to_same_type(sc, slot_value(q_arg1(o).p), slot_value(q_func1_arg(o).q_arg1(o1).p), integer(stepper), end, integer(stepper));
		  else /* (do ((i 0 (+ i 1))) ((= i size) (byte-vector-ref v 0)) (byte-vector-set! v i 2)) */
		    for (; integer(stepper) < end; integer(stepper)++)
		      fi(o);
	      }
	    else /* (do ((i 0 (+ i 1))) ((= i 1)) (char-numeric? (string-ref #u(0 1) 1))) or (logbit? i -1): kinda nutty */
	      for (; integer(stepper) < end; integer(stepper)++)
		func(sc);
	  clear_mutable_integer(stepper);
	}
      else
	{
	  const s7_pointer step_slot = let_dox_slot1(sc->curlet);
	  const s7_pointer end_slot = let_dox_slot2(sc->curlet);
	  s7_int step = integer(slot_value(step_slot));
	  const s7_int stop = integer(slot_value(end_slot));
	  const s7_pointer step_val = slot_value(step_slot);
	  if (func == opt_cell_any_nv)
	    {
	      opt_info *o = sc->opts[0];
	      s7_pointer (*fp)(opt_info *o) = q_call(o).fp;
	      if (!opt_do_copy(sc, o, step, stop))
		{
		  if ((step >= 0) && (stop < NUM_SMALL_INTS))
		    {
		      if (fp == opt_when_p_2)
			{ /* (do ((i 0 (+ i 1))) ((= i len) (list mx loc)) (when (> (abs (vect i)) mx) (set! mx (vect i)) (set! loc i))) */
			  for (; step < stop; step++)
			    {
			      slot_set_value(step_slot, small_int(step));
			      if (q_when_test_call(o))
				{
				  q_when_p1_call(o);
				  q_when_p2_call(o);
				}}}
		      else /* (do ((k 0 (+ k 1))) ((= k 10) sum) (do ((i 0 (+ i 1))) ((= i size/10)) (set! sum (+ sum (round (vector-ref v k i)))))) */
			for (; step < stop; step++)
			  {
			    slot_set_value(step_slot, small_int(step));
			    fp(o);
			  }}
		  else /* (do ((i 0 (+ i 1))) ((= i len) (list mx loc)) (when (> (abs (vect i)) mx) (set! mx (vect i)) (set! loc i))) */
		    for (; step < stop; step++)
		      {
			slot_set_value(step_slot, make_integer(sc, step));
			fp(o);
		      }}}
	  else
	    if ((step >= 0) && (stop < NUM_SMALL_INTS))
	      {	/* (do ((i 0 (+ i 1))) ((= i 1) x) (set! x (+ (* x1 (block-ref b1 i)) (* x2 (block-ref b2 j))))) */
		for (; step < stop; step++)
		  {
		    slot_set_value(step_slot, small_int(step));
		    func(sc);
		  }}
	    else
	      if (func == opt_int_any_nv)
		{ /* (do ((i 0 (+ i 1))) ((= i size) sum) (set! sum (+ sum (floor (vector-ref v i))))) */
		  opt_info *o = sc->opts[0];
		  s7_int (*fi)(opt_info *o) = q_call(o).fi;
		  if ((fi == opt_set_i_i_f) || (fi == opt_set_i_i_fo))
		    {
		      slot_set_value(q_arg1(o).p, make_mutable_integer(sc, integer(slot_value(q_arg1(o).p))));
		      fi = (fi == opt_set_i_i_f) ? opt_set_i_i_fm : opt_set_i_i_fom;
		    }
		  while (step < stop)
		    {
		      fi(o);
		      step = ++integer(step_val);
		    }
		  if ((fi == opt_set_i_i_fm) || (fi == opt_set_i_i_fom))
		    clear_mutable_integer(slot_value(q_arg1(o).p));
		}
	      else
		if (func == opt_float_any_nv)
		  { /* (do ((i 1 (+ i 1))) ((= i 1000)) (set! (v i) (filter f1 0.0))) */
		    opt_info *o = sc->opts[0];
		    s7_double (*fd)(opt_info *o) = q_call(o).fd;
		    if (fd == opt_set_d_d_f)
		      { /* (do ((i 0 (+ i 1))) ((= i 32768)) (set! sum (+ sum (float-vector-ref ndat i)))) */
			slot_set_value(q_arg1(o).p, make_mutable_real(sc, real(slot_value(q_arg1(o).p))));
			fd = opt_set_d_d_fm;
		      }
		    while (step < stop)
		      {
			fd(o);
			step = ++integer(step_val);
		      }
		    if (fd == opt_set_d_d_fm)
		      clear_mutable_number(slot_value(q_arg1(o).p));
		  }}
	        /* there aren't any other possibilities */
      sc->value = sc->T;
      sc->code = cdadr(scc);
      sc->do_body_p = NULL;
      return_true(sc, code);
    }

  { /* not is_null(cdr(code)) i.e. there's more than one thing to do in the body */
    const s7_int body_len = s7_list_length(sc, code);
    opt_info *body[32];
    sc->pc = 0;
    if (body_len >= 32) return_false(sc, code);

    if (!no_float_opt(code))
      {
	s7_pointer p = code;
	for (int32_t k = 0; is_pair(p); k++, p = cdr(p))
	  {
	    body[k] = sc->opts[sc->pc];
	    if (!float_optimize(sc, p))
	      break;
	    /* if opt_set_d_d_f -> fm mutablizing body[k]-v[1].p? see 83033 but protect against (data i) as below */
	  }
	if (is_pair(p))
	  {
	    sc->pc = 0;
	    set_no_float_opt(code);
	  }
	else
	  {
	    if (loop_end_ok)
	      { /* (do ((i start (+ i 1))) ((= i end)) (outa i (* ampa (ina i *reverb*))) (outb i (* ampb (inb i *reverb*)))) */
		const s7_int end = loop_end(sc->args);
		const s7_pointer stepper = make_mutable_integer(sc, integer(slot_value(sc->args)));
		slot_set_value(sc->args, stepper);
		for (; integer(stepper) < end; integer(stepper)++)
		  for (int32_t i = 0; i < body_len; i++) q_call(body[i]).fd(body[i]);
		clear_mutable_integer(stepper);
	      }
	    else
	      { /* (do ((i 0 (+ i 1))) ((= i 5)) (set! (data i) (delay dly1 impulse -0.4)) (set! impulse 0.0)) */
		const s7_pointer step_slot = let_dox_slot1(sc->curlet);
		const s7_pointer end_slot = let_dox_slot2(sc->curlet);
		const s7_int stop = integer(slot_value(end_slot));
		const s7_pointer step_val = slot_value(step_slot);
		for (s7_int step = integer(step_val); step < stop; step = ++integer(step_val))
		  for (int32_t i = 0; i < body_len; i++) q_call(body[i]).fd(body[i]);
		/* tari[99 ff]: 4 calls here all safe (see d_syntax_ok, need to make the change and the list here dependent on two-sets bit(?) (3.3M calls) */
		/* tall: (3.3M calls) */
	      }
	    sc->value = sc->T;
	    sc->code = cdadr(scc);
	    return_true(sc, code);
	  }}
    {
      /* not float opt */
      s7_pointer p = code;
      sc->pc = 0;
      for (int32_t k = 0; is_pair(p); k++, p = cdr(p))
	{
	  opt_info *start = sc->opts[sc->pc];
	  if (!cell_optimize(sc, p))
	    break;
	  oo_idp_nr_fixup(start);
	  body[k] = start;
	}
      if (is_null(p))
	{
	  if ((S7_DEBUGGING) && (loop_end_ok) && (!has_loop_end(sc->args)))
	    fprintf(stderr, "%s[%d]: loop_end_ok but not has_loop_end\n", __func__, __LINE__);
	  if (loop_end_ok)
	    { /* (do ((i 0 (+ i 1))) ((= i 1) strs) (copy (vector-ref strs i) (make-string 1)) (copy (vector-ref strs i) (make-string 0))) */
	      const s7_int end = loop_end(sc->args);
	      const s7_pointer stepper = make_mutable_integer(sc, integer(slot_value(sc->args)));
	      slot_set_value(sc->args, stepper);
	      if ((body_len & 0x3) == 0)
		for (; integer(stepper) < end; integer(stepper)++)
		  for (int32_t i = 0; i < body_len; )
		    LOOP_4(q_call(body[i]).fp(body[i]); i++);
	      else
		if (body_len == 1)
		  {
		    opt_info *o1 = body[0];
		    for (; integer(stepper) < end; integer(stepper)++)
		      q_call(o1).fp(o1);
		  }
		else
		  /* TODO: opt_unless_p_1_nr? */
		  for (; integer(stepper) < end; integer(stepper)++)
		    for (int32_t i = 0; i < body_len; i++) q_call(body[i]).fp(body[i]);
	      clear_mutable_integer(stepper);
	    }
	  else
	    { /* (do ((k j (+ k 1))) ((= k len2) obj) (set! (obj n) (seq2 k)) (set! n (+ n 1))) */
	      const s7_pointer step_slot = let_dox_slot1(sc->curlet);
	      const s7_pointer end_slot = let_dox_slot2(sc->curlet);
	      const s7_int stop = integer(slot_value(end_slot));
	      for (s7_int step = integer(slot_value(step_slot)); step < stop; step++)
		{
		  slot_set_value(step_slot, make_integer(sc, step));
		  for (int32_t i = 0; i < body_len; i++) q_call(body[i]).fp(body[i]);
		}}
	  sc->value = sc->T;
	  sc->code = cdadr(scc);
	  return_true(sc, code);
	}}}
  return_false(sc, code);
}

bool do_let(s7_scheme *sc, s7_pointer step_slot, s7_pointer scc)
{
  const s7_pointer let_code = caddr(scc);
  s7_pointer let_body, let_vars, ip;
  bool let_star;
  s7_pointer old_let, stepper;
  s7_int body_len, var_len, end;
  #define O_SIZE 32
  opt_info *body[O_SIZE], *vars[O_SIZE];
  memclr((void *)body, O_SIZE * sizeof(opt_info *)); /* placate the damned compiler */
  memclr((void *)vars, O_SIZE * sizeof(opt_info *));

  /* do_let with non-float vars doesn't get many fixable hits */
  if ((!is_pair(cdr(let_code))) || (!is_list(cadr(let_code)))) /* (do ((j 0 (+ j 1))) ((= j 1)) (let name 123)) */
    return(false);
  let_body = cddr(let_code);
  body_len = s7_list_length(sc, let_body);
  if ((body_len <= 0) || (body_len >= 32)) return(false);
  let_star = (symbol_syntax_op_checked(let_code) == OP_LET_STAR);
  let_vars = cadr(let_code);
  set_safe_stepper(step_slot);
  stepper = slot_value(step_slot);
  old_let = sc->curlet;
  set_curlet(sc, make_let(sc, sc->curlet));

  sc->pc = 0;
  var_len = 0;
  for (s7_pointer p = let_vars; (is_pair(p)) && (var_len < 32); var_len++, p = cdr(p))
    {
      if ((!is_pair(car(p))) ||
	  (!is_normal_symbol(caar(p))) ||
	  (!is_pair(cdar(p))))
	return(false);
      vars[var_len] = sc->opts[sc->pc];
      if (!float_optimize(sc, cdar(p)))   /* each of these needs to set the associated variable */
	{
	  set_curlet(sc, old_let);
	  return(false);
	}
      if (let_star)
	s7i_do_add_slot_checked(sc, sc->curlet, caar(p), make_mutable_real(sc, 1.5));
    }

  if (!let_star)
    for (s7_pointer p = let_vars; is_pair(p); p = cdr(p))
      s7i_do_add_slot_checked(sc, sc->curlet, caar(p), make_mutable_real(sc, 1.5));

  {
    s7_pointer p = let_body;
    for (int32_t k = 0; is_pair(p); k++, p = cdr(p))
      {
	body[k] = sc->opts[sc->pc];
	if (!float_optimize(sc, p))
	  {
	    set_curlet(sc, old_let);
	    return(false);
	  }}
    if (!is_null(p)) /* no hits in s7test or snd-test */
      {
	set_curlet(sc, old_let);
	return(false);
      }}
  end = loop_end(step_slot);
  let_set_slots(sc->curlet, reverse_slots(let_slots(sc->curlet)));
  ip = slot_value(step_slot);

  if (body_len == 1)
    {
      opt_info *o = body[0];
      s7_double (*f2)(opt_info *o) = q_call(o).fd;
      if (var_len == 1)
	{
	  opt_info *first = sc->opts[0];
	  const s7_pointer xp = s7i_do_t_lookup(sc, caar(let_vars), let_vars);
	  s7_double (*f1)(opt_info *o) = q_call(first).fd;
	  set_integer(ip, numerator(stepper));
	  set_real(xp, f1(first));
	  f2(o);
	  if ((f2 == opt_fmv) &&
	      (f1 == opt_d_dd_ff_o2) &&
	      (q_func(first).d_dd_f == add_d_dd) &&
	      (slot_symbol(step_slot) == slot_symbol(q_arg2(o).p)))
	    {
	      opt_info *o1 = q_arg3(o).o1;         /* opt_d_dd_ff_mul1 */
	      opt_info *o2 = q_arg4(o).o1;         /* opt_d_vd_o1 */
	      opt_info *o3 = q_arg5(o).o1;         /* opt_d_dd_ff_o3 */
	      s7_d_vid_t vf7 = q_func(o).d_vid_f;  /* locsig_d_vid */
	      s7_d_v_t vf1 = q_func3(first).d_v_f; /* mus_triangle_wave_dv */
	      s7_d_v_t vf2 = q_func1(first).d_v_f; /* mus_rand_interp_dv */
	      s7_d_v_t vf3 = q_func3(o1).d_v_f;    /* mus_env_dv */
	      s7_d_v_t vf4 = q_func3(o3).d_v_f;    /* mus_env_dv */
	      s7_d_vd_t vf5 = q_func(o2).d_vd_f;   /* mus_oscil_dvd */
	      s7_d_vd_t vf6 = q_func2(o3).d_vd_f;  /* mus_polywave_dvd */
	      void *obj1 = q_arg1(first).gen;
	      void *obj2 = q_arg2(first).gen;
	      void *obj3 = q_arg1(o1).gen;
	      void *obj4 = q_arg1(o3).gen;
	      void *obj5 = q_arg1(o).gen;
	      void *obj6 = q_arg1(o2).gen;
	      void *obj7 = q_arg2(o3).gen;
	      for (s7_int k = numerator(stepper) + 1; k < end; k++)
		{
		  s7_double vib = vf1(obj1) + vf2(obj2);
		  s7_double amp_env = vf3(obj3);
		  vf7(obj5, k, amp_env * vf5(obj6, vib + (vf4(obj4) * vf6(obj7, vib))));
		}}
	  else
	    for (s7_int k = numerator(stepper) + 1; k < end; k++)
	      {
		set_integer(ip, k);
		set_real(xp, f1(first));
		f2(o);
	      }} /* body_len == 1 and var_len == 1 */
      else
	{
	  if (var_len == 2)
	    {
	      const s7_pointer s1 = let_slots(sc->curlet);
	      const s7_pointer s2 = next_slot(s1);
	      opt_info *v0 = vars[0], *v1 = vars[1];
	      for (s7_int k = numerator(stepper); k < end; k++)
		{
		  set_integer(ip, k);
		  set_real(slot_value(s1), q_call(v0).fd(v0));
		  set_real(slot_value(s2), q_call(v1).fd(v1));
		  f2(o);
		}} /* body_len == 1 and var_len == 2 */
	  else
	    for (s7_int k = numerator(stepper); k < end; k++)
	      {
		s7_pointer slot = let_slots(sc->curlet);
		set_integer(ip, k);
		for (int32_t n = 0; is_not_slot_end(slot); n++, slot = next_slot(slot))
		  set_real(slot_value(slot), q_call(vars[n]).fd(vars[n]));
		f2(o); /* q_call(body[0]).fd(body[0]) is possibly slightly faster */
	      }}} /* end body_len == 1 */
  else
    if ((body_len == 2) && (var_len == 1))
      {
	const s7_pointer s1 = let_slots(sc->curlet);
	for (s7_int k = numerator(stepper); k < end; k++)
	  {
	    set_integer(ip, k);
	    set_real(slot_value(s1), q_call(vars[0]).fd(vars[0]));
	    q_call(body[0]).fd(body[0]);
	    q_call(body[1]).fd(body[1]);
	  }}
    else
      for (s7_int k = numerator(stepper); k < end; k++)
	{
	  int32_t i = 0;
	  set_integer(ip, k);
	  for (s7_pointer slot = let_slots(sc->curlet); is_not_slot_end(slot); i++, slot = next_slot(slot))
	    set_real(slot_value(slot), q_call(vars[i]).fd(vars[i]));
	  for (int32_t i1 = 0; i1 < body_len; i1++) q_call(body[i1]).fd(body[i1]);
	}
  set_curlet(sc, old_let);
  sc->value = sc->T;
  sc->code = cdadr(scc);
  return(true);
}

bool do_let_or_dotimes(s7_scheme *sc, s7_pointer code, bool loop_end_ok)
{
  const s7_pointer body = caddr(code);   /* here we assume one expr in body?? */
  if (((is_syntactic_pair(body)) ||
       (is_symbol_and_syntactic(car(body)))) &&
      ((symbol_syntax_op_checked(body) == OP_LET) ||
       (symbol_syntax_op(car(body)) == OP_LET_STAR)))
    return(do_let(sc, sc->args, code));
  return(opt_dotimes(sc, cddr(code), code, loop_end_ok));
}
