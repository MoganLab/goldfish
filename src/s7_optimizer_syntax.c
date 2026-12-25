/* s7_optimizer_syntax.c - Syntax optimizer for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "library_liii_random.h"
#include "s7_internal.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_optimizer.h"
#include "s7_optimizer_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_char.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_write.h"

typedef s7_pointer (*opt_info_fp) (opt_info* o);

s7_pointer
opt_real_symbol (s7_scheme* sc, s7_pointer sym) {
  if (is_symbol (sym)) {
    s7_pointer slot= s7_slot (sc, sym);
    if ((is_slot (slot)) && (is_small_real (slot_value (slot)))) return (slot);
  }
  return (NULL);
}

s7_pointer
opt_simple_symbol (s7_scheme* sc, s7_pointer sym) {
  s7_pointer slot= s7_slot (sc, sym);
  if ((is_slot (slot)) && (!has_methods (slot_value (slot)))) return (slot);
  return (NULL);
}

s7_pointer
opt_make_float (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return (make_real (sc, q_call (o).fd (o)));
}

s7_pointer
opt_make_int (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return (make_integer (sc, q_call (o).fi (o)));
}

s7_pointer
opt_wrap_cell (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return (q_call (o).fp (o));
}

s7_pointer
opt_wrap_bool (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return ((q_call (o).fb (o)) ? sc->T : sc->F);
}

bool
opt_and_bb (opt_info* o) {
  return ((q_func (o).fb (q_arg1 (o).o1)) && (q_b_func2_call (o)));
}

bool
opt_and_any_b (opt_info* o) {
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info* o1= q_bool_call (o, i).o1;
    if (!q_call (o1).fb (o1)) return (false);
  }
  return (true);
}

bool
opt_or_bb (opt_info* o) {
  return ((q_func (o).fb (q_arg1 (o).o1)) || (q_b_func2_call (o)));
}

bool
opt_or_any_b (opt_info* o) {
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info* o1= q_bool_call (o, i).o1;
    if (q_call (o1).fb (o1)) return (true);
  }
  return (false);
}

bool
opt_unlet_rootlet_ref (s7_scheme* sc, opt_info* opc, s7_pointer arg1, s7_pointer sym, s7_pointer expr) {
  if (car (arg1) == sc->rootlet_symbol) {
    if (!is_slot (global_slot (sym))) {
      q_call (opc).fp= opt_p_c;
      q_arg1 (opc).p = sc->undefined;
      return_true (sc, expr);
    }
  }
  q_call (opc).fp= (car (arg1) == sc->rootlet_symbol) ? opt_p_rootlet_ref : opt_p_unlet_ref;
  q_arg1 (opc).p = (car (arg1) == sc->unlet_symbol) ? initial_value (sym) : sym;
  return_true (sc, expr);
}

s7_pointer
opt_begin_p (opt_info* o) {
  opt_info* o1;
  s7_int    i, len= q_arg1 (o).i; /* len = 1 if 2 exprs, etc */
  for (i= 0; i < len; i++) {
    o1= q_begin_arg (o, i).o1;
    q_call (o1).fp (o1);
  }
  o1= q_begin_arg (o, i).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
opt_begin_p_1 (opt_info* o) {
  q_func (o).fp (q_arg2 (o).o1);
  return (q_p_func1_call (o));
}

s7_pointer
opt_when_p_2 (opt_info* o) {
  if (q_when_test_call (o)) {
    q_when_p1_call (o);
    return (q_when_p2_call (o));
  }
  return (o->sc->unspecified);
}

s7_pointer
opt_when_p (opt_info* o) {
  if (q_when_test_call (o)) {
    s7_int    i, len= q_when_body_len (o).i - 1;
    opt_info* o1;
    for (i= 0; i < len; i++) {
      o1= q_when_body (o, i).o1;
      q_call (o1).fp (o1);
    }
    o1= q_when_body (o, i).o1;
    return (q_call (o1).fp (o1));
  }
  return (o->sc->unspecified);
}

s7_pointer
opt_when_p_1 (opt_info* o) {
  opt_info* o1;
  if (!q_when_test_call (o)) return (o->sc->unspecified);
  o1= q_when_body (o, 0).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
opt_unless_p (opt_info* o) {
  opt_info* o1;
  s7_int    i, len;
  if (q_when_test_call (o)) return (o->sc->unspecified);
  len= q_when_body_len (o).i - 1;
  for (i= 0; i < len; i++) {
    o1= q_when_body (o, i).o1;
    q_call (o1).fp (o1);
  }
  o1= q_when_body (o, i).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
opt_unless_p_1 (opt_info* o) {
  opt_info* o1;
  if (q_when_test_call (o)) return (o->sc->unspecified);
  o1= q_when_body (o, 0).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
cond_value (opt_info* o) {
  opt_info* o1;
  s7_int    i, len= q_arg1 (o).i - 1;
  for (i= 0; i < len; i++) {
    o1= q_cond_clause (o, i).o1;
    q_call (o1).fp (o1);
  }
  o1= q_cond_clause (o, i).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
opt_cond (opt_info* top) {
  s7_int len= q_arg2 (top).i;
  for (s7_int clause= 0; clause < len; clause++) {
    opt_info* o1= q_cond (top, clause).o1;
    opt_info* o2= q_func1_arg (o1).o1;
    if (q_call (o2).fb (o2)) return (cond_value (o1));
  }
  return (top->sc->unspecified);
}

s7_pointer
opt_cond_1 (opt_info* o) {
  return ((q_b_func1_call (o)) ? cond_value (q_cond_val1 (o).o1) : o->sc->unspecified);
} /* cond as when */

s7_pointer
opt_cond_1b (opt_info* o) {
  return ((q_func1_arg (o).q_temp (o1).fp (q_func1_arg (o).o1) != o->sc->F) ? cond_value (q_cond_val1 (o).o1)
                                                                            : o->sc->unspecified);
}

s7_pointer
opt_cond_2 (opt_info* o) /* 2 branches, results 1 expr, else */
{
  opt_info* o1= (q_b_func1_call (o)) ? q_cond_val1 (o).o1 : q_cond_val2 (o).o1;
  return (q_call (o1).fp (o1));
}

s7_pointer
opt_and_pp (opt_info* o) {
  return ((q_p_func2_call (o) == o->sc->F) ? o->sc->F : q_p_func3_call (o));
}

s7_pointer
opt_and_any_p (opt_info* o) {
  s7_pointer val= o->sc->T; /* (and) -> #t */
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info* o1= q_or_clause (o, i).o1;
    val         = q_call (o1).fp (o1);
    if (val == o->sc->F) return (o->sc->F);
  }
  return (val);
}

s7_pointer
opt_or_pp (opt_info* o) {
  s7_pointer val= q_p_func2_call (o);
  return ((val != o->sc->F) ? val : q_p_func3_call (o));
}

s7_pointer
opt_or_any_p (opt_info* o) {
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info*  o1 = q_or_clause (o, i).o1;
    s7_pointer val= q_call (o1).fp (o1);
    if (val != o->sc->F) return (val);
  }
  return (o->sc->F);
}

s7_pointer
opt_if_bp (opt_info* o) {
  return ((q_func (o).fb (q_arg2 (o).o1)) ? q_p_func1_call (o) : o->sc->unspecified);
}

s7_pointer
opt_if_b7p (opt_info* o) {
  return ((opt_b_7p_f (q_arg2 (o).o1)) ? q_p_func1_call (o) : o->sc->unspecified);
} /* expanded not faster */

s7_pointer
opt_if_nbp (opt_info* o) {
  return ((q_b_func1_call (o)) ? o->sc->unspecified : q_p_func2_call (o));
}

s7_pointer
opt_if_bp_and (opt_info* o) {
  return ((opt_and_bb (q_arg2 (o).o1)) ? q_p_func1_call (o) : o->sc->unspecified);
}

s7_pointer
opt_if_bp_pb (opt_info* o) /* moved to src/s7_optimizer_int.c */

{
  return ((q_func (o).fp (q_arg2 (o).o1) != o->sc->F) ? q_p_func1_call (o) : o->sc->unspecified);
}

s7_pointer
opt_if_bp_ii_fc (opt_info* o) {
  return ((q_func (o).b_ii_f (q_i_func2_call (o), q_arg2 (o).i)) ? q_p_func1_call (o) : o->sc->unspecified);
}

s7_pointer
opt_if_nbp_s (opt_info* o) {
  return ((q_func (o).b_p_f (slot_value (q_arg2 (o).p))) ? o->sc->unspecified : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_sc (opt_info* o) /* b_pp_sc */
{
  return ((q_func (o).b_pp_f (slot_value (q_arg2 (o).p), q_arg3 (o).p)) ? o->sc->unspecified : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_7sc (opt_info* o) /* b_7pp_sc */
{
  return ((q_func (o).b_7pp_f (o->sc, slot_value (q_arg2 (o).p), q_arg3 (o).p)) ? o->sc->unspecified
                                                                                : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_ss (opt_info* o) /* b_ii_ss */
{
  return ((q_func (o).b_ii_f (integer (slot_value (q_arg2 (o).p)), integer (slot_value (q_arg3 (o).p))))
              ? o->sc->unspecified
              : q_p_func2_call (o));
}

s7_pointer
opt_if_num_eq_ii_ss (opt_info* o) /* b_ii_ss */
{
  return ((integer (slot_value (q_arg2 (o).p)) == integer (slot_value (q_arg3 (o).p))) ? o->sc->unspecified
                                                                                       : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_fs (opt_info* o) /* b_pi_fs */
{
  return ((q_func4 (o).b_pi_f (o->sc, q_p_func1_call (o), integer (slot_value (q_arg1 (o).p)))) ? o->sc->unspecified
                                                                                                : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_sf (opt_info* o) /* b_pp_sf */
{
  return ((q_func (o).b_pp_f (slot_value (q_arg1 (o).p), q_p_func1_call (o))) ? o->sc->unspecified
                                                                              : q_p_func2_call (o));
}

s7_pointer
opt_if_nbp_7sf (opt_info* o) /* b_7pp_sf */
{
  return ((q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o))) ? o->sc->unspecified
                                                                                      : q_p_func2_call (o));
}

s7_pointer
opt_if_bpp (opt_info* o) {
  return ((q_b_func1_call (o)) ? q_p_func3_call (o) : q_p_func2_call (o));
}

s7_pointer
opt_if_bpp_bit (opt_info* o) {
  return ((opt_b_7ii_sc_bit (q_func1_arg (o).o1)) ? q_p_func3_call (o) : q_p_func2_call (o));
}

s7_pointer
opt_case (opt_info* o) {
  opt_info*        o1      = q_case_selector (o).o1;
  const int32_t    lim     = q_arg1 (o).i;
  s7_scheme*       sc      = o->sc;
  const s7_pointer selector= q_call (o1).fp (o1);

  if (is_simple (selector)) {
    for (int32_t ctr= q_case_start; ctr < lim; ctr++) {
      s7_pointer p;
      o1= q_case (o, ctr).o1;
      for (p= q_case_clause_keys (o1).p; is_pair (p); p= cdr (p))
        if (selector == car (p)) return (case_value (o1));
      if (p == sc->else_symbol) return (case_value (o1));
    }
  }
  else
    for (int32_t ctr= q_case_start; ctr < lim; ctr++) {
      s7_pointer p;
      o1= q_case (o, ctr).o1;
      for (p= q_case_clause_keys (o1).p; is_pair (p); p= cdr (p))
        if (s7_is_eqv (sc, selector, car (p))) return (case_value (o1));
      if (p == sc->else_symbol) return (case_value (o1));
    }
  return (sc->unspecified);
}

s7_pointer
opt_let_temporarily (opt_info* o) {
  opt_info*  new_o1= q_let_temp_new_value (o).o1;
  s7_int     i, len;
  s7_pointer result;
  s7_scheme* sc= o->sc;

  if (is_immutable_slot (q_arg1 (o).p))
    immutable_object_error_nr (
        sc, set_elist_3 (sc, immutable_error_string, sc->let_temporarily_symbol, slot_symbol (q_arg1 (o).p)));

  q_let_temp_old_value (o).p= slot_value (q_arg1 (o).p); /* save and protect old value */
  gc_protect_via_stack (sc, q_let_temp_old_value (o).p);
  slot_set_value (q_arg1 (o).p, q_call (new_o1).fp (new_o1)); /* set new value */
  len= q_arg2 (o).i - 1;
  {
    opt_info* o1;
    for (i= 0; i < len; i++) {
      o1= q_let_temp (o, i).o1;
      q_call (o1).fp (o1);
    }
    o1    = q_let_temp (o, i).o1;
    result= q_call (o1).fp (o1);
  }
  slot_set_value (q_arg1 (o).p, q_let_temp_old_value (o).p); /* restore old */
  unstack_gc_protect (sc);
  return (result);
}

s7_pointer
opt_do_any (opt_info* o) {
  opt_info*        o1;
  opt_info*        ostart = do_any_test (o);
  const opt_info*  body   = do_any_body (o);
  const opt_info*  inits  = do_any_inits (o);
  const opt_info*  steps  = do_any_steps (o);
  const opt_info*  results= do_any_results (o);
  const int32_t    len    = do_body_length (o); /* len=6 tlist, 6|7 tbig, 0 tvect */
  s7_pointer       slot, result;
  s7_scheme*       sc= o->sc;
  opt_info*        os[num_vunions];
  opt_info_fp      fp[num_vunions];
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  /* init */
  slot= let_slots (sc->curlet);
  for (int32_t k= 0; is_not_slot_end (slot); k++, slot= next_slot (slot)) {
    o1= do_expr (inits, k).o1;
    slot_set_value (slot, q_call (o1).fp (o1));
  }
  let_set_has_pending_value (sc->curlet);
  for (int32_t i= 0; i < len; i++) {
    os[i]= do_expr (body, i).o1;
    fp[i]= q_call (os[i]).fp;
  }
  while (true) {
    /* end */
    if (q_call (ostart).fb (ostart)) break;
    /* body */
    if (len == 6) /* here and in opt_do_n we need a better way to unroll these loops */
    {
      fp[0](os[0]);
      fp[1](os[1]);
      fp[2](os[2]);
      fp[3](os[3]);
      fp[4](os[4]);
      fp[5](os[5]);
    }
    else if (len == 7) {
      fp[0](os[0]);
      fp[1](os[1]);
      fp[2](os[2]);
      fp[3](os[3]);
      fp[4](os[4]);
      fp[5](os[5]);
      fp[6](os[6]);
    }
    else
      for (int32_t i= 0; i < len; i++)
        fp[i](os[i]);
    /* step (let not let*) */
    slot= let_slots (sc->curlet);
    for (int32_t k= 0; is_not_slot_end (slot); k++, slot= next_slot (slot))
      if (has_stepper (slot)) {
        o1= do_expr (steps, k).o1;
        slot_simply_set_pending_value (slot, q_call (o1).fp (o1));
      }
    for (s7_pointer slot1= let_slots (sc->curlet); is_not_slot_end (slot1); slot1= next_slot (slot1))
      if (has_stepper (slot1)) slot_set_value (slot1, slot_pending_value (slot1));
  }
  /* result */
  result= sc->T;
  for (int32_t i= 0; i < do_result_length (o); i++) {
    o1    = do_expr (results, i).o1;
    result= q_call (o1).fp (o1);
  }
  let_clear_has_pending_value (sc, sc->curlet);
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (result);
}

s7_pointer
opt_do_step_1 (opt_info* o) {
  /* 1 stepper (multi inits perhaps), 1 body, 1 return-expr */
  opt_info*        o1;
  opt_info*        ostart= do_any_test (o);
  opt_info*        ostep = do_stepper_opt (o);
  const opt_info*  inits = do_any_inits (o);
  opt_info*        body  = do_any_body (o);
  s7_pointer       slot, result, stepper= NULL;
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  slot= let_slots (sc->curlet);
  for (int32_t k= 0; is_not_slot_end (slot); k++, slot= next_slot (slot)) {
    o1= do_expr (inits, k).o1;
    slot_set_value (slot, q_call (o1).fp (o1));
    if (has_stepper (slot)) stepper= slot;
  }
  while (!(q_call (ostart).fb (ostart))) {
    q_call (body).fp (body);
    slot_set_value (stepper, q_call (ostep).fp (ostep));
  }
  o1    = do_any_results (o);
  result= q_call (o1).fp (o1);
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (result);
}

s7_pointer
opt_do_no_vars (opt_info* o) {
  /* no vars, no return, o-v[2].p=let, o-v[3].i=body length, o-v[4].i=return length=0, o-v[6]=end test */
  opt_info*     ostart    = do_no_vars_test (o);
  const int32_t len       = do_body_length (o);
  s7_scheme*    sc        = o->sc;
  bool (*fb) (opt_info* o)= q_call (ostart).fb;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  if (len == 0) /* titer */
    while (!fb (ostart))
      ;
  else {
    const opt_info* body= do_no_vars_body (o);
    while (!fb (ostart)) /* tshoot, tfft */
      for (int32_t i= 0; i < len; i++) {
        opt_info* o1= do_expr (body, i).o1;
        q_call (o1).fp (o1);
      }
  }
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_1 (opt_info* o) {
  /* 1 var, 1 expr, no return */
  opt_info*        o1     = do_stepper_init (o);
  opt_info*        ostart = do_any_test (o);
  opt_info*        ostep  = do_stepper_opt (o);
  opt_info*        body   = do_any_body (o);
  s7_pointer       slot   = let_slots (do_curlet (o));
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  slot_set_value (slot, q_call (o1).fp (o1));
  if ((do_stepper_safe (o) == 1) && (is_t_integer (slot_value (slot)))) {
    if ((q_call (ostep).fp == opt_p_ii_ss_add) || /* tmap */
        (q_call (ostep).fp == i_to_p)) {
      s7_pointer step_val= make_mutable_integer (sc, integer (slot_value (slot)));
      slot_set_value (slot, step_val);
      if (q_call (ostep).fp == opt_p_ii_ss_add)
        while (!q_call (ostart).fb (ostart)) {
          q_call (body).fp (body);
          set_integer (step_val, opt_i_ii_ss_add (ostep));
        }
      else
        while (!q_call (ostart).fb (ostart)) {
          q_call (body).fp (body);
          set_integer (step_val, q_temp (ostep).fi (ostep));
        }
      unstack_gc_protect (sc);
      clear_mutable_integer (step_val);
      set_curlet (sc, old_let);
      return (sc->T);
    }
    do_stepper_safe (o)= 2;
  }
  while (!(q_call (ostart).fb (ostart))) /* s7test tref */
  {
    q_call (body).fp (body);
    slot_set_value (slot, q_call (ostep).fp (ostep));
  }
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_n (opt_info* o) {
  /* 1 var, no return */
  opt_info*        o1     = do_stepper_init (o);
  opt_info*        ostart = do_any_test (o);
  opt_info*        ostep  = do_stepper_opt (o);
  opt_info*        body   = do_n_body (o);
  const int32_t    len    = do_body_length (o);
  s7_pointer       slot   = let_slots (do_curlet (o));
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  slot_set_value (slot, q_call (o1).fp (o1));
  if (len == 2) /* tmac tshoot */
  {
    opt_info *e1= q_call (body).o1, *e2= q_arg1 (body).o1;
    while (!(q_call (ostart).fb (ostart))) {
      q_call (e1).fp (e1);
      q_call (e2).fp (e2);
      slot_set_value (slot, q_call (ostep).fp (ostep));
    }
  }
  else {
    opt_info*   os[num_vunions];
    opt_info_fp fp[num_vunions];
    for (int32_t i= 0; i < len; i++) {
      os[i]= do_expr (body, i).o1;
      fp[i]= q_call (os[i]).fp;
    }
    if (len == 7)
      while (!q_call (ostart).fb (ostart)) /* tfft teq */ /* this is probably fft code */
      {
        fp[0](os[0]);
        fp[1](os[1]);
        fp[2](os[2]);
        fp[3](os[3]);
        fp[4](os[4]);
        fp[5](os[5]);
        fp[6](os[6]);
        slot_set_value (slot, q_call (ostep).fp (ostep));
      }
    else
      while (!q_call (ostart).fb (ostart)) /* tfft teq */
      {
        for (int32_t i= 0; i < len; i++)
          fp[i](os[i]);
        slot_set_value (slot, q_call (ostep).fp (ostep));
      }
  }
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_times (opt_info* o) {
  /* 1 var, no return */
  opt_info*     o1  = do_stepper_init (o);
  opt_info*     body= do_n_body (o);
  const int32_t len = do_body_length (o);
  s7_int end= (is_slot (let_dox_slot2_unchecked (do_curlet (o)))) ? integer (slot_value (let_dox_slot2 (do_curlet (o))))
                                                                  : do_times_end (o).i;
  s7_pointer       slot   = let_dox1_value (do_curlet (o));
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  set_integer (slot, integer (q_call (o1).fp (o1)));
  if (len == 2) /* tmac tmisc */
  {
    opt_info *e1= q_call (body).o1, *e2= q_arg1 (body).o1;
    while (integer (slot) < end) {
      q_call (e1).fp (e1);
      q_call (e2).fp (e2);
      integer (slot)++;
    }
  }
  else
    while (integer (slot) < end) /* tbig sg */
    {
      for (int32_t i= 0; i < len; i++) {
        o1= do_expr (body, i).o1;
        q_call (o1).fp (o1);
      }
      integer (slot)++;
    }
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_list_simple (opt_info* o) {
  opt_info*  o1  = do_stepper_init (o);
  s7_pointer slot= let_slots (do_curlet (o));
  s7_scheme* sc  = o->sc;
  s7_pointer (*fp) (opt_info* o);
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  slot_set_value (slot, q_call (o1).fp (o1));
  o1= do_any_body (o);
  fp= q_call (o1).fp;
  if (fp == opt_if_bp)
    while (is_pair (slot_value (slot))) {
      if (do_end (o1).fb (q_arg2 (o1).o1)) q_p_func1_call (o1);
      slot_set_value (slot, cdr (slot_value (slot)));
    }
  else
    while (!is_null (slot_value (slot))) {
      fp (o1);
      slot_set_value (slot, cdr (slot_value (slot)));
    }
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_very_simple (opt_info* o) {
  /* like simple but step can be direct, v[2].p is a let, v[3].i=end */
  opt_info*  o1 = do_stepper_init (o);
  s7_int     end= (is_slot (let_dox_slot2_unchecked (do_curlet_unchecked (o))))
                      ? integer (slot_value (let_dox_slot2 (do_curlet (o))))
                      : do_end (o).i;
  s7_pointer vp = let_dox1_value (do_curlet (o));
  s7_pointer (*f) (opt_info* o);
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  set_integer (vp, integer (q_call (o1).fp (o1)));
  o1= do_any_body (o);
  f = q_call (o1).fp;
  if (f == opt_p_pip_ssf) /* tref.scm */
  {
    opt_info* o2= o1;
    o1          = q_func1_arg (o2).o1;
    if (q_func (o2).p_pip_f == t_vector_set_p_pip_direct) {
      s7_pointer vec= slot_value (q_arg1 (o2).p);
      while (integer (vp) < end) {
        t_vector_set_p_pip_direct (o2->sc, vec, integer (slot_value (q_arg2 (o2).p)), q_call (o1).fp (o1));
        integer (vp)++;
      }
    }
    else
      while (integer (vp) < end) {
        q_func (o2).p_pip_f (o2->sc, slot_value (q_arg1 (o2).p), integer (slot_value (q_arg2 (o2).p)),
                             q_call (o1).fp (o1));
        integer (vp)++;
      }
  }
  else {
    if (f == opt_p_pip_sso) /* is this code dead? does it belong above? */
    {                       /* vector-set from vector-ref (i.e. copy), but treating vector-* as generic */
      if ((let_dox_slot1 (do_curlet_unchecked (o)) == q_arg2 (o1).p) && (q_arg2 (o1).p == q_arg4 (o1).p)) {
        s7_pointer (*setter) (s7_scheme* sc, s7_pointer p1, s7_int i1, s7_pointer p2)= q_func (o1).p_pip_f;
        s7_pointer (*getter) (s7_scheme* sc, s7_pointer p1, s7_int i1)               = q_func3 (o1).p_pi_f;
        if (((setter == float_vector_set_p_pip_direct) && (getter == float_vector_ref_p_pi_direct)) ||
            ((setter == complex_vector_set_p_pip_direct) && (getter == complex_vector_ref_p_pi_direct)) ||
            ((setter == int_vector_set_p_pip_direct) && (getter == int_vector_ref_p_pi_direct)) ||
            ((setter == string_set_p_pip_direct) && (getter == string_ref_p_pi_direct)) ||
            ((setter == byte_vector_set_p_pip_direct) && (getter == byte_vector_ref_p_pi_direct))) {
          copy_to_same_type (sc, slot_value (q_arg1 (o1).p), slot_value (q_arg3 (o1).p), integer (vp), end,
                             integer (vp)); /* TODO: q_arg1 and q_arg3 */
          unstack_gc_protect (sc);
          set_curlet (sc, old_let);
          return (sc->T);
        }
      }
      while (integer (vp) < end) {
        q_func (o1).p_pip_f (
            o1->sc, slot_value (q_arg1 (o1).p), integer (slot_value (q_arg2 (o1).p)),
            q_func3 (o1).p_pi_f (o1->sc, slot_value (q_arg3 (o1).p), integer (slot_value (q_arg4 (o1).p))));
        integer (vp)++;
      }
    }
    else if ((f == opt_set_p_i_f) && /* tvect.scm */
             (is_t_integer (slot_value (q_arg1 (o1).p))) && (q_arg1 (o1).p != let_dox_slot1 (do_curlet (o)))) {
      opt_info* o2              = q_func1_arg (o1).o1; /* set_p_i_f: x = make_integer(o->sc, o-v[6].fi(o-v[5].o1)); */
      s7_int (*fi) (opt_info* o)= q_call (o2).fi;
      s7_pointer ival           = make_mutable_integer (sc, integer (slot_value (q_arg1 (o1).p)));
      slot_set_value (q_arg1 (o1).p, ival);
      while (integer (vp) < end) {
        set_integer (ival, fi (o2));
        integer (vp)++;
      }
      slot_set_value (q_arg1 (o1).p, make_integer (sc, integer (slot_value (q_arg1 (o1).p))));
      clear_mutable_integer (ival);
    }
    else if ((f == opt_d_7pid_ssf_nr) && /* tref.scm */
             (q_func (o1).d_7pid_f == float_vector_set_d_7pid_direct)) {
      s7_pointer ind               = q_arg2 (o1).p;
      opt_info*  o2                = do_any_body (o1);
      s7_double (*fd) (opt_info* o)= q_call (o2).fd;
      s7_pointer fv                = slot_value (q_arg1 (o1).p);
      while (integer (vp) < end) {
        float_vector_set_d_7pid_direct (sc, fv, integer (slot_value (ind)), fd (o2));
        /* weird! els[integer(slot_value(ind))] = fd(o2) is much slower according to callgrind? */
        integer (vp)++;
      }
    }
    else
      while (integer (vp) < end) {
        f (o1);
        integer (vp)++;
      }
  }
  /* splitting out opt_set_p_d_f_sf_add here (for tgsl.scm) is marginal (time is in opt_d_dd_ff_mul -> opt_d_id_sf ->
   * bessel funcs) */
  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_prepackaged (opt_info* o) {
  opt_info*        o1     = do_stepper_init (o);
  s7_int           end    = (is_slot (let_dox_slot2_unchecked (do_curlet_unchecked (o))))
                                ? integer (slot_value (let_dox_slot2 (do_curlet (o))))
                                : do_end (o).i;
  s7_pointer       vp     = let_dox1_value (do_curlet (o));
  s7_scheme*       sc     = o->sc;
  const s7_pointer old_let= sc->curlet;
  gc_protect_via_stack (sc, old_let);
  set_curlet (sc, do_curlet (o));
  set_integer (vp, integer (q_call (o1).fp (o1)));

  do_prepack_stepper (o)= vp;
  do_prepack_end (o)    = end;
  do_dpnr_func (o).fp (o); /* call opt_do_i|dpnr below */

  unstack_gc_protect (sc);
  set_curlet (sc, old_let);
  return (sc->T);
}

s7_pointer
opt_do_dpnr (opt_info* o) {
  opt_info*  o1               = do_any_body (o);
  s7_pointer vp               = do_prepack_stepper (o);
  s7_int     end              = do_prepack_end (o);
  s7_double (*f) (opt_info* o)= q_temp (o1).fd;
  while (integer (vp) < end) {
    f (o1);
    integer (vp)++;
  }
  return (NULL);
}

s7_pointer
opt_do_ipnr (opt_info* o) {
  opt_info*  o1            = do_any_body (o);
  s7_pointer vp            = do_prepack_stepper (o);
  s7_int     end           = do_prepack_end (o);
  s7_int (*f) (opt_info* o)= q_temp (o1).fi;
  while (integer (vp) < end) {
    f (o1);
    integer (vp)++;
  }
  return (NULL);
}

s7_float_function
s7_float_optimize (s7_scheme* sc, s7_pointer expr) {
  sc->pc= 0;
  if ((float_optimize (sc, expr)) && (sc->pc < OPTS_SIZE)) return (opt_float_any);
  return (NULL); /* can't return_null(sc, expr) here due to type mismatch (s7_pfunc vs s7_float_function) */
}

s7_pfunc
s7_optimize_1 (s7_scheme* sc, s7_pointer expr, bool nv) {
  if ((!is_pair (expr)) || (no_cell_opt (expr)) || (sc->debug != 0)) return_null (sc, expr);
  sc->pc= 0;
  if (!no_int_opt (expr)) {
    if (int_optimize (sc, expr)) return_success (sc, (nv) ? opt_int_any_nv : opt_make_int, expr);
    sc->pc= 0;
    set_no_int_opt (expr);
  }
  if (!no_float_opt (expr)) {
    if (float_optimize (sc, expr)) return_success (sc, (nv) ? opt_float_any_nv : opt_make_float, expr);
    sc->pc= 0;
    set_no_float_opt (expr);
  }
  if (!no_bool_opt (expr)) {
    if (bool_optimize_nw (sc, expr)) return_success (sc, (nv) ? opt_bool_any_nv : opt_wrap_bool, expr);
    sc->pc= 0;
    set_no_bool_opt (expr);
  }
  if (cell_optimize (sc, expr)) return_success (sc, (nv) ? opt_cell_any_nv : opt_wrap_cell, expr);
  set_no_cell_opt (expr); /* checked above */
  return_null (sc, expr);
}

s7_pfunc
s7_optimize (s7_scheme* sc, s7_pointer expr) {
  return (s7_optimize_1 (sc, expr, false));
}

s7_pfunc
s7_optimize_nv (s7_scheme* sc, s7_pointer expr) {
  return (s7_optimize_1 (sc, expr, true));
}

s7_pointer
g_optimize (s7_scheme* sc, s7_pointer args) /* s7-optimize in scheme */
{
  s7_pfunc   func;
  s7_pointer code= car (args), result= sc->undefined;
  gc_protect_via_stack (sc, code);
  func= s7_optimize (sc, code);
  if (func) result= func (sc);
  if (stack_top_op (sc) == OP_GC_PROTECT) unstack_gc_protect (sc);
  return (result);
}
