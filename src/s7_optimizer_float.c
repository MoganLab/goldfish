/* s7_optimizer_float.c - Float optimizer for s7 Scheme interpreter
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

s7_pointer
opt_float_symbol (s7_scheme* sc, s7_pointer sym) {
  if (is_symbol (sym)) {
    s7_pointer slot= s7_slot (sc, sym);
    if ((is_slot (slot)) && (is_t_real (slot_value (slot)))) return (slot);
  }
  return (NULL);
}

s7_pointer
opt_float_any_nv (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  q_call (o).fd (o);
  return (NULL);
}

s7_double
opt_d_c (opt_info* o) {
  return (q_arg1 (o).x);
}

s7_double
opt_d_s (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)));
}

s7_double
opt_D_s (opt_info* o) {
  s7_pointer x= slot_value (q_arg1 (o).p);
  return ((is_t_integer (x)) ? (s7_double) (integer (x)) : s7_number_to_real (o->sc, x));
}

bool
opt_float_not_pair (s7_scheme* sc, s7_pointer expr) {
  s7_pointer slot;
  if (is_small_real (expr)) {
    opt_info* opc  = alloc_opt_info (sc);
    q_arg1 (opc).x = s7_number_to_real (sc, expr);
    q_call (opc).fd= opt_d_c;
    return_true (sc, expr);
  }
  slot= opt_real_symbol (sc, expr);
  if (slot) {
    opt_info* opc  = alloc_opt_info (sc);
    q_arg1 (opc).p = slot;
    q_call (opc).fd= (is_t_real (slot_value (slot))) ? opt_d_s : opt_D_s;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

s7_double
opt_d_f (opt_info* o) {
  return (q_func (o).d_f ());
}

bool
d_ok (s7_scheme* sc, opt_info* opc, s7_pointer s_func) /* (f): (mus-srate), ignore damned ccpcheck! */
{
  const s7_d_t func= s7_d_function (s_func);
  if (!func) return_false (sc, NULL);
  q_call (opc).fd = opt_d_f;
  q_func (opc).d_f= func;
  return_true (sc, NULL);
}

s7_double
opt_d_d_c (opt_info* o) {
  return (q_func (o).d_d_f (q_arg1 (o).x));
}

s7_double
opt_d_d_s (opt_info* o) {
  return (q_func (o).d_d_f (real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_d_s_abs (opt_info* o) {
  return (abs_d_d (real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_7d_c (opt_info* o) {
  return (q_func (o).d_7d_f (o->sc, q_arg1 (o).x));
}

s7_double
opt_d_7d_s (opt_info* o) {
  return (q_func (o).d_7d_f (o->sc, real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_d_f (opt_info* o) {
  return (q_func (o).d_d_f (q_d_func1_call (o)));
}

s7_double
opt_d_d_f_abs (opt_info* o) {
  return (abs_d_d (q_d_func1_call (o)));
}

s7_double
opt_d_d_f_sin (opt_info* o) {
  return (sin_d_d (q_d_func1_call (o)));
}

s7_double
opt_d_d_f_cos (opt_info* o) {
  return (cos_d_d (q_d_func1_call (o)));
}

s7_double
opt_d_7d_f (opt_info* o) {
  return (q_func (o).d_7d_f (o->sc, q_d_func1_call (o)));
}

s7_double
opt_d_7d_f_divide (opt_info* o) {
  return (divide_d_7d (o->sc, q_d_func1_call (o)));
}

bool
d_d_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_d_7d_t      func7= NULL;
  const int32_t  start= sc->pc;
  const s7_d_d_t func = s7_d_d_function (s_func);
  if (!func) func7= s7_d_7d_function (s_func);
  if ((func) || (func7)) {
    s7_pointer       arg1_slot;
    const s7_pointer arg1= cadr (expr);
    if (func) q_func (opc).d_d_f= func;
    else q_func (opc).d_7d_f= func7;
    if (is_small_real (arg1)) {
      if ((!is_t_real (arg1)) && /* (random 1) != (random 1.0) */
          ((car (expr) == sc->random_symbol) || (car (expr) == sc->sin_symbol) || (car (expr) == sc->cos_symbol)))
        return_false (sc, expr);
      q_arg1 (opc).x = s7_number_to_real (sc, arg1);
      q_call (opc).fd= (func) ? opt_d_d_c : opt_d_7d_c;
      return_true (sc, expr);
    }
    arg1_slot= opt_float_symbol (sc, arg1);
    if ((arg1_slot) && (!has_methods (slot_value (arg1_slot)))) {
      q_arg1 (opc).p = arg1_slot;
      q_call (opc).fd= (func) ? ((func == abs_d_d) ? opt_d_d_s_abs : opt_d_d_s) : opt_d_7d_s;
      return_true (sc, expr);
    }
    q_func1_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cdr (expr))) {
      q_call (opc).fd=
          (func) ? ((func == abs_d_d)
                        ? opt_d_d_f_abs
                        : ((func == sin_d_d) ? opt_d_d_f_sin : ((func == cos_d_d) ? opt_d_d_f_cos : opt_d_d_f)))
                 : ((func7 == divide_d_7d) ? opt_d_7d_f_divide : opt_d_7d_f);
      /* if (q_call(opc).fd == opt_d_7d_f_divide) in tnum we know the arg is not 0.0, so it could be further optimized
       * (but it's the loop stepper) */
      q_func1 (opc).fd= q_func1_arg (opc).q_call (o1).fd;
      if ((func == abs_d_d) && (q_func1 (opc).fd == opt_d_7pi_ss_fvref_direct)) q_call (opc).fd= opt_abs_d_ss_fvref;
      return_true (sc, expr);
    }
    sc->pc= start;
  }
  return_false (sc, expr);
}

s7_double
opt_d_v (opt_info* o) {
  return (q_func (o).d_v_f (q_arg1 (o).gen));
}

bool
d_v_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_pointer     sig;
  const s7_d_v_t flt_func= s7_d_v_function (s_func);
  if (!flt_func) return_false (sc, expr);
  sig= c_function_signature (s_func);
  if ((is_pair (sig)) && (is_symbol (cadr (sig))) &&
      (is_symbol (cadr (expr)))) /* look for (oscil g) or (next-sample reader) */
  {
    s7_pointer slot= opt_types_match (sc, cadr (sig), cadr (expr));
    if (slot) {
      q_arg1 (opc).gen  = (void*) c_object_value (slot_value (slot));
      q_func (opc).d_v_f= flt_func;
      q_call (opc).fd   = opt_d_v;
      return_true (sc, expr);
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_p_s (opt_info* o) {
  return (q_func (o).d_p_f (slot_value (q_arg1 (o).p)));
}

s7_double
opt_d_p_f (opt_info* o) {
  return (q_func (o).d_p_f (q_p_func1_call (o)));
}

s7_double
opt_d_7p_s (opt_info* o) {
  return (q_func (o).d_7p_f (o->sc, slot_value (q_arg1 (o).p)));
}

s7_double
opt_d_7p_f (opt_info* o) {
  return (q_func (o).d_7p_f (o->sc, q_p_func1_call (o)));
}

bool
d_p_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const int32_t  start= sc->pc;
  const s7_d_p_t dpf  = s7_d_p_function (s_func); /* mostly clm gens like one_pole (none built-in in s7) */
  s7_d_7p_t      d7pf;
  if (!dpf) d7pf= s7_d_7p_function (s_func);
  if ((!dpf) && (!d7pf)) return_false (sc, expr);
  if (dpf) q_func (opc).d_p_f= dpf;
  else q_func (opc).d_7p_f= d7pf;
  if (is_symbol (cadr (expr))) {
    s7_pointer slot= opt_simple_symbol (sc, cadr (expr));
    if (!slot) return_false (sc, expr);
    q_arg1 (opc).p = slot;
    q_call (opc).fd= (dpf) ? opt_d_p_s : opt_d_7p_s;
    return_true (sc, expr);
  }
  q_func1_arg (opc).o1= sc->opts[sc->pc];
  if (cell_optimize (sc, cdr (expr))) {
    q_call (opc).fd = (dpf) ? opt_d_p_f : opt_d_7p_f;
    q_func1 (opc).fp= q_func1_arg (opc).q_call (o1).fp;
    return_true (sc, expr);
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_double
opt_d_7pi_sc (opt_info* o) {
  return (q_func (o).d_7pi_f (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).i));
}

s7_double
opt_d_7pi_ss (opt_info* o) {
  return (q_func (o).d_7pi_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_7pi_sf (opt_info* o) {
  return (q_func (o).d_7pi_f (o->sc, slot_value (q_arg1 (o).p), q_i_func2_call (o)));
}

s7_double
opt_d_7pi_ss_fvref (opt_info* o) {
  return (float_vector_ref_d_7pi (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_7pi_ss_fvref_direct (opt_info* o) {
  return (float_vector (slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_double
opt_abs_d_ss_fvref (opt_info* o) {
  opt_info* o1= q_func1_arg (o).o1;
  return (abs_d_d (float_vector (slot_value (q_arg1 (o1).p), integer (slot_value (q_arg2 (o1).p)))));
}

s7_double
opt_d_7pi_ff (opt_info* o) /* hit only in tbig (not even s7test) */
{
  s7_pointer seq= q_p_func1_call (o);
  return (q_func (o).d_7pi_f (o->sc, seq, q_i_func2_call (o)));
}

bool
d_7pi_ok (s7_scheme* sc, opt_info* opc, s7_pointer s_func, const s7_pointer expr) {
  /* float-vector-ref is checked for a 1D float-vector arg, but other callers should do type checking */
  const int32_t start= sc->pc;
  s7_d_7pi_t    ifunc=
      s7_d_7pi_function (s_func); /* ifunc: float_vector_ref_d_7pi, s_func: global_value(sc->float_vector_ref_symbol) */
  if (!ifunc) {
    if ((is_eq_initial_c_function_data (sc->vector_ref_symbol, s_func)) &&
        (is_normal_symbol (cadr (expr)))) /* (vector-ref <float-vector> <int>)? */
    {
      const s7_pointer v_slot= s7_slot (sc, cadr (expr));
      if (is_slot (v_slot)) {
        const s7_pointer vec= slot_value (v_slot);
        if ((is_float_vector (vec)) ||
            ((is_typed_t_vector (vec)) && (typed_vector_typer_symbol (sc, vec) == sc->is_float_symbol))) {
          ifunc= float_vector_ref_d_7pi;
          if (is_float_vector (vec)) s_func= initial_value (sc->float_vector_ref_symbol);
        }
      }
    }
    if (!ifunc) return_false (sc, expr);
  }
  q_func (opc).d_7pi_f= ifunc;
  if (is_symbol (cadr (expr))) /* (float-vector-ref v i) */
  {
    s7_pointer arg2, arg2_slot, obj;
    q_arg1 (opc).p= s7_slot (sc, cadr (expr));
    if (!is_slot (q_arg1 (opc).p)) return_false (sc, expr);

    obj= slot_value (q_arg1 (opc).p);
    if ((is_target_or_its_alias (car (expr), s_func, sc->float_vector_ref_symbol)) &&
        ((!is_float_vector (obj)) || /* if it's float-vector-ref, make sure obj is a float-vector */
         (vector_rank (obj) > 1)))
      return_false (sc, expr); /*   but if it's e.g. (block-ref...), go on */

    arg2= caddr (expr);
    if (!is_pair (arg2)) {
      if (is_t_integer (arg2)) {
        q_arg2 (opc).i = integer (arg2);
        q_call (opc).fd= opt_d_7pi_sc;
        return_true (sc, expr);
      }
      arg2_slot= opt_integer_symbol (sc, arg2);
      if (!arg2_slot) return_false (sc, expr);
      q_arg2 (opc).p = arg2_slot;
      q_call (opc).fd= opt_d_7pi_ss;
      if (is_target_or_its_alias (car (expr), s_func, sc->float_vector_ref_symbol)) {
        q_call (opc).fd=
            (loop_end_fits (q_arg2 (opc).p, vector_length (obj))) ? opt_d_7pi_ss_fvref_direct : opt_d_7pi_ss_fvref;
        if (q_call (opc).fd == opt_d_7pi_ss_fvref_direct) q_func (opc).d_7pi_f= float_vector_ref_d_7pi_direct;
      }
      return_true (sc, expr);
    }
    if (int_optimize (sc, cddr (expr))) {
      q_call (opc).fd     = opt_d_7pi_sf;
      q_func2_arg (opc).o1= sc->opts[start];
      q_func2 (opc).fi    = q_func2_arg (opc).q_call (o1).fi;
      return_true (sc, expr);
    }
    sc->pc= start;
    return_false (sc, expr);
  }

  if ((is_target_or_its_alias (car (expr), s_func, sc->float_vector_ref_symbol)) &&
      ((!is_float_vector (cadr (expr))) ||
       (vector_rank (cadr (expr)) > 1))) /* (float-vector-ref #r2d((.1 .2) (.3 .4)) 3) */
    return_false (sc, expr);

  if (cell_optimize (sc, cdr (expr))) {
    opt_info* o2= sc->opts[sc->pc];
    if (int_optimize (sc, cddr (expr))) {
      q_call (opc).fd     = opt_d_7pi_ff;
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fp    = q_call (sc->opts[start]).fp;
      q_func2_arg (opc).o1= o2;
      q_func2 (opc).fi    = q_call (o2).fi;
      return_true (sc, expr);
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_double
opt_d_ip_ss (opt_info* o) {
  return (q_func (o).d_ip_f (integer (slot_value (q_arg1 (o).p)), slot_value (q_arg2 (o).p)));
}

bool
d_ip_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func,
         const s7_pointer expr) /* ina/inb clm2xen, ffitest, tgen etc */
{
  const s7_d_ip_t pfunc= s7_d_ip_function (s_func);
  if ((pfunc) && (is_symbol (caddr (expr)))) {
    s7_pointer arg1_slot= opt_integer_symbol (sc, cadr (expr));
    if (arg1_slot) {
      q_func (opc).d_ip_f= pfunc;
      q_arg1 (opc).p     = arg1_slot;
      q_arg2 (opc).p     = s7_t_slot (sc, caddr (expr));
      if (is_slot (q_arg2 (opc).p)) /* (with-sound (:reverb jc-reverb) (fm-violin 0 .1 440 .4 :reverb-amount .5)) */
      {
        q_call (opc).fd= opt_d_ip_ss;
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_pd_sf (opt_info* o) {
  return (q_func (o).d_pd_f (slot_value (q_arg1 (o).p), q_d_func2_call (o)));
}

s7_double
opt_d_pd_ss (opt_info* o) {
  return (q_func (o).d_pd_f (slot_value (q_arg1 (o).p), real (slot_value (q_arg2 (o).p))));
}

bool
d_pd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func,
         const s7_pointer expr) /* none built-in, many in clm2xen but they're almost never called */
{
  if (is_symbol (cadr (expr))) {
    const s7_d_pd_t func= s7_d_pd_function (s_func);
    if (func) {
      s7_pointer       arg2_slot;
      const s7_pointer arg2 = caddr (expr);
      const int32_t    start= sc->pc;
      q_func (opc).d_pd_f   = func;
      q_arg1 (opc).p        = s7_t_slot (sc, cadr (expr));
      if (!is_slot (q_arg1 (opc).p)) return_false (sc, expr);
      arg2_slot= opt_float_symbol (sc, arg2);
      if (arg2_slot) {
        q_arg2 (opc).p = arg2_slot;
        q_call (opc).fd= opt_d_pd_ss;
        return_true (sc, expr);
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (float_optimize (sc, cddr (expr))) {
        q_call (opc).fd = opt_d_pd_sf;
        q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
        return_true (sc, expr);
      }
      sc->pc= start;
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_vd_c (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, q_arg2 (o).x));
}

s7_double
opt_d_vd_s (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_vd_f (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, q_d_func3_call (o)));
}

s7_double
opt_d_vd_o (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, q_func3 (o).d_v_f (q_func2_arg (o).gen)));
}

s7_double
opt_d_vd_o1_mul (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, real (slot_value (q_arg2 (o).p)) * q_d_func2_call (o)));
}

s7_double
opt_d_vd_o3 (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, q_func3 (o).d_dd_f (q_func2_arg (o).x, real (slot_value (q_arg2 (o).p)))));
}

s7_double
opt_d_vd_ff (opt_info* o) {
  return (q_func (o).d_vd_f (q_arg1 (o).gen, q_func3 (o).d_vd_f (q_func3_arg (o).gen, q_d_func2_call (o))));
}

s7_double
opt_d_vd_o1 (opt_info* o) {
  return (
      q_func (o).d_vd_f (q_arg1 (o).gen, q_func3 (o).d_dd_f (real (slot_value (q_arg2 (o).p)), q_d_func2_call (o))));
}

s7_double
opt_d_vd_o2 (opt_info* o) {
  return (q_func3 (o).d_vd_f (q_arg3 (o).gen, q_func1 (o).d_vd_f (q_arg2 (o).gen, real (slot_value (q_arg4 (o).p)))));
}

bool
d_vd_f_combinable (s7_scheme* sc, int32_t start) {
  opt_info *opc= sc->opts[start - 1], *o1= sc->opts[start];
  if (q_call (o1).fd == opt_d_v) {
    q_func2_arg (opc).gen= q_arg1 (o1).gen;
    q_func3 (opc).d_v_f  = q_func (o1).d_v_f;
    q_call (opc).fd      = opt_d_vd_o;
    backup_pc (sc);
    return_true (sc, NULL);
  }
  if (q_call (o1).fd == opt_d_vd_s) {
    q_func3 (opc).d_vd_f= q_func (opc).d_vd_f; /* [4] <- opc[3] */
    q_arg3 (opc).gen    = q_arg1 (opc).gen;    /* [12] <- opc[5] */
    q_func1 (opc).d_vd_f= q_func (o1).d_vd_f;  /* [5] <- o1[3]  */
    q_arg2 (opc).gen    = q_arg1 (o1).gen;     /* [2] <- o1[5]  */
    q_arg4 (opc).p      = q_arg2 (o1).p;       /* [13] <- o1[2]  */
    q_call (opc).fd     = opt_d_vd_o2;
    backup_pc (sc);
    return_true (sc, NULL);
  }
  if (q_call (o1).fd == opt_d_dd_cs) {
    q_func3 (opc).d_dd_f= q_func (o1).d_dd_f;
    q_func2_arg (opc).x = q_arg1 (o1).x;
    /* fprintf(stderr, "arg1: %f, arg2: %s\n", q_arg1(o1).x, display(q_arg2(o1).p)); */
    q_arg2 (opc).p = T_Slt (q_arg2 (o1).p);
    q_call (opc).fd= opt_d_vd_o3;
    backup_pc (sc);
    return_true (sc, NULL);
  }
  if ((q_call (o1).fd == opt_d_dd_sf_mul) || (q_call (o1).fd == opt_d_dd_sf) || (q_call (o1).fd == opt_d_dd_sf_add)) {
    q_arg2 (opc).p      = q_arg1 (o1).p;
    q_func3 (opc).d_dd_f= q_func (o1).d_dd_f; /* unused in opt_d_vd_o1_mul (=> mul) */
    q_call (opc).fd     = (q_call (o1).fd == opt_d_dd_sf_mul) ? opt_d_vd_o1_mul : opt_d_vd_o1;
    q_func2 (opc).fd    = q_func1 (o1).fd;
    q_func2_arg (opc).o1= q_func1_arg (o1).o1;
    return_true (sc, NULL);
  }
  if (q_call (o1).fd == opt_d_vd_f) {
    q_func3 (opc).d_vd_f = q_func (o1).d_vd_f;
    q_func3_arg (opc).gen= q_arg1 (o1).gen;
    q_call (opc).fd      = opt_d_vd_ff;
    q_func2 (opc).fd     = q_func3 (o1).fd;
    q_func2_arg (opc).o1 = q_func3_arg (o1).o1;
    return_true (sc, NULL);
  }
  return_false (sc, NULL);
}

bool
d_vd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_pointer sig;
  s7_d_vd_t  vfunc;
  if (!is_symbol (cadr (expr))) return_false (sc, expr);
  vfunc= s7_d_vd_function (s_func);
  if (!vfunc) return_false (sc, expr);
  sig= c_function_signature (s_func);
  if ((is_pair (sig)) && (is_symbol (cadr (sig)))) {
    s7_pointer slot= opt_types_match (sc, cadr (sig), cadr (expr));
    if (slot) {
      const s7_pointer arg2 = caddr (expr);
      const int32_t    start= sc->pc;
      q_func (opc).d_vd_f   = vfunc;
      if (!is_pair (arg2)) {
        q_arg1 (opc).p  = slot;
        q_arg1 (opc).gen= (void*) c_object_value (slot_value (slot));
        if (is_small_real (arg2)) {
          q_arg2 (opc).x = s7_number_to_real (sc, arg2);
          q_call (opc).fd= opt_d_vd_c;
          return_true (sc, expr);
        }
        q_arg2 (opc).p= s7_t_slot (sc, arg2);
        if (is_slot (q_arg2 (opc).p)) {
          if (is_t_real (slot_value (q_arg2 (opc).p))) {
            q_call (opc).fd= opt_d_vd_s;
            return_true (sc, expr);
          }
          if (!float_optimize (sc, cddr (expr))) return_false (sc, expr);
          if (d_vd_f_combinable (sc, start)) return_true (sc, expr);
          q_call (opc).fd     = opt_d_vd_f;
          q_func3_arg (opc).o1= sc->opts[start];
          q_func3 (opc).fd    = q_call (sc->opts[start]).fd;
          return_true (sc, expr);
        }
      }
      else /* is pair arg2 */
      {
        if (float_optimize (sc, cddr (expr))) {
          q_arg1 (opc).gen= (void*) c_object_value (slot_value (slot));
          if (d_vd_f_combinable (sc, start)) return_true (sc, expr);
          q_call (opc).fd     = opt_d_vd_f;
          q_func3_arg (opc).o1= sc->opts[start];
          q_func3 (opc).fd    = q_call (sc->opts[start]).fd;
          return_true (sc, expr);
        }
        sc->pc= start;
      }
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_id_ss (opt_info* o) {
  return (q_func (o).d_id_f (integer (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_i2_mul (opt_info* o) {
  s7_int p= integer (slot_value (q_arg1 (o).p));
  return (p * p);
}

s7_double
opt_d_id_sf (opt_info* o) {
  return (q_func (o).d_id_f (integer (slot_value (q_arg1 (o).p)), q_d_func1_call (o)));
}

s7_double
opt_d_id_sc (opt_info* o) {
  return (q_func (o).d_id_f (integer (slot_value (q_arg1 (o).p)), q_arg2 (o).x));
}

s7_double
opt_d_id_cf (opt_info* o) {
  return (q_func (o).d_id_f (q_arg1 (o).i, q_d_func1_call (o)));
}

s7_double
opt_d_id_sfo1 (opt_info* o) {
  return (q_func (o).d_id_f (integer (slot_value (q_arg1 (o).p)), q_func1 (o).d_v_f (q_arg2 (o).gen)));
}

s7_double
opt_d_id_sfo (opt_info* o) {
  return (q_func (o).d_id_f (integer (slot_value (q_arg1 (o).p)),
                             q_func1 (o).d_vd_f (q_arg3 (o).gen, real (slot_value (q_arg2 (o).p)))));
}

s7_double
opt_d_id_ff (opt_info* o) {
  s7_int x1= q_i_func1_call (o);
  return (q_func (o).d_id_f (x1, q_d_func2_call (o)));
}

bool
d_id_ok_1 (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, bool expr_case) {
  s7_pointer      arg1_slot;
  const int32_t   start   = sc->pc;
  const s7_d_id_t flt_func= s7_d_id_function (s_func);
  if (!flt_func) return_false (sc, expr);
  q_func (opc).d_id_f= flt_func;
  arg1_slot          = opt_integer_symbol (sc, cadr (expr));
  if (arg1_slot) {
    const s7_pointer arg2= caddr (expr);
    s7_pointer       arg2_slot;
    q_arg1 (opc).p= arg1_slot;
    if (is_t_real (arg2)) {
      q_call (opc).fd= opt_d_id_sc;
      q_arg2 (opc).x = real (arg2);
      return_true (sc, expr);
    }
    if ((cadr (expr) == arg2) && (flt_func == multiply_d_id)) /* cadr(expr)==arg2 if both are symbols */
    { /* (do... (set! sum 0.0) (do ((k 1 (+ k 1))) ((> k 10)) (set! sum (+ sum (/ (* k k)))))) tnum */
      q_call (opc).fd= opt_d_i2_mul;
      return_true (sc, expr);
    }
    arg2_slot= opt_float_symbol (sc, arg2);
    if (arg2_slot) {
      q_call (opc).fd= opt_d_id_ss;
      q_arg2 (opc).p = arg2_slot;
      return_true (sc, expr);
    }
    if (float_optimize (sc, cddr (expr))) {
      if (d_id_sf_combinable (sc, opc)) return_true (sc, expr);
      q_call (opc).fd     = opt_d_id_sf;
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      return_true (sc, expr);
    }
    sc->pc= start;
  }
  if (is_t_integer (cadr (expr))) {
    if (float_optimize (sc, cddr (expr))) {
      q_call (opc).fd     = opt_d_id_cf;
      q_arg1 (opc).i      = integer (cadr (expr));
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      return_true (sc, expr);
    }
    sc->pc= start;
  }
  if (!expr_case) return_false (sc, expr);
  q_func1_arg (opc).o1= sc->opts[sc->pc];
  if (int_optimize (sc, cdr (expr))) {
    q_func1 (opc).fi    = q_func1_arg (opc).q_call (o1).fi;
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
      q_call (opc).fd = opt_d_id_ff; /* not in s7test? (once in tgsl! from opt_d_7pid_sff_fvset (float-vector-set! v 0
                                        (jn (+ i 1) 1.0))) */
      return_true (sc, expr);
    }
    sc->pc= start;
  }
  return_false (sc, expr);
}

bool
d_id_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  return (d_id_ok_1 (sc, opc, s_func, expr, true));
}

s7_double
opt_d_dd_cc (opt_info* o) {
  return (q_func (o).d_dd_f (q_arg1 (o).x, q_arg2 (o).x));
}

s7_double
opt_d_dd_cs (opt_info* o) {
  return (q_func (o).d_dd_f (q_arg1 (o).x, real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_dd_sc (opt_info* o) {
  return (q_func (o).d_dd_f (real (slot_value (q_arg1 (o).p)), q_arg2 (o).x));
}

s7_double
opt_d_dd_sc_sub (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) - q_arg2 (o).x);
}

s7_double
opt_d_dd_ss (opt_info* o) {
  return (q_func (o).d_dd_f (real (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_dd_ss_add (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) + real (slot_value (q_arg2 (o).p)));
}

s7_double
opt_d_dd_ss_mul (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) * real (slot_value (q_arg2 (o).p)));
}

s7_double
opt_d_dd_cf (opt_info* o) {
  return (q_func (o).d_dd_f (q_arg1 (o).x, q_d_func1_call (o)));
}

s7_double
opt_d_dd_1f_subtract (opt_info* o) {
  return (1.0 - q_d_func1_call (o));
}

s7_double
opt_d_dd_fc (opt_info* o) {
  return (q_func (o).d_dd_f (q_d_func1_call (o), q_arg2 (o).x));
}

s7_double
opt_d_dd_fc_add (opt_info* o) {
  return (q_d_func1_call (o) + q_arg2 (o).x);
}

s7_double
opt_d_dd_fc_fvref_add (opt_info* o) {
  return (q_arg2 (o).x + float_vector (slot_value (q_arg3 (o).p), integer (slot_value (q_arg4 (o).p))));
}

s7_double
opt_d_dd_fc_subtract (opt_info* o) {
  return (q_d_func1_call (o) - q_arg2 (o).x);
}

s7_double
opt_d_dd_sf (opt_info* o) {
  return (q_func (o).d_dd_f (real (slot_value (q_arg1 (o).p)), q_d_func1_call (o)));
}

s7_double
opt_d_dd_sf_mul (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) * q_d_func1_call (o));
}

s7_double
opt_d_dd_sf_add (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) + q_d_func1_call (o));
}

s7_double
opt_d_dd_sf_sub (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) - q_d_func1_call (o));
}

s7_double
opt_d_7dd_cc (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_arg1 (o).x, q_arg2 (o).x));
}

s7_double
opt_d_7dd_cs (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_arg1 (o).x, real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_7dd_sc (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, real (slot_value (q_arg1 (o).p)), q_arg2 (o).x));
}

s7_double
opt_d_7dd_ss (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, real (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p))));
}

s7_double
opt_d_7dd_cf (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_arg1 (o).x, q_d_func1_call (o)));
}

s7_double
opt_d_7dd_fc (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_d_func1_call (o), q_arg2 (o).x));
}

s7_double
opt_d_7dd_sf (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, real (slot_value (q_arg1 (o).p)), q_d_func1_call (o)));
}

s7_double
opt_d_dd_sf_mul_fvref (opt_info* o) {
  opt_info* o1= q_func1_arg (o).o1;
  return (real (slot_value (q_arg1 (o).p)) * float_vector_ref_d_7pii (o1->sc, slot_value (q_arg1 (o1).p), q_arg2 (o1).i,
                                                                      integer (slot_value (q_arg3 (o1).p))));
}

s7_double
opt_d_dd_sfo (opt_info* o) {
  return (
      q_func (o).d_dd_f (real (slot_value (q_arg1 (o).p)),
                         q_func1 (o).d_7pi_f (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p)))));
}

s7_double
opt_d_7dd_sfo (opt_info* o) {
  return (
      q_func (o).d_7dd_f (o->sc, real (slot_value (q_arg1 (o).p)),
                          q_func1 (o).d_7pi_f (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p)))));
}

bool
d_dd_sf_combinable (s7_scheme* sc, opt_info* opc, s7_d_dd_t func) {
  if ((sc->pc > 1) && (opc == sc->opts[sc->pc - 2])) {
    opt_info* o1= sc->opts[sc->pc - 1];
    if ((q_call (o1).fd == opt_d_7pi_ss) || (q_call (o1).fd == opt_d_7pi_ss_fvref) ||
        (q_call (o1).fd == opt_d_7pi_ss_fvref_direct)) {
      if (func) {
        q_func (opc).d_dd_f= q_func (opc).d_dd_f; /* need room for 3 symbols */
        q_call (opc).fd    = opt_d_dd_sfo;
      }
      else {
        q_func (opc).d_7dd_f= q_func (opc).d_7dd_f; /* need room for 3 symbols */
        q_call (opc).fd     = opt_d_7dd_sfo;
      }
      q_arg2 (opc).p       = q_arg1 (o1).p;
      q_arg3 (opc).p       = q_arg2 (o1).p;
      q_func1 (opc).d_7pi_f= q_func (o1).d_7pi_f;
      backup_pc (sc);
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

s7_double
opt_d_dd_fs (opt_info* o) {
  return (q_func (o).d_dd_f (q_d_func1_call (o), real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_dd_fs_mul (opt_info* o) {
  return (q_d_func1_call (o) * real (slot_value (q_arg1 (o).p)));
}

s7_double
opt_d_dd_fs_add (opt_info* o) {
  return (q_d_func1_call (o) + real (slot_value (q_arg1 (o).p)));
}

s7_double
opt_d_dd_fs_sub (opt_info* o) {
  return (q_d_func1_call (o) - real (slot_value (q_arg1 (o).p)));
}

s7_double
opt_d_7dd_fs (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_d_func1_call (o), real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_dd_fs_add_fvref (opt_info* o) {
  opt_info* o1= q_func1_arg (o).o1;
  return (real (slot_value (q_arg1 (o).p)) + float_vector_ref_d_7pii (o1->sc, slot_value (q_arg1 (o1).p), q_arg2 (o1).i,
                                                                      integer (slot_value (q_arg3 (o1).p))));
}

s7_double
opt_d_dd_fso (opt_info* o) {
  return (
      q_func (o).d_dd_f (q_func1 (o).d_7pi_f (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p))),
                         real (slot_value (q_arg1 (o).p))));
}

s7_double
opt_d_7dd_fso (opt_info* o) {
  return (q_func (o).d_7dd_f (
      o->sc, q_func1 (o).d_7pi_f (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p))),
      real (slot_value (q_arg1 (o).p))));
}

bool
d_dd_fs_combinable (s7_scheme* sc, opt_info* opc, s7_d_dd_t func) {
  if ((sc->pc > 1) && (opc == sc->opts[sc->pc - 2])) {
    opt_info* o1= sc->opts[sc->pc - 1];
    if ((q_call (o1).fd == opt_d_7pi_ss) || (q_call (o1).fd == opt_d_7pi_ss_fvref) ||
        (q_call (o1).fd == opt_d_7pi_ss_fvref_direct)) {
      if (func) {
        q_func (opc).d_dd_f= q_func (opc).d_dd_f; /* need room for 3 symbols */
        q_call (opc).fd    = opt_d_dd_fso;
      }
      else {
        q_func (opc).d_7dd_f= q_func (opc).d_7dd_f;
        q_call (opc).fd     = opt_d_7dd_fso;
      }
      q_arg2 (opc).p       = q_arg1 (o1).p;
      q_arg3 (opc).p       = q_arg2 (o1).p;
      q_func1 (opc).d_7pi_f= q_func (o1).d_7pi_f;
      backup_pc (sc);
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

s7_double
opt_d_dd_ff (opt_info* o) {
  s7_double x1= q_d_func3_call (o);
  return (q_func (o).d_dd_f (x1, q_d_func2_call (o)));
}

s7_double
opt_d_dd_ff_mul (opt_info* o) {
  s7_double x1= q_d_func3_call (o);
  return (x1 * q_d_func2_call (o));
}

s7_double
opt_d_dd_ff_square (opt_info* o) {
  s7_double x1= q_d_func3_call (o);
  return (x1 * x1);
}

s7_double
opt_d_dd_ff_add (opt_info* o) {
  s7_double x1= q_d_func1_call (o);
  return (x1 + q_d_func2_call (o));
}

s7_double
opt_d_dd_ff_add_mul (opt_info* o) {
  s7_double x1= q_d_func1_call (o);
  s7_double x2= q_d_func3_call (o);
  return (x1 + (x2 * q_d_func2_call (o)));
}

s7_double
opt_d_dd_ff_add_fv_ref (opt_info* o) {
  s7_double x1= q_d_func1_call (o);
  return (x1 + float_vector_ref_d_7pi (o->sc, slot_value (q_arg1 (o).p), q_i_func3_call (o)));
}

s7_double
opt_d_dd_ff_sub (opt_info* o) {
  s7_double x1= q_d_func1_call (o);
  return (x1 - q_d_func2_call (o));
}

s7_double
opt_d_7dd_ff (opt_info* o) {
  s7_double x1= q_d_func3_call (o);
  return (q_func (o).d_7dd_f (o->sc, x1, q_d_func2_call (o)));
}

s7_double
opt_d_7dd_ff_add_div (opt_info* o) {
  s7_double x1= opt_d_7pi_ss_fvref_direct (q_arg1 (o).o1);
  s7_double x2= opt_d_7pi_ss_fvref_direct (q_arg2 (o).o1);
  return (x1 + divide_d_7dd (o->sc, x2, opt_d_id_sf (q_arg3 (o).o1)));
}

s7_double
opt_d_dd_ff_mul1 (opt_info* o) {
  return (q_func3 (o).d_v_f (q_arg1 (o).gen) * q_d_func2_call (o));
}

s7_double
opt_d_dd_ff_mul2 (opt_info* o) {
  return (q_func3 (o).d_v_f (q_arg1 (o).gen) * q_func1 (o).d_v_f (q_arg2 (o).gen));
}

s7_double
opt_d_dd_ff_mul4 (opt_info* o) {
  return (q_func3 (o).d_v_f (q_arg1 (o).gen) * q_func2 (o).d_vd_f (q_arg2 (o).gen, q_func1 (o).d_v_f (q_arg3 (o).gen)));
}

s7_double
opt_d_dd_ff_o1 (opt_info* o) {
  s7_double x1= q_func3 (o).d_v_f (q_arg1 (o).gen);
  return (q_func (o).d_dd_f (x1, q_d_func2_call (o)));
}

s7_double
opt_d_dd_ff_o2 (opt_info* o) {
  s7_double x1= q_func3 (o).d_v_f (q_arg1 (o).gen);
  return (q_func (o).d_dd_f (x1, q_func1 (o).d_v_f (q_arg2 (o).gen)));
}

s7_double
opt_d_dd_ff_o3 (opt_info* o) {
  s7_double x1= q_func3 (o).d_v_f (q_arg1 (o).gen);
  return (q_func1 (o).d_dd_f (x1, q_func2 (o).d_vd_f (q_arg2 (o).gen, real (slot_value (q_arg3 (o).p)))));
}

s7_double
opt_d_dd_ff_o4 (opt_info* o) {
  s7_double x1= q_func3 (o).d_v_f (q_arg1 (o).gen);
  return (q_func (o).d_dd_f (x1, q_func2 (o).d_vd_f (q_arg2 (o).gen, q_func1 (o).d_v_f (q_arg3 (o).gen))));
}

s7_double
opt_d_dd_fff (opt_info* o) {
  s7_double x1=
      o->v[3 + 4].d_dd_f (o->v[3 + 5].d_7pi_f (o->sc, slot_value (o->v[3 + 2].p), integer (slot_value (o->v[3 + 3].p))),
                          real (slot_value (o->v[3 + 1].p))); /* dd_fso */
  s7_double x2=
      o->v[8 + 4].d_dd_f (o->v[8 + 5].d_7pi_f (o->sc, slot_value (o->v[8 + 2].p), integer (slot_value (o->v[8 + 3].p))),
                          real (slot_value (o->v[8 + 1].p))); /* dd_fso */
  return (q_func (o).d_dd_f (x1, x2));
}

s7_double
opt_d_mm_fff (opt_info* o) {
  s7_double x1= float_vector_ref_d_7pi (o->sc, slot_value (o->v[3 + 2].p), integer (slot_value (o->v[3 + 3].p))) *
                real (slot_value (o->v[3 + 1].p));
  s7_double x2= float_vector_ref_d_7pi (o->sc, slot_value (o->v[8 + 2].p), integer (slot_value (o->v[8 + 3].p))) *
                real (slot_value (o->v[8 + 1].p));
  return (q_func (o).d_dd_f (x1, x2));
}

s7_double
opt_d_dd_fff_rev (opt_info* o) /* faster with o->sc? */
{
  s7_double x1= o->v[3 + 4].d_dd_f (
      real (slot_value (o->v[3 + 1].p)),
      o->v[3 + 5].d_7pi_f (o->sc, slot_value (o->v[3 + 2].p), integer (slot_value (o->v[3 + 3].p))));
  s7_double x2= o->v[8 + 4].d_dd_f (
      real (slot_value (o->v[8 + 1].p)),
      o->v[8 + 5].d_7pi_f (o->sc, slot_value (o->v[8 + 2].p), integer (slot_value (o->v[8 + 3].p))));
  return (q_func (o).d_dd_f (x1, x2));
}

s7_double
opt_d_dd_ff_mul_sss_unchecked (opt_info* o) {
  opt_info*  o1 = q_func3_arg (o).o1;
  s7_pointer vec= slot_value (q_arg1 (o1).p);
  s7_int     i1 = integer (slot_value (q_arg2 (o1).p));
  s7_int     i2 = integer (slot_value (q_arg3 (o1).p));
  s7_double  x1 = float_vector (vec, (i1 * vector_offset (vec, 0)) + i2);
  o1            = q_func2_arg (o).o1;
  vec           = slot_value (q_arg1 (o1).p);
  i1= integer (slot_value (q_arg2 (o1).p)); /* in (* (A i j) (B j k)) we could reuse i2->i1 (flipping args below) */
  i2= integer (slot_value (q_arg3 (o1).p));
  return (x1 * float_vector (vec, (i1 * vector_offset (vec, 0)) + i2));
}

bool
d_dd_ff_combinable (s7_scheme* sc, opt_info* opc, int32_t start) {
  opt_info *o1= q_func3_arg (opc).o1, *o2= q_func2_arg (opc).o1;
  if (q_call (o1).fd == opt_d_v) {
    /* q_func(opc) is in use */
    q_arg1 (opc).gen   = q_arg1 (o1).gen;
    q_func3 (opc).d_v_f= q_func (o1).d_v_f;
    if ((q_call (o2).fd == opt_d_v) && (sc->pc == start + 2)) {
      q_arg2 (opc).gen   = q_arg1 (o2).gen;
      q_func1 (opc).d_v_f= q_func (o2).d_v_f;
      q_call (opc).fd    = (q_func (opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul2 : opt_d_dd_ff_o2;
      sc->pc-= 2;
      return_true (sc, NULL);
    }
    if ((q_call (o2).fd == opt_d_vd_s) && (sc->pc == start + 2)) {
      q_arg2 (opc).gen    = q_arg1 (o2).gen;
      q_func1 (opc).d_dd_f= q_func (opc).d_dd_f;
      q_func2 (opc).d_vd_f= q_func (o2).d_vd_f;
      q_arg3 (opc).p      = q_arg2 (o2).p;
      q_call (opc).fd     = opt_d_dd_ff_o3;
      sc->pc-= 2;
      return_true (sc, NULL);
    }
    if ((q_call (o2).fd == opt_d_vd_o) && (sc->pc == start + 2)) {
      q_func3 (opc).d_v_f = q_func (o1).d_v_f;
      q_func2 (opc).d_vd_f= q_func (o2).d_vd_f;
      q_func1 (opc).d_v_f = q_func3 (o2).d_v_f;
      q_arg2 (opc).gen    = q_arg1 (o2).gen;
      q_arg3 (opc).gen    = q_func2_arg (o2).gen;
      q_call (opc).fd     = (q_func (opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul4 : opt_d_dd_ff_o4;
      sc->pc-= 2;
      return_true (sc, NULL);
    }
    q_call (opc).fd= (q_func (opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul1 : opt_d_dd_ff_o1;
    return_true (sc, NULL);
  }
  if (((q_call (o1).fd == opt_d_dd_fso) && (q_call (o2).fd == opt_d_dd_fso)) ||
      ((q_call (o1).fd == opt_d_dd_sfo) && (q_call (o2).fd == opt_d_dd_sfo))) {
    if ((q_func (o1).d_dd_f == multiply_d_dd) && (q_func (o2).d_dd_f == multiply_d_dd) &&
        ((q_func1 (o1).d_7pi_f == float_vector_ref_d_7pi) || (q_func1 (o1).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
        ((q_func1 (o2).d_7pi_f == float_vector_ref_d_7pi) || (q_func1 (o2).d_7pi_f == float_vector_ref_d_7pi_direct)))
      q_call (opc).fd= opt_d_mm_fff; /* a placeholder (never called), see p_d_f_combinable */
    else q_call (opc).fd= (q_call (o1).fd == opt_d_dd_fso) ? opt_d_dd_fff : opt_d_dd_fff_rev;
    return (finish_dd_fso (opc, o1, o2));
  }
  return_false (sc, NULL);
}

s7_double
opt_d_dd_cfo (opt_info* o) {
  return (q_func (o).d_dd_f (q_arg1 (o).x, q_func1 (o).d_v_f (q_arg2 (o).gen)));
}

s7_double
opt_d_7dd_cfo (opt_info* o) {
  return (q_func (o).d_7dd_f (o->sc, q_arg1 (o).x, q_func1 (o).d_v_f (q_arg2 (o).gen)));
}

s7_double
opt_d_dd_cfo1 (opt_info* o) {
  return (q_func (o).d_dd_f (q_arg1 (o).x, q_func1 (o).d_vd_f (q_arg3 (o).gen, real (slot_value (q_arg2 (o).p)))));
}

s7_double
opt_d_7dd_cfo1 (opt_info* o) {
  return (
      q_func (o).d_7dd_f (o->sc, q_arg1 (o).x, q_func1 (o).d_vd_f (q_arg3 (o).gen, real (slot_value (q_arg2 (o).p)))));
}

bool
d_dd_call_combinable (s7_scheme* sc, opt_info* opc, s7_d_dd_t func) {
  if ((sc->pc > 1) && (opc == sc->opts[sc->pc - 2])) {
    opt_info* o1= sc->opts[sc->pc - 1];
    if (q_call (o1).fd == opt_d_v) {
      q_arg2 (opc).gen   = q_arg1 (o1).gen;
      q_func1 (opc).d_v_f= q_func (o1).d_v_f;
      q_call (opc).fd    = (func) ? opt_d_dd_cfo : opt_d_7dd_cfo;
      backup_pc (sc);
      return_true (sc, NULL);
    }
    if (q_call (o1).fd == opt_d_vd_s) {
      q_arg3 (opc).gen    = q_arg1 (o1).gen;
      q_arg2 (opc).p      = q_arg2 (o1).p;
      q_func1 (opc).d_vd_f= q_func (o1).d_vd_f;
      q_call (opc).fd     = (func) ? opt_d_dd_cfo1 : opt_d_7dd_cfo1;
      backup_pc (sc);
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

bool
d_dd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_pointer       slot;
  const s7_pointer arg1= cadr (expr), arg2= caddr (expr);
  const int32_t    start= sc->pc;
  opt_info*        o1;
  s7_d_7dd_t       func7= NULL;
  s7_d_dd_t        func = s7_d_dd_function (s_func);
  if (!func) {
    func7= s7_d_7dd_function (s_func);
    if (!func7) return_false (sc, expr);
  }
  if (func) q_func (opc).d_dd_f= func;
  else q_func (opc).d_7dd_f= func7;

  /* arg1 = real constant */
  if (is_small_real (arg1)) {
    if (is_small_real (arg2)) {
      if ((!is_t_real (arg1)) && (!is_t_real (arg2))) return_false (sc, expr);
      q_arg1 (opc).x = s7_number_to_real (sc, arg1);
      q_arg2 (opc).x = s7_number_to_real (sc, arg2);
      q_call (opc).fd= (func) ? opt_d_dd_cc : opt_d_7dd_cc;
      return_true (sc, expr);
    }
    slot= opt_float_symbol (sc, arg2);
    if (slot) {
      q_arg1 (opc).x = s7_number_to_real (sc, arg1);
      q_arg2 (opc).p = slot;
      q_call (opc).fd= (func) ? opt_d_dd_cs : opt_d_7dd_cs; /* see opt_d_vd_o3 above which uses this */
      return_true (sc, expr);
    }
    if (float_optimize (sc, cddr (expr))) {
      q_arg1 (opc).x= s7_number_to_real (sc, arg1);
      if (d_dd_call_combinable (sc, opc, func)) return_true (sc, expr);
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      q_call (opc).fd     = (func) ? opt_d_dd_cf : opt_d_7dd_cf;
      if ((q_arg1 (opc).x == 1.0) && (func == subtract_d_dd)) q_call (opc).fd= opt_d_dd_1f_subtract;
      return_true (sc, expr);
    }
    sc->pc= start;
    return_false (sc, expr);
  }

  /* arg1 = float symbol */
  slot= opt_float_symbol (sc, arg1);
  if (slot) {
    q_arg1 (opc).p= slot;
    if (is_small_real (arg2)) {
      q_arg2 (opc).x= s7_number_to_real (sc, arg2);
      if (func) q_call (opc).fd= (func == subtract_d_dd) ? opt_d_dd_sc_sub : opt_d_dd_sc;
      else q_call (opc).fd= opt_d_7dd_sc;
      return_true (sc, expr);
    }
    slot= opt_float_symbol (sc, arg2);
    if (slot) {
      q_arg2 (opc).p= slot;
      if (func) {
        if (func == multiply_d_dd) q_call (opc).fd= opt_d_dd_ss_mul;
        else q_call (opc).fd= (func == add_d_dd) ? opt_d_dd_ss_add : opt_d_dd_ss;
      }
      else q_call (opc).fd= opt_d_7dd_ss;
      return_true (sc, expr);
    }
    if (float_optimize (sc, cddr (expr))) {
      if (d_dd_sf_combinable (sc, opc, func)) return_true (sc, expr);
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      if (func) {
        q_call (opc).fd=
            (func == multiply_d_dd)
                ? opt_d_dd_sf_mul
                : ((func == add_d_dd) ? opt_d_dd_sf_add : ((func == subtract_d_dd) ? opt_d_dd_sf_sub : opt_d_dd_sf));
        if ((func == multiply_d_dd) && (q_func1 (opc).fd == opt_d_7pii_scs)) q_call (opc).fd= opt_d_dd_sf_mul_fvref;
      }
      else q_call (opc).fd= opt_d_7dd_sf;
      return_true (sc, expr);
    }
    sc->pc= start;
    return_false (sc, expr);
  }

  /* arg1 = float expr or non-float */
  /* first check for obvious d_id cases */
  if (((is_t_integer (arg1)) || (opt_integer_symbol (sc, arg1))) && (s7_d_id_function (s_func)))
    return (d_id_ok_1 (sc, opc, s_func, expr, false));

  o1= sc->opts[sc->pc];
  if (float_optimize (sc, cdr (expr))) {
    int32_t start2= sc->pc;
    if (is_small_real (arg2)) {
      q_arg2 (opc).x      = s7_number_to_real (sc, arg2);
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      if (func) {
        if (func == add_d_dd) {
          if (q_func1 (opc).fd == opt_d_7pi_ss_fvref_direct) {
            q_call (opc).fd= opt_d_dd_fc_fvref_add;
            q_arg3 (opc).p = q_func1_arg (opc).q_arg1 (o1).p;
            q_arg4 (opc).p = q_func1_arg (opc).q_arg2 (o1).p;
          }
          else q_call (opc).fd= opt_d_dd_fc_add;
          return_true (sc, expr);
        }
        if (func == subtract_d_dd) {
          q_call (opc).fd= opt_d_dd_fc_subtract;
          /* if q_call(o1).fd = opt_d_7d_c and its q_func(o).d_7d_f = random_d_7d it's (- (random f1) f2) */
          if ((opc == sc->opts[sc->pc - 2]) && (q_call (sc->opts[start]).fd == opt_d_7d_c) &&
              (q_func (sc->opts[start]).d_7d_f == random_d_7d)) {
            q_call (opc).fd= opt_subtract_random_f_f;
            q_arg1 (opc).x = q_arg1 (sc->opts[start]).x; /* random arg */
            backup_pc (sc);
          }
        }
        else q_call (opc).fd= opt_d_dd_fc;
      }
      else q_call (opc).fd= opt_d_7dd_fc;
      return_true (sc, expr);
    }
    slot= opt_float_symbol (sc, arg2);
    if (slot) {
      q_arg1 (opc).p= slot;
      if (d_dd_fs_combinable (sc, opc, func)) return_true (sc, expr);
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fd    = q_call (sc->opts[start]).fd;
      if (func) {
        q_call (opc).fd=
            (func == multiply_d_dd)
                ? opt_d_dd_fs_mul
                : ((func == add_d_dd) ? opt_d_dd_fs_add : ((func == subtract_d_dd) ? opt_d_dd_fs_sub : opt_d_dd_fs));
        if ((func == add_d_dd) && (q_func1 (opc).fd == opt_d_7pii_scs)) q_call (opc).fd= opt_d_dd_fs_add_fvref;
      }
      else q_call (opc).fd= opt_d_7dd_fs;
      return_true (sc, expr);
    }
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      opt_info* o2;
      q_func3_arg (opc).o1= o1;
      q_func3 (opc).fd    = q_call (o1).fd;
      q_func2 (opc).fd    = q_func2_arg (opc).q_call (o1).fd;
      if (func) {
        if (d_dd_ff_combinable (sc, opc, start)) return_true (sc, expr);
        q_call (opc).fd= opt_d_dd_ff;
        if (func == multiply_d_dd) {
          if (arg1 == arg2) q_call (opc).fd= opt_d_dd_ff_square;
          else if ((q_func3 (opc).fd == opt_d_7pii_sss_unchecked) && (q_func2 (opc).fd == opt_d_7pii_sss_unchecked) &&
                   (q_func1 (o1).d_7pii_f == float_vector_ref_d_7pii))
            q_call (opc).fd= opt_d_dd_ff_mul_sss_unchecked;
          else q_call (opc).fd= opt_d_dd_ff_mul;
          return_true (sc, expr);
        }
        o2= sc->opts[start2]; /* this is q_func2_arg(opc).o1, v[10] */
        if (func == add_d_dd) {
          if (q_call (o2).fd == opt_d_dd_ff_mul) {
            q_call (opc).fd     = opt_d_dd_ff_add_mul;
            q_func1_arg (opc).o1= o1; /* add first arg */
            q_func1 (opc).fd    = q_call (o1).fd;
            q_func3_arg (opc).o1= q_func3_arg (o2).o1; /* mul first arg */
            q_func3 (opc).fd    = q_func3 (o2).fd;
            q_func2_arg (opc).o1= q_func2_arg (o2).o1; /* mul second arg */
            q_func2 (opc).fd    = q_func2 (o2).fd;
            return_true (sc, expr);
          }
          if ((q_call (o2).fd == opt_d_7pi_sf) && ((q_func (o2).d_7pi_f == float_vector_ref_d_7pi) ||
                                                   (q_func (o2).d_7pi_f == float_vector_ref_d_7pi_direct))) {
            q_call (opc).fd     = opt_d_dd_ff_add_fv_ref;
            q_arg1 (opc).p      = q_arg1 (o2).p;
            q_func3_arg (opc).o1= q_func2_arg (o2).o1; /* sc->opts[start2 + 1]; */
            q_func3 (opc).fi    = q_func2 (o2).fi;     /* sc->opts[start2 + 1]-v[0].fi; */
          }
          else {
            q_call (opc).fd     = opt_d_dd_ff_add;
            q_func2_arg (opc).o1= o2;
            q_func2 (opc).fd    = q_call (o2).fd;
            if ((q_call (o1).fd == opt_d_7pi_ss_fvref_direct) && (q_func2 (opc).fd == opt_d_7dd_ff)) {
              opt_info* ov= q_func2_arg (opc).o1;
              if ((q_func (ov).d_7dd_f == divide_d_7dd) && (q_func2 (ov).fd == opt_d_id_sf) &&
                  (q_func3 (ov).fd == opt_d_7pi_ss_fvref_direct)) {
                q_arg1 (opc).o1= o1;
                q_arg3 (opc).o1= q_func2_arg (ov).o1;
                q_arg2 (opc).o1= q_func3_arg (ov).o1;
                q_call (opc).fd= opt_d_7dd_ff_add_div;
              }
            }
          }
          q_func1_arg (opc).o1= o1;             /* sc->opts[start]; */
          q_func1 (opc).fd    = q_call (o1).fd; /* q_call(sc->opts[start]).fd; */
          return_true (sc, expr);
        }
        if (func == subtract_d_dd) {
          q_call (opc).fd     = opt_d_dd_ff_sub;
          q_func1_arg (opc).o1= o1;             /* sc->opts[start]; */
          q_func1 (opc).fd    = q_call (o1).fd; /* q_call(sc->opts[start]).fd; */
          q_func2_arg (opc).o1= o2;
          q_func2 (opc).fd    = q_call (o2).fd;
          return_true (sc, expr);
        }
      }
      else q_call (opc).fd= opt_d_7dd_ff;
      return_true (sc, expr);
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_double
opt_d_ddd_sss (opt_info* o) {
  return (q_func (o).d_ddd_f (real (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p)),
                              real (slot_value (q_arg3 (o).p))));
}

s7_double
opt_d_ddd_ssf (opt_info* o) {
  return (q_func (o).d_ddd_f (real (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p)), q_d_func2_call (o)));
}

s7_double
opt_d_ddd_sff (opt_info* o) {
  s7_double x1= q_d_func2_call (o);
  s7_double x2= q_d_func3_call (o);
  return (q_func (o).d_ddd_f (real (slot_value (q_arg1 (o).p)), x1, x2));
}

s7_double
opt_d_ddd_fff (opt_info* o) {
  s7_double x1= q_d_func2_call (o);
  s7_double x2= q_d_func3_call (o);
  s7_double x3= q_d_func1_call (o);
  return (q_func (o).d_ddd_f (x1, x2, x3));
}

s7_double
opt_d_ddd_fff1 (opt_info* o) {
  s7_double x1= q_func1 (o).d_v_f (q_func1_arg (o).gen);
  s7_double x2= q_func2 (o).d_v_f (q_func2_arg (o).gen);
  s7_double x3= q_func3 (o).d_v_f (q_func3_arg (o).gen);
  return (q_func (o).d_ddd_f (x1, x2, x3));
}

s7_double
opt_d_ddd_fff2 (opt_info* o) {
  s7_double x1= q_func2 (o).d_v_f (q_func2_arg (o).gen);
  s7_double x2= q_d_func3_call (o);
  s7_double x3= q_d_func1_call (o);
  return (q_func (o).d_ddd_f (x1, x2, x3));
}

s7_double
opt_d_ddd_fff_mul (opt_info* o) {
  s7_double x1= opt_D_s (q_func2_arg (o).o1);
  s7_double x2= opt_D_s (q_func3_arg (o).o1);
  s7_double x3= opt_d_s (q_func1_arg (o).o1);
  return (multiply_d_ddd (x1, x2, x3));
}

bool
d_ddd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const int32_t    start= sc->pc;
  s7_pointer       arg1_slot;
  const s7_pointer arg1= cadr (expr), arg2= caddr (expr);
  const s7_d_ddd_t func= s7_d_ddd_function (s_func);
  if (!func) return_false (sc, expr);
  q_func (opc).d_ddd_f= func;
  arg1_slot           = opt_float_symbol (sc, arg1);
  q_func2_arg (opc).o1= sc->opts[start];
  if (arg1_slot) {
    s7_pointer arg2_slot;
    q_arg1 (opc).p= arg1_slot;
    arg2_slot     = opt_float_symbol (sc, arg2);
    if (arg2_slot) {
      const s7_pointer arg3= cadddr (expr);
      s7_pointer       arg3_slot;
      q_arg2 (opc).p= arg2_slot;
      arg3_slot     = opt_float_symbol (sc, arg3);
      if (arg3_slot) {
        q_arg3 (opc).p = arg3_slot;
        q_call (opc).fd= opt_d_ddd_sss;
        return_true (sc, expr);
      }
      if (float_optimize (sc, cdddr (expr))) {
        q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
        q_call (opc).fd = opt_d_ddd_ssf;
        return_true (sc, expr);
      }
      sc->pc= start;
    }
    if (float_optimize (sc, cddr (expr))) {
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (float_optimize (sc, cdddr (expr))) {
        q_call (opc).fd = opt_d_ddd_sff;
        q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
        q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
        return_true (sc, expr);
      }
    }
    sc->pc= start;
  }
  if (float_optimize (sc, cdr (expr))) {
    q_func3_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      q_func1_arg (opc).o1= sc->opts[sc->pc];
      if (float_optimize (sc, cdddr (expr))) {
        if (d_ddd_fff_combinable (sc, opc, start)) return_true (sc, expr);
        q_call (opc).fd = opt_d_ddd_fff; /* tfft: (+ (* xout xin iw) (* yout yin ih) (* zout zin id)) */
        q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
        q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
        q_func1 (opc).fd= q_func1_arg (opc).q_call (o1).fd;
        if ((func == multiply_d_ddd) && (q_func2 (opc).fd == opt_D_s) && (q_func3 (opc).fd == opt_D_s) &&
            (q_func1 (opc).fd == opt_d_s))
          q_call (opc).fd= opt_d_ddd_fff_mul;
        return_true (sc, expr);
      }
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_double
opt_d_7pid_ssf (opt_info* o) {
  return (
      q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)), q_d_func2_call (o)));
}

s7_pointer
opt_d_7pid_ssf_nr (opt_info* o) {
  q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)), q_d_func2_call (o));
  return (NULL);
}

s7_double
opt_d_7pid_sss (opt_info* o) {
  return (q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                               real (slot_value (q_arg3 (o).p))));
}

s7_double
opt_d_7pid_ssc (opt_info* o) {
  return (q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)), q_arg3 (o).x));
}

s7_double
opt_d_7pid_sff (opt_info* o) {
  s7_int pos= q_i_func2_call (o);
  return (q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), pos, q_d_func3_call (o)));
}

s7_double
opt_d_7pid_sff_fvset (opt_info* o) {
  s7_int pos= q_i_func2_call (o);
  return (float_vector_set_d_7pid (o->sc, slot_value (q_arg1 (o).p), pos, q_d_func3_call (o)));
}

s7_double
opt_d_7pid_sso (opt_info* o) {
  return (q_func (o).d_7pid_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                               q_func1 (o).d_v_f (q_func1_arg (o).gen)));
}

s7_double
opt_d_7pid_ss_ss (opt_info* o) {
  return (q_func (o).d_7pid_f (
      o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
      q_func1 (o).d_7pi_f (o->sc, slot_value (q_arg3 (o).p), integer (slot_value (q_arg4 (o).p)))));
}

s7_double
opt_d_7pid_ssfo (opt_info* o) {
  s7_pointer fv= slot_value (q_arg1 (o).p);
  return (q_func (o).d_7pid_f (o->sc, fv, integer (slot_value (q_arg2 (o).p)),
                               q_func2 (o).d_dd_f (q_func1 (o).d_7pi_f (o->sc, fv, integer (slot_value (q_arg3 (o).p))),
                                                   real (slot_value (q_arg4 (o).p)))));
}

s7_double
opt_d_7pid_ssfo_fv (opt_info* o) {
  s7_double* els= float_vector_floats (slot_value (q_arg1 (o).p));
  s7_double  val= q_func2 (o).d_dd_f (els[integer (slot_value (q_arg3 (o).p))], real (slot_value (q_arg4 (o).p)));
  els[integer (slot_value (q_arg2 (o).p))]= val;
  return (val);
}

s7_pointer
opt_d_7pid_ssfo_fv_nr (opt_info* o) /* these next are variations on (float-vector-set! s (float-vector-ref s...)) */
{
  s7_double* els= float_vector_floats (slot_value (q_arg1 (o).p));
  els[integer (slot_value (q_arg2 (o).p))]=
      q_func2 (o).d_dd_f (els[integer (slot_value (q_arg3 (o).p))], real (slot_value (q_arg4 (o).p)));
  return (NULL);
}

s7_pointer
opt_d_7pid_ssfo_fv_add_nr (opt_info* o) {
  s7_double* els                          = float_vector_floats (slot_value (q_arg1 (o).p));
  els[integer (slot_value (q_arg2 (o).p))]= els[integer (slot_value (q_arg3 (o).p))] + real (slot_value (q_arg4 (o).p));
  return (NULL);
}

s7_pointer
opt_d_7pid_ssfo_fv_sub_nr (opt_info* o) {
  s7_double* els                          = float_vector_floats (slot_value (q_arg1 (o).p));
  els[integer (slot_value (q_arg2 (o).p))]= els[integer (slot_value (q_arg3 (o).p))] - real (slot_value (q_arg4 (o).p));
  return (NULL);
}

bool
d_7pid_ssf_combinable (s7_scheme* sc, opt_info* opc) {
  if ((sc->pc > 1) && (opc == sc->opts[sc->pc - 2])) {
    opt_info* o1= sc->opts[sc->pc - 1];
    if (q_call (o1).fd == opt_d_v) {
      q_func1_arg (opc).gen= q_arg1 (o1).gen;
      q_func1 (opc).d_v_f  = q_func (o1).d_v_f;
      q_call (opc).fd      = opt_d_7pid_sso;
      backup_pc (sc);
      return_true (sc, NULL);
    }
    if ((q_call (o1).fd == opt_d_7pi_ss) || (q_call (o1).fd == opt_d_7pi_ss_fvref) ||
        (q_call (o1).fd == opt_d_7pi_ss_fvref_direct)) {
      q_func1 (opc).d_7pi_f= q_func (o1).d_7pi_f;
      q_arg3 (opc).p       = q_arg1 (o1).p;
      q_arg4 (opc).p       = q_arg2 (o1).p;
      q_call (opc).fd      = opt_d_7pid_ss_ss;
      backup_pc (sc);
      return_true (sc, NULL);
    }
    if ((q_call (o1).fd == opt_d_dd_fso) && (q_arg1 (opc).p == q_arg2 (o1).p)) {
      q_func2 (opc).d_dd_f = q_func (o1).d_dd_f;
      q_func1 (opc).d_7pi_f= q_func1 (o1).d_7pi_f;
      q_arg3 (opc).p       = q_arg3 (o1).p;
      q_arg4 (opc).p       = q_arg1 (o1).p;
      q_call (opc).fd      = opt_d_7pid_ssfo;
      if (((q_func1 (opc).d_7pi_f == float_vector_ref_d_7pi) ||
           (q_func1 (opc).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
          ((q_func (opc).d_7pid_f == float_vector_set_d_7pid_direct) ||
           (q_func (opc).d_7pid_f == float_vector_set_d_7pid)))
        q_call (opc).fd= opt_d_7pid_ssfo_fv; /* actually if either is *_d, we need to check the indices */
      backup_pc (sc);
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

bool
d_7pid_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_d_7pid_t func= s7_d_7pid_function (s_func);
  if ((func) && (is_symbol (cadr (expr)))) {
    const s7_pointer head = car (expr);
    const int32_t    start= sc->pc;
    q_func (opc).d_7pid_f = func;

    if (is_target_or_its_alias (head, s_func, sc->float_vector_set_symbol))
      return (opt_float_vector_set (sc, opc, cadr (expr), cddr (expr), NULL, NULL, cdddr (expr)));

    q_arg1 (opc).p= s7_slot (sc, cadr (expr));
    if (!is_slot (q_arg1 (opc).p)) return_false (sc, expr);
    q_func2_arg (opc).o1= sc->opts[start];
    if (is_slot (q_arg1 (opc).p)) {
      s7_pointer arg2_slot= opt_integer_symbol (sc, caddr (expr));
      if (arg2_slot) {
        s7_pointer arg3_slot;
        q_arg2 (opc).p= arg2_slot;
        arg3_slot     = opt_float_symbol (sc, cadddr (expr));
        if (arg3_slot) {
          q_arg3 (opc).p = arg3_slot;
          q_call (opc).fd= opt_d_7pid_sss;
          return_true (sc, expr);
        }
        if (float_optimize (sc, cdddr (expr))) {
          q_func2 (opc).fd= q_call (sc->opts[start]).fd;
          if (d_7pid_ssf_combinable (sc, opc)) return_true (sc, expr);
          q_call (opc).fd= opt_d_7pid_ssf;
          return_true (sc, expr);
        }
        sc->pc= start;
      }
      if (int_optimize (sc, cddr (expr))) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (float_optimize (sc, cdddr (expr))) {
          q_call (opc).fd = opt_d_7pid_sff;
          q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
          q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
          return_true (sc, expr);
        }
      }
      sc->pc= start;
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_7pii_sss (opt_info* o) {
  return (float_vector_ref_d_7pii (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                   integer (slot_value (q_arg3 (o).p))));
}

s7_double
opt_d_7pii_sss_unchecked (opt_info* o) {
  s7_pointer vec= slot_value (q_arg1 (o).p);
  return (float_vector (
      vec, ((integer (slot_value (q_arg2 (o).p)) * vector_offset (vec, 0)) + integer (slot_value (q_arg3 (o).p)))));
}

s7_double
opt_d_7pii_scs (opt_info* o) {
  return (
      float_vector_ref_d_7pii (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).i, integer (slot_value (q_arg3 (o).p))));
}

s7_double
opt_d_7pii_sff (opt_info* o) {
  return (float_vector_ref_d_7pii (o->sc, slot_value (q_arg1 (o).p), q_i_func2_call (o), q_i_func3_call (o)));
}

bool
d_7pii_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_d_7pii_t ifunc= s7_d_7pii_function (s_func);
  if ((ifunc == float_vector_ref_d_7pii) && (is_symbol (cadr (expr)))) {
    s7_pointer    arg3_slot;
    const int32_t start= sc->pc;
    q_arg1 (opc).p     = s7_slot (sc, cadr (expr));
    if ((!is_slot (q_arg1 (opc).p)) || (!is_float_vector (slot_value (q_arg1 (opc).p))) ||
        (vector_rank (slot_value (q_arg1 (opc).p)) != 2))
      return_false (sc, expr);

    arg3_slot= opt_integer_symbol (sc, cadddr (expr));
    if (arg3_slot) {
      s7_pointer arg2_slot;
      q_arg3 (opc).p= arg3_slot;
      arg2_slot     = opt_integer_symbol (sc, caddr (expr));
      if (arg2_slot) {
        q_arg2 (opc).p = arg2_slot;
        q_call (opc).fd= opt_d_7pii_sss;
        if ((loop_end_fits (q_arg2 (opc).p,
                            vector_dimension (slot_value (q_arg1 (opc).p), 0))) && /* see also d_implicit_ok */
            (loop_end_fits (q_arg3 (opc).p, vector_dimension (slot_value (q_arg1 (opc).p), 1))))
          q_call (opc).fd= opt_d_7pii_sss_unchecked;
        return_true (sc, expr);
      }
      if (is_t_integer (caddr (expr))) {
        q_arg2 (opc).i = integer (caddr (expr));
        q_call (opc).fd= opt_d_7pii_scs;
        return_true (sc, expr);
      }
    }
    q_func2_arg (opc).o1= sc->opts[start];
    if (int_optimize (sc, cddr (expr))) {
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (int_optimize (sc, cdddr (expr))) {
        q_call (opc).fd = opt_d_7pii_sff;
        q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
        q_func3 (opc).fi= q_func3_arg (opc).q_call (o1).fi;
        return_true (sc, expr);
      }
    }
    sc->pc= start;
  }
  return_false (sc, expr);
}

s7_double
opt_d_7piid_sssf (opt_info* o) {
  return (float_vector_set_d_7piid (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                    integer (slot_value (q_arg3 (o).p)), q_d_func3_call (o)));
}

s7_double
opt_d_7piid_sssc (opt_info* o) {
  return (float_vector_set_d_7piid (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                    integer (slot_value (q_arg3 (o).p)), q_arg4 (o).x));
}

s7_double
opt_d_7piid_scsf (opt_info* o) {
  return (float_vector_set_d_7piid (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).i, integer (slot_value (q_arg3 (o).p)),
                                    q_d_func2_call (o)));
}

s7_double
opt_d_7piid_sfff (opt_info* o) {
  s7_int    i1 = q_i_func2_call (o);
  s7_int    i2 = q_i_func3_call (o);
  s7_double val= q_d_func4_call (o);
  return (float_vector_set_d_7piid (o->sc, slot_value (q_arg1 (o).p), i1, i2, val));
}

s7_double
opt_d_7piid_sssf_unchecked (
    opt_info* o) /* this could be subsumed by the call above if we were using o-v[5] or o-v[0].fd */
{
  s7_int     i1= integer (slot_value (q_arg2 (o).p)), i2= integer (slot_value (q_arg3 (o).p));
  s7_pointer vect                                           = slot_value (q_arg1 (o).p);
  s7_double  val                                            = q_d_func3_call (o);
  float_vector (vect, (i1 * (vector_offset (vect, 0)) + i2))= val;
  return (val);
}

bool
d_7piid_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_d_7piid_t func= s7_d_7piid_function (s_func);
  if ((func) && (is_symbol (cadr (expr)))) {
    if (is_target_or_its_alias (car (expr), s_func, sc->float_vector_set_symbol))
      return (opt_float_vector_set (sc, opc, cadr (expr), cddr (expr), cdddr (expr), NULL, cddddr (expr)));
  }
  return_false (sc, expr);
}

s7_double
opt_d_7piii_ssss (opt_info* o) {
  return (float_vector_ref_d_7piii (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                    integer (slot_value (q_arg3 (o).p)), integer (slot_value (q_arg4 (o).p))));
}

s7_double
opt_d_7piii_ssss_unchecked (opt_info* o)
/* not in s7test (tvect: ((do ((i 0...))) ((= i ...)) (do ((n 0 ...)) ((= n ...)) (set! sum (+ sum (float-vector-ref v k
   i n)))))) */
{
  s7_pointer vec= slot_value (q_arg1 (o).p);
  s7_int     i1 = integer (slot_value (q_arg2 (o).p)) * vector_offset (vec, 0);
  s7_int     i2 = integer (slot_value (q_arg3 (o).p)) * vector_offset (vec, 1); /* offsets accumulate */
  return (float_vector (vec, (i1 + i2 + integer (slot_value (q_arg4 (o).p)))));
}

bool
d_7piii_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  if ((s_func == global_value (sc->float_vector_ref_symbol)) && (is_symbol (cadr (expr)))) {
    s7_pointer arg4_slot;
    q_arg1 (opc).p= s7_slot (sc, cadr (expr));
    if ((!is_slot (q_arg1 (opc).p)) || (!is_float_vector (slot_value (q_arg1 (opc).p))) ||
        (vector_rank (slot_value (q_arg1 (opc).p)) != 3))
      return_false (sc, expr);
    arg4_slot= opt_integer_symbol (sc, car (cddddr (expr)));
    if (arg4_slot) {
      s7_pointer arg3_slot;
      q_arg4 (opc).p= arg4_slot;
      arg3_slot     = opt_integer_symbol (sc, cadddr (expr));
      if (arg3_slot) {
        s7_pointer arg2_slot;
        q_arg3 (opc).p= arg3_slot;
        arg2_slot     = opt_integer_symbol (sc, caddr (expr));
        if (arg2_slot) {
          const s7_pointer vect= slot_value (q_arg1 (opc).p);
          q_arg2 (opc).p       = arg2_slot;
          q_call (opc).fd      = opt_d_7piii_ssss;
          if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (vect, 0))) &&
              (loop_end_fits (q_arg3 (opc).p, vector_dimension (vect, 1))) &&
              (loop_end_fits (q_arg4 (opc).p, vector_dimension (vect, 2))))
            q_call (opc).fd= opt_d_7piii_ssss_unchecked;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_7piiid_ssssf (opt_info* o) {
  return (float_vector_set_d_7piiid (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                     integer (slot_value (q_arg3 (o).p)), integer (slot_value (q_arg4 (o).p)),
                                     q_d_func2_call (o)));
}

s7_double
opt_d_7piiid_ssssf_unchecked (opt_info* o) {
  s7_pointer vect                    = slot_value (q_arg1 (o).p);
  s7_int     i1                      = integer (slot_value (q_arg2 (o).p)) * vector_offset (vect, 0);
  s7_int     i2                      = integer (slot_value (q_arg3 (o).p)) * vector_offset (vect, 1);
  s7_int     i3                      = integer (slot_value (q_arg4 (o).p));
  s7_double  val                     = q_d_func2_call (o);
  float_vector (vect, (i1 + i2 + i3))= val;
  return (val);
}

bool
d_7piiid_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  if ((s_func == global_value (sc->float_vector_set_symbol)) && (is_symbol (cadr (expr)))) {
    if (is_target_or_its_alias (car (expr), s_func, sc->float_vector_set_symbol))
      return (
          opt_float_vector_set (sc, opc, cadr (expr), cddr (expr), cdddr (expr), cddddr (expr), cdr (cddddr (expr))));
  }
  return_false (sc, expr);
}

bool
opt_float_vector_set (s7_scheme* sc, opt_info* opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2,
                      s7_pointer indexp3, s7_pointer valp) {
  const s7_pointer settee= s7_slot (sc, v);
  if ((is_slot (settee)) && (!is_immutable (slot_value (settee)))) {
    const s7_pointer vect = slot_value (settee);
    const int32_t    start= sc->pc;
    q_arg1 (opc).p        = settee;
    if (!is_float_vector (vect)) return_false (sc, vect);
    q_func2_arg (opc).o1= sc->opts[start];
    if ((!indexp2) && (vector_rank (vect) == 1)) {
      s7_pointer ind1_slot;
      q_func (opc).d_7pid_f= float_vector_set_d_7pid;
      ind1_slot            = opt_integer_symbol (sc, car (indexp1));
      if (ind1_slot) {
        s7_pointer val_slot;
        q_arg2 (opc).p= ind1_slot;
        if (loop_end_fits (q_arg2 (opc).p, vector_length (vect))) q_func (opc).d_7pid_f= float_vector_set_d_7pid_direct;
        val_slot= opt_float_symbol (sc, car (valp));
        if (val_slot) {
          q_arg3 (opc).p = val_slot;
          q_call (opc).fd= opt_d_7pid_sss;
          return_true (sc, NULL);
        }
        if (is_small_real (car (valp))) {
          q_arg3 (opc).x = s7_real (car (valp));
          q_call (opc).fd= opt_d_7pid_ssc;
          return_true (sc, NULL);
        }
        if (float_optimize (sc, valp)) {
          q_func2 (opc).fd= q_call (sc->opts[start]).fd;
          if (d_7pid_ssf_combinable (sc, opc)) return_true (sc, NULL);
          q_call (opc).fd= opt_d_7pid_ssf;
          return_true (sc, NULL);
        }
        sc->pc= start;
      }
      if (int_optimize (sc, indexp1)) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (float_optimize (sc, valp)) {
          q_call (opc).fd = (q_func (opc).d_7pid_f == float_vector_set_d_7pid) ? opt_d_7pid_sff_fvset : opt_d_7pid_sff;
          q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
          q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
          return_true (sc, NULL);
        }
      }
      return_false (sc, indexp1);
    }
    if ((indexp2) && (!indexp3) && (vector_rank (vect) == 2)) {
      s7_pointer ind2_slot;
      q_func1 (opc).d_7piid_f= float_vector_set_d_7piid;
      /* could check for loop_end/end-ok here for both indices, but the d_7pii* functions currently assume fv_d_7piid
       *    perhaps set a different fd? so q_call(opc).fd = fvset_unchecked_d_7piid or whatever
       */
      ind2_slot= opt_integer_symbol (sc, car (indexp2));
      if (ind2_slot) {
        s7_pointer ind1_slot;
        q_arg3 (opc).p= ind2_slot;
        if (is_t_integer (car (indexp1))) {
          if (!float_optimize (sc, valp)) return_false (sc, valp);
          q_call (opc).fd = opt_d_7piid_scsf;
          q_arg2 (opc).i  = integer (car (indexp1));
          q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
          return_true (sc, NULL);
        }
        ind1_slot= opt_integer_symbol (sc, car (indexp1));
        if (ind1_slot) {
          q_arg2 (opc).p= ind1_slot;
          if (is_small_real (car (valp))) {
            q_call (opc).fd= opt_d_7piid_sssc;
            q_arg4 (opc).x = s7_real (car (valp));
            return_true (sc, NULL);
          }
          q_func3_arg (opc).o1= sc->opts[sc->pc];
          if (float_optimize (sc, valp)) {
            q_call (opc).fd = opt_d_7piid_sssf;
            q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
            if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (vect, 0))) &&
                (loop_end_fits (q_arg3 (opc).p, vector_dimension (vect, 1))))
              q_call (opc).fd= opt_d_7piid_sssf_unchecked;
            return_true (sc, NULL);
          }
          sc->pc= start;
        }
      }
      if (int_optimize (sc, indexp1)) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, indexp2)) {
          q_func4_arg (opc).o1= sc->opts[sc->pc];
          if (float_optimize (sc, valp)) {
            q_call (opc).fd = opt_d_7piid_sfff;
            q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
            q_func3 (opc).fi= q_func3_arg (opc).q_call (o1).fi;
            q_func4 (opc).fd= q_func4_arg (opc).q_call (o1).fd;
            return_true (sc, NULL);
          }
        }
      }
      return_false (sc, indexp1);
    }
    if ((indexp3) && (vector_rank (vect) == 3)) {
      s7_pointer ind3_slot;
      ind3_slot= opt_integer_symbol (sc, car (indexp3));
      if (ind3_slot) {
        s7_pointer ind2_slot;
        q_arg4 (opc).p= ind3_slot;
        ind2_slot     = opt_integer_symbol (sc, car (indexp2));
        if (ind2_slot) {
          s7_pointer ind1_slot;
          q_arg3 (opc).p= ind2_slot;
          ind1_slot     = opt_integer_symbol (sc, car (indexp1));
          if (ind1_slot) {
            q_arg2 (opc).p= ind1_slot;
            if (float_optimize (sc, valp)) {
              q_call (opc).fd = opt_d_7piiid_ssssf;
              q_func2 (opc).fd= q_call (sc->opts[start]).fd;
              if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (vect, 0))) &&
                  (loop_end_fits (q_arg3 (opc).p, vector_dimension (vect, 1))) &&
                  (loop_end_fits (q_arg4 (opc).p, vector_dimension (vect, 2))))
                q_call (opc).fd= opt_d_7piiid_ssssf_unchecked;
              return_true (sc, NULL);
            }
          }
        }
      }
    }
  }
  return_false (sc, NULL);
}

s7_double
opt_d_vid_ssf (opt_info* o) {
  return (q_func (o).d_vid_f (q_arg1 (o).gen, integer (slot_value (q_arg2 (o).p)), q_d_func2_call (o)));
}

s7_double
opt_fmv (opt_info* o) {
  opt_info* o1       = q_arg3 (o).o1; /* opt_d_dd_ff_mul1 */
  opt_info* o2       = q_arg4 (o).o1; /* opt_d_vd_o1 */
  opt_info* o3       = q_arg5 (o).o1; /* opt_d_dd_ff_o3 */
  s7_double amp_env  = q_func3 (o1).d_v_f (q_arg1 (o1).gen);
  s7_double vib      = real (slot_value (q_arg2 (o2).p));
  s7_double index_env= q_func3 (o3).d_v_f (q_arg1 (o3).gen);
  return (q_func (o).d_vid_f (
      q_arg1 (o).gen, integer (slot_value (q_arg2 (o).p)),
      amp_env * q_func (o2).d_vd_f (q_arg1 (o2).gen, vib + (index_env * q_func2 (o3).d_vd_f (q_arg2 (o3).gen, vib)))));
}

bool
d_vid_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  if ((is_symbol (cadr (expr))) && (is_symbol (caddr (expr)))) {
    s7_pointer       sig;
    const s7_d_vid_t flt= s7_d_vid_function (s_func);
    if (!flt) return_false (sc, expr);
    q_func (opc).d_vid_f= flt;
    sig                 = c_function_signature (s_func);
    if (is_pair (sig)) {
      const int32_t    start= sc->pc;
      const s7_pointer vslot= opt_types_match (sc, cadr (sig), cadr (expr));
      if (vslot) {
        s7_pointer arg2_slot;
        q_call (opc).fd     = opt_d_vid_ssf;
        q_arg1 (opc).p      = vslot;
        q_func2_arg (opc).o1= sc->opts[start];
        arg2_slot           = opt_integer_symbol (sc, caddr (expr));
        if ((arg2_slot) && (float_optimize (sc, cdddr (expr)))) {
          opt_info* o2;
          q_arg2 (opc).p  = arg2_slot;
          q_arg1 (opc).gen= (void*) c_object_value (slot_value (vslot));
          q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
          o2              = sc->opts[start];
          if (q_call (o2).fd == opt_d_dd_ff_mul1) {
            opt_info* o3= sc->opts[start + 2];
            if (q_call (o3).fd == opt_d_vd_o1) {
              opt_info* o1= sc->opts[start + 4];
              if ((q_call (o1).fd == opt_d_dd_ff_o3) && (q_func1 (o1).d_dd_f == multiply_d_dd) &&
                  (q_func3 (o3).d_dd_f == add_d_dd)) {
                q_call (opc).fd= opt_fmv; /* expr: (locsig locs i (* (env ampf) (oscil carrier (+ vib (* (env indf1)
                                             (polywave fmosc1 vib)))))) */
                q_arg3 (opc).o1= o2;      /* opt_d_dd_ff_mul1 */
                q_arg4 (opc).o1= o3;      /* opt_d_vd_o1 */
                q_arg5 (opc).o1= o1;      /* opt_d_dd_ff_o3 */
              }
            }
          }
          return_true (sc, expr);
        }
      }
      sc->pc= start;
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_vdd_ff (opt_info* o) {
  s7_double x1= q_d_func2_call (o);
  s7_double x2= q_d_func3_call (o);
  return (q_func (o).d_vdd_f (q_arg1 (o).gen, x1, x2));
}

bool
d_vdd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_d_vdd_t flt= s7_d_vdd_function (s_func);
  if (flt) {
    const s7_pointer sig= c_function_signature (s_func);
    q_func (opc).d_vdd_f= flt;
    if (is_pair (sig)) {
      const s7_pointer slot= opt_types_match (sc, cadr (sig), cadr (expr));
      if (slot) {
        const int32_t start = sc->pc;
        q_func2_arg (opc).o1= sc->opts[start];
        if (float_optimize (sc, cddr (expr))) {
          q_func3_arg (opc).o1= sc->opts[sc->pc];
          if (float_optimize (sc, cdddr (expr))) {
            q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
            q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
            q_arg1 (opc).gen= (void*) c_object_value (slot_value (slot));
            q_call (opc).fd = opt_d_vdd_ff;
            return_true (sc, expr);
          }
        }
        sc->pc= start;
      }
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_dddd_ffff (opt_info* o) {
  s7_double x1= q_d_func1_call (o);
  s7_double x2= q_d_func2_call (o);
  s7_double x3= q_d_func3_call (o);
  s7_double x4= q_d_func4_call (o);
  return (q_func (o).d_dddd_f (x1, x2, x3, x4));
}

bool
d_dddd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_d_dddd_t func= s7_d_dddd_function (s_func);
  if (!func) return_false (sc, expr);
  q_func1_arg (opc).o1= sc->opts[sc->pc];
  if (float_optimize (sc, cdr (expr))) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (float_optimize (sc, cdddr (expr))) {
        q_func4_arg (opc).o1= sc->opts[sc->pc];
        if (float_optimize (sc, cddddr (expr))) {
          q_func (opc).d_dddd_f= func;
          q_call (opc).fd      = opt_d_dddd_ffff;
          q_func1 (opc).fd     = q_func1_arg (opc).q_call (o1).fd;
          q_func2 (opc).fd     = q_func2_arg (opc).q_call (o1).fd;
          q_func3 (opc).fd     = q_func3_arg (opc).q_call (o1).fd;
          q_func4 (opc).fd     = q_func4_arg (opc).q_call (o1).fd;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

s7_double
opt_d_add_any_f (opt_info* o) {
  s7_double sum= 0.0;
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info* o1= q_d_am_arg (o, i).o1;
    sum+= q_call (o1).fd (o1);
  }
  return (sum);
}

s7_double
opt_d_multiply_any_f (opt_info* o) {
  s7_double sum= 1.0;
  for (s7_int i= 0; i < q_arg1 (o).i; i++) {
    opt_info* o1= q_d_am_arg (o, i).o1;
    sum*= q_call (o1).fd (o1);
  }
  return (sum);
}

bool
d_add_any_ok (s7_scheme* sc, opt_info* opc, s7_pointer expr) {
  const s7_pointer head = car (expr);
  const int32_t    start= sc->pc;
  if ((head == sc->add_symbol) || (head == sc->multiply_symbol)) {
    s7_pointer p;
    int32_t    cur_len;
    for (cur_len= 0, p= cdr (expr); (is_pair (p)) && (cur_len < 12); p= cdr (p), cur_len++) {
      q_d_am_arg (opc, cur_len).o1= sc->opts[sc->pc];
      if (!float_optimize (sc, p)) break;
    }
    if (is_null (p)) {
      q_arg1 (opc).i = cur_len;
      q_call (opc).fd= (head == sc->add_symbol) ? opt_d_add_any_f : opt_d_multiply_any_f;
      return_true (sc, expr);
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_double
opt_set_d_d_f (opt_info* o) {
  s7_double x= q_func (o).fd (q_arg2 (o).o1);
  slot_set_value (q_arg1 (o).p, make_real (o->sc, x));
  return (x);
}

s7_double
opt_set_d_d_fm (opt_info* o) {
  s7_double x= q_func (o).fd (q_arg2 (o).o1);
  check_mutability (o->sc, o, __func__, __LINE__);
  set_real (slot_value (q_arg1 (o).p), x);
  return (x);
}

bool
d_syntax_ok (s7_scheme* sc, s7_pointer expr, int32_t len) {
  if ((len == 3) && (car (expr) == sc->set_symbol)) {
    const s7_pointer arg1= cadr (expr);
    opt_info*        opc = alloc_opt_info (sc);
    if (is_symbol (arg1)) {
      s7_pointer settee;
      if (is_immutable (arg1)) return_false (sc, expr);
      settee= s7_slot (sc, arg1);
      if ((is_slot (settee)) && (is_t_real (slot_value (settee))) && (!is_immutable_slot (settee)) &&
          ((!slot_has_setter (settee)) ||
           ((is_c_function (slot_setter (settee))) &&
            ((is_eq_initial_c_function_data (sc->is_float_symbol, slot_setter (settee))) ||
             (c_function_call (slot_setter (settee)) == b_is_float_setter))))) {
        opt_info* o1  = sc->opts[sc->pc];
        q_arg1 (opc).p= settee;
        if ((!is_t_integer (caddr (expr))) &&
            (float_optimize (sc, cddr (expr)))) { /* tari: (set! rlo (min rlo (real-part (v i)))) -- can't tell here
                                                     that it is used only in this line in the do body */
          /*  PERHAPS: if tree_count(body) - tree_count(line) == 0 and no setters within line it's safe as mutable? use
           * the two_sets bit as before? */
          /*   but we also need a list of such opt_info ptrs to cancel mutability at the end */
          /* tall: (set! la ca)! (How?)
           *       (set! temp1 (one-zero dryTap0 (one-pole dryTap1 (piano-noise pnoise amp))))
           *   and many more, but none will be self-contained I think
           */
          q_call (opc).fd= (is_mutable_number (slot_value (q_arg1 (opc).p))) ? opt_set_d_d_fm : opt_set_d_d_f;
          q_arg2 (opc).o1= o1;
          q_func (opc).fd= q_call (o1).fd;
          return_true (sc, expr);
        }
      }
    }
    else /* if is_pair(settee) get setter */
      if ((is_pair (arg1)) && (is_symbol (car (arg1))) && (is_pair (cdr (arg1)))) {
        if (is_null (cddr (arg1)))
          return (opt_float_vector_set (sc, opc, car (arg1), cdr (arg1), NULL, NULL, cddr (expr)));
        if (is_null (cdddr (arg1)))
          return (opt_float_vector_set (sc, opc, car (arg1), cdr (arg1), cddr (arg1), NULL, cddr (expr)));
      }
  }
  return_false (sc, expr);
}

bool
d_implicit_ok (s7_scheme* sc, s7_pointer s_slot, s7_pointer expr, int32_t len) {
  const s7_pointer obj= slot_value (s_slot);
  if (is_float_vector (obj)) {
    /* implicit float-vector-ref */
    if ((len == 2) && (vector_rank (obj) == 1)) {
      s7_pointer arg1_slot;
      opt_info*  opc      = alloc_opt_info (sc);
      q_arg1 (opc).p      = s_slot;
      q_func (opc).d_7pi_f= float_vector_ref_d_7pi;
      arg1_slot           = opt_integer_symbol (sc, cadr (expr));
      if (arg1_slot) {
        q_arg2 (opc).p= arg1_slot;
        if (loop_end_fits (q_arg2 (opc).p, vector_length (obj))) q_call (opc).fd= opt_d_7pi_ss_fvref_direct;
        else q_call (opc).fd= opt_d_7pi_ss_fvref;
        return_true (sc, expr);
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (!int_optimize (sc, cdr (expr))) return_false (sc, expr);
      q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
      q_call (opc).fd = opt_d_7pi_sf;
      return_true (sc, expr);
    }
    if ((len == 3) && (vector_rank (obj) == 2)) {
      s7_pointer arg1_slot;
      opt_info*  opc= alloc_opt_info (sc);
      q_arg1 (opc).p= s_slot;
      q_func1 (opc).d_7pii_f=
          float_vector_ref_d_7pii; /* not used in opt_d_7pii_sss_unchecked or opt_d_7pii_sff, but d_dd_ok checks it */
      arg1_slot= opt_integer_symbol (sc, cadr (expr));
      if (arg1_slot) {
        s7_pointer arg2_slot;
        q_arg2 (opc).p= arg1_slot;
        arg2_slot     = opt_integer_symbol (sc, caddr (expr));
        if (arg2_slot) {
          q_arg3 (opc).p = arg2_slot;
          q_call (opc).fd= opt_d_7pii_sss;
          if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (obj, 0))) &&
              (loop_end_fits (q_arg3 (opc).p, vector_dimension (obj, 1))))
            q_call (opc).fd= opt_d_7pii_sss_unchecked;
          return_true (sc, expr);
        }
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (int_optimize (sc, cdr (expr))) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, cddr (expr))) {
          q_call (opc).fd = opt_d_7pii_sff;
          q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
          q_func3 (opc).fi= q_func3_arg (opc).q_call (o1).fi;
          return_true (sc, expr);
        }
      }
    }
    if ((len == 4) && (vector_rank (obj) == 3)) {
      s7_pointer arg1_slot;
      opt_info*  opc= alloc_opt_info (sc);
      q_arg1 (opc).p= s_slot;
      arg1_slot     = opt_integer_symbol (sc, cadr (expr));
      if (arg1_slot) {
        s7_pointer arg2_slot;
        q_arg2 (opc).p= arg1_slot;
        arg2_slot     = opt_integer_symbol (sc, caddr (expr));
        if (arg2_slot) {
          s7_pointer arg3_slot;
          q_arg3 (opc).p= arg2_slot;
          arg3_slot     = opt_integer_symbol (sc, cadddr (expr));
          if (arg3_slot) {
            q_arg4 (opc).p = arg3_slot;
            q_call (opc).fd= opt_d_7piii_ssss;
            if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (obj, 0))) &&
                (loop_end_fits (q_arg3 (opc).p, vector_dimension (obj, 1))) &&
                (loop_end_fits (q_arg4 (opc).p, vector_dimension (obj, 2))))
              q_call (opc).fd= opt_d_7piii_ssss_unchecked;
            return_true (sc, expr);
          }
        }
      }
    }
  }
  if ((is_c_object (obj)) && (len == 2)) {
    const s7_pointer getf= c_object_getf (sc, obj);
    if (is_c_function (getf)) /* default is #f */
    {
      const s7_d_7pi_t func= s7_d_7pi_function (getf);
      if (func) {
        s7_pointer arg1_slot;
        opt_info*  opc= alloc_opt_info (sc);
        q_arg1 (opc).p= s_slot;
        /* opc-v[4].gen = (void *)c_object_value(obj); */
        q_func (opc).d_7pi_f= func;
        arg1_slot           = opt_integer_symbol (sc, cadr (expr));
        if (arg1_slot) {
          q_call (opc).fd= opt_d_7pi_ss;
          q_arg2 (opc).p = arg1_slot;
          return_true (sc, expr);
        }
        q_func2_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, cdr (expr))) {
          q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
          q_call (opc).fd = opt_d_7pi_sf;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_zero_mod (opt_info* o) {
  s7_int x= integer (slot_value (q_arg1 (o).p));
  return ((x % q_arg2 (o).i) == 0);
}

bool
float_optimize_1 (s7_scheme* sc, s7_pointer form) {
  const s7_pointer expr= car (form);
  s7_pointer       head, s_func, s_slot= NULL;
  s7_int           len;
  if (OPT_PRINT) fprintf (stderr, "     float_optimize[%d] %s\n", __LINE__, display (form));

  if (!is_pair (expr)) /* wrap constants/symbols */
    return_bool (sc, opt_float_not_pair (sc, expr), expr);
  head= car (expr);
  len = s7_list_length (sc, expr);
  if (is_symbol (head)) {
    if ((is_syntactic_symbol (head)) || (is_syntactic_pair (expr))) return_bool (sc, d_syntax_ok (sc, expr, len), expr);

    s_slot= s7_slot (sc, head);
    if (!is_slot (s_slot)) return_false (sc, expr);
    s_func= slot_value (s_slot);
  }
  else if (is_c_function (head)) s_func= head;
  else return_false (sc, expr);

  if (is_c_function (s_func)) {
    opt_info* opc= alloc_opt_info (sc);
    switch (len) {
    case 1:
      return_bool (sc, d_ok (sc, opc, s_func), expr);
    case 2: /* (f v) or (f d): (env e) or (abs x) */
      return_bool (
          sc,
          ((d_d_ok (sc, opc, s_func, expr)) || (d_v_ok (sc, opc, s_func, expr)) || (d_p_ok (sc, opc, s_func, expr))),
          expr);
    case 3:
      return_bool (sc,
                   ((d_dd_ok (sc, opc, s_func, expr)) || (d_id_ok (sc, opc, s_func, expr)) ||
                    (d_vd_ok (sc, opc, s_func, expr)) || (d_pd_ok (sc, opc, s_func, expr)) ||
                    (d_ip_ok (sc, opc, s_func, expr)) || (d_7pi_ok (sc, opc, s_func, expr))),
                   expr);
    case 4:
      return_bool (sc,
                   ((d_ddd_ok (sc, opc, s_func, expr)) || (d_7pid_ok (sc, opc, s_func, expr)) ||
                    (d_vid_ok (sc, opc, s_func, expr)) || (d_vdd_ok (sc, opc, s_func, expr)) ||
                    (d_7pii_ok (sc, opc, s_func, expr))),
                   expr);
    case 5:
      return_bool (sc,
                   ((d_dddd_ok (sc, opc, s_func, expr)) || (d_7piid_ok (sc, opc, s_func, expr)) ||
                    (d_7piii_ok (sc, opc, s_func, expr))),
                   expr);
    case 6:
      if (d_7piiid_ok (sc, opc, s_func, expr)) return_true (sc, expr);
      /* fall through */

    default:
      return_bool (sc, d_add_any_ok (sc, opc, expr), expr);
    }
  }
  else {
    if ((is_macro (s_func)) && (!no_cell_opt (form))) {
      const s7_pointer body= closure_body (s_func);
      if ((is_null (cdr (body))) && (is_pair (car (body))) &&
          ((caar (body) == sc->list_symbol) || (caar (body) == sc->list_values_symbol) ||
           (is_eq_initial_c_function_data (sc->list_values_symbol, caar (body))))) {
        const s7_pointer result= s7_macroexpand (sc, s_func, cdar (form));
        if (result == sc->F) return_false (sc, expr);
        return (float_optimize (sc, set_plist_1 (sc, result)));
      }
    }
    if (!s_slot) return_false (sc, expr);
    return_bool (sc, d_implicit_ok (sc, s_slot, expr, len), expr);
  }
  return_false (sc, expr);
}

bool
float_optimize (s7_scheme* sc, s7_pointer expr) {
  return ((float_optimize_1 (sc, expr)) && (sc->pc < OPTS_SIZE));
}

s7_double
opt_float_any (s7_scheme* sc) {
  return (q_call (sc->opts[0]).fd (sc->opts[0]));
} /* for snd-sig.c */
