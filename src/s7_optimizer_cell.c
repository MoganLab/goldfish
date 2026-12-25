/* s7_optimizer_cell.c - Cell optimizer for s7 Scheme interpreter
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
opt_cell_any_nv (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return (q_call (o).fp (o));
} /* this is faster than returning null */

s7_pointer
opt_p_ii_ss_add (opt_info* o) {
  return (make_integer (o->sc, integer (slot_value (q_arg1 (o).p)) + integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_substring_uncopied_ssf (opt_info* o) /* "inline" here rather than copying below is much slower? */
{
  return (substring_uncopied_p_pii (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                    q_i_func1_call (o)));
}

s7_pointer
opt_p_c (opt_info* o) {
  return (q_arg1 (o).p);
}

s7_pointer
opt_p_s (opt_info* o) {
  return (slot_value (q_arg1 (o).p));
}

bool
opt_cell_not_pair (s7_scheme* sc, s7_pointer expr) {
  s7_pointer slot;
  opt_info*  opc;
  if (!is_symbol (expr)) {
    opc            = alloc_opt_info (sc);
    q_arg1 (opc).p = expr;
    q_call (opc).fp= opt_p_c;
    return_true (sc, expr);
  }
  slot= opt_simple_symbol (sc, expr);
  if (!slot) return_false (sc, expr);
  opc            = alloc_opt_info (sc);
  q_arg1 (opc).p = slot;
  q_call (opc).fp= opt_p_s;
  return_true (sc, expr);
}

s7_pointer
opt_p_f (opt_info* o) {
  return (q_func (o).p_f (o->sc));
}

s7_pointer
opt_p_call (opt_info* o) {
  return (q_func (o).call (o->sc, o->sc->nil));
}

bool
p_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_p_t func= s7_p_function (s_func);
  if (func) {
    q_func (opc).p_f= func;
    q_call (opc).fp = opt_p_f;
    return_true (sc, expr);
  }
  if ((is_safe_procedure (s_func)) && (c_function_min_args (s_func) == 0)) {
    q_func (opc).call= cf_call (sc, expr, s_func, 0);
    q_call (opc).fp  = opt_p_call;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_p_c (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, q_arg1 (o).p));
}

s7_pointer
opt_p_i_c (opt_info* o) {
  return (make_integer (o->sc, q_func (o).i_i_f (q_arg1 (o).i)));
}

s7_pointer
opt_p_7i_c (opt_info* o) {
  return (make_integer (o->sc, q_func (o).i_7i_f (o->sc, q_arg1 (o).i)));
}

s7_pointer
opt_p_d_c (opt_info* o) {
  return (make_real (o->sc, q_func (o).d_d_f (q_arg1 (o).x)));
}

s7_pointer
opt_p_7d_c (opt_info* o) {
  return (make_real (o->sc, q_func (o).d_7d_f (o->sc, q_arg1 (o).x)));
}

s7_pointer
opt_p_p_s (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_p_s_abs (opt_info* o) {
  return (abs_p_p (o->sc, slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_p_s_random (opt_info* o) {
  return (random_p_p (o->sc, slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_p_s_random_wrapped (opt_info* o) {
  return (random_p_p_wrapped (o->sc, slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_p_s_cdr (opt_info* o) {
  s7_pointer p= slot_value (q_arg1 (o).p);
  return ((is_pair (p)) ? cdr (p) : cdr_p_p (o->sc, p));
}

s7_pointer
opt_p_p_f (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, q_p_func2_call (o)));
}

s7_pointer
opt_p_p_f1 (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, q_func (o).p_p_f (o->sc, slot_value (q_arg1 (o).p))));
}

s7_pointer
opt_p_p_f_exp (opt_info* o) {
  return (exp_p_p (o->sc, q_p_func2_call (o)));
}

s7_pointer
opt_p_7d_c_random (opt_info* o) {
  return (make_real (o->sc, random_d_7d (o->sc, q_arg1 (o).x)));
}

s7_pointer
opt_p_p_s_iterate (opt_info* o) {
  return (iterate_p_p (o->sc, slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_p_f_iterate (opt_info* o) {
  return (iterate_p_p (o->sc, q_p_func2_call (o)));
}

s7_pointer
opt_p_z_f_magnitude (opt_info* o) {
  return (magnitude_p_z (o->sc, q_p_func2_call (o)));
}

s7_pointer
opt_p_p_f_string_to_number (opt_info* o) {
  return (string_to_number_p_p (o->sc, q_p_func2_call (o)));
}

s7_pointer
opt_p_p_s_iterate_unchecked (opt_info* o) {
  s7_pointer iter= slot_value (q_arg1 (o).p);
  return (iterator_next (iter) (o->sc, iter));
}

s7_pointer
opt_p_p_fvref (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, opt_p_pi_ss_fvref_direct_wrapped (q_func2_arg (o).o1)));
} /* unwrap to fvref is not faster */

s7_pointer
opt_p_p_ivref (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, opt_p_pi_ss_ivref_direct_wrapped (q_func2_arg (o).o1)));
} /* unwrap to ivref is not faster */

s7_pointer
opt_p_p_vref (opt_info* o) {
  return (q_func1 (o).p_p_f (o->sc, opt_p_pi_ss_vref_direct (q_func2_arg (o).o1)));
}

s7_pointer
opt_p_call_f (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_1 (o->sc, q_p_func1_call (o))));
}

s7_pointer
opt_p_call_s (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_1 (o->sc, slot_value (q_arg1 (o).p))));
}

s7_pointer
opt_p_call_c (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_1 (o->sc, q_arg1 (o).p)));
}

bool
p_p_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_p_p_t         ppf;
  const int32_t    start= sc->pc;
  const s7_pointer arg1 = cadr (expr);
  if (is_t_integer (arg1)) {
    const s7_i_i_t iif= s7_i_i_function (s_func);
    s7_i_7i_t      i7if;
    q_arg1 (opc).i= integer (arg1);
    if (iif) {
      q_func (opc).i_i_f= iif;
      q_call (opc).fp   = opt_p_i_c;
      return_true (sc, expr);
    }
    i7if= s7_i_7i_function (s_func);
    if (i7if) {
      q_func (opc).i_7i_f= i7if;
      q_call (opc).fp    = opt_p_7i_c;
      return_true (sc, expr);
    }
  }
  if (is_t_real (arg1)) {
    const s7_d_d_t ddf= s7_d_d_function (s_func);
    s7_d_7d_t      d7df;
    q_arg1 (opc).x= real (arg1);
    if (ddf) {
      q_func (opc).d_d_f= ddf;
      q_call (opc).fp   = opt_p_d_c;
      return_true (sc, expr);
    }
    d7df= s7_d_7d_function (s_func);
    if (d7df) {
      q_func (opc).d_7d_f= d7df;
      q_call (opc).fp    = (d7df == random_d_7d) ? opt_p_7d_c_random : opt_p_7d_c;
      return_true (sc, expr);
    }
  }
  ppf= s7_p_p_function (s_func);
  if (ppf) {
    opt_info* o1;
    q_func1 (opc).p_p_f= ppf; /* TODO: func! */
    if ((ppf == symbol_to_string_p_p) && (is_optimized (expr)) && (fn_proc (expr) == g_symbol_to_string_uncopied))
      q_func1 (opc).p_p_f= symbol_to_string_uncopied_p;

    if (is_symbol (arg1)) {
      q_arg1 (opc).p= opt_simple_symbol (sc, arg1);
      if (!q_arg1 (opc).p) return_false (sc, expr);
      q_call (opc).fp=
          (ppf == abs_p_p)
              ? opt_p_p_s_abs
              : ((ppf == cdr_p_p) ? opt_p_p_s_cdr
                                  : ((ppf == iterate_p_p)
                                         ? ((is_iterator (slot_value (q_arg1 (opc).p))) ? opt_p_p_s_iterate_unchecked
                                                                                        : opt_p_p_s_iterate)
                                         : ((ppf == random_p_p) ? opt_p_p_s_random : opt_p_p_s)));
      return_true (sc, expr);
    }
    if (!is_pair (arg1)) {
      if (q_func1 (opc).p_p_f == s7_length) {
        q_arg1 (opc).p = s7_length (sc, arg1);
        q_call (opc).fp= opt_p_c;
      }
      else {
        q_arg1 (opc).p = arg1;
        q_call (opc).fp= opt_p_p_c; /* see p_pip_ssf_combinable */
      }
      return_true (sc, expr);
    }
    o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cdr (expr))) {
      if (!p_p_f_combinable (sc, opc)) {
        s7_pointer (*fp) (opt_info* o);
        if ((ppf == magnitude_p_p) && ((q_call (o1).fp == opt_p_pi_ss) || (q_call (o1).fp == opt_p_pi_sf)) &&
            (q_func (o1).p_pi_f == complex_vector_ref_p_pi)) {
          q_func (o1).p_pi_f= complex_vector_ref_p_pi_wrapped;
          q_call (opc).fp   = opt_p_z_f_magnitude;
        }
        else
          q_call (opc).fp=
              (ppf == exp_p_p)
                  ? opt_p_p_f_exp
                  : ((ppf == iterate_p_p) ? opt_p_p_f_iterate
                                          : ((ppf == string_to_number_p_p) ? opt_p_p_f_string_to_number : opt_p_p_f));
        q_func2_arg (opc).o1= o1;
        fp                  = q_call (o1).fp;
        q_func2 (opc).fp    = fp;
        if (fp == opt_p_pi_ss_fvref_direct) q_call (opc).fp= opt_p_p_fvref;
        else if (fp == opt_p_pi_ss_vref_direct) q_call (opc).fp= opt_p_p_vref;
        else if (fp == opt_p_pi_ss_ivref_direct) q_call (opc).fp= opt_p_p_ivref;
      }
      return_true (sc, expr);
    }
  }

  sc->pc= start;
  if ((is_safe_procedure (s_func)) && (c_function_is_aritable (s_func, 1))) {
    q_func (opc).call= cf_call (sc, expr, s_func, 1);
    if (is_symbol (arg1)) {
      const s7_pointer slot= opt_simple_symbol (sc, arg1);
      if (slot) {
        q_arg1 (opc).p = slot;
        q_call (opc).fp= opt_p_call_s;
        return_true (sc, expr);
      }
    }
    else {
      opt_info* o1;
      if (!is_pair (arg1)) {
        q_arg1 (opc).p = arg1;
        q_call (opc).fp= opt_p_call_c;
        return_true (sc, expr);
      }
      o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cdr (expr))) {
        q_call (opc).fp     = opt_p_call_f;
        q_func1_arg (opc).o1= o1;
        q_func1 (opc).fp    = q_call (o1).fp;
        if (q_func1 (opc).fp == opt_p_pi_ss_fvref_direct) q_func1 (opc).fp= opt_p_pi_ss_fvref_direct_wrapped;
        else if (q_func1 (opc).fp == opt_p_pi_ss_ivref_direct) q_func1 (opc).fp= opt_p_pi_ss_ivref_direct_wrapped;
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_i_s (opt_info* o) {
  return (q_func (o).p_i_f (o->sc, integer (slot_value (q_arg1 (o).p))));
} /* number_to_string_p_i expanded here doesn't gain much */

s7_pointer
opt_p_i_f (opt_info* o) {
  return (q_func (o).p_i_f (o->sc, q_i_func1_call (o)));
}

s7_pointer
opt_p_i_f_intc (opt_info* o) {
  return (integer_to_char_p_i (o->sc, q_i_func1_call (o)));
}

bool
p_i_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  s7_pointer     slot;
  const s7_p_i_t ifunc= s7_p_i_function (s_func);
  if (!ifunc) return_false (sc, expr);
  q_func (opc).p_i_f= ifunc;
  slot              = opt_integer_symbol (sc, cadr (expr));
  if (slot) {
    q_arg1 (opc).p = slot;
    q_call (opc).fp= opt_p_i_s;
    return_true (sc, expr);
  }
  if (int_optimize (sc, cdr (expr))) {
    q_call (opc).fp     = (ifunc == integer_to_char_p_i) ? opt_p_i_f_intc : opt_p_i_f;
    q_func1_arg (opc).o1= sc->opts[pstart];
    q_func1 (opc).fi    = q_call (sc->opts[pstart]).fi;
    return_true (sc, expr);
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_ii_ss (opt_info* o) {
  return (q_func (o).p_ii_f (o->sc, integer (slot_value (q_arg1 (o).p)), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_ii_fs (opt_info* o) {
  return (q_func (o).p_ii_f (o->sc, q_i_func1_call (o), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_ii_ff_divide (opt_info* o) {
  return (make_ratio_with_div_check (o->sc, o->sc->divide_symbol, q_i_func1_call (o), q_i_func2_call (o)));
}

s7_pointer
opt_p_ii_ff (opt_info* o) {
  s7_int i1= q_i_func1_call (o);
  return (q_func (o).p_ii_f (o->sc, i1, q_i_func2_call (o)));
}

bool
p_ii_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  s7_pointer      arg2_slot;
  const s7_p_ii_t ifunc= s7_p_ii_function (s_func);
  if (!ifunc) return_false (sc, expr);
  arg2_slot= opt_integer_symbol (sc, caddr (expr));
  if (arg2_slot) {
    const s7_pointer arg1_slot= opt_integer_symbol (sc, cadr (expr));
    if (arg1_slot) {
      q_arg1 (opc).p     = arg1_slot;
      q_arg2 (opc).p     = arg2_slot;
      q_func (opc).p_ii_f= ifunc;
      q_call (opc).fp    = opt_p_ii_ss;
      return_true (sc, expr);
    }
    q_func1_arg (opc).o1= sc->opts[sc->pc];
    if (int_optimize (sc, cdr (expr))) {
      q_func1 (opc).fi   = q_func1_arg (opc).q_call (o1).fi;
      q_arg2 (opc).p     = arg2_slot;
      q_func (opc).p_ii_f= ifunc;
      q_call (opc).fp    = opt_p_ii_fs;
      return_true (sc, expr);
    }
    sc->pc= pstart;
    return_false (sc, expr);
  }
  q_func1_arg (opc).o1= sc->opts[sc->pc];
  if (int_optimize (sc, cdr (expr))) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (int_optimize (sc, cddr (expr))) {
      q_func1 (opc).fi   = q_func1_arg (opc).q_call (o1).fi;
      q_func2 (opc).fi   = q_func2_arg (opc).q_call (o1).fi;
      q_func (opc).p_ii_f= ifunc;
      q_call (opc).fp    = (ifunc == divide_p_ii) ? opt_p_ii_ff_divide : opt_p_ii_ff;
      return_true (sc, expr);
    }
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_d_s (opt_info* o) {
  return (q_func (o).p_d_f (o->sc, real_to_double (o->sc, slot_value (q_arg2 (o).p), __func__)));
}

s7_pointer
opt_p_d_f (opt_info* o) {
  return (q_func (o).p_d_f (o->sc, q_d_func1_call (o)));
}

bool
p_d_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  s7_pointer     arg1_slot;
  opt_info*      o1;
  const s7_p_d_t ifunc= s7_p_d_function (s_func);
  if (!ifunc) return_false (sc, expr);
  arg1_slot= opt_float_symbol (sc, cadr (expr));
  if (arg1_slot) {
    q_arg2 (opc).p    = arg1_slot;
    q_func (opc).p_d_f= ifunc;
    q_call (opc).fp   = opt_p_d_s;
    return_true (sc, expr);
  }
  if ((is_number (cadr (expr))) && (!is_t_real (cadr (expr)))) return_false (sc, expr);
  o1= sc->opts[sc->pc];
  if (float_optimize (sc, cdr (expr))) {
    q_func (opc).p_d_f  = ifunc;
    q_call (opc).fp     = opt_p_d_f;
    q_func1_arg (opc).o1= o1;
    q_func1 (opc).fd    = q_call (o1).fd;
    return_true (sc, expr);
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_dd_sc (opt_info* o) {
  return (q_func (o).p_dd_f (o->sc, real_to_double (o->sc, slot_value (q_arg1 (o).p), __func__), q_arg2 (o).x));
}

s7_pointer
opt_p_dd_cs (opt_info* o) {
  return (q_func (o).p_dd_f (o->sc, q_arg1 (o).x, real_to_double (o->sc, slot_value (q_arg2 (o).p), __func__)));
}

s7_pointer
opt_p_dd_cc (opt_info* o) {
  return (q_func (o).p_dd_f (o->sc, q_arg1 (o).x, q_arg2 (o).x));
}

bool
p_dd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  const s7_pointer arg1= cadr (expr), arg2= caddr (expr);
  const s7_p_dd_t  ifunc= s7_p_dd_function (s_func);
  if (!ifunc) return_false (sc, expr);
  q_func (opc).p_dd_f= ifunc;
  if (is_t_real (arg2)) {
    s7_pointer arg1_slot;
    q_arg2 (opc).x= real (arg2);
    if (is_t_real (arg1)) {
      q_arg1 (opc).x = real (arg1);
      q_call (opc).fp= opt_p_dd_cc;
      return_true (sc, expr);
    }
    arg1_slot= opt_real_symbol (sc, arg1);
    if (arg1_slot) {
      q_arg1 (opc).p = arg1_slot;
      q_call (opc).fp= opt_p_dd_sc;
      return_true (sc, expr);
    }
  }
  if (is_t_real (arg1)) {
    s7_pointer arg2_slot;
    arg2_slot= opt_real_symbol (sc, arg2);
    if (arg2_slot) {
      q_arg1 (opc).x = real (arg1);
      q_arg2 (opc).p = arg2_slot;
      q_call (opc).fp= opt_p_dd_cs;
      return_true (sc, expr);
    }
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_pi_ss (opt_info* o) {
  return (q_func (o).p_pi_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_sref (opt_info* o) {
  return (string_ref_p_pi_unchecked (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_sref_direct (opt_info* o) {
  return (string_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_vref (opt_info* o) {
  return (t_vector_ref_p_pi_unchecked (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_vref_direct (opt_info* o) {
  return (t_vector_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_fvref_direct (opt_info* o) {
  return (float_vector_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_cvref_direct (opt_info* o) {
  return (complex_vector_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_ivref_direct (opt_info* o) {
  return (int_vector_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_fvref_direct_wrapped (opt_info* o) {
  return (float_vector_ref_p_pi_direct_wrapped (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_ivref_direct_wrapped (opt_info* o) {
  return (int_vector_ref_p_pi_direct_wrapped (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_ss_pref (opt_info* o) {
  return (list_ref_p_pi_unchecked (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p))));
}

s7_pointer
opt_p_pi_sc (opt_info* o) {
  return (q_func (o).p_pi_f (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).i));
}

s7_pointer
opt_p_pi_sc_pref (opt_info* o) {
  return (list_ref_p_pi_unchecked (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).i));
}

s7_pointer
opt_p_pi_sf (opt_info* o) {
  return (q_func (o).p_pi_f (o->sc, slot_value (q_arg1 (o).p), q_i_func1_call (o)));
}

s7_pointer
opt_p_pi_sf_sref (opt_info* o) {
  return (string_ref_p_pi_unchecked (o->sc, slot_value (q_arg1 (o).p), q_i_func1_call (o)));
}

s7_pointer
opt_p_pi_sf_sref_direct (opt_info* o) {
  return (string_ref_p_pi_direct (o->sc, slot_value (q_arg1 (o).p), q_i_func1_call (o)));
}

s7_pointer
opt_p_pi_fc (opt_info* o) {
  return (q_func (o).p_pi_f (o->sc, q_p_func1_call (o), q_arg2 (o).i));
}

bool
p_pi_ok (s7_scheme* sc, opt_info* opc, s7_pointer s_func, s7_pointer sig, s7_pointer expr) {
  s7_pointer      obj= NULL, arg1_slot, arg2_slot, checker= NULL;
  opt_info*       o1;
  const s7_p_pi_t func= s7_p_pi_function (s_func);
  if (!func) return_false (sc, expr);

  /* here we know cadr is a symbol */
  arg1_slot= opt_simple_symbol (sc, cadr (expr));
  if (!arg1_slot) return_false (sc, expr);
  if ((is_any_vector (slot_value (arg1_slot))) && (vector_rank (slot_value (arg1_slot)) > 1)) return_false (sc, expr);

  q_func (opc).p_pi_f= func;
  q_arg1 (opc).p     = arg1_slot;

  if (is_symbol (cadr (sig))) checker= cadr (sig);

  obj= slot_value (q_arg1 (opc).p);
  if ((s7_p_pi_unchecked_function (s_func)) && (checker)) {
    if ((is_string (obj)) || (is_pair (obj)) || (is_any_vector (obj))) {
      if (((is_string (obj)) && (checker == sc->is_string_symbol)) ||
          ((is_any_vector (obj)) && (checker == sc->is_vector_symbol)) ||
          ((is_pair (obj)) && (checker == sc->is_pair_symbol)) ||
          ((is_byte_vector (obj)) && (checker == sc->is_byte_vector_symbol)))
        q_func (opc).p_pi_f= (is_t_vector (obj)) ? t_vector_ref_p_pi_unchecked : s7_p_pi_unchecked_function (s_func);
    }
  }
  arg2_slot= opt_integer_symbol (sc, caddr (expr));
  if (arg2_slot) {
    q_arg2 (opc).p= arg2_slot;
    if ((obj) && /* this depends above on s7_p_pi_unchecked_function, but none of the typed vectors have one?? */
        (has_loop_end (arg2_slot)))
      check_unchecked (sc, obj, arg2_slot, opc, expr);
    fixup_p_pi_ss (opc);
    return_true (sc, expr);
  }
  if (is_t_integer (caddr (expr))) {
    q_arg2 (opc).i = integer (caddr (expr));
    q_call (opc).fp= (q_func (opc).p_pi_f == list_ref_p_pi_unchecked) ? opt_p_pi_sc_pref : opt_p_pi_sc;
    return_true (sc, expr);
  }
  o1= sc->opts[sc->pc];
  if (int_optimize (sc, cddr (expr))) {
    q_call (opc).fp     = (q_func (opc).p_pi_f == string_ref_p_pi_unchecked)
                              ? opt_p_pi_sf_sref
                              : ((q_func (opc).p_pi_f == string_ref_p_pi_direct) ? opt_p_pi_sf_sref_direct : opt_p_pi_sf);
    q_func1_arg (opc).o1= o1;
    q_func1 (opc).fi    = q_call (o1).fi;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_pi_fco (opt_info* o) {
  return (q_func (o).p_pi_f (o->sc, q_func1 (o).p_p_f (o->sc, slot_value (q_arg1 (o).p)), q_arg2 (o).i));
}

s7_pointer
opt_p_pp_ss (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

s7_pointer
opt_p_pp_sc (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).p));
}

s7_pointer
opt_p_pp_cs (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, q_arg1 (o).p, slot_value (q_arg2 (o).p)));
}

s7_pointer
opt_p_pp_sf (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_fs (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, q_p_func1_call (o), slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_pp_fc (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, q_p_func1_call (o), q_arg2 (o).p));
}

s7_pointer
opt_p_pp_cc (opt_info* o) {
  return (q_func (o).p_pp_f (o->sc, q_arg1 (o).p, q_arg2 (o).p));
}

s7_pointer
opt_p_pp_cc_make_list (opt_info* o) {
  return (make_list (o->sc, q_arg1 (o).i, q_arg2 (o).p));
}

s7_pointer
opt_p_pp_ss_href (opt_info* o) {
  return (s7_hash_table_ref (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

s7_pointer
opt_p_pp_sf_add (opt_info* o) {
  return (add_p_pp (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_sf_sub (opt_info* o) {
  return (subtract_p_pp (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_sf_mul (opt_info* o) {
  return (multiply_p_pp (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_sf_set_car (opt_info* o) {
  return (inline_set_car (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_sf_set_cdr (opt_info* o) {
  return (inline_set_cdr (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_sf_href (opt_info* o) {
  return (s7_hash_table_ref (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_pp_fs_vref (opt_info* o) {
  return (s7i_vector_ref_p_pp (o->sc, q_p_func1_call (o), slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_pp_fs_cons (opt_info* o) {
  return (cons (o->sc, q_p_func1_call (o), slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_pp_fs_add (opt_info* o) {
  return (add_p_pp (o->sc, q_p_func1_call (o), slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_pp_fs_sub (opt_info* o) {
  return (subtract_p_pp (o->sc, q_p_func1_call (o), slot_value (q_arg1 (o).p)));
}

s7_pointer
opt_p_pp_ss_lref (opt_info* o) {
  s7_pointer sym= slot_value (q_arg2 (o).p);
  if (is_symbol (sym))
    return (let_ref_p_pp (o->sc, slot_value (q_arg1 (o).p), (is_keyword (sym)) ? keyword_symbol (sym) : sym));
  return (let_ref (o->sc, slot_value (q_arg1 (o).p), sym));
}

s7_pointer
opt_p_pp_sf_lref (opt_info* o) {
  s7_pointer sym= q_p_func1_call (o);
  if (is_symbol (sym))
    return (let_ref_p_pp (o->sc, slot_value (q_arg1 (o).p), (is_keyword (sym)) ? keyword_symbol (sym) : sym));
  return (let_ref (o->sc, slot_value (q_arg1 (o).p), sym));
}

s7_pointer
opt_p_pp_ff (opt_info* o) {
  s7_scheme* sc= o->sc;
  s7_pointer result;
  gc_protect_2_via_stack_no_let (sc, q_p_func2_call (o), q_p_func3_call (o)); /* we do need to protect both */
  result= q_func (o).p_pp_f (sc, gc_protected1 (sc), gc_protected2 (sc));
  unstack_gc_protect (sc);
  return (result);
}

s7_pointer
opt_p_pp_ff_add_mul_mul (opt_info* o) {
  return (opt_p_pp_ff_add_mul_mul_1 (o, true));
}

s7_pointer
opt_p_pp_ff_sub_mul_mul (opt_info* o) {
  return (opt_p_pp_ff_add_mul_mul_1 (o, false));
}

s7_pointer
opt_p_unlet_ref (opt_info* o) {
  return (q_arg1 (o).p);
}

s7_pointer
opt_p_rootlet_ref (opt_info* o) {
  return (global_value (q_arg1 (o).p));
}

bool
p_pp_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  const s7_pointer arg1= cadr (expr), arg2= caddr (expr);
  const s7_p_pp_t  func= s7_p_pp_function (s_func);
  if (!func) return_false (sc, expr);
  q_func (opc).p_pp_f= func;
  if (is_symbol (arg1)) {
    s7_pointer       obj;
    const s7_pointer arg1_slot= opt_simple_symbol (sc, arg1);
    if (!arg1_slot) {
      sc->pc= pstart;
      return_false (sc, expr);
    }
    obj= slot_value (arg1_slot);
    if ((is_any_vector (obj)) && (vector_rank (obj) > 1)) {
      sc->pc= pstart;
      return_false (sc, expr);
    }
    q_arg1 (opc).p= arg1_slot;

    if ((func == hash_table_ref_p_pp) && (is_hash_table (obj))) q_func (opc).p_pp_f= s7_hash_table_ref;

    if (is_symbol (arg2)) {
      q_arg2 (opc).p= opt_simple_symbol (sc, arg2);
      if (q_arg2 (opc).p) {
        q_call (opc).fp= (func == set_car_p_pp)
                             ? opt_set_car_pp_ss
                             : (((is_hash_table (obj)) && (func == hash_table_ref_p_pp))
                                    ? opt_p_pp_ss_href
                                    : (((is_let (obj)) && (func == let_ref)) ? opt_p_pp_ss_lref : opt_p_pp_ss));

        /* if ss = s+k use slot_ref */
        if ((q_call (opc).fp == opt_p_pp_ss_lref) && (is_keyword (arg2)))
          use_slot_ref (sc, opc, obj, keyword_symbol (arg2));

        return_true (sc, expr);
      }
      sc->pc= pstart;
      return_false (sc, expr);
    }
    if ((!is_pair (arg2)) || (is_proper_quote (sc, arg2))) {
      q_arg2 (opc).p = (!is_pair (arg2)) ? arg2 : cadr (arg2);
      q_call (opc).fp= opt_p_pp_sc;
      if ((is_pair (arg2)) && (is_symbol (q_arg2 (opc).p)) && (is_let (obj)) && (q_func (opc).p_pp_f == let_ref))
        use_slot_ref (sc, opc, obj, cadr (arg2)); /* expr: (let-ref L 'a), can't be keyword here (handled above) */
      return_true (sc, expr);
    }
    if (cell_optimize (sc, cddr (expr))) {
      q_call (opc).fp=
          (func == add_p_pp)
              ? opt_p_pp_sf_add
              : ((func == subtract_p_pp)
                     ? opt_p_pp_sf_sub
                     : ((func == multiply_p_pp)
                            ? opt_p_pp_sf_mul
                            : ((func == set_car_p_pp)
                                   ? opt_p_pp_sf_set_car
                                   : ((func == set_cdr_p_pp)
                                          ? opt_p_pp_sf_set_cdr
                                          : (((is_hash_table (obj)) && (q_func (opc).p_pp_f == s7_hash_table_ref))
                                                 ? opt_p_pp_sf_href
                                                 : (((is_let (obj)) && (q_func (opc).p_pp_f == let_ref))
                                                        ? opt_p_pp_sf_lref
                                                        : opt_p_pp_sf))))));
      q_func1_arg (opc).o1= sc->opts[pstart];
      q_func1 (opc).fp    = q_call (sc->opts[pstart]).fp;
      if (q_func1 (opc).fp == opt_p_pi_ss_ivref_direct) q_func1 (opc).fp= opt_p_pi_ss_ivref_direct_wrapped;
      return_true (sc, expr);
    }
  }
  else /* cadr not a symbol */
  {
    opt_info* o1= sc->opts[sc->pc];
    if ((!is_pair (arg1)) || (is_proper_quote (sc, arg1))) {
      q_arg1 (opc).p= (!is_pair (arg1)) ? arg1 : cadr (arg1);
      if ((!is_symbol (arg2)) && ((!is_pair (arg2)) || (is_proper_quote (sc, arg2)))) {
        q_arg2 (opc).p= (!is_pair (arg2)) ? arg2 : cadr (arg2);
        if ((q_func (opc).p_pp_f == make_list_p_pp) && (is_t_integer (q_arg1 (opc).p)) &&
            (integer (q_arg1 (opc).p) >= 0) && (integer (q_arg1 (opc).p) < sc->max_list_length)) {
          q_call (opc).fp= opt_p_pp_cc_make_list;
          q_arg1 (opc).i = integer (q_arg1 (opc).p);
        }
        else q_call (opc).fp= opt_p_pp_cc;
        return_true (sc, expr);
      }
      if (is_symbol (arg2)) {
        q_arg2 (opc).p= opt_simple_symbol (sc, arg2);
        if (q_arg2 (opc).p) {
          q_call (opc).fp= opt_p_pp_cs;
          if (is_pair (slot_value (q_arg2 (opc).p))) {
            if (func == assq_p_pp) q_func (opc).p_pp_f= s7_assq;
            else if (func == memq_p_pp) q_func (opc).p_pp_f= s7_memq;
            else if ((func == member_p_pp) && (is_simple (q_arg1 (opc).p))) q_func (opc).p_pp_f= s7_memq;
            else if (func == assoc_p_pp) {
              if (is_simple (q_arg1 (opc).p)) q_func (opc).p_pp_f= s7_assq;
              else if (is_pair (car (slot_value (q_arg2 (opc).p)))) q_func (opc).p_pp_f= assoc_1;
            }
          }
          return_true (sc, expr);
        }
        sc->pc= pstart;
        return_false (sc, expr);
      }
    }

    if ((car (expr) == sc->let_ref_symbol) && (is_pair (arg1)) &&
        ((is_symbol_and_keyword (arg2)) || ((is_quoted_symbol (sc, arg2)))) &&
        ((car (arg1) == sc->unlet_symbol) || (car (arg1) == sc->rootlet_symbol) || (car (arg1) == sc->curlet_symbol)))
      return (opt_unlet_rootlet_ref (sc, opc, arg1, (is_pair (arg2)) ? cadr (arg2) : keyword_symbol (arg2), expr));

    if (cell_optimize (sc, cdr (expr))) {
      if (is_symbol (arg2)) {
        q_arg1 (opc).p= opt_simple_symbol (sc, arg2);
        if (q_arg1 (opc).p) {
          q_call (opc).fp=
              (func == add_p_pp)
                  ? opt_p_pp_fs_add
                  : ((func == subtract_p_pp)
                         ? opt_p_pp_fs_sub
                         : ((func == s7i_vector_ref_p_pp) ? opt_p_pp_fs_vref
                                                          : ((func == cons_p_pp) ? opt_p_pp_fs_cons : opt_p_pp_fs)));
          q_func1_arg (opc).o1= o1;
          q_func1 (opc).fp    = q_call (o1).fp;
          if (q_func1 (opc).fp == opt_p_p_s_random) q_func1 (opc).fp= opt_p_p_s_random_wrapped;
          return_true (sc, expr);
        }
        sc->pc= pstart;
        return_false (sc, expr);
      }
      if ((!is_pair (arg2)) || (is_proper_quote (sc, arg2))) {
        if (is_t_integer (arg2)) {
          const s7_p_pi_t ifunc= s7_p_pi_function (s_func);
          if (ifunc) {
            q_arg2 (opc).i     = integer (arg2);
            q_func (opc).p_pi_f= ifunc;
            if (!p_pi_fc_combinable (sc, opc)) {
              q_call (opc).fp     = opt_p_pi_fc;
              q_func1_arg (opc).o1= o1;
              q_func1 (opc).fp    = q_call (o1).fp;
            }
            return_true (sc, expr);
          }
        }
        q_arg2 (opc).p      = (!is_pair (arg2)) ? arg2 : cadr (arg2);
        q_call (opc).fp     = opt_p_pp_fc;
        q_func1_arg (opc).o1= o1;
        q_func1 (opc).fp    = q_call (o1).fp;
        return_true (sc, expr);
      }
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        q_func2_arg (opc).o1= o1;
        q_func2 (opc).fp    = q_call (o1).fp;
        q_func3 (opc).fp    = q_func3_arg (opc).q_call (o1).fp;
        q_call (opc).fp     = opt_p_pp_ff;
        if ((q_func3 (opc).fp == opt_p_pp_sf_mul) && (q_func2 (opc).fp == opt_p_pp_sf_mul)) {
          if (func == add_p_pp) q_call (opc).fp= opt_p_pp_ff_add_mul_mul;
          else if (func == subtract_p_pp) q_call (opc).fp= opt_p_pp_ff_sub_mul_mul;
        }
        check_opc_vector_wraps (opc);
        return_true (sc, expr);
      }
    }
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_call_ff (opt_info* o) {
  s7_pointer po2;
  s7_scheme* sc= o->sc;
  gc_protect_via_stack_no_let (sc, q_p_func1_call (o));
  po2= q_p_func2_call (o);
  po2= q_func (o).call (sc, set_plist_2 (sc, gc_protected1 (sc), po2));
  unstack_gc_protect (sc);
  return (po2);
}

s7_pointer
opt_p_call_fs (opt_info* o) {
  s7_pointer po1= q_p_func1_call (o);
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, po1, slot_value (q_arg1 (o).p))));
}

s7_pointer
opt_p_call_sf (opt_info* o) {
  s7_pointer po1= q_p_func1_call (o);
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, slot_value (q_arg1 (o).p), po1)));
}

s7_pointer
opt_p_call_fc (opt_info* o) {
  s7_pointer po1= q_p_func1_call (o);
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, po1, q_arg2 (o).p)));
}

s7_pointer
opt_p_call_cc (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, q_arg1 (o).p, q_arg2 (o).p)));
}

s7_pointer
opt_p_call_sc (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).p)));
}

s7_pointer
opt_p_call_ss (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_2 (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p))));
}

bool
p_call_pp_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  if ((is_safe_procedure (s_func)) && (c_function_is_aritable (s_func, 2))) {
    const s7_pointer arg1= cadr (expr), arg2= caddr (expr);
    q_func (opc).call= cf_call (sc, expr, s_func, 2);
    if ((is_code_constant (sc, arg1)) && (is_code_constant (sc, arg2))) {
      q_call (opc).fp= opt_p_call_cc;
      q_arg1 (opc).p = (is_pair (arg1)) ? cadr (arg1) : arg1;
      q_arg2 (opc).p = (is_pair (arg2)) ? cadr (arg2) : arg2;
      return_true (sc, expr);
    }
    if (is_symbol (arg1)) {
      q_arg1 (opc).p= s7_slot (sc, arg1); /* can be #<undefined> */
      if ((is_slot (q_arg1 (opc).p)) && (!has_methods (slot_value (q_arg1 (opc).p)))) {
        if (is_symbol (arg2)) {
          q_arg2 (opc).p= opt_simple_symbol (sc, arg2);
          if (q_arg2 (opc).p) {
            q_call (opc).fp= opt_p_call_ss;
            return_true (sc, expr);
          }
          sc->pc= pstart;
          return_false (sc, expr);
        }
        if (!is_pair (arg2)) {
          q_arg2 (opc).p = arg2;
          q_call (opc).fp= opt_p_call_sc;
          return_true (sc, expr);
        }
        if (cell_optimize (sc, cddr (expr))) {
          q_func1_arg (opc).o1= sc->opts[pstart];
          q_func1 (opc).fp    = q_func1_arg (opc).q_call (o1).fp;
          q_call (opc).fp     = opt_p_call_sf;
          return_true (sc, expr);
        }
      }
      else {
        sc->pc= pstart;
        return_false (sc, expr);
      }
    }
    q_func1_arg (opc).o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cdr (expr))) {
      q_func1 (opc).fp= q_func1_arg (opc).q_call (o1).fp;
      if (is_symbol (arg2)) {
        q_arg1 (opc).p= opt_simple_symbol (sc, arg2);
        if (q_arg1 (opc).p) {
          q_call (opc).fp= opt_p_call_fs;
          return_true (sc, expr);
        }
        sc->pc= pstart;
        return_false (sc, expr);
      }
      if ((!is_pair (arg2)) || (is_proper_quote (sc, arg2))) /* (char-ci<? (null? i) (quote . let)) t101-43.scm */
      {
        q_call (opc).fp= opt_p_call_fc;
        q_arg2 (opc).p = (is_pair (arg2)) ? cadr (arg2) : arg2;
        check_opc_vector_wraps_1 (opc);
        return_true (sc, expr);
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        q_func2 (opc).fp= q_func2_arg (opc).q_call (o1).fp;
        q_call (opc).fp = opt_p_call_ff;
        check_opc_vector_wraps_1 (opc);
        return_true (sc, expr);
      }
    }
  }
  sc->pc= pstart;
  return_false (sc, expr);
}

s7_pointer
opt_p_pip_ssf (opt_info* o) {
  return (
      q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)), q_p_func1_call (o)));
}

s7_pointer
opt_p_pip_ssf_sset (opt_info* o) {
  return (string_set_p_pip_direct (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                   q_p_func1_call (o)));
}

s7_pointer
opt_p_pip_ssf_vset (opt_info* o) {
  return (vector_set_p_pip_unchecked (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                      q_p_func1_call (o)));
}

s7_pointer
opt_p_pip_sss (opt_info* o) {
  return (q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                              slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_pip_sss_vset (opt_info* o) {
  return (vector_set_p_pip_unchecked (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                                      slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_pip_ssc (opt_info* o) {
  return (q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)), q_arg3 (o).p));
}

s7_pointer
opt_p_pip_sff (opt_info* o) {
  s7_int i1= q_i_func2_call (o);
  return (q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), i1, q_p_func3_call (o)));
}

s7_pointer
opt_p_pip_sff_lset (opt_info* o) {
  s7_int i1= q_i_func2_call (o);
  return (list_set_p_pip_unchecked (o->sc, slot_value (q_arg1 (o).p), i1, q_p_func3_call (o)));
}

s7_pointer
opt_p_pip_sso (opt_info* o) {
  return (
      q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                          q_func3 (o).p_pi_f (o->sc, slot_value (q_arg3 (o).p), integer (slot_value (q_arg4 (o).p)))));
}

s7_pointer
opt_p_pip_ssf1 (opt_info* o) {
  return (q_func (o).p_pip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                              q_func1 (o).p_p_f (o->sc, q_p_func2_call (o))));
}

bool
p_pip_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  s7_pointer       obj, arg1_slot, obj1, sig, checker= NULL, val_type;
  const s7_p_pip_t func= s7_p_pip_function (s_func);
  if (!func) return_false (sc, expr);
  sig= c_function_signature (s_func);
  if ((is_pair (sig)) && (is_pair (cdr (sig))) && (is_symbol (cadr (sig)))) checker= cadr (sig);

  /* here we know cadr is a symbol */
  arg1_slot= s7_slot (sc, cadr (expr));
  if (!is_slot (arg1_slot)) return_false (sc, expr);
  obj1= slot_value (arg1_slot);
  if ((has_methods (obj1)) || (is_immutable (obj1))) return_false (sc, expr);
  if ((is_any_vector (obj1)) && (vector_rank (obj1) > 1)) return_false (sc, expr);
  val_type            = opt_arg_type (sc, cdddr (expr));
  q_arg1 (opc).p      = arg1_slot;
  obj                 = slot_value (q_arg1 (opc).p);
  q_func (opc).p_pip_f= func;
  if ((s7_p_pip_unchecked_function (s_func)) && (checker)) {
    if ((is_t_vector (obj)) && (checker == sc->is_vector_symbol))
      q_func (opc).p_pip_f= (is_typed_vector (obj)) ? typed_vector_set_p_pip_unchecked : vector_set_p_pip_unchecked;
    else if ((is_pair (obj)) && (checker == sc->is_pair_symbol)) /* avoid dumb mismatch in val_type and sig below, #t
                                                                    integer:any? and integer? integer:any? */
      q_func (opc).p_pip_f= s7_p_pip_unchecked_function (s_func);
    else if ((val_type == cadddr (sig)) && (((is_string (obj)) && (checker == sc->is_string_symbol)) ||
                                            ((is_float_vector (obj)) && (checker == sc->is_float_vector_symbol)) ||
                                            ((is_int_vector (obj)) && (checker == sc->is_int_vector_symbol)) ||
                                            ((is_byte_vector (obj)) && (checker == sc->is_byte_vector_symbol))))
      q_func (opc).p_pip_f= s7_p_pip_unchecked_function (s_func);
  }
  if (is_symbol (caddr (expr))) {
    const int32_t    start    = sc->pc;
    const s7_pointer arg3     = cadddr (expr); /* see val_type above */
    const s7_pointer arg2_slot= opt_integer_symbol (sc, caddr (expr));
    if (arg2_slot) {
      q_arg2 (opc).p= arg2_slot;
      if (has_loop_end (arg2_slot)) switch (type (obj)) {
        case T_VECTOR:
          if (loop_end (arg2_slot) <= vector_length (obj))
            q_func (opc).p_pip_f= (is_typed_vector (obj)) ? typed_t_vector_set_p_pip_direct : t_vector_set_p_pip_direct;
          break;
        case T_BYTE_VECTOR:
          if ((val_type != sc->is_integer_symbol) && (val_type != sc->is_byte_symbol)) return_false (sc, expr);
          if (loop_end (arg2_slot) <= vector_length (obj)) q_func (opc).p_pip_f= byte_vector_set_p_pip_direct;
          break;
        case T_INT_VECTOR:
          if ((val_type != sc->is_integer_symbol) && (val_type != sc->is_byte_symbol)) return_false (sc, expr);
          if (loop_end (arg2_slot) <= vector_length (obj)) q_func (opc).p_pip_f= int_vector_set_p_pip_direct;
          break;
        case T_FLOAT_VECTOR:
          if ((val_type != sc->is_float_symbol) && (val_type != sc->is_real_symbol)) return_false (sc, expr);
          if (loop_end (arg2_slot) <= vector_length (obj)) q_func (opc).p_pip_f= float_vector_set_p_pip_direct;
          break;
        case T_COMPLEX_VECTOR:
          if ((val_type != sc->is_complex_symbol) && (val_type != sc->is_real_symbol)) return_false (sc, expr);
          if (loop_end (arg2_slot) <= vector_length (obj)) q_func (opc).p_pip_f= complex_vector_set_p_pip_direct;
          break;
        case T_STRING:
          if (loop_end (arg2_slot) <= string_length (obj)) q_func (opc).p_pip_f= string_set_p_pip_direct;
          break;
        } /* T_PAIR here would require list_length check which sort of defeats the purpose */

      if (is_symbol (arg3)) {
        s7_pointer val_slot= opt_simple_symbol (sc, arg3);
        /* for int|byte|float-vector and string need opt_arg_type check?? see val_type above, if vector-set! but have
         * int-vector sig is wrong */
        if (val_slot) {
          q_arg3 (opc).p = val_slot;
          q_call (opc).fp= (q_func (opc).p_pip_f == vector_set_p_pip_unchecked) ? opt_p_pip_sss_vset : opt_p_pip_sss;
          return_true (sc, expr);
        }
      }
      else if ((!is_pair (arg3)) || (is_proper_quote (sc, arg3))) {
        q_arg3 (opc).p = (is_pair (arg3)) ? cadr (arg3) : arg3;
        q_call (opc).fp= opt_p_pip_ssc;
        return_true (sc, expr);
      }
      if (cell_optimize (sc, cdddr (expr))) {
        if (p_pip_ssf_combinable (sc, opc, start)) return_true (sc, expr);
        q_call (opc).fp=
            (q_func (opc).p_pip_f == string_set_p_pip_direct)
                ? opt_p_pip_ssf_sset
                : ((q_func (opc).p_pip_f == vector_set_p_pip_unchecked) ? opt_p_pip_ssf_vset : opt_p_pip_ssf);
        q_func1_arg (opc).o1= sc->opts[start];
        q_func1 (opc).fp    = q_call (sc->opts[start]).fp;
        return_true (sc, expr);
      }
    }
  }
  else /* not symbol caddr */
  {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (int_optimize (sc, cddr (expr))) {
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cdddr (expr))) {
        q_call (opc).fp = (q_func (opc).p_pip_f == list_set_p_pip_unchecked) ? opt_p_pip_sff_lset : opt_p_pip_sff;
        q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
        q_func3 (opc).fp= q_func3_arg (opc).q_call (o1).fp;
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_piip_sssf (opt_info* o) {
  return (q_func (o).p_piip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                               integer (slot_value (q_arg3 (o).p)), q_p_func2_call (o)));
}

s7_pointer
opt_p_piip_sssc (opt_info* o) {
  return (q_func (o).p_piip_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                               integer (slot_value (q_arg3 (o).p)), q_arg4 (o).p));
}

s7_pointer
opt_p_piip_sfff (opt_info* o) {
  s7_int i1= q_i_func2_call (o);
  s7_int i2= q_i_func3_call (o);
  return (q_func (o).p_piip_f (o->sc, slot_value (q_arg1 (o).p), i1, i2, q_p_func1_call (o)));
}

bool
p_piip_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_p_piip_t func= s7_p_piip_function (s_func);
  if ((func) && (s_func == global_value (sc->vector_set_symbol)) && (is_symbol (cadr (expr)))) {
    s7_pointer       obj;
    const s7_pointer arg1_slot= s7_slot (sc, cadr (expr));
    if (!is_slot (arg1_slot)) return_false (sc, expr);
    obj= slot_value (arg1_slot);
    if ((has_methods (obj)) || (is_immutable (obj))) return_false (sc, expr);
    if ((is_any_vector (obj)) && /* vector_set_p_piip calls vector_setter(obj) */
        (vector_rank (obj) == 2)) {
      q_arg1 (opc).p       = arg1_slot;
      q_func (opc).p_piip_f= vector_set_p_piip;
      return (p_piip_to_sx (sc, opc, cddr (expr), cdddr (expr), cddddr (expr), obj));
    }
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_pii_sss (opt_info* o) {
  return (q_func (o).p_pii_f (o->sc, slot_value (q_arg1 (o).p), integer (slot_value (q_arg2 (o).p)),
                              integer (slot_value (q_arg3 (o).p))));
}

s7_pointer
opt_p_pii_sff (opt_info* o) {
  s7_int i1= q_i_func2_call (o);
  s7_int i2= q_i_func3_call (o);
  return (q_func (o).p_pii_f (o->sc, slot_value (q_arg1 (o).p), i1, i2));
}

bool
p_pii_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_p_pii_t func= s7_p_pii_function (s_func);
  if ((func) && (is_symbol (cadr (expr)))) {
    s7_pointer       obj;
    const s7_pointer arg1_slot= s7_slot (sc, cadr (expr));
    if (!is_slot (arg1_slot)) return_false (sc, expr);
    obj= slot_value (arg1_slot);
    if ((has_methods (obj)) || (is_immutable (obj))) return_false (sc, expr);
    if ((is_t_vector (obj)) && (vector_rank (obj) == 2)) {
      s7_pointer ind2_slot, indexp1= cddr (expr), indexp2= cdddr (expr);
      q_arg1 (opc).p      = arg1_slot;
      q_func (opc).p_pii_f= vector_ref_p_pii;
      ind2_slot           = opt_integer_symbol (sc, car (indexp2));
      if (ind2_slot) {
        s7_pointer ind1_slot;
        q_arg3 (opc).p= ind2_slot;
        ind1_slot     = opt_integer_symbol (sc, car (indexp1));
        if (ind1_slot) {
          q_arg2 (opc).p = ind1_slot;
          q_call (opc).fp= opt_p_pii_sss;
          /* normal vector rank 2 (see above) */
          if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (slot_value (q_arg1 (opc).p), 0))) &&
              (loop_end_fits (q_arg3 (opc).p, vector_dimension (slot_value (q_arg1 (opc).p), 1))))
            q_call (opc).fp= vector_ref_pii_sss_unchecked;
          return_true (sc, expr);
        }
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (int_optimize (sc, indexp1)) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, indexp2)) {
          q_call (opc).fp = opt_p_pii_sff;
          q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
          q_func3 (opc).fi= q_func3_arg (opc).q_call (o1).fi;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_ppi_psf (opt_info* o) {
  return (q_func (o).p_ppi_f (o->sc, q_arg1 (o).p, slot_value (q_arg2 (o).p), q_i_func1_call (o)));
}

s7_pointer
opt_p_ppi_psf_cpos (opt_info* o) {
  return (char_position_p_ppi (o->sc, q_arg1 (o).p, slot_value (q_arg2 (o).p), q_i_func1_call (o)));
}

bool
p_ppi_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const int32_t    start= sc->pc;
  const s7_p_ppi_t ifunc= s7_p_ppi_function (s_func);
  if (!ifunc) return_false (sc, expr);
  q_func (opc).p_ppi_f= ifunc;
  if ((is_character (cadr (expr))) && (is_symbol (caddr (expr))) && (int_optimize (sc, cdddr (expr)))) {
    const s7_pointer arg2_slot= opt_simple_symbol (sc, caddr (expr));
    if (arg2_slot) {
      q_arg1 (opc).p      = cadr (expr);
      q_arg2 (opc).p      = arg2_slot;
      q_call (opc).fp     = (ifunc == char_position_p_ppi) ? opt_p_ppi_psf_cpos : opt_p_ppi_psf;
      q_func1_arg (opc).o1= sc->opts[start];
      q_func1 (opc).fi    = q_call (sc->opts[start]).fi;
      return_true (sc, expr);
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_pointer
opt_p_ppp_ssf (opt_info* o) {
  return (q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), q_p_func1_call (o)));
}

s7_pointer
opt_p_ppp_hash_table_increment (opt_info* o) {
  return (fx_hash_table_increment_1 (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), q_arg3 (o).p));
}

s7_pointer
opt_p_ppp_sfs (opt_info* o) {
  return (q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), q_p_func1_call (o), slot_value (q_arg2 (o).p)));
}

s7_pointer
opt_p_ppp_scs (opt_info* o) {
  return (q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).p, slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_ppp_sss (opt_info* o) {
  return (q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_ppp_sss_mul (opt_info* o) {
  return (multiply_p_ppp (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_ppp_sss_hset (opt_info* o) {
  return (s7_hash_table_set (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), slot_value (q_arg3 (o).p)));
}

s7_pointer
opt_p_ppp_ssc (opt_info* o) {
  return (q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), q_arg3 (o).p));
}

s7_pointer
opt_p_ppp_sff (opt_info* o) {
  s7_pointer result;
  s7_scheme* sc= o->sc;
  gc_protect_2_via_stack_no_let (sc, T_Ext (q_p_func2_call (o)), T_Ext (q_p_func3_call (o)));
  result= q_func (o).p_ppp_f (o->sc, slot_value (q_arg1 (o).p), gc_protected1 (sc), gc_protected2 (sc));
  unstack_gc_protect (sc);
  return (result);
}

s7_pointer
opt_p_ppp_fff (opt_info* o) {
  s7_pointer result;
  s7_scheme* sc= o->sc;
  gc_protect_2_via_stack_no_let (sc, T_Ext (q_p_func2_call (o)), T_Ext (q_p_func3_call (o)));
  result= q_func (o).p_ppp_f (sc, gc_protected1 (sc), gc_protected2 (sc), q_p_func1_call (o));
  unstack_gc_protect (sc);
  return (result);
}

s7_pointer
opt_p_ppc_slot_set (opt_info* o) {
  slot_set_value (q_arg2 (o).p, q_arg3 (o).p);
  return (q_arg3 (o).p);
}

s7_pointer
opt_p_pps_slot_set (opt_info* o) {
  slot_set_value (q_arg2 (o).p, slot_value (q_arg3 (o).p));
  return (slot_value (q_arg3 (o).p));
}

s7_pointer
opt_p_ppf_slot_set (opt_info* o) {
  slot_set_value (q_arg2 (o).p, q_p_func1_call (o));
  return (slot_value (q_arg2 (o).p));
}

bool
p_ppp_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const s7_pointer arg1 = cadr (expr);
  const s7_pointer arg2 = caddr (expr);
  const s7_pointer arg3 = cadddr (expr);
  const int32_t    start= sc->pc;
  const s7_p_ppp_t func = s7_p_ppp_function (s_func);
  if (!func) return_false (sc, expr);
  q_func (opc).p_ppp_f= func;
  if (is_symbol (arg1)) {
    s7_pointer obj;
    opt_info*  o1;
    s7_pointer arg1_slot= s7_slot (sc, arg1);
    if ((!is_slot (arg1_slot)) || (has_methods (slot_value (arg1_slot)))) return_false (sc, expr);

    obj= slot_value (arg1_slot);
    if ((is_any_vector (obj)) && (vector_rank (obj) > 1)) return_false (sc, expr);

    if (is_target_or_its_alias (car (expr), s_func, sc->hash_table_set_symbol)) {
      if ((!is_hash_table (obj)) || (is_immutable_hash_table (obj))) return_false (sc, expr);
    }
    else if ((is_target_or_its_alias (car (expr), s_func, sc->let_set_symbol)) &&
             ((!is_let (obj)) || (is_immutable (obj))))
      return_false (sc, expr);

    q_arg1 (opc).p= arg1_slot;

    if ((func == hash_table_set_p_ppp) && (is_hash_table (obj))) q_func (opc).p_ppp_f= s7_hash_table_set;

    if (is_symbol (arg2)) {
      s7_pointer arg2_slot;
      if ((is_keyword (arg2)) && (is_symbol (arg3)) && (is_let (obj)) && (q_func (opc).p_ppp_f == let_set_2)) {
        s7_pointer val_slot= opt_simple_symbol (sc, arg3);
        if ((val_slot) && (use_pps_slot_set (sc, opc, obj, keyword_symbol (arg2), val_slot))) return_true (sc, expr);
      }
      arg2_slot= opt_simple_symbol (sc, arg2);
      if (arg2_slot) {
        const s7_pointer arg2_val= slot_value (arg2_slot);
        q_arg2 (opc).p           = arg2_slot;
        if (is_symbol (arg3)) {
          s7_pointer arg3_slot;
          arg3_slot= opt_simple_symbol (sc, arg3);
          if (arg3_slot) {
            s7_p_ppp_t func1= q_func (opc).p_ppp_f;
            q_arg3 (opc).p  = arg3_slot; /* some other caller depends on this? op_simple_do_1[86577]: not a slot */
            q_call (opc).fp = (func1 == multiply_p_ppp)
                                  ? opt_p_ppp_sss_mul
                                  : ((func1 == s7_hash_table_set) ? opt_p_ppp_sss_hset : opt_p_ppp_sss);
            return_true (sc, expr);
          }
        }
        else if ((!is_pair (arg3)) || (is_proper_quote (sc, arg3))) {
          q_arg3 (opc).p = (is_pair (arg3)) ? cadr (arg3) : arg3;
          q_call (opc).fp= opt_p_ppp_ssc;
          if ((is_let (obj)) && (q_func (opc).p_ppp_f == let_set_2) && (is_symbol (arg2_val))) /* (let-set! L3 :x 0) */
            use_ppc_slot_set (sc, opc, obj, (is_keyword (arg2_val)) ? keyword_symbol (arg2_val) : arg2_val,
                              q_arg3 (opc).p);
          return_true (sc, expr);
        }
        if (optimize_op (expr) == HOP_HASH_TABLE_INCREMENT) {
          q_call (opc).fp= opt_p_ppp_hash_table_increment;
          q_arg3 (opc).p = expr;
          return_true (sc, expr);
        }
        if (cell_optimize (sc, cdddr (expr))) {
          q_func1_arg (opc).o1= sc->opts[start];
          q_func1 (opc).fp    = q_func1_arg (opc).q_call (o1).fp;
          q_call (opc).fp     = opt_p_ppp_ssf;
          if ((is_let (obj)) && (is_symbol_and_keyword (arg2_val)) &&
              (q_func (opc).p_ppp_f == let_set_2)) /* (let-set! L3 :x (+ (L3 'x) 1)) */
            use_ppf_slot_set (sc, opc, obj, keyword_symbol (arg2_val));

          if ((sc->do_body_p == expr) && (is_complex_vector (obj)) && (is_pair (arg3)) &&
              (car (arg3) == sc->complex_symbol) && (car (expr) == sc->complex_vector_set_symbol)) {
            if (q_func1_arg (opc).q_func (o1).p_pp_f == complex_p_pp) /* same as below but (complex d d)?? d float */
              q_func1_arg (opc).q_func (o1).p_pp_f= complex_p_pp_wrapped;
            else if (q_func1_arg (opc).q_func (o1).p_dd_f ==
                     complex_p_dd) /* same below but (complex d 1.0), d float stepper */
              q_func1_arg (opc).q_func (o1).p_dd_f= complex_p_dd_wrapped;
            else if (q_func1_arg (opc).q_func (o1).p_ii_f ==
                     complex_p_ii) /* (complex-vector-set! cv1 i (complex i i)) */
              q_func1_arg (opc).q_func (o1).p_ii_f= complex_p_ii_wrapped;
          }
          return_true (sc, expr);
        }
        sc->pc= start;
      }
    }
    if ((is_proper_quote (sc, arg2)) && (is_symbol (arg3))) {
      const s7_pointer val_slot= opt_simple_symbol (sc, arg3);
      if (val_slot) {
        q_arg2 (opc).p = cadr (arg2);
        q_arg3 (opc).p = val_slot;
        q_call (opc).fp= opt_p_ppp_scs;
        if ((is_let (obj)) && (q_func (opc).p_ppp_f == let_set_2) && (is_symbol (cadr (arg2))))
          use_pps_slot_set (sc, opc, obj, cadr (arg2), val_slot);
        return_true (sc, expr);
      }
    }
    o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cddr (expr))) {
      opt_info* o2= sc->opts[sc->pc];
      if (is_symbol (arg3)) {
        const s7_pointer val_slot= opt_simple_symbol (sc, arg3);
        if (val_slot) {
          q_arg2 (opc).p      = val_slot;
          q_call (opc).fp     = opt_p_ppp_sfs; /* hset case goes through the case below */
          q_func1_arg (opc).o1= o1;
          q_func1 (opc).fp    = q_call (o1).fp;
          return_true (sc, expr);
        }
      }
      if ((!is_pair (arg3)) && (is_let (obj)) && (is_quoted_symbol (sc, arg2)) &&
          (q_func (opc).p_ppp_f == let_set_2) && /* (let-set! L3 'x 0) */
          (use_ppc_slot_set (sc, opc, obj, cadr (arg2), arg3)))
        return_true (sc, expr);

      if (cell_optimize (sc, cdddr (expr))) {
        if ((is_let (obj)) && (is_quoted_symbol (sc, arg2)) &&
            (q_func (opc).p_ppp_f == let_set_2) && /* (let-set! L3 'x (+ (L3 'x) 1)) */
            (use_ppf_slot_set (sc, opc, obj, cadr (arg2)))) {
          q_func1_arg (opc).o1= o2;
          q_func1 (opc).fp    = q_func1_arg (opc).q_call (o1).fp;
          return_true (sc, expr);
        }
        q_call (opc).fp     = opt_p_ppp_sff;
        q_func2_arg (opc).o1= o1;
        q_func2 (opc).fp    = q_call (o1).fp;
        q_func3_arg (opc).o1= o2;
        q_func3 (opc).fp    = q_call (o2).fp;
        return_true (sc, expr);
      }
    }
  }
  else /* arg1 not symbol */
  {
    q_func2_arg (opc).o1= sc->opts[start];
    if (cell_optimize (sc, cdr (expr))) {
      q_func3_arg (opc).o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        q_func1_arg (opc).o1= sc->opts[sc->pc];
        if (cell_optimize (sc, cdddr (expr))) {
          q_call (opc).fp = opt_p_ppp_fff;
          q_func2 (opc).fp= q_func2_arg (opc).q_call (o1).fp;
          q_func3 (opc).fp= q_func3_arg (opc).q_call (o1).fp;
          q_func1 (opc).fp= q_func1_arg (opc).q_call (o1).fp;
          if ((q_func (opc).p_ppp_f == list_p_ppp) && (q_func1 (opc).fp == opt_p_c) && (q_func3 (opc).fp == opt_p_c) &&
              (q_func2 (opc).fp == opt_p_c)) {
            q_call (opc).fp= opt_list_3c;
            q_arg1 (opc).p = q_func2_arg (opc).q_arg1 (o1).p;
            q_arg2 (opc).p = q_func3_arg (opc).q_arg1 (o1).p;
            q_arg3 (opc).p = q_func1_arg (opc).q_arg1 (o1).p;
          }
          return_true (sc, expr);
        }
      }
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_pointer
opt_p_call_sss (opt_info* o) {
  return (q_func (o).call (
      o->sc, set_plist_3 (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), slot_value (q_arg3 (o).p))));
}

s7_pointer
opt_p_call_ccs (opt_info* o) {
  return (q_func (o).call (o->sc, set_plist_3 (o->sc, q_arg1 (o).p, q_arg2 (o).p, slot_value (q_arg3 (o).p))));
}

s7_pointer
opt_p_call_scs (opt_info* o) {
  return (
      q_func (o).call (o->sc, set_plist_3 (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).p, slot_value (q_arg3 (o).p))));
}

s7_pointer
opt_p_call_css (opt_info* o) {
  return (
      q_func (o).call (o->sc, set_plist_3 (o->sc, q_arg1 (o).p, slot_value (q_arg2 (o).p), slot_value (q_arg3 (o).p))));
}

s7_pointer
opt_p_call_ssf (opt_info* o) {
  return (q_func (o).call (
      o->sc, set_plist_3 (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p), q_p_func1_call (o))));
}

s7_pointer
opt_p_call_ppp (opt_info* o) {
  s7_pointer result;
  s7_scheme* sc= o->sc;
  gc_protect_2_via_stack_no_let (sc, q_p_func1_call (o), q_p_func3_call (o));
  result= q_p_func2_call (o); /* not combinable into next */
  result= q_func (o).call (sc, set_plist_3 (sc, gc_protected1 (sc), gc_protected2 (sc), result));
  if (stack_top_op (sc) == OP_GC_PROTECT) unstack_gc_protect (sc);
  return (result);
}

bool
p_call_ppp_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr) {
  const int32_t start= sc->pc;
  if ((is_safe_procedure (s_func)) && (c_function_is_aritable (s_func, 3)) &&
      (s_func != global_value (sc->hash_table_ref_symbol)) && (s_func != global_value (sc->list_ref_symbol))) {
    const s7_pointer arg1= cadr (expr), arg2= caddr (expr), arg3= cadddr (expr);
    opt_info*        o1= sc->opts[sc->pc];

    if (!is_pair (arg1)) {
      if (is_normal_symbol (arg1)) {
        const s7_pointer arg1_slot= opt_simple_symbol (sc, arg1);
        if (arg1_slot) {
          q_arg1 (opc).p= arg1_slot;
          if ((s_func == global_value (sc->vector_ref_symbol)) && (is_t_vector (slot_value (arg1_slot))) &&
              (vector_rank (slot_value (arg1_slot)) != 2))
            return_false (sc, expr);
          /* arg1 ok as symbol */
          if ((is_code_constant (sc, arg2)) && (is_normal_symbol (arg3))) {
            const s7_pointer val_slot= opt_simple_symbol (sc, arg3);
            if (val_slot) {
              q_arg2 (opc).p   = arg2;
              q_arg3 (opc).p   = val_slot;
              q_func (opc).call= cf_call (sc, expr, s_func, 3);
              if ((sc->do_body_p == expr) && (arg1 == sc->F) && (car (expr) == sc->format_symbol))
                q_func (opc).call= g_format_nr;
              q_call (opc).fp= opt_p_call_scs;
              return_true (sc, expr);
            }
          }
        }
        else return_false (sc, expr); /* no need for sc->pc = start here, I think */
      }
      else {
        if ((is_code_constant (sc, arg1)) && (is_code_constant (sc, arg2)) && (is_normal_symbol (arg3))) {
          const s7_pointer val_slot= opt_simple_symbol (sc, arg3);
          if (val_slot) {
            q_arg1 (opc).p   = arg1;
            q_arg2 (opc).p   = (is_pair (arg2)) ? cadr (arg2) : arg2;
            q_arg3 (opc).p   = val_slot;
            q_func (opc).call= cf_call (sc, expr, s_func, 3);
            if ((sc->do_body_p == expr) && (arg1 == sc->F) && (car (expr) == sc->format_symbol))
              q_func (opc).call= g_format_nr;
            q_call (opc).fp= opt_p_call_ccs;
            return_true (sc, expr);
          }
        }
        q_arg1 (opc).p= arg1;
        if (s_func == global_value (sc->vector_ref_symbol)) return_false (sc, expr);
      }
      if (is_normal_symbol (arg2)) {
        const s7_pointer arg2_slot= opt_simple_symbol (sc, arg2);
        if (arg2_slot) {
          q_arg2 (opc).p= arg2_slot;
          if (is_normal_symbol (arg3)) {
            const s7_pointer arg3_slot= opt_simple_symbol (sc, arg3);
            if (arg3_slot) {
              q_arg3 (opc).p   = arg3_slot;
              q_func (opc).call= cf_call (sc, expr, s_func, 3);
              q_call (opc).fp  = (is_slot (q_arg1 (opc).p)) ? opt_p_call_sss : opt_p_call_css;
              return_true (sc, expr);
            }
          }
          else if (is_slot (q_arg1 (opc).p)) {
            const int32_t start1= sc->pc;
            if ((cf_call (sc, expr, s_func, 3) == g_substring_uncopied) &&
                (is_t_integer (slot_value (q_arg2 (opc).p))) && (is_string (slot_value (q_arg1 (opc).p))) &&
                (int_optimize (sc, cdddr (expr)))) {
              q_call (opc).fp     = opt_p_substring_uncopied_ssf;
              q_func1_arg (opc).o1= o1;
              q_func1 (opc).fi    = q_call (o1).fi;
              return_true (sc, expr);
            }
            sc->pc= start1;
            if (cell_optimize (sc, cdddr (expr))) {
              q_func (opc).call   = cf_call (sc, expr, s_func, 3);
              q_call (opc).fp     = opt_p_call_ssf;
              q_func1_arg (opc).o1= o1;
              q_func1 (opc).fp    = q_call (o1).fp;
              return_true (sc, expr);
            }
          }
        }
      }
    }
    if (s_func == global_value (sc->vector_ref_symbol)) return_false (sc, expr);
    if (cell_optimize (sc, cdr (expr))) {
      opt_info* o2= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        opt_info* o3= sc->opts[sc->pc];
        if (cell_optimize (sc, cdddr (expr))) {
          q_func (opc).call   = cf_call (sc, expr, s_func, 3);
          q_call (opc).fp     = opt_p_call_ppp;
          q_func1_arg (opc).o1= o1;
          q_func1 (opc).fp    = q_call (o1).fp;
          q_func3_arg (opc).o1= o2;
          q_func3 (opc).fp    = q_call (o2).fp;
          q_func2_arg (opc).o1= o3;
          q_func2 (opc).fp    = q_call (o3).fp;
          return_true (sc, expr);
        }
      }
    }
  }
  sc->pc= start;
  return_false (sc, expr);
}

s7_pointer
opt_p_call_any (opt_info* o) {
  s7_scheme* sc = o->sc;
  s7_pointer val= safe_list_if_possible (sc, q_arg1 (o).i);
  s7_pointer arg= val;
  if (in_heap (val)) gc_protect_via_stack_no_let (sc, val);
  for (s7_int i= 0; i < q_arg1 (o).i; i++, arg= cdr (arg)) {
    opt_info* o1= q_p_call_arg (o, i + p_call_o1).o1;
    set_car (arg, q_call (o1).fp (o1));
  }
  arg= q_p_call_f (o).call (sc, val);
  if (in_heap (val)) unstack_gc_protect (sc);
  else clear_safe_list_in_use (sc, val);
  return (arg);
}

s7_pointer
opt_p_call_4g (opt_info* o) {
  s7_scheme* sc= o->sc;
  opt_info*  o1= q_p_call_arg (o, 0 + p_call_o1).o1;
  opt_info*  o2= q_p_call_arg (o, 1 + p_call_o1).o1;
  opt_info*  o3= q_p_call_arg (o, 2 + p_call_o1).o1;
  opt_info*  o4= q_p_call_arg (o, 3 + p_call_o1).o1;
  return (q_p_call_f (o).call (
      o->sc, set_plist_4 (sc, q_call (o1).fp (o1), q_call (o2).fp (o2), q_call (o3).fp (o3), q_call (o4).fp (o4))));
}

bool
p_call_any_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t len) {
  if ((len < (num_vunions - p_call_o1)) && (is_safe_procedure (s_func)) && (c_function_is_aritable (s_func, len - 1))) {
    bool       safe= true;
    s7_pointer p   = cdr (
        expr); /* (vector-set! v k i 2) gets here, as does (float-vector-set! v k i n (+ 0.0 i3 k3 n)) from tvect */
    q_arg1 (opc).i= (len - 1); /*   also ccff in cb.scm I think */
    for (int32_t pctr= p_call_o1; is_pair (p); pctr++, p= cdr (p)) {
      q_p_call_arg (opc, pctr).o1= sc->opts[sc->pc];
      if (!cell_optimize (sc, p)) break;
      if (is_pair (car (p))) safe= false;
    }
    if (is_null (p)) {
      q_call (opc).fp      = ((len == 5) && (safe)) ? opt_p_call_4g : opt_p_call_any;
      q_p_call_f (opc).call= cf_call (sc, expr, s_func, len - 1);
      return_true (sc, expr);
    }
  }
  return_false (sc, expr);
}

s7_pointer
opt_p_fx_any (opt_info* o) {
  return (q_func (o).call (o->sc, q_arg1 (o).p));
}

bool
p_fx_any_ok (s7_scheme* sc, opt_info* opc, s7_pointer expr) {
  s7_function func= ((is_pair (car (expr))) && (has_fx (car (expr)))) ? fx_proc (car (expr)) : NULL;
#if 0
  /* this is slower! -- fx choices are pessimal here */
  if ((!func) && (is_fxable(sc, car(expr)))) {fx_annotate_arg(sc, expr, sc->curlet); if (has_fx(expr)) func = fx_proc(expr);}
#endif
  if (!func) return_false (sc, expr);
  q_call (opc).fp  = opt_p_fx_any;
  q_func (opc).call= func;
  q_arg1 (opc).p   = car (expr);
  return_true (sc, expr);
}

bool
p_implicit_ok (s7_scheme* sc, s7_pointer s_slot, s7_pointer expr, int32_t len) {
  const s7_pointer obj = slot_value (s_slot);
  const s7_pointer arg1= (len > 1) ? cadr (expr) : sc->F;
  opt_info*        opc;
  int32_t          start;

  if ((!is_simple_sequence (obj)) || (len < 2)) /* was is_sequence? */
    return_false (sc, expr);

  opc           = alloc_opt_info (sc);
  q_arg1 (opc).p= s_slot;
  start         = sc->pc;
  if (len == 2) {
    switch (type (obj)) {
    case T_PAIR:
      q_func (opc).p_pi_f= list_ref_p_pi_unchecked;
      break;
    case T_HASH_TABLE:
      q_func (opc).p_pp_f= s7_hash_table_ref;
      break;
    case T_LET:
      q_func (opc).p_pp_f= let_ref;
      break;
    case T_STRING:
      q_func (opc).p_pi_f= string_ref_p_pi_unchecked;
      break;
    case T_C_OBJECT:
      return_false (sc, expr); /* no pi_ref because ref assumes pp */

    case T_VECTOR:
      if (vector_rank (obj) != 1) return_false (sc, expr);
      q_func (opc).p_pi_f= t_vector_ref_p_pi_unchecked;
      break;

    case T_BYTE_VECTOR:
    case T_INT_VECTOR:
    case T_FLOAT_VECTOR:
    case T_COMPLEX_VECTOR:
      if (vector_rank (obj) != 1) return_false (sc, expr);
      q_func (opc).p_pi_f= vector_ref_p_pi_unchecked;
      break;

    default:
      return_false (sc, expr);
    }
    /* now v3.p_pi|pp.f is set */
    if (is_symbol (arg1)) {
      const s7_pointer arg1_slot= s7_slot (sc, arg1); /* not the desired slot if let+keyword, see below */
      if (is_slot (arg1_slot)) {
        q_arg2 (opc).p= arg1_slot;
        if ((!is_hash_table (obj)) && /* these because opt_int below */
            (!is_let (obj))) {
          if (!is_t_integer (slot_value (arg1_slot)))
            return_false (sc, expr);    /* I think this reflects that a non-int index is an error for list-ref et al */
          q_call (opc).fp= opt_p_pi_ss; /* TODO: this now uses 1/2 not 2/1 */
          if (has_loop_end (q_arg2 (opc).p)) check_unchecked (sc, obj, q_arg2 (opc).p, opc, NULL);
          fixup_p_pi_ss (opc);
          return_true (sc, expr);
        }
        q_call (opc).fp= ((is_hash_table (obj)) && (q_func (opc).p_pp_f == s7_hash_table_ref))
                             ? opt_p_pp_ss_href
                             : (((is_let (obj)) && (q_func (opc).p_pp_f == let_ref)) ? opt_p_pp_ss_lref : opt_p_pp_ss);
        if ((q_call (opc).fp == opt_p_pp_ss_lref) && (is_keyword (arg1)))
          use_slot_ref (sc, opc, obj, keyword_symbol (arg1)); /* if keyword, slot is: (L3 :x) -> #<slot: :x :x> */
        return_true (sc, expr);
      }
    }
    else /* arg1 not a symbol */
    {
      if ((!is_hash_table (obj)) && (!is_let (obj))) {
        opt_info* o1;
        if (is_t_integer (arg1)) {
          q_arg2 (opc).i = integer (arg1);
          q_call (opc).fp= opt_p_pi_sc;
          return_true (sc, expr);
        }
        o1= sc->opts[sc->pc];
        if (!int_optimize (sc, cdr (expr))) return_false (sc, expr);
        q_call (opc).fp     = opt_p_pi_sf;
        q_func1_arg (opc).o1= o1;
        q_func1 (opc).fi    = q_call (o1).fi;
        return_true (sc, expr);
      }
      if ((!is_pair (arg1)) || (is_proper_quote (sc, arg1))) {
        q_arg2 (opc).p = (!is_pair (arg1)) ? arg1 : cadr (arg1);
        q_call (opc).fp= opt_p_pp_sc;
        if ((is_pair (arg1)) && (is_symbol (q_arg2 (opc).p)) && (is_let (obj)) && (q_func (opc).p_pp_f == let_ref))
          use_slot_ref (sc, opc, obj, cadr (arg1));
        return_true (sc, expr);
      }
      if (cell_optimize (sc, cdr (expr))) { /* need both type check and func check! (hash-table-ref or 123) */
        q_call (opc).fp     = ((is_hash_table (obj)) && (q_func (opc).p_pp_f == s7_hash_table_ref))
                                  ? opt_p_pp_sf_href
                                  : (((is_let (obj)) && (q_func (opc).p_pp_f == let_ref)) ? opt_p_pp_sf_lref : opt_p_pp_sf);
        q_func1_arg (opc).o1= sc->opts[start];
        q_func1 (opc).fp    = q_call (sc->opts[start]).fp;
        return_true (sc, expr);
      }
    }
  }      /* len==2 */
  else { /* len > 2 */
    if ((is_t_vector (obj)) && (len == 3) && (vector_rank (obj) == 2)) {
      const s7_pointer arg2_slot= opt_integer_symbol (sc, caddr (expr));
      if (arg2_slot) {
        s7_pointer arg1_slot;
        q_arg3 (opc).p= arg2_slot;
        arg1_slot     = opt_integer_symbol (sc, arg1);
        if (arg1_slot) {
          q_arg2 (opc).p      = arg1_slot;
          q_func (opc).p_pii_f= vector_ref_p_pii;
          q_call (opc).fp     = opt_p_pii_sss;
          if ((loop_end_fits (q_arg2 (opc).p, vector_dimension (obj, 0))) &&
              (loop_end_fits (q_arg3 (opc).p, vector_dimension (obj, 1))))
            q_call (opc).fp= vector_ref_pii_sss_unchecked;
          return_true (sc, expr);
        }
      }
      q_func2_arg (opc).o1= sc->opts[sc->pc];
      if (int_optimize (sc, cdr (expr))) {
        q_func3_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, cddr (expr))) {
          q_call (opc).fp     = opt_p_pii_sff;
          q_func2 (opc).fi    = q_func2_arg (opc).q_call (o1).fi;
          q_func3 (opc).fi    = q_func3_arg (opc).q_call (o1).fi;
          q_func (opc).p_pii_f= vector_ref_p_pii_direct;
          return_true (sc, expr);
        }
      }
      sc->pc= start;
    }

#define P_IMPLICIT_CALL_O1 4
    if (len < (num_vunions - P_IMPLICIT_CALL_O1)) /* mimic p_call_any_ok */
    {
      s7_pointer p  = expr;
      q_arg1 (opc).i= len;
      for (int32_t pctr= (P_IMPLICIT_CALL_O1 - 1); is_pair (p); pctr++, p= cdr (p)) {
        q_p_call_arg (opc, pctr).o1= sc->opts[sc->pc];
        if (!cell_optimize (sc, p)) break;
      }
      if (is_null (p)) {
        /* here we know the vector rank/type, probably can handle the new value type, and maybe indices/dimensions,
         *   so at least forgo the vec type/rank + immutable checks, the *_set cases are from p_call_any_ok called in
         * cell_optimize, but this is called very rarely mainly because hi-rank implicit refs are rare, and
         * check_type_uncertainty is unhappy if there are multiple sets of a var. hash-tables, lets, lists, and vectors
         * with extra (implicit) args can't be handled because we have no way to tell what the implicit call will do,
         * and in the opt_* context, everything must be "safe" (i.e. no defines or hidden multiple-values, etc).
         */
        if ((!is_any_vector (obj)) || (vector_rank (obj) != (len - 1)))
          return_false (sc, expr); /* (* i (P2 1 1)) in timp.scm where P2 is a list */
        q_call (opc).fp= opt_p_call_any;
        switch (type (obj)) /* string can't happen here (no multidimensional strings), for pair/hash/let see above */
        {
        case T_INT_VECTOR:
          q_p_call_f (opc).call= g_int_vector_ref;
          break;
        case T_BYTE_VECTOR:
          q_p_call_f (opc).call= g_byte_vector_ref;
          break;
        case T_FLOAT_VECTOR:
          q_p_call_f (opc).call= g_float_vector_ref;
          break;
        case T_COMPLEX_VECTOR:
          q_p_call_f (opc).call= g_complex_vector_ref;
          break;
        case T_VECTOR:
          q_p_call_f (opc).call= g_vector_ref;
          break;
        default:
          return_false (sc, expr);
        }
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_cell_quote (s7_scheme* sc, s7_pointer expr) {
  opt_info* opc;
  if (!is_null (cddr (expr))) return_false (sc, expr);
  opc            = alloc_opt_info (sc);
  q_arg1 (opc).p = cadr (expr);
  q_call (opc).fp= opt_p_c;
  return_true (sc, expr);
}

s7_pointer
opt_set_p_p_f (opt_info* o) {
  s7_pointer val= q_p_func1_call (o);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_p_f_with_setter (opt_info* o) {
  s7_pointer val= q_p_func1_call (o);
  call_c_function_setter (o->sc, slot_setter (q_arg1 (o).p), slot_symbol (q_arg1 (o).p), val);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_i_s (opt_info* o) {
  s7_pointer val= slot_value (q_arg2 (o).p);
  if (is_mutable_integer (val)) val= make_integer (o->sc, integer (val));
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_i_f (opt_info* o) {
  s7_pointer val= make_integer (o->sc, q_i_func1_call (o));
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_d_s (opt_info* o) {
  s7_pointer val= slot_value (q_arg2 (o).p);
  if (is_mutable_number (val)) val= make_real (o->sc, real (val));
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_d_f (opt_info* o) {
  s7_pointer val= make_real (o->sc, q_d_func1_call (o));
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_d_f_sf_add (opt_info* o) {
  s7_pointer val= make_real (o->sc, opt_d_dd_sf_add (q_func1_arg (o).o1));
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_d_fm_sf_add (opt_info* o) {
  s7_double x1= opt_d_dd_sf_add (q_func1_arg (o).o1);
  check_mutability (o->sc, o, __func__, __LINE__);
  set_real (slot_value (q_arg1 (o).p), x1);
  return (slot_value (q_arg1 (o).p));
}

s7_pointer
opt_set_p_d_f_mm_add (opt_info* o) /* see set_p_d_f_combinable below, tfft for both */
{
  s7_double x1= float_vector_ref_d_7pi (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p))) *
                real (slot_value (q_arg1 (o).p));
  s7_double x2=
      float_vector_ref_d_7pi (o->sc, slot_value (q_func2_arg (o).p), integer (slot_value (q_func3_arg (o).p))) *
      real (slot_value (q_arg4 (o).p));
  slot_set_value (q_arg1 (o).p, make_real (o->sc, x1 + x2));
  return (slot_value (q_arg1 (o).p));
}

s7_pointer
opt_set_p_d_f_mm_subtract (opt_info* o) {
  s7_double x1= float_vector_ref_d_7pi (o->sc, slot_value (q_arg2 (o).p), integer (slot_value (q_arg3 (o).p))) *
                real (slot_value (q_arg1 (o).p));
  s7_double x2=
      float_vector_ref_d_7pi (o->sc, slot_value (q_func2_arg (o).p), integer (slot_value (q_func3_arg (o).p))) *
      real (slot_value (q_arg4 (o).p));
  slot_set_value (q_arg1 (o).p, make_real (o->sc, x1 - x2));
  return (slot_value (q_arg1 (o).p));
}

s7_pointer
opt_set_p_c (opt_info* o) {
  slot_set_value (q_arg1 (o).p, q_arg2 (o).p);
  return (q_arg2 (o).p);
}

s7_pointer
opt_set_p_i_fo (opt_info* o) {
  s7_int     i  = q_func (o).i_ii_f (integer (slot_value (q_arg2 (o).p)), integer (slot_value (q_arg3 (o).p)));
  s7_pointer val= make_integer (o->sc, i);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_i_fo_add (opt_info* o) {
  s7_int     i  = integer (slot_value (q_arg2 (o).p)) + integer (slot_value (q_arg3 (o).p));
  s7_pointer val= make_integer (o->sc, i);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_i_fo1 (opt_info* o) {
  s7_int     i  = q_func (o).i_ii_f (integer (slot_value (q_arg2 (o).p)), q_arg3 (o).i);
  s7_pointer val= make_integer (o->sc, i);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

s7_pointer
opt_set_p_i_fo1_add (opt_info* o) {
  s7_int     i  = integer (slot_value (q_arg2 (o).p)) + q_arg3 (o).i;
  s7_pointer val= make_integer (o->sc, i);
  slot_set_value (q_arg1 (o).p, val);
  return (val);
}

bool
opt_cell_set (s7_scheme* sc, s7_pointer expr) /* len == 3 here (p_syntax_ok) */
{
  opt_info*        opc   = alloc_opt_info (sc);
  const s7_pointer target= cadr (expr);
  const s7_pointer value = caddr (expr);
  if (OPT_PRINT)
    fprintf (stderr, "     opt_cell_set[%d]: %s, target: %s\n", __LINE__, display (expr), display (target));
  if (is_symbol (target)) {
    s7_pointer settee;
    if ((is_constant_symbol (sc, target)) ||
        ((is_slot (global_slot (target))) && (slot_has_setter (global_slot (target)))))
      return_false (sc, expr);

    settee= s7_slot (sc, target);
    if ((is_slot (settee)) && (!is_immutable_slot (settee)) && (!is_syntax (slot_value (settee)))) {
      const int32_t    start_pc= sc->pc;
      const s7_pointer stype   = s7_type_of (sc, slot_value (settee));
      s7_pointer       atype;
      q_arg1 (opc).p= settee;
      if (slot_has_setter (settee)) {
        if ((is_c_function (slot_setter (settee))) && (is_bool_function (slot_setter (settee))) &&
            (stype == opt_arg_type (sc, cddr (expr))) && (cell_optimize (sc, cddr (expr)))) {
          q_call (opc).fp     = opt_set_p_p_f_with_setter;
          q_func1_arg (opc).o1= sc->opts[start_pc];
          q_func1 (opc).fp    = q_call (sc->opts[start_pc]).fp;
          return_true (sc, expr);
        }
        return_false (sc, expr);
      }
      if (stype == sc->is_integer_symbol) {
        if (is_symbol (value)) {
          const s7_pointer val_slot= opt_integer_symbol (sc, value);
          if (val_slot) {
            q_arg2 (opc).p = val_slot;
            q_call (opc).fp= opt_set_p_i_s;
            return_true (sc, expr);
          }
        }
        else {
          q_func1_arg (opc).o1= sc->opts[sc->pc];
          if (!int_optimize (sc, cddr (expr))) return (check_type_uncertainty (sc, target, expr, opc, start_pc));
          if (!set_p_i_f_combinable (sc, opc)) {
            q_call (opc).fp = opt_set_p_i_f;
            q_func1 (opc).fi= q_func1_arg (opc).q_call (o1).fi;
          }
          return_true (sc, expr);
        }
        return_false (sc, expr);
      }
      if (stype == sc->is_float_symbol) {
        if (is_t_real (value)) {
          q_arg2 (opc).p = value;
          q_call (opc).fp= opt_set_p_c;
          return_true (sc, expr);
        }
        if (is_symbol (caddr (expr))) {
          const s7_pointer val_slot= opt_float_symbol (sc, value);
          if (val_slot) {
            q_arg2 (opc).p = val_slot;
            q_call (opc).fp= opt_set_p_d_s;
            return_true (sc, expr);
          }
        }
        else {
          if ((is_pair (value)) && (float_optimize (sc, cddr (expr)))) {
            if (!set_p_d_f_combinable (sc, opc)) {
              q_func1_arg (opc).o1= sc->opts[start_pc];
              q_func1 (opc).fd    = q_call (sc->opts[start_pc]).fd;
              q_call (opc).fp     = (q_func1 (opc).fd == opt_d_dd_sf_add) ? opt_set_p_d_f_sf_add : opt_set_p_d_f;
            }
            return_true (sc, expr);
          }
          return (check_type_uncertainty (sc, target, expr, opc, start_pc));
        }
        return_false (sc, expr);
      }
      atype= opt_arg_type (sc, cddr (expr));
      if ((is_some_number (sc, atype)) && (!is_some_number (sc, stype))) return_false (sc, expr);
      if ((stype != atype) && (is_symbol (stype)) &&
          (((t_sequence_p[symbol_type (stype)]) && (stype != sc->is_null_symbol) && (stype != sc->is_pair_symbol) &&
            (stype != sc->is_list_symbol) && (stype != sc->is_proper_list_symbol)) ||
           (stype == sc->is_iterator_symbol)))
        return_false (sc, expr);
      /* TODO: here if atype is float? or integer? or boolean? we should call the appropriate optimizer! */
      if (cell_optimize (sc, cddr (expr))) {
        /* fprintf(stderr, "%d: %s %s %s %s\n", __LINE__, display(expr), display(target), display(atype),
         * display(stype)); */
        q_call (opc).fp     = opt_set_p_p_f;
        q_func1_arg (opc).o1= sc->opts[start_pc];
        q_func1 (opc).fp    = q_call (sc->opts[start_pc]).fp;
        return_true (sc, expr);
      }
    }
    return_false (sc, expr);
  }
  if ((is_pair (target)) && (is_symbol (car (target))) && (is_pair (cdr (target))) &&
      ((is_null (cddr (target))) || (is_null (cdddr (target))) || (is_null (cddddr (target))))) {
    s7_pointer       obj, index_type;
    const s7_pointer index   = cadr (target);
    const s7_pointer obj_slot= s7_slot (sc, car (target));
    if (!is_slot (obj_slot)) return_false (sc, expr);
    obj           = slot_value (obj_slot);
    q_arg1 (opc).p= obj_slot;

    if (!is_mutable_sequence (obj)) /* includes *s7* because *s7* itself is immutable? */
    {
      /* a ridiculous experiment... */
      if ((car (target) == sc->port_string_symbol) && (is_eq_initial_c_function_data (car (target), obj)) &&
          (is_normal_symbol (index)) && (opt_arg_type (sc, cddr (expr)) == sc->is_string_symbol)) {
        const s7_pointer port_type= opt_arg_type (sc, cdr (target));
        if ((port_type == sc->is_input_port_symbol) || (port_type == sc->is_output_port_symbol)) {
          const int32_t start_pc= sc->pc;
          q_arg2 (opc).p        = s7_t_slot (sc, index);
          if ((is_slot (q_arg2 (opc).p)) && (is_string_port (slot_value (q_arg2 (opc).p))) &&
              (cell_optimize (sc, cddr (expr)))) {
            q_func1_arg (opc).o1= sc->opts[start_pc];
            q_func1 (opc).fp    = q_call (sc->opts[start_pc]).fp;
            q_call (opc).fp     = (port_type == sc->is_input_port_symbol) ? opt_set_input_port_string_p_p_f
                                                                          : opt_set_output_port_string_p_p_f;
            return_true (sc, expr);
          }
        }
      }
      if (obj == sc->starlet) /* *s7* is open (for let_set_fallback?) */
      {
        if ((is_symbol_and_keyword (index)) || (is_quoted_symbol (sc, index))) {
          s7_pointer sym= (is_quoted_symbol (sc, index)) ? cadr (index) : keyword_symbol (index);
          if (starlet_symbol_id (sym) != sl_no_field) {
            q_arg1 (opc).p= sym;
            if (is_t_integer (caddr (expr))) {
              q_call (opc).fp= opt_starlet_set_i;
              q_arg2 (opc).p = caddr (expr);
              return_true (sc, expr);
            }
            q_arg2 (opc).o1= sc->opts[sc->pc];
            if (cell_optimize (sc, cddr (expr))) {
              q_call (opc).fp= opt_starlet_set;
              q_func (opc).fp= q_arg2 (opc).q_call (o1).fp; /* TODO: fix this! */
              return_true (sc, expr);
            }
          }
        }
      }
      return_false (sc, expr);
    }
    index_type= opt_arg_type (sc, cdr (target));
    switch (type (obj)) {
    case T_STRING: {
      s7_pointer val_type;
      if ((index_type != sc->is_integer_symbol) || (is_pair (cddr (target)))) return_false (sc, expr);
      val_type= opt_arg_type (sc, cddr (expr));
      if (val_type != sc->is_char_symbol) return_false (sc, expr);
      q_func (opc).p_pip_f= string_set_p_pip_unchecked;
    } break;

    case T_VECTOR:
      if (index_type != sc->is_integer_symbol) return_false (sc, expr);
      if (is_null (cddr (target))) {
        if (vector_rank (obj) != 1) return_false (sc, expr);
        q_func (opc).p_pip_f= (is_typed_vector (obj)) ? typed_vector_set_p_pip_unchecked : vector_set_p_pip_unchecked;
      }
      else {
        if (vector_rank (obj) != 2) return_false (sc, expr);
        q_func (opc).p_piip_f= (is_typed_vector (obj)) ? typed_vector_set_p_piip_direct : vector_set_p_piip_direct;
        return (p_piip_to_sx (sc, opc, cdr (target), cddr (target), cddr (expr), obj));
      }
      break;

    case T_FLOAT_VECTOR:
      if (opt_float_vector_set (sc, opc, car (target), cdr (target), (is_null (cddr (target))) ? NULL : cddr (target),
                                ((!is_pair (cddr (target))) || (is_null (cdddr (target)))) ? NULL : cdddr (target),
                                cddr (expr))) {
        q_temp (opc).fd= q_call (opc).fd;
        q_call (opc).fp= d_to_p;
        return_true (sc, expr);
      }
      return_false (sc, expr);

    case T_COMPLEX_VECTOR:
      if (index_type != sc->is_integer_symbol) return_false (sc, expr);
      if (is_null (cddr (target))) {
        if (vector_rank (obj) != 1) return_false (sc, expr);
        q_func (opc).p_pip_f= complex_vector_set_p_pip_unchecked;
      }
      else return_false (sc, expr);
      break;

    case T_BYTE_VECTOR:
    case T_INT_VECTOR:
      if (opt_int_vector_set (sc, -1, opc, car (target), cdr (target), (is_null (cddr (target))) ? NULL : cddr (target),
                              cddr (expr))) {
        q_temp (opc).fi= q_call (opc).fi;
        q_call (opc).fp= i_to_p;
        return_true (sc, expr);
      }
      return_false (sc, expr);

    case T_C_OBJECT:
      if ((is_null (cddr (target))) && (is_c_function (c_object_setf (sc, obj)))) {
        /* d_7pid_ok assumes cadr is the target, not car etc */
        const s7_d_7pid_t func= s7_d_7pid_function (c_object_setf (sc, obj));
        if (func) {
          const s7_pointer slot= opt_integer_symbol (sc, index);
          q_func (opc).d_7pid_f= func;
          q_func2_arg (opc).o1 = sc->opts[sc->pc];
          if (slot) {
            if (float_optimize (sc, cddr (expr))) {
              q_temp (opc).fd = opt_d_7pid_ssf;
              q_call (opc).fp = d_to_p; /* cell_optimize, so need to return s7_pointer */
              q_arg2 (opc).p  = slot;
              q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
              return_true (sc, expr);
            }
          }
          else if (int_optimize (sc, cdr (target))) {
            q_func3_arg (opc).o1= sc->opts[sc->pc];
            if (float_optimize (sc, cddr (expr))) {
              q_temp (opc).fd = opt_d_7pid_sff;
              q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
              q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
              q_call (opc).fp = d_to_p;
              return_true (sc, expr);
            }
          }
        }
      }
      return_false (sc, expr);

    case T_PAIR:
      if (index_type != sc->is_integer_symbol)
        return_false (
            sc,
            expr); /* (let ((tf13 '(()))) (define (f) (do ((i 0 (+ i 1))) ((= i 1)) (set! (tf13 letrec*) 0))) (f)) */
      if (is_pair (cddr (target))) return_false (sc, expr);
      q_func (opc).p_pip_f= list_set_p_pip_unchecked;

      { /* an experiment -- is this ever hit in normal code? (for tref.scm) */
        if ((is_pair (value)) && (car (value) == sc->add_symbol) && (is_pair (cdr (value))) &&
            (is_pair (cadr (value))) && (is_pair (cddr (value))) && (is_t_integer (caddr (value))) &&
            (is_null (cdddr (value))) && (is_symbol (index)) && (car (target) == (caadr (value))) &&
            (is_pair (cdadr (value))) && (is_null (cddadr (value))) && (index == cadadr (value))) {
          const s7_pointer slot= opt_simple_symbol (sc, index);
          if ((slot) && (is_t_integer (slot_value (slot)))) {
            q_arg2 (opc).p = slot;
            q_arg3 (opc).p = caddr (value);
            q_call (opc).fp= list_increment_p_pip_unchecked;
            return_true (sc, expr);
          }
        }
      }
      break;

    case T_HASH_TABLE:
      if (is_pair (cddr (target))) return_false (sc, expr);
      q_func (opc).p_ppp_f= s7_hash_table_set;
      break;

    case T_LET:
      /* here we know the let is a covered mutable let -- ?? not true if s7-optimize called explicitly */
      if ((is_pair (cddr (target))) || (is_openlet (obj))) return_false (sc, expr);
      if ((is_symbol_and_keyword (index)) || ((is_quoted_symbol (sc, index)))) q_func (opc).p_ppp_f= let_set_1;
      else q_func (opc).p_ppp_f= let_set_p_ppp_2; /* (set! (L3 'x) (+ (L3 'x) 1)) */
      break;

    default:
      return_false (sc, expr);
    }
    if (is_symbol (index)) {
      int32_t          start     = sc->pc;
      const s7_pointer index_slot= opt_simple_symbol (sc, index);
      if (index_slot) {
        q_arg2 (opc).p= index_slot;
        if ((is_t_integer (slot_value (index_slot))) && (has_loop_end (q_arg2 (opc).p))) {
          if (is_string (obj)) {
            if (loop_end (q_arg2 (opc).p) <= string_length (obj)) q_func (opc).p_pip_f= string_set_p_pip_direct;
          }
          else if (is_byte_vector (obj)) {
            if (loop_end (q_arg2 (opc).p) <= byte_vector_length (obj))
              q_func (opc).p_pip_f= byte_vector_set_p_pip_direct;
          }
          else if ((is_complex_vector (obj)) && (loop_end (q_arg2 (opc).p) <= vector_length (obj))) {
            q_func (opc).p_pip_f= complex_vector_set_p_pip_direct;
          }
          else if (is_any_vector (obj)) /* true for all 3 vectors */
          {
            if ((is_any_vector (obj)) && (loop_end (q_arg2 (opc).p) <= vector_length (obj))) {
              if (is_typed_t_vector (obj)) q_func (opc).p_pip_f= typed_t_vector_set_p_pip_direct;
              else q_func (opc).p_pip_f= t_vector_set_p_pip_direct;
            }
          }
        }
        if (is_symbol (value)) {
          const s7_pointer val_slot= opt_simple_symbol (sc, value);
          if (val_slot) {
            s7_p_ppp_t func1;
            if ((is_string (obj)) || (is_any_vector (obj)) || (is_pair (obj))) {
              q_arg3 (opc).p = val_slot;
              q_call (opc).fp= opt_p_pip_sss;
              return_true (sc, expr);
            }
            if ((is_let (obj)) && (is_keyword (index)) && (q_func (opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) i) */
                (use_pps_slot_set (sc, opc, obj, keyword_symbol (index), val_slot)))
              return_true (sc, expr);
            func1         = q_func (opc).p_ppp_f;
            q_arg3 (opc).p= val_slot;
            q_call (opc).fp=
                (func1 == multiply_p_ppp)
                    ? opt_p_ppp_sss_mul
                    : (((is_hash_table (obj)) && (func1 == s7_hash_table_set)) ? opt_p_ppp_sss_hset : opt_p_ppp_sss);
            return_true (sc, expr);
          }
        }
        else if ((!is_pair (value)) || (is_proper_quote (sc, value))) {
          q_arg3 (opc).p= (!is_pair (value)) ? value : cadr (value);
          if ((is_string (obj)) || (is_any_vector (obj)) || (is_pair (obj))) {
            q_call (opc).fp= opt_p_pip_ssc;
            return_true (sc, expr);
          }
          if ((is_let (obj)) && (is_keyword (index)) && (q_func (opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) 0) */
              (use_ppc_slot_set (sc, opc, obj, keyword_symbol (index), q_arg3 (opc).p)))
            return_true (sc, expr);
          q_call (opc).fp= opt_p_ppp_ssc;
          return_true (sc, expr);
        }
        if (cell_optimize (sc, cddr (expr))) {
          q_func1_arg (opc).o1= sc->opts[start];
          q_func1 (opc).fp    = q_call (sc->opts[start]).fp;
          if ((is_string (obj)) || (is_any_vector (obj)) || (is_pair (obj))) {
            if (p_pip_ssf_combinable (sc, opc, start)) return_true (sc, expr);
            q_call (opc).fp= opt_p_pip_ssf;
            return_true (sc, expr);
          }
          if ((is_let (obj)) && (is_keyword (index)) &&
              (q_func (opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) (+ (L3 'x) 1)) */
              (use_ppf_slot_set (sc, opc, obj, keyword_symbol (index))))
            return_true (sc, expr);
          q_call (opc).fp= opt_p_ppp_ssf;
          return_true (sc, expr);
        }
      }
    }
    else /* index not a symbol */
    {
      opt_info* o1;
      if ((is_string (obj)) || (is_pair (obj)) || (is_any_vector (obj))) {
        q_func2_arg (opc).o1= sc->opts[sc->pc];
        if (int_optimize (sc, cdr (target))) {
          q_func3_arg (opc).o1= sc->opts[sc->pc];
          if (cell_optimize (sc, cddr (expr))) {
            q_call (opc).fp = opt_p_pip_sff;
            q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
            q_func3 (opc).fp= q_func3_arg (opc).q_call (o1).fp;
            return_true (sc, expr);
          }
        }
        return_false (sc, expr);
      }
      if (is_quoted_symbol (sc, index)) {
        if (is_symbol (value)) {
          const s7_pointer val_slot= opt_simple_symbol (sc, value);
          if (val_slot) {
            q_arg2 (opc).p = cadr (index);
            q_arg3 (opc).p = val_slot;
            q_call (opc).fp= opt_p_ppp_scs;
            if ((is_let (obj)) && (q_func (opc).p_ppp_f == let_set_1))
              use_pps_slot_set (sc, opc, obj, cadr (index), val_slot);
            return_true (sc, expr);
          }
        }
        if ((!is_pair (value)) && (is_let (obj)) && (q_func (opc).p_ppp_f == let_set_1) &&
            (use_ppc_slot_set (sc, opc, obj, cadr (index), value)))
          return_true (sc, expr);
      }
      o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cdr (target))) {
        opt_info* o2;
        if (is_symbol (value)) {
          const s7_pointer val_slot= opt_simple_symbol (sc, value);
          if (val_slot) {
            q_arg2 (opc).p      = val_slot;
            q_call (opc).fp     = opt_p_ppp_sfs;
            q_func1_arg (opc).o1= o1;
            q_func1 (opc).fp    = q_call (o1).fp;
            return_true (sc, expr);
          }
        }
        o2= sc->opts[sc->pc];
        if (cell_optimize (sc, cddr (expr))) {
          q_call (opc).fp= opt_p_ppp_sff;
          if ((is_let (obj)) && (is_quoted_symbol (sc, index)) &&
              (q_func (opc).p_ppp_f == let_set_1) && /* (set! (L3 'x) (+ (L3 'x) 1)) */
              (use_ppf_slot_set (sc, opc, obj, cadr (index)))) {
            q_func1_arg (opc).o1= o2;
            q_func1 (opc).fp    = q_func1_arg (opc).q_call (o1).fp;
            return_true (sc, expr);
          }
          q_func2_arg (opc).o1= o1;
          q_func2 (opc).fp    = q_call (o1).fp;
          q_func3_arg (opc).o1= o2;
          q_func3 (opc).fp    = q_call (o2).fp;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_cell_begin (s7_scheme* sc, s7_pointer expr, int32_t len) {
  opt_info*  opc;
  s7_pointer p= cdr (expr);
  if (len > (num_vunions - 3)) return_false (sc, expr);
  opc= alloc_opt_info (sc);
  for (int32_t i= 0; is_pair (p); i++, p= cdr (p)) {
    opt_info* start= sc->opts[sc->pc];
    if (!cell_optimize (sc, p)) return_false (sc, expr);
    if (is_pair (cdr (p))) oo_idp_nr_fixup (start);
    q_begin_arg (opc, i).o1= start;
  }
  q_arg1 (opc).i= len - 2;
  if (len == 3) {
    q_call (opc).fp     = opt_begin_p_1;
    q_func1_arg (opc).o1= q_begin_arg (opc, 1).o1;
    q_func1 (opc).fp    = q_begin_arg (opc, 2).q_call (o1).fp;
    q_func (opc).fp     = q_begin_arg (opc, 0).q_call (o1).fp;
  }
  else q_call (opc).fp= opt_begin_p;
  return_true (sc, expr);
}

bool
opt_cell_when (s7_scheme* sc, s7_pointer expr, int32_t len) {
  s7_pointer p;
  int32_t    k;
  opt_info*  opc;
  if (len > (num_vunions - 6)) return_false (sc, expr);
  opc                     = alloc_opt_info (sc);
  q_when_test_arg (opc).o1= sc->opts[sc->pc];
  if (!bool_optimize (sc, cdr (expr))) return_false (sc, expr);
  for (k= 0, p= cddr (expr); is_pair (p); k++, p= cdr (p)) {
    opt_info* start= sc->opts[sc->pc];
    if (!cell_optimize (sc, p)) return_false (sc, expr);
    if (is_pair (cdr (p))) oo_idp_nr_fixup (start);
    q_when_body (opc, k).o1= start;
  }
  q_when_test_func (opc).fb= q_when_test_arg (opc).q_call (o1).fb;
  q_when_body_len (opc).i  = len - 2;
  if (car (expr) == sc->when_symbol) {
    if (len == 3) /* 1 expr */
      q_call (opc).fp= opt_when_p_1;
    else if (len == 4) /* 2 exprs */
    {
      q_call (opc).fp        = opt_when_p_2;
      q_when_p2_arg (opc).o1 = q_when_body (opc, 1).o1;            /* make room... */
      q_when_p2_func (opc).fp= q_when_p2_arg (opc).q_call (o1).fp; /* order matters */
      q_when_p1_func (opc).fp= q_when_p1_arg (opc).q_call (o1).fp; /* also q_when_body(opc, 0) */
    }
    else q_call (opc).fp= opt_when_p;
  }
  else q_call (opc).fp= (len == 3) ? opt_unless_p_1 : opt_unless_p;
  return_true (sc, expr);
}

bool
opt_cell_cond (s7_scheme* sc, s7_pointer expr) {
  /* top-v[1].i is end index, clause-v[3].i is end of current clause, clause-v[1].i = clause result len */
  s7_pointer    last_clause= NULL;
  int32_t       branches= 0, max_blen= 0;
  opt_info*     top     = alloc_opt_info (sc);
  const int32_t start_pc= sc->pc;
  for (s7_pointer clauses= cdr (expr); is_pair (clauses); clauses= cdr (clauses), branches++) {
    opt_info*  opc;
    s7_pointer clause= car (clauses), cp;
    int32_t    blen;
    if ((branches >= (num_vunions - q_cond_o1)) || (!is_pair (clause)) ||
        (!is_pair (cdr (clause))) || /* leave the test->result case for later */
        (cadr (clause) == sc->feed_to_symbol))
      return_false (sc, clause);

    last_clause              = clause;
    q_cond (top, branches).o1= sc->opts[sc->pc];
    opc                      = alloc_opt_info (sc);
    q_func1_arg (opc).o1     = sc->opts[sc->pc];
    if (!bool_optimize (sc, clause)) return_false (sc, clause);

    for (blen= 0, cp= cdr (clause); is_pair (cp); blen++, cp= cdr (cp)) {
      if (blen >= num_vunions - q_cond_clause_o1) return_false (sc, cp);
      q_cond_clause (opc, blen).o1= sc->opts[sc->pc];
      if (!cell_optimize (sc, cp)) return_false (sc, cp);
    }
    if (!is_null (cp)) return_false (sc, cp);
    q_arg1 (opc).i= blen;
    if (max_blen < blen) max_blen= blen;
    q_call (opc).fp= opt_cond; /* a placeholder */
  }
  if (branches == 1) {
    opt_info* o1        = sc->opts[start_pc + 1];
    q_call (top).fp     = (q_call (o1).fb == p_to_b) ? opt_cond_1b : opt_cond_1;
    q_func1_arg (top).o1= o1;
    q_func1 (top).fb    = q_call (o1).fb;
    q_cond_val1 (top).o1= sc->opts[start_pc];
    return_true (sc, expr);
  }
  if (branches == 2) {
    if ((max_blen == 1) &&
        ((car (last_clause) == sc->T) || ((car (last_clause) == sc->else_symbol) && (is_global (sc->else_symbol))))) {
      opt_info* o1;
      q_cond_val1 (top).o1= q_cond (top, 0).q_cond_clause (o1, 0).o1;
      q_cond_val2 (top).o1= q_cond (top, 1).q_cond_clause (o1, 0).o1;
      o1                  = sc->opts[start_pc + 1];
      q_func1_arg (top).o1= o1;
      q_func1 (top).fb    = q_call (o1).fb;
      q_call (top).fp     = opt_cond_2;
      return_true (sc, expr);
    }
  }
  q_arg2 (top).i = branches;
  q_call (top).fp= opt_cond;
  return_true (sc, expr);
}

bool
opt_cell_and (s7_scheme* sc, s7_pointer expr, int32_t len) {
  opt_info* opc= alloc_opt_info (sc);
  if (len == 3) {
    q_call (opc).fp     = ((car (expr) == sc->or_symbol) ? opt_or_pp : opt_and_pp);
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (!cell_optimize (sc, cdr (expr))) return_false (sc, expr);
    q_func2 (opc).fp    = q_func2_arg (opc).q_call (o1).fp;
    q_func3_arg (opc).o1= sc->opts[sc->pc];
    if (!cell_optimize (sc, cddr (expr))) return_false (sc, expr);
    q_func3 (opc).fp= q_func3_arg (opc).q_call (o1).fp;
    return_true (sc, expr);
  }
  if ((len > 1) && (len < (num_vunions - 4))) {
    s7_pointer p   = cdr (expr);
    q_arg1 (opc).i = (len - 1);
    q_call (opc).fp= ((car (expr) == sc->or_symbol) ? opt_or_any_p : opt_and_any_p);
    for (int32_t i= 0; is_pair (p); i++, p= cdr (p)) {
      q_or_clause (opc, i).o1= sc->opts[sc->pc];
      if (!cell_optimize (sc, p)) return_false (sc, expr);
    }
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

bool
opt_cell_if (s7_scheme* sc, s7_pointer expr, int32_t len) {
  opt_info* opc= alloc_opt_info (sc);
  opt_info* bop= sc->opts[sc->pc];
  if (len == 3) {
    if ((is_proper_list_2 (sc, cadr (expr))) && /* (not arg) */
        (caadr (expr) == sc->not_symbol)) {
      if (bool_optimize (sc, cdadr (expr))) {
        opt_info* top= sc->opts[sc->pc];
        if (cell_optimize (sc, cddr (expr))) {
          q_func2_arg (opc).o1= top;
          q_func2 (opc).fp    = q_call (top).fp;
          if (q_call (bop).fb == opt_b_p_s) {
            q_func (opc).b_p_f= q_func (bop).b_p_f;
            q_arg2 (opc).p    = q_arg1 (bop).p;
            q_call (opc).fp   = opt_if_nbp_s;
            return_true (sc, expr);
          }
          if ((q_call (bop).fb == opt_b_pi_fs) || (q_call (bop).fb == opt_b_pi_fs_num_eq)) {
            q_func4 (opc).b_pi_f= q_func4 (bop).b_pi_f;
            q_arg1 (opc).p      = q_arg1 (bop).p;
            q_func1_arg (opc).o1= q_func2_arg (bop).o1;
            q_func1 (opc).fp    = q_func2 (bop).fp;
            q_call (opc).fp     = opt_if_nbp_fs;
            return_true (sc, expr);
          }
          if ((q_call (bop).fb == opt_b_pp_sf) || (q_call (bop).fb == opt_b_7pp_sf)) {
            q_func1_arg (opc).o1= q_func2_arg (bop).o1;
            q_func1 (opc).fp    = q_func2 (bop).fp;
            if (q_call (bop).fb == opt_b_pp_sf) {
              q_func (opc).b_pp_f= q_func (bop).b_pp_f;
              q_call (opc).fp    = opt_if_nbp_sf;
            }
            else {
              q_func (opc).b_7pp_f= q_func (bop).b_7pp_f;
              q_call (opc).fp     = opt_if_nbp_7sf;
            }
            q_arg1 (opc).p= q_arg1 (bop).p;
            return_true (sc, expr);
          }
          if ((q_call (bop).fb == opt_b_pp_sc) || (q_call (bop).fb == opt_b_7pp_sc)) {
            if (q_call (bop).fb == opt_b_pp_sc) {
              q_func (opc).b_pp_f= q_func (bop).b_pp_f;
              q_call (opc).fp    = opt_if_nbp_sc;
            }
            else {
              q_func (opc).b_7pp_f= q_func (bop).b_7pp_f;
              q_call (opc).fp     = opt_if_nbp_7sc;
            }
            q_arg2 (opc).p= q_arg1 (bop).p;
            q_arg3 (opc).p= q_arg2 (bop).p;
            return_true (sc, expr);
          }
          if ((q_call (bop).fb == opt_b_ii_ss) || (q_call (bop).fb == opt_b_ii_ss_eq) ||
              (q_call (bop).fb == opt_b_ii_ss_lt) || (q_call (bop).fb == opt_b_ii_ss_gt) ||
              (q_call (bop).fb == opt_b_ii_ss_leq) || (q_call (bop).fb == opt_b_ii_ss_geq)) {
            q_func (opc).b_ii_f= q_func (bop).b_ii_f;
            q_arg2 (opc).p     = q_arg1 (bop).p;
            q_arg3 (opc).p     = q_arg2 (bop).p;
            q_call (opc).fp    = (q_func (opc).b_ii_f == num_eq_b_ii) ? opt_if_num_eq_ii_ss : opt_if_nbp_ss;
            return_true (sc, expr);
          }
          q_func1_arg (opc).o1= bop;
          q_func1 (opc).fb    = q_call (bop).fb;
          q_call (opc).fp     = opt_if_nbp;
          return_true (sc, expr);
        }
      }
    }
    else if (bool_optimize (sc, cdr (expr))) {
      opt_info* top= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        q_arg2 (opc).o1     = bop;
        q_func1_arg (opc).o1= top;
        q_func1 (opc).fp    = q_call (top).fp;
        if (q_call (bop).fb == p_to_b) {
          q_call (opc).fp= opt_if_bp_pb;
          q_func (opc).fp= q_temp (bop).fp;
          return_true (sc, expr);
        }
        if (q_call (bop).fb == opt_b_ii_fc) {
          q_arg2 (opc).i      = q_arg2 (bop).i;
          q_func (opc).b_ii_f = q_func (bop).b_ii_f;
          q_func2 (opc).fi    = q_func2 (bop).fi;
          q_func2_arg (opc).o1= q_func2_arg (bop).o1;
          q_call (opc).fp     = opt_if_bp_ii_fc;
          return_true (sc, expr);
        }
        q_call (opc).fp= (q_call (bop).fb == opt_b_7p_f)
                             ? opt_if_b7p
                             : ((q_call (bop).fb == opt_and_bb) ? opt_if_bp_and : opt_if_bp);
        q_func (opc).fb= q_call (bop).fb;
        return_true (sc, expr);
      }
    }
    return_false (sc, expr);
  }
  if (len == 4) {
    if (bool_optimize (sc, cdr (expr))) {
      opt_info* top= sc->opts[sc->pc];
      if (cell_optimize (sc, cddr (expr))) {
        opt_info* o3   = sc->opts[sc->pc];
        q_call (opc).fp= (q_call (bop).fb == opt_b_7ii_sc_bit) ? opt_if_bpp_bit : opt_if_bpp;
        if (cell_optimize (sc, cdddr (expr))) {
          q_func1_arg (opc).o1= bop;
          q_func1 (opc).fb    = q_call (bop).fb;
          q_func3_arg (opc).o1= top;
          q_func3 (opc).fp    = q_call (top).fp;
          q_func2_arg (opc).o1= o3;
          q_func2 (opc).fp    = q_call (o3).fp;
          return_true (sc, expr);
        }
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_cell_case (s7_scheme* sc, s7_pointer expr) {
  /* top-v[1].i is end index, clause-v[3].i is end of current clause, clause-v[1].i = clause result len */
  s7_pointer p;
  int32_t    ctr;
  opt_info*  top          = alloc_opt_info (sc);
  q_case_selector (top).o1= sc->opts[sc->pc];
  if (!cell_optimize (sc, cdr (expr))) /* selector */
    return_false (sc, expr);
  for (ctr= q_case_start, p= cddr (expr); (is_pair (p)) && (ctr < num_vunions); ctr++, p= cdr (p)) {
    opt_info*  opc;
    s7_pointer clause= car (p), cp;
    int32_t    blen;
    if ((!is_pair (clause)) || ((!is_pair (car (clause))) && (car (clause) != sc->else_symbol)) ||
        (!is_pair (cdr (clause))) || (cadr (clause) == sc->feed_to_symbol))
      return_false (sc, clause);

    opc                 = alloc_opt_info (sc);
    q_case (top, ctr).o1= opc;
    if (car (clause) == sc->else_symbol) {
      if (!is_null (cdr (p))) return_false (sc, clause);
      q_case_clause_keys (opc).p= sc->else_symbol;
    }
    else {
      if (!s7_is_proper_list (sc, car (clause))) return_false (sc, clause);
      q_case_clause_keys (opc).p= car (clause);
    }

    for (blen= 0, cp= cdr (clause); (is_pair (cp)) && (blen < q_max_case_clauses); blen++, cp= cdr (cp)) {
      q_case_clause (opc, blen).o1= sc->opts[sc->pc];
      if (!cell_optimize (sc, cp)) return_false (sc, cp);
    }
    if (!is_null (cp)) return_false (sc, cp);
    q_arg1 (opc).i = blen;
    q_call (opc).fp= opt_case; /* just a placeholder I hope */
  }
  if (!is_null (p)) return_false (sc, p);
  q_arg1 (top).i = ctr;
  q_call (top).fp= opt_case;
  return_true (sc, expr);
}

bool
opt_cell_let_temporarily (s7_scheme* sc, s7_pointer expr, int32_t len) {
  s7_pointer vars;
  if (len <= 2) return_false (sc, expr);
  vars= cadr (expr);
  if ((len < (num_vunions - q_let_temp_o1)) && (is_proper_list_1 (sc, vars)) && /* just one var for now */
      (is_proper_list_2 (sc, car (vars))) &&                                    /*   and var is (sym val) */
      (is_symbol (caar (vars))) && (!is_immutable_symbol (caar (vars))) && (!is_syntactic_symbol (caar (vars)))) {
    s7_pointer p;
    opt_info*  opc= alloc_opt_info (sc);
    q_arg1 (opc).p= s7_t_slot (sc, caaadr (expr));
    if (!is_slot (q_arg1 (opc).p)) return_false (sc, expr);
    q_let_temp_new_value (opc).o1= sc->opts[sc->pc];
    if (!cell_optimize (sc, cdaadr (expr))) return_false (sc, expr);

    p= cddr (expr);
    for (int32_t i= 0; is_pair (p); i++, p= cdr (p)) {
      q_let_temp (opc, i).o1= sc->opts[sc->pc];
      if (!cell_optimize (sc, p)) return_false (sc, expr);
    }
    q_arg2 (opc).i = len - 2;
    q_call (opc).fp= opt_let_temporarily;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

bool
opt_cell_do (s7_scheme* sc, s7_pointer expr, int32_t len) {
  opt_info*        opc;
  s7_pointer       endp, let= NULL;
  const s7_pointer old_let = sc->curlet;
  const s7_pointer vars    = (is_pair (cdr (expr))) ? cadr (expr) : sc->nil;
  const int32_t    body_len= len - 3;
  int32_t          var_len, body_index, step_len, return_exprs, step_pc, init_pc, end_test_pc;
  bool             has_set= false;
  opt_info *       init_o[num_vunions], *step_o[num_vunions], *body_o[num_vunions], *return_o[num_vunions];
#if S7_DEBUGGING
  for (int32_t i= 0; i < num_vunions; i++) {
    body_o[i]  = NULL;
    init_o[i]  = NULL;
    step_o[i]  = NULL;
    return_o[i]= NULL;
  }
#endif

  if (len < 3) return_false (sc, expr);
  if (body_len > num_vunions) return_false (sc, expr);
  if (!s7_is_proper_list (sc, vars)) return_false (sc, expr);
  var_len = proper_list_length (vars);
  step_len= var_len;
  endp    = caddr (expr);
  if (!is_pair (endp)) return_false (sc, expr);
  if ((is_pair (vars)) && (is_pair (car (vars))) && (is_pair (cdar (vars))) &&
      (is_pair (cddar (vars)))) /* expr is the do form */
  {
    const s7_pointer old_code= sc->code;
    sc->code                 = expr; /* the do form here could be totally messed up: e.g. (do () '2) in s7test */
    if (!do_passes_safety_check (sc, cdddr (expr), caar (vars), vars, &has_set)) {
      sc->code= old_code;
      if (DO_PRINT)
        fprintf (stderr, "%s[%d]: return(false) because do_passes_safety_check is unhappy: %s\n", __func__, __LINE__,
                 display (expr));
      return_false (sc, expr);
    }
    sc->code= old_code;
  }

  opc= alloc_opt_info (sc);
  let= inline_make_let (sc, sc->curlet);
  push_stack (sc, OP_GC_PROTECT, old_let, let);

  /* the vars have to be added to the let before evaluating the inits
   *    else symbol_id can be > let_id (see "(test (do ((i (do ((i (do ((i 0 (+ i 1)))...")
   */
  begin_small_symbol_set (sc);
  for (s7_pointer p= vars; is_pair (p); p= cdr (p)) {
    const s7_pointer var= car (p);
    if ((is_pair (var)) && (is_symbol (car (var))) && (is_pair (cdr (var)))) {
      const s7_pointer sym= car (var);
      if (is_constant_symbol (sc, sym)) {
        end_small_symbol_set (sc);
        return_false (sc, expr);
      }
      if (symbol_is_in_small_symbol_set (sc, sym)) syntax_error_nr (sc, "duplicate identifier in do: ~A", 30, var);
      add_symbol_to_small_symbol_set (sc, sym);
      add_slot (sc, let, sym, sc->undefined);
    }
    else {
      end_small_symbol_set (sc);
      return_false (sc, expr);
    }
  }
  end_small_symbol_set (sc);
  if (is_not_slot_end (let_slots (let))) let_set_slots (let, reverse_slots (let_slots (let)));

  /* inits */
  {
    s7_pointer slot= let_slots (let);
    init_pc        = sc->pc;
    {
      s7_pointer p= vars;
      for (int32_t k= 0; (is_pair (p)) && (k < num_vunions); k++, p= cdr (p), slot= next_slot (slot)) {
        const s7_pointer var= car (p);
        init_o[k]           = sc->opts[sc->pc];
        if (!cell_optimize (sc, cdr (var))) /* opt init in outer let */
          return_false (sc, expr);
        if (is_pair (cddr (var))) {
          set_has_stepper (slot);
          if (!is_null (cdddr (var))) return_false (sc, expr);
        }
        else {
          step_len--;
          if (!is_null (cddr (var))) return_false (sc, expr);
        }
        /* we can't use slot_set_value(slot, q_call(init_o[k]).fp(init_o[k])) to get the init value here: it might
         * involve side-effects, and in some contexts might access variables that aren't set up yet.  So, we kludge
         * around...
         */
        if (is_symbol (cadr (var))) slot_set_value (slot, slot_value (s7_t_slot (sc, cadr (var))));
        else if (!is_pair (cadr (var))) slot_set_value (slot, cadr (var));
        else if (is_proper_quote (sc, cadr (var))) slot_set_value (slot, cadadr (var));
        else {
          s7_pointer sf= lookup_checked (sc, caadr (var));
          if (is_c_function (sf)) {
            s7_pointer sig= c_function_signature (sf);
            if (is_pair (sig)) {
              if ((car (sig) == sc->is_integer_symbol) ||
                  ((is_pair (car (sig))) && (direct_memq (sc->is_integer_symbol, car (sig)))) ||
                  (all_integers (sc, cadr (var))))
                slot_set_value (slot, int_zero);
              else if ((car (sig) == sc->is_float_symbol) ||
                       ((is_pair (car (sig))) && (direct_memq (sc->is_float_symbol, car (sig)))) ||
                       (all_floats (sc, cadr (var))))
                slot_set_value (slot, real_zero);
              /* need for stepper too -- how does it know (+ x 0.1) is float? try (i 0 (floor (+ i 1))) etc */
            }
          }
        }
      }
    }
    set_curlet (sc, let);
    for (s7_pointer p= vars; is_pair (p); p= cdr (p)) {
      const s7_pointer var= car (p);
      if (is_pair (cddr (var))) {
        s7_pointer init_type= opt_arg_type (sc, cdr (var));
        if (((init_type == sc->is_integer_symbol) || (init_type == sc->is_float_symbol)) &&
            (opt_arg_type (sc, cddr (var)) != init_type)) {
          unstack_gc_protect (sc); /* not pop_stack! */
          set_curlet (sc, old_let);
          return_false (sc, expr);
        }
      }
    }
  }

  /* end test */
  end_test_pc= sc->pc;
  if (!bool_optimize_nw (sc, endp)) {
    unstack_gc_protect (sc); /* not pop_stack! */
    set_curlet (sc, old_let);
    return_false (sc, expr);
  }
  {
    const s7_pointer stop= car (endp);
    if ((is_proper_list_3 (sc, stop)) &&
        ((car (stop) == sc->num_eq_symbol) || (car (stop) == sc->geq_symbol) || (car (stop) == sc->gt_symbol)) &&
        (is_symbol (cadr (stop))) && ((is_t_integer (caddr (stop))) || (is_symbol (caddr (stop))))) {
      const s7_pointer stop_slot= (is_symbol (caddr (stop))) ? opt_integer_symbol (sc, caddr (stop)) : sc->nil;
      if (stop_slot) {
        s7_int lim     = (is_slot (stop_slot)) ? integer (slot_value (stop_slot)) : integer (caddr (stop));
        bool   set_stop= false;
        if (car (stop) == sc->gt_symbol) lim++;
        for (s7_pointer p= vars, slot= let_slots (let); is_pair (p); p= cdr (p), slot= next_slot (slot)) {
          /* this could be put off until it is needed (ref/set), but this code is not called much
           *    another choice: go from init downto 0: init is lim
           */
          if (slot_symbol (slot) == cadr (stop)) set_stop= true; /* don't overrule this decision below */
          if (has_stepper (slot)) {
            const s7_pointer var= car (p), step= caddr (var);
            if ((is_t_integer (slot_value (slot))) && (is_pair (step)) && (is_pair (cdr (step))) &&
                (car (var) == cadr (stop)) && (car (var) == cadr (step)) &&
                ((car (stop) != sc->num_eq_symbol) || /* else > protects at least the top */
                 ((caddr (step) == int_one) && (car (step) == sc->add_symbol)))) {
              set_has_loop_end (slot);
              slot_set_value (slot, make_mutable_integer (sc, integer (slot_value (slot))));
              set_loop_end (slot, lim);
            }
          }
        }

        if (!set_stop) {
          const s7_pointer slot2= opt_integer_symbol (sc, cadr (stop));
          if ((slot2) && (stop_is_safe (sc, cadr (stop), cddr (expr)))) /* b_fft in tfft.scm */
          {
            set_has_loop_end (slot2);
            set_loop_end (slot2, lim);
          }
        }
      }
    }
  }

  /* body */
  body_index= sc->pc;
  {
    s7_pointer p= cdddr (expr);
    for (int32_t k= 0; k < len - 3; k++, p= cdr (p)) /* len (from p_syntax_ok)=form length (do <vars> <end> body...) */
    {
      opt_info* start= sc->opts[sc->pc];
      body_o[k]      = start;
      sc->do_body_p  = car (p);                 /* a horrible kludge, but I have run out of type bits for pairs */
      /* if (i < 5) opc-v[i + 7].o1 = start; */ /* why this? */
      if (!cell_optimize (sc, p)) break;
      oo_idp_nr_fixup (start);
    }
    sc->do_body_p= NULL;
    if (!is_null (p)) {
      unstack_gc_protect (sc);
      set_curlet (sc, old_let);
      return_false (sc, expr);
    }
  }

  /* we faked up sc->curlet above, so s7_optimize_1 (float_optimize) isn't safe here
   *    this means if clm nested loops get here, they aren't fully optimized -- fallback into dox would be better
   */
  /* steps */
  step_pc= sc->pc;
  {
    s7_pointer p= vars;
    for (int32_t k= 0; is_pair (p); k++, p= cdr (p)) {
      const s7_pointer var= car (p);
      step_o[k]           = sc->opts[sc->pc];
      if ((is_pair (cddr (var))) && (!cell_optimize (sc, cddr (var)))) break;
    }
    if (!is_null (p)) {
      unstack_gc_protect (sc);
      set_curlet (sc, old_let);
      return_false (sc, expr);
    }
  }

  /* result */
  if (!is_list (cdr (endp))) {
    unstack_gc_protect (sc);
    set_curlet (sc, old_let);
    return_false (sc, expr);
  }
  {
    s7_pointer p= cdr (endp);
    for (return_exprs= 0; (is_pair (p)) && (return_exprs < num_vunions); p= cdr (p), return_exprs++) {
      return_o[return_exprs]= sc->opts[sc->pc];
      if (!cell_optimize (sc, p)) break;
    }
    if (!is_null (p)) {
      unstack_gc_protect (sc);
      set_curlet (sc, old_let);
      return_false (sc, expr);
    }
  }

  do_curlet_unchecked (opc)= T_Let (let);
  do_body_length (opc)     = len - 3;
  do_result_length (opc)   = return_exprs;
  do_stepper_opt (opc)     = sc->opts[step_pc];
  set_curlet (sc, old_let);

  if ((var_len == 0) && (return_exprs == 0)) {
    opt_info* body;
    do_no_vars_test (opc)= sc->opts[end_test_pc];
    q_call (opc).fp      = opt_do_no_vars;
    if (body_len > 0) {
      body= alloc_opt_info (sc);
      for (int32_t k= 0; k < body_len; k++)
        do_expr (body, k).o1= body_o[k];
      do_no_vars_body (opc)= body;
    }
    return_true (sc, expr);
  }
  do_stepper_safe (opc)= 0;
  if (body_len == 1) {
    const s7_pointer expr3= cadddr (expr);                        /* 1 expr in body */
    if ((is_pair (expr3)) && ((is_c_function (car (expr3))) ||    /* (#_sqrt 2.0)?? */
                              (is_safe_setter (car (expr3))) ||   /* (byte-vector-set! iv 1 0) */
                              ((car (expr3) == sc->set_symbol) && /* (set! sum (+ sum 1)) */
                               (cadr (expr3) != caar (vars))) ||  /* caadr: (stepper init ...) */
                              ((car (expr3) == sc->vector_set_symbol) && (is_null (cddddr (expr3))) &&
                               (is_code_constant (sc, cadddr (expr3))))))
      do_stepper_safe (opc)= 1; /* checked in opt_do_1 */
  }
  if ((var_len != 1) || (step_len != 1) || (return_exprs != 0)) {
    opt_info* inits;
    q_call (opc).fp= ((step_len == 1) && (body_len == 1) && (return_exprs == 1)) ? opt_do_step_1 : opt_do_any;
    /* (do ((sum 0.0) (k 0 (+ k 1))) ((= k size) (set! (C i j) sum)) (set! sum (+ sum (* (A i k) (B k j))))) tmat */

    do_any_test (opc)= sc->opts[end_test_pc];
    if ((q_call (opc).fp == opt_do_step_1) && (q_call (do_stepper_opt (opc)).fp == i_to_p) &&
        (q_temp (do_stepper_opt (opc)).fi == opt_i_ii_sc_add) && (q_call (do_any_test (opc)).fb == opt_b_ii_ss_eq))
      q_call (opc).fp= opt_do_step_i;

    inits= alloc_opt_info (sc);
    for (int32_t k= 0; k < var_len; k++)
      do_expr (inits, k).o1= init_o[k];
    do_any_inits (opc)= inits;

    if (q_call (opc).fp == opt_do_any) {
      opt_info *result, *step;
      opt_info* body= alloc_opt_info (sc);

      for (int32_t k= 0; k < body_len; k++)
        do_expr (body, k).o1= body_o[k];
      do_any_body (opc)= body;

      result= alloc_opt_info (sc);
      for (int32_t k= 0; k < return_exprs; k++)
        do_expr (result, k).o1= return_o[k];
      do_any_results (opc)= result;

      step= alloc_opt_info (sc);
      for (int32_t k= 0; k < var_len; k++)
        do_expr (step, k).o1= step_o[k];
      do_any_steps (opc)= step;
    }
    else {
      do_any_body (opc)   = sc->opts[body_index];
      do_any_results (opc)= return_o[0];
    }
    return_true (sc, expr);
  }

  q_call (opc).fp= (body_len == 1) ? opt_do_1 : opt_do_n;
  {
    const s7_pointer ind     = caar (vars);
    const s7_pointer ind_step= caddar (vars);
    const s7_pointer end     = caaddr (expr);
    if (body_len == 1) /* opt_do_1 */
      do_any_body (opc)= sc->opts[body_index];
    else {
      opt_info* body= alloc_opt_info (sc);
      for (int32_t k= 0; k < body_len; k++)
        do_expr (body, k).o1= body_o[k];
      do_n_body (opc)= body;
    }
    do_stepper_init (opc)= sc->opts[init_pc];
    do_any_test (opc)    = sc->opts[end_test_pc];
    do_any_steps (opc)   = sc->opts[step_pc];

    if ((is_pair (end)) &&                           /* (= i len|100) */
        (cadr (end) == ind) && (is_pair (ind_step))) /* (+ i 1) */
    {
      /* we can't use loop_end_possible here yet (not set except for op_dox?) */

      if (((car (end) == sc->num_eq_symbol) || (car (end) == sc->geq_symbol)) &&
          ((is_symbol (caddr (end))) || (is_t_integer (caddr (end)))) && (is_null (cdddr (end))) &&
          (car (ind_step) == sc->add_symbol) && (cadr (ind_step) == ind) && (caddr (ind_step) == int_one) &&
          (is_null (cdddr (ind_step))) && (do_passes_safety_check (sc, cdddr (expr), ind, vars, &has_set))) {
        const s7_pointer slot= let_slots (let);
        let_set_dox_slot1 (let, slot);
        let_set_dox_slot2_unchecked (let, (is_symbol (caddr (end))) ? s7_t_slot (sc, caddr (end))
                                                                    : sc->undefined); /* undefined_slot? */
        slot_set_value (slot, make_mutable_integer (sc, integer (slot_value (slot))));
        /* do_body_start(opc).i = body_index; */ /* start point (sc->pc) for body, apparently never used */
        if (body_len == 1)                       /* opt_do_1 */
        {
          const opt_info* o1= sc->opts[body_index];
          q_call (opc).fp   = opt_do_very_simple;
          if (is_t_integer (caddr (end))) do_end (opc).i= integer (caddr (end));
          if (q_call (o1).fp ==
              d_to_p_nr) /* snd-test: (do ((k 0 (+ k 1))) ((= k N)) (float-vector-set! rl k (read-sample rd))) */
          {
            q_call (opc).fp      = opt_do_prepackaged;
            do_dpnr_func (opc).fp= opt_do_dpnr;
          }
          else if (q_call (o1).fp == i_to_p_nr) {
            q_call (opc).fp      = opt_do_prepackaged;
            do_dpnr_func (opc).fp= opt_do_ipnr;
          }
        }
        else {
          q_call (opc).fp= opt_do_times;
          if (is_t_integer (caddr (end))) do_times_end (opc).i= integer (caddr (end));
        }
      }
      else if ((car (end) == sc->is_null_symbol) && (is_null (cddr (end))) && (car (ind_step) == sc->cdr_symbol) &&
               (cadr (ind_step) == ind) && (is_null (cddr (ind_step))) && (body_len == 1) &&
               (do_passes_safety_check (sc, cdddr (expr), ind, vars, &has_set)))
        q_call (opc).fp= opt_do_list_simple;
    }
  }
  return_true (sc, expr);
}

bool
p_syntax_ok (s7_scheme* sc, s7_pointer expr, int32_t len) {
  const s7_pointer func= lookup_global (sc, car (expr));
  opcode_t         op;
  if (OPT_PRINT) fprintf (stderr, "     p_syntax_ok[%d]: %s\n", __LINE__, display (expr));
  if (!is_syntax (func)) {
    clear_syntactic (expr);
    return_false (sc, expr);
  }
  /* I think this is the only case where we don't precede syntax_opcode with syntactic_symbol checks */
  op= syntax_opcode (func);
  switch (op) {
  case OP_QUOTE:
    if ((is_pair (cdr (expr))) && (is_null (cddr (expr)))) return (opt_cell_quote (sc, expr));
    break;
  case OP_SET:
    if (len == 3) return (opt_cell_set (sc, expr));
    break;
  case OP_BEGIN:
    if (len > 1) return (opt_cell_begin (sc, expr, len));
    break;
  case OP_WHEN:
  case OP_UNLESS:
    if (len > 2) return (opt_cell_when (sc, expr, len));
    break;
  case OP_COND:
    if (len > 1) return (opt_cell_cond (sc, expr));
    break;
  case OP_CASE:
    if (len > 2) return (opt_cell_case (sc, expr));
    break;
  case OP_AND:
  case OP_OR:
    return (opt_cell_and (sc, expr, len));
  case OP_IF:
    return (opt_cell_if (sc, expr, len));
  case OP_DO:
    return (opt_cell_do (sc, expr, len));
  case OP_LET_TEMPORARILY:
    return (opt_cell_let_temporarily (sc, expr, len));
  default:
    /* for lambda et al we'd return the new closure, but if unsafe?
     *     let(*) -> make the let -> body (let=99% of cases), could we use do (i.e. do+no steppers+no end!) or let-temp?
     *     with-let -> establish car(args)=let, then body
     *     macroexpand -> return the expansion
     *     define et al -> define + return value
     * map and for-each are not syntax, also call-with*(=exit)
     * also let-temp for vars>1
     */
    break;
  }
  return_false (sc, expr);
}

bool
p_2x_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart,
         s7_pointer form) {
  const s7_pointer sig= c_function_signature (s_func);
  if (is_symbol (cadr (expr))) {
    if ((is_pair (sig)) && (is_pair (cdr (sig))) && (is_pair (cddr (sig))) && (caddr (sig) == sc->is_integer_symbol)) {
      if (p_pi_ok (sc, opc, s_func, sig, expr)) return_true (sc, expr);

      if ((car (sig) == sc->is_float_symbol) || (car (sig) == sc->is_real_symbol)) {
        const s7_d_7pi_t func= s7_d_7pi_function (s_func);
        if (func) {
          sc->pc= pstart - 1;
          if (float_optimize (sc, form)) {
            q_temp (opc).fd= q_call (opc).fd;
            q_call (opc).fp= d_to_p;
            return_true (sc, expr);
          }
        }
      }
      sc->pc= pstart;
    }
  }
  {
    const s7_i_ii_t ifunc= s7_i_ii_function (s_func);
    sc->pc               = pstart - 1;
    if ((ifunc) && (int_optimize (sc, form))) {
      q_temp (opc).fi= q_call (opc).fi;
      q_call (opc).fp= i_to_p;
      if (q_temp (opc).fi == opt_i_ii_ss_add) q_call (opc).fp= opt_p_ii_ss_add;
      return_true (sc, expr);
    }
  }
  sc->pc= pstart;
  return_bool (sc,
               ((p_ii_ok (sc, opc, s_func, expr, pstart)) || (p_dd_ok (sc, opc, s_func, expr, pstart)) ||
                (p_pp_ok (sc, opc, s_func, expr, pstart)) || (p_call_pp_ok (sc, opc, s_func, expr, pstart))),
               expr);
}

bool
p_3x_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  const s7_pointer sig= c_function_signature (s_func);
  if (is_symbol (cadr (expr))) {
    if ((is_pair (sig)) && (is_pair (cdr (sig))) && (is_pair (cddr (sig))) && (caddr (sig) == sc->is_integer_symbol)) {
      if (((car (sig) == sc->is_float_symbol) || (car (sig) == sc->is_real_symbol)) && (s7_d_7pid_function (s_func)) &&
          (d_7pid_ok (sc, opc, s_func, expr))) {
        /* if d_7pid is ok, we need d_to_p for cell_optimize */
        q_temp (opc).fd= q_call (opc).fd;
        q_call (opc).fp= d_to_p;
        return_true (sc, expr);
      }

      sc->pc= pstart - 1;
      if ((car (sig) == sc->is_integer_symbol) && (s7_i_7pii_function (s_func)) &&
          (i_7pii_ok (sc, alloc_opt_info (sc), s_func, expr))) {
        q_temp (opc).fi= q_call (opc).fi;
        q_call (opc).fp= i_to_p;
        return_true (sc, expr);
      }
      sc->pc= pstart;

      if (p_pii_ok (sc, opc, s_func, expr)) return_true (sc, expr);
      if (p_pip_ok (sc, opc, s_func, expr)) return_true (sc, expr);
    }
  }
  return_bool (sc,
               ((p_ppi_ok (sc, opc, s_func, expr)) || (p_ppp_ok (sc, opc, s_func, expr)) ||
                (p_call_ppp_ok (sc, opc, s_func, expr))),
               expr);
}

bool
p_4x_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  const s7_pointer head= car (expr);
  const s7_int     len = s7_list_length (sc, expr);

  if ((is_target_or_its_alias (head, s_func, sc->float_vector_set_symbol)) && (d_7piid_ok (sc, opc, s_func, expr))) {
    q_temp (opc).fd= q_call (opc).fd;
    q_call (opc).fp= d_to_p; /* as above, if d_7piid is ok, we need d_to_p for cell_optimize */
    return_true (sc, expr);
  }
  if ((is_target_or_its_alias (head, s_func, sc->float_vector_ref_symbol)) && (d_7piii_ok (sc, opc, s_func, expr))) {
    q_temp (opc).fd= q_call (opc).fd;
    q_call (opc).fp= d_to_p;
    return_true (sc, expr);
  }
  if (i_7piii_ok (sc, opc, s_func, expr)) {
    q_temp (opc).fi= q_call (opc).fi;
    q_call (opc).fp= i_to_p;
    return_true (sc, expr);
  }
  if (is_target_or_its_alias (head, s_func, sc->int_vector_set_symbol)) return_false (sc, expr);
  if (p_piip_ok (sc, opc, s_func, expr)) return_true (sc, expr);
  sc->pc= pstart;
  if (s_func == global_value (sc->vector_ref_symbol)) {
    s7_pointer obj;
    if (!is_symbol (cadr (expr))) return_false (sc, expr);
    obj= lookup_unexamined (sc, cadr (expr)); /* was lookup_from (to avoid the unbound variable check) */
    if ((!obj) || (!is_any_vector (obj)) || (vector_rank (obj) != 3)) return_false (sc, expr);
  }
  return_bool (sc, p_call_any_ok (sc, opc, s_func, expr, len), expr);
}

bool
p_5x_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart) {
  const s7_pointer head= car (expr);
  if ((is_target_or_its_alias (head, s_func, sc->float_vector_set_symbol)) && (d_7piiid_ok (sc, opc, s_func, expr))) {
    q_temp (opc).fd= q_call (opc).fd;
    q_call (opc).fp= d_to_p;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

#if OPT_PRINT
bool
cell_optimize_1 (s7_scheme* sc, s7_pointer form, int line)
#else
bool
cell_optimize_1 (s7_scheme* sc, s7_pointer form)
#endif
{
  const s7_pointer expr= car (form);
  s7_pointer       head, s_func, s_slot= NULL;
  s7_int           len;
#if OPT_PRINT /* needed due to line arg */
  fprintf (stderr, "     cell_optimize[%d] %s\n", line, display (form));
#endif
  if (!is_pair (expr)) /* wrap constants/symbols */
    return (opt_cell_not_pair (sc, expr));

  head= car (expr);
  len = s7_list_length (sc, expr);
  if (is_symbol (head)) {
    if ((is_syntactic_symbol (head)) || (is_syntactic_pair (expr))) /* this can be wrong! */
      return_bool (sc, p_syntax_ok (sc, expr, len), expr);

    s_slot= s7_slot (sc, head);
    if (!is_slot (s_slot)) return_false (sc, expr);
    s_func= slot_value (s_slot);
  }
  else if (is_c_function (head)) /* (#_abs -1) I think */ s_func= head;
  else { /* ((let-ref L 'mult) 1 2) or 'a etc */
    if ((head == sc->quote_function) && ((is_pair (cdr (expr))) && (is_null (cddr (expr)))))
      return_bool (sc, opt_cell_quote (sc, expr), expr);

    /* if head is ([let-ref] L 'multiply), it should be accessible now, so we could do the lookup, set up s_func and go
     * on */
    /* but this is not safe if there's a let-set! or (set! (let...)...) in the body and this let-ref is the car */
    if (is_pair (head)) {
      s7_pointer let, sym;
      if ((car (head) == sc->let_ref_symbol) && (s7_list_length (sc, head) == 3)) {
        let= cadr (head);
        sym= caddr (head);
      }
      else if (s7_list_length (sc, head) == 2) {
        let= car (head);
        sym= cadr (head);
      }
      else if (((car (head) == sc->unlet_symbol) || (car (head) == sc->rootlet_symbol)) &&
               (is_pair (cdr (expr)))) /* ((unlet) :abs) */
      {
        sym= cadr (expr);
        if ((is_symbol_and_keyword (sym)) || (is_quoted_symbol (sc, sym)))
          return_bool (sc,
                       opt_unlet_rootlet_ref (sc, alloc_opt_info (sc), head,
                                              (is_pair (sym)) ? cadr (sym) : keyword_symbol (sym), expr),
                       expr);
        return_false (sc, expr);
      }
      else return_false (sc, expr);
      if ((is_symbol (let)) && ((is_symbol_and_keyword (sym)) || (is_quoted_symbol (sc, sym)))) {
        const s7_pointer slot= s7_t_slot (sc, let);
        if (!is_slot (slot)) return_false (sc, expr);
        let= slot_value (slot);
        if ((!is_let (let)) || (has_let_ref_fallback (let))) return_false (sc, expr);
        sym   = (is_pair (sym)) ? cadr (sym) : keyword_symbol (sym);
        s_func= let_ref_p_pp (sc, let, sym);
      }
      else return_false (sc, expr);
    }
    else return_false (sc, expr);
  }
  if (is_c_function (s_func)) {
    opt_info* opc= alloc_opt_info (sc);
    switch (len) {
    case 1:
      return_bool (sc, p_ok (sc, opc, s_func, expr), expr);
    case 2:
      return_bool (sc,
                   ((p_i_ok (sc, opc, s_func, expr, sc->pc)) || (p_d_ok (sc, opc, s_func, expr, sc->pc)) ||
                    (p_p_ok (sc, opc, s_func, expr))),
                   expr);
    case 3:
      return_bool (sc, p_2x_ok (sc, opc, s_func, expr, sc->pc, form), expr);
    case 4:
      return_bool (sc, p_3x_ok (sc, opc, s_func, expr, sc->pc), expr);
    case 5:
      return_bool (sc, p_4x_ok (sc, opc, s_func, expr, sc->pc), expr);
    case 6:
      if (p_5x_ok (sc, opc, s_func, expr, sc->pc)) return_true (sc, expr);
      /* fall through */
    default:
      return_bool (sc, p_call_any_ok (sc, opc, s_func, expr, len), expr); /* >3D vector-set etc */
    }
  }
  else {
    if (is_closure (s_func)) {
      opt_info* opc= alloc_opt_info (sc);
      if (p_fx_any_ok (sc, opc, form)) return_true (sc, expr);
    }
    if (is_macro (s_func))
      return_false (sc, expr); /* macroexpand+cell_optimize here restarts the optimize process (this refers to
                                  int|float_optimize macro expansion) */
    if (!s_slot) return_false (sc, expr);
    return_bool (sc, p_implicit_ok (sc, s_slot, expr, len), expr);
  }
  return_false (sc, expr);
}

#if OPT_PRINT
bool
cell_optimize_with_line (s7_scheme* sc, s7_pointer expr, int line) {
  return ((cell_optimize_1 (sc, expr, line)) && (sc->pc < OPTS_SIZE));
}
#else
bool
cell_optimize (s7_scheme* sc, s7_pointer expr) {
  return ((cell_optimize_1 (sc, expr)) && (sc->pc < OPTS_SIZE));
}
#endif

s7_pfunc
s7_cell_optimize (s7_scheme* sc, s7_pointer expr, bool nv) {
  if (OPT_PRINT) fprintf (stderr, "   s7_cell_optimize %s\n", display (expr));
  sc->pc= 0;
  if ((cell_optimize (sc, expr)) && (sc->pc < OPTS_SIZE)) return ((nv) ? opt_cell_any_nv : opt_wrap_cell);
  return_null (sc, expr);
}
