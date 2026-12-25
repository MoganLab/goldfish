/* s7_optimizer_bool.c - Boolean optimizer for s7 Scheme interpreter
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
opt_bool_any (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  return ((q_call (o).fb (o)) ? sc->T : sc->F);
}

s7_pointer
opt_bool_any_nv (s7_scheme* sc) {
  opt_info* o= sc->opts[0];
  q_call (o).fb (o);
  return (NULL);
}

bool
p_to_b (opt_info* o) {
  return (q_temp (o).fp (o) != o->sc->F);
}

bool
opt_b_s (opt_info* o) {
  return (slot_value (q_arg1 (o).p) != o->sc->F);
}

bool
opt_bool_not_pair (s7_scheme* sc, s7_pointer expr) {
  s7_pointer slot;
  if (!is_symbol (expr)) return_false (sc, expr); /* i.e. use cell_optimize */
  slot= opt_simple_symbol (sc, expr);
  if ((slot) && (is_boolean (slot_value (slot)))) {
    opt_info* opc  = alloc_opt_info (sc);
    q_arg1 (opc).p = slot;
    q_call (opc).fb= opt_b_s;
    return_true (sc, expr);
  }
  return_false (sc, expr);
}

bool
opt_b_i_s (opt_info* o) {
  return (q_func (o).b_i_f (integer (slot_value (q_arg1 (o).p))));
}

bool
opt_b_i_f (opt_info* o) {
  return (q_func (o).b_i_f (q_i_func1_call (o)));
}

bool
opt_b_d_s (opt_info* o) {
  return (q_func (o).b_d_f (s7_real (slot_value (q_arg1 (o).p))));
} /* not s7test tmap */

bool
opt_b_d_f (opt_info* o) {
  return (q_func (o).b_d_f (q_d_func1_call (o)));
}

bool
opt_b_p_s (opt_info* o) {
  return (q_func (o).b_p_f (slot_value (q_arg1 (o).p)));
}

bool
opt_b_p_f (opt_info* o) {
  return (q_func (o).b_p_f (q_p_func1_call (o)));
} /* used in opt_if_nbp_s */

bool
opt_b_7p_s (opt_info* o) {
  return (q_func (o).b_7p_f (o->sc, slot_value (q_arg1 (o).p)));
}

bool
opt_b_7p_s_not (opt_info* o) {
  return (slot_value (q_arg1 (o).p) == o->sc->F);
} /* not s7test *shoot */

bool
opt_b_7p_f (opt_info* o) {
  return (q_func (o).b_7p_f (o->sc, q_p_func1_call (o)));
}

bool
opt_b_d_s_is_positive (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) > 0.0);
}

bool
opt_b_p_s_is_integer (opt_info* o) {
  return (s7_is_integer (slot_value (q_arg1 (o).p)));
} /* not s7test tmap */

bool
opt_b_p_s_is_pair (opt_info* o) {
  return (is_pair (slot_value (q_arg1 (o).p)));
}

bool
opt_b_p_f_is_string (opt_info* o) {
  return (s7_is_string (q_p_func1_call (o)));
}

bool
opt_b_7p_s_iter_at_end (opt_info* o) {
  return (iterator_is_at_end (slot_value (q_arg1 (o).p)));
}

bool
opt_b_7p_f_not (opt_info* o) {
  return ((q_p_func1_call (o)) == o->sc->F);
}

bool
b_idp_ok (s7_scheme* sc, const s7_pointer s_func, const s7_pointer form, const s7_pointer arg_type) {
  opt_info*     opc      = alloc_opt_info (sc);
  const int32_t cur_index= sc->pc;
  s7_pointer    expr     = car (form);

  if (((arg_type == sc->is_integer_symbol) || (arg_type == sc->is_byte_symbol)) && (just_ints (sc, form))) {
    const s7_b_i_t bif= s7_b_i_function (s_func);
    if (bif) {
      q_func (opc).b_i_f= bif;
      if (is_symbol (cadr (expr))) {
        q_arg1 (opc).p = s7_t_slot (sc, cadr (expr));
        q_call (opc).fb= opt_b_i_s;
        return_true (sc, expr);
      }
      q_func1_arg (opc).o1= sc->opts[sc->pc];
      if (int_optimize (sc, cdr (expr))) {
        opt_info* o1= sc->opts[sc->pc - 1];
        if ((car (expr) == sc->is_zero_symbol) && (q_call (o1).fi == opt_i_ii_sc) &&
            (q_func (o1).i_ii_f == modulo_i_ii_unchecked)) {
          q_call (opc).fb= opt_zero_mod;
          q_arg1 (opc).p = q_arg1 (o1).p;
          q_arg2 (opc).i = q_arg2 (o1).i;
          backup_pc (sc);
          return_true (sc, expr);
        }
        q_call (opc).fb = opt_b_i_f;
        q_func1 (opc).fi= q_func1_arg (opc).q_call (o1).fi;
        return_true (sc, expr);
      }
    }
  }
  else if ((arg_type == sc->is_float_symbol) && (just_floats (sc, form))) {
    const s7_b_d_t bdf= s7_b_d_function (s_func);
    if (bdf) {
      q_func (opc).b_d_f= bdf;
      if (is_symbol (cadr (expr))) {
        q_arg1 (opc).p = s7_t_slot (sc, cadr (expr));
        q_call (opc).fb= (bdf == positive_d) ? opt_b_d_s_is_positive : opt_b_d_s;
        return_true (sc, expr);
      }
      q_func1_arg (opc).o1= sc->opts[sc->pc];
      if (float_optimize (sc, cdr (expr))) {
        q_call (opc).fb = opt_b_d_f;
        q_func1 (opc).fd= q_func1_arg (opc).q_call (o1).fd;
        return_true (sc, expr);
      }
    }
  }
  sc->pc= cur_index;
  {
    s7_b_p_t  bpf = s7_b_p_function (s_func);
    s7_b_7p_t bpf7= NULL;
    if (!bpf) bpf7= s7_b_7p_function (s_func);
    if ((bpf) || (bpf7)) {
      if (bpf) q_func (opc).b_p_f= bpf;
      else q_func (opc).b_7p_f= bpf7;
      if (is_symbol (cadr (expr))) {
        const s7_pointer slot= opt_simple_symbol (sc, cadr (expr));
        if (!slot) return_false (sc, expr);
        q_arg1 (opc).p = slot;
        q_call (opc).fb= (bpf) ? ((bpf == s7_is_integer) ? opt_b_p_s_is_integer
                                                         : ((bpf == s7_is_pair) ? opt_b_p_s_is_pair : opt_b_p_s))
                               : (((bpf7 == iterator_is_at_end_b_7p) && (is_iterator (slot_value (slot))))
                                      ? opt_b_7p_s_iter_at_end
                                      : ((bpf7 == not_b_7p) ? opt_b_7p_s_not : opt_b_7p_s));
        return_true (sc, expr);
      }
      q_func1_arg (opc).o1= sc->opts[sc->pc];
      if (cell_optimize (sc, cdr (expr))) {
        q_call (opc).fb = (bpf)                ? ((bpf == s7_is_string) ? opt_b_p_f_is_string : opt_b_p_f)
                          : (bpf7 == not_b_7p) ? opt_b_7p_f_not
                                               : opt_b_7p_f;
        q_func1 (opc).fp= q_func1_arg (opc).q_call (o1).fp;
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_b_pp_sf (opt_info* o) {
  return (q_func (o).b_pp_f (slot_value (q_arg1 (o).p), q_p_func2_call (o)));
}

bool
opt_b_pp_fs (opt_info* o) {
  return (q_func (o).b_pp_f (q_p_func2_call (o), slot_value (q_arg2 (o).p)));
}

bool
opt_b_pp_ss (opt_info* o) {
  return (q_func (o).b_pp_f (slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

bool
opt_b_pp_sc (opt_info* o) {
  return (q_func (o).b_pp_f (slot_value (q_arg1 (o).p), q_arg2 (o).p));
}

bool
opt_b_pp_sfo (opt_info* o) {
  return (q_func (o).b_pp_f (slot_value (q_arg1 (o).p), q_func1 (o).p_p_f (o->sc, slot_value (q_arg2 (o).p))));
}

bool
opt_b_7pp_sf (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p), q_p_func2_call (o)));
}

bool
opt_b_7pp_fs (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, q_p_func2_call (o), slot_value (q_arg2 (o).p)));
}

bool
opt_b_7pp_ss (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

bool
opt_b_7pp_ss_lt (opt_info* o) {
  return (lt_b_7pp (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

bool
opt_b_7pp_ss_gt (opt_info* o) {
  return (gt_b_7pp (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

bool
opt_b_7pp_ss_char_lt (opt_info* o) {
  return (char_lt_b_7pp (o->sc, slot_value (q_arg1 (o).p), slot_value (q_arg2 (o).p)));
}

bool
opt_b_7pp_sc (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p), q_arg2 (o).p));
}

bool
opt_b_7pp_sfo (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p), q_func1 (o).p_p_f (o->sc, slot_value (q_arg2 (o).p))));
}

bool
opt_b_pp_sf_char_eq (opt_info* o) {
  return (slot_value (q_arg1 (o).p) == q_p_func2_call (o));
} /* lt above checks for char args */

bool
opt_b_7pp_ff (opt_info* o) {
  s7_pointer p= q_p_func3_call (o);
  return (q_func (o).b_7pp_f (o->sc, p, q_p_func2_call (o)));
}

bool
opt_b_pp_ff (opt_info* o) {
  s7_pointer p= q_p_func3_call (o);
  return (q_func (o).b_pp_f (p, q_p_func2_call (o)));
}

bool
opt_b_pp_ff_char_eq (opt_info* o) {
  return (q_p_func3_call (o) == q_p_func2_call (o));
}

bool
opt_b_pp_fc_char_eq (opt_info* o) {
  return (q_p_func3_call (o) == q_arg1 (o).p);
}

bool
opt_b_pp_fc (opt_info* o) {
  return (q_func (o).b_pp_f (q_p_func3_call (o), q_arg1 (o).p));
}

bool
opt_b_7pp_fc (opt_info* o) {
  return (q_func (o).b_7pp_f (o->sc, q_p_func3_call (o), q_arg1 (o).p));
}

bool
opt_b_7pp_car_sf (opt_info* o) {
  s7_pointer p= slot_value (q_arg2 (o).p);
  return (q_func (o).b_7pp_f (o->sc, slot_value (q_arg1 (o).p),
                              (is_pair (p)) ? car (p) : g_car (o->sc, set_plist_1 (o->sc, p))));
}

bool
b_pp_sf_combinable (s7_scheme* sc, opt_info* opc, bool bpf_case) {
  if ((sc->pc > 1) && (opc == sc->opts[sc->pc - 2])) {
    opt_info* o1= sc->opts[sc->pc - 1];
    if (q_call (o1).fp == opt_p_p_s) {
      q_arg2 (opc).p     = q_arg1 (o1).p;
      q_func1 (opc).p_p_f= q_func1 (o1).p_p_f;
      if (bpf_case) q_call (opc).fb= opt_b_pp_sfo;
      else if (q_func1 (opc).p_p_f == car_p_p)
        q_call (opc).fb=
            ((q_func (opc).b_7pp_f == s7_is_equal)
                 ? opt_car_equal_sf
                 : ((q_func (opc).b_7pp_f == s7_is_equivalent) ? opt_car_equivalent_sf : opt_b_7pp_car_sf));
      else
        q_call (opc).fb= ((q_func (opc).b_7pp_f == s7_is_equal)
                              ? opt_is_equal_sfo
                              : ((q_func (opc).b_7pp_f == s7_is_equivalent) ? opt_is_equivalent_sfo : opt_b_7pp_sfo));
      backup_pc (sc);
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

bool
opt_b_pp_ffo (opt_info* o) {
  s7_pointer b1= q_func1 (o).p_p_f (o->sc, slot_value (q_arg1 (o).p));
  return (q_func (o).b_pp_f (b1, q_func2 (o).p_p_f (o->sc, slot_value (q_arg2 (o).p))));
}

bool
opt_b_pp_ffo_is_eq (opt_info* o) {
  s7_pointer b1= q_func1 (o).p_p_f (o->sc, slot_value (q_arg1 (o).p));
  s7_pointer b2= q_func2 (o).p_p_f (o->sc, slot_value (q_arg2 (o).p));
  return ((b1 == b2) || ((is_unspecified (b1)) && (is_unspecified (b2))));
}

bool
opt_b_7pp_ffo (opt_info* o) {
  s7_pointer b1= q_func1 (o).p_p_f (o->sc, slot_value (q_arg1 (o).p));
  return (q_func (o).b_7pp_f (o->sc, b1, q_func2 (o).p_p_f (o->sc, slot_value (q_arg2 (o).p))));
}

bool
opt_b_cadr_cadr (opt_info* o) {
  s7_pointer p1= slot_value (q_arg1 (o).p);
  s7_pointer p2= slot_value (q_arg2 (o).p);
  p1           = ((is_pair (p1)) && (is_pair (cdr (p1)))) ? cadr (p1) : g_cadr (o->sc, set_plist_1 (o->sc, p1));
  p2           = ((is_pair (p2)) && (is_pair (cdr (p2)))) ? cadr (p2) : g_cadr (o->sc, set_plist_1 (o->sc, p2));
  return (q_func (o).b_7pp_f (o->sc, p1, p2));
}

bool
b_pp_ff_combinable (s7_scheme* sc, opt_info* opc, bool bpf_case) {
  if ((sc->pc > 2) && (opc == sc->opts[sc->pc - 3])) {
    opt_info *o1= sc->opts[sc->pc - 2], *o2= sc->opts[sc->pc - 1];
    if ((q_call (o1).fp == opt_p_p_s) && (q_call (o2).fp == opt_p_p_s)) {
      q_arg1 (opc).p     = q_arg1 (o1).p;
      q_func1 (opc).p_p_f= q_func1 (o1).p_p_f;
      q_arg2 (opc).p     = q_arg1 (o2).p;
      q_func2 (opc).p_p_f= q_func1 (o2).p_p_f;
      q_call (opc).fb    = (bpf_case)
                               ? ((q_func (opc).b_pp_f == s7_is_eq) ? opt_b_pp_ffo_is_eq : opt_b_pp_ffo)
                               : (((q_func2 (opc).p_p_f == cadr_p_p) && (q_func1 (opc).p_p_f == cadr_p_p)) ? opt_b_cadr_cadr
                                                                                                           : opt_b_7pp_ffo);
      sc->pc-= 2;
      return_true (sc, NULL);
    }
  }
  return_false (sc, NULL);
}

bool
b_pp_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2,
         bool bpf_case) {
  const int32_t cur_index= sc->pc;
  opt_info*     o1;
  /* v[3] is set when we get here */
  if ((is_symbol (arg1)) && (is_symbol (arg2))) {
    q_arg1 (opc).p= opt_simple_symbol (sc, arg1);
    q_arg2 (opc).p= opt_simple_symbol (sc, arg2);
    if ((q_arg1 (opc).p) && (q_arg2 (opc).p)) {
      const s7_b_7pp_t b7f= (bpf_case) ? NULL : q_func (opc).b_7pp_f;
      q_call (opc).fb=
          (bpf_case) ? opt_b_pp_ss
                     : ((b7f == lt_b_7pp)
                            ? opt_b_7pp_ss_lt
                            : ((b7f == gt_b_7pp) ? opt_b_7pp_ss_gt
                                                 : ((b7f == char_lt_b_7pp) ? opt_b_7pp_ss_char_lt : opt_b_7pp_ss)));
      return_true (sc, expr);
    }
  }
  if (is_symbol (arg1)) {
    q_arg1 (opc).p= opt_simple_symbol (sc, arg1);
    if (!q_arg1 (opc).p) return_false (sc, expr);
    if ((!is_symbol (arg2)) && (!is_pair (arg2))) {
      q_arg2 (opc).p = arg2;
      q_call (opc).fb= (bpf_case) ? opt_b_pp_sc : opt_b_7pp_sc;
      check_b_types (sc, opc, s_func, expr, opt_b_pp_sc);
      return_true (sc, expr);
    }
    if (cell_optimize (sc, cddr (expr))) {
      if (!b_pp_sf_combinable (sc, opc, bpf_case)) {
        q_func2_arg (opc).o1= sc->opts[cur_index];
        q_func2 (opc).fp    = q_func2_arg (opc).q_call (o1).fp;
        q_call (opc).fb     = (bpf_case) ? opt_b_pp_sf : opt_b_7pp_sf;
        check_b_types (sc, opc, s_func, expr, opt_b_pp_sf); /* this finds b_pp_unchecked cases */
        if ((q_func2 (opc).fp == opt_p_substring_uncopied_ssf) && (q_func (opc).b_pp_f == string_eq_b_unchecked))
          q_call (opc).fb= opt_substring_equal_sf; /*concordance.scm */
        else if (q_func (opc).b_pp_f == char_eq_b_unchecked) q_call (opc).fb= opt_b_pp_sf_char_eq;
      }
      return_true (sc, expr);
    }
    sc->pc= cur_index;
  }
  else if ((is_symbol (arg2)) && (is_pair (arg1))) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cdr (expr))) {
      q_arg2 (opc).p= s7_slot (sc, arg2); /* can be #<undefined> */
      if ((!is_slot (q_arg2 (opc).p)) || (has_methods (slot_value (q_arg2 (opc).p)))) return_false (sc, expr);
      q_func2 (opc).fp= q_func2_arg (opc).q_call (o1).fp;
      q_call (opc).fb = (bpf_case) ? opt_b_pp_fs : opt_b_7pp_fs;
      check_b_types (sc, opc, s_func, expr, opt_b_pp_fs);
      return_true (sc, expr);
    }
    sc->pc= cur_index;
  }
  o1= sc->opts[sc->pc]; /* used below opc->[8].o1 etc */
  if (cell_optimize (sc, cdr (expr))) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cddr (expr))) {
      if (b_pp_ff_combinable (sc, opc, bpf_case)) return_true (sc, expr);
      q_call (opc).fb     = (bpf_case) ? opt_b_pp_ff : opt_b_7pp_ff;
      q_func3_arg (opc).o1= o1;
      q_func3 (opc).fp    = q_call (o1).fp;
      q_func2 (opc).fp    = q_func2_arg (opc).q_call (o1).fp;
      check_b_types (sc, opc, s_func, expr, opt_b_pp_ff);
      if (q_func (opc).b_pp_f == char_eq_b_unchecked) {
        if (q_func2 (opc).fp ==
            opt_p_c) /* q_func2(opc).fp can be opt_p_c where q_func2_arg(opc).q_arg1(o1).p is the char */
        {
          q_call (opc).fb= opt_b_pp_fc_char_eq;
          q_arg1 (opc).p = q_func2_arg (opc).q_arg1 (o1).p;
        }
        else q_call (opc).fb= opt_b_pp_ff_char_eq;
      }
      else if (q_func2 (opc).fp == opt_p_c) {
        q_call (opc).fb= (q_call (opc).fb == opt_b_pp_ff)
                             ? opt_b_pp_fc
                             : opt_b_7pp_fc; /* can't use bpf_case here -- check_b_types can use the other form */
        q_arg1 (opc).p = q_func2_arg (opc).q_arg1 (o1).p;
      }
      return_true (sc, expr);
    }
  }
  return_false (sc, expr);
}

bool
opt_b_pi_fs (opt_info* o) {
  return (q_func4 (o).b_pi_f (o->sc, q_p_func2_call (o), integer (slot_value (q_arg1 (o).p))));
}

bool
opt_b_pi_fs_num_eq (opt_info* o) {
  return (num_eq_b_pi (o->sc, q_p_func2_call (o), integer (slot_value (q_arg1 (o).p))));
}

bool
opt_b_pi_fc (opt_info* o) {
  return (q_func4 (o).b_pi_f (o->sc, q_p_func2_call (o), q_arg1 (o).i));
}

bool
opt_b_pi_ff (opt_info* o) {
  s7_pointer p= q_p_func2_call (o);
  return (q_func4 (o).b_pi_f (o->sc, p, q_i_func3_call (o)));
}

bool
b_pi_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg2) {
  const s7_b_pi_t bpif= s7_b_pi_function (s_func); /* perhaps add vector-ref/equal? */
  if (bpif) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (cell_optimize (sc, cdr (expr))) {
      opt_info* o1        = sc->opts[sc->pc];
      q_func4 (opc).b_pi_f= bpif;
      q_func2 (opc).fp    = q_func2_arg (opc).q_call (o1).fp;
      if (is_symbol (arg2)) {
        q_arg1 (opc).p = s7_t_slot (sc, arg2); /* slot checked in opt_arg_type */
        q_call (opc).fb= (bpif == num_eq_b_pi) ? opt_b_pi_fs_num_eq : opt_b_pi_fs;
        return_true (sc, expr);
      }
      if (is_t_integer (arg2)) {
        q_arg1 (opc).i = integer (arg2);
        q_call (opc).fb= opt_b_pi_fc;
        return_true (sc, expr);
      }
      if (int_optimize (sc, cddr (expr))) {
        q_call (opc).fb     = opt_b_pi_ff;
        q_func3_arg (opc).o1= o1;
        q_func3 (opc).fp    = q_call (o1).fp;
        return_true (sc, expr);
      }
    }
  }
  return_false (sc, expr);
}

bool
opt_b_dd_ss (opt_info* o) {
  return (q_func (o).b_dd_f (real (slot_value (q_arg1 (o).p)), real (slot_value (q_arg2 (o).p))));
}

bool
opt_b_dd_ss_lt (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) < real (slot_value (q_arg2 (o).p)));
}

bool
opt_b_dd_ss_gt (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) > real (slot_value (q_arg2 (o).p)));
}

bool
opt_b_dd_sc (opt_info* o) {
  return (q_func (o).b_dd_f (real (slot_value (q_arg1 (o).p)), q_arg2 (o).x));
}

bool
opt_b_dd_sc_lt (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) < q_arg2 (o).x);
}

bool
opt_b_dd_sc_geq (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) >= q_arg2 (o).x);
}

bool
opt_b_dd_sc_eq (opt_info* o) {
  return (real (slot_value (q_arg1 (o).p)) == q_arg2 (o).x);
}

bool
opt_b_dd_sf (opt_info* o) {
  return (q_func (o).b_dd_f (real (slot_value (q_arg1 (o).p)), q_d_func2_call (o)));
}

bool
opt_b_dd_fs (opt_info* o) {
  return (q_func (o).b_dd_f (q_d_func2_call (o), real (slot_value (q_arg2 (o).p))));
}

bool
opt_b_dd_fs_gt (opt_info* o) {
  return (q_d_func2_call (o) > real (slot_value (q_arg2 (o).p)));
}

bool
opt_b_dd_fc (opt_info* o) {
  return (q_func (o).b_dd_f (q_d_func2_call (o), q_arg2 (o).x));
}

bool
opt_b_dd_fc_gt (opt_info* o) {
  return (q_d_func2_call (o) > q_arg2 (o).x);
}

bool
opt_b_dd_ff (opt_info* o) {
  s7_double x1= q_d_func2_call (o);
  s7_double x2= q_d_func3_call (o);
  return (q_func (o).b_dd_f (x1, x2));
}

bool
b_dd_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1,
         s7_pointer arg2) {
  const s7_b_dd_t bif      = s7_b_dd_function (s_func);
  const int32_t   cur_index= sc->pc;
  if (!bif) return_false (sc, expr);
  q_func (opc).b_dd_f= bif;
  if (is_symbol (arg1)) {
    q_arg1 (opc).p= s7_t_slot (sc, arg1);
    if (is_symbol (arg2)) {
      q_arg2 (opc).p = s7_t_slot (sc, arg2);
      q_call (opc).fb= (bif == lt_b_dd) ? opt_b_dd_ss_lt : ((bif == gt_b_dd) ? opt_b_dd_ss_gt : opt_b_dd_ss);
      return_true (sc, expr);
    }
    if (is_t_real (arg2)) {
      q_arg2 (opc).x = s7_number_to_real (sc, arg2);
      q_call (opc).fb= (bif == lt_b_dd) ? opt_b_dd_sc_lt
                                        : ((bif == geq_b_dd) ? opt_b_dd_sc_geq
                                                             : ((bif == num_eq_b_dd) ? opt_b_dd_sc_eq : opt_b_dd_sc));
      return_true (sc, expr);
    }
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
      q_call (opc).fb = opt_b_dd_sf;
      return_true (sc, expr);
    }
  }
  sc->pc              = cur_index;
  q_func2_arg (opc).o1= sc->opts[sc->pc];
  if (float_optimize (sc, cdr (expr))) {
    q_func2 (opc).fd= q_func2_arg (opc).q_call (o1).fd;
    if (is_symbol (arg2)) {
      q_arg2 (opc).p = s7_t_slot (sc, arg2);
      q_call (opc).fb= (bif == gt_b_dd) ? opt_b_dd_fs_gt : opt_b_dd_fs;
      return_true (sc, expr);
    }
    if (is_small_real (arg2)) {
      q_arg2 (opc).x = s7_number_to_real (sc, arg2);
      q_call (opc).fb= (bif == gt_b_dd) ? opt_b_dd_fc_gt : opt_b_dd_fc;
      return_true (sc, expr);
    }
    q_func3_arg (opc).o1= sc->opts[sc->pc];
    if (float_optimize (sc, cddr (expr))) {
      q_func3 (opc).fd= q_func3_arg (opc).q_call (o1).fd;
      q_call (opc).fb = opt_b_dd_ff;
      return_true (sc, expr);
    }
  }
  sc->pc= cur_index;
  return_false (sc, expr);
}

bool
opt_b_ii_ss (opt_info* o) {
  return (q_func (o).b_ii_f (integer (slot_value (q_arg1 (o).p)), integer (slot_value (q_arg2 (o).p))));
}

bool
opt_b_ii_ss_lt (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) < integer (slot_value (q_arg2 (o).p)));
}

bool
opt_b_ii_ss_gt (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) > integer (slot_value (q_arg2 (o).p)));
}

bool
opt_b_ii_ss_leq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) <= integer (slot_value (q_arg2 (o).p)));
}

bool
opt_b_ii_ss_geq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) >= integer (slot_value (q_arg2 (o).p)));
}

bool
opt_b_ii_ss_eq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) == integer (slot_value (q_arg2 (o).p)));
}

bool
opt_b_ii_sc (opt_info* o) {
  return (q_func (o).b_ii_f (integer (slot_value (q_arg1 (o).p)), q_arg2 (o).i));
}

bool
opt_b_ii_sc_lt (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) < q_arg2 (o).i);
}

bool
opt_b_ii_sc_leq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) <= q_arg2 (o).i);
}

bool
opt_b_ii_sc_gt (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) > q_arg2 (o).i);
}

bool
opt_b_ii_sc_geq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) >= q_arg2 (o).i);
}

bool
opt_b_ii_sc_eq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) == q_arg2 (o).i);
}

bool
opt_b_ii_sc_lt_2 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) < 2);
}

bool
opt_b_ii_sc_lt_1 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) < 1);
}

bool
opt_b_ii_sc_lt_0 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) < 0);
}

bool
opt_b_ii_sc_leq_0 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) <= 0);
}

bool
opt_b_ii_sc_gt_0 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) > 0);
}

bool
opt_b_ii_sc_geq_0 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) >= 0);
}

bool
opt_b_ii_sc_eq_0 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) == 0);
}

bool
opt_b_ii_sc_eq_1 (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) == 1);
}

bool
opt_b_7ii_ss (opt_info* o) {
  return (q_func (o).b_7ii_f (o->sc, integer (slot_value (q_arg1 (o).p)), integer (slot_value (q_arg2 (o).p))));
}

bool
opt_b_7ii_sc (opt_info* o) {
  return (q_func (o).b_7ii_f (o->sc, integer (slot_value (q_arg1 (o).p)), q_arg2 (o).i));
}

bool
opt_b_7ii_sc_bit (opt_info* o) {
  return ((integer (slot_value (q_arg1 (o).p)) & ((s7_int) (1LL << q_arg2 (o).i))) != 0);
}

bool
opt_b_ii_ff (opt_info* o) {
  s7_int i1= q_i_func2_call (o);
  s7_int i2= q_i_func3_call (o);
  return (q_func (o).b_ii_f (i1, i2));
}

bool
opt_b_ii_fs (opt_info* o) {
  return (q_func (o).b_ii_f (q_i_func2_call (o), integer (slot_value (q_arg2 (o).p))));
}

bool
opt_b_ii_sf (opt_info* o) {
  return (q_func (o).b_ii_f (integer (slot_value (q_arg1 (o).p)), q_i_func2_call (o)));
}

bool
opt_b_ii_sf_eq (opt_info* o) {
  return (integer (slot_value (q_arg1 (o).p)) == q_i_func2_call (o));
}

bool
opt_b_ii_fc (opt_info* o) {
  return (q_func (o).b_ii_f (q_i_func2_call (o), q_arg2 (o).i));
}

bool
opt_b_ii_fc_eq (opt_info* o) {
  return (q_i_func2_call (o) == q_arg2 (o).i);
}

bool
b_ii_ok (s7_scheme* sc, opt_info* opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1,
         s7_pointer arg2) {
  const s7_b_ii_t bif = s7_b_ii_function (s_func);
  s7_b_7ii_t      b7if= NULL;
  if (!bif) {
    b7if= s7_b_7ii_function (s_func);
    if (!b7if) return_false (sc, expr);
  }
  if (bif) q_func (opc).b_ii_f= bif;
  else q_func (opc).b_7ii_f= b7if;
  if (is_symbol (arg1)) {
    q_arg1 (opc).p= s7_t_slot (sc, arg1);
    if (is_symbol (arg2)) {
      q_arg2 (opc).p= s7_t_slot (sc, arg2);
      q_call (opc).fb=
          (bif == lt_b_ii)
              ? opt_b_ii_ss_lt
              : ((bif == leq_b_ii)
                     ? opt_b_ii_ss_leq
                     : ((bif == gt_b_ii)
                            ? opt_b_ii_ss_gt
                            : ((bif == geq_b_ii)
                                   ? opt_b_ii_ss_geq
                                   : ((bif == num_eq_b_ii) ? opt_b_ii_ss_eq : ((bif) ? opt_b_ii_ss : opt_b_7ii_ss)))));
      return_true (sc, expr);
    }
    if (is_t_integer (arg2)) {
      const s7_int i2= integer (arg2);
      q_arg2 (opc).i = i2;
      q_call (opc).fb=
          (bif == num_eq_b_ii)
              ? ((i2 == 0) ? opt_b_ii_sc_eq_0 : ((i2 == 1) ? opt_b_ii_sc_eq_1 : opt_b_ii_sc_eq))
              : ((bif == lt_b_ii)
                     ? ((i2 == 0) ? opt_b_ii_sc_lt_0
                                  : ((i2 == 1) ? opt_b_ii_sc_lt_1 : ((i2 == 2) ? opt_b_ii_sc_lt_2 : opt_b_ii_sc_lt)))
                     : ((bif == gt_b_ii)
                            ? ((i2 == 0) ? opt_b_ii_sc_gt_0 : opt_b_ii_sc_gt)
                            : ((bif == leq_b_ii)
                                   ? ((i2 == 0) ? opt_b_ii_sc_leq_0 : opt_b_ii_sc_leq)
                                   : ((bif == geq_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_geq_0 : opt_b_ii_sc_geq)
                                                        : (((b7if == logbit_b_7ii) && (i2 >= 0) && (i2 < S7_INT_BITS))
                                                               ? opt_b_7ii_sc_bit
                                                               : ((bif) ? opt_b_ii_sc : opt_b_7ii_sc))))));
      return_true (sc, expr);
    }
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if ((bif) && (int_optimize (sc, cddr (expr)))) {
      q_call (opc).fb = (bif == num_eq_b_ii) ? opt_b_ii_sf_eq : opt_b_ii_sf;
      q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
      return_true (sc, expr);
    }
    return_false (sc, expr);
  }
  if (!bif) return_false (sc, expr);

  if (is_symbol (arg2)) {
    q_func2_arg (opc).o1= sc->opts[sc->pc];
    if (!int_optimize (sc, cdr (expr))) return_false (sc, expr);
    q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
    q_arg2 (opc).p  = s7_t_slot (sc, arg2);
    q_call (opc).fb = opt_b_ii_fs;
    return_true (sc, expr);
  }
  q_func2_arg (opc).o1= sc->opts[sc->pc];
  if (int_optimize (sc, cdr (expr))) {
    q_func2 (opc).fi= q_func2_arg (opc).q_call (o1).fi;
    if (is_t_integer (arg2)) {
      q_arg2 (opc).i = integer (arg2);
      q_call (opc).fb= (bif == num_eq_b_ii) ? opt_b_ii_fc_eq : opt_b_ii_fc;
      return_true (sc, expr);
    }
    q_func3_arg (opc).o1= sc->opts[sc->pc];
    if (int_optimize (sc, cddr (expr))) {
      q_func3 (opc).fi= q_func3_arg (opc).q_call (o1).fi;
      q_call (opc).fb = opt_b_ii_ff;
      return_true (sc, expr);
    }
  }
  return_false (sc, expr);
}

bool
opt_b_or_and (s7_scheme* sc, s7_pointer expr, int32_t len, int32_t is_and) {
  opt_info*  opc= alloc_opt_info (sc);
  s7_pointer p  = cdr (expr);
  if (len == 3) {
    opt_info* o1= sc->opts[sc->pc];
    if (bool_optimize_nw (sc, cdr (expr))) {
      opt_info* o2= sc->opts[sc->pc];
      if (bool_optimize_nw (sc, cddr (expr))) {
        q_func2_arg (opc).o1= o2;
        q_func2 (opc).fb    = q_call (o2).fb;
        q_call (opc).fb     = (is_and) ? opt_and_bb : opt_or_bb;
        q_arg1 (opc).o1     = o1;
        q_func (opc).fb     = q_call (o1).fb;
        return_true (sc, expr);
      }
    }
    return_false (sc, expr);
  }
  q_arg1 (opc).i= (len - 1);
  for (int32_t i= 0; (is_pair (p)) && (i < 12); i++, p= cdr (p)) {
    q_bool_call (opc, i).o1= sc->opts[sc->pc];
    if (!bool_optimize_nw (sc, p)) break;
  }
  if (!is_null (p)) return_false (sc, expr);
  q_call (opc).fb= (is_and) ? opt_and_any_b : opt_or_any_b;
  return_true (sc, expr);
}

bool
opt_b_and (s7_scheme* sc, s7_pointer expr, int32_t len) {
  return (opt_b_or_and (sc, expr, len, true));
}

bool
opt_b_or (s7_scheme* sc, s7_pointer expr, int32_t len) {
  return (opt_b_or_and (sc, expr, len, false));
}

bool
bool_optimize_nw_1 (s7_scheme* sc, s7_pointer form) {
  const s7_pointer expr= car (form);
  s7_pointer       head, s_func= NULL;
  s7_int           len;
  if (!is_pair (expr)) /* wrap constants/symbols */
    return_bool (sc, opt_bool_not_pair (sc, expr), expr);

  head= car (expr);
  len = s7_list_length (sc, expr);
  if (is_symbol (head)) {
    if ((is_syntactic_symbol (head)) || (is_syntactic_pair (expr))) {
      if (head == sc->and_symbol) return_bool (sc, opt_b_and (sc, expr, len), expr);
      if (head == sc->or_symbol) return_bool (sc, opt_b_or (sc, expr, len), expr);
      return_false (sc, expr);
    }
    s_func= lookup_unexamined (sc, head);
  }
  else if (is_c_function (head)) s_func= head;
  else return_false (sc, expr);

  if (!s_func) return_false (sc, expr);
  if (is_c_function (s_func)) {
    if ((is_symbol (head)) &&
        (!is_global (head))) /* (float-vector? (block)) -- both safe c_funcs, but this is a method invocation */
      return_false (sc, expr);
    switch (len) {
    case 2:
      return_bool (sc, b_idp_ok (sc, s_func, form, opt_arg_type (sc, cdr (expr))), form);
    case 3: {
      s7_pointer arg1= cadr (expr), arg2= caddr (expr);
      s7_pointer sig1     = opt_arg_type (sc, cdr (expr));
      s7_pointer sig2     = opt_arg_type (sc, cddr (expr));
      opt_info*  opc      = alloc_opt_info (sc);
      int32_t    cur_index= sc->pc;
      s7_b_7pp_t bpf7     = NULL;
      s7_b_pp_t  bpf;

      if ((sig2 == sc->is_integer_symbol) || (sig2 == sc->is_byte_symbol)) {
        if (((sig1 == sc->is_integer_symbol) || (sig1 == sc->is_byte_symbol)) &&
            (b_ii_ok (sc, opc, s_func, expr, arg1, arg2)))
          return_true (sc, expr);
        sc->pc= cur_index;
        if (b_pi_ok (sc, opc, s_func, expr, arg2)) return_true (sc, expr);
        sc->pc= cur_index;
      }

      if ((sig1 == sc->is_float_symbol) && (sig2 == sc->is_float_symbol) &&
          (b_dd_ok (sc, opc, s_func, expr, arg1, arg2)))
        return_true (sc, expr);
      sc->pc= cur_index;

      bpf= s7_b_pp_function (s_func);
      if (!bpf) bpf7= s7_b_7pp_function (s_func);
      if ((bpf) || (bpf7)) {
        if (bpf) q_func (opc).b_pp_f= bpf;
        else q_func (opc).b_7pp_f= bpf7;
        return (b_pp_ok (sc, opc, s_func, expr, arg1, arg2, bpf));
      }
    } break;
    default:
      break;
    }
  }
  return_false (sc, expr);
}

bool
bool_optimize_nw (s7_scheme* sc, s7_pointer expr) {
  return ((bool_optimize_nw_1 (sc, expr)) && (sc->pc < OPTS_SIZE));
}

bool
bool_optimize (s7_scheme* sc, s7_pointer expr) {
  const int32_t start= sc->pc;
  opt_info*     wrapper;
  if (OPT_PRINT) fprintf (stderr, "     bool_optimize %s\n", display (expr));
  if (bool_optimize_nw (sc, expr)) return_true (sc, expr);
  sc->pc = start;
  wrapper= sc->opts[start];
  if (!cell_optimize (sc, expr)) return_false (sc, expr);
  if (q_temp (wrapper).fp) /* (when (+ i 1) ...) */
    return_false (sc, expr);
  q_temp (wrapper).fp= q_call (wrapper).fp;
  q_call (wrapper).fb= p_to_b;
  return_true (sc, expr);
}

s7_pfunc
s7_bool_optimize (s7_scheme* sc, s7_pointer expr) {
  sc->pc= 0;
  if ((bool_optimize (sc, expr)) && (sc->pc < OPTS_SIZE)) return_success (sc, opt_bool_any, expr);
  return_null (sc, expr);
}
