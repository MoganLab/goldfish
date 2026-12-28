/* s7_fx.c - fast-path expression evaluators (fx_*) extracted from s7.c
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#include "s7_internal.h"
static inline s7_pointer fx_inline_lookup_from(s7_scheme *sc, const s7_pointer symbol, s7_pointer let)
{
  /* splitting out the no-sc WITH_GCC case made no difference in speed, same if using s7_int id = symbol_id(symbol) */
  if (let_id(let) == symbol_id(symbol))
    return(local_value(symbol));
  if (let_id(let) > symbol_id(symbol)) /* let is newer so look back in the outlet chain */
    {
      do {let = let_outlet(let);} while (let_id(let) > symbol_id(symbol));
      if (let_id(let) == symbol_id(symbol))
	return(local_value(symbol));
    }
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if (slot_symbol(slot) == symbol)
	return(slot_value(slot));

  if (is_slot(global_slot(symbol)))
    return(global_value(symbol));
#if WITH_GCC && ((!__cplusplus) || (!__clang__))
  return(NULL); /* much faster than various alternatives */
#else
  return(unbound_variable(sc, symbol)); /* only use of sc */
#endif
}

#define t_lookup(Sc, Symbol, Expr) slot_value(let_slots(Sc->curlet))
#define u_lookup(Sc, Symbol, Expr) slot_value(next_slot(let_slots(Sc->curlet)))
#define v_lookup(Sc, Symbol, Expr) slot_value(next_slot(next_slot(let_slots(Sc->curlet))))
#define T_lookup(Sc, Symbol, Expr) slot_value(let_slots(let_outlet(Sc->curlet)))
#define U_lookup(Sc, Symbol, Expr) slot_value(next_slot(let_slots(let_outlet(Sc->curlet))))
#define V_lookup(Sc, Symbol, Expr) slot_value(next_slot(next_slot(let_slots(let_outlet(Sc->curlet)))))
#define o_lookup(Sc, Symbol, Expr) fx_inline_lookup_from(Sc, Symbol, let_outlet(Sc->curlet))
#define s_lookup(Sc, Sym, Expr) lookup(Sc, Sym)
#define g_lookup(Sc, Sym, Expr) fx_lookup_global(Sc, Sym)


#include "s7_fx.h"
#include <stdio.h>
#include <stdlib.h>
static const char *fx_recent[16];
static int fx_recent_i = 0;
static unsigned long fx_guard_total = 0;
static void fx_guard_tick(const char *name) {
  fx_guard_total++;
  fx_recent[fx_recent_i++ % 16] = name;
  if (fx_guard_total % 50000000UL == 0) {
    fprintf(stderr, "\nFX GUARD SAMPLE total=%lu recent:", fx_guard_total);
    for (int i = 15; i >= 0; i--) fprintf(stderr, " -> %s", fx_recent[(fx_recent_i - 1 - i) % 16]);
    fprintf(stderr, "\n");
    fflush(stderr);
    if (fx_guard_total > 150000000UL) exit(99);
  }
}

s7_pointer add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer mutable_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
s7_pointer g_num_eq(s7_scheme *sc, s7_pointer args);
static inline bool fx_add_ovf(s7_int a, s7_int b, s7_int *out) { *out = (s7_int)((s7_uint)a + (s7_uint)b); return (b > 0 && *out < a) || (b < 0 && *out > a); }
static inline bool fx_sub_ovf(s7_int a, s7_int b, s7_int *out) { *out = (s7_int)((s7_uint)a - (s7_uint)b); return (b > 0 && *out > a) || (b < 0 && *out < a); }
#define s7i_fx_add_checked(a, b, o) fx_add_ovf((a), (b), (o))
#define s7i_fx_subtract_checked(a, b, o) fx_sub_ovf((a), (b), (o))
void s7i_fx_set_gc_protected2(s7_scheme *sc, s7_pointer p);
#define s7i_fx_gc_protect_2_via_stack(Sc, X, Y) do { gc_protect_via_stack((Sc), (X)); s7i_fx_set_gc_protected2((Sc), (Y)); } while (0)
s7_pointer s7i_fxb2_s7_length(s7_scheme *sc, s7_pointer obj);
s7_int s7i_fxb2_c_object_length_to_int(s7_scheme *sc, s7_pointer obj);
s7_pointer s7i_fxb2_let_ref(s7_scheme *sc, s7_pointer let, s7_pointer sym);
s7_pointer s7i_fxb2_safe_list_if_possible(s7_scheme *sc, s7_int num_args);
s7_pointer s7i_fxb2_make_list(s7_scheme *sc, s7_int len, s7_pointer init);











bool s7i_fxb_num_eq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_num_eq(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_g_add_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t loc);
s7_pointer s7i_fxb_g_add_x1_1(s7_scheme *sc, s7_pointer x, int32_t pos);
s7_pointer s7i_fxb_minus_c1(s7_scheme *sc, s7_pointer x);
s7_pointer s7i_fxb_g_subtract_2f(s7_scheme *sc, s7_pointer args);
int32_t s7i_fxb_closure_length(s7_scheme *sc, s7_pointer clo);
s7_pointer s7i_fxb_g_mul_xf(s7_scheme *sc, s7_pointer x, s7_double y, int32_t num);
s7_pointer s7i_fxb_g_mul_xi(s7_scheme *sc, s7_pointer x, s7_int n, int32_t loc);
s7_pointer s7i_fxb_multiply_if_overflow_to_real_wrapped(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer s7i_fxb_wrap_complex(s7_scheme *sc, s7_double rl, s7_double im);
s7_pointer s7i_fxb_add_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fxb_g_greater_xi(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_g_leq_xi(s7_scheme *sc, s7_pointer args);
bool s7i_fxb_lt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fxb_g_less_xf(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_g_less_xi(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_g_geq_xf(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_g_geq_xi(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_fxb_x_hash_table_ref_ss(s7_scheme *sc, s7_pointer table, s7_pointer key);
s7_pointer s7i_fxb_find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
bool s7i_fxb_geq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fxb_multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fxb_subtract_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fxb_g_add_xi(s7_scheme *sc, s7_pointer x, s7_int y, int32_t loc);
s7_pointer s7i_fxb_g_sub_xi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer s7i_fxb_subtract_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer s7i_fxb_add_if_overflow_to_real_or_big_integer(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer s7i_fxb_add_slot_unchecked_no_local_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer s7i_fxb_add_slot_at_end_no_local(s7_scheme *sc, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
bool s7i_fxb_gen_type_match(s7_scheme *sc, s7_pointer val, uint8_t typ);
s7_pointer s7i_fxb_update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val);
s7_pointer s7i_fxb_update_let_with_two_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2);
s7_pointer s7i_fxb_update_let_with_three_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3);
s7_pointer s7i_fx_lookup_global(s7_scheme *sc, s7_pointer sym);
static inline s7_pointer fx_lookup_global(s7_scheme *sc, s7_pointer sym) { return (is_defined_global(sym)) ? global_value(sym) : s7i_fx_lookup_global(sc, sym); }
s7_pointer s7i_fx_wrap_integer(s7_scheme *sc, s7_int n);
double s7i_fx_s7_next_random(s7_pointer r);
s7_int s7i_fx_let_length(s7_scheme *sc, s7_pointer let);
s7_pointer s7i_fx_remainder_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer s7i_fx_leq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fx_lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fx_gt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fx_geq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fx_make_ratio(s7_scheme *sc, s7_int a, s7_int b);
s7_int s7i_fx_remainder_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_pointer s7i_fx_remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer s7i_fx_let_ref_p_pp(s7_scheme *sc, s7_pointer let, s7_pointer sym);
s7_pointer s7i_fx_hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key);
s7_pointer s7i_fx_t_vector_fill(s7_pointer vec, s7_pointer obj);
s7_pointer s7i_fx_gc_protected1(s7_scheme *sc);
s7_pointer s7i_fx_gc_protected2(s7_scheme *sc);
s7_pointer s7i_fx_gc_protected3(s7_scheme *sc);
void s7i_fx_set_gc_protected2(s7_scheme *sc, s7_pointer p);
void s7i_fx_set_gc_protected3(s7_scheme *sc, s7_pointer p);
extern s7_pointer eof_object;
s7_pointer s7i_a_number_string(void);
s7_pointer s7i_an_input_port_string_obj(void);
s7_pointer s7i_fx_a_sequence_string(void);
#include <math.h>
#include <stdint.h>

s7_pointer fx_c(s7_scheme *sc, s7_pointer arg)        { fx_guard_tick("fx_c");return(arg);}
s7_pointer fx_q(s7_scheme *sc, s7_pointer arg)        { fx_guard_tick("fx_q");return(cadr(arg));}
s7_pointer fx_unsafe_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_unsafe_s");return(lookup_checked(sc, T_Sym(arg)));}

s7_pointer fx_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_s");return(lookup(sc, T_Sym(arg)));}
s7_pointer fx_g(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_g");return((is_defined_global(arg)) ? global_value(arg) : lookup(sc, arg));}
s7_pointer fx_o(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_o");return(o_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_t");return(t_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_u(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_u");return(u_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_v(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_v");return(v_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_T(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_T");return(T_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_U(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_U");return(U_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_V(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_V");return(V_lookup(sc, T_Sym(arg), arg));}
s7_pointer fx_c_nc(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_nc");return(fn_call(sc, arg));}
s7_pointer fx_c_0c(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_0c");return(fn_proc(arg)(sc, sc->nil));}
s7_pointer fx_cons_cc(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_cc");return(cons(sc, cadr(arg), opt1_con(cdr(arg))));}
s7_pointer fx_curlet(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_curlet");return(s7_curlet(sc));}

#define fx_c_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(fn_proc(arg)(sc, with_list_t1(sc, Lookup(sc, cadr(arg), arg)))); \
  }

fx_c_any(fx_c_s, s_lookup)
fx_c_any(fx_c_g, g_lookup)
fx_c_any(fx_c_t, t_lookup)
fx_c_any(fx_c_u, u_lookup)
fx_c_any(fx_c_v, v_lookup)
fx_c_any(fx_c_o, o_lookup)
fx_c_any(fx_c_T, T_lookup)
fx_c_any(fx_c_V, V_lookup)

s7_pointer fx_c_g_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_g_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, s7i_fx_lookup_global(sc, cadr(arg))));}
s7_pointer fx_c_s_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_s_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, lookup(sc, cadr(arg))));}
s7_pointer fx_c_o_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_o_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, o_lookup(sc, cadr(arg), arg)));}
s7_pointer fx_c_t_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_t_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg)));}
s7_pointer fx_c_u_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_u_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, u_lookup(sc, cadr(arg), arg)));}
s7_pointer fx_c_v_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_v_direct");return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, v_lookup(sc, cadr(arg), arg)));}


#define fx_car_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  {							\
    s7_pointer val = Lookup(sc, cadr(arg), arg);        \
    return((is_pair(val)) ? car(val) : g_car(sc, set_plist_1(sc, val))); \
  }
  /* using car_p_p(val) here is exactly the same in speed according to callgrind, also opt3_sym(arg) for cadr(arg) */

fx_car_any(fx_car_s, s_lookup)
fx_car_any(fx_car_t, t_lookup)
fx_car_any(fx_car_u, u_lookup)
fx_car_any(fx_car_o, o_lookup)
fx_car_any(fx_car_T, T_lookup)
fx_car_any(fx_car_U, U_lookup)


#define fx_cdr_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  {							\
    s7_pointer val = Lookup(sc, cadr(arg), arg);					\
    return((is_pair(val)) ? cdr(val) : g_cdr(sc, set_plist_1(sc, val))); \
  }

fx_cdr_any(fx_cdr_s, s_lookup)
fx_cdr_any(fx_cdr_t, t_lookup)
fx_cdr_any(fx_cdr_u, u_lookup)
fx_cdr_any(fx_cdr_v, v_lookup)
fx_cdr_any(fx_cdr_o, o_lookup)
fx_cdr_any(fx_cdr_T, T_lookup)
fx_cdr_any(fx_cdr_U, U_lookup)


#define fx_cadr_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg)\
  { \
    s7_pointer val = Lookup(sc, cadr(arg), arg); \
    return(((is_pair(val)) && (is_pair(cdr(val)))) ? cadr(val) : g_cadr(sc, set_plist_1(sc, val))); \
  }

fx_cadr_any(fx_cadr_s, s_lookup)
fx_cadr_any(fx_cadr_t, t_lookup)
fx_cadr_any(fx_cadr_u, u_lookup)
fx_cadr_any(fx_cadr_o, o_lookup)


#define fx_cddr_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg)\
  { \
    s7_pointer val = Lookup(sc, cadr(arg), arg); \
    return(((is_pair(val)) && (is_pair(cdr(val)))) ? cddr(val) : g_cddr(sc, set_plist_1(sc, val))); \
  }

fx_cddr_any(fx_cddr_s, s_lookup)
fx_cddr_any(fx_cddr_t, t_lookup)
fx_cddr_any(fx_cddr_u, u_lookup)
fx_cddr_any(fx_cddr_o, o_lookup)


s7_pointer fx_num_eq_xi_1(s7_scheme *sc, s7_pointer args, s7_pointer val, s7_int y)
{
  if ((S7_DEBUGGING) && (is_t_integer(val))) fprintf(stderr, "%s[%d]: %s is an integer\n", __func__, __LINE__, display(val));
  switch (type(val))
    {
    case T_REAL:    return(make_boolean(sc, real(val) == y));
    case T_RATIO:
    case T_COMPLEX:
    case T_EXACT_COMPLEX: return(sc->F);
    default: return(method_or_bust_pp(sc, val, sc->num_eq_symbol, val, cadr(args), s7i_a_number_string(), 1));
    }
  return(sc->T);
}

s7_pointer fx_num_eq_s0f(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = lookup(sc, cadr(arg));
  if (is_t_real(val)) return(make_boolean(sc, real(val) == 0.0));
  return(make_boolean(sc, s7i_fxb_num_eq_b_7pp(sc, val, real_zero)));
}

#define fx_num_eq_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer args = cdr(arg); \
    s7_pointer val = Lookup(sc, car(args), arg); \
    s7_int y = integer(cadr(args)); \
    return((is_t_integer(val)) ? make_boolean(sc, integer(val) == y) : \
           ((is_t_real(val)) ? make_boolean(sc, real(val) == y) : fx_num_eq_xi_1(sc, args, val, y))); \
}

fx_num_eq_si_any(fx_num_eq_si, s_lookup)
fx_num_eq_si_any(fx_num_eq_ti, t_lookup)
fx_num_eq_si_any(fx_num_eq_ui, u_lookup)
fx_num_eq_si_any(fx_num_eq_vi, v_lookup)
fx_num_eq_si_any(fx_num_eq_Ti, T_lookup)
fx_num_eq_si_any(fx_num_eq_oi, o_lookup)

#define fx_num_eq_s0_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer val = Lookup(sc, cadr(arg), arg); \
    return((is_t_integer(val)) ? make_boolean(sc, integer(val) == 0) : fx_num_eq_xi_1(sc, cdr(arg), val, 0)); \
  }

fx_num_eq_s0_any(fx_num_eq_s0, s_lookup)
fx_num_eq_s0_any(fx_num_eq_t0, t_lookup)
fx_num_eq_s0_any(fx_num_eq_u0, u_lookup)
fx_num_eq_s0_any(fx_num_eq_v0, v_lookup)

s7_pointer fx_num_eq_0s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = lookup(sc, opt3_sym(arg)); /* opt3_sym: caddr(arg) -- this actually makes a measurable difference in callgrind! */
  return((is_t_integer(val)) ? make_boolean(sc, integer(val) == 0) : g_num_eq(sc, set_plist_2(sc, val, int_zero)));
}


s7_pointer fx_random_i(s7_scheme *sc, s7_pointer arg)
{
  return(make_integer(sc, (s7_int)(integer(cadr(arg)) * s7i_fx_s7_next_random(sc->default_random_state))));
}

s7_pointer fx_random_i_wrapped(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_fx_wrap_integer(sc, (s7_int)(integer(cadr(arg)) * s7i_fx_s7_next_random(sc->default_random_state))));
}

s7_pointer fx_add_i_random(s7_scheme *sc, s7_pointer arg)
{
  s7_int x = integer(cadr(arg));
  s7_int y = opt3_int(cdr(arg)); /* cadadr */
  return(make_integer(sc, x + (s7_int)(y * s7i_fx_s7_next_random(sc->default_random_state)))); /* (+ -1 (random 1)) -- placement of the (s7_int) cast matters! */
}

s7_pointer fx_add_sf(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_sf");return(s7i_fxb_g_add_xf(sc, lookup(sc, cadr(arg)), real(opt1_con(cdr(arg))), 1));}
s7_pointer fx_add_fs(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_fs");return(s7i_fxb_g_add_xf(sc, lookup(sc, caddr(arg)), real(cadr(arg)), 2));}
s7_pointer fx_add_tf(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_tf");return(s7i_fxb_g_add_xf(sc, t_lookup(sc, cadr(arg), arg), real(opt1_con(cdr(arg))), 1));}
s7_pointer fx_add_ft(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_ft");return(s7i_fxb_g_add_xf(sc, t_lookup(sc, caddr(arg), arg), real(cadr(arg)), 2));}


#define fx_add_s1_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if ((is_t_integer(x))) return(make_integer(sc, integer(x) + 1)); \
    return(s7i_fxb_g_add_x1_1(sc, x, 1)); /* arg=(+ x 1) */ \
  }

fx_add_s1_any(fx_add_s1, s_lookup)
fx_add_s1_any(fx_add_t1, t_lookup)
fx_add_s1_any(fx_add_u1, u_lookup)
fx_add_s1_any(fx_add_v1, v_lookup)
fx_add_s1_any(fx_add_T1, T_lookup)
fx_add_s1_any(fx_add_U1, U_lookup)
fx_add_s1_any(fx_add_V1, V_lookup)


#define fx_add_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    const s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if ((is_t_integer(x))) \
      { \
        if (HAVE_OVERFLOW_CHECKS) \
  	  { \
  	    s7_int val = 0; \
  	      return(make_integer(sc, val)); \
  	  } \
        else return(make_integer(sc, integer(x) + integer(opt1_con(cdr(arg))))); \
      } \
    return(add_p_pp(sc, x, opt1_con(cdr(arg)))); /* caddr(arg) */ \
  }

fx_add_si_any(fx_add_si, s_lookup)
fx_add_si_any(fx_add_ti, t_lookup)

s7_pointer fx_add_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_ss");return(add_p_pp(sc, s_lookup(sc, cadr(arg), arg), s_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_ts");return(add_p_pp(sc, t_lookup(sc, cadr(arg), arg), s_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_tu");return(add_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_ut(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_ut");return(add_p_pp(sc, u_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_uv(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_uv");return(add_p_pp(sc, u_lookup(sc, cadr(arg), arg), v_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_us(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_us");return(add_p_pp(sc, u_lookup(sc, cadr(arg), arg), s_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_add_vu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_vu");return(add_p_pp(sc, v_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}

#define fx_subtract_s1_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if ((is_t_integer(x))) return(make_integer(sc, integer(x) - 1)); \
    return(s7i_fxb_minus_c1(sc, x)); \
  }
/* overflow check here slows tleft by about 35 out of ca 750, parallel add case does not check
 * (define most-negative-fixnum (*s7* 'most-negative-fixnum))
 * (display (let ((f (lambda () (let ((S (- most-negative-fixnum 1))) S)))) (f))) (newline)
 * -> 9223372036854775807 or (checked) -9223372036854776000.0
 */

fx_subtract_s1_any(fx_subtract_s1, s_lookup)
fx_subtract_s1_any(fx_subtract_t1, t_lookup)
fx_subtract_s1_any(fx_subtract_u1, u_lookup)
fx_subtract_s1_any(fx_subtract_v1, v_lookup)
fx_subtract_s1_any(fx_subtract_T1, T_lookup)
fx_subtract_s1_any(fx_subtract_U1, U_lookup)


#define fx_subtract_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    const s7_pointer x = Lookup(sc, cadr(arg), arg);	\
    if ((is_t_integer(x))) \
      { \
        if (HAVE_OVERFLOW_CHECKS) \
  	  { \
  	    s7_int val = 0; \
  	      return(make_integer(sc, val)); \
  	  } \
        else return(make_integer(sc, integer(x) - integer(opt1_con(cdr(arg))))); \
      } \
    return(subtract_p_pp(sc, x, opt1_con(cdr(arg)))); /* caddr(arg) */ \
  }

fx_subtract_si_any(fx_subtract_si, s_lookup)
fx_subtract_si_any(fx_subtract_ti, t_lookup)
fx_subtract_si_any(fx_subtract_ui, u_lookup)


#define fx_subtract_sf_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if (is_t_real(x)) \
      return(make_real(sc, real(x) - real(opt1_con(cdr(arg)))));       /* caddr(arg) */ \
    return(s7i_fxb_g_subtract_2f(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */ \
  }

fx_subtract_sf_any(fx_subtract_sf, s_lookup)
fx_subtract_sf_any(fx_subtract_tf, t_lookup)


#define fx_subtract_ss_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) {return(subtract_p_pp(sc, Lookup1(sc, cadr(arg), arg), Lookup2(sc, opt1_sym(cdr(arg)), arg)));}

fx_subtract_ss_any(fx_subtract_ss, s_lookup, s_lookup)
fx_subtract_ss_any(fx_subtract_ts, t_lookup, s_lookup)
fx_subtract_ss_any(fx_subtract_tu, t_lookup, u_lookup)
fx_subtract_ss_any(fx_subtract_ut, u_lookup, t_lookup)
fx_subtract_ss_any(fx_subtract_us, u_lookup, s_lookup)


s7_pointer fx_subtract_fs(s7_scheme *sc, s7_pointer arg)
{
  const s7_double n = real(cadr(arg));
  const s7_pointer x = lookup(sc, caddr(arg));
  switch (type(x))
    {
    case T_INTEGER: return(make_real(sc, n - integer(x)));
    case T_RATIO:   return(make_real(sc, n - (s7_double)fraction(x)));
    case T_REAL:    return(make_real(sc, n - real(x)));
    case T_COMPLEX: return(make_complex_not_0i(sc, n - real_part(x), -imag_part(x)));
    case T_EXACT_COMPLEX: return(subtract_p_pp(sc, cadr(arg), x));
    default:
      return(method_or_bust_pp(sc, x, sc->subtract_symbol, cadr(arg), x, s7i_a_number_string(), 2));
    }
  return(x);
}

#define fx_is_eq_sc_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(make_boolean(sc, Lookup(sc, cadr(arg), arg) == opt1_con(cdr(arg)))); /* fx_choose checks that the second arg is not unspecified */ \
  }

fx_is_eq_sc_any(fx_is_eq_sc, s_lookup)
fx_is_eq_sc_any(fx_is_eq_tc, t_lookup)
fx_is_eq_sc_any(fx_is_eq_uc, u_lookup)


#define fx_is_eq_car_sq_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer a = cdr(arg); \
    s7_pointer lst = Lookup(sc, opt3_sym(a), arg); \
    return(make_boolean(sc, (is_pair(lst)) ? (car(lst) == opt2_con(a)) : s7_is_eq(g_car(sc, set_plist_1(sc, lst)), opt2_con(a)))); \
  }

fx_is_eq_car_sq_any(fx_is_eq_car_sq, s_lookup)
fx_is_eq_car_sq_any(fx_is_eq_car_tq, t_lookup)


s7_pointer fx_is_eq_caar_sq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer a = cdr(arg);
  s7_pointer lst = lookup(sc, opt3_sym(a));
  if ((is_pair(lst)) && (is_pair(car(lst))))
    return(make_boolean(sc, caar(lst) == opt2_con(a)));
  return(make_boolean(sc, s7_is_eq(g_caar(sc, set_plist_1(sc, lst)), opt2_con(a))));
}

s7_pointer fx_not_is_eq_car_sq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer lst = lookup(sc, opt1_sym(cdr(arg)));
  if (is_pair(lst))
    return(make_boolean(sc, car(lst) != opt3_con(cdr(arg))));
  return(make_boolean(sc, !s7_is_eq(g_car(sc, set_plist_1(sc, lst)), opt3_con(cdr(arg)))));
}

#define fx_is_pair_car_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return((is_pair(p)) ? make_boolean(sc, is_pair(car(p))) : g_is_pair(sc, set_plist_1(sc, g_car(sc, set_plist_1(sc, p))))); \
  }

fx_is_pair_car_s_any(fx_is_pair_car_s, s_lookup)
fx_is_pair_car_s_any(fx_is_pair_car_t, t_lookup)


#define fx_is_pair_cdr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return((is_pair(p)) ? make_boolean(sc, is_pair(cdr(p))) : g_is_pair(sc, set_plist_1(sc, g_cdr(sc, set_plist_1(sc, p))))); \
  }

fx_is_pair_cdr_s_any(fx_is_pair_cdr_s, s_lookup)
fx_is_pair_cdr_s_any(fx_is_pair_cdr_t, t_lookup)
fx_is_pair_cdr_s_any(fx_is_pair_cdr_u, u_lookup)


#define fx_is_pair_cadr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return(((is_pair(p)) && (is_pair(cdr(p)))) ? make_boolean(sc, is_pair(cadr(p))) : g_is_pair(sc, set_plist_1(sc, g_cadr(sc, set_plist_1(sc, p))))); \
  }

fx_is_pair_cadr_s_any(fx_is_pair_cadr_s, s_lookup)
fx_is_pair_cadr_s_any(fx_is_pair_cadr_t, t_lookup)


#define fx_is_pair_cddr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return(((is_pair(p)) && (is_pair(cdr(p)))) ? make_boolean(sc, is_pair(cddr(p))) : g_is_pair(sc, set_plist_1(sc, g_cddr(sc, set_plist_1(sc, p))))); \
  }

fx_is_pair_cddr_s_any(fx_is_pair_cddr_s, s_lookup)
fx_is_pair_cddr_s_any(fx_is_pair_cddr_t, t_lookup)


#define fx_is_null_cdr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return((is_pair(p)) ? make_boolean(sc, is_null(cdr(p))) : g_is_null(sc, set_plist_1(sc, g_cdr(sc, set_plist_1(sc, p))))); \
  }

fx_is_null_cdr_s_any(fx_is_null_cdr_s, s_lookup)
fx_is_null_cdr_s_any(fx_is_null_cdr_t, t_lookup)


#define fx_is_null_cadr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return(((is_pair(p)) && (is_pair(cdr(p)))) ? make_boolean(sc, is_null(cadr(p))) : g_is_null(sc, set_plist_1(sc, g_cadr(sc, set_plist_1(sc, p))))); \
  }

fx_is_null_cadr_s_any(fx_is_null_cadr_s, s_lookup)
fx_is_null_cadr_s_any(fx_is_null_cadr_t, t_lookup)


#define fx_is_null_cddr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return(((is_pair(p)) && (is_pair(cdr(p)))) ? make_boolean(sc, is_null(cddr(p))) : g_is_null(sc, set_plist_1(sc, g_cddr(sc, set_plist_1(sc, p))))); \
  }

fx_is_null_cddr_s_any(fx_is_null_cddr_s, s_lookup)
fx_is_null_cddr_s_any(fx_is_null_cddr_t, t_lookup)


#define fx_is_symbol_cadr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup(sc, opt3_sym(arg), arg); \
    return(((is_pair(p)) && (is_pair(cdr(p)))) ? make_boolean(sc, is_symbol(cadr(p))) : g_is_symbol(sc, set_plist_1(sc, g_cadr(sc, set_plist_1(sc, p))))); \
  }

fx_is_symbol_cadr_s_any(fx_is_symbol_cadr_s, s_lookup)
fx_is_symbol_cadr_s_any(fx_is_symbol_cadr_t, t_lookup)

s7_pointer fx_is_symbol_car_t(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = t_lookup(sc, opt3_sym(arg), arg);
  return(make_boolean(sc, (is_pair(val)) ? is_symbol(car(val)) : is_symbol(g_car(sc, set_plist_1(sc, val)))));
}

s7_pointer fx_floor_sqrt_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = lookup(sc, opt3_sym(arg));
  if (!negative_b_7p(sc, p))
    return(make_integer(sc, (s7_int)floor(sqrt(s7_number_to_real_with_location(sc, p, sc->sqrt_symbol)))));
  return(floor_p_p(sc, sqrt_p_p(sc, p)));
}


s7_pointer fx_is_positive_u(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num = u_lookup(sc, cadr(arg), arg);
  if (is_t_integer(num)) return(make_boolean(sc, integer(num) > 0));
  return(make_boolean(sc, positive_b_7p(sc, num)));
}

s7_pointer fx_is_zero_u(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_zero_u");return(make_boolean(sc, zero_b_7p(sc, u_lookup(sc, cadr(arg), arg))));}

#define fx_real_part_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    return((is_t_complex(x)) ? make_real(sc, real_part(x)) : real_part_p_p(sc, x)); \
  }

fx_real_part_s_any(fx_real_part_s, s_lookup)
fx_real_part_s_any(fx_real_part_t, t_lookup)

#define fx_imag_part_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    return((is_t_complex(x)) ? make_real(sc, imag_part(x)) : imag_part_p_p(sc, x)); \
  }

fx_imag_part_s_any(fx_imag_part_s, s_lookup)
fx_imag_part_s_any(fx_imag_part_t, t_lookup) /* not used in current timing tests */

#define fx_iterate_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer iter = Lookup(sc, cadr(arg), arg); \
    if (is_iterator(iter)) \
      return((iterator_next(iter))(sc, iter)); \
    return(method_or_bust_p(sc, iter, sc->iterate_symbol, sc->type_names[T_ITERATOR])); \
  }

fx_iterate_s_any(fx_iterate_s, s_lookup)
fx_iterate_s_any(fx_iterate_o, o_lookup)
fx_iterate_s_any(fx_iterate_T, T_lookup)

s7_pointer fx_read_char_0(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer port = s7_current_input_port(sc);
  if (!port) return(eof_object);
  if (!is_input_port(port))
    return(method_or_bust_p(sc, port, sc->read_char_symbol, s7i_an_input_port_string_obj()));
  return(chars[port_read_character(port)(sc, port)]);
}

s7_pointer fx_length_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_length_s");return(s7i_fxb2_s7_length(sc, lookup(sc, cadr(arg))));}
s7_pointer fx_length_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_length_t");return(s7i_fxb2_s7_length(sc, t_lookup(sc, cadr(arg), arg)));}

s7_pointer fx_num_eq_length_i(s7_scheme *sc, s7_pointer arg)
{
  /* avoid make_integer (and telescope opts), we get here with car=length expr, cadr=int */
  const s7_int ilen = integer(opt3_con(arg)); /* is_t_integer checked in fx_choose */
  const s7_pointer val = lookup(sc, opt3_sym(cdr(arg)));

  switch (type(val))
    {
    case T_PAIR:       return(make_boolean(sc, s7_list_length(sc, val) == ilen));
    case T_NIL:        return(make_boolean(sc, ilen == 0));
    case T_STRING:     return(make_boolean(sc, string_length(val) == ilen));
    case T_HASH_TABLE: return(make_boolean(sc, (hash_table_size(val)) == (s7_uint)ilen));
    case T_C_OBJECT:   return(make_boolean(sc, s7i_fxb2_c_object_length_to_int(sc, val) == ilen));
    case T_LET:        return(make_boolean(sc, s7i_fx_let_length(sc, val) == ilen));
    case T_ITERATOR:
      {
	s7_pointer len = s7i_fxb2_s7_length(sc, iterator_sequence(val));
	return(make_boolean(sc, (is_t_integer(len)) && (integer(len) == ilen)));
      }
    case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_COMPLEX_VECTOR:
      return(make_boolean(sc, vector_length(val) == ilen));
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (has_active_methods(sc, val))
	return(make_boolean(sc, s7i_fxb_closure_length(sc, val) == ilen));
      /* fall through */
    default:
      sole_arg_wrong_type_error_nr(sc, sc->length_symbol, val, s7i_fx_a_sequence_string());
      /* here we already lost because we checked for the length above */
    }
  return(sc->F);
}

s7_pointer fx_less_length_i(s7_scheme *sc, s7_pointer arg)
{
  const s7_int ilen = integer(opt3_con(arg));    /* caddr(arg) */
  const s7_pointer val = lookup(sc, opt3_sym(cdr(arg)));  /* cadadr(arg) */

  switch (type(val))
    {
    case T_PAIR:       return(make_boolean(sc, s7_list_length(sc, val) < ilen));
    case T_NIL:        return(make_boolean(sc, ilen > 0));
    case T_STRING:     return(make_boolean(sc, string_length(val) < ilen));
    case T_HASH_TABLE: return(make_boolean(sc, (hash_table_size(val)) < (s7_uint)ilen)); /* was <=? -- changed 15-Dec-15, then again 6-Jan-17: mask is len-1 */
    case T_C_OBJECT:   return(make_boolean(sc, s7i_fxb2_c_object_length_to_int(sc, val) < ilen));
    case T_LET:        return(make_boolean(sc, s7i_fx_let_length(sc, val) < ilen));  /* this works because let_length handles the length method itself! */
    case T_ITERATOR:
      {
	s7_pointer len = s7i_fxb2_s7_length(sc, iterator_sequence(val));
	return(make_boolean(sc, (is_t_integer(len)) && (integer(len) < ilen)));
      }
    case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_COMPLEX_VECTOR:
      return(make_boolean(sc, vector_length(val) < ilen));
    case T_CLOSURE: case T_CLOSURE_STAR:
      if (has_active_methods(sc, val))
	return(make_boolean(sc, s7i_fxb_closure_length(sc, val) < ilen));
      /* fall through */
    default:
      sole_arg_wrong_type_error_nr(sc, sc->length_symbol, val, s7i_fx_a_sequence_string()); /* no check method here because we checked above */
    }
  return(sc->F);
}

s7_pointer fx_is_null_s(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_s");return((is_null(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_null_o(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_o");return((is_null(o_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);} /* very few hits */
s7_pointer fx_is_null_t(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_t");return((is_null(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_null_u(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_u");return((is_null(u_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_null_v(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_v");return((is_null(v_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_null_T(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_null_T");return((is_null(T_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_symbol_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_symbol_s");return((is_symbol(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_symbol_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_symbol_t");return((is_symbol(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_symbol_u(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_symbol_u");return((is_symbol(u_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_eof_s(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_eof_s");return((lookup(sc, cadr(arg)) == eof_object) ? sc->T : sc->F);}
s7_pointer fx_is_eof_t(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_eof_t");return((t_lookup(sc, cadr(arg), arg) == eof_object) ? sc->T : sc->F);}
s7_pointer fx_is_eof_u(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_eof_u");return((u_lookup(sc, cadr(arg), arg) == eof_object) ? sc->T : sc->F);}
s7_pointer fx_is_type_s(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_type_s");return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(lookup(sc, cadr(arg)))));}
s7_pointer fx_is_type_t(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_type_t");return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(t_lookup(sc, cadr(arg), arg))));}
s7_pointer fx_is_type_u(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_type_u");return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(u_lookup(sc, cadr(arg), arg))));}
s7_pointer fx_is_integer_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_integer_s");return((is_t_integer(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_integer_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_integer_t");return((is_t_integer(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_string_s(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_string_s");return((is_string(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_string_t(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_string_t");return((is_string(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_procedure_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_procedure_s");return((is_procedure(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_procedure_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_procedure_t");return((is_procedure(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_pair_s(s7_scheme *sc, s7_pointer arg)      { fx_guard_tick("fx_is_pair_s");return((is_pair(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_pair_t(s7_scheme *sc, s7_pointer arg)      { fx_guard_tick("fx_is_pair_t");return((is_pair(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_pair_u(s7_scheme *sc, s7_pointer arg)      { fx_guard_tick("fx_is_pair_u");return((is_pair(u_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_pair_v(s7_scheme *sc, s7_pointer arg)      { fx_guard_tick("fx_is_pair_v");return((is_pair(v_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_keyword_s(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_is_keyword_s");return((is_symbol_and_keyword(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_vector_s(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_vector_s");return((is_any_vector(lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_is_vector_t(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_is_vector_t");return((is_any_vector(t_lookup(sc, cadr(arg), arg))) ? sc->T : sc->F);}
s7_pointer fx_is_proper_list_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_is_proper_list_s");return((s7_is_proper_list(sc, lookup(sc, cadr(arg)))) ? sc->T : sc->F);}
s7_pointer fx_not_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_not_s");return(make_boolean(sc, is_false(sc, lookup(sc, cadr(arg)))));}
s7_pointer fx_not_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_not_t");return(make_boolean(sc, is_false(sc, t_lookup(sc, cadr(arg), arg))));}
s7_pointer fx_not_o(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_not_o");return(make_boolean(sc, is_false(sc, o_lookup(sc, cadr(arg), arg))));}
s7_pointer fx_not_is_pair_s(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_pair_s");return((is_pair(lookup(sc, opt3_sym(arg)))) ? sc->F : sc->T);}
s7_pointer fx_not_is_pair_t(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_pair_t");return((is_pair(t_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}
s7_pointer fx_not_is_pair_u(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_pair_u");return((is_pair(u_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}
s7_pointer fx_not_is_pair_v(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_pair_v");return((is_pair(v_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}
s7_pointer fx_not_is_null_s(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_null_s");return((is_null(lookup(sc, opt3_sym(arg)))) ? sc->F : sc->T);}
s7_pointer fx_not_is_null_t(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_null_t");return((is_null(t_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}
s7_pointer fx_not_is_null_u(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_not_is_null_u");return((is_null(u_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}
s7_pointer fx_not_is_symbol_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_not_is_symbol_s");return((is_symbol(lookup(sc, opt3_sym(arg)))) ? sc->F : sc->T);}
s7_pointer fx_not_is_symbol_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_not_is_symbol_t");return((is_symbol(t_lookup(sc, opt3_sym(arg), arg))) ? sc->F : sc->T);}

#define fx_c_sc_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, Lookup(sc, cadr(arg), arg)); \
    set_car(sc->t2_2, opt1_con(cdr(arg))); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_sc_any(fx_c_sc, s_lookup)
fx_c_sc_any(fx_c_tc, t_lookup)
fx_c_sc_any(fx_c_uc, u_lookup)  /* few hits */
fx_c_sc_any(fx_c_vc, v_lookup)
fx_c_sc_any(fx_c_oc, o_lookup)


s7_pointer fx_c_sc_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_sc_direct");return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_c_si_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_si_direct");return(((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)), integer(opt1_con(cdr(arg)))));}
s7_pointer fx_c_ti_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_ti_direct");return(((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg), integer(opt1_con(cdr(arg)))));}
s7_pointer fx_c_ti_remainder(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_ti_remainder");return(s7i_fx_remainder_p_pi(sc, t_lookup(sc, cadr(arg), arg), integer(opt1_con(cdr(arg)))));}
s7_pointer fx_c_tc_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_tc_direct");return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg), opt1_con(cdr(arg))));}
s7_pointer fx_vector_ref_tc(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vector_ref_tc");return(vector_ref_p_pi(sc, t_lookup(sc, cadr(arg), arg), integer(opt1_con(cdr(arg)))));}
  /* tc happens a lot, but others almost never */

s7_pointer fx_memq_sc(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_memq_sc");return(memq_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_memq_sc_3(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_memq_sc_3");return(memq_3_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_memq_tc(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_memq_tc");return(memq_p_pp(sc, t_lookup(sc, cadr(arg), arg), opt1_con(cdr(arg))));}
s7_pointer fx_leq_sc(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_leq_sc");return(s7i_fx_leq_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_lt_sc(s7_scheme *sc, s7_pointer arg)     { fx_guard_tick("fx_lt_sc");return(s7i_fx_lt_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_gt_sc(s7_scheme *sc, s7_pointer arg)     { fx_guard_tick("fx_gt_sc");return(s7i_fx_gt_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_geq_sc(s7_scheme *sc, s7_pointer arg)    { fx_guard_tick("fx_geq_sc");return(s7i_fx_geq_p_pp(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}
s7_pointer fx_list_sc(s7_scheme *sc, s7_pointer arg)   { fx_guard_tick("fx_list_sc");return(list_2(sc, lookup(sc, cadr(arg)), opt1_con(cdr(arg))));}

#define fx_char_eq_sc_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer c = Lookup(sc, cadr(arg), arg); \
    if (c == opt1_con(cdr(arg))) return(sc->T); \
    if (is_character(c)) return(sc->F); \
    return(method_or_bust(sc, cadr(arg), sc->char_eq_symbol, cdr(arg), sc->type_names[T_CHARACTER], 1)); \
  }

fx_char_eq_sc_any(fx_char_eq_sc, s_lookup)
fx_char_eq_sc_any(fx_char_eq_tc, t_lookup)


#define fx_c_cs_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, opt1_con(cdr(arg)));                  /* cadr(arg) or cadadr */ \
    set_car(sc->t2_2, Lookup(sc, caddr(arg), arg)); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_cs_any(fx_c_cs, s_lookup)
fx_c_cs_any(fx_c_ct, t_lookup)
fx_c_cs_any(fx_c_cu, u_lookup)


s7_pointer fx_c_ct_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, opt1_con(cdr(arg)), t_lookup(sc, caddr(arg), arg)));
}

s7_pointer fx_cons_cs(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_cs");return(cons(sc, opt1_con(cdr(arg)), lookup(sc, caddr(arg))));}
s7_pointer fx_cons_ct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_ct");return(cons(sc, opt1_con(cdr(arg)), t_lookup(sc, caddr(arg), arg)));}


#define fx_c_ss_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, Lookup1(sc, cadr(arg), arg)); \
    set_car(sc->t2_2, Lookup2(sc, opt1_sym(cdr(arg)), arg)); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
}

fx_c_ss_any(fx_c_ss, s_lookup, s_lookup)
fx_c_ss_any(fx_c_st, s_lookup, t_lookup)
fx_c_ss_any(fx_c_ts, t_lookup, s_lookup)
fx_c_ss_any(fx_c_tu, t_lookup, u_lookup)
fx_c_ss_any(fx_c_uv, u_lookup, v_lookup)
fx_c_ss_any(fx_c_tU, t_lookup, U_lookup)

s7_pointer fx_memq_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_memq_ss");return(memq_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_memq_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_memq_tu");return(memq_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_assq_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_assq_ss");return(assq_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_vref_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_ss");return(s7i_vector_ref_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_vref_st(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_st");return(s7i_vector_ref_p_pp(sc, lookup(sc, cadr(arg)), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_vref_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_ts");return(s7i_vector_ref_p_pp(sc, t_lookup(sc, cadr(arg), arg), s_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_vref_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_tu");return(s7i_vector_ref_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_vref_ot(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_ot");return(s7i_vector_ref_p_pp(sc, o_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_vref_gt(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_vref_gt");return(s7i_vector_ref_p_pp(sc, s7i_fx_lookup_global(sc, cadr(arg)), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_sref_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_sref_ss");return(string_ref_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_sref_su(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_sref_su");return(string_ref_p_pp(sc, lookup(sc, cadr(arg)), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_cons_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_ss");return(cons(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_cons_st(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_st");return(cons(sc, s_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_cons_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_ts");return(cons(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_cons_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_tu");return(cons(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_cons_tU(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_tU");return(cons(sc, t_lookup(sc, cadr(arg), arg), U_lookup(sc, opt1_sym(cdr(arg)), arg)));}
/* static s7_pointer fx_cons_Ts(s7_scheme *sc, s7_pointer arg) {return(cons(sc, T_lookup(sc, cadr(arg), arg), s_lookup(sc, opt1_sym(cdr((arg)), arg)));} */

#define fx_c_ss_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, Lookup1(sc, cadr(arg), arg), Lookup2(sc, opt1_sym(cdr(arg)), arg))); \
  }

fx_c_ss_direct_any(fx_c_ss_direct, s_lookup, s_lookup)
fx_c_ss_direct_any(fx_c_ts_direct, t_lookup, s_lookup)
fx_c_ss_direct_any(fx_c_tu_direct, t_lookup, u_lookup)
fx_c_ss_direct_any(fx_c_st_direct, s_lookup, t_lookup)
fx_c_ss_direct_any(fx_c_gt_direct, g_lookup, t_lookup)
fx_c_ss_direct_any(fx_c_tU_direct, t_lookup, U_lookup)

s7_pointer fx_multiply_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_ss");return(multiply_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_multiply_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_ts");return(multiply_p_pp(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
/* static s7_pointer fx_multiply_Ts(s7_scheme *sc, s7_pointer arg) {return(multiply_p_pp(sc, T_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));} */
s7_pointer fx_multiply_fs(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_fs");return(s7i_fxb_g_mul_xf(sc, lookup(sc, caddr(arg)), real(cadr(arg)), 2));}
s7_pointer fx_multiply_sf(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_sf");return(s7i_fxb_g_mul_xf(sc, lookup(sc, cadr(arg)), real(opt1_con(cdr(arg))), 1));}
s7_pointer fx_multiply_tf(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_tf");return(s7i_fxb_g_mul_xf(sc, t_lookup(sc, cadr(arg), arg), real(opt1_con(cdr(arg))), 1));}
s7_pointer fx_multiply_si(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_si");return(s7i_fxb_g_mul_xi(sc, lookup(sc, cadr(arg)), integer(opt1_con(cdr(arg))), 1));}
s7_pointer fx_multiply_ti(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_ti");return(s7i_fxb_g_mul_xi(sc, t_lookup(sc, cadr(arg), arg), integer(opt1_con(cdr(arg))), 1));}
s7_pointer fx_multiply_ui(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_ui");return(s7i_fxb_g_mul_xi(sc, u_lookup(sc, cadr(arg), arg), integer(opt1_con(cdr(arg))), 1));}
s7_pointer fx_multiply_is(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_is");return(s7i_fxb_g_mul_xi(sc, lookup(sc, caddr(arg)), integer(cadr(arg)), 2));}
s7_pointer fx_multiply_it(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_it");return(s7i_fxb_g_mul_xi(sc, t_lookup(sc, caddr(arg), arg), integer(cadr(arg)), 2));}
s7_pointer fx_multiply_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_multiply_tu");return(multiply_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}

s7_pointer fx_sqr_1(s7_scheme *sc, s7_pointer x)
{
  if (is_t_real(x)) return(make_real(sc, real(x) * real(x)));

  switch (type(x))
    {
#if HAVE_OVERFLOW_CHECKS
    case T_INTEGER:
      {
	s7_int val;
	if (multiply_overflow(integer(x), integer(x), &val))
	  {
	    if (WITH_WARNINGS) s7_warn(sc, 128, "integer sqr overflow: (* %" ld64 " %" ld64 ")\n", integer(x), integer(x));
	    return(make_real(sc, (long_double)integer(x) * (long_double)integer(x)));
	  }
	return(make_integer(sc, val));
      }
    case T_RATIO:
      {
	s7_int num, den;
	if ((multiply_overflow(numerator(x), numerator(x), &num)) ||
	    (multiply_overflow(denominator(x), denominator(x), &den)))
	  return(make_real(sc, fraction(x) * fraction(x)));
	return(make_ratio_with_div_check(sc, sc->multiply_symbol, num, den));
      }
#else
    case T_INTEGER: return(make_integer(sc, integer(x) * integer(x)));
    case T_RATIO:   return(s7i_fx_make_ratio(sc, numerator(x) * numerator(x), denominator(x) * denominator(x)));
#endif
    case T_REAL:    return(make_real(sc, real(x) * real(x)));
    case T_COMPLEX: return(make_complex(sc, real_part(x) * real_part(x) - imag_part(x) * imag_part(x), 2.0 * real_part(x) * imag_part(x)));
    case T_EXACT_COMPLEX: return(multiply_p_pp(sc, x, x));
    default:        return(method_or_bust_pp(sc, x, sc->multiply_symbol, x, x, s7i_a_number_string(), 1));
    }
  return(x);
}

s7_pointer fx_sqr_wrapped(s7_scheme *sc, s7_pointer x)
{
  if (is_t_real(x)) return(wrap_real(sc, real(x) * real(x)));
  if (is_t_integer(x))
    return(s7i_fxb_multiply_if_overflow_to_real_wrapped(sc, integer(x), integer(x)));
  if (is_t_complex(x))
    return(s7i_fxb_wrap_complex(sc, real_part(x) * real_part(x) - imag_part(x) * imag_part(x), 2.0 * real_part(x) * imag_part(x)));
  return(fx_sqr_1(sc, x));
}

s7_pointer fx_sqr_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_sqr_s");return(fx_sqr_1(sc, lookup(sc, cadr(arg))));}
s7_pointer fx_sqr_t(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_sqr_t");return(fx_sqr_1(sc, t_lookup(sc, cadr(arg), arg)));}

s7_pointer fx_add_sqr_sqr(s7_scheme *sc, s7_pointer arg)  /* tbig -- need t case here, arg=(+ (* x x) (* y y)) */
{
  sc->temp5 = fx_sqr_wrapped(sc, lookup(sc, car(opt1_pair(cdr(arg)))));                 /* cadadr(arg) */
  return(add_p_pp(sc, sc->temp5, fx_sqr_wrapped(sc, lookup(sc, car(opt3_pair(arg)))))); /* cadaddr(arg) */
}

s7_pointer fx_hypot(s7_scheme *sc, s7_pointer arg) /* (sqrt (+ (* x x) (* y y))) */
{
  sc->temp5 = fx_sqr_wrapped(sc, lookup(sc, opt1_sym(cdr(arg))));                                            /* cadadadr(arg) ! -> x */
  return(sqrt_p_p(sc, s7i_fxb_add_p_pp_wrapped(sc, sc->temp5, fx_sqr_wrapped(sc, lookup(sc, opt3_sym(cdr(arg))))))); /* cadaddadr(arg) ->  y */
}

s7_pointer fx_c_s_sqr(s7_scheme *sc, s7_pointer arg) /* call */
{
  set_car(sc->t2_1, lookup(sc, cadr(arg)));
  set_car(sc->t2_2, fx_sqr_wrapped(sc, lookup(sc, opt2_sym(cdr(arg))))); /* cadaddr(arg) */
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_c_sqr(s7_scheme *sc, s7_pointer arg) /* fb */
{
  set_car(sc->t2_2, fx_sqr_wrapped(sc, lookup(sc, opt1_sym(cdr(arg))))); /* cadaddr(arg) */
  set_car(sc->t2_1, cadr(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_geq_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_ss");return(s7i_fx_geq_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_geq_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_ts");return(s7i_fx_geq_p_pp(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_geq_st(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_st");return(s7i_fx_geq_p_pp(sc, lookup(sc, cadr(arg)), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_us(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_us");return(s7i_fx_geq_p_pp(sc, u_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_geq_vs(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_vs");return(s7i_fx_geq_p_pp(sc, v_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_geq_tT(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_tT");return(s7i_fx_geq_p_pp(sc, t_lookup(sc, cadr(arg), arg), T_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_tu");return(s7i_fx_geq_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_TU(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_TU");return(s7i_fx_geq_p_pp(sc, T_lookup(sc, cadr(arg), arg), U_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_to(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_to");return(s7i_fx_geq_p_pp(sc, t_lookup(sc, cadr(arg), arg), o_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_vo(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_vo");return(s7i_fx_geq_p_pp(sc, v_lookup(sc, cadr(arg), arg), o_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_geq_ot(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_geq_ot");return(s7i_fx_geq_p_pp(sc, o_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}

s7_pointer fx_gt_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_ss");return(s7i_fx_gt_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_gt_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_ts");return(s7i_fx_gt_p_pp(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_gt_to(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_to");return(s7i_fx_gt_p_pp(sc, t_lookup(sc, cadr(arg), arg), o_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_gt_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_tu");return(s7i_fx_gt_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_gt_ut(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_ut");return(s7i_fx_gt_p_pp(sc, u_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_gt_tg(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_gt_tg");return(s7i_fx_gt_p_pp(sc, t_lookup(sc, cadr(arg), arg), global_value(opt1_sym(cdr(arg)))));}

s7_pointer fx_gt_tT(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num1 = t_lookup(sc, cadr(arg), arg);
  s7_pointer num2 = T_lookup(sc, opt1_sym(cdr(arg)), arg);
  return(((is_t_integer(num1)) && (is_t_integer(num2))) ? make_boolean(sc, integer(num1) > integer(num2)) : s7i_fx_gt_p_pp(sc, num1, num2));
}

#define fx_gt_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if (is_t_integer(x)) return(make_boolean(sc, integer(x) > integer(opt1_con(cdr(arg))))); \
    if (is_t_real(x)) return(make_boolean(sc, real(x) > integer(opt1_con(cdr(arg))))); \
    return(s7i_fxb_g_greater_xi(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */ \
  }

fx_gt_si_any(fx_gt_si, s_lookup)
fx_gt_si_any(fx_gt_ti, t_lookup)
fx_gt_si_any(fx_gt_ui, u_lookup)

s7_pointer fx_leq_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_leq_ss");return(s7i_fx_leq_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_leq_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_leq_ts");return(s7i_fx_leq_p_pp(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_leq_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_leq_tu");return(s7i_fx_leq_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}

#define fx_leq_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if (is_t_integer(x)) return(make_boolean(sc, integer(x) <= integer(opt1_con(cdr(arg))))); \
    return(s7i_fxb_g_leq_xi(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */ \
  }

fx_leq_si_any(fx_leq_si, s_lookup)
fx_leq_si_any(fx_leq_ti, t_lookup)
fx_leq_si_any(fx_leq_ui, u_lookup)
fx_leq_si_any(fx_leq_vi, v_lookup)

s7_pointer fx_lt_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_ss");return(s7i_fx_lt_p_pp(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_lt_sg(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_sg");return(s7i_fx_lt_p_pp(sc, lookup(sc, cadr(arg)), s7i_fx_lookup_global(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_lt_tg(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_tg");return(s7i_fx_lt_p_pp(sc, t_lookup(sc, cadr(arg), arg), s7i_fx_lookup_global(sc, opt1_sym(cdr(arg)))));}

s7_pointer fx_lt_gsg(s7_scheme *sc, s7_pointer arg) /* gsg is much faster than sss */
{
  const s7_pointer x1 = s7i_fx_lookup_global(sc, cadr(arg));
  const s7_pointer x2 = lookup(sc, opt1_sym(cdr(arg)));        /* caddr(arg) */
  const s7_pointer x3 = s7i_fx_lookup_global(sc, opt2_sym(cdr(arg))); /* cadddr(arg) */
  if ((is_t_integer(x1)) && (is_t_integer(x2)) && (is_t_integer(x3)))
    return(make_boolean(sc, ((integer(x1) < integer(x2)) && (integer(x2) < integer(x3)))));
  if (!is_real(x3))
    wrong_type_error_nr(sc, sc->lt_symbol, 3, x3, sc->type_names[T_REAL]); /* else (< 2 1 1+i) returns #f */
  return(make_boolean(sc, (s7i_fxb_lt_b_7pp(sc, x1, x2)) && (s7i_fxb_lt_b_7pp(sc, x2, x3))));
}

s7_pointer fx_lt_ts(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_ts");return(s7i_fx_lt_p_pp(sc, t_lookup(sc, cadr(arg), arg), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_lt_tT(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_tT");return(s7i_fx_lt_p_pp(sc, t_lookup(sc, cadr(arg), arg), T_lookup(sc, opt1_sym(cdr(arg)), cadr(arg))));}
s7_pointer fx_lt_tu(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_tu");return(s7i_fx_lt_p_pp(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_lt_tU(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_tU");return(s7i_fx_lt_p_pp(sc, t_lookup(sc, cadr(arg), arg), U_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_lt_ut(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_lt_ut");return(s7i_fx_lt_p_pp(sc, u_lookup(sc, cadr(arg), arg), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}

s7_pointer fx_lt_tf(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_real(x)) return(make_boolean(sc, real(x) < real(opt1_con(cdr(arg)))));
  return(s7i_fxb_g_less_xf(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */
}

#define fx_lt_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if (is_t_integer(x)) return(make_boolean(sc, integer(x) < integer(opt1_con(cdr(arg))))); \
    return(s7i_fxb_g_less_xi(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */ \
  }

fx_lt_si_any(fx_lt_si, s_lookup)
fx_lt_si_any(fx_lt_ti, t_lookup)

s7_pointer fx_lt_t0(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_integer(x)) return(make_boolean(sc, integer(x) < 0));
  return(s7i_fxb_g_less_xi(sc, set_plist_2(sc, x, int_zero)));
}

s7_pointer fx_lt_t1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_integer(x)) return(make_boolean(sc, integer(x) < 1));
  return(s7i_fxb_g_less_xi(sc, set_plist_2(sc, x, int_one)));
}

s7_pointer fx_lt_t2(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_integer(x)) return(make_boolean(sc, integer(x) < 2));
  return(s7i_fxb_g_less_xi(sc, set_plist_2(sc, x, int_two)));
}

s7_pointer fx_geq_tf(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_real(x)) return(make_boolean(sc, real(x) >= real(opt1_con(cdr(arg)))));
  return(s7i_fxb_g_geq_xf(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */
}

#define fx_geq_si_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup(sc, cadr(arg), arg); \
    if (is_t_integer(x)) return(make_boolean(sc, integer(x) >= integer(opt1_con(cdr(arg))))); \
    return(s7i_fxb_g_geq_xi(sc, set_plist_2(sc, x, opt1_con(cdr(arg))))); /* caddr(arg) */ \
  }

fx_geq_si_any(fx_geq_si, s_lookup)
fx_geq_si_any(fx_geq_ti, t_lookup)

s7_pointer fx_geq_t0(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, cadr(arg), arg);
  if (is_t_integer(x)) return(make_boolean(sc, integer(x) >= 0));
  return(s7i_fxb_g_geq_xi(sc, set_plist_2(sc, x, int_zero)));
}

#define fx_num_eq_ss_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup1(sc, cadr(arg), arg); \
    s7_pointer y = Lookup2(sc, opt1_sym(cdr(arg)), arg); \
    return(make_boolean(sc, ((is_t_integer(x)) && (is_t_integer(y))) ? (integer(x) == integer(y)) : s7i_fxb_num_eq_b_7pp(sc, x, y))); \
  }

fx_num_eq_ss_any(fx_num_eq_ss, s_lookup, s_lookup)
fx_num_eq_ss_any(fx_num_eq_ts, t_lookup, s_lookup)
fx_num_eq_ss_any(fx_num_eq_to, t_lookup, o_lookup)
fx_num_eq_ss_any(fx_num_eq_tg, t_lookup, g_lookup)
fx_num_eq_ss_any(fx_num_eq_tT, t_lookup, T_lookup)
fx_num_eq_ss_any(fx_num_eq_tu, t_lookup, u_lookup)
fx_num_eq_ss_any(fx_num_eq_tv, t_lookup, v_lookup)
fx_num_eq_ss_any(fx_num_eq_ut, u_lookup, t_lookup)
fx_num_eq_ss_any(fx_num_eq_us, u_lookup, s_lookup)
fx_num_eq_ss_any(fx_num_eq_vs, v_lookup, s_lookup)
fx_num_eq_ss_any(fx_num_eq_uU, u_lookup, U_lookup)
fx_num_eq_ss_any(fx_num_eq_vU, v_lookup, U_lookup)


#define fx_is_eq_ss_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer x = Lookup1(sc, cadr(arg), arg);	      \
    s7_pointer y = Lookup2(sc, opt1_sym(cdr(arg)), arg); \
    return(make_boolean(sc, (x == y) || ((is_unspecified(x)) && (is_unspecified(y))))); \
  }

fx_is_eq_ss_any(fx_is_eq_ss, s_lookup, s_lookup)
fx_is_eq_ss_any(fx_is_eq_ts, t_lookup, s_lookup)
fx_is_eq_ss_any(fx_is_eq_tu, t_lookup, u_lookup)
fx_is_eq_ss_any(fx_is_eq_to, t_lookup, o_lookup)


s7_pointer fx_not_is_eq_ss(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = lookup(sc, opt3_sym(arg));
  s7_pointer y = lookup(sc, opt1_sym(cdr(arg)));
  return(make_boolean(sc, (x != y) && ((!is_unspecified(x)) || (!is_unspecified(y)))));
}

s7_pointer fx_not_is_eq_sq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = lookup(sc, opt3_sym(arg));
  s7_pointer y = opt3_con(cdr(arg));
  return(make_boolean(sc, (x != y) && ((!is_unspecified(x)) || (!is_unspecified(y)))));
}


s7_pointer fx_hash_table_ref_ss(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_hash_table_ref_ss");return(s7i_fxb_x_hash_table_ref_ss(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg)))));}
s7_pointer fx_hash_table_ref_st(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_hash_table_ref_st");return(s7i_fxb_x_hash_table_ref_ss(sc, lookup(sc, cadr(arg)), t_lookup(sc, opt1_sym(cdr(arg)), arg)));}
s7_pointer fx_hash_table_ref_TV(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_hash_table_ref_TV");return(s7i_fxb_x_hash_table_ref_ss(sc, T_lookup(sc, cadr(arg), arg), V_lookup(sc, opt1_sym(cdr(arg)), arg)));}

s7_pointer fx_hash_table_ref_car(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer table = lookup(sc, cadr(arg));
  s7_pointer lst = lookup(sc, opt2_sym(cdr(arg)));
  if (!is_pair(lst))
    sole_arg_wrong_type_error_nr(sc, sc->car_symbol, lst, sc->type_names[T_PAIR]);
  return((is_hash_table(table)) ? hash_entry_value((*hash_table_checker(table))(sc, table, car(lst))) : g_hash_table_ref(sc, set_plist_2(sc, table, car(lst))));
}


s7_pointer fx_hash_table_increment_1(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer arg)
{
  hash_entry_t *val;
  if (!is_hash_table(table))
    return(mutable_method_or_bust_ppp(sc, table, sc->hash_table_set_symbol, table, key, fx_call(sc, cdddr(arg)), sc->type_names[T_HASH_TABLE], 1));
  val = (*hash_table_checker(table))(sc, table, key);
  if (val != sc->unentry)
    {
      if (!is_t_integer(hash_entry_value(val)))
	sole_arg_wrong_type_error_nr(sc, sc->add_symbol, cadddr(arg), sc->type_names[T_INTEGER]);
      hash_entry_set_value(val, make_integer(sc, integer(hash_entry_value(val)) + 1));
      return(hash_entry_value(val));
    }
  s7_hash_table_set(sc, table, key, int_one);
  return(int_one);
}

s7_pointer fx_hash_table_increment(s7_scheme *sc, s7_pointer arg)
{
  return(fx_hash_table_increment_1(sc, lookup(sc, cadr(arg)), lookup(sc, caddr(arg)), arg));
}


s7_pointer fx_cdr_let_ref_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer sym;
  s7_pointer let = s_lookup(sc, opt2_sym(arg), arg);  /* (var-ref local-var) -> local-var, opt_sym2(arg) == cadr(arg) */
  if (!is_pair(let))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_3(sc, wrap_string(sc, "~S should be (cons name let), but it is ~S", 42), opt2_sym(arg), let));
  let = cdr(let);
  if (!is_let(let)) wrong_type_error_nr(sc, sc->let_ref_symbol, 1, let, a_let_string);
  sym = opt2_sym(cdr(arg));                  /* (let-ref (cdr v) 'ref) -> ref == opt3_sym(cdar(closure_body(opt1_lambda(arg)))); */
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    if (slot_symbol(slot) == sym)
      return(slot_value(slot));
  return(s7i_fx_let_ref_p_pp(sc, let_outlet(let), sym));
}

s7_pointer fx_memq_sq_2(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = opt1_con(cdr(arg));
  s7_pointer obj = lookup(sc, cadr(arg));
  if (obj == car(p)) return(p);
  return((obj == cadr(p)) ? cdr(p) : sc->F);
}

s7_pointer fx_c_cq(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_cq");return(fn_proc(arg)(sc, with_list_t2(sc, cadr(arg), opt2_con(cdr(arg)))));}

#define fx_c_sss_any(Name, Lookup1, Lookup2, Lookup3) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t3_1, Lookup1(sc, cadr(arg), arg)); \
    set_car(sc->t3_2, Lookup2(sc, opt1_sym(cdr(arg)), arg)); /* caddr(arg) */ \
    set_car(sc->t3_3, Lookup3(sc, opt2_sym(cdr(arg)), arg)); /* cadddr(arg) */ \
    return(fn_proc(arg)(sc, sc->t3_1)); \
  }

fx_c_sss_any(fx_c_sss, s_lookup, s_lookup, s_lookup)
fx_c_sss_any(fx_c_sts, s_lookup, t_lookup, s_lookup)
fx_c_sss_any(fx_c_tus, t_lookup, u_lookup, s_lookup)
fx_c_sss_any(fx_c_tuv, t_lookup, u_lookup, v_lookup)


s7_pointer fx_c_sss_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_ppp_t)opt3_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)), lookup(sc, opt1_sym(cdr(arg))), lookup(sc, opt2_sym(cdr(arg)))));
}

s7_pointer fx_c_tuv_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_ppp_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg), u_lookup(sc, opt1_sym(cdr(arg)), arg), v_lookup(sc, opt2_sym(cdr(arg)), arg)));
}

s7_pointer fx_vset_sts(s7_scheme *sc, s7_pointer arg)
{
  return(vector_set_p_ppp(sc, lookup(sc, cadr(arg)), t_lookup(sc, opt1_sym(cdr(arg)), arg), lookup(sc, opt2_sym(cdr(arg)))));
}

#define fx_c_scs_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t3_1, Lookup1(sc, cadr(arg), arg)); \
    set_car(sc->t3_3, Lookup2(sc, opt2_sym(cdr(arg)), arg)); /* cadddr(arg) */ \
    set_car(sc->t3_2, opt1_con(cdr(arg)));                   /* caddr(arg) */ \
    return(fn_proc(arg)(sc, sc->t3_1)); \
  }

fx_c_scs_any(fx_c_scs, s_lookup, s_lookup)
fx_c_scs_any(fx_c_tcs, t_lookup, s_lookup)


#define fx_c_scs_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_ppp_t)opt3_direct(cdr(arg)))(sc, Lookup1(sc, cadr(arg), arg), opt1_con(cdr(arg)), Lookup2(sc, opt2_sym(cdr(arg)), arg))); \
  }

fx_c_scs_direct_any(fx_c_scs_direct, s_lookup, s_lookup)
fx_c_scs_direct_any(fx_c_tcu_direct, t_lookup, u_lookup)
fx_c_scs_direct_any(fx_c_tcs_direct, t_lookup, s_lookup)
fx_c_scs_direct_any(fx_c_TcU_direct, T_lookup, U_lookup)


s7_pointer fx_c_scc(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_1, lookup(sc, cadr(arg)));
  set_car(sc->t3_2, opt1_con(cdr(arg))); /* caddr(arg) */
  set_car(sc->t3_3, opt2_con(cdr(arg))); /* cadddr(arg) */
  return(fn_proc(arg)(sc, sc->t3_1));
}

#define fx_c_css_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t3_2, Lookup1(sc, opt1_sym(cdr(arg)), arg)); /* caddr(arg) */ \
    set_car(sc->t3_3, Lookup2(sc, opt2_sym(cdr(arg)), arg)); /* cadddr(arg) */ \
    set_car(sc->t3_1, cadr(arg)); \
    return(fn_proc(arg)(sc, sc->t3_1)); \
  }

fx_c_css_any(fx_c_css, s_lookup, s_lookup)
fx_c_css_any(fx_c_ctv, t_lookup, v_lookup)

s7_pointer fx_c_csc(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_2, lookup(sc, opt1_sym(cdr(arg)))); /* caddr(arg) */
  set_car(sc->t3_1, opt3_con(cdr(arg)));             /* cadr(arg) or maybe cadadr if quoted? */
  set_car(sc->t3_3, opt2_con(cdr(arg)));             /* cadddr(arg) */
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_ccs(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_3, lookup(sc, opt1_sym(cdr(arg)))); /* cadddr(arg) */
  set_car(sc->t3_1, cadr(arg)); /* maybe opt3_con? */
  set_car(sc->t3_2, opt2_con(cdr(arg)));             /* caddr(arg) */
  return(fn_proc(arg)(sc, sc->t3_1));
}

#define fx_c_ssc_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t3_1, Lookup1(sc, cadr(arg), arg)); \
    set_car(sc->t3_2, Lookup2(sc, opt1_sym(cdr(arg)), arg)); /* caddr(arg) */ \
    set_car(sc->t3_3, opt2_con(cdr(arg)));             /* cadddr(arg) */ \
    return(fn_proc(arg)(sc, sc->t3_1)); \
  }

fx_c_ssc_any(fx_c_ssc, s_lookup, s_lookup)
fx_c_ssc_any(fx_c_tuc, t_lookup, u_lookup)

s7_pointer fx_c_opncq(s7_scheme *sc, s7_pointer arg)
{
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_call(sc, cadr(arg)))));
}

#define fx_c_opsq_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer arg1 = cadr(arg); \
    set_car(sc->t1_1, fn_proc(arg1)(sc, with_list_t1(sc, Lookup(sc, cadr(arg1), arg1)))); \
    return(fn_proc(arg)(sc, sc->t1_1)); \
  }

fx_c_opsq_any(fx_c_opsq, s_lookup)
fx_c_opsq_any(fx_c_optq, t_lookup)

s7_pointer fx_c_optq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, opt1_sym(cdr(arg)), arg))));
}

#define fx_c_car_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer val = Lookup(sc, opt3_sym(arg), arg); \
    set_car(sc->t1_1, (is_pair(val)) ? car(val) : g_car(sc, set_plist_1(sc, val))); \
    return(fn_proc(arg)(sc, sc->t1_1)); \
  }

fx_c_car_s_any(fx_c_car_s, s_lookup)
fx_c_car_s_any(fx_c_car_t, t_lookup)
fx_c_car_s_any(fx_c_car_u, u_lookup)

#define fx_c_cdr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer val = Lookup(sc, opt3_sym(arg), arg); \
    set_car(sc->t1_1, (is_pair(val)) ? cdr(val) : g_cdr(sc, set_plist_1(sc, val))); \
    return(fn_proc(arg)(sc, sc->t1_1)); \
  }

fx_c_cdr_s_any(fx_c_cdr_s, s_lookup)
fx_c_cdr_s_any(fx_c_cdr_t, t_lookup)

#define fx_is_type_opsq_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t1_1, Lookup(sc, opt3_sym(arg), arg)); \
    return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(fn_proc(cadr(arg))(sc, sc->t1_1)))); \
  }

fx_is_type_opsq_any(fx_is_type_opsq, s_lookup)
fx_is_type_opsq_any(fx_is_type_optq, t_lookup)

s7_pointer fx_is_type_car_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = lookup(sc, opt3_sym(arg));
  return(make_boolean(sc, (is_pair(val)) ?
		            ((uint8_t)(opt3_byte(cdr(arg))) == type(car(val))) :
		            ((uint8_t)(opt3_byte(cdr(arg))) == type(g_car(sc, set_plist_1(sc, val))))));
}

s7_pointer fx_is_type_car_t(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer func;
  const s7_pointer val = t_lookup(sc, opt3_sym(arg), arg);
  if (is_pair(val))
    return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(car(val))));
  if (!has_active_methods(sc, val)) /* this verbosity saves 1/3 total compute time (overhead!) */
    wrong_type_error_nr(sc, sc->car_symbol, 1, val, sc->type_names[T_PAIR]);
  func = s7i_fxb_find_method_with_let(sc, val, sc->car_symbol);
  if (func == sc->undefined)
    wrong_type_error_nr(sc, sc->car_symbol, 1, val, sc->type_names[T_PAIR]);
  return(make_boolean(sc, type(s7_apply_function(sc, func, set_plist_1(sc, val))) == (uint8_t)opt3_byte(cdr(arg))));
}

s7_pointer fx_eq_weak1_type_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer func;
  const s7_pointer val = lookup(sc, opt3_sym(arg));
  if (is_c_pointer(val))                /* (let? (c-pointer-weak1 val)) etc */
    return(make_boolean(sc, (uint8_t)(opt3_byte(cdr(arg))) == type(c_pointer_weak1(val))));
  if (!has_active_methods(sc, val)) /* calling g_c_pointer_weak1 here instead is much slower, error by itself is much faster! splitting out does not help */
    wrong_type_error_nr(sc, sc->c_pointer_weak1_symbol, 1, val, sc->type_names[T_C_POINTER]);
  func = s7i_fxb_find_method_with_let(sc, val, sc->c_pointer_weak1_symbol);
  if (func == sc->undefined)
    wrong_type_error_nr(sc, sc->c_pointer_weak1_symbol, 1, val, sc->type_names[T_C_POINTER]);
  return(make_boolean(sc, type(s7_apply_function(sc, func, set_plist_1(sc, val))) == (uint8_t)opt3_byte(cdr(arg))));
}

#define fx_not_opsq_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer arg1 = cadr(arg); \
    set_car(sc->t1_1, Lookup(sc, cadr(arg1), arg)); \
    return((fn_proc(arg1)(sc, sc->t1_1) == sc->F) ? sc->T : sc->F); \
  }

fx_not_opsq_any(fx_not_opsq, s_lookup)
fx_not_opsq_any(fx_not_optq, t_lookup)

s7_pointer fx_not_car_t(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = t_lookup(sc, opt3_sym(arg), arg); /* cadadr */
  s7_pointer result = (is_pair(p)) ? car(p) : g_car(sc, set_plist_1(sc, p));
  return((result == sc->F) ? sc->T : sc->F);
}


#define fx_c_opssq_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, Lookup1(sc, opt3_sym(arg), arg)); \
    set_car(sc->t2_2, Lookup2(sc, opt1_sym(cdr(arg)), arg)); \
    return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(cadr(arg))(sc, sc->t2_1)))); \
  }

fx_c_opssq_any(fx_c_opssq, s_lookup, s_lookup)
fx_c_opssq_any(fx_c_optuq, t_lookup, u_lookup)
fx_c_opssq_any(fx_c_opstq, s_lookup, t_lookup)


#define fx_c_opssq_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_p_t)opt2_direct(cdr(arg)))(sc, \
              ((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, Lookup1(sc, opt3_sym(arg), arg), Lookup2(sc, opt1_sym(cdr(arg)), arg)))); \
  }

fx_c_opssq_direct_any(fx_c_opssq_direct, s_lookup, s_lookup)
fx_c_opssq_direct_any(fx_c_opstq_direct, s_lookup, t_lookup)
fx_c_opssq_direct_any(fx_c_optuq_direct, t_lookup, u_lookup)


#define fx_not_opssq_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer larg = cadr(arg); \
    set_car(sc->t2_1, Lookup1(sc, cadr(larg), larg)); \
    set_car(sc->t2_2, Lookup2(sc, opt1_sym(cdr(larg)), larg)); \
    return((fn_proc(larg)(sc, sc->t2_1) == sc->F) ? sc->T : sc->F); \
 }

fx_not_opssq_any(fx_not_opssq, s_lookup, s_lookup)
fx_not_opssq_any(fx_not_oputq, u_lookup, t_lookup)


s7_pointer fx_not_lt_ut(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer y = u_lookup(sc, opt3_sym(arg), arg);
  s7_pointer x = t_lookup(sc, opt1_sym(cdr(arg)), arg);
  return(make_boolean(sc, ((is_t_integer(x)) && (is_t_integer(y))) ? (integer(y) >= integer(x)) : s7i_fxb_geq_b_7pp(sc, y, x)));
}

s7_pointer fx_is_zero_remainder_car(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer t = t_lookup(sc, opt1_sym(cdr(arg)), arg);
  s7_pointer u = u_lookup(sc, opt3_sym(arg), arg);
  u = (is_pair(u)) ? car(u) : g_car(sc, set_plist_1(sc, u)); /* g_car much less overhead than car_p_p or simple_error(?) */
  if ((is_t_integer(u)) && (is_t_integer(t)))
    return(make_boolean(sc, s7i_fx_remainder_i_7ii(sc, integer(u), integer(t)) == 0));
  return(make_boolean(sc, zero_b_7p(sc, s7i_fx_remainder_p_pp(sc, u, t))));
}

s7_pointer fx_is_zero_remainder_o(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = o_lookup(sc, opt3_sym(arg), arg);
  s7_pointer y = s_lookup(sc, opt1_sym(cdr(arg)), arg);
  if ((is_t_integer(x)) && (is_t_integer(y)))
    return(make_boolean(sc, s7i_fx_remainder_i_7ii(sc, integer(x), integer(y)) == 0));
  return(make_boolean(sc, zero_b_7p(sc, s7i_fx_remainder_p_pp(sc, x, y))));
}

#define fx_c_opscq_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    const s7_pointer arg1 = cadr(arg); \
    set_car(sc->t2_1, Lookup(sc, cadr(arg1), arg1)); \
    set_car(sc->t2_2, opt1_con(cdr(arg1))); \
    return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(arg1)(sc, sc->t2_1)))); \
  }

fx_c_opscq_any(fx_c_opscq, s_lookup)
fx_c_opscq_any(fx_c_optcq, t_lookup)

s7_pointer fx_is_zero_remainder_ti(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer larg = cdadr(arg);
  s7_pointer t = t_lookup(sc, car(larg), arg);
  s7_int u = integer(cadr(larg));
  if (is_t_integer(t)) return(make_boolean(sc, (integer(t) % u) == 0));
  return(make_boolean(sc, zero_b_7p(sc, s7i_fx_remainder_p_pi(sc, t, u))));
}

s7_pointer fx_not_opscq(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_1, lookup(sc, cadr(arg1)));
  set_car(sc->t2_2, opt1_con(cdr(arg1)));
  return((fn_proc(arg1)(sc, sc->t2_1) == sc->F) ? sc->T : sc->F);
}

s7_pointer fx_c_opcsq(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_2, lookup(sc, caddr(arg1)));
  set_car(sc->t2_1, opt1_con(cdr(arg1)));  /* cadr(arg1) or cadadr */
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(arg1)(sc, sc->t2_1))));
}

s7_pointer fx_c_opcsq_c(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_2, lookup(sc, caddr(arg1)));
  set_car(sc->t2_1, opt1_con(cdr(arg1))); /* cadr(arg1) or cadadr */
  set_car(sc->t2_1, fn_proc(arg1)(sc, sc->t2_1));
  set_car(sc->t2_2, caddr(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opcsq_s(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_2, lookup(sc, caddr(arg1)));
  set_car(sc->t2_1, opt1_con(cdr(arg1))); /* cadr(arg1) or cadadr */
  set_car(sc->t2_1, fn_proc(arg1)(sc, sc->t2_1));
  set_car(sc->t2_2, lookup(sc, caddr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opssq_s(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_1, lookup(sc, cadr(arg1)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdr(arg1))));
  set_car(sc->t2_1, fn_proc(arg1)(sc, sc->t2_1));
  set_car(sc->t2_2, lookup(sc, caddr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opssq_s_direct(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1_p = opt3_pair(arg); /* cdadr(arg) */
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc,
	   ((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, lookup(sc, car(arg1_p)), lookup(sc, opt1_sym(arg1_p))),
	   lookup(sc, caddr(arg))));
}

s7_pointer fx_add_mul_opssq_s(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1_p = opt3_pair(arg);   /* cdadr(arg) */
  const s7_pointer a = lookup(sc, car(arg1_p));
  const s7_pointer b = lookup(sc, opt1_sym(arg1_p));
  const s7_pointer c = lookup(sc, caddr(arg));
  if ((is_t_integer(a)) && (is_t_integer(b)) && (is_t_integer(c)))
#if HAVE_OVERFLOW_CHECKS
    {
      s7_int val;
      if ((multiply_overflow(integer(a), integer(b), &val)) ||
	{
	  if (WITH_WARNINGS) s7_warn(sc, 128, "integer multiply/add overflow: (+ (* %" ld64 " %" ld64 ") %" ld64 ")\n", integer(a), integer(b), integer(c));
	  return(make_real(sc, ((long_double)integer(a) * (long_double)integer(b)) + (long_double)integer(c)));
	}
      return(make_integer(sc, val));
    }
#else
    return(make_integer(sc, (integer(a) * integer(b)) + integer(c)));
#endif
  return(add_p_pp(sc, s7i_fxb_multiply_p_pp_wrapped(sc, a, b), c));
}

s7_pointer fx_cons_cons_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1_p = opt3_pair(arg); /* cdadr(arg) */
  return(cons_unchecked(sc, cons(sc, lookup(sc, car(arg1_p)), lookup(sc, opt1_sym(arg1_p))), lookup(sc, caddr(arg))));
}

#define fx_add_sqr_s_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer num1 = Lookup(sc, car(opt3_pair(arg)), arg); \
    s7_pointer num2 = lookup(sc, caddr(arg)); \
    if ((is_t_complex(num1)) && (is_t_complex(num2))) \
      { \
        s7_double r = real_part(num1), i = imag_part(num1); \
        return(make_complex(sc, real_part(num2) + r * r - i * i, imag_part(num2) + 2.0 * r * i)); \
      } \
    return(add_p_pp(sc, fx_sqr_wrapped(sc, num1), num2)); \
  }

fx_add_sqr_s_any(fx_add_sqr_s, s_lookup)
fx_add_sqr_s_any(fx_add_sqr_T, T_lookup)

s7_pointer fx_add_sub_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1_p = opt3_pair(arg); /* cdadr(arg) */
  s7_pointer num1 = lookup(sc, car(arg1_p));
  s7_pointer num2 = lookup(sc, opt1_sym(arg1_p));
  s7_pointer num3 = lookup(sc, caddr(arg));
  if ((is_t_real(num1)) && (is_t_real(num2)) && (is_t_real(num3))) return(make_real(sc, real(num3) + real(num1) - real(num2)));
  return(add_p_pp(sc, s7i_fxb_subtract_p_pp_wrapped(sc, num1, num2), num3));
}

s7_pointer fx_add_sub_tu_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num1 = t_lookup(sc, car(cdadr(arg)), arg);
  s7_pointer num2 = u_lookup(sc, cadr(cdadr(arg)), arg);
  s7_pointer num3 = lookup(sc, caddr(arg));
  if ((is_t_real(num1)) && (is_t_real(num2)) && (is_t_real(num3))) return(make_real(sc, real(num3) + real(num1) - real(num2)));
  return(add_p_pp(sc, s7i_fxb_subtract_p_pp_wrapped(sc, num1, num2), num3));
}

s7_pointer fx_gt_add_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1_p = opt3_pair(arg); /* cdadr(arg) */
  s7_pointer x1 = lookup(sc, car(arg1_p));
  s7_pointer x2 = lookup(sc, opt1_sym(arg1_p));
  s7_pointer x3 = lookup(sc, caddr(arg));
  if ((is_t_real(x1)) && (is_t_real(x2)) && (is_t_real(x3))) return(make_boolean(sc, (real(x1) + real(x2)) > real(x3)));
  return(s7i_fx_gt_p_pp(sc, s7i_fxb_add_p_pp_wrapped(sc, x1, x2), x3));
}

s7_pointer fx_gt_add_tu_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x1 = t_lookup(sc, car(cdadr(arg)), arg);
  s7_pointer x2 = u_lookup(sc, cadr(cdadr(arg)), arg);
  s7_pointer x3 = lookup(sc, caddr(arg));
  if ((is_t_real(x1)) && (is_t_real(x2)) && (is_t_real(x3))) return(make_boolean(sc, (real(x1) + real(x2)) > real(x3)));
  return(s7i_fx_gt_p_pp(sc, s7i_fxb_add_p_pp_wrapped(sc, x1, x2), x3));
}

s7_pointer fx_gt_vref_s(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_fx_gt_p_pp(sc, s7i_vector_ref_p_pp(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg)))), lookup(sc, caddr(arg))));
}

s7_pointer fx_geq_s_vref(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_fx_geq_p_pp(sc, lookup(sc, cadr(arg)), s7i_vector_ref_p_pp(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_is_eq_s_vref(s7_scheme *sc, s7_pointer arg)
{
  return(make_boolean(sc, lookup(sc, cadr(arg)) == s7i_vector_ref_p_pp(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_href_s_vref(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_fx_hash_table_ref_p_pp(sc, lookup(sc, cadr(arg)), s7i_vector_ref_p_pp(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_lref_s_vref(s7_scheme *sc, s7_pointer arg) /* tbig */
{
  return(s7i_fxb2_let_ref(sc, lookup(sc, cadr(arg)), s7i_vector_ref_p_pp(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_vref_s_add(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_vector_ref_p_pp(sc, lookup(sc, cadr(arg)), s7i_fxb_add_p_pp_wrapped(sc, lookup(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_vref_vref_3(s7_scheme *sc, s7_pointer vec, s7_pointer num1, s7_pointer num2)
{
  if ((is_t_integer(num1)) && (is_t_integer(num2)) && ((is_t_vector(vec)) && (vector_rank(vec) == 1)))
    {
      const s7_int index1 = integer(num1), index2 = integer(num2);
      if ((index1 >= 0) && (index2 >= 0) && (index1 < vector_length(vec)))
	{
	  s7_pointer vec_in_vec = vector_element(vec, index1);
	  if ((is_t_vector(vec_in_vec)) && (vector_rank(vec_in_vec) == 1) && (index2 < vector_length(vec_in_vec)))
	    return(vector_element(vec_in_vec, index2));
	}}
  return(s7i_vector_ref_p_pp(sc, s7i_vector_ref_p_pp(sc, vec, num1), num2));
}

#define fx_vref_vref_ss_s_any(Name, Lookup1, Lookup2, Lookup3) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(fx_vref_vref_3(sc, Lookup1(sc, car(opt3_pair(arg)), arg), Lookup2(sc, opt1_sym(opt3_pair(arg)), arg), Lookup3(sc, caddr(arg), arg))); \
  }

fx_vref_vref_ss_s_any(fx_vref_vref_ss_s, s_lookup, s_lookup, s_lookup)
fx_vref_vref_ss_s_any(fx_vref_vref_gs_t, g_lookup, s_lookup, t_lookup)
fx_vref_vref_ss_s_any(fx_vref_vref_go_t, g_lookup, o_lookup, t_lookup)
fx_vref_vref_ss_s_any(fx_vref_vref_tu_v, t_lookup, u_lookup, v_lookup)

s7_pointer fx_vref_vref_3_no_let(s7_scheme *sc, s7_pointer code) /* out one level from vref_vref_tu_v */
{
  return(fx_vref_vref_3(sc, lookup(sc, cadr(code)), lookup(sc, opt2_sym(code)), lookup(sc, opt3_sym(code))));
}

s7_pointer fx_c_opscq_c(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_1, lookup(sc, cadr(arg1)));
  set_car(sc->t2_2, opt1_con(cdr(arg1)));
  set_car(sc->t2_1, fn_proc(arg1)(sc, sc->t2_1));
  set_car(sc->t2_2, caddr(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

#define fx_c_opssq_c_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    const s7_pointer arg1 = cadr(arg); \
    set_car(sc->t2_1, Lookup1(sc, cadr(arg1), arg1)); \
    set_car(sc->t2_2, Lookup2(sc, opt1_sym(cdr(arg1)), arg1)); \
    set_car(sc->t2_1, fn_proc(arg1)(sc, sc->t2_1)); \
    set_car(sc->t2_2, opt3_con(cdr(arg))); /* caddr */ \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_opssq_c_any(fx_c_opssq_c, s_lookup, s_lookup)
fx_c_opssq_c_any(fx_c_opstq_c, s_lookup, t_lookup)


s7_pointer fx_c_opstq_c_direct(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1 = cadr(arg);
  return(((s7_p_pp_t)opt3_direct(arg))(sc, fn_proc(arg1)(sc, set_plist_2(sc, lookup(sc, cadr(arg1)), t_lookup(sc, caddr(arg1), arg))), opt3_con(cdr(arg))));
}

#define fx_c_opsq_s_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer arg1 = cadr(arg); \
    set_car(sc->t2_1, fn_proc(arg1)(sc, with_list_t1(sc, Lookup1(sc, cadr(arg1), arg)))); /* also opt1_sym(cdr(arg)) */ \
    set_car(sc->t2_2, Lookup2(sc, opt3_sym(arg), arg)); /* caddr(arg) */ \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_opsq_s_any(fx_c_opsq_s, s_lookup, s_lookup)
fx_c_opsq_s_any(fx_c_optq_s, t_lookup, s_lookup)
fx_c_opsq_s_any(fx_c_opuq_t, u_lookup, t_lookup)


#define fx_c_opsq_s_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, \
	      ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, Lookup1(sc, opt1_sym(cdr(arg)), arg)), \
	      Lookup2(sc, opt3_sym(arg), arg))); \
  }

fx_c_opsq_s_direct_any(fx_c_opsq_s_direct, s_lookup, s_lookup)
fx_c_opsq_s_direct_any(fx_c_optq_s_direct, t_lookup, s_lookup)
fx_c_opsq_s_direct_any(fx_c_opuq_t_direct, u_lookup, t_lookup)

#define fx_cons_car_s_s_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p = Lookup1(sc, opt1_sym(cdr(arg)), arg); \
    if (is_pair(p)) return(cons(sc, car(p), Lookup2(sc, opt3_sym(arg), arg))); \
    return(cons(sc, car_p_p(sc, p), Lookup2(sc, opt3_sym(arg), arg))); \
  }

fx_cons_car_s_s_any(fx_cons_car_s_s, s_lookup, s_lookup)
fx_cons_car_s_s_any(fx_cons_car_t_s, t_lookup, s_lookup)
fx_cons_car_s_s_any(fx_cons_car_t_v, t_lookup, v_lookup)
fx_cons_car_s_s_any(fx_cons_car_u_t, u_lookup, t_lookup)


s7_pointer fx_cons_opuq_t(s7_scheme *sc, s7_pointer arg)
{
  return(cons(sc, ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, u_lookup(sc, opt1_sym(cdr(arg)), arg)), t_lookup(sc, opt3_sym(arg), arg)));
}

#define fx_c_opsq_cs_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t3_1, fn_proc(cadr(arg))(sc, with_list_t1(sc, Lookup1(sc, opt3_sym(cdr(arg)), arg))));  /* cadadr(arg) */ \
    set_car(sc->t3_2, opt1_con(cdr(arg)));              /* caddr(arg) or cadaddr(arg) */ \
    set_car(sc->t3_3, Lookup2(sc, opt2_sym(cdr(arg)), arg));  /* cadddr(arg) */ \
    return(fn_proc(arg)(sc, sc->t3_1)); \
  }

fx_c_opsq_cs_any(fx_c_opsq_cs, s_lookup, s_lookup)
fx_c_opsq_cs_any(fx_c_optq_cu, t_lookup, u_lookup)


#define fx_c_opsq_c_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, fn_proc(cadr(arg))(sc, with_list_t1(sc, Lookup(sc, opt1_sym(cdr(arg)), arg)))); /* cadadr */ \
    set_car(sc->t2_2, opt2_con(cdr(arg))); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_opsq_c_any(fx_c_opsq_c, s_lookup)
fx_c_opsq_c_any(fx_c_optq_c, t_lookup)


s7_pointer fx_c_optq_c_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt3_direct(arg))(sc, ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, opt1_sym(cdr(arg)), arg)), opt2_con(cdr(arg))));
}

s7_pointer fx_c_optq_i_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_ii_t)opt3_direct(arg))(sc, ((s7_i_7p_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, opt1_sym(cdr(arg)), arg)), integer(opt2_con(cdr(arg)))));
}

s7_pointer fx_memq_car_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer lst = opt2_con(cdr(arg));
  s7_pointer obj = lookup(sc, opt1_sym(cdr(arg)));
  obj = (is_pair(obj)) ? car(obj) : g_car(sc, set_plist_1(sc, obj));
  while (true) LOOP_4(if (obj == car(lst)) return(lst); lst = cdr(lst); if (!is_pair(lst)) return(sc->F));
  return(sc->F);
}

s7_pointer fx_memq_car_s_2(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer lst = opt2_con(cdr(arg));
  s7_pointer obj = lookup(sc, opt1_sym(cdr(arg)));
  obj = (is_pair(obj)) ? car(obj) : g_car(sc, set_plist_1(sc, obj));
  if (obj == car(lst)) return(lst);
  return((obj == cadr(lst)) ? cdr(lst) : sc->F);
}

s7_pointer fx_c_s_opssq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg2 = caddr(arg);
  set_car(sc->t2_2, fn_proc(arg2)(sc, with_list_t2(sc, lookup(sc, cadr(arg2)), lookup(sc, opt1_sym(cdr(arg2))))));
  set_car(sc->t2_1, lookup(sc, cadr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

#define fx_c_s_opssq_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p_arg2 = opt3_pair(arg); /* cdaddr(arg) */ \
    arg = cdr(arg); \
    return(((s7_p_pp_t)opt2_direct(arg))(sc, Lookup1(sc, car(arg), arg), \
					 ((s7_p_pp_t)opt3_direct(arg))(sc, lookup(sc, car(p_arg2)), Lookup2(sc, opt1_sym(p_arg2), p_arg2)))); \
  }

fx_c_s_opssq_direct_any(fx_c_s_opssq_direct, s_lookup, s_lookup)
fx_c_s_opssq_direct_any(fx_c_s_opstq_direct, s_lookup, t_lookup)
fx_c_s_opssq_direct_any(fx_c_t_opsuq_direct, t_lookup, u_lookup)

s7_pointer fx_vref_g_vref_gs(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_vector_ref_p_pp(sc, s7i_fx_lookup_global(sc, cadr(arg)),
			 s7i_vector_ref_p_pp(sc, s7i_fx_lookup_global(sc, car(opt3_pair(arg))), lookup(sc, opt1_sym(opt3_pair(arg))))));
}

s7_pointer fx_vref_g_vref_gt(s7_scheme *sc, s7_pointer arg)
{
  return(s7i_vector_ref_p_pp(sc, s7i_fx_lookup_global(sc, cadr(arg)),
			 s7i_vector_ref_p_pp(sc, s7i_fx_lookup_global(sc, car(opt3_pair(arg))), t_lookup(sc, opt1_sym(opt3_pair(arg)), arg))));
}

s7_pointer fx_c_c_opssq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg2 = caddr(arg);
  set_car(sc->t2_2, fn_proc(arg2)(sc, with_list_t2(sc, lookup(sc, cadr(arg2)), lookup(sc, opt1_sym(cdr(arg2))))));
  set_car(sc->t2_1, cadr(arg));      /* currently (<safe-f> 'a <opssq>) goes to safe_c_ca so this works by inadvertence */
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_c_opssq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, cadr(arg), /* see above */
	   ((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, lookup(sc, opt3_sym(arg)), lookup(sc, opt1_sym(cdr(arg))))));
}

s7_pointer fx_c_nc_opssq_direct(s7_scheme *sc, s7_pointer arg) /* clm2xen (* 1.0 (oscil g2 x2)) */
{
  s7_double x2 = ((s7_d_pd_t)opt3_direct(cdr(arg)))(lookup(sc, opt3_sym(arg)), real_to_double(sc, lookup(sc, opt1_sym(cdr(arg))), __func__));
  return(((s7_p_dd_t)opt2_direct(cdr(arg)))(sc, real_to_double(sc, cadr(arg), __func__), x2));
}

s7_pointer fx_multiply_c_opssq(s7_scheme *sc, s7_pointer arg) /* (* c=float (* x1 x2))! */
{
  s7_pointer x1 = lookup(sc, opt3_sym(arg));
  s7_pointer x2 = lookup(sc, opt1_sym(cdr(arg)));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(make_real(sc, real(cadr(arg)) * real(x1) * real(x2)));
  return(multiply_p_pp(sc, cadr(arg), s7i_fxb_multiply_p_pp_wrapped(sc, x1, x2)));
}

#define fx_c_s_opscq_any(Name, Lookup1, Lookup2)		\
  s7_pointer Name(s7_scheme *sc, s7_pointer arg)		\
  {								\
    const s7_pointer arg2 = caddr(arg);				\
    set_car(sc->t2_1, Lookup2(sc, cadr(arg2), arg));		\
    set_car(sc->t2_2, opt1_con(cdr(arg2)));			\
    set_car(sc->t2_2, fn_proc(arg2)(sc, sc->t2_1));		\
    set_car(sc->t2_1, Lookup1(sc, cadr(arg), arg));		\
    return(fn_proc(arg)(sc, sc->t2_1));				\
  }

fx_c_s_opscq_any(fx_c_s_opscq, s_lookup, s_lookup)
fx_c_s_opscq_any(fx_c_u_optcq, u_lookup, t_lookup)
/* also fx_c_T_optcq */

s7_pointer fx_c_s_opscq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)), ((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, lookup(sc, opt3_sym(arg)), opt1_con(cdr(arg)))));
}

s7_pointer fx_c_s_opsiq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)),
	   ((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, lookup(sc, opt3_sym(arg)), integer(opt1_con(cdr(arg))))));
}

s7_pointer fx_c_u_optiq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, u_lookup(sc, cadr(arg), arg),
	   ((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, t_lookup(sc, opt3_sym(arg), arg), integer(opt1_con(cdr(arg))))));
}

s7_pointer fx_c_t_opoiq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg),
	   ((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, o_lookup(sc, opt3_sym(arg), arg), integer(opt1_con(cdr(arg))))));
}

s7_pointer fx_vref_p1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer ind = lookup(sc, opt3_sym(arg));
  s7_pointer vec = lookup(sc, cadr(arg));
  if ((is_t_integer(ind)) && (is_t_vector(vec)) && (vector_rank(vec) == 1))
    {
      s7_int index = integer(ind) + 1;
      if ((index >= 0) && (vector_length(vec) > index))
	return(vector_element(vec, index));
    }
  return(s7i_vector_ref_p_pp(sc, vec, s7i_fxb_g_add_xi(sc, ind, 1, 2)));
}

s7_pointer fx_num_eq_add_s_si(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer i1 = lookup(sc, cadr(arg));
  s7_pointer i2 = lookup(sc, opt3_sym(arg));
  if ((is_t_integer(i1)) && (is_t_integer(i2)))
    return(make_boolean(sc, integer(i1) == (integer(i2) + integer(opt1_con(cdr(arg))))));
  return(make_boolean(sc, s7i_fxb_num_eq_b_7pp(sc, i1, s7i_fxb_g_add_xi(sc, i2, integer(opt1_con(cdr(arg))), 2))));
}

s7_pointer fx_num_eq_subtract_s_si(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer i1 = lookup(sc, cadr(arg));
  s7_pointer i2 = lookup(sc, opt3_sym(arg));
  if ((is_t_integer(i1)) && (is_t_integer(i2)))
    return(make_boolean(sc, integer(i1) == (integer(i2) - integer(opt1_con(cdr(arg))))));
  return(make_boolean(sc, s7i_fxb_num_eq_b_7pp(sc, i1, s7i_fxb_g_sub_xi(sc, i2, integer(opt1_con(cdr(arg)))))));
}

#define fx_c_t_opscq_direct_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, t_lookup(sc, cadr(arg), arg), \
	     ((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, Lookup(sc, opt3_sym(arg), arg), opt1_con(cdr(arg))))); \
  }

fx_c_t_opscq_direct_any(fx_c_t_opscq_direct, s_lookup)
fx_c_t_opscq_direct_any(fx_c_t_opucq_direct, u_lookup)


s7_pointer fx_c_s_opsq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg2 = caddr(arg);
  set_car(sc->t2_2, fn_proc(arg2)(sc, with_list_t1(sc, lookup(sc, cadr(arg2)))));
  set_car(sc->t2_1, lookup(sc, cadr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

#define fx_c_s_opsq_direct_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    arg = cdr(arg); \
    return(((s7_p_pp_t)opt2_direct(arg))(sc, Lookup1(sc, car(arg), arg), ((s7_p_p_t)opt3_direct(arg))(sc, Lookup2(sc, opt1_sym(arg), arg)))); /* cadadr */ \
  }

fx_c_s_opsq_direct_any(fx_c_s_opsq_direct, s_lookup, s_lookup)
fx_c_s_opsq_direct_any(fx_c_t_opsq_direct, t_lookup, s_lookup)
fx_c_s_opsq_direct_any(fx_c_t_opuq_direct, t_lookup, u_lookup)
fx_c_s_opsq_direct_any(fx_c_u_opvq_direct, u_lookup, v_lookup)

#define fx_c_s_car_s_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer val = Lookup2(sc, opt2_sym(cdr(arg)), arg); \
    set_car(sc->t2_2, (is_pair(val)) ? car(val) : g_car(sc, set_plist_1(sc, val))); \
    set_car(sc->t2_1, Lookup1(sc, cadr(arg), arg)); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_s_car_s_any(fx_c_s_car_s, s_lookup, s_lookup)
fx_c_s_car_s_any(fx_c_s_car_t, s_lookup, t_lookup)
fx_c_s_car_s_any(fx_c_t_car_u, t_lookup, u_lookup)
fx_c_s_car_s_any(fx_c_t_car_v, t_lookup, v_lookup)


#define fx_add_s_car_s_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer val1 = Lookup1(sc, cadr(arg), arg); \
    s7_pointer val2 = Lookup2(sc, opt2_sym(cdr(arg)), arg); \
    val2 = (is_pair(val2)) ? car(val2) : g_car(sc, set_plist_1(sc, val2)); \
    return(((is_t_integer(val1)) && (is_t_integer(val2))) ? make_integer(sc, integer(val1) + integer(val2)) : add_p_pp(sc, val1, val2)); \
  }

fx_add_s_car_s_any(fx_add_s_car_s, s_lookup, s_lookup)
fx_add_s_car_s_any(fx_add_u_car_t, u_lookup, t_lookup)
fx_add_s_car_s_any(fx_add_t_car_v, t_lookup, v_lookup)


s7_pointer fx_cons_s_cdr_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = lookup(sc, opt2_sym(cdr(arg)));
  val = (is_pair(val)) ? cdr(val) : g_cdr(sc, set_plist_1(sc, val));
  return(cons(sc, lookup(sc, cadr(arg)), val));
}

s7_pointer fx_c_op_s_opsqq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer outer = cadr(arg);
  s7_pointer args = caddr(outer);
  set_car(sc->t2_2, fn_proc(args)(sc, with_list_t1(sc, lookup(sc, cadr(args)))));
  set_car(sc->t2_1, lookup(sc, cadr(outer)));
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(outer)(sc, sc->t2_1))));
}

s7_pointer fx_not_op_s_opsqq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer outer = cadr(arg);
  s7_pointer args = caddr(outer);
  set_car(sc->t2_2, fn_proc(args)(sc, with_list_t1(sc, lookup(sc, cadr(args)))));
  set_car(sc->t2_1, lookup(sc, cadr(outer)));
  return(((fn_proc(outer)(sc, sc->t2_1)) == sc->F) ? sc->T : sc->F);
}

s7_pointer fx_c_op_opsq_sq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer outer = cadr(arg);
  s7_pointer args = cadr(outer);
  set_car(sc->t2_1, fn_proc(args)(sc, with_list_t1(sc, lookup(sc, cadr(args)))));
  set_car(sc->t2_2, lookup(sc, caddr(outer)));
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(outer)(sc, sc->t2_1))));
}

s7_pointer fx_not_op_optq_sq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer outer = cadr(arg);
  s7_pointer args = cadr(outer);
  set_car(sc->t2_1, fn_proc(args)(sc, with_list_t1(sc, t_lookup(sc, cadr(args), arg))));
  set_car(sc->t2_2, lookup(sc, caddr(outer)));
  return((fn_proc(outer)(sc, sc->t2_1) == sc->F) ? sc->T : sc->F);
}

s7_pointer fx_c_c_opsq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg2 = opt3_pair(arg); /* caddr(arg) */
  set_car(sc->t2_2, fn_proc(arg2)(sc, with_list_t1(sc, lookup(sc, cadr(arg2)))));
  set_car(sc->t2_1, cadr(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_c_opsq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt2_direct(cdr(arg)))(sc, cadr(arg), ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, lookup(sc, opt1_sym(cdr(arg))))));
}

/* perhaps fx_c_c_opt|T|Vq_direct tlet/tmisc */

s7_pointer fx_c_opsq_opsq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer argp = cdr(arg);
  gc_protect_via_stack(sc, fn_proc(car(argp))(sc, with_list_t1(sc, lookup(sc, cadar(argp)))));
  argp = cadr(argp);
  set_car(sc->t2_2, fn_proc(argp)(sc, with_list_t1(sc, lookup(sc, cadr(argp)))));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opsq_opsq_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt3_direct(arg))(sc,
	    ((s7_p_p_t)opt2_direct(cdr(arg)))(sc, lookup(sc, cadadr(arg))),          /* no free field in arg or cdr(arg) */
            ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, lookup(sc, opt1_sym(cdr(arg)))))); /* cadaddr(arg) */
}

s7_pointer fx_c_optq_optq_direct(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x = t_lookup(sc, opt1_sym(cdr(arg)), arg); /* cadadr and cadaddr */
  return(((s7_p_pp_t)opt3_direct(arg))(sc, ((s7_p_p_t)opt2_direct(cdr(arg)))(sc, x), ((s7_p_p_t)opt3_direct(cdr(arg)))(sc, x)));
}

#define fx_car_s_car_s_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    s7_pointer p1 = Lookup1(sc, opt1_sym(cdr(arg)), arg); \
    s7_pointer p2 = Lookup2(sc, opt2_sym(cdr(arg)), arg);  /* cadaddr(arg) */ \
    return(((s7_p_pp_t)opt3_direct(arg))(sc, (is_pair(p1)) ? car(p1) : g_car(sc, set_plist_1(sc, p1)), \
                                             (is_pair(p2)) ? car(p2) : g_car(sc, set_plist_1(sc, p2)))); \
  }

fx_car_s_car_s_any(fx_car_s_car_s, s_lookup, s_lookup)
fx_car_s_car_s_any(fx_car_t_car_u, t_lookup, u_lookup)


s7_pointer fx_cdr_s_cdr_s(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p1 = lookup(sc, opt1_sym(cdr(arg)));
  s7_pointer p2 = lookup(sc, opt2_sym(cdr(arg)));  /* cadaddr(arg) */
  return(((s7_p_pp_t)opt3_direct(arg))(sc, (is_pair(p1)) ? cdr(p1) : g_cdr(sc, set_plist_1(sc, p1)),
				           (is_pair(p2)) ? cdr(p2) : g_cdr(sc, set_plist_1(sc, p2))));
}

s7_pointer fx_is_eq_car_car_tu(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p1 = t_lookup(sc, opt1_sym(cdr(arg)), arg);
  s7_pointer p2 = u_lookup(sc, opt2_sym(cdr(arg)), arg);
  p1 = (is_pair(p1)) ? car(p1) : g_car(sc, set_plist_1(sc, p1));
  p2 = (is_pair(p2)) ? car(p2) : g_car(sc, set_plist_1(sc, p2));
  return(make_boolean(sc, (p1 == p2) || ((is_unspecified(p1)) && (is_unspecified(p2)))));
}

s7_pointer fx_c_opsq_opssq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer argp = cdr(arg);
  gc_protect_via_stack(sc, fn_proc(car(argp))(sc, with_list_t1(sc, lookup(sc, cadar(argp)))));
  argp = cadr(argp);
  set_car(sc->t2_1, lookup(sc, cadr(argp)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdr(argp)))); /* caddr(argp) */
  set_car(sc->t2_2, fn_proc(argp)(sc, sc->t2_1));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opsq_optuq_direct(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer argp = cdr(arg);
  return(((s7_p_pp_t)opt3_direct(arg))(sc,
	    ((s7_p_p_t)opt2_direct(argp))(sc, lookup(sc, cadar(argp))),
            ((s7_p_pp_t)opt3_direct(argp))(sc, t_lookup(sc, opt2_sym(cdr(argp)), arg), u_lookup(sc, opt1_sym(argp), arg))));
}

s7_pointer fx_num_eq_car_v_add_tu(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num1 = car_p_p(sc, v_lookup(sc, cadadr(arg), arg));
  s7_pointer num2 = t_lookup(sc, opt2_sym(cddr(arg)), arg);
  s7_pointer num3 = u_lookup(sc, opt1_sym(cdr(arg)), arg);
  if ((is_t_integer(num1)) && (is_t_integer(num2)) && (is_t_integer(num3)))
    return(make_boolean(sc, integer(num1) == (integer(num2) + integer(num3))));
  return(make_boolean(sc, s7i_fxb_num_eq_b_7pp(sc, num1, s7i_fxb_add_p_pp_wrapped(sc, num2, num3))));
}

s7_pointer fx_num_eq_car_v_subtract_tu(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num1 = car_p_p(sc, v_lookup(sc, cadadr(arg), arg));
  s7_pointer num2 = t_lookup(sc, opt2_sym(cddr(arg)), arg);
  s7_pointer num3 = u_lookup(sc, opt1_sym(cdr(arg)), arg);
  if ((is_t_integer(num1)) && (is_t_integer(num2)) && (is_t_integer(num3)))
    return(make_boolean(sc, integer(num1) == (integer(num2) - integer(num3))));
  return(make_boolean(sc, s7i_fxb_num_eq_b_7pp(sc, num1, s7i_fxb_subtract_p_pp_wrapped(sc, num2, num3))));
}

s7_pointer fx_c_opssq_opsq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer argp = cdr(arg);
  set_car(sc->t2_1, lookup(sc, cadar(argp)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdar(argp))));
  gc_protect_via_stack(sc, fn_proc(car(argp))(sc, sc->t2_1));
  argp = cadr(argp);
  set_car(sc->t2_2, fn_proc(argp)(sc, with_list_t1(sc, lookup(sc, cadr(argp)))));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opssq_opssq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer argp = cdr(arg);
  set_car(sc->t2_1, lookup(sc, cadar(argp)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdar(argp))));
  gc_protect_via_stack(sc, fn_proc(car(argp))(sc, sc->t2_1));
  argp = cadr(argp);
  set_car(sc->t2_1, lookup(sc, cadr(argp)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdr(argp))));
  set_car(sc->t2_2, fn_proc(argp)(sc, sc->t2_1));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_sub_mul_mul(s7_scheme *sc, s7_pointer arg) /* (- (* x1 x2) (* x3 x4)) */
{
  s7_pointer p1 = opt3_pair(arg);      /* cdaddr(arg) */
  s7_pointer x1 = lookup(sc, car(p1));
  s7_pointer x2 = lookup(sc, cadr(p1));
  s7_pointer p2 = opt1_pair(cdr(arg)); /* cdadr(arg) */ /* here and elsewhere this should be GC safe -- opssq->* (no methods?) etc */
  s7_pointer x3 = lookup(sc, car(p2));
  s7_pointer x4 = lookup(sc, cadr(p2));
  if ((is_t_real(x1)) && (is_t_real(x2)) && (is_t_real(x3)) && (is_t_real(x4)))
    return(make_real(sc, (real(x3) * real(x4)) - (real(x1) * real(x2))));
  sc->temp5 = s7i_fxb_multiply_p_pp_wrapped(sc, x1, x2);
  return(subtract_p_pp(sc, s7i_fxb_multiply_p_pp_wrapped(sc, x3, x4), sc->temp5));
}

s7_pointer fx_add_mul_mul(s7_scheme *sc, s7_pointer arg) /* (+ (* x1 x2) (* x3 x4)) */
{
  s7_pointer p1 = opt3_pair(arg);      /* cdaddr(arg) */
  s7_pointer x1 = lookup(sc, car(p1));
  s7_pointer x2 = lookup(sc, cadr(p1));
  s7_pointer p2 = opt1_pair(cdr(arg)); /* cdadr(arg) */
  s7_pointer x3 = lookup(sc, car(p2));
  s7_pointer x4 = lookup(sc, cadr(p2));
  if ((is_t_real(x1)) && (is_t_real(x2)) && (is_t_real(x3)) && (is_t_real(x4)))
    return(make_real(sc, (real(x3) * real(x4)) + (real(x1) * real(x2))));
  sc->temp5 = s7i_fxb_multiply_p_pp_wrapped(sc, x1, x2);
  return(add_p_pp(sc, s7i_fxb_multiply_p_pp_wrapped(sc, x3, x4), sc->temp5));
}

s7_pointer fx_mul_sub_sub(s7_scheme *sc, s7_pointer arg) /* (* (- x1 x2) (- x3 x4)) */
{
  s7_pointer p1 = opt3_pair(arg);      /* cdaddr(arg) */
  s7_pointer x1 = lookup(sc, car(p1));
  s7_pointer x2 = lookup(sc, cadr(p1));
  s7_pointer p2 = opt1_pair(cdr(arg)); /* cdadr(arg) */
  s7_pointer x3 = lookup(sc, car(p2));
  s7_pointer x4 = lookup(sc, cadr(p2));
  if ((is_t_real(x1)) && (is_t_real(x2)) && (is_t_real(x3)) && (is_t_real(x4)))
    return(make_real(sc, (real(x3) - real(x4)) * (real(x1) - real(x2))));
  sc->temp5 = s7i_fxb_subtract_p_pp_wrapped(sc, x1, x2);
  return(multiply_p_pp(sc, s7i_fxb_subtract_p_pp_wrapped(sc, x3, x4), sc->temp5));
}

s7_pointer fx_lt_sub2(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p1 = opt3_pair(arg);      /* cdaddr(arg) */
  sc->temp5 = s7i_fxb_subtract_p_pp_wrapped(sc, lookup(sc, car(p1)), lookup(sc, cadr(p1)));
  p1 = opt1_pair(cdr(arg)); /* cdadr(arg) */
  return(s7i_fx_lt_p_pp(sc, s7i_fxb_subtract_p_pp_wrapped(sc, lookup(sc, car(p1)), lookup(sc, cadr(p1))), sc->temp5));
}

s7_pointer fx_sub_vref2(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1p = cdadr(arg);
  const s7_pointer vec = lookup(sc, car(arg1p));
  const s7_pointer num1 = lookup(sc, cadr(arg1p));
  const s7_pointer num2 = lookup(sc, opt3_sym(arg)); /* caddaddr(arg) */
  if ((is_t_integer(num1)) && (is_t_integer(num2)) && ((is_t_vector(vec)) && (vector_rank(vec) == 1)))
    {
      s7_int index1 = integer(num1), index2 = integer(num2);
      if ((index1 >= 0) && (index1 <= vector_length(vec)) && (index2 >= 0) && (index2 < vector_length(vec)))
	return(subtract_p_pp(sc, vector_ref_p_pi(sc, vec, index1), vector_ref_p_pi(sc, vec, index2)));
    }
  return(subtract_p_pp(sc, s7i_vector_ref_p_pp(sc, vec, num1), s7i_vector_ref_p_pp(sc, vec, num2)));
}

s7_pointer fx_c_op_opsqq(s7_scheme *sc, s7_pointer code)
{
  set_car(sc->t1_1, fn_proc(opt3_pair(code))(sc, with_list_t1(sc, lookup(sc, opt3_sym(cdr(code))))));
  set_car(sc->t1_1, fn_proc(cadr(code))(sc, sc->t1_1));
  return(fn_proc(code)(sc, sc->t1_1));
}

s7_pointer fx_not_op_opsqq(s7_scheme *sc, s7_pointer code)
{
  set_car(sc->t1_1, fn_proc(opt3_pair(code))(sc, with_list_t1(sc, lookup(sc, opt3_sym(cdr(code))))));
  return((fn_proc(cadr(code))(sc, sc->t1_1) == sc->F) ? sc->T : sc->F);
}

s7_pointer fx_not_is_pair_opsq(s7_scheme *sc, s7_pointer code)
{
  return(make_boolean(sc, !is_pair(fn_proc(opt3_pair(code))(sc, set_plist_1(sc, lookup(sc, opt3_sym(cdr(code))))))));
}

s7_pointer fx_sref_t_last(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_sref_t_last");return(string_ref_p_plast(sc, t_lookup(sc, cadr(arg), arg), int_zero));} /* both syms are t_lookup */
s7_pointer fx_c_a(s7_scheme *sc, s7_pointer arg)         { fx_guard_tick("fx_c_a");return(fn_proc(arg)(sc, with_list_t1(sc, fx_call(sc, cdr(arg)))));}
s7_pointer fx_c_a_direct(s7_scheme *sc, s7_pointer arg)  { fx_guard_tick("fx_c_a_direct");return(((s7_p_p_t)opt3_direct(arg))(sc, fx_call(sc, cdr(arg))));}
s7_pointer fx_not_a(s7_scheme *sc, s7_pointer arg)       { fx_guard_tick("fx_not_a");return((fx_call(sc, cdr(arg)) == sc->F) ? sc->T : sc->F);}

s7_pointer fx_c_saa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer result;
  gc_protect_via_stack(sc, fx_call(sc, opt3_pair(arg))); /* opt3_pair=cddr */
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  set_car(sc->t3_1, lookup(sc, cadr(arg)));
  set_car(sc->t3_2, s7i_fx_gc_protected1(sc));
  result = fn_proc(arg)(sc, sc->t3_1);
  unstack_gc_protect(sc);
  return(result);
}

#define fx_c_ssa_any(Name, Lookup1, Lookup2) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg)))); \
  set_car(sc->t3_1, Lookup1(sc, cadr(arg), arg));\
  set_car(sc->t3_2, Lookup2(sc, car(opt3_pair(arg)), arg)); \
  return(fn_proc(arg)(sc, sc->t3_1));\
  }

fx_c_ssa_any(fx_c_ssa, s_lookup, s_lookup)
fx_c_ssa_any(fx_c_tsa, t_lookup, s_lookup)
fx_c_ssa_any(fx_c_sta, s_lookup, t_lookup)

s7_pointer fx_c_ssa_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_ppp_t)opt2_direct(cdr(arg)))(sc, lookup(sc, cadr(arg)), lookup(sc, car(opt3_pair(arg))), fx_call(sc, cdr(opt3_pair(arg)))));
}

s7_pointer fx_c_ass(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_1, fx_call(sc, cdr(arg)));
  set_car(sc->t3_2, lookup(sc, car(opt3_pair(arg))));
  set_car(sc->t3_3, lookup(sc, cadr(opt3_pair(arg))));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_agg(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_1, fx_call(sc, cdr(arg)));
  set_car(sc->t3_2, fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_sas(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_2, fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_1, lookup(sc, cadr(arg)));
  set_car(sc->t3_3, lookup(sc, cadr(opt3_pair(arg))));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_sca(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  set_car(sc->t3_1, lookup(sc, cadr(arg)));
  set_car(sc->t3_2, car(opt3_pair(arg)));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_Tca(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  set_car(sc->t3_1, T_lookup(sc, cadr(arg), arg));
  set_car(sc->t3_2, car(opt3_pair(arg)));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_csa(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  set_car(sc->t3_1, cadr(arg));
  set_car(sc->t3_2, lookup(sc, car(opt3_pair(arg))));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_cac(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_2, fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_1, cadr(arg));
  set_car(sc->t3_3, cadr(opt3_pair(arg)));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_aa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer result;
  /* check_stack_size(sc); */
  s7i_fx_gc_protect_2_via_stack(sc, fx_call(sc, cdr(arg)), fx_call(sc, opt3_pair(arg))); /* opt3_pair = cddr(arg) */
  set_car(sc->t2_1, T_Ext(s7i_fx_gc_protected1(sc)));
  set_car(sc->t2_2, s7i_fx_gc_protected2(sc));
  result = fn_proc(arg)(sc, sc->t2_1);
  unstack_gc_protect(sc);
  /* (define (f0) (write (vector 1.0) (openlet (inlet 'write for-each)))) or worse,
   *   (define L (openlet (inlet 'write for-each))) (define (f) (write (vector 1.0) L))
   *   will segfault (probably) because the for-each pushes an operator on the stack, expecting to continue in eval, but
   *   write is a safe function that the optimizer thinks can ignore such stuff.  s7.html warns about this -- the signatures should be compatible.
   *   Maybe openlet (or inlet?) should warn about for-each, map, member, and assoc.
   * We could check first that stack_top_op == OP_GC_PROTECT and not unstack if it isn't, but there is nothing special to fx_c_aa in that regard.
   */
  return(result);
}

s7_pointer fx_c_ca(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t2_2, fx_call(sc, cddr(arg)));
  set_car(sc->t2_1, opt3_con(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_ac(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t2_1, fx_call(sc, cdr(arg)));
  set_car(sc->t2_2, opt3_con(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_ac_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_ac_direct");return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, fx_call(sc, cdr(arg)), opt3_con(arg)));}
s7_pointer fx_c_ai_direct(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_c_ai_direct");return(((s7_p_pi_t)opt3_direct(cdr(arg)))(sc, fx_call(sc, cdr(arg)), integer(opt3_con(arg))));}

s7_pointer fx_sub_a1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num = fx_call(sc, cdr(arg));
  if (is_t_integer(num)) return(s7i_fxb_subtract_if_overflow_to_real_or_big_integer(sc, integer(num), 1));
  if (is_t_real(num)) return(make_real(sc, real(num) - 1.0));
  return(subtract_p_pp(sc, num, int_one));
}

s7_pointer fx_add_a1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num = fx_call(sc, cdr(arg));
  if (is_t_integer(num)) return(s7i_fxb_add_if_overflow_to_real_or_big_integer(sc, integer(num), 1));
  if (is_t_real(num)) return(make_real(sc, real(num) + 1.0));
  return(add_p_pp(sc, num, int_one));
}

s7_pointer fx_lt_ad(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer num = fx_call(sc, cdr(arg));
  if (is_t_real(num)) return(make_boolean(sc, real(num) < real(opt3_con(arg))));
  if (is_t_integer(num)) return(make_boolean(sc, integer(num) < real(opt3_con(arg))));
  return(make_boolean(sc, s7i_fxb_lt_b_7pp(sc, num, opt3_con(arg))));
}

s7_pointer fx_is_eq_ac(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer y = opt3_con(arg);
  s7_pointer x = fx_call(sc, cdr(arg));
  return(make_boolean(sc, (x == y) || ((is_unspecified(x)) && (is_unspecified(y)))));
}

#define fx_c_sa_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_2, fx_call(sc, cddr(arg))); \
    set_car(sc->t2_1, Lookup(sc, opt3_sym(arg), arg)); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_sa_any(fx_c_sa, s_lookup)
fx_c_sa_any(fx_c_ta, t_lookup)
fx_c_sa_any(fx_c_ua, u_lookup)

#define fx_c_sa_direct_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, Lookup(sc, opt3_sym(arg), arg), fx_call(sc, cddr(arg)))); \
  }

fx_c_sa_direct_any(fx_c_sa_direct, s_lookup)
fx_c_sa_direct_any(fx_c_ua_direct, u_lookup)

s7_pointer fx_cons_ca(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_ca");return(cons(sc, opt3_con(arg), fx_call(sc, cddr(arg))));}
s7_pointer fx_cons_ac(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_ac");return(cons(sc, sc->temp3 = fx_call(sc, cdr(arg)), opt3_con(arg)));}
s7_pointer fx_cons_sa(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_sa");return(cons(sc, lookup(sc, opt3_sym(arg)), fx_call(sc, cddr(arg))));}
s7_pointer fx_cons_as(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_as");return(cons(sc, sc->temp3 = fx_call(sc, cdr(arg)), lookup(sc, opt3_sym(arg))));}
s7_pointer fx_cons_aa(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_cons_aa");return(cons(sc, sc->temp3 = fx_call(sc, cdr(arg)), fx_call(sc, opt3_pair(arg))));}

#define fx_c_as_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    set_car(sc->t2_1, fx_call(sc, cdr(arg))); \
    set_car(sc->t2_2, Lookup(sc, opt3_sym(arg), arg)); \
    return(fn_proc(arg)(sc, sc->t2_1)); \
  }

fx_c_as_any(fx_c_as, s_lookup)
fx_c_as_any(fx_c_at, t_lookup)

s7_pointer fx_c_as_direct(s7_scheme *sc, s7_pointer arg)
{
  return(((s7_p_pp_t)opt3_direct(cdr(arg)))(sc, fx_call(sc, cdr(arg)), lookup(sc, opt3_sym(arg))));
}

s7_pointer fx_add_as(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x1 = fx_call(sc, cdr(arg));
  s7_pointer x2 = lookup(sc, opt3_sym(arg));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(make_real(sc, real(x1) + real(x2)));
  return(add_p_pp(sc, x1, x2));
}

s7_pointer fx_multiply_sa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x1 = lookup(sc, cadr(arg));
  s7_pointer x2 = fx_call(sc, cddr(arg));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(make_real(sc, real(x1) * real(x2)));
  return(multiply_p_pp(sc, x1, x2));
}

s7_pointer fx_multiply_sa_wrapped(s7_scheme *sc, s7_pointer arg) /* experiment */
{
  s7_pointer x1 = lookup(sc, cadr(arg));
  s7_pointer x2 = fx_call(sc, cddr(arg));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(wrap_real(sc, real(x1) * real(x2)));
  return(s7i_fxb_multiply_p_pp_wrapped(sc, x1, x2));
}

s7_pointer fx_subtract_aa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x2;
  s7_pointer x1 = fx_call(sc, cdr(arg));
  sc->value = x1;
  x2 = fx_call(sc, opt3_pair(arg));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(make_real(sc, real(x1) - real(x2)));
  return(subtract_p_pp(sc, x1, x2));
}

s7_pointer fx_add_aa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x2;
  const s7_pointer x1 = fx_call(sc, cdr(arg));
  sc->value = x1;
  x2 = fx_call(sc, opt3_pair(arg));
  if (is_t_real(x1)) {if (is_t_real(x2)) return(make_real(sc, real(x1) + real(x2)));}
  else
    if ((is_t_integer(x1)) && (is_t_integer(x2))) /* (define (func) (let ((f (lambda (a) a))) (f (+ (*s7* 'most-positive-fixnum) (*))))) (func) */
      return(s7i_fxb_add_if_overflow_to_real_or_big_integer(sc, integer(x1), integer(x2)));
  return(add_p_pp(sc, x1, x2));
}

s7_pointer fx_multiply_aa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer x2;
  const s7_pointer x1 = fx_call(sc, cdr(arg));
  sc->value = x1;
  x2 = fx_call(sc, opt3_pair(arg));
  if ((is_t_real(x1)) && (is_t_real(x2))) return(make_real(sc, real(x1) * real(x2)));
  return(multiply_p_pp(sc, x1, x2));
}

s7_pointer fx_add_sa(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_add_sa");return(add_p_pp(sc, lookup(sc, opt3_sym(arg)), fx_call(sc, cddr(arg))));}
s7_pointer fx_number_to_string_aa(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_number_to_string_aa");return(number_to_string_p_pp(sc, fx_call(sc, cdr(arg)), fx_call(sc, opt3_pair(arg))));}

s7_pointer fx_c_3g(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_1, fx_call(sc, cdr(arg)));
  set_car(sc->t3_2, fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_aaa(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer result;
  /* check_stack_size(sc); */
  s7i_fx_gc_protect_2_via_stack(sc, fx_call(sc, cdr(arg)), fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg))));
  set_car(sc->t3_2, s7i_fx_gc_protected2(sc));
  set_car(sc->t3_1, s7i_fx_gc_protected1(sc));
  result = fn_proc(arg)(sc, sc->t3_1);
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_c_gac(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t3_2, fx_call(sc, opt3_pair(arg)));
  set_car(sc->t3_3, cadr(opt3_pair(arg)));
  set_car(sc->t3_1, s7i_fx_lookup_global(sc, cadr(arg)));
  return(fn_proc(arg)(sc, sc->t3_1));
}

s7_pointer fx_c_opaq_s(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t2_1, fn_proc(cadr(arg))(sc, with_list_t1(sc, fx_call(sc, cdadr(arg)))));
  set_car(sc->t2_2, lookup_checked(sc, caddr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_s_opaq(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t2_2, fn_proc(caddr(arg))(sc, with_list_t1(sc, fx_call(sc, opt3_pair(arg))))); /* cdaddr(arg) */
  set_car(sc->t2_1, lookup_checked(sc, cadr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_opaq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1 = cadr(arg);
  set_car(sc->t1_1, fx_call(sc, cdr(arg1)));
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(arg1)(sc, sc->t1_1))));
}

s7_pointer fx_c_opaaq(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg1 = cadr(arg);
  s7_pointer result;
  /* check_stack_size(sc); */
  gc_protect_via_stack(sc, fx_call(sc, cdr(arg1)));
  set_car(sc->t2_2, fx_call(sc, cddr(arg1)));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  result = fn_proc(arg1)(sc, sc->t2_1);
  s7i_fx_set_gc_protected2(sc, result); /* might be a big list etc (see s7test.scm fx_c_opaaq test) */
  result = fn_proc(arg)(sc, with_list_t1(sc, result));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_c_opsaq(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer arg1 = cadr(arg);
  set_car(sc->t2_2, fx_call(sc, cddr(arg1)));
  set_car(sc->t2_1, lookup(sc, cadr(arg1)));
  return(fn_proc(arg)(sc, with_list_t1(sc, fn_proc(arg1)(sc, sc->t2_1))));
}

s7_pointer fx_c_opaaaq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer arg1 = cadr(code);
  s7i_fx_gc_protect_2_via_stack(sc, fx_call(sc, cdr(arg1)), fx_call(sc, opt3_pair(arg1)));      /* cddr(arg) */
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(arg1))));
  set_car(sc->t3_1, s7i_fx_gc_protected1(sc));
  set_car(sc->t3_2, s7i_fx_gc_protected2(sc));
  {
    s7_pointer result = fn_proc(code)(sc, with_list_t1(sc, fn_proc(arg1)(sc, sc->t3_1)));
    unstack_gc_protect(sc);
    return(result);
  }
}

s7_pointer fx_c_s_opaaq(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer arg2 = caddr(code);
  gc_protect_via_stack(sc, fx_call(sc, cdr(arg2)));
  set_car(sc->t2_2, fx_call(sc, cddr(arg2)));
  set_car(sc->t2_1, s7i_fx_gc_protected1(sc));
  set_car(sc->t2_2, fn_proc(arg2)(sc, sc->t2_1));
  set_car(sc->t2_1, lookup(sc, cadr(code)));
  {
    s7_pointer result = fn_proc(code)(sc, sc->t2_1);
    unstack_gc_protect(sc);
    return(result);
  }
}

s7_pointer fx_c_4a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arg = cdr(code), result;
  check_stack_size(sc); /* t718 pp cycles #f */
  s7i_fx_gc_protect_2_via_stack(sc, fx_call(sc, arg), fx_call(sc, cdr(arg)));
  arg = cddr(arg);
  s7i_fx_set_gc_protected3(sc, fx_call(sc, arg));
  set_car(sc->t3_3, fx_call(sc, cdr(arg)));
  set_car(sc->t3_2, s7i_fx_gc_protected3(sc));
  set_car(sc->t3_1, s7i_fx_gc_protected2(sc));
  set_car(sc->t4_1, s7i_fx_gc_protected1(sc));
  result = fn_proc(code)(sc, sc->t4_1);
  unstack_gc_protect(sc);
  set_car(sc->t4_1, sc->F);
  return(result);
}

s7_pointer fx_c_4g(s7_scheme *sc, s7_pointer code)
{ /* all opts in use for code, opt1 free cdr(code), code opt3 is line_number, cdr(code) opt3 is arglen?? */
  const s7_pointer arg = cdr(code);
  s7_pointer result;
  set_car(sc->t4_1, fx_call(sc, arg));
  set_car(sc->t3_1, fx_call(sc, cdr(arg)));
  set_car(sc->t3_2, fx_call(sc, opt3_pair(code)));      /* cddr(res) */
  set_car(sc->t3_3, fx_call(sc, cdr(opt3_pair(code)))); /* cdddr(res) */
  result = fn_proc(code)(sc, sc->t4_1);
  set_car(sc->t4_1, sc->F);
  return(result);
}

s7_pointer fx_c_c_opscq(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg2 = caddr(arg);
  set_car(sc->t2_1, lookup(sc, cadr(arg2)));
  set_car(sc->t2_2, opt1_con(cdr(arg2)));
  set_car(sc->t2_2, fn_proc(arg2)(sc, sc->t2_1));
  set_car(sc->t2_1, cadr(arg));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_s_opcsq(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer arg2 = caddr(arg);
  set_car(sc->t2_2, lookup(sc, caddr(arg2)));
  set_car(sc->t2_1, opt1_con(cdr(arg2))); /* cadr(arg2) or cadadr */
  set_car(sc->t2_2, fn_proc(arg2)(sc, sc->t2_1));
  set_car(sc->t2_1, lookup(sc, cadr(arg)));
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_c_op_opssqq_s(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer arg = opt1_pair(cdr(code));
  set_car(sc->t2_1, lookup(sc, cadr(arg)));
  set_car(sc->t2_2, lookup(sc, opt1_sym(cdr(arg))));
  set_car(sc->t2_1, fn_proc(cadr(code))(sc, with_list_t1(sc, fn_proc(arg)(sc, sc->t2_1))));
  set_car(sc->t2_2, lookup(sc, caddr(code)));
  return(fn_proc(code)(sc, sc->t2_1));
}

s7_pointer fx_c_op_opssqq_s_direct(s7_scheme *sc, s7_pointer code)
{
  s7_pointer arg = opt1_pair(cdr(code));
  return(((s7_p_pp_t)opt3_direct(code))(sc,
            ((s7_p_p_t)opt2_direct(cdr(code)))(sc,
               ((s7_p_pp_t)opt3_direct(cdr(code)))(sc, lookup(sc, cadr(arg)), lookup(sc, caddr(arg)))),
	    lookup(sc, caddr(code))));
}

s7_pointer fx_c_ns(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer result;
  const s7_pointer lst = s7i_fxb2_safe_list_if_possible(sc, opt3_arglen(cdr(arg)));
  if (in_heap(lst)) gc_protect_via_stack(sc, lst);
  for (s7_pointer args = cdr(arg), p = lst; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, lookup(sc, car(args)));
  result = fn_proc(arg)(sc, lst);
  if (in_heap(lst)) unstack_gc_protect(sc);
  else clear_safe_list_in_use(sc, lst);
  return(result);
}

s7_pointer fx_list_ns(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer lst = s7i_fxb2_make_list(sc, opt3_arglen(cdr(arg)), sc->unused);
  for (s7_pointer args = cdr(arg), p = lst; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, lookup(sc, car(args)));
  return(lst);
}

s7_pointer fx_c_all_ca(s7_scheme *sc, s7_pointer code)
{
  s7_pointer result;
  const s7_pointer lst = s7i_fxb2_safe_list_if_possible(sc, opt3_arglen(cdr(code)));
  if (in_heap(lst)) gc_protect_via_stack(sc, lst);
  for (s7_pointer args = cdr(code), p = lst; is_pair(args); args = cdr(args), p = cddr(p))
    {
      set_car(p, opt2_con(args));
      args = cdr(args);
      set_car(cdr(p), fx_call(sc, args));
    }
  result = fn_proc(code)(sc, lst);
  if (in_heap(lst)) unstack_gc_protect(sc);
  else clear_safe_list_in_use(sc, lst);
  return(result);
}

s7_pointer fx_inlet_ca(s7_scheme *sc, s7_pointer code)
{
  s7_pointer new_let, last_slot = NULL;
  s7_int id;

  new_cell(sc, new_let, T_LET | T_SAFE_PROCEDURE);
  let_set_slots(new_let, slot_end); /* needed by add_slot_unchecked */
  let_set_outlet(new_let, sc->rootlet);
  gc_protect_via_stack(sc, new_let);

  /* as in let, we need to call the var inits before making the new let, but a simpler equivalent is to make the new let
   *    but don't set its id yet, and don't set local_slot until end either because fx_call might refer to same-name symbol in outer let.
   *    That is, symbol_id=outer_let_id so lookup->local_slot, so we better not set local_slot ahead of time here.
   */
  for (s7_pointer lst = cdr(code); is_pair(lst); lst = cddr(lst))
    {
      s7_pointer symbol = car(lst), value;
      symbol = (is_symbol_and_keyword(symbol)) ? keyword_symbol(symbol) : cadr(symbol);  /* (inlet ':allow-other-keys 3) */
      if (is_constant_symbol(sc, symbol))     /* (inlet 'pi 1) */
	{
	  unstack_gc_protect(sc);
	  wrong_type_error_nr(sc, sc->inlet_symbol, 1, symbol, a_non_constant_symbol_string);
	}
      value = fx_call(sc, cdr(lst));            /* it's necessary to do this first, before add_slot_unchecked */
      if (!last_slot)
	  last_slot = s7i_fxb_add_slot_unchecked_no_local_slot(sc, new_let, symbol, value);
      else last_slot = s7i_fxb_add_slot_at_end_no_local(sc, last_slot, symbol, value);
    }
  id = ++sc->let_number;
  let_set_id(new_let, id);
  for (s7_pointer slot = let_slots(new_let); is_not_slot_end(slot); slot = next_slot(slot))
    symbol_set_local_slot_unincremented(slot_symbol(slot), id, slot);  /* was symbol_set_id(slot_symbol(slot), id) */
  unstack_gc_protect(sc);
  return(new_let);
}

s7_pointer fx_c_na(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer args, p;
  const s7_pointer val = s7i_fxb2_safe_list_if_possible(sc, opt3_arglen(cdr(arg)));
  if (in_heap(val)) gc_protect_via_stack(sc, val);
  for (args = cdr(arg), p = val; is_pair(args); args = cdr(args), p = cdr(p))
    set_car(p, fx_call(sc, args));
  p = fn_proc(arg)(sc, val);
  if (in_heap(val)) unstack_gc_protect(sc);
  else clear_safe_list_in_use(sc, val);
  return(p);
}

s7_pointer fx_vector_ns(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer args = cdr(arg);
  const s7_pointer vec = make_simple_vector(sc, opt3_arglen(cdr(arg)));
  s7_pointer *els = (s7_pointer *)vector_elements(vec);
  for (s7_int i = 0; is_pair(args); args = cdr(args), i++)
    els[i] = lookup(sc, car(args));
  return(vec);
}

s7_pointer fx_vector_na(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer args = cdr(arg);
  const s7_pointer vec = make_simple_vector(sc, opt3_arglen(cdr(arg))); /* was s7_make_vector */
  s7_pointer *els = vector_elements(vec);
  gc_protect_via_stack(sc, vec);
  s7i_fx_t_vector_fill(vec, sc->nil); /* fx_calls below can trigger GC, so all elements of v must be legit */
  for (s7_int i = 0; is_pair(args); args = cdr(args), i++)
    els[i] = fx_call(sc, args);
  sc->value = vec; /* full-s7test 12262 list_p_p case */
  unstack_gc_protect(sc);
  return(vec);
}

s7_pointer fx_if_a_a(s7_scheme *sc, s7_pointer arg)
{
  return((is_true(sc, fx_call(sc, cdr(arg)))) ? fx_call(sc, opt1_pair(arg)) : sc->unspecified);
}

s7_pointer fx_if_not_a_a(s7_scheme *sc, s7_pointer arg)
{
  return((is_false(sc, fx_call(sc, opt1_pair(arg)))) ? fx_call(sc, opt2_pair(arg)) : sc->unspecified);
}

s7_pointer fx_if_a_a_a(s7_scheme *sc, s7_pointer arg)
{
  return((is_true(sc, fx_call(sc, cdr(arg)))) ? fx_call(sc, opt1_pair(arg)) : fx_call(sc, opt2_pair(arg)));
}

#define fx_if_s_a_a_any(Name, Lookup) \
  s7_pointer Name(s7_scheme *sc, s7_pointer arg) \
  { \
    return((Lookup(sc, cadr(arg), arg) != sc->F) ? fx_call(sc, opt1_pair(arg)) : fx_call(sc, opt2_pair(arg))); \
  }

fx_if_s_a_a_any(fx_if_s_a_a, s_lookup)
fx_if_s_a_a_any(fx_if_o_a_a, o_lookup) /* diff s->o of ca 3 */


s7_pointer fx_if_and2_s_a(s7_scheme *sc, s7_pointer arg)
{
  return(((fx_call(sc, opt1_pair(arg)) == sc->F) || (fx_call(sc, opt2_pair(arg)) == sc->F)) ? fx_call(sc, cdddr(arg)) : lookup(sc, opt3_sym(arg)));
}

s7_pointer fx_if_not_a_a_a(s7_scheme *sc, s7_pointer arg)
{
  return((is_false(sc, fx_call(sc, opt1_pair(arg)))) ? fx_call(sc, opt2_pair(arg)) : fx_call(sc, opt3_pair(arg)));
}

s7_pointer fx_if_a_c_c(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_if_a_c_c");return((is_true(sc, fx_call(sc, cdr(arg)))) ? opt1_con(arg) : opt2_con(arg));}

s7_pointer fx_if_is_type_s_a_a(s7_scheme *sc, s7_pointer arg)
{
  if (s7i_fxb_gen_type_match(sc, lookup(sc, opt2_sym(cdr(arg))), opt3_byte(cdr(arg))))
    return(fx_call(sc, cddr(arg)));
  return(fx_call(sc, opt2_pair(arg))); /* cdddr(arg) */
}

s7_pointer fx_and_2a(s7_scheme *sc, s7_pointer arg)   /* arg is the full expr: (and ...) */
{
  return((fx_call(sc, cdr(arg)) == sc->F) ? sc->F : fx_call(sc, cddr(arg)));
}

s7_pointer fx_and_s_2(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t1_1, lookup(sc, opt3_sym(cdr(arg))));  /* cadadr(arg) */
  return((fn_proc(cadr(arg))(sc, sc->t1_1) == sc->F) ? sc->F : fn_proc(caddr(arg))(sc, sc->t1_1));
}

s7_pointer fx_len2_t(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = t_lookup(sc, opt1_sym(cdr(arg)), arg); /* isn't this unprotected from mock pair? */ /* opt1_sym == cadadr(arg) */
  return(make_boolean(sc, is_pair(val) && (is_pair(cdr(val))) && (is_null(cddr(val)))));
}

s7_pointer fx_len3_t(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = t_lookup(sc, opt1_sym(cdr(arg)), arg);
  return(make_boolean(sc, is_pair(val) && (is_pair(cdr(val))) && (is_pair(cddr(val)))));
}

s7_pointer fx_and_3a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = cdr(arg);
  if (fx_call(sc, p) == sc->F) return(sc->F);
  p = cdr(p);
  return((fx_call(sc, p) == sc->F) ? sc->F : fx_call(sc, cdr(p)));
}

s7_pointer fx_and_n(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = sc->T;
  for (s7_pointer p = cdr(arg); (is_pair(p)) && (val != sc->F); p = cdr(p)) /* in lg, 5/6 args appears to predominate */
    val = fx_call(sc, p);
  return(val);
}

s7_pointer fx_or_2a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = cdr(arg);
  s7_pointer val = fx_call(sc, p);
  return((val != sc->F) ? val : fx_call(sc, cdr(p)));
}

s7_pointer fx_or_s_2(s7_scheme *sc, s7_pointer arg)
{
  /* the "s" is looked up once here -- not obvious how to use fx_call anyway */
  s7_pointer val = fn_proc(cadr(arg))(sc, with_list_t1(sc, lookup(sc, opt3_sym(cdr(arg))))); /* cadadr(arg) */
  return((val != sc->F) ? val : fn_proc(caddr(arg))(sc, sc->t1_1));
}

s7_pointer fx_or_s_type_2(s7_scheme *sc, s7_pointer arg)
{
  int32_t val = type(lookup(sc, opt3_sym(cdr(arg)))); /* cadadr(arg)) */
  return(make_boolean(sc, (val == opt3_int(arg)) || (val == opt2_int(cdr(arg)))));
}

s7_pointer fx_not_symbol_or_keyword(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = lookup(sc, opt3_sym(arg));
  return(make_boolean(sc, (!is_symbol(val)) || (is_keyword(val))));
}

s7_pointer fx_or_and_2a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = cdr(arg);
  s7_pointer val = fx_call(sc, p);
  if (val != sc->F) return(val);
  p = opt3_pair(arg); /* cdadr(p) */
  val = fx_call(sc, p);
  return((val == sc->F) ? val : fx_call(sc, cdr(p)));
}

s7_pointer fx_or_and_3a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = cdr(arg);
  s7_pointer val = fx_call(sc, p);
  if (val != sc->F) return(val);
  p = opt3_pair(arg); /* cdadr(p) */
  val = fx_call(sc, p);
  if (val == sc->F) return(val);
  p = cdr(p);
  val = fx_call(sc, p);
  return((val == sc->F) ? val : fx_call(sc, cdr(p)));
}

s7_pointer fx_or_3a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = cdr(arg);
  s7_pointer val = fx_call(sc, p);
  if (val != sc->F) return(val);
  p = cdr(p);
  val = fx_call(sc, p);
  return((val != sc->F) ? val : fx_call(sc, cdr(p)));
}

s7_pointer fx_or_n(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer val = sc->F;
  for (s7_pointer p = cdr(arg); (is_pair(p)) && (val == sc->F); p = cdr(p))
    val = fx_call(sc, p);
  return(val);
}

s7_pointer fx_begin_aa(s7_scheme *sc, s7_pointer arg)
{
  fx_call(sc, cdr(arg));
  return(fx_call(sc, cddr(arg)));
}

s7_pointer fx_begin_na(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p;
  for (p = cdr(arg); is_pair(cdr(p)); p = cdr(p))
    fx_call(sc, p);
  return(fx_call(sc, p));
}

s7_pointer fx_safe_thunk_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet); /* we do need to GC protect curlet here and below (not just remember it) */
  set_curlet(sc, closure_let(func));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_safe_closure_s_a(s7_scheme *sc, s7_pointer code) /* also called from h_safe_closure_s_a in eval */
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(code))));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}


s7_pointer fx_safe_closure_t_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), t_lookup(sc, opt2_sym(code), code)));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_safe_closure_s_to_s(s7_scheme *sc, s7_pointer arg)
{
  return(fn_proc(car(closure_body(opt1_lambda(arg))))(sc, with_list_t1(sc, lookup(sc, opt2_sym(arg)))));
}

s7_pointer fx_safe_closure_s_to_sc(s7_scheme *sc, s7_pointer arg)
{
  set_car(sc->t2_2, opt3_con(cdr(arg)));
  set_car(sc->t2_1, lookup(sc, opt2_sym(arg)));
  return(fn_proc(car(closure_body(opt1_lambda(arg))))(sc, sc->t2_1));
}

s7_pointer fx_safe_closure_s_to_vref(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_safe_closure_s_to_vref");return(s7i_vector_ref_p_pp(sc, lookup(sc, opt2_sym(arg)), opt3_con(cdr(arg))));}
s7_pointer fx_safe_closure_s_to_sub1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = lookup(sc, opt2_sym(arg));
  if ((is_t_integer(p))) return(make_integer(sc, integer(p) - 1));
  return(s7i_fxb_minus_c1(sc, p));
}

s7_pointer fx_safe_closure_s_to_add1(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer p = lookup(sc, opt2_sym(arg));
  if ((is_t_integer(p))) return(make_integer(sc, integer(p) + 1));
      /* better but slower: return(s7i_fxb_add_if_overflow_to_real_or_big_integer(sc, integer(p), 1)) */
  return(s7i_fxb_g_add_x1_1(sc, p, 1));
}

s7_pointer fx_c_ff(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer p = cdr(arg);
  const s7_pointer val = fx_proc(cdar(p))(sc, car(p));
  sc->value = val;
  set_car(sc->t2_2, fx_proc(cdadr(p))(sc, cadr(p)));
  set_car(sc->t2_1, val);
  return(fn_proc(arg)(sc, sc->t2_1));
}

s7_pointer fx_safe_closure_a_to_sc(s7_scheme *sc, s7_pointer arg)
{
  const s7_pointer func = opt1_lambda(arg);
  set_car(sc->t2_1, fx_call(sc, cdr(arg)));
  set_car(sc->t2_2, opt3_con(cdr(arg)));
  return(fn_proc(car(closure_body(func)))(sc, sc->t2_1));
}

s7_pointer fx_safe_closure_a_to_vref(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_safe_closure_a_to_vref");return(s7i_vector_ref_p_pp(sc, fx_call(sc, cdr(arg)), opt3_con(cdr(arg))));}

s7_pointer fx_safe_closure_s_and_2a(s7_scheme *sc, s7_pointer code) /* safe_closure_s_a where "a" is fx_and_2a */
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(code))));
  code = cdar(closure_body(func));
  result = fx_call(sc, code);  /* have to unwind the stack so this can't return */
  if (result != sc->F)
    result = fx_call(sc, cdr(code));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_safe_closure_s_and_pair(s7_scheme *sc, s7_pointer code) /* safe_closure_s_a where "a" is fx_and_2a with is_pair as first clause */
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(code))));
  code = cdar(closure_body(func));
  result = (is_pair(t_lookup(sc, cadar(code), code))) ? fx_call(sc, cdr(code)) : sc->F;  /* pair? arg = func par, pair? is global, symbol_id=0 */
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_safe_closure_a_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(code))));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}


s7_pointer fx_safe_closure_a_sqr(s7_scheme *sc, s7_pointer code) { fx_guard_tick("fx_safe_closure_a_sqr");return(fx_sqr_1(sc, fx_call(sc, cdr(code))));}
s7_pointer fx_safe_closure_s_sqr(s7_scheme *sc, s7_pointer code) { fx_guard_tick("fx_safe_closure_s_sqr");return(fx_sqr_1(sc, lookup(sc, opt2_sym(code))));}

s7_pointer fx_safe_closure_a_and_2a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  const s7_pointer and_arg = cdar(closure_body(func));
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(code))));
  result = fx_call(sc, and_arg);
  if (result != sc->F) result = fx_call(sc, cdr(and_arg));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}

s7_pointer fx_safe_closure_ss_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(code)), lookup(sc, opt2_sym(code))));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}


s7_pointer fx_safe_closure_3s_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  s7_pointer result;
  gc_protect_via_stack(sc, sc->curlet);
  set_curlet(sc, s7i_fxb_update_let_with_three_slots(sc, closure_let(func), lookup(sc, cadr(code)), lookup(sc, opt2_sym(code)), lookup(sc, opt3_sym(code))));
  result = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(result);
}


s7_pointer fx_safe_closure_aa_a(s7_scheme *sc, s7_pointer code)
{
  s7_pointer p = cdr(code);
  const s7_pointer func = opt1_lambda(code);
  check_stack_size(sc); /* lint+s7test.scm can overflow here */
  s7i_fx_gc_protect_2_via_stack(sc, sc->curlet, fx_call(sc, cdr(p))); /* this is needed even if one of the args is a symbol */
  set_curlet(sc, s7i_fxb_update_let_with_two_slots(sc, closure_let(func), fx_call(sc, p), s7i_fx_gc_protected2(sc)));
  p = fx_call(sc, closure_body(func));
  set_curlet(sc, s7i_fx_gc_protected1(sc));
  unstack_gc_protect(sc);
  return(p);
}

s7_pointer fx_cond_na_na(s7_scheme *sc, s7_pointer code)  /* all tests are fxable, results are all fx, no =>, no missing results */
{
  for (s7_pointer p = cdr(code); is_pair(p); p = cdr(p))
    if (is_true(sc, fx_call(sc, car(p))))
      {
	for (p = cdar(p); is_pair(cdr(p)); p = cdr(p))
	  fx_call(sc, p);
	return(fx_call(sc, p));
      }
  return(sc->unspecified);
}

s7_pointer fx_implicit_starlet_ref_s(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_implicit_starlet_ref_s");return(starlet(sc, opt3_int(arg)));}
s7_pointer fx_implicit_starlet_print_length(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_implicit_starlet_print_length");return(make_integer(sc, sc->print_length));}
s7_pointer fx_implicit_starlet_safety(s7_scheme *sc, s7_pointer arg) { fx_guard_tick("fx_implicit_starlet_safety");return(make_integer(sc, sc->safety));}

static s7_function *fx_function = NULL;

