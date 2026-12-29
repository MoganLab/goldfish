#include "s7_internal.h"
typedef bool (safe_sym_t)(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#include "s7_fx_choose.h"
extern s7_function *fx_function;


s7_pointer update_let_with_slot(s7_scheme *sc, s7_pointer let, s7_pointer val);
s7_pointer update_let_with_two_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2);
s7_pointer update_let_with_three_slots(s7_scheme *sc, s7_pointer let, s7_pointer val1, s7_pointer val2, s7_pointer val3);
#define is_unchanged_global(P) ((is_symbol(P)) && (is_defined_global(P)) && (is_eq_initial_value(P, global_value(P))))
s7_pointer c_function_name_to_symbol(s7_scheme *sc, s7_pointer func);
#define is_global_and_has_func(P, Func) ((is_unchanged_global(P)) && (Func(global_value(P)))) /* Func = s7_p_pp_function and friends */
bool is_proper_list_3(s7_scheme *sc, s7_pointer p);
s7_pointer check_quote(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_unsafe_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_g(s7_scheme *sc, s7_pointer arg);
s7_pointer g_read_char(s7_scheme *sc, s7_pointer args);
s7_pointer fx_read_char_0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_0c(s7_scheme *sc, s7_pointer arg);
s7_pointer g_add_i_random (s7_scheme* sc, s7_pointer args);
s7_pointer fx_add_i_random(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_cc(s7_scheme *sc, s7_pointer arg);
s7_pointer g_random_i (s7_scheme* sc, s7_pointer args);
s7_pointer fx_random_i(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_nc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_and_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_and_3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_symbol_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_keyword_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_symbol_or_keyword(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eof_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_integer_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_string_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_proper_list_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_vector_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_procedure_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_length_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_real_part_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_imag_part_s(s7_scheme *sc, s7_pointer arg);
s7_pointer iterate_p_p(s7_scheme *sc, s7_pointer iter);
s7_pointer fx_iterate_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_g_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_g(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer g_greater_2(s7_scheme *sc, s7_pointer args);
s7_pointer fx_gt_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_sg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sqr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hash_table_ref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_assq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ss_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_list_ns(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vector_ns(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ns(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_car_s_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer g_less(s7_scheme *sc, s7_pointer args);
s7_pointer fx_lt_gsg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sss_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ssa_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ssa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_scs_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_scs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_gac(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_aaa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_3g(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_4a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_4g(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_s_sqr(s7_scheme *sc, s7_pointer arg);
s7_pointer add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer add_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer subtract_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer fx_geq_s_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_s_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_href_s_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lref_s_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_g_vref_gs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_s_add(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_vref_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_ss_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sqr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sub_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_cons_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_add_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_mul_opssq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sub_mul_mul(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sqr_sqr(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_mul_mul(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_mul_sub_sub(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_sub2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sub_vref2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_null_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_floor_sqrt_s(s7_scheme *sc, s7_pointer arg);
s7_pointer g_c_pointer_weak1(s7_scheme *sc, s7_pointer args);
s7_pointer fx_eq_weak1_type_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_s1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_s1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_sq_2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_s0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_si_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_s0f(s7_scheme *sc, s7_pointer arg);
s7_pointer g_divide_by_2(s7_scheme *sc, s7_pointer args);
s7_pointer fx_memq_sc_3(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_char_eq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_list_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sc_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_cs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_fs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_fs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_0s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_fs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_is(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hash_table_ref_car(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_s_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer random_p_p (s7_scheme* sc, s7_pointer num);
s7_pointer random_p_p_wrapped (s7_scheme* sc, s7_pointer num);
s7_pointer fx_c_s_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_c_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_c_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_car_s_2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_car_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_caar_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_less_length_i(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_length_i(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_opsq(s7_scheme *sc, s7_pointer code);
s7_pointer fx_not_op_opsqq(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_op_opsqq(s7_scheme *sc, s7_pointer code);
s7_pointer fx_not_is_eq_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_opscq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opscq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_add_s_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_subtract_s_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_p1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opsiq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opscq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opscq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_eq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_c_sqr(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_nc_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_c_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_c_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_c_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_s_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_op_s_opsqq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_op_s_opsqq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_op_opssqq_s_direct(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_op_opssqq_s(s7_scheme *sc, s7_pointer code);
s7_pointer fx_not_is_eq_car_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hypot(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_a_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ac(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_ac(s7_scheme *sc, s7_pointer arg);
s7_pointer lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer fx_lt_ad(s7_scheme *sc, s7_pointer arg);
s7_pointer g_sub_xi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer fx_sub_a1(s7_scheme *sc, s7_pointer arg);
s7_pointer add_p_pi(s7_scheme *sc, s7_pointer p1, s7_int i1);
s7_pointer fx_add_a1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ai_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ac_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ac(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_random_i_wrapped(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ca(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ca(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_sa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_sa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sa_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_as(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_as(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_as_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_as(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_number_to_string_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsaq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opaaq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vector_na(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_na(s7_scheme *sc, s7_pointer arg);
s7_pointer g_simple_inlet(s7_scheme *sc, s7_pointer args);
s7_pointer fx_inlet_ca(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_all_ca(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_and_pair(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_and_2a(s7_scheme *sc, s7_pointer code);
s7_pointer g_cdr_let_ref(s7_scheme *sc, s7_pointer args);
s7_pointer fx_cdr_let_ref_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sqr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_sqr(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_to_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_to_sub1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_to_add1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_to_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_a_to_vref(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_a_to_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_a_and_2a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_a_sqr(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_a_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_vref_vref_tu_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_3_no_let(s7_scheme *sc, s7_pointer code);
s7_pointer fx_implicit_starlet_print_length(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_implicit_starlet_safety(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_implicit_starlet_ref_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_curlet(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_q(s7_scheme *sc, s7_pointer arg);




s7_pointer x_hash_table_ref_ss(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return((is_hash_table(table)) ? hash_entry_value((*hash_table_checker(table))(sc, table, key)) : g_hash_table_ref(sc, set_plist_2(sc, table, key)));
}

s7_pointer op_safe_closure_s_a(s7_scheme *sc, s7_pointer code) /* also called from h_safe_closure_s_a in eval */
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), lookup(sc, opt2_sym(code))));
  return(fx_call(sc, closure_body(func)));
}

s7_pointer op_safe_closure_a_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_slot(sc, closure_let(func), fx_call(sc, cdr(code))));
  return(fx_call(sc, closure_body(func)));
}

s7_pointer op_safe_closure_ss_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_two_slots(sc, closure_let(func), lookup(sc, cadr(code)), lookup(sc, opt2_sym(code))));
  return(fx_call(sc, closure_body(func)));
}

s7_pointer op_safe_closure_3s_a(s7_scheme *sc, s7_pointer code)
{
  const s7_pointer func = opt1_lambda(code);
  set_curlet(sc, update_let_with_three_slots(sc, closure_let(func), lookup(sc, cadr(code)), lookup(sc, opt2_sym(code)), lookup(sc, opt3_sym(code))));
  return(fx_call(sc, closure_body(func)));
}

bool is_fxable(s7_scheme *sc, s7_pointer expr)
{
  if (!is_pair(expr)) return(true);
  if ((is_optimized(expr)) &&  /* this is needed.  In check_tc, for example, is_fxable can be confused by early optimize_op  */
      (fx_function[optimize_op(expr)]))
    return(true);
  return(is_proper_quote(sc, expr));
}

int32_t fx_count(s7_scheme *sc, s7_pointer expr)
{
  int32_t count = 0;
  for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
    if (is_fxable(sc, car(p)))
      count++;
  return(count);
}

bool is_code_constant(s7_scheme *sc, s7_pointer p) {return((is_pair(p)) ? (is_quote(sc, car(p))) : (!is_normal_symbol(p)));}

bool fx_matches(s7_pointer symbol, const s7_pointer target_symbol) {return((symbol == target_symbol) && (is_unchanged_global(symbol)));}

s7_function fx_choose(s7_scheme *sc, const s7_pointer holder, const s7_pointer var_list, safe_sym_t *checker) /* , const char *func, int32_t line) */
{
  const s7_pointer arg = car(holder);
#if S7_DEBUGGING
  if ((!is_let(var_list)) && (!is_list(var_list))) fprintf(stderr, "%s[%d]: var_list: %s\n", __func__, __LINE__, display(var_list));
#endif
  if (!is_pair(arg))
    {
      if (is_symbol(arg))
	{
	  if (is_keyword(arg)) return(fx_c);
	  if ((arg == sc->else_symbol) && (is_global(sc->else_symbol)))
	    {
	      if (is_let(var_list)) {if (s7_symbol_local_value(sc, arg, var_list) == sc->else_symbol) return(fx_c);}
	      else if ((is_pair(var_list)) && (!direct_memq(arg, var_list))) return(fx_c); /* is_pair -> not () */
	    }
	  return((is_defined_global(arg)) ? fx_g : ((checker(sc, arg, var_list)) ? fx_s : fx_unsafe_s));
	}
      return(fx_c);
    }
  if (is_optimized(arg))
    {
      const s7_pointer head = car(arg);
      switch (optimize_op(arg))
	{
	case HOP_SAFE_C_NC: /* includes 0-arg cases, newline/current-input|output-port, [make-]hash-table?, read-line, [float-]vector/list, gensym */
	  if (cdr(arg) == sc->nil) return((fn_proc(arg) == g_read_char) ? fx_read_char_0 : fx_c_0c);
	  if (fn_proc(arg) == g_add_i_random) return(fx_add_i_random);
	  if (fn_proc(arg) == g_cons)
	    {
	      set_opt1_con(cdr(arg), caddr(arg));
	      return(fx_cons_cc);
	    }
	  return((fn_proc(arg) == g_random_i) ? fx_random_i : fx_c_nc);

	case OP_OR_2A:
	  {
	    const s7_pointer arg2p = cddr(arg);
	    if (fx_proc(arg2p) == fx_and_2a) {set_opt3_pair(arg, cdar(arg2p)); return(fx_or_and_2a);}
	    if (fx_proc(arg2p) == fx_and_3a) {set_opt3_pair(arg, cdar(arg2p)); return(fx_or_and_3a);}
	    if ((fx_proc(arg2p) == fx_not_is_symbol_s) && (fx_proc(arg2p) == fx_is_keyword_s) && (cadr(cadadr(arg)) == cadar(arg2p)))
	      {
		/* (or (not (symbol? body)) (keyword? body)) */
		set_opt3_sym(arg, cadar(arg2p));
		return(fx_not_symbol_or_keyword);
	      }
	    return(fx_or_2a);
	  }

	case HOP_SAFE_C_S:
	  if (is_unchanged_global(head)) /* mus-copy would work here but in tgen (for example) it's loading generators.scm with local mus-copy methods */
	    {
	      uint8_t typ;
	      if (head == sc->cdr_symbol)            return(fx_cdr_s);
	      if (head == sc->car_symbol)            return(fx_car_s);
	      if (head == sc->cadr_symbol)           return(fx_cadr_s);
	      if (head == sc->cddr_symbol)           return(fx_cddr_s);
	      if (head == sc->is_null_symbol)        return(fx_is_null_s);
	      if (head == sc->is_pair_symbol)        return(fx_is_pair_s);
	      if (head == sc->is_symbol_symbol)      return(fx_is_symbol_s);
	      if (head == sc->is_eof_object_symbol)  return(fx_is_eof_s);
	      if (head == sc->is_integer_symbol)     return(fx_is_integer_s);
	      if (head == sc->is_string_symbol)      return(fx_is_string_s);
	      if (head == sc->not_symbol)            return(fx_not_s);
	      if (head == sc->is_proper_list_symbol) return(fx_is_proper_list_s);
	      if (head == sc->is_vector_symbol)      return(fx_is_vector_s);
	      if (head == sc->is_keyword_symbol)     return(fx_is_keyword_s);
	      if (head == sc->is_procedure_symbol)   return(fx_is_procedure_s);
	      if (head == sc->length_symbol)         return(fx_length_s);
	      /* not read_char here... */
	      typ = symbol_type(head);
	      if (typ > 0)
		{
		  set_opt3_byte(cdr(arg), typ);
		  return(fx_is_type_s);
		}
	      /* car_p_p (et al) does not look for a method so in:
	       *    (define kar car) (load "mockery.scm") (let ((p (mock-pair '(1 2 3)))) (call-with-exit (lambda (x) (x (kar p)))))
	       *  "kar" fails but not "car" because symbol_id(kar) == 0!  symbol_id(car) > 0 because mockery provides a method for it.
	       */
	      if (is_global(c_function_name_to_symbol(sc, global_value(head))))
		{
		  s7_p_p_t func = s7_p_p_function(global_value(head));
		  if (func)
		    {
		      set_opt2_direct(cdr(arg), func);
		      if (func == real_part_p_p) return(fx_real_part_s);
		      if (func == imag_part_p_p) return(fx_imag_part_s);
		      if (func == iterate_p_p)   return(fx_iterate_s);
		      if (func == car_p_p)       return(fx_car_s); /* can happen if (define var-name car) etc */
		      return((is_defined_global(cadr(arg))) ? fx_c_g_direct : fx_c_s_direct);
		    }}}
	  return((is_defined_global(cadr(arg))) ? fx_c_g : fx_c_s);

	case HOP_SAFE_C_SS:
	  {
	    s7_function func = fn_proc(arg);
	    if (func == g_cons)       return(fx_cons_ss);
	    if (fx_matches(head, sc->num_eq_symbol)) return(fx_num_eq_ss);
	    if (func == g_geq_2)      return(fx_geq_ss);
	    if (func == g_greater_2)  return(fx_gt_ss);
	    if (func == g_leq_2)      return(fx_leq_ss);
	    if (func == g_less_2)     return((is_defined_global(caddr(arg))) ? fx_lt_sg : fx_lt_ss);
	    if ((fx_matches(head, sc->multiply_symbol)) && (cadr(arg) == caddr(arg))) return(fx_sqr_s);
	    if (func == g_is_eq)      return(fx_is_eq_ss);
	    if (func == g_multiply_2) return(fx_multiply_ss);
	    if (func == g_add_2)      return(fx_add_ss);
	    if (func == g_subtract_2) return(fx_subtract_ss);
	    if (func == g_hash_table_ref_2) return(fx_hash_table_ref_ss);

	    if (is_global_and_has_func(head, s7_p_pp_function))
	      {
		if (head == sc->assq_symbol) return(fx_assq_ss);
		if (head == sc->memq_symbol) return(fx_memq_ss);
		if (head == sc->vector_ref_symbol) return(fx_vref_ss);
		if (head == sc->string_ref_symbol) return(fx_sref_ss);
		set_opt3_direct(cdr(arg), s7_p_pp_function(global_value(head)));
		return(fx_c_ss_direct);
	      }}
	    /* fx_c_ss_direct via b_7pp is slower than fx_c_ss + g_<> */
	  return(fx_c_ss);

        case HOP_SAFE_C_NS:
	  if (fn_proc(arg) == g_list) return(fx_list_ns);    /* it is no faster here to divide out the big list cases!? */
	  return((fn_proc(arg) == g_vector) ? fx_vector_ns : fx_c_ns);

	case HOP_SAFE_C_opSq_S:
	  if ((is_global_and_has_func(head, s7_p_pp_function)) &&
	      (is_global_and_has_func(caadr(arg), s7_p_p_function)))
	    {
	      set_opt2_direct(cdr(arg), s7_p_pp_function(global_value(head)));
	      set_opt3_direct(cdr(arg), s7_p_p_function(global_value(caadr(arg))));
	      return(((head == sc->cons_symbol) && (caadr(arg) == sc->car_symbol)) ? fx_cons_car_s_s : fx_c_opsq_s_direct);
	    }
	  return(fx_c_opsq_s);

	case HOP_SAFE_C_SSS:
	  if ((fn_proc(arg) == g_less) && (is_defined_global(cadr(arg))) && (is_defined_global(cadddr(arg)))) return(fx_lt_gsg);
	  if (is_global_and_has_func(head, s7_p_ppp_function))
	    {
	      set_opt3_direct(cdr(arg), s7_p_ppp_function(global_value(head)));
	      return(fx_c_sss_direct);
	    }
	  return(fx_c_sss);

	case HOP_SAFE_C_SSA:
	  if (is_global_and_has_func(head, s7_p_ppp_function))
	    {
	      set_opt2_direct(cdr(arg), s7_p_ppp_function(global_value(head)));
	      return(fx_c_ssa_direct);
	    }
	  return(fx_c_ssa);

	case HOP_SAFE_C_SCS:
	  if (is_global_and_has_func(head, s7_p_ppp_function))
	    {
	      set_opt3_direct(cdr(arg), s7_p_ppp_function(global_value(head)));
	      return(fx_c_scs_direct);
	    }
	  return(fx_c_scs);

	case HOP_SAFE_C_AAA:
	  if ((fx_proc(cdr(arg)) == fx_g) && (fx_proc(cdddr(arg)) == fx_c)) return(fx_c_gac);
	  if ((is_unquoted_pair(sc, cadr(arg))) || (is_unquoted_pair(sc, caddr(arg))) || (is_unquoted_pair(sc, cadddr(arg)))) return(fx_c_aaa);
	  return(fx_c_3g);

	case HOP_SAFE_C_4A:
	  set_opt3_pair(arg, cdddr(arg));
	  for (s7_pointer p = cdr(arg); is_pair(p); p = cdr(p))
	    if (is_unquoted_pair(sc, car(p)))
	      return(fx_c_4a);
	  return(fx_c_4g); /* fx_c_ssaa doesn't save much */

	case HOP_SAFE_C_S_opSSq:
	  {
	    const s7_pointer s2 = caddr(arg);
	    if ((fx_matches(car(s2), sc->multiply_symbol)) && (cadr(s2) == caddr(s2))) return(fx_c_s_sqr);

	    if ((is_global_and_has_func(head, s7_p_pp_function)) &&
		(is_global_and_has_func(car(s2), s7_p_pp_function)))
	      {
		const s7_pointer arg1p = cdr(arg);
		set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
		set_opt3_direct(arg1p, s7_p_pp_function(global_value(car(s2))));
		if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		  set_opt3_direct(arg1p, add_p_pp_wrapped);
		else
		  if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		    set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		  else
		    if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
		      set_opt3_direct(arg1p, multiply_p_pp_wrapped);
		set_opt3_pair(arg, cdr(s2));
		if (car(s2) == sc->vector_ref_symbol)
		  {
		    if (head == sc->geq_symbol)      return(fx_geq_s_vref);      /* ? */
		    if (head == sc->is_eq_symbol)    return(fx_is_eq_s_vref);    /* ? */
		    if (head == sc->hash_table_ref_symbol) return(fx_href_s_vref); /* tbig */
		    if (head == sc->let_ref_symbol)  return(fx_lref_s_vref);
		    if ((is_defined_global(cadr(arg))) && (is_defined_global(cadr(s2))) && (head == sc->vector_ref_symbol)) return(fx_vref_g_vref_gs);
		  }
		if ((head == sc->vector_ref_symbol) && (car(s2) == sc->add_symbol)) return(fx_vref_s_add); /* ~b */
		return(fx_c_s_opssq_direct);
	      }
	    return(fx_c_s_opssq);
	  }

	case HOP_SAFE_C_opSSq_S:
	  if ((is_global_and_has_func(head, s7_p_pp_function)) &&
	      (is_global_and_has_func(caadr(arg), s7_p_pp_function)))
	    {
	      /* op_c_opgsq_t */
	      const s7_pointer arg1p = cdr(arg), arg1 = cadr(arg);
	      set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
	      set_opt3_direct(arg1p, s7_p_pp_function(global_value(caar(arg1p))));
	      if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		set_opt3_direct(arg1p, add_p_pp_wrapped);
	      else
		if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		  set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		else
		  if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
		    set_opt3_direct(arg1p, multiply_p_pp_wrapped);
	      set_opt3_pair(arg, cdar(arg1p));
	      if (car(arg1) == sc->vector_ref_symbol)
		{
		  if (head == sc->gt_symbol) return(fx_gt_vref_s);              /* ? */
		  if (head == sc->vector_ref_symbol) return(fx_vref_vref_ss_s); /* b */
		}
	      if (head == sc->add_symbol)
		{
		  if ((car(arg1) == sc->multiply_symbol) && (cadr(arg1) == caddr(arg1))) return(fx_add_sqr_s); /* (* s s) */
		  if (car(arg1) == sc->subtract_symbol) return(fx_add_sub_s);
		}
	      if ((head == sc->cons_symbol) && (car(arg1) == sc->cons_symbol)) return(fx_cons_cons_s);
	      /* also div(sub)[2] mul(div) */
	      return(((head == sc->gt_symbol) && (car(arg1) == sc->add_symbol)) ? fx_gt_add_s :
		     (((head == sc->add_symbol) && (car(arg1) == sc->multiply_symbol)) ? fx_add_mul_opssq_s : fx_c_opssq_s_direct));
	    }
	  return(fx_c_opssq_s);

	case HOP_SAFE_C_opSSq_opSSq:
	  {
	    const s7_pointer arg1 = cadr(arg), arg2 = caddr(arg);
	    set_opt3_pair(arg, cdr(arg2));
	    if ((fx_matches(car(arg1), sc->multiply_symbol)) && (car(arg2) == sc->multiply_symbol))
	      {
		set_opt1_pair(cdr(arg), cdr(arg1));
		if (head == sc->subtract_symbol) return(fx_sub_mul_mul);
		if (head == sc->add_symbol)
		  return(((cadr(arg1) == caddr(arg1)) && (cadr(arg2) == caddr(arg2))) ? fx_add_sqr_sqr : fx_add_mul_mul);
	      }
	    if ((fx_matches(car(arg1), sc->subtract_symbol)) && (car(arg2) == sc->subtract_symbol))
	      {
		set_opt1_pair(cdr(arg), cdr(arg1));
		if (head == sc->multiply_symbol) return(fx_mul_sub_sub);
		if (head == sc->lt_symbol) return(fx_lt_sub2);
	      }
	    if ((fx_matches(head, sc->subtract_symbol)) &&
		(fx_matches(car(arg1), sc->vector_ref_symbol)) &&
		(car(arg2) == sc->vector_ref_symbol) &&
		(cadr(arg1) == cadr(arg2)))
	      {
		set_opt3_sym(arg, cadr(cdaddr(arg)));
		return(fx_sub_vref2);
	      }
	    return(fx_c_opssq_opssq);
	  }

	case HOP_SAFE_C_opSq:
	  if (is_unchanged_global(caadr(arg)))
	    {
	      const s7_pointer arg_sym = cadadr(arg), arg_head = caadr(arg);
	      if (fx_matches(head, sc->is_pair_symbol))
		{
		  if (arg_head == sc->car_symbol)  {set_opt3_sym(arg, arg_sym); return(fx_is_pair_car_s);} /* (pair? ...) is ok, so loc can be sym? 7 in lg */
		  if (arg_head == sc->cdr_symbol)  {set_opt3_sym(arg, arg_sym); return(fx_is_pair_cdr_s);}
		  if (arg_head == sc->cadr_symbol) {set_opt3_sym(arg, arg_sym); return(fx_is_pair_cadr_s);}
		  if (arg_head == sc->cddr_symbol) {set_opt3_sym(arg, arg_sym); return(fx_is_pair_cddr_s);}
		}
	      if (fx_matches(head, sc->is_null_symbol))
		{
		  if (arg_head == sc->cdr_symbol)  {set_opt3_sym(arg, arg_sym); return(fx_is_null_cdr_s);}
		  if (arg_head == sc->cadr_symbol) {set_opt3_sym(arg, arg_sym); return(fx_is_null_cadr_s);}
		  if (arg_head == sc->cddr_symbol) {set_opt3_sym(arg, arg_sym); return(fx_is_null_cddr_s);}
		}
	      if ((fx_matches(head, sc->is_symbol_symbol)) &&
		  (caadr(arg) == sc->cadr_symbol))
		{set_opt3_sym(arg, arg_sym); return(fx_is_symbol_cadr_s);}

	      if (fx_matches(head, sc->not_symbol))
		{
		  if (arg_head == sc->is_pair_symbol)   {set_opt3_sym(arg, arg_sym); return(fx_not_is_pair_s);}
		  if (arg_head == sc->is_null_symbol)   {set_opt3_sym(arg, arg_sym); return(fx_not_is_null_s);}
		  if (arg_head == sc->is_symbol_symbol) {set_opt3_sym(arg, arg_sym); return(fx_not_is_symbol_s);}
		  return(fx_not_opsq);
		}
	      if ((fx_matches(head, sc->floor_symbol)) && (arg_head == sc->sqrt_symbol))
		{set_opt3_sym(arg, arg_sym); return(fx_floor_sqrt_s);}
	    }
	  if (is_unchanged_global(head)) /* (? (op arg)) where (op arg) might return a let with a ? method etc */
	    {                                /* other possibility: fx_c_a */
	      const uint8_t typ = symbol_type(head);
	      if (typ > 0)                   /* h_safe_c here so the type checker isn't shadowed */
		{
		  set_opt3_sym(arg, cadadr(arg));
		  set_opt3_byte(cdr(arg), typ);
		  if (fn_proc(cadr(arg)) == (s7_function)g_c_pointer_weak1)
		    return(fx_eq_weak1_type_s);
		  return(fx_matches(caadr(arg), sc->car_symbol) ? fx_is_type_car_s : fx_is_type_opsq);
		}}
	  /* this should follow the is_type* check above */
	  if (fx_matches(caadr(arg), sc->car_symbol))
	    {
	      set_opt3_sym(arg, cadadr(arg));
	      return(fx_c_car_s);
	    }
	  if (fx_matches(caadr(arg), sc->cdr_symbol))
	    {
	      set_opt3_sym(arg, cadadr(arg));
	      return(fx_c_cdr_s);
	    }
	  return(fx_c_opsq);

	case HOP_SAFE_C_SC:
	  if (is_unchanged_global(head))
	    {
	      const s7_pointer arg2 = caddr(arg);
	      if (head == sc->add_symbol)
		{
		  if (is_t_real(arg2)) return(fx_add_sf);
		  if (is_t_integer(arg2)) return((integer(arg2) == 1) ? fx_add_s1 : fx_add_si);
		}
	      if (head == sc->subtract_symbol)
		{
		  if (is_t_real(arg2)) return(fx_subtract_sf);
		  if (is_t_integer(arg2)) return((integer(arg2) == 1) ? fx_subtract_s1 : fx_subtract_si);
		}
	      if (head == sc->multiply_symbol)
		{
		  if (is_t_real(arg2)) return(fx_multiply_sf);
		  if (is_t_integer(arg2)) return(fx_multiply_si);
		}
	      if ((fn_proc(arg) == g_memq_2) && (is_pair(arg2))) return(fx_memq_sq_2);
	      if ((fn_proc(arg) == g_is_eq) && (!is_unspecified(arg2))) return(fx_is_eq_sc);

	      if ((is_t_integer(arg2)) && (s7_p_pi_function(global_value(head))))
		{
		  if (head == sc->num_eq_symbol) return((integer(arg2) == 0) ? fx_num_eq_s0 : fx_num_eq_si);
		  if (head == sc->lt_symbol)  return(fx_lt_si);
		  if (head == sc->leq_symbol) return(fx_leq_si);
		  if (head == sc->gt_symbol)  return(fx_gt_si);
		  if (head == sc->geq_symbol) return(fx_geq_si);
		  set_opt3_direct(cdr(arg), s7_p_pi_function(global_value(head)));
		  return(fx_c_si_direct);
		}
	      if ((is_t_real(arg2)) && (real(arg2) == 0.0) && (head == sc->num_eq_symbol)) return(fx_num_eq_s0f);
	      if ((s7_p_pp_function(global_value(head))) && (fn_proc(arg) != g_divide_by_2))
		{
		  if (head == sc->memq_symbol)
		    {
		      if ((is_pair(arg2)) && (is_proper_list_3(sc, cadr(arg2)))) return(fx_memq_sc_3);
		      return(fx_memq_sc);
		    }
		  if ((head == sc->char_eq_symbol) && (is_character(arg2))) return(fx_char_eq_sc); /* maybe fx_char_eq_newline */
		  if (head == sc->lt_symbol)   return(fx_lt_sc); /* integer case handled above */
		  if (head == sc->leq_symbol)  return(fx_leq_sc);
		  if (head == sc->gt_symbol)   return(fx_gt_sc);
		  if (head == sc->geq_symbol)  return(fx_geq_sc);
		  if (head == sc->list_symbol) return(fx_list_sc);
		  set_opt3_direct(cdr(arg), s7_p_pp_function(global_value(head)));
		  return(fx_c_sc_direct);
		}}
	  return(fx_c_sc);

	case HOP_SAFE_C_CS:
	  if (is_unchanged_global(head))
	    {
	      const s7_pointer arg1 = cadr(arg), arg2 = caddr(arg);
	      if (head == sc->cons_symbol) return(fx_cons_cs);
	      if ((head == sc->add_symbol) && (is_t_real(arg1))) return(fx_add_fs);
	      if ((head == sc->subtract_symbol) && (is_t_real(arg1))) return(fx_subtract_fs);
	      if ((head == sc->num_eq_symbol) && (arg1 == int_zero))
		{
		  set_opt3_sym(arg, arg2); /* opt3_location is in use, but the num_eq is ok, so only symbol might care about that info? */
		  return(fx_num_eq_0s);
		}
	      if (head == sc->multiply_symbol)
		{
		  if (is_t_real(arg1)) return(fx_multiply_fs);
		  if (is_t_integer(arg1)) return(fx_multiply_is);
		}}
	  return(fx_c_cs);

	case HOP_SAFE_C_S_opSq:
	  {
	    const s7_pointer arg1p = cdr(arg), arg2 = caddr(arg);
	    if (fx_matches(car(arg2), sc->car_symbol))
	      {
		set_opt2_sym(arg1p, cadr(arg2));
		if (fx_matches(head, sc->hash_table_ref_symbol)) return(fx_hash_table_ref_car);
		return(fx_matches(head, sc->add_symbol) ? fx_add_s_car_s : fx_c_s_car_s);
	      }
	    if ((is_global_and_has_func(head, s7_p_pp_function)) &&
		(is_global_and_has_func(car(arg2), s7_p_p_function)))
	      {
		if ((head == sc->cons_symbol) && (car(arg2) == sc->cdr_symbol)) {set_opt2_sym(cdr(arg), cadr(arg2)); return(fx_cons_s_cdr_s);}
		set_opt1_sym(arg1p, cadr(arg2));
		set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
		set_opt3_direct(arg1p, s7_p_p_function(global_value(car(arg2)))); /* arg opt3 only location, but no change in callgrind */
		if (opt3_direct(arg1p) == (s7_pointer)random_p_p) set_opt3_direct(cdr(arg), random_p_p_wrapped);
		return(fx_c_s_opsq_direct);
	      }}
	  return(fx_c_s_opsq);

	case HOP_SAFE_C_C_opSq:
	  if (is_global_and_has_func(head, s7_p_pp_function))
	    {
	      const s7_pointer arg2 = caddr(arg);
	      if (is_global_and_has_func(car(arg2), s7_p_p_function))
		{
		  set_opt2_direct(cdr(arg), s7_p_pp_function(global_value(head)));
		  set_opt3_direct(cdr(arg), s7_p_p_function(global_value(car(arg2))));
		  set_opt1_sym(cdr(arg), cadr(arg2));
		  return(fx_c_c_opsq_direct);
		}}
	  return(fx_c_c_opsq);

	case HOP_SAFE_C_opSq_C:
	  if (is_unchanged_global(head))
	    {
	      const s7_pointer arg1p = cdr(arg), arg1 = cadr(arg), arg2 = caddr(arg);
	      if ((head == sc->memq_symbol) &&
		  (fx_matches(car(arg1), sc->car_symbol)) &&
		  (is_proper_quote(sc, arg2)) &&
		  (is_pair(cadr(arg2))))
		return((s7_list_length(sc, opt2_con(arg1p)) == 2) ? fx_memq_car_s_2 : fx_memq_car_s);

	      if (head == sc->is_eq_symbol)
		{
		  if (((fx_matches(car(arg1), sc->car_symbol)) || (fx_matches(car(arg1), sc->caar_symbol))) &&
		      (is_proper_quote(sc, arg2)))
		    {
		      set_opt3_sym(arg1p, cadr(arg1));
		      set_opt2_con(arg1p, cadr(arg2));
		      return((car(arg1) == sc->car_symbol) ? fx_is_eq_car_sq : fx_is_eq_caar_sq);
		    }}
	      if (((head == sc->lt_symbol) || (head == sc->num_eq_symbol)) &&
		  (is_t_integer(arg2)) &&
		  (fx_matches(car(arg1), sc->length_symbol)))
		{
		  set_opt3_sym(arg1p, cadr(arg1));
		  set_opt3_con(arg, arg2);
		  return((head == sc->lt_symbol) ? fx_less_length_i : fx_num_eq_length_i);
		}}
	  set_opt1_sym(cdr(arg), cadadr(arg));
	  return(fx_c_opsq_c);

	case HOP_SAFE_C_op_opSqq:
	  return((fx_matches(head, sc->not_symbol)) ? ((fn_proc(cadr(arg)) == g_is_pair) ? fx_not_is_pair_opsq : fx_not_op_opsqq) : fx_c_op_opsqq);

	case HOP_SAFE_C_opSCq:
	  if (fx_matches(head, sc->not_symbol))
	    {
	      if (fn_proc(cadr(arg)) == g_is_eq)
		{
		  const s7_pointer arg1 = cadr(arg);
		  set_opt3_sym(arg, cadr(arg1));
		  set_opt3_con(cdr(arg), (is_pair(caddr(arg1))) ? cadaddr(arg1) : caddr(arg1));
		  return(fx_not_is_eq_sq);
		}
	      return(fx_not_opscq);
	    }
	  return(fx_c_opscq);

	case HOP_SAFE_C_S_opSCq:
	  if (is_global_and_has_func(head, s7_p_pp_function))
	    {
	      const s7_pointer arg1p = cdr(arg), arg2 = caddr(arg);
	      if ((is_global_and_has_func(car(arg2), s7_p_pi_function)) &&
		  (is_t_integer(caddr(arg2))))
		{
		  set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
		  set_opt3_direct(arg1p, s7_p_pi_function(global_value(car(arg2))));
		  set_opt3_sym(arg, cadr(arg2));
		  set_opt1_con(arg1p, caddr(arg2));
		  if (head == sc->num_eq_symbol)
		    {
		      if (car(arg2) == sc->add_symbol) return(fx_num_eq_add_s_si);
		      if (car(arg2) == sc->subtract_symbol) return(fx_num_eq_subtract_s_si);
		    }
		  if ((head == sc->vector_ref_symbol) && (car(arg2) == sc->add_symbol) && (integer(caddr(arg2)) == 1))
		    return(fx_vref_p1);
		  return(fx_c_s_opsiq_direct);
		}
	      if (is_global_and_has_func(car(arg2), s7_p_pp_function))
		{
		  set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
		  set_opt3_direct(arg1p, s7_p_pp_function(global_value(car(arg2))));
		  set_opt3_sym(arg, cadr(arg2));
		  if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		    set_opt3_direct(arg1p, add_p_pp_wrapped);
		  else
		    if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		      set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		    else
		      if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
			set_opt3_direct(arg1p, multiply_p_pp_wrapped);
		  set_opt1_con(arg1p, (is_pair(caddr(arg2))) ? cadaddr(arg2) : caddr(arg2));
		  return(fx_c_s_opscq_direct);
		}}
	  return(fx_c_s_opscq);

	case HOP_SAFE_C_opSSq:
	  if (fx_matches(head, sc->not_symbol))
	    {
	      if (fn_proc(cadr(arg)) == g_is_eq) return(fx_not_is_eq_ss);
	      return(fx_not_opssq);
	    }
	  if ((is_global_and_has_func(head, s7_p_p_function)) &&
	      (is_global_and_has_func(caadr(arg), s7_p_pp_function)))
	    {
	      const s7_pointer arg1p = cdr(arg);
	      set_opt2_direct(arg1p, s7_p_p_function(global_value(head)));
	      set_opt3_direct(arg1p, s7_p_pp_function(global_value(caar(arg1p))));
	      if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		set_opt3_direct(arg1p, add_p_pp_wrapped);
	      else
		if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		  set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		else
		  if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
		    set_opt3_direct(arg1p, multiply_p_pp_wrapped);
	      return(fx_c_opssq_direct);
	    }
	  return(fx_c_opssq);

	case HOP_SAFE_C_C_opSSq:
	  {
	    const s7_pointer arg1p = cdr(arg), s2 = caddr(arg);
	    if ((fx_matches(car(s2), sc->multiply_symbol)) && (cadr(s2) == caddr(s2)))
	      return(fx_c_c_sqr);
	    if ((is_small_real(car(arg1p))) &&
		(is_global_and_has_func(head, s7_p_dd_function)) &&
		(is_global_and_has_func(car(s2), s7_d_pd_function))) /* not * currently (this is for clm) */
	      {
		set_opt3_direct(arg1p, s7_d_pd_function(global_value(car(s2))));
		set_opt2_direct(arg1p, s7_p_dd_function(global_value(head)));
		set_opt3_sym(arg, cadr(s2));
		set_opt1_sym(arg1p, caddr(s2));
		return(fx_c_nc_opssq_direct);
	      }
	    if ((is_global_and_has_func(head, s7_p_pp_function)) &&
		(is_global_and_has_func(car(s2), s7_p_pp_function)))
	      {
		set_opt2_direct(arg1p, s7_p_pp_function(global_value(head)));
		set_opt3_direct(arg1p, s7_p_pp_function(global_value(caaddr(arg))));
		if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		  set_opt3_direct(arg1p, add_p_pp_wrapped);
		else
		  if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		    set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		  else
		    if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
		      set_opt3_direct(arg1p, multiply_p_pp_wrapped);
		set_opt3_sym(arg, cadr(s2));
		set_opt1_sym(arg1p, caddr(s2));
		if ((is_t_real(car(arg1p))) && (head == car(s2)) && (head == sc->multiply_symbol)) return(fx_multiply_c_opssq);
		return(fx_c_c_opssq_direct);
	      }}
	  return(fx_c_c_opssq);

	case HOP_SAFE_C_opSq_opSq:
	  {
	    const s7_pointer arg1p = cdr(arg), arg1 = cadr(arg), arg2 = caddr(arg);
	    if ((is_global_and_has_func(head, s7_p_pp_function)) &&
		(is_global_and_has_func(car(arg1), s7_p_p_function)) &&
		(is_global_and_has_func(car(arg2), s7_p_p_function)))
	      {
		set_opt3_direct(arg, s7_p_pp_function(global_value(head)));
		set_opt2_direct(arg1p, s7_p_p_function(global_value(car(arg1))));
		set_opt3_direct(arg1p, s7_p_p_function(global_value(car(arg2))));
		if ((car(arg1) == car(arg2)) && ((car(arg1) == sc->cdr_symbol) || (car(arg1) == sc->car_symbol)))
		  {
		    set_opt1_sym(arg1p, cadr(arg1));
		    set_opt2_sym(arg1p, cadr(arg2)); /* usable because we know func is cdr|car */
		    return((car(arg1) == sc->cdr_symbol) ? fx_cdr_s_cdr_s : fx_car_s_car_s);
		  }
		set_opt1_sym(arg1p, cadr(arg2)); /* opt2 is taken by second func */
		return(fx_c_opsq_opsq_direct);
	      }}
	  return(fx_c_opsq_opsq);

	case HOP_SAFE_C_op_S_opSqq:
	  return((fx_matches(head, sc->not_symbol)) ? fx_not_op_s_opsqq : fx_c_op_s_opsqq);

	case HOP_SAFE_C_op_opSSqq_S:
	  {
	    const s7_pointer arg1p = cdr(arg), arg1 = cadr(arg);
	    if ((is_global_and_has_func(head, s7_p_pp_function)) &&
		(is_global_and_has_func(car(arg1), s7_p_p_function)) &&
		(is_global_and_has_func(caadr(arg1), s7_p_pp_function)))
	      {
		set_opt3_direct(arg, s7_p_pp_function(global_value(head)));
		set_opt2_direct(arg1p, s7_p_p_function(global_value(car(arg1))));
		set_opt3_direct(arg1p, s7_p_pp_function(global_value(caadr(arg1))));
		if (opt3_direct(arg1p) == (s7_pointer)add_p_pp)
		  set_opt3_direct(arg1p, add_p_pp_wrapped);
		else
		  if (opt3_direct(arg1p) == (s7_pointer)subtract_p_pp)
		    set_opt3_direct(arg1p, subtract_p_pp_wrapped);
		  else
		    if (opt3_direct(arg1p) == (s7_pointer)multiply_p_pp)
		      set_opt3_direct(arg1p, multiply_p_pp_wrapped);

		return(fx_c_op_opssqq_s_direct);
	      }}
	  return(fx_c_op_opssqq_s);

	case HOP_SAFE_C_A:
	  if (fx_matches(head, sc->not_symbol))
	    {
	      if (fx_proc(cdr(arg)) == fx_is_eq_car_sq)
		{
		  set_opt1_sym(cdr(arg), cadadr(cadr(arg)));
		  set_opt3_con(cdr(arg), cadaddr(cadr(arg)));
		  return(fx_not_is_eq_car_sq);
		}
	      return(fx_not_a);
	    }
	  if (is_global_and_has_func(head, s7_p_p_function))
	    {
	      set_opt3_direct(arg, s7_p_p_function(global_value(head)));
	      if ((head == sc->sqrt_symbol) && (fx_proc(cdr(arg)) == fx_add_sqr_sqr))
		{
		  set_opt1_sym(cdr(arg), cadr(cadr(cadr(arg))));  /* opt1_cfunc(arg) is set */
		  set_opt3_sym(cdr(arg), cadr(caddr(cadr(arg)))); /* opt3(arg) is sqrt_p_p but used to be clobbered anyway */
		  return(fx_hypot);
		}
	      return(fx_c_a_direct);
	    }
	  return(fx_c_a);

	case HOP_SAFE_C_AC:
	  if (fn_proc(arg) == g_cons) return(fx_cons_ac);
	  if (fx_matches(head, sc->is_eq_symbol)) return(fx_is_eq_ac);
	  if (is_global_and_has_func(head, s7_p_pp_function))
	    {
	      const s7_pointer arg1p = cdr(arg);
	      set_opt3_direct(arg1p, s7_p_pp_function(global_value(head)));
	      if ((opt3_direct(arg1p) == (s7_pointer)string_ref_p_pp) && (is_t_integer(caddr(arg))) && (integer(caddr(arg)) == 0))
		set_opt3_direct(arg1p, string_ref_p_p0);
	      if (opt3_direct(arg1p) == (s7_pointer)memq_p_pp)
		{
		  if (fn_proc(arg) == g_memq_2)
		    set_opt3_direct(arg1p, memq_2_p_pp);
		  else
		    if ((is_pair(caddr(arg))) && (is_proper_list_3(sc, cadaddr(arg))))
		      set_opt3_direct(arg1p, memq_3_p_pp);
		    else
		      if (fn_proc(arg) == g_memq_4)
			set_opt3_direct(arg1p, memq_4_p_pp); /* this does not parallel 2 and 3 above (sigh) */
		}
	      else
		if ((is_t_real(opt3_con(arg))) && (opt3_direct(arg1p) == (s7_pointer)lt_p_pp))
		  return(fx_lt_ad);
	      if ((is_t_integer(opt3_con(arg))) && (s7_p_pi_function(global_value(head))))
		{
		  set_opt3_direct(arg1p, s7_p_pi_function(global_value(head)));
		  if (integer(opt3_con(arg)) == 1)
		    {
		      if (opt3_direct(arg1p) == (s7_pointer)g_sub_xi)
			return(fx_sub_a1);
		      else
			if (opt3_direct(arg1p) == (s7_pointer)add_p_pi)
			  return(fx_add_a1);
		    }
		  return(fx_c_ai_direct);
		}
	      return(fx_c_ac_direct);
	    }
	  return(fx_c_ac);

	case HOP_SAFE_C_CA:

	  if ((fx_proc(cddr(arg)) == fx_random_i)) set_fx_direct(cddr(arg), fx_random_i_wrapped);
	  return((fn_proc(arg) == g_cons) ? fx_cons_ca : fx_c_ca);

	case HOP_SAFE_C_SA:
	  if ((fx_proc(cddr(arg)) == fx_random_i)) set_fx_direct(cddr(arg), fx_random_i_wrapped);
	  if (fn_proc(arg) == g_multiply_2) return(fx_multiply_sa);
	  if (fn_proc(arg) == g_add_2) return(fx_add_sa);
	  if (is_global_and_has_func(head, s7_p_pp_function))
	    {
	      set_opt3_direct(cdr(arg), s7_p_pp_function(global_value(head)));
	      return((fn_proc(arg) == g_cons) ? fx_cons_sa : fx_c_sa_direct);
	    }
	  return(fx_c_sa);

	case HOP_SAFE_C_AS:
	  if (fn_proc(arg) == g_add_2) return(fx_add_as);
	  if (is_global_and_has_func(head, s7_p_pp_function))
	    {
	      set_opt3_direct(cdr(arg), s7_p_pp_function(global_value(head)));
	      return((fn_proc(arg) == g_cons) ? fx_cons_as : fx_c_as_direct);
	    }
	  return(fx_c_as);

	case HOP_SAFE_C_AA:  /* (* wr (float-vector-ref rl 0 j)) (* wr (block-ref (vector-ref rl j) 0)) (- (float-vector-ref rl 0 i) tempr)  */
	  if (fn_proc(arg) == g_add_2)            return(fx_add_aa);
	  if (fn_proc(arg) == g_subtract_2)       return(fx_subtract_aa);
	  if (fn_proc(arg) == g_multiply_2)       return(fx_multiply_aa);
	  if (fn_proc(arg) == g_number_to_string) return(fx_number_to_string_aa);
	  if (fn_proc(arg) == g_cons)             return(fx_cons_aa);
	  return(fx_c_aa);

	case HOP_SAFE_C_opAAq:
	  return((fx_proc(cdadr(arg)) == fx_s) ? fx_c_opsaq : fx_c_opaaq);

	case HOP_SAFE_C_NA:
	  return((fn_proc(arg) == g_vector) ? fx_vector_na : fx_c_na);

	case HOP_SAFE_C_ALL_CA:
	  return((fn_proc(arg) == g_simple_inlet) ? fx_inlet_ca : fx_c_all_ca);

	case HOP_SAFE_CLOSURE_S_A:
	  {
	    const s7_pointer body = car(closure_body(opt1_lambda(arg)));
	    const s7_pointer par = car(closure_pars(opt1_lambda(arg)));
	    if (is_pair(body))
	      {
		if (optimize_op(body) == OP_AND_2A)
		  {
		    if ((fx_matches(caadr(body), sc->is_pair_symbol)) &&
			(cadadr(body) == par))                  /* (lambda (x) (and (pair? x) (pair? (cdr x)))) */
		      return(fx_safe_closure_s_and_pair);       /* lint arg: (len>1? init), args: (x) body: (and (pair? x) (pair? (cdr x))) */
		    return(fx_safe_closure_s_and_2a);
		  }
		if (optimize_op(body) == HOP_SAFE_C_opSq_C)
		  {
		    if ((fn_proc(body) == g_cdr_let_ref) &&
			(cadadr(body) == par))                  /* (lambda (v) (cdr v)) -- many cases in lint.scm */
		      {
			set_opt2_sym(cdr(arg), cadaddr(body));
			return(fx_cdr_let_ref_s); /* (var-ref local-var) -> (let-ref (cdr v=local_var) 'ref) */
		      }}}
	    return((fx_proc(closure_body(opt1_lambda(arg))) == fx_sqr_t) ? fx_safe_closure_s_sqr : fx_safe_closure_s_a);
	  }

	case HOP_SAFE_CLOSURE_S_TO_SC:
	  {
	    const s7_pointer body = car(closure_body(opt1_lambda(arg)));
	    if (fn_proc(body) == g_vector_ref_2) return(fx_safe_closure_s_to_vref);
	    if ((is_t_integer(caddr(body))) && (integer(caddr(body)) == 1))
	      {
		if (car(body) == sc->subtract_symbol) return(fx_safe_closure_s_to_sub1);
		if (car(body) == sc->add_symbol) return(fx_safe_closure_s_to_add1);
	      }
	    return(fx_safe_closure_s_to_sc);
	  }

	case HOP_SAFE_CLOSURE_A_TO_SC:
	  return((fn_proc(car(closure_body(opt1_lambda(arg)))) == g_vector_ref_2) ? fx_safe_closure_a_to_vref : fx_safe_closure_a_to_sc);

	case HOP_SAFE_CLOSURE_A_A:
	  if (fx_proc(closure_body(opt1_lambda(arg))) == fx_and_2a)
	    return(fx_safe_closure_a_and_2a);
	  return((fx_proc(closure_body(opt1_lambda(arg))) == fx_sqr_t) ? fx_safe_closure_a_sqr : fx_safe_closure_a_a);

	case HOP_SAFE_CLOSURE_3S_A:
	  if (fx_proc(closure_body(opt1_lambda(arg))) == fx_vref_vref_tu_v) return(fx_vref_vref_3_no_let);
	  return(fx_function[optimize_op(arg)]);

	case OP_IMPLICIT_STARLET_REF_S:
	  if (opt3_int(arg) == sl_print_length) return(fx_implicit_starlet_print_length);
	  if (opt3_int(arg) == sl_safety) return(fx_implicit_starlet_safety);
	  return(fx_implicit_starlet_ref_s);

	case HOP_C:
	  if ((is_unchanged_global(head)) && (head == sc->curlet_symbol)) return(fx_curlet);
	  /* fall through */

	default:
	  /* if ((S7_DEBUGGING) && (!fx_function[optimize_op(arg)]) && (is_h_optimized(arg))) fprintf(stderr, "fx_choose %s %s\n", op_names[optimize_op(arg)], display(arg)); */
	  /* this includes unsafe c funcs (hop_c_a) and p-arg safe funcs (hop_safe_c_p) -- name needs "safe" and no "p" */
	  return(fx_function[optimize_op(arg)]);
	}} /* is_optimized */

  if (is_safe_quote(sc, car(arg)))
    {
      check_quote(sc, arg);
      return(fx_q);
    }
  return(NULL);
}
