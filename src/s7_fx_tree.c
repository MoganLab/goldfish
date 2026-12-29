#include "s7_internal.h"
#include "s7_fx_tree.h"
static bool fx_tree_local_with_fx(s7_scheme *sc, s7_pointer p, s7_function f) { set_fx_direct(p, f); return(true); }


#define with_fx(P, F) fx_tree_local_with_fx(sc, P, F)
#define is_global_and_has_func(P, Func) ((is_unchanged_global(P)) && (Func(global_value(P)))) /* Func = s7_p_pp_function and friends */
#define is_unchanged_global(P) ((is_symbol(P)) && (is_defined_global(P)) && (is_eq_initial_value(P, global_value(P))))
s7_pointer fx_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_U(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_V(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_iterate_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_iterate_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_s1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_T1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_s1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_T1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sca(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_Tca(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_s0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_oi(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_Ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_scs_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_TcU_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hash_table_ref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hash_table_ref_TV(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_TU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_U1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_U1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_U(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_U(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_V(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_V1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_to(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_tT(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_to(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_tT(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_tT(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_to(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_tT(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_tU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ts_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tU_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_tU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_us(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_uU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_vs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_vU(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sqr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sqr_T(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_g(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer cddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer fx_cddr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cadr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eof_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eof_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_string_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_string_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_vector_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_vector_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_integer_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_integer_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_procedure_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_procedure_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_length_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_length_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_real_part_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_real_part_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_imag_part_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_imag_part_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cddr_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_positive_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_zero_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_u_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cadr_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eof_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cdr_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_v_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cadr_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cddr_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_iterate_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_o_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_char_eq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_char_eq_tc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_tf(s7_scheme *sc, s7_pointer arg);
s7_pointer g_less_xf(s7_scheme *sc, s7_pointer args);
s7_pointer fx_lt_tf(s7_scheme *sc, s7_pointer arg);
s7_pointer g_less_x0(s7_scheme *sc, s7_pointer args);
s7_pointer fx_lt_t0(s7_scheme *sc, s7_pointer arg);
s7_pointer g_less_xi(s7_scheme *sc, s7_pointer args);
s7_pointer fx_lt_t2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_t1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer g_geq_xf(s7_scheme *sc, s7_pointer args);
s7_pointer fx_geq_tf(s7_scheme *sc, s7_pointer arg);
s7_pointer g_geq_xi(s7_scheme *sc, s7_pointer args);
s7_pointer fx_geq_t0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer g_leq_xi(s7_scheme *sc, s7_pointer args);
s7_pointer fx_leq_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer g_greater_xi(s7_scheme *sc, s7_pointer args);
s7_pointer fx_gt_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sc_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vector_ref_tc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tc_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_si_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer remainder_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer fx_c_ti_remainder(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ti_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_tc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_t1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_t1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_tf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_sf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_tf(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_si(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_t0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_tc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_uc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_u0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ui(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_u1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_u1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ui(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_ui(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_uc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_ui(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_ui(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_v0(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_vi(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_v1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_v1(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_vi(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_vc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_oc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_is(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_it(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_fs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ft(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ct_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ss_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tu_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_memq_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_multiply_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_tv(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_tg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_leq_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_sg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_tg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_tg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sqr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sqr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_to(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_ts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_st(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_gt_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_st_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_hash_table_ref_st(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_st(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_gt(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_ot(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_st(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_lt_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_ot(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_st(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_us(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_uv(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_us(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_subtract_us(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_uv(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sref_ss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sref_su(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_vu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_vo(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_geq_vs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_at(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_sref_t_last(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ta(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sa_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ua_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ua(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_scs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tcs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tcu_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tcs_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tuc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ctv(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sss(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sss_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tuv_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tuv(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tus(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vset_sts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sts(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_tsa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sta(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cdr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cadr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_cadr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cddr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cdr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cadr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cadr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cddr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_null_cddr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_null_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_null_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_symbol_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_symbol_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_symbol_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cdr_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_cdr_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_type_optq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_opsq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_optq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_car_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_null_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_pair_cdr_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_is_pair_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_s_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_car_s_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_car_t_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_car_t_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_car_u_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cons_opuq_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opuq_t_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opuq_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_car_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opuq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_t_car_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_car_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_u_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_u_opvq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_car_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_opsq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_optq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_s_car_s(s7_scheme *sc, s7_pointer arg);
s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer fx_is_eq_car_car_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_car_t_car_u(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_car_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_eq_car_tq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_c(s7_scheme *sc, s7_pointer arg);
s7_pointer g_cdr_let_ref(s7_scheme *sc, s7_pointer args);
s7_pointer fx_c_optq_c_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_i_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opstq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optuq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optuq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer fx_is_zero_remainder_o(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opstq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_lt_ut(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_oputq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_zero_remainder_ti(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optcq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opssq_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opstq_c_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opstq_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opscq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opucq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opscq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opsiq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opoiq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_u_optiq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opscq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_u_optcq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_cs(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_optq_cu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_opssq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_car_v_add_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_num_eq_car_v_subtract_tu(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opsq_optuq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_ss_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_go_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_gs_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_vref_tu_v(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_add_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_gt_add_tu_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sub_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_add_sub_tu_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_vref_g_vref_gt(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opssq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opstq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_t_opsuq_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_not_op_optq_sq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ac(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ac_direct(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_is_zero_remainder_car(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_t_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_if_o_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_len2_t(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_len3_t(s7_scheme *sc, s7_pointer arg);

extern s7_pointer int_zero;

/* Functions migrated from src/s7.c */
static bool o_var_ok(const s7_pointer p, const s7_pointer var1, const s7_pointer var2, const s7_pointer var3) {return((p != var1) && (p != var2) && (p != var3));}

static bool fx_tree_out(s7_scheme *sc, s7_pointer tree, const s7_pointer var1, const s7_pointer var2, const s7_pointer var3, bool unused_more_vars)
{
  const s7_pointer p = car(tree);
  const s7_function pfunc = fx_proc(tree);
  if (is_symbol(p))
    {
      if ((pfunc == fx_s) || (pfunc == fx_o))
	{
	  if (p == var1) return(with_fx(tree, fx_T));
	  if (p == var2) return(with_fx(tree, fx_U));
	  if (p == var3) return(with_fx(tree, fx_V));
	}
      return(false);
    }
  if ((is_pair(p)) && (is_pair(cdr(p))))
    {
      const s7_pointer arg1 = cadr(p);
      if (arg1 == var1)
	{
	  if ((pfunc == fx_c_s) || (pfunc == fx_c_o)) return(with_fx(tree, fx_c_T)); /* fx_c_T_direct got no hits */
	  if ((pfunc == fx_car_s) || (pfunc == fx_car_o)) return(with_fx(tree, fx_car_T));
	  if ((pfunc == fx_cdr_s) || (pfunc == fx_cdr_o)) return(with_fx(tree, fx_cdr_T));
	  if (pfunc == fx_is_null_s)   return(with_fx(tree, fx_is_null_T));
	  if (pfunc == fx_iterate_o)   return(with_fx(tree, fx_iterate_T));
	  if (pfunc == fx_subtract_s1) return(with_fx(tree, fx_subtract_T1));
	  if (pfunc == fx_add_s1)      return(with_fx(tree, fx_add_T1));
	  if (pfunc == fx_c_sca)       return(with_fx(tree, fx_c_Tca));
	  if ((pfunc == fx_num_eq_si) || (pfunc == fx_num_eq_s0) || (pfunc == fx_num_eq_oi)) return(with_fx(tree, fx_num_eq_Ti));
	  /* if (pfunc == fx_cons_ss)     return(with_fx(tree, fx_cons_Ts)); */ /* can be fooled -- there is no fx_cons_us etc -- need fx_cons_os */
	  /* if (pfunc == fx_multiply_ss) return(with_fx(tree, fx_multiply_Ts)); */ /* this also can be fooled? */
	  if ((pfunc == fx_c_scs_direct) && (cadddr(p) == var2)) return(with_fx(tree, fx_c_TcU_direct));
	  if ((pfunc == fx_hash_table_ref_ss) && (var3 == caddr(p))) return(with_fx(tree, fx_hash_table_ref_TV));
	  if ((pfunc == fx_geq_ss) && (var2 == caddr(p))) return(with_fx(tree, fx_geq_TU));
	}
      else
	if (arg1 == var2)
	  {
	    if (pfunc == fx_subtract_s1) return(with_fx(tree, fx_subtract_U1));
	    if (pfunc == fx_add_s1) return(with_fx(tree, fx_add_U1));
	    if ((pfunc == fx_car_s) || (pfunc == fx_car_o)) return(with_fx(tree, fx_car_U));
	    if ((pfunc == fx_cdr_s) || (pfunc == fx_cdr_o)) return(with_fx(tree, fx_cdr_U));
	  }
	else
	  if (arg1 == var3)
	    {
	      if ((pfunc == fx_c_s) || (pfunc == fx_c_o)) return(with_fx(tree, fx_c_V));
	      if (pfunc == fx_add_s1) return(with_fx(tree, fx_add_V1));
	    }
	  else
	    if (is_pair(cddr(p)))
	      {
		if (caddr(p) == var1)
		  {
		    if ((pfunc == fx_num_eq_ts) || (pfunc == fx_num_eq_to)) return(with_fx(tree, fx_num_eq_tT));
		    if ((pfunc == fx_gt_ts) || (pfunc == fx_gt_to)) return(with_fx(tree, fx_gt_tT));
		    if (pfunc == fx_lt_ts) return(with_fx(tree, fx_lt_tT));
		    if ((pfunc == fx_geq_ts) || (pfunc == fx_geq_to)) return(with_fx(tree, fx_geq_tT));
		  }
		else
		  if (caddr(p) == var2)
		    {
		      if (pfunc == fx_c_ts)        return(with_fx(tree, fx_c_tU));
		      if (pfunc == fx_cons_ts)     return(with_fx(tree, fx_cons_tU));
		      if (pfunc == fx_c_ts_direct) return(with_fx(tree, fx_c_tU_direct));
		      if (pfunc == fx_lt_ts)       return(with_fx(tree, fx_lt_tU));
		      if (pfunc == fx_num_eq_us)   return(with_fx(tree, fx_num_eq_uU));
		      if (pfunc == fx_num_eq_vs)   return(with_fx(tree, fx_num_eq_vU));
		    }
		  else
		    if ((pfunc == fx_add_sqr_s) && (cadr(arg1) == var1)) return(with_fx(tree, fx_add_sqr_T));
	      }}
  return(false);
}

void fx_tree_outer(s7_scheme *sc, s7_pointer tree, s7_pointer var1, s7_pointer var2, s7_pointer var3, bool more_vars)
{
  if ((!is_pair(tree)) ||
      ((is_symbol(car(tree))) && (is_definer_or_binder(car(tree)))) ||
      (is_syntax(car(tree))))
    return;
  if ((!has_fx(tree)) ||
      (!fx_tree_out(sc, tree, var1, var2, var3, more_vars)))
    fx_tree_outer(sc, car(tree), var1, var2, var3, more_vars);
  fx_tree_outer(sc, cdr(tree), var1, var2, var3, more_vars);
}

bool fx_tree_in(s7_scheme *sc, const s7_pointer tree, const s7_pointer var1, const s7_pointer var2, const s7_pointer var3, bool more_vars)
{
  const s7_pointer p = car(tree);
  s7_function pfunc;
  if (is_symbol(p))
    {
      if (fx_proc(tree) == fx_s)
	{
	  if (p == var1) return(with_fx(tree, fx_t));
	  if (p == var2) return(with_fx(tree, fx_u));
	  if (p == var3) return(with_fx(tree, fx_v));
	  if (is_defined_global(p)) return(with_fx(tree, fx_g));
	  if (!more_vars) return(with_fx(tree, fx_o));
	}
      return(false);
    }
  if ((!is_pair(p)) || (is_fx_treed(tree)) || (!has_fx(tree))) return(false);
  set_fx_treed(tree);
  pfunc = fx_proc(tree);
  switch (optimize_op(p))
    {
    case HOP_SAFE_C_S:
      if (cadr(p) == var1)
	{
	  if (pfunc == fx_c_s)         return(with_fx(tree, fx_c_t));
	  if (pfunc == fx_c_s_direct)  return(with_fx(tree, (opt2_direct(cdr(p)) == (s7_pointer)cddr_p_p) ? fx_cddr_t : fx_c_t_direct));
	  if (pfunc == fx_car_s)       return(with_fx(tree, fx_car_t));
	  if (pfunc == fx_cdr_s)       return(with_fx(tree, fx_cdr_t));
	  if (pfunc == fx_cddr_s)      return(with_fx(tree, fx_cddr_t));
	  if (pfunc == fx_cadr_s)      return(with_fx(tree, fx_cadr_t));
	  if (pfunc == fx_not_s)       return(with_fx(tree, fx_not_t));
	  if (pfunc == fx_is_null_s)   return(with_fx(tree, fx_is_null_t));
	  if (pfunc == fx_is_pair_s)   return(with_fx(tree, fx_is_pair_t));
	  if (pfunc == fx_is_symbol_s) return(with_fx(tree, fx_is_symbol_t));
	  if (pfunc == fx_is_eof_s)    return(with_fx(tree, fx_is_eof_t));
	  if (pfunc == fx_is_string_s) return(with_fx(tree, fx_is_string_t));
	  if (pfunc == fx_is_vector_s) return(with_fx(tree, fx_is_vector_t));
	  if (pfunc == fx_is_integer_s) return(with_fx(tree, fx_is_integer_t));
	  if (pfunc == fx_is_procedure_s) return(with_fx(tree, fx_is_procedure_t));
	  if (pfunc == fx_is_type_s)   return(with_fx(tree, fx_is_type_t));
	  if (pfunc == fx_length_s)    return(with_fx(tree, fx_length_t));
	  if (pfunc == fx_real_part_s) return(with_fx(tree, fx_real_part_t));
	  if (pfunc == fx_imag_part_s) return(with_fx(tree, fx_imag_part_t));
	  return(false);
	}
      if (cadr(p) == var2)
	{
	  if (pfunc == fx_c_s)
	    {
	      if (is_global_and_has_func(car(p), s7_p_p_function))
		{
		  set_opt2_direct(cdr(p), s7_p_p_function(global_value(car(p))));
		  return(with_fx(tree, (car(p) == sc->cddr_symbol) ? fx_cddr_u :
				         ((car(p) == sc->is_positive_symbol) ? fx_is_positive_u :
				           ((car(p) == sc->is_zero_symbol) ? fx_is_zero_u : fx_c_u_direct))));
		}
	      return(with_fx(tree, fx_c_u));
	    }
	  if (pfunc == fx_c_s_direct)
	    return(with_fx(tree, (car(p) == sc->cddr_symbol) ? fx_cddr_u :
			           ((car(p) == sc->is_positive_symbol) ? fx_is_positive_u :
				     ((car(p) == sc->is_zero_symbol) ? fx_is_zero_u : fx_c_u_direct))));
	  if (pfunc == fx_cdr_s)       return(with_fx(tree, fx_cdr_u));
	  if (pfunc == fx_cadr_s)      return(with_fx(tree, fx_cadr_u));
	  if (pfunc == fx_cddr_s)      return(with_fx(tree, fx_cddr_u));
	  if (pfunc == fx_car_s)       return(with_fx(tree, fx_car_u));
	  if (pfunc == fx_is_null_s)   return(with_fx(tree, fx_is_null_u));
	  if (pfunc == fx_is_type_s)   return(with_fx(tree, fx_is_type_u));
	  if (pfunc == fx_is_pair_s)   return(with_fx(tree, fx_is_pair_u));
	  if (pfunc == fx_is_symbol_s) return(with_fx(tree, fx_is_symbol_u));
	  if (pfunc == fx_is_eof_s)    return(with_fx(tree, fx_is_eof_u));
	  return(false);
	}
      if (cadr(p) == var3)
	{
	  if (pfunc == fx_cdr_s)      return(with_fx(tree, fx_cdr_v));
	  if (pfunc == fx_is_null_s)  return(with_fx(tree, fx_is_null_v));
	  if (pfunc == fx_is_pair_s)  return(with_fx(tree, fx_is_pair_v));
	  if (pfunc == fx_c_s)        return(with_fx(tree, fx_c_v));
	  if (pfunc == fx_c_s_direct) return(with_fx(tree, fx_c_v_direct));
	  return(false);
	}
      if (!more_vars)
	{
	  if (pfunc == fx_is_null_s)  return(with_fx(tree, fx_is_null_o));
	  if (pfunc == fx_car_s)      return(with_fx(tree, fx_car_o));
	  if (pfunc == fx_cdr_s)      return(with_fx(tree, fx_cdr_o));
	  if (pfunc == fx_cadr_s)     return(with_fx(tree, fx_cadr_o));
	  if (pfunc == fx_cddr_s)     return(with_fx(tree, fx_cddr_o));
	  if (pfunc == fx_iterate_s)  return(with_fx(tree, fx_iterate_o));
	  if (pfunc == fx_not_s)      return(with_fx(tree, fx_not_o));
	  if (pfunc == fx_c_s_direct) return(with_fx(tree, fx_c_o_direct));
	  if (pfunc == fx_c_s)        return(with_fx(tree, fx_c_o));
	}
      break;

    case HOP_SAFE_C_SC:
      if (cadr(p) == var1)
	{
	  if ((pfunc == fx_char_eq_sc) || (fn_proc(p) == g_char_equal_2)) return(with_fx(tree, fx_char_eq_tc));
	  if (pfunc == fx_c_sc)           return(with_fx(tree, fx_c_tc));
	  if (pfunc == fx_add_sf)         return(with_fx(tree, fx_add_tf));
	  if (fn_proc(p) == g_less_xf)    return(with_fx(tree, fx_lt_tf));
	  if (fn_proc(p) == g_less_x0)    return(with_fx(tree, fx_lt_t0));
	  if (fn_proc(p) == g_less_xi)
	    return(with_fx(tree, (integer(caddr(p)) == 2) ? fx_lt_t2 : ((integer(caddr(p)) == 1) ? fx_lt_t1 : fx_lt_ti)));
	  if (fn_proc(p) == g_geq_xf)     return(with_fx(tree, fx_geq_tf));
	  if (fn_proc(p) == g_geq_xi)     return(with_fx(tree, (integer(caddr(p)) == 0) ? fx_geq_t0 : fx_geq_ti));
	  if (fn_proc(p) == g_leq_xi)     return(with_fx(tree, fx_leq_ti));
	  if (fn_proc(p) == g_greater_xi) return(with_fx(tree, fx_gt_ti));
	  if (pfunc == fx_leq_si)         return(with_fx(tree, fx_leq_ti));
	  if (pfunc == fx_gt_si)          return(with_fx(tree, fx_gt_ti));

	  if (pfunc == fx_c_sc_direct) /* p_pp cases */
	    {
	      if ((opt3_direct(cdr(p)) == (s7_pointer)s7i_vector_ref_p_pp) && (is_t_integer(caddr(p))))
		return(with_fx(tree, fx_vector_ref_tc));
	      if ((opt3_direct(cdr(p)) == (s7_pointer)string_ref_p_pp) && (is_t_integer(caddr(p))) && (integer(caddr(p)) == 0))
		set_opt3_direct(cdr(p), string_ref_p_p0);
	      return(with_fx(tree, fx_c_tc_direct));
	    }
	  if (pfunc == fx_c_si_direct) /* p_pi cases */
	    {
	      if (opt3_direct(cdr(p)) == (s7_pointer)vector_ref_p_pi)
		return(with_fx(tree, fx_vector_ref_tc));
	      if ((opt3_direct(cdr(p)) == (s7_pointer)string_ref_p_pi) && (integer(caddr(p)) == 0))
		set_opt3_direct(cdr(p), string_ref_p_p0);
	      return(with_fx(tree, (opt3_direct(cdr(p)) == (s7_pointer)remainder_p_pi) ? fx_c_ti_remainder : fx_c_ti_direct));
	    }
	  if (pfunc == fx_is_eq_sc)    return(with_fx(tree, fx_is_eq_tc));
	  if (pfunc == fx_add_s1)      return(with_fx(tree, fx_add_t1));
	  if (pfunc == fx_add_si)      return(with_fx(tree, fx_add_ti));
	  if (pfunc == fx_subtract_s1) return(with_fx(tree, fx_subtract_t1));
	  if (pfunc == fx_subtract_si) return(with_fx(tree, fx_subtract_ti));
	  if (pfunc == fx_subtract_sf) return(with_fx(tree, fx_subtract_tf));
	  if (pfunc == fx_multiply_sf) return(with_fx(tree, fx_multiply_tf));
	  if (pfunc == fx_multiply_si) return(with_fx(tree, fx_multiply_ti));
	  if (pfunc == fx_lt_si) /* is this ever hit? */
	    return(with_fx(tree, (integer(caddr(p)) == 2) ? fx_lt_t2 : ((integer(caddr(p)) == 1) ? fx_lt_t1 : fx_lt_ti)));
	  if (pfunc == fx_num_eq_si)   return(with_fx(tree, fx_num_eq_ti));
	  if (pfunc == fx_num_eq_s0)   return(with_fx(tree, fx_num_eq_t0));
	  if (pfunc == fx_memq_sc)     return(with_fx(tree, fx_memq_tc));
	  return(false);
	}
      if (cadr(p) == var2)
	{
	  if (pfunc == fx_c_sc)        return(with_fx(tree, fx_c_uc));
	  if (pfunc == fx_num_eq_s0)   return(with_fx(tree, fx_num_eq_u0));
	  if (pfunc == fx_num_eq_si)   return(with_fx(tree, fx_num_eq_ui));
	  if (pfunc == fx_add_s1)      return(with_fx(tree, fx_add_u1));
	  if (pfunc == fx_subtract_s1) return(with_fx(tree, fx_subtract_u1));
	  if (pfunc == fx_subtract_si) return(with_fx(tree, fx_subtract_ui));
	  if (pfunc == fx_multiply_si) return(with_fx(tree, fx_multiply_ui));
	  if (pfunc == fx_is_eq_sc)    return(with_fx(tree, fx_is_eq_uc));
	  if (pfunc == fx_leq_si)      return(with_fx(tree, fx_leq_ui));
	  if (pfunc == fx_gt_si)       return(with_fx(tree, fx_gt_ui));
	  return(false);
	}
      if (cadr(p) == var3)
	{
	  if (pfunc == fx_num_eq_s0)   return(with_fx(tree, fx_num_eq_v0));
	  if (pfunc == fx_num_eq_si)   return(with_fx(tree, fx_num_eq_vi));
	  if (pfunc == fx_add_s1)      return(with_fx(tree, fx_add_v1));
	  if (pfunc == fx_subtract_s1) return(with_fx(tree, fx_subtract_v1));
	  if (pfunc == fx_leq_si)      return(with_fx(tree, fx_leq_vi));
	  if (pfunc == fx_c_sc)        return(with_fx(tree, fx_c_vc));
	  return(false);
	}
      if (!more_vars)
	{
	  if (pfunc == fx_num_eq_si) return(with_fx(tree, fx_num_eq_oi));
	  if ((pfunc == fx_c_sc) && (o_var_ok(cadr(p), var1, var2, var3))) return(with_fx(tree, fx_c_oc));
	}
      break;

    case HOP_SAFE_C_CS:
      if (caddr(p) == var1)
	{
	  if ((car(p) == sc->cons_symbol) && (is_unchanged_global(sc->cons_symbol))) return(with_fx(tree, fx_cons_ct));
	  if (pfunc == fx_multiply_is) return(with_fx(tree, fx_multiply_it));
	  if (pfunc == fx_add_fs) return(with_fx(tree, fx_add_ft));
	  if (pfunc == fx_c_cs)
	    {
	      if (is_global_and_has_func(car(p), s7_p_pp_function))
		{
		  if (fn_proc(p) == g_tree_set_memq_syms)
		    set_opt3_direct(cdr(p), tree_set_memq_syms_direct);
		  else set_opt3_direct(cdr(p), s7_p_pp_function(global_value(car(p))));
		  set_fx_direct(tree, fx_c_ct_direct);
		}
	      else set_fx_direct(tree, fx_c_ct);
	      return(true);
	    }}
      if ((caddr(p) == var2) && (pfunc == fx_c_cs)) return(with_fx(tree, fx_c_cu));
      break;

    case HOP_SAFE_C_SS:
      {
	const s7_pointer arg1 = cadr(p), arg2 = caddr(p);
	if (arg1 == var1)
	  {
	    if (pfunc == fx_c_ss)        return(with_fx(tree, (arg2 == var2) ? fx_c_tu : fx_c_ts));
	    if (pfunc == fx_c_ss_direct) return(with_fx(tree, (arg2 == var2) ? fx_c_tu_direct : fx_c_ts_direct));
	    if (pfunc == fx_add_ss)      return(with_fx(tree, (arg2 == var2) ? fx_add_tu : fx_add_ts));
	    if (pfunc == fx_subtract_ss) return(with_fx(tree, (arg2 == var2) ? fx_subtract_tu : fx_subtract_ts));
	    if (pfunc == fx_cons_ss)     return(with_fx(tree, (arg2 == var2) ? fx_cons_tu : fx_cons_ts));
	    if (arg2 == var2)
	      {
		if (pfunc == fx_gt_ss)       return(with_fx(tree, fx_gt_tu));
		if (pfunc == fx_lt_ss)       return(with_fx(tree, fx_lt_tu));
		if (pfunc == fx_leq_ss)      return(with_fx(tree, fx_leq_tu));
		if (pfunc == fx_geq_ss)      return(with_fx(tree, fx_geq_tu));
		if (pfunc == fx_multiply_ss) return(with_fx(tree, fx_multiply_tu));
		if (pfunc == fx_num_eq_ss)   return(with_fx(tree, fx_num_eq_tu));
		if (pfunc == fx_memq_ss)     return(with_fx(tree, fx_memq_tu));
	      }
	    if (pfunc == fx_multiply_ss) return(with_fx(tree, fx_multiply_ts));
	    if (pfunc == fx_num_eq_ss)
	      {
		if (arg2 == var3) return(with_fx(tree, fx_num_eq_tv));
		if (is_defined_global(arg2)) return(with_fx(tree, fx_num_eq_tg));
		if ((!more_vars) && (o_var_ok(arg2, var1, var2, var3))) return(with_fx(tree, fx_num_eq_to));
		return(with_fx(tree, fx_num_eq_ts));
	      }
	    if (pfunc == fx_geq_ss)
	      {
		if ((!more_vars) && (o_var_ok(arg2, var1, var2, var3))) return(with_fx(tree, fx_geq_to));
		return(with_fx(tree, fx_geq_ts));
	      }
	    if (pfunc == fx_leq_ss) return(with_fx(tree, fx_leq_ts));
	    if (pfunc == fx_lt_ss)  return(with_fx(tree, fx_lt_ts));
	    if (pfunc == fx_lt_sg)  return(with_fx(tree, fx_lt_tg));
	    if (pfunc == fx_gt_ss)
	      {
		if (is_defined_global(arg2)) return(with_fx(tree, fx_gt_tg));
		if ((!more_vars) && (o_var_ok(arg2, var1, var2, var3))) return(with_fx(tree, fx_gt_to));
		return(with_fx(tree, fx_gt_ts));
	      }
	    if (pfunc == fx_sqr_s) return(with_fx(tree, fx_sqr_t));
	    if (pfunc == fx_is_eq_ss)
	      {
		if (arg2 == var2) return(with_fx(tree, fx_is_eq_tu));
		if ((!more_vars) && (arg2 != var3) && (arg2 != var1)) return(with_fx(tree, fx_is_eq_to));
		return(with_fx(tree, fx_is_eq_ts));
	      }
	    if (pfunc == fx_vref_ss)
	      {
		if (arg2 == var2) return(with_fx(tree, fx_vref_tu));
		return(with_fx(tree, fx_vref_ts));
	      }}
	if (arg2 == var1)
	  {
	    if (pfunc == fx_c_ss) return(with_fx(tree, fx_c_st));
	    if (pfunc == fx_c_ss_direct) {return(with_fx(tree, (is_defined_global(arg1)) ? fx_c_gt_direct : fx_c_st_direct));}
	    if (pfunc == fx_hash_table_ref_ss) return(with_fx(tree, fx_hash_table_ref_st));
	    if (pfunc == fx_cons_ss) return(with_fx(tree, fx_cons_st));
	    if (pfunc == fx_vref_ss)
	      {
		if (is_defined_global(arg1)) return(with_fx(tree, fx_vref_gt));
		if ((!more_vars) && (arg1 != var2) && (arg1 != var3)) return(with_fx(tree, fx_vref_ot));
		return(with_fx(tree, fx_vref_st));
	      }
	    if ((pfunc == fx_gt_ss) && (arg1 == var2)) return(with_fx(tree, fx_gt_ut));
	    if ((pfunc == fx_lt_ss) && (arg1 == var2)) return(with_fx(tree, fx_lt_ut));
	    if (pfunc == fx_geq_ss)
	      {
		if ((!more_vars) && (o_var_ok(arg1, var1, var2, var3))) return(with_fx(tree, fx_geq_ot));
		return(with_fx(tree, fx_geq_st));
	      }}
	if (arg1 == var2)
	  {
	    if (pfunc == fx_geq_ss) return(with_fx(tree, fx_geq_us));
	    if (pfunc == fx_num_eq_ss) return(with_fx(tree, (arg2 == var1) ? fx_num_eq_ut : fx_num_eq_us));
	    if (pfunc == fx_add_ss) return(with_fx(tree, (arg2 == var1) ? fx_add_ut : ((arg2 == var3) ? fx_add_uv : fx_add_us)));
	    if (pfunc == fx_subtract_ss) return(with_fx(tree, (arg2 == var1) ? fx_subtract_ut : fx_subtract_us));
	    if (arg2 == var3) return(with_fx(tree, fx_c_uv));
	  }
	if ((arg2 == var2) && (pfunc == fx_sref_ss)) return(with_fx(tree, fx_sref_su));
	if (arg1 == var3)
	  {
	    if (pfunc == fx_num_eq_ss) return(with_fx(tree, fx_num_eq_vs));
	    if ((pfunc == fx_add_ss) && (arg2 == var2)) return(with_fx(tree, fx_add_vu));
	    if (pfunc == fx_geq_ss) return(with_fx(tree, ((!more_vars) && (o_var_ok(arg2, var1, var2, var3))) ? fx_geq_vo : fx_geq_vs));
	  }}
      break;

    case HOP_SAFE_C_AS:
      if (caddr(p) == var1) return(with_fx(tree, fx_c_at));
      break;

    case HOP_SAFE_C_SA:
      if (cadr(p) == var1)
	{
	  if ((fx_proc(cddr(p)) == fx_c_opsq_c) &&
	      (cadadr(caddr(p)) == var1) &&
	      (is_t_integer(caddaddr(p))) &&
	      (integer(caddaddr(p)) == 1) &&
	      (car(p) == sc->string_ref_symbol) &&
	      (caaddr(p) == sc->subtract_symbol) &&
#if !WITH_PURE_S7
	      ((caadr(caddr(p)) == sc->string_length_symbol) || (caadr(caddr(p)) == sc->length_symbol)))
#else
	      (caadr(caddr(p)) == sc->length_symbol))
#endif
	    return(with_fx(tree, fx_sref_t_last));
	  return(with_fx(tree, fx_c_ta));
	}
      if (cadr(p) == var2) return(with_fx(tree, (pfunc == fx_c_sa_direct) ? fx_c_ua_direct : fx_c_ua));
      break;

    case HOP_SAFE_C_SCS:
      if (cadr(p) == var1)
	{
	  if (pfunc == fx_c_scs) return(with_fx(tree, fx_c_tcs));
	  if (pfunc == fx_c_scs_direct) return(with_fx(tree, (cadddr(p) == var2) ? fx_c_tcu_direct : fx_c_tcs_direct));
	}
      break;

    case HOP_SAFE_C_SSC:
      if ((cadr(p) == var1) && (caddr(p) == var2)) return(with_fx(tree, fx_c_tuc));
      break;

    case HOP_SAFE_C_CSS:
      if ((caddr(p) == var1) && (cadddr(p) == var3)) return(with_fx(tree, fx_c_ctv));
      break;

    case HOP_SAFE_C_SSS:
      if ((cadr(p) == var1) && ((caddr(p) == var2) && ((pfunc == fx_c_sss) || (pfunc == fx_c_sss_direct))))
	return(with_fx(tree, (cadddr(p) == var3) ? ((pfunc == fx_c_sss_direct) ? fx_c_tuv_direct : fx_c_tuv) : fx_c_tus));
      if (caddr(p) == var1)
	{
	  if (car(p) == sc->vector_set_symbol) return(with_fx(tree, fx_vset_sts));
	  return(with_fx(tree, fx_c_sts));
	}
      break;

    case HOP_SAFE_C_SSA:
      if (cadr(p) == var1) return(with_fx(tree, fx_c_tsa)); /* tua is hit but not called much */
      if (caddr(p) == var1) return(with_fx(tree, fx_c_sta));
      break;

    case HOP_SAFE_C_opSq:
      if (cadadr(p) == var1)
	{
	  if (pfunc == fx_is_pair_car_s)    return(with_fx(tree, fx_is_pair_car_t));
	  if (pfunc == fx_is_pair_cdr_s)    return(with_fx(tree, fx_is_pair_cdr_t));
	  if (pfunc == fx_is_pair_cadr_s)   return(with_fx(tree, fx_is_pair_cadr_t));
	  if (pfunc == fx_is_symbol_cadr_s) return(with_fx(tree, fx_is_symbol_cadr_t));
	  if (pfunc == fx_is_pair_cddr_s)   return(with_fx(tree, fx_is_pair_cddr_t));
	  if (pfunc == fx_is_null_cdr_s)    return(with_fx(tree, fx_is_null_cdr_t));
	  if (pfunc == fx_is_null_cadr_s)   return(with_fx(tree, fx_is_null_cadr_t));
	  if (pfunc == fx_is_null_cddr_s)   return(with_fx(tree, fx_is_null_cddr_t));
	  if (pfunc == fx_not_is_pair_s)    return(with_fx(tree, fx_not_is_pair_t));
	  if (pfunc == fx_not_is_null_s)    return(with_fx(tree, fx_not_is_null_t));
	  if (pfunc == fx_not_is_symbol_s)  return(with_fx(tree, fx_not_is_symbol_t));
	  if (pfunc == fx_is_type_car_s)
	    return(with_fx(tree, (car(p) == sc->is_symbol_symbol) ? fx_is_symbol_car_t : fx_is_type_car_t));
	  if (pfunc == fx_c_opsq)
	    {
	      set_opt1_sym(cdr(p), cadadr(p));
	      if ((is_global_and_has_func(car(p), s7_p_p_function)) &&
		  (is_global_and_has_func(caadr(p), s7_p_p_function)))
		{
		  set_opt2_direct(cdr(p), s7_p_p_function(global_value(car(p))));
		  set_opt3_direct(cdr(p), s7_p_p_function(global_value(caadr(p))));
		  return(with_fx(tree, fx_c_optq_direct));
		}
	      return(with_fx(tree, fx_c_optq));
	    }
	  if (pfunc == fx_c_car_s) return(with_fx(tree, fx_c_car_t));
	  if (pfunc == fx_c_cdr_s) return(with_fx(tree, fx_c_cdr_t));
	  if (pfunc == fx_is_type_opsq) return(with_fx(tree, fx_is_type_optq));
	  if (pfunc == fx_not_opsq)
	    {
	      set_opt3_sym(p, cadadr(p));
	      return(with_fx(tree, (caadr(p) == sc->car_symbol) ? fx_not_car_t : fx_not_optq));
	    }}
      if (cadadr(p) == var2)
	{
	  if (pfunc == fx_c_car_s) return(with_fx(tree, fx_c_car_u));
	  if (pfunc == fx_not_is_null_s) return(with_fx(tree, fx_not_is_null_u));
	  if (pfunc == fx_not_is_pair_s) return(with_fx(tree, fx_not_is_pair_u));
	  if (pfunc == fx_is_pair_cdr_s) return(with_fx(tree, fx_is_pair_cdr_u));
	}
      if (cadadr(p) == var3)
	{
	  if (pfunc == fx_not_is_pair_s) return(with_fx(tree, fx_not_is_pair_v));
	}
      break;

    case HOP_SAFE_C_opSq_S:
      {
	const s7_pointer arg1p = cdr(p), arg1 = cadr(p), arg2 = caddr(p);
	if (cadr(arg1) == var1)
	  {
	    if (pfunc == fx_c_opsq_s)
	      {
		if ((is_global_and_has_func(car(p), s7_p_pp_function)) &&
		    (is_global_and_has_func(car(arg1), s7_p_p_function)))
		  {
		    set_opt2_direct(arg1p, s7_p_pp_function(global_value(car(p))));
		    set_opt3_direct(arg1p, s7_p_p_function(global_value(car(arg1))));
		    return(with_fx(tree, fx_c_optq_s_direct));
		  }
		return(with_fx(tree, fx_c_optq_s));
	      }
	    if (pfunc == fx_c_opsq_s_direct) return(with_fx(tree, fx_c_optq_s_direct));
	    if (pfunc == fx_cons_car_s_s)
	      {
		set_opt1_sym(arg1p, var1);
		return(with_fx(tree, (arg2 == var3) ? fx_cons_car_t_v : fx_cons_car_t_s));
	      }}
	if (cadr(arg1) == var2)
	  {
	    if ((pfunc == fx_c_opsq_s) && (arg2 == var1))
	      {
		if ((is_global_and_has_func(car(p), s7_p_pp_function)) &&
		    (is_global_and_has_func(car(arg1), s7_p_p_function))) /* (memq (car sequence) items) lint */
		  {
		    set_opt2_direct(arg1p, s7_p_pp_function(global_value(car(p))));
		    set_opt3_direct(arg1p, s7_p_p_function(global_value(car(arg1))));
		    return(with_fx(tree, (car(p) == sc->cons_symbol) ?
				   ((car(arg1) == sc->car_symbol) ? fx_cons_car_u_t : fx_cons_opuq_t) : fx_c_opuq_t_direct));
		  }
		return(with_fx(tree, fx_c_opuq_t));
	      }
	    if (((pfunc == fx_c_opsq_s_direct) || (pfunc == fx_cons_car_s_s)) &&
		(arg2 == var1))
	      return(with_fx(tree, (car(p) == sc->cons_symbol) ?
			     ((car(arg1) == sc->car_symbol) ? fx_cons_car_u_t : fx_cons_opuq_t) : fx_c_opuq_t_direct));
	  }}
      break;

    case HOP_SAFE_C_S_opSq:
      {
	const s7_pointer arg2_arg = cadaddr(p);
	if (cadr(p) == var1)
	  {
	    if (arg2_arg == var2)
	      {
		if (pfunc == fx_c_s_car_s) return(with_fx(tree, fx_c_t_car_u));
		if (pfunc == fx_c_s_opsq_direct) return(with_fx(tree, fx_c_t_opuq_direct));
	      }
	    if (arg2_arg == var3)
	      {
		if (pfunc == fx_add_s_car_s) return(with_fx(tree, fx_add_t_car_v));
		if (pfunc == fx_c_s_car_s) return(with_fx(tree, fx_c_t_car_v)); /* ideally eq_p_pp not g_is_eq */
	      }
	    if (pfunc == fx_c_s_opsq_direct) return(with_fx(tree, fx_c_t_opsq_direct));
	  }
	if (cadr(p) == var2)
	  {
	    if ((pfunc == fx_add_s_car_s) && (arg2_arg == var1)) return(with_fx(tree, fx_add_u_car_t));
	    if ((pfunc == fx_c_s_opsq_direct) && (arg2_arg == var3)) return(with_fx(tree, fx_c_u_opvq_direct));
	  }
	if ((arg2_arg == var1) && (pfunc == fx_c_s_car_s)) return(with_fx(tree, fx_c_s_car_t));
      }
      break;

    case HOP_SAFE_C_opSq_opSq:
      {
	const s7_pointer arg1 = cadr(p), arg2 = caddr(p);
	if ((pfunc == fx_c_opsq_opsq_direct) && (cadr(arg1) == var1) && (cadr(arg2) == var1))
	  {
	    /* p: (set-car! (cadr lst) (cdr lst)), var1: lst */
	    set_opt1_sym(cdr(p), cadr(arg1));
	    return(with_fx(tree, fx_c_optq_optq_direct));   /* opuq got few hits */
	  }
	if (((pfunc == fx_c_opsq_opsq_direct) || (pfunc == fx_car_s_car_s)) &&
	    ((car(arg1) == sc->car_symbol) && (car(arg2) == sc->car_symbol)))
	  {
	    /* lt.scm: p: (list (car p) (car q)), var1: p, var2: q */
	    set_opt1_sym(cdr(p), cadr(arg1));
	    set_opt2_sym(cdr(p), cadr(arg2));
	    return(with_fx(tree, ((cadr(arg1) == var1) && (cadr(arg2) == var2)) ?
			           ((opt3_direct(p) == (s7_pointer)is_eq_p_pp) ? fx_is_eq_car_car_tu : fx_car_t_car_u) : fx_car_s_car_s));
	  }}
      break;

    case HOP_SAFE_C_opSq_C:
      if (cadadr(p) == var1)
	{
	  if (pfunc == fx_is_eq_car_sq) return(with_fx(tree, fx_is_eq_car_tq));
	  if ((pfunc == fx_c_opsq_c) || (pfunc == fx_c_optq_c))
	    {
	      if (fn_proc(p) != g_cdr_let_ref) /* don't step on opt3_sym */
		{
		  if ((is_global_and_has_func(car(p), s7_p_pp_function)) &&
		      (is_global_and_has_func(caadr(p), s7_p_p_function)))
		    {
		      if (fn_proc(p) == g_memq_2)
			set_opt3_direct(p, memq_2_p_pp);
		      else set_opt3_direct(p, s7_p_pp_function(global_value(car(p))));
		      set_opt3_direct(cdr(p), s7_p_p_function(global_value(caadr(p))));
		      set_fx_direct(tree, fx_c_optq_c_direct);
		      return(true);
		    }
		  if ((is_t_integer(caddr(p))) &&
		      (is_global_and_has_func(caadr(p), s7_i_7p_function)) &&
		      (is_global_and_has_func(car(p), s7_p_ii_function)))
		    {
		      set_opt3_direct(p, s7_p_ii_function(global_value(car(p))));
		      set_opt3_direct(cdr(p), s7_i_7p_function(global_value(caadr(p))));
		      set_fx_direct(tree, fx_c_optq_i_direct);
		    }
		  else set_fx_direct(tree, fx_c_optq_c);
		}
	      return(true);
	    }}
      break;

    case HOP_SAFE_C_opSSq:
      {
	const s7_pointer arg1 = cadr(p);
	if (pfunc == fx_c_opssq)
	  {
	    if (caddr(arg1) == var1) return(with_fx(tree, fx_c_opstq));
	    if ((cadr(arg1) == var1) && (caddr(arg1) == var2)) return(with_fx(tree, fx_c_optuq));
	  }
	if (pfunc == fx_c_opssq_direct)
	  {
	    if ((cadr(arg1) == var1) && (caddr(arg1) == var2)) return(with_fx(tree, fx_c_optuq_direct));
	    if (caddr(arg1) == var1)
	      {
		if ((opt2_direct(cdr(p)) == (s7_pointer)zero_p_p) && (opt3_direct(cdr(p)) == (s7_pointer)remainder_p_pp) &&
		    (!more_vars) && (o_var_ok(cadr(arg1), var1, var2, var3)))
		  return(with_fx(tree, fx_is_zero_remainder_o));
		return(with_fx(tree, fx_c_opstq_direct));
	      }}
	if ((cadr(arg1) == var2) && (pfunc == fx_not_opssq) && (caddadr(p) == var1))
	  {
	    set_fx_direct(tree, (fn_proc(arg1) == g_less_2) ? fx_not_lt_ut : fx_not_oputq);
	    return(true);
	  }}
      break;

    case HOP_SAFE_C_opSCq:
      if (cadadr(p) == var1)
	{
	  if ((fn_proc(p) == g_zero) && (fn_proc(cadr(p)) == g_remainder) &&
	      (is_t_integer(caddadr(p))) && (integer(caddadr(p)) > 1))
	    return(with_fx(tree, fx_is_zero_remainder_ti));
	  return(with_fx(tree, fx_c_optcq)); /* there currently isn't any fx_c_opscq_direct */
	}
      break;

    case HOP_SAFE_C_opSSq_C:
      if ((pfunc == fx_c_opssq_c) && (caddadr(p) == var1))
	{
	  if (is_global_and_has_func(car(p), s7_p_pp_function))
	    {
	      set_opt3_direct(p, s7_p_pp_function(global_value(car(p))));
	      return(with_fx(tree, fx_c_opstq_c_direct));
	    }
	  return(with_fx(tree, fx_c_opstq_c));
	}
      break;

    case HOP_SAFE_C_S_opSCq:
      if (cadr(p) == var1)
	{
	  if (pfunc == fx_c_s_opscq_direct) return(with_fx(tree, (cadaddr(p) == var2) ? fx_c_t_opucq_direct : fx_c_t_opscq_direct));
      	  if ((pfunc == fx_c_s_opsiq_direct) && (!more_vars) && (o_var_ok(cadaddr(p), var1, var2, var3))) return(with_fx(tree, fx_c_t_opoiq_direct));
	}
      else
	if ((cadr(p) == var2) && (cadaddr(p) == var1))
	  {
	    if (pfunc == fx_c_s_opsiq_direct) return(with_fx(tree, fx_c_u_optiq_direct));
	    if (pfunc == fx_c_s_opscq) return(with_fx(tree, fx_c_u_optcq));
	  }
      break;

    case HOP_SAFE_C_opSq_CS:
      if ((cadadr(p) == var1) && (pfunc == fx_c_opsq_cs) && (cadddr(p) == var2)) return(with_fx(tree, fx_c_optq_cu));
      break;

    case HOP_SAFE_C_opSq_opSSq:
      {
	const s7_pointer arg1p = cdr(p), arg1 = cadr(p), arg2 = caddr(p);
	if ((pfunc == fx_c_opsq_opssq) && (cadr(arg2) == var1) && (caddr(arg2) == var2) &&
	    (is_global_and_has_func(car(p), s7_p_pp_function)) &&
	    (is_global_and_has_func(car(arg1), s7_p_p_function)) &&
	    (is_global_and_has_func(car(arg2), s7_p_pp_function)))
	  {
	    set_opt3_direct(p, s7_p_pp_function(global_value(car(p))));
	    set_opt2_direct(arg1p, s7_p_p_function(global_value(car(arg1))));
	    set_opt3_direct(arg1p, s7_p_pp_function(global_value(car(arg2))));
	    set_opt1_sym(arg1p, var2); /* caddaddr(p) */
	    set_opt2_sym(cddr(p), var1);
	    if ((car(p) == sc->num_eq_symbol) && (car(arg1) == sc->car_symbol) && (cadr(arg1) == var3))
	      {
		if (car(arg2) == sc->add_symbol) return(with_fx(tree, fx_num_eq_car_v_add_tu));
		if (car(arg2) == sc->subtract_symbol) return(with_fx(tree, fx_num_eq_car_v_subtract_tu));
	      }
	    return(with_fx(tree, fx_c_opsq_optuq_direct));
	  }}
      break;

    case HOP_SAFE_C_opSSq_S:
      {
	const s7_pointer s1 = cadadr(p), s2 = caddadr(p);
	if (pfunc == fx_vref_vref_ss_s)
	  {
	    s7_pointer s3 = caddr(p);
	    if ((s3 == var1) && (is_defined_global(s1)))
	      {
		if ((!more_vars) && (o_var_ok(s2, var1, var2, var3))) return(with_fx(tree, fx_vref_vref_go_t));
		return(with_fx(tree, fx_vref_vref_gs_t));
	      }
	    if ((s1 == var1) && (s2 == var2) && (s3 == var3)) return(with_fx(tree, fx_vref_vref_tu_v));
	  }
	if ((pfunc == fx_gt_add_s) && (s1 == var1) && (s2 == var2))
	  return(with_fx(tree, fx_gt_add_tu_s));
	if ((pfunc == fx_add_sub_s) && (s1 == var1) && (s2 == var2))
	  return(with_fx(tree, fx_add_sub_tu_s));
      }
      break;

    case HOP_SAFE_C_S_opSSq:
      if (caddaddr(p) == var1)
	{
	  if ((fn_proc(p) == g_vector_ref_2) && (is_defined_global(cadr(p)) && (is_defined_global(cadaddr(p)))))
	    {
	      set_opt3_pair(p, cdaddr(p));
	      return(with_fx(tree, fx_vref_g_vref_gt));
	    }
	  if (pfunc == fx_c_s_opssq_direct) return(with_fx(tree, fx_c_s_opstq_direct));
	}
      if ((pfunc == fx_c_s_opssq_direct) && (cadr(p) == var1) && (caddaddr(p) == var2)) return(with_fx(tree, fx_c_t_opsuq_direct));
      break;

    case HOP_SAFE_C_op_opSq_Sq:
      if ((car(p) == sc->not_symbol) && (is_global(sc->not_symbol)) && (var1 == cadr(cadadr(p))))
	return(with_fx(tree, fx_not_op_optq_sq));
      break;

    case HOP_SAFE_C_AC:
      if (((pfunc == fx_c_ac) || (pfunc == fx_c_ac_direct)) && (fn_proc(p) == g_num_eq_xi) && (caddr(p) == int_zero) &&
	  (fx_proc(cdr(p)) == fx_c_opuq_t_direct) && (caadr(p) == sc->remainder_symbol) && (fn_proc(cadadr(p)) == g_car))
	{
	  set_opt3_sym(p, cadr(cadadr(p)));
	  set_opt1_sym(cdr(p), caddadr(p));
	  return(with_fx(tree, fx_is_zero_remainder_car));
	}
      break;

    case HOP_SAFE_CLOSURE_S_A:
      if ((cadr(p) == var1) && (pfunc == fx_safe_closure_s_a)) return(with_fx(tree, fx_safe_closure_t_a));
      break;

    case OP_IF_S_A_A:
      if ((!more_vars) && (o_var_ok(cadr(p), var1, var2, var3))) return(with_fx(tree, fx_if_o_a_a));
      break;

    case OP_AND_3A:
      if ((pfunc == fx_and_3a) &&
	  (is_pair(cadr(p))) &&
	  (is_pair(cdadr(p))) && (cadadr(p) == var1) && /* so "s" below is "t" */
	  (((fx_proc(cdr(p)) == fx_is_pair_t) && (fx_proc(cddr(p)) == fx_is_pair_cdr_t)) ||
	      ((fx_proc(cdr(p)) == fx_is_pair_s) && (fx_proc(cddr(p)) == fx_is_pair_cdr_s))))
	{
	  const s7_pointer arg3p = cdddr(p);
	  set_opt1_sym(cdr(p), cadadr(p));
	  if ((fx_proc(arg3p) == fx_is_null_cddr_t) || (fx_proc(arg3p) == fx_is_null_cddr_s))
	    return(with_fx(tree, fx_len2_t));
	  if ((fx_proc(arg3p) == fx_is_pair_cddr_t) || (fx_proc(arg3p) == fx_is_pair_cddr_s))
	    return(with_fx(tree, fx_len3_t));
	}
      break;
     }
  return(false);
}

void fx_tree(s7_scheme *sc, s7_pointer tree, s7_pointer var1, s7_pointer var2, s7_pointer var3, bool more_vars)
{
  /* if (is_pair(tree)) fprintf(stderr, "fx_tree %s %d %d\n", display(tree), has_fx(tree), is_syntax(car(tree))); */
  if (!is_pair(tree)) return;
  if ((is_symbol(car(tree))) &&
      (is_definer_or_binder(car(tree))))
    {
      if ((car(tree) == sc->let_symbol) && (is_pair(cdr(tree))) && (is_pair(cadr(tree))) &&
	  (is_null(cdadr(tree))) && (is_pair(caadr(tree)))) /* (let (a) ...) */
	fx_tree(sc, cddr(tree), caaadr(tree), NULL, NULL, more_vars);
      return;
    }
  if (is_syntax(car(tree))) return; /* someday let #_when/#_if etc through -- the symbol 'if, for example, is not syntax */

  if ((!has_fx(tree)) ||
      (!fx_tree_in(sc, tree, var1, var2, var3, more_vars)))
    fx_tree(sc, car(tree), var1, var2, var3, more_vars);
  fx_tree(sc, cdr(tree), var1, var2, var3, more_vars);
}
