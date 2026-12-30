#include "s7_internal.h"
#include "s7_init_opt.h"
extern s7_function *fx_function;
s7_pointer setter_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer let);
s7_pointer fx_let_temp_a_a(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_if_a_l2a_opa_l2aq(s7_scheme *sc, s7_pointer code);
#include "s7_object_let.h"
#include "s7_object_sequence.h"
#include "s7_c_pointer.h"
#include "s7_load.h"
#include "s7_iterator_core.h"
#include "s7_closure.h"
#include "s7_port.h"
#include "s7_gc.h"
#include "s7_continuation.h"
#include "s7_vector_core.h"
#include "library_liii_random.h"
#include "s7_arith_add.h"
#include "s7_arith_submul.h"
#include "s7_apply.h"
#include "s7_object_seq_ops.h"
#include "s7_scheme_read.h"
#include "s7_symbol.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_let.h"
#include "s7_tvec_ops.h"
#include "s7_optimizer_internal.h"
#include "s7_string.h"
#include "s7_arith.h"
#include "s7_list_core.h"
#include "s7_hash.h"
#include "s7_let_core.h"
#include "s7_case.h"
#include "s7_fx.h"









s7_pointer fx_c_cac(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_csa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sca(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_sas(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_saa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ssa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_ass(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_agg(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_all_ca(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_na(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_4a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_opaq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opaaq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_opaaaq(s7_scheme *sc, s7_pointer code);
s7_pointer fx_c_opaq_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opaq(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_c_s_opaaq(s7_scheme *sc, s7_pointer code);
s7_pointer fx_hash_table_increment(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_thunk_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_a_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_ss_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_aa_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_3s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_safe_closure_s_to_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_s_to_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_safe_closure_a_to_sc(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_cond_na_na(s7_scheme *sc, s7_pointer code);
s7_pointer fx_case_a_e_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_case_a_g_s_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_case_a_s_g_a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_if_a_c_c(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_s_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_a_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_and2_s_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_not_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_not_a_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_if_is_type_s_a_a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_s_2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_s_type_2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_or_n(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_s_2(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_and_n(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_begin_na(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_begin_aa(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_with_let_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_implicit_starlet_ref_s(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_implicit_c_object_ref_a(s7_scheme *sc, s7_pointer args);
s7_pointer fx_implicit_vector_ref_a(s7_scheme *sc, s7_pointer arg);
s7_pointer op_tc_and_a_or_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_a_and_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_and_a_or_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_or_a_and_a_a_la(s7_scheme *sc, s7_pointer code);
s7_pointer fx_tc_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_la_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_and_a_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_and_a_if_a_la_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l3a_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_case_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_case_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_case_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer op_tc_or_a_and_a_a_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer op_tc_let_when_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer fx_tc_let_cond(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_cond_n(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer op_tc_when_la(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_when_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_tc_when_l3a(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opa_laq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opa_l3aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_and_a_l2a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_and_a_or_a_l2a_l2a(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opla_la_laq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_if_a_a_opa_la_laq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_cond_a_a_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code);
s7_pointer op_recur_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc, s7_pointer code);
s7_pointer complex_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index);
s7_pointer complex_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_pointer complex_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value);
s7_double float_vector_ref_d_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_double float_vector_ref_d_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2);
s7_pointer float_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_pointer float_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer ind, s7_pointer val);
s7_double float_vector_set_d_7pid(s7_scheme *sc, s7_pointer vec, s7_int index, s7_double x);
s7_double float_vector_set_d_7piid(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_double x);
s7_pointer int_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index);
s7_int int_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_int int_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2);
s7_int int_vector_ref_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3);
s7_pointer int_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_pointer int_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value);
s7_int int_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int x);
s7_int int_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3);
s7_int byte_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_int byte_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2);
s7_int byte_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int byte);
s7_int byte_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2, s7_int byte);
s7_pointer let_set_2(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key);
s7_pointer hash_table_set_p_ppp(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value);
s7_pointer cadr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cdar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer caddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer caadr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cadar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cdddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cdadr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cddar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cdaar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer caaar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer caddar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer caaddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cadddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cadadr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cddadr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cdddar_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer cddddr_p_p(s7_scheme *sc, s7_pointer lst);
s7_pointer read_line_p_p(s7_scheme *sc, s7_pointer port);
s7_pointer inlet_p_pp(s7_scheme *sc, s7_pointer symbol, s7_pointer value);
s7_pointer values_p_p(s7_scheme *unused_sc, s7_pointer p);
s7_double remainder_d_7dd(s7_scheme *sc, s7_double x, s7_double y);
s7_int remainder_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_int quotient_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_double modulo_d_7dd(s7_scheme *sc, s7_double x, s7_double y);
s7_int modulo_i_ii(s7_int x, s7_int y);
s7_pointer add_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer subtract_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer subtract_p_ii(s7_scheme *sc, s7_int i1, s7_int i2);
s7_pointer modulo_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer modulo_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer remainder_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer remainder_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer quotient_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer quotient_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer add_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_pointer divide_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer invert_p_p(s7_scheme *sc, s7_pointer num);
s7_pointer negate_p_p(s7_scheme *sc, s7_pointer x);
s7_double random_d_7d (s7_scheme* sc, s7_double x);
s7_int random_i_7i (s7_scheme* sc, s7_int i);
s7_pointer int_vector_p_i(s7_scheme *sc, s7_int x);
s7_pointer float_vector_p_i(s7_scheme *sc, s7_int x);
s7_double add_d_d(s7_double x);
s7_double subtract_d_d(s7_double x);
s7_double multiply_d_d(s7_double x);
s7_double divide_d_7d(s7_scheme *sc, s7_double x);
s7_double add_d_dd(s7_double x1, s7_double x2);
s7_double add_d_id(s7_int x1, s7_double x2);
s7_double subtract_d_dd(s7_double x1, s7_double x2);
s7_double subtract_d_id(s7_int x1, s7_double x2);
s7_double multiply_d_dd(s7_double x1, s7_double x2);
s7_double multiply_d_id(s7_int x1, s7_double x2);
s7_double divide_d_7dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_double add_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double subtract_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double multiply_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double add_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_double subtract_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_double multiply_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_pointer divide_p_i(s7_scheme *sc, s7_int x);
s7_pointer divide_p_ii(s7_scheme *sc, s7_int x, s7_int y);
s7_double max_d_dd(s7_double x1, s7_double x2);
s7_double min_d_dd(s7_double x1, s7_double x2);
s7_double max_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double min_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double max_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_double min_d_dddd(s7_double x1, s7_double x2, s7_double x3, s7_double x4);
s7_int max_i_ii(s7_int i1, s7_int i2);
s7_int min_i_ii(s7_int i1, s7_int i2);
s7_int max_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_int min_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_int subtract_i_i(s7_int x);
s7_int add_i_ii(s7_int i1, s7_int i2);
s7_int add_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_int subtract_i_ii(s7_int i1, s7_int i2);
s7_int subtract_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_int multiply_i_ii(s7_int i1, s7_int i2);
s7_int multiply_i_iii(s7_int i1, s7_int i2, s7_int i3);
s7_int numerator_i_7p(s7_scheme *sc, s7_pointer x);
s7_int denominator_i_7p(s7_scheme *sc, s7_pointer x);
bool is_byte(s7_pointer x);
bool is_byte_vector_b_p(s7_pointer b);
bool is_float_b(s7_pointer x);
bool is_gensym_b_p(s7_pointer g);
bool is_nan_b_7p(s7_scheme *sc, s7_pointer x);
bool is_list_b(s7_pointer p);
bool is_output_port_b(s7_pointer p);
bool is_null_b_p(s7_pointer p);
bool is_port_closed_b_7p(s7_scheme *sc, s7_pointer port);
bool is_sequence_b(s7_pointer seq);
bool iterator_is_at_end_b_7p(s7_scheme *sc, s7_pointer obj);
bool not_b_7p(s7_scheme *sc, s7_pointer p);
bool is_defined_b_7p(s7_scheme *sc, s7_pointer sym);
bool is_defined_b_7pp(s7_scheme *sc, s7_pointer sym, s7_pointer let);
s7_pointer is_pair_p_p(s7_scheme *sc, s7_pointer p);
s7_pointer is_constant_p_p(s7_scheme *sc, s7_pointer p);
bool is_constant_b_7p(s7_scheme *sc, s7_pointer p);
s7_pointer iterate_p_p(s7_scheme *sc, s7_pointer iter);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
s7_pointer pair_line_number_p_p(s7_scheme *sc, s7_pointer p);
s7_pointer port_line_number_p_p(s7_scheme *sc, s7_pointer x);
s7_pointer port_filename_p_p(s7_scheme *sc, s7_pointer port);
s7_pointer c_pointer_type_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer c_pointer_weak1_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer c_pointer_weak2_p_p(s7_scheme *sc, s7_pointer cptr);
s7_pointer read_char_p_p(s7_scheme *sc, s7_pointer port);
s7_pointer make_string_p_i(s7_scheme *sc, s7_int len);
s7_pointer make_int_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init);
s7_pointer make_byte_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init);
s7_pointer vector_p_pp(s7_scheme *sc, s7_pointer p1, s7_pointer p2);
s7_pointer reverse_p_p(s7_scheme *sc, s7_pointer obj);
s7_pointer outlet_p_p(s7_scheme *sc, s7_pointer let);
s7_pointer lt_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool lt_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer leq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool leq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer gt_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool gt_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer geq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool geq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool num_eq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer num_eq_p_pi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer add_p_pi(s7_scheme *sc, s7_pointer p1, s7_int i1);
s7_pointer g_sub_xi(s7_scheme *sc, s7_pointer x, s7_int y);
s7_pointer multiply_p_pi(s7_scheme *sc, s7_pointer p1, s7_int i1);
s7_pointer num_eq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer num_eq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer num_eq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool num_eq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool num_eq_b_ii(s7_int i1, s7_int i2);
bool num_eq_b_dd(s7_double i1, s7_double i2);
s7_pointer lt_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer lt_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer lt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool lt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool lt_b_ii(s7_int i1, s7_int i2);
bool lt_b_dd(s7_double i1, s7_double i2);
bool leq_b_ii(s7_int i1, s7_int i2);
s7_pointer leq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer leq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
bool leq_b_dd(s7_double i1, s7_double i2);
s7_pointer leq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool leq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool gt_b_ii(s7_int i1, s7_int i2);
bool gt_b_dd(s7_double i1, s7_double i2);
s7_pointer gt_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer gt_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer gt_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool gt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool geq_b_ii(s7_int i1, s7_int i2);
bool geq_b_dd(s7_double i1, s7_double i2);
s7_pointer geq_p_ii(s7_scheme *sc, s7_int x1, s7_int x2);
s7_pointer geq_p_dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer geq_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool geq_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_eqv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equal_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equivalent_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer make_float_vector_p_pp(s7_scheme *sc, s7_pointer len, s7_pointer fill);
bool is_aritable_b_7pp(s7_scheme *sc, s7_pointer func, s7_pointer num_args);

void init_fx_function(void)
{
  fx_function = (s7_function *)Calloc(NUM_OPS, sizeof(s7_function));

  fx_function[HOP_SAFE_C_NC] = fx_c_nc;
  fx_function[HOP_SAFE_C_S] = fx_c_s;
  fx_function[HOP_SAFE_C_SC] = fx_c_sc;
  fx_function[HOP_SAFE_C_CS] = fx_c_cs;
  fx_function[HOP_SAFE_C_CQ] = fx_c_cq;
  fx_function[HOP_SAFE_C_FF] = fx_c_ff;
  fx_function[HOP_SAFE_C_SS] = fx_c_ss;
  fx_function[HOP_SAFE_C_opNCq] = fx_c_opncq;
  fx_function[HOP_SAFE_C_opSq] = fx_c_opsq;
  fx_function[HOP_SAFE_C_opSSq] = fx_c_opssq;
  fx_function[HOP_SAFE_C_opSCq] = fx_c_opscq;
  fx_function[HOP_SAFE_C_opCSq] = fx_c_opcsq;
  fx_function[HOP_SAFE_C_opSq_S] = fx_c_opsq_s;
  fx_function[HOP_SAFE_C_opSq_C] = fx_c_opsq_c;
  fx_function[HOP_SAFE_C_opSq_CS] = fx_c_opsq_cs;
  fx_function[HOP_SAFE_C_S_opSq] = fx_c_s_opsq;
  fx_function[HOP_SAFE_C_C_opSq] = fx_c_c_opsq;
  fx_function[HOP_SAFE_C_opCSq_C] = fx_c_opcsq_c;
  fx_function[HOP_SAFE_C_opCSq_S] = fx_c_opcsq_s;
  fx_function[HOP_SAFE_C_S_opCSq] = fx_c_s_opcsq;
  fx_function[HOP_SAFE_C_opSSq_C] = fx_c_opssq_c;
  fx_function[HOP_SAFE_C_opSCq_C] = fx_c_opscq_c;
  fx_function[HOP_SAFE_C_opSSq_S] = fx_c_opssq_s;
  fx_function[HOP_SAFE_C_S_opSSq] = fx_c_s_opssq;
  fx_function[HOP_SAFE_C_C_opSSq] = fx_c_c_opssq;
  fx_function[HOP_SAFE_C_S_opSCq] = fx_c_s_opscq;
  fx_function[HOP_SAFE_C_C_opSCq] = fx_c_c_opscq;
  fx_function[HOP_SAFE_C_opSq_opSq] = fx_c_opsq_opsq;
  fx_function[HOP_SAFE_C_opSq_opSSq] = fx_c_opsq_opssq;
  fx_function[HOP_SAFE_C_opSSq_opSq] = fx_c_opssq_opsq;
  fx_function[HOP_SAFE_C_opSSq_opSSq] = fx_c_opssq_opssq;
  fx_function[HOP_SAFE_C_op_opSqq] = fx_c_op_opsqq;
  fx_function[HOP_SAFE_C_op_S_opSqq] = fx_c_op_s_opsqq;
  fx_function[HOP_SAFE_C_op_opSq_Sq] = fx_c_op_opsq_sq;
  fx_function[HOP_SAFE_C_op_opSSqq_S] = fx_c_op_opssqq_s;

  fx_function[HOP_SAFE_C_SSC] = fx_c_ssc;
  fx_function[HOP_SAFE_C_SSS] = fx_c_sss;
  fx_function[HOP_SAFE_C_SCS] = fx_c_scs;
  fx_function[HOP_SAFE_C_SCC] = fx_c_scc;
  fx_function[HOP_SAFE_C_CSS] = fx_c_css;
  fx_function[HOP_SAFE_C_CSC] = fx_c_csc;
  fx_function[HOP_SAFE_C_CCS] = fx_c_ccs;
  fx_function[HOP_SAFE_C_NS] = fx_c_ns;

  fx_function[HOP_SAFE_C_A] = fx_c_a;
  fx_function[HOP_SAFE_C_AA] = fx_c_aa;
  fx_function[HOP_SAFE_C_SA] = fx_c_sa;
  fx_function[HOP_SAFE_C_AS] = fx_c_as;
  fx_function[HOP_SAFE_C_CA] = fx_c_ca;
  fx_function[HOP_SAFE_C_AC] = fx_c_ac;
  fx_function[HOP_SAFE_C_AAA] = fx_c_aaa;
  fx_function[HOP_SAFE_C_CAC] = fx_c_cac;
  fx_function[HOP_SAFE_C_CSA] = fx_c_csa;
  fx_function[HOP_SAFE_C_SCA] = fx_c_sca;
  fx_function[HOP_SAFE_C_SAS] = fx_c_sas;
  fx_function[HOP_SAFE_C_SAA] = fx_c_saa;
  fx_function[HOP_SAFE_C_SSA] = fx_c_ssa;
  fx_function[HOP_SAFE_C_ASS] = fx_c_ass;
  fx_function[HOP_SAFE_C_AGG] = fx_c_agg;
  fx_function[HOP_SAFE_C_ALL_CA] = fx_c_all_ca;
  fx_function[HOP_SAFE_C_NA] = fx_c_na;
  fx_function[HOP_SAFE_C_4A] = fx_c_4a;
  fx_function[HOP_SAFE_C_opAq] = fx_c_opaq;
  fx_function[HOP_SAFE_C_opAAq] = fx_c_opaaq;
  fx_function[HOP_SAFE_C_opAAAq] = fx_c_opaaaq;
  fx_function[HOP_SAFE_C_opAq_S] = fx_c_opaq_s;
  fx_function[HOP_SAFE_C_S_opAq] = fx_c_s_opaq;
  fx_function[HOP_SAFE_C_S_opAAq] = fx_c_s_opaaq;

  fx_function[HOP_HASH_TABLE_INCREMENT] = fx_hash_table_increment;

  fx_function[HOP_SAFE_THUNK_A] = fx_safe_thunk_a;
  fx_function[HOP_SAFE_CLOSURE_S_A] = fx_safe_closure_s_a;
  fx_function[HOP_SAFE_CLOSURE_A_A] = fx_safe_closure_a_a;
  fx_function[HOP_SAFE_CLOSURE_SS_A] = fx_safe_closure_ss_a;
  fx_function[HOP_SAFE_CLOSURE_AA_A] = fx_safe_closure_aa_a;
  fx_function[HOP_SAFE_CLOSURE_3S_A] = fx_safe_closure_3s_a;
  fx_function[HOP_SAFE_CLOSURE_S_TO_S] = fx_safe_closure_s_to_s;
  fx_function[HOP_SAFE_CLOSURE_S_TO_SC] = fx_safe_closure_s_to_sc;
  fx_function[HOP_SAFE_CLOSURE_A_TO_SC] = fx_safe_closure_a_to_sc;

  fx_function[OP_COND_NA_NA] = fx_cond_na_na;
  fx_function[OP_CASE_A_I_S_A] = fx_case_a_i_s_a;
  fx_function[OP_CASE_A_E_S_A] = fx_case_a_e_s_a;
  fx_function[OP_CASE_A_G_S_A] = fx_case_a_g_s_a;
  fx_function[OP_CASE_A_S_G_A] = fx_case_a_s_g_a;
  fx_function[OP_IF_A_C_C] = fx_if_a_c_c;
  fx_function[OP_IF_A_A] = fx_if_a_a;
  fx_function[OP_IF_S_A_A] = fx_if_s_a_a;
  fx_function[OP_IF_A_A_A] = fx_if_a_a_a;
  fx_function[OP_IF_AND2_S_A] = fx_if_and2_s_a;
  fx_function[OP_IF_NOT_A_A] = fx_if_not_a_a;
  fx_function[OP_IF_NOT_A_A_A] = fx_if_not_a_a_a;
  fx_function[OP_IF_IS_TYPE_S_A_A] = fx_if_is_type_s_a_a;
  fx_function[OP_OR_2A] = fx_or_2a;
  fx_function[OP_OR_S_2] = fx_or_s_2;
  fx_function[OP_OR_S_TYPE_2] = fx_or_s_type_2;
  fx_function[OP_OR_3A] = fx_or_3a;
  fx_function[OP_OR_N] = fx_or_n;
  fx_function[OP_AND_2A] = fx_and_2a;
  fx_function[OP_AND_S_2] = fx_and_s_2;
  fx_function[OP_AND_3A] = fx_and_3a;
  fx_function[OP_AND_N] = fx_and_n;
  fx_function[OP_BEGIN_NA] = fx_begin_na;
  fx_function[OP_BEGIN_AA] = fx_begin_aa;
  fx_function[OP_LET_TEMP_A_A] = fx_let_temp_a_a;
  fx_function[OP_WITH_LET_S] = fx_with_let_s;

  fx_function[OP_IMPLICIT_STARLET_REF_S] =    fx_implicit_starlet_ref_s;
  fx_function[OP_IMPLICIT_LET_REF_C] =        fx_implicit_let_ref_c;
  fx_function[OP_IMPLICIT_HASH_TABLE_REF_A] = fx_implicit_hash_table_ref_a;
  fx_function[OP_IMPLICIT_PAIR_REF_A] =       fx_implicit_pair_ref_a;
  fx_function[OP_IMPLICIT_C_OBJECT_REF_A] =   fx_implicit_c_object_ref_a;
  fx_function[OP_IMPLICIT_VECTOR_REF_A] =     fx_implicit_vector_ref_a;

  /* these are ok even if a "z" branch is taken -- in that case the body does not have the is_optimized bit, so is_fxable returns false */
  /*   these choices make only a small difference (< 1%) in timings except in tclo */
  fx_function[OP_TC_AND_A_OR_A_LA] = op_tc_and_a_or_a_la;
  fx_function[OP_TC_OR_A_AND_A_LA] = op_tc_or_a_and_a_la;
  fx_function[OP_TC_OR_A_A_AND_A_A_LA] = op_tc_or_a_a_and_a_a_la;
  fx_function[OP_TC_AND_A_OR_A_L2A] = op_tc_and_a_or_a_l2a;
  fx_function[OP_TC_OR_A_AND_A_L2A] = op_tc_or_a_and_a_l2a;
  fx_function[OP_TC_AND_A_OR_A_L3A] = op_tc_and_a_or_a_l3a;
  fx_function[OP_TC_OR_A_AND_A_L3A] = op_tc_or_a_and_a_l3a;
  fx_function[OP_TC_AND_A_OR_A_A_LA] = op_tc_and_a_or_a_a_la;
  fx_function[OP_TC_OR_A_AND_A_A_LA] = op_tc_or_a_and_a_a_la;
  fx_function[OP_TC_IF_A_Z_LA] = fx_tc_if_a_z_la;
  fx_function[OP_TC_IF_A_Z_L2A] = fx_tc_if_a_z_l2a;
  fx_function[OP_TC_IF_A_Z_L3A] = fx_tc_if_a_z_l3a;
  fx_function[OP_TC_IF_A_Z_IF_A_Z_LA] = fx_tc_if_a_z_if_a_z_la;
  fx_function[OP_TC_IF_A_Z_IF_A_LA_Z] = fx_tc_if_a_z_if_a_la_z;
  fx_function[OP_TC_AND_A_IF_A_Z_LA] = fx_tc_and_a_if_a_z_la;
  fx_function[OP_TC_AND_A_IF_A_LA_Z] = fx_tc_and_a_if_a_la_z;
  fx_function[OP_TC_IF_A_Z_IF_A_L2A_Z] = fx_tc_if_a_z_if_a_l2a_z;
  fx_function[OP_TC_IF_A_Z_IF_A_Z_L2A] = fx_tc_if_a_z_if_a_z_l2a;
  fx_function[OP_TC_IF_A_Z_IF_A_L3A_L3A] = fx_tc_if_a_z_if_a_l3a_l3a;
  fx_function[OP_TC_IF_A_Z_IF_A_Z_L3A] = fx_tc_if_a_z_if_a_z_l3a;
  fx_function[OP_TC_IF_A_Z_IF_A_L3A_Z] = fx_tc_if_a_z_if_a_l3a_z;
  fx_function[OP_TC_CASE_LA] = fx_tc_case_la;
  fx_function[OP_TC_CASE_L2A] = fx_tc_case_l2a;
  fx_function[OP_TC_CASE_L3A] = fx_tc_case_l3a;
  fx_function[OP_TC_OR_A_AND_A_A_L3A] = op_tc_or_a_and_a_a_l3a;
  fx_function[OP_TC_LET_IF_A_Z_LA] = fx_tc_let_if_a_z_la;
  fx_function[OP_TC_LET_IF_A_Z_L2A] = fx_tc_let_if_a_z_l2a;
  fx_function[OP_TC_LET_WHEN_L2A] = op_tc_let_when_l2a;
  fx_function[OP_TC_LET_COND] = fx_tc_let_cond;
  fx_function[OP_TC_COND_N] = fx_tc_cond_n;
  fx_function[OP_TC_COND_A_Z_A_L2A_L2A] = fx_tc_cond_a_z_a_l2a_l2a;
  fx_function[OP_TC_WHEN_LA] = op_tc_when_la;
  fx_function[OP_TC_WHEN_L2A] = op_tc_when_l2a;
  fx_function[OP_TC_WHEN_L3A] = op_tc_when_l3a;

  fx_function[OP_RECUR_IF_A_A_opLA_LAq] = op_recur_if_a_a_opla_laq;
  fx_function[OP_RECUR_IF_A_A_opL2A_L2Aq] = op_recur_if_a_a_opl2a_l2aq;
  fx_function[OP_RECUR_IF_A_A_opL3A_L3Aq] = op_recur_if_a_a_opl3a_l3aq;
  fx_function[OP_RECUR_IF_A_A_opA_LAq] = op_recur_if_a_a_opa_laq;
  fx_function[OP_RECUR_IF_A_A_opA_L2Aq] = op_recur_if_a_a_opa_l2aq;
  fx_function[OP_RECUR_IF_A_A_opA_L3Aq] = op_recur_if_a_a_opa_l3aq;
  fx_function[OP_RECUR_IF_A_A_AND_A_L2A_L2A] = op_recur_if_a_a_and_a_l2a_l2a;
  fx_function[OP_RECUR_IF_A_A_IF_A_A_opLA_LAq] = op_recur_if_a_a_if_a_a_opla_laq;
  fx_function[OP_RECUR_IF_A_A_IF_A_A_opL2A_L2Aq] = op_recur_if_a_a_if_a_a_opl2a_l2aq;
  fx_function[OP_RECUR_IF_A_A_IF_A_A_opL3A_L3Aq] = op_recur_if_a_a_if_a_a_opl3a_l3aq;
  fx_function[OP_RECUR_AND_A_OR_A_L2A_L2A] = op_recur_and_a_or_a_l2a_l2a;
  fx_function[OP_RECUR_IF_A_A_opLA_LA_LAq] = op_recur_if_a_a_opla_la_laq;
  fx_function[OP_RECUR_IF_A_A_AND_A_L2A_L2A] = op_recur_if_a_a_and_a_l2a_l2a;
  fx_function[OP_RECUR_IF_A_A_opA_LA_LAq] = op_recur_if_a_a_opa_la_laq;
  fx_function[OP_RECUR_IF_A_A_IF_A_L2A_opA_L2Aq] = op_recur_if_a_a_if_a_l2a_opa_l2aq;
  fx_function[OP_RECUR_COND_A_A_A_A_opA_L2Aq] = op_recur_cond_a_a_a_a_opa_l2aq;
  fx_function[OP_RECUR_COND_A_A_A_L2A_LopA_L2Aq] = op_recur_cond_a_a_a_l2a_lopa_l2aq;
}

void init_opt_functions(s7_scheme *sc)
{
#if !WITH_PURE_S7
  s7_set_p_pp_function(sc, global_value(sc->vector_append_symbol), vector_append_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->vector_append_symbol), vector_append_p_ppp);
  s7_set_i_i_function(sc, global_value(sc->integer_length_symbol), integer_length_i_i);
  s7_set_i_7p_function(sc, global_value(sc->string_length_symbol), string_length_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->vector_length_symbol), vector_length_i_7p);
  s7_set_p_p_function(sc, global_value(sc->vector_to_list_symbol), vector_to_list_p_p);
  s7_set_p_p_function(sc, global_value(sc->string_to_list_symbol), string_to_list_p_p);
  s7_set_p_p_function(sc, global_value(sc->vector_length_symbol), vector_length_p_p);
  s7_set_b_7p_function(sc, global_value(sc->is_exact_symbol), exact_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_inexact_symbol), inexact_b_7p);
  s7_set_p_p_function(sc, global_value(sc->exact_to_inexact_symbol), exact_to_inexact_p_p);
  s7_set_p_p_function(sc, global_value(sc->inexact_to_exact_symbol), inexact_to_exact_p_p);
#endif

  s7_set_p_pp_function(sc, global_value(sc->complex_vector_ref_symbol), complex_vector_ref_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->complex_vector_ref_symbol), complex_vector_ref_p_pi);
  s7_set_p_pip_function(sc, global_value(sc->complex_vector_set_symbol), complex_vector_set_p_pip);
  s7_set_p_ppp_function(sc, global_value(sc->complex_vector_set_symbol), complex_vector_set_p_ppp);

  s7_set_p_pp_function(sc, global_value(sc->float_vector_ref_symbol), float_vector_ref_p_pp);
  s7_set_d_7pi_function(sc, global_value(sc->float_vector_ref_symbol), float_vector_ref_d_7pi);
  s7_set_d_7pii_function(sc, global_value(sc->float_vector_ref_symbol), float_vector_ref_d_7pii);
  s7_set_p_pip_function(sc, global_value(sc->float_vector_set_symbol), float_vector_set_p_pip);
  s7_set_p_ppp_function(sc, global_value(sc->float_vector_set_symbol), float_vector_set_p_ppp);
  s7_set_d_7pid_function(sc, global_value(sc->float_vector_set_symbol), float_vector_set_d_7pid);
  s7_set_d_7piid_function(sc, global_value(sc->float_vector_set_symbol), float_vector_set_d_7piid);

  s7_set_p_pp_function(sc, global_value(sc->int_vector_ref_symbol), int_vector_ref_p_pp);
  s7_set_i_7pi_function(sc, global_value(sc->int_vector_ref_symbol), int_vector_ref_i_7pi);
  s7_set_i_7pii_function(sc, global_value(sc->int_vector_ref_symbol), int_vector_ref_i_7pii);
  s7_set_i_7piii_function(sc, global_value(sc->int_vector_ref_symbol), int_vector_ref_i_7piii);
  s7_set_p_pip_function(sc, global_value(sc->int_vector_set_symbol), int_vector_set_p_pip);
  s7_set_p_ppp_function(sc, global_value(sc->int_vector_set_symbol), int_vector_set_p_ppp);
  s7_set_i_7pii_function(sc, global_value(sc->int_vector_set_symbol), int_vector_set_i_7pii);
  s7_set_i_7piii_function(sc, global_value(sc->int_vector_set_symbol), int_vector_set_i_7piii);

  s7_set_i_7pi_function(sc, global_value(sc->byte_vector_ref_symbol), byte_vector_ref_i_7pi);
  s7_set_i_7pii_function(sc, global_value(sc->byte_vector_ref_symbol), byte_vector_ref_i_7pii);
  s7_set_i_7pii_function(sc, global_value(sc->byte_vector_set_symbol), byte_vector_set_i_7pii);
  s7_set_i_7piii_function(sc, global_value(sc->byte_vector_set_symbol), byte_vector_set_i_7piii);

  s7_set_p_pp_function(sc, global_value(sc->vector_ref_symbol), s7i_vector_ref_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->vector_ref_symbol), vector_ref_p_pi);
  s7_set_p_pii_function(sc, global_value(sc->vector_ref_symbol), vector_ref_p_pii);
  s7_set_p_pip_function(sc, global_value(sc->vector_set_symbol), vector_set_p_pip);
  s7_set_p_piip_function(sc, global_value(sc->vector_set_symbol), vector_set_p_piip);
  s7_set_p_pi_unchecked_function(sc, global_value(sc->vector_ref_symbol), vector_ref_p_pi_unchecked);
  s7_set_p_pip_unchecked_function(sc, global_value(sc->vector_set_symbol), vector_set_p_pip_unchecked);
  s7_set_p_ppp_function(sc, global_value(sc->vector_set_symbol), vector_set_p_ppp);

  /* experiment, don't add byte-vector -- collides here with int-vector, this works only for these cases */
  s7_set_i_7piii_function(sc, global_value(sc->vector_ref_symbol), int_vector_ref_i_7piii);
  s7_set_i_7piii_function(sc, global_value(sc->vector_set_symbol), int_vector_set_i_7piii);
  s7_set_d_7piid_function(sc, global_value(sc->vector_set_symbol), float_vector_set_d_7piid);

  s7_set_p_pp_function(sc, global_value(sc->list_ref_symbol), list_ref_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->list_ref_symbol), list_ref_p_pi);
  s7_set_p_pip_function(sc, global_value(sc->list_set_symbol), list_set_p_pip);
  s7_set_p_pi_unchecked_function(sc, global_value(sc->list_ref_symbol), list_ref_p_pi_unchecked);
  s7_set_p_pip_unchecked_function(sc, global_value(sc->list_set_symbol), list_set_p_pip_unchecked);
  s7_set_p_p_function(sc, global_value(sc->cyclic_sequences_symbol), cyclic_sequences_p_p);
  s7_set_p_pp_function(sc, global_value(sc->let_ref_symbol), let_ref);
  s7_set_p_ppp_function(sc, global_value(sc->let_set_symbol), let_set_2); /* originally named "let_set" but that was unsearchable */
  s7_set_p_pi_function(sc, global_value(sc->string_ref_symbol), string_ref_p_pi);
  s7_set_p_pp_function(sc, global_value(sc->string_ref_symbol), string_ref_p_pp);
  s7_set_p_pip_function(sc, global_value(sc->string_set_symbol), string_set_p_pip);
  s7_set_p_pi_unchecked_function(sc, global_value(sc->string_ref_symbol), string_ref_p_pi_unchecked);
  s7_set_p_pip_unchecked_function(sc, global_value(sc->string_set_symbol), string_set_p_pip_unchecked);
  s7_set_p_pp_function(sc, global_value(sc->hash_table_ref_symbol), hash_table_ref_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->hash_table_set_symbol), hash_table_set_p_ppp);
  s7_set_p_ii_function(sc, global_value(sc->complex_symbol), complex_p_ii);
  s7_set_p_dd_function(sc, global_value(sc->complex_symbol), complex_p_dd);
  s7_set_p_pp_function(sc, global_value(sc->complex_symbol), complex_p_pp);

  s7_set_p_i_function(sc, global_value(sc->number_to_string_symbol), number_to_string_p_i);
  s7_set_p_p_function(sc, global_value(sc->number_to_string_symbol), number_to_string_p_p);
  s7_set_p_pp_function(sc, global_value(sc->number_to_string_symbol), number_to_string_p_pp);
  s7_set_p_p_function(sc, global_value(sc->string_to_number_symbol), string_to_number_p_p);
  s7_set_p_pp_function(sc, global_value(sc->string_to_number_symbol), string_to_number_p_pp);

  s7_set_p_p_function(sc, global_value(sc->car_symbol), car_p_p);
  s7_set_p_pp_function(sc, global_value(sc->set_car_symbol), set_car_p_pp);
  s7_set_p_p_function(sc, global_value(sc->cdr_symbol), cdr_p_p);
  s7_set_p_pp_function(sc, global_value(sc->set_cdr_symbol), set_cdr_p_pp);
  s7_set_p_p_function(sc, global_value(sc->caar_symbol), caar_p_p);
  s7_set_p_p_function(sc, global_value(sc->cadr_symbol), cadr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cdar_symbol), cdar_p_p);
  s7_set_p_p_function(sc, global_value(sc->cddr_symbol), cddr_p_p);
  s7_set_p_p_function(sc, global_value(sc->caddr_symbol), caddr_p_p);
  s7_set_p_p_function(sc, global_value(sc->caadr_symbol), caadr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cadar_symbol), cadar_p_p);
  s7_set_p_p_function(sc, global_value(sc->cdddr_symbol), cdddr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cdadr_symbol), cdadr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cddar_symbol), cddar_p_p);
  s7_set_p_p_function(sc, global_value(sc->cdaar_symbol), cdaar_p_p);
  s7_set_p_p_function(sc, global_value(sc->caaar_symbol), caaar_p_p);
  s7_set_p_p_function(sc, global_value(sc->caddar_symbol), caddar_p_p);
  s7_set_p_p_function(sc, global_value(sc->caaddr_symbol), caaddr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cadddr_symbol), cadddr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cadadr_symbol), cadadr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cddadr_symbol), cddadr_p_p);
  s7_set_p_p_function(sc, global_value(sc->cdddar_symbol), cdddar_p_p);
  s7_set_p_p_function(sc, global_value(sc->cddddr_symbol), cddddr_p_p);

  s7_set_p_p_function(sc, global_value(sc->string_symbol), string_p_p);
  s7_set_p_p_function(sc, global_value(sc->string_to_symbol_symbol), string_to_symbol_p_p);
  s7_set_p_p_function(sc, global_value(sc->symbol_to_string_symbol), symbol_to_string_p_p);
  s7_set_p_p_function(sc, global_value(sc->symbol_symbol), string_to_symbol_p_p);
  s7_set_p_pp_function(sc, global_value(sc->symbol_symbol), symbol_p_pp);
  s7_set_p_function(sc, global_value(sc->newline_symbol), newline_p);
  s7_set_p_p_function(sc, global_value(sc->newline_symbol), newline_p_p);
  s7_set_p_p_function(sc, global_value(sc->display_symbol), display_p_p);
  s7_set_p_pp_function(sc, global_value(sc->display_symbol), display_p_pp);
  s7_set_p_p_function(sc, global_value(sc->write_symbol), write_p_p);
  s7_set_p_pp_function(sc, global_value(sc->write_symbol), write_p_pp);
  s7_set_p_p_function(sc, global_value(sc->write_char_symbol), write_char_p_p);
  s7_set_p_pp_function(sc, global_value(sc->write_char_symbol), write_char_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->write_string_symbol), write_string_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->read_line_symbol), read_line_p_pp);
  s7_set_p_p_function(sc, global_value(sc->read_line_symbol), read_line_p_p);

  s7_set_p_pp_function(sc, global_value(sc->inlet_symbol), inlet_p_pp);
  s7_set_i_7p_function(sc, global_value(sc->port_line_number_symbol), s7_port_line_number);
  s7_set_p_pp_function(sc, global_value(sc->cons_symbol), cons_p_pp);
  s7_set_p_function(sc, global_value(sc->open_output_string_symbol), s7_open_output_string);
  s7_set_p_ppi_function(sc, global_value(sc->char_position_symbol), char_position_p_ppi);
  s7_set_p_pp_function(sc, global_value(sc->append_symbol), s7_append);
  s7_set_p_pp_function(sc, global_value(sc->string_append_symbol), string_append_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->append_symbol), append_p_ppp);
  s7_set_p_function(sc, global_value(sc->values_symbol), values_p);
  s7_set_p_p_function(sc, global_value(sc->values_symbol), values_p_p);
  s7_set_p_pp_function(sc, global_value(sc->member_symbol), member_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->assoc_symbol), assoc_p_pp);

  s7_set_i_i_function(sc, global_value(sc->abs_symbol), abs_i_i);
  s7_set_d_d_function(sc, global_value(sc->abs_symbol), abs_d_d);
  s7_set_p_p_function(sc, global_value(sc->abs_symbol), abs_p_p);
  s7_set_i_i_function(sc, global_value(sc->magnitude_symbol), magnitude_i_i);
  s7_set_d_d_function(sc, global_value(sc->magnitude_symbol), magnitude_d_d);
  s7_set_p_p_function(sc, global_value(sc->magnitude_symbol), magnitude_p_p);

  s7_set_d_d_function(sc, global_value(sc->angle_symbol), angle_d_d);
  s7_set_p_d_function(sc, global_value(sc->sin_symbol), sin_p_d);
  s7_set_p_p_function(sc, global_value(sc->sin_symbol), sin_p_p);
  s7_set_p_d_function(sc, global_value(sc->cos_symbol), cos_p_d);
  s7_set_p_p_function(sc, global_value(sc->cos_symbol), cos_p_p);
  s7_set_p_p_function(sc, global_value(sc->tan_symbol), tan_p_p);
  s7_set_p_d_function(sc, global_value(sc->asin_symbol), asin_p_d);
  s7_set_p_p_function(sc, global_value(sc->asin_symbol), asin_p_p);
  s7_set_p_d_function(sc, global_value(sc->acos_symbol), acos_p_d);
  s7_set_p_p_function(sc, global_value(sc->acos_symbol), acos_p_p);
  s7_set_p_p_function(sc, global_value(sc->sinh_symbol), sinh_p_p);
  s7_set_p_p_function(sc, global_value(sc->cosh_symbol), cosh_p_p);
  s7_set_p_p_function(sc, global_value(sc->asinh_symbol), asinh_p_p);
  s7_set_p_p_function(sc, global_value(sc->acosh_symbol), acosh_p_p);
  s7_set_p_p_function(sc, global_value(sc->atanh_symbol), atanh_p_p);
  s7_set_p_p_function(sc, global_value(sc->tanh_symbol), tanh_p_p);
  s7_set_d_d_function(sc, global_value(sc->sin_symbol), sin_d_d);
  s7_set_d_d_function(sc, global_value(sc->cos_symbol), cos_d_d);
  s7_set_d_d_function(sc, global_value(sc->asin_symbol), asin_d_d);
  s7_set_d_d_function(sc, global_value(sc->acos_symbol), acos_d_d);
  s7_set_d_d_function(sc, global_value(sc->sinh_symbol), sinh_d_d);
  s7_set_p_d_function(sc, global_value(sc->sinh_symbol), sinh_p_d);
  s7_set_d_d_function(sc, global_value(sc->cosh_symbol), cosh_d_d);
  s7_set_p_d_function(sc, global_value(sc->cosh_symbol), cosh_p_d);
  s7_set_d_d_function(sc, global_value(sc->exp_symbol), exp_d_d);
  s7_set_p_d_function(sc, global_value(sc->exp_symbol), exp_p_d);

  s7_set_p_d_function(sc, global_value(sc->rationalize_symbol), rationalize_p_d);
  s7_set_p_i_function(sc, global_value(sc->rationalize_symbol), rationalize_p_i);
  s7_set_i_i_function(sc, global_value(sc->rationalize_symbol), rationalize_i_i);
  s7_set_p_p_function(sc, global_value(sc->truncate_symbol), truncate_p_p);
  s7_set_p_p_function(sc, global_value(sc->round_symbol), round_p_p);
  s7_set_p_p_function(sc, global_value(sc->ceiling_symbol), ceiling_p_p);
  s7_set_p_p_function(sc, global_value(sc->floor_symbol), floor_p_p);
  s7_set_p_pp_function(sc, global_value(sc->max_symbol), max_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->min_symbol), min_p_pp);
  s7_set_p_p_function(sc, global_value(sc->sqrt_symbol), sqrt_p_p);
  s7_set_p_pp_function(sc, global_value(sc->expt_symbol), expt_p_pp);
  /* same problem affects logior|logand|logxor|lcm|gcd|rationalize|remainder|modulo -- *_p_* will fail in gmp s7 */
  s7_set_p_d_function(sc, global_value(sc->ceiling_symbol), ceiling_p_d);
  s7_set_p_d_function(sc, global_value(sc->floor_symbol), floor_p_d);
  s7_set_p_d_function(sc, global_value(sc->truncate_symbol), truncate_p_d);
  s7_set_p_d_function(sc, global_value(sc->round_symbol), round_p_d);
  s7_set_d_7dd_function(sc, global_value(sc->remainder_symbol), remainder_d_7dd);
  s7_set_i_7ii_function(sc, global_value(sc->remainder_symbol), remainder_i_7ii);
  s7_set_i_7ii_function(sc, global_value(sc->quotient_symbol), quotient_i_7ii);
  s7_set_d_7dd_function(sc, global_value(sc->modulo_symbol), modulo_d_7dd);
  s7_set_i_ii_function(sc, global_value(sc->modulo_symbol), modulo_i_ii);
  s7_set_p_dd_function(sc, global_value(sc->multiply_symbol), mul_p_dd);
  s7_set_p_dd_function(sc, global_value(sc->add_symbol), add_p_dd);
  s7_set_p_ii_function(sc, global_value(sc->add_symbol), add_p_ii);
  s7_set_p_dd_function(sc, global_value(sc->subtract_symbol), subtract_p_dd);
  s7_set_p_ii_function(sc, global_value(sc->subtract_symbol), subtract_p_ii);

  s7_set_p_pp_function(sc, global_value(sc->modulo_symbol), modulo_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->modulo_symbol), modulo_p_pi);
  s7_set_p_pp_function(sc, global_value(sc->remainder_symbol), remainder_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->remainder_symbol), remainder_p_pi);
  s7_set_p_pp_function(sc, global_value(sc->quotient_symbol), quotient_p_pp);
  s7_set_p_pi_function(sc, global_value(sc->quotient_symbol), quotient_p_pi);
  s7_set_p_pp_function(sc, global_value(sc->subtract_symbol), subtract_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->add_symbol), add_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->add_symbol), add_p_ppp);
  s7_set_p_pp_function(sc, global_value(sc->multiply_symbol), multiply_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->multiply_symbol), multiply_p_ppp);
  s7_set_p_pp_function(sc, global_value(sc->divide_symbol), divide_p_pp);
  s7_set_p_p_function(sc, global_value(sc->divide_symbol), invert_p_p);
  s7_set_p_p_function(sc, global_value(sc->subtract_symbol), negate_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_even_symbol), even_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_odd_symbol), odd_p_p);

  s7_set_p_p_function(sc, global_value(sc->random_symbol), random_p_p);
  s7_set_d_7d_function(sc, global_value(sc->random_symbol), random_d_7d);
  s7_set_i_7i_function(sc, global_value(sc->random_symbol), random_i_7i);

  s7_set_p_d_function(sc, global_value(sc->float_vector_symbol), float_vector_p_d);
  s7_set_p_i_function(sc, global_value(sc->int_vector_symbol), int_vector_p_i);
  s7_set_p_i_function(sc, global_value(sc->float_vector_symbol), float_vector_p_i);
  s7_set_i_i_function(sc, global_value(sc->round_symbol), round_i_i);
  s7_set_p_i_function(sc, global_value(sc->round_symbol), round_p_i);
  s7_set_i_i_function(sc, global_value(sc->floor_symbol), floor_i_i);
  s7_set_p_i_function(sc, global_value(sc->floor_symbol), floor_p_i);
  s7_set_i_i_function(sc, global_value(sc->ceiling_symbol), ceiling_i_i);
  s7_set_p_i_function(sc, global_value(sc->ceiling_symbol), ceiling_p_i);
  s7_set_i_i_function(sc, global_value(sc->truncate_symbol), truncate_i_i);
  s7_set_p_i_function(sc, global_value(sc->truncate_symbol), truncate_p_i);

  s7_set_d_d_function(sc, global_value(sc->tan_symbol), tan_d_d);
  s7_set_d_d_function(sc, global_value(sc->atan_symbol), atan_d_d);
  s7_set_d_dd_function(sc, global_value(sc->atan_symbol), atan_d_dd);
  s7_set_d_d_function(sc, global_value(sc->tanh_symbol), tanh_d_d);
  s7_set_p_p_function(sc, global_value(sc->exp_symbol), exp_p_p);
  s7_set_i_7ii_function(sc, global_value(sc->ash_symbol), ash_i_7ii);
  s7_set_i_7d_function(sc, global_value(sc->round_symbol), round_i_7d);
  s7_set_i_7d_function(sc, global_value(sc->floor_symbol), floor_i_7d);
  s7_set_i_7d_function(sc, global_value(sc->ceiling_symbol), ceiling_i_7d);
  s7_set_i_7p_function(sc, global_value(sc->floor_symbol), floor_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->ceiling_symbol), ceiling_i_7p);
  s7_set_i_7d_function(sc, global_value(sc->truncate_symbol), truncate_i_7d);

  s7_set_d_d_function(sc, global_value(sc->add_symbol), add_d_d);
  s7_set_d_d_function(sc, global_value(sc->subtract_symbol), subtract_d_d);
  s7_set_d_d_function(sc, global_value(sc->multiply_symbol), multiply_d_d);
  s7_set_d_7d_function(sc, global_value(sc->divide_symbol), divide_d_7d);
  s7_set_d_dd_function(sc, global_value(sc->add_symbol), add_d_dd);
  s7_set_d_id_function(sc, global_value(sc->add_symbol), add_d_id);
  s7_set_d_dd_function(sc, global_value(sc->subtract_symbol), subtract_d_dd);
  s7_set_d_id_function(sc, global_value(sc->subtract_symbol), subtract_d_id);
  s7_set_d_dd_function(sc, global_value(sc->multiply_symbol), multiply_d_dd);
  s7_set_d_id_function(sc, global_value(sc->multiply_symbol), multiply_d_id);
  s7_set_d_7dd_function(sc, global_value(sc->divide_symbol), divide_d_7dd);
  s7_set_d_ddd_function(sc, global_value(sc->add_symbol), add_d_ddd);
  s7_set_d_ddd_function(sc, global_value(sc->subtract_symbol), subtract_d_ddd);
  s7_set_d_ddd_function(sc, global_value(sc->multiply_symbol), multiply_d_ddd);
  s7_set_d_dddd_function(sc, global_value(sc->add_symbol), add_d_dddd);
  s7_set_d_dddd_function(sc, global_value(sc->subtract_symbol), subtract_d_dddd);
  s7_set_d_dddd_function(sc, global_value(sc->multiply_symbol), multiply_d_dddd);
  s7_set_p_i_function(sc, global_value(sc->divide_symbol), divide_p_i);
  s7_set_p_ii_function(sc, global_value(sc->divide_symbol), divide_p_ii);
  s7_set_d_dd_function(sc, global_value(sc->max_symbol), max_d_dd);
  s7_set_d_dd_function(sc, global_value(sc->min_symbol), min_d_dd);
  s7_set_d_ddd_function(sc, global_value(sc->max_symbol), max_d_ddd);
  s7_set_d_ddd_function(sc, global_value(sc->min_symbol), min_d_ddd);
  s7_set_d_dddd_function(sc, global_value(sc->max_symbol), max_d_dddd);
  s7_set_d_dddd_function(sc, global_value(sc->min_symbol), min_d_dddd);
  s7_set_i_ii_function(sc, global_value(sc->max_symbol), max_i_ii);
  s7_set_i_ii_function(sc, global_value(sc->min_symbol), min_i_ii);
  s7_set_i_iii_function(sc, global_value(sc->max_symbol), max_i_iii);
  s7_set_i_iii_function(sc, global_value(sc->min_symbol), min_i_iii);
  s7_set_i_i_function(sc, global_value(sc->subtract_symbol), subtract_i_i);
  s7_set_i_ii_function(sc, global_value(sc->add_symbol), add_i_ii);
  s7_set_i_iii_function(sc, global_value(sc->add_symbol), add_i_iii);
  s7_set_i_ii_function(sc, global_value(sc->subtract_symbol), subtract_i_ii);
  s7_set_i_iii_function(sc, global_value(sc->subtract_symbol), subtract_i_iii);
  s7_set_i_ii_function(sc, global_value(sc->multiply_symbol), multiply_i_ii);
  s7_set_i_iii_function(sc, global_value(sc->multiply_symbol), multiply_i_iii);

  s7_set_i_i_function(sc, global_value(sc->lognot_symbol), lognot_i_i);
  s7_set_i_ii_function(sc, global_value(sc->logior_symbol), logior_i_ii);
  s7_set_i_ii_function(sc, global_value(sc->logxor_symbol), logxor_i_ii);
  s7_set_i_ii_function(sc, global_value(sc->logand_symbol), logand_i_ii);
  s7_set_i_iii_function(sc, global_value(sc->logior_symbol), logior_i_iii);
  s7_set_i_iii_function(sc, global_value(sc->logxor_symbol), logxor_i_iii);
  s7_set_i_iii_function(sc, global_value(sc->logand_symbol), logand_i_iii);
  s7_set_b_7ii_function(sc, global_value(sc->logbit_symbol), logbit_b_7ii);
  s7_set_b_7pp_function(sc, global_value(sc->logbit_symbol), logbit_b_7pp);

  s7_set_i_7p_function(sc, global_value(sc->numerator_symbol), numerator_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->denominator_symbol), denominator_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->char_to_integer_symbol), char_to_integer_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->hash_table_size_symbol), hash_table_size_i_7p);
  s7_set_i_7p_function(sc, global_value(sc->tree_leaves_symbol), tree_leaves_i_7p);
  s7_set_p_p_function(sc, global_value(sc->char_to_integer_symbol), char_to_integer_p_p);

  s7_set_b_p_function(sc, global_value(sc->is_boolean_symbol), s7_is_boolean);
  s7_set_b_p_function(sc, global_value(sc->is_byte_symbol), is_byte);
  s7_set_b_p_function(sc, global_value(sc->is_byte_vector_symbol), is_byte_vector_b_p);
  s7_set_b_p_function(sc, global_value(sc->is_c_object_symbol), s7_is_c_object);
  s7_set_b_p_function(sc, global_value(sc->is_char_symbol), s7_is_character);
  s7_set_b_p_function(sc, global_value(sc->is_complex_symbol), s7_is_complex);
  s7_set_b_p_function(sc, global_value(sc->is_continuation_symbol), is_continuation_b_p);
  s7_set_b_p_function(sc, global_value(sc->is_c_pointer_symbol), s7_is_c_pointer);
  s7_set_b_p_function(sc, global_value(sc->is_dilambda_symbol), s7_is_dilambda);
  s7_set_b_p_function(sc, global_value(sc->is_eof_object_symbol), is_eof_object_b_p);
  s7_set_b_7p_function(sc, global_value(sc->is_even_symbol), even_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_odd_symbol), odd_b_7p);
  s7_set_b_p_function(sc, global_value(sc->is_float_symbol), is_float_b);
  s7_set_b_p_function(sc, global_value(sc->is_float_vector_symbol), s7_is_float_vector);
  s7_set_b_p_function(sc, global_value(sc->is_gensym_symbol), is_gensym_b_p);
  s7_set_b_p_function(sc, global_value(sc->is_hash_table_symbol), s7_is_hash_table);
  s7_set_b_7p_function(sc, global_value(sc->is_infinite_symbol), s7_is_infinite);
  s7_set_b_7p_function(sc, global_value(sc->is_nan_symbol), is_nan_b_7p);
  s7_set_b_p_function(sc, global_value(sc->is_input_port_symbol), is_input_port_b);
  s7_set_b_p_function(sc, global_value(sc->is_integer_symbol), s7_is_integer);
  s7_set_b_p_function(sc, global_value(sc->is_int_vector_symbol), s7_is_int_vector);
  s7_set_b_p_function(sc, global_value(sc->is_keyword_symbol), s7_is_keyword);
  s7_set_b_p_function(sc, global_value(sc->is_let_symbol), s7_is_let);
  s7_set_b_p_function(sc, global_value(sc->is_list_symbol), is_list_b);
  s7_set_b_p_function(sc, global_value(sc->is_macro_symbol), is_macro_b);
  s7_set_b_p_function(sc, global_value(sc->is_number_symbol), s7_is_number);
  s7_set_b_p_function(sc, global_value(sc->is_output_port_symbol), is_output_port_b);
  s7_set_b_p_function(sc, global_value(sc->is_pair_symbol), s7_is_pair);
  s7_set_b_p_function(sc, global_value(sc->is_null_symbol), is_null_b_p);
  s7_set_b_7p_function(sc, global_value(sc->is_port_closed_symbol), is_port_closed_b_7p);
  s7_set_b_p_function(sc, global_value(sc->is_procedure_symbol), s7_is_procedure);
  s7_set_b_7p_function(sc, global_value(sc->is_proper_list_symbol), s7_is_proper_list);
  s7_set_b_p_function(sc, global_value(sc->is_random_state_symbol), s7_is_random_state);
  s7_set_b_p_function(sc, global_value(sc->is_rational_symbol), s7_is_rational);
  s7_set_b_p_function(sc, global_value(sc->is_real_symbol), s7_is_real);
  s7_set_b_p_function(sc, global_value(sc->is_sequence_symbol), is_sequence_b);
  s7_set_b_p_function(sc, global_value(sc->is_string_symbol), s7_is_string);
  s7_set_b_p_function(sc, global_value(sc->is_symbol_symbol), s7_is_symbol);
  s7_set_b_p_function(sc, global_value(sc->is_syntax_symbol), s7_is_syntax);
  s7_set_b_p_function(sc, global_value(sc->is_vector_symbol), s7_is_vector);
  s7_set_b_7p_function(sc, global_value(sc->is_iterator_symbol), is_iterator_b_7p);

  s7_set_b_p_function(sc, global_value(sc->is_openlet_symbol), s7_is_openlet);
  s7_set_b_7p_function(sc, global_value(sc->iterator_is_at_end_symbol), iterator_is_at_end_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_zero_symbol), zero_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_negative_symbol), negative_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_positive_symbol), positive_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->not_symbol), not_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_provided_symbol), is_provided_b_7p);
  s7_set_b_7p_function(sc, global_value(sc->is_defined_symbol), is_defined_b_7p);
  s7_set_b_7pp_function(sc, global_value(sc->is_defined_symbol), is_defined_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->tree_memq_symbol), tree_memq_b_7pp);
  s7_set_b_7p_function(sc, global_value(sc->tree_is_cyclic_symbol), tree_is_cyclic);
  s7_set_b_7pp_function(sc, global_value(sc->tree_set_memq_symbol), tree_set_memq_b_7pp);
  s7_set_p_pp_function(sc, global_value(sc->tree_set_memq_symbol), tree_set_memq_p_pp);
  s7_set_b_p_function(sc, global_value(sc->is_immutable_symbol), s7_is_immutable);

  s7_set_p_p_function(sc, global_value(sc->is_proper_list_symbol), is_proper_list_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_pair_symbol), is_pair_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_char_symbol), is_char_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_constant_symbol), is_constant_p_p);
  s7_set_b_7p_function(sc, global_value(sc->is_constant_symbol), is_constant_b_7p);
  s7_set_p_p_function(sc, global_value(sc->type_of_symbol), s7_type_of);
  s7_set_p_i_function(sc, global_value(sc->integer_to_char_symbol), integer_to_char_p_i);
  s7_set_p_p_function(sc, global_value(sc->integer_to_char_symbol), integer_to_char_p_p);
  s7_set_p_p_function(sc, global_value(sc->iterate_symbol), iterate_p_p);
  s7_set_p_p_function(sc, global_value(sc->list_symbol), list_p_p);
  s7_set_p_pp_function(sc, global_value(sc->list_symbol), list_p_pp);
  s7_set_p_ppp_function(sc, global_value(sc->list_symbol), list_p_ppp);
  s7_set_p_pp_function(sc, global_value(sc->list_tail_symbol), list_tail_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->make_list_symbol), make_list_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->assq_symbol), assq_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->assv_symbol), assv_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->memq_symbol), memq_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->memv_symbol), memv_p_pp);
  s7_set_p_p_function(sc, global_value(sc->tree_leaves_symbol), tree_leaves_p_p);
  s7_set_p_p_function(sc, global_value(sc->length_symbol), s7_length);
  s7_set_p_p_function(sc, global_value(sc->pair_line_number_symbol), pair_line_number_p_p);
  s7_set_p_p_function(sc, global_value(sc->port_line_number_symbol), port_line_number_p_p);
  s7_set_p_p_function(sc, global_value(sc->port_filename_symbol), port_filename_p_p);
  s7_set_p_p_function(sc, global_value(sc->c_pointer_info_symbol), c_pointer_info_p_p);
  s7_set_p_p_function(sc, global_value(sc->c_pointer_type_symbol), c_pointer_type_p_p);
  s7_set_p_p_function(sc, global_value(sc->c_pointer_weak1_symbol), c_pointer_weak1_p_p);
  s7_set_p_p_function(sc, global_value(sc->c_pointer_weak2_symbol), c_pointer_weak2_p_p);
  s7_set_p_p_function(sc, global_value(sc->read_char_symbol), read_char_p_p);
  s7_set_p_i_function(sc, global_value(sc->make_string_symbol), make_string_p_i);
  s7_set_p_ii_function(sc, global_value(sc->make_int_vector_symbol), make_int_vector_p_ii);
  s7_set_p_ii_function(sc, global_value(sc->make_byte_vector_symbol), make_byte_vector_p_ii);
  s7_set_p_pp_function(sc, global_value(sc->vector_symbol), vector_p_pp);
  s7_set_p_p_function(sc, global_value(sc->signature_symbol), s7_signature);
  s7_set_p_p_function(sc, global_value(sc->copy_symbol), copy_p_p);
  s7_set_p_p_function(sc, global_value(sc->reverse_symbol), reverse_p_p);
  s7_set_p_p_function(sc, global_value(sc->object_to_let_symbol), object_to_let_p_p);
  s7_set_p_p_function(sc, global_value(sc->outlet_symbol), outlet_p_p);
  s7_set_p_p_function(sc, global_value(sc->make_iterator_symbol), s7_make_iterator);


  s7_set_b_i_function(sc, global_value(sc->is_even_symbol), even_i);
  s7_set_b_i_function(sc, global_value(sc->is_odd_symbol), odd_i);
  s7_set_b_i_function(sc, global_value(sc->is_zero_symbol), zero_i);
  s7_set_b_d_function(sc, global_value(sc->is_zero_symbol), zero_d);
  s7_set_p_p_function(sc, global_value(sc->is_zero_symbol), zero_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_positive_symbol), positive_p_p);
  s7_set_p_p_function(sc, global_value(sc->is_negative_symbol), negative_p_p);
  s7_set_p_p_function(sc, global_value(sc->real_part_symbol), real_part_p_p);
  s7_set_p_p_function(sc, global_value(sc->imag_part_symbol), imag_part_p_p);
  s7_set_d_7p_function(sc, global_value(sc->real_part_symbol), real_part_d_7p);
  s7_set_d_7p_function(sc, global_value(sc->imag_part_symbol), imag_part_d_7p); /* also angle, magnitude, but angle might return int etc */
  s7_set_b_i_function(sc, global_value(sc->is_positive_symbol), positive_i);
  s7_set_b_d_function(sc, global_value(sc->is_positive_symbol), positive_d);
  s7_set_b_i_function(sc, global_value(sc->is_negative_symbol), negative_i);
  s7_set_b_d_function(sc, global_value(sc->is_negative_symbol), negative_d);

  s7_set_p_pi_function(sc, global_value(sc->lt_symbol), lt_p_pi);
  s7_set_b_pi_function(sc, global_value(sc->lt_symbol), lt_b_pi);
  s7_set_p_pi_function(sc, global_value(sc->leq_symbol), leq_p_pi);
  s7_set_b_pi_function(sc, global_value(sc->leq_symbol), leq_b_pi);
  s7_set_p_pi_function(sc, global_value(sc->gt_symbol), gt_p_pi);
  s7_set_b_pi_function(sc, global_value(sc->gt_symbol), gt_b_pi);
  s7_set_p_pi_function(sc, global_value(sc->geq_symbol), geq_p_pi);
  s7_set_b_pi_function(sc, global_value(sc->geq_symbol), geq_b_pi);
  /* no ip pd dp! */
  s7_set_b_pi_function(sc, global_value(sc->num_eq_symbol), num_eq_b_pi);
  s7_set_p_pi_function(sc, global_value(sc->num_eq_symbol), num_eq_p_pi);
  s7_set_p_pi_function(sc, global_value(sc->add_symbol), add_p_pi);
  s7_set_p_pi_function(sc, global_value(sc->subtract_symbol), g_sub_xi);
  s7_set_p_pi_function(sc, global_value(sc->multiply_symbol), multiply_p_pi);

  s7_set_p_ii_function(sc, global_value(sc->num_eq_symbol), num_eq_p_ii);
  s7_set_p_dd_function(sc, global_value(sc->num_eq_symbol), num_eq_p_dd);
  s7_set_p_pp_function(sc, global_value(sc->num_eq_symbol), num_eq_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->num_eq_symbol), num_eq_b_7pp);
  s7_set_b_ii_function(sc, global_value(sc->num_eq_symbol), num_eq_b_ii);
  s7_set_b_dd_function(sc, global_value(sc->num_eq_symbol), num_eq_b_dd);

  s7_set_p_ii_function(sc, global_value(sc->lt_symbol), lt_p_ii);
  s7_set_p_dd_function(sc, global_value(sc->lt_symbol), lt_p_dd);
  s7_set_p_pp_function(sc, global_value(sc->lt_symbol), lt_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->lt_symbol), lt_b_7pp);
  s7_set_b_ii_function(sc, global_value(sc->lt_symbol), lt_b_ii);
  s7_set_b_dd_function(sc, global_value(sc->lt_symbol), lt_b_dd);

  s7_set_b_ii_function(sc, global_value(sc->leq_symbol), leq_b_ii);
  s7_set_p_dd_function(sc, global_value(sc->leq_symbol), leq_p_dd);
  s7_set_p_ii_function(sc, global_value(sc->leq_symbol), leq_p_ii);
  s7_set_b_dd_function(sc, global_value(sc->leq_symbol), leq_b_dd);
  s7_set_p_pp_function(sc, global_value(sc->leq_symbol), leq_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->leq_symbol), leq_b_7pp);

  s7_set_b_ii_function(sc, global_value(sc->gt_symbol), gt_b_ii);
  s7_set_b_dd_function(sc, global_value(sc->gt_symbol), gt_b_dd);
  s7_set_p_dd_function(sc, global_value(sc->gt_symbol), gt_p_dd);
  s7_set_p_ii_function(sc, global_value(sc->gt_symbol), gt_p_ii);
  s7_set_p_pp_function(sc, global_value(sc->gt_symbol), gt_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->gt_symbol), gt_b_7pp);

  s7_set_b_ii_function(sc, global_value(sc->geq_symbol), geq_b_ii);
  s7_set_b_dd_function(sc, global_value(sc->geq_symbol), geq_b_dd);
  s7_set_p_ii_function(sc, global_value(sc->geq_symbol), geq_p_ii);
  s7_set_p_dd_function(sc, global_value(sc->geq_symbol), geq_p_dd);
  s7_set_p_pp_function(sc, global_value(sc->geq_symbol), geq_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->geq_symbol), geq_b_7pp);

  s7_set_b_pp_function(sc, global_value(sc->is_eq_symbol), s7_is_eq);
  s7_set_p_pp_function(sc, global_value(sc->is_eq_symbol), is_eq_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->is_eqv_symbol), s7_is_eqv);
  s7_set_p_pp_function(sc, global_value(sc->is_eqv_symbol), is_eqv_p_pp);
  s7_set_b_7pp_function(sc, global_value(sc->is_equal_symbol), s7_is_equal);
  s7_set_b_7pp_function(sc, global_value(sc->is_equivalent_symbol), s7_is_equivalent);
  s7_set_p_pp_function(sc, global_value(sc->is_equal_symbol), is_equal_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->is_equivalent_symbol), is_equivalent_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->char_eq_symbol), char_eq_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->make_float_vector_symbol), make_float_vector_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->setter_symbol), setter_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->string_eq_symbol), string_eq_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->string_lt_symbol), string_lt_p_pp);
  s7_set_p_pp_function(sc, global_value(sc->string_gt_symbol), string_gt_p_pp);

  s7_set_b_7pp_function(sc, global_value(sc->char_lt_symbol), char_lt_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->char_leq_symbol), char_leq_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->char_gt_symbol), char_gt_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->char_geq_symbol), char_geq_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->char_eq_symbol), char_eq_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->string_lt_symbol), string_lt_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->string_leq_symbol), string_leq_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->string_gt_symbol), string_gt_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->string_geq_symbol), string_geq_b_7pp);
  s7_set_b_7pp_function(sc, global_value(sc->string_eq_symbol), string_eq_b_7pp);

  s7_set_b_pp_unchecked_function(sc, global_value(sc->char_lt_symbol), char_lt_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->char_leq_symbol), char_leq_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->char_gt_symbol), char_gt_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->char_geq_symbol), char_geq_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->char_eq_symbol), char_eq_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->string_lt_symbol), string_lt_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->string_leq_symbol), string_leq_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->string_gt_symbol), string_gt_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->string_geq_symbol), string_geq_b_unchecked);
  s7_set_b_pp_unchecked_function(sc, global_value(sc->string_eq_symbol), string_eq_b_unchecked);

  s7_set_b_7pp_function(sc, global_value(sc->is_aritable_symbol), is_aritable_b_7pp);
}

void init_features(s7_scheme *sc)
{
  s7_provide(sc, "s7");
  s7_provide(sc, "s7-" S7_VERSION);
  s7_provide(sc, "ratios"); /* changed from ratio 22-Aug-23; r7rs uses the plural */

#if HAVE_COMPLEX_NUMBERS
  s7_provide(sc, "complex-numbers");
#endif
  s7_provide(sc, "ieee-float"); /* why would anyone care? -- this is for r7rs -- why singular this time? */
#if WITH_PURE_S7
  s7_provide(sc, "pure-s7");
#endif
#if WITH_R7RS
  s7_provide(sc, "r7rs");
#endif
#if WITH_EXTRA_EXPONENT_MARKERS
  s7_provide(sc, "dfls-exponents");
#endif
#if HAVE_OVERFLOW_CHECKS
  s7_provide(sc, "overflow-checks");
#endif
#if WITH_SYSTEM_EXTRAS
  s7_provide(sc, "system-extras");
#endif
#if WITH_IMMUTABLE_UNQUOTE
  s7_provide(sc, "immutable-unquote");
#endif
#if S7_DEBUGGING
  s7_provide(sc, "debugging");
#endif
#if WITH_NUMBER_SEPARATOR
  s7_provide(sc, "number-separator");
#endif
#if WITH_HISTORY
  s7_provide(sc, "history");
#endif
#if WITH_C_LOADER
  s7_provide(sc, "dlopen");
#endif
#if !DISABLE_AUTOLOAD
  s7_provide(sc, "autoload");
#endif
#if !DISABLE_DEPRECATED
  s7_provide(sc, "deprecated");
#endif
#if S7_ALIGNED
  s7_provide(sc, "aligned");
#endif
#if POINTER_32
  s7_provide(sc, "32-bit");
#endif
#if WITH_WARNINGS
  s7_provide(sc, "warnings");
#endif

#ifdef __APPLE__
  s7_provide(sc, "osx");
#endif
#ifdef __linux__
  s7_provide(sc, "linux");
#endif
#ifdef __OpenBSD__
  s7_provide(sc, "openbsd");
#endif
#ifdef __NetBSD__
  s7_provide(sc, "netbsd");
#endif
#ifdef __FreeBSD__
  s7_provide(sc, "freebsd");
#endif
#if MS_WINDOWS
  s7_provide(sc, "windows");
#endif
#ifdef __bfin__
  s7_provide(sc, "blackfin");
#endif
#ifdef __ANDROID__
  s7_provide(sc, "android");
#endif
#ifdef __MSYS__
  s7_provide(sc, "msys2");  /* from chai xiaoxiang */
#endif
#ifdef __MINGW32__          /* this is also defined in mingw64 */
  s7_provide(sc, "mingw");
#endif
#ifdef __CYGWIN__
  s7_provide(sc, "cygwin"); /* this is also defined in msys2 */
#endif
#ifdef __hpux
  s7_provide(sc, "hpux");
#endif
#if defined(__sun) && defined(__SVR4)
  s7_provide(sc, "solaris");
#endif

#ifdef __clang__ /* this defines __GNUC__ */
  s7_provide(sc, "clang");
  #if __cplusplus
    s7_provide(sc, "clang++"); /* doesn't work yet */
  #endif
#else
  #ifdef __GNUC__
    s7_provide(sc, "gcc");
    #if __cplusplus
      s7_provide(sc, "g++");
    #endif
  #endif
#endif
#ifdef __TINYC__
  s7_provide(sc, "tcc"); /* appears to be 3-4 times slower than gcc (compilation is at least 10 times faster however) and no complex number support */
#endif
#ifdef __EMSCRIPTEN__
  s7_provide(sc, "emscripten");
#endif
#ifdef _MSC_VER
  s7_provide(sc, "msvc");
#endif
}
