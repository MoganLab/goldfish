#ifndef S7_FX_TC_H
#define S7_FX_TC_H

s7_pointer fx_tc_case_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_case_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_case_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_la_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_and_a_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_and_a_if_a_la_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l2a_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l3a_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_z_l3a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_if_a_z_if_a_l3a_z(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_let_if_a_z_la(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_let_if_a_z_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_let_cond(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_cond_a_z_a_l2a_l2a(s7_scheme *sc, s7_pointer arg);
s7_pointer fx_tc_cond_n(s7_scheme *sc, s7_pointer arg);
#endif
