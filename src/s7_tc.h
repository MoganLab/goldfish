/* s7_tc.h */
#ifndef S7_TC_H
#define S7_TC_H
typedef enum {opt_ptr, opt_int, opt_dbl, opt_int_0} opt_pid_t;
opt_pid_t opinit_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_if_a_a_opla_laq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_if_a_a_opl2a_l2aq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_if_a_a_opl3a_l3aq(s7_scheme *sc, s7_pointer code);
opt_pid_t opinit_if_a_a_opa_laq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opa_l3aq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opa_la_laq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_opla_la_laq(s7_scheme *sc, s7_pointer code);
void opinit_if_a_a_and_a_l2a_l2a(s7_scheme *sc, s7_pointer code);
void opinit_cond_a_a_a_a_opa_l2aq(s7_scheme *sc, s7_pointer code);
void opinit_cond_a_a_a_l2a_opa_l2aq(s7_scheme *sc, s7_pointer code);
opt_pid_t opinit_cond_a_a_a_l2a_lopa_l2aq(s7_scheme *sc, s7_pointer code);
void opinit_and_a_or_a_l2a_l2a(s7_scheme *sc, s7_pointer code);
#endif
