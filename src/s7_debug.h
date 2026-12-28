/* s7_debug.h - internal declarations for s7_debug (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_DEBUG_H
#define S7_DEBUG_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer g_profile_out(s7_scheme *sc, s7_pointer args);
s7_pointer g_profile_in(s7_scheme *sc, s7_pointer args);
s7_pointer profile_info_out(s7_scheme *sc);
s7_pointer clear_profile_info(s7_scheme *sc);
s7_pointer make_profile_info(s7_scheme *sc);

s7_int heap_location(s7_scheme *sc, s7_pointer p);


#if S7_DEBUGGING
#define H_heap_scan "(heap-scan type) scans the heap for objects of type and reports info about them"
#define Q_heap_scan s7_make_signature(sc, 2, sc->not_symbol, sc->is_integer_symbol)
#define H_heap_analyze "(heap-analyze) gets heap data for subsequent heap-scan"
#define Q_heap_analyze s7_make_signature(sc, 1, sc->not_symbol)
#define H_heap_holder "(heap-holder obj) returns the object pointing to obj"
#define Q_heap_holder s7_make_signature(sc, 2, sc->T, sc->T)
#define H_heap_holders "(heap-holders obj) returns the number of objects pointing to obj"
#define Q_heap_holders s7_make_signature(sc, 2, sc->is_integer_symbol, sc->T)
#define H_show_stack "(show-stack ((limit 20)))"
#define Q_show_stack s7_make_signature(sc, 2, sc->not_symbol, sc->is_integer_symbol)
#define H_show_op_stack "(show-op-stack) displays the current op_stack"
#define Q_show_op_stack s7_make_signature(sc, 1, sc->not_symbol)
#define H_is_op_stack "(op-stack?) returns #t if there are entries in the op_stack"
#define Q_is_op_stack s7_make_signature(sc, 1, sc->is_boolean_symbol)
void s7_show_history(s7_scheme *sc);
char *describe_type_bits(s7_scheme *sc, s7_pointer obj);
void init_never_unheaped(void);
bool has_odd_bits(s7_pointer obj);
void s7_show_let(s7_scheme *sc);
void set_local_1(s7_scheme *sc, s7_pointer symbol, const char *func, int32_t line);
void complain(s7_scheme *sc, const char *complaint, s7_pointer p, const char *func, int32_t line, uint8_t typ);
s7_pointer check_ref_one(s7_pointer p, uint8_t expected_type, const char *func, int32_t line, const char *func1, const char *func2);
void check_let_set_slots(s7_scheme *sc, s7_pointer let, s7_pointer slot, const char *func, int32_t line);
s7_pointer check_let_ref(s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer check_let_set(s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer check_ref_two(s7_pointer p, uint8_t expected_type, int32_t other_type, const char *func, int32_t line, const char *func1, const char *func2);
s7_pointer check_ref_prf(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_prt(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_pri(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_pro(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_vec(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_clo(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_cfn(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_fnc(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_num(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_seq(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_met(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_arg(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_app(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_sln(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_out(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_svec(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_prc(s7_pointer p, const char *func, int32_t line);
void print_gc_info(s7_scheme *sc, s7_pointer obj, const char *func, int32_t line);
s7_pointer check_nref(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_nmv(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_mac(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_key(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_ext(s7_pointer p, const char *func, int32_t line);
s7_pointer check_ref_exs(s7_pointer p, const char *func, int32_t line);
s7_pointer check_opcode(s7_scheme *sc, s7_pointer p, const char *func, int32_t line);
void check_set_cdr(s7_pointer p, s7_pointer val, const char *func, int32_t line);
s7_pointer opt1_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer set_opt1_1(s7_pointer p, s7_pointer x, s7_uint role, const char *func, int32_t line);
s7_uint opt1_hash_1(s7_scheme *sc, s7_pointer p, const char *func, int32_t line);
void set_opt1_hash_1(s7_pointer p, s7_uint x);
s7_pointer opt2_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_int opt2_n_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
void base_opt2(s7_pointer p, s7_uint role);
void set_opt2_1(s7_scheme *sc, s7_pointer p, s7_pointer x, s7_uint role, const char *func, int32_t line);
void set_opt2_n_1(s7_scheme *unused_sc, s7_pointer p, s7_int x, s7_uint role, const char *unused_func, int32_t unused_line);
const char *opt2_name_1(s7_scheme *sc, s7_pointer p, const char *func, int32_t line);
void set_opt2_name_1(s7_pointer p, const char *str);
s7_pointer opt3_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_int opt3_n_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
void base_opt3(s7_pointer p, s7_uint role);
void set_opt3_1(s7_pointer p, s7_pointer x, s7_uint role);
void set_opt3_n_1(s7_pointer p, s7_int x, s7_uint role);
uint8_t opt3_byte_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
void set_opt3_byte_1(s7_pointer p, uint8_t x, s7_uint role, const char *unused_func, int32_t unused_line);
s7_uint opt3_location_1(s7_scheme *sc, s7_pointer p, const char *func, int32_t line);
void set_opt3_location_1(s7_pointer p, s7_uint x);
s7_uint opt3_len_1(s7_scheme *sc, s7_pointer p, const char *func, int32_t line);
void set_opt3_len_1(s7_pointer p, s7_uint x);
void print_debugging_state(s7_scheme *sc, s7_pointer obj, s7_pointer port);
s7_pointer check_null_sym(s7_scheme *sc, s7_pointer p, s7_pointer sym, int32_t line, const char *func);
void s7_heap_analyze(s7_scheme *sc);
void s7_heap_scan(s7_scheme *sc, int32_t typ);
s7_pointer g_heap_scan(s7_scheme *sc, s7_pointer args);
s7_pointer g_show_stack(s7_scheme *sc, s7_pointer args);
void s7_show_op_stack(s7_scheme *sc);
#endif



#ifdef __cplusplus
}
#endif

#endif /* S7_DEBUG_H */
