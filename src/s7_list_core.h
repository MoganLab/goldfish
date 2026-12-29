/* s7_list_core.h - internal declarations for s7_list_core (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_LIST_CORE_H
#define S7_LIST_CORE_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer s7_cons(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer cons_unchecked(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer semipermanent_cons(s7_scheme *sc, s7_pointer a, s7_pointer b, s7_uint type);
s7_pointer semipermanent_list(s7_scheme *sc, s7_int len);
s7_pointer s7_make_signature(s7_scheme *sc, s7_int len, ...);
s7_pointer s7_make_circular_signature(s7_scheme *sc, s7_int cycle_point, s7_int len, ...);
void s7_list_to_array(s7_scheme *sc, s7_pointer list, s7_pointer *array, int32_t len);
s7_int proper_list_length(s7_pointer a);
s7_int proper_list_length_with_end(s7_pointer a, s7_pointer *c);
s7_int s7_list_length(s7_scheme *sc, s7_pointer a);
s7_pointer copy_proper_list(s7_scheme *sc, s7_pointer lst);
s7_pointer s7i_copy_proper_list(s7_scheme *sc, s7_pointer lst);
bool s7_is_proper_list(s7_scheme *sc, s7_pointer lst);
s7_pointer make_big_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer s7_list_ref(s7_scheme *sc, s7_pointer lst, s7_int num);
s7_pointer list_ref_1(s7_scheme *sc, s7_pointer lst, s7_pointer ind);
s7_pointer s7i_ref_index_checked(s7_scheme *sc, s7_pointer caller, s7_pointer in_obj, s7_pointer args);
bool op_implicit_pair_ref_a(s7_scheme *sc);
s7_pointer fx_implicit_pair_ref_a(s7_scheme *sc, s7_pointer arg);
s7_pointer implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices);
bool op_implicit_pair_ref_aa(s7_scheme *sc);
s7_pointer list_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer s7_list_set(s7_scheme *sc, s7_pointer lst, s7_int num, s7_pointer val);
s7_pointer list_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer inline_set_car(s7_scheme *sc, s7_pointer lst, s7_pointer value);
s7_pointer inline_set_cdr(s7_scheme *sc, s7_pointer lst, s7_pointer value);
s7_pointer s7_assq(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer s7i_assq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer s7i_assv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer s7_assoc(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer assoc_1(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
bool closure_has_two_normal_args(s7_scheme *sc, s7_pointer eq_func);
s7_pointer g_assoc(s7_scheme *sc, s7_pointer args);
bool op_assoc_if(s7_scheme *sc);
s7_pointer assoc_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer memq_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
bool numbers_are_eqv(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer memv_number(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer s7i_memv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer s7_member(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer member(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer s7i_cons_safe(s7_scheme *sc, s7_pointer p1, s7_pointer p2);
s7_pointer s7i_methods_or_bust_pp(s7_scheme *sc, s7_pointer obj, const char *method_name1, const char *method_name2, s7_pointer x1, s7_pointer x2, s7_pointer typ, s7_int num);
s7_pointer g_member(s7_scheme *sc, s7_pointer args);
s7_pointer member_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool op_member_if(s7_scheme *sc);
s7_pointer list_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
void check_list_validity(s7_scheme *sc, const char *caller, s7_pointer lst);
s7_pointer s7_list(s7_scheme *sc, s7_int num_values, ...);
s7_pointer s7_list_nl(s7_scheme *sc, s7_int num_values, ...);
s7_pointer safe_list_1(s7_scheme *sc);
s7_pointer safe_list_2(s7_scheme *sc);
s7_pointer make_safe_list(s7_scheme *sc, s7_int num_args);
s7_pointer safe_list_if_possible(s7_scheme *sc, s7_int num_args);
s7_pointer g_list_append(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

extern s7_pointer it_is_negative_string, it_is_too_large_string, a_proper_list_string, an_association_list_string, an_eq_func_string, a_sequence_string;
s7_pointer g_less(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater(s7_scheme *sc, s7_pointer args);
s7_pointer g_greater_2(s7_scheme *sc, s7_pointer args);
s7_pointer implicit_index(s7_scheme *sc, s7_pointer obj, s7_pointer indices);


/* Functions migrated from src/s7.c */
s7_pointer set_elist_1(s7_scheme *sc, s7_pointer x1);
s7_pointer set_elist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer set_elist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_elist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
s7_pointer set_elist_5(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5);
s7_pointer set_elist_6(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5, s7_pointer x6);
s7_pointer set_elist_7(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5, s7_pointer x6, s7_pointer x7);
s7_pointer set_wlist_3(s7_pointer lst, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_wlist_4(s7_pointer lst, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
s7_pointer set_mlist_1(s7_scheme *sc, s7_pointer x1);
s7_pointer set_mlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* mlist_3 saves 3 in tmock -- see ~/old/s7-mlist_3.c */;
s7_pointer set_plist_1(s7_scheme *sc, s7_pointer x1);
s7_pointer set_plist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer set_plist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
s7_pointer set_qlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* let_ref_fallback */;
s7_pointer set_qlist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3) /* let_set_fallback */;
s7_pointer set_clist_1(s7_scheme *sc, s7_pointer x1) /* for c_object length method etc, a "weak" list */;
s7_pointer set_clist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) /* for c_object equal method etc, a "weak" list */;
s7_pointer set_dlist_1(s7_scheme *sc, s7_pointer x1) /* another like clist: temp usage, "weak" (not gc_marked), but semipermanent list */;
s7_pointer set_ulist_1(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
#endif /* S7_LIST_CORE_H */
