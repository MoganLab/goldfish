/* s7_string.h - internal declarations (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_STRING_H
#define S7_STRING_H

#include "s7_defs.h"

#define NUM_STRING_WRAPPERS 8

const uint8_t *s7i_uppers_ptr(void);
const char *s7_string(s7_pointer str);

#ifdef __cplusplus
extern "C" {
#endif

bool s7_is_string(s7_pointer p);
s7_int s7_string_length(s7_pointer str);
s7_pointer wrap_string(s7_scheme *sc, const char *str, s7_int len);
s7_pointer s7_make_string_wrapper(s7_scheme *sc, const char *str);
s7_pointer s7_make_string_wrapper_with_length(s7_scheme *sc, const char *str, s7_int len);
s7_pointer make_empty_string(s7_scheme *sc, s7_int len, char fill);
s7_pointer s7i_make_empty_string(s7_scheme *sc, s7_int len, char fill);
s7_int s7i_max_string_length(s7_scheme *sc);
s7_int s7i_max_vector_length(s7_scheme *sc);
s7_int s7i_max_list_length(s7_scheme *sc);
s7_pointer s7_make_string(s7_scheme *sc, const char *str);
char *make_semipermanent_c_string(s7_scheme *sc, const char *str);
s7_pointer s7_make_semipermanent_string(s7_scheme *sc, const char *str);
s7_pointer make_permanent_string(const char *str, s7_int len);
s7_pointer s7_make_permanent_string(s7_scheme *sc, const char *str);
void init_strings(void);
s7_pointer s7_make_string_with_length(s7_scheme *sc, const char *str, s7_int len);
s7_pointer make_string_p_i(s7_scheme *sc, s7_int len);
s7_int string_length_i_7p(s7_scheme *sc, s7_pointer str);
bool sequence_is_empty(s7_scheme *sc, s7_pointer seq);
s7_int sequence_length(s7_scheme *sc, s7_pointer seq);
bool s7i_is_sequence(s7_pointer p);
bool s7i_sequence_is_empty(s7_scheme *sc, s7_pointer seq);
s7_int s7i_sequence_length(s7_scheme *sc, s7_pointer seq);
s7_pointer string_append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer start_and_end(s7_scheme *sc, s7_pointer caller, s7_pointer args, int32_t position, s7_pointer index_args, s7_int *start, s7_int *end);
s7_pointer string_substring_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr);
s7_pointer string_copy_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
int32_t scheme_strcmp(s7_pointer s1, s7_pointer s2);
bool scheme_strings_are_equal(s7_pointer x, s7_pointer y);
int32_t s7i_scheme_strcmp(s7_pointer s1, s7_pointer s2);
bool s7i_scheme_strings_are_equal(s7_pointer x, s7_pointer y);
bool s7i_is_string_via_method(s7_scheme *sc, s7_pointer obj);
s7_pointer s7i_method_or_bust_sym(s7_scheme *sc, s7_pointer obj, s7_pointer method_sym, s7_pointer args, s7_pointer typ, s7_int arg_pos);
s7_pointer s7i_set_plist_1(s7_scheme *sc, s7_pointer x1);
s7_pointer s7i_string_type_name(s7_scheme *sc);
s7_pointer s7i_character_type_name(s7_scheme *sc);
void s7i_check_free_heap_size(s7_scheme *sc, s7_int size);
s7_pointer s7i_string_eq_symbol(s7_scheme *sc);
s7_pointer s7i_string_lt_symbol(s7_scheme *sc);
s7_pointer s7i_string_gt_symbol(s7_scheme *sc);
s7_pointer s7i_string_leq_symbol(s7_scheme *sc);
s7_pointer s7i_string_geq_symbol(s7_scheme *sc);
bool s7i_is_true(s7_scheme *sc, s7_pointer p);
s7_pointer s7i_is_string_symbol(s7_scheme *sc);
s7_pointer s7i_is_boolean_symbol(s7_scheme *sc);
s7_pointer s7i_is_unspecified_symbol(s7_scheme *sc);
s7_pointer s7i_is_number_symbol(s7_scheme *sc);
s7_pointer s7i_is_integer_symbol(s7_scheme *sc);
s7_pointer s7i_is_real_symbol(s7_scheme *sc);
s7_pointer s7i_is_complex_symbol(s7_scheme *sc);
s7_pointer s7i_is_rational_symbol(s7_scheme *sc);
s7_pointer s7i_is_dilambda_symbol(s7_scheme *sc);
s7_pointer s7i_is_sequence_symbol(s7_scheme *sc);
s7_pointer s7i_is_output_port_symbol(s7_scheme *sc);
s7_pointer s7i_is_macro_symbol(s7_scheme *sc);
s7_pointer s7i_is_undefined_symbol(s7_scheme *sc);
s7_pointer s7i_is_eof_object_symbol(s7_scheme *sc);
s7_pointer s7i_is_byte_symbol(s7_scheme *sc);
s7_pointer s7i_is_float_symbol(s7_scheme *sc);
s7_pointer s7i_is_random_state_symbol(s7_scheme *sc);
s7_pointer s7i_is_continuation_symbol(s7_scheme *sc);
bool s7i_is_goto(s7_pointer p);
bool s7i_is_constant(s7_scheme *sc, s7_pointer p);
s7_pointer s7i_help_symbol(s7_scheme *sc);
bool s7i_is_undefined(s7_pointer p);
bool s7i_is_eof(s7_pointer p);
bool s7i_is_t_real(s7_pointer p);
bool s7i_is_continuation(s7_pointer p);
s7_pointer s7i_rootlet(s7_scheme *sc);
s7_pointer s7i_type_of(s7_scheme *sc, s7_pointer p);
s7_pointer string_equal_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool scheme_strequal_ci(s7_pointer s1, s7_pointer s2);
s7_pointer s7i_string_1(s7_scheme *sc, s7_pointer args, s7_pointer sym);
s7_pointer s7i_string_c1(s7_scheme *sc, s7_pointer args);
s7_pointer string_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer string_to_list(s7_scheme *sc, const char *str, s7_int len);

s7_pointer copy_p_p(s7_scheme *sc, s7_pointer source);
s7_pointer g_length(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif


s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
s7_int let_length(s7_scheme *sc, s7_pointer let);
s7_pointer find_method_with_let(s7_scheme *sc, s7_pointer let, s7_pointer symbol);

#endif /* S7_STRING_H */

/* shared optimizer / init helpers */
