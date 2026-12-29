/* s7_vector_core.h - internal declarations for s7_vector_core (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_VECTOR_CORE_H
#define S7_VECTOR_CORE_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

s7_pointer t_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer typed_vector_typer_symbol(s7_scheme *sc, s7_pointer vec);
const char *typed_vector_typer_name(s7_scheme *sc, s7_pointer vec);
void port_write_vector_typer(s7_scheme *sc, s7_pointer vect, s7_pointer port);
void typed_vector_type_error_nr(s7_scheme *sc, s7_pointer vec, s7_pointer val);
s7_pointer typed_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer int_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer float_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer complex_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer byte_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
block_t *mallocate_empty_block(s7_scheme *sc);
s7_pointer make_simple_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_float_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_complex_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_int_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_byte_vector(s7_scheme *sc, s7_int len);
Vectorized void t_vector_fill(s7_pointer vec, s7_pointer obj);
s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ);
s7_pointer s7_make_vector(s7_scheme *sc, s7_int len);
s7_pointer s7_make_and_fill_vector(s7_scheme *sc, s7_int len, s7_pointer fill);
vdims_t *make_wrap_only(s7_scheme *sc);
vdims_t *make_vdims(s7_scheme *sc, bool elements_should_be_freed, s7_int dims, const s7_int *dim_info);
s7_pointer make_any_vector(s7_scheme *sc, int32_t type, s7_int len, s7_int dims, const s7_int *dim_info);
s7_pointer s7_make_int_vector_wrapper(s7_scheme *sc, s7_int len, s7_int *data, s7_int dims, s7_int *dim_info, bool free_data);
s7_pointer s7_make_float_vector_wrapper(s7_scheme *sc, s7_int len, s7_double *data, s7_int dims, s7_int *dim_info, bool free_data);
s7_pointer s7_make_complex_vector_wrapper(s7_scheme *sc, s7_int len, s7_complex *data, s7_int dims, s7_int *dim_info, bool free_data);
Vectorized void float_vector_fill(s7_pointer vec, s7_double x);
Vectorized void int_vector_fill(s7_pointer vec, s7_int k);
void byte_vector_fill(s7_pointer vec, uint8_t byte);
void complex_vector_fill(s7_pointer vec, s7_complex x);
void s7_vector_fill(s7_scheme *sc, s7_pointer vec, s7_pointer obj);
s7_pointer s7i_make_simple_complex_vector(s7_scheme *sc, s7_int len);
s7_complex s7i_to_c_complex(s7_pointer z);
s7_pointer s7i_vector_fill_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
s7_pointer s7_vector_ref(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer s7_vector_set(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_int s7_vector_dimensions(s7_pointer vec, s7_int *dims, s7_int dims_size);
s7_int s7_vector_dimension(s7_pointer vec, s7_int dim);
s7_int s7_vector_offsets(s7_pointer vec, s7_int *offs, s7_int offs_size);
s7_int flatten_multivector_indices(s7_scheme *sc, s7_pointer vector, s7_int indices, va_list ap);
s7_pointer s7_vector_ref_n(s7_scheme *sc, s7_pointer vector, s7_int indices, ...);
s7_pointer s7_vector_set_n(s7_scheme *sc, s7_pointer vector, s7_pointer value, s7_int indices, ...);
s7_pointer s7_vector_to_list(s7_scheme *sc, s7_pointer vect);
s7_pointer s7_array_to_list(s7_scheme *sc, s7_int num_values, s7_pointer *array);
s7_pointer vector_p_pp(s7_scheme *sc, s7_pointer p1, s7_pointer p2);
s7_pointer vector_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer float_vector_p_d(s7_scheme *sc, s7_double x);
s7_pointer float_vector_p_i(s7_scheme *sc, s7_int x);
s7_pointer int_vector_p_i(s7_scheme *sc, s7_int x);
s7_pointer subvector(s7_scheme *sc, s7_pointer vect, s7_int skip_dims, s7_int index);
vdims_t *list_to_vdims(s7_scheme *sc, s7_pointer lst);
s7_pointer s7i_subvector_1(s7_scheme *sc, s7_pointer args);
s7_pointer s7i_vector_ref_1(s7_scheme *sc, s7_pointer vect, s7_pointer indices);
s7_pointer s7i_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer ind);

#ifdef __cplusplus
}
#endif

s7_pointer t_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer float_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer complex_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer int_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer byte_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);

/* Functions migrated from src/s7.c */
s7_pointer reverse_in_place_unchecked(s7_scheme *sc, s7_pointer term, s7_pointer list);
s7_pointer proper_list_reverse_in_place(s7_scheme *sc, s7_pointer list);
s7_pointer s7i_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data);
s7_pointer s7i_int_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data);
s7_pointer s7i_byte_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data);
s7_pointer s7i_float_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data);
s7_pointer s7i_complex_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data);
s7_pointer s7_vector_copy(s7_scheme *sc, s7_pointer old_vec);
s7_pointer univect_ref(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);
s7_pointer univect_set(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);

/* Functions migrated from src/s7.c */
bool s7i_is_any_vector(s7_pointer p);
bool s7i_is_t_vector(s7_pointer p);
bool s7i_is_typed_vector(s7_pointer p);
bool s7i_is_immutable_vector(s7_pointer p);
s7_pointer s7i_vector_element(s7_pointer p, s7_int i);
void s7i_vector_element_set(s7_pointer p, s7_int i, s7_pointer v);
s7_pointer s7i_vector_getter_ref(s7_scheme *sc, s7_pointer p, s7_int i);
s7_pointer s7i_vector_setter_set(s7_scheme *sc, s7_pointer p, s7_int i, s7_pointer v);
s7_pointer s7i_typed_vector_setter(s7_scheme *sc, s7_pointer p, s7_int i, s7_pointer v);
s7_int s7i_vector_offset(s7_pointer p, s7_int i);
s7_pointer s7i_small_int(s7_int val);
uint8_t s7i_byte_vector_element(s7_pointer p, s7_int i);
void s7i_byte_vector_element_set(s7_pointer p, s7_int i, uint8_t v);
s7_pointer s7i_g_vector_set(s7_scheme *sc, s7_pointer plist);
s7_pointer s7i_set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
s7_pointer s7i_vector_append_2(s7_scheme *sc, s7_pointer v1, s7_pointer v2);
s7_pointer s7i_vector_append_3(s7_scheme *sc, s7_pointer v1, s7_pointer v2, s7_pointer v3);
s7_pointer vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
void check_vector_typer_c_function(s7_scheme *sc, s7_pointer caller, s7_pointer typf);
s7_pointer make_multivector(s7_scheme *sc, s7_pointer vec, s7_pointer lst);
s7_pointer s7i_make_vector_1(s7_scheme *sc, s7_pointer args, s7_pointer caller);
s7_pointer make_float_vector_p_pp(s7_scheme *sc, s7_pointer len, s7_pointer fill);
s7_pointer make_int_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init);
s7_pointer make_byte_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init);
s7_int s7_vector_rank(s7_pointer vec);
#endif /* S7_VECTOR_CORE_H */
