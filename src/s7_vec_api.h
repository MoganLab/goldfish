#ifndef S7_VEC_API_H
#define S7_VEC_API_H

/* type predicates */
bool s7_is_vector(s7_pointer p);
bool s7_is_float_vector(s7_pointer p);
bool s7_is_complex_vector(s7_pointer p);
bool s7_is_int_vector(s7_pointer p);
bool s7_is_byte_vector(s7_pointer p);

/* length */
s7_int s7_vector_length(s7_pointer vec);

/* constructors */
s7_pointer s7_make_normal_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_complex_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_float_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_byte_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_int_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);

/* element access */
s7_double s7_float_vector_set(s7_pointer vec, s7_int index, s7_double value);
s7_double s7_float_vector_ref(s7_pointer vec, s7_int index);
uint8_t s7_byte_vector_set(s7_pointer vec, s7_int index, uint8_t value);
uint8_t s7_byte_vector_ref(s7_pointer vec, s7_int index);
s7_int s7_int_vector_set(s7_pointer vec, s7_int index, s7_int value);
s7_int s7_int_vector_ref(s7_pointer vec, s7_int index);

#endif /* S7_VEC_API_H */
