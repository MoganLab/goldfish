#ifndef S7_VEC_API2_H
#define S7_VEC_API2_H

s7_pointer s7_make_normal_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_complex_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_float_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_byte_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
s7_pointer s7_make_int_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info);
bool s7_is_byte_vector(s7_pointer p);
bool s7_is_int_vector(s7_pointer p);
bool s7_is_complex_vector(s7_pointer p);
bool s7_is_float_vector(s7_pointer p);
#endif /* S7_VEC_API2_H */