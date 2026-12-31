#ifndef S7_VEC_API_H
#define S7_VEC_API_H

s7_double s7_float_vector_set(s7_pointer vec, s7_int index, s7_double value);
s7_double s7_float_vector_ref(s7_pointer vec, s7_int index);
uint8_t s7_byte_vector_set(s7_pointer vec, s7_int index, uint8_t value);
uint8_t s7_byte_vector_ref(s7_pointer vec, s7_int index);
s7_int s7_int_vector_set(s7_pointer vec, s7_int index, s7_int value);
s7_int s7_int_vector_ref(s7_pointer vec, s7_int index);
s7_int s7_vector_length(s7_pointer vec);
bool s7_is_vector(s7_pointer p);
#endif /* S7_VEC_API_H */
