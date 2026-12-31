#include "s7_internal.h"
#include "s7_vec_api.h"


/* Functions migrated from src/s7.c */
bool s7_is_vector(s7_pointer p)         {return(is_any_vector(p));}

s7_int s7_vector_length(s7_pointer vec) {return(vector_length(vec));}

s7_int s7_int_vector_ref(s7_pointer vec, s7_int index) {return(int_vector(vec, index));}

s7_int s7_int_vector_set(s7_pointer vec, s7_int index, s7_int value) {int_vector(vec, index) = value; return(value);}

uint8_t s7_byte_vector_ref(s7_pointer vec, s7_int index) {return(byte_vector(vec, index));}

uint8_t s7_byte_vector_set(s7_pointer vec, s7_int index, uint8_t value) {byte_vector(vec, index) = value; return(value);}

s7_double s7_float_vector_ref(s7_pointer vec, s7_int index) {return(float_vector(vec, index));}

s7_double s7_float_vector_set(s7_pointer vec, s7_int index, s7_double value) {float_vector(vec, index) = value; return(value);}
