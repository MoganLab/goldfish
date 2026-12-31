#include "s7_internal.h"
#include "s7_vec_api2.h"
#include "s7_vector_core.h"



/* Functions migrated from src/s7.c */
bool s7_is_float_vector(s7_pointer p)   {return(is_float_vector(p));}

bool s7_is_complex_vector(s7_pointer p) {return(is_complex_vector(p));}

bool s7_is_int_vector(s7_pointer p)     {return(is_int_vector(p));}

bool s7_is_byte_vector(s7_pointer p)    {return(is_byte_vector(p));}

s7_pointer s7_make_int_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)     {return(make_any_vector(sc, T_INT_VECTOR, len, dims, dim_info));}

s7_pointer s7_make_byte_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)    {return(make_any_vector(sc, T_BYTE_VECTOR, len, dims, dim_info));}

s7_pointer s7_make_float_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)   {return(make_any_vector(sc, T_FLOAT_VECTOR, len, dims, dim_info));}

s7_pointer s7_make_complex_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info) {return(make_any_vector(sc, T_COMPLEX_VECTOR, len, dims, dim_info));}

s7_pointer s7_make_normal_vector(s7_scheme *sc, s7_int len, s7_int dims, s7_int *dim_info)  {return(make_any_vector(sc, T_VECTOR, len, dims, dim_info));}