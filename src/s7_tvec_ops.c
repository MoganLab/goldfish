#include "s7_internal.h"
#include "s7_tvec_ops.h"
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)
s7_pointer univect_ref(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);
s7_pointer vector_method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer wrap_complex(s7_scheme *sc, s7_double rl, s7_double im);
s7_pointer univect_set(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);
s7_pointer vector_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
void add_saved_pointer(s7_scheme *sc, void *p);
char *make_semipermanent_c_string(s7_scheme *sc, const char *str);
block_t *inline_mallocate(s7_scheme *sc, s7_int bytes);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
void remove_from_heap(s7_scheme *sc, s7_pointer x);
s7_pointer semipermanent_list(s7_scheme *sc, s7_int len);

s7_pointer univect_ref(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);
s7_pointer vector_method_or_bust_pp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer typ, int32_t num);
s7_pointer wrap_complex(s7_scheme *sc, s7_double rl, s7_double im);
s7_pointer univect_set(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ);
s7_pointer vector_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
void add_saved_pointer(s7_scheme *sc, void *p);
char *make_semipermanent_c_string(s7_scheme *sc, const char *str);
block_t *inline_mallocate(s7_scheme *sc, s7_int bytes);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
void remove_from_heap(s7_scheme *sc, s7_pointer x);
s7_pointer semipermanent_list(s7_scheme *sc, s7_int len);


/* Functions migrated from src/s7.c */




























s7_pointer s7i_univect_ref_float(s7_scheme *sc, s7_pointer args)
{
  return(univect_ref(sc, args, sc->float_vector_ref_symbol, T_FLOAT_VECTOR));
}

s7_pointer float_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index)
{
  if (!is_float_vector(vec))
    return(vector_method_or_bust_pp(sc, vec, sc->float_vector_ref_symbol, vec, index, sc->type_names[T_FLOAT_VECTOR], 1));
  if (vector_rank(vec) != 1)
    return(univect_ref(sc, set_plist_2(sc, vec, index), sc->float_vector_ref_symbol, T_FLOAT_VECTOR));
  if (!s7_is_integer(index))
    return(vector_method_or_bust_pp(sc, index, sc->float_vector_ref_symbol, vec, index, sc->type_names[T_INTEGER], 2));
  {
    s7_int ind = s7_integer_clamped_if_gmp(sc, index);
    if ((ind < 0) || (ind >= vector_length(vec)))
      out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
    return(make_real(sc, float_vector(vec, ind)));
  }
}

s7_pointer s7i_float_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index) {return(float_vector_ref_p_pp(sc, vec, index));}

static inline s7_int ref_check_index(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  /* according to callgrind, it is faster to split out the bounds check */
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return(index);
}

s7_pointer float_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  if ((!is_float_vector(vec)) || (!is_real(value)) || (vector_rank(vec) > 1) || (index < 0) || (index >= vector_length(vec)))
    return(univect_set(sc, set_plist_3(sc, vec, make_integer(sc, index), value), sc->float_vector_set_symbol, T_FLOAT_VECTOR));
  float_vector(vec, index) = s7_real(value);
  return(value);
}

s7_double float_vector_ref_d_7pi(s7_scheme *sc, s7_pointer vec, s7_int index) {return(float_vector(vec, ref_check_index(sc, vec, index)));}

double float_vector_ref_d_7pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index) {return(float_vector(vec, index));}

s7_pointer float_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index) {return(make_real(sc, float_vector(vec, index)));}

s7_pointer float_vector_ref_p_pi_direct_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index) {return(wrap_real(sc, float_vector(vec, index)));}

s7_double float_vector_ref_d_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  return(float_vector(vec, i2 + (i1 * vector_offset(vec, 0))));
}

s7_double float_vector_ref_d_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i3 < 0) || (i3 >= vector_dimension(vec, 2)))
    out_of_range_error_nr(sc, sc->float_vector_ref_symbol, small_int(4), wrap_integer(sc, i3), (i3 < 0) ? it_is_negative_string : it_is_too_large_string);
  return(float_vector(vec, i3 + (i2 * vector_offset(vec, 1)) + (i1 * vector_offset(vec, 0))));
}

s7_pointer float_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 2) ? sc->fv_ref_2 : ((args == 3) ? sc->fv_ref_3 : func));
}

s7_pointer s7i_univect_set_float(s7_scheme *sc, s7_pointer args)
{
  return(univect_set(sc, args, sc->float_vector_set_symbol, T_FLOAT_VECTOR));
}

s7_pointer float_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 3) ? sc->fv_set_3 : func);
}

s7_double float_vector_set_d_7pid_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_double x) {float_vector(vec, index) = x; return(x);}

static s7_int set_check_index(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return(index);
}

s7_double float_vector_set_d_7pid(s7_scheme *sc, s7_pointer vec, s7_int index, s7_double x) {float_vector(vec, set_check_index(sc, vec, index)) = x; return(x);}

s7_double float_vector_set_d_7piid(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_double x)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  float_vector(vec, i2 + (i1 * vector_offset(vec, 0))) = x;
  return(x);
}

s7_double float_vector_set_d_7piiid(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3, s7_double x)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i3 < 0) || (i3 >= vector_dimension(vec, 2)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, small_int(4), wrap_integer(sc, i3), (i3 < 0) ? it_is_negative_string : it_is_too_large_string);
  float_vector(vec, i3 + (i2 * vector_offset(vec, 1)) + (i1 * vector_offset(vec, 0))) = x;
  return(x);
}

s7_pointer float_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  float_vector(vec, index) = real_to_double(sc, value, "float-vector-set!");
  return(value);
}

s7_pointer float_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer ind, s7_pointer val)
{
  s7_int index;
  if ((!is_float_vector(vec)) || (vector_rank(vec) > 1))
    return(g_vector_set(sc, set_plist_3(sc, vec, ind, val)));
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->float_vector_set_symbol, vec));
  if (!s7_is_integer(ind))
    return(g_vector_set(sc, set_plist_3(sc, vec, ind, val)));
  index = s7_integer_clamped_if_gmp(sc, ind);
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->float_vector_set_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  if (!is_real(val))
    type_error_nr(sc, sc->float_vector_set_symbol, 3, val, sc->type_names[T_REAL]);
  float_vector(vec, index) = (is_t_real(val)) ? real(val) : s7_real(val);
  return(val);
}

s7_pointer s7i_univect_ref_int(s7_scheme *sc, s7_pointer args)
{
  return(univect_ref(sc, args, sc->int_vector_ref_symbol, T_INT_VECTOR));
}

s7_int int_vector_ref_i_pi_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index) {return(int_vector(vec, index));}

s7_pointer int_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index) {return(make_integer(sc, int_vector(vec, index)));}

s7_pointer int_vector_ref_p_pi_direct_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index) {return(wrap_integer(sc, int_vector(vec, index)));}

s7_int int_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return(int_vector(vec, index));
}

s7_int int_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  return(int_vector(vec, i2 + (i1 * vector_offset(vec, 0))));
}

s7_int int_vector_ref_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i3 < 0) || (i3 >= vector_dimension(vec, 2)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, small_int(4), wrap_integer(sc, i3), (i3 < 0) ? it_is_negative_string : it_is_too_large_string);
  return(int_vector(vec, i3 + (i2 * vector_offset(vec, 1)) + (i1 * vector_offset(vec, 0))));
}

s7_pointer int_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index)
{
  s7_int ind;
  if (!is_int_vector(vec))
    return(vector_method_or_bust_pp(sc, vec, sc->int_vector_ref_symbol, vec, index, sc->type_names[T_INT_VECTOR], 1));
  if (vector_rank(vec) != 1)
    return(univect_ref(sc, set_plist_2(sc, vec, index), sc->int_vector_ref_symbol, T_INT_VECTOR));
  if (!s7_is_integer(index))
    return(vector_method_or_bust_pp(sc, index, sc->int_vector_ref_symbol, vec, index, sc->type_names[T_INTEGER], 2));
  ind = s7_integer_clamped_if_gmp(sc, index);
  if ((ind < 0) || (ind >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->int_vector_ref_symbol, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
  return(make_integer(sc, int_vector(vec, ind)));
}

s7_pointer s7i_int_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer index) {return(int_vector_ref_p_pp(sc, vec, index));}

s7_pointer int_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 2) ? sc->iv_ref_2 : ((args == 3) ? sc->iv_ref_3 : func));
}

s7_pointer s7i_univect_set_int(s7_scheme *sc, s7_pointer args)
{
  return(univect_set(sc, args, sc->int_vector_set_symbol, T_INT_VECTOR));
}

s7_int int_vector_set_i_7pii_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_int x) {int_vector(vec, index) = x; return(x);}

s7_pointer int_vector_set_p_pip(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  if ((!is_int_vector(vec)) || (!is_t_integer(value)) || (vector_rank(vec) > 1) || (index < 0) || (index >= vector_length(vec)))
    return(univect_set(sc, set_plist_3(sc, vec, make_integer(sc, index), value), sc->int_vector_set_symbol, T_INT_VECTOR));
  int_vector(vec, index) = integer(value);
  return(value);
}

s7_pointer int_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  int_vector(vec, index) = s7_integer_clamped_if_gmp(sc, value);
  return(value);
}

s7_int int_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int x)
{
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  int_vector(vec, index) = x;
  return(x);
}

s7_int int_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3)
{
  if ((i1 < 0) || (i1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_two, wrap_integer(sc, i1), (i1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((i2 < 0) || (i2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_three, wrap_integer(sc, i2), (i2 < 0) ? it_is_negative_string : it_is_too_large_string);
  int_vector(vec, i2 + (i1 * vector_offset(vec, 0))) = i3;
  return(i3);
}

s7_pointer int_vector_set_p_ppp(s7_scheme *sc, s7_pointer vec, s7_pointer index, s7_pointer value)
{
  if ((is_int_vector(vec)) && (vector_rank(vec) == 1) && (!is_immutable_vector(vec)) &&
      (is_t_integer(index)) && (is_t_integer(value)))
    {
      s7_int i = integer(index);
      if ((i < 0) || (i >= vector_length(vec)))
	out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_two, index, (i < 0) ? it_is_negative_string : it_is_too_large_string);
      int_vector(vec, i) = integer(value);
    }
  else
    {
      if (!is_int_vector(vec))
	return(vector_method_or_bust_ppp(sc, vec, sc->int_vector_set_symbol, vec, index, value, sc->type_names[T_INT_VECTOR], 1));
      if (vector_rank(vec) != 1)
	return(univect_set(sc, set_plist_3(sc, vec, index, value), sc->int_vector_set_symbol, T_INT_VECTOR));
      if (is_immutable_vector(vec))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->int_vector_set_symbol, vec));
      /* (int-vector-set!  #i() `(x 1) (abs x)) in a do loop in a function... */
      if (!s7_is_integer(index))
	return(vector_method_or_bust_ppp(sc, index, sc->int_vector_set_symbol, vec, index, value, sc->type_names[T_INTEGER], 2));
      if (!s7_is_integer(value))
	return(vector_method_or_bust_ppp(sc, value, sc->int_vector_set_symbol, vec, index, value, sc->type_names[T_INTEGER], 3));
      if (S7_DEBUGGING) fprintf(stderr, "fell through %s[%d]\n", __func__, __LINE__);
    }
  return(value);
}

s7_pointer int_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 3) ? sc->iv_set_3 : func);
}

s7_pointer s7i_univect_ref_byte(s7_scheme *sc, s7_pointer args)
{
  return(univect_ref(sc, args, sc->byte_vector_ref_symbol, T_BYTE_VECTOR));
}

s7_int byte_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  if ((index < 0) || (index >= byte_vector_length(vec)))
    out_of_range_error_nr(sc, sc->byte_vector_ref_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return((s7_int)((byte_vector(vec, index))));
}

s7_int byte_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2)
{
  if ((index1 < 0) || (index1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->byte_vector_ref_symbol, int_two, wrap_integer(sc, index1), (index1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((index2 < 0) || (index2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->byte_vector_ref_symbol, int_three, wrap_integer(sc, index2), (index2 < 0) ? it_is_negative_string : it_is_too_large_string);
  return((s7_int)byte_vector(vec, index2 + (index1 * vector_offset(vec, 0))));
}

s7_int byte_vector_ref_i_7pi_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index)    {return(byte_vector(vec, index));}

s7_pointer byte_vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 2) ? sc->bv_ref_2 : ((args == 3) ? sc->bv_ref_3 : func));
}

s7_pointer s7i_univect_set_byte(s7_scheme *sc, s7_pointer args)
{
  return(univect_set(sc, args, sc->byte_vector_set_symbol, T_BYTE_VECTOR));
}

s7_int byte_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int byte)
{
  if (!is_byte_vector(vec))
    type_error_nr(sc, sc->byte_vector_set_symbol, 1, vec, a_byte_vector_string);
  if ((byte < 0) || (byte > 255))
    type_error_nr(sc, sc->byte_vector_set_symbol, 3, wrap_integer(sc, byte), an_unsigned_byte_string);
  if ((index < 0) || (index >= byte_vector_length(vec)))
    out_of_range_error_nr(sc, sc->byte_vector_set_symbol, int_two, wrap_integer(sc, index), (index < 0) ? it_is_negative_string : it_is_too_large_string);
  byte_vector(vec, index) = (uint8_t)byte;
  return(byte);
}

s7_int byte_vector_set_i_7pii_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_int byte)
{
  byte_vector(vec, index) = (uint8_t)byte;
  return(byte);
}

s7_int byte_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2, s7_int byte)
{
  if ((byte < 0) || (byte > 255))
    type_error_nr(sc, sc->byte_vector_set_symbol, 4, wrap_integer(sc, byte), an_unsigned_byte_string);
  if ((index1 < 0) || (index1 >= vector_dimension(vec, 0)))
    out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_two, wrap_integer(sc, index1), (index1 < 0) ? it_is_negative_string : it_is_too_large_string);
  if ((index2 < 0) || (index2 >= vector_dimension(vec, 1)))
    out_of_range_error_nr(sc, sc->int_vector_set_symbol, int_three, wrap_integer(sc, index2), (index2 < 0) ? it_is_negative_string : it_is_too_large_string);
  byte_vector(vec, index2 + (index1 * vector_offset(vec, 0))) = byte;
  return(byte);
}

s7_pointer byte_vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 3) ? sc->bv_set_3 : func);
}

bool c_function_is_ok(s7_scheme *sc, s7_pointer x)
{
  s7_pointer func = lookup_unexamined(sc, car(x)); /* lookup_global is usually slower (faster in Snd) */
  if ((func == opt1_cfunc(x)) ||
      ((func) && (is_any_c_function(func)) && (c_function_class(func) == c_function_class(opt1_cfunc(x))) && (set_opt1_cfunc(x, func))))
    return(true);
  sc->last_function = func;
  return(false);
}

bool cl_function_is_ok(s7_scheme *sc, s7_pointer x)
{
  sc->last_function = lookup_unexamined(sc, car(x));
  return(sc->last_function == opt1_cfunc(x));
}

bool arglist_has_rest(s7_scheme *sc, s7_pointer args)
{
  s7_pointer p;
  for (p = args; is_pair(p); p = cdr(p))
    if (car(p) == sc->rest_keyword)
      return(true);
  return(!is_null(p));
}

bool s7_is_function(s7_pointer p) {return(is_c_function(p));}

static s7_pointer fallback_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr) {return(func);}

void s7_function_set_class(s7_scheme *sc, s7_pointer func, s7_pointer base_f)
{
  c_function_class(func) = c_function_class(base_f);
  c_function_set_base(func, base_f);
}

static c_proc_t *alloc_semipermanent_function(s7_scheme *sc)
{
  #define ALLOC_FUNCTION_SIZE 256
  if (sc->alloc_function_k == ALLOC_FUNCTION_SIZE)
    {
      sc->alloc_function_cells = (c_proc_t *)Malloc(ALLOC_FUNCTION_SIZE * sizeof(c_proc_t));
      add_saved_pointer(sc, sc->alloc_function_cells);
      sc->alloc_function_k = 0;
    }
#if S7_DEBUGGING
  sc->c_functions_allocated++;  /* this probably is the same as sc->f_class (c_function_class) */
#endif
  return(&(sc->alloc_function_cells[sc->alloc_function_k++]));
}

static s7_pointer make_c_function(s7_scheme *sc, const char *name, s7_function f, s7_int req, s7_int opt, bool rst, const char *doc) /* called only in s7_make_function */
{
  const s7_pointer func = (s7_pointer)alloc_pointer(sc);
  set_full_type(func, ((req == 0) && (rst)) ? T_C_RST_NO_REQ_FUNCTION : T_C_FUNCTION);

  c_function_data(func) = alloc_semipermanent_function(sc);
  c_function_call(func) = f;               /* f is T_App but needs cast */
  c_function_set_base(func, func);
  c_function_set_setter(func, sc->F);
  if (name)
    {
      c_function_name(func) = name;        /* (procedure-name proc) => (format #f "~A" proc) */
      c_function_name_length(func) = safe_strlen(name);
      c_function_set_symbol(func, make_symbol(sc, name, c_function_name_length(func))); /* T_C_FUNCTION_STAR may set later to args */
    }
  else
    {
      c_function_name(func) = NULL;
      c_function_name_length(func) = 0;
      c_function_set_symbol(func, sc->anon_symbol);
    }
  c_function_documentation(func) = (doc) ? make_semipermanent_c_string(sc, doc) : NULL;
  c_function_set_signature(func, sc->F);
  c_function_min_args(func) = req;
  c_function_optional_args(func) = opt;    /* T_C_FUNCTION_STAR type may be set later, so T_Fst not usable here */
  c_function_max_args(func) = (rst) ? MAX_ARITY : req + opt;
  c_function_class(func) = ++sc->f_class;
  c_function_chooser(func) = fallback_chooser;
  c_function_opt_data(func) = NULL;
  c_function_marker(func) = NULL;
  c_function_set_let(func, sc->rootlet);
  /* this is not the same as the let in (let (...) (lambda ...)) and can't be used that way.  The first problem is that in "f" (the s7_function above),
   *   there is no way to tell which "func" (the current c_function object) caused it to be invoked.  The call is of the form (c_function_call(func))(sc, ...).
   *   Since this usage is very unusual, I don't want to glom up every c_function call with a wrapper that sets/restores the c_function_let.
   *   The next is that it's easy to call s7_eval_c_string(sc, "(let (...) (lambda ...))" creating a real closure where the let is handled throughout s7.
   *   The third is that if you're using this style to create generators, use a c-object or iterator to hold the state; the "func" currently is allocated
   *   in semipermanent memory (see below), so (as throughout c_functions), the assumption is that these are not garbage collected.  c_function_let is
   *   for *function* (find_let) primarily.  Maybe if let is not rootlet (see below), pass heap memory?  But then we need to free the function data.
   *   Also if the let is local, it needs to be GC protected by the caller.
   */
  return(func);
}

s7_pointer s7_make_function(s7_scheme *sc, const char *name, s7_function f,
			    s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  s7_pointer func = make_c_function(sc, name, f, required_args, optional_args, rest_arg, doc);
  unheap(func);
  return(func);
}

s7_pointer s7_make_safe_function(s7_scheme *sc, const char *name, s7_function f,
				 s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  s7_pointer func = s7_make_function(sc, name, f, required_args, optional_args, rest_arg, doc);
  set_type_bit(func, T_SAFE_PROCEDURE);
  return(func);
}

s7_pointer s7_make_typed_function(s7_scheme *sc, const char *name, s7_function f,
				  s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc, s7_pointer signature)
{
  s7_pointer func = s7_make_function(sc, name, f, required_args, optional_args, rest_arg, doc);
  set_type_bit(func, T_SAFE_PROCEDURE);
  if (signature) c_function_set_signature(func, signature);
  return(func);
}

s7_pointer s7_make_typed_function_with_environment(s7_scheme *sc, const char *name, s7_function f,
						   s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc,
						   s7_pointer signature, s7_pointer let)
{
  s7_pointer func = s7_make_typed_function(sc, name, f, required_args, optional_args, rest_arg, doc, signature);
  c_function_set_let(func, let);
  return(func);
}

bool s7_is_procedure(s7_pointer obj) {return(is_procedure(obj));}

s7_pointer s7_closure_body(s7_scheme *sc, s7_pointer clo) {return((has_closure_let(clo)) ? closure_body(clo) : sc->nil);}

s7_pointer s7_closure_let(s7_scheme *sc, s7_pointer clo)  {return((has_closure_let(clo)) ? closure_let(clo)  : sc->rootlet);}

s7_pointer s7_closure_args(s7_scheme *sc, s7_pointer clo) {return((has_closure_let(clo)) ? closure_pars(clo) : sc->nil);}

s7_pointer s7_lambda_body(s7_scheme *sc, s7_pointer clo)  {return((has_closure_let(clo)) ? closure_body(clo) : sc->nil);}

s7_pointer s7_lambda_let(s7_scheme *sc, s7_pointer clo)   {return((has_closure_let(clo)) ? closure_let(clo)  : sc->rootlet);}

s7_pointer s7_lambda_parameters(s7_scheme *sc, s7_pointer clo) {return((has_closure_let(clo)) ? closure_pars(clo) : sc->nil);}

s7_pointer g_procedure_arglist(s7_scheme *sc, s7_pointer args)
{
  s7_pointer func = car(args);
  if (has_closure_let(func)) return(s7_copy(sc, set_plist_1(sc, closure_pars(func))));  /* closure_pars can be a symbol: (define (f1 . a) a) */
  if_method_exists_return_value(sc, func, sc->procedure_arglist_symbol, set_plist_1(sc, func));
  error_nr(sc, sc->wrong_type_arg_symbol,
	   set_elist_2(sc, wrap_string(sc, "procedure-arglist argument, ~S, is not a scheme function", 56), func));
  return(sc->nil); /* never hit */
}

s7_pointer procedure_type_to_symbol(s7_scheme *sc, int32_t type)
{
  switch (type)
    {
    case T_CLOSURE:      return(sc->lambda_symbol);
    case T_CLOSURE_STAR: return(sc->lambda_star_symbol);
    case T_MACRO:        return(sc->macro_symbol);
    case T_MACRO_STAR:   return(sc->macro_star_symbol);
    case T_BACRO:        return(sc->bacro_symbol);
    case T_BACRO_STAR:   return(sc->bacro_star_symbol);
    default: if (S7_DEBUGGING) fprintf(stderr, "%s[%d] wants %d symbol\n", __func__, __LINE__, type); /* break; ? */
    }
  return(sc->lambda_symbol);
}

s7_pointer g_procedure_source(s7_scheme *sc, s7_pointer args)
{
  /* make it look like a scheme-level lambda */
  s7_pointer func = car(args);

  if ((is_symbol(func)) && ((func = s7_symbol_value(sc, func)) == sc->undefined))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, wrap_string(sc, "procedure-source arg, '~S, is unbound", 37), func));
  if ((is_c_function(func)) || (is_c_macro(func)))
    return(sc->nil);

  if_method_exists_return_value(sc, func, sc->procedure_source_symbol, set_plist_1(sc, func));
  if (has_closure_let(func))
    {
      s7_pointer body = closure_body(func);
      /* perhaps if this function has been removed from the heap, it would be better to use copy_body (as in s7_copy)? */
      if (is_safe_closure_body(body))
	clear_safe_closure_body(body);
      return(append_in_place(sc, list_2(sc, procedure_type_to_symbol(sc, type(func)), closure_pars(func)), body));
    }
  if (!is_procedure(func))
    sole_arg_wrong_type_error_nr(sc, sc->procedure_source_symbol, func, a_procedure_or_a_macro_string);
  return(sc->nil);
  /* perhaps include file/line? perhaps some way to return comments in code -- source code as string exactly as in file? */
}

static s7_pointer let_to_function(s7_scheme *sc, s7_pointer let)
{
  if ((!let) || (let == sc->rootlet) || (!is_let(let)))
    return(sc->F);
  if (!((is_funclet(let)) || (is_maclet(let))))
    return(sc->F);
  if ((has_let_file(let)) &&
      (let_file(let) <= (s7_int)sc->file_names_top) &&
      (let_line(let) > 0))
    return(list_3(sc, funclet_function(let), sc->file_names[let_file(let)], make_integer(sc, let_line(let))));
  return(funclet_function(let));
}

s7_pointer g_function(s7_scheme *sc, s7_pointer args) /* does the env parameter make any sense? */
{

  s7_pointer let, sym = NULL;
  if (is_null(args))                /* (*function*) is akin to __func__ in C */
    {
      for (let = sc->curlet; let; let = let_outlet(let))
	if ((is_funclet(let)) || (is_maclet(let)))
	  break;
      return(let_to_function(sc, let));
    }
  let = car(args);
  if (!is_let(let))
    {
      s7_pointer new_let = find_let(sc, let); /* ?? not sure this makes sense */
      if (!is_let(new_let))
	find_let_error_nr(sc, sc->_function__symbol, let, new_let, 1, args);
      let = new_let;
    }
  if (is_pair(cdr(args)))
    {
      sym = cadr(args);
      if (!is_symbol(sym))
	wrong_type_error_nr(sc, sc->_function__symbol, 2, sym, sc->type_names[T_SYMBOL]);
    }
  if (let == sc->rootlet)
    return(sc->F);
  if (!((is_funclet(let)) || (is_maclet(let))))
    let = let_outlet(let);
  if (is_null(cdr(args)))
    return(let_to_function(sc, let));
  if ((let == sc->rootlet) || (!is_let(let)))
    return(sc->F);
  if (!((is_funclet(let)) || (is_maclet(let))))
    return(sc->F);

  if (is_keyword(sym))
    sym = keyword_symbol(sym);
  {
    s7_pointer fname = funclet_function(let);
    s7_pointer fval = s7_symbol_local_value(sc, fname, let);

    if (sym == sc->name_symbol) return(fname);
    if (sym == sc->signature_symbol) return(s7_signature(sc, fval));
    if (sym == sc->arity_symbol) return(s7_arity(sc, fval));
    if (sym == sc->documentation_symbol) return(s7_make_string(sc, s7_documentation(sc, fval)));
    if (sym == sc->value_symbol) return(fval);
    if ((sym == sc->line_symbol) && (has_let_file(let))) return(make_integer(sc, let_line(let)));
    if ((sym == sc->file_symbol) && (has_let_file(let))) return(sc->file_names[let_file(let)]);
    if (sym == make_symbol(sc, "funclet", 7)) return(let);
    if (sym == make_symbol(sc, "source", 6)) return(g_procedure_source(sc, set_plist_1(sc, fval)));
    if ((sym == make_symbol(sc, "arglist", 7)) && ((is_any_closure(fval)) || (is_any_macro(fval)))) return(closure_pars(fval));
  }
  return(sc->F);
}

s7_pointer s7_funclet(s7_scheme *sc, s7_pointer func) {return((has_closure_let(func)) ? closure_let(func) : sc->rootlet);} /* c_function_let(func)?? */

s7_pointer s7_define_function(s7_scheme *sc, const char *name, s7_function fnc,
			      s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  s7_pointer func = s7_make_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  s7_define(sc, sc->rootlet, sym, func);
  return(sym);
}

s7_pointer s7_define_safe_function(s7_scheme *sc, const char *name, s7_function fnc,
				   s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  /* returns (string->symbol name), not the c_proc_t func */
  s7_pointer func = s7_make_safe_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  s7_define(sc, sc->rootlet, sym, func);
  return(sym);
}



s7_pointer s7_define_unsafe_typed_function(s7_scheme *sc, const char *name, s7_function fnc,
					   s7_int required_args, s7_int optional_args, bool rest_arg,
					   const char *doc, s7_pointer signature)
{
  /* returns (string->symbol name), not the c_proc_t func */
  s7_pointer func = s7_make_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  if (signature) c_function_set_signature(func, signature);
  s7_define(sc, sc->rootlet, sym, func);
  return(sym);
}

s7_pointer s7_define_semisafe_typed_function(s7_scheme *sc, const char *name, s7_function fnc,
					     s7_int required_args, s7_int optional_args, bool rest_arg,
					     const char *doc, s7_pointer signature)
{
  s7_pointer func = s7_make_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  if (signature) c_function_set_signature(func, signature);
  set_is_semisafe(func);
  s7_define(sc, sc->rootlet, sym, func);
  return(sym);
}












