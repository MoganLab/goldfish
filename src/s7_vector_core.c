/* s7_vector_core.c - vector core functions

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include "s7_vector_core.h"
s7_double s7i_complex_vector_real(s7_pointer vec, s7_int index);
s7_double s7i_complex_vector_imag(s7_pointer vec, s7_int index);
s7_complex s7_to_c_complex(s7_pointer z);
s7_pointer s7i_vc_complex_at(s7_scheme *sc, s7_pointer vect, s7_int i);
void s7i_vc_check_list_validity(s7_scheme *sc, const char *caller, s7_pointer lst);
s7_pointer s7i_vc_copy_proper_list(s7_scheme *sc, s7_pointer lst);
s7_int proper_list_length(s7_pointer a);
s7_pointer s7i_vc_implicit_index(s7_scheme *sc, s7_pointer obj, s7_pointer indices);
s7_pointer s7i_vc_implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices);
#include <complex.h>
void mark_vector_1(s7_pointer vect, s7_int top);
void s7i_vc_local_memset(void *s, uint8_t val, size_t n);
const char *s7i_vc_make_type_name(s7_scheme *sc, const char *name, int32_t art);
#define NOT_FILLED false
s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
void s7i_vc_local_memset(void *s, uint8_t val, size_t n);

#define NOT_FILLED false
s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
void s7i_vc_local_memset(void *s, uint8_t val, size_t n);

#define MULTIVECTOR_NOT_ENOUGH_ELEMENTS -2
#define MULTIVECTOR_TOO_MANY_ELEMENTS -1
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
bool is_byte(s7_pointer x);
s7_pointer vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
void sole_arg_out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr);

#define MULTIVECTOR_NOT_ENOUGH_ELEMENTS -2
#define MULTIVECTOR_TOO_MANY_ELEMENTS -1
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
bool is_byte(s7_pointer x);
s7_pointer vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
void sole_arg_out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr);

void s7i_vc_local_memset(void *s, uint8_t val, size_t n);
bool s7i_vc_is_byte(s7_pointer x);
s7_pointer s7i_vc_vector_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t num);
s7_pointer s7i_vc_start_and_end(s7_scheme *sc, s7_pointer caller, s7_pointer args, int32_t position, s7_pointer index_args, s7_int *start, s7_int *end);
void s7i_vc_check_free_heap_size(s7_scheme *sc, s7_int size);
void s7i_vc_wrong_num_args(s7_scheme *sc, const char *msg, s7_int len, s7_pointer args);
const char *s7i_vc_make_type_name(s7_scheme *sc, const char *name, int32_t art);
#ifndef s7_integer_clamped_if_gmp
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#endif
void add_to_gc_list(s7_scheme *sc, gc_list_t *gp, s7_pointer p);
#define add_multivector(sc, p) add_to_gc_list(sc, sc->multivectors, p)
#define add_vector(sc, p) add_to_gc_list(sc, sc->vectors, p)
#define mallocate_vector(Sc, Len) ((Len) > 0) ? s7i_mallocate(Sc, Len) : mallocate_empty_block(Sc)
block_t *mallocate_empty_block(s7_scheme *sc);
block_t *s7i_mallocate(s7_scheme *sc, s7_int size);
s7_pointer s7i_wrap_string(s7_scheme *sc, const char *str, s7_int len);
s7_pointer s7i_wrap_integer(s7_scheme *sc, s7_int n);
no_return void out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg_n, s7_pointer arg, s7_pointer descr);
void s7i_vec_update_mark_function(bool is_tv, int32_t typ);
extern s7_pointer it_is_negative_string, it_is_too_large_string;
#ifndef FILLED
#define FILLED true
#endif
s7_pointer t_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer float_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer complex_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer int_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);
s7_pointer byte_vector_getter(s7_scheme *sc, s7_pointer vec, s7_int loc);



s7_pointer t_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val)
{
  vector_element(vec, loc) = val;
  return(val);
}

s7_pointer typed_vector_typer_symbol(s7_scheme *sc, s7_pointer vec)
{
  s7_pointer typer_name, typer = typed_vector_typer(vec);
  if (is_c_function(typer))
    return(c_function_symbol(typer));
  typer_name = find_typer(sc, typer);
  return((is_symbol(typer_name)) ? typer_name : sc->anon_symbol);
}

const char *typed_vector_typer_name(s7_scheme *sc, s7_pointer vec)
{
  s7_pointer typer = typed_vector_typer(vec);
  return((is_c_function(typer)) ? c_function_name(typer) : symbol_name(typed_vector_typer_symbol(sc, vec)));
}

void port_write_vector_typer(s7_scheme *sc, s7_pointer vect, s7_pointer port)
{
  const char *setter = s7i_vc_make_type_name(sc, typed_vector_typer_name(sc, vect), no_article);
  port_write_string(port)(sc, setter, safe_strlen(setter), port);
}

no_return void typed_vector_type_error_nr(s7_scheme *sc, s7_pointer vec, s7_pointer val)
{
  const char *descr = typed_vector_typer_name(sc, vec);
  error_nr(sc, sc->type_error_symbol,
	   set_elist_3(sc, s7i_wrap_string(sc, "vector-set! new value ~$ is rejected by the vector's vector-typer, ~A", 69),
		       val, s7i_wrap_string(sc, descr, safe_strlen(descr))));
}

s7_pointer typed_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val) /* tstr faster without inline, but tbig slower */
{
  if ((sc->safety >= no_safety) && /* only use of safety == -1 */
      (typed_vector_typer_call(sc, vec, set_plist_1(sc, val)) == sc->F))
    typed_vector_type_error_nr(sc, vec, val);
  vector_element(vec, loc) = val;
  return(val);
}

s7_pointer int_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val)
{
  if (s7_is_integer(val))
    int_vector(vec, loc) = s7_integer_clamped_if_gmp(sc, val);
  else type_error_nr(sc, sc->int_vector_set_symbol, 3, val, sc->type_names[T_INTEGER]);
  return(val);
}

s7_pointer float_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val)
{
  float_vector(vec, loc) = real_to_double(sc, val, "float-vector-set!");
  return(val);
}

s7_pointer complex_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val)
{
  complex_vector(vec, loc) = s7i_to_c_complex(val);
  return(val);
}

s7_pointer byte_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val)
{
  s7_int byte;
  if (!s7_is_integer(val))
    type_error_nr(sc, sc->byte_vector_set_symbol, 3, val, sc->type_names[T_INTEGER]);
  byte = s7_integer_clamped_if_gmp(sc, val);
  if ((byte < 0) || (byte >= 256))
    type_error_nr(sc, sc->byte_vector_set_symbol, 3, val, s7i_wrap_string(sc, "a byte", 6));
  byte_vector(vec, loc) = (uint8_t)byte;
  return(val);
}

block_t *mallocate_empty_block(s7_scheme *sc)
{
  block_t *b = mallocate_block(sc);
#if S7_DEBUGGING
  sc->blocks_mallocated[BLOCK_LIST]++;
#endif
  block_data(b) = NULL;
  block_info(b) = NULL;
  return(b);
}

extern s7_pointer make_simple_vector(s7_scheme *sc, s7_int len) /* len >= 0 and < max */
{
  s7_pointer vect;
  block_t *b = mallocate_vector(sc, len * sizeof(s7_pointer));
  new_cell(sc, vect, T_VECTOR | T_SAFE_PROCEDURE);
  vector_length(vect) = len;
  vector_block(vect) = b;
  vector_elements(vect) = (s7_pointer *)block_data(b);
  vector_set_dimension_info(vect, NULL);
  vector_getter(vect) = t_vector_getter;
  vector_setter(vect) = t_vector_setter;
  add_vector(sc, vect);
  return(vect);
}

s7_pointer make_simple_float_vector(s7_scheme *sc, s7_int len) /* len >= 0 and < max */
{
  s7_pointer vect;
  block_t *b = mallocate_vector(sc, len * sizeof(s7_double));
  new_cell(sc, vect, T_FLOAT_VECTOR | T_SAFE_PROCEDURE);
  vector_length(vect) = len;
  vector_block(vect) = b;
  float_vector_floats(vect) = (s7_double *)block_data(b);
  vector_set_dimension_info(vect, NULL);
  vector_getter(vect) = float_vector_getter;
  vector_setter(vect) = float_vector_setter;
  add_vector(sc, vect);
  return(vect);
}

s7_pointer make_simple_complex_vector(s7_scheme *sc, s7_int len) /* len >= 0 and < max */
{
  s7_pointer vect;
  block_t *b = mallocate_vector(sc, len * sizeof(s7_complex));
  new_cell(sc, vect, T_COMPLEX_VECTOR | T_SAFE_PROCEDURE);
  vector_length(vect) = len;
  vector_block(vect) = b;
  complex_vector_complexes(vect) = (s7_complex *)block_data(b);
  vector_set_dimension_info(vect, NULL);
  vector_getter(vect) = complex_vector_getter;
  vector_setter(vect) = complex_vector_setter;
  add_vector(sc, vect);
  return(vect);
}

s7_pointer make_simple_int_vector(s7_scheme *sc, s7_int len) /* len >= 0 and < max */
{
  s7_pointer vect;
  block_t *b = mallocate_vector(sc, len * sizeof(s7_int));
  new_cell(sc, vect, T_INT_VECTOR | T_SAFE_PROCEDURE);
  vector_length(vect) = len;
  vector_block(vect) = b;
  int_vector_ints(vect) = (s7_int *)block_data(b);
  vector_set_dimension_info(vect, NULL);
  vector_getter(vect) = int_vector_getter;
  vector_setter(vect) = int_vector_setter;
  add_vector(sc, vect);
  return(vect);
}

s7_pointer make_simple_byte_vector(s7_scheme *sc, s7_int len)
{
  s7_pointer vect;
  block_t *b = mallocate_vector(sc, len); /* not inline_mallocate because we need to set block_data to NULL if len==0 */
  new_cell(sc, vect, T_BYTE_VECTOR | T_SAFE_PROCEDURE);
  vector_block(vect) = b;
  byte_vector_bytes(vect) = (uint8_t *)block_data(b);
  vector_length(vect) = len;
  vector_set_dimension_info(vect, NULL);
  vector_getter(vect) = byte_vector_getter;
  vector_setter(vect) = byte_vector_setter;
  add_vector(sc, vect);
  return(vect);
}

Vectorized void t_vector_fill(s7_pointer vec, s7_pointer obj)
{
  s7_pointer *orig = vector_elements(vec);
  s7_int len = vector_length(vec), i, left;
  if (len == 0) return;
  /* splitting out this part made no difference in speed; type check of obj is handled elsewhere */
  left = len - 8;
  i = 0;
  while (i <= left)
    LOOP_8(orig[i++] = obj);
  for (; i < len; i++)
    orig[i] = obj;
}

s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ)
{
  s7_pointer vect;

  if (len < 0)
    out_of_range_error_nr(sc, sc->make_vector_symbol, int_one, s7i_wrap_integer(sc, len), it_is_negative_string);
  if (len > sc->max_vector_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, s7i_wrap_string(sc, "make-vector length argument ~D is greater than (*s7* 'max-vector-length), ~D", 76),
			 s7i_wrap_integer(sc, len), s7i_wrap_integer(sc, sc->max_vector_length)));

  /* this has to follow the error checks! (else garbage in free_heap temps portion confuses GC when "vector" is finalized) */
  new_cell(sc, vect, typ | T_SAFE_PROCEDURE);
  vector_length(vect) = len;
  if (len == 0)
    {
      vector_block(vect) = mallocate_empty_block(sc);
      any_vector_elements(vect) = NULL;
      if (typ == T_VECTOR) set_has_simple_elements(vect);
    }
  else
    if (typ == T_VECTOR)
      {
	block_t *b = s7i_mallocate(sc, len * sizeof(s7_pointer));
	vector_block(vect) = b;
	vector_elements(vect) = (s7_pointer *)block_data(b);
	vector_getter(vect) = t_vector_getter;
	vector_setter(vect) = t_vector_setter;
	if (filled) t_vector_fill(vect, sc->nil);
      }
    else
      if (typ == T_FLOAT_VECTOR)
	{
	  block_t *b = s7i_mallocate(sc, len * sizeof(s7_double));
	  vector_block(vect) = b;
	  float_vector_floats(vect) = (s7_double *)block_data(b);
	  if (filled)
	    {
	      if (STEP_8(len))
		memclr64((void *)float_vector_floats(vect), len * sizeof(s7_double));
	      else memclr((void *)float_vector_floats(vect), len * sizeof(s7_double));
	    }
	  vector_getter(vect) = float_vector_getter;
	  vector_setter(vect) = float_vector_setter;
	}
      else
	if (typ == T_INT_VECTOR)
	  {
	    block_t *b = s7i_mallocate(sc, len * sizeof(s7_int));
	    vector_block(vect) = b;
	    int_vector_ints(vect) = (s7_int *)block_data(b);
	    if (filled)
	      {
		if (STEP_8(len))
		  memclr64((void *)int_vector_ints(vect), len * sizeof(s7_int));
		else memclr((void *)int_vector_ints(vect), len * sizeof(s7_int));
	      }
	    vector_getter(vect) = int_vector_getter;
	    vector_setter(vect) = int_vector_setter;
	  }
	else
	  if (typ == T_COMPLEX_VECTOR)
	    {
	      block_t *b = s7i_mallocate(sc, len * sizeof(s7_complex));
	      vector_block(vect) = b;
	      complex_vector_complexes(vect) = (s7_complex *)block_data(b);
	      if (filled)
		{
		  if (STEP_8(len))
		    memclr64((void *)complex_vector_complexes(vect), len * sizeof(s7_complex));
		  else memclr((void *)complex_vector_complexes(vect), len * sizeof(s7_complex));
		}
	      vector_getter(vect) = complex_vector_getter;
	      vector_setter(vect) = complex_vector_setter;
	    }
	  else /* byte-vector */
	    {
	      block_t *b = s7i_mallocate(sc, len);
	      vector_block(vect) = b;
	      byte_vector_bytes(vect) = (uint8_t *)block_data(b);
	      vector_getter(vect) = byte_vector_getter;
	      vector_setter(vect) = byte_vector_setter;
	      if (filled)
		{
		  if (STEP_64(len))
		    memclr64((void *)(byte_vector_bytes(vect)), len);
		  else memclr((void *)(byte_vector_bytes(vect)), len);
		}}
  vector_set_dimension_info(vect, NULL);
  return(vect);
}

s7_pointer s7_make_vector(s7_scheme *sc, s7_int len)
{
  s7_pointer vec = make_vector_1(sc, len, FILLED, T_VECTOR);
  add_vector(sc, vec);
  return(vec);
}

s7_pointer s7_make_and_fill_vector(s7_scheme *sc, s7_int len, s7_pointer fill)
{
  s7_pointer vect = make_simple_vector(sc, len);
  t_vector_fill(vect, fill);
  return(vect);
}

vdims_t *make_wrap_only(s7_scheme *sc) /* this makes sc->wrap_only */
{
  vdims_t *vd = (vdims_t *)mallocate_block(sc);
#if S7_DEBUGGING
  sc->blocks_mallocated[BLOCK_LIST]++;
#endif
  vdims_original(vd) = sc->F;
  vector_elements_should_be_freed(vd) = false;
  vdims_rank(vd) = 1;
  vdims_dims(vd) = NULL;
  vdims_offsets(vd) = NULL;
  return(vd);
}

vdims_t *make_vdims(s7_scheme *sc, bool elements_should_be_freed, s7_int dims, const s7_int *dim_info)
{
  vdims_t *vd;
  if ((dims == 1) && (!elements_should_be_freed))
    return(sc->wrap_only);
  if (dims > 1)
    {
      vd = (vdims_t *)s7i_mallocate(sc, dims * 2 * sizeof(s7_int));
      vdims_original(vd) = sc->F;
      vector_elements_should_be_freed(vd) = elements_should_be_freed;
      vdims_rank(vd) = dims;
      vdims_offsets(vd) = (s7_int *)(vdims_dims(vd) + dims);
      for (s7_int i = 0; i < dims; i++)
	vdims_dims(vd)[i] = dim_info[i];
      for (s7_int i = dims - 1, offset = 1; i >= 0; i--)
	{
	  vdims_offsets(vd)[i] = offset;
	  offset *= vdims_dims(vd)[i];
	}
      return(vd);
    }
  vd = (vdims_t *)mallocate_block(sc);
#if S7_DEBUGGING
  sc->blocks_mallocated[BLOCK_LIST]++;
#endif
  vdims_original(vd) = sc->F;
  vector_elements_should_be_freed(vd) = elements_should_be_freed;
  vdims_rank(vd) = 1;
  vdims_dims(vd) = NULL;
  vdims_offsets(vd) = NULL;
  return(vd);
}

s7_pointer make_any_vector(s7_scheme *sc, int32_t type, s7_int len, s7_int dims, const s7_int *dim_info)
{
  const s7_pointer vect = make_vector_1(sc, len, FILLED, type);
  if (dim_info)
    {
      vector_set_dimension_info(vect, make_vdims(sc, false, dims, dim_info));
      add_multivector(sc, vect);
    }
  else add_vector(sc, vect);
  return(vect);
}

s7_pointer s7_make_int_vector_wrapper(s7_scheme *sc, s7_int len, s7_int *data, s7_int dims, s7_int *dim_info, bool free_data)
{
  /* this wraps up a C-allocated/freed int64_t array as an s7 int-vector */
  s7_pointer vect;
  block_t *b = mallocate_empty_block(sc);
  new_cell(sc, vect, T_INT_VECTOR | T_SAFE_PROCEDURE);
  vector_block(vect) = b;
  int_vector_ints(vect) = data;
  vector_getter(vect) = int_vector_getter;
  vector_setter(vect) = int_vector_setter;
  vector_length(vect) = len;
  if (!dim_info)
    {
      s7_int di[1];
      di[0] = len;
      vector_set_dimension_info(vect, make_vdims(sc, free_data, 1, di));
    }
  else vector_set_dimension_info(vect, make_vdims(sc, free_data, dims, dim_info));
  add_multivector(sc, vect);
  return(vect);
}

s7_pointer s7_make_float_vector_wrapper(s7_scheme *sc, s7_int len, s7_double *data, s7_int dims, s7_int *dim_info, bool free_data)
{
  /* this wraps up a C-allocated/freed double array as an s7 float-vector */
  s7_pointer vect;
  block_t *b = mallocate_empty_block(sc);
  new_cell(sc, vect, T_FLOAT_VECTOR | T_SAFE_PROCEDURE);
  vector_block(vect) = b;
  float_vector_floats(vect) = data;
  vector_getter(vect) = float_vector_getter;
  vector_setter(vect) = float_vector_setter;
  vector_length(vect) = len;
  if (!dim_info)
    {
      s7_int di[1];
      di[0] = len;
      vector_set_dimension_info(vect, make_vdims(sc, free_data, 1, di));
    }
  else vector_set_dimension_info(vect, make_vdims(sc, free_data, dims, dim_info));
  add_multivector(sc, vect);
  return(vect);
}

s7_pointer s7_make_complex_vector_wrapper(s7_scheme *sc, s7_int len, s7_complex *data, s7_int dims, s7_int *dim_info, bool free_data)
{
  /* this wraps up a C-allocated/freed complex array as an s7 complex-vector */
  s7_pointer vect;
  block_t *b = mallocate_empty_block(sc);
  new_cell(sc, vect, T_COMPLEX_VECTOR | T_SAFE_PROCEDURE);
  vector_block(vect) = b;
  complex_vector_complexes(vect) = data;
  vector_getter(vect) = complex_vector_getter;
  vector_setter(vect) = complex_vector_setter;
  vector_length(vect) = len;
  if (!dim_info)
    {
      s7_int di[1];
      di[0] = len;
      vector_set_dimension_info(vect, make_vdims(sc, free_data, 1, di));
    }
  else vector_set_dimension_info(vect, make_vdims(sc, free_data, dims, dim_info));
  add_multivector(sc, vect);
  return(vect);
}

Vectorized void float_vector_fill(s7_pointer vec, s7_double x)
{
  const s7_int len = vector_length(vec);
  if (len == 0) return;
  if (x == 0.0)
    {
      if (STEP_8(len))
	memclr64((void *)float_vector_floats(vec), len * sizeof(s7_double));
      else memclr((void *)float_vector_floats(vec), len * sizeof(s7_double));
    }
  else
    {
      s7_int i = 0, left = len - 8;
      s7_double *orig = float_vector_floats(vec);
      while (i <= left)
	LOOP_8(orig[i++] = x);
      for (; i < len; i++)
	orig[i] = x;
    }
}

Vectorized void int_vector_fill(s7_pointer vec, s7_int k)
{
  const s7_int len = vector_length(vec);
  if (len == 0) return;
  if (k == 0)
    {
      if (STEP_8(len))
	memclr64((void *)int_vector_ints(vec), len * sizeof(s7_int));
      else memclr((void *)int_vector_ints(vec), len * sizeof(s7_int));
    }
  else
    {
      s7_int i = 0, left = len - 8;
      s7_int *orig = int_vector_ints(vec);
      while (i <= left)
	LOOP_8(orig[i++] = k);
      for (; i < len; i++)
	orig[i] = k;
    }
}

void byte_vector_fill(s7_pointer vec, uint8_t byte)
{
  const s7_int len = vector_length(vec);
  if (len == 0) return;
  if (byte > 0)
    s7i_vc_local_memset((void *)(byte_vector_bytes(vec)), byte, len);
  else /* byte == 0 */
    if (STEP_64(len))
      memclr64((void *)(byte_vector_bytes(vec)), len);
    else memclr((void *)(byte_vector_bytes(vec)), len);
}

void complex_vector_fill(s7_pointer vec, s7_complex x)
{
  const s7_int len = vector_length(vec);
  if (len == 0) return;
  if (x == 0.0)
    {
      if (STEP_8(len))
	memclr64((void *)complex_vector_complexes(vec), len * sizeof(s7_complex));
      else memclr((void *)complex_vector_complexes(vec), len * sizeof(s7_complex));
    }
  else
    {
      s7_int i = 0, left = len - 8;
      s7_complex *orig = complex_vector_complexes(vec);
      while (i <= left)
	LOOP_8(orig[i++] = x);
      for (; i < len; i++)
	orig[i] = x;
    }
}

void s7_vector_fill(s7_scheme *sc, s7_pointer vec, s7_pointer obj)
{
  switch (type(vec))
    {
    case T_FLOAT_VECTOR:
      if (!is_real(obj))
	type_error_nr(sc, s7i_wrap_string(sc, "float-vector fill!", 18), 2, obj, sc->type_names[T_REAL]);
      float_vector_fill(vec, s7_real(obj));
      break;
    case T_INT_VECTOR:
      if (!s7_is_integer(obj)) /* possibly a bignum */
	type_error_nr(sc, s7i_wrap_string(sc, "int-vector fill!", 16), 2, obj, sc->type_names[T_INTEGER]);
      int_vector_fill(vec, s7_integer_clamped_if_gmp(sc, obj));
      break;
    case T_BYTE_VECTOR:
      if (!s7i_vc_is_byte(obj))
	type_error_nr(sc, s7i_wrap_string(sc, "byte-vector fill!", 17), 2, obj, s7i_wrap_string(sc, "a byte", 6));
      byte_vector_fill(vec, (uint8_t)s7_integer_clamped_if_gmp(sc, obj));
      break;
    case T_COMPLEX_VECTOR:
      if (!is_number(obj))
	type_error_nr(sc, s7i_wrap_string(sc, "complex-vector fill!", 20), 2, obj, sc->type_names[T_COMPLEX]);
      complex_vector_fill(vec, s7i_to_c_complex(obj));
      break;
    case T_VECTOR:
    default:
      t_vector_fill(vec, obj);
    }
}

s7_pointer s7i_make_simple_complex_vector(s7_scheme *sc, s7_int len)
{
  return(make_simple_complex_vector(sc, len));
}

s7_complex s7i_to_c_complex(s7_pointer z)
{
  return(s7_to_c_complex(z));
}

s7_pointer s7i_vector_fill_1(s7_scheme *sc, s7_pointer caller, s7_pointer args)
{
  const s7_pointer vect = car(args);
  s7_pointer fill;

  if (!is_any_vector(vect))
    {
      if_method_exists_return_value(sc, vect, sc->vector_fill_symbol, args);
      /* not two_methods (and fill!) here else we get stuff like:
       *   (let ((e (openlet (inlet 'fill! (lambda (obj val) (string-fill! (obj 'value) val)) 'value "01234")))) (vector-fill! e #\a) (e 'value)) -> "aaaaa"
       */
      type_error_nr(sc, caller, 1, vect, sc->type_names[T_VECTOR]);
    }
  if (is_immutable_vector(vect))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, caller, vect));

  fill = cadr(args);
  if ((is_typed_t_vector(vect)) &&
      (typed_vector_typer_call(sc, vect, set_plist_1(sc, fill)) == sc->F))
    {
      const char *tstr = s7i_vc_make_type_name(sc, typed_vector_typer_name(sc, vect), indefinite_article);
      type_error_nr(sc, s7i_wrap_string(sc, "vector fill!", 12), 2, fill, s7i_wrap_string(sc, tstr, safe_strlen(tstr)));
    }
  if (is_float_vector(vect))
    {
      if (!is_real(fill)) /* possibly a bignum */
	return(s7i_vc_vector_method_or_bust(sc, fill, caller, args, sc->type_names[T_REAL], 2));
    }
  else
    if ((is_int_vector(vect)) || (is_byte_vector(vect)))
      {
	if (!s7_is_integer(fill))
	  return(s7i_vc_vector_method_or_bust(sc, fill, caller, args, sc->type_names[T_INTEGER], 2));
	if ((is_byte_vector(vect)) &&
	    ((s7_integer_clamped_if_gmp(sc, fill) < 0) || (s7_integer_clamped_if_gmp(sc, fill) > 255)))
	  error_nr(sc, sc->out_of_range_symbol,
		   set_elist_3(sc, s7i_wrap_string(sc, "~S second argument, ~S, should fit in an unsigned byte", 54), caller, fill));
      }
    else
      if (is_complex_vector(vect))
	{
	  if (!is_number(fill)) /* possibly a bignum */
	    return(s7i_vc_vector_method_or_bust(sc, fill, caller, args, sc->type_names[T_COMPLEX], 2));
	}
  {
    s7_int start = 0, end = vector_length(vect);
    if (!is_null(cddr(args)))
      {
	s7_pointer p = s7i_vc_start_and_end(sc, caller, args, 3, cddr(args), &start, &end);
	if (p != sc->unused) return(p);
	if (start == end) return(fill);
      }
    if (end == 0) return(fill);

    if ((start == 0) && (end == vector_length(vect)))
      s7_vector_fill(sc, vect, fill);
    else
      if (is_t_vector(vect))
	for (s7_int i = start; i < end; i++) vector_element(vect, i) = fill;
      else
	if (is_int_vector(vect))
	  {
	    s7_int k = s7_integer_clamped_if_gmp(sc, fill);
	    if (k == 0)
	      memclr((void *)(int_vector_ints(vect) + start), (end - start) * sizeof(s7_int));
	    else for (s7_int i = start; i < end; i++) int_vector(vect, i) = k;
	  }
	else
	  if (is_float_vector(vect))
	    {
	      const s7_double y = s7_real(fill);
	      if (y == 0.0)
		memclr((void *)(float_vector_floats(vect) + start), (end - start) * sizeof(s7_double));
	      else
		{
		  s7_double *orig = float_vector_floats(vect);
		  s7_int left = end - 8;
		  s7_int i = start;
		  while (i <= left)
		    LOOP_8(orig[i++] = y);
		  for (; i < end; i++)
		    orig[i] = y;
		}}
	  else
	    if (is_byte_vector(vect))
	      {
		const uint8_t k = (uint8_t)s7_integer_clamped_if_gmp(sc, fill);
		if (k == 0)
		  memclr((void *)(byte_vector_bytes(vect) + start), end - start);
		else s7i_vc_local_memset((void *)(byte_vector_bytes(vect) + start), k, end - start); /* unaligned */
	      }
	    else
	      if (is_complex_vector(vect))
		{
		  s7_complex cfill = s7i_to_c_complex(fill);
		  for (s7_int i = start; i < end; i++) complex_vector(vect, i) = cfill;
		}}
  return(fill);
}

s7_pointer s7_vector_ref(s7_scheme *sc, s7_pointer vec, s7_int index)
{
  if (index >= vector_length(vec))
    out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, s7i_wrap_integer(sc, index), it_is_too_large_string);
  return(vector_getter(vec)(sc, vec, index));
}

s7_pointer s7_vector_set(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value)
{
  if (index >= vector_length(vec))
    out_of_range_error_nr(sc, sc->vector_set_symbol, int_two, s7i_wrap_integer(sc, index), it_is_too_large_string);
  if (is_typed_vector(vec))
    return(typed_vector_setter(sc, vec, index, value));
  vector_setter(vec)(sc, vec, index, T_Ext(value));
  return(value);
}

s7_int s7_vector_dimensions(s7_pointer vec, s7_int *dims, s7_int dims_size)
{
  if (dims_size <= 0) return(0);
  if (vector_dimension_info(vec))
    {
      s7_int lim = vector_ndims(vec);
      if (lim > dims_size) lim = dims_size;
      for (s7_int i = 0; i < lim; i++)	dims[i] = vector_dimension(vec, i);
      return(lim);
    }
  dims[0] = vector_length(vec);
  return(1);
}

s7_int s7_vector_dimension(s7_pointer vec, s7_int dim)
{
  if (vector_dimension_info(vec))
    return(vector_dimension(vec, dim));
  return((dim == 0) ? vector_length(vec) : -1);
}

s7_int s7_vector_offsets(s7_pointer vec, s7_int *offs, s7_int offs_size)
{
  if (offs_size <= 0) return(0);
  if (vector_dimension_info(vec))
    {
      s7_int lim = vector_ndims(vec);
      if (lim > offs_size) lim = offs_size;
      for (s7_int i = 0; i < lim; i++)	offs[i] = vector_offset(vec, i);
      return(lim);
    }
  offs[0] = 1;
  return(1);
}

s7_int flatten_multivector_indices(s7_scheme *sc, s7_pointer vector, s7_int indices, va_list ap)
{
  s7_int index;
  const s7_int rank = vector_rank(vector);
  if (rank != indices)
    {
      va_end(ap);
      s7i_vc_wrong_num_args(sc, "s7_vector_ref_n: wrong number of indices: ~A", 44, s7i_wrap_integer(sc, indices));
    }
  if (rank == 1)
    index = va_arg(ap, s7_int);
  else
    {
      s7_int i;
      const s7_int *dimensions = vector_dimensions(vector);
      const s7_int *offsets = vector_offsets(vector);
      for (i = 0, index = 0; i < indices; i++)
	{
	  s7_int ind = va_arg(ap, s7_int);
	  if ((ind < 0) || (ind >= dimensions[i]))
	    {
	      va_end(ap);
	      out_of_range_error_nr(sc, sc->vector_ref_symbol, s7i_wrap_integer(sc, i), s7i_wrap_integer(sc, ind), (ind < 0) ? it_is_negative_string : it_is_too_large_string);
	      return(-1);
	    }
	  index += (ind * offsets[i]);
	}}
  va_end(ap);
  return(index);
}

s7_pointer s7_vector_ref_n(s7_scheme *sc, s7_pointer vector, s7_int indices, ...)
{
  s7_int index;
  va_list ap;
  va_start(ap, indices);
  index = flatten_multivector_indices(sc, vector, indices, ap);
  return(vector_getter(vector)(sc, vector, index));
}

s7_pointer s7_vector_set_n(s7_scheme *sc, s7_pointer vector, s7_pointer value, s7_int indices, ...)
{
  s7_int index;
  va_list ap;
  va_start(ap, indices);
  index = flatten_multivector_indices(sc, vector, indices, ap);
  if (is_typed_vector(vector))
    return(typed_vector_setter(sc, vector, index, value));
  return(vector_setter(vector)(sc, vector, index, value));
}

s7_pointer s7_vector_to_list(s7_scheme *sc, s7_pointer vect)
{
  const s7_int len = vector_length(vect);
  if (len == 0) return(sc->nil);
  if (len > sc->max_list_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, s7i_wrap_string(sc, "vector->list length, ~D, is greater than (*s7* 'max-list-length), ~D", 68),
			 s7i_wrap_integer(sc, len), s7i_wrap_integer(sc, sc->max_list_length)));
  begin_temp(sc->y, sc->nil);
  gc_protect_via_stack(sc, vect);
  s7i_vc_check_free_heap_size(sc, 2 * len);
  switch (type(vect))
    {
    case T_VECTOR:
      for (s7_int i = len - 1; i >= 0; i--)
	sc->y = cons_unchecked(sc, vector_element(vect, i), sc->y);
      break;
    case T_BYTE_VECTOR:
      for (s7_int i = len - 1; i >= 0; i--)
	sc->y = cons_unchecked(sc, small_int(byte_vector(vect, i)), sc->y);
      break;
    case T_INT_VECTOR:
      for (s7_int i = len - 1; i >= 0; i--)
	sc->y = cons_unchecked(sc, make_integer_unchecked(sc, int_vector(vect, i)), sc->y);
      break;
    case T_FLOAT_VECTOR:
      for (s7_int i = len - 1; i >= 0; i--)
	sc->y = cons_unchecked(sc, make_real_unchecked(sc, float_vector(vect, i)), sc->y);
      break;
    case T_COMPLEX_VECTOR:
      for (s7_int i = len - 1; i >= 0; i--)
	{
	  s7_complex z = complex_vector(vect, i);
	  sc->y = cons_unchecked(sc, s7i_vc_complex_at(sc, vect, i), sc->y);
	}
      break;
    }
  unstack_gc_protect(sc);
  return_with_end_temp(sc->y);
}

s7_pointer s7_array_to_list(s7_scheme *sc, s7_int num_values, s7_pointer *array)
{
  if (num_values == 0) return(sc->nil);
  begin_temp(sc->y, sc->nil);
  s7i_vc_check_free_heap_size(sc, num_values);
  for (s7_int i = num_values - 1; i >= 0; i--)
    sc->y = cons_unchecked(sc, array[i], sc->y);
  if (sc->safety > no_safety)
    s7i_vc_check_list_validity(sc, __func__, sc->y);
  return_with_end_temp(sc->y);
}

s7_pointer vector_p_pp(s7_scheme *sc, s7_pointer p1, s7_pointer p2)
{
  s7_pointer vec = make_simple_vector(sc, 2);
  vector_element(vec, 0) = p1;
  vector_element(vec, 1) = p2;
  return(vec);
}

s7_pointer vector_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args == 2) return(sc->vector_2);
  return((args == 3) ? sc->vector_3 : func);
}

s7_pointer float_vector_p_d(s7_scheme *sc, s7_double x)
{
  s7_pointer vec = make_simple_float_vector(sc, 1);
  float_vector(vec, 0) = x;
  return(vec);
}

s7_pointer float_vector_p_i(s7_scheme *sc, s7_int x) /* thash */
{
  s7_pointer vec = make_simple_float_vector(sc, 1);
  float_vector(vec, 0) = (s7_double)x;
  return(vec);
}

s7_pointer int_vector_p_i(s7_scheme *sc, s7_int x)
{
  s7_pointer vec = make_simple_int_vector(sc, 1);
  int_vector(vec, 0) = x;
  return(vec);
}

s7_pointer subvector(s7_scheme *sc, s7_pointer vect, s7_int skip_dims, s7_int index)
{
  const s7_int dims = vector_ndims(vect) - skip_dims;
  s7_pointer subvect;
  new_cell(sc, subvect, ((full_type(vect) & (~T_UNHEAP)) & (~T_COLLECTED)) | T_SUBVECTOR | T_SAFE_PROCEDURE); /* no T_UNHEAP because we're new but vect might be unheaped */
  vector_length(subvect) = 0;
  vector_block(subvect) = mallocate_empty_block(sc);
  any_vector_elements(subvect) = NULL;
  vector_getter(subvect) = vector_getter(vect);
  vector_setter(subvect) = vector_setter(vect);
  if (dims > 1)
    {
      vdims_t *vd = (vdims_t *)mallocate_block(sc);
#if S7_DEBUGGING
      sc->blocks_mallocated[BLOCK_LIST]++;
#endif
      vdims_rank(vd) = dims;
      vdims_dims(vd) = (s7_int *)(vector_dimensions(vect) + skip_dims);
      vdims_offsets(vd) = (s7_int *)(vector_offsets(vect) + skip_dims);
      vdims_original(vd) = vect;
      vector_elements_should_be_freed(vd) = false;
      vector_set_dimension_info(subvect, vd);
    }
  else
    {
      vector_set_dimension_info(subvect, NULL);
      subvector_set_vector(subvect, vect);
    }

  s7i_vec_update_mark_function(is_t_vector(vect), (int32_t)type(vect));

  vector_length(subvect) = (skip_dims > 0) ? vector_offset(vect, skip_dims - 1) : vector_length(vect);
  if (is_int_vector(vect))
    int_vector_ints(subvect) = (s7_int *)(int_vector_ints(vect) + index);
  else
    if (is_float_vector(vect))
      float_vector_floats(subvect) = (s7_double *)(float_vector_floats(vect) + index);
    else
      if (is_t_vector(vect))
	vector_elements(subvect) = (s7_pointer *)(vector_elements(vect) + index);
      else
	if (is_byte_vector(subvect))
	  byte_vector_bytes(subvect) = (uint8_t *)(byte_vector_bytes(vect) + index);
	else complex_vector_complexes(subvect) = (s7_complex *)(complex_vector_complexes(vect) + index);
  add_multivector(sc, subvect);
  return(subvect);
}

vdims_t *list_to_vdims(s7_scheme *sc, s7_pointer lst)
{
  s7_int *ds, *os;
  const s7_int len = proper_list_length(lst);
  vdims_t *vd = (vdims_t *)s7i_mallocate(sc, len * 2 * sizeof(s7_int));
  vdims_rank(vd) = len;
  vdims_offsets(vd) = (s7_int *)(vdims_dims(vd) + len);
  vector_elements_should_be_freed(vd) = false;
  ds = vdims_dims(vd);
  os = vdims_offsets(vd);
  for (s7_int i = 0; is_pair(lst); i++, lst = cdr(lst))
    ds[i] = s7_integer_clamped_if_gmp(sc, car(lst));
  for (s7_int i = len - 1, offset = 1; i >= 0; i--)
    {
      os[i] = offset;
      offset *= ds[i];
    }
  return(vd);
}

s7_pointer s7i_subvector_1(s7_scheme *sc, s7_pointer args)
{
  /* (let ((v1 #2d((1 2 3) (4 5 6)))) (let ((v2 (subvector v1 0 6))) v2)) -> #(1 2 3 4 5 6)
   * (let ((v1 #(1 2 3 4 5 6))) (let ((v2 (subvector v1 0 6 '(3 2)))) v2)) -> #2D((1 2) (3 4) (5 6))
   */
  const s7_pointer orig = car(args);
  vdims_t *vd = NULL;
  s7_int new_len, orig_len, offset = 0;

  if (!is_any_vector(orig))
    return(s7i_vc_vector_method_or_bust(sc, orig, sc->subvector_symbol, args, sc->type_names[T_VECTOR], 1));

  orig_len = vector_length(orig);
  new_len = orig_len;

  if (is_pair(cdr(args))) /* get start point in vector */
    {
      const s7_pointer start = cadr(args);
      if (!s7_is_integer(start))
	return(s7i_vc_vector_method_or_bust(sc, start, sc->subvector_symbol, args, sc->type_names[T_INTEGER], 2));
      offset = s7_integer_clamped_if_gmp(sc, start);
      if ((offset < 0) || (offset > orig_len))  /* we need this if, for example, offset == 9223372036854775807 */
	out_of_range_error_nr(sc, sc->subvector_symbol, int_two, start, (offset < 0) ? it_is_negative_string : it_is_too_large_string);
      new_len -= offset;

      if (is_pair(cddr(args))) /* get end point in vector */
	{
	  const s7_pointer end = caddr(args);
	  s7_int new_end;
	  if (!s7_is_integer(end))
	    return(s7i_vc_vector_method_or_bust(sc, end, sc->subvector_symbol, args, sc->type_names[T_INTEGER], 3));
	  new_end = s7_integer_clamped_if_gmp(sc, end);
	  if ((new_end < 0) || (new_end > orig_len))
	    out_of_range_error_nr(sc, sc->subvector_symbol, int_three, end, (new_end < 0) ? it_is_negative_string : it_is_too_large_string);
	  if (offset > new_end)
	    out_of_range_error_nr(sc, sc->subvector_symbol, int_two, start, s7i_wrap_string(sc, "start point > end point", 23));
	  new_len = new_end - offset;

	  if (is_pair(cdddr(args))) /* get new dimensions */
	    {
	      const s7_pointer dims = cadddr(args);
	      if ((is_null(dims)) ||
		  (!s7_is_proper_list(sc, dims)))
		return(s7i_vc_vector_method_or_bust(sc, dims, sc->subvector_symbol, args, sc->type_names[T_PAIR], 4));

	      for (s7_pointer dim_list = dims; is_pair(dim_list); dim_list = cdr(dim_list))
		if ((!s7_is_integer(car(dim_list)))        ||       /* (subvector v '((1 2) (3 4))) */
		    (s7_integer_clamped_if_gmp(sc, car(dim_list)) > orig_len) ||
		    (s7_integer_clamped_if_gmp(sc, car(dim_list)) < 0))
		  error_nr(sc, sc->type_error_symbol,
			   set_elist_1(sc, s7i_wrap_string(sc, "a subvector must fit in the original vector", 43)));

	      vd = list_to_vdims(sc, dims);
	      if (vdims_rank(vd) > sc->max_vector_dimensions)
		{
		  liberate(sc, vd);
		  error_nr(sc, sc->out_of_range_symbol,
			   set_elist_3(sc, s7i_wrap_string(sc, "subvector specifies too many dimensions: '~S, but (*s7* 'max-vector-dimensions) is ~D", 85),
				       dims, s7i_wrap_integer(sc, sc->max_vector_dimensions)));
		}
	      new_len = vdims_dims(vd)[0];
	      for (s7_int i = 1; i < vdims_rank(vd); i++) new_len *= vdims_dims(vd)[i];
	      if (new_len != new_end - offset)
		{
		  liberate(sc, vd); /* 14-Sep-23 */
		  error_nr(sc, sc->value_error_symbol,
			   set_elist_4(sc, s7i_wrap_string(sc, "subvector dimensional length, ~D, does not match the start and end positions: ~S to ~S~%", 88),
				       s7i_wrap_integer(sc, new_len), start, end));
		}
	      vdims_original(vd) = orig;
	    }}}

  s7i_vec_update_mark_function(is_t_vector(orig), (int32_t)type(orig)); /* I think this works for byte-vectors also */

  {
    s7_pointer subvect;
    new_cell(sc, subvect, ((full_type(orig) & (~T_UNHEAP)) & (~T_COLLECTED)) | T_SUBVECTOR | T_SAFE_PROCEDURE);
    vector_block(subvect) = mallocate_empty_block(sc);
    vector_set_dimension_info(subvect, vd);
    if (!vd) subvector_set_vector(subvect, orig);
    vector_length(subvect) = new_len;                 /* might be less than original length */
    if ((new_len == 0) && (is_t_vector(orig))) set_has_simple_elements(subvect);
    vector_getter(subvect) = vector_getter(orig);
    vector_setter(subvect) = vector_setter(orig);

    if (is_int_vector(orig))
      int_vector_ints(subvect) = (s7_int *)(int_vector_ints(orig) + offset);
    else
      if (is_float_vector(orig))
	float_vector_floats(subvect) = (s7_double *)(float_vector_floats(orig) + offset);
      else
	if (is_t_vector(orig))
	  vector_elements(subvect) = (s7_pointer *)(vector_elements(orig) + offset);
	else
	  if (is_byte_vector(orig))
	    byte_vector_bytes(subvect) = (uint8_t *)(byte_vector_bytes(orig) + offset);
	  else complex_vector_complexes(subvect) = (s7_complex *)(complex_vector_complexes(orig) + offset);
    add_multivector(sc, subvect);
    return(subvect);
  }
}

s7_pointer s7i_vector_ref_1(s7_scheme *sc, s7_pointer vect, s7_pointer indices)
{
  s7_int index = 0;
  if (vector_length(vect) == 0)
    out_of_range_error_nr(sc, sc->vector_ref_symbol, int_one, vect, it_is_too_large_string);

  if (vector_rank(vect) > 1)
    {
      s7_int i;
      s7_pointer index_list;
      for (index_list = indices, i = 0; (is_pair(index_list)) && (i < vector_ndims(vect)); index_list = cdr(index_list), i++)
	{
	  s7_int n;
	  const s7_pointer ind = car(index_list);
	  if (!s7_is_integer(ind))
	    return(s7i_vc_vector_method_or_bust(sc, ind, sc->vector_ref_symbol, set_ulist_1(sc, vect, indices), sc->type_names[T_INTEGER], i + 2));
          n = s7_integer_clamped_if_gmp(sc, ind);
	  if ((n < 0) || (n >= vector_dimension(vect, i)))
	    out_of_range_error_nr(sc, sc->vector_ref_symbol, s7i_wrap_integer(sc, i + 2), ind, (n < 0) ? it_is_negative_string : it_is_too_large_string);
	  index += n * vector_offset(vect, i);
	}
      if (is_not_null(index_list))
	{
	  s7_pointer nv;
	  if (!is_t_vector(vect))
	    error_nr(sc, sc->wrong_number_of_args_symbol,
		     set_elist_3(sc, s7i_wrap_string(sc, "~S: too many indices: ~S", 24), sc->vector_ref_symbol, s7i_vc_copy_proper_list(sc, indices)));
	  nv = vector_element(vect, index);
	  return(s7i_vc_implicit_index(sc, nv, index_list));
	}
      /* if not enough indices, return a subvector covering whatever is left */
      if (i < vector_ndims(vect))
	return(subvector(sc, vect, i, index));
    }
  else
    {
      const s7_pointer ind = car(indices);
      /* (let ((hi (make-vector 3 0.0)) (sum 0.0)) (do ((i 0 (+ i 1))) ((= i 3)) (set! sum (+ sum (hi i)))) sum) */
      if (!s7_is_integer(ind))
	return(s7i_vc_vector_method_or_bust(sc, ind, sc->vector_ref_symbol, set_ulist_1(sc, vect, indices), sc->type_names[T_INTEGER], 2));
      index = s7_integer_clamped_if_gmp(sc, ind);
      if ((index < 0) || (index >= vector_length(vect)))
	out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, ind, (index < 0) ? it_is_negative_string : it_is_too_large_string);
      if (is_not_null(cdr(indices)))                /* (let ((L #(#(1 2 3) #(4 5 6)))) (vector-ref L 1 2)) */
	{
	  s7_pointer nv;
	  if (!is_t_vector(vect))
	    error_nr(sc, sc->wrong_number_of_args_symbol,
		     set_elist_3(sc, s7i_wrap_string(sc, "~S: too many indices: ~S", 24), sc->vector_ref_symbol, s7i_vc_copy_proper_list(sc, indices)));
	  nv = vector_element(vect, index);
	  return(s7i_vc_implicit_pair_index_checked(sc, vect, nv, indices));
	}}
  return((vector_getter(vect))(sc, vect, index));
}

s7_pointer s7i_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer ind)
{
  s7_int index;
  if ((!is_t_vector(vec)) ||
      (vector_rank(vec) != 1) ||
      (!s7_is_integer(ind)))
    return(g_vector_ref(sc, set_plist_2(sc, vec, ind)));
  index = s7_integer_clamped_if_gmp(sc, ind);
  if ((index < 0) || (index >= vector_length(vec)))
    out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, ind, (index < 0) ? it_is_negative_string : it_is_too_large_string);
  return(vector_element(vec, index));
}

/* Functions migrated from src/s7.c */
static int32_t traverse_vector_data(s7_scheme *sc, s7_pointer vec, s7_int flat_ref, s7_int dimension, s7_int dimensions, s7_int *sizes, s7_pointer lst)
{
  /* we're filling vec, we're currently looking for element flat_ref,
   *   we're at ref in dimension of dimensions, where sizes gives the bounds, and lst is our data
   *   #3D(((1 2 3) (4 5 6)) ((7 8 9) (10 11 12)))
   */
  s7_pointer vals = lst;
  for (s7_int i = 0; i < sizes[dimension]; i++, vals = cdr(vals))
    {
      if (!is_pair(vals))
	return(MULTIVECTOR_NOT_ENOUGH_ELEMENTS);
      if (dimension == (dimensions - 1))
	vector_setter(vec)(sc, vec, flat_ref++, car(vals));
      else
	{
	  flat_ref = traverse_vector_data(sc, vec, flat_ref, dimension + 1, dimensions, sizes, car(vals));
	  if (flat_ref < 0) return(flat_ref);
	}}
  return((is_null(vals)) ? flat_ref : MULTIVECTOR_TOO_MANY_ELEMENTS);
}

s7_pointer reverse_in_place_unchecked(s7_scheme *sc, s7_pointer term, s7_pointer list)
{
  s7_pointer p = list, result = term;
  while (true)
    {
      s7_pointer q;
      LOOP_4(if (is_null(p)) return(result); q = cdr(p); set_cdr(p, result); result = p; p = q); /* return, not break because LOOP_4 is itself a do loop */
    }
  return(result);
}

s7_pointer proper_list_reverse_in_place(s7_scheme *sc, s7_pointer list)
{
  return(reverse_in_place_unchecked(sc, sc->nil, list));
}

static no_return void multivector_error_nr(s7_scheme *sc, const char *message, s7_pointer data)
{
  error_nr(sc, sc->read_error_symbol,
	   set_elist_3(sc, wrap_string(sc, "reading constant vector, ~A: ~A", 31),
		       s7_make_string_wrapper(sc, message), data));
}

s7_pointer s7i_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data)
{
  /* get the dimension bounds from data, make the new vector, fill it from data
   * dims needs to be s7_int so we can at least give correct error messages.
   */
  s7_pointer vals = data;
  s7_int *sizes;

  /* (#2d((1 2 3) (4 5 6)) 0 0) -> 1
   * (#2d((1 2 3) (4 5 6)) 1 1) -> 5
   * (#3d(((1 2) (3 4)) ((5 6) (7 8))) 1 1 0) -> 7
   * #3d(((1 2) (3 4)) ((5 6) (7))) -> error, #3d(((1 2) (3 4)) ((5 6) (7 8 9))), #3d(((1 2) (3 4)) (5 (7 8 9))) etc
   * but a special case: #nd() is an n-dimensional empty vector
   */

  if (dims <= 0)      /* #0d(...) #2147483649D() [if dims is int32_t this is negative] */
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_2(sc, wrap_string(sc, "#nD(...) dimensions, ~A, should be 1 or more", 44), wrap_integer(sc, dims)));

  if (dims > sc->max_vector_dimensions) /* probably can't happen -- caught in read_sharp? */
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "#nD(...) dimensions, ~D, should be less that (*s7* 'max-vector-dimensions): ~D", 78),
			 wrap_integer(sc, dims), wrap_integer(sc, sc->max_vector_dimensions)));
  if (is_null(data))  /* dims are already 0 (calloc above) */
    return(g_make_vector(sc, set_plist_1(sc, make_list(sc, dims, int_zero))));

  sc->w = sc->nil;
  sizes = (s7_int *)Malloc(dims * sizeof(s7_int));
  for (s7_int i = 0; i < dims; i++)
    {
      sizes[i] = proper_list_length(vals);
      sc->w = cons(sc, make_integer(sc, sizes[i]), sc->w);
      vals = car(vals);
      if ((i < (dims - 1)) &&
	  (!is_pair(vals)))
	{
	  free(sizes);
	  multivector_error_nr(sc, "we need a list that fully specifies the vector's elements", data);
	}}
  {
    s7_pointer vec = g_make_vector(sc, set_plist_1(sc, sc->w = proper_list_reverse_in_place(sc, sc->w)));
    s7_int vec_loc = gc_protect_1(sc, vec);
    s7_int err;
    sc->w = sc->unused;
    /* now fill the vector checking that all the lists match */
    err = traverse_vector_data(sc, vec, 0, 0, dims, sizes, data);
    free(sizes);
    s7_gc_unprotect_at(sc, vec_loc);
    if (err < 0)
      multivector_error_nr(sc, (err == MULTIVECTOR_TOO_MANY_ELEMENTS) ? "found too many elements" : "not enough elements found", data);
    return(vec);
  }
}

s7_pointer s7i_int_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data)
{
  s7_pointer *src;
  s7_int len;
  sc->value = g_multivector(sc, dims, data);
  src = (s7_pointer *)vector_elements(sc->value);
  len = vector_length(sc->value);
  for (s7_int i = 0; i < len; i++)
    if (!is_t_integer(src[i]))
      type_error_nr(sc, wrap_string(sc, "#i(...)", 7), i + 1, src[i], sc->type_names[T_INTEGER]);
  sc->args = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, sc->value)), int_zero), sc->make_int_vector_symbol);
  return(s7_copy_1(sc, sc->int_vector_symbol, set_plist_2(sc, sc->value, sc->args)));
}

s7_pointer s7i_byte_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data)
{
  s7_pointer *src;
  s7_int len;
  sc->value = g_multivector(sc, dims, data);
  src = (s7_pointer *)vector_elements(sc->value);
  len = vector_length(sc->value);
  for (s7_int i = 0; i < len; i++)
    if (!is_byte(src[i]))
      type_error_nr(sc, wrap_string(sc, "#u8(...)", 8), i + 1, src[i], wrap_string(sc, "a byte", 6));
  sc->args = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, sc->value)), int_zero), sc->make_byte_vector_symbol);
  return(s7_copy_1(sc, sc->byte_vector_symbol, set_plist_2(sc, sc->value, sc->args)));
}

s7_pointer s7i_float_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data)
{
  s7_pointer *src;
  s7_int len;
  sc->value = g_multivector(sc, dims, data);
  src = (s7_pointer *)vector_elements(sc->value);
  len = vector_length(sc->value);
  for (s7_int i = 0; i < len; i++)
    if (!is_real(src[i]))
      type_error_nr(sc, wrap_string(sc, "#r(...)", 7), i + 1, src[i], sc->type_names[T_REAL]);
  sc->args = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, sc->value)), real_zero), sc->make_float_vector_symbol);
  return(s7_copy_1(sc, sc->float_vector_symbol, set_plist_2(sc, sc->value, sc->args)));
}

s7_pointer s7i_complex_multivector_1(s7_scheme *sc, s7_int dims, s7_pointer data)
{
  s7_pointer *src;
  s7_int len;
  sc->value = g_multivector(sc, dims, data);
  src = (s7_pointer *)vector_elements(sc->value);
  len = vector_length(sc->value);
  for (s7_int i = 0; i < len; i++)
    if (!is_number(src[i]))
      type_error_nr(sc, wrap_string(sc, "#c(...)", 7), i + 1, src[i], sc->type_names[T_COMPLEX]);
  sc->args = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, sc->value)), real_zero), sc->make_complex_vector_symbol);
  return(s7_copy_1(sc, sc->complex_vector_symbol, set_plist_2(sc, sc->value, sc->args)));
}

static Vectorized s7_pointer s7_vector_copy_1(s7_scheme *sc, s7_pointer old_vec)
{
  const s7_int len = vector_length(old_vec);
  s7_pointer new_vec;

  if (is_t_vector(old_vec))
    {
      const s7_pointer *src = (const s7_pointer *)vector_elements(old_vec);
      if ((is_typed_vector(old_vec)) && (len > 0)) /* preserve the type info as well */
	{
	  if (vector_rank(old_vec) > 1)
	    new_vec = g_make_vector(sc, set_plist_3(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec)),
						     vector_element(old_vec, 0), typed_vector_typer(old_vec)));
	  else new_vec = g_make_vector(sc, set_plist_3(sc, make_integer(sc, len),
							vector_element(old_vec, 0), typed_vector_typer(old_vec)));
	}
      else
	if (vector_rank(old_vec) > 1)
	  new_vec = g_make_vector(sc, set_plist_1(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec))));
	else new_vec = make_simple_vector(sc, len);
      /* here and in vector-fill! we have a problem with bignums -- should new bignums be allocated? (copy_proper_list also) */
      {
	s7_pointer *dst = (s7_pointer *)vector_elements(new_vec);
	for (s7_int i = len; i > 0; i--) *dst++ = *src++;
      }
      return(new_vec);
    }
  if (is_float_vector(old_vec))
    {
      const s7_double *src = (s7_double *)float_vector_floats(old_vec);
      s7_double *dst;
      if (vector_rank(old_vec) > 1)
	new_vec = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec)), real_zero), sc->make_float_vector_symbol);
      else new_vec = make_simple_float_vector(sc, len);
      dst = (s7_double *)float_vector_floats(new_vec);
      for (s7_int i = len; i > 0; i--) *dst++ = *src++;  /* same speed as memcpy(dst, src, len * sizeof(s7_double)); */
      return(new_vec);
    }
  if (is_int_vector(old_vec))
    {
      const s7_int *src = (s7_int *)int_vector_ints(old_vec);
      s7_int *dst;
      if (vector_rank(old_vec) > 1)
	new_vec = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec)), int_zero), sc->make_int_vector_symbol);
      else new_vec = make_simple_int_vector(sc, len);
      dst = (s7_int *)int_vector_ints(new_vec);
      for (s7_int i = len; i > 0; i--) *dst++ = *src++;
      return(new_vec);
    }
  if (is_byte_vector(old_vec))
    {
      const uint8_t *src = (const uint8_t *)byte_vector_bytes(old_vec);
      uint8_t *dst;
      if (vector_rank(old_vec) > 1)
	new_vec = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec)), int_zero), sc->make_byte_vector_symbol);
      else new_vec = make_simple_byte_vector(sc, len);
      dst = (uint8_t *)byte_vector_bytes(new_vec);
      for (s7_int i = len; i > 0; i--) *dst++ = *src++;
      return(new_vec);
    }
  if (is_complex_vector(old_vec))
    {
      const s7_complex *src = (s7_complex *)complex_vector_complexes(old_vec);
      s7_complex *dst;
      if (vector_rank(old_vec) > 1)
	new_vec = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, old_vec)), real_zero), sc->make_complex_vector_symbol);
      else new_vec = make_simple_complex_vector(sc, len);
      dst = (s7_complex *)complex_vector_complexes(new_vec);
      for (s7_int i = len; i > 0; i--) *dst++ = *src++;
      return(new_vec);
    }
  return(NULL);
}

s7_pointer s7_vector_copy(s7_scheme *sc, s7_pointer old_vec) {return(s7_vector_copy_1(sc, old_vec));} /* repeated for Vectorized */

s7_pointer univect_ref(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ)
{
  const s7_pointer vec = car(args);
  s7_pointer index;
  s7_int ind;

  if (type(vec) != typ)
    return(vector_method_or_bust(sc, vec, caller, args, sc->type_names[typ], 1));

  if (vector_rank(vec) == 1)
    {
      index = cadr(args);
      if (!s7_is_integer(index))
	return(vector_method_or_bust(sc, index, caller, args, sc->type_names[T_INTEGER], 2));
      ind = s7_integer_clamped_if_gmp(sc, index);
      if ((ind < 0) || (ind >= vector_length(vec)))
	sole_arg_out_of_range_error_nr(sc, caller, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
      if (!is_null(cddr(args)))
	out_of_range_error_nr(sc, caller, int_two, cdr(args), too_many_indices_string);
    }
  else
    {
      s7_int i;
      s7_pointer indices;
      ind = 0;
      for (indices = cdr(args), i = 0; (is_pair(indices)) && (i < vector_ndims(vec)); indices = cdr(indices), i++)
	{
	  s7_int n;
	  index = car(indices);
	  if (!s7_is_integer(index))
	    return(vector_method_or_bust(sc, index, caller, args, sc->type_names[T_INTEGER], i + 2));
	  n = s7_integer_clamped_if_gmp(sc, index);
	  if ((n < 0) || (n >= vector_dimension(vec, i)))
	    out_of_range_error_nr(sc, caller, wrap_integer(sc, i + 2), index, (n < 0) ? it_is_negative_string : it_is_too_large_string);
	  ind += n * vector_offset(vec, i);
	}
      if (is_not_null(indices))
	out_of_range_error_nr(sc, caller, int_two, cdr(args), too_many_indices_string);

      /* if not enough indices, return a subvector covering whatever is left */
      if (i < vector_ndims(vec))
	return(subvector(sc, vec, i, ind));
    }
  if (typ == T_FLOAT_VECTOR)
    return(make_real(sc, float_vector(vec, ind)));
  if (typ == T_COMPLEX_VECTOR)
    return(make_complex(sc, s7i_complex_vector_real(vec, ind), s7i_complex_vector_imag(vec, ind)));
  return((typ == T_INT_VECTOR) ? make_integer(sc, int_vector(vec, ind)) : small_int(byte_vector(vec, ind)));
}

s7_pointer univect_set(s7_scheme *sc, s7_pointer args, s7_pointer caller, int32_t typ)
{
  const s7_pointer vec = car(args);
  s7_pointer val, index;
  s7_int ind;

  if (type(vec) != typ)
    return(vector_method_or_bust(sc, vec, caller, args, sc->type_names[typ], 1));
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, caller, vec));

  if (vector_rank(vec) > 1)
    {
      s7_int i;
      s7_pointer indices;
      ind = 0;
      for (indices = cdr(args), i = 0; (is_pair(cdr(indices))) && (i < vector_ndims(vec)); indices = cdr(indices), i++)
	{
	  s7_int n;
	  index = car(indices);
	  if (!s7_is_integer(index))
	    return(vector_method_or_bust(sc, index, caller, args, sc->type_names[T_INTEGER], i + 2));
	  n = s7_integer_clamped_if_gmp(sc, index);
	  if ((n < 0) || (n >= vector_dimension(vec, i)))
	    out_of_range_error_nr(sc, caller, wrap_integer(sc, i + 2), index, (n < 0) ? it_is_negative_string : it_is_too_large_string);
	  ind += n * vector_offset(vec, i);
	}
      if (is_not_null(cdr(indices)))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, wrap_string(sc, "too many arguments for ~A: ~S", 29), caller, args));
      if (i != vector_ndims(vec))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, wrap_string(sc, "not enough arguments for ~A: ~S", 31), caller, args));
      val = car(indices);
    }
  else
    {
      s7_pointer indices = cdr(args);
      if (is_null(indices))
	error_nr(sc, sc->wrong_number_of_args_symbol, set_elist_3(sc, wrap_string(sc, "not enough arguments for ~A: ~S", 31), caller, args));
      /* from (set! (v) val) after optimization into op_set_opsq_a which is completely confused -- set! gets v's setter (float-vector-set!) */
      index = car(indices);
      if (!s7_is_integer(index))
	return(vector_method_or_bust(sc, index, caller, args, sc->type_names[T_INTEGER], 2));
      ind = s7_integer_clamped_if_gmp(sc, index);
      if ((ind < 0) || (ind >= vector_length(vec)))
	out_of_range_error_nr(sc, caller, int_two, index, (ind < 0) ? it_is_negative_string : it_is_too_large_string);
      if (is_not_null(cddr(indices)))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "too many arguments for ~A: ~S", 29), caller, args));
      val = cadr(indices);
    }

  if (typ == T_FLOAT_VECTOR)
    {
      if (!is_real(val))
	return(vector_method_or_bust(sc, val, caller, args, sc->type_names[T_REAL], 3));
      float_vector(vec, ind) = s7_real(val);
    }
  else
    if (typ == T_INT_VECTOR)
      {
	if (!s7_is_integer(val))
	  return(vector_method_or_bust(sc, val, caller, args, sc->type_names[T_INTEGER], 3));
	int_vector(vec, ind) = s7_integer_clamped_if_gmp(sc, val);
      }
    else
      if (typ == T_BYTE_VECTOR)
	{
	  if (!is_byte(val))
	    return(vector_method_or_bust(sc, val, caller, args, sc->type_names[T_INTEGER], 3));
	  byte_vector(vec, ind) = (uint8_t)s7_integer_clamped_if_gmp(sc, val);
	}
      else
	{
	  if (!is_number(val))
	    return(vector_method_or_bust(sc, val, caller, args, sc->type_names[T_COMPLEX], 3));
	  complex_vector(vec, ind) = s7_to_c_complex(val);
	}
  return(val);
}

/* Functions migrated from src/s7.c */
static bool s7_is_subvector(s7_pointer vec) {return((is_any_vector(vec)) && (is_subvector(vec)));}

bool s7i_is_any_vector(s7_pointer p) {return(is_any_vector(p));}

bool s7i_is_t_vector(s7_pointer p) {return(is_t_vector(p));}

bool s7i_is_typed_vector(s7_pointer p) {return(is_typed_vector(p));}

bool s7i_is_immutable_vector(s7_pointer p) {return(is_immutable_vector(p));}

s7_pointer s7i_vector_element(s7_pointer p, s7_int i) {return(vector_element(p, i));}

void s7i_vector_element_set(s7_pointer p, s7_int i, s7_pointer v) {vector_element(p, i) = v;}

s7_pointer s7i_vector_getter_ref(s7_scheme *sc, s7_pointer p, s7_int i) {return(vector_getter(p)(sc, p, i));}

s7_pointer s7i_vector_setter_set(s7_scheme *sc, s7_pointer p, s7_int i, s7_pointer v) {vector_setter(p)(sc, p, i, v);}

s7_pointer s7i_typed_vector_setter(s7_scheme *sc, s7_pointer p, s7_int i, s7_pointer v) {return(typed_vector_setter(sc, p, i, v));}

s7_int s7i_vector_offset(s7_pointer p, s7_int i) {return(vector_offset(p, i));}

s7_pointer s7i_small_int(s7_int val) {return(small_int(val));}

uint8_t s7i_byte_vector_element(s7_pointer p, s7_int i) {return(byte_vector(p, i));}

void s7i_byte_vector_element_set(s7_pointer p, s7_int i, uint8_t v) {byte_vector(p, i) = v;}

s7_pointer s7i_g_vector_set(s7_scheme *sc, s7_pointer plist) {return(g_vector_set(sc, plist));}

s7_pointer s7i_set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4) {return(set_plist_4(sc, x1, x2, x3, x4));}

s7_pointer s7i_vector_append_2(s7_scheme *sc, s7_pointer v1, s7_pointer v2)
{
  s7_pointer val;
  sc->temp7 = list_2(sc, v1, v2); /* ideally this list would be gc_protected, avoiding temp7 (method call above) */
  val = g_vector_append(sc, sc->temp7);
  sc->temp7 = sc->unused;
  return(val);
}

s7_pointer s7i_vector_append_3(s7_scheme *sc, s7_pointer v1, s7_pointer v2, s7_pointer v3)
{
  s7_pointer val;
  sc->temp7 = list_3(sc, v1, v2, v3);
  val = g_vector_append(sc, sc->temp7);
  sc->temp7 = sc->unused;
  return(val);
}

s7_pointer vector_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args == 2)
    return(sc->vector_ref_2);
  return((args == 3) ? sc->vector_ref_3 : func);
}

s7_pointer vector_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args == 3) return(sc->vector_set_3);
  return((args == 4) ? sc->vector_set_4 : func);
}

static s7_int multivector_length(s7_scheme *sc, s7_pointer dim_list, s7_pointer caller)
{
  s7_int len = 1;
  const s7_int num_dims = s7_list_length(sc, dim_list);
  if (num_dims <= 0)                /* 0 if circular, negative if dotted */
    type_error_nr(sc, caller, 1, dim_list, a_proper_list_string);
  if (num_dims > sc->max_vector_dimensions)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "~S specifies too many dimensions: '~S, but (*s7* 'max-vector-dimensions) is ~D", 78),
			 dim_list, wrap_integer(sc, sc->max_vector_dimensions)));
  for (s7_pointer dims = dim_list; is_pair(dims); dims = cdr(dims))
    {
      const s7_pointer dim = car(dims);
      if (!s7_is_integer(dim))
	type_error_nr(sc, caller, position_of(dims, dim_list), dim, sc->type_names[T_INTEGER]);
#if HAVE_OVERFLOW_CHECKS
      if (multiply_overflow(len, s7_integer_clamped_if_gmp(sc, dim), &len)) /* or better perhaps len > sc->max_vector_length */
	out_of_range_error_nr(sc, caller, wrap_integer(sc, position_of(dims, dim_list)), dim, it_is_too_large_string);
#else
      len *= s7_integer_clamped_if_gmp(sc, dim);
#endif
      if (len < 0)
	type_error_nr(sc, caller, position_of(dims, dim_list), dim, a_non_negative_integer_string);
    }
  return(len);
}

void check_vector_typer_c_function(s7_scheme *sc, s7_pointer caller, s7_pointer typf)
{
  const s7_pointer sig = c_function_signature(typf);
  if ((sig != sc->pl_bt) &&
      (is_pair(sig)) &&
      ((car(sig) != sc->is_boolean_symbol) || (cadr(sig) != sc->T) || (!is_null(cddr(sig)))))
    type_error_nr(sc, caller, 2, typf, wrap_string(sc, "a boolean procedure", 19));
  if (!c_function_name(typf))
    type_error_nr(sc, caller, 2, typf, wrap_string(sc, "a named function", 16));
  if (!c_function_marker(typf))
    c_function_set_marker(typf, mark_vector_1);
}

s7_pointer make_multivector(s7_scheme *sc, s7_pointer vec, s7_pointer lst)
{
  vdims_t *vd = list_to_vdims(sc, lst);
  vdims_original(vd) = sc->F;
  vector_set_dimension_info(vec, vd);
  add_multivector(sc, vec);
  return(vec);
}

s7_pointer s7i_make_vector_1(s7_scheme *sc, s7_pointer args, s7_pointer caller)
{
  s7_int len;
  const s7_pointer dims = car(args);
  s7_pointer fill = sc->unspecified, typf = sc->T;
  int32_t result_type = T_VECTOR;

  if (s7_is_integer(dims))
    {
      len = s7_integer_clamped_if_gmp(sc, dims);
      if (len < 0)
	type_error_nr(sc, caller, 1, dims, a_non_negative_integer_string);
    }
  else
    {
      if (!is_pair(dims))
	return(vector_method_or_bust(sc, dims, caller, args, wrap_string(sc, "an integer or a list of integers", 32), 1));
      if (!s7_is_integer(car(dims)))
	type_error_nr(sc, caller, 1, car(dims), sc->type_names[T_INTEGER]);
      len = (is_null(cdr(dims))) ? s7_integer_clamped_if_gmp(sc, car(dims)) : multivector_length(sc, dims, caller);
    }

  if (is_pair(cdr(args)))
    {
      fill = cadr(args);
      if (caller == sc->make_int_vector_symbol)
	result_type = T_INT_VECTOR;
      else
	if (caller == sc->make_float_vector_symbol)
	  result_type = T_FLOAT_VECTOR;
	else
	  if (caller == sc->make_byte_vector_symbol)
	    result_type = T_BYTE_VECTOR;
	  else
	    if (caller == sc->make_complex_vector_symbol)
	      result_type = T_COMPLEX_VECTOR;
      if (is_pair(cddr(args)))
	{
	  typf = caddr(args);
	  if ((!is_c_function(typf)) &&
	      (!is_any_closure(typf)) &&
	      (typf != sc->T))  /* default value */
	    type_error_nr(sc, caller, 3, typf, wrap_string(sc, "a built-in procedure, a closure or #t", 37));
	  if (is_any_closure(typf))
	    {
	      if (!is_symbol(find_closure(sc, typf, closure_let(typf))))
		type_error_nr(sc, caller, 3, typf, wrap_string(sc, "a named function", 16));
	      /* the name is needed primarily by the error handler: "vector-set! third argument, ..., is a ... but should be a <...>" */
	    }
	  else
	    if (is_c_function(typf))
	      {
		if (typf == global_value(sc->is_float_symbol))
		  {
		    if (!is_real(fill)) type_error_nr(sc, caller, 2, fill, sc->type_names[T_REAL]);
		    result_type = T_FLOAT_VECTOR;
		  }
		else
		  if (typf == global_value(sc->is_integer_symbol))
		    {
		      if (!s7_is_integer(fill)) type_error_nr(sc, caller, 2, fill, sc->type_names[T_INTEGER]);
		      result_type = T_INT_VECTOR;
		    }
		  else
		    if (typf == global_value(sc->is_byte_symbol))
		      {
			if (!is_byte(fill)) type_error_nr(sc, caller, 2, fill, an_unsigned_byte_string);
			result_type = T_BYTE_VECTOR;
		      }
		    else
		      if (typf == global_value(sc->is_complex_symbol))
			{
			  if (!is_number(fill)) type_error_nr(sc, caller, 2, fill, sc->type_names[T_COMPLEX]);
			  result_type = T_COMPLEX_VECTOR;
			}
		      else check_vector_typer_c_function(sc, caller, typf);
	      }}}
  /* before making the new vector, if fill is specified and the vector is typed, we have to check for a type error.
   *    otherwise we can end up with a vector whose elements are NULL, causing a segfault in the gc.
   */
  if ((result_type == T_VECTOR) &&
      (typf != sc->T) &&            /* default value */
      (s7_apply_function(sc, typf, set_plist_1(sc, fill)) == sc->F))
    {
      const char *tstr = s7i_vc_make_type_name(sc, (is_c_function(typf)) ? c_function_name(typf) : symbol_name(find_closure(sc, typf, closure_let(typf))), indefinite_article);
      type_error_nr(sc, sc->make_vector_symbol, 2, fill, wrap_string(sc, tstr, safe_strlen(tstr)));
    }
  {
    s7_pointer vec = make_vector_1(sc, len, NOT_FILLED, result_type);
    if ((result_type == T_VECTOR) &&
	(typf != sc->T))  /* default value */
      {
	set_typed_vector(vec);
	typed_vector_set_typer(vec, typf);

	if ((is_c_function(typf)) &&
	    (c_function_has_simple_elements(typf)))
	  set_has_simple_elements(vec);
      }
    s7_vector_fill(sc, vec, fill);
    if ((is_pair(dims)) &&
	(is_pair(cdr(dims))))
      return(make_multivector(sc, vec, dims));
    add_vector(sc, vec);
    return(vec);
  }
}

s7_pointer make_float_vector_p_pp(s7_scheme *sc, s7_pointer len, s7_pointer fill)
{
  if ((is_t_integer(len)) && (is_t_real(fill)) &&
      (integer(len)>= 0) && (integer(len) < sc->max_vector_length))
    {
      s7_pointer fv = make_simple_float_vector(sc, integer(len));
      float_vector_fill(fv, real(fill));
      return(fv);
    }
  return(g_make_float_vector(sc, set_plist_2(sc, len, fill)));
}

s7_pointer make_int_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init)
{
  s7_pointer vec = make_vector_1(sc, len, NOT_FILLED, T_INT_VECTOR);
  int_vector_fill(vec, init);
  add_vector(sc, vec);
  return(vec);
}

s7_pointer make_byte_vector_p_ii(s7_scheme *sc, s7_int len, s7_int init)
{
  if (len < 0)
    out_of_range_error_nr(sc, sc->make_byte_vector_symbol, int_one, wrap_integer(sc, len), it_is_negative_string);
  if (len > sc->max_vector_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "make-byte-vector first argument ~D is greater than (*s7* 'max-vector-length), ~D", 80),
			 wrap_integer(sc, len), wrap_integer(sc, sc->max_vector_length)));
  if ((init < 0) || (init > 255))
    type_error_nr(sc, sc->make_byte_vector_symbol, 2, wrap_integer(sc, init), an_unsigned_byte_string);
  {
    s7_pointer bvect = make_simple_byte_vector(sc, len);
    if (len > 0)
      s7i_vc_local_memset((void *)(byte_vector_bytes(bvect)), init, len);
    return(bvect);
  }
}

s7_int s7_vector_rank(s7_pointer vec) {return((s7_int)(vector_rank(vec)));}
