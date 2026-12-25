/* s7_object_equal.c - equality (eq?/eqv?/equal?/equivalent?) implementations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * The equals[]/equivalents[] dispatch tables and most per-type equality
 *   functions are extracted here from s7.c.  hash_table_equal/equivalent,
 *   let_equal/equivalent and exact_complex_equal/equivalent remain in s7.c
 *   (they depend on s7.c-private hash-table, small-symbol-set and exact-complex
 *   helpers) and are declared in s7_object_equal.h.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_object_equal.h"
#include "s7_internal.h"
#include "s7_internal_helpers.h"
#include "s7_scheme_base.h"
#include "s7_scheme_write.h"
#include "s7_scheme_let.h"
#include "s7_scheme_complex.h"
#include "s7_port.h"
#include "library_liii_random.h"

#ifndef S7_DEBUGGING
  #define S7_DEBUGGING 0
#endif

/* s7.c's make_integer/make_real fast-path macros depend on the static
 *   small_ints array; use the public s7_make_* wrappers instead. */
#define make_integer(Sc, N) s7_make_integer(Sc, N)
#define make_real(Sc, X)    s7_make_real(Sc, X)

/* simple field-access / type-check macros mirrored from s7.c (not exposed in
 *   s7_internal.h).  Keep in sync with s7.c. */
#define is_t_ratio(p)                  (type(p) == T_RATIO)
#define is_t_complex(p)                (type(p) == T_COMPLEX)
#define numerator(p)                   (T_Frc(p))->object.number.fraction_value.numerator
#define denominator(p)                 (T_Frc(p))->object.number.fraction_value.denominator
#define real_part(p)                   (T_Cmp(p))->object.number.cz.complex_value.rl
#define imag_part(p)                   (T_Cmp(p))->object.number.cz.complex_value.im
#define float_vector(p, i)             ((T_Fvc(p))->object.vector.elements.floats[i])
#define complex_vector(p, i)           ((T_Cvc(p))->object.vector.elements.complexes[i])
#define is_slot_end(p)                 (!(p))
#define vector_has_dimension_info(p)   (vector_dimension_info(p))
#define iterator_length(p)             ((p)->object.iter.lw.len)
#define iterator_next(p)               (T_Itr(p))->object.iter.next
#define port_input_function(p)         port_port(p)->input_function
#define port_output_function(p)        port_port(p)->output_function
#define port_file(p)                   port_port(p)->file
#define is_undefined(p)               (type(p) == T_UNDEFINED)
#define is_unspecified(p)             (type(p) == T_UNSPECIFIED)
#define is_c_macro(p)                  (type(p) == T_C_MACRO)
#define c_object_eql(Sc, p)            c_object_info(Sc, p)->eql
#define c_object_equal(Sc, p)          c_object_info(Sc, p)->equal
#define c_object_equivalent(Sc, p)     c_object_info(Sc, p)->equivalent
#define fraction(p)                    (((long_double)numerator(p)) / ((long_double)denominator(p)))

#define LOOP_4(Code) do {Code; Code; Code; Code;} while (0)
#define LOOP_8(Code) do {Code; Code; Code; Code; Code; Code; Code; Code;} while (0)

/* mirrored from s7.c; uses the exposed s7i_find_method_with_let (s7_internal_helpers.h)
 *   instead of s7.c's static find_method_with_let. */
#define check_equivalent_method(Sc, X, Y) \
  do {								 \
    if (has_active_methods(sc, X))					\
      {										 \
	s7_pointer _Equal_Func_ = s7i_find_method_with_let(Sc, X, Sc->is_equivalent_symbol); \
	if (_Equal_Func_ != Sc->undefined)				\
	  return(s7_boolean(Sc, s7_apply_function(Sc, _Equal_Func_, set_plist_2(Sc, X, Y)))); \
      }}									 \
    while (0)

/* hash_table_equal/equivalent, let_equal/equivalent and exact_complex_* stay
 *   in s7.c (see s7_object_equal.h). */
bool scheme_strings_are_equal(s7_pointer x, s7_pointer y);

/* set_clist_2 is static in s7.c but exposed for c_objects_are_equal. */
s7_pointer set_clist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);

/* numbers_are_eqv is defined in s7.c (numeric region); used by s7_is_eqv. */
bool numbers_are_eqv(s7_scheme *sc, s7_pointer x, s7_pointer y);

/* the equals[]/equivalents[] dispatch tables and init_equals live here; the
 *   hash-table region in s7.c reads them via the extern declarations in
 *   s7_object_equal.h. */
bool (*equals[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool (*equivalents[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);

/* -------------------------------- eq? eqv? equal? equivalent? -------------------------------- */
bool s7_is_eq(s7_pointer obj1, s7_pointer obj2)
{
  return((obj1 == obj2) ||                                     /* so floats and NaNs might be eq? but not eqv? */
	 ((is_unspecified(obj1)) && (is_unspecified(obj2))));  /* this is needed because this function is used by s7_b_pp */
}

s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer obj1, s7_pointer obj2)
{
  return(make_boolean(sc, ((obj1 == obj2) || ((is_unspecified(obj1)) && (is_unspecified(obj2))))));
}

/* g_is_eq migrated to s7_scheme_predicate.c */

bool s7_is_eqv(s7_scheme *sc, s7_pointer x, s7_pointer y)
{
  if (type(x) != type(y)) return(false);
  if ((x == y) && (!is_number(x)))         /* if x is NaN, x == y doesn't mean (eqv? x y) */
    return(true);                          /* x == y means (let ((x "a")) (let ((y x)) (eqv? x y))) is #t */
  if (is_number(x)) return(numbers_are_eqv(sc, x, y));
  if (is_unspecified(x)) return(true);     /* types are the same so we know y is also unspecified */
  return(false);
}

/* g_is_eqv migrated to s7_scheme_predicate.c */

s7_pointer is_eqv_p_pp(s7_scheme *sc, s7_pointer obj1, s7_pointer obj2) {return(make_boolean(sc, s7_is_eqv(sc, obj1, obj2)));}

bool floats_are_equivalent(s7_scheme *sc, s7_double x, s7_double y)
{
  s7_double diff;
  if (x == y) return(true);
  diff = fabs(x - y);
  if (diff <= sc->equivalent_float_epsilon) return(true);
  return((is_NaN(x)) && (is_NaN(y)));
}


static bool eq_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *unused_ci) {return(x == y);}

static bool symbol_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) /* symbol equal uses eq -- should it check keywords as below? */
{
  if (x == y) return(true);
  if (!is_symbol(y)) return(false);
  if (is_keyword(y))
    return((is_keyword(x)) && (keyword_symbol(x) == keyword_symbol(y))); /* (equivalent? key: :key) -> #t */
  if (is_keyword(x)) return(false);
  return((is_slot(global_slot(x))) &&                 /* the optimizer can replace the original symbol with its value */
	 (is_syntax(global_value(x))) &&
	 (is_slot(global_slot(y))) &&
	 (is_syntax(global_value(y))) &&
	 (syntax_symbol(global_value(x)) == syntax_symbol(global_value(y))));
}

static bool unspecified_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return(is_unspecified(y));
}

static bool undefined_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return((x == y) ||
	 ((is_undefined(y)) && (undefined_name_length(x) == undefined_name_length(y)) &&
	  (safe_strcmp(undefined_name(x), undefined_name(y)))));
}

bool is_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return((*(equals[type(x)]))(sc, x, y, ci));
}

bool is_equivalent_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return((*(equivalents[type(x)]))(sc, x, y, ci));
}

static bool c_pointer_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  shared_info_t *nci = ci;
  if (x == y) return(true);
  if (!s7_is_c_pointer(y)) return(false);
  if (c_pointer(x) != c_pointer(y)) return(false);
  if (c_pointer_type(x) != c_pointer_type(y))
    {
      if (!nci) nci = clear_shared_info(sc->circle_info);
      if (!is_equivalent_1(sc, c_pointer_type(x), c_pointer_type(y), nci))
	return(false);
    }
  if (c_pointer_info(x) != c_pointer_info(y))
    {
      if (!nci) nci = clear_shared_info(sc->circle_info);
      if (!is_equivalent_1(sc, c_pointer_info(x), c_pointer_info(y), nci))
	return(false);
    }
  return(true);
}

static bool c_pointer_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  shared_info_t *nci = ci;
  if (x == y) return(true);
  if (!s7_is_c_pointer(y)) return(false);
  if (c_pointer(x) != c_pointer(y)) return(false);
  if (c_pointer_type(x) != c_pointer_type(y))
    {
      if (!nci) nci = clear_shared_info(sc->circle_info);
      if (!is_equal_1(sc, c_pointer_type(x), c_pointer_type(y), nci))
	return(false);
    }
  if (c_pointer_info(x) != c_pointer_info(y))
    {
      if (!nci) nci = clear_shared_info(sc->circle_info);
      if (!is_equal_1(sc, c_pointer_info(x), c_pointer_info(y), nci))
	return(false);
    }
  return(true);
}

static bool string_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return((is_string(y)) && (scheme_strings_are_equal(x, y)));
}

static bool syntax_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  return((is_syntax(y)) && (syntax_symbol(x) == syntax_symbol(y)));
}

static bool port_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return(x == y);}

static bool port_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (x == y) return(true);
  if (type(x) != type(y)) return(false);
  if ((port_is_closed(x)) && (port_is_closed(y))) return(true);
  if ((port_is_closed(x)) || (port_is_closed(y))) return(false); /* if either is closed, port_port (below) might be null */
  if (port_type(x) != port_type(y)) return(false);
  switch (port_type(x))
    {
    case string_port:
      return((port_position(x) == port_position(y)) &&
	     (port_data_size(x) == port_data_size(y)) &&
	     (local_strncmp((const char *)port_data(x), (const char *)port_data(y), (is_input_port(x)) ? port_data_size(x) : port_position(x))));

    case file_port:
      if (!local_strncmp((const char *)port_filename(x), (const char *)port_filename(y), port_filename_length(x))) return(false);
      if (is_input_port(x)) return(port_position(x) == port_position(y));
#if MS_WINDOWS
      return(false);
#else
      return(ftell(port_file(x)) == ftell(port_file(y)));
#endif
    case function_port:
      if (is_input_port(x))
	return(port_input_function(x) == port_input_function(y));
      return(port_output_function(x) == port_output_function(y));
    }
  return(false);
}


bool c_objects_are_equal(s7_scheme *sc, s7_pointer a, s7_pointer b, shared_info_t *ci)
{
  s7_pointer (*to_list)(s7_scheme *sc, s7_pointer args);
  shared_info_t *nci = ci;

  if (a == b)
    return(true);
  if (!is_c_object(b))
    return(false);
  if (c_object_type(a) != c_object_type(b))
    return(false);
  if (c_object_equal(sc, a))
    return(((*(c_object_equal(sc, a)))(sc, set_clist_2(sc, a, b))) != sc->F);
  if (c_object_eql(sc, a))
    return((*(c_object_eql(sc, a)))(c_object_value(a), c_object_value(b)));

  to_list = c_object_to_list(sc, a);
  if (!to_list)
    return(false);
  if (ci)
    {
      if (equal_ref(sc, a, b, ci)) return(true); /* and nci == ci above */
    }
  else nci = clear_shared_info(sc->circle_info);
  {
    s7_pointer pa = to_list(sc, set_plist_1(sc, a));
    s7_pointer pb = to_list(sc, set_plist_1(sc, b));
    for (; is_pair(pa) && (is_pair(pb)); pa = cdr(pa), pb = cdr(pb))
      if (!is_equal_1(sc, car(pa), car(pb), nci))
	return(false);
    return(pa == pb); /* presumably both are nil if successful */
  }
}


bool c_objects_are_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  check_equivalent_method(sc, x, y);
  if (c_object_equivalent(sc, x))
    return(((*(c_object_equivalent(sc, x)))(sc, set_plist_2(sc, x, y))) != sc->F);
  return(c_objects_are_equal(sc, x, y, ci));
}


static bool closure_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (x == y)
    return(true);
  if (type(x) != type(y))
    return(false);
  if ((has_active_methods(sc, x)) &&
      (has_active_methods(sc, y)))
    {
      s7_pointer equal_func = find_method(sc, closure_let(x), sc->is_equal_symbol);
      if (equal_func != sc->undefined)
	return(s7_boolean(sc, s7_apply_function(sc, equal_func, set_plist_2(sc, x, y))));
    }
  return(false);
}

static bool closure_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (x == y)
    return(true);
  if (type(x) != type(y))
    return(false);
  if (has_active_methods(sc, y))
    check_equivalent_method(sc, x, y);
  /* not sure about this -- we can't simply check let_equal(closure_let(x), closure_let(y))
   *   because locally defined constant functions on the second pass find the outer let.
   */
  return((is_equivalent_1(sc, closure_pars(x), closure_pars(y), ci)) &&
	 (is_equivalent_1(sc, closure_body(x), closure_body(y), ci)));
}

static bool pair_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (x == y)
    return(true);
  if (!is_pair(y))
    return(false);
  if (!ci)
    ci = clear_shared_info(sc->circle_info);
  else
    if (inline_equal_ref(sc, x, y, ci))
      return(true);
  if (!is_equal_1(sc, car(x), car(y), ci)) return(false);
  {
    s7_pointer px, py;
    for (px = cdr(x), py = cdr(y); (is_pair(px)) && (is_pair(py)); px = cdr(px), py = cdr(py))
      {
	if (!is_equal_1(sc, car(px), car(py), ci)) return(false);
	if (inline_equal_ref(sc, px, py, ci)) return(true);
      }
    return((px == py) || (is_equal_1(sc, px, py, ci)));
  }
}

static bool pair_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (x == y)
    return(true);
  if (!is_pair(y))
    {
      check_equivalent_method(sc, y, x);
      return(false);
    }
  if (!ci)
    ci = clear_shared_info(sc->circle_info);
  else
    if (inline_equal_ref(sc, x, y, ci))
      return(true);
  if (!is_equivalent_1(sc, car(x), car(y), ci)) return(false);
  {
    s7_pointer px, py;
    for (px = cdr(x), py = cdr(y); (is_pair(px)) && (is_pair(py)); px = cdr(px), py = cdr(py))
      {
	if (!is_equivalent_1(sc, car(px), car(py), ci)) return(false);
	if (inline_equal_ref(sc, px, py, ci)) return(true);
      }
    return((px == py) || ((is_equivalent_1(sc, px, py, ci))));
  }
}

static bool vector_rank_match(s7_scheme *sc, s7_pointer x, s7_pointer y)
{
  s7_int x_dims;
  if (!vector_has_dimension_info(x))
    return((!vector_has_dimension_info(y)) || (vector_ndims(y) == 1));
  x_dims = vector_ndims(x);
  if (x_dims == 1)
    return((!vector_has_dimension_info(y)) || (vector_ndims(y) == 1));
  if ((!vector_has_dimension_info(y)) ||
      (x_dims != vector_ndims(y)))
    return(false);
  for (s7_int j = 0; j < x_dims; j++)
    if (vector_dimension(x, j) != vector_dimension(y, j))
      return(false);
  return(true);
}

static bool iv_equivalent(const s7_int *ex, const s7_int *ey, s7_int len)
{
  s7_int i = 0, left = len - 8;
  while (i <= left)
    LOOP_8(if (ex[i] != ey[i]) return(false); i++);
  for (; i < len; i++)
    if (ex[i] != ey[i])
      return(false);
  return(true);
}

static bool byte_vector_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y)
{
  const s7_int len = vector_length(x);
  const uint8_t *xp = byte_vector_bytes(x);
  const uint8_t *yp = byte_vector_bytes(y);
  for (s7_int i = 0; i < len; i++)
    if (xp[i] != yp[i])
      return(false);
  return(true);
}

static bool biv_equivalent(s7_pointer x, s7_pointer y)
{
  const s7_int len = vector_length(x);
  const uint8_t *xp = byte_vector_bytes(x);
  const s7_int *yp = int_vector_ints(y);
  for (s7_int i = 0; i < len; i++)
    if ((s7_int)(xp[i]) != yp[i])
      return(false);
  return(true);
}

static bool fv_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_int len)
{
  const s7_double *arr1 = float_vector_floats(x), *arr2 = float_vector_floats(y);
  const s7_double fudge = sc->equivalent_float_epsilon;
  if (fudge == 0.0)
    {
      for (s7_int i = 0; i < len; i++)
	if ((arr1[i] != arr2[i]) &&
	    ((!is_NaN(arr1[i])) || (!is_NaN(arr2[i]))))
	  return(false);
    }
  else
    if ((len & 0x3) == 0)
      for (s7_int i = 0; i < len; )
	LOOP_4(if (!floats_are_equivalent(sc, arr1[i], arr2[i])) return(false); i++);
    else
      for (s7_int i = 0; i < len; i++)
	if (!floats_are_equivalent(sc, arr1[i], arr2[i]))
	  return(false);
  return(true);
}

static bool cv_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_int len)
{
  const s7_complex *arr1 = complex_vector_complexes(x), *arr2 = complex_vector_complexes(y);
  const s7_double fudge = sc->equivalent_float_epsilon;
  if (fudge == 0.0)
    {
      for (s7_int i = 0; i < len; i++)
	if (((creal(arr1[i]) != creal(arr2[i])) || (cimag(arr1[i]) != cimag(arr2[i]))) &&
	    ((!is_NaN(creal(arr1[i]))) || (!is_NaN(creal(arr2[i]))) || (!is_NaN(cimag(arr1[i]))) || (!is_NaN(cimag(arr2[i])))))
	  return(false);
    }
  else
    if ((len & 0x3) == 0)
      for (s7_int i = 0; i < len; )
	LOOP_4(if ((!floats_are_equivalent(sc, creal(arr1[i]), creal(arr2[i]))) || (!floats_are_equivalent(sc, cimag(arr1[i]), cimag(arr2[i])))) return(false); i++);
    else
      for (s7_int i = 0; i < len; i++)
	if ((!floats_are_equivalent(sc, creal(arr1[i]), creal(arr2[i]))) || (!floats_are_equivalent(sc, cimag(arr1[i]), cimag(arr2[i]))))
	  return(false);
  return(true);
}

#define base_vector_equal(sc, x, y)			\
  do {							\
    if (x == y) return(true);				\
    len = vector_length(x);				\
    if (len != vector_length(y)) return(false);		\
    if (!vector_rank_match(sc, x, y)) return(false);	\
    if (len == 0) return(true);				\
  } while (0)

static bool vector_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  s7_int len;
  shared_info_t *nci = ci;

  if (!is_any_vector(y)) return(false);
  base_vector_equal(sc, x, y); /* sets len */
  if (type(x) != type(y))
    {
      if ((is_int_vector(x)) && (is_byte_vector(y)))
	return(biv_equivalent(y, x));
      if ((is_byte_vector(x)) && (is_int_vector(y)))
	return(biv_equivalent(x, y));
      for (s7_int i = 0; i < len; i++)
	if (!is_equal_1(sc, vector_getter(x)(sc, x, i), vector_getter(y)(sc, y, i), NULL)) /* this could be greatly optimized */
	  return(false);
      return(true);
    }
  if (!has_simple_elements(x))
    {
      if (ci)
	{
	  if (equal_ref(sc, x, y, ci)) return(true);
	}
      else nci = clear_shared_info(sc->circle_info);
    }
  /* splitting out the typed_vector_typer case is only slightly faster (5% and much trickier) */
  for (s7_int i = 0; i < len; i++)
    if (!is_equal_1(sc, vector_element(x, i), vector_element(y, i), nci))
      return(false);
  return(true);
}

static bool byte_vector_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  s7_int len;
  if (!is_byte_vector(y))
    return(vector_equal(sc, x, y, ci));
  base_vector_equal(sc, x, y);
  return(byte_vector_equal_1(sc, x, y));
}

static bool int_vector_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  s7_int len;
  if (!is_int_vector(y))
    return(vector_equal(sc, x, y, ci));
  base_vector_equal(sc, x, y);
  return(iv_equivalent(int_vector_ints(x), int_vector_ints(y), len));
}

static bool float_vector_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  s7_int len;
  if (!is_float_vector(y))
    return(vector_equal(sc, x, y, ci));
  base_vector_equal(sc, x, y);
  for (s7_int i = 0; i < len; i++)
    if (float_vector(x, i) != float_vector(y, i))
      return(false);
  return(true);
}

static bool complex_vector_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  s7_int len;
  if (!is_complex_vector(y))
    return(vector_equal(sc, x, y, ci));
  base_vector_equal(sc, x, y);
  for (s7_int i = 0; i < len; i++)
    if (complex_vector(x, i) != complex_vector(y, i))
      return(false);
  return(true);
}

static bool vector_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  /* if this is split like vector_equal above, remember it is called by iterator_equal_1 below */
  s7_int len;
  if (x == y)
    return(true);
  if (!is_any_vector(y))
    {
      check_equivalent_method(sc, y, x);
      return(false);
    }
  len = vector_length(x);
  if (len != vector_length(y)) return(false);
  if (len == 0) return(true); /* different from vector_equal, (equal? (make-vector '(0 1)) (make-vector '(1 0))): #f, but #t if equivalent? */
  if (!vector_rank_match(sc, x, y)) return(false);

  if (type(x) != type(y))
    {
      /* (equivalent? (make-int-vector 3 0) (make-vector 3 0)) -> #t
       * (equivalent? (make-float-vector 3 1.0) (vector 1 1 1)) -> #t
       */
      if ((is_int_vector(x)) && (is_byte_vector(y)))
	return(biv_equivalent(y, x));
      if ((is_byte_vector(x)) && (is_int_vector(y)))
	return(biv_equivalent(x, y));
      for (s7_int i = 0; i < len; i++)
	if (!is_equivalent_1(sc, vector_getter(x)(sc, x, i), vector_getter(y)(sc, y, i), NULL)) /* this could be greatly optimized */
	  return(false);
      return(true);
    }
  if (is_float_vector(x))
    return(fv_equivalent(sc, x, y, len));
  if (is_int_vector(x))
    return(iv_equivalent(int_vector_ints(x), int_vector_ints(y), len));
  if (is_byte_vector(x))
    return(byte_vector_equal_1(sc, x, y));
  if (is_complex_vector(x))
    return(cv_equivalent(sc, x, y, len));
  {
    shared_info_t *nci = ci;
    if (!has_simple_elements(x))
      {
	if (ci)
	  {
	    if (equal_ref(sc, x, y, ci)) return(true);
	  }
	else nci = clear_shared_info(sc->circle_info);
      }
    for (s7_int i = 0; i < len; i++)
      if (!is_equivalent_1(sc, vector_element(x, i), vector_element(y, i), nci))
	return(false);
  }
  return(true);
}

static bool iterator_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci, bool equivalent)
{
  s7_pointer x_seq, y_seq;

  if (x == y) return(true);
  if (!is_iterator(y)) return(false);
  x_seq = iterator_sequence(x);
  y_seq = iterator_sequence(y);

  switch (type(x_seq))
    {
    case T_STRING:
      return((is_string(y_seq)) &&
	     (iterator_position(x) == iterator_position(y)) &&
	     (iterator_length(x) == iterator_length(y)) &&
	     (string_equal(sc, x_seq, y_seq, ci)));

    case T_VECTOR: case T_INT_VECTOR: case T_BYTE_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
      return((is_any_vector(y_seq)) &&
	     (iterator_position(x) == iterator_position(y)) &&
	     (iterator_length(x) == iterator_length(y)) &&
	     ((equivalent) ? (vector_equivalent(sc, x_seq, y_seq, ci)) :
	      ((is_t_vector(x_seq)) ? (vector_equal(sc, x_seq, y_seq, ci)) :
	       ((is_float_vector(x_seq)) ? (float_vector_equal(sc, x_seq, y_seq, ci)) :
		((is_int_vector(x_seq)) ? (int_vector_equal(sc, x_seq, y_seq, ci)) :
		 ((is_byte_vector(x_seq)) ? (byte_vector_equal(sc, x_seq, y_seq, ci)) :
		  (complex_vector_equal(sc, x_seq, y_seq, ci))))))));

      /* iterator_next is a function (pair_iterate, iterator_finished etc) */
    case T_PAIR:
      if (iterator_next(x) != iterator_next(y)) return(false);     /* even if seqs are equal, one might be at end */
      if (equivalent)
	{
	  if (!pair_equivalent(sc, x_seq, y_seq, ci))
	    return(false);
	}
      else
	if (!pair_equal(sc, x_seq, y_seq, ci))
	  return(false);
      {
	s7_pointer xs, ys;
	for (xs = x_seq, ys = y_seq; is_pair(xs) && is_pair(ys); xs = cdr(xs), ys = cdr(ys))
	  if (xs == iterator_current(x))
	    return(ys == iterator_current(y));
	return(is_null(xs) && is_null(ys));
      }
    case T_NIL:                                                    /* (make-iterator #()) works, so () should too */
      return(is_null(y_seq));   /* perhaps for equivalent case, check position in y as well as pair(seq(y))? */

    case T_C_OBJECT:
      if ((is_c_object(y_seq)) &&
	  (iterator_position(x) == iterator_position(y)) &&
	  (iterator_length(x) == iterator_length(y)))
	{
	  if (equivalent)
	    return(c_objects_are_equivalent(sc, x_seq, y_seq, ci));
	  return(c_objects_are_equal(sc, x_seq, y_seq, ci));
	}
      return(false);

    case T_LET:
      if (!is_let(y_seq)) return(false);
      if (x_seq == sc->rootlet)
	{
	  if (y_seq != sc->rootlet) return(false);
	  return(iterator_position(x) == iterator_position(y));
	}
      if (x_seq == sc->starlet)
	{
	  if (y_seq != sc->starlet) return(false);
	  return(iterator_position(x) == iterator_position(y));
	}
      if (equivalent)
	{
	  if (!let_equivalent(sc, x_seq, y_seq, ci))
	    return(false);
	}
      else
	if (!let_equal(sc, x_seq, y_seq, ci))
	  return(false);

      /* let_iterator_slot will be NULL at end */
      if (is_slot_end(let_iterator_slot(x))) return(is_slot_end(let_iterator_slot(y)));
      if (is_slot_end(let_iterator_slot(y))) return(false); /* not needed but seems clearer */
      {
	s7_pointer xs, ys;
	for (xs = let_slots(x_seq), ys = let_slots(y_seq); is_not_slot_end(xs) && is_not_slot_end(ys); xs = next_slot(xs), ys = next_slot(ys))
	  if (xs == let_iterator_slot(x))
	    return(ys == let_iterator_slot(y));
	return(is_slot_end(xs) && is_slot_end(ys));
      }
    case T_HASH_TABLE:
      if (!is_hash_table(y_seq)) return(false);
      if (hash_table_entries(x_seq) != hash_table_entries(y_seq)) return(false);
      if (hash_table_entries(x_seq) == 0) return(true);
      if (iterator_position(x) != iterator_position(y)) return(false);
      if (!equivalent) return(hash_table_equal(sc, x_seq, y_seq, ci));
      return(hash_table_equivalent(sc, x_seq, y_seq, ci));

    case T_CLOSURE: case T_CLOSURE_STAR:
      return(x_seq == y_seq); /* or closure_equal/equivalent? */

    default: break;
    }
  return(false);
}

static bool iterator_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)      {return(iterator_equal_1(sc, x, y, ci, false));}
static bool iterator_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return(iterator_equal_1(sc, x, y, ci, true));}


static bool integer_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (is_t_integer(y))
    return(integer(x) == integer(y));
  return(false);
}

/* apparently ratio_equal is predefined in g++ -- name collision on mac */
static bool fraction_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (is_t_ratio(y))
    return((numerator(x) == numerator(y)) &&
	   (denominator(x) == denominator(y)));
  return(false);
}

static bool real_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (is_t_real(y))
    return((real(x) == real(y)) && (!signbit(real(x)) == !signbit(real(y))));
  return(false);
}

static bool complex_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci)
{
  if (is_t_complex(y))
    return((real_part(x) == real_part(y)) && (!signbit(real_part(x)) == !signbit(real_part(y))) &&
	   (imag_part(x) == imag_part(y)) && (!signbit(imag_part(x)) == !signbit(imag_part(y))));
  return(false);
}


bool c_function_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return((is_c_function(y)) && (c_function_data(x) == c_function_data(y)));}
static bool c_macro_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) {return((is_c_macro(y)) && (c_macro_data(x) == c_macro_data(y)));}

void init_equals(void)
{
  for (int32_t i = 0; i < NUM_TYPES; i++) {equals[i] = eq_equal; equivalents[i] = eq_equal;}
  equals[T_BACRO] =             closure_equal;
  equals[T_BACRO_STAR] =        closure_equal;
  equals[T_BYTE_VECTOR] =       byte_vector_equal;
  equals[T_CLOSURE] =           closure_equal;
  equals[T_CLOSURE_STAR] =      closure_equal;
  equals[T_COMPLEX] =           complex_equal;
  equals[T_EXACT_COMPLEX] =     exact_complex_equal;
  equals[T_C_MACRO] =           c_macro_equal;
  equals[T_C_FUNCTION] =        c_function_equal;
  equals[T_C_RST_NO_REQ_FUNCTION] = c_function_equal;
  equals[T_C_OBJECT] =          c_objects_are_equal;
  equals[T_C_POINTER] =         c_pointer_equal;
  equals[T_FLOAT_VECTOR] =      float_vector_equal;
  equals[T_COMPLEX_VECTOR] =    complex_vector_equal;
  equals[T_HASH_TABLE] =        hash_table_equal;
  equals[T_INPUT_PORT] =        port_equal;
  equals[T_INTEGER] =           integer_equal;
  equals[T_INT_VECTOR] =        int_vector_equal;
  equals[T_ITERATOR] =          iterator_equal;
  equals[T_LET] =               let_equal;
  equals[T_MACRO] =             closure_equal;
  equals[T_MACRO_STAR] =        closure_equal;
  equals[T_OUTPUT_PORT] =       port_equal;
  equals[T_PAIR] =              pair_equal;
  equals[T_RANDOM_STATE] =      random_state_equal;
  equals[T_RATIO] =             fraction_equal;
  equals[T_REAL] =              real_equal;
  equals[T_STRING] =            string_equal;
  equals[T_SYMBOL] =            eq_equal;
  equals[T_SYNTAX] =            syntax_equal;
  equals[T_UNDEFINED] =         undefined_equal;
  equals[T_UNSPECIFIED] =       unspecified_equal;
  equals[T_VECTOR] =            vector_equal;

  equivalents[T_BACRO] =        closure_equivalent;
  equivalents[T_BACRO_STAR] =   closure_equivalent;
  equivalents[T_BYTE_VECTOR] =  vector_equivalent;
  equivalents[T_CLOSURE] =      closure_equivalent;
  equivalents[T_CLOSURE_STAR] = closure_equivalent;
  equivalents[T_COMPLEX] =      complex_equivalent;
  equivalents[T_EXACT_COMPLEX] = exact_complex_equivalent;
  equivalents[T_C_MACRO] =      c_macro_equal;
  equivalents[T_C_FUNCTION] =   c_function_equal;
  equivalents[T_C_RST_NO_REQ_FUNCTION] = c_function_equal;
  equivalents[T_C_OBJECT] =     c_objects_are_equivalent;
  equivalents[T_C_POINTER] =    c_pointer_equivalent;
  equivalents[T_FLOAT_VECTOR] = vector_equivalent;
  equivalents[T_COMPLEX_VECTOR] = vector_equivalent;
  equivalents[T_HASH_TABLE] =   hash_table_equivalent;
  equivalents[T_INPUT_PORT] =   port_equivalent;
  equivalents[T_INTEGER] =      integer_equivalent;
  equivalents[T_INT_VECTOR] =   vector_equivalent;
  equivalents[T_ITERATOR] =     iterator_equivalent;
  equivalents[T_LET] =          let_equivalent;
  equivalents[T_MACRO] =        closure_equivalent;
  equivalents[T_MACRO_STAR] =   closure_equivalent;
  equivalents[T_OUTPUT_PORT] =  port_equivalent;
  equivalents[T_PAIR] =         pair_equivalent;
  equivalents[T_RANDOM_STATE] = random_state_equal;
  equivalents[T_RATIO] =        fraction_equivalent;
  equivalents[T_REAL] =         real_equivalent;
  equivalents[T_STRING] =       string_equal;
  equivalents[T_SYMBOL] =       symbol_equivalent;
  equivalents[T_SYNTAX] =       syntax_equal;
  equivalents[T_UNDEFINED] =    undefined_equal;
  equivalents[T_UNSPECIFIED] =  unspecified_equal;
  equivalents[T_VECTOR] =       vector_equivalent;
}

bool s7_is_equal(s7_scheme *sc, s7_pointer x, s7_pointer y) {return((*(equals[type(x)]))(sc, x, y, NULL));}
bool s7_is_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y) {return((*(equivalents[type(x)]))(sc, x, y, NULL));}

/* g_is_equal and g_is_equivalent are now in s7_scheme_predicate.c */

s7_pointer is_equal_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b)      {return((is_equal_1(sc, a, b, NULL)) ? sc->T : sc->F);}
s7_pointer is_equivalent_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b) {return((is_equivalent_1(sc, a, b, NULL)) ? sc->T : sc->F);}
