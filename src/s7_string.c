/* s7_string.c - extracted from s7.c

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_internal_helpers.h"
#define is_constant(sc, p) ((type(p) != T_SYMBOL) || (is_constant_symbol(sc, p)))
#include "s7_gc.h"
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
#include "s7_string.h"
#include "s7_port.h"


#define local_memset(s, v, n) memset(s, v, n)


static Inline s7_pointer inline_make_empty_string(s7_scheme *sc, s7_int len, char fill);
static s7_int pair_length_1(s7_scheme *sc, s7_pointer seq);
static s7_int cobj_len(s7_scheme *sc, s7_pointer seq);
static void check_for_substring_temp(s7_scheme *sc, s7_pointer expr);
static bool is_string_via_method(s7_scheme *sc, s7_pointer obj);
static int32_t scheme_strcasecmp(s7_pointer s1, s7_pointer s2);
static s7_pointer check_rest_are_strings(s7_scheme *sc, s7_pointer sym, s7_pointer x, s7_pointer args);

/* -------------------------------- strings -------------------------------- */
bool s7_is_string(s7_pointer p) {return(is_string(p));}

s7_int s7_string_length(s7_pointer str) {return(string_length(str));}



s7_pointer wrap_string(s7_scheme *sc, const char *str, s7_int len)
{
  const s7_pointer temp_str = car(sc->string_wrappers);
#if S7_DEBUGGING
  if ((full_type(temp_str) & (~T_GC_MARK)) != (T_STRING | T_UNHEAP | T_SAFE_PROCEDURE))
    fprintf(stderr, "%s[%d]: %s\n", __func__, __LINE__, describe_type_bits(sc, temp_str));
  sc->string_wrapper_allocs++;
#endif
  sc->string_wrappers = cdr(sc->string_wrappers);
  string_value(temp_str) = (char *)str;
  string_length(temp_str) = len;
  return(temp_str);
}

s7_pointer s7_make_string_wrapper(s7_scheme *sc, const char *str) {return(wrap_string(sc, str, safe_strlen(str)));}
s7_pointer s7_make_string_wrapper_with_length(s7_scheme *sc, const char *str, s7_int len) {return(wrap_string(sc, str, len));}

static Inline s7_pointer inline_make_empty_string(s7_scheme *sc, s7_int len, char fill)
{
  s7_pointer new_string;
  block_t *b;
  if (len == 0) return(nil_string);
  new_cell(sc, new_string, T_STRING);
  b = inline_mallocate(sc, len + 1);
  string_block(new_string) = b;
  string_value(new_string) = (char *)block_data(b);
  if (fill != '\0')
    local_memset((void *)(string_value(new_string)), fill, len);
  string_value(new_string)[len] = 0;
  string_hash(new_string) = 0;
  string_length(new_string) = len;
  add_string(sc, new_string);
  return(new_string);
}

s7_pointer make_empty_string(s7_scheme *sc, s7_int len, char fill) {return(inline_make_empty_string(sc, len, fill));}

s7_pointer s7i_make_empty_string(s7_scheme *sc, s7_int len, char fill)
{
  return(make_empty_string(sc, len, fill));
}

s7_int s7i_max_string_length(s7_scheme *sc)
{
  return(sc->max_string_length);
}

s7_int s7i_max_vector_length(s7_scheme *sc)
{
  return(sc->max_vector_length);
}

s7_int s7i_max_list_length(s7_scheme *sc)
{
  return(sc->max_list_length);
}

s7_pointer s7_make_string(s7_scheme *sc, const char *str)
{
  s7_int len = safe_strlen(str);
  return((len > 0) ? make_string_with_length(sc, str, len) : nil_string);
}

char *make_semipermanent_c_string(s7_scheme *sc, const char *str) /* strcpy but avoid malloc */
{
  s7_int len = safe_strlen(str);
  char *new_str = (char *)permalloc(sc, len + 1);
  memcpy((void *)new_str, (const void *)str, len);
  new_str[len] = 0;
  return(new_str);
}

s7_pointer s7_make_semipermanent_string(s7_scheme *sc, const char *str) /* for (s7) string permanent within one s7 instance (freed upon s7_free) */
{
  s7_pointer new_string;
  s7_int len;
  if (!str) return(nil_string);
  new_string = alloc_pointer(sc);
  set_full_type(new_string, T_STRING | T_IMMUTABLE | T_UNHEAP);
  set_optimize_op(new_string, OP_CONSTANT);
  len = safe_strlen(str);
  string_length(new_string) = len;
  string_block(new_string) = NULL;
  string_value(new_string) = (char *)permalloc(sc, len + 1);
  memcpy((void *)string_value(new_string), (const void *)str, len);
  string_value(new_string)[len] = 0;
  string_hash(new_string) = 0;
  return(new_string);
}

s7_pointer make_permanent_string(const char *str, s7_int len)     /* for (s7) strings outside all s7 GC's */
{
  s7_pointer new_string = (s7_pointer)Malloc(sizeof(s7_cell)); /* was Calloc 22-May-25 */
  full_type(new_string) = T_STRING | T_IMMUTABLE | T_UNHEAP;   /* not set_full_type if calloc'd */
  set_optimize_op(new_string, OP_CONSTANT);
  string_length(new_string) = len;
  if ((S7_DEBUGGING) && (len != safe_strlen(str))) fprintf(stderr, "%s[%d]: strlen(%s) != %" ld64 "\n", __func__, __LINE__, str, safe_strlen(str));
  string_block(new_string) = NULL;
  string_value(new_string) = (char *)str;
  string_hash(new_string) = 0;
  return(new_string);
}

s7_pointer s7_make_permanent_string(s7_scheme *sc, const char *str) /* keep s7_scheme* arg for backwards compatibility */
{
  return(make_permanent_string(str, safe_strlen(str)));
}

void init_strings(void)
{
  nil_string = make_permanent_string("", 0);
  nil_string->tf.u64_type = T_STRING | T_UNHEAP; /* turn off T_IMMUTABLE? -- (copy str (make-string 0))! */
  set_optimize_op(nil_string, OP_CONSTANT);

  car_a_list_string = make_permanent_string("a pair whose car is also a pair", 31);
  cdr_a_list_string = make_permanent_string("a pair whose cdr is also a pair", 31);

  caar_a_list_string = make_permanent_string("a pair whose caar is also a pair", 32);
  cadr_a_list_string = make_permanent_string("a pair whose cadr is also a pair", 32);
  cdar_a_list_string = make_permanent_string("a pair whose cdar is also a pair", 32);
  cddr_a_list_string = make_permanent_string("a pair whose cddr is also a pair", 32);

  caaar_a_list_string = make_permanent_string("a pair whose caaar is also a pair", 33);
  caadr_a_list_string = make_permanent_string("a pair whose caadr is also a pair", 33);
  cadar_a_list_string = make_permanent_string("a pair whose cadar is also a pair", 33);
  caddr_a_list_string = make_permanent_string("a pair whose caddr is also a pair", 33);
  cdaar_a_list_string = make_permanent_string("a pair whose cdaar is also a pair", 33);
  cdadr_a_list_string = make_permanent_string("a pair whose cdadr is also a pair", 33);
  cddar_a_list_string = make_permanent_string("a pair whose cddar is also a pair", 33);
  cdddr_a_list_string = make_permanent_string("a pair whose cdddr is also a pair", 33);

  a_boolean_string =              make_permanent_string("a boolean", 9);
  a_byte_vector_string =          make_permanent_string("a byte-vector", 13);
  a_format_port_string =          make_permanent_string("#f, #t, (), or an open output port", 34);
  a_let_string =                  make_permanent_string("a let (an environment)", 22);
  a_list_string =                 make_permanent_string("a list", 6);
  a_non_constant_symbol_string =  make_permanent_string("a non-constant symbol", 21);
  a_non_negative_integer_string = make_permanent_string("a non-negative integer", 22);
  a_normal_procedure_string =     make_permanent_string("a normal procedure", 18);
  a_normal_real_string =          make_permanent_string("a normal real", 13);
  a_number_string =               make_permanent_string("a number", 8);
  a_procedure_or_a_macro_string = make_permanent_string("a procedure or a macro", 22);
  a_procedure_string =            make_permanent_string("a procedure", 11);
  a_proper_list_string =          make_permanent_string("a proper list", 13);
  a_random_state_object_string =  make_permanent_string("a random-state object", 21);
  a_rational_string =             make_permanent_string("an integer or a ratio", 21);
  a_sequence_string =             make_permanent_string("a sequence", 10);
  a_symbol_string =               make_permanent_string("a symbol", 8);
  a_thunk_string =                make_permanent_string("a thunk", 7);
  a_valid_radix_string =          make_permanent_string("it should be between 2 and 16", 29);
  an_association_list_string =    make_permanent_string("an association list", 19);
  an_eq_func_string =             make_permanent_string("a procedure that can take two arguments", 39);
  an_input_file_port_string =     make_permanent_string("an input file port", 18);
  an_input_port_string =          make_permanent_string("an input port", 13);
  an_input_string_port_string =   make_permanent_string("an input string port", 20);
  an_open_input_port_string =     make_permanent_string("an open input port", 18);
  an_open_output_port_string =    make_permanent_string("an open output port", 19);
  an_output_file_port_string =    make_permanent_string("an output file port", 19);
  an_output_port_or_f_string =    make_permanent_string("an output port or #f", 20);
  an_output_port_string =         make_permanent_string("an output port", 14);
  an_output_string_port_string =  make_permanent_string("an output string port", 21);
  an_unsigned_byte_string =       make_permanent_string("an unsigned byte", 16);
  cant_bind_immutable_string =    make_permanent_string("~A: can't bind an immutable object: ~S", 38);
  immutable_error_string =        make_permanent_string("can't ~S ~S (it is immutable)", 29);
  intermediate_too_large_string = make_permanent_string("intermediate result is too large", 32);
  it_is_infinite_string =         make_permanent_string("it is infinite", 14);
  it_is_nan_string =              make_permanent_string("NaN usually indicates a numerical error", 39);
  it_is_negative_string =         make_permanent_string("it is negative", 14);
  it_is_too_large_string =        make_permanent_string("it is too large", 15);
  it_is_too_small_string =        make_permanent_string("it is less than the start position", 34);
  parameter_set_twice_string =    make_permanent_string("parameter set twice, ~S in ~S", 29);
  result_is_too_large_string =    make_permanent_string("result is too large", 19);
  something_applicable_string =   make_permanent_string("a procedure or something applicable", 35);
  too_many_indices_string =       make_permanent_string("too many indices", 16);
#if !HAVE_COMPLEX_NUMBERS
  no_complex_numbers_string =     make_permanent_string("this version of s7 does not support complex numbers", 51);
#endif
  keyword_value_missing_string =  make_permanent_string("~A: keyword argument's value is missing: ~S in ~S", 49);

  format_string_1 = make_permanent_string("format: ~S ~{~S~^ ~}: ~A", 24);
  format_string_2 = make_permanent_string("format: ~S: ~A", 14);
  format_string_3 = make_permanent_string("format: ~S ~{~S~^ ~}~&~NT^: ~A", 30);
  format_string_4 = make_permanent_string("format: ~S~&~NT^: ~A", 20);

  too_many_arguments_string = make_permanent_string("~S: too many arguments: ~A", 26);
  not_enough_arguments_string = make_permanent_string("~S: not enough arguments: ~A", 28);
}


/* -------------------------------- make-string -------------------------------- */
s7_pointer s7_make_string_with_length(s7_scheme *sc, const char *str, s7_int len) {return(make_string_with_length(sc, str, len));}

s7_pointer make_string_p_i(s7_scheme *sc, s7_int len)
{
  if (len == 0) return(nil_string);
  if (len < 0)
    out_of_range_error_nr(sc, sc->make_string_symbol, int_one, wrap_integer(sc, len), it_is_negative_string);
  if (len > sc->max_string_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "make-string length argument ~D is greater than (*s7* 'max-string-length), ~D", 76),
			 wrap_integer(sc, len), wrap_integer(sc, sc->max_string_length)));
  return(make_empty_string(sc, len, '\0'));
}


#if !WITH_PURE_S7
/* -------------------------------- string-length -------------------------------- */

s7_int string_length_i_7p(s7_scheme *sc, s7_pointer str)
{
  if (!is_string(str))
    return(integer(method_or_bust_p(sc, str, sc->string_length_symbol, sc->type_names[T_STRING])));
  return(string_length(str));
}
#endif


/* -------------------------------- string-ref -------------------------------- */

/* -------------------------------- string-append -------------------------------- */
s7_pointer c_object_length(s7_scheme *sc, s7_pointer obj);

bool sequence_is_empty(s7_scheme *sc, s7_pointer seq) /* "is_empty" is taken by C++?? */
{
  switch (type(seq))
    {
    case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
    case T_VECTOR:     return(vector_length(seq) == 0);
    case T_NIL:        return(true);
    case T_PAIR:       return(false);
    case T_STRING:     return(string_length(seq) == 0);
    case T_HASH_TABLE: return(hash_table_entries(seq) == 0);
    case T_C_OBJECT:   return(s7_is_eqv(sc, c_object_length(sc, seq), int_zero));
    case T_LET:        if (seq != sc->rootlet) return(!is_not_slot_end(let_slots(seq))); /* (append (rootlet) #f) */
    default:           return(false);
    }
}

static s7_int pair_length_1(s7_scheme *sc, s7_pointer seq)
{
  s7_int len = s7_list_length(sc, seq);
  return((len == 0) ? -1 : len);
}

static s7_int cobj_len(s7_scheme *sc, s7_pointer seq)
{
  s7_pointer len = c_object_length(sc, seq);
  if (s7_is_integer(len))
    return(s7_integer_clamped_if_gmp(sc, len));
  return(-1);
}

s7_int sequence_length(s7_scheme *sc, s7_pointer seq)
{
  switch (type(seq))
    {
    case T_PAIR:        return(pair_length_1(sc, seq));
    case T_NIL:         return(0);
    case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
    case T_VECTOR:      return(vector_length(seq));
    case T_STRING:      return(string_length(seq));
    case T_HASH_TABLE:  return(hash_table_entries(seq));
    case T_LET:         return(let_length(sc, seq));
    case T_C_OBJECT:    return(cobj_len(sc, seq));
    default:            return(-1);
    }
}

bool s7i_is_sequence(s7_pointer p)
{
  return(is_sequence(p));
}

bool s7i_sequence_is_empty(s7_scheme *sc, s7_pointer seq)
{
  return(sequence_is_empty(sc, seq));
}

s7_int s7i_sequence_length(s7_scheme *sc, s7_pointer seq)
{
  return(sequence_length(sc, seq));
}

/* length and copy moved to src/s7_object_sequence.c; declarations used by
 *   the rest of s7.c are listed below (mirrored in s7_object_sequence.h). */
void init_length_functions(void);
s7_pointer pair_length(s7_scheme *sc, s7_pointer a);
s7_pointer str_length(s7_scheme *sc, s7_pointer str);
s7_pointer copy_p_p(s7_scheme *sc, s7_pointer source);
s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args);
s7_pointer g_length(s7_scheme *sc, s7_pointer args);



s7_pointer string_append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  check_for_substring_temp(sc, expr);
  return((args == 2) ? sc->string_append_2 : func);
}


/* -------------------------------- substring -------------------------------- */
s7_pointer start_and_end(s7_scheme *sc, s7_pointer caller, s7_pointer args, int32_t position, s7_pointer index_args, s7_int *start, s7_int *end)
{
  /* we assume that *start=0 and *end=length, that end is "exclusive", return sc->unused if method called but wants to indicate that it gives up -- is this useful?? */
  const s7_pointer pstart = car(index_args);
  s7_int index;

  if (!s7_is_integer(pstart))
    return(method_or_bust(sc, pstart, caller, args, sc->type_names[T_INTEGER], position));
  index = s7_integer_clamped_if_gmp(sc, pstart);
  if ((index < 0) ||
      (index > *end)) /* *end == length here */
    out_of_range_error_nr(sc, caller, small_int(position), pstart, (index < 0) ? it_is_negative_string : it_is_too_large_string);
  *start = index;

  if (is_pair(cdr(index_args)))
    {
      const s7_pointer pend = cadr(index_args);
      if (!s7_is_integer(pend))
	return(method_or_bust(sc, pend, caller, args, sc->type_names[T_INTEGER], position + 1));
      index = s7_integer_clamped_if_gmp(sc, pend);
      if ((index < *start) ||
	  (index > *end))
	out_of_range_error_nr(sc, caller, small_int(position + 1), pend, (index < *start) ? it_is_too_small_string : it_is_too_large_string);
      *end = index;
    }
  return(sc->unused);
}


static void check_for_substring_temp(s7_scheme *sc, s7_pointer expr)
{
  int32_t substrs = 0;
  /* don't use substring_uncopied for arg if arg is returned: (reverse! (write-string (substring x ...))) */
  for (s7_pointer p = cdr(expr); is_pair(p); p = cdr(p))
    {
      const s7_pointer arg = car(p);
      if ((is_pair(arg)) &&
	  (is_symbol(car(arg))) &&
	  (is_safely_optimized(arg)) &&
	  (has_fn(arg)))
	{
	  if (fn_proc(arg) == g_substring)
	    {
	      if (substrs < NUM_STRING_WRAPPERS)
		set_class_and_fn_proc(arg, sc->substring_uncopied);
	      substrs++;
	    }
	  else
	    if (fn_proc(arg) == g_symbol_to_string)
	      set_class_and_fn_proc(arg, sc->symbol_to_string_uncopied);
	    else
	      if ((fn_proc(arg) == g_get_output_string) && (is_null(cddr(arg))))
		set_class_and_fn_proc(arg, sc->get_output_string_uncopied);
	}}
}

s7_pointer string_substring_chooser(s7_scheme *sc, s7_pointer func, int32_t unused_args, s7_pointer expr)
{
  /* used by several string functions */
  check_for_substring_temp(sc, expr);
  return(func);
}


/* -------------------------------- string-copy -------------------------------- */

s7_pointer string_copy_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if (args == 1) check_for_substring_temp(sc, expr);
  return(func);
}


/* -------------------------------- string comparisons -------------------------------- */
int32_t scheme_strcmp(s7_pointer s1, s7_pointer s2)
{
  /* tricky here because str[i] must be treated as unsigned: (string<? (string (integer->char #xf0)) (string (integer->char #x70)))
   *   and null or lack thereof does not say anything about the string end
   */
  const size_t len1 = (size_t)string_length(s1);
  const size_t len2 = (size_t)string_length(s2);
  const size_t len = (len1 > len2) ? len2 : len1;
  const char *str1 = string_value(s1);
  const char *str2 = string_value(s2);

  if (len < sizeof(size_t))
    for (size_t i = 0; i < len; i++)
      {
	if ((uint8_t)(str1[i]) < (uint8_t )(str2[i]))
	  return(-1);
	if ((uint8_t)(str1[i]) > (uint8_t)(str2[i]))
	  return(1);
      }
  else
    {
      /* this algorithm from stackoverflow(?), with various changes (original did not work for large strings, etc) */
      size_t i = 0, last = len / sizeof(size_t);
      for (const size_t *ptr1 = (size_t *)str1, *ptr2 = (size_t *)str2; i < last; i++)
	if (ptr1[i] != ptr2[i])
	  break;
      for (size_t pos = i * sizeof(size_t); pos < len; pos++)
	{
	  if ((uint8_t)str1[pos] < (uint8_t)str2[pos]) return(-1);
	  if ((uint8_t)str1[pos] > (uint8_t)str2[pos]) return(1);
	}}
  if (len1 < len2)
    return(-1);
  return((len1 > len2) ? 1 : 0);
}

static bool is_string_via_method(s7_scheme *sc, s7_pointer obj)
{
  if (s7_is_string(obj))
    return(true);
  if (has_active_methods(sc, obj))
    {
      s7_pointer func = find_method_with_let(sc, obj, sc->is_string_symbol);
      if (func != sc->undefined)
	return(is_true(sc, s7_apply_function(sc, func, set_plist_1(sc, obj))));
    }
  return(false);
}

bool scheme_strings_are_equal(s7_pointer x, s7_pointer y)
{
  return((string_length(x) == string_length(y)) &&
	 (strings_are_equal_with_length(string_value(x), string_value(y), string_length(x)))); /* unaligned */
}

/* string comparison bridge functions */
int32_t s7i_scheme_strcmp(s7_pointer s1, s7_pointer s2) {return(scheme_strcmp(s1, s2));}
bool s7i_scheme_strings_are_equal(s7_pointer x, s7_pointer y) {return(scheme_strings_are_equal(x, y));}
bool s7i_is_string_via_method(s7_scheme *sc, s7_pointer obj) {return(is_string_via_method(sc, obj));}

s7_pointer s7i_method_or_bust_sym(s7_scheme *sc, s7_pointer obj, s7_pointer method_sym, s7_pointer args, s7_pointer typ, s7_int arg_pos)
{
  return(method_or_bust(sc, obj, method_sym, args, typ, (int32_t)arg_pos));
}

s7_pointer s7i_set_plist_1(s7_scheme *sc, s7_pointer x1) {return(set_plist_1(sc, x1));}
s7_pointer s7i_string_type_name(s7_scheme *sc) {return(sc->type_names[T_STRING]);}
s7_pointer s7i_character_type_name(s7_scheme *sc) {return(sc->type_names[T_CHARACTER]);}
void s7i_check_free_heap_size(s7_scheme *sc, s7_int size) {check_free_heap_size(sc, size);}
s7_pointer s7i_string_eq_symbol(s7_scheme *sc) {return(sc->string_eq_symbol);}
s7_pointer s7i_string_lt_symbol(s7_scheme *sc) {return(sc->string_lt_symbol);}
s7_pointer s7i_string_gt_symbol(s7_scheme *sc) {return(sc->string_gt_symbol);}
s7_pointer s7i_string_leq_symbol(s7_scheme *sc) {return(sc->string_leq_symbol);}
s7_pointer s7i_string_geq_symbol(s7_scheme *sc) {return(sc->string_geq_symbol);}
bool s7i_is_true(s7_scheme *sc, s7_pointer p) {return(is_true(sc, p));}
s7_pointer s7i_is_string_symbol(s7_scheme *sc) {return(sc->is_string_symbol);}
s7_pointer s7i_is_boolean_symbol(s7_scheme *sc) {return(sc->is_boolean_symbol);}
s7_pointer s7i_is_unspecified_symbol(s7_scheme *sc) {return(sc->is_unspecified_symbol);}
s7_pointer s7i_is_number_symbol(s7_scheme *sc) {return(sc->is_number_symbol);}
s7_pointer s7i_is_integer_symbol(s7_scheme *sc) {return(sc->is_integer_symbol);}
s7_pointer s7i_is_real_symbol(s7_scheme *sc) {return(sc->is_real_symbol);}
s7_pointer s7i_is_complex_symbol(s7_scheme *sc) {return(sc->is_complex_symbol);}
s7_pointer s7i_is_rational_symbol(s7_scheme *sc) {return(sc->is_rational_symbol);}
/* s7i_is_keyword_symbol migrated to s7_scheme_symbol.c (g_is_keyword uses sc->is_keyword_symbol directly) */
s7_pointer s7i_is_dilambda_symbol(s7_scheme *sc) {return(sc->is_dilambda_symbol);}
s7_pointer s7i_is_sequence_symbol(s7_scheme *sc) {return(sc->is_sequence_symbol);}
/* s7i_is_symbol_symbol migrated to s7_scheme_symbol.c (g_is_symbol uses sc->is_symbol_symbol directly) */
/* s7i_is_input_port_symbol migrated to s7_port.c (g_is_input_port uses sc->is_input_port_symbol directly) */
s7_pointer s7i_is_output_port_symbol(s7_scheme *sc) {return(sc->is_output_port_symbol);}
s7_pointer s7i_is_macro_symbol(s7_scheme *sc) {return(sc->is_macro_symbol);}
s7_pointer s7i_is_undefined_symbol(s7_scheme *sc) {return(sc->is_undefined_symbol);}
s7_pointer s7i_is_eof_object_symbol(s7_scheme *sc) {return(sc->is_eof_object_symbol);}
s7_pointer s7i_is_byte_symbol(s7_scheme *sc) {return(sc->is_byte_symbol);}
s7_pointer s7i_is_float_symbol(s7_scheme *sc) {return(sc->is_float_symbol);}
s7_pointer s7i_is_random_state_symbol(s7_scheme *sc) {return(sc->is_random_state_symbol);}
s7_pointer s7i_is_continuation_symbol(s7_scheme *sc) {return(sc->is_continuation_symbol);}
/* s7i_is_iterator_symbol migrated to s7_iterator.c (g_is_iterator uses sc->is_iterator_symbol directly) */
/* s7i_is_gensym_symbol migrated to s7_scheme_symbol.c (g_is_gensym uses sc->is_gensym_symbol directly) */
/* s7i_is_syntax_symbol migrated to s7_scheme_symbol.c (g_is_syntax uses sc->is_syntax_symbol directly) */
/* s7i_is_let_symbol migrated to s7_scheme_let.c (g_is_let uses sc->is_let_symbol directly) */
bool s7i_is_goto(s7_pointer p) {return(s7i_is_goto(p));}
bool s7i_is_constant(s7_scheme *sc, s7_pointer p) {return(is_constant(sc, p));}
/* s7i_is_c_object_symbol migrated to s7_c_object.c (g_is_c_object uses sc->is_c_object_symbol directly) */
s7_pointer s7i_help_symbol(s7_scheme *sc) {return(sc->help_symbol);}
bool s7i_is_undefined(s7_pointer p) {return(is_undefined(p));}
bool s7i_is_eof(s7_pointer p) {return(is_eof(p));}
bool s7i_is_t_real(s7_pointer p) {return(is_t_real(p));}
bool s7i_is_continuation(s7_pointer p) {return(s7i_is_continuation(p));}
const uint8_t *s7i_uppers_ptr(void) {return(uppers);}

/* bridge functions for s7_scheme_predicate.c migration */
/* s7i_has_methods migrated to s7_scheme_let.c (g_is_openlet uses has_methods macro directly) */
/* s7i_is_funclet migrated to s7_scheme_let.c (g_is_funclet uses is_funclet macro directly) */
/* s7i_is_maclet migrated to s7_scheme_let.c (g_is_funclet uses is_maclet macro directly) */
s7_pointer s7i_rootlet(s7_scheme *sc) {return(sc->rootlet);}
/* s7i_is_openlet_symbol migrated to s7_scheme_let.c (g_is_openlet uses sc->is_openlet_symbol directly) */
/* s7i_is_funclet_symbol migrated to s7_scheme_let.c (g_is_funclet uses sc->is_funclet_symbol directly) */

/* bridge functions for g_c_pointer_info and g_c_pointer_type migration */

/* bridge functions for g_tree_is_cyclic and g_type_of migration */
s7_pointer s7i_type_of(s7_scheme *sc, s7_pointer p) {return(sc->type_to_typers[type(p)]);}

s7_pointer string_equal_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  check_for_substring_temp(sc, expr);
  return((args == 2) ? ((is_string(caddr(expr))) ? sc->string_equal_2c : sc->string_equal_2) : func);
}

s7_pointer string_less_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  check_for_substring_temp(sc, expr);
  return((args == 2) ? sc->string_less_2 : func);
}

s7_pointer string_greater_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  check_for_substring_temp(sc, expr);
  return((args == 2) ? sc->string_greater_2 : func);
}


#if !WITH_PURE_S7
static int32_t scheme_strcasecmp(s7_pointer s1, s7_pointer s2)
{
  /* same as scheme_strcmp -- watch out for unwanted sign! and lack of trailing null (length sets string end).
   */
  const s7_int len1 = string_length(s1);
  const s7_int len2 = string_length(s2);
  const s7_int len = (len1 > len2) ? len2 : len1;
  const uint8_t *str1 = (const uint8_t *)string_value(s1);
  const uint8_t *str2 = (const uint8_t *)string_value(s2);

  for (s7_int i = 0; i < len; i++)
    {
      if (uppers[(int32_t)str1[i]] < uppers[(int32_t)str2[i]]) return(-1);
      if (uppers[(int32_t)str1[i]] > uppers[(int32_t)str2[i]]) return(1);
    }
  if (len1 < len2)
    return(-1);
  return((len1 > len2) ? 1 : 0);
}

bool scheme_strequal_ci(s7_pointer s1, s7_pointer s2)
{
  /* same as scheme_strcmp -- watch out for unwanted sign! */
  const s7_int len = string_length(s1);
  const s7_int len2 = string_length(s2);
  const uint8_t *str1, *str2;

  if (len != len2) return(false);
  str1 = (const uint8_t *)string_value(s1);
  str2 = (const uint8_t *)string_value(s2);
  for (s7_int i = 0; i < len; i++)
    if (uppers[(int32_t)str1[i]] != uppers[(int32_t)str2[i]])
      return(false);
  return(true);
}

static s7_pointer check_rest_are_strings(s7_scheme *sc, s7_pointer sym, s7_pointer x, s7_pointer args)
{
  for (s7_pointer strs = x; is_pair(strs); strs = cdr(strs))
    if (!is_string_via_method(sc, car(strs)))
      wrong_type_error_nr(sc, sym, position_of(strs, args), car(strs), sc->type_names[T_STRING]);
  return(sc->F);
}

#endif /* pure s7 */


/* -------------------------------- string-fill! -------------------------------- */

/* -------------------------------- string -------------------------------- */
const char *s7_string(s7_pointer str) {return(string_value(str));}

s7_pointer s7i_string_1(s7_scheme *sc, s7_pointer args, s7_pointer sym)
{
  int32_t len;
  s7_pointer chrs, newstr;
  char *str;
  bool has_unicode = false;

  /* get length for new string and check arg types */
  for (len = 0, chrs = args; is_pair(chrs); len++, chrs = cdr(chrs))
    {
      const s7_pointer chr = car(chrs);
      if (!is_character(chr))
	{
	  if (has_active_methods(sc, chr))
	    {
	      const s7_pointer func = find_method_with_let(sc, chr, sym);
	      if (func != sc->undefined)
		{
		  s7_pointer ok_chrs;
		  if (len == 0)
		    return(s7_apply_function(sc, func, args));
		  newstr = make_empty_string(sc, len, '\0');
		  str = string_value(newstr);
		  ok_chrs = args;
		  for (int32_t i = 0; ok_chrs != chrs; i++, ok_chrs = cdr(ok_chrs))
		    str[i] = character(car(ok_chrs));
		  return(s7i_string_append_1(sc, set_plist_2(sc, newstr, s7_apply_function(sc, func, chrs)), sym));
		}}
	  wrong_type_error_nr(sc, sym, len + 1, chr, sc->type_names[T_CHARACTER]);
	}
      if (character(chr) > 0xFF)
        has_unicode = true;
    }
  if (!has_unicode)
    {
      if (len > sc->max_string_length)
        error_nr(sc, sc->out_of_range_symbol,
	         set_elist_4(sc, wrap_string(sc, "~S result string is too large (> ~D ~D) (*s7* 'max-string-length)", 65),
			     sym, wrap_integer(sc, len), wrap_integer(sc, sc->max_string_length)));
      newstr = inline_make_empty_string(sc, len, '\0');
      str = string_value(newstr);
      chrs = args;
      for (int32_t i = 0; is_pair(chrs); i++, chrs = cdr(chrs))
        str[i] = character(car(chrs));
      return(newstr);
    }
  /* Slow path: encode as UTF-8. */
  {
    s7_int total = 0;
    for (chrs = args; is_pair(chrs); chrs = cdr(chrs))
      {
        s7_int cp = character(car(chrs));
        if (cp <= 0x7F) total += 1;
        else if (cp <= 0x7FF) total += 2;
        else if (cp <= 0xFFFF) total += 3;
        else total += 4;
      }
    if (total > sc->max_string_length)
      error_nr(sc, sc->out_of_range_symbol,
               set_elist_4(sc, wrap_string(sc, "~S result string is too large (> ~D ~D) (*s7* 'max-string-length)", 65),
                           sym, wrap_integer(sc, total), wrap_integer(sc, sc->max_string_length)));
    newstr = inline_make_empty_string(sc, total, '\0');
    str = string_value(newstr);
    chrs = args;
    for (int32_t i = 0; is_pair(chrs); chrs = cdr(chrs))
      {
        s7_int cp = character(car(chrs));
        if (cp <= 0x7F)
          str[i++] = (char)cp;
        else if (cp <= 0x7FF)
          { str[i++] = (char)(0xC0 | (cp >> 6)); str[i++] = (char)(0x80 | (cp & 0x3F)); }
        else if (cp <= 0xFFFF)
          { str[i++] = (char)(0xE0 | (cp >> 12)); str[i++] = (char)(0x80 | ((cp >> 6) & 0x3F)); str[i++] = (char)(0x80 | (cp & 0x3F)); }
        else
          { str[i++] = (char)(0xF0 | (cp >> 18)); str[i++] = (char)(0x80 | ((cp >> 12) & 0x3F)); str[i++] = (char)(0x80 | ((cp >> 6) & 0x3F)); str[i++] = (char)(0x80 | (cp & 0x3F)); }
      }
    return(newstr);
  }
}

s7_pointer s7i_string_c1(s7_scheme *sc, s7_pointer args)
{
  s7_pointer c = car(args), str;
  /* no multiple values here because no pairs below */
  if (!is_character(c))
    return(method_or_bust(sc, c, sc->string_symbol, args, sc->type_names[T_CHARACTER], 1));
  {
    s7_int cp = (s7_int)character(c);
    if (cp <= 0xFF)
      {
        str = inline_make_empty_string(sc, 1, '\0'); /* can't put character(c) here because null is handled specially */
        string_value(str)[0] = (char)character(c);
        return(str);
      }
    /* Unicode: build a multi-byte UTF-8 string. */
    str = inline_make_empty_string(sc, 4, '\0');
    {
      unsigned char *dst = (unsigned char *)string_value(str);
      int n = 0;
      if (cp <= 0x7FF)
        { dst[0] = (unsigned char)(0xC0 | (cp >> 6)); dst[1] = (unsigned char)(0x80 | (cp & 0x3F)); n = 2; }
      else if (cp <= 0xFFFF)
        { dst[0] = (unsigned char)(0xE0 | (cp >> 12)); dst[1] = (unsigned char)(0x80 | ((cp >> 6) & 0x3F)); dst[2] = (unsigned char)(0x80 | (cp & 0x3F)); n = 3; }
      else
        { dst[0] = (unsigned char)(0xF0 | (cp >> 18)); dst[1] = (unsigned char)(0x80 | ((cp >> 12) & 0x3F)); dst[2] = (unsigned char)(0x80 | ((cp >> 6) & 0x3F)); dst[3] = (unsigned char)(0x80 | (cp & 0x3F)); n = 4; }
      string_length(str) = n;
      dst[n] = 0;
      return(str);
    }
  }
}

s7_pointer string_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  return(((args == 1) && (!is_pair(cadr(expr)))) ? sc->string_c1 : func);
}

/* -------------------------------- list->string -------------------------------- */
#if !WITH_PURE_S7
#endif


/* -------------------------------- string->list -------------------------------- */
s7_pointer string_to_list(s7_scheme *sc, const char *str, s7_int len)
{
  if (len == 0)
    return(sc->nil);
  check_free_heap_size(sc, len);
  begin_temp(sc->y, sc->nil);
  for (s7_int i = len - 1; i >= 0; i--)
    sc->y = cons_unchecked(sc, chars[((uint8_t)str[i])], sc->y);
  return_with_end_temp(sc->y);
}

#if !WITH_PURE_S7

#endif
