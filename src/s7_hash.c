/* s7_hash.c - hash tables for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_hash.h"
#include "s7_internal_helpers.h"
extern uint8_t uppers[256];
extern s7_pointer it_is_too_large_string, an_eq_func_string;
s7_uint s7i_hash_raw_string_hash(const uint8_t *key, s7_int len);
s7_uint s7i_hash_xc_abs_u(s7_int x);
bool s7i_hash_scheme_strequal_ci(s7_pointer s1, s7_pointer s2);
s7_pointer s7i_hash_type_name_string(s7_scheme *sc, s7_pointer arg);
s7_pointer s7i_hash_implicit_pair_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices);
const char *s7i_hash_make_type_name(s7_scheme *sc, const char *name, article_t article);
s7_pointer s7i_hash_mutable_method_or_bust_ppp(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer typ, int32_t num);
bool s7i_hash_is_proper_list_3(s7_scheme *sc, s7_pointer p);
s7_pointer s7i_hash_wrap_integer(s7_scheme *sc, s7_int x);
s7_pointer s7i_hash_wrap_string(s7_scheme *sc, const char *s, s7_int len);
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

static inline bool s7_hash_is_inf(s7_double x) { return ((x == x) && is_NaN(x - x)); }
double s7i_hash_creal(s7_complex z);
bool numbers_are_eqv(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_int proper_list_length(s7_pointer a);
s7_pointer g_num_eq(s7_scheme *sc, s7_pointer args);
bool s7i_hash_xc_parts_equal_b(s7_pointer x, s7_pointer y);
bool s7i_hash_is_nan_b(s7_scheme *sc, s7_pointer x);
void s7i_hash_add_hash_table(s7_scheme *sc, s7_pointer p);
s7_pointer s7i_alloc_pointer_for_init(s7_scheme *sc);

#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
/* -------- hash tables -------- */
void free_hash_table(s7_scheme *sc, s7_pointer table)
{
  if (hash_table_entries(table) > 0)
    {
      hash_entry_t **entries = hash_table_elements(table);
      const s7_int len = (s7_int)hash_table_size(table);
      for (s7_int i = 0; i < len; i++)
	{
	  hash_entry_t *n;
	  for (hash_entry_t *p = entries[i++]; p; p = n)
	    {
	      n = hash_entry_next(p);
	      liberate_block(sc, p);
	    }
	  for (hash_entry_t *p = entries[i]; p; p = n)
	    {
	      n = hash_entry_next(p);
	      liberate_block(sc, p);
	    }}}
  liberate(sc, hash_table_block(table));
}
static hash_entry_t *make_hash_entry(s7_scheme *sc, s7_pointer key, s7_pointer value, s7_int raw_hash)
{
  hash_entry_t *entry = (hash_entry_t *)mallocate_block(sc);
#if S7_DEBUGGING
  sc->blocks_mallocated[BLOCK_LIST]++;
#endif
  hash_entry_key(entry) = key;
  hash_entry_set_value(entry, value);
  hash_entry_set_raw_hash(entry, raw_hash);
  return(entry);
}
/* -------------------------------- hash-table? -------------------------------- */
/* s7_is_hash_table moved to s7_liii_hash_table.c */
/* g_is_hash_table is now defined in s7_liii_hash_table.c */
/* s7i_hash_table_entries migrated to s7_liii_hash_table.c (uses hash_table_entries macro directly) */
/* s7i_hash_table_key_typer migrated to s7_liii_hash_table.c (uses hash_table_key_typer macro directly) */
/* s7i_hash_table_value_typer migrated to s7_liii_hash_table.c (uses hash_table_value_typer macro directly) */
/* -------------------------------- hash-table-entries -------------------------------- */
#define H_hash_table_size "(hash-table-size obj) returns the number of entries in the hash-table obj"
#define Q_hash_table_size s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_hash_table_symbol)
/* g_hash_table_size and hash_table_size_i_7p are now defined in s7_liii_hash_table.c */
/* -------------------------------- hash-table-key|value-typer -------------------------------- */
#define H_hash_table_key_typer "(hash-table-key-typer hash) returns the hash-table's key type checking function"
#define Q_hash_table_key_typer s7_make_signature(sc, 2, s7_make_signature(sc, 2, sc->not_symbol, sc->is_procedure_symbol), sc->is_hash_table_symbol)
/* g_hash_table_key_typer is now defined in s7_liii_hash_table.c */
#define H_hash_table_value_typer "(hash-table-value-typer hash) returns the hash-table's value type checking function"
#define Q_hash_table_value_typer s7_make_signature(sc, 2, s7_make_signature(sc, 2, sc->not_symbol, sc->is_procedure_symbol), sc->is_hash_table_symbol)
/* g_hash_table_value_typer is now defined in s7_liii_hash_table.c */
/* s7i_is_weak_hash_table migrated to s7_liii_hash_table.c (uses is_weak_hash_table macro directly) */
void s7i_set_weak_hash_table(s7_pointer p)
{
  set_weak_hash_table(p);
}
void s7i_set_weak_hash_table_iters(s7_pointer p, s7_int val)
{
  weak_hash_iters(p) = val;
}
s7_pointer make_hash_table_procedures(s7_scheme *sc)
{
  s7_pointer p = cons(sc, sc->T, sc->T); /* checker, mapped */
  set_opt1_any(p, sc->T);                /* key */
  set_opt2_any(p, sc->T);                /* value */
  return(p);
}
s7_pointer copy_hash_table_procedures(s7_scheme *sc, s7_pointer table)
{
  if (is_pair(hash_table_procedures(table)))
    {
      s7_pointer p = cons(sc, hash_table_procedures_checker(table), hash_table_procedures_mapper(table));
      set_opt1_any(p, hash_table_key_typer(table));
      set_opt2_any(p, hash_table_value_typer(table));
      return(p);
    }
  return(sc->nil);
}
static void check_hash_table_typer(s7_scheme *sc, s7_pointer caller, s7_pointer table, s7_pointer typer)
{
  if (is_c_function(typer))
    {
      s7_pointer sig = c_function_signature(typer);
      if ((sig != sc->pl_bt) &&
	  (is_pair(sig)) &&
	  ((car(sig) != sc->is_boolean_symbol) || (cadr(sig) != sc->T) || (!is_null(cddr(sig)))))
	wrong_type_error_nr(sc, caller, 2, typer, s7i_hash_wrap_string(sc, "a boolean procedure", 19));
      if (!c_function_name(typer))
	wrong_type_error_nr(sc, caller, 2, typer, s7i_hash_wrap_string(sc, "a named function", 16));
    }
  else
    {
      s7_pointer typer_name;
      if (!is_any_closure(typer))
	wrong_type_error_nr(sc, caller, 2, typer, s7i_hash_wrap_string(sc, "a built-in procedure, a closure or #t", 37));
      typer_name = find_typer(sc, typer);
      if (!is_symbol(typer_name))
	wrong_type_error_nr(sc, caller, 2, typer, s7i_hash_wrap_string(sc, "a named function", 16));
    }
  if (!s7_is_aritable(sc, typer, 1))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: the second argument, ~S, (the type checker) should accept one argument", 74), caller, typer));
  if (is_c_function(typer))
    {
      if (c_function_has_simple_elements(typer))
	{
	  if (caller == sc->hash_table_value_typer_symbol)
	    set_has_simple_values(table);
	  else
	    {
	      set_has_simple_keys(table);
	      if (symbol_type(c_function_symbol(typer)) != T_FREE)
		set_has_hash_key_type(table);
	    }}}
  if (is_null(hash_table_procedures(table)))
    hash_table_set_procedures(table, make_hash_table_procedures(sc));
  set_is_typed_hash_table(table);
}
s7_pointer g_set_hash_table_key_typer(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer table = car(args), typer = cadr(args);
  if (!is_hash_table(table))
    wrong_type_error_nr(sc, s7i_hash_wrap_string(sc, "set! hash_table-key-typer", 25), 1, table, sc->type_names[T_HASH_TABLE]);
  if (is_immutable_hash_table(table))
    immutable_object_error_nr(sc, set_elist_2(sc, s7i_hash_wrap_string(sc, "~S is immutable so its key-typer can't be set!", 46), table));
  if (is_boolean(typer)) /* remove current typer, if any */
    {
      if (is_typed_hash_table(table))
	{
	  hash_table_set_key_typer(table, sc->T);
	  clear_has_simple_keys(table);
	  if (hash_table_value_typer(table) == sc->T) clear_is_typed_hash_table(table);
	}}
  else
    {
      check_hash_table_typer(sc, sc->hash_table_key_typer_symbol, table, typer);
      hash_table_set_key_typer(table, typer);
    }
  return(typer);
}
s7_pointer g_set_hash_table_value_typer(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer table = car(args), typer = cadr(args);
  if (!is_hash_table(table))
    wrong_type_error_nr(sc, s7i_hash_wrap_string(sc, "set! hash_table-value-typer", 27), 1, table, sc->type_names[T_HASH_TABLE]);
  if (is_immutable_hash_table(table))
    immutable_object_error_nr(sc, set_elist_2(sc, s7i_hash_wrap_string(sc, "~S is immutable so its value-typer can't be set!", 48), table));
  if (is_boolean(typer)) /* remove current typer, if any */
    {
      if (is_typed_hash_table(table))
	{
	  hash_table_set_value_typer(table, sc->T);
	  clear_has_simple_values(table);
	  if (hash_table_key_typer(table) == sc->T) clear_is_typed_hash_table(table);
	}}
  else
    {
      check_hash_table_typer(sc, sc->hash_table_value_typer_symbol, table, typer);
      hash_table_set_value_typer(table, typer);
    }
  return(typer);
}
/* ---------------- hash map and equality tables ---------------- */
/* built in hash loc tables for eq? eqv? equal? equivalent? = string=? char=? (default=equal?) */
#define hash_loc(Sc, Table, Key) (*(hash_table_mapper(Table)[type(Key)]))(Sc, Table, Key)
static hash_map_t eq_hash_map[NUM_TYPES];
static hash_map_t string_eq_hash_map[NUM_TYPES];
static hash_map_t char_eq_hash_map[NUM_TYPES];
static hash_map_t closure_hash_map[NUM_TYPES];
static hash_map_t equivalent_hash_map[NUM_TYPES];
static hash_map_t c_function_hash_map[NUM_TYPES];
/* also default_hash_map */
/* ---------------- hash-code ---------------- */
/* eqfunc handling which will require other dummy tables */
s7_pointer make_dummy_hash_table(s7_scheme *sc) /* make the absolute minimal hash-table that can support hash-code */
{
  s7_pointer table = s7i_alloc_pointer_for_init(sc);
  set_type_bit(table, T_IMMUTABLE | T_HASH_TABLE | T_UNHEAP);
  hash_table_mapper(table) = default_hash_map;
  hash_table_mask(table) = 1; /* we're lying... */
  return(table);
}
s7_int s7_hash_code(s7_scheme *sc, s7_pointer obj, s7_pointer eqfunc)
{
  return(default_hash_map[type(obj)](sc, sc->dummy_equal_hash_table, obj));
}
#define H_hash_code "(hash-code obj (eqfunc)) returns an integer suitable for use as a hash code for obj."
#define Q_hash_code s7_make_signature(sc, 3, sc->is_integer_symbol, sc->T, sc->T)
/* g_hash_code is now defined in s7_liii_hash_table.c */
/* equals[]/equivalents[] and the per-type equality functions now live in
 *   s7_object_equal.c; the declarations below are used by the hash-table
 *   lookup, the exact_complex/let equal functions that stay here, and
 *   the rootlet function registration.  s7_object_equal.h carries the same
 *   declarations for the split-out translation unit. */
extern bool (*equals[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
extern bool (*equivalents[NUM_TYPES])(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
void init_equals(void);
bool is_equal_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool is_equivalent_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool floats_are_equivalent(s7_scheme *sc, s7_double x, s7_double y);
bool integer_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool fraction_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool real_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool c_objects_are_equal(s7_scheme *sc, s7_pointer a, s7_pointer b, shared_info_t *ci);
bool c_objects_are_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool c_function_equal(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_eqv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equal_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equivalent_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
/* equality doc/signature macros (used by the defun registrations in init_rootlet). */
#define H_is_eq "(eq? obj1 obj2) returns #t if obj1 is eq to (the same object as) obj2"
#define Q_is_eq sc->pcl_bt
#define H_is_eqv "(eqv? obj1 obj2) returns #t if obj1 is equivalent to obj2"
#define Q_is_eqv sc->pcl_bt
#define H_is_equal "(equal? obj1 obj2) returns #t if obj1 is equal to obj2"
#define Q_is_equal sc->pcl_bt
#define H_is_equivalent "(equivalent? obj1 obj2) returns #t if obj1 is close enough to obj2."
#define Q_is_equivalent sc->pcl_bt
static hash_entry_t *(*default_hash_checks[NUM_TYPES])(s7_scheme *sc, s7_pointer table, s7_pointer key);
static hash_entry_t *(*equal_hash_checks[NUM_TYPES])(s7_scheme *sc, s7_pointer table, s7_pointer key);
/* ---------------- hash empty ---------------- */
hash_entry_t *hash_empty(s7_scheme *sc, s7_pointer table, s7_pointer key) {return(sc->unentry);}
/* ---------------- hash syntax ---------------- */
static s7_uint hash_map_syntax(s7_scheme *sc, s7_pointer table, s7_pointer key)  {return(pointer_map(syntax_symbol(key)));}
hash_entry_t *hash_equal_syntax(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc = hash_loc(sc, table, key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if ((is_syntax(hash_entry_key(entry))) &&
	(syntax_symbol(hash_entry_key(entry)) == syntax_symbol(key))) /* the opcodes might differ, but the symbols should not */
      return(entry);
  return(sc->unentry);
}
/* ---------------- hash symbols ---------------- */
static s7_uint hash_map_symbol(s7_scheme *sc, s7_pointer table, s7_pointer key)  {return(pointer_map(key));}
hash_entry_t *hash_symbol(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc = pointer_map(key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (key == hash_entry_key(entry))
      return(entry);
  return(sc->unentry);
}
/* ---------------- hash numbers ---------------- */
static s7_uint hash_map_int(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_int k = integer(key);
  return((k >= 0) ? k : ((k == S7_INT64_MIN) ? S7_INT64_MAX : -k));
}
static s7_uint hash_map_ratio(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* if numerator is -9223372036854775808, s7_int_abs overflows -- need to divide, then abs:  -9223372036854775808/3: -3074457345618258602 3074457345618258602
   * (s7_int)floorl(fabsl(fraction(key))) is no good here, 3441313796169221281/1720656898084610641: 1 2 (in valgrind),
   *    floor ratio is 1: (- (* 2 1720656898084610641) 3441313796169221281) -> 1
   *    or (gmp:) 1.999999999999999999418826611445214136431E0, so the floorl(fabsl) version is wrong
   */
  return(s7_int_abs(numerator(key) / denominator(key))); /* needs to be compatible with default-hash-table-float-epsilon which is unfortunate */
}
static s7_uint hash_float_location(s7_double x)
{
#if 0
  s7_double dx;
  if ((is_NaN(x)) || (s7_hash_is_inf(x))) return(0);
  dx = fabs(x);
  if (dx > DOUBLE_TO_INT64_LIMIT) return(0);
  return((s7_int)floor(dx));
#else
  /* if ((x > 1.0e16) || (x < -1.0e16) || (is_NaN(x)) || (s7_hash_is_inf(x))) return(0); */ /* log(DOUBLE_TO_INT64_LIMIT, 10) is about 16 */
  if ((is_NaN(x)) || (s7_hash_is_inf(x))) return(0);
  return((s7_uint)floor(fabs(x)));
#if 0
  decode_float_t num;
  num.fx = x;
  return((s7_uint)(num.ix));
#endif
#endif
}
  /* isnormal here in place of is_NaN and is_inf is slower.
   *   using x*100 to expand small float bin range runs afoul of the hash-table-float-epsilon bin calcs
   */
static s7_uint hash_map_real(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(hash_float_location(real(key)));
}
static s7_uint hash_complex_location(s7_double x)
{
  return(hash_float_location(x)); /* + hash_float_location(imag_part(key)) -- imag-part confuses epsilon distance calcs */
}
static s7_uint hash_map_complex(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(hash_complex_location(real_part(key)));
}
static s7_uint hash_map_exact_complex(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* the parts are normalized, so eqv?/equal? keys always hash the same way */
  s7_int rl = exact_complex_rl_num(key) / exact_complex_rl_den(key);
  s7_int im = exact_complex_im_num(key) / exact_complex_im_den(key);
  return((s7_uint)(s7i_hash_xc_abs_u(rl) + (31 * s7i_hash_xc_abs_u(im))));
}
static hash_entry_t *find_number_in_bin(s7_scheme *sc, hash_entry_t *bin, s7_pointer key)
{
  const s7_double old_eps = sc->equivalent_float_epsilon;
  bool (*equiv)(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) = equivalents[type(key)];
  sc->equivalent_float_epsilon = sc->hash_table_float_epsilon;
  for (; bin; bin = hash_entry_next(bin))
    if (equiv(sc, key, hash_entry_key(bin), NULL))
      {
	sc->equivalent_float_epsilon = old_eps;
	return(bin);
      }
    /* else fprintf(stderr, "%s[%d]: %s != %s\n", __func__, __LINE__, display(key), display(hash_entry_key(bin))); */
  sc->equivalent_float_epsilon = old_eps;
  return(NULL);
}
static hash_entry_t *hash_number_equivalent(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* for equivalent? and =, kind of complicated because two bins can be involved if the key is close to an integer */
  const s7_double keyval = (is_real(key)) ? s7_real(key) : s7_real_part(key);
  const s7_double fprobe = fabs(keyval);
  const s7_uint iprobe = (s7_uint)floor(fprobe);
  const s7_double bin_dist = fprobe - iprobe;
#ifdef __clang__
  s7_uint loc = ((is_NaN(keyval)) || (s7_hash_is_inf(keyval))) ? 0 : iprobe % hash_table_mask(table);
#else
  s7_uint loc = iprobe % hash_table_mask(table);
#endif
  hash_entry_t *i1 = find_number_in_bin(sc, hash_table_element(table, loc), key);
  if (i1) return(i1);
  if (bin_dist <= sc->hash_table_float_epsilon)        /* maybe closest is below iprobe, key+eps>iprobe but key maps to iprobe-1 */
    i1 = find_number_in_bin(sc, hash_table_element(table, (loc > 0) ? loc - 1 : hash_table_mask(table)), key);
  else
    if (bin_dist >= (1.0 - sc->hash_table_float_epsilon))
      i1 = find_number_in_bin(sc, hash_table_element(table, (loc < hash_table_mask(table)) ? loc + 1 : 0), key);
  return((i1) ? i1 : sc->unentry);
}
hash_entry_t *hash_int(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_t_integer(key))
    {
      const s7_uint hash_mask = hash_table_mask(table);
      hash_entry_t *entry;
      const s7_int kv = integer(key);
      const s7_uint loc = s7_int_abs(kv) % hash_mask;
      for (entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
      if (integer(hash_entry_key(entry)) == kv)
	return(entry);
    }
  return(sc->unentry);
}
hash_entry_t *hash_float(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* if a hash-table has only t_real keys, its checker is hash_float, but we might use a t_big_real key */
  if (is_t_real(key))
    {
      s7_double keyval;
      s7_uint loc;
      keyval = real(key);
      if (is_NaN(keyval)) return(sc->unentry);
      loc = hash_float_location(keyval) % hash_table_mask(table);
      for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	{
	  if ((is_t_real(hash_entry_key(entry))) &&
	      (keyval == real(hash_entry_key(entry))))
	    return(entry);
	}}
  return(sc->unentry);
}
static hash_entry_t *hash_num_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc = hash_loc(sc, table, key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (s7i_num_eq_b_7pp(sc, key, hash_entry_key(entry)))
      return(entry);
  return(sc->unentry);
}
static hash_entry_t *hash_real_num_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return((is_NaN(s7_real(key))) ? sc->unentry : hash_num_eq(sc, table, key));
}
static hash_entry_t *hash_complex_num_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(((is_NaN(s7_real_part(key))) || (is_NaN(s7_imag_part(key)))) ? sc->unentry : hash_num_eq(sc, table, key));
}
hash_entry_t *hash_number_num_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_number(key))
    {
      const hash_map_t map = hash_table_mapper(table)[type(key)];
      if (hash_table_checker(table) == hash_int)    /* surely by far the most common case? only ints */
	{
	  s7_int keyi = integer(key);
	  s7_uint loc = map(sc, table, key) % hash_table_mask(table);
	  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	    if (keyi == integer(hash_entry_key(entry))) /* not in gmp, hash_int as eq_func, what else can key be but t_integer? */
	      return(entry);
	}
      else
	return((is_real(key)) ? hash_real_num_eq(sc, table, key) : hash_complex_num_eq(sc, table, key));
    }
  return(sc->unentry);
}
/* ---------------- hash characters ---------------- */
static s7_uint hash_map_char(s7_scheme *sc, s7_pointer table, s7_pointer key) {return(character(key));}
hash_entry_t *hash_char(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_character(key))
    {
      /* return(hash_eq(sc, table, key));
       *   but I think if we get here at all, we have to be using default_hash_checks|maps -- see hash_symbol above.
       */
      s7_uint loc = character(key) % hash_table_mask(table);
      for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	if (key == hash_entry_key(entry))
	  return(entry);
    }
  return(sc->unentry);
}
/* ---------------- hash strings ---------------- */
static s7_uint hash_map_string(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (string_hash(key) == 0)
    string_hash(key) = s7i_hash_raw_string_hash((const uint8_t *)string_value(key), string_length(key));
  return(string_hash(key));
}
hash_entry_t *hash_string(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_string(key))
    {
      const s7_int key_len = string_length(key);
      const s7_uint hash_mask = hash_table_mask(table);
      s7_uint hash;
      const char *key_str = string_value(key);
      if (string_hash(key) == 0)
	string_hash(key) = s7i_hash_raw_string_hash((const uint8_t *)string_value(key), string_length(key));
      hash = string_hash(key); /* keep s7_uint */
      if (key_len <= 8)
	{
	  for (hash_entry_t *entry = hash_table_element(table, hash % hash_mask); entry; entry = hash_entry_next(entry))
	    if ((hash == string_hash(hash_entry_key(entry))) &&
		(key_len == string_length(hash_entry_key(entry))))
	      return(entry);
	}
      else
	for (hash_entry_t *entry = hash_table_element(table, hash % hash_mask); entry; entry = hash_entry_next(entry))
	  if ((hash == string_hash(hash_entry_key(entry))) &&
	      (key_len == string_length(hash_entry_key(entry))) &&        /* these are scheme strings, so we can't assume 0=end of string */
	      (strings_are_equal_with_length(key_str, string_value(hash_entry_key(entry)), key_len)))
	    return(entry);
    }
  return(sc->unentry);
}
#if !WITH_PURE_S7
static s7_uint hash_map_ci_string(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_int len = string_length(key);
  return((len == 0) ? 0 : (len + (uppers[(int32_t)(string_value(key)[0])] << 4)));
}
static hash_entry_t *hash_ci_string(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_string(key))
    {
      s7_uint hash_mask = hash_table_mask(table);
      s7_uint hash = hash_map_ci_string(sc, table, key);
      for (hash_entry_t *entry = hash_table_element(table, hash % hash_mask); entry; entry = hash_entry_next(entry))
	if (s7i_hash_scheme_strequal_ci(key, hash_entry_key(entry)))
	  return(entry);
    }
  return(sc->unentry);
}
#endif
/* ---------------- hash eq? ---------------- */
static s7_uint hash_map_nil(s7_scheme *sc, s7_pointer table, s7_pointer key) {return(type(key));}
static s7_uint hash_map_eq(s7_scheme *sc, s7_pointer table, s7_pointer key) {return(pointer_map(key));}
hash_entry_t *hash_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* explicit eq? as hash equality func for (for example) symbols as keys */
  s7_uint loc = pointer_map(key) % hash_table_mask(table); /* hash_map_eq */
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (key == hash_entry_key(entry))
      return(entry);
  return(sc->unentry);
}
/* ---------------- hash eqv? ---------------- */
hash_entry_t *hash_eqv(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  const s7_uint loc = hash_loc(sc, table, key) % hash_table_mask(table);
  if (is_number(key))
    {
      uint8_t key_type = type(key);
      for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	if ((key_type == type(hash_entry_key(entry))) &&
	    (numbers_are_eqv(sc, key, hash_entry_key(entry))))
	  return(entry);
    }
  else
    for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
      if (s7_is_eqv(sc, key, hash_entry_key(entry)))
	return(entry);
  return(sc->unentry);
}
/* ---------------- hash equal? ---------------- */
static s7_uint hash_map_hash_table(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* hash-tables are equal if key/values match independent of table size and entry order.
   * if not using equivalent?, hash_table_checker|mapper must also be the same.
   *    since order doesn't matter, but equal tables need to map to the same bin, we can't use key's
   *    entries except when key has 1 or 2 entries (or 3 to be tedious).
   * Keys are supposed to be constant while keys, so a hash-table shouldn't be a key of itself.
   */
  const s7_int len = hash_table_entries(key);
  if ((len == 0) || (len > 2) || (hash_table_size(key) > 32)) return(len);
  {
    s7_pointer key1 = NULL, val1;
    hash_entry_t **els = hash_table_elements(key);
    const s7_int size = (s7_int)hash_table_size(key);
    for (s7_int i = 0; i < size; i++)
      for (hash_entry_t *entry = els[i]; entry; entry = hash_entry_next(entry))
	{
	  if (len == 1)
	    return(((is_sequence_or_iterator(hash_entry_key(entry))) ? 0 : hash_loc(sc, key, hash_entry_key(entry))) +
		   ((is_sequence_or_iterator(hash_entry_value(entry))) ? 0 : hash_loc(sc, key, hash_entry_value(entry))));
	  if (!key1)
	    {
	      key1 = hash_entry_key(entry);
	      val1 = hash_entry_value(entry);
	    }
	  else
	    return(((is_sequence_or_iterator(key1)) ? 0 : hash_loc(sc, key, key1)) +
		   ((is_sequence_or_iterator(val1)) ? 0 : hash_loc(sc, key, val1)) +
		   ((is_sequence_or_iterator(hash_entry_key(entry))) ? 0 : hash_loc(sc, key, hash_entry_key(entry))) +
		   ((is_sequence_or_iterator(hash_entry_value(entry))) ? 0 : hash_loc(sc, key, hash_entry_value(entry))));
	}}
  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
  return(0); /* placate the compiler */
}
static s7_uint hash_map_int_vector(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (vector_length(key) == 0)
    return(0);
  if (vector_length(key) == 1)
    return(s7_int_abs(int_vector(key, 0)));
  return(vector_length(key) + s7_int_abs(int_vector(key, 0)) + s7_int_abs(int_vector(key, 1))); /* overflow is ok here (in + or abs), as long as it's consistent */
}
static s7_uint hash_map_byte_vector(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (byte_vector_length(key) == 0)
    return(0);
  if (byte_vector_length(key) == 1)
    return((s7_int)byte_vector(key, 0));
  return(byte_vector_length(key) + byte_vector(key, 0) + byte_vector(key, 1));
}
static s7_uint hash_map_float_vector(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc1, loc2;
  if (vector_length(key) == 0) return(0);
  /* fprintf(stderr, "mask: %" lu64 ", val: %f, loc: %" lu64 "\n", mask, float_vector(key, 0), hash_float_location(float_vector(key, 0))); */
  loc1 = hash_float_location(float_vector(key, 0));
  /* fprintf(stderr, "%s[%d]: loc1: %" lu64 "\n", __func__, __LINE__, loc1); */
  if (vector_length(key) == 1) return(loc1);
  loc2 = hash_float_location(float_vector(key, 1));
  return(vector_length(key) + loc1 + loc2);
}
static s7_uint hash_map_complex_vector(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc1, loc2;
  if (vector_length(key) == 0) return(0);
  loc1 = hash_complex_location(s7i_hash_creal(complex_vector(key, 0)));
  if (vector_length(key) == 1) return(loc1);
  loc2 = hash_complex_location(s7i_hash_creal(complex_vector(key, 1)));
  return(vector_length(key) + loc1 + loc2);
}
static s7_uint hash_map_vector(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc1, loc2;
  if ((vector_length(key) == 0) ||
      (is_sequence_or_iterator(vector_element(key, 0))))
    return(vector_length(key));
  loc1 = hash_loc(sc, table, vector_element(key, 0));
  if ((vector_length(key) == 1) ||
      (is_sequence_or_iterator(vector_element(key, 1))))
    return(loc1);
  loc2 = hash_loc(sc, table, vector_element(key, 1));
  return(vector_length(key) + loc1 + loc2);
}
static s7_uint hash_map_closure(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  const s7_pointer f = hash_table_procedures_mapper(table);
  if ((!is_any_c_function(f)) && (!is_any_closure(f)))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, s7i_hash_wrap_string(sc, "hash-table map function is not a procedure: ~S", 46), f));
  gc_protect_via_stack(sc, f);
  sc->value = s7_call(sc, f, set_plist_1(sc, key));
  unstack_gc_protect(sc);
  if (!s7_is_integer(sc->value))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_2(sc, s7i_hash_wrap_string(sc, "hash-table map function should return an integer: ~S", 52), sc->value));
  return(integer(sc->value));
}
static s7_uint hash_map_let(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* lets are equal if same symbol/value pairs, independent of order, taking into account shadowing. equal? follows outlet, but that is ridiculous here. */
  s7_pointer slot, slot1 = NULL, slot2 = NULL;
  s7_int slots;
  if ((key == sc->rootlet) || (!is_not_slot_end(let_slots(key)))) return(0);
  for (slot = let_slots(key), slots = 0; is_not_slot_end(slot); slot = next_slot(slot))
    if (!is_matched_symbol(slot_symbol(slot)))
      {
	if (!slot1) slot1 = slot; else slot2 = slot;
	set_match_symbol(slot_symbol(slot));
	slots++;
      }
  for (slot = let_slots(key); is_not_slot_end(slot); slot = next_slot(slot))
    clear_match_symbol(slot_symbol(slot));
  if (slots == 1)
    return(pointer_map(slot_symbol(slot1)) + ((is_sequence_or_iterator(slot_value(slot1))) ? 0 : hash_loc(sc, table, slot_value(slot1))));
  if (slots == 2)
    return(pointer_map(slot_symbol(slot1)) + ((is_sequence_or_iterator(slot_value(slot1))) ? 0 : hash_loc(sc, table, slot_value(slot1))) +
	   pointer_map(slot_symbol(slot2)) + ((is_sequence_or_iterator(slot_value(slot2))) ? 0 : hash_loc(sc, table, slot_value(slot2))));
  return(slots);
}
hash_entry_t *hash_equal_eq(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc = hash_loc(sc, table, key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (hash_entry_key(entry) == key)
      return(entry);
  return(sc->unentry);
}
#define hash_int_abs(x) ((x) >= 0 ? (x) : ((x == S7_INT64_MIN) ? S7_INT64_MAX : -(x)))
static hash_entry_t *hash_equal_integer(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  const s7_int keyint = integer(key);
  const s7_uint loc = hash_int_abs(keyint) % hash_table_mask(table);  /* hash_loc -> hash_map_int */
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    {
      if ((is_t_integer(hash_entry_key(entry))) &&
	  (keyint == integer(hash_entry_key(entry))))
	return(entry);
    }
  return(sc->unentry);
}
static hash_entry_t *hash_equal_ratio(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  const s7_int keynum = numerator(key), keyden = denominator(key);
  const s7_uint loc = s7_int_abs(keynum / keyden) % hash_table_mask(table);  /* hash_loc -> hash_map_ratio */
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    {
      if ((is_t_ratio(hash_entry_key(entry))) &&
	  (keynum == numerator(hash_entry_key(entry))) &&
	  (keyden == denominator(hash_entry_key(entry))))
	return(entry);
    }
  return(sc->unentry);
}
static hash_entry_t *hash_equal_real(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc;
  const s7_double keydbl = real(key);
  if (is_NaN(keydbl)) return(sc->unentry);
  loc = hash_float_location(keydbl) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    {
      if ((is_t_real(hash_entry_key(entry))) &&
	  (keydbl == real(hash_entry_key(entry))))
	return(entry);
    }
  return(sc->unentry);
}
static hash_entry_t *hash_equal_complex(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_uint loc;
  const s7_double keyrl = real_part(key);
  const s7_double keyim = imag_part(key);
  loc = hash_map_complex(sc, table, key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    {
      if ((is_t_complex(hash_entry_key(entry))) &&
	  (keyrl == real_part(hash_entry_key(entry))) &&
	  (keyim == imag_part(hash_entry_key(entry))))
	return(entry);
    }
  return(sc->unentry);
}
static hash_entry_t *hash_equal_exact_complex(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  const s7_uint loc = hash_map_exact_complex(sc, table, key) % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    {
      if ((is_t_exact_complex(hash_entry_key(entry))) &&
	  (s7i_hash_xc_parts_equal_b(key, hash_entry_key(entry))))
	return(entry);
    }
  return(sc->unentry);
}
static hash_entry_t *hash_equal_any(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  bool (*equal)(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci) = equals[type(key)];
  const s7_uint hash = hash_loc(sc, table, key);
  const s7_uint loc = hash % hash_table_mask(table);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (key == hash_entry_key(entry)) /* avoid the equal funcs if possible -- this saves in both hash timing tests */
      return(entry);
  for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if ((hash_entry_raw_hash(entry) == hash) &&
	(equal(sc, key, hash_entry_key(entry), NULL)))
      return(entry);
  return(sc->unentry);
}
/* ---------------- hash c_functions ---------------- */
static s7_uint hash_map_c_function(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  s7_function f = c_function_call(hash_table_procedures_mapper(table));
  return(integer(f(sc, with_list_t1(sc, key))));
}
static s7_uint hash_map_c_pointer(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(pointer_map(c_pointer(key)));
}
static s7_uint hash_map_undefined(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(s7i_hash_raw_string_hash((const uint8_t *)(undefined_name(key) + 1), undefined_name_length(key) - 1) + undefined_name_length(key));
  /* undefined_name always starts with "#", so we omit it above */
}
static s7_uint hash_map_iterator(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* cycles can happen here if the iterator_sequence contains the iterator and hash_loc checks that element */
  return(type(iterator_sequence(key)) + hash_loc(sc, table, iterator_sequence(key)));
}
hash_entry_t *hash_equal(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_c_function(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_pair(hash_table_procedures(table)))
    {
      const s7_function f = c_function_call(hash_table_procedures_checker(table));
      const s7_uint hash = hash_loc(sc, table, key);
      const s7_uint loc = hash % hash_table_mask(table);
      set_car(sc->t2_1, key);
      for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	if (hash_entry_raw_hash(entry) == hash)
	  {
	    set_car(sc->t2_2, hash_entry_key(entry));
	    if (is_true(sc, f(sc, sc->t2_1)))
	      return(entry);
	  }
      return(sc->unentry);
    }
  return(hash_equal(sc, table, key));
}
static int32_t len_upto_100(s7_pointer p)
{
  int32_t i = 0;
  for (; (is_pair(p)) && (i < 100); i++, p = cdr(p));
  return(i);
}
static s7_uint hash_map_pair(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* len+loc(car) is not horrible, but it means (for example) every list '(set! ...) is hashed to the same location,
   *   so at least we need to take cadr into account if possible.  Better would combine the list_length (or tree-leaves == tree_len(sc, p))
   *   with stats like symbols/pairs/constants at top level, then use those to spread it out over all the locs.
   *   key can be cyclic, so tree_len would need to check for cycles.
   */
  const s7_pointer p = cdr(key);
  s7_uint loc = 0;
  if (!is_sequence_or_iterator(car(key)))
    loc = hash_loc(sc, table, car(key)) + 1;
  else
    if ((is_pair(car(key))) &&
	(!is_sequence_or_iterator(caar(key))))
      loc = hash_loc(sc, table, caar(key)) + 1;
  if (is_pair(p))
    {
      if (!is_sequence_or_iterator(car(p)))
	loc += hash_loc(sc, table, car(p)) + 1;
      else
	if ((is_pair(car(p))) &&
	    (!is_sequence_or_iterator(caar(p))))
	  loc += hash_loc(sc, table, caar(p)) + 1;
    }
  else
    if (!is_sequence_or_iterator(p)) /* include () */
      loc += hash_loc(sc, table, p);
  return((loc << 3) + len_upto_100(key)); /* undefined sanitizer is unhappy here, hash_mask was not a solution */
}
hash_entry_t *hash_closure(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (is_pair(hash_table_procedures(table)))
    {
      const s7_pointer f = hash_table_procedures_checker(table);
      const s7_uint hash = hash_loc(sc, table, key);
      const s7_uint loc = hash % hash_table_mask(table);
      for (hash_entry_t *entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
	if ((hash_entry_raw_hash(entry) == hash) &&
	    (is_true(sc, s7_call(sc, f, set_plist_2(sc, key, hash_entry_key(entry))))))
	  return(entry);
      return(sc->unentry);
    }
  return(hash_equal(sc, table, key));
}
hash_entry_t *hash_equal(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return((*(equal_hash_checks[type(key)]))(sc, table, key));
}
/* ---------------- hash equivalent? ---------------- */
hash_entry_t *hash_equivalent(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  hash_entry_t *entry;
  s7_uint hash, loc;
  if (is_number(key))
    {
      entry = hash_number_equivalent(sc, table, key);
      if ((entry != sc->unentry) || (!s7i_hash_is_nan_b(sc, key)))
	return(entry);
      for (entry = hash_table_element(table, 0); entry; entry = hash_entry_next(entry)) /* NaN is mapped to 0 */
	if (s7i_hash_is_nan_b(sc, hash_entry_key(entry)))  /* all NaN's are the same to equivalent? */
	  return(entry);
      return(sc->unentry);
    }
  hash = hash_loc(sc, table, key);
  loc = hash % hash_table_mask(table);
  for (entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if (hash_entry_key(entry) == key)
      return(entry);
  for (entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if ((hash_entry_raw_hash(entry) == hash) &&
	(s7_is_equivalent(sc, hash_entry_key(entry), key)))
      return(entry);
  return(sc->unentry);
}
bool hash_keys_not_cyclic(s7_scheme *sc, s7_pointer hash)
{
  return((is_null(hash_table_procedures(hash))) &&
	 (hash_table_mapper(hash) == default_hash_map) &&
	 (hash_table_checker(hash) != hash_equal) &&
	 (hash_table_checker(hash) != hash_equivalent) &&
	 (hash_table_checker(hash) != hash_closure) &&
	 (hash_table_checker(hash) != hash_c_function));
}
/* -------------------------------- make-hash-table -------------------------------- */
s7_pointer s7_make_hash_table(s7_scheme *sc, s7_int size)
{
  /* size is rounded up to the next power of 2 */
  if (size < 2)
    size = 2;
  else
    if ((size & (size - 1)) != 0)          /* already 2^n ? */
      {
	if ((size & (size + 1)) != 0)      /* already 2^n - 1 ? */
	  {
	    size--;
	    size |= (size >> 1);
	    size |= (size >> 2);
	    size |= (size >> 4);
	    size |= (size >> 8);
	    size |= (size >> 16);
	    size |= (size >> 32);
	  }
	size++;
      }
  {
    s7_pointer table;
    block_t *els = (block_t *)callocate(sc, size * sizeof(hash_entry_t *));
    new_cell(sc, table, T_HASH_TABLE | T_SAFE_PROCEDURE);
    hash_table_mask(table) = size - 1;
    if ((S7_DEBUGGING) && (size <= 1)) fprintf(stderr, "%s[%d]: hash-table size: %" ld64 "\n", __func__, __LINE__, size);
    hash_table_set_block(table, els);
    hash_table_elements(table) = (hash_entry_t **)(block_data(els));
    hash_table_checker(table) = hash_empty;
    hash_table_mapper(table) = default_hash_map;
    hash_table_entries(table) = 0;
    hash_table_set_procedures(table, sc->nil);
    s7i_hash_add_hash_table(sc, table);
    return(table);
  }
}
static bool compatible_types(s7_scheme *sc, const s7_pointer eq_type, const s7_pointer value_type)
{
  if (eq_type == sc->T) return(true);
  if (eq_type == value_type) return(true);
  if (eq_type == sc->is_number_symbol)              /* only = among built-ins, so other cases aren't needed */
    return((value_type == sc->is_integer_symbol) ||
	   (value_type == sc->is_real_symbol) ||
	   (value_type == sc->is_complex_symbol) ||
	   (value_type == sc->is_rational_symbol));
  return(false);
}
s7_pointer s7i_make_hash_table_1(s7_scheme *sc, s7_pointer args, s7_pointer caller)
{
  #define H_make_hash_table "(s7-make-hash-table (size 8) eq-func typer) returns a new hash table. eq-func is the function \
used to check equality of keys; it usually defaults to equal?. typer sets the types of the keys and values that are allowed \
in the table; it is a cons, defaulting to (cons #t #t) which means any types are allowed.\n"
  #define Q_make_hash_table s7_make_signature(sc, 4, sc->is_hash_table_symbol, sc->is_integer_symbol, \
					      s7_make_signature(sc, 3, sc->is_procedure_symbol, sc->is_pair_symbol, sc->not_symbol), \
					      s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol))
  s7_int size = sc->default_hash_table_length;
  if (is_pair(args))
    {
      const s7_pointer len = car(args);
      if (!s7_is_integer(len))
	return(method_or_bust(sc, len, caller, args, sc->type_names[T_INTEGER], 1));
      size = integer( len);
      if (size < 0)                      /* we need s7_int here to catch (make-hash-table most-negative-fixnum) etc */
	out_of_range_error_nr(sc, caller, int_one, len, s7i_hash_wrap_string(sc, "it should be a positive integer", 31));
      if ((size > sc->max_vector_length) ||
	  (size >= (1LL << 32))) /* s7test tests >= */
	out_of_range_error_nr(sc, caller, int_one, len, it_is_too_large_string);
      if (size == 0) size = sc->default_hash_table_length;
      if (is_pair(cdr(args)))
	{
	  s7_pointer proc;
	  const s7_pointer table = s7_make_hash_table(sc, size);
	  /* check for typers */
	  if (is_pair(cddr(args)))
	    {
	      const s7_pointer typers = caddr(args);
	      if (is_pair(typers))
		{
		  const s7_pointer keyp = car(typers), valp = cdr(typers);
		  if ((keyp != sc->T) || (valp != sc->T)) /* one of them is a type checker */
		    {
		      if (((keyp != sc->T) && (!is_c_function(keyp)) && (!is_any_closure(keyp))) ||
			  ((valp != sc->T) && (!is_c_function(valp)) && (!is_any_closure(valp))))
			wrong_type_error_nr(sc, caller, 3, typers, s7i_hash_wrap_string(sc, "(key-type . value-type)", 23));
		      if ((keyp != sc->T) &&
			  (!s7_is_aritable(sc, keyp, 1)))
			error_nr(sc, sc->wrong_type_arg_symbol,
				 set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) both functions should take one argument", 100),
					     caller, typers));
		      hash_table_set_procedures(table, make_hash_table_procedures(sc));
		      hash_table_set_key_typer(table, keyp);
		      hash_table_set_value_typer(table, valp);
		      if (is_c_function(keyp))
			{
			  if (!c_function_name(keyp))
			    error_nr(sc, sc->wrong_type_arg_symbol,
				     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) the first function is anonymous", 92),
						 caller, typers));
			  if (c_function_has_simple_elements(keyp))
			    set_has_simple_keys(table);
			  if (symbol_type(c_function_symbol(keyp)) != T_FREE)
			    set_has_hash_key_type(table);
			  /* c_function_marker is not currently used in this context */
			  /* now a consistency check for eq-func and key type */
			  proc = cadr(args);
			  if (is_c_function(proc))
			    {
			      s7_pointer eq_sig = c_function_signature(proc);
			      if ((eq_sig) &&
				  (is_pair(eq_sig)) &&
				  (is_pair(cdr(eq_sig))) &&
				  (!compatible_types(sc, cadr(eq_sig), c_function_symbol(keyp))))
				error_nr(sc, sc->wrong_type_arg_symbol,
					 set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, the key type function is not compatible with the equality function: ~S", 97),
						     caller, typers));
			    }}
		      else
			if ((is_any_closure(keyp)) &&
			    (!is_symbol(find_closure(sc, keyp, closure_let(keyp)))))
			  error_nr(sc, sc->wrong_type_arg_symbol,
				   set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) the first function is anonymous", 92),
					       caller, typers));
		      if ((valp != sc->T) &&
			  (!s7_is_aritable(sc, valp, 1)))
			error_nr(sc, sc->wrong_type_arg_symbol,
				 set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) both functions should take one argument", 100),
						caller, typers));
		      if (is_c_function(valp))
			{
			  if (!c_function_name(valp))
			    error_nr(sc, sc->wrong_type_arg_symbol,
				     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) the second function is anonymous", 93),
						 caller, typers));
			  if (c_function_has_simple_elements(valp))
			    set_has_simple_values(table);
			  if (symbol_type(c_function_symbol(valp)) != T_FREE)
			    set_has_hash_value_type(table);
			}
		      else
			if ((is_any_closure(valp)) &&
			    (!is_symbol(find_closure(sc, valp, closure_let(valp)))))
			  error_nr(sc, sc->wrong_type_arg_symbol,
				   set_elist_3(sc, s7i_hash_wrap_string(sc, "~A: in the third argument, ~S, (the key/value type checkers) the second function is anonymous", 93),
					       caller, typers));
		      set_is_typed_hash_table(table);
		    }}
	      else
		if (typers != sc->F)
		  wrong_type_error_nr(sc, caller, 3, typers, s7i_hash_wrap_string(sc, "either #f or (cons key-type-check value-type-check)", 51));
	    }
	  /* check eq_func */
	  proc = cadr(args);
	  if (is_c_function(proc))
	    {
	      hash_set_chosen(table);
	      if (!s7_is_aritable(sc, proc, 2))
		wrong_type_error_nr(sc, caller, 2, proc, an_eq_func_string);
	      if (c_function_call(proc) == g_is_equal)
		{
		  hash_table_checker(table) = hash_equal;
		  return(table);
		}
	      if (c_function_call(proc) == g_is_equivalent)
		{
		  hash_table_checker(table) = hash_equivalent;
		  hash_table_mapper(table) = equivalent_hash_map; /* needed only by hash_table_equal_1 (checker_locked looks at mapper?!) */
		  return(table);
		}
	      if (c_function_call(proc) == g_is_eq)
		{
		  hash_table_checker(table) = hash_eq;
		  hash_table_mapper(table) = eq_hash_map;
		  return(table);
		}
	      if (c_function_call(proc) == g_strings_are_equal)
		{
		  hash_table_checker(table) = hash_string;
		  hash_table_mapper(table) = string_eq_hash_map;
		  return(table);
		}
	      if (c_function_call(proc) == g_chars_are_equal)
		{
		  hash_table_checker(table) = hash_char;
		  hash_table_mapper(table) = char_eq_hash_map;
		  return(table);
		}
	      if (c_function_call(proc) == g_num_eq)
		{
		  if ((is_typed_hash_table(table)) &&
		      (hash_table_key_typer(table) == global_value(sc->is_integer_symbol)))
		    hash_table_checker(table) = hash_int;
		  else hash_table_checker(table) = hash_number_num_eq;
		  return(table);
		}
	      if (c_function_call(proc) == g_is_eqv)
		{
		  hash_table_checker(table) = hash_eqv;
		  return(table);
		}
	      error_nr(sc, sc->out_of_range_symbol,
		       set_elist_3(sc, s7i_hash_wrap_string(sc, "~A second argument, ~S, is not a built-in function it can handle", 64), caller, proc));
	    }
	  /* proc not c_function */
	  else
	    {
	      if (is_pair(proc))
		{
		  const s7_pointer checker = car(proc), mapper = cdr(proc);
		  hash_set_chosen(table);
		  if (!((is_any_c_function(checker)) ||	(is_any_closure(checker))))
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_4(sc, s7i_hash_wrap_string(sc, "~A: first entry of type info, ~A, is ~A, but should be a function", 65),
					 caller, checker, s7i_hash_type_name_string(sc, checker)));
		  if (!((is_any_c_function(mapper)) ||(is_any_closure(mapper))))
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_4(sc, s7i_hash_wrap_string(sc, "~A: second entry of type info, ~A, is ~A, but should be a function", 66),
					 caller, mapper, s7i_hash_type_name_string(sc, mapper)));
		  if (!s7_is_aritable(sc, checker, 2))
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A's equality function, ~A, (car of the second argument) should be a function of two arguments", 94),
					 caller, checker));
		  if (!s7_is_aritable(sc, mapper, 1))
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A's mapping function, ~A, (cdr of the second argument) should be a function of one argument", 92),
					 caller, mapper));
		  if (is_any_c_function(checker))
		    {
		      s7_pointer sig = c_function_signature(checker);
		      if ((sig) &&
			  (is_pair(sig)) &&
			  (car(sig) != sc->is_boolean_symbol))
			error_nr(sc, sc->wrong_type_arg_symbol,
				 set_elist_3(sc, s7i_hash_wrap_string(sc, "~A checker function, ~S, should return a boolean value", 54), caller, checker));
		      hash_table_checker(table) = hash_c_function;
		    }
		  else hash_table_checker(table) = hash_closure;
		  if (is_any_c_function(mapper))
		    {
		      const s7_pointer sig = c_function_signature(mapper);
		      if ((sig) &&
			  (is_pair(sig)) &&
			  (car(sig) != sc->is_integer_symbol))
			error_nr(sc, sc->wrong_type_arg_symbol,
				 set_elist_3(sc, s7i_hash_wrap_string(sc, "~A mapper function, ~S, should return an integer", 48), caller, mapper));
		      hash_table_mapper(table) = c_function_hash_map;
		    }
		  else hash_table_mapper(table) = closure_hash_map;
		  if (is_null(hash_table_procedures(table)))
		    hash_table_set_procedures(table, make_hash_table_procedures(sc));
		  hash_table_set_procedures_checker(table, car(proc)); /* proc = cadr(args) */
		  hash_table_set_procedures_mapper(table, cdr(proc));
		  return(table);
		}
	      if (proc != sc->F)
		  wrong_type_error_nr(sc, caller, 2, proc, s7i_hash_wrap_string(sc, "either #f or (cons equality-func map-func)", 42));
	      return(table);
	    }}}
  return(s7_make_hash_table(sc, size));
}
/* g_make_hash_table is now defined in s7_liii_hash_table.c */
/* -------------------------------- make-weak-hash-table -------------------------------- */
#define H_make_weak_hash_table "(make-weak-hash-table (size 8) eq-func typers) returns a new weak hash table"
#define Q_make_weak_hash_table s7_make_signature(sc, 4, sc->is_weak_hash_table_symbol, sc->is_integer_symbol, \
						   s7_make_signature(sc, 3, sc->is_procedure_symbol, sc->is_pair_symbol, sc->not_symbol), \
						   s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol))
/* g_make_weak_hash_table is now defined in s7_liii_hash_table.c */
const char *hash_table_checker_name(s7_scheme *sc, s7_pointer table)
{
  if (hash_table_checker(table) == hash_equal) return("equal?");
  if (hash_table_checker(table) == hash_equivalent) return("equivalent?");
  if (hash_table_checker(table) == hash_eq) return("eq?");
  if (hash_table_checker(table) == hash_eqv) return("eqv?");
  if (hash_table_checker(table) == hash_string) return("string=?");
#if !WITH_PURE_S7
  if (hash_table_checker(table) == hash_ci_string) return("string-ci=?");
#endif
  if (hash_table_checker(table) == hash_char) return("char=?");
  if (hash_table_checker(table) == hash_number_num_eq) return("=");
  return("#f");
}
/* -------------------------------- weak-hash-table? -------------------------------- */
#define H_is_weak_hash_table "(weak-hash-table? obj) returns #t if obj is a weak hash-table"
#define Q_is_weak_hash_table sc->pl_bt
/* g_is_weak_hash_table is now defined in s7_liii_hash_table.c */
void init_hash_maps(void)
{
  for (int32_t i = 0; i < NUM_TYPES; i++)
    {
      default_hash_map[i] = hash_map_nil;
      string_eq_hash_map[i] = hash_map_nil;
      char_eq_hash_map[i] = hash_map_nil;
      closure_hash_map[i] = hash_map_closure;
      c_function_hash_map[i] = hash_map_c_function;
      eq_hash_map[i] = hash_map_eq;
      equal_hash_checks[i] = hash_equal_any;
      default_hash_checks[i] = hash_equal;
    }
  default_hash_map[T_CHARACTER] =     hash_map_char;
  default_hash_map[T_SYMBOL] =        hash_map_symbol;
  default_hash_map[T_SYNTAX] =        hash_map_syntax;
  default_hash_map[T_STRING] =        hash_map_string;
  default_hash_map[T_BYTE_VECTOR] =   hash_map_byte_vector;
  default_hash_map[T_HASH_TABLE] =    hash_map_hash_table;
  default_hash_map[T_VECTOR] =        hash_map_vector;
  default_hash_map[T_INT_VECTOR] =    hash_map_int_vector;
  default_hash_map[T_FLOAT_VECTOR] =  hash_map_float_vector;
  default_hash_map[T_COMPLEX_VECTOR] = hash_map_complex_vector;
  default_hash_map[T_LET] =           hash_map_let;
  default_hash_map[T_PAIR] =          hash_map_pair;
  default_hash_map[T_C_POINTER] =     hash_map_c_pointer;
  default_hash_map[T_UNDEFINED] =     hash_map_undefined;
  default_hash_map[T_ITERATOR] =      hash_map_iterator;
  for (int32_t i = T_OUTPUT_PORT; i < NUM_TYPES; i++)
    default_hash_map[i] = hash_map_eq;
  default_hash_map[T_INTEGER] =       hash_map_int;
  default_hash_map[T_RATIO] =         hash_map_ratio;
  default_hash_map[T_REAL] =          hash_map_real;
  default_hash_map[T_COMPLEX] =       hash_map_complex;
  default_hash_map[T_EXACT_COMPLEX] = hash_map_exact_complex;
  string_eq_hash_map[T_STRING] =      hash_map_string;
  string_eq_hash_map[T_BYTE_VECTOR] = hash_map_byte_vector;
  char_eq_hash_map[T_CHARACTER] =     hash_map_char;
  for (int32_t i = 0; i < NUM_TYPES; i++)
    equivalent_hash_map[i] = default_hash_map[i];
  equal_hash_checks[T_SYNTAX] =       hash_equal_syntax;
  equal_hash_checks[T_SYMBOL] =       hash_equal_eq;
  equal_hash_checks[T_CHARACTER] =    hash_equal_eq;
  equal_hash_checks[T_INTEGER] =      hash_equal_integer;
  equal_hash_checks[T_RATIO] =        hash_equal_ratio;
  equal_hash_checks[T_REAL] =         hash_equal_real;
  equal_hash_checks[T_COMPLEX] =      hash_equal_complex;
  equal_hash_checks[T_EXACT_COMPLEX] = hash_equal_exact_complex;
  default_hash_checks[T_STRING] =     hash_string;
  default_hash_checks[T_INTEGER] =    hash_int;
  default_hash_checks[T_REAL] =       hash_float;
  default_hash_checks[T_SYMBOL] =     hash_symbol;
  default_hash_checks[T_CHARACTER] =  hash_char;
}
static void resize_hash_table(s7_scheme *sc, s7_pointer table)
{
  const s7_int entries = hash_table_entries(table);
  hash_entry_t **old_els = hash_table_elements(table);
  block_t *old_block = hash_table_block(table);
  const s7_pointer dproc = hash_table_procedures(table); /* new block_t so we need to pass this across */
  const s7_uint old_size = hash_table_size(table);
  const s7_uint new_size = old_size * 4; /* perhaps (old_size < 524288) ? (old_size * 4) : (old_size * 2) */
  const s7_uint hash_mask = new_size - 1;
  block_t *new_block = (block_t *)callocate(sc, new_size * sizeof(hash_entry_t *));
  hash_entry_t **new_els = (hash_entry_t **)(block_data(new_block));
  /* Compute raw hashes first, while all entries are still linked in old_els
   * (which is reachable from table). hash_loc can run a Scheme hash procedure
   * that triggers GC; unlinking entries into new_els before that GC made them
   * unreachable to the marker and freed their blocks. */
  for (s7_uint i = 0; i < old_size; i++)
    for (hash_entry_t *entry = old_els[i]; entry; entry = hash_entry_next(entry))
      hash_entry_set_raw_hash(entry, hash_loc(sc, table, hash_entry_key(entry)));
  /* Pure pointer relinking from here on: no allocations, no GC. */
  for (s7_uint i = 0; i < old_size; i++)
    {
      hash_entry_t *next;
      for (hash_entry_t *entry = old_els[i]; entry; entry = next)
	{
	  const s7_uint loc = hash_entry_raw_hash(entry) % hash_mask;
	  next = hash_entry_next(entry);
	  hash_entry_next(entry) = new_els[loc];
	  new_els[loc] = entry;
	}}
  hash_table_mask(table) = hash_mask; /* was new_size - 1 14-Jun-21 */
  hash_table_set_block(table, new_block);
  hash_table_elements(table) = new_els;
  hash_table_set_procedures(table, dproc);
  hash_table_entries(table) = entries;
  liberate(sc, old_block);
}
/* -------------------------------- hash-table-ref -------------------------------- */
s7_pointer s7_hash_table_ref(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  return(hash_entry_value((*hash_table_checker(table))(sc, table, key)));
}
#define H_hash_table_ref "(hash-table-ref table key) returns the value associated with key in the hash table"
#define Q_hash_table_ref s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_hash_table_symbol, sc->T)
/* g_hash_table_ref is now defined in s7_liii_hash_table.c */
/* g_hash_table_ref_2 is now defined in s7_liii_hash_table.c */
s7_pointer hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  if (!is_hash_table(table))
    return(method_or_bust(sc, table, sc->hash_table_ref_symbol, set_plist_2(sc, table, key), sc->type_names[T_HASH_TABLE], 1));
  return(hash_entry_value((*hash_table_checker(table))(sc, table, key)));
}
bool op_implicit_hash_table_ref_a(s7_scheme *sc)
{
  s7_pointer table = lookup_checked(sc, car(sc->code));
  if (!is_hash_table(table)) {sc->last_function = table; return(false);}
  sc->value = s7_hash_table_ref(sc, table, fx_call(sc, cdr(sc->code)));
  return(true);
}
s7_pointer fx_implicit_hash_table_ref_a(s7_scheme *sc, s7_pointer arg)
{
  s7_pointer table = lookup_checked(sc, car(arg));
  if (!is_hash_table(table))
    return(s7_apply_function(sc, table, list_1(sc, fx_call(sc, cdr(arg)))));
  return(s7_hash_table_ref(sc, table, fx_call(sc, cdr(arg))));
}
bool op_implicit_hash_table_ref_aa(s7_scheme *sc)
{
  s7_pointer in_obj, out_key;
  const s7_pointer table = lookup_checked(sc, car(sc->code));
  if (!is_hash_table(table)) {sc->last_function = table; return(false);}
  out_key = fx_call(sc, cdr(sc->code));
  in_obj = s7_hash_table_ref(sc, table, out_key);
  if (is_hash_table(in_obj))
    sc->value = s7_hash_table_ref(sc, in_obj, fx_call(sc, cddr(sc->code)));
  else sc->value = s7i_hash_implicit_pair_index_checked(sc, table, in_obj, set_plist_2(sc, out_key, fx_call(sc, cddr(sc->code)))); /* -> implicit_index */
  return(true);
}
s7_pointer hash_table_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if (args == 2)
    {
      s7_pointer key = caddr(expr);
      if ((is_pair(key)) && (car(key) == sc->substring_symbol) && (is_global(sc->substring_symbol)))
	set_class_and_fn_proc(key, sc->substring_uncopied);
      return(sc->hash_table_ref_2);
    }
 return(func);
}
/* -------------------------------- hash-table-set! -------------------------------- */
static s7_pointer remove_from_hash_table(s7_scheme *sc, s7_pointer table, const hash_entry_t *p)
{
  hash_entry_t *entry;
  s7_uint loc;
  if (p == sc->unentry) return(missing_key_value(sc));
  loc = hash_entry_raw_hash(p) % hash_table_mask(table);
  entry = hash_table_element(table, loc);
  if (entry == p)
    hash_table_element(table, loc) = hash_entry_next(entry);
  else
    {
      hash_entry_t *y;
      for (y = entry, entry = hash_entry_next(entry); entry; y = entry, entry = hash_entry_next(entry))
	if (entry == p)
	  {
	    hash_entry_next(y) = hash_entry_next(entry);
	    break;
	  }}
  hash_table_entries(table)--;
  if ((hash_table_entries(table) == 0) &&
      (hash_table_mapper(table) == default_hash_map))
    {
      hash_table_checker(table) = hash_empty;
      hash_clear_chosen(table);
    }
  liberate_block(sc, entry);
  return(sc->F);
}
void cull_weak_hash_table(s7_scheme *sc, s7_pointer table)
{
  const s7_int len = (s7_int)hash_table_size(table);
  hash_entry_t **entries = hash_table_elements(table);
  for (s7_int i = 0; i < len; i++)
    {
      hash_entry_t *nxp, *lxp = entries[i];
      for (hash_entry_t *entry = entries[i]; entry; entry = nxp)
	{
	  nxp = hash_entry_next(entry);
	  if (is_free_and_clear(hash_entry_key(entry)))
	    {
	      if (entry == entries[i])
		{
		  entries[i] = nxp;
		  lxp = nxp;
		}
	      else hash_entry_next(lxp) = nxp;
	      liberate_block(sc, entry);
	      hash_table_entries(table)--;
	      if (hash_table_entries(table) == 0)
		{
		  if (hash_table_mapper(table) == default_hash_map)
		    {
		      hash_table_checker(table) = hash_empty;
		      hash_clear_chosen(table);
		    }
		  return;
		}}
	  else lxp = entry;
	}}
}
static void hash_table_set_default_checker(s7_pointer table, uint8_t typ)
{
  if (hash_table_checker(table) != default_hash_checks[typ])
    {
      if (hash_table_checker(table) == hash_empty)
	hash_table_checker(table) = default_hash_checks[typ];
      else
	{
	  hash_table_checker(table) = hash_equal;
	  hash_set_chosen(table);
	}}
}
s7_pointer hash_table_typer_symbol(s7_scheme *sc, s7_pointer typer)
{
  s7_pointer typer_name;
  if (typer == sc->T)
    return(sc->T);
  if (is_c_function(typer))
    return(c_function_symbol(typer));
  typer_name = find_typer(sc, typer);
  return((is_symbol(typer_name)) ? typer_name : sc->anon_symbol);
}
static void check_hash_types(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value)
{
  if (has_hash_key_type(table)) /* symbol_type and c_function_symbol exist and symbol_type is not T_FREE */
    {
      const s7_pointer typer = hash_table_key_typer(table);
      if ((is_c_function(typer)) && ((uint8_t)symbol_type(c_function_symbol(typer)) != type(key)))
	{
	  const char *tstr = s7i_hash_make_type_name(sc, hash_table_typer_name(sc, hash_table_key_typer(table)), indefinite_article);
	  wrong_type_error_nr(sc, s7i_hash_wrap_string(sc, "hash-table-set! key", 19), 2, key, s7i_hash_wrap_string(sc, tstr, safe_strlen(tstr)));
	}}
  else
    {
      const s7_pointer key_func = hash_table_key_typer(table);
      if (key_func != sc->T)
	{
	  s7_pointer type_ok;
	  if (is_c_function(key_func))
	    type_ok = c_function_call(key_func)(sc, set_plist_1(sc, key));
	  else type_ok = s7_apply_function(sc, key_func, set_plist_1(sc, key));
	  if (type_ok == sc->F)
	    {
	      const char *descr = hash_table_typer_name(sc, hash_table_key_typer(table));
	      error_nr(sc, sc->wrong_type_arg_symbol,
		       set_elist_3(sc, s7i_hash_wrap_string(sc, "hash-table-set! key ~$ is rejected by the hash-table's key-typer, ~A", 68),
				   key, s7i_hash_wrap_string(sc, descr, safe_strlen(descr))));
	    }}}
  if (has_hash_value_type(table))
    {
      const s7_pointer typer = hash_table_value_typer(table);
      if ((is_c_function(typer)) && ((uint8_t)symbol_type(c_function_symbol(typer)) != type(value)))
	{
	  const char *tstr = s7i_hash_make_type_name(sc, hash_table_typer_name(sc, hash_table_value_typer(table)), indefinite_article);
	  wrong_type_error_nr(sc, sc->hash_table_set_symbol, 3, value, s7i_hash_wrap_string(sc, tstr, safe_strlen(tstr)));
	}}
  else
    {
      const s7_pointer value_func = hash_table_value_typer(table);
      if (value_func != sc->T)
	{
	  s7_pointer type_ok;
	  if (is_c_function(value_func))
	    type_ok = c_function_call(value_func)(sc, set_plist_1(sc, value));
	  else type_ok = s7_apply_function(sc, value_func, set_plist_1(sc, value));
	  if (type_ok == sc->F)
	    {
	      const char *descr = hash_table_typer_name(sc, hash_table_value_typer(table));
	      error_nr(sc, sc->wrong_type_arg_symbol,
		       set_elist_3(sc, s7i_hash_wrap_string(sc, "hash-table-set! value ~$ is rejected by the hash-table's value-typer, ~A", 72),
				   value, s7i_hash_wrap_string(sc, descr, safe_strlen(descr))));
	    }}}
}
static void check_hash_table_checker(s7_scheme *sc, s7_pointer table, s7_pointer key)
{
  /* check type -- raise error if incompatible with eq func set by make-hash-table */
  if (hash_table_checker(table) == hash_number_num_eq)
    {
      if (!is_number(key))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_3(sc, s7i_hash_wrap_string(sc, "hash-table-set! key ~S, is ~A, but the hash-table's key function is =", 69),
			     key, s7i_hash_type_name_string(sc, key)));
    }
  else
    if (hash_table_checker(table) == hash_eq)
      {
	if (is_number(key)) /* (((type(key) >= T_INTEGER) && (type(key) < T_C_MACRO)) || (type(key) == T_PAIR)), but we might want eq? */
	  error_nr(sc, sc->wrong_type_arg_symbol,
		   set_elist_3(sc, s7i_hash_wrap_string(sc, "hash-table-set! key ~S, is ~A, but the hash-table's key function is eq?", 71),
			       key, s7i_hash_type_name_string(sc, key)));
      }
    else
#if WITH_PURE_S7
      if (((hash_table_checker(table) == hash_string) && (!is_string(key))) ||
	  ((hash_table_checker(table) == hash_char) && (!is_character(key))))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_4(sc, s7i_hash_wrap_string(sc, "hash-table-set! key ~S, is ~A, but the hash-table's key function is ~A", 70),
			     key, s7i_hash_type_name_string(sc, key),
			     (hash_table_checker(table) == hash_string) ? sc->string_eq_symbol : sc->char_eq_symbol));
#else
      if ((((hash_table_checker(table) == hash_string) || (hash_table_checker(table) == hash_ci_string)) &&
	   (!is_string(key))) ||
	  ((hash_table_checker(table) == hash_char) &&
	   (!is_character(key))))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_4(sc, s7i_hash_wrap_string(sc, "hash-table-set! key ~S, is ~A, but the hash-table's key function is ~A", 70),
			     key, s7i_hash_type_name_string(sc, key),
			     ((hash_table_checker(table) == hash_ci_string) ? sc->string_eq_symbol :
			      ((hash_table_checker(table) == hash_char) ? sc->char_eq_symbol : sc->string_eq_symbol))));
#endif
}
s7_pointer s7_hash_table_set(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value)
{
  hash_entry_t *entry;
  if (value == missing_key_value(sc)) /* normally #f */
    return(remove_from_hash_table(sc, table, (*hash_table_checker(table))(sc, table, key)));
  if ((is_typed_hash_table(table)) && (sc->safety >= no_safety)) /* this order is faster */
    check_hash_types(sc, table, key, value);
  entry = (*hash_table_checker(table))(sc, table, key);
  if (entry != sc->unentry)
    {
      hash_entry_set_value(entry, T_Ext(value));
      return(value);
    }
  /* hash_entry_raw_hash(entry) can save the hash_loc from the lookup operations, but at some added complexity in
   *   all the preceding code.  This saves about 5% compute time best case in this function.
   */
  if (!hash_chosen(table))
    hash_table_set_default_checker(table, type(key)); /* raw_hash value (hash_loc(sc, table, key)) does not change via hash_table_set_default_checker etc */
  else
    if (sc->safety > no_safety)
      check_hash_table_checker(sc, table, key);
  {
    s7_uint hash_mask, loc, raw_hash;
    /* hash_loc may invoke a Scheme hash function (e.g. an SRFI-128 comparator)
     * that triggers GC. key, value and table are only in C locals here (not on
     * the Scheme stack), so protect them across the allocation. */
    const s7_int key_loc = s7_gc_protect(sc, key);
    const s7_int val_loc = s7_gc_protect(sc, value);
    const s7_int tbl_loc = s7_gc_protect(sc, table);
    raw_hash = hash_loc(sc, table, key);
    key = s7_gc_protected_at(sc, key_loc);
    value = s7_gc_protected_at(sc, val_loc);
    table = s7_gc_protected_at(sc, tbl_loc);
    s7_gc_unprotect_at(sc, key_loc);
    s7_gc_unprotect_at(sc, val_loc);
    s7_gc_unprotect_at(sc, tbl_loc);
    entry = mallocate_block(sc);
#if S7_DEBUGGING
    sc->blocks_mallocated[BLOCK_LIST]++;
#endif
    hash_entry_key(entry) = key;
    hash_entry_set_value(entry, T_Ext(value));
    hash_entry_set_raw_hash(entry, raw_hash);
    hash_mask = hash_table_mask(table);
    loc = raw_hash % hash_mask;
    hash_entry_next(entry) = hash_table_element(table, loc);
    hash_table_element(table, loc) = entry;
    hash_table_entries(table)++;
    if (hash_table_entries(table) > hash_mask)
      resize_hash_table(sc, table);
  }
  return(value);
}
#define H_hash_table_set "(s7-hash-table-set! table key value) sets the value associated with key in the hash table to value"
#define Q_hash_table_set s7_make_signature(sc, 4, sc->T, sc->is_hash_table_symbol, sc->T, sc->T)
/* g_hash_table_set is now defined in s7_liii_hash_table.c */
s7_pointer hash_table_set_p_ppp(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value)
{
  if (!is_mutable_hash_table(table))  /* is_hash_table(table) is here */
    return(s7i_hash_mutable_method_or_bust_ppp(sc, table, sc->hash_table_set_symbol, table, key, value, sc->type_names[T_HASH_TABLE], 1));
  return(s7_hash_table_set(sc, table, key, value));
}
s7_pointer hash_table_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if ((args == 3) && (optimize_op(expr) == HOP_SAFE_C_SSA))
    {
     const s7_pointer val = cadddr(expr);
     if ((is_pair(val)) && (car(val) == sc->add_symbol) && (s7i_hash_is_proper_list_3(sc, val)) &&
	 ((cadr(val) == int_one) || (caddr(val) == int_one)))
       {
	 const s7_pointer add1 = (cadr(val) == int_one) ? caddr(val) : cadr(val);
	 if ((is_pair(add1)) && (car(add1) == sc->or_symbol) && (s7i_hash_is_proper_list_3(sc, add1)) &&
	     (caddr(add1) == int_zero))
	   {
	     const s7_pointer or1 = cadr(add1);
	     if ((is_pair(or1)) && (car(or1) == sc->hash_table_ref_symbol) && (s7i_hash_is_proper_list_3(sc, or1)) &&
		 (cadr(or1) == cadr(expr)) && (caddr(or1) == caddr(expr)))
	       /* (hash-table-set! counts p (+ (or (hash-table-ref counts p) 0) 1)) */
	       set_optimize_op(expr, HOP_HASH_TABLE_INCREMENT);
	   }}}
 return(func);
}
/* -------------------------------- hash-table -------------------------------- */
static inline s7_pointer hash_table_add(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value)
{
  const s7_uint hash_mask = hash_table_mask(table);
  const s7_uint hash = hash_loc(sc, table, key);
  const s7_uint loc = hash % hash_mask;
  hash_entry_t *entry;
  if (!hash_chosen(table))
    hash_table_set_default_checker(table, type(key)); /* raw_hash value (hash_loc(sc, table, key)) does not change via hash_table_set_default_checker etc */
  for (entry = hash_table_element(table, loc); entry; entry = hash_entry_next(entry))
    if ((hash_entry_raw_hash(entry) == hash) &&
	(s7_is_equal(sc, hash_entry_key(entry), key)))
      return(value);
  entry = mallocate_block(sc);
#if S7_DEBUGGING
  sc->blocks_mallocated[BLOCK_LIST]++;
#endif
  hash_entry_key(entry) = key;
  hash_entry_set_value(entry, T_Ext(value));
  hash_entry_set_raw_hash(entry, hash);
  hash_entry_next(entry) = hash_table_element(table, loc);
  hash_table_element(table, loc) = entry;
  hash_table_entries(table)++;
  if (hash_table_entries(table) > hash_mask)
    resize_hash_table(sc, table);
  return(value);
}
s7_pointer s7i_hash_table_add(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value)
{
  return(hash_table_add(sc, table, key, value));
}
s7_pointer s7i_hash_table_1(s7_scheme *sc, s7_pointer args, s7_pointer caller)
{
  s7_int len = proper_list_length(args);
  if (len & 1)
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, s7i_hash_wrap_string(sc, "~A got an odd number of arguments: ~S", 37), caller, args));
  len /= 2;
  if (len > sc->max_vector_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_4(sc, s7i_hash_wrap_string(sc, "~S passed too many entries (> ~D ~D) (*s7* 'max-vector-length)", 62),
			 caller, s7i_hash_wrap_integer(sc, len), s7i_hash_wrap_integer(sc, sc->max_vector_length)));
  {
    s7_pointer table = s7_make_hash_table(sc, (len > sc->default_hash_table_length) ? len : sc->default_hash_table_length);
    if (len > 0)
      for (s7_pointer x = args, y = cdr(args); is_pair(x); x = cddr(x), y = cdr_unchecked(cdr(y)))
	if (car(y) != missing_key_value(sc))
	  hash_table_add(sc, table, car(x), car(y));
    return(table);
  }
}
#define H_hash_table "(hash-table ...) returns a hash-table containing the symbol/value pairs passed as its arguments. \
That is, (hash-table 'a 1 'b 2) returns a new hash-table with the two key/value pairs preinstalled."
#define Q_hash_table s7_make_circular_signature(sc, 1, 2, sc->is_hash_table_symbol, sc->T)
/* g_hash_table is now defined in s7_liii_hash_table.c */
/* g_hash_table_2 is now defined in s7_liii_hash_table.c */
/* -------------------------------- weak-hash-table -------------------------------- */
#define H_weak_hash_table "(weak-hash-table ...) returns a weak-hash-table containing the symbol/value pairs passed as its arguments. \
That is, (weak-hash-table 'a 1 'b 2) returns a new weak-hash-table with the two key/value pairs preinstalled."
#define Q_weak_hash_table Q_hash_table
/* g_weak_hash_table is now defined in s7_liii_hash_table.c */
s7_pointer hash_table_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  return((args == 2) ? sc->hash_table_2 : func);
}
static void check_old_table(s7_scheme *sc, s7_pointer old_table, s7_pointer new_table, s7_int start, s7_int end)
{
  const s7_int old_len = (s7_int)hash_table_size(old_table);
  hash_entry_t **old_lists = hash_table_elements(old_table);
  for (s7_int i = 0, count = 0; i < old_len; i++)
    for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
      {
	if (count >= end)
	  return;
	if (count >= start)
	  check_hash_types(sc, new_table, hash_entry_key(entry), hash_entry_value(entry));
      }
}
s7_pointer hash_table_copy(s7_scheme *sc, s7_pointer old_table, s7_pointer new_table, s7_int start, s7_int end)
{
  const s7_uint old_len = hash_table_size(old_table);
  const s7_uint new_mask = hash_table_mask(new_table);
  s7_int count = 0;
  hash_entry_t **old_lists, **new_lists;
  if (is_typed_hash_table(new_table))
    check_old_table(sc, old_table, new_table, start, end);
  old_lists = hash_table_elements(old_table);
  new_lists = hash_table_elements(new_table);
  if (hash_table_entries(new_table) == 0)
    {
      if ((start == 0) &&
	  ((s7_uint)end >= hash_table_entries(old_table)))
	{
	  if (old_len == hash_table_size(new_table))
	    {
	      for (s7_uint i = 0; i < old_len; i++)
		for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
		  {
		    hash_entry_t *p = (hash_entry_t *)mallocate_block(sc);
#if S7_DEBUGGING
		    sc->blocks_mallocated[BLOCK_LIST]++;
#endif
		    memcpy((void *)p, (const void *)entry, sizeof(block_t));
		    hash_entry_next(p) = new_lists[i];
		    new_lists[i] = p;
		  }}
	  else
	    for (s7_uint i = 0; i < old_len; i++)
	      for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
		{
		  s7_uint loc = hash_entry_raw_hash(entry) % new_mask;
		  hash_entry_t *p = make_hash_entry(sc, hash_entry_key(entry), hash_entry_value(entry), hash_entry_raw_hash(entry));
		  hash_entry_next(p) = new_lists[loc];
		  new_lists[loc] = p;
		}
	  hash_table_entries(new_table) = hash_table_entries(old_table);
	  return(new_table);
	}
      for (s7_uint i = 0; i < old_len; i++)
	for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
	  {
	    if (count >= end)
	      {
		hash_table_entries(new_table) = end - start;
		return(new_table);
	      }
	    if (count >= start)
	      {
		s7_uint loc = hash_entry_raw_hash(entry) % new_mask;
		hash_entry_t *p = make_hash_entry(sc, hash_entry_key(entry), hash_entry_value(entry), hash_entry_raw_hash(entry));
		hash_entry_next(p) = new_lists[loc];
		new_lists[loc] = p;
	      }
	    count++;
	  }
      hash_table_entries(new_table) = count - start;
      return(new_table);
    }
  /* this can't be optimized much because we have to look for key matches (we're copying old_table into the existing, non-empty new_table) */
  for (s7_uint i = 0; i < old_len; i++)
    for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
      {
	if (count >= end)
	  return(new_table);
	if (count >= start)
	  {
	    hash_entry_t *y = (*hash_table_checker(new_table))(sc, new_table, hash_entry_key(entry));
	    if (y != sc->unentry)
	      hash_entry_set_value(y, hash_entry_value(entry));
	    else
	      {
		const s7_uint loc = hash_entry_raw_hash(entry) % new_mask;
		hash_entry_t *p = make_hash_entry(sc, hash_entry_key(entry), hash_entry_value(entry), hash_entry_raw_hash(entry));
		hash_entry_next(p) = new_lists[loc];
		new_lists[loc] = p;
		hash_table_entries(new_table)++;
		if (!hash_chosen(new_table))
		  hash_table_set_default_checker(new_table, type(hash_entry_key(entry)));
	      }}
	count++;
      }
  return(new_table);
}
s7_pointer hash_table_fill(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer table = car(args), val = cadr(args);
  if (is_immutable_hash_table(table))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->fill_symbol, table));
  if (hash_table_entries(table) > 0)
    {
      hash_entry_t **entries = hash_table_elements(table);
      const s7_int len = (s7_int)hash_table_size(table);   /* minimum len is 2 (see s7_make_hash_table) */
      if (val == missing_key_value(sc)) /* hash-table-ref returns #f (the default) if it can't find a key, so val == #f here means empty the table */
	{
	  hash_entry_t **hp = entries;
	  hash_entry_t **hn = (hash_entry_t **)(hp + len);
	  for (; hp < hn; hp++)
	    {
	      if (*hp)
		{
		  /* save top of entry list, go to end, point end->next at block_list top, reset top to entry_list top -> liberate entire list */
		  hash_entry_t *entry = *hp;
#if S7_DEBUGGING
		  sc->blocks_freed[BLOCK_LIST]++;
		  while (hash_entry_next(entry)) {entry = hash_entry_next(entry); sc->blocks_freed[BLOCK_LIST]++;}
#else
		  while (hash_entry_next(entry)) entry = hash_entry_next(entry);
#endif
		  hash_entry_next(entry) = sc->block_lists[BLOCK_LIST];
		  sc->block_lists[BLOCK_LIST] = *hp;
		}
	      hp++;
	      if (*hp)
		{
		  hash_entry_t *entry = *hp;
#if S7_DEBUGGING
		  sc->blocks_freed[BLOCK_LIST]++;
		  while (hash_entry_next(entry)) {entry = hash_entry_next(entry); sc->blocks_freed[BLOCK_LIST]++;}
#else
		  while (hash_entry_next(entry)) entry = hash_entry_next(entry);
#endif
		  hash_entry_next(entry) = sc->block_lists[BLOCK_LIST];
		  sc->block_lists[BLOCK_LIST] = *hp;
		}}
	  if (len >= 8)
	    memclr64(entries, len * sizeof(hash_entry_t *));
	  else memclr(entries, len * sizeof(hash_entry_t *));
	  if (hash_table_mapper(table) == default_hash_map)
	    {
	      hash_table_checker(table) = hash_empty;
	      hash_clear_chosen(table);
	    }
	  hash_table_entries(table) = 0;
	  return(val);
	}
      if ((is_typed_hash_table(table)) &&
	  (((is_c_function(hash_table_value_typer(table))) &&
	    (c_function_call(hash_table_value_typer(table))(sc, set_plist_1(sc, val)) == sc->F)) ||
	   ((is_any_closure(hash_table_value_typer(table))) &&
	    (s7_apply_function(sc, hash_table_value_typer(table), set_plist_1(sc, val)) == sc->F))))
	{
	  const char *tstr = s7i_hash_make_type_name(sc, hash_table_typer_name(sc, hash_table_value_typer(table)), indefinite_article);
	  wrong_type_error_nr(sc, sc->fill_symbol, 2, val, s7i_hash_wrap_string(sc, tstr, safe_strlen(tstr)));
	}
      for (s7_int i = 0; i < len; i++)
	for (hash_entry_t *entry = entries[i]; entry; entry = hash_entry_next(entry))
	  hash_entry_set_value(entry, val);
      /* keys haven't changed, so no need to mess with hash_table_checker */
    }
  return(val);
}
s7_pointer hash_table_reverse(s7_scheme *sc, s7_pointer old_table)
{
  const s7_int len = (s7_int)hash_table_size(old_table);
  hash_entry_t **old_lists = hash_table_elements(old_table);
  const s7_pointer new_table = s7_make_hash_table(sc, len);
  gc_protect_via_stack(sc, new_table);
  /* old_table checker/mapper functions don't always make sense reversed, although the key/value typers might be ok */
  for (s7_int i = 0; i < len; i++)
    for (hash_entry_t *entry = old_lists[i]; entry; entry = hash_entry_next(entry))
      s7_hash_table_set(sc, new_table, hash_entry_value(entry), hash_entry_key(entry));
  if (is_weak_hash_table(old_table)) /* 17-May-23, not sure it makes sense to reverse a weak-hash-table but... */
    {
      set_weak_hash_table(new_table);
      weak_hash_iters(new_table) = 0;
    }
  unstack_gc_protect(sc);
  return(new_table);
}
/* Functions migrated from src/s7.c */
void hash_table_checker_to_let(s7_scheme *sc, s7_pointer let, s7_pointer table)
{
  if ((hash_table_checker(table) == hash_eq) ||
      (hash_table_checker(table) == hash_c_function) ||
      (hash_table_checker(table) == hash_closure) ||
      (hash_table_checker(table) == hash_equal_eq) ||
      (hash_table_checker(table) == hash_equal_syntax) ||
      (hash_table_checker(table) == hash_symbol))
    s7_varlet(sc, let, sc->function_symbol, sc->is_eq_symbol);
  else
    if (hash_table_checker(table) == hash_eqv)
      s7_varlet(sc, let, sc->function_symbol, sc->is_eqv_symbol);
    else
      if ((hash_table_checker(table) == hash_equal) ||
	  (hash_table_checker(table) == hash_empty))
	s7_varlet(sc, let, sc->function_symbol, sc->is_equal_symbol);
      else
	if (hash_table_checker(table) == hash_equivalent)
	  s7_varlet(sc, let, sc->function_symbol, sc->is_equivalent_symbol);
	else
	  if ((hash_table_checker(table) == hash_number_num_eq) ||
	      (hash_table_checker(table) == hash_int) ||
	      (hash_table_checker(table) == hash_float))
	    s7_varlet(sc, let, sc->function_symbol, sc->num_eq_symbol);
	  else
	    if (hash_table_checker(table) == hash_string)
	      s7_varlet(sc, let, sc->function_symbol, sc->string_eq_symbol);
	    else
	      if (hash_table_checker(table) == hash_char)
		s7_varlet(sc, let, sc->function_symbol, sc->char_eq_symbol);
}

s7_pointer hash_table_to_let(s7_scheme *sc, s7_pointer table)
{
  s7_pointer let;
  s7_int gc_loc;
  if (!sc->entries_symbol)
    {
      sc->entries_symbol = make_symbol(sc, "entries", 7);
      sc->weak_symbol = make_symbol(sc, "weak", 4);
    }
  let = internal_inlet(sc, 10, sc->value_symbol, table,
		       sc->type_symbol, sc->is_hash_table_symbol,
		       sc->size_symbol, s7_length(sc, table),
		       sc->entries_symbol, make_integer(sc, hash_table_entries(table)),
		       sc->is_mutable_symbol, make_boolean(sc, !is_immutable_hash_table(table)));
  gc_loc = gc_protect_1(sc, let);
  if (is_weak_hash_table(table))
    s7_varlet(sc, let, sc->weak_symbol, sc->T);

  if (is_typed_hash_table(table))
    {
      const s7_pointer checker = hash_table_procedures_checker(table);
      if (checker == sc->T)  /* perhaps typed because typers were set, but not checker/mapper */
	hash_table_checker_to_let(sc, let, table);
      else s7_varlet(sc, let, sc->function_symbol, list_2(sc, checker, hash_table_procedures_mapper(table)));
      s7_varlet(sc, let, sc->signature_symbol,
	            (is_typed_hash_table(table)) ?
		      list_3(sc,
			     hash_table_typer_symbol(sc, hash_table_value_typer(table)),
			     sc->is_hash_table_symbol,
			     hash_table_typer_symbol(sc, hash_table_key_typer(table))) :
 	              sc->hash_table_signature);
    }
  else hash_table_checker_to_let(sc, let, table);

#if S7_DEBUGGING
  if (hash_table_entries(table) > 0)
    {
      s7_int max_len = 0, zeros = 0, ones = 0, twos = 0, biggies = 0;
      const s7_int hash_len = (s7_int)hash_table_size(table);
      for (s7_int i = 0; i < hash_len; i++)
	{
	  hash_entry_t *entry = hash_table_element(table, i);
	  s7_int entries;
	  for (entries = 0; entry; entry = hash_entry_next(entry), entries++);
	  if (entries == 0) zeros++; else
	    if (entries == 1) ones++;  else
	      if (entries == 2) twos++; else
		biggies++;
	  if (entries > max_len) max_len = entries;
	}
      s7_varlet(sc, let, make_symbol(sc, "hash-stats:empty|1|2|n|most", 27),
		cons(sc, make_integer(sc, zeros),
		     cons(sc, make_integer(sc, ones),
			  cons(sc, make_integer(sc, twos),
			       cons(sc, make_integer(sc, biggies),
				    cons(sc, make_integer(sc, max_len), sc->nil))))));
    }
#endif
  s7_gc_unprotect_at(sc, gc_loc);
  return(let);
}
