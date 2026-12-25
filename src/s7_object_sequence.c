/* s7_object_sequence.c - generic length and copy for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 *
 * Generic length and copy implementations extracted from s7.c.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_object_sequence.h"
#include <math.h>

extern s7_pointer a_sequence_string, an_unsigned_byte_string;
#include "s7_internal.h"
#include "s7_internal_helpers.h"
#include "s7_scheme_base.h"
#include "s7_scheme_write.h"
#include "s7_scheme_let.h"
#include "s7_scheme_complex.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "library_liii_random.h"

/* declarations for s7.c-defined helpers (types fully defined above) */
s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ);
s7_pointer make_multivector(s7_scheme *sc, s7_pointer vec, s7_pointer lst);
s7_pointer copy_c_object(s7_scheme *sc, s7_pointer args);
s7_pointer typed_vector_setter(s7_scheme *sc, s7_pointer vec, s7_int loc, s7_pointer val);
s7_pointer type_name_string(s7_scheme *sc, s7_pointer arg);
s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol);
s7_pointer add_slot_no_local(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
extern s7_pointer a_sequence_string, an_unsigned_byte_string;

#ifndef S7_DEBUGGING
  #define S7_DEBUGGING 0
#endif

#define make_integer(Sc, N)            s7_make_integer(Sc, N)
#define make_real(Sc, X)               s7_make_real(Sc, X)
s7_pointer s7i_make_integer_unchecked(s7_scheme *sc, s7_int n);
s7_pointer s7i_make_real_unchecked(s7_scheme *sc, s7_double x);
#define make_integer_unchecked(Sc, N)  s7i_make_integer_unchecked(Sc, N)
#define make_real_unchecked(Sc, X)     s7i_make_real_unchecked(Sc, X)

/* field-access / bit-flag macros mirrored from s7.c (not in s7_internal.h). */
#define T_BINDER                       (1 << 3)
#define T_HASH_KEY_TYPE                T_DEFINER
#define T_HASH_VALUE_TYPE              T_SYMCONS
#define T_SIMPLE_KEYS                  T_SIMPLE_ELEMENTS
#define T_SIMPLE_VALUES                T_BINDER
#define T_HASH_CHOSEN                  T_MID_GENSYM
#define T_HASH_KEY_TYPER               T_HASH_KEY_TYPE
#define T_TYPED_VECTOR                 T_HAS_LET_FILE
#define T_TYPED_HASH_TABLE             T_HAS_LET_FILE

#define byte_vector_length(p)          (T_BVc(p))->object.vector.length
#define c_object_copy(Sc, p)           c_object_info(Sc, p)->copy
#define c_object_getf(Sc, p)           c_object_info(Sc, p)->getter
#define c_object_setf(Sc, p)           c_object_info(Sc, p)->setter
#define has_hash_key_type(p)           has_high_type_bit(T_Hsh(p), T_HASH_KEY_TYPE)
#define has_hash_value_type(p)         has_high_type_bit(T_Hsh(p), T_HASH_VALUE_TYPE)
#define has_simple_keys(p)             has_high_type_bit(T_Hsh(p), T_SIMPLE_KEYS)
#define has_simple_values(p)           has_high_type_bit(T_Hsh(p), T_SIMPLE_VALUES)
#define hash_set_chosen(p)             set_mid_type_bit(T_Hsh(p), T_HASH_CHOSEN)
#define hash_table_set_procedures(p, Lst) hash_table_block(p)->ex.ex_ptr = T_Lst(Lst)
#define is_character(p)                (type(p) == T_CHARACTER)

extern s7_pointer int_zero, int_two, real_infinity;

#define T_MID_SAFE_PROCEDURE           (1 << 5)
#define is_safe_procedure(p)           has_mid_type_bit(T_App(p), T_MID_SAFE_PROCEDURE)
#define is_safe_c_function(f)          ((is_c_function(f)) && (is_safe_procedure(f)))
#define is_string_or_byte_vector(p)    ((type(p) == T_STRING) || (type(p) == T_BYTE_VECTOR))
#define set_caddr(p, Val)              car(cdr(cdr(p))) = T_Ext(Val)
#define set_cadr(p, Val)               car(cdr(p)) = T_Exs(Val)
#define set_has_hash_key_type(p)       set_high_type_bit(T_Hsh(p), T_HASH_KEY_TYPE)
#define set_has_hash_value_type(p)     set_high_type_bit(T_Hsh(p), T_HASH_VALUE_TYPE)
#define set_has_simple_elements(p)     set_high_type_bit(T_Nvc(p), T_SIMPLE_ELEMENTS)
#define set_has_simple_keys(p)         set_high_type_bit(T_Hsh(p), T_SIMPLE_KEYS)
#define set_has_simple_values(p)       set_high_type_bit(T_Hsh(p), T_SIMPLE_VALUES)
#define set_is_typed_hash_table(p)     set_high_type_bit(T_Hsh(p), T_TYPED_HASH_TABLE)
#define set_typed_vector(p)            set_high_type_bit(T_Nvc(p), T_TYPED_VECTOR)
#define typed_vector_set_typer(p, Fnc) (T_Nvc(p))->object.vector.setv.fset = T_Prc(Fnc)
#define weak_hash_iters(p)             hash_table_block(p)->ln.iter_or_size

#define T_WEAK_HASH                    T_MID_SAFE_STEPPER
#define set_weak_hash_table(p)         set_mid_type_bit(T_Hsh(p), T_WEAK_HASH)
#define vector_setter(p)               (T_Vec(p))->object.vector.setv.vset
#define typed_vector_typer(p)          T_Prc((T_Nvc(p))->object.vector.setv.fset)
#define with_list_t2(Sc, A, B)         (set_car(Sc->t2_1, A), set_car(Sc->t2_2, B), Sc->t2_1)
#define with_list_t3(Sc, A, B, C)      (set_car(Sc->t3_1, A), set_car(Sc->t3_2, B), set_car(Sc->t3_3, C), Sc->t3_1)
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#define check_free_heap_size(Sc, Size) s7i_check_free_heap_size(Sc, Size)
s7_pointer c_complex_to_s7(s7_scheme *sc, s7_complex z);
s7_complex s7_to_c_complex(s7_pointer z);
#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args) { s7_pointer _Func_; if ((has_active_methods(Sc, T_Obj(C_Obj))) && ((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) return(s7_apply_function(Sc, _Func_, Args)); }
#define add_vector(Sc, p)              add_to_gc_list(Sc, Sc->vectors, p)

#define LOOP_4(Code) do {Code; Code; Code; Code;} while (0)
#define NOT_FILLED false
#define nil_string (s7i_nil_string())
#define c_object_ref(Sc, p)            c_object_info(Sc, p)->ref
#define hash_table_checker(p)          (T_Hsh(p))->object.hasher.hash_func
#define port_file(p)                   port_port(p)->file
#define hash_table_mapper(p)           (T_Hsh(p))->object.hasher.loc
#define numerator(p)                   (T_Frc(p))->object.number.fraction_value.numerator
#define denominator(p)                 (T_Frc(p))->object.number.fraction_value.denominator
#define set_numerator(p, x)            numerator(p) = x
#define set_denominator(p, x)          denominator(p) = x
#define real_part(p)                   (T_Cmp(p))->object.number.cz.complex_value.rl
#define imag_part(p)                   (T_Cmp(p))->object.number.cz.complex_value.im
#define set_real_part(p, x)            real_part(p) = x
#define set_imag_part(p, x)            imag_part(p) = x
#define real_to_double(Sc, X, Caller)  ((type(X) == T_REAL) ? real(X) : s7_number_to_real_with_caller(Sc, X, Caller))

extern hash_map_t default_hash_map[NUM_TYPES];
hash_entry_t *hash_empty(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_equal(s7_scheme *sc, s7_pointer table, s7_pointer key);



/* ---------------------------------------- length, copy, fill ---------------------------------------- */
s7_pointer s7_length(s7_scheme *sc, s7_pointer lst); /* why isn't this in s7.h? */

static s7_pointer (*length_functions[256])(s7_scheme *sc, s7_pointer obj);
static s7_pointer any_length(s7_scheme *sc, s7_pointer obj) {return(sc->F);}

s7_pointer pair_length(s7_scheme *sc, s7_pointer a)
{
  s7_int i = 0;
  s7_pointer slow = a, fast = a; /* we know a is a pair, don't start with fast = cdr(a)! else if a len = 3, we never match */
  while (true)
    {
      LOOP_4(fast = cdr(fast); i++; if (!is_pair(fast)) return(make_integer(sc, (is_null(fast)) ? i : -i)));
      slow = cdr(slow);
      if (fast == slow)	return(real_infinity);
    }
  return(real_infinity);
}

s7_pointer nil_length(s7_scheme *sc, s7_pointer lst)   {return(int_zero);}
s7_pointer v_length(s7_scheme *sc, s7_pointer vec)     {return(make_integer(sc, vector_length(vec)));}
s7_pointer str_length(s7_scheme *sc, s7_pointer str)   {return(make_integer(sc, string_length(str)));}
static s7_pointer bv_length(s7_scheme *sc, s7_pointer bv)     {return(make_integer(sc, byte_vector_length(bv)));}
static s7_pointer h_length(s7_scheme *sc, s7_pointer table)   {return(make_integer(sc, hash_table_size(table)));}
s7_pointer iter_length(s7_scheme *sc, s7_pointer iter) {return(s7_length(sc, iterator_sequence(iter)));}
s7_pointer rs_length(s7_scheme *sc, s7_pointer rs)     {return(int_two);}

static s7_pointer c_obj_length(s7_scheme *sc, s7_pointer cobj)
{
  if (!is_global(sc->length_symbol))
    if_c_object_method_exists_return_value(sc, cobj, sc->length_symbol, set_plist_1(sc, cobj));
  return(c_object_length(sc, cobj));
}

static s7_pointer let_length_with_method(s7_scheme *sc, s7_pointer let)
{
  if (!is_global(sc->length_symbol))
    if_let_method_exists_return_value(sc, let, sc->length_symbol, set_plist_1(sc, let));
  return(make_integer(sc, let_length(sc, let)));
}

static s7_pointer fnc_length(s7_scheme *sc, s7_pointer func)
{
  return((has_active_methods(sc, func)) ? make_integer(sc, closure_length(sc, func)) : sc->F);
}

static s7_pointer ip_length(s7_scheme *sc, s7_pointer port)
{
  if (port_is_closed(port))
    return(sc->F);             /* or 0? */
  if (is_string_port(port))
    return(make_integer(sc, port_data_size(port))); /* length of string we're reading */
#if !MS_WINDOWS
  if (is_file_port(port))
    {
      long len;
      long cur_pos = ftell(port_file(port));
      fseek(port_file(port), 0, SEEK_END);
      len = ftell(port_file(port));
      rewind(port_file(port));
      fseek(port_file(port), cur_pos, SEEK_SET);
      return(make_integer(sc, len));
    }
#endif
  return(sc->F);
}

static s7_pointer op_length(s7_scheme *sc, s7_pointer port)
{
  if (port_is_closed(port))
    return(sc->F);             /* or 0? */
  return((is_string_port(port)) ? make_integer(sc, port_position(port)) : sc->F); /* length of string we've written */
}

void init_length_functions(void)
{
  for (int32_t i = 0; i < 256; i++) length_functions[i] = any_length;
  length_functions[T_NIL]            = nil_length;
  length_functions[T_PAIR]           = pair_length;
  length_functions[T_VECTOR]         = v_length;
  length_functions[T_FLOAT_VECTOR]   = v_length;
  length_functions[T_COMPLEX_VECTOR] = v_length;
  length_functions[T_INT_VECTOR]     = v_length;
  length_functions[T_STRING]         = str_length;
  length_functions[T_BYTE_VECTOR]    = bv_length;
  length_functions[T_ITERATOR]       = iter_length;
  length_functions[T_HASH_TABLE]     = h_length;
  length_functions[T_C_OBJECT]       = c_obj_length;
  length_functions[T_LET]            = let_length_with_method;
  length_functions[T_CLOSURE]        = fnc_length;
  length_functions[T_CLOSURE_STAR]   = fnc_length;
  length_functions[T_INPUT_PORT]     = ip_length;
  length_functions[T_OUTPUT_PORT]    = op_length;
  length_functions[T_RANDOM_STATE]   = rs_length;
}

s7_pointer s7_length(s7_scheme *sc, s7_pointer obj) {return((*length_functions[type_unchecked(obj)])(sc, obj));}

s7_pointer g_length(s7_scheme *sc, s7_pointer args)
{
  return((*length_functions[type_unchecked(car(args))])(sc, car(args)));
}


/* -------------------------------- copy -------------------------------- */
static s7_pointer string_setter(s7_scheme *sc, s7_pointer str, s7_int loc, s7_pointer chr)
{
  if (is_character(chr))
    {
      string_value(str)[loc] = s7_character(chr);
      return(chr);
    }
  set_car(sc->elist_3, wrap_string(sc, "~S: ~S is not a character", 25)); /* cadr (caller) is set in s7_copy_1 */
  set_caddr(sc->elist_3, chr);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->elist_3);
  return(NULL);
}

static s7_pointer string_getter(s7_scheme *sc, s7_pointer str, s7_int loc)
{
  return(chars[(uint8_t)(string_value(str)[loc])]); /* cast needed else (copy (string (integer->char 255))...) is trouble */
}

static s7_pointer c_object_setter(s7_scheme *sc, s7_pointer cobj, s7_int loc, s7_pointer val)
{
  return((*(c_object_set(sc, cobj)))(sc, with_list_t3(sc, cobj, wrap_mutable_integer(sc, loc), val))); /* was make_integer 14-Nov-23 */
}

s7_pointer c_object_getter(s7_scheme *sc, s7_pointer cobj, s7_int loc)
{
  return((*(c_object_ref(sc, cobj)))(sc, set_plist_2(sc, cobj, wrap_mutable_integer(sc, loc)))); /* was make_integer 14-Nov-23 */
}

static s7_pointer let_setter(s7_scheme *sc, s7_pointer let, s7_int loc, s7_pointer val)
{
  /* loc is irrelevant here, val has to be of the form (cons symbol value)
   * if symbol is already in let, its value is changed, otherwise a new slot is added to let
   */
  if (is_pair(val))
    {
      s7_pointer sym = car(val);
      if (is_symbol(sym))
	{
	  s7_pointer slot;
	  if (is_keyword(sym)) sym = keyword_symbol(sym); /* else make_slot will mark the keyword as local confusing odd_bits etc */
	  slot = slot_in_let(sc, let, sym);
	  if (is_slot(slot))
	    checked_slot_set_value(sc, slot, cdr(val));
	  else add_slot_checked_with_id(sc, let, sym, cdr(val));
	  return(cdr(val));
	}}
  set_car(sc->elist_3, wrap_string(sc, "~S: ~S is not (cons symbol value)", 33));
  set_caddr(sc->elist_3, val);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->elist_3);
  return(sc->wrong_type_arg_symbol);
}

static s7_pointer hash_table_setter(s7_scheme *sc, s7_pointer table, s7_int loc, s7_pointer val)
{
  /* loc is irrelevant here, table is the hash-table, val has to be of the form (cons key value)
   * if key is already in table, its value is changed, otherwise a new slot is added to table, cadr(elist_3) is caller, set in s7_copy_1
   */
  if (!is_pair(val))
    {
      set_car(sc->elist_3, wrap_string(sc, "~S: ~S is not (cons key value)", 30));
      set_caddr(sc->elist_3, val);
      error_nr(sc, sc->wrong_type_arg_symbol, sc->elist_3);
    }
  return(s7_hash_table_set(sc, table, car(val), cdr(val)));
}

static s7_pointer copy_hash_table(s7_scheme *sc, s7_pointer source)
{
  const s7_pointer new_table = s7_make_hash_table(sc, hash_table_size(source));
  gc_protect_via_stack(sc, new_table);
  hash_table_checker(new_table) = hash_table_checker(source);
  if (hash_chosen(source)) hash_set_chosen(new_table);
  hash_table_mapper(new_table) = hash_table_mapper(source);
  hash_table_set_procedures(new_table, copy_hash_table_procedures(sc, source));
  hash_table_copy(sc, source, new_table, 0, hash_table_entries(source));
  if (is_typed_hash_table(source))
    {
      set_is_typed_hash_table(new_table);
      if (has_hash_key_type(source)) set_has_hash_key_type(new_table);
      if (has_hash_value_type(source)) set_has_hash_value_type(new_table);
      if (has_simple_keys(source)) set_has_simple_keys(new_table);
      if (has_simple_values(source)) set_has_simple_values(new_table);
    }
  if (is_weak_hash_table(source)) /* 16-May-23 */
    {
      set_weak_hash_table(new_table);
      weak_hash_iters(new_table) = 0;
    }
  unstack_gc_protect(sc);
  return(new_table);
}

static s7_pointer copy_vector(s7_scheme *sc, s7_pointer source)
{
  const s7_int len = vector_length(source);
  s7_pointer vec;
  if (!is_typed_vector(source))
    return(s7_vector_copy(sc, source));
  if (len == 0)
    return(make_simple_vector(sc, 0));
  vec = make_vector_1(sc, len, NOT_FILLED, T_VECTOR);
  set_typed_vector(vec);
  typed_vector_set_typer(vec, typed_vector_typer(source));
  if (has_simple_elements(source)) set_has_simple_elements(vec);
  for (s7_int i = 0; i < len; i++)
    vector_element(vec, i) = vector_element(source, i);
  if (vector_rank(source) > 1)
    return(make_multivector(sc, vec, g_vector_dimensions(sc, set_plist_1(sc, source)))); /* see g_subvector to avoid g_vector_dimensions */
  add_vector(sc, vec);
  return(vec);
}

static s7_pointer copy_source_no_dest(s7_scheme *sc, s7_pointer source, s7_pointer args) /* (copy str) */
{
  s7_pointer dest;
  switch (type(source))
    {
    case T_VECTOR:        return(copy_vector(sc, source));
    case T_PAIR:          return(copy_any_list(sc, source));   /* top level only, as in the other cases, checks for circles */
    case T_HASH_TABLE:    return(copy_hash_table(sc, source)); /* this has to copy nearly everything */
    case T_C_OBJECT:      return(copy_c_object(sc, args));
    case T_RANDOM_STATE:  return(random_state_copy(sc, args));
    case T_ITERATOR:      return(iterator_copy(sc, source));

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return(s7_vector_copy(sc, source));                      /* "shallow" copy */

    case T_STRING:
      if (string_length(source) == 0) return(nil_string);
      return(make_string_with_length(sc, string_value(source), string_length(source)));

    case T_LET:
      if_let_method_exists_return_value(sc, source, sc->copy_symbol, args);
      return(let_copy(sc, source));   /* this copies only the local let and points to outer lets */

    case T_CLOSURE: case T_CLOSURE_STAR:
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
      if_method_exists_return_value(sc, source, sc->copy_symbol, args);
      return(copy_closure(sc, source));

    case T_INTEGER:
      new_cell(sc, dest, T_INTEGER);
      set_integer(dest, integer(source));
      return(dest);
    case T_RATIO:
      new_cell(sc, dest, T_RATIO);
      set_numerator(dest, numerator(source));
      set_denominator(dest, denominator(source));
      return(dest);
    case T_REAL:
      new_cell(sc, dest, T_REAL);
      set_real(dest, real(source));
      return(dest);
    case T_COMPLEX:
      new_cell(sc, dest, T_COMPLEX);
      set_real_part(dest, real_part(source));
      set_imag_part(dest, imag_part(source));
      return(dest);

    case T_C_POINTER:
      dest = s7_make_c_pointer_with_type(sc, c_pointer(source), c_pointer_type(source), c_pointer_info(source));
      c_pointer_weak1(dest) = c_pointer_weak1(source);
      c_pointer_weak2(dest) = c_pointer_weak2(source);
      return(dest);
      /* default here it to return the source without comment */
    }
  return(source);
}

s7_pointer copy_p_p(s7_scheme *sc, s7_pointer source) {return(copy_source_no_dest(sc, source, set_plist_1(sc, source)));}

static s7_pointer copy_c_object_to_same_type(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int dest_start, s7_int dest_end, s7_int source_start)
{
  s7_pointer (*cref)(s7_scheme *sc, s7_pointer args) = c_object_ref(sc, source);
  s7_pointer (*cset)(s7_scheme *sc, s7_pointer args) = c_object_set(sc, dest);
  if ((is_safe_c_function(c_object_getf(sc, source))) &&
      (is_safe_c_function(c_object_setf(sc, dest)))) /* maybe not worth the extra code */
    {
      s7_pointer mi = wrap_mutable_integer(sc, 0);
      s7_pointer mj = wrap_mutable_integer(sc, 0);
      set_car(sc->t3_1, dest);
      set_car(sc->t3_2, mj);
      for (s7_int i = source_start, j = dest_start; i < dest_end; i++, j++)
	{
	  set_integer(mi, i);
	  set_car(sc->t3_3, cref(sc, with_list_t2(sc, source, mi)));
	  set_integer(mj, j);
	  cset(sc, sc->t3_1);
	}}
  else
    {
      s7_pointer mi = make_mutable_integer(sc, 0);
      const s7_int gc_loc1 = gc_protect_1(sc, mi);
      s7_pointer mj = make_mutable_integer(sc, 0);
      const s7_int gc_loc2 = gc_protect_1(sc, mj);
      for (s7_int i = source_start, j = dest_start; i < dest_end; i++, j++)
	{
	  set_integer(mi, i);
	  set_car(sc->t3_3, cref(sc, with_list_t2(sc, source, mi)));
	  set_car(sc->t3_1, dest);
	  set_car(sc->t3_2, mj);
	  set_integer(mj, j);
	  cset(sc, sc->t3_1);
	}
      s7_gc_unprotect_at(sc, gc_loc1);
      s7_gc_unprotect_at(sc, gc_loc2);
    }
  return(dest);
}

s7_pointer copy_to_same_type(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int dest_start, s7_int dest_end, s7_int source_start)
{
  /* types equal, but not a let (handled in s7_copy_1), returns NULL if not copied here */
  const s7_int source_len = dest_end - dest_start;
  switch (type(source))
    {
    case T_PAIR:
      {
	s7_pointer pd = dest, ps = source;
	s7_int i;
	for (i = 0; i < source_start; i++)
	  ps = cdr(ps);
	for (i = 0; i < dest_start; i++)
	  pd = cdr(pd);
	for (; (i < dest_end) && is_pair(ps) && is_pair(pd); i++, ps = cdr(ps), pd = cdr(pd))
	  set_car(pd, car(ps));
	return(dest);
      }

    case T_VECTOR:
      if (is_typed_vector(dest))
	{
	  s7_pointer *els = vector_elements(source);
	  for (s7_int i = source_start, j = dest_start; j < dest_end; i++, j++)
	    typed_vector_setter(sc, dest, j, els[i]);                     /* types are equal, so source is a normal vector */
	}
      else memcpy((void *)((vector_elements(dest)) + dest_start), (void *)((vector_elements(source)) + source_start), source_len * sizeof(s7_pointer));
      return(dest);

    case T_INT_VECTOR:
      memcpy((void *)((int_vector_ints(dest)) + dest_start), (void *)((int_vector_ints(source)) + source_start), source_len * sizeof(s7_int));
      return(dest);
    case T_FLOAT_VECTOR:
      memcpy((void *)((float_vector_floats(dest)) + dest_start), (void *)((float_vector_floats(source)) + source_start), source_len * sizeof(s7_double));
      return(dest);
    case T_COMPLEX_VECTOR:
      memcpy((void *)((complex_vector_complexes(dest)) + dest_start), (void *)((complex_vector_complexes(source)) + source_start), source_len * sizeof(s7_complex));
      return(dest);
    case T_BYTE_VECTOR:
      if (is_string(dest))
	memcpy((void *)(string_value(dest) + dest_start), (void *)((byte_vector_bytes(source)) + source_start), source_len * sizeof(uint8_t));
      else memcpy((void *)(byte_vector_bytes(dest) + dest_start), (void *)((byte_vector_bytes(source)) + source_start), source_len * sizeof(uint8_t));
      return(dest);

    case T_STRING:
      if (is_string(dest))
	memcpy((void *)(string_value(dest) + dest_start), (void *)((string_value(source)) + source_start), source_len);
      else memcpy((void *)(byte_vector_bytes(dest) + dest_start), (void *)((string_value(source)) + source_start), source_len);
      return(dest);

    case T_RANDOM_STATE:
      random_seed(dest) = random_seed(source);
      random_carry(dest) = random_carry(source);
      return(dest);

    case T_C_OBJECT:
      return(copy_c_object_to_same_type(sc, dest, source, dest_start, dest_end, source_start));

    case T_LET:
      return(NULL);

    case T_HASH_TABLE:
      {
	s7_pointer new_table;
	gc_protect_via_stack(sc, source);
	new_table = hash_table_copy(sc, source, dest, source_start, source_start + source_len);
	unstack_gc_protect(sc);
	if ((hash_table_checker(source) != hash_table_checker(dest)) &&
	    (hash_table_mapper(dest) == default_hash_map))
	  {
	    if (hash_table_checker(dest) == hash_empty)
	      hash_table_checker(dest) = hash_table_checker(source); /* copy hash_table_procedures also? what about the mapper? see hash_table_copy */
	    else
	      {
		hash_table_checker(dest) = hash_equal;
		hash_set_chosen(dest);
	      }}
	return(new_table);
      }

    default:
      return(dest);
    }
  return(NULL);
}

static no_return void copy_element_error_nr(s7_scheme *sc, s7_pointer caller, s7_int num, s7_pointer element, int32_t desired_type)
{
  set_elist_6(sc, wrap_string(sc, "~A ~:D element, ~S, is ~A but should be ~A", 42),
	      caller, s7_make_integer(sc, num), element, type_name_string(sc, element), sc->type_names[desired_type]);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->elist_6);
}

static no_return void copy_element_error_with_type_nr(s7_scheme *sc, s7_pointer caller, s7_int num, s7_pointer element, s7_pointer desired_type)
{
  set_elist_6(sc, wrap_string(sc, "~A ~:D element, ~S, is ~A but should be ~A", 42),
	      caller, s7_make_integer(sc, num), element, type_name_string(sc, element), desired_type);
  error_nr(sc, sc->wrong_type_arg_symbol, sc->elist_6);
}

s7_pointer s7_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args)
{

  const s7_pointer source = car(args);
  s7_pointer dest;
  s7_int dest_len, start, end, source_len;
  s7_pointer (*set)(s7_scheme *sc, s7_pointer obj, s7_int loc, s7_pointer val) = NULL;
  s7_pointer (*get)(s7_scheme *sc, s7_pointer obj, s7_int loc) = NULL;
  bool have_indices;

  if (is_null(cdr(args)))                  /* (copy obj) */
    return(copy_source_no_dest(sc, source, args));
  dest = T_Ext(cadr(args));
  if ((dest == sc->readable_keyword) && (!is_pair(source)))
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_1(sc, wrap_string(sc, "copy argument 2, :readable, only works if the source is a pair", 62)));
  if ((is_immutable(dest)) &&
      (dest != sc->readable_keyword) &&
      (dest != sc->nil))                 /* error_hook copies with cadr(args) :readable, so it's currently NULL */
    wrong_type_error_nr(sc, caller, 2, dest, wrap_string(sc, "a mutable object", 16)); /* so this segfaults if not checking for :readable */

  have_indices = (is_pair(cddr(args)));
  if ((source == dest) && (!have_indices)) return(dest);
  /* gc_protect_via_stack(sc, args); */ /* why is this problematic? */
  sc->w = args;

  switch (type(source))
    {
    case T_PAIR:
      if (dest == sc->readable_keyword)  /* a kludge, but I can't think of anything less stupid */
	{
	  if (have_indices)              /* it seems to me that the start/end args here don't make any sense so... */
	    error_nr(sc, sc->wrong_number_of_args_symbol,
		     set_elist_3(sc, wrap_string(sc, "~S: start/end indices make no sense with :readable: ~S", 54), caller, args));
	  return(copy_body(sc, source));
	}
      end = s7_list_length(sc, source);
      if (end == 0)
	end = circular_list_entries(source);
      else
	if (end < 0) end = -end;
      break;

    case T_INT_VECTOR:  case T_FLOAT_VECTOR: case T_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      get = vector_getter(source);
      end = vector_length(source);
      break;

    case T_STRING:
      get = string_getter;
      end = string_length(source);
      break;

    case T_HASH_TABLE:
      if (source == dest) return(dest);
      end = hash_table_entries(source);
      break;

    case T_RANDOM_STATE:
      get = random_state_getter;
      end = 2;
      break;

    case T_C_OBJECT:
      if (c_object_copy(sc, source))
	{
	  s7_pointer new_cobj = (*(c_object_copy(sc, source)))(sc, args);
	  if (new_cobj == dest) return(dest); /* this can happen (s7test block_copy) */
	}
      if_c_object_method_exists_return_value(sc, source, sc->copy_symbol, args);
      get = c_object_getter;
      end = c_object_length_to_int(sc, source);
      break;

    case T_LET:
      if (source == dest) return(dest);
      if_let_method_exists_return_value(sc, source, sc->copy_symbol, args);
      if (source == sc->rootlet)
	wrong_type_error_nr(sc, caller, 1, source, wrap_string(sc, "a sequence other than the rootlet", 33));
      if ((!have_indices) && (is_let(dest)) && (dest != sc->starlet))
	{
	  s7_pointer slot;
	  if (dest == sc->rootlet) /* (copy (inlet 'a 1) (rootlet)) */
	    for (slot = let_slots(source); is_not_slot_end(slot); slot = next_slot(slot))
	      s7_make_slot(sc, dest, slot_symbol(slot), slot_value(slot));
	  else
	    if ((has_let_fallback(source)) &&
		(has_let_fallback(dest)))
	      {
		for (slot = let_slots(source); is_not_slot_end(slot); slot = next_slot(slot))
		  if ((slot_symbol(slot) != sc->let_ref_fallback_symbol) &&
		      (slot_symbol(slot) != sc->let_set_fallback_symbol))
		    add_slot_no_local(sc, dest, slot_symbol(slot), slot_value(slot));
	      }
	    else
	      /* this copies reversing the order -- if shadowing, this unshadows, tmp has in-order copy code, but it's too much effort */
	      /*   it also ignores possible slot setters */
	      for (slot = let_slots(source); is_not_slot_end(slot); slot = next_slot(slot))
		add_slot_no_local(sc, dest, slot_symbol(slot), slot_value(slot));
	  return(dest);
	}
      end = let_length(sc, source);
      break;

    case T_NIL:
      end = 0;
      if (is_sequence(dest))
	break;

    default:
      error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, wrap_string(sc, "can't ~S ~S to ~S", 17), caller, source, dest));
    }

  start = 0;
  if (have_indices)
    {
      s7_pointer p = s7i_start_and_end(sc, caller, args, 3, cddr(args), &start, &end);
      if (p != sc->unused) return(p);
    }
  if ((start == 0) && (source == dest))
    return(dest);

  source_len = end - start;
  if (source_len == 0)
    {
      if (!is_sequence(dest))
	wrong_type_error_nr(sc, caller, 2, dest, a_sequence_string);
      return(dest);
    }

  switch (type(dest))
    {
    case T_PAIR:
      dest_len = source_len;
      break;

    case T_INT_VECTOR: case T_BYTE_VECTOR:
      if (is_float_vector(source))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_4(sc, wrap_string(sc, "can't ~S ~S to ~A", 17), caller, source, sc->type_names[type(dest)]));
    case T_FLOAT_VECTOR:
      if (is_complex_vector(source))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_4(sc, wrap_string(sc, "can't ~S ~S to ~A", 17), caller, source, sc->type_names[type(dest)]));
    case T_COMPLEX_VECTOR:
      set = vector_setter(dest);
      dest_len = vector_length(dest);
      break;

    case T_VECTOR:
      set = (is_typed_vector(dest)) ? typed_vector_setter : vector_setter(dest);
      dest_len = vector_length(dest);
      break;

    case T_STRING:
      set = string_setter;
      dest_len = string_length(dest);
      set_cadr(sc->elist_3, caller);   /* for possible error handling in string_setter */
      break;

    case T_HASH_TABLE:
      set = hash_table_setter;
      dest_len = source_len;
      set_cadr(sc->elist_3, caller);   /* for possible error handling in hash_table_setter */
      break;

    case T_C_OBJECT:
      /* if source or dest is c_object, call its copy function before falling back on the get/set functions */
      if (c_object_copy(sc, dest))
	{
	  s7_pointer new_cobj = (*(c_object_copy(sc, dest)))(sc, args);
	  if (new_cobj == dest)
	    return(dest);
	}
      set = c_object_setter;
      dest_len = c_object_length_to_int(sc, dest);
      break;

    case T_LET:
      if (dest == sc->rootlet)
	wrong_type_error_nr(sc, caller, 2, dest, wrap_string(sc, "a sequence other rootlet", 24));
      if (dest == sc->starlet)
	wrong_type_error_nr(sc, caller, 2, dest, wrap_string(sc, "a sequence other than *s7*", 26));
      set = let_setter;
      dest_len = source_len;          /* grows via set, so dest_len isn't relevant */
      set_cadr(sc->elist_3, caller);  /* for possible error handling in let_setter */
      break;

    case T_NIL:
      return(sc->nil);

    case T_RANDOM_STATE:
      set = random_state_setter;
      dest_len = 2;
      break;

    default:
      error_nr(sc, sc->wrong_type_arg_symbol, set_elist_4(sc, wrap_string(sc, "can't ~S ~S to ~S", 17), caller, source, dest));
    }

  if (dest_len == 0)
    return(dest);

  /* end is source_len if not set explicitly */
  if (dest_len < source_len)
    {
      end = dest_len + start;
      source_len = dest_len;
    }

  if ((source != dest) &&
      ((type(source) == type(dest)) ||
       ((is_string_or_byte_vector(source)) &&
	(is_string_or_byte_vector(dest)))))
    {
      s7_pointer result = copy_to_same_type(sc, dest, source, 0, source_len, start);
      if (result) return(result);
    }

  switch (type(source))
    {
    case T_PAIR:
      {
	s7_pointer p = source;
	if (start > 0)
	  for (s7_int i = 0; i < start; i++)
	    p = cdr(p);
	/* dest won't be a pair here if source != dest -- the pair->pair case was caught above */
	if (source == dest)
	  {
	    s7_pointer dp = source;
	    for (s7_int i = start; i < end; i++, p = cdr(p), dp = cdr(dp))
	      set_car(dp, car(p));
	  }
	else
	  if (is_string(dest))
	    {
	      char *dst = string_value(dest);
	      for (s7_int i = start, j = 0; i < end; i++, j++, p = cdr(p))
		{
		  if (!is_character(car(p)))
		    copy_element_error_nr(sc, caller, i + 1, car(p), T_CHARACTER);
		  dst[j] = character(car(p));
		}}
	  else
	    if ((is_t_vector(dest)) && (set != typed_vector_setter))
	      {
		s7_pointer *els = vector_elements(dest);
		for (s7_int i = start, j = 0; i < end; i++, j++, p = cdr(p))
		  els[j] = car(p);
	      }
	    else
	      {
		gc_protect_via_stack(sc, source);
		for (s7_int i = start, j = 0; i < end; i++, j++, p = cdr(p))
		  set(sc, dest, j, car(p));
		unstack_gc_protect(sc);
	      }
	return(dest);
      }

    case T_LET:
      if (source == sc->starlet) /* *s7* */ /* this could be more direct via starlet_make_iterator, but it hardly matters */
	{
	  const s7_pointer iter = s7_make_iterator(sc, sc->starlet);
	  const s7_int gc_loc = gc_protect_1(sc, iter);
	  for (s7_int i = 0; i < start; i++)
	    {
	      s7_iterate(sc, iter);
	      if (iterator_is_at_end(iter))
		{
		  s7_gc_unprotect_at(sc, gc_loc);
		  return(dest);
		}}
	  if (is_pair(dest)) /* (append '(1) *s7* ()) */
	    {
	      s7_pointer p = dest;
	      for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p)) /* i = start is redundant? also below */
		{
		  s7_pointer val = s7_iterate(sc, iter);
		  if (iterator_is_at_end(iter)) break;
		  set_car(p, val);
		}}
	  else
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		s7_pointer val = s7_iterate(sc, iter);
		if (iterator_is_at_end(iter)) break;
		set(sc, dest, j, val);
	      }
	  s7_gc_unprotect_at(sc, gc_loc);
	}
      else
	{
	  /* source and dest can't be rootlet (checked above), dest also can't be *s7* */
	  s7_pointer slot = let_slots(source);
	  for (s7_int i = 0; i < start; i++) slot = next_slot(slot);
	  if (is_pair(dest))
	    {
	      s7_pointer p = dest;
	      check_free_heap_size(sc, end - start);
	      for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p), slot = next_slot(slot))
		set_car(p, cons_unchecked(sc, slot_symbol(slot), slot_value(slot)));
	    }
	  else
	    if (is_let(dest)) /* this ignores slot setters */
	      {
		if ((has_let_fallback(source)) &&
		    (has_let_fallback(dest)))
		  {
		    for (slot = let_slots(source); is_not_slot_end(slot); slot = next_slot(slot))
		      if ((slot_symbol(slot) != sc->let_ref_fallback_symbol) &&
			  (slot_symbol(slot) != sc->let_set_fallback_symbol))
			add_slot_no_local(sc, dest, slot_symbol(slot), slot_value(slot));
		  }
		else
		  for (s7_int i = start; i < end; i++, slot = next_slot(slot))
		    add_slot_no_local(sc, dest, slot_symbol(slot), slot_value(slot));
	      }
	    else
	      if (is_hash_table(dest))
		for (s7_int i = start; i < end; i++, slot = next_slot(slot))
		  s7_hash_table_set(sc, dest, slot_symbol(slot), slot_value(slot)); /* if value=#f, dest will not contain symbol */
	      else
		if ((is_t_vector(dest)) && (set != typed_vector_setter))
		  {
		    s7_pointer *els = vector_elements(dest);
		    check_free_heap_size(sc, end - start);
		    for (s7_int i = start, j = 0; i < end; i++, j++, slot = next_slot(slot))
		      els[j] = cons_unchecked(sc, slot_symbol(slot), slot_value(slot));
		  }
		else
		  for (s7_int i = start, j = 0; i < end; i++, j++, slot = next_slot(slot))
		    set(sc, dest, j, cons(sc, slot_symbol(slot), slot_value(slot)));
	}
      return(dest);

    case T_HASH_TABLE:
      {
	s7_int loc = -1, skip = start;
	hash_entry_t **elements = hash_table_elements(source);
	hash_entry_t *entry = NULL;

	while (skip > 0)
	  {
	    while (!entry) entry = elements[++loc];
	    skip--;
	    entry = hash_entry_next(entry);
	  }
	if (is_pair(dest))
	  {
	    s7_pointer p = dest;
	    check_free_heap_size(sc, end - start);
	    for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p))
	      {
		while (!entry) entry = elements[++loc];
		set_car(p, cons_unchecked(sc, hash_entry_key(entry), hash_entry_value(entry)));
		entry = hash_entry_next(entry);
	      }}
	else
	  if (is_let(dest))
	    {
	      for (s7_int i = start; i < end; i++)
		{
		  s7_pointer symbol;
		  while (!entry) entry = elements[++loc];
		  symbol = hash_entry_key(entry);
		  if (!is_symbol(symbol))
		    copy_element_error_nr(sc, caller, i + 1, symbol, T_SYMBOL);
		  if (is_constant_symbol(sc, symbol))
		    error_nr(sc, sc->wrong_type_arg_symbol,
			     set_elist_4(sc, wrap_string(sc, "~A into ~A: ~A is a constant", 28), caller, dest, symbol));
		  if ((symbol != sc->let_ref_fallback_symbol) &&
		      (symbol != sc->let_set_fallback_symbol))
		    add_slot_no_local(sc, dest, symbol, hash_entry_value(entry)); /* ...unchecked... if size ok */
		  entry = hash_entry_next(entry);
		}}
	  else
	    {
	      check_free_heap_size(sc, end - start);
	      for (s7_int i = start, j = 0; i < end; i++, j++)
		{
		  while (!entry) entry = elements[++loc];
		  set(sc, dest, j, cons_unchecked(sc, hash_entry_key(entry), hash_entry_value(entry)));
		  entry = hash_entry_next(entry);
		}}
        return(dest);
      }

    case T_VECTOR:
      {
	s7_pointer *vals = vector_elements(source);
	if (is_float_vector(dest))
	  {
	    s7_double *dst = float_vector_floats(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      dst[j] = real_to_double(sc, vals[i], symbol_name(caller));
	    return(dest);
	  }
	if (is_int_vector(dest))
	  {
	    s7_int *dst = int_vector_ints(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		if (!s7_is_integer(vals[i]))
		  copy_element_error_nr(sc, caller, i + 1, vals[i], T_INTEGER);
		dst[j] = s7_integer_clamped_if_gmp(sc, vals[i]);
	      }
	    return(dest);
	  }
	if (is_complex_vector(dest))
	  {
	    s7_complex *dst = complex_vector_complexes(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		if (!s7_is_number(vals[i]))
		  copy_element_error_nr(sc, caller, i + 1, vals[i], T_COMPLEX);
		dst[j] = s7_to_c_complex(vals[i]);
	      }
	    return(dest);
	  }
	if (is_string(dest))
	  {
	    char *dst = string_value(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		if (!is_character(vals[i]))
		  copy_element_error_nr(sc, caller, i + 1, vals[i], T_CHARACTER);
		dst[j] = character(vals[i]);
	      }
	    return(dest);
	  }
	if (is_byte_vector(dest))
	  {
	    uint8_t *dst = (uint8_t *)byte_vector_bytes(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		s7_int byte;
		if (!s7_is_integer(vals[i]))
		  copy_element_error_with_type_nr(sc, caller, i + 1, vals[i], an_unsigned_byte_string);
		byte = s7_integer_clamped_if_gmp(sc, vals[i]);
		if ((byte >= 0) && (byte < 256))
		  dst[j] = (uint8_t)byte;
		else copy_element_error_with_type_nr(sc, caller, i + 1, vals[i], an_unsigned_byte_string);
	      }
	    return(dest);
	  }}
      break;

    case T_COMPLEX_VECTOR:
      if ((is_t_vector(dest)) && (!is_typed_vector(dest)))
	{
	  const s7_complex *src = complex_vector_complexes(source);
	  s7_pointer *dst = vector_elements(dest);
	  check_free_heap_size(sc, end - start);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    dst[j] = c_complex_to_s7(sc, src[i]);
	  return(dest);
	}
      break;

    case T_FLOAT_VECTOR:
      /* int-vector destination can't normally work, fractional parts get rounded away */
      if ((is_t_vector(dest)) && (!is_typed_vector(dest)))
	{
	  const s7_double *src = float_vector_floats(source);
	  s7_pointer *dst = vector_elements(dest);
	  check_free_heap_size(sc, end - start);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    dst[j] = make_real_unchecked(sc, src[i]);
	  return(dest);
	}
      break;

    case T_INT_VECTOR:
      {
	const s7_int *src = int_vector_ints(source);
	if (is_float_vector(dest))
	  {
	    s7_double *dst = float_vector_floats(dest);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      dst[j] = (s7_double)(src[i]);
	    return(dest);
	  }
	if ((is_t_vector(dest)) && (!is_typed_vector(dest)))
	  {
	    s7_pointer *dst = vector_elements(dest);
	    check_free_heap_size(sc, end - start);
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      dst[j] = make_integer_unchecked(sc, src[i]);
	    return(dest);
	  }
	if (is_string(dest))
	  {
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		if ((src[i] < 0) || (src[i] > 255))
		  copy_element_error_with_type_nr(sc, caller, i + 1, s7_make_integer(sc, src[i]), an_unsigned_byte_string);
		string_value(dest)[j] = (uint8_t)(src[i]);
	      }
	    return(dest);
	  }
	if (is_byte_vector(dest))
	  {
	    for (s7_int i = start, j = 0; i < end; i++, j++)
	      {
		if ((src[i] < 0) || (src[i] > 255))
		  copy_element_error_with_type_nr(sc, caller, i + 1, s7_make_integer(sc, src[i]), an_unsigned_byte_string);
		byte_vector(dest, j) = (uint8_t)(src[i]);
	      }
	    return(dest);
	  }}
      break;

    case T_BYTE_VECTOR:
      if ((is_t_vector(dest)) && (!is_typed_vector(dest)))
	{
	  s7_pointer *dst = vector_elements(dest);
	  check_free_heap_size(sc, end - start);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    dst[j] = make_integer(sc, byte_vector(source, i));
	  return(dest);
	}
      if (is_int_vector(dest))
	{
	  s7_int *els = int_vector_ints(dest);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    els[j] = (s7_int)((uint8_t)(byte_vector(source, i)));
	  return(dest);
	}
      if (is_float_vector(dest))
	{
	  s7_double *els = float_vector_floats(dest);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    els[j] = (s7_double)((uint8_t)(byte_vector(source, i)));
	  return(dest);
	}
      break;

    case T_STRING:
      if ((is_t_vector(dest))  && (!is_typed_vector(dest)))
	{
	  s7_pointer *dst = vector_elements(dest);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    dst[j] = chars[(uint8_t)string_value(source)[i]];
	  return(dest);
	}
      if (is_int_vector(dest))
	{
	  s7_int *els = int_vector_ints(dest);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    els[j] = (s7_int)((uint8_t)(string_value(source)[i]));
	  return(dest);
	}
      if (is_float_vector(dest))
	{
	  s7_double *els = float_vector_floats(dest);
	  for (s7_int i = start, j = 0; i < end; i++, j++)
	    els[j] = (s7_double)((uint8_t)(string_value(source)[i]));
	  return(dest);
	}
      break;
      /* default (random_state, simple_block etc) is to let "set" handle it below */
    }

  if (is_pair(dest))
    {
      s7_pointer p = dest;
      if (is_float_vector(source))
	{
	  const s7_double *els = float_vector_floats(source);
	  check_free_heap_size(sc, end - start);
	  for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p))
	    set_car(p, make_real_unchecked(sc, els[i]));
	}
      else
	if (is_int_vector(source))
	  {
	    const s7_int *els = int_vector_ints(source);
	    check_free_heap_size(sc, end - start);
	    for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p))
	      set_car(p, make_integer_unchecked(sc, els[i]));
	  }
	else
	  for (s7_int i = start; (i < end) && (is_pair(p)); i++, p = cdr(p))
	    set_car(p, get(sc, source, i));
    }
  else /* if source == dest here, we're moving data backwards, so this is safe in either case */
    for (s7_int i = start, j = 0; i < end; i++, j++)
      set(sc, dest, j, get(sc, source, i));
  /* some choices probably should raise an error, but don't:
   *   (copy (make-hash-table) "1") ; nothing to copy (empty hash table), so no error
   */
  return(dest);
}

s7_pointer s7_copy(s7_scheme *sc, s7_pointer args) {return(s7_copy_1(sc, sc->copy_symbol, args));}

s7_pointer s7i_copy_1(s7_scheme *sc, s7_pointer caller, s7_pointer args)
{
  return(s7_copy_1(sc, caller, args));
}


