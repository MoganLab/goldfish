/* s7_object_seq_ops.c - generic reverse, fill! and append for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include "s7.h"
#include "s7_internal.h"
#include "s7_internal_helpers.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_scheme_let.h"
#include "s7_scheme_base.h"
#include "s7_scheme_complex.h"

#include "s7_object_seq_ops.h"
extern s7_pointer a_proper_list_string;
s7_pointer copy_proper_list(s7_scheme *sc, s7_pointer lst);
s7_pointer make_empty_string(s7_scheme *sc, s7_int len, char fill);
s7_pointer make_simple_complex_vector(s7_scheme *sc, s7_int len);
s7_pointer vector_method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ);
s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol);

#include "s7_object_sequence.h"
s7_pointer make_vector_1(s7_scheme *sc, s7_int len, bool filled, uint8_t typ);

#define T_WEAK_HASH                    T_MID_SAFE_STEPPER
#define set_weak_hash_table(p)         set_mid_type_bit(T_Hsh(p), T_WEAK_HASH)
#define set_is_typed_hash_table(p)     set_high_type_bit(T_Hsh(p), T_TYPED_HASH_TABLE)
#define set_typed_vector(p)            set_high_type_bit(T_Nvc(p), T_TYPED_VECTOR)
#define typed_vector_set_typer(p, Fnc) (T_Nvc(p))->object.vector.setv.fset = T_Prc(Fnc)
#define typed_vector_typer(p)          T_Prc((T_Nvc(p))->object.vector.setv.fset)
#define set_has_simple_elements(p)     set_high_type_bit(T_Nvc(p), T_SIMPLE_ELEMENTS)
#define is_typed_t_vector(p)           ((is_t_vector(p)) && (is_typed_vector(p)))
#define list_2(Sc, A, B)               cons_unchecked(Sc, A, cons(Sc, B, Sc->nil))
#define FILLED true
#define NOT_FILLED false
#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args) { s7_pointer _Func_; if ((has_active_methods(Sc, T_Obj(C_Obj))) && ((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) return(s7_apply_function(Sc, _Func_, Args)); }
#define LOOP_4(Code) do {Code; Code; Code; Code;} while (0)
#define LOOP_8(Code) do {Code; Code; Code; Code; Code; Code; Code; Code;} while (0)
extern s7_pointer int_zero, real_zero, a_sequence_string;
s7_pointer g_list_append(s7_scheme *sc, s7_pointer args);
s7_pointer hash_table_fill(s7_scheme *sc, s7_pointer args);
s7_pointer hash_table_reverse(s7_scheme *sc, s7_pointer old_table);
s7_pointer let_fill(s7_scheme *sc, s7_pointer args);
s7_pointer make_hash_table_procedures(s7_scheme *sc);
s7_pointer make_simple_byte_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_float_vector(s7_scheme *sc, s7_int len);
s7_pointer make_simple_int_vector(s7_scheme *sc, s7_int len);

#ifndef S7_DEBUGGING
  #define S7_DEBUGGING 0
#endif

/* type flag macros mirrored from s7.c (not in s7_internal.h). */
#define T_SIMPLE_ELEMENTS              (1 << 8)
#define T_SIMPLE_KEYS                  T_SIMPLE_ELEMENTS
#define T_TYPED_HASH_TABLE             T_HAS_LET_FILE
#define T_TYPED_VECTOR                 T_HAS_LET_FILE
#define OPT1_ANY                       (1 << 11)
#define OPT2_KEY                       (1 << 13)

#define byte_vector_length(p)          (T_BVc(p))->object.vector.length
#define c_object_fill(Sc, p)           c_object_info(Sc, p)->fill
#define c_object_reverse(Sc, p)        c_object_info(Sc, p)->reverse
#define set_opt1(p, x, r)              (p)->object.cons.opt1 = x
#define set_opt2(p, x, r)              (p)->object.cons.o2.opt2 = (s7_pointer)(x)
#define hash_table_set_key_typer(p, Fnc) set_opt1(hash_table_procedures(p), T_Prc(Fnc), OPT1_ANY)
#define hash_table_set_value_typer(p, Fnc) set_opt2(hash_table_procedures(p), T_Prc(Fnc), OPT2_KEY)
#define hash_table_set_procedures(p, Lst) hash_table_block(p)->ex.ex_ptr = T_Lst(Lst)
#define has_simple_elements(p)         has_high_type_bit(T_Nvc(p), T_SIMPLE_ELEMENTS)
#define is_simple_sequence(P)          (t_sequence_p[type(P)])
#define set_gc_protected2(Sc, Val)     set_stack_protected2(Sc, Val, OP_GC_PROTECT)
#define set_gc_protected3(Sc, Val)     set_stack_protected3(Sc, Val, OP_GC_PROTECT)
#define stack_top_code(Sc)             (Sc->stack_end[-4])
#define stack_top_let(Sc)              (Sc->stack_end[-3])
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = Val
#define set_stack_protected3(Sc, Val, Op) stack_top_let(Sc) = Val
#define weak_hash_iters(p)             hash_table_block(p)->ln.iter_or_size
#define add_vector(Sc, p)              add_to_gc_list(Sc, Sc->vectors, p)

/* -------------------------------- reverse -------------------------------- */
/* s7_reverse migrated to s7_liii_list.c */

/* s7_reverse sometimes tacks extra nodes on the end of a reversed circular list (it detects the cycle too late)
 *  (let ((lst (list 0))) (set! (cdr lst) lst) (reverse lst)) -> (#1=(0 . #1#) 0 0 0)
 */

static s7_pointer string_reverse(s7_scheme *sc, s7_pointer str)
{
  const char *source = string_value(str);
  const s7_int len = string_length(str);
  const char *end = (char *)(source + len);
  const s7_pointer new_str = make_empty_string(sc, len, '\0');
  char *dest = (char *)(string_value(new_str) + len);
  while (source < end) *(--dest) = *source++;
  return(new_str);
}

static s7_pointer byte_vector_reverse(s7_scheme *sc, s7_pointer bv)
{
  const uint8_t *source = byte_vector_bytes(bv);
  const s7_int len = byte_vector_length(bv);
  const uint8_t *end = (const uint8_t *)(source + len);
  const s7_pointer new_bv = make_simple_byte_vector(sc, len);
  uint8_t *dest = (uint8_t *)(byte_vector_bytes(new_bv) + len);
  while (source < end) *(--dest) = *source++;
  return(new_bv);
}

static s7_pointer int_vector_reverse(s7_scheme *sc, s7_pointer iv)
{
  s7_pointer new_iv;
  s7_int *dest;
  const s7_int *source = int_vector_ints(iv);
  const s7_int len = vector_length(iv);
  const s7_int *end = (s7_int *)(source + len);
  if (vector_rank(iv) > 1)
    new_iv = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, iv)), int_zero), sc->make_int_vector_symbol);
  else new_iv = make_simple_int_vector(sc, len);
  dest = (s7_int *)(int_vector_ints(new_iv) + len);
  while (source < end) *(--dest) = *source++;
  return(new_iv);
}

static s7_pointer float_vector_reverse(s7_scheme *sc, s7_pointer fv)
{
  s7_pointer new_fv;
  s7_double *dest;
  const s7_double *source = float_vector_floats(fv);
  const s7_int len = vector_length(fv);
  const s7_double *end = (s7_double *)(source + len);
  if (vector_rank(fv) > 1)
    new_fv = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, fv)), real_zero), sc->make_float_vector_symbol);
  else new_fv = make_simple_float_vector(sc, len);
  dest = (s7_double *)(float_vector_floats(new_fv) + len);
  while (source < end) *(--dest) = *source++;
  return(new_fv);
}

static s7_pointer complex_vector_reverse(s7_scheme *sc, s7_pointer cv)
{
  s7_pointer new_cv;
  s7_complex *dest;
  const s7_complex *source = complex_vector_complexes(cv);
  const s7_int len = vector_length(cv);
  const s7_complex *end = (s7_complex *)(source + len);
  if (vector_rank(cv) > 1)
    new_cv = s7i_make_vector_1(sc, set_plist_2(sc, g_vector_dimensions(sc, set_plist_1(sc, cv)), real_zero), sc->make_complex_vector_symbol);
  else new_cv = make_simple_complex_vector(sc, len);
  dest = (s7_complex *)(complex_vector_complexes(new_cv) + len);
  while (source < end) *(--dest) = *source++;
  return(new_cv);
}

static s7_pointer vector_reverse(s7_scheme *sc, s7_pointer vect)
{
  s7_pointer new_vect;
  s7_pointer *dest;
  const s7_pointer *source = vector_elements(vect);
  const s7_int len = vector_length(vect);
  const s7_pointer *end = (s7_pointer *)(source + len);
  if (vector_rank(vect) > 1)
    new_vect = g_make_vector(sc, set_plist_1(sc, g_vector_dimensions(sc, set_plist_1(sc, vect))));
  else new_vect = make_simple_vector(sc, len);
  dest = (s7_pointer *)(vector_elements(new_vect) + len);
  while (source < end) *(--dest) = *source++;
  if (is_typed_vector(vect))
    {
      set_typed_vector(new_vect);
      typed_vector_set_typer(new_vect, typed_vector_typer(vect));
      if (has_simple_elements(vect)) set_has_simple_elements(new_vect);
    }
  return(new_vect);
}

static s7_pointer c_object_reverse_1(s7_scheme *sc, s7_pointer obj)
{
  if_c_object_method_exists_return_value(sc, obj, sc->reverse_symbol, set_plist_1(sc, obj));
  if (!c_object_reverse(sc, obj))
    syntax_error_nr(sc, "attempt to reverse ~S?", 22, obj);
  return((*(c_object_reverse(sc, obj)))(sc, set_plist_1(sc, obj)));
}

static s7_pointer let_reverse(s7_scheme *sc, s7_pointer obj)
{
  if_let_method_exists_return_value(sc, obj, sc->reverse_symbol, set_plist_1(sc, obj));
  error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "can't reverse let: ~S", 21), obj));
#ifdef __TINYC__
  return(NULL); /* won't happen but placate tcc */
#endif
}

s7_pointer reverse_p_p(s7_scheme *sc, s7_pointer obj)
{
  sc->temp3 = obj;
  if (is_pair(obj)) return(s7_reverse(sc, obj)); /* by far the most common case */
  switch (type(obj))
    {
    case T_NIL:            return(sc->nil);
    /* case T_PAIR:        return(s7_reverse(sc, obj)); */
    case T_STRING:         return(string_reverse(sc, obj));
    case T_BYTE_VECTOR:    return(byte_vector_reverse(sc, obj));
    case T_INT_VECTOR:     return(int_vector_reverse(sc, obj));
    case T_FLOAT_VECTOR:   return(float_vector_reverse(sc, obj));
    case T_COMPLEX_VECTOR: return(complex_vector_reverse(sc, obj));
    case T_VECTOR:         return(vector_reverse(sc, obj));
    case T_HASH_TABLE:     return(hash_table_reverse(sc, obj));
    case T_C_OBJECT:       return(c_object_reverse_1(sc, obj));
    case T_LET:            return(let_reverse(sc, obj));
    default:
      return(method_or_bust_p(sc, obj, sc->reverse_symbol, a_sequence_string));
    }
  return(sc->nil);
}

/* g_reverse is now defined in s7_scheme_predicate.c */

/* any_list_reverse_in_place migrated to s7_liii_list.c */

static s7_pointer string_or_byte_vector_reverse_in_place(s7_scheme *sc, s7_pointer str)
{
  s7_int len;
  uint8_t *bytes;
  if (is_string(str))
    {
      len = string_length(str);
      bytes = (uint8_t *)string_value(str);
    }
  else
    {
      len = byte_vector_length(str);
      bytes = byte_vector_bytes(str);
    }
  if (len < 2) return(str);
  if (is_immutable(str)) /* "" might be immutable but we want (reverse! "") to return "" */
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, str));

#if (defined(__linux__)) && (defined(__GLIBC__)) /* need byteswp.h */
  /* this code (from StackOverflow with changes) is much faster: */
#include <byteswap.h>
  if ((len & 0x7f) == 0)
    {
      uint32_t *dst = (uint32_t *)(bytes + len - 4);
      uint32_t *src = (uint32_t *)bytes;
      while (src < dst)
	{
	  uint32_t a, b;
	  LOOP_4(a = *src; b = *dst; *src++ = bswap_32(b); *dst-- = bswap_32(a));
	  LOOP_4(a = *src; b = *dst; *src++ = bswap_32(b); *dst-- = bswap_32(a));
	  LOOP_4(a = *src; b = *dst; *src++ = bswap_32(b); *dst-- = bswap_32(a));
	  LOOP_4(a = *src; b = *dst; *src++ = bswap_32(b); *dst-- = bswap_32(a));
	}}
  else
    if ((len & 0x1f) == 0) /* 4-bytes at a time, 4 times per loop == 16 */
      {
	uint32_t *dst = (uint32_t *)(bytes + len - 4);
	uint32_t *src = (uint32_t *)bytes;
	while (src < dst)
	  {
	    uint32_t a, b;
	    LOOP_4(a = *src; b = *dst; *src++ = bswap_32(b); *dst-- = bswap_32(a));
	  }}
    else
#endif
      {
	char *s1 = (char *)bytes;
	char *s2 = (char *)(s1 + len - 1);
	while (s1 < s2) {char c; c = *s1; *s1++ = *s2; *s2-- = c;}
      }
  return(str);
}

static s7_pointer int_vector_reverse_in_place(s7_scheme *sc, s7_pointer vec)
{
  const s7_int len = vector_length(vec);
  if (len < 2)
    return(vec); /* (reverse! #i()) -> #i() independent of immutable bit */
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, vec));
  {
    s7_int *ints1 = int_vector_ints(vec);
    s7_int *ints2 = (s7_int *)(ints1 + len - 1);
    if ((len & 0x3f) == 0) /* 63 for 2 32's */
      while (ints1 < ints2)
	{
	  s7_int c;
	  LOOP_8(c = *ints1; *ints1++ = *ints2; *ints2-- = c);
	  LOOP_8(c = *ints1; *ints1++ = *ints2; *ints2-- = c);
	  LOOP_8(c = *ints1; *ints1++ = *ints2; *ints2-- = c);
	  LOOP_8(c = *ints1; *ints1++ = *ints2; *ints2-- = c);
	}
    else
      if ((len & 0xf) == 0) /* not 0x7 -- odd multiple of 8 will leave center ints unreversed (we're moving 2 at a time) */
	while (ints1 < ints2)
	  {
	    s7_int c;
	    LOOP_8(c = *ints1; *ints1++ = *ints2; *ints2-- = c);
	  }
      else while (ints1 < ints2) {s7_int c; c = *ints1; *ints1++ = *ints2; *ints2-- = c;}
  }
  return(vec);
}

static s7_pointer float_vector_reverse_in_place(s7_scheme *sc, s7_pointer fv)
{
  const s7_int len = vector_length(fv);
  if (len < 2) return(fv);
  if (is_immutable_vector(fv))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, fv));
  {
    s7_double *flts1 = float_vector_floats(fv);
    s7_double *flts2 = (s7_double *)(flts1 + len - 1);
    if ((len & 0x3f) == 0) /* 63 for 2 32's */
      while (flts1 < flts2)
	{
	  s7_double x;
	  LOOP_8(x = *flts1; *flts1++ = *flts2; *flts2-- = x);
	  LOOP_8(x = *flts1; *flts1++ = *flts2; *flts2-- = x);
	  LOOP_8(x = *flts1; *flts1++ = *flts2; *flts2-- = x);
	  LOOP_8(x = *flts1; *flts1++ = *flts2; *flts2-- = x);
	}
    else
      if ((len & 0xf) == 0)
	while (flts1 < flts2)
	  {
	    s7_double x;
	    LOOP_8(x = *flts1; *flts1++ = *flts2; *flts2-- = x);
	  }
      else while (flts1 < flts2) {s7_double x; x = *flts1; *flts1++ = *flts2; *flts2-- = x;}
  }
  return(fv);
}

static s7_pointer complex_vector_reverse_in_place(s7_scheme *sc, s7_pointer cv)
{
  const s7_int len = vector_length(cv);
  s7_complex *cmplx1 = complex_vector_complexes(cv), *cmplx2;
  if (len < 2) return(cv);
  if (is_immutable_vector(cv))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, cv));
  cmplx2 = (s7_complex *)(cmplx1 + len - 1);
  while (cmplx1 < cmplx2) {s7_complex z; z = *cmplx1; *cmplx1++ = *cmplx2; *cmplx2-- = z;}
  return(cv);
}

static s7_pointer vector_reverse_in_place(s7_scheme *sc, s7_pointer vec)
{
  const s7_int len = vector_length(vec);
  if (len < 2) return(vec);
  if (is_immutable_vector(vec))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, vec));
  {
    s7_pointer *vect1 = vector_elements(vec);
    s7_pointer *vect2 = (s7_pointer *)(vect1 + len - 1);
    if ((len & 0x3f) == 0) /* 63 for 2 32's */
      while (vect1 < vect2)
	{
	  s7_pointer c;
	  LOOP_8(c = *vect1; *vect1++ = *vect2; *vect2-- = c);
	  LOOP_8(c = *vect1; *vect1++ = *vect2; *vect2-- = c);
	  LOOP_8(c = *vect1; *vect1++ = *vect2; *vect2-- = c);
	  LOOP_8(c = *vect1; *vect1++ = *vect2; *vect2-- = c);
	}
    else
      if ((len & 0xf) == 0)
	while (vect1 < vect2)
	  {
	    s7_pointer c;
	    LOOP_8(c = *vect1; *vect1++ = *vect2; *vect2-- = c);
	  }
      else while (vect1 < vect2) {s7_pointer c; c = *vect1; *vect1++ = *vect2; *vect2-- = c;}
  }
  return(vec);
}

static s7_pointer reverse_pair_in_place(s7_scheme *sc, s7_pointer obj, s7_pointer args)
{
  if (is_immutable_pair(obj))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, obj));
  {
    s7_pointer lst = any_list_reverse_in_place(sc, sc->nil, obj);
    if (is_null(lst))
      {
	if (!s7_is_proper_list(sc, obj))
	  type_error_nr(sc, sc->reverseb_symbol, 1, car(args), wrap_string(sc, "a proper list", 13));
	type_error_nr(sc, sc->reverseb_symbol, 1, car(args), wrap_string(sc, "a mutable proper list", 21));
      }
    return(lst);
  }
  /* (reverse! obj) is supposed to change p directly and lisp programmers expect reverse! to be fast
   * so in a sense this is different from the other cases: it assumes (set! obj (reverse! obj))
   * To make (reverse! p) direct:
   *    for (l = p, r = cdr(p); is_pair(r); l = r, r = cdr(r)) opt1(r) = l;
   *    if (!is_null(r)) sole_arg_wrong_type_error_nr(sc, sc->reverseb_symbol, p, a_proper_list_string);
   *    for (r = l, l = p; l != r; l = cdr(l)) {t = car(l); set_car(l, car(r)); set_car(r, t); if (cdr(l) != r) r = opt1(r);}
   * immutable check is needed else (reverse! (catch #t 1 cons)) clobbers sc->wrong_type_arg_info
   */
}

static s7_pointer reverse_in_place_via_method(s7_scheme *sc, s7_pointer obj)
{
  if (is_immutable(obj))
    {
      if (is_simple_sequence(obj))
	immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->reverseb_symbol, obj));
      sole_arg_type_error_nr(sc, sc->reverseb_symbol, obj, a_sequence_string);
    }
  if ((is_simple_sequence(obj)) &&
      (!has_active_methods(sc, obj)))
    sole_arg_type_error_nr(sc, sc->reverseb_symbol, obj, wrap_string(sc, "a vector, string, or list", 25));
  return(vector_method_or_bust_p(sc, obj, sc->reverseb_symbol, a_sequence_string));
}

s7_pointer g_reverse_in_place(s7_scheme *sc, s7_pointer args)
{
  /* (reverse v) is only slighly faster than (reverse! (copy v)) */
  const s7_pointer obj = car(args);

  switch (type(obj))
    {
    case T_PAIR:           return(reverse_pair_in_place(sc, obj, args));
    case T_BYTE_VECTOR:
    case T_STRING:         return(string_or_byte_vector_reverse_in_place(sc, obj));
    case T_INT_VECTOR:     return(int_vector_reverse_in_place(sc, obj));
    case T_FLOAT_VECTOR:   return(float_vector_reverse_in_place(sc, obj));
    case T_COMPLEX_VECTOR: return(complex_vector_reverse_in_place(sc, obj));
    case T_VECTOR:         return(vector_reverse_in_place(sc, obj));
    case T_NIL:            return(sc->nil); /* (reverse! ()) -> () */
    default:               return(reverse_in_place_via_method(sc, obj));
    }
  return(obj);
}


/* -------------------------------- fill! -------------------------------- */
static s7_pointer pair_fill(s7_scheme *sc, s7_pointer args) /* args=(list tree-to-fill fill-val start end) */
{
  /* ambiguous ("tree-fill"?) but if it's like vector-fill, we just stomp on the top level */
  const s7_pointer obj = car(args);
  const s7_pointer val = cadr(args);
  s7_int i, start = 0, end, len;

#if WITH_HISTORY
  if ((is_immutable_pair(obj)) && (obj != sc->eval_history1) && (obj != sc->eval_history2))
#else
    if (is_immutable_pair(obj))
#endif
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->fill_symbol, obj));
  if (obj == global_value(sc->features_symbol)) /* (let_id(sc->curlet) == symbol_id(sc->features_symbol)) && (obj == local_value(sc->features_symbol))) */
    error_nr(sc, sc->out_of_range_symbol, set_elist_1(sc, wrap_string(sc, "can't fill! *features*", 22)));
  if (obj == global_value(sc->libraries_symbol))
    error_nr(sc, sc->out_of_range_symbol, set_elist_1(sc, wrap_string(sc, "can't fill! *libraries*", 23)));

  len = s7_list_length(sc, obj);
  end = len;
  if (end < 0) end = -end; else {if (end == 0) end = 123123123;}
  if (!is_null(cddr(args)))
    {
      s7_pointer p = s7i_start_and_end(sc, sc->fill_symbol, args, 3, cddr(args), &start, &end);
      if (p != sc->unused) return(p);
      if (start == end) return(val);
    }
  if (len > 0)
    {
      s7_pointer p;
      if (end < len) len = end;
      for (i = 0, p = obj; i < start; p = cdr(p), i++);
      for (; i < len; p = cdr(p), i++) set_car(p, val);
      return(val);
    }
  i = 0;
  for (s7_pointer lst = obj, slow = obj; ; i++)
    {
      if ((end > 0) && (i >= end))
	return(val);
      if (i >= start) set_car(lst, val);
      if (!is_pair(cdr(lst)))
	{
	  if (!is_null(cdr(lst)))
	    set_cdr(lst, val);
	  return(val);
	}
      lst = cdr(lst);
      if ((i & 1) != 0) slow = cdr(slow);
      if (lst == slow)
	return(val);
    }
  return(val);
}

s7_pointer s7_fill(s7_scheme *sc, s7_pointer args)
{

  /* individual functions below check for immutable objects (rather than checking once for all here) because
   *   they are used elsewhere, and there are complications (the history lists in pair_fill for example).
   * However, obj might have a setter which disallows val -- I guess we'll run that setter using val,
   *   to get the fill value to use (or raise an error).  But here we have the value not the symbol/slot!
   */
  const s7_pointer obj = car(args);
  switch (type(obj))
    {
    case T_STRING:     return(g_string_fill(sc, args)); /* redundant type check here and below */
    case T_PAIR:       return(pair_fill(sc, args));
    case T_HASH_TABLE: return(hash_table_fill(sc, args));

    case T_NIL:
      if (!is_null(cddr(args)))  /* (fill! () 1 21 #\a)? */
	syntax_error_nr(sc, "fill! () ... includes indices: ~S?", 34, cddr(args));
      return(cadr(args));        /* this parallels the empty vector case */

    case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_COMPLEX_VECTOR:
      return(s7i_vector_fill_1(sc, sc->fill_symbol, args));

    case T_LET:
      if_let_method_exists_return_value(sc, obj, sc->fill_symbol, args);
      return(let_fill(sc, args));

    case T_C_OBJECT:
      if_c_object_method_exists_return_value(sc, obj, sc->fill_symbol, args);
      if (!c_object_fill(sc, obj)) /* default is NULL (s7_make_c_type) */
	syntax_error_nr(sc, "attempt to fill ~S?", 19, obj);
      return((*(c_object_fill(sc, obj)))(sc, args));

    default:
      if_method_exists_return_value(sc, obj, sc->fill_symbol, args);
    }
  wrong_type_error_nr(sc, sc->fill_symbol, 1, obj, a_sequence_string); /* (fill! 1 0) */
  return(NULL);
}



/* -------------------------------- append -------------------------------- */
static s7_int total_sequence_length(s7_scheme *sc, s7_pointer args, s7_pointer caller, uint8_t typ)
{
  s7_pointer seqs = args;
  s7_int len = 0;
  for (s7_int i = 1; is_pair(seqs); seqs = cdr(seqs), i++)
    {
      const s7_pointer seq = car(seqs);
      const s7_int n = s7i_sequence_length(sc, seq);
      if ((n > 0) &&
	  (typ != T_FREE) &&
	  ((type(seq) == T_HASH_TABLE) ||  /* can't append hash-tables (no obvious meaning to the operation) */
	   ((type(seq) == T_LET) &&        /*   similarly for lets, unless this is a mock-string or something similar */
	    ((!has_active_methods(sc, seq)) || (find_method(sc, seq, caller) == sc->undefined)))))
	wrong_type_error_nr(sc, caller, i, seq, sc->type_names[typ]);
      if (n < 0)
	wrong_type_error_nr(sc, caller, i, seq, (is_pair(seq)) ? a_proper_list_string : a_sequence_string);
      len += n;
    }
  return(len);
}

s7_pointer s7i_vector_append(s7_scheme *sc, s7_pointer args, uint8_t typ, s7_pointer caller)
{
  s7_pointer new_vec, p = args, pargs, vtyper = NULL;
  s7_pointer *v_elements = NULL;
  s7_double *fv_elements = NULL;
  s7_complex *cv_elements = NULL;
  s7_int *iv_elements = NULL;
  uint8_t *byte_elements = NULL;
  s7_int len;
  bool typed;

  gc_protect_via_stack(sc, args);
  len = total_sequence_length(sc, args, caller, (typ == T_VECTOR) ? T_FREE : ((typ == T_COMPLEX_VECTOR) ? T_COMPLEX : ((typ == T_FLOAT_VECTOR) ? T_REAL : T_INTEGER)));
  if (len > sc->max_vector_length)
    {
      unstack_gc_protect(sc);
      error_nr(sc, sc->out_of_range_symbol,
	       set_elist_4(sc, wrap_string(sc, "~S new vector length, ~D, is larger than (*s7* 'max-vector-length): ~D", 70),
			   caller,
			   s7_make_integer(sc, len),
			   s7_make_integer(sc, sc->max_vector_length)));
    }
  new_vec = make_vector_1(sc, len, (typ == T_VECTOR) ? FILLED : NOT_FILLED, typ);  /* might hit GC in loop below so we can't use NOT_FILLED here (??) */
  typed = (typ == T_VECTOR);
  set_gc_protected2(sc, new_vec);
  add_vector(sc, new_vec);
  if (len == 0)
    {
      unstack_gc_protect(sc);
      return(new_vec);
    }
  if (typ == T_VECTOR)
    v_elements = vector_elements(new_vec);
  else
    if (typ == T_FLOAT_VECTOR)
      fv_elements = float_vector_floats(new_vec);
    else
      if (typ == T_INT_VECTOR)
	iv_elements = int_vector_ints(new_vec);
      else
	if (typ == T_COMPLEX_VECTOR)
	  cv_elements = complex_vector_complexes(new_vec);
	else byte_elements = byte_vector_bytes(new_vec);

  pargs = list_2(sc, sc->F, new_vec); /* car set below */
  /* push_stack_no_let(sc, OP_GC_PROTECT, new_vec, pargs); */
  set_gc_protected3(sc, pargs);
  for (s7_int i = 0; is_pair(p); p = cdr(p))    /* in-place copy by goofing (temporarily) with new_vec's elements pointer */
    {
      const s7_pointer vec = car(p);
      const s7_int n = s7i_sequence_length(sc, vec);
      if (n > 0)
	{
	  if ((typed) && (is_typed_t_vector(vec)))
	    {
	      if (!vtyper)
		vtyper = typed_vector_typer(vec);
	      else
		if (vtyper != typed_vector_typer(vec))
		  typed = false;
	    }
	  else typed = false;
	  vector_length(new_vec) = n;
	  set_car(pargs, vec);
	  s7_copy_1(sc, caller, pargs);             /* not set_plist_2 here! */
	  vector_length(new_vec) = 0;               /* so GC doesn't march off the end */
	  i += n;
	  if (typ == T_VECTOR)
	    vector_elements(new_vec) = (s7_pointer *)(v_elements + i);
	  else
	    if (typ == T_FLOAT_VECTOR)
	      float_vector_floats(new_vec) = (s7_double *)(fv_elements + i);
	    else
	      if (typ == T_INT_VECTOR)
		int_vector_ints(new_vec) = (s7_int *)(iv_elements + i);
	      else
		if (typ == T_COMPLEX_VECTOR)
		  complex_vector_complexes(new_vec) = (s7_complex *)(cv_elements + i);
		else byte_vector_bytes(new_vec) = (uint8_t *)(byte_elements + i);
	}}
  /* unstack_gc_protect(sc); */
  if (typ == T_VECTOR)
    vector_elements(new_vec) = v_elements;
  else
    if (typ == T_FLOAT_VECTOR)
      float_vector_floats(new_vec) = fv_elements;
    else
      if (typ == T_INT_VECTOR)
	int_vector_ints(new_vec) = iv_elements;
      else
	if (typ == T_COMPLEX_VECTOR)
	  complex_vector_complexes(new_vec) = cv_elements;
	else byte_vector_bytes(new_vec) = byte_elements;
  vector_length(new_vec) = len;
  if ((typed) && (vtyper))
    {
      set_typed_vector(new_vec);
      typed_vector_set_typer(new_vec, vtyper);
    }
  unstack_gc_protect(sc);
  return(new_vec);
}

static s7_pointer hash_table_append(s7_scheme *sc, s7_pointer args)
{
  s7_pointer new_table, key_typer = NULL, value_typer = NULL;
  bool typed = true;
  gc_protect_via_stack(sc, args);
  check_stack_size(sc);
  new_table = s7_make_hash_table(sc, sc->default_hash_table_length);
  set_gc_protected2(sc, new_table);
  for (s7_pointer seqs = args; is_pair(seqs); seqs = cdr(seqs))
    {
      const s7_pointer seq = car(seqs);
      if (!s7i_sequence_is_empty(sc, seq))
	{
	  /* perhaps check seq-length+hash_table_entries(new_table) > sc->max_vector_length here? */
	  s7_copy_1(sc, sc->append_symbol, set_plist_2(sc, seq, new_table));
	  if ((typed) && (is_hash_table(seq)) && (is_typed_hash_table(seq)))
	    {
	      if (!key_typer)
		{ /* the equality/mapping procedures are either partly implicit or in hash-table-procedures -- a bit of a mess currently */
		  key_typer = hash_table_key_typer(seq);
		  value_typer = hash_table_value_typer(seq);
		}
	      else
		if ((hash_table_key_typer(seq) != key_typer) ||
		    (hash_table_value_typer(seq) != value_typer))
		  typed = false;
	    }
	  else typed = false;
	}}
  if ((typed) && (key_typer))
    {
      hash_table_set_procedures(new_table, make_hash_table_procedures(sc));
      set_is_typed_hash_table(new_table);
      hash_table_set_key_typer(new_table, key_typer);
      hash_table_set_value_typer(new_table, value_typer);
    }
  if (is_weak_hash_table(car(args))) /* 16-May-23, args gc protected above, should we limit weak-hash result to pure weak-hash args? */
    {
      set_weak_hash_table(new_table);
      weak_hash_iters(new_table) = 0;
    }
  set_plist_2(sc, sc->nil, sc->nil);
  unstack_gc_protect(sc);
  return(new_table);
}

static s7_pointer let_append(s7_scheme *sc, s7_pointer args)
{
  s7_pointer new_let;
  const s7_pointer let = car(args);
  if_let_method_exists_return_value(sc, let, sc->append_symbol, args);
  gc_protect_via_stack(sc, args);
  new_let = make_let(sc, sc->rootlet);
  set_gc_protected2(sc, new_let);
  for (s7_pointer seqs = args; is_pair(seqs); seqs = cdr(seqs))
    if (!s7i_sequence_is_empty(sc, car(seqs)))
      s7_copy_1(sc, sc->append_symbol, set_plist_2(sc, car(seqs), new_let));
  set_plist_2(sc, sc->nil, sc->nil);
  unstack_gc_protect(sc);
  return(new_let);
}

s7_pointer g_append(s7_scheme *sc, s7_pointer args)
{

  if (is_null(args)) return(sc->nil);         /* (append) -> () */
  if (is_null(cdr(args))) return(car(args));  /* (append <anything>) -> <anything> */
  sc->value = args;
  args = copy_proper_list(sc, args);          /* copied since other args might invoke methods */
  sc->value = args;
  switch (type(car(args)))
    {
    case T_NIL:        return(g_list_append(sc, cdr(args)));
    case T_PAIR:       return(g_list_append(sc, args));
    case T_STRING:     return(s7i_string_append_1(sc, args, sc->append_symbol));
      /* should this work in the generic append: (append "12" #\3) -- currently an error, (append (list 1 2) 3) -> '(1 2 . 3), but vector is error */
    case T_HASH_TABLE: return(hash_table_append(sc, args));
    case T_LET:        return(let_append(sc, args));
    case T_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return(s7i_vector_append(sc, args, type(car(args)), sc->append_symbol));
    case T_C_OBJECT:   if_c_object_method_exists_return_value(sc, car(args), sc->append_symbol, args); break;
    default: if_method_exists_return_value(sc, car(args), sc->append_symbol, args);
    }
  wrong_type_error_nr(sc, sc->append_symbol, 1, car(args), a_sequence_string); /* (append 1 0) */
  return(NULL);
}

s7_pointer append_p_ppp(s7_scheme *sc, s7_pointer p1, s7_pointer p2, s7_pointer p3) {return(g_append(sc, set_plist_3(sc, p1, p2, p3)));}

s7_pointer s7_append(s7_scheme *sc, s7_pointer a, s7_pointer b)
{
  if (is_pair(a))
    {
      s7_pointer q, p, np;
      if ((!is_pair(b)) && (!is_null(b)))
	return(g_list_append(sc, list_2(sc, a, b)));
      sc->temp9 = a; /* tempx? */
      sc->temp7 = b; /* GC protect b across the copy loop below (it is not otherwise protected here) */
      q = list_1(sc, car(a));
      begin_temp(sc->temp6, q);
      p = cdr(a);
      np = q;
      for (s7_pointer op = a; (is_pair(p)) && (p != op); p = cdr(p), np = cdr(np), op = cdr(op))
	{
	  set_cdr(np, list_1_unchecked(sc, car(p))); p = cdr(p); np = cdr(np);
	  if (!is_pair(p)) break;
	  set_cdr(np, list_1(sc, car(p)));
	}
      end_temp(sc->temp6);
      sc->temp7 = sc->unused;
      if (!is_null(p))
	wrong_type_error_nr(sc, sc->append_symbol, 1, a, a_proper_list_string);
      sc->temp9 = sc->unused;
      set_cdr(np, b);
      return(q);
    }
  if (is_null(a)) return(b);
  return(g_append(sc, set_plist_2(sc, a, b)));
}


s7_pointer append_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr)
{
  if (args == 2) return(sc->append_2);
  return(func);
}

