/* s7_symbol.c - symbol construction, symbol-table and initial value for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_symbol.h"
#include "s7_gc.h"
extern block_t *s7i_inline_mallocate(s7_scheme *sc, s7_int bytes);
#define make_symbol_with_strlen(Sc, Name) make_symbol(Sc, Name, safe_strlen(Name))
s7_pointer copy_tree_with_type(s7_scheme *sc, s7_pointer tree);
s7_pointer copy_tree(s7_scheme *sc, s7_pointer tree);
void add_saved_pointer(s7_scheme *sc, void *p);
void *s7i_sym_permalloc(s7_scheme *sc, s7_int bytes);
void s7i_sym_add_saved_pointer(s7_scheme *sc, void *p);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
#include "s7_internal_helpers.h"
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
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

s7_uint s7i_sym_raw_string_hash(const uint8_t *key, s7_int len);
s7_cell *s7i_sym_alloc_pointer(s7_scheme *sc);
void s7i_sym_remove_gensym_from_heap(s7_scheme *sc, s7_pointer x);
s7_pointer s7i_sym_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ);
void s7i_sym_add_gensym(s7_scheme *sc, s7_pointer p);
s7_pointer s7i_sym_g_string_to_symbol_1(s7_scheme *sc, s7_pointer str, s7_pointer caller);
s7_pointer s7i_sym_inline_make_symbol(s7_scheme *sc, const char *name, s7_int len);
void s7i_sym_add_semipermanent_object(s7_scheme *sc, s7_pointer obj);

uint8_t *alloc_symbol(s7_scheme *sc)
{
  #define SYMBOL_SIZE (3 * sizeof(s7_cell) + sizeof(block_t))
  #define ALLOC_SYMBOL_SIZE (64 * SYMBOL_SIZE)
  uint8_t *result;
  if (sc->alloc_symbol_k == ALLOC_SYMBOL_SIZE)
    {
      sc->alloc_symbol_cells = (uint8_t *)Malloc(ALLOC_SYMBOL_SIZE);
      s7i_sym_add_saved_pointer(sc, sc->alloc_symbol_cells);
      sc->alloc_symbol_k = 0;
    }
  result = &(sc->alloc_symbol_cells[sc->alloc_symbol_k]);
  sc->alloc_symbol_k += SYMBOL_SIZE;
  return(result);
}

s7_pointer make_semipermanent_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value)
{
  s7_pointer slot = s7i_sym_alloc_pointer(sc);
  set_full_type(slot, T_SLOT | T_UNHEAP);
  slot_set_symbol_and_value(slot, symbol, value);
  return(slot);
}

/* inline */ s7_pointer new_symbol(s7_scheme *sc, const char *name, s7_int len, s7_uint hash, uint32_t location) /* inline useless here 20-Oct-22 */
{
  /* name might not be null-terminated, these are semipermanent symbols even in s7_gensym; g_gensym handles everything separately */
  uint8_t *base = alloc_symbol(sc);
  const s7_pointer new_sym = (s7_pointer)base;
  const s7_pointer str = (s7_pointer)(base + sizeof(s7_cell));
  const s7_pointer p = (s7_pointer)(base + 2 * sizeof(s7_cell));
  uint8_t *val = (uint8_t *)s7i_sym_permalloc(sc, len + 1);
  memcpy((void *)val, (const void *)name, len);
  val[len] = '\0';

  full_type(str) = T_STRING | T_IMMUTABLE | T_UNHEAP;       /* avoid debugging confusion involving set_type (also below) */
  string_length(str) = len;
  string_value(str) = (char *)val;
  string_hash(str) = hash;

  full_type(new_sym) = T_SYMBOL | T_UNHEAP;
  symbol_set_name_cell(new_sym, str);
  set_global_slot(new_sym, sc->undefined);  /* undefined_slot? */
  symbol_info(new_sym) = (block_t *)(base + 3 * sizeof(s7_cell));
  set_initial_value(new_sym, sc->undefined);
  symbol_set_local_slot_unchecked_and_unincremented(new_sym, 0LL, sc->undefined);
  set_big_symbol_tag(new_sym, 0);
  set_small_symbol_tag(new_sym, 0);
  symbol_clear_shadows(new_sym);
  symbol_clear_ctr(new_sym); /* alloc_symbol uses malloc */
  symbol_clear_type(new_sym);

  if ((len > 1) &&                                    /* not 0, otherwise : is a keyword */
      ((name[0] == ':') || (name[len - 1] == ':')))   /* see s7test under keyword? for troubles if both colons are present */
    {
      s7_pointer slot, ksym;
      set_type_bit(new_sym, T_IMMUTABLE | T_KEYWORD);
      set_optimize_op(str, OP_CONSTANT);
      ksym = make_symbol(sc, (name[0] == ':') ? (const char *)(name + 1) : name, len - 1);
      keyword_set_symbol(new_sym, ksym);
      set_has_keyword(ksym);
      /* the keyword symbol needs to be semipermanent (not a gensym) else we have to laboriously gc-protect it */
      if ((is_gensym(ksym)) &&
	  (in_heap(ksym)))
	s7i_sym_remove_gensym_from_heap(sc, ksym);
      slot = make_semipermanent_slot(sc, new_sym, new_sym);
      set_global_slot(new_sym, slot);
      set_local_slot(new_sym, slot);
      set_immutable_slot(slot);
      /* we need to include this keyword in the symbol-table */
    }
  full_type(p) = T_PAIR | T_IMMUTABLE | T_UNHEAP;  /* add x to the symbol table */
  set_car(p, new_sym);
  set_cdr_unchecked(p, vector_element(sc->symbol_table, location));
  vector_element(sc->symbol_table, location) = p;
  pair_set_raw_hash(p, hash);
  pair_set_raw_len(p, (s7_uint)len); /* symbol name length, so it ought to fit! */
  pair_set_raw_name(p, string_value(str));

#if 0
  { /* high 6 bytes are probably unused, and index */
    uint32_t high_bits = block_size(symbol_info(new_sym)) >> 32;
    int32_t index = block_index(symbol_info(new_sym));
    if (high_bits != 0) fprintf(stderr, "%x ", high_bits);
    /* for use of index, need this above:
     * block_set_index(symbol_info(new_sym), location); symbol_location(new_sym), if gensym clear before free, or use only if not gensym
     *    or use sz bits instead -- only useful in remove_gensym_from_symbol_table.
     * if (index != location) fprintf(stderr, "index: %d ", index);
     */
  }
#endif
  return(new_sym);
}

s7_pointer symbol_table_find_by_name(s7_scheme *sc, const char *name, s7_uint hash, uint32_t location, s7_int len)
{
  for (s7_pointer syms = vector_element(sc->symbol_table, location); is_pair(syms); syms = cdr(syms))
    if ((hash == pair_raw_hash(syms)) &&
	(strings_are_equal_with_length(name, pair_raw_name(syms), len)))
      return(car(syms));
  return(sc->nil);
}

s7_pointer s7_symbol_table_find_name(s7_scheme *sc, const char *name)
{
  s7_int len = safe_strlen(name);
  s7_uint hash = s7i_sym_raw_string_hash((const uint8_t *)name, len);
  s7_pointer result = symbol_table_find_by_name(sc, name, hash, hash % SYMBOL_TABLE_SIZE, len);
  return((is_null(result)) ? NULL : result);
}

s7_pointer g_symbol_table(s7_scheme *sc, s7_pointer unused_args)
{
  #define H_symbol_table "(symbol-table) returns a vector containing the current contents (symbols) of s7's symbol-table"
  #define Q_symbol_table s7_make_signature(sc, 1, sc->is_vector_symbol)

  int32_t syms = 0;
  s7_pointer *entries = vector_elements(sc->symbol_table);

  /* this can't be optimized by returning the actual symbol-table (a vector of lists), because
   *    gensyms can cause the table's lists and symbols to change at any time.  This wreaks havoc
   *    on traversals like for-each.  So, symbol-table returns a snap-shot of the table contents
   *    at the time it is called.
   * can be called in gdb: p display(s7_eval_c_string(sc, "(for-each (lambda (x) (when (gensym? x) (format *stderr* \"~A \" x))) (symbol-table))"))
   */
  for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++)
    for (s7_pointer symlist = entries[i]; is_pair(symlist); symlist = cdr(symlist))
      syms++;
  if (syms > sc->max_vector_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "symbol-table size, ~D, is greater than (*s7* 'max-vector-length), ~D", 68),
			 s7i_wrap_integer(sc, syms), s7i_wrap_integer(sc, sc->max_vector_length)));
  {
    const s7_pointer vec = make_simple_vector(sc, syms);
    s7_pointer *els = vector_elements(vec);
    set_is_symbol_table(vec);
    for (int32_t i = 0, j = 0; i < SYMBOL_TABLE_SIZE; i++)
      for (s7_pointer symlist = entries[i]; is_pair(symlist); symlist = cdr(symlist))
	els[j++] = car(symlist);
    return(vec);
  }
}

bool s7_for_each_symbol_name(s7_scheme *sc, bool (*symbol_func)(const char *symbol_name, void *data), void *data)
{
  /* this includes the special constants #<unspecified> and so on for simplicity -- are there any others? */
  for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++)
    for (s7_pointer syms = vector_element(sc->symbol_table, i); is_pair(syms); syms = cdr(syms))
      if (symbol_func(symbol_name(car(syms)), data))
	return(true);
  return((symbol_func("#t", data))             || (symbol_func("#f", data))             ||
	 (symbol_func("#<unspecified>", data)) || (symbol_func("#<undefined>", data))   ||
	 (symbol_func("#<eof>", data))         ||
	 (symbol_func("#true", data))          || (symbol_func("#false", data)));
}

bool s7_for_each_symbol(s7_scheme *sc, bool (*symbol_func)(const char *symbol_name, void *data), void *data)
{
  for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++)
    for (s7_pointer syms = vector_element(sc->symbol_table, i); is_pair(syms); syms = cdr(syms))
      if (symbol_func(symbol_name(car(syms)), data))
	return(true);
  return(false);
}

void remove_gensym_from_symbol_table(s7_scheme *sc, s7_pointer sym)
{
  /* sym is a free cell at this point (we're called after the GC), but the name_cell is still intact */
  const uint32_t location = string_hash(symbol_name_cell(sym)) % SYMBOL_TABLE_SIZE;
  s7_pointer symbols = vector_element(sc->symbol_table, location);
  if (car(symbols) == sym)
    vector_element(sc->symbol_table, location) = cdr(symbols);
  else
    for (s7_pointer syms = cdr(symbols); is_pair(syms); symbols = syms, syms = cdr(syms))
      if (car(syms) == sym)
	{
	  set_cdr_unchecked(symbols, cdr(syms)); /* delete z */
	  return;
	}
}

s7_pointer s7_gensym(s7_scheme *sc, const char *prefix)
{
  const s7_int len = safe_strlen(prefix) + 32;
  block_t *b = s7i_mallocate(sc, len);
  char *name = (char *)block_data(b);
  /* there's no point in heroic efforts here to avoid name collisions -- the user can screw up no matter what we do */
  name[0] = '\0';
  {
    s7_int slen = catstrs(name, len, "{", (prefix) ? prefix : "", "}-", pos_int_to_str_direct(sc, sc->gensym_counter++), (char *)NULL);
    s7_uint hash = s7i_sym_raw_string_hash((const uint8_t *)name, slen);
    int32_t location = hash % SYMBOL_TABLE_SIZE;
    s7_pointer x = new_symbol(sc, name, slen, hash, location);  /* unheaped, safe against GC */
    set_type_bit(x, T_GENSYM);
    liberate(sc, b);
    return(x);
  }
}

s7_pointer g_gensym(s7_scheme *sc, s7_pointer args)
{
  #define H_gensym "(gensym (prefix \"gensym\")) returns a new, unused symbol"
  #define Q_gensym s7_make_signature(sc, 2, sc->is_gensym_symbol, sc->is_string_symbol)

  const char *prefix;
  s7_int plen;

  /* get symbol name */
  if (is_pair(args))
    {
      s7_pointer gname = car(args);
      if (!is_string(gname))
	return(s7i_sym_sole_arg_method_or_bust(sc, gname, sc->gensym_symbol, args, sc->type_names[T_STRING]));
      prefix = string_value(gname);
      plen = string_length(gname); /* was safe_strlen(prefix): were we stopping at #\null deliberately? */
    }
  else
    {
      prefix = "gensym";
      plen = 6;
    }

  {
    s7_int len = plen + 32; /* why 32 -- we need room for the gensym_counter integer, but (length "9223372036854775807") = 19, see gensym name collision loop below */
    /* it might be better (less predictable) to use a random number instead of gensym_counter, but that looks messy */
    block_t *b = s7i_mallocate(sc, len + sizeof(block_t) + 2 * sizeof(s7_cell));
    char *base = (char *)block_data(b);
    s7_pointer str = (s7_cell *)base;
    s7_pointer stc = (s7_cell *)(base + sizeof(s7_cell));
    block_t *ib = (block_t *)(base + 2 * sizeof(s7_cell));
    char *name = (char *)(base + sizeof(block_t) + 2 * sizeof(s7_cell));
    name[0] = '{';
    memcpy((void *)(name + 1), prefix, plen); /* memcpy is ok with plen==0, I think */
    name[plen + 1] = '}';
    name[plen + 2] = '-'; /* {gensym}-nnn */

    {
      s7_pointer new_gensym;
      s7_uint hash;
      uint32_t location;
      s7_int nlen;
      while (true)
	{
	  const char *p = pos_int_to_str(sc, sc->gensym_counter++, &len, '\0');
	  memcpy((void *)(name + plen + 3), (void *)p, len);
	  nlen = len + plen + 2;
	  name[nlen] = '\0';
	  hash = s7i_sym_raw_string_hash((const uint8_t *)name, nlen);
	  location = hash % SYMBOL_TABLE_SIZE;
	  if (is_null(symbol_table_find_by_name(sc, name, hash, location, nlen))) break;
	  if (sc->safety > no_safety)
	    s7_warn(sc, nlen + 25, "%s collides with gensym?\n", name);
	}

      /* make-string for symbol name */
      if (S7_DEBUGGING) full_type(str) = 0; /* here and below, this is needed to avoid set_type check errors (mallocate above) */
      set_full_type(str, T_STRING | T_IMMUTABLE); /* was T_UNHEAP? 17-Mar-25 */
      string_length(str) = nlen;
      string_value(str) = name;
      string_hash(str) = hash;

      /* allocate the symbol in the heap so GC'd when inaccessible */
      new_cell(sc, new_gensym, T_SYMBOL | T_GENSYM);
      symbol_set_name_cell(new_gensym, str);
      symbol_info(new_gensym) = ib;
      set_global_slot(new_gensym, sc->undefined);   /* undefined_slot? */
      set_initial_value(new_gensym, sc->undefined);
      symbol_set_local_slot_unchecked(new_gensym, 0LL, sc->undefined);
      symbol_clear_ctr(new_gensym);
      set_big_symbol_tag(new_gensym, 0);
      set_small_symbol_tag(new_gensym, 0);
      symbol_clear_shadows(new_gensym);
      symbol_clear_type(new_gensym);
      gensym_block(new_gensym) = b;

      /* place new symbol in symbol-table */
      if (S7_DEBUGGING) full_type(stc) = 0;
      set_full_type(stc, T_PAIR | T_IMMUTABLE); /* was T_UNHEAP? 17-Mar-25 */
      set_car(stc, new_gensym);
      set_cdr_unchecked(stc, vector_element(sc->symbol_table, location));
      vector_element(sc->symbol_table, location) = stc;
      pair_set_raw_hash(stc, hash);
      pair_set_raw_len(stc, (s7_uint)string_length(str));
      pair_set_raw_name(stc, string_value(str));

      s7i_sym_add_gensym(sc, new_gensym);
      return(new_gensym);
    }}
}

void s7i_string_append_length_error(s7_scheme *sc, s7_pointer caller, s7_int len)
{
  error_nr(sc, sc->out_of_range_symbol,
           set_elist_4(sc, wrap_string(sc, "~S new string length, ~D, is larger than (*s7* 'max-string-length): ~D", 70),
                       caller, s7i_wrap_integer(sc, len), s7i_wrap_integer(sc, sc->max_string_length)));
}

bool s7i_is_string_append_or_symbol_caller(s7_scheme *sc, s7_pointer caller)
{
  return((caller == sc->string_append_symbol) || (caller == sc->symbol_symbol));
}

s7_pointer mark_as_symbol_from_symbol(s7_pointer sym)
{
  set_is_symbol_from_symbol(sym);
  return(sym);
}

s7_pointer g_symbol(s7_scheme *sc, s7_pointer args)
{
  #define H_symbol "(symbol str ...) returns its string arguments concatenated and converted to a symbol"
  #define Q_symbol s7_make_circular_signature(sc, 1, 2, sc->is_symbol_symbol, sc->is_string_symbol)

  /* (let ((x 0)) (set! (symbol "x") 12)) ;symbol (a c-function) does not have a setter: (set! (symbol "x") 12)
   *   (let (((symbol "x") 3)) x) ; bad variable ((symbol "x")
   *   (let ((x 2)) (+ (symbol "x") 1)) ;+ first argument, x, is a symbol but should be a number
   *   maybe document this: (symbol...) just returns the symbol
   *   (let ((x 3)) (+ (symbol->value (symbol "x")) 1)) -> 4, (let ((x 0)) (apply set! (symbol "x") (list 32)) x) -> 32
   */
  s7_int len = 0;
  s7_pointer p;

  for (p = args; is_pair(p); p = cdr(p))
    if (is_string(car(p)))
      len += string_length(car(p));
    else break;
  if (is_pair(p))
    {
      if (is_null(cdr(args)))
	return(mark_as_symbol_from_symbol(s7i_sym_g_string_to_symbol_1(sc, car(args), sc->symbol_symbol)));
      return(mark_as_symbol_from_symbol(s7i_sym_g_string_to_symbol_1(sc, s7i_string_append_1(sc, args, sc->symbol_symbol), sc->symbol_symbol)));
    }
  if (len == 0)
    sole_arg_wrong_type_error_nr(sc, sc->symbol_symbol, car(args), wrap_string(sc, "a non-null string", 17));

  { /* can't use catstrs_direct here because it stops at embedded null */
    block_t *b = s7i_mallocate(sc, len + 1);
    char *name = (char *)block_data(b);
    s7_pointer sym;
    p = args;
    for (s7_int cur_len = 0; is_pair(p); p = cdr(p))
      {
	s7_pointer str = car(p);
	if (string_length(str) > 0)
	  {
	    memcpy((void *)(name + cur_len), (void *)string_value(str), string_length(str));
	    cur_len += string_length(str);
	  }}
    name[len] = '\0';
    sym = mark_as_symbol_from_symbol(s7i_sym_inline_make_symbol(sc, name, len));
    liberate(sc, b);
    return(sym);
  }
}

s7_pointer symbol_p_pp(s7_scheme *sc, s7_pointer str1, s7_pointer str2)
{
  char buf[256];
  s7_int len;
  if ((!is_string(str1)) || (!is_string(str2))) return(g_symbol(sc, set_plist_2(sc, str1, str2)));
  len = string_length(str1) + string_length(str2);
  if ((len == 0) || (len >= 256)) return(g_symbol(sc, set_plist_2(sc, str1, str2)));
  memcpy((void *)buf, (void *)string_value(str1), string_length(str1));
  memcpy((void *)(buf + string_length(str1)), (void *)string_value(str2), string_length(str2));
  return(mark_as_symbol_from_symbol(s7i_sym_inline_make_symbol(sc, buf, len)));
}

s7_pointer g_symbol_set_initial_value(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer symbol = car(args), value = cadr(args);
  if (!is_symbol(symbol))
    wrong_type_error_nr(sc, wrap_string(sc, "set! symbol-initial-value", 25), 1, symbol, sc->type_names[T_SYMBOL]);
  if (initial_value_is_defined(sc, symbol))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set! (symbol-initial-value '~S); it is immutable", 54), symbol));
  set_initial_value(symbol, value);
  if (in_heap(value)) s7i_sym_add_semipermanent_object(sc, value);
  /* should this tie into unlet? */
  return(value);
}

bool is_eq_initial_value(s7_pointer symbol, s7_pointer other)
{
  const s7_pointer init = initial_value(symbol);
  if (init == other) return(true);
  if (is_c_function(init)) return((is_c_function(other)) && (c_function_data(init) == c_function_data(other)));
  if (is_syntax(init)) return((is_syntax(other)) && (syntax_symbol(init) == syntax_symbol(other)));
  if (is_unspecified(init)) return(is_unspecified(other));
  if (is_c_macro(init)) return((is_c_macro(other)) && (c_macro_data(init) == c_macro_data(other)));
  return(false);
}

bool is_eq_initial_c_function_data(s7_pointer symbol, s7_pointer s_func)
{
  return((is_c_function(s_func)) && (c_function_data(s_func) == c_function_data(initial_value(symbol))));
}

void copy_initial_value(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer curval = initial_value(sym);
  if (!is_symbol(curval)) /* otherwise we end up with a copied symbol */
    {
      s7_pointer newval = s7i_sym_alloc_pointer(sc);
      memcpy((void *)newval, (void *)curval, sizeof(s7_cell));
      set_is_initial_value(newval);
      set_initial_value(sym, newval);
      /* fprintf(stderr, "%s[%d]: %s %s\n", __func__, __LINE__, string_value(s7_object_to_string(sc, sym, false)), string_value(s7_object_to_string(sc, newval, false))); */
    }
}

s7_pointer s7_symbol_set_initial_value(s7_scheme *sc, s7_pointer symbol, s7_pointer value)
{
  if (initial_value(symbol) == sc->undefined)
    {
      set_initial_value(symbol, value);
      /* copy_initial_value(sc, symbol); */
      if (in_heap(value)) s7i_sym_add_semipermanent_object(sc, value);
    }
  return(initial_value(symbol));
}

/* Functions migrated from src/s7.c */
s7_pointer copy_body(s7_scheme *sc, s7_pointer p)
{
  sc->w = p;
  if (tree_is_cyclic(sc, p)) /* don't wrap this in is_safety_checked */
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "copy: tree is cyclic: ~S", 24), p));
  s7i_check_free_heap_size(sc, tree_len(sc, p) * 2);
  return((sc->safety > no_safety) ? copy_tree_with_type(sc, p) : copy_tree(sc, p));
}

s7_pointer copy_closure(s7_scheme *sc, s7_pointer fnc)
{
  /* copy the source tree annotating (for eventual optimization), return a thing of the same type as fnc */
  s7_pointer new_fnc;
  const s7_pointer body = copy_body(sc, closure_body(fnc));
  if ((is_any_macro(fnc)) && (has_pair_macro(fnc)))
    {
      set_pair_macro(body, pair_macro(closure_body(fnc)));
      set_has_pair_macro(fnc);
    }
  new_cell(sc, new_fnc, full_type(fnc) & (~T_COLLECTED)); /* I'm paranoid about that is_collected bit */
  closure_set_pars(new_fnc, closure_pars(fnc));
  closure_set_body(new_fnc, body);
  closure_set_setter_or_map_list(new_fnc, closure_setter_or_map_list(fnc));
  closure_set_arity(new_fnc, closure_arity(fnc));
  closure_set_let(new_fnc, closure_let(fnc));
  return(new_fnc);
}

s7_pointer is_defined_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr)
{
  if (args == 2)
    {
      const s7_pointer arg2 = caddr(expr);
      if ((is_pair(arg2)) && (is_null(cdr(arg2))))
	{
	  if (car(arg2) == sc->rootlet_symbol)
	    return(sc->is_defined_in_rootlet);
	  if (car(arg2) == sc->unlet_symbol)
	    {
	      set_fn_direct(arg2, g_unlet_disabled);
	      return(sc->is_defined_in_unlet);
	    }}}
  return(func);
}

bool s7_is_defined(s7_scheme *sc, const char *name)
{
  s7_pointer symbol = s7_symbol_table_find_name(sc, name);
  if (!symbol) return(false);
  return(is_bound_symbol(sc, symbol));
}

bool is_defined_b_7p(s7_scheme *sc, s7_pointer sym)
{
  if (!is_symbol(sym)) return(method_or_bust(sc, sym, sc->is_defined_symbol, set_plist_1(sc, sym), sc->type_names[T_SYMBOL], 1) != sc->F);
  return(is_bound_symbol(sc, sym));
}

bool is_defined_b_7pp(s7_scheme *sc, s7_pointer sym, s7_pointer let) {return(g_is_defined(sc, set_plist_2(sc, sym, let)) != sc->F);}

void s7_define(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value) /* assumes let is a let */
{
  s7_pointer slot;
  if (T_Let(let) == sc->rootlet) let = sc->shadow_rootlet; /* if symbol is a gensym should we issue a warning? */
  slot = symbol_to_local_slot(sc, symbol, let);            /* x can be #<undefined> */
  if (is_slot(slot))
    slot_set_value_with_hook(slot, value);
  else
    {
      s7_make_slot(sc, let, symbol, value); /* I think this means C code can override "constant" defs */
      /* if let is rootlet, s7_make_slot makes a semipermanent_slot */
      if ((let == sc->shadow_rootlet) &&
	  (!is_slot(global_slot(symbol))))
	set_global_slot(symbol, local_slot(symbol));
    }
}

s7_pointer s7_define_variable(s7_scheme *sc, const char *name, s7_pointer value)
{
  s7_pointer sym = make_symbol_with_strlen(sc, name);
  s7_define(sc, sc->rootlet, sym, value);
  return(sym);
}

s7_pointer s7_define_variable_with_documentation(s7_scheme *sc, const char *name, s7_pointer value, const char *help)
{
  s7_pointer sym = s7_define_variable(sc, name, value);
  symbol_set_has_help(sym);
  symbol_set_help(sym, copy_string(help));
  add_saved_pointer(sc, symbol_help(sym));
  return(sym);
}

s7_pointer s7_define_constant_with_environment(s7_scheme *sc, s7_pointer let, const char *name, s7_pointer value)
{
  const s7_pointer sym = make_symbol_with_strlen(sc, name);
  s7_define(sc, T_Let(let), sym, value);
  set_immutable(sym);
  set_possibly_constant(sym);
  set_immutable(global_slot(sym)); /* might also be #<undefined> */
  set_immutable_slot(local_slot(sym));
  return(sym);
}

s7_pointer s7_define_constant(s7_scheme *sc, const char *name, s7_pointer value)
{
  return(s7_define_constant_with_environment(sc, sc->rootlet, name, value));
}

s7_pointer s7_define_constant_with_documentation(s7_scheme *sc, const char *name, s7_pointer value, const char *help)
{
  s7_pointer sym = s7_define_constant(sc, name, value);
  symbol_set_has_help(sym);
  symbol_set_help(sym, copy_string(help));
  add_saved_pointer(sc, symbol_help(sym));
  return(value); /* inconsistent with variable above, but consistent with define_function? */
}

/* Functions migrated from src/s7.c */
s7_uint raw_string_hash(const uint8_t *key, s7_int len) /* used in symbols, hash-tables */
{
  if (len <= 8)
    {
      s7_uint xs[1] = {0};
      memcpy((void *)xs, (const void *)key, len);
      return(xs[0]);
    }
  else
    {
#if 0
      s7_uint xs[2] = {0, 0};
      memcpy((void *)xs, (const void *)key, (len > 16) ? 16 : len);
      return(xs[0] + xs[1]);
#else
      /* this seems to be slightly faster.  Using start and end portions is worse. */
      if (len <= 16)
	{
	  s7_uint xs[2] = {0, 0};
	  memcpy((void *)xs, (const void *)key, len);
	  return(xs[0] + xs[1]);
	}
      else
	{
	  s7_uint xs[3] = {0, 0, 0};
	  memcpy((void *)xs, (const void *)key, (len > 24) ? 24 : len);
	  return(xs[0] + xs[1] + xs[2]);
	}
#endif
    }
}

s7_pointer inline_make_symbol(s7_scheme *sc, const char *name, s7_int len) /* inline out: ca 40=2% in tload */
{ /* name here might not be null-terminated or aligned */
  const s7_uint hash = raw_string_hash((const uint8_t *)name, len);
  const uint32_t location = hash % SYMBOL_TABLE_SIZE;

  if (len <= 8)
    {
      for (s7_pointer syms = vector_element(sc->symbol_table, location); is_pair(syms); syms = cdr(syms))
	if ((hash == pair_raw_hash(syms)) &&
	    ((s7_uint)len == pair_raw_len(syms)))
	  return(car(syms));
    }
  else /* checking name[len=='\0' and using strcmp if so was not a big win */
    for (s7_pointer syms = vector_element(sc->symbol_table, location); is_pair(syms); syms = cdr(syms))
      if ((hash == pair_raw_hash(syms)) &&
	  ((s7_uint)len == pair_raw_len(syms)) &&
	  (strings_are_equal_with_length(name, pair_raw_name(syms), len))) /* length here because name might not be null-terminated or aligned */
	return(car(syms));
  return(new_symbol(sc, name, len, hash, location));
}

s7_pointer make_symbol(s7_scheme *sc, const char *name, s7_int len) {return(inline_make_symbol(sc, name, len));}

s7_pointer s7_make_symbol(s7_scheme *sc, const char *name) {return(inline_make_symbol(sc, name, safe_strlen(name)));}

bool is_gensym_b_p(s7_pointer g) {return((is_symbol(g)) && (is_gensym(g)));}

s7_pointer s7i_make_symbol_with_length(s7_scheme *sc, const char *name, s7_int len) {return(make_symbol(sc, name, len));}

s7_pointer s7i_initial_value(s7_pointer symbol) {return(initial_value(symbol));}

void s7i_set_initial_value(s7_pointer symbol, s7_pointer value) {set_initial_value(symbol, value);}

bool s7i_initial_value_is_defined(s7_scheme *sc, s7_pointer symbol) {return(initial_value_is_defined(sc, symbol));}

s7_pointer s7_name_to_value(s7_scheme *sc, const char *name) {return(s7_symbol_value(sc, make_symbol_with_strlen(sc, name)));}

s7_pointer s7i_nil_string(void) {return(nil_string);}

s7_pointer s7i_set_plist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2) {return(set_plist_2(sc, x1, x2));}

s7_pointer s7i_set_ulist_1(s7_scheme *sc, s7_pointer x1, s7_pointer x2) {return(set_ulist_1(sc, x1, x2));}

void s7i_set_string_value(s7_pointer str, const char *val) {string_value(str) = (char *)val;}

char *s7i_string_value_ptr(s7_pointer str) {return(string_value(str));}

static Inline s7_pointer inline_make_string_with_length(s7_scheme *sc, const char *str, s7_int len)
{
  s7_pointer new_string;
  new_cell(sc, new_string, T_STRING | T_SAFE_PROCEDURE);
  string_block(new_string) = s7i_inline_mallocate(sc, len + 1);
  string_value(new_string) = (char *)block_data(string_block(new_string));
  if (str) memcpy((void *)string_value(new_string), (const void *)str, len);
  string_value(new_string)[len] = 0;
  string_length(new_string) = len;
  string_hash(new_string) = 0;
  add_string(sc, new_string);
  return(new_string);
}

s7_pointer make_string_with_length(s7_scheme *sc, const char *str, s7_int len)
{
  return(inline_make_string_with_length(sc, str, len)); /* packaged to avoid inlining everywhere */
}

s7_pointer g_string_to_symbol_1(s7_scheme *sc, s7_pointer str, s7_pointer caller)
{
  if (!is_string(str))
    return(method_or_bust_p(sc, str, caller, sc->type_names[T_STRING]));
  if (string_length(str) <= 0)
    sole_arg_wrong_type_error_nr(sc, caller, str, wrap_string(sc, "a non-null string", 17));
  return(make_symbol(sc, string_value(str), string_length(str)));
}

s7_pointer s7_symbol_initial_value(s7_pointer symbol) {return(initial_value(symbol));}








/* inline */ void clear_small_symbol_set(s7_scheme *sc)
{
  if (sc->small_symbol_tag == 0) /* or 2^32 - 1, but that's much slower than checking for 0 -- unsigned wrap around is defined in C */
    {
      s7_pointer *els = vector_elements(sc->symbol_table);
      for (int32_t i = 0; i < SYMBOL_TABLE_SIZE; i++) /* clear old small_symbol_tags */
	for (s7_pointer syms = els[i]; is_pair(syms); syms = cdr(syms))
	  set_small_symbol_tag(car(syms), 0);
      sc->small_symbol_tag = 1;
    }
  else sc->small_symbol_tag++;
}





