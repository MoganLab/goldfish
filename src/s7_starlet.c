/* s7_starlet.c - *s7* starlet implementation for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_starlet.h"
#include "s7_continuation.h"
#include "s7_stacktrace.h"
#include "s7_scheme_base.h"
#include "s7_scheme_char.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_let.h"
#include "s7_scheme_predicate.h"
#include "s7_scheme_read.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_write.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* cross-TU helpers implemented in s7.c */
s7_pointer s7i_star_alloc_pointer(s7_scheme *sc);
s7_pointer s7i_make_symbol_with_length(s7_scheme *sc, const char *s, s7_int len);
block_t *s7i_mallocate(s7_scheme *sc, s7_int bytes);
s7_pointer make_semipermanent_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_unchecked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
block_t *s7i_mallocate(s7_scheme *sc, s7_int bytes);
s7_pointer block_to_string(s7_scheme *sc, block_t *block, s7_int len);
void check_free_heap_size(s7_scheme *sc, s7_int size);
const char *type_name_from_type(int32_t typ, article_t article);
s7_pointer reverse_in_place_unchecked(s7_scheme *sc, s7_pointer term, s7_pointer list);
s7_pointer profile_info_out(s7_scheme *sc);
s7_pointer make_profile_info(s7_scheme *sc);
s7_pointer clear_profile_info(s7_scheme *sc);
s7_pointer iterator_quit(s7_scheme *sc, s7_pointer iterator);
s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
bool is_a_feature(const s7_pointer sym, s7_pointer lst);
s7_int let_length(s7_scheme *sc, s7_pointer let);
s7_pointer copy_proper_list(s7_scheme *sc, s7_pointer lst);

static const char *starlet_names[sl_num_fields] =
  {"no-field", "accept-all-keyword-arguments", "autoloading?", "catches", "cpu-time", "c-types",
   "debug", "default-hash-table-length", "default-random-state", "default-rationalize-error", "equivalent-float-epsilon",
   "expansions?", "filenames", "file-names", "float-format-precision", "free-heap-size", "gc-freed", "gc-info",
   "gc-protected-objects", "gc-resize-heap-by-4-fraction", "gc-resize-heap-fraction", "gc-stats", "gc-temps-size",
   "gc-total-freed", "hash-table-float-epsilon", "hash-table-missing-key-value", "heap-size", "history", "history-enabled",
   "history-size", "initial-string-port-length", "iterator-at-end-value", "major-version", "max-heap-size", "max-list-length",
   "max-stack-size", "max-string-length", "max-string-port-length", "max-vector-dimensions", "max-vector-length",
   "memory-usage", "minor-version", "most-negative-fixnum", "most-positive-fixnum", "muffle-warnings?",
   "number-separator", "openlets", "output-file-port-length", "print-length", "profile", "profile-info",
   "profile-prefix", "rootlet-size", "safety", "scheme-version", "stack", "stacktrace-defaults", "stack-size", "stack-top",
   "symbol-quote?", "symbol-printer", "undefined-constant-warnings", "undefined-identifier-warnings", "version",
   "gc-mark-time", "gc-sweep-time"};
static bool *starlet_immutable_field = NULL;
bool is_starlet_field_immutable(s7_int field) { return (field >= 0 && field < sl_num_fields) ? starlet_immutable_field[field] : false; }

/* -------------------------------- *s7* let -------------------------------- */

s7_int starlet_length(void) {return(sl_num_fields - 1);}

static s7_pointer g_starlet_set_fallback(s7_scheme *sc, s7_pointer args)
{
  s7_pointer sym = cadr(args);
  if (!is_symbol(sym))
    sole_arg_wrong_type_error_nr(sc, sc->let_set_symbol, sym, sc->type_names[T_SYMBOL]);
  if (starlet_symbol_id(sym) == sl_no_field)
    error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "can't set (*s7* '~S); no such field in *s7*", 43), sym));
  return(starlet_set_1(sc, sym, caddr(args)));
}

static s7_pointer g_starlet_ref_fallback(s7_scheme *sc, s7_pointer args);

s7_pointer make_starlet(s7_scheme *sc)  /* *s7* is semipermanent -- 20-May-21 */
{
  const s7_pointer slot1 = make_semipermanent_slot(sc, sc->let_set_fallback_symbol, s7_make_function(sc, "#<*s7*-set>", g_starlet_set_fallback, 3, 0, false, "*s7* writer"));
  const s7_pointer slot2 = make_semipermanent_slot(sc, sc->let_ref_fallback_symbol, s7_make_function(sc, "#<*s7*-ref>", g_starlet_ref_fallback, 2, 0, false, "*s7* reader"));
  const s7_pointer star = s7i_star_alloc_pointer(sc);
  set_full_type(star, T_LET | T_SAFE_PROCEDURE | T_UNHEAP | T_HAS_METHODS | T_HAS_LET_REF_FALLBACK | T_HAS_LET_SET_FALLBACK);
  let_set_id(star, ++sc->let_number);
  let_set_outlet(star, sc->rootlet);
  symbol_set_local_slot(sc->let_set_fallback_symbol, sc->let_number, slot1);
  slot_set_next(slot1, slot_end);
  symbol_set_local_slot(sc->let_ref_fallback_symbol, sc->let_number, slot2);
  slot_set_next(slot2, slot1);
  let_set_slots(star, slot2);
  set_immutable_slot(slot1);         /* make the *s7* let-ref|set! fallbacks immutable */
  set_immutable_slot(slot2);
  set_immutable_let(star);
  sc->starlet_symbol = s7_define_constant(sc, "*s7*", s7_openlet(sc, star)); /* define_constant returns the symbol */
  if ((S7_DEBUGGING) && (sl_num_fields >= 256)) fprintf(stderr, "too many *s7* fields!\n");
  for (int32_t i = 1; i < (int32_t)sl_num_fields; i++)
    {
      s7_pointer sym = s7i_make_symbol_with_length(sc, starlet_names[i], (s7_int)strlen(starlet_names[i]));
      starlet_symbol_set_id(sym, (starlet_t)i);
    }
  return(star);
}

static void add_symbol_table(s7_scheme *sc, s7_pointer mu_let)
{
  /* check the symbol table, counting gensyms etc */
  s7_int num_syms = 0, gens = 0, keys = 0, mx_list = 0, mxs = 0;
  s7_pointer *els = vector_elements(sc->symbol_table);
  for (s7_int i = 0; i < SYMBOL_TABLE_SIZE; i++)
    {
      s7_int k = 0;
      for (s7_pointer syms = els[i]; is_pair(syms); syms = cdr(syms), k++)
	{
	  num_syms++;
	  if (is_gensym(car(syms))) gens++;
	  if (is_keyword(car(syms))) keys++;
	}
      if (k > mx_list) {mx_list = k; mxs = 1;}
      else if (k == mx_list) mxs++;
    }
  add_slot_unchecked_with_id(sc, mu_let, sc->symbol_table_symbol,
			     s7_inlet(sc,
			       s7_list(sc, 10,
				       sc->size_symbol, make_integer(sc, SYMBOL_TABLE_SIZE),
				       make_symbol(sc, "max-bin", 7), cons(sc, make_integer(sc, mx_list), make_integer(sc, mxs)),
				       make_symbol(sc, "symbols", 7), cons(sc, make_integer(sc, num_syms), make_integer(sc, num_syms - gens - keys)),
				       make_symbol(sc, "gensyms", 7), make_integer(sc, gens),
				       make_symbol(sc, "keys", 4),    make_integer(sc, keys))));
}

static s7_pointer kmg(s7_scheme *sc, s7_int bytes)
{
  block_t *b = s7i_mallocate(sc, 128);
  int32_t len;
  if (bytes < 1000)
    len = snprintf((char *)block_data(b), 128, "%" ld64, bytes);
  else
    if (bytes < 1000000)
      len = snprintf((char *)block_data(b), 128, "%.1fk", bytes / 1000.0);
    else
      if (bytes < 1000000000)
	len = snprintf((char *)block_data(b), 128, "%.1fM", bytes / 1000000.0);
      else len = snprintf((char *)block_data(b), 128, "%.1fG", bytes / 1000000000.0);
  return(cons(sc, make_integer(sc, bytes), block_to_string(sc, b, len)));
}

static void add_gc_list_sizes(s7_scheme *sc, s7_pointer mu_let)
{
  /* check the gc lists (finalizations), at startup there are strings/input-strings from the s7_eval_c_string calls for make-hook et el */
  const s7_int len = sc->strings->size + sc->vectors->size + sc->input_ports->size + sc->output_ports->size + sc->input_string_ports->size +
                     sc->continuations->size + sc->c_objects->size + sc->hash_tables->size + sc->gensyms->size + sc->undefineds->size +
                     sc->multivectors->size + sc->weak_refs->size + sc->weak_hash_iterators->size + sc->opt1_funcs->size;

  const int32_t loc = sc->strings->loc + sc->vectors->loc + sc->input_ports->loc + sc->output_ports->loc + sc->input_string_ports->loc +
                      sc->continuations->loc + sc->c_objects->loc + sc->hash_tables->loc + sc->gensyms->loc + sc->undefineds->loc +
                      sc->multivectors->loc + sc->weak_refs->loc + sc->weak_hash_iterators->loc + sc->opt1_funcs->loc;

  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "gc-lists", 8),
   s7_inlet(sc,
     s7_list(sc, 6,
	     make_symbol(sc, "active/total", 12), cons(sc, make_integer(sc, loc), make_integer(sc, len)),
	     make_symbol(sc, "total-bytes", 11), kmg(sc, len * sizeof(s7_pointer)),
	     make_symbol(sc, "lists", 5),
       s7_inlet(sc,
         s7_list(sc, 28,
	   sc->string_symbol,                    cons(sc, make_integer(sc, sc->strings->loc),             make_integer(sc, sc->strings->size)),
	   sc->vector_symbol,                    cons(sc, make_integer(sc, sc->vectors->loc),             make_integer(sc, sc->vectors->size)),
	   sc->hash_table_symbol,                cons(sc, make_integer(sc, sc->hash_tables->loc),         make_integer(sc, sc->hash_tables->size)),
	   make_symbol(sc, "multivector", 11),   cons(sc, make_integer(sc, sc->multivectors->loc),        make_integer(sc, sc->multivectors->size)),
	   make_symbol(sc, "input", 5),          cons(sc, make_integer(sc, sc->input_ports->loc),         make_integer(sc, sc->input_ports->size)),
	   make_symbol(sc, "output", 6),         cons(sc, make_integer(sc, sc->output_ports->loc),        make_integer(sc, sc->output_ports->size)),
	   make_symbol(sc, "input-string", 12),  cons(sc, make_integer(sc, sc->input_string_ports->loc),  make_integer(sc, sc->input_string_ports->size)),
	   make_symbol(sc, "continuation", 12),  cons(sc, make_integer(sc, sc->continuations->loc),       make_integer(sc, sc->continuations->size)),
	   make_symbol(sc, "c-object", 8),       cons(sc, make_integer(sc, sc->c_objects->loc),           make_integer(sc, sc->c_objects->size)),
	   sc->gensym_symbol,                    cons(sc, make_integer(sc, sc->gensyms->loc),             make_integer(sc, sc->gensyms->size)),
	   make_symbol(sc, "undefined", 9),      cons(sc, make_integer(sc, sc->undefineds->loc),          make_integer(sc, sc->undefineds->size)),
	   make_symbol(sc, "weak-ref", 8),       cons(sc, make_integer(sc, sc->weak_refs->loc),           make_integer(sc, sc->weak_refs->size)),
	   make_symbol(sc, "weak-hash-iter", 14),cons(sc, make_integer(sc, sc->weak_hash_iterators->loc), make_integer(sc, sc->weak_hash_iterators->size)),
	   make_symbol(sc, "opt1-func", 9),      cons(sc, make_integer(sc, sc->opt1_funcs->loc),          make_integer(sc, sc->opt1_funcs->size)))))));
}

/* handling all *s7* fields via fallbacks lets us use direct field accesses in the rest of s7, and avoids
 *   using ca 100 cells for the let slots/values.  We would need the fallbacks anyway for 'files et al.
 *   Since most of the fields need special setters, it's actually less code this way.  See old/s7-let-s7.c.
 */

#if !_WIN32 /* (!MS_WINDOWS) */
  #include <sys/resource.h>
#endif

static s7_pointer memory_usage(s7_scheme *sc)
{
  s7_int len, in_use = 0, all_len = 0;
  gc_list_t *gp;
  s7_int ts[NUM_TYPES];

#if !_WIN32 /* (!MS_WINDOWS) */
  struct rusage info;
  struct timeval ut;
#endif

  const s7_pointer mu_let = s7_inlet(sc, sc->nil);
  const s7_int gc_loc = gc_protect_1(sc, mu_let);

  check_free_heap_size(sc, 2048);

#if !_WIN32 /* (!MS_WINDOWS) */
  getrusage(RUSAGE_SELF, &info);
#ifdef __APPLE__
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "process-resident-size", 21), kmg(sc, info.ru_maxrss));
  /* apple docs say this is in kilobytes, but apparently that is an error */
#else
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "process-resident-size", 21), kmg(sc, info.ru_maxrss * 1024));
  /* why does this number sometimes have no relation to RES in top? */
#endif
  ut = info.ru_utime;
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "process-time", 12), make_real(sc, ut.tv_sec + (floor(ut.tv_usec / 1000.0) / 1000.0)));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "IO", 2), cons(sc, make_integer(sc, info.ru_inblock), make_integer(sc, info.ru_oublock)));
#endif
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "elapsed-time", 12), make_real(sc, (double)(my_clock() - sc->overall_start_time) / ticks_per_second()));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "rootlet-size", 12), make_integer(sc, let_length(sc, sc->rootlet)));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "heap-size", 9),
			     cons(sc, make_integer(sc, sc->heap_size), kmg(sc, sc->heap_size * (sizeof(s7_cell) + 2 * sizeof(s7_pointer)))));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "cell-size", 9), make_integer(sc, sizeof(s7_cell)));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "gc-total-freed", 14), make_integer(sc, sc->gc_total_freed));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "gc-total-time", 13), make_real(sc, (double)(sc->gc_true_total_time) / ticks_per_second()));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "gc-calls", 8), make_integer(sc, sc->gc_true_calls));

  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "small-ints", 10),
			     cons(sc, make_integer(sc, NUM_SMALL_INTS), kmg(sc, NUM_SMALL_INTS * sizeof(s7_cell))));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "permanent-cells", 15),
			     cons(sc, make_integer(sc, sc->semipermanent_cells), kmg(sc, sc->semipermanent_cells * sizeof(s7_cell))));
  {
    s7_int i = 0;
    for (gc_obj_t *g = sc->semipermanent_objects; g; i++, g = (gc_obj_t *)(g->nxt));
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "permanent-objects", 17), make_integer(sc, i));
  }
  {
    s7_int i = 0;
    for (gc_obj_t *g = sc->semipermanent_lets; g; i++, g = (gc_obj_t *)(g->nxt));
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "permanent-lets", 14), make_integer(sc, i));
  }
  /* safe_lists */
  {
    s7_int live = 0, lines_in_use = 0, line_used = 0;
    for (s7_int i = 1; i < NUM_SAFE_LISTS; i++)
      if (is_pair(sc->safe_lists[i]))
	{
	  live++;
	  if (safe_list_is_in_use(sc->safe_lists[i])) {lines_in_use++; line_used = i;}
	}
#if S7_DEBUGGING
    begin_temp(sc->y, sc->nil);
    for (s7_int i = NUM_SAFE_LISTS - 1; i > 0; i--) /* omit safe_lists[0]=() since it is never used */
      sc->y = cons(sc, make_integer(sc, sc->safe_list_uses[i]), sc->y);
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "safe-lists", 10),
			       (lines_in_use == 0) ? list_3(sc, small_int(live), int_zero, sc->y) :
			                             list_4(sc, small_int(live), small_int(lines_in_use), small_int(line_used), sc->y));
    end_temp(sc->y);
#else
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "safe-lists", 10),
			       (lines_in_use == 0) ? list_2(sc, small_int(live), int_zero) :
			                              list_3(sc, small_int(live), small_int(lines_in_use), small_int(line_used)));
#endif
  }
  /* show how many active cells there are of each type (this is where all the memory_usage cpu time goes) */
  if ((S7_DEBUGGING) && (sc->heap_size > sc->max_heap_size))
    fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
  for (s7_int i = 0; i < NUM_TYPES; i++) ts[i] = 0;
  for (s7_int k = 0; k < sc->heap_size; k++)
    ts[type_unchecked(sc->heap[k])]++;
  begin_temp(sc->y, sc->nil);
  for (s7_int i = 0; i < NUM_TYPES; i++)
    {
      if (i > 0) in_use += ts[i];
      if (ts[i] > 0) /* was 50, 26-Sep-23 */
	{
	  /* can't use bare type name here ("let" is a syntactic symbol) */
	  const char *tname = (i == 0) ? "free" : type_name_from_type(i, no_article);
	  const s7_int tlen = safe_strlen(tname);
	  uint8_t name[32]; /* not 16 -- gmp overflows this buffer with "big-complex-number", len=18 */
	  memcpy((void *)name, (const void *)tname, tlen);
	  name[tlen] = (uint8_t)'\0';
	  name[0] = (uint8_t)toupper((int)name[0]);
	  sc->y = cons_unchecked(sc, make_integer(sc, ts[i]), cons(sc, make_symbol(sc, (const char *)name, tlen), sc->y));
	}}
  if (is_pair(sc->y))
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "heap-by-type", 12), s7_inlet(sc, proper_list_reverse_in_place(sc, sc->y)));
  end_temp(sc->y);
  /* same for semipermanent cells requires traversing saved_pointers and the alloc and big_alloc blocks up to alloc_k, or keeping explicit counts */

  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "cells-in-use/free", 17),
			     cons(sc, make_integer(sc, in_use), make_integer(sc, sc->free_heap_top - sc->free_heap)));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "gc-protected-objects", 20),
			     cons(sc, make_integer(sc, sc->protected_objects_size - 2 - sc->protected_objects_free_list_loc),
				  /* -1 to make size and loc commensurable, another -1 because we're using an element in this function (see gc_loc above) */
				  make_integer(sc, sc->protected_objects_size)));
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "setters", 7), make_integer(sc, sc->protected_setters_loc));
  if (S7_DEBUGGING) add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "classes", 7), make_integer(sc, (s7_int)(sc->f_class)));

  add_symbol_table(sc, mu_let);
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "stack", 5), cons(sc, make_integer(sc, stack_top(sc)), make_integer(sc, sc->stack_size)));

  len = sc->autoload_names_top * (sizeof(const char **) + sizeof(s7_int) + sizeof(bool));
  for (s7_int i = 0; i < sc->autoload_names_loc; i++) len += sc->autoload_names_sizes[i];
  add_slot_unchecked_with_id(sc, mu_let, sc->autoload_symbol, make_integer(sc, len));

  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "circle-info", 11),
			     make_integer(sc, sc->circle_info->size * (sizeof(s7_pointer) + sizeof(int32_t) + sizeof(bool))));

  add_gc_list_sizes(sc, mu_let);
  /* strings */
  gp = sc->strings;
  len = 0;
  for (s7_int i = 0; i < (int32_t)(gp->loc); i++)
    len += string_length(gp->list[i]);
  add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "strings", 7), cons(sc, make_integer(sc, gp->loc), make_integer(sc, len)));
  /* vectors */
  {
    s7_int vlen = 0, vs = 0, flen = 0, fvs = 0, clen = 0, cvs = 0, ilen = 0, ivs = 0, blen = 0, bvs = 0;
    gp = sc->vectors;
    for (s7_int k = 0; k < 2; k++, gp = sc->multivectors)
      for (s7_int i = 0; i < gp->loc; i++)
	{
	  const s7_pointer vec = gp->list[i];
	  if (is_float_vector(vec))
	    {fvs++; flen += vector_length(vec);}
	  else
	    if (is_int_vector(vec))
	      {ivs++; ilen += vector_length(vec);}
	    else
	      if (is_complex_vector(vec))
		{cvs++; clen += vector_length(vec);}
	      else
		if (is_byte_vector(vec))
		  {bvs++; blen += vector_length(vec);}
		else {vs++; vlen += vector_length(vec);}
	}
    all_len += blen + ilen * sizeof(s7_int) + flen * sizeof(s7_double) + vlen * sizeof(s7_pointer);
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "vectors", 7),
			       s7_inlet(sc,
			         s7_list(sc, 12,
				   make_symbol(sc, "total", 5),   make_integer(sc, sc->vectors->loc + sc->multivectors->loc),
				   make_symbol(sc, "normal", 6),  cons(sc, make_integer(sc, vs), make_integer(sc, vlen)),
				   make_symbol(sc, "float", 5),   cons(sc, make_integer(sc, fvs), make_integer(sc, flen)),
				   make_symbol(sc, "int", 3),     cons(sc, make_integer(sc, ivs), make_integer(sc, ilen)),
				   make_symbol(sc, "complex", 7), cons(sc, make_integer(sc, cvs), make_integer(sc, clen)),
				   make_symbol(sc, "byte", 4),    cons(sc, make_integer(sc, bvs), make_integer(sc, blen)))));
  }
  /* hash-tables */
  {
    s7_int hlen = 0;
    gp = sc->hash_tables;
    for (s7_int i = 0; i < gp->loc; i++)
    {
      const s7_pointer table = gp->list[i];
      hlen += ((hash_table_size(table)) * sizeof(hash_entry_t *));
      hlen += (hash_table_entries(table) * sizeof(hash_entry_t));
    }
    all_len += hlen; /* was adding all_len?? 11-Apr-25 */
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "hash-tables", 11),
			       cons(sc, make_integer(sc, sc->hash_tables->loc), make_integer(sc, hlen)));
  }
  /* ports */
  add_slot_unchecked_with_id(sc, mu_let,
			     make_symbol(sc, "input-port-stack", 16),
			     cons(sc, make_integer(sc, sc->input_port_stack_loc), make_integer(sc, sc->input_port_stack_size)));
  gp = sc->input_ports;
  len = 0;
  for (s7_int i = 0; i < gp->loc; i++)
    {
      s7_pointer port = gp->list[i];
      if (port_data(port)) len += port_data_size(port);
    }
  add_slot_unchecked_with_id(sc, mu_let,
			     make_symbol(sc, "input-ports", 11),
			     cons(sc, make_integer(sc, sc->input_ports->loc), make_integer(sc, len)));

  gp = sc->input_string_ports;
  len = 0;
  for (s7_int i = 0; i < gp->loc; i++)
    {
      s7_pointer port = gp->list[i];
      if (port_data(port)) len += port_data_size(port);
    }
  add_slot_unchecked_with_id(sc, mu_let,
			     make_symbol(sc, "input-string-ports", 18),
			     cons(sc, make_integer(sc, sc->input_string_ports->loc), make_integer(sc, len)));

  {
    int32_t files = 0, strings = 0, closed_strings = 0, functions = 0, unknowns = 0;
    gp = sc->output_ports;
    len = 0;
    for (s7_int i = 0; i < gp->loc; i++)
      {
	const s7_pointer port = gp->list[i];
	if (port_data(port)) len += port_data_size(port);
	if (is_string_port(port))
	  {
	    strings++;
	    if (port_is_closed(port)) closed_strings++;
	  }
	else if (is_file_port(port)) files++; else if (is_function_port(port)) functions++; else unknowns++;
      }
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "output-ports", 12),
			       list_3(sc, cons(sc, make_integer(sc, sc->output_ports->loc), make_integer(sc, len)),
				      make_symbol(sc, "string/file/func/?", 18),
				      list_4(sc, cons(sc, make_integer(sc, strings), make_integer(sc, closed_strings)),
					     make_integer(sc, files), make_integer(sc, functions), make_integer(sc, unknowns))));
  }

#if S7_DEBUGGING
  {
    s7_int i = 0;
    for (s7_pointer ports = sc->format_ports; ports; i++, ports = (s7_pointer)port_next(ports));
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "format-ports-allocated/free/inuse", 33),
			       list_3(sc, make_integer(sc, sc->format_ports_allocated), make_integer(sc, i), make_integer(sc, sc->format_ports_allocated - i)));
    for (i = 0, len = 0; i < sc->file_names_top; i++) len += string_length(sc->file_names[i]);
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "file-names", 10),
			       cons(sc, make_integer(sc, sc->file_names_top), make_integer(sc, len)));
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "c-functions", 11),
			       cons(sc, make_integer(sc, sc->c_functions_allocated), make_integer(sc, sc->c_functions_allocated * (sizeof(c_proc_t) + sizeof(s7_cell)))));
  }
#endif

  /* continuations (sketchy!) */
  gp = sc->continuations;
  len = 0;
  for (s7_int i = 0; i < gp->loc; i++)
    if (is_continuation(gp->list[i]))
      len += continuation_stack_size(gp->list[i]);
  if (len > 0)
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "continuations", 13),
			       cons(sc, make_integer(sc, sc->continuations->loc), make_integer(sc, len * sizeof(s7_pointer))));
  /* c-objects */
  if (sc->c_objects->loc > 0)
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "c-objects", 9), make_integer(sc, sc->c_objects->loc));
  if (sc->num_c_object_types > 0)
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "c-types", 7),
			       cons(sc, make_integer(sc, sc->num_c_object_types),
				    make_integer(sc, (sc->c_object_types_size * sizeof(c_object_t *)) + (sc->num_c_object_types * sizeof(c_object_t)))));
				    /* we're ignoring c_type->scheme_name: make_permanent_string(sc, name) */
  /* free-lists (mallocate) */
  {
    s7_int k;
#if S7_DEBUGGING
    s7_int num_blocks = 0;
    s7_pointer ff, frees = make_big_list(sc, NUM_BLOCK_LISTS, sc->nil);
    s7_pointer fa, allocs = make_big_list(sc, NUM_BLOCK_LISTS, sc->nil);
    s7_pointer fb, borrows = make_big_list(sc, NUM_BLOCK_LISTS, sc->nil);
    ff = frees;
    fa = allocs;
    fb = borrows;
#endif
    begin_temp(sc->y, sc->nil);
    len = 0;
    for (s7_int i = 0; i < TOP_BLOCK_LIST; i++)
      {
	k = 0;
	for (block_t *b = sc->block_lists[i]; b; b = block_next(b), k++); /* these are the free blocks awaiting mallocate */
	sc->y = cons(sc, make_integer(sc, k), sc->y);
	len += ((sizeof(block_t) + (1LL << i)) * k);
#if S7_DEBUGGING
	num_blocks += k;
	set_car(ff, make_integer(sc, sc->blocks_freed[i])); ff = cdr(ff);
	set_car(fa, make_integer(sc, sc->blocks_mallocated[i])); fa = cdr(fa);
	set_car(fb, make_integer(sc, sc->blocks_borrowed[i])); fb = cdr(fb);
#endif
      }
    k = 0;
    for (block_t *b = sc->block_lists[TOP_BLOCK_LIST]; b; b = block_next(b), k++)
      len += (sizeof(block_t) + block_size(b));
    sc->y = cons(sc, make_integer(sc, k), sc->y);
    sc->y = proper_list_reverse_in_place(sc, sc->y);
#if S7_DEBUGGING
    num_blocks += k;
    set_car(ff, make_integer(sc, sc->blocks_freed[TOP_BLOCK_LIST]));
    set_car(fa, make_integer(sc, sc->blocks_mallocated[TOP_BLOCK_LIST]));
    set_car(fb, make_integer(sc, sc->blocks_borrowed[TOP_BLOCK_LIST]));
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "blocks-allocated/available/in-use", 33),
			       list_3(sc, make_integer(sc, sc->blocks_allocated), make_integer(sc, num_blocks), make_integer(sc, sc->blocks_allocated - num_blocks)));
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "free-lists", 10),
			       s7_inlet(sc, cons(sc, cons(sc, make_symbol(sc, "bytes", 5), kmg(sc, len)),
						 list_4(sc, cons(sc, make_symbol(sc, "bins", 4), sc->y),
							cons(sc, make_symbol(sc, "allocs", 6), allocs),
							cons(sc, make_symbol(sc, "frees", 5), frees),
							cons(sc, make_symbol(sc, "borrows", 7), borrows)))));
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "wrapper-uses", 12),
			       s7_inlet(sc, s7_list(sc, 7,
						    cons(sc, make_symbol(sc, "strings", 7), make_integer(sc, sc->string_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "integers", 8), make_integer(sc, sc->integer_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "reals", 5), make_integer(sc, sc->real_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "complexes", 9), make_integer(sc, sc->complex_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "lets", 4), make_integer(sc, sc->let_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "slots", 5), make_integer(sc, sc->slot_wrapper_allocs)),
						    cons(sc, make_symbol(sc, "c-pointers", 10), make_integer(sc, sc->c_pointer_wrapper_allocs)))));
#else
    add_slot_unchecked_with_id(sc, mu_let, make_symbol(sc, "free-lists", 10),
			       s7_inlet(sc, list_2(sc, cons(sc, make_symbol(sc, "bytes", 5), kmg(sc, len)),
						   cons(sc, make_symbol(sc, "bins", 4), sc->y))));
#endif
    end_temp(sc->y);
    add_slot_unchecked_with_id(sc, mu_let,
			       make_symbol(sc, "approximate-s7-size", 19),
			       kmg(sc, ((sc->semipermanent_cells + NUM_SMALL_INTS + sc->heap_size) * (sizeof(s7_pointer) + sizeof(s7_cell))) +
				   ((2 * sc->heap_size + SYMBOL_TABLE_SIZE + sc->stack_size) * sizeof(s7_pointer)) +
				   len + all_len));
  }
  s7_gc_unprotect_at(sc, gc_loc);
  /* sc->opts: OPTS_SIZE * sizeof(opt_info) == 32768 currently */
  return(mu_let);
}

static s7_pointer sl_c_types_to_list(s7_scheme *sc)
{
  begin_temp(sc->y, sc->nil);
  for (int32_t i = 0; i < sc->num_c_object_types; i++)           /* c-object type (tag) is i */
    sc->y = cons(sc, sc->c_object_types[i]->scheme_name, sc->y);
  sc->y = proper_list_reverse_in_place(sc, sc->y);               /* so car(types) has tag 0 */
  return_with_end_temp(sc->y);
}

static s7_pointer sl_file_names_to_list(s7_scheme *sc)
{
  begin_temp(sc->y, sc->nil);
  for (int32_t i = 0; i <= sc->file_names_top; i++)
    sc->y = cons(sc, sc->file_names[i], sc->y);
  sc->y = proper_list_reverse_in_place(sc, sc->y);
  return_with_end_temp(sc->y);
}

static s7_pointer sl_int_fixup(s7_scheme *sc, s7_pointer val)
{
  return(val);
}

static s7_pointer sl_history_to_list(s7_scheme *sc)
{
#if WITH_HISTORY
  return(sanitize_history(sc, (sc->cur_code == sc->history_sink) ? sc->old_cur_code : sc->cur_code));
#else
  return(sc->cur_code);
#endif
}

static s7_pointer sl_active_catches_to_list(s7_scheme *sc)
{
  s7_pointer lst = sc->nil;
  for (s7_int op_loc = stack_top(sc) - 1; op_loc >= 3; op_loc -= 4)
    switch (stack_op(sc->stack, op_loc))
      {
      case OP_CATCH_ALL:
	lst = cons(sc, sc->T, lst);
	break;
      case OP_CATCH_2: case OP_CATCH_1: case OP_CATCH:
	lst = cons(sc, catch_tag(stack_code(sc->stack, op_loc)), lst);
	break;
      }
  return(reverse_in_place_unchecked(sc, sc->nil, lst));
}

static s7_pointer sl_stack_entries_to_list(s7_scheme *sc, s7_pointer stack, s7_int top)
{
  s7_pointer lst = sc->nil;       /* the stack can contain  anything (like #<unused>): this is a dangerous function */
  begin_temp(sc->y, sc->nil);
  for (s7_int i = top - 1; i >= 3; i -= 4)
    {
      const s7_pointer func = stack_code(stack, i), args = stack_args(stack, i), let = stack_let(stack, i);
      const opcode_t op = stack_op(stack, i);
      s7_pointer entry = sc->nil;
      if (s7_is_valid(sc, let)) entry = cons(sc, let, entry);
      if (s7_is_valid(sc, args)) entry = cons_unchecked(sc, args, entry);
      if (s7_is_valid(sc, func)) entry = cons_unchecked(sc, func, entry);
      if ((op >= 0) && (op < NUM_OPS)) entry = cons_unchecked(sc, s7i_make_symbol_with_length(sc, op_names[op], (s7_int)strlen(op_names[op])), entry);
      lst = cons_unchecked(sc, entry, lst);
      sc->y = lst;
    }
  end_temp(sc->y);
  return(reverse_in_place_unchecked(sc, sc->nil, lst));
}

static s7_pointer sl_gc_protected_objects_to_list(s7_scheme *sc)
{
  const s7_pointer nv = s7_vector_copy(sc, sc->protected_objects);
  s7_pointer *vals = vector_elements(nv);
  const s7_int len = vector_length(nv);
  for (s7_int i = 0; i < len; i++)
    if (vals[i] == sc->unused)
      vals[i] = sc->F;
  return(nv);
}

s7_pointer starlet(s7_scheme *sc, s7_int choice)
{
  switch (choice)
    {
    case sl_accept_all_keyword_arguments:  return(make_boolean(sc, sc->accept_all_keyword_arguments));
    case sl_autoloading:                   return(make_boolean(sc, sc->is_autoloading));
    case sl_catches:                       return(sl_active_catches_to_list(sc));
    case sl_cpu_time:                      return(make_real(sc, (double)clock() / (double)CLOCKS_PER_SEC)); /* cpu, not wall-clock time */
    case sl_c_types:                       return(sl_c_types_to_list(sc));
    case sl_debug:                         return(make_integer(sc, sc->debug));
    case sl_default_hash_table_length:     return(make_integer(sc, sc->default_hash_table_length));
    case sl_default_random_state:          return(sc->default_random_state);
    case sl_default_rationalize_error:     return(make_real(sc, sc->default_rationalize_error));
    case sl_equivalent_float_epsilon:      return(make_real(sc, sc->equivalent_float_epsilon));
    case sl_expansions:                    return(make_boolean(sc, sc->is_expanding));
    case sl_file_names: case sl_filenames: return(sl_file_names_to_list(sc));
    case sl_float_format_precision:        return(make_integer(sc, sc->float_format_precision));
    case sl_free_heap_size:                return(make_integer(sc, sc->free_heap_top - sc->free_heap));
    case sl_gc_freed:                      return(make_integer(sc, sc->gc_freed));
    case sl_gc_info:                       return(list_3(sc, make_integer(sc, sc->gc_calls), make_integer(sc, sc->gc_total_time), make_integer(sc, ticks_per_second())));
    case sl_gc_mark_time:                  return(make_integer(sc, sc->gc_mark_time));
    case sl_gc_sweep_time:                 return(make_integer(sc, sc->gc_sweep_time));
    case sl_gc_protected_objects:          return(sl_gc_protected_objects_to_list(sc));
    case sl_gc_resize_heap_by_4_fraction:  return(make_real(sc, sc->gc_resize_heap_by_4_fraction));
    case sl_gc_resize_heap_fraction:       return(make_real(sc, sc->gc_resize_heap_fraction));
    case sl_gc_stats:                      return(make_integer(sc, sc->gc_stats));
    case sl_gc_temps_size:                 return(make_integer(sc, sc->gc_temps_size));
    case sl_gc_total_freed:                return(make_integer(sc, sc->gc_total_freed));
    case sl_hash_table_float_epsilon:      return(make_real(sc, sc->hash_table_float_epsilon));
    case sl_hash_table_missing_key_value:  return(missing_key_value(sc));
    case sl_heap_size:                     return(make_integer(sc, sc->heap_size));
    case sl_history:                       return(sl_history_to_list(sc));
    case sl_history_enabled:               return(make_boolean(sc, s7_history_enabled(sc)));
    case sl_history_size:                  return(make_integer(sc, sc->history_size));
    case sl_initial_string_port_length:    return(make_integer(sc, sc->initial_string_port_length));
    case sl_iterator_at_end_value:         return(sc->iterator_at_end_value);
    case sl_major_version:                 return(make_integer(sc, S7_MAJOR_VERSION));
    case sl_minor_version:                 return(make_integer(sc, S7_MINOR_VERSION));
    case sl_max_heap_size:                 return(make_integer(sc, sc->max_heap_size));
    case sl_max_list_length:               return(make_integer(sc, sc->max_list_length));
    case sl_max_stack_size:                return(make_integer(sc, sc->max_stack_size));
    case sl_max_string_length:             return(make_integer(sc, sc->max_string_length));
    case sl_max_string_port_length:        return(make_integer(sc, sc->max_string_port_length));
    case sl_max_vector_dimensions:         return(make_integer(sc, sc->max_vector_dimensions));
    case sl_max_vector_length:             return(make_integer(sc, sc->max_vector_length));
    case sl_memory_usage:                  return(memory_usage(sc));
    case sl_most_negative_fixnum:          return(sl_int_fixup(sc, leastfix));
    case sl_most_positive_fixnum:          return(sl_int_fixup(sc, mostfix));
    case sl_muffle_warnings:               return(make_boolean(sc, sc->muffle_warnings));
    case sl_number_separator:              return(chars[(int)(sc->number_separator)]);
    case sl_openlets:                      return(make_boolean(sc, sc->has_openlets));
    case sl_output_file_port_length:       return(make_integer(sc, sc->output_file_port_length));
    case sl_print_length:                  return(make_integer(sc, sc->print_length));
    case sl_profile:                       return(make_integer(sc, sc->profile));
    case sl_profile_info:                  return(profile_info_out(sc));
    case sl_profile_prefix:                return(sc->profile_prefix);
    case sl_rootlet_size:                  return(make_integer(sc, let_length(sc, sc->rootlet)));
    case sl_safety:                        return(make_integer(sc, sc->safety));
    case sl_scheme_version:                return(sc->scheme_version);
    case sl_stack:                         return(sl_stack_entries_to_list(sc, sc->stack, stack_top(sc)));
    case sl_stacktrace_defaults:           return(copy_proper_list(sc, sc->stacktrace_defaults)); /* if not copied, we can set! entries directly to garbage */
    case sl_stack_size:                    return(make_integer(sc, sc->stack_size));
    case sl_stack_top:                     return(make_integer(sc, (sc->stack_end - sc->stack_start) / 4));
    case sl_symbol_quote:                  return(make_boolean(sc, sc->symbol_quote));
    case sl_symbol_printer:                return(sc->symbol_printer);
    case sl_undefined_constant_warnings:   return(make_boolean(sc, sc->undefined_constant_warnings));
    case sl_undefined_identifier_warnings: return(make_boolean(sc, sc->undefined_identifier_warnings));
    case sl_version:                       return(s7_make_string(sc, "s7 " S7_VERSION ", " S7_DATE));
    }
  if ((S7_DEBUGGING) && (choice != 0)) fprintf(stderr, "%s[%d]: choice %" ld64 "\n", __func__, __LINE__, choice);
  return(sc->undefined); /* (*s7* 'anything-else) */
}

s7_pointer s7_starlet_ref(s7_scheme *sc, s7_pointer sym) /* s7.h, not used here */
{
  if (is_symbol(sym))
    {
      if (is_keyword(sym))
	sym = keyword_symbol(sym);
      if (starlet_symbol_id(sym) != sl_no_field)
	return(starlet(sc, starlet_symbol_id(sym)));
    }
  return(sc->undefined);
}

s7_pointer s7_let_field_ref(s7_scheme *sc, s7_pointer sym) {return(s7_starlet_ref(sc, sym));}

static s7_pointer g_starlet_ref_fallback(s7_scheme *sc, s7_pointer args)
{
  s7_pointer sym = cadr(args);
  if (!is_symbol(sym))
    sole_arg_wrong_type_error_nr(sc, sc->let_ref_symbol, sym, sc->type_names[T_SYMBOL]);
  if (is_keyword(sym))
    sym = keyword_symbol(sym);
  return(starlet(sc, starlet_symbol_id(sym)));
}

static s7_pointer starlet_iterate(s7_scheme *sc, s7_pointer iterator)
{
  s7_pointer symbol, value;
  iterator_position(iterator)++;
  if (iterator_position(iterator) >= sl_num_fields)
    return(iterator_quit(sc, iterator));
  symbol = s7i_make_symbol_with_length(sc, starlet_names[iterator_position(iterator)], (s7_int)strlen(starlet_names[iterator_position(iterator)]));

  if ((iterator_position(iterator) == sl_stack) ||
      (iterator_position(iterator) == sl_gc_protected_objects) ||
      (iterator_position(iterator) == sl_memory_usage))
    value = sc->F;  /* (format #f "~W" (inlet *s7*)) or (let->list *s7*) etc */
  else
    {
      const s7_pointer osw = sc->w;  /* protect against starlet list making [sc->w not in use here?] */
      value = starlet(sc, starlet_symbol_id(symbol));
      if ((S7_DEBUGGING) && (osw != sc->w)) fprintf(stderr, "s7.c[%d]: osw: %s, sc->w: %s, symbol_id: %d %s\n",
						    __LINE__, display(osw), display(sc->w), starlet_symbol_id(symbol), display(symbol));
      sc->w = osw;
    }
  if (iterator_carrier(iterator))
    {
      const s7_pointer carrier = iterator_carrier(iterator);
      set_car(carrier, symbol);
      set_cdr(carrier, value);
      return(carrier);
    }
  return(cons(sc, symbol, value));
}

s7_pointer starlet_make_iterator(s7_scheme *sc, s7_pointer iter)
{
  iterator_position(iter) = sl_no_field;
  iterator_next(iter) = starlet_iterate;
  iterator_carrier(iter) = NULL;
  return(iter);
}

no_return void starlet_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ)
{
  error_nr(sc, sc->wrong_type_arg_symbol,
	   set_elist_5(sc, wrap_string(sc, "(set! (*s7* '~A) ~S): new value is ~A but should be ~A", 54),
		       caller, arg, object_type_name(sc, arg), typ));
}

static no_return void starlet_out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer descr)
{
  error_nr(sc, sc->out_of_range_symbol,
	   set_elist_4(sc, wrap_string(sc, "(set! (*s7* '~A) ~S): new value is out of range (~A)", 52), caller, arg, descr));
}

static s7_double sl_real_geq_0(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  s7_double fv;
  if (!is_real(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_REAL]);
  fv = s7_real(val);
  if (is_NaN(fv)) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it can't be nan?", 16));
  if (fv < 0.0) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should not be negative", 25));
  return(fv);
}

static s7_double sl_real_0_to_1(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  s7_double fv;
  if (!is_real(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_REAL]);
  fv = s7_real(val);
  if (is_NaN(fv)) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it can't be nan?", 16));
  if (fv <= 0.0) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should be greater than 0.0", 29));
  if (fv > 1.0) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should not be greater than 1.0", 33));
  return(fv);
}

static s7_pointer sl_integer_gt_0(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!s7_is_integer(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_INTEGER]);
  if (s7i_integer_clamped_if_gmp(sc, val) <= 0) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should be greater than 0.0", 29));
  return(val);
}

static s7_pointer sl_integer_geq_0(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!s7_is_integer(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_INTEGER]);
  if (s7i_integer_clamped_if_gmp(sc, val) < 0) starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should not be negative", 25));
  return(val);
}

static s7_pointer sl_set_history_size(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
#if WITH_HISTORY
  s7_pointer p1, p2;
  s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); /* was geq?!? */
  if (iv > MAX_HISTORY_SIZE) iv = MAX_HISTORY_SIZE; /* if 1M, tests can be slow -- assume user wants one such test */
  if (iv > sc->true_history_size)
    {
      /* splice in the new cells, reattach the circles */
      s7_pointer p3;
      const s7_pointer next1 = cdr(sc->eval_history1);
      const s7_pointer next2 = cdr(sc->eval_history2);
      const s7_pointer next3 = cdr(sc->history_pairs);
      set_cdr_unchecked(sc->eval_history1, semipermanent_list(sc, iv - sc->true_history_size));
      set_cdr_unchecked(sc->eval_history2, semipermanent_list(sc, iv - sc->true_history_size));
      set_cdr_unchecked(sc->history_pairs, semipermanent_list(sc, iv - sc->true_history_size));
      for (p3 = cdr(sc->history_pairs); is_pair(cdr(p3)); p3 = cdr(p3)) set_car(p3, semipermanent_list(sc, 1));
      set_car(p3, semipermanent_list(sc, 1));
      set_cdr_unchecked(p3, next3);
      for (p1 = sc->eval_history1, p2 = sc->eval_history2; is_pair(cdr(p1)); p1 = cdr(p1), p2 = cdr(p2));
      set_cdr_unchecked(p1, next1);
      set_cdr_unchecked(p2, next2);
      sc->true_history_size = iv;
    }
  sc->history_size = iv;
  /* clear out both buffers to avoid GC confusion */
  for (s7_pointer p11 = sc->eval_history1, p22 = sc->eval_history2; ; p22 = cdr(p22))
    {
      set_car(p11, sc->nil);
      set_car(p22, sc->nil);
      p11 = cdr(p11);
      if (p11 == sc->eval_history1) break;
    }
#else
  sc->history_size = s7i_integer_clamped_if_gmp(sc, sl_integer_geq_0(sc, sym, val));
#endif
  return(val);
}


static s7_pointer sl_set_gc_stats(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (is_boolean(val))
    {
      sc->gc_stats = ((val == sc->T) ? GC_STATS : 0);
      return(val);
    }
  if (!s7_is_integer(val))
    starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->gc_stats = s7i_integer_clamped_if_gmp(sc, val);
  if (sc->gc_stats >= 16) /* gc_stats is uint32_t */
    {
      sc->gc_stats = 0;
      starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should be between 0 and 15", 29));
    }
  return(val);
}

static s7_pointer sl_set_gc_info(s7_scheme *sc, s7_pointer sym, s7_pointer val) /* ticks_per_second is not settable */
{
  if (val == sc->F) /* for profile.scm?? seems like a bad idea! */
    {
      sc->gc_total_time = 0;
      sc->gc_calls = 0;
    }
  else
    if ((is_pair(val)) && (s7_is_integer(car(val))) &&
	(is_pair(cdr(val))) && (s7_is_integer(cadr(val)))) /* caddr is ticks_per_second which can't sensibly be set */
      {
	sc->gc_total_time = s7_integer(car(val));
	sc->gc_calls = s7_integer(cadr(val));
      }
    else starlet_wrong_type_error_nr(sc, sym, val, wrap_string(sc, "#f or a list of two or three integers (the third is ignored)", 60));
  return(sc->F);
}

static s7_pointer sl_set_profile(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!s7_is_integer(val))
    starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_INTEGER]);
  sc->profile = s7i_integer_clamped_if_gmp(sc, val);
  sc->debug_or_profile = ((sc->debug  > 1) || (sc->profile > 0));
  if (sc->profile > 0)
    {
      if (!is_a_feature(make_symbol(sc, "profile.scm", 11), s7_symbol_value(sc, sc->features_symbol)))
	s7_load(sc, "profile.scm");
      if (!sc->profile_data)
	make_profile_info(sc);
      if (!sc->profile_out)
	sc->profile_out = s7_make_function(sc, "profile-out", s7i_star_profile_out_fn, 2, 0, false, NULL);
    }
  return(val);
}

static s7_pointer sl_set_debug(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  sc->debug = s7i_integer_clamped_if_gmp(sc, sl_integer_geq_0(sc, sym, val));
  sc->debug_or_profile = ((sc->debug  > 1) || (sc->profile > 0));
  if ((sc->debug > 0) &&
      (!is_a_feature(make_symbol(sc, "debug.scm", 9), s7_symbol_value(sc, sc->features_symbol))))
    s7_load(sc, "debug.scm");
  return(val);
}

static s7_pointer sl_set_number_separator(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_character(val))
    starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_CHARACTER]);
  if ((is_char_numeric(val)) || (is_char_whitespace(val)) || (!s7i_star_number_sep_char(character(val))) ||
      (character(val) == 'i') || (character(val) == 'e') || (character(val) == 'E'))
    /* I guess +nan.0 and +inf.0 are not numeric literals, so we don't need to catch +n_a_n.0 */
    starlet_wrong_type_error_nr(sc, sym, val, wrap_string(sc, "a printing, non-numeric character", 33));
  sc->number_separator = character(val);
  return(val);
}

static s7_pointer sl_set_default_hash_table_length(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); /* protect against this being 9223372036854775807, then being used as a hash-table's size */
  if (iv > sc->max_vector_length)       /* these range limits are from g_make_hash_table */
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "(set! (*s7* 'default-hash-table-length) ~D), which is greater than (*s7* 'max-vector-length), ~D", 96),
			 val, wrap_integer(sc, sc->max_vector_length)));
  if (iv >= (1LL << 32))
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "(set! (*s7* 'default-hash-table-length) ~D), which is >= ~D", 59),
			 val, wrap_integer(sc, 1LL << 32)));
  sc->default_hash_table_length = iv;
  return(val);
}

static s7_pointer sl_set_symbol_printer(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (val != sc->F)
    {
      if (!is_any_closure(val))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_4(sc, wrap_string(sc, "(set! (*s7* '~A) ~S): new value is ~A but should be a function or #f", 68),
			     sym, val, object_type_name(sc, val)));
      if (!s7_is_aritable(sc, val, 1))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_2(sc, wrap_string(sc, "(*s7* 'symbol-printer) function, ~A, should take one argument", 61), val));
    }
  sc->symbol_printer = val;
  return(val);
}

static s7_pointer sl_set_symbol_quote(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->symbol_quote = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_heap_size(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (iv < sc->heap_size)  /* heap can't be made smaller currently */
    starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it can't be less than the current heap size", 43));
  if (iv > sc->max_heap_size)
    starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it can't be greater than (*s7* 'max-heap-size)", 46));
  if (iv > sc->heap_size)
    resize_heap_to(sc, iv);
  return(val);
}

static s7_pointer sl_set_max_heap_size(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (iv < sc->heap_size)  /* heap can't be made smaller currently */
    starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it can't be less than the current heap size", 43));
  else sc->max_heap_size = iv; /* else needed??? */
  return(val);
}

static s7_pointer sl_set_initial_string_port_length(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (iv > 1048576) /* just a guess, some joker might try setting this to (*s7* 'most-positive-fixnum)... */
    starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it doesn't need to be this big", 30));
  sc->initial_string_port_length = iv;
  return(val);
}

static s7_pointer sl_set_max_string_port_length(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (iv < sc->initial_string_port_length)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "(set! (*s7* 'max-string-port-length) ~S): new value should not be less than the initial string port length: ~D", 110),
			 val, wrap_integer(sc, sc->initial_string_port_length)));
  sc->max_string_port_length = iv;
  return(val);
}

static s7_pointer sl_set_max_stack_size(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  const s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (iv < INITIAL_STACK_SIZE)
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_3(sc, wrap_string(sc, "(set! (*s7* 'max-stack-size) ~S): new value should not be less than the initial stack size: ~D", 94),
			 val, wrap_integer(sc, INITIAL_STACK_SIZE)));
  if (iv > (1LL << 32)) /* sc->max_stack_size is uint32_t */
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_2(sc, wrap_string(sc, "(set! (*s7* 'max-stack-size) ~S): new value must be less than (ash 1 32) == 4294967296", 86), val));
  sc->max_stack_size = (uint32_t)iv;
  return(val);
}

static s7_pointer sl_set_safety(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!s7_is_integer(val))
    starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_INTEGER]);
  if ((s7i_integer_clamped_if_gmp(sc, val) > 2) || (s7i_integer_clamped_if_gmp(sc, val) < -1))
    starlet_out_of_range_error_nr(sc, sym, val, wrap_string(sc, "it should be between -1 (no safety) and 2 (max safety)", 54));
  sc->safety = s7i_integer_clamped_if_gmp(sc, val);
  return(val);
}

static s7_pointer sl_set_default_random_state(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_random_state(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_RANDOM_STATE]);
  random_seed(sc->default_random_state) = random_seed(val);
  random_carry(sc->default_random_state) = random_carry(val);
  return(val);
}

static s7_pointer sl_set_float_format_precision(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  /* float-format-precision should not be huge => hangs in snprintf -- limit by bits in mantissa? */
  s7_int iv = s7i_integer_clamped_if_gmp(sc, sl_integer_geq_0(sc, sym, val));
  sc->float_format_precision = (iv < MAX_FLOAT_FORMAT_PRECISION) ? iv : MAX_FLOAT_FORMAT_PRECISION;
  return(val);
}

static s7_pointer sl_set_undefined_constant_warnings(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->undefined_constant_warnings = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_undefined_identifier_warnings(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->undefined_identifier_warnings = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_accept_all_keyword_arguments(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->accept_all_keyword_arguments = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_autoloading(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->is_autoloading = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_profile_prefix(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if ((!is_symbol(val)) && (val != sc->F)) starlet_wrong_type_error_nr(sc, sym, val, wrap_string(sc, "a symbol or #f", 14));
  sc->profile_prefix = val;
  return(val);
}

static s7_pointer sl_set_profile_info(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (val != sc->F) starlet_wrong_type_error_nr(sc, sym, val, wrap_string(sc, "#f (to clear the table)", 23));
  return(clear_profile_info(sc));
}

static s7_pointer sl_set_muffle_warnings(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->muffle_warnings = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_openlets(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->has_openlets = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_gc_temps_size(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  sc->gc_temps_size = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val));
  if (sc->gc_temps_size > sc->heap_size) sc->gc_temps_size = sc->heap_size;
  return(make_integer(sc, sc->gc_temps_size));
}

static s7_pointer sl_set_expansions(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  sc->is_expanding = s7_boolean(sc, val);
  return(val);
}

static s7_pointer sl_set_history_enabled(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (!is_boolean(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_BOOLEAN]);
  return(make_boolean(sc, s7_set_history_enabled(sc, s7_boolean(sc, val))));
}

#if WITH_R7RS
void r7rs_init(s7_scheme *sc)
{
  sc->r7rs_inited = true;
}

static void change_scheme_version(s7_scheme *sc, s7_pointer val)
{
  if (val == sc->r7rs_symbol)
    {
      s7_pointer args = sc->args; /* TODO: gc protect? */
      /* need to check old and new curlet and whether we're coming from s7 or r5rs if envs match, and if either is rootlet, more headaches */
      /* if ((!sc->r7rs_inited) || (sc->curlet != sc->rootlet)) */ /* TODO: check multiple threads here, also if not rootlet before and not == now, call r7rs_init again (or don't set flag if local?) */
      r7rs_init(sc);
      sc->args = args;
    }
  if ((val == sc->r7rs_symbol) || (val == sc->r5rs_symbol))
    {
      /* s7_eval_c_string(sc, "(begin (define eq? eqv?) (define memq memv) (define assq assv))"); */ /* this changes sc->args which confuses others */
      s7_define(sc, sc->curlet, sc->is_eq_symbol, global_value(sc->is_eqv_symbol));
      s7_define(sc, sc->curlet, sc->memq_symbol, global_value(sc->memv_symbol));
      s7_define(sc, sc->curlet, sc->assq_symbol, global_value(sc->assv_symbol));
      if (sc->curlet == sc->rootlet)
	{
	  set_initial_value(sc->is_eq_symbol, initial_value(sc->is_eqv_symbol));
	  set_initial_value(sc->memq_symbol, initial_value(sc->memv_symbol));
	  set_initial_value(sc->assq_symbol, initial_value(sc->assv_symbol));
	}}
  if (val == sc->s7_symbol)
    {
      if (sc->curlet == sc->rootlet)
	{
	  set_global_value(sc->is_eq_symbol, sc->global_is_eq);
	  set_global_value(sc->memq_symbol, sc->global_memq);
	  set_global_value(sc->assq_symbol, sc->global_assq);
	  set_initial_value(sc->is_eq_symbol, sc->initial_is_eq);
	  set_initial_value(sc->memq_symbol, sc->initial_memq);
	  set_initial_value(sc->assq_symbol, sc->initial_assq);
	  /* and set all r7rs to undefined if curlet == rootlet */
	}
      else
	{
	  s7_define(sc, sc->curlet, sc->is_eq_symbol, sc->global_is_eq);
	  s7_define(sc, sc->curlet, sc->memq_symbol, sc->global_memq);
	  s7_define(sc, sc->curlet, sc->assq_symbol, sc->global_assq);
	  /* and local reference to #_eq? ?? */
	}}
}
#endif

static s7_pointer sl_set_scheme_version(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  /* fprintf(stderr, "%s[%d]: %s %s\n", __func__, __LINE__, display(sym), display(val)); */
#if 0
  /* this also needs to check curlet old and new */
  s7_pointer old_version = sc->scheme_version;
  if (old_version == val) return(val);
#endif
  if (!is_symbol(val)) starlet_wrong_type_error_nr(sc, sym, val, sc->type_names[T_SYMBOL]);
  if (is_keyword(val)) val = keyword_symbol(val);
  if ((val == sc->s7_symbol) || (val == sc->r5rs_symbol) || (val == sc->r7rs_symbol))
    sc->scheme_version = val;
  else error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "(set! (*s7* 'scheme-version) '~S): unknown scheme version", 57), val));
#if WITH_R7RS
  change_scheme_version(sc, val);
#endif
  return(val);
}

static no_return void sl_unsettable_error_nr(s7_scheme *sc, s7_pointer sym)
{
  immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (*s7* '~S)", 20), sym));
}

s7_pointer starlet_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val)
{
  if (S7_DEBUGGING)
    {
      if (!is_symbol(sym)) {fprintf(stderr, "%s[%d]: %s is not a symbol\n", __func__, __LINE__, display(sym)); if (sc->stop_at_error) abort();}
      if (is_symbol_and_keyword(sym)) {fprintf(stderr, "%s[%d]: %s is a keyword\n", __func__, __LINE__, display(sym)); if (sc->stop_at_error) abort();}
      if (starlet_symbol_id(sym) == sl_no_field) {fprintf(stderr, "%s[%d]: %s is not an *s7* field\n", __func__, __LINE__, display(sym)); if (sc->stop_at_error) abort();}
    }
  switch (starlet_symbol_id(sym))
    {
    case sl_accept_all_keyword_arguments:  return(sl_set_accept_all_keyword_arguments(sc, sym, val));
    case sl_autoloading:                   return(sl_set_autoloading(sc, sym, val));
    case sl_catches:                       sl_unsettable_error_nr(sc, sym);
    case sl_cpu_time:                      sl_unsettable_error_nr(sc, sym);
    case sl_c_types:                       sl_unsettable_error_nr(sc, sym);
    case sl_debug:                         return(sl_set_debug(sc, sym, val));
    case sl_default_hash_table_length:     return(sl_set_default_hash_table_length(sc, sym, val));
    case sl_default_random_state:          return(sl_set_default_random_state(sc, sym, val));
    case sl_default_rationalize_error:     sc->default_rationalize_error = sl_real_geq_0(sc, sym, val); return(val);
    case sl_equivalent_float_epsilon:      sc->equivalent_float_epsilon = sl_real_geq_0(sc, sym, val); return(val);
    case sl_expansions:                    return(sl_set_expansions(sc, sym, val));
    case sl_file_names: case sl_filenames: sl_unsettable_error_nr(sc, sym);
    case sl_float_format_precision:        return(sl_set_float_format_precision(sc, sym, val));
    case sl_free_heap_size:                sl_unsettable_error_nr(sc, sym);
    case sl_gc_freed:                      sl_unsettable_error_nr(sc, sym);
    case sl_gc_total_freed:                sl_unsettable_error_nr(sc, sym);
    case sl_gc_protected_objects:          sl_unsettable_error_nr(sc, sym);
    case sl_gc_temps_size:                 return(sl_set_gc_temps_size(sc, sym, val));
    case sl_gc_resize_heap_fraction:       sc->gc_resize_heap_fraction = sl_real_0_to_1(sc, sym, val); return(val);
    case sl_gc_resize_heap_by_4_fraction:  sc->gc_resize_heap_by_4_fraction = sl_real_0_to_1(sc, sym, val); return(val);
    case sl_gc_stats:                      return(sl_set_gc_stats(sc, sym, val));
    case sl_gc_info:                       return(sl_set_gc_info(sc, sym, val));
    case sl_gc_mark_time:                  sl_unsettable_error_nr(sc, sym);
    case sl_gc_sweep_time:                 sl_unsettable_error_nr(sc, sym);
    case sl_hash_table_float_epsilon:      sc->hash_table_float_epsilon = sl_real_geq_0(sc, sym, val); return(val);
    case sl_hash_table_missing_key_value:  hash_entry_set_value(sc->unentry, val); return(val);
    case sl_heap_size:                     return(sl_set_heap_size(sc, sym, val));
    case sl_history:                       replace_current_code(sc, val); return(val);
    case sl_history_enabled:               return(sl_set_history_enabled(sc, sym, val));
    case sl_history_size:                  return(sl_set_history_size(sc, sym, val));
    case sl_initial_string_port_length:    return(sl_set_initial_string_port_length(sc, sym, val));
    case sl_iterator_at_end_value:         sc->iterator_at_end_value = val; return(val);
    case sl_major_version:                 sl_unsettable_error_nr(sc, sym);
    case sl_minor_version:                 sl_unsettable_error_nr(sc, sym);
    case sl_max_heap_size:                 return(sl_set_max_heap_size(sc, sym, val));
    case sl_max_list_length:               sc->max_list_length = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); return(val);
    case sl_max_stack_size:                return(sl_set_max_stack_size(sc, sym, val));
    case sl_max_string_length:             sc->max_string_length = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); return(val);
    case sl_max_string_port_length:        return(sl_set_max_string_port_length(sc, sym, val));
    case sl_max_vector_dimensions:         sc->max_vector_dimensions = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); return(val);
    case sl_max_vector_length:             sc->max_vector_length = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); return(val);
    case sl_memory_usage:                  sl_unsettable_error_nr(sc, sym);
    case sl_most_negative_fixnum:          sl_unsettable_error_nr(sc, sym);
    case sl_most_positive_fixnum:          sl_unsettable_error_nr(sc, sym);
    case sl_muffle_warnings:               return(sl_set_muffle_warnings(sc, sym, val));
    case sl_number_separator:              return(sl_set_number_separator(sc, sym, val));    /* I think no PL uses the separator in output */
    case sl_openlets:                      return(sl_set_openlets(sc, sym, val));
    case sl_output_file_port_length:       sc->output_file_port_length = s7i_integer_clamped_if_gmp(sc, sl_integer_gt_0(sc, sym, val)); return(val);
    case sl_print_length:                  sc->print_length = s7i_integer_clamped_if_gmp(sc, sl_integer_geq_0(sc, sym, val)); return(val);
    case sl_profile:                       return(sl_set_profile(sc, sym, val));
    case sl_profile_info:                  return(sl_set_profile_info(sc, sym, val));
    case sl_profile_prefix:                return(sl_set_profile_prefix(sc, sym, val));
    case sl_rootlet_size:                  sl_unsettable_error_nr(sc, sym);
    case sl_safety:                        return(sl_set_safety(sc, sym, val));
    case sl_scheme_version:                return(sl_set_scheme_version(sc, sym, val));
    case sl_stacktrace_defaults:           return(sl_set_stacktrace_defaults(sc, sym,val));
    case sl_stack:                         sl_unsettable_error_nr(sc, sym);
    case sl_stack_size:                    sl_unsettable_error_nr(sc, sym);
    case sl_stack_top:                     sl_unsettable_error_nr(sc, sym);
    case sl_symbol_printer:                return(sl_set_symbol_printer(sc, sym, val));
    case sl_symbol_quote:                  return(sl_set_symbol_quote(sc, sym, val));
    case sl_undefined_constant_warnings:   return(sl_set_undefined_constant_warnings(sc, sym, val));
    case sl_undefined_identifier_warnings: return(sl_set_undefined_identifier_warnings(sc, sym, val));
    case sl_version:                       sl_unsettable_error_nr(sc, sym);
    default:
      if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
      return(sc->undefined); /* can't happen */
      /* error_nr(sc, sc->out_of_range_symbol, set_elist_2(sc, wrap_string(sc, "can't set (*s7* '~S); no such field in *s7*", 43), sym)); */
    }
  return(sc->undefined);
}

s7_pointer s7_starlet_set(s7_scheme *sc, s7_pointer sym, s7_pointer new_value)
{
  if (is_symbol(sym))
    {
      if (is_keyword(sym))
	sym = keyword_symbol(sym);
      if (starlet_symbol_id(sym) != sl_no_field)
	return(starlet_set_1(sc, sym, new_value));
    }
  return(sc->undefined);
}

s7_pointer s7_let_field_set(s7_scheme *sc, s7_pointer sym, s7_pointer new_value) {return(s7_starlet_set(sc, sym, new_value));}
#define NUM_UNSETTABLE_FIELDS 21

void init_starlet_immutable_field(void)
{
  const int32_t unsettable_fields[NUM_UNSETTABLE_FIELDS] = {
    sl_catches, sl_cpu_time, sl_c_types, sl_filenames, sl_file_names, sl_free_heap_size, sl_gc_freed, sl_gc_protected_objects,
    sl_gc_total_freed, sl_major_version, sl_memory_usage, sl_minor_version, sl_most_negative_fixnum, sl_most_positive_fixnum,
    sl_rootlet_size, sl_stack, sl_stack_size, sl_stack_top, sl_version, sl_gc_mark_time, sl_gc_sweep_time};

  starlet_immutable_field = (bool *)Calloc(sl_num_fields, sizeof(bool));
  for (int32_t i = 0; i < NUM_UNSETTABLE_FIELDS; i++) starlet_immutable_field[unsettable_fields[i]] = true;
}

/* (let-temporarily (((*s7* 'safety) 1)) (object->string (inlet *s7*) :readable)): this uses :fields reversed with immutable! on the filenames */


