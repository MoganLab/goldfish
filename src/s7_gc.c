/* s7_gc.c - garbage collection for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
extern const int32_t intlen_bits[256];
#include "s7_gc.h"
#define is_constant(Sc, P) ((type(P) != T_SYMBOL) || (is_constant_symbol(Sc, P)))
#include "s7_internal_helpers.h"
block_t *s7i_gc_reallocate(s7_scheme *sc, block_t *b, s7_int size);
void s7i_gc_add_saved_pointer(s7_scheme *sc, void *p);
s7_pointer s7i_gc_sole_arg_method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ);
void s7i_gc_free_hash_table(s7_scheme *sc, s7_pointer table);
void s7i_gc_remove_gensym(s7_scheme *sc, s7_pointer sym);
void s7i_gc_cull_weak_hash_table(s7_scheme *sc, s7_pointer table);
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
#define ALLOC_POINTER_SIZE 256
#define ALLOC_BIG_POINTER_SIZE 256
s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);

#define ALLOC_POINTER_SIZE 256
#define ALLOC_BIG_POINTER_SIZE 256
s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);


/* -------------------------------- GC -------------------------------- */
/* in most code, pairs, lets, and slots dominate the heap -- each about 25% to 40% of the
 *   total cell allocations.  In snd-test, reals are 50%. slots need not be in the heap,
 *   but moving them out to their own free list was slower because we need (in that
 *   case) to manage them in the sweep process by tracking lets.
 */

#if S7_DEBUGGING
s7_int gc_protect_2(s7_scheme *sc, s7_pointer x, int32_t line)
{
  static bool already_warned = false;
  s7_int loc = s7_gc_protect(sc, x);
  if ((sc->safety > no_safety) && (!already_warned) && (loc > 8192))
    {
      already_warned = true;
      fprintf(stderr, "s7_gc_protect has protected more than 8192 values? (line: %d, code: %s, loc: %" ld64 ")\n",
	      line, string_value(s7_object_to_string(sc, current_code(sc), false)), loc);
      if (sc->stop_at_error) abort();
    }
  return(loc);
}
#define gc_protect_1(Sc, X) gc_protect_2(Sc, X, __LINE__)
#else
#define gc_protect_1(Sc, X) s7_gc_protect(Sc, X)
#endif

void resize_gc_protect(s7_scheme *sc)
{
  const s7_int size = sc->protected_objects_size;
  block_t *old_b = vector_block(sc->protected_objects);
  const s7_int new_size = 2 * size;
  block_t *new_b = s7i_gc_reallocate(sc, old_b, new_size * sizeof(s7_pointer));
  block_info(new_b) = NULL;
  vector_block(sc->protected_objects) = new_b;
  vector_elements(sc->protected_objects) = (s7_pointer *)block_data(new_b);
  vector_length(sc->protected_objects) = new_size;
  sc->protected_objects_size = new_size;
  sc->protected_objects_free_list = (s7_int *)Realloc(sc->protected_objects_free_list, new_size * sizeof(s7_int));
  for (s7_int i = size; i < new_size; i++)
    {
      vector_element(sc->protected_objects, i) = sc->unused;
      sc->protected_objects_free_list[++sc->protected_objects_free_list_loc] = i;
    }
}

s7_int s7_gc_protect(s7_scheme *sc, s7_pointer x)
{
  s7_int loc;
  if (sc->protected_objects_free_list_loc < 0)
    resize_gc_protect(sc);
  loc = sc->protected_objects_free_list[sc->protected_objects_free_list_loc--];
  vector_element(sc->protected_objects, loc) = x;
  return(loc);
}

void s7_gc_unprotect_at(s7_scheme *sc, s7_int loc)
{
  if (loc < sc->protected_objects_size)
    {
      if (vector_element(sc->protected_objects, loc) != sc->unused) /* ?? */
	sc->protected_objects_free_list[++sc->protected_objects_free_list_loc] = loc;
      else if (S7_DEBUGGING) fprintf(stderr, "redundant gc_unprotect_at location %" ld64 "\n", loc);
      vector_element(sc->protected_objects, loc) = sc->unused;
    }
}

s7_pointer s7_gc_protected_at(s7_scheme *sc, s7_int loc)
{
  s7_pointer obj = sc->unspecified;
  if (loc < sc->protected_objects_size)
    obj = vector_element(sc->protected_objects, loc);
  if (obj == sc->unused)
    return(sc->unspecified);
  return(obj);
}

#define gc_protected_at(Sc, Loc) vector_element(Sc->protected_objects, Loc)

s7_pointer s7_gc_protect_via_location(s7_scheme *sc, s7_pointer x, s7_int loc)
{
  vector_element(sc->protected_objects, loc) = x;
  return(x);
}

s7_pointer s7_gc_unprotect_via_location(s7_scheme *sc, s7_int loc)
{
  vector_element(sc->protected_objects, loc) = sc->unused;
  sc->protected_objects_free_list[++sc->protected_objects_free_list_loc] = loc; /* added 13-Feb-25 */
  return(sc->F);
}


/* these 3 are needed by sweep */
void (*mark_function[NUM_TYPES])(s7_pointer p);
void s7_mark(s7_pointer p) {if (!is_marked(p)) (*mark_function[type_unchecked(p)])(p);}
void mark_noop(s7_pointer unused_p) {}

void process_iterator(s7_scheme *unused_sc, s7_pointer iter)
{
  if (is_weak_hash_iterator(iter))
    {
      s7_pointer seq = iterator_sequence(iter);
      clear_weak_hash_iterator(iter);
      if (type_unchecked(seq) == T_HASH_TABLE)
	weak_hash_iters(seq)--;
    }
}

void process_multivector(s7_scheme *sc, s7_pointer vect)
{
  vdims_t *info = vector_dimension_info(vect);  /* a multidimensional empty vector can have dimension info, wrapped vectors always have dimension info */
  if ((info) && (info != sc->wrap_only))
    {
      if (vector_elements_should_be_freed(info)) /* a kludge for foreign code convenience */
	{
	  free(any_vector_elements(vect));
	  vector_elements_should_be_freed(info) = false;
	}
      liberate(sc, info);
      vector_set_dimension_info(vect, NULL);
    }
  liberate(sc, vector_block(vect));
}

void process_input_string_port(s7_scheme *sc, s7_pointer port)
{
#if S7_DEBUGGING
  /* this set of ports is a subset of the ports that respond true to is_string_port --
   *   the latter include file ports fully read into local memory; see read_file which uses add_input_port, not add_input_string_port
   */
  if (port_filename(port))
    fprintf(stderr, "%s[%d]: string input port has a filename: %s\n", __func__, __LINE__, port_filename(port));
  if (port_needs_free(port))
    fprintf(stderr, "%s[%d]: string input port needs data release\n", __func__, __LINE__);
#endif
  liberate(sc, port_block(port));
}

void free_port_data(s7_scheme *sc, s7_pointer port)
{
  if (port_data(port))
    {
      liberate(sc, port_data_block(port));
      port_data_block(port) = NULL;
      port_data(port) = NULL;
      port_data_size(port) = 0;
    }
  port_needs_free(port) = false;
}


void process_input_port(s7_scheme *sc, s7_pointer port)
{
  if (!port_is_closed(port))
    {
      if (is_file_port(port))
	{
	  if (port_file(port))
	    {
	      fclose(port_file(port));
	      port_file(port) = NULL;
	    }}
      else
	if (is_function_port(port))
	  port_close(port)(sc, port);
    }
  if (port_needs_free(port))
    free_port_data(sc, port);

  if (port_filename(port))
    {
      liberate(sc, port_filename_block(port));
      port_filename(port) = NULL;
    }
  liberate(sc, port_block(port));
}

void process_output_port(s7_scheme *sc, s7_pointer port)
{
  port_close(port)(sc, port); /* needed for free filename, etc */
  liberate(sc, port_block(port));
  if (port_needs_free(port))
    {
      port_needs_free(port) = false;
      if (port_data_block(port))
	{
	  liberate(sc, port_data_block(port));
	  port_data_block(port) = NULL;
	}}
}

#define s7_integer_clamped_if_gmp(Sc, P) integer(P)

void process_continuation(s7_scheme *sc, s7_pointer cc);
void mark_continuation(s7_pointer cc);
void mark_dynamic_wind(s7_pointer dw);





void sweep(s7_scheme *sc)
{
  s7_int i, j;
  gc_list_t *gp;

  #define process_gc_list(Code)				\
    if (gp->loc > 0)					\
      {							\
        for (i = 0, j = 0; i < gp->loc; i++)		\
          {						\
            s7_pointer gc_obj = gp->list[i];		\
            if (is_free_and_clear(gc_obj))		\
              {						\
                Code; /* may access gc_obj internally */	\
              }							\
            else if (in_heap(gc_obj)) gp->list[j++] = gc_obj;	\
          }						\
        gp->loc = j;					\
      }							\

  gp = sc->strings;
  process_gc_list(liberate(sc, string_block(gc_obj)));

  gp = sc->gensyms;
  process_gc_list(s7i_gc_remove_gensym(sc, gc_obj); liberate(sc, gensym_block(gc_obj)));

  gp = sc->undefineds;
  process_gc_list(free(undefined_name(gc_obj)));

  gp = sc->c_objects;
  process_gc_list(if (c_object_gc_free(sc, gc_obj)) (*(c_object_gc_free(sc, gc_obj)))(sc, gc_obj); else (*(c_object_free(sc, gc_obj)))(c_object_value(gc_obj)));

  gp = sc->vectors;
  process_gc_list(liberate(sc, vector_block(gc_obj)));

  gp = sc->multivectors;
  process_gc_list(process_multivector(sc, gc_obj));

  gp = sc->hash_tables;
  if (gp->loc > 0)
    {
      for (i = 0, j = 0; i < gp->loc; i++)
	{
	  s7_pointer gc_obj = gp->list[i];
	  if (is_free_and_clear(gc_obj))
	    s7i_gc_free_hash_table(sc, gc_obj);
	  else
	    {
	      if ((is_weak_hash_table(gc_obj)) &&
		  (weak_hash_iters(gc_obj) == 0) &&
		  (hash_table_entries(gc_obj) > 0))
		s7i_gc_cull_weak_hash_table(sc, gc_obj);
	      gp->list[j++] = gc_obj;
	    }}
      gp->loc = j;
    }

  gp = sc->weak_hash_iterators;
  process_gc_list(process_iterator(sc, gc_obj));

  gp = sc->opt1_funcs;
  if (gp->loc > 0)
    {
      for (i = 0, j = 0; i < gp->loc; i++)
	{
	  s7_pointer gc_obj = gp->list[i];
	  if (!is_free_and_clear(gc_obj))
	    gp->list[j++] = gc_obj;
	}
      gp->loc = j;
    }

  gp = sc->input_ports;
  process_gc_list(process_input_port(sc, gc_obj));

  gp = sc->input_string_ports;
  process_gc_list(process_input_string_port(sc, gc_obj));

  gp = sc->output_ports;
  process_gc_list(process_output_port(sc, gc_obj));

  gp = sc->continuations;
  process_gc_list(process_continuation(sc, gc_obj));

  gp = sc->weak_refs;
  if (gp->loc > 0)
    {
      for (i = 0, j = 0; i < gp->loc; i++)
	{
	  s7_pointer gc_obj = gp->list[i];
	  if (!is_free_and_clear(gc_obj))
	    {
	      if (is_free_and_clear(c_pointer_weak1(gc_obj)))
		c_pointer_weak1(gc_obj) = sc->F;
	      if (is_free_and_clear(c_pointer_weak2(gc_obj)))
		c_pointer_weak2(gc_obj) = sc->F;
	      if ((c_pointer_weak1(gc_obj) != sc->F) ||
		  (c_pointer_weak2(gc_obj) != sc->F))
		gp->list[j++] = gc_obj;
	    }}
      gp->loc = j;
    }


}

void add_to_gc_list(s7_scheme *sc, gc_list_t *gp, s7_pointer p)
{
#if S7_DEBUGGING
  if ((!in_heap(p)) && (gp != sc->opt1_funcs))
    {
      char *str = describe_type_bits(sc, p);
      fprintf(stderr, "%s[%d]: %s not in heap, %s\n", __func__, __LINE__, display(p), str);
      free(str);
      if (sc->stop_at_error) abort();
    }
#endif
  if (gp->loc == gp->size)
    {
      gp->size *= 2;
      gp->list = (s7_pointer *)Realloc(gp->list, gp->size * sizeof(s7_pointer));
    }
  gp->list[gp->loc++] = p;
}

gc_list_t *make_gc_list(void)
{
  gc_list_t *gp = (gc_list_t *)Malloc(sizeof(gc_list_t));
  #define INIT_GC_CACHE_SIZE 4
  gp->size = INIT_GC_CACHE_SIZE;
  gp->loc = 0;
  gp->list = (s7_pointer *)Malloc(gp->size * sizeof(s7_pointer));
  return(gp);
}

void just_mark(s7_pointer p) {set_mark(p);}

void add_gensym(s7_scheme *sc, s7_pointer p)
{
  add_to_gc_list(sc, sc->gensyms, p);
}

#define add_c_object(sc, p)          add_to_gc_list(sc, sc->c_objects, p)
#define add_hash_table(sc, p)        add_to_gc_list(sc, sc->hash_tables, p)
#define add_string(sc, p)            add_to_gc_list(sc, sc->strings, p)
#define add_input_port(sc, p)        add_to_gc_list(sc, sc->input_ports, p)
#define add_input_string_port(sc, p) add_to_gc_list(sc, sc->input_string_ports, p)
#define add_output_port(sc, p)       add_to_gc_list(sc, sc->output_ports, p)
#define add_undefined(sc, p)         add_to_gc_list(sc, sc->undefineds, p)
#define add_vector(sc, p)            add_to_gc_list(sc, sc->vectors, p)
#define add_multivector(sc, p)       add_to_gc_list(sc, sc->multivectors, p)
#define add_weak_ref(sc, p)          add_to_gc_list(sc, sc->weak_refs, p)
#define add_weak_hash_iterator(sc, p) add_to_gc_list(sc, sc->weak_hash_iterators, p)
#define add_opt1_func(sc, p) do {if (!opt1_func_listed(p)) add_to_gc_list(sc, sc->opt1_funcs, p); set_opt1_func_listed(p);} while (0) /* called by set_opt1_lambda_add */


void init_gc_caches(s7_scheme *sc)
{
  sc->strings = make_gc_list();
  sc->gensyms = make_gc_list();
  sc->undefineds = make_gc_list();
  sc->vectors = make_gc_list();
  sc->multivectors = make_gc_list();
  sc->hash_tables = make_gc_list();
  sc->input_ports = make_gc_list();
  sc->input_string_ports = make_gc_list();
  sc->output_ports = make_gc_list();
  sc->continuations = make_gc_list();
  sc->c_objects = make_gc_list();
  sc->weak_refs = make_gc_list();
  sc->weak_hash_iterators = make_gc_list();
  sc->opt1_funcs = make_gc_list();

  /* slightly unrelated... */
  sc->setters_size = 4;
  sc->setters_loc = 0;
  sc->setters = (s7_pointer *)Malloc(sc->setters_size * sizeof(s7_pointer));
}

s7_pointer semipermanent_cons(s7_scheme *sc, s7_pointer a, s7_pointer b, s7_uint type);

void add_setter(s7_scheme *sc, s7_pointer func, s7_pointer setter)
{
  /* setters GC-protected. The c_function_setter field can't be used because the built-in functions
   *   are often removed from the heap and never thereafter marked.  Only closures and macros are protected here.
   */
  for (s7_int i = 0; i < sc->setters_loc; i++)
    {
      s7_pointer x = sc->setters[i];
      if (car(x) == func)
	{
	  set_cdr_unchecked(x, T_Clo(setter)); /* T_Clo else no GC protection needed */
	  return;
 	}}
  if (sc->setters_loc == sc->setters_size)
    {
      sc->setters_size *= 2;
      sc->setters = (s7_pointer *)Realloc(sc->setters, sc->setters_size * sizeof(s7_pointer));
    }
  sc->setters[sc->setters_loc++] = semipermanent_cons(sc, func, T_Prc(setter), T_PAIR | T_IMMUTABLE);
}


/* gc_mark now in s7_gc.h */

void mark_symbol_vector(s7_pointer vec, s7_int len)
{
  set_mark(vec);
  if (mark_function[T_SYMBOL] != mark_noop) /* else no gensyms */
    {
      s7_pointer *els = vector_elements(vec);
      for (s7_int i = 0; i < len; i++)
	if ((is_symbol(els[i])) && (is_gensym(els[i]))) /* need is_symbol: make-vector + set! vector-typer symbol? where init is not a symbol */
	  set_mark(els[i]);
    }
}

void mark_simple_vector(s7_pointer vec, s7_int len)
{
  s7_pointer *vels = vector_elements(vec);
  set_mark(vec);
  for (s7_int i = 0; i < len; i++)
    set_mark(vels[i]);
}

void just_mark_vector(s7_pointer vect, s7_int unused_len) {set_mark(vect);}

void mark_vector_1(s7_pointer vect, s7_int top)
{
  s7_pointer *tp = (s7_pointer *)(vector_elements(vect));
  s7_pointer *tend, *tend4;
  set_mark(vect);
  if (!tp) return;
  tend = (s7_pointer *)(tp + top);
  tend4 = (s7_pointer *)(tend - 16);
  while (tp <= tend4) {LOOP_8(gc_mark(*tp++)); LOOP_8(gc_mark(*tp++));} /* faster if large vectors in use, maybe slower otherwise? */
  while (tp < tend)
    gc_mark(*tp++);
}

void mark_typed_vector_1(s7_pointer vect, s7_int top) /* for typed vectors with closure setters */
{
  gc_mark(typed_vector_typer(vect));
  mark_vector_1(vect, top);
}

static inline void mark_slot(s7_pointer slot)
{
  set_mark(T_Slt(slot));
  gc_mark(slot_value(slot));
  if (slot_has_setter_or_pending_value(slot))
    gc_mark(slot_pending_value_unchecked(slot)); /* setter field == pending_value */
  set_mark(slot_symbol(slot));
}

void mark_let(s7_pointer let)
{
  /* goldfish: outlet/slot 链不变量被破坏时（链上出现非 LET/SLOT 对象，
     如 sc->nil/sc->unspecified），遍历会把它当 let/slot 读取，
     set_mark(slot_symbol(...)=NULL) 等空指针解引用导致段错误（CI 稳定复现）。
     这里在遍历条件上增加类型检查：遇到非 LET/SLOT 节点视为链尾终止。 */
  for (; (let) && (!is_marked(let)) && (is_let(let)); let = let_outlet(let))
    {
      set_mark(let);
      if (has_dox_slot1(let)) mark_slot(let_dox_slot1(let));
      if ((has_dox_slot2(let)) && (is_slot(let_dox_slot2(let)))) mark_slot(let_dox_slot2(let));
      /* it can happen (call/cc related) that let_dox_slot2 is a slot but invalid, but in that case has_dox_slot2 will not be set(?) */
      for (s7_pointer slot = let_slots(let); (is_not_slot_end(slot)) && (is_slot(slot)); slot = next_slot(slot))
	if (!is_marked(slot)) /* slot value might be the enclosing let */
	  mark_slot(slot);
    }
}

void mark_wrappers(s7_scheme *sc)
{
  s7_pointer p = sc->let_wrappers;
  s7_pointer end_p = p;
  do {
    for (s7_pointer slot = let_slots(car(p)); (is_not_slot_end(slot)) && (is_slot(slot)); slot = next_slot(slot))
      if (!is_marked(slot)) mark_slot(slot);
    p = cdr(p);
  } while (p != end_p);

  /* dox1|2? gensyms? maybe don't wrap gensym-slot */
}

void unmark_wrappers(s7_scheme *sc)
{
  s7_pointer p = sc->let_wrappers;
  s7_pointer end_p = p;
  do {
    /* goldfish: 与 mark_wrappers 保持对称，链上出现非 SLOT 节点时视为链尾终止 */
    for (s7_pointer slot = let_slots(car(p)); (is_not_slot_end(slot)) && (is_slot(slot)); slot = next_slot(slot)) clear_mark(slot);
    p = cdr(p);
  } while (p != end_p);
}

#if WITH_HISTORY
void gc_owlet_mark(s7_pointer tp)
{
  /* gc_mark but if tp is a pair ignore the marked bit on unheaped entries */
  if (is_pair(tp))
    {
      s7_pointer p = tp;
      do {
	set_mark(p);
	gc_mark(car(p)); /* does this need to be gc_owlet_mark? I can't find a case */
	p = cdr(p);
      } while ((is_pair(p)) && (p != tp) && ((!in_heap(p)) || (!is_marked(p)))); /* ((full_type(p) & (TYPE_MASK | T_GC_MARK)) == T_PAIR) is much slower */
      gc_mark(p);
    }
  else
    if (!is_marked(tp))
      (*mark_function[type_unchecked(tp)])(tp);
}
#endif

void mark_owlet(s7_scheme *sc)
{
#if WITH_HISTORY
  {
    for (s7_pointer p1 = sc->eval_history1, p2 = sc->eval_history2, p3 = sc->history_pairs; ; p2 = cdr(p2), p3 = cdr(p3))
      {
	gc_owlet_mark(car(p1));
	gc_owlet_mark(car(p2));
	gc_owlet_mark(car(p3));
	p1 = cdr(p1);
	if (p1 == sc->eval_history1) break; /* these are circular lists */
      }}
#endif
  /* sc->error_type and friends are slots in owlet */
  mark_slot(sc->error_type);
  slot_set_value(sc->error_data, sc->F); /* or maybe mark_tree(slot_value(sc->error_data)) ? */
  mark_slot(sc->error_data);
  mark_slot(sc->error_code);
  mark_slot(sc->error_line);
  mark_slot(sc->error_file);
  mark_slot(sc->error_position);
#if WITH_HISTORY
  mark_slot(sc->error_history);
#endif
  set_mark(sc->owlet);
  mark_let(let_outlet(sc->owlet));
}

void mark_c_pointer(s7_pointer cp)
{
  set_mark(cp);
  gc_mark(c_pointer_type(cp));
  gc_mark(c_pointer_info(cp));
}

void mark_c_proc_star(s7_pointer proc)
{
  set_mark(proc);
  if ((!c_func_has_simple_defaults(proc)) &&
      (c_function_call_args(proc))) /* NULL if not a safe function */
    for (s7_pointer arg = c_function_call_args(proc); is_pair(arg); arg = cdr(arg))
      gc_mark(car(arg));
}

void mark_pair(s7_pointer p)
{
  do {
    set_mark(p);
    gc_mark(car(p)); /* expanding this to avoid recursion is slower */
    p = cdr(p);
  } while ((is_pair(p)) && (!is_marked(p))); /* ((full_type(p) & (TYPE_MASK | T_GC_MARK)) == T_PAIR) is much slower */
  gc_mark(p);
}

void mark_counter(s7_pointer ctr)
{
  set_mark(ctr);
  gc_mark(counter_result(ctr));
  gc_mark(counter_list(ctr));
  gc_mark(counter_let(ctr));
}

void mark_closure(s7_pointer clo)
{
  set_mark(clo);
  gc_mark(closure_pars(clo));
  gc_mark(closure_body(clo));
  mark_let(closure_let(clo));
  /* because we can't tell if a closure is live, we can't clear closure_let slot_values that are not currently in play (all gc roots are live!) */
  gc_mark(closure_setter_or_map_list(clo));
}

void mark_stack_1(s7_pointer stack, s7_int top)
{
  s7_pointer *tp = (s7_pointer *)(stack_elements(stack)), *tend;
  set_mark(stack);
  if (!tp) return;
  tend = (s7_pointer *)(tp + top);
  while (tp < tend)
    {
      gc_mark(*tp++); /* sc->code */
      gc_mark(*tp++); /* sc->curlet */
      gc_mark(*tp++); /* sc->args */
      tp++;           /* sc->cur_op */
    }
}

void mark_stack(s7_pointer stack)
{
  /* we can have a bare stack waiting for a continuation to hold it if the new_cell for the continuation triggers the GC!  But we need a top-of-stack?? */
  mark_stack_1(stack, temp_stack_top(stack));
}

void mark_vector(s7_pointer vect)
{
  if (is_typed_vector(vect))
    typed_vector_gc_mark(vect)(vect, vector_length(vect));
  else mark_vector_1(vect, vector_length(vect));
}

void mark_vector_possibly_shared(s7_pointer vect)
{
  /* If a subvector (an inner dimension) of a vector is the only remaining reference
   *    to the main vector, we want to make sure the main vector is not GC'd until
   *    the subvector is also GC-able.  The subvector field either points to the
   *    parent vector, or it is sc->F, so we need to check for a vector parent if
   *    the current is multidimensional (this will include 1-dim slices).  We need
   *    to keep the parent case separate (i.e. sc->F means the current is the original)
   *    so that we only free once (or remove_from_heap once).
   *
   * If we have a subvector of a subvector, and the middle and original are not otherwise
   *   in use, we mark the middle one, but (since it itself is not in use anywhere else)
   *   we don't mark the original!  So we need to follow the share-vector chain marking every one.
   *
   * To remove a cell from the heap, we need its current heap location so that we can replace it.
   *   The heap is allocated as needed in monolithic blocks of (say) 1/2M s7_cells. When a cell
   *   is replaced, the new cell (at heap[x] say) is no longer from the original block. Since the
   *   GC clears all type bits when it frees a cell, we can't use a type bit to distinguish the
   *   replacements from the originals, but we need that info because in the base case, we use
   *   the distance of the cell from the base cell to get "x", its location.  In the replacement
   *   case, we add the location at the end of the s7_cell (s7_big_cell).  We track the current
   *   heap blocks via the sc->heap_blocks list.  To get the location of "p" above, we run through
   *   that list looking for a block it fits in.  If none is found, we assume it is an s7_big_cell
   *   and use the saved location.
   */
  if (is_subvector(vect))
    mark_vector_possibly_shared(subvector_vector(vect));

  /* mark_vector_1 does not check the marked bit, so if subvector below is in a cycle involving
   *   the calling vector, we get infinite recursion unless we check the mark bit here.
   */
  if (!is_marked(vect))
    mark_vector_1(vect, vector_length(vect));
}

static void mark_int_or_float_vector(s7_pointer vect) {set_mark(vect);}

void mark_int_or_float_vector_possibly_shared(s7_pointer vect) /* also complex_vector */
{
  if (is_subvector(vect))
    mark_int_or_float_vector_possibly_shared(subvector_vector(vect));
  set_mark(vect);
}

void mark_c_object(s7_pointer cobj)
{
  set_mark(cobj);
  mark_let(c_object_let(cobj));  /* I think this is guaranteed to be a let, added 5-Apr-25 */
  if (c_object_gc_mark(c_object_sc(cobj), cobj))  /* c_object_sc = s7_scheme pointer */
    (*(c_object_gc_mark(c_object_sc(cobj), cobj)))(c_object_sc(cobj), cobj);
  else (*(c_object_mark(c_object_sc(cobj), cobj)))(c_object_value(cobj));
}

void mark_catch(s7_pointer catcher) /* C++ reserves "catch" */
{
  set_mark(catcher);
  gc_mark(catch_tag(catcher));
  gc_mark(catch_handler(catcher));
}

void mark_hash_table(s7_pointer table)
{
  set_mark(table);
  gc_mark(hash_table_procedures(table));
  if (is_pair(hash_table_procedures(table)))
    {
      gc_mark(hash_table_key_typer_unchecked(table));  /* unchecked to avoid s7-debugger's reference to sc */
      gc_mark(hash_table_value_typer_unchecked(table));
    }
  if (hash_table_entries(table) > 0)
    {
      const s7_int len = (s7_int)hash_table_size(table);
      hash_entry_t **entries = hash_table_elements(table);
      hash_entry_t **last = (hash_entry_t **)(entries + len);

      if ((is_weak_hash_table(table)) &&
	  (weak_hash_iters(table) == 0))
	while (entries < last)
	  {
	    hash_entry_t *entry;
	    for (entry = *entries++; entry; entry = hash_entry_next(entry))
	      gc_mark(hash_entry_value(entry));
	    for (entry = *entries++; entry; entry = hash_entry_next(entry))
	      gc_mark(hash_entry_value(entry));
	  }
      else
	while (entries < last) /* counting entries here was slightly faster */
	  {
	    hash_entry_t *entry;
	    for (entry = *entries++; entry; entry = hash_entry_next(entry))
	      {
		gc_mark(hash_entry_key(entry));
		gc_mark(hash_entry_value(entry));
	      }
	    for (entry = *entries++; entry; entry = hash_entry_next(entry))
	      {
		gc_mark(hash_entry_key(entry));
		gc_mark(hash_entry_value(entry));
	      }}}
}

void mark_iterator(s7_pointer iter)
{
  set_mark(iter);
  gc_mark(iterator_sequence(iter));
  if (has_carrier(iter))
    {
      if (iterator_carrier(iter))
	gc_mark(iterator_carrier(iter));
#if S7_DEBUGGING
      else fprintf(stderr, "mark_iterator[%d]: has_carrier set (at line %d), but no carrier!\n", __LINE__, iter->carrier_line);
#endif
    }
}

void mark_input_port(s7_pointer port)
{
  set_mark(port);
  gc_mark(port_string_or_function(port));
}

void mark_output_port(s7_pointer port)
{
  set_mark(port);
  if (is_function_port(port))
    gc_mark(port_string_or_function(port));
}

static void mark_free(s7_pointer p) {if (S7_DEBUGGING) {fprintf(stderr, "mark_free!\n"); abort();}} /* set_mark also checks */

void init_mark_functions(void)
{
  mark_function[T_BACRO]               = mark_closure;
  mark_function[T_BACRO_STAR]          = mark_closure;
  mark_function[T_BOOLEAN]             = mark_noop;
  mark_function[T_BYTE_VECTOR]         = just_mark;
  mark_function[T_CATCH]               = mark_catch;
  mark_function[T_CHARACTER]           = mark_noop;
  mark_function[T_CLOSURE]             = mark_closure;
  mark_function[T_CLOSURE_STAR]        = mark_closure;
  mark_function[T_COMPLEX]             = just_mark;
  mark_function[T_EXACT_COMPLEX]       = just_mark;
  mark_function[T_COMPLEX_VECTOR]      = mark_int_or_float_vector;
  mark_function[T_CONTINUATION]        = mark_continuation;
  mark_function[T_COUNTER]             = mark_counter;
  mark_function[T_C_FUNCTION]          = just_mark;
  mark_function[T_C_FUNCTION_STAR]     = just_mark; /* changes to mark_c_proc_star if defaults involve an expression */
  mark_function[T_C_MACRO]             = just_mark;
  mark_function[T_C_OBJECT]            = mark_c_object;
  mark_function[T_C_POINTER]           = mark_c_pointer;
  mark_function[T_C_RST_NO_REQ_FUNCTION] = just_mark;
  mark_function[T_DYNAMIC_WIND]        = mark_dynamic_wind;
  mark_function[T_EOF]                 = mark_noop;
  mark_function[T_FLOAT_VECTOR]        = mark_int_or_float_vector;
  mark_function[T_FREE]                = mark_free;
  mark_function[T_GOTO]                = just_mark;
  mark_function[T_HASH_TABLE]          = mark_hash_table;
  mark_function[T_INPUT_PORT]          = mark_input_port;
  mark_function[T_INTEGER]             = just_mark;
  mark_function[T_INT_VECTOR]          = mark_int_or_float_vector;
  mark_function[T_ITERATOR]            = mark_iterator;
  mark_function[T_LET]                 = mark_let;
  mark_function[T_MACRO]               = mark_closure;
  mark_function[T_MACRO_STAR]          = mark_closure;
  mark_function[T_NIL]                 = mark_noop;
  mark_function[T_OUTPUT_PORT]         = just_mark; /* changed to mark_output_port if output function ports are active */
  mark_function[T_PAIR]                = mark_pair;
  mark_function[T_RANDOM_STATE]        = just_mark;
  mark_function[T_RATIO]               = just_mark;
  mark_function[T_REAL]                = just_mark;
  mark_function[T_SLOT]                = mark_slot;
  mark_function[T_STACK]               = mark_stack;
  mark_function[T_STRING]              = just_mark;
  mark_function[T_SYMBOL]              = just_mark; /* constant in multi-session builds: dynamic mark_noop switching races across s7 instances */
  mark_function[T_SYNTAX]              = mark_noop;
  mark_function[T_UNDEFINED]           = just_mark;
  mark_function[T_UNSPECIFIED]         = mark_noop;
  mark_function[T_UNUSED]              = mark_noop;
  mark_function[T_VECTOR]              = mark_vector; /* this changes if subvector created (similarly below) */
}

void mark_op_stack(s7_scheme *sc)
{
  s7_pointer *p = sc->op_stack;
  s7_pointer *tp = sc->op_stack_now;
  while (p < tp)
    gc_mark(*p++);
}

void mark_input_port_stack(s7_scheme *sc)
{
  s7_pointer *tp = (s7_pointer *)(sc->input_port_stack + sc->input_port_stack_loc);
  for (s7_pointer *p = sc->input_port_stack; p < tp; p++)
    gc_mark(*p);
}

void mark_rootlet(s7_scheme *sc)
{
  for (s7_pointer slot = sc->rootlet_slots; is_not_slot_end(slot); slot = next_slot(slot))
    gc_mark(slot_value(slot)); /* slot is semipermanent? does this assume slot_value is not rootlet? or that rootlet is marked? */
  /* slot_setter is handled below with an explicit list -- more code than its worth probably */
  /* we're not marking slot_symbol above which makes me worry that a top-level gensym won't be protected
   *   (apply define (gensym) '(32)), then try to get the GC to clobber {gensym}-0,
   *   but I can't get it to break, so they must be protected somehow; apparently they are
   *   removed from the heap!  At least: (define-macro (defit) (let ((n (gensym))) `(define (,n) (format #t "fun")))) (defit)
   *   removes the function from the heap (protecting the gensym).
   */
}

/* mark_closure calls mark_let on closure_let(func) which marks slot values.
 *   if we move rootlet to end, unmarked closures at that point could mark let/slot but not slot value?
 *   or save safe-closure lets to handle all at end?  or a gc_list of safe closure lets and only mark let if not safe?
 */

void mark_semipermanent_objects(s7_scheme *sc)
{
  for (gc_obj_t *g = sc->semipermanent_objects; g; g = (gc_obj_t *)(g->nxt))
    gc_mark(g->p);
  /* semipermanent_objects also has lets (removed from heap) -- should they be handled like semipermanent_lets?
   *    if unmarked should either be removed from the list and perhaps placed on a free list?
   *    if outlet is free can the let potentially be in use?
   *    there are many more semipermanent_lets(slots) than semipermanent objects
   */
}
/* do we mark funclet slot values from the function as root?  Maybe treat them like semipermanent_lets here? */

void unmark_semipermanent_objects(s7_scheme *sc)
{
  for (gc_obj_t *g = sc->semipermanent_objects; g; g = (gc_obj_t *)(g->nxt))
    clear_mark(g->p);
  for (gc_obj_t *g = sc->semipermanent_lets; g; g = (gc_obj_t *)(g->nxt)) /* there are lets and slots in this list */
    clear_mark(g->p);
}

#if !MS_WINDOWS
  #include <time.h>
  #include <sys/time.h>
#endif

#if WITH_GCC
__attribute__ ((format (printf, 3, 4))) void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
#else
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
#endif

#if S7_DEBUGGING
s7_int gc(s7_scheme *sc, const char *func, int32_t line)
#else
s7_int gc(s7_scheme *sc)
#endif
{
  s7_cell **old_free_heap_top;

  if (sc->gc_in_progress)
    error_nr(sc, sc->error_symbol, set_elist_1(sc, wrap_string(sc, "GC called recursively", 21)));
  sc->gc_in_progress = true;
  s7_lookup_memo_gc_clear(sc);
  sc->gc_start = my_clock();
  sc->gc_calls++;
  sc->gc_true_calls++;

  mark_rootlet(sc);
  mark_owlet(sc);
  gc_mark(sc->code);
  if ((S7_DEBUGGING) && (!(sc->args))) {fprintf(stderr, "%d: sc->args is NULL\n", __LINE__); if (sc->stop_at_error) abort();}
  gc_mark(sc->args);
  gc_mark(sc->curlet);   /* not mark_let because op_any_closure_3p uses sc->curlet as a temp!! */
  mark_current_code(sc); /* probably redundant if with_history */
  gc_mark(sc->value);

  mark_stack_1(sc->stack, stack_top(sc));
  set_mark(current_input_port(sc));
  mark_input_port_stack(sc);
  set_mark(current_output_port(sc));
  set_mark(current_error_port(sc));
  mark_pair(sc->stacktrace_defaults);
  gc_mark(sc->autoload_table);        /* () or a hash-table */
  set_mark(sc->default_random_state); /* always a random_state object */
  gc_mark(sc->temp_error_hook);

  gc_mark(sc->v);
  gc_mark(sc->w);
  gc_mark(sc->x);
  gc_mark(sc->y);
  gc_mark(sc->z);
  gc_mark(sc->temp1);
  gc_mark(sc->temp2);
  gc_mark(sc->temp3);
  gc_mark(sc->temp4);
  gc_mark(sc->temp5);
  gc_mark(sc->temp6);
  gc_mark(sc->temp7);
  gc_mark(sc->temp8);
  gc_mark(sc->temp9);
  just_mark(sc->read_dims);

  gc_mark(car(sc->t1_1));
  gc_mark(car(sc->t2_1)); gc_mark(car(sc->t2_2));
  gc_mark(car(sc->t3_1)); gc_mark(car(sc->t3_2)); gc_mark(car(sc->t3_3));
  gc_mark(car(sc->t4_1));
  gc_mark(car(sc->mlist_1));
  gc_mark(car(sc->mlist_2)); gc_mark(cadr(sc->mlist_2));
  gc_mark(car(sc->plist_1));
  gc_mark(car(sc->plist_2)); gc_mark(car(sc->plist_2_2));
  gc_mark(car(sc->plist_3)); gc_mark(cadr(sc->plist_3)); gc_mark(caddr(sc->plist_3)); gc_mark(car(sc->plist_4));
  gc_mark(car(sc->qlist_2)); gc_mark(cadr(sc->qlist_2));
  gc_mark(car(sc->qlist_3));
  gc_mark(car(sc->u1_1));
  gc_mark(sc->rec_p1);
  gc_mark(sc->rec_p2);

  /* these do need to be marked, at least protecting "info" for the duration of the error handler procedure */
  for (s7_pointer p = cdr(sc->wrong_type_arg_info); is_pair(p); p = cdr(p)) gc_mark(car(p));
  for (s7_pointer p = cdr(sc->sole_arg_wrong_type_info); is_pair(p); p = cdr(p)) gc_mark(car(p));
  for (s7_pointer p = cdr(sc->out_of_range_info); is_pair(p); p = cdr(p)) gc_mark(car(p));
  for (s7_pointer p = cdr(sc->sole_arg_out_of_range_info); is_pair(p); p = cdr(p)) gc_mark(car(p));

  gc_mark(car(sc->elist_1));
  gc_mark(car(sc->elist_2)); gc_mark(cadr(sc->elist_2));
  gc_mark(car(sc->elist_3)); gc_mark(cadr(sc->elist_3)); gc_mark(caddr(sc->elist_3));
  gc_mark(car(sc->elist_4));
  gc_mark(car(sc->elist_5));
  gc_mark(car(sc->elist_6));
  gc_mark(car(sc->elist_7));

  for (s7_int i = 1; i < NUM_SAFE_LISTS; i++) /* see tgen.scm -- we can't just check sc->current_safe_list */
    if ((is_pair(sc->safe_lists[i])) &&
	(safe_list_is_in_use(sc->safe_lists[i]))) /* safe_lists are semipermanent, so we have to mark contents by hand */
      for (s7_pointer p = sc->safe_lists[i]; is_pair(p); p = cdr(p))
	gc_mark(car(p));

  for (s7_int i = 0; i < sc->setters_loc; i++)
    gc_mark(cdr(sc->setters[i]));

  for (s7_int i = 0; i <= sc->format_depth; i++) /* sc->num_fdats is size of array */
    if (sc->fdats[i])
      gc_mark(sc->fdats[i]->curly_arg);

  if (sc->rec_stack)
    {
      set_mark(sc->rec_stack);
      for (s7_int i = 0; i < sc->rec_loc; i++)
	gc_mark(sc->rec_els[i]);
    }
  mark_vector(sc->protected_objects);
  mark_vector(sc->protected_setters);
  set_mark(sc->protected_setter_symbols);
  if ((is_symbol(sc->profile_prefix)) && (is_gensym(sc->profile_prefix))) set_mark(sc->profile_prefix);
  gc_mark(sc->symbol_printer);

  /* protect recent allocations using the free_heap cells above the current free_heap_top (if any).
   * cells above sc->free_heap_top might be malloc'd garbage (after heap reallocation), so we keep track of
   *   where the last actually freed cells were after the previous GC call.  We're trying to
   *   GC protect the previous GC_TEMPS_SIZE allocated pointers so that the caller doesn't have
   *   to gc-protect every temporary cell.
   */
  {
    s7_pointer *tmps = sc->free_heap_top;
    s7_pointer *tmps_top = tmps + sc->gc_temps_size;
    if (tmps_top > sc->previous_free_heap_top)
      tmps_top = sc->previous_free_heap_top;
    while (tmps < tmps_top)
      gc_mark(*tmps++);
  }
  mark_op_stack(sc);
  mark_semipermanent_objects(sc);
  mark_wrappers(sc);

  if (sc->profiling_gensyms)
    {
      profile_data_t *pd = sc->profile_data;
      for (s7_int i = 0; i < pd->top; i++)
	if ((pd->funcs[i]) && (is_gensym(pd->funcs[i])))
	  set_mark(pd->funcs[i]);
    }

  {
    gc_list_t *gp = sc->opt1_funcs;
    for (s7_int i = 0; i < gp->loc; i++)
      {
	s7_pointer gc_obj = T_Pair(gp->list[i]);
	if ((is_marked(gc_obj)) && (!is_marked(opt1_any(gc_obj)))) /* opt1_lambda, but op_unknown* can change to opt1_cfunc etc */
	  gc_mark(opt1_any(gc_obj));                               /* not set_mark -- need to protect let/body/args as well */
      }}

  sc->gc_mark_start = my_clock();

  /* free up all unmarked objects */
  old_free_heap_top = sc->free_heap_top;
  {
    s7_pointer *fp = sc->free_heap_top;
    s7_pointer *tp = sc->heap;
    s7_pointer *heap_top = (s7_pointer *)(sc->heap + sc->heap_size);

#if S7_DEBUGGING
  #define gc_object(Tp)							\
    p = (*Tp++);							\
    if (signed_type(p) > 0)						\
      {								        \
        p->debugger_bits = 0; p->gc_func = func; p->gc_line = line;	\
        if (has_odd_bits(p)) {char *str; fprintf(stderr, "odd bits: %s\n", str = describe_type_bits(sc, p)); free(str);} \
	if (!in_heap(p)) {char *str; fprintf(stderr, "not in heap: %s\n", str = describe_type_bits(sc, p)); free(str);} \
        clear_type(p);							\
        (*fp++) = p;							\
      }									\
    else if (signed_type(p) < 0) clear_mark(p);
#else
  #define gc_object(Tp) p = (*Tp++); if (signed_type(p) > 0) {clear_type(p); (*fp++) = p;} else if (signed_type(p) != 0) clear_mark(p);
  /* this appears to be about 10% faster than the previous form, using !=0 is about the same as <0
   *   if the sign bit is on, but no other bits, this version will take no action (it thinks the cell is on the free list), but
   *   it means we've marked a free cell as in-use: since types are set as soon as removed from the free list, this has to be a bug
   *   (this case is caught by has_odd_bits).  If ignored, the type will be set, and later the bit cleared, so no problem?
   *   An alternate form that simply calls clear_mark (no check for < 0) appears to be the same speed even in cases with lots
   *   of long-lived objects.
   */
#endif
    while (tp < heap_top)          /* != here or ^ makes no difference, and going to 64 (from 32) doesn't matter */
      {
	s7_pointer p; /* gc_object defined above needs this pointer */
	LOOP_8(gc_object(tp));
	LOOP_8(gc_object(tp));
	LOOP_8(gc_object(tp));
	LOOP_8(gc_object(tp));
      }
    /* I tried using pthreads here, since there is no need for a lock in this loop, but the *fp++ part needs to
     *   be local to each thread, then merged at the end.  In my timing tests, the current version was faster.
     *   If NUM_THREADS=2, and all thread variables are local, surely there's no "false sharing"?
     */
    sc->free_heap_top = fp;
    sweep(sc);
  }

  unmark_semipermanent_objects(sc);
  unmark_wrappers(sc);

  sc->gc_freed = (s7_int)(sc->free_heap_top - old_free_heap_top);
  sc->gc_total_freed += sc->gc_freed;
  sc->gc_end = my_clock();
  sc->gc_total_time += (sc->gc_end - sc->gc_start);
  sc->gc_true_total_time += (sc->gc_end - sc->gc_start);
  sc->gc_sweep_time += (sc->gc_end - sc->gc_mark_start);
  sc->gc_mark_time += (sc->gc_mark_start - sc->gc_start);

  if (show_gc_stats(sc))
    {
#if !MS_WINDOWS
      s7_warn(sc, 256, "gc freed %" ld64 "/%" ld64 " (free: %" p64 "), time: %f\n",
	      sc->gc_freed, sc->heap_size, (intptr_t)(sc->free_heap_top - sc->free_heap), (double)(sc->gc_end - sc->gc_start) / ticks_per_second());
#else
      s7_warn(sc, 256, "gc freed %" ld64 "/%" ld64 "\n", sc->gc_freed, sc->heap_size);
#endif
    }
  if (show_protected_objects_stats(sc))
    s7_warn(sc, 256, "gc-protected-objects: %" ld64 " in use of %" ld64 "\n",
	    sc->protected_objects_size - 1 - sc->protected_objects_free_list_loc,
	    sc->protected_objects_size);
  sc->previous_free_heap_top = sc->free_heap_top;
  sc->gc_in_progress = false;
  return(sc->gc_freed);
}


#ifndef GC_RESIZE_HEAP_FRACTION
  #define GC_RESIZE_HEAP_FRACTION 0.8
/* 1/2 is ok, 3/4 speeds up some GC benchmarks, 7/8 is a bit faster, 95/100 comes to a halt (giant heap)
 *    in my tests, only tvect.scm ends up larger if 3/4 used
 */
#endif

#define GC_RESIZE_HEAP_BY_4_FRACTION 0.67
/*   .5+.1: test -3?, dup +86, tmap +45, tsort -3, thash +305.  .85+.7: dup -5 */

#if S7_DEBUGGING
#define resize_heap_to(Sc, Size) resize_heap_to_1(Sc, Size, __func__, __LINE__)
void resize_heap_to_1(s7_scheme *sc, s7_int size, const char *func, int line)
#else
void resize_heap_to(s7_scheme *sc, s7_int size)
#endif
{
  const s7_int old_size = sc->heap_size;
  const s7_int old_free = sc->free_heap_top - sc->free_heap;

#if S7_DEBUGGING && (!MS_WINDOWS)
  if (show_gc_stats(sc))
    s7_warn(sc, 512, "%s from %s[%d]: old: %" ld64 " / %" ld64 ", new: %" ld64 ", fraction: %.3f -> %" ld64 "\n",
	    __func__, func, line, old_free, old_size, size, sc->gc_resize_heap_fraction, (s7_int)(floor(sc->heap_size * sc->gc_resize_heap_fraction)));
#endif

  if (size == 0)
    {
      if ((old_free < old_size * sc->gc_resize_heap_by_4_fraction) &&
	  (sc->max_heap_size > (sc->heap_size * 4)))
	sc->heap_size *= 4;          /* *8 if < 1M (or whatever) doesn't make much difference */
      else sc->heap_size *= 2;
      if ((S7_DEBUGGING) && (sc->heap_size >= sc->max_heap_size))
	fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
      if (sc->gc_resize_heap_fraction > .4)
	sc->gc_resize_heap_fraction *= .95;
    }
  else
    {
      if (size > sc->heap_size)
	while (sc->heap_size < size) sc->heap_size *= 2;
      else return;
      if ((S7_DEBUGGING) && (sc->heap_size >= sc->max_heap_size))
	fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
    }
  if (sc->heap_size >= sc->max_heap_size)
    {
      const s7_int new_heap_size = 32 * (s7_int)floor(sc->max_heap_size / 32.0);
      if (new_heap_size > old_size)
	{
	  s7_warn(sc, 256, "heap size requested is greater than (*s7* 'max-heap-size); trying %" ld64 "\n", new_heap_size);
	  sc->heap_size = new_heap_size;
	  if ((S7_DEBUGGING) && (sc->heap_size >= sc->max_heap_size))
	    fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
	}
      else
	{
	  const s7_int new_size = sc->heap_size;
	  sc->heap_size = old_size; /* needed if user catches this error and (for example) runs (*s7* 'memory-usage) in the error handler */
	  error_nr(sc, make_symbol(sc, "heap-too-big", 12),
		   set_elist_3(sc, wrap_string(sc, "heap has grown past (*s7* 'max-heap-size): ~D > ~D", 50),
			       s7i_wrap_integer(sc, new_size),
			       s7i_wrap_integer(sc, sc->max_heap_size)));
	  return;
	}}

  /* do not call new_cell here! */
#if POINTER_32
  if (((2 * sc->heap_size * sizeof(s7_cell *)) + ((sc->heap_size - old_size) * sizeof(s7_cell))) >= SIZE_MAX)
    { /* can this happen in 64-bit land?  SIZE_MAX is unsigned int in 32-bit, unsigned long in 64 bit = UINTPTR_MAX = 18446744073709551615UL */
      s7_warn(sc, 256, "heap size requested, %" ld64 " => %" ld64 " bytes, is greater than size_t: %" ld64 "\n",
	      sc->heap_size,
	      (2 * sc->heap_size * sizeof(s7_cell *)) + ((sc->heap_size - old_size) * sizeof(s7_cell)),
	      (s7_int)SIZE_MAX);
      sc->heap_size = old_size + 64000;
      if ((S7_DEBUGGING) && (sc->heap_size >= sc->max_heap_size))
	fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
    }
#endif
  {
    s7_cell **cp = (s7_cell **)Realloc(sc->heap, sc->heap_size * sizeof(s7_cell *));
    if (cp)
      sc->heap = cp;
    else /* can this happen? */
      {
	s7_warn(sc, 256, "heap reallocation failed! tried to get %" ld64 " bytes (will retry with a smaller amount)\n",
		(s7_int)(sc->heap_size * sizeof(s7_cell *)));
	sc->heap_size = old_size + 64000;
	if ((S7_DEBUGGING) && (sc->heap_size >= sc->max_heap_size))
	  fprintf(stderr, "%s[%d]: heap_size: %" ld64 ", max: %" ld64 "\n", __func__, __LINE__, sc->heap_size, sc->max_heap_size);
	sc->heap = (s7_cell **)Realloc(sc->heap, sc->heap_size * sizeof(s7_cell *));
      }}
  sc->free_heap = (s7_cell **)Realloc(sc->free_heap, sc->heap_size * sizeof(s7_cell *));
  sc->free_heap_trigger = (s7_cell **)(sc->free_heap + GC_TRIGGER_SIZE);
  sc->free_heap_top = sc->free_heap + old_free; /* incremented below, added old_free 21-Aug-12?!? */

  {
    s7_cell *cells = (s7_cell *)Calloc(sc->heap_size - old_size, sizeof(s7_cell)); /* Malloc + clear_type below is much slower?! */
    s7i_gc_add_saved_pointer(sc, (void *)cells);
    {
      s7_pointer p = cells;
      for (s7_int k = old_size; k < sc->heap_size;)
	{
	  LOOP_8(sc->heap[k++] = p; (*sc->free_heap_top++) = p++);
	  LOOP_8(sc->heap[k++] = p; (*sc->free_heap_top++) = p++);
	  LOOP_8(sc->heap[k++] = p; (*sc->free_heap_top++) = p++);
	  LOOP_8(sc->heap[k++] = p; (*sc->free_heap_top++) = p++);
	}}
    {
      heap_block_t *hp = (heap_block_t *)Malloc(sizeof(heap_block_t));
      hp->start = (intptr_t)cells;
      hp->end = (intptr_t)cells + ((sc->heap_size - old_size) * sizeof(s7_cell));
      hp->offset = old_size;
      hp->next = sc->heap_blocks;
      sc->heap_blocks = hp;
    }}
  sc->previous_free_heap_top = sc->free_heap_top;

  if (show_heap_stats(sc))
    {
      if (size != 0)
	s7_warn(sc, 512, "heap grows to %" ld64 " (old free/size: %" ld64 "/%" ld64 ", requested %" ld64 ")\n",
		sc->heap_size, old_free, old_size, size);
      else s7_warn(sc, 512, "heap grows to %" ld64 " (old free/size: %" ld64 "/%" ld64 ", %.3f)\n",
		   sc->heap_size, old_free, old_size, sc->gc_resize_heap_fraction);
    }
}

#define resize_heap(Sc) resize_heap_to(Sc, 0)

#if S7_DEBUGGING
#define call_gc(Sc) gc(Sc, __func__, __LINE__)
void try_to_call_gc_1(s7_scheme *sc, const char *func, int32_t line)
#else
#define call_gc(Sc) gc(Sc)
void try_to_call_gc(s7_scheme *sc)
#endif
{
  /* called only from new_cell */
  if (sc->gc_off)     /* we can't just return here!  Someone needs a new cell, and once the heap free list is exhausted, segfault */
    {
#if S7_DEBUGGING
      fprintf(stderr, "%s[%d]: forced resize from %s[%d]\n", __func__, __LINE__, func, line);
#endif
      resize_heap(sc);
    }
  else
    {
      if ((sc->gc_resize_heap_fraction > 0.5) && (sc->heap_size >= 4194304))
	  sc->gc_resize_heap_fraction = 0.5;
#if S7_DEBUGGING
      gc(sc, func, line); /* not call_gc! */
      /* describe_gc_strings(sc); */
#else
      gc(sc);
#endif
      if ((s7_int)(sc->free_heap_top - sc->free_heap) < (sc->heap_size * sc->gc_resize_heap_fraction)) /* changed 21-Jul-22 */
	resize_heap(sc);
    }
}
  /* originally I tried to mark each temporary value until I was done with it, but that way madness lies... By delaying
   *   GC of _every_ %$^#%@ pointer, I can dispense with hundreds of individual protections.  So the free_heap's last
   *   GC_TEMPS_SIZE allocated pointers are protected during the mark sweep.
   */

s7_pointer g_gc(s7_scheme *sc, s7_pointer args)
{
  #define H_gc "(gc (on #t)) runs the garbage collector.  If 'on' (a boolean) is supplied, it turns the GC on or off. \
Evaluation produces a surprising amount of garbage, so don't leave the GC off for very long!"
  #define Q_gc s7_make_signature(sc, 2, sc->T, sc->is_boolean_symbol)

  set_elist_1(sc, sc->unused);
  set_elist_2(sc, sc->unused, sc->unused);
  set_elist_3(sc, sc->unused, sc->unused, sc->unused);
  set_car(sc->elist_4, sc->unused);
  set_car(sc->elist_5, sc->unused);
  set_car(sc->elist_6, sc->unused);
  set_car(sc->elist_7, sc->unused); /* clist and dlist are weak references */
  if (is_pair(args))
    {
      if (!is_boolean(car(args)))
	return(s7i_gc_sole_arg_method_or_bust(sc, car(args), sc->gc_symbol, args, sc->type_names[T_BOOLEAN]));
      sc->gc_off = (car(args) == sc->F);
      if (sc->gc_off)
	return(sc->F);
    }
  call_gc(sc);
  return(sc->unspecified);
}

s7_pointer s7_gc_on(s7_scheme *sc, bool on)
{
  sc->gc_off = !on;
  return(make_boolean(sc, on));
}

#if S7_DEBUGGING
void check_free_heap_size_1(s7_scheme *sc, s7_int size, const char *func, int32_t line)
#define check_free_heap_size(Sc, Size) check_free_heap_size_1(Sc, Size, __func__, __LINE__)
#else
void check_free_heap_size(s7_scheme *sc, s7_int size)
#endif
{
  s7_int free_cells = sc->free_heap_top - sc->free_heap;
  if (free_cells < size)
    {
#if S7_DEBUGGING
      gc(sc, func, line);
#else
      gc(sc);
#endif
      while ((sc->free_heap_top - sc->free_heap) < (s7_int)(size * 1.5))
	resize_heap(sc);
    }
}

/* Functions migrated from src/s7.c */
void add_saved_pointer(s7_scheme *sc, void *p)
{
  if (sc->saved_pointers_loc == sc->saved_pointers_size)
    {
      sc->saved_pointers_size *= 2;
      sc->saved_pointers = (void **)Realloc(sc->saved_pointers, sc->saved_pointers_size * sizeof(void *));
    }
  sc->saved_pointers[sc->saved_pointers_loc++] = p;
}

void memclr(void *s, size_t n)
{
  uint8_t *s2;
#if S7_ALIGNED
  s2 = (uint8_t *)s;
#else
#if (defined(__x86_64__) || defined(__i386__))
  if (n >= 8)
    {
      s7_int *s1 = (s7_int *)s;
      size_t n8 = n >> 3;
      do {*s1++ = 0;} while (--n8 > 0); /* LOOP_4 here is slower */
      n &= 7;
      s2 = (uint8_t *)s1;
    }
  else s2 = (uint8_t *)s;
#else
  s2 = (uint8_t *)s;
#endif
#endif
  while (n > 0)
    {
      *s2++ = 0;
      n--;
    }
}


void init_block_lists(s7_scheme *sc)
{
  for (int32_t i = 0; i < NUM_BLOCK_LISTS; i++)
    sc->block_lists[i] = NULL;
#if S7_DEBUGGING
  sc->blocks_allocated = 0;
  for (int32_t i = 0; i < NUM_BLOCK_LISTS; i++)
    sc->blocks_borrowed[i] = 0;
#endif
}

extern inline void liberate(s7_scheme *sc, block_t *blk)
{
#if S7_DEBUGGING
  sc->blocks_freed[block_index(blk)]++;
#endif
  if (block_index(blk) != TOP_BLOCK_LIST)
    {
      block_next(blk) = (struct block_t *)sc->block_lists[block_index(blk)];
      sc->block_lists[block_index(blk)] = blk;
    }
  else /* biggest blocks (allocated according to each particular size) are freed and placed on the 0-th list */
    {
      if (block_data(blk))
	{
	  free(block_data(blk));
	  block_data(blk) = NULL;
	}
      block_next(blk) = (struct block_t *)sc->block_lists[BLOCK_LIST];
      sc->block_lists[BLOCK_LIST] = blk;
    }
}

void liberate_block(s7_scheme *sc, block_t *blk)
{
#if S7_DEBUGGING
  sc->blocks_freed[BLOCK_LIST]++;
#endif
  block_next(blk) = (struct block_t *)sc->block_lists[BLOCK_LIST]; /* BLOCK_LIST==0 */
  sc->block_lists[BLOCK_LIST] = blk;
}

void fill_block_list(s7_scheme *sc)
{
  block_t *b = (block_t *)Malloc(BLOCK_MALLOC_SIZE * sizeof(block_t)); /* batch alloc means blocks in this batch can't be freed, only returned to the list */
#if S7_DEBUGGING
  sc->blocks_allocated += BLOCK_MALLOC_SIZE;
#endif
  add_saved_pointer(sc, b);
  sc->block_lists[BLOCK_LIST] = b;
  for (int32_t i = 0; i < BLOCK_MALLOC_SIZE - 1; b++, i++)
    block_next(b) = (block_t *)(b + 1);
  block_next(b) = NULL;
}

extern inline block_t *mallocate_block(s7_scheme *sc)
{
  block_t *p;
  if (!sc->block_lists[BLOCK_LIST])
    fill_block_list(sc);                /* this is much faster than allocating blocks as needed */
  p = sc->block_lists[BLOCK_LIST];
  sc->block_lists[BLOCK_LIST] = (block_t *)(block_next(p));
  block_set_index(p, BLOCK_LIST);
  return(p);
}

extern inline char *permalloc(s7_scheme *sc, size_t len)
{
  size_t next_k;

  len = (len + 7) & (~7);            /* 8-byte aligned -- more than half the time, len is already 8-byte aligned */
  next_k = sc->alloc_string_k + len;
  if (next_k > ALLOC_STRING_SIZE)
    {
      if (len >= ALLOC_MAX_STRING)
	{
	  char *result = (char *)Malloc(len);
	  add_saved_pointer(sc, result);
	  return(result);
	}
      sc->alloc_string_cells = (char *)Malloc(ALLOC_STRING_SIZE); /* get a new block */
      add_saved_pointer(sc, sc->alloc_string_cells);
      sc->alloc_string_k = 0;
      next_k = len;
    }
  {
    char *result = &(sc->alloc_string_cells[sc->alloc_string_k]);
    sc->alloc_string_k = next_k;
    return(result);
  }
}

block_t *inline_mallocate(s7_scheme *sc, s7_int bytes)
{
  block_t *blk;
  if (bytes > 0)
    {
      int32_t index;
      if (bytes <= 8) /* presetting a version of intlen_bits with 3's gave only a small speed-up */
	index = 3;
      else
	{
	  if (bytes <= 256)
	    index = intlen_bits[bytes - 1];
	  else index = (bytes <= 65536) ? (8 + intlen_bits[(bytes - 1) >> 8]) : TOP_BLOCK_LIST;   /* expansion to (1 << 17) made no difference */
	}
      blk = sc->block_lists[index];
      if (blk)
	{
#if S7_DEBUGGING
	  sc->blocks_mallocated[index]++;
#endif
	  sc->block_lists[index] = (block_t *)block_next(blk);
	}
      else
	{
	  if (index < (TOP_BLOCK_LIST - 1))
	    {
	      blk = sc->block_lists[index + 1];
	      if (blk)
		{
		  /* we are "borrowing" a block from the next larger bin -- this saves space but costs a bit of time.
		   *   in a tauto run repeating every call 1000 times, the old form ends up at 129M and 31.1 secs,
		   *   whereas the borrowing form ends at 116M and 31.5 secs, but most of my tests show a slight
		   *   speed-up, probably because grabbing a block here is faster than making a new one.
		   *   Worst case is tlet: 8 slower in callgrind.
		   */
#if S7_DEBUGGING
		  sc->blocks_mallocated[index + 1]++;
		  sc->blocks_borrowed[index + 1]++;
#endif
		  sc->block_lists[index + 1] = (block_t *)block_next(blk);
		  block_set_size(blk, bytes);
		  return(blk);
		}}
	  blk = mallocate_block(sc);
	  block_data(blk) = (index < TOP_BLOCK_LIST) ? (void *)permalloc(sc, (size_t)(1 << index)) : Malloc(bytes);
	  block_set_index(blk, index);
#if S7_DEBUGGING
	  sc->blocks_mallocated[index]++;
#endif
	}}
  else
    {
#if S7_DEBUGGING
      sc->blocks_mallocated[BLOCK_LIST]++;
#endif
      blk = mallocate_block(sc);
    }
  block_set_size(blk, bytes);
  return(blk);
}

block_t *mallocate(s7_scheme *sc, s7_int bytes) {return(inline_mallocate(sc, bytes));}

block_t *callocate(s7_scheme *sc, s7_int bytes)
{
  block_t *blk = inline_mallocate(sc, bytes);
  if ((block_data(blk)) && (block_index(blk) != BLOCK_LIST))
    {
      if ((bytes & (~0x3f)) > 0)
	memclr64((void *)block_data(blk), bytes & (~0x3f));
      if ((bytes & 0x3f) > 0)
	memclr((void *)((uint8_t *)block_data(blk) + (bytes & (~0x3f))), bytes & 0x3f);
    }
  return(blk);
}

block_t *reallocate(s7_scheme *sc, block_t *old_blk, size_t bytes)
{
  block_t *new_blk = inline_mallocate(sc, bytes);
  if ((S7_DEBUGGING) && (bytes < (size_t)block_size(old_blk))) fprintf(stderr, "reallocate to smaller block?\n");
  if (block_data(old_blk))  /* presumably block_data(new_blk) is not null */
    memcpy((uint8_t *)(block_data(new_blk)), (uint8_t *)(block_data(old_blk)), block_size(old_blk));
  liberate(sc, old_blk);
  return(new_blk);
}

/* Functions migrated from src/s7.c */
s7_pointer s7_f(s7_scheme *sc) {return(sc->F);}

s7_pointer s7_t(s7_scheme *sc) {return(sc->T);}

s7_pointer s7_nil(s7_scheme *sc) {return(sc->nil);}     /* should this be "s7_null" ? */

bool s7_is_null(s7_scheme *sc, s7_pointer p) {return(is_null(p));}

bool is_null_b_p(s7_pointer p) {return(type(p) == T_NIL);} /* faster than b_7p because opt_b_p is faster */

s7_pointer s7_undefined(s7_scheme *sc)       {return(sc->undefined);}

s7_pointer s7_unspecified(s7_scheme *sc)     {return(sc->unspecified);}

bool s7_is_unspecified(s7_scheme *sc, s7_pointer val) {return(is_unspecified(val));}

s7_pointer s7_eof_object(s7_scheme *sc) {return(eof_object);}

bool is_eof_object_b_p(s7_pointer p) {return(p == eof_object);}

bool not_b_7p(s7_scheme *sc, s7_pointer p) {return(p == sc->F);}

bool s7_boolean(s7_scheme *sc, s7_pointer obj)      {return(obj != sc->F);}

s7_pointer s7_make_boolean(s7_scheme *sc, bool obj) {return(make_boolean(sc, obj));}

bool s7_is_boolean(s7_pointer x) {return(type(x) == T_BOOLEAN);}

bool is_constant_symbol(s7_scheme *sc, s7_pointer sym) /* inline: 7 in cb, 5 in tgen */
{
  if (is_immutable_symbol(sym))    /* for keywords */
    return(true);
  if (is_possibly_constant(sym))
    {
      s7_pointer slot = s7_slot(sc, sym);
      return((is_slot(slot)) && (is_immutable_slot(slot)));
    }
  return(false);
}

bool is_constant_b_7p(s7_scheme *sc, s7_pointer p) {return(is_constant(sc, p));}

s7_pointer is_constant_p_p(s7_scheme *sc, s7_pointer p) {return(make_boolean(sc, is_constant(sc, p)));}

no_return void find_let_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer let, s7_pointer new_let, s7_int arg_num, s7_pointer args)
{
  if (new_let == sc->rootlet)
    {
      if ((arg_num > 1) || (is_pair(cdr(args))))
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_5(sc, wrap_string(sc, "(~A~{~^ ~$~}) ~:D argument is ~A, but it does not have its own let", 66),
			     caller, args, wrap_integer(sc, arg_num), object_type_name(sc, let)));
      error_nr(sc, sc->wrong_type_arg_symbol,
	       set_elist_4(sc, wrap_string(sc, "(~A~{~^ ~$~}) argument is ~A, but it does not have its own let", 62),
			   caller, args, object_type_name(sc, let)));
    }
  wrong_type_error_nr(sc, caller, arg_num, s7_list_ref(sc, args, arg_num - 1), wrap_string(sc, "a let or an object that has its own let", 39));
}

bool s7_is_immutable(s7_pointer p) {return(is_immutable(p));}

s7_pointer g_is_immutable(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer obj = car(args);
  if (is_symbol(obj))
    {
      s7_pointer slot;
      if (is_keyword(obj)) return(sc->T);
      if (is_pair(cdr(args)))
	{
	  s7_pointer let = cadr(args);
	  if (!is_let(let))
	    {
	      s7_pointer new_let = find_let(sc, let);
	      if ((!is_let(new_let)) || (new_let == sc->rootlet))
		find_let_error_nr(sc, sc->is_immutable_symbol, let, new_let, 2, args);
	      let = new_let;
	    }
	  if (let == sc->rootlet)
	    slot = global_slot(obj);
	  else slot = lookup_slot_from((is_keyword(obj)) ? keyword_symbol(obj) : obj, let);
	}
      else slot = s7_slot(sc, obj);
      if (is_slot(slot)) /* might be #<undefined> */
	return(make_boolean(sc, is_immutable_slot(slot)));
    }
  else
    if ((is_pair(cdr(args))) && (!is_let(cadr(args)))) /* (immutable? 1 2) */
      wrong_type_error_nr(sc, sc->is_immutable_symbol, 2, cadr(args), a_let_string);
  return(make_boolean(sc, (is_immutable(obj)) || (t_immutable_p[type(obj)]) ||
		           ((is_any_vector(obj)) && (vector_length(obj) == 0))));
}

s7_pointer s7_set_immutable(s7_scheme *sc, s7_pointer obj)
{
  if (is_symbol(obj)) /* trying to mimic g_immutable */
    {
      s7_pointer slot;
      if (is_keyword(obj)) return(obj);
      slot = s7_slot(sc, obj);
      if (is_slot(slot))
	set_immutable_slot(slot);
      /* symbol is not set immutable (as below) */
    }
  else set_immutable(obj);
  return(obj);
}

s7_pointer g_immutable(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer obj = car(args);
  if (is_symbol(obj))
    {
      s7_pointer slot;
      if (is_pair(cdr(args)))
	{
	  s7_pointer let = cadr(args);
	  if ((!is_let(let)) || (let == sc->rootlet))
	    {
	      s7_pointer new_let = find_let(sc, let);
	      if ((!is_let(new_let)) || (new_let == sc->rootlet))
		find_let_error_nr(sc, sc->immutable_symbol, let, new_let, 2, args);
	      let = new_let;
	    }
	  slot = symbol_to_local_slot(sc, (is_keyword(obj)) ? keyword_symbol(obj) : obj, let); /* different from immutable? */
	}
      else
	{
	  if (is_keyword(obj)) return(obj);
	  slot = s7_slot(sc, obj);
	}
      if (is_slot(slot))
	set_immutable_slot(slot);
      return(obj);  /* symbol is not set immutable ? */
    }
  if ((is_pair(cdr(args))) && (!is_let(cadr(args)))) /* (immutable! 1 2), but this error could be better (find_let etc) */
    wrong_type_error_nr(sc, sc->immutable_symbol, 2, cadr(args), a_let_string);
  set_immutable(obj);
  return(obj);
}

s7_cell *alloc_pointer(s7_scheme *sc)
{
  if (sc->alloc_pointer_k == ALLOC_POINTER_SIZE)     /* if either no current block or the block is used up, make a new block */
    {
      sc->semipermanent_cells += ALLOC_POINTER_SIZE;
      sc->alloc_pointer_cells = (s7_cell *)Calloc(ALLOC_POINTER_SIZE, sizeof(s7_cell)); /* not Malloc here or below (maybe set full type to 0 if Malloc) */
      add_saved_pointer(sc, sc->alloc_pointer_cells);
      sc->alloc_pointer_k = 0;
    }
  return(&(sc->alloc_pointer_cells[sc->alloc_pointer_k++]));
}

s7_big_cell *alloc_big_pointer(s7_scheme *sc, s7_int loc)
{
  s7_big_pointer p;
  if (sc->alloc_big_pointer_k == ALLOC_BIG_POINTER_SIZE)
    {
      sc->semipermanent_cells += ALLOC_BIG_POINTER_SIZE;
      sc->alloc_big_pointer_cells = (s7_big_cell *)Calloc(ALLOC_BIG_POINTER_SIZE, sizeof(s7_big_cell));
      add_saved_pointer(sc, sc->alloc_big_pointer_cells);
      sc->alloc_big_pointer_k = 0;
    }
  p = (&(sc->alloc_big_pointer_cells[sc->alloc_big_pointer_k++]));
  p->big_hloc = loc;
  /* needed if this new pointer is itself petrified later -- it's not from one of the heap blocks,
   *   but it's in the heap, and we'll need to know where it is in the heap to replace it
   */
  return(p);
}

void add_semipermanent_object(s7_scheme *sc, s7_pointer obj) /* called by remove_from_heap */
{
  gc_obj_t *g = (gc_obj_t *)Malloc(sizeof(gc_obj_t));
  g->p = obj;
  g->nxt = sc->semipermanent_objects;
  sc->semipermanent_objects = g;
}

void add_semipermanent_let_or_slot(s7_scheme *sc, s7_pointer obj)
{
  gc_obj_t *g = (gc_obj_t *)Malloc(sizeof(gc_obj_t));
  g->p = obj;
  g->nxt = sc->semipermanent_lets;
  sc->semipermanent_lets = g;
}
