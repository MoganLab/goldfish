/* s7_gc.h - internal declarations for s7_gc.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_GC_H
#define S7_GC_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
extern void (*mark_function[NUM_TYPES])(s7_pointer p);
void just_mark(s7_pointer p);
void mark_noop(s7_pointer unused_p);

#if S7_DEBUGGING
s7_int gc(s7_scheme *sc, const char *func, int32_t line);
void resize_heap_to_1(s7_scheme *sc, s7_int size, const char *func, int32_t line);
void try_to_call_gc_1(s7_scheme *sc, const char *func, int32_t line);
void check_free_heap_size_1(s7_scheme *sc, s7_int size, const char *func, int32_t line);
s7_int gc_protect_2(s7_scheme *sc, s7_pointer x, int32_t line);
#else
s7_int gc(s7_scheme *sc);
void resize_heap_to(s7_scheme *sc, s7_int size);
void try_to_call_gc(s7_scheme *sc);
void check_free_heap_size(s7_scheme *sc, s7_int size);
#endif

s7_int s7_gc_protect(s7_scheme *sc, s7_pointer x);
void s7_gc_unprotect_at(s7_scheme *sc, s7_int loc);
s7_pointer s7_gc_protected_at(s7_scheme *sc, s7_int loc);
s7_pointer s7_gc_protect_via_location(s7_scheme *sc, s7_pointer x, s7_int loc);
s7_pointer s7_gc_unprotect_via_location(s7_scheme *sc, s7_int loc);
void add_to_gc_list(s7_scheme *sc, gc_list_t *gp, s7_pointer p);
void init_gc_caches(s7_scheme *sc);
void init_mark_functions(void);
void mark_stack_1(s7_pointer stack, s7_int top);
s7_pointer s7_gc_on(s7_scheme *sc, bool on);
void add_gensym(s7_scheme *sc, s7_pointer p);
void free_port_data(s7_scheme *sc, s7_pointer port);
void add_setter(s7_scheme *sc, s7_pointer func, s7_pointer setter);
void mark_vector_possibly_shared(s7_pointer vect);
void mark_int_or_float_vector_possibly_shared(s7_pointer vect);
void mark_output_port(s7_pointer port);



void mark_c_proc_star(s7_pointer proc);

void mark_closure(s7_pointer clo);

void mark_hash_table(s7_pointer table);

void mark_let(s7_pointer let);

void mark_pair(s7_pointer p);

void mark_simple_vector(s7_pointer vec, s7_int len);

void mark_symbol_vector(s7_pointer vec, s7_int len);

void mark_vector_1(s7_pointer vect, s7_int top);

void just_mark_vector(s7_pointer vect, s7_int unused_len);
s7_pointer g_gc(s7_scheme *sc, s7_pointer args);

#define H_gc "(gc (on #t)) runs the garbage collector.  If 'on' (a boolean) is supplied, it turns the GC on or off. \
Evaluation produces a surprising amount of garbage, so don't leave the GC off for very long!"
#define Q_gc s7_make_signature(sc, 2, sc->T, sc->is_boolean_symbol)

#ifdef __cplusplus
}
#endif

#ifndef S7_GC_MARK_INLINE
#define S7_GC_MARK_INLINE
static inline void gc_mark(s7_pointer p) { if (!is_marked(p)) (*mark_function[type_unchecked(p)])(p); }
#endif

#ifndef add_string
#define add_string(sc, p)            add_to_gc_list(sc, sc->strings, p)
#endif
#ifndef s7_integer_clamped_if_gmp
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#endif
#ifndef add_weak_ref
#define add_weak_ref(sc, p)          add_to_gc_list(sc, sc->weak_refs, p)
#endif
#ifndef add_undefined
#define add_undefined(sc, p)         add_to_gc_list(sc, sc->undefineds, p)
#endif
#ifndef add_input_string_port
#define add_input_string_port(sc, p) add_to_gc_list(sc, sc->input_string_ports, p)
#endif
#ifndef add_output_port
#define add_output_port(sc, p)       add_to_gc_list(sc, sc->output_ports, p)
#endif
#ifndef add_input_port
#define add_input_port(sc, p)        add_to_gc_list(sc, sc->input_ports, p)
#endif
#if S7_DEBUGGING
#define gc_protect_1(Sc, X) gc_protect_2(Sc, X, __LINE__)
#else
#define gc_protect_1(Sc, X) s7_gc_protect(Sc, X)
#endif
#ifndef add_weak_hash_iterator
#define add_weak_hash_iterator(sc, p) add_to_gc_list(sc, sc->weak_hash_iterators, p)
#endif
#ifndef add_vector
#define add_vector(sc, p)            add_to_gc_list(sc, sc->vectors, p)
#endif
#ifndef add_multivector
#define add_multivector(sc, p)       add_to_gc_list(sc, sc->multivectors, p)
#endif
#ifndef add_hash_table
#define add_hash_table(sc, p)        add_to_gc_list(sc, sc->hash_tables, p)
#endif
#ifndef add_opt1_func
#define add_opt1_func(sc, p) do {if (!opt1_func_listed(p)) add_to_gc_list(sc, sc->opt1_funcs, p); set_opt1_func_listed(p);} while (0) /* called by set_opt1_lambda_add */
#endif
#if WITH_HISTORY
#define mark_current_code(Sc)          do {int32_t _i_; s7_pointer _p_; for (_p_ = Sc->cur_code, _i_ = 0; _i_ < Sc->history_size; _i_++, _p_ = cdr(_p_)) gc_mark(car(_p_));} while (0)
#else
#define mark_current_code(Sc)          gc_mark(Sc->cur_code)
#endif


/* Functions migrated from src/s7.c */
void add_saved_pointer(s7_scheme *sc, void *p);
void memclr(void *s, size_t n);
void init_block_lists(s7_scheme *sc);
extern inline void liberate(s7_scheme *sc, block_t *blk);
void liberate_block(s7_scheme *sc, block_t *blk);
void fill_block_list(s7_scheme *sc);
extern inline block_t *mallocate_block(s7_scheme *sc);
extern inline char *permalloc(s7_scheme *sc, size_t len);
block_t *inline_mallocate(s7_scheme *sc, s7_int bytes);
block_t *mallocate(s7_scheme *sc, s7_int bytes);
block_t *callocate(s7_scheme *sc, s7_int bytes);
block_t *reallocate(s7_scheme *sc, block_t *old_blk, size_t bytes);

/* Functions migrated from src/s7.c */
s7_pointer s7_f(s7_scheme *sc);
s7_pointer s7_t(s7_scheme *sc);
s7_pointer s7_nil(s7_scheme *sc);
bool s7_is_null(s7_scheme *sc, s7_pointer p);
bool is_null_b_p(s7_pointer p);
s7_pointer s7_undefined(s7_scheme *sc);
s7_pointer s7_unspecified(s7_scheme *sc);
bool s7_is_unspecified(s7_scheme *sc, s7_pointer val);
s7_pointer s7_eof_object(s7_scheme *sc);
bool is_eof_object_b_p(s7_pointer p);
bool not_b_7p(s7_scheme *sc, s7_pointer p);
bool s7_boolean(s7_scheme *sc, s7_pointer obj);
s7_pointer s7_make_boolean(s7_scheme *sc, bool obj);
bool s7_is_boolean(s7_pointer x);
bool is_constant_symbol(s7_scheme *sc, s7_pointer sym) /* inline: 7 in cb, 5 in tgen */;
bool is_constant_b_7p(s7_scheme *sc, s7_pointer p);
s7_pointer is_constant_p_p(s7_scheme *sc, s7_pointer p);
void find_let_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer let, s7_pointer new_let, s7_int arg_num, s7_pointer args);
bool s7_is_immutable(s7_pointer p);
s7_pointer s7_set_immutable(s7_scheme *sc, s7_pointer obj);
s7_cell *alloc_pointer(s7_scheme *sc);
s7_big_cell *alloc_big_pointer(s7_scheme *sc, s7_int loc);
void add_semipermanent_object(s7_scheme *sc, s7_pointer obj) /* called by remove_from_heap */;
void add_semipermanent_let_or_slot(s7_scheme *sc, s7_pointer obj);
s7_pointer g_immutable(s7_scheme *sc, s7_pointer args);
s7_pointer g_is_immutable(s7_scheme *sc, s7_pointer args);
#endif
