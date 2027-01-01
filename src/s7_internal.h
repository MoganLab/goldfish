/* s7_internal.h - internal definitions extracted from s7.c
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#ifndef S7_INTERNAL_H
#define S7_INTERNAL_H

#include <stdbool.h>
#include "s7.h"
#include "s7_internal_helpers.h"
#include "s7.h"
#include "s7_internal_helpers.h"
#include "s7_scheme_format.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_tree.h"
#include "s7_module.h"
#include "s7_dtoa.h"
#include "s7_op_names.h"
#include "s7_ctables.h"
#include "s7_defs.h"
#include "s7_lookup_memo.h"
/* ---------------- extracted for s7_continuation.c ---------------- */

/* basic accessors */

/* type bit manipulation macros */

/* type flags */

/* T_* identity macros (non-debug versions) */

/* begin_temp (macro) */
#if S7_DEBUGGING
#else
#endif

/* c_function_call (macro) */

/* caar (macro) */

/* caddr (macro) */

/* cadr (macro) */

/* call_gc (macro) */
#if S7_DEBUGGING
  #define call_gc(Sc) gc(Sc, __func__, __LINE__)
  s7_int gc(s7_scheme *sc, const char *func, int32_t line);
#else
  #define call_gc(Sc) gc(Sc)
  s7_int gc(s7_scheme *sc);
#endif

/* car (macro) */

/* cddr (macro) */

/* cdddr (macro) */

/* cdr (macro) */

/* clear_match_pair (macro) */

/* closure_arity (macro) */

/* closure_pars (macro) */

/* counter_capture (macro) */

/* counter_list (macro) */

/* counter_result (macro) */

/* counter_set_capture (macro) */

/* counter_set_let (macro) */

/* counter_set_list (macro) */

/* counter_set_result (macro) */

/* counter_set_slots (macro) */

/* counter_slots (macro) */

/* current_input_port (macro) */

/* dynamic_wind_in (macro) */

/* dynamic_wind_out (macro) */

/* dynamic_wind_state (macro) */

/* dynamic_wind_body (macro) */

/* end_temp (macro) */

/* error_nr (decl) */
no_return void error_nr(s7_scheme *sc, s7_pointer type, s7_pointer info);


/* fx_call (macro) */

/* if_method_exists_return_value (macro) */
#define if_method_exists_return_value(Sc, Obj, Method, Args)		\
  {							\
    s7_pointer _Func_;					\
    if ((s7i_has_active_methods(Sc, Obj)) &&				\
	((_Func_ = s7i_find_method_with_let(Sc, Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }

/* inline_make_let_with_slot (decl) */
s7_pointer inline_make_let_with_slot(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol, s7_pointer value);

/* is_any_closure (macro) */

/* is_baffle_let (macro) */

/* is_c_function (macro) */

/* is_closure (macro) */

/* is_counter (macro) */

/* is_immutable (macro) */

/* is_marked (macro) */

/* is_matched_pair (macro) */

/* is_null (macro) */

/* is_pair (macro) */

/* is_list (macro) */

/* is_symbol (macro) */

/* is_t_procedure (macro) */

/* let_baffle_key (macro) */

/* let_outlet (macro) */

/* let_set_baffle_key (macro) */

/* list_1 (macro) */

/* list_1_unchecked (macro) */

/* list_2_unchecked (macro) */

/* lookup_checked (macro) */
#if WITH_GCC
  #if S7_DEBUGGING
  #else
  #endif
#else
#endif

/* lookup (decl) */
s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol);

/* make_let (decl) */
s7_pointer make_let(s7_scheme *sc, s7_pointer old_let);

/* make_closure_unchecked (decl) */
s7_pointer make_closure_unchecked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity);

/* make_simple_vector (decl) */
s7_pointer make_simple_vector(s7_scheme *sc, s7_int len);

/* mallocate_block (decl) */
block_t *mallocate_block(s7_scheme *sc);

/* mark_stack_1 (decl) */
void mark_stack_1(s7_pointer stack, s7_int top);

/* method_or_bust_p (decl) */
s7_pointer method_or_bust_p(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer typ);

/* method_or_bust_lp (decl) -- low-overhead method dispatch variant used by the
 * c-pointer field accessors in s7_c_pointer.c; kept in s7.c because the simpler
 * method_or_bust_p is measurably slower here (see comment at its definition). */
s7_pointer method_or_bust_lp(s7_scheme *sc, s7_pointer obj, s7_pointer method, uint8_t typ);


/* new_cell (macro) */

/* opt2_pair (macro) */

/* pair_set_syntax_op (macro) */

/* stack_end macros */
#define stack_end_code(Sc) Sc->stack_end[0]
#define stack_end_let(Sc)  Sc->stack_end[1]
#define stack_end_args(Sc) Sc->stack_end[2]
#define stack_end_op(Sc)   Sc->stack_end[3]

/* pop_stack (macro) */
#if S7_DEBUGGING
#define pop_stack(Sc) pop_stack_1(Sc, __func__, __LINE__)
#else
#define pop_stack(Sc)       do {Sc->stack_end -= 4; memcpy((void *)Sc, (void *)(Sc->stack_end), 4 * sizeof(s7_pointer));} while (0)
#endif

/* port_write_character (macro) */

/* port_write_string (macro) */

/* push_stack (macro) */
#if S7_DEBUGGING
#define push_stack(Sc, Op, Args, Code)	\
  do {s7_pointer *_end_; _end_ = Sc->stack_end; push_stack_1(Sc, Op, Args, Code, _end_, __func__, __LINE__);} while (0)
#else
#define push_stack(Sc, Op, Args, Code) \
  do { \
      stack_end_code(Sc) = Code; \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif

/* push_stack_no_let_no_code (macro) */
#if S7_DEBUGGING
#define push_stack_no_let_no_code(Sc, Op, Args) push_stack(Sc, Op, Args, Sc->unused)
#else
#define push_stack_no_let_no_code(Sc, Op, Args) \
  do { \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif

/* push_stack_op_let (macro) */
#if S7_DEBUGGING
#define push_stack_op_let(Sc, Op)               push_stack(Sc, Op, Sc->unused, Sc->unused)
#else
#define push_stack_op_let(Sc, Op) \
  do { \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif

/* resize_heap (macro) */
#define resize_heap(Sc) resize_heap_to(Sc, 0)

/* set_baffle_let (macro) */

/* set_cdr (macro) */

/* set_curlet (macro) */

/* set_current_input_port (macro) */

/* set_current_output_port (macro) */

/* set_elist_1 (decl) */
s7_pointer set_elist_1(s7_scheme *sc, s7_pointer x1);


/* set_elist_2 (decl) */
s7_pointer s7i_set_elist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);

/* set_full_type (macro) */
#if S7_DEBUGGING
#else
#endif

/* set_immutable_pair (macro) */

/* set_mark (macro) */

/* set_match_pair (macro) */

/* set_plist_1 (decl) */
	  s7_pointer set_plist_1(s7_scheme *sc, s7_pointer x1);


/* set_stack_op (macro) */
#define set_stack_op(Stack, Loc, Op) stack_element(Stack, Loc) = (s7_pointer)(opcode_t)(Op)

/* stack_args (macro) */
#define stack_args(Stack, Loc)       stack_element(Stack, Loc - 1)

/* stack_clear_flags (macro) */

/* stack_code (macro) */
#define stack_code(Stack, Loc)       stack_element(Stack, Loc - 3)

/* stack_elements (macro) */

/* stack_has_counters (macro) */

/* stack_has_pairs (macro) */

/* stack_let (macro) */
#define stack_let(Stack, Loc)        stack_element(Stack, Loc - 2)

/* stack_op (macro) */
#define stack_op(Stack, Loc)         ((opcode_t)T_Op(stack_element(Stack, Loc)))

/* stack_set_has_counters (macro) */

/* stack_set_has_pairs (macro) */

/* stack_top (macro) */

/* temp_stack_top (macro) */

/* type_unchecked (macro) */

/* type (macro) */

/* vector_elements (macro) */

/* vector_length (macro) */

/* missing macros for s7_continuation.c */
/* resize_heap_to (macro) */
#if S7_DEBUGGING
#define resize_heap_to(Sc, Size) resize_heap_to_1(Sc, Size, __func__, __LINE__)
#else
void resize_heap_to(s7_scheme *sc, s7_int size);
#endif

/* wrap_string (decl) */
s7_pointer wrap_string(s7_scheme *sc, const char *str, s7_int len);

/* add_to_gc_list (decl) */
void add_to_gc_list(s7_scheme *sc, gc_list_t *gp, s7_pointer p);

/* b_simple_setter (decl) */
s7_pointer b_simple_setter(s7_scheme *sc, int32_t typer, s7_pointer args);

/* cons_unchecked (decl) */
s7_pointer cons_unchecked(s7_scheme *sc, s7_pointer a, s7_pointer b);

/* liberate_block (decl) */
void liberate_block(s7_scheme *sc, block_t *blk);

/* sole_arg_wrong_type_error_nr (decl) */
void sole_arg_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ);

/* starlet_set_1 (decl) */
s7_pointer starlet_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val);

/* symbol_to_port (decl) */
void symbol_to_port(s7_scheme *sc, s7_pointer obj, s7_pointer port, use_write_t use_write, shared_info_t *unused_ci);

/* syntax_error_nr (decl) */
void syntax_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer obj);

/* begin_temp_1 (decl) */
void begin_temp_1(s7_scheme *sc, s7_pointer p, s7_pointer val, const char *func, int line);

/* set_type_1 (decl) */
void set_type_1(s7_pointer p, s7_uint typ, const char *func, int32_t line);

/* resize_heap_to_1 (decl) */
void resize_heap_to_1(s7_scheme *sc, s7_int size, const char *func, int line);

/* try_to_call_gc (macro/decl) */
#if S7_DEBUGGING
void try_to_call_gc_1(s7_scheme *sc, const char *func, int32_t line);
#define try_to_call_gc(Sc) try_to_call_gc_1(Sc, __func__, __LINE__)
#else
void try_to_call_gc(s7_scheme *sc);
#endif

/* splice_in_values (decl) */
s7_pointer splice_in_values(s7_scheme *sc, s7_pointer args);

/* let_temp_done (decl) */
void let_temp_done(s7_scheme *sc, s7_pointer args, s7_pointer let);

/* let_temp_unwind (decl) */
void let_temp_unwind(s7_scheme *sc, s7_pointer slot, s7_pointer new_value);

/* dynamic_unwind (decl) */
s7_pointer dynamic_unwind(s7_scheme *sc, s7_pointer func, s7_pointer args);

/* pop_input_port (decl) */
void pop_input_port(s7_scheme *sc);

/* unbound_variable (decl) */
s7_pointer unbound_variable(s7_scheme *sc, s7_pointer sym);

/* set_elist_2 (decl) */
s7_pointer set_elist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);

/* pop_stack_1 (decl) */
void pop_stack_1(s7_scheme *sc, const char *func, int32_t line);

/* push_stack_1 (decl) */
void push_stack_1(s7_scheme *sc, opcode_t op, s7_pointer args, s7_pointer code, s7_pointer *end, const char *func, int32_t line);

/* lookup_1 (decl) */
s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol);

/* type predicates tables (decls) */
extern bool t_procedure_p[NUM_TYPES];
extern bool t_structure_p[NUM_TYPES];
extern bool t_sequence_p[NUM_TYPES];
extern bool t_vector_p[NUM_TYPES];

void memclr(void *s, size_t n);

/* function decls for s7_scheme_write.c (object->port), definitions live in s7.c */
void liberate(s7_scheme *sc, block_t *blk);
char *pos_int_to_str(s7_scheme *sc, s7_int num, s7_int *len, char endc);
char *pos_int_to_str_direct(s7_scheme *sc, s7_int num);
char *pos_int_to_str_direct_1(s7_scheme *sc, s7_int num);
void print_debugging_state(s7_scheme *sc, s7_pointer obj, s7_pointer port);
s7_pointer wrap_real(s7_scheme *sc, s7_double x);
s7_pointer set_dlist_1(s7_scheme *sc, s7_pointer x1);
const char *type_name(s7_scheme *sc, s7_pointer arg, article_t article);
bool tree_is_cyclic(s7_scheme *sc, s7_pointer tree);
const char *integer_to_string(s7_scheme *sc, s7_int num, s7_int *nlen);
const char *integer_to_string_no_length(s7_scheme *sc, s7_int num);
char *floatify(char *str, s7_int *nlen);
void insert_spaces(s7_scheme *sc, const char *src, s7_int width, s7_int len);
char *number_to_string_base_10(s7_scheme *sc, s7_pointer obj, s7_int width, s7_int precision, char float_choice, s7_int *nlen, use_write_t choice);
void resize_port_data(s7_scheme *sc, s7_pointer port, s7_int new_size);
void string_write_string_resized(s7_scheme *sc, const char *str, s7_int len, s7_pointer port);
void port_write_unicode_char(s7_scheme *sc, uint32_t c, s7_pointer port);
s7_pointer hash_table_iterate(s7_scheme *sc, s7_pointer iterator);
void port_write_vector_typer(s7_scheme *sc, s7_pointer vect, s7_pointer port);
const char *hash_table_checker_name(s7_scheme *sc, s7_pointer table);

/* more decls for the object->port printer */
extern const char dignum[];
extern s7_pointer *chars;
extern bool t_number_p[NUM_TYPES];
block_t *callocate(s7_scheme *sc, s7_int bytes);
s7_pointer pair_append(s7_scheme *sc, s7_pointer a, s7_pointer b);
#if !DISABLE_DEPRECATED
#endif
#if S7_DEBUGGING
#else
#endif
extern bool t_any_closure_p[NUM_TYPES];
extern s7_pointer a_procedure_string;
extern s7_pointer a_thunk_string;

/* opcodes for s7_continuation.c */


/* ---- macros copied from s7.c for s7_scheme_let.c (keep in sync!) ---- */
#if S7_DEBUGGING
#define gc_protect_1(Sc, X) gc_protect_2(Sc, X, __LINE__)
#else
#define gc_protect_1(Sc, X) s7_gc_protect(Sc, X)
#endif
#define gc_protect_via_stack(Sc, Obj) push_stack_no_code(Sc, OP_GC_PROTECT, Obj)
#define if_let_method_exists_return_value(Sc, Let, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Let(Let))) &&				\
	((_Func_ = find_method(Sc, Let, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }
#define is_lambda(Sc, Sym)             (((Sym) == (Sc)->lambda_symbol) && (is_global(Sym)))


#define declare_jump_info() bool old_longjmp; setjmp_loc_t old_jump_loc; jump_loc_t jump_loc; Jmp_Buf *old_goto_start; Jmp_Buf new_goto_start

#define store_jump_info(Sc)			\
  do {						\
      old_longjmp = Sc->longjmp_ok;		\
      old_jump_loc = Sc->setjmp_loc;		\
      old_goto_start = Sc->goto_start;		\
  } while (0)

#define restore_jump_info(Sc)			\
  do {						\
    Sc->longjmp_ok = old_longjmp;		\
    Sc->setjmp_loc = old_jump_loc;		\
    Sc->goto_start = old_goto_start;		\
    if ((jump_loc == error_jump) &&		\
	(Sc->longjmp_ok))			\
      LongJmp(*(Sc->goto_start), error_jump);	\
  } while (0)

#define set_jump_info(Sc, Tag)			\
  do {						\
    Sc->longjmp_ok = true;			\
    Sc->setjmp_loc = Tag;			\
    jump_loc = (jump_loc_t)SetJmp(new_goto_start, 1);	\
    Sc->goto_start = &new_goto_start;		\
  } while (0)

#define push_stack_direct(Sc, Op) \
  do { \
      Sc->cur_op = Op; \
      memcpy((void *)(Sc->stack_end), (void *)Sc, 4 * sizeof(s7_pointer)); \
      Sc->stack_end += 4; \
  } while (0)
#if S7_DEBUGGING
#else
#endif
#if S7_DEBUGGING
#else
#endif
#if S7_DEBUGGING
#else
#endif
/* make_integer/make_real fast paths depend on s7.c's static small_ints array;
 * s7_scheme_let.c defines them as s7_make_integer/s7_make_real wrappers. */
#if S7_DEBUGGING
#define push_stack_no_let(Sc, Op, Args, Code)   push_stack(Sc, Op, Args, Code)
#else
#define push_stack_no_let(Sc, Op, Args, Code) \
  do { \
      stack_end_code(Sc) = Code; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif
#if S7_DEBUGGING
#define push_stack_no_code(Sc, Op, Args)        push_stack(Sc, Op, Args, Sc->unused)
#else
#define push_stack_no_code(Sc, Op, Args) \
  do { \
      stack_end_let(Sc) = Sc->curlet; \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#endif
#if S7_DEBUGGING
#else
#endif
#if REPORT_ROOTLET_REDEF
#else
#endif
#if !S7_DEBUGGING
#else
#endif
#if !S7_DEBUGGING
#else
#endif
#if S7_DEBUGGING
#else
#endif
#if S7_DEBUGGING
#define unstack_gc_protect(Sc) unstack_with(Sc, OP_GC_PROTECT)
#else
#define unstack_gc_protect(Sc) Sc->stack_end -= 4
#endif
#if S7_DEBUGGING
#define unstack_with(Sc, Op) unstack_1(Sc, Op, __func__, __LINE__)
#else
#define unstack_with(Sc, op) Sc->stack_end -= 4
#endif
#if S7_DEBUGGING
#else
#endif





/* ---- extern globals from s7.c for s7_scheme_let.c ---- */
extern bool t_any_macro_p[NUM_TYPES], t_any_closure_p[NUM_TYPES], t_has_closure_let[NUM_TYPES], t_applicable_p[NUM_TYPES];
extern s7_pointer nil_string;

/* sl_no_field and friends (starlet field ids), copied from s7.c */

/* ---- function declarations (defined in s7.c) for s7_scheme_let.c ---- */
s7_pointer add_slot_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_checked_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_checked_with_id(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
void add_slot_unchecked(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value, s7_uint id);
s7_pointer call_setter(s7_scheme *sc, s7_pointer slot, s7_pointer old_value);
s7_pointer checked_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value);
bool direct_memq(const s7_pointer symbol, s7_pointer symbols);
s7_pointer find_let(s7_scheme *sc, s7_pointer obj);
no_return void find_let_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer let, s7_pointer new_let, s7_int arg_num, s7_pointer args);
no_return void starlet_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ);
s7_pointer find_method(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
bool is_constant_symbol(s7_scheme *sc, s7_pointer sym);
bool is_eq_initial_value(s7_pointer symbol, s7_pointer other);
bool is_proper_quote(s7_scheme *sc, s7_pointer p);
s7_pointer make_ratio_with_div_check(s7_scheme *sc, s7_pointer caller, s7_int a, s7_int b);
s7_pointer make_simpler_ratio_or_integer(s7_scheme *sc, s7_int num, s7_int den);
s7_pointer make_string_with_length(s7_scheme *sc, const char *str, s7_int len);
s7_pointer make_symbol(s7_scheme *sc, const char *name, s7_int len);
s7_pointer method_or_bust(s7_scheme *sc, s7_pointer obj, s7_pointer method, s7_pointer args, s7_pointer typ, int32_t position);
s7_pointer object_type_name(s7_scheme *sc, s7_pointer obj);
int32_t position_of(const s7_pointer p, s7_pointer args);
s7_pointer proper_list_reverse_in_place(s7_scheme *sc, s7_pointer list);
s7_pointer set_elist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_elist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
s7_pointer set_elist_5(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5);
s7_pointer set_elist_6(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4, s7_pointer x5, s7_pointer x6);
s7_pointer set_mlist_1(s7_scheme *sc, s7_pointer x1);
s7_pointer set_mlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer set_plist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer set_plist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_qlist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer set_qlist_3(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3);
s7_pointer set_ulist_1(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
void slot_set_setter(s7_pointer slot, s7_pointer val);
s7_pointer starlet(s7_scheme *sc, s7_int choice);
s7_pointer starlet_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val);
s7_pointer symbol_to_local_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer let);
s7_pointer copy_any_list(s7_scheme *sc, s7_pointer a);
s7_pointer g_procedure_source(s7_scheme *sc, s7_pointer args);
#if WITH_HISTORY
s7_pointer sanitize_history(s7_scheme *sc, s7_pointer code);
#endif

s7_int heap_location(s7_scheme *sc, s7_pointer p);
extern const char *s7_type_names[];
#if S7_DEBUGGING
extern s7_scheme *cur_sc;
#endif

#if S7_DEBUGGING
void check_let_set_slots(s7_scheme *sc, s7_pointer let, s7_pointer slot, const char *func, int32_t line);
void set_opt2_1(s7_scheme *sc, s7_pointer p, s7_pointer x, s7_uint role, const char *func, int32_t line);
void set_opt3_1(s7_pointer p, s7_pointer x, s7_uint role);
s7_int gc_protect_2(s7_scheme *sc, s7_pointer x, int32_t line);
void unstack_1(s7_scheme *sc, opcode_t op, const char *func, int32_t line);
#endif

/* more decls for s7_scheme_let.c */
#if S7_DEBUGGING
void symbol_set_id(s7_pointer sym, s7_int id);
#else
#define symbol_set_id(p, X)            (T_Sym(p))->object.sym.id = X
#endif
void slot_set_value_with_hook_1(s7_scheme *sc, s7_pointer slot, s7_pointer value);
s7_pointer find_and_apply_method(s7_scheme *sc, s7_pointer obj, s7_pointer sym, s7_pointer args);
extern s7_pointer a_list_string;
no_return void wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_int arg_num, s7_pointer arg, s7_pointer typ);
void immutable_object_error_nr(s7_scheme *sc, s7_pointer info);

/* macros mirrored from s7.c for split-out modules */
#define Calloc(N, Size)    calloc(N, Size)
#define Malloc(Size)       malloc(Size)
#define NO_SYMBOLS false
#define Realloc(Ptr, Size) realloc(Ptr, Size)
#define TREE_NOT_CYCLIC                0
#define TREE_CYCLIC                    1
#define TREE_HAS_PAIRS                 2
#define WITHOUT_OVERFLOW_ERROR false
#if S7_DEBUGGING
void *Malloc(size_t bytes);
void *Calloc(size_t nmemb, size_t size);
void *Realloc(void *ptr, size_t size);
#else
#define Calloc(N, Size)    calloc(N, Size)
#define Malloc(Size)       malloc(Size)
#define Realloc(Ptr, Size) realloc(Ptr, Size)
#endif
#define check_stack_size(Sc) do {if (Sc->stack_end >= Sc->stack_resize_trigger) resize_stack(Sc);} while (0)
#define gc_protected_at(Sc, Loc) vector_element(Sc->protected_objects, Loc)
#if S7_DEBUGGING
  #define resize_stack(Sc) resize_stack_1(Sc, __func__, __LINE__)
  void resize_stack_1(s7_scheme *sc, const char *func, int line);
#else
  void resize_stack(s7_scheme *sc);
#endif


/* typed optimizer function registration (s7_optimizer.c) */
void s7_set_d_7p_function(s7_scheme *sc, s7_pointer f, s7_d_7p_t df);
s7_d_7p_t s7_d_7p_function(s7_pointer f);
void s7_set_d_7pii_function(s7_scheme *sc, s7_pointer f, s7_d_7pii_t df);
s7_d_7pii_t s7_d_7pii_function(s7_pointer f);
void s7_set_d_7dd_function(s7_scheme *sc, s7_pointer f, s7_d_7dd_t df);
s7_d_7dd_t s7_d_7dd_function(s7_pointer f);
void s7_set_i_7i_function(s7_scheme *sc, s7_pointer f, s7_i_7i_t df);
s7_i_7i_t s7_i_7i_function(s7_pointer f);
void s7_set_i_7ii_function(s7_scheme *sc, s7_pointer f, s7_i_7ii_t df);
s7_i_7ii_t s7_i_7ii_function(s7_pointer f);
void s7_set_i_iii_function(s7_scheme *sc, s7_pointer f, s7_i_iii_t df);
s7_i_iii_t s7_i_iii_function(s7_pointer f);
void s7_set_p_pi_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df);
s7_p_pi_t s7_p_pi_function(s7_pointer f);
void s7_set_p_ppi_function(s7_scheme *sc, s7_pointer f, s7_p_ppi_t df);
s7_p_ppi_t s7_p_ppi_function(s7_pointer f);
void s7_set_i_7pi_function(s7_scheme *sc, s7_pointer f, s7_i_7pi_t df);
s7_i_7pi_t s7_i_7pi_function(s7_pointer f);
void s7_set_i_7pii_function(s7_scheme *sc, s7_pointer f, s7_i_7pii_t df);
s7_i_7pii_t s7_i_7pii_function(s7_pointer f);
void s7_set_i_7piii_function(s7_scheme *sc, s7_pointer f, s7_i_7piii_t df);
s7_i_7piii_t s7_i_7piii_function(s7_pointer f);
void s7_set_b_d_function(s7_scheme *sc, s7_pointer f, s7_b_d_t df);
s7_b_d_t s7_b_d_function(s7_pointer f);
void s7_set_b_i_function(s7_scheme *sc, s7_pointer f, s7_b_i_t df);
s7_b_i_t s7_b_i_function(s7_pointer f);
void s7_set_b_7p_function(s7_scheme *sc, s7_pointer f, s7_b_7p_t df);
s7_b_7p_t s7_b_7p_function(s7_pointer f);
void s7_set_b_pp_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df);
s7_b_pp_t s7_b_pp_function(s7_pointer f);
void s7_set_b_7pp_function(s7_scheme *sc, s7_pointer f, s7_b_7pp_t df);
s7_b_7pp_t s7_b_7pp_function(s7_pointer f);
void s7_set_d_7d_function(s7_scheme *sc, s7_pointer f, s7_d_7d_t df);
s7_d_7d_t s7_d_7d_function(s7_pointer f);
void s7_set_b_pi_function(s7_scheme *sc, s7_pointer f, s7_b_pi_t df);
s7_b_pi_t s7_b_pi_function(s7_pointer f);
void s7_set_b_ii_function(s7_scheme *sc, s7_pointer f, s7_b_ii_t df);
s7_b_ii_t s7_b_ii_function(s7_pointer f);
void s7_set_b_7ii_function(s7_scheme *sc, s7_pointer f, s7_b_7ii_t df);
s7_b_7ii_t s7_b_7ii_function(s7_pointer f);
void s7_set_b_dd_function(s7_scheme *sc, s7_pointer f, s7_b_dd_t df);
s7_b_dd_t s7_b_dd_function(s7_pointer f);
void s7_set_p_function(s7_scheme *sc, s7_pointer f, s7_p_t df);
s7_p_t s7_p_function(s7_pointer f);
void s7_set_p_pip_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df);
s7_p_pip_t s7_p_pip_function(s7_pointer f);
void s7_set_p_pii_function(s7_scheme *sc, s7_pointer f, s7_p_pii_t df);
s7_p_pii_t s7_p_pii_function(s7_pointer f);
void s7_set_p_piip_function(s7_scheme *sc, s7_pointer f, s7_p_piip_t df);
s7_p_piip_t s7_p_piip_function(s7_pointer f);
void s7_set_p_pi_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df);
s7_p_pi_t s7_p_pi_unchecked_function(s7_pointer f);
void s7_set_p_pip_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df);
s7_p_pip_t s7_p_pip_unchecked_function(s7_pointer f);
void s7_set_b_pp_unchecked_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df);
s7_b_pp_t s7_b_pp_unchecked_function(s7_pointer f);
void s7_set_p_i_function(s7_scheme *sc, s7_pointer f, s7_p_i_t df);
s7_p_i_t s7_p_i_function(s7_pointer f);
void s7_set_p_ii_function(s7_scheme *sc, s7_pointer f, s7_p_ii_t df);
s7_p_ii_t s7_p_ii_function(s7_pointer f);
void s7_set_d_7piid_function(s7_scheme *sc, s7_pointer f, s7_d_7piid_t df);
s7_d_7piid_t s7_d_7piid_function(s7_pointer f);
void s7_set_p_dd_function(s7_scheme *sc, s7_pointer f, s7_p_dd_t df);
s7_p_dd_t s7_p_dd_function(s7_pointer f);

s7_pointer s7i_nil_string(void);
s7_pointer g_is_iterator(s7_scheme *sc, s7_pointer args);
s7_pointer c_complex_to_s7(s7_scheme *sc, s7_complex z);
s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
s7_pointer funclet_entry(s7_scheme *sc, s7_pointer x, s7_pointer sym);
int32_t closure_length(s7_scheme *sc, s7_pointer clo);
#endif /* S7_INTERNAL_H */

extern s7_pointer sc, is;

s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
block_t *reallocate(s7_scheme *sc, block_t *old_blk, size_t bytes);
char *permalloc(s7_scheme *sc, size_t len);
s7_cell *alloc_pointer(s7_scheme *sc);
s7_pointer block_to_string(s7_scheme *sc, block_t *block, s7_int len);
s7_pointer inline_make_let(s7_scheme *sc, s7_pointer old_let);


/* string core cross-TU globals and helpers */
extern s7_pointer too_many_arguments_string, a_boolean_string, a_let_string, a_non_constant_symbol_string,
  a_procedure_or_a_macro_string, a_symbol_string, immutable_error_string;

/* sl_no_field and friends (starlet field ids), copied from s7.c */

/* ---- function declarations (defined in s7.c) for s7_scheme_let.c ---- */
s7_pointer add_slot_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_checked_at_end(s7_scheme *sc, s7_uint id, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
extern uint8_t uppers[256];
#if !HAVE_COMPLEX_NUMBERS
extern s7_pointer no_complex_numbers_string;
#endif

extern s7_pointer too_many_arguments_string, not_enough_arguments_string, cant_bind_immutable_string, a_boolean_string, a_byte_vector_string, a_format_port_string, a_let_string, a_list_string, a_non_constant_symbol_string, a_non_negative_integer_string, a_normal_procedure_string, a_normal_real_string, a_number_string, a_procedure_string, a_procedure_or_a_macro_string, a_proper_list_string, a_random_state_object_string, a_rational_string, a_sequence_string, a_symbol_string, a_thunk_string, a_valid_radix_string, an_association_list_string, an_eq_func_string, an_input_file_port_string, an_input_port_string, an_input_string_port_string, an_open_input_port_string, an_open_output_port_string, an_output_port_or_f_string, an_output_file_port_string, an_output_port_string, an_output_string_port_string, an_unsigned_byte_string, caaar_a_list_string, caadr_a_list_string, caar_a_list_string, cadar_a_list_string, caddr_a_list_string, cadr_a_list_string, car_a_list_string, cdaar_a_list_string, cdadr_a_list_string, cdar_a_list_string, cddar_a_list_string, cdddr_a_list_string, cddr_a_list_string, cdr_a_list_string, immutable_error_string, it_is_infinite_string, it_is_nan_string, it_is_negative_string, it_is_too_large_string, it_is_too_small_string, parameter_set_twice_string, result_is_too_large_string, something_applicable_string, too_many_indices_string, intermediate_too_large_string;
extern s7_pointer nil_string, format_string_1, format_string_2, format_string_3, format_string_4, keyword_value_missing_string;
