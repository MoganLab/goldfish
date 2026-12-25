/* s7_optimizer.c - optimizer implementations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#include "s7_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_let.h"
#include "s7_scheme_char.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_format.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_bitwise.h"
#include "library_liii_random.h"
#include "s7_optimizer.h"
#include "s7_optimizer_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>

#ifndef ALLOC_FUNCTION_SIZE
#define ALLOC_FUNCTION_SIZE 256
#endif
#ifndef c_function_opt_data
#define c_function_opt_data(f) (c_function_data(f)->opt_data)
#endif
#ifndef OPT_PRINT
#define OPT_PRINT 0
#endif

/* macros mirrored from s7.c */
#define q_call(o) o->v[0]
#define q_arg1(o)      o->v[1]
#define q_arg2(o)      o->v[2]
#define q_arg3(o)      o->v[12]
#define q_arg4(o)      o->v[13]
#define q_arg5(o)      o->v[14]
#define q_func(o)      o->v[3]
#define q_func1(o)     o->v[5]
#define q_func1_arg(o) o->v[4]
#define q_func2(o)     o->v[11]
#define q_func2_arg(o) o->v[10]
#define q_func3(o)     o->v[9]
#define q_func3_arg(o) o->v[8]
#define q_func4(o)     o->v[7]
#define q_func4_arg(o) o->v[6]

#define S7_INT_BITS 63
#define add_slot(Sc, Let, Symbol, Value) add_slot_unchecked(Sc, Let, Symbol, Value, let_id(Let))
#define let_id(p)                      (T_Let(p))->object.let.id
  #define T_Let(P)  P
#define begin_small_symbol_set(Sc) clear_small_symbol_set(Sc)
#define clear_small_symbol_set(Sc)
#define byte_vector_length(p)          (T_BVc(p))->object.vector.length
  #define T_BVc(P)  P
#define c_function_chooser(f)          c_function_data(f)->chooser
#define c_function_data(f)             (T_Fnc(f))->object.fnc.c_proc               /* not T_CFn -- this also applies to T_C_MACROs */
  #define T_Fnc(P)  P
  #define T_CFn(P)  P
#define c_function_signature(f)        T_Prf(c_function_data(f)->signature)        /* pair or #f */
  #define T_Prf(P)  P
#define c_function_symbol(f)           T_Sym(c_function_data(f)->sam.c_sym)        /* f is c_function or c_macro, but not c_function* -- doesn't fit current checks */
  #define T_Sym(P)  P
#define c_object_getf(Sc, p)           c_object_info(Sc, p)->getter
#define c_object_info(Sc, p)           Sc->c_object_types[c_object_type(T_Obj(p))]
#define c_object_type(p)               (T_Obj(p))->object.c_obj.type
  #define T_Obj(P)  P
  #define type(p)                      ((p)->tf.type_field)
#define c_object_setf(Sc, p)           c_object_info(Sc, p)->setter
#define caaadr(p)                      car(car(car(cdr(p))))
#define car(p)                         (T_Pair(p))->object.cons.car
  #define T_Pair(P) P
  #define cons(Sc, A, B)               s7_cons(Sc, A, B)
#define cdr(p)                         (T_Pair(p))->object.cons.cdr
#define caaddr(p)                      car(car(cdr(cdr(p))))
#define caddar(p)                      car(cdr(cdr(car(p))))
#define cdaadr(p)                      cdr(car(car(cdr(p))))
#define cdadr(p)                       cdr(car(cdr(p)))
#define cddadr(p)                      cdr(cdr(car(cdr(p))))
#define cddar(p)                       cdr(cdr(car(p)))
#define cddddr(p)                      cdr(cdr(cdr(cdr(p))))
#define clear_mutable_integer(p)       clear_mid_type_bit(T_Int(p), T_MID_MUTABLE)
#define clear_mid_type_bit(p, b)       (p)->tf.bits.mid_bits &= (~(b))
  #define T_Int(P)  P
#define T_MID_MUTABLE                  (1 << 10)
#define clear_mutable_number(p)        clear_mid_type_bit(T_Num(p), T_MID_MUTABLE)
  #define T_Num(P)  P
#define clear_safe_list_in_use(Sc, p)  do {clear_low_type_bit(T_Pair(p), T_SAFE_LIST_IN_USE); Sc->current_safe_list = 0;} while (0)
#define clear_low_type_bit(p, b)       low_type_bits(p) &= (~(b))
#define low_type_bits(p) ((p)->tf.bits.low_bits)
#define T_SAFE_LIST_IN_USE             T_SIMPLE_ARG_DEFAULTS  /* only on sc->safe_lists */
#define T_SIMPLE_ARG_DEFAULTS          (1 << (8 + 2))
#define clear_syntactic(p)             clear_low_type_bit(T_Pair(p), T_SYNTACTIC)
#define T_SYNTACTIC                    (1 << (8 + 1))
#define denominator(p)                 (T_Frc(p))->object.number.fraction_value.denominator
  #define T_Frc(P)  P
#define end_small_symbol_set(Sc)
#define float_vector(p, i)             ((T_Fvc(p))->object.vector.elements.floats[i])
  #define T_Fvc(P)  P
#define fn_proc(f)                     ((s7_function)(opt2(f, OPT2_FN)))
#define opt2(p, Role)                  opt2_1(sc, T_Pair(p), Role, __func__, __LINE__)
#define OPT2_FN                        (1 << 19)  /* fn (s7_function) func (sc, arglist) */
#define gc_protect_2_via_stack_no_let(Sc, X, Y) do {push_stack_no_let_no_code(Sc, OP_GC_PROTECT, X); set_gc_protected2(Sc, Y);} while (0)
#define push_stack_no_let_no_code(Sc, Op, Args) \
  do { \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#define stack_end_args(Sc) Sc->stack_end[2]
#define stack_end_op(Sc)   Sc->stack_end[3]
#define gc_protect_via_stack_no_let(Sc, Obj) push_stack_no_let_no_code(Sc, OP_GC_PROTECT, Obj)
#define has_fx(p)                      has_high_type_bit(T_Pair(p), T_HAS_FX)
#define has_high_type_bit(p, b)        (((p)->tf.bits.high_bits & (b)) != 0)
#define T_HAS_FX                       T_DEFINER
#define T_DEFINER                      (1 << 2)
#define has_loop_end(p)                has_mid_type_bit(T_Slt(p), T_HAS_LOOP_END)
#define has_mid_type_bit(p, b)         (((p)->tf.bits.mid_bits & (b)) != 0)
  #define T_Slt(P)  P
#define T_HAS_LOOP_END                 T_MID_MUTABLE
#define has_low_count(p)               has_mid_type_bit(T_Pair(p), T_LOW_COUNT)
#define T_LOW_COUNT                    (1 << (16 + 4))
#define has_stepper(p)                 has_mid_type_bit(T_Slt(p), T_HAS_STEPPER)
#define T_HAS_STEPPER                  T_MID_UNSAFE
#define T_MID_UNSAFE                   (1 << 7)
#define in_heap(p)                     (((T_Pos(p))->tf.bits.high_bits & T_SHORT_UNHEAP) == 0) /* can be slot, make_starlet let_set_slot */
  #define T_Pos(P)  P
#define T_SHORT_UNHEAP                 (1 << 14)
#define is_all_float(p)                has_mid_type_bit(T_Sym(p), T_ALL_FLOAT)
#define T_ALL_FLOAT                    T_MID_SAFE_STEPPER
#define T_MID_SAFE_STEPPER             (1 << 11)
#define is_all_integer(p)              has_mid_type_bit(T_Sym(p), T_ALL_INTEGER)
#define T_ALL_INTEGER                  T_MID_CHECKED
#define T_MID_CHECKED                  (1 << 6)
#define is_bool_function(p)            has_mid_type_bit(T_Prc(p), T_BOOL_FUNCTION)
  #define T_Prc(P)  P
#define T_BOOL_FUNCTION                T_MID_ITER_OK
#define T_MID_ITER_OK                  (1 << 15)
#define is_character(p)                (type(p) == T_CHARACTER)
#define is_immutable_symbol(p)         has_mid_type_bit(T_Sym(p), T_MID_IMMUTABLE)
#define T_MID_IMMUTABLE                (1 << 8)
#define is_mutable_integer(p)          has_mid_type_bit(T_Int(p), T_MID_MUTABLE)
#define is_mutable_number(p)           has_mid_type_bit(T_Num(p), T_MID_MUTABLE)
#define is_mutable_sequence(P)         (((t_sequence_p[type(P)]) || (has_methods(P))) && (!is_immutable(P)))
#define has_methods(p)                 has_mid_type_bit(T_Exs(p), T_MID_HAS_METHODS) /* display slot hits T_Ext here */
  #define T_Exs(P)  P
#define T_MID_HAS_METHODS              (1 << 14)
#define display(Obj) string_value(s7_object_to_string(sc, Obj, false))
#define string_value(p)                (T_Str(p))->object.string.svalue
  #define T_Str(P)  P
  #define T_Ext(P)  P
#define is_immutable(p)                has_mid_type_bit(T_Exs(p), T_MID_IMMUTABLE)
#define is_optimized(p)                (low_type_bits(T_Ext(p)) == (uint16_t)(T_PAIR | T_OPTIMIZED))
#define T_OPTIMIZED                    (1 << (8 + 3))
#define is_safe_procedure(p)           has_mid_type_bit(T_App(p), T_MID_SAFE_PROCEDURE)
  #define T_App(P)  P
#define T_MID_SAFE_PROCEDURE           (1 << 5)
#define is_safe_setter(p)              has_high_type_bit(T_Sym(p), T_SAFE_SETTER)
#define T_SAFE_SETTER                  T_SIMPLE_ELEMENTS
#define T_SIMPLE_ELEMENTS              (1 << 8)
#define is_safety_checked(p)           has_high_type_bit(T_Pair(p), T_SAFETY_CHECKED)
#define T_SAFETY_CHECKED               (1 << 12)
#define is_setter(p)                   ((has_high_type_bit(p, T_SETTER)) && (!is_pair(p)))
#define T_SETTER                       T_SAFETY_CHECKED
#define is_pair(p)                     (type(p) == T_PAIR)
#define is_simple(P)                   t_simple_p[type(P)]      /* eq? */
#define is_simple_sequence(P)          (t_sequence_p[type(P)])
#define is_small_real(P)               t_small_real_p[type(P)]
#define is_syntactic_pair(p)           has_low_type_bit(T_Pair(p), T_SYNTACTIC)
#define has_low_type_bit(p, b)         ((low_type_bits(p) & (b)) != 0)
#define is_t_ratio(p)                  (type(p) == T_RATIO)
#define is_typed_t_vector(p)           ((is_t_vector(p)) && (is_typed_vector(p)))
#define is_t_vector(p)                 (type(p) == T_VECTOR)
#define is_typed_vector(p)             has_high_type_bit(T_Nvc(p), T_TYPED_VECTOR)
  #define T_Nvc(P)  P
#define T_TYPED_VECTOR                 T_HAS_LET_FILE
#define T_HAS_LET_FILE                 (1 << 1)
#define is_unsafe_do(p)                has_mid_type_bit(T_Pair(p), T_MID_UNSAFE_DO)
#define T_MID_UNSAFE_DO                (1 << 0)
#define is_unspecified(p)              (type(p) == T_UNSPECIFIED)
#define iterator_next(p)               (T_Itr(p))->object.iter.next
  #define T_Itr(P)  P
#define let_dox1_value(p)              slot_value(let_dox_slot1(p))
#define slot_value(p)                  T_Nmv((T_Slt(p))->object.slt.val)
  #define T_Nmv(P)  P
#define let_dox_slot1(p)               T_Slt((C_Let(p, L_DOX))->object.let.edat.dox.dox1)
  #define C_Let(p, role)               p
#define L_DOX                          (1LL << 42)
#define let_dox_slot2(p)               T_Sld((C_Let(p, L_DOX))->object.let.edat.dox.dox2) /* #<undefined> from opt_cell_do */
  #define T_Sld(P)  P
#define let_dox_slot2_unchecked(p)     T_Sld(C_Let(p, L_DOX)->object.let.edat.dox.dox2)
#define let_set_dox_slot1(p, S)        do {(S_Let(p, L_DOX))->object.let.edat.dox.dox1 = T_Slt(S); set_has_dox_slot1(p);} while (0)
  #define S_Let(p, role)               p
#define set_has_dox_slot1(p)           set_mid_type_bit(T_Let(p), T_MID_DOX_SLOT1)
#define set_mid_type_bit(p, b)         (p)->tf.bits.mid_bits |= (b)
#define T_MID_DOX_SLOT1                T_MID_UNSAFE_DO
#define let_set_dox_slot2_unchecked(p, S) do {S_Let(p, L_DOX)->object.let.edat.dox.dox2 = T_Sld(S); set_has_dox_slot2(p);} while (0)
#define set_has_dox_slot2(p)           set_mid_type_bit(T_Let(p), T_DOX_SLOT2)
#define T_DOX_SLOT2                    T_MID_UNSAFE
#define list_3(Sc, A, B, C)            cons_unchecked(Sc, A, cons_unchecked(Sc, B, cons(Sc, C, Sc->nil)))
#define lookup_global(Sc, Sym) ((is_defined_global(Sym)) ? global_value(Sym) : lookup_checked(Sc, Sym))
#define is_defined_global(p)           ((is_slot(global_slot(p))) && (symbol_id(p) == 0))
#define is_slot(p)                     (type(p) == T_SLOT)
#define global_slot(p)                 T_Sld((T_Sym(p))->object.sym.global_slot)
#define symbol_id(p)                   (T_Sym(p))->object.sym.id
#define global_value(p)                slot_value(global_slot(T_Sym(p)))
  #define lookup_checked(Sc, Sym) lookup(Sc, Sym)
    #define lookup(Sc, Sym) check_null_sym(Sc, lookup_1(Sc, T_Sym(Sym)), Sym, __LINE__, __func__)
  #define lookup_unexamined(Sc, Sym) s7_symbol_value(Sc, Sym)  /* changed 3-Nov-22 -- we're using lookup_unexamined below to avoid the unbound_variable check */
#define loop_end_fits(Slot, Len)       ((has_loop_end(Slot)) && (denominator(slot_value(Slot)) <= Len))
#define no_bool_opt(p)                 has_mid_type_bit(T_Pair(p), T_NO_BOOL_OPT)
#define T_NO_BOOL_OPT                  T_MID_SAFE_STEPPER
#define no_cell_opt(p)                 has_mid_type_bit(T_Pair(p), T_NO_CELL_OPT)
#define T_NO_CELL_OPT                  T_MID_MUTABLE
#define no_float_opt(p)                has_mid_type_bit(T_Pair(p), T_NO_FLOAT_OPT)
#define T_NO_FLOAT_OPT                 T_MID_UNSAFE
#define no_int_opt(p)                  has_mid_type_bit(T_Pair(p), T_NO_INT_OPT)
#define T_NO_INT_OPT                   T_ALLOW_OTHER_KEYS
#define T_ALLOW_OTHER_KEYS             (1 << 9)
#define real_to_double(Sc, X, Caller)    s7_number_to_real_with_caller(Sc, X, Caller)
#define s7_t_slot(Sc, P) s7_slot(Sc, P)
#define set_denominator(p, x)          denominator(p) = x
#define set_has_loop_end(p)            set_mid_type_bit(T_Slt(p), T_HAS_LOOP_END)
#define set_has_low_count(p)           set_mid_type_bit(T_Pair(p), T_LOW_COUNT)
#define set_has_stepper(p)             set_mid_type_bit(T_Slt(p), T_HAS_STEPPER)
#define set_no_bool_opt(p)             set_mid_type_bit(T_Pair(p), T_NO_BOOL_OPT)
#define set_no_cell_opt(p)             set_mid_type_bit(T_Pair(p), T_NO_CELL_OPT)
#define set_no_float_opt(p)            set_mid_type_bit(T_Pair(p), T_NO_FLOAT_OPT)
#define set_no_int_opt(p)              set_mid_type_bit(T_Pair(p), T_NO_INT_OPT)
#define set_safety_checked(p)          do {if (in_heap(p)) set_high_type_bit(T_Pair(p), T_SAFETY_CHECKED);} while (0)
#define set_high_type_bit(p, b)        (p)->tf.bits.high_bits |= (b)
#define set_unsafe_do(p)               set_mid_type_bit(T_Pair(p), T_MID_UNSAFE_DO)
#define slot_clear_has_pending_value(p) do {clear_mid_type_bit(T_Slt(p), T_HAS_PENDING_VALUE); slot_set_pending_value(p, sc->F);} while (0)
#define T_HAS_PENDING_VALUE            T_MID_GENSYM
#define T_MID_GENSYM                   (1 << 13)
#define slot_set_pending_value(p, Val) do {(T_Slt(p))->object.slt.pending_value = T_Nmv(Val); slot_set_has_pending_value(p);} while (0)
#define slot_set_has_pending_value(p)  set_mid_type_bit(T_Slt(p), T_HAS_PENDING_VALUE)
#define slot_pending_value(p)          (T_Slt(p))->object.slt.pending_value
#define slot_simply_set_pending_value(p, Val) (T_Slt(p))->object.slt.pending_value = T_Nmv(Val)
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
  #define T_Op(P)   P
#define symbol_is_in_small_symbol_set(Sc, Sym) (small_symbol_tag(Sym) == Sc->small_symbol_tag)
#define small_symbol_tag(p)            (T_Sym(p))->object.sym.small_symbol_tag
#define symbol_type(p)                 (block_size(symbol_info(p)) & 0xff)                    /* boolean function bool type */
#define block_size(p)                    p->sz.size
#define symbol_info(p)                 (symbol_name_cell(p))->object.string.block
#define symbol_name_cell(p)            T_Str((T_Sym(p))->object.sym.name)
#define syntax_opcode(p)               (T_Syn(p))->object.syn.op
  #define T_Syn(P)  P
#define vector_offset(p, i)            vdims_offsets(vector_dimension_info(p))[i]
#define vdims_offsets(p)                 p->nx.ix_ptr
#define vector_dimension_info(p)       ((vdims_t *)(T_Vec(p))->object.vector.block->ex.ex_info)
  #define T_Vec(P)  P
#define make_integer_unchecked(Sc, N)    s7_make_integer(Sc, N)
#define make_mutable_real(Sc, N) s7_make_mutable_real(Sc, N)
#define make_integer(Sc, N)              s7_make_integer(Sc, N)
#define make_real(Sc, X)                 s7_make_real(Sc, X)

#define OPT2_KEY                       (1 << 13)  /* case key */
#define OPT2_SLOW                      (1 << 14)  /* slow list in member/assoc circular list check */
#define OPT2_SYM                       (1 << 15)  /* symbol */
#define OPT2_PAIR                      (1 << 16)  /* pair */
#define OPT2_CON                       (1 << 17)  /* constant as above */
#define OPT2_FX                        (1 << 18)  /* fx (fx_*) func (sc, form) */
#define OPT2_LAMBDA                    (1 << 20)  /* lambda form */
#define OPT2_NAME                      (1 << 21)  /* named used by symbol table (pair_raw_name) */
#define OPT2_DIRECT                    (1LL << 32)
#define OPT2_INT                       (1LL << 33)
/* use make_mutable_integer directly */
#define add_symbol_to_small_symbol_set(Sc, Sym) ((void)(Sc), (void)(Sym))
#define stack_top_args(Sc) (Sc->stack_end[-2])
#define stack_top_code(Sc) (Sc->stack_end[-4])
#define OPT2_KEY (1 << 13)
#define OPT2_SLOW (1 << 14)
#define OPT2_SYM (1 << 15)
#define OPT2_PAIR (1 << 16)
#define OPT2_CON (1 << 17)
#define OPT2_FX (1 << 18)
#define OPT2_FN (1 << 19)
#define OPT2_LAMBDA (1 << 20)
#define OPT2_NAME (1 << 21)
#define OPT2_DIRECT (1LL << 32)
#define OPT2_INT (1LL << 33)


#undef lookup
#undef lookup_unexamined
#undef lookup_checked
#undef opt2
#undef set_opt2
#if WITH_GCC
#define lookup(Sc, Sym) lookup(Sc, T_Sym(Sym))
#define lookup_unexamined(Sc, Sym) lookup(Sc, Sym)
#define lookup_checked(Sc, Sym) lookup(Sc, Sym)
#else
#define lookup(Sc, Sym) lookup(Sc, Sym)
#define lookup_unexamined(Sc, Sym) s7_symbol_value(Sc, Sym)
#define lookup_checked(Sc, Sym) lookup(Sc, Sym)
#endif
#define opt2(p, r) ((p)->object.cons.o2.opt2)
#define set_opt2(p, x, r) (p)->object.cons.o2.opt2 = (s7_pointer)(x)
s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
s7_pointer s7_symbol_value(s7_scheme *sc, s7_pointer sym);


#undef return_false
#undef return_true
#undef return_success
#undef return_null
#undef return_bool
#define return_false(Sc, Expr) return(false)
#define return_true(Sc, Expr) return(true)
#define return_success(Sc, P, Expr) return(P)
#define return_null(Sc, Expr) return(NULL)
#define return_bool(Sc, Bool, Expr) return(Bool)

#undef gc_protected1
#undef gc_protected2
#undef set_gc_protected1
#undef set_gc_protected2
#define stack_protected1(Sc, Op) stack_top_args(Sc)
#define stack_protected2(Sc, Op) stack_top_code(Sc)
#define set_stack_protected1(Sc, Val, Op) stack_top_args(Sc) = (Val)
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = (Val)
#define gc_protected1(Sc) stack_top_args(Sc)
#define gc_protected2(Sc) stack_top_code(Sc)
#define set_gc_protected1(Sc, Val) stack_top_args(Sc) = (Val)
#define set_gc_protected2(Sc, Val) stack_top_code(Sc) = (Val)

extern s7_pointer eof_object;
extern s7_pointer a_proper_list_string, an_input_file_port_string, an_input_port_string, an_input_string_port_string, an_open_input_port_string, it_is_too_large_string;
#ifndef Inline
#define Inline inline
#endif
#define DO_PRINT 0
typedef enum {goto_start, goto_begin, fall_through, goto_do_end_clauses, goto_safe_do_end_clauses, goto_eval, goto_apply_lambda, goto_do_end, goto_top_no_pop, goto_apply, goto_eval_args, goto_eval_args_pair, goto_do_unchecked, goto_pop_read_list, goto_read_tok, goto_feed_to, goto_set_unchecked} goto_t;
extern bool t_small_real_p[NUM_TYPES], t_simple_p[NUM_TYPES], t_sequence_p[NUM_TYPES];

/* shared runtime symbols defined in s7.c */
void add_saved_pointer(s7_scheme *sc, void *p);
s7_pointer (slot_pending_value)(s7_pointer p);
void complain(s7_scheme *sc, const char *complaint, s7_pointer p, const char *func, int32_t line, uint8_t typ);
s7_pointer opt2_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer check_null_sym(s7_scheme *sc, s7_pointer p, s7_pointer sym, int32_t line, const char *func);
s7_pointer wrap_integer(s7_scheme *sc, s7_int x);
s7_pointer set_plist_4(s7_scheme *sc, s7_pointer x1, s7_pointer x2, s7_pointer x3, s7_pointer x4);
no_return void out_of_range_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg_n, s7_pointer arg, s7_pointer descr);
bool not_b_7p(s7_scheme *sc, s7_pointer p);
bool is_eq_initial_c_function_data(s7_pointer symbol, s7_pointer s_func);
s7_pointer inline_make_let(s7_scheme *sc, s7_pointer old_let);
s7_pointer lookup_slot_with_let(s7_scheme *sc, s7_pointer symbol, s7_pointer let);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
s7_pointer add_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer g_add_xi(s7_scheme *sc, s7_pointer x, s7_int y, int32_t loc);
s7_double add_d_dd(s7_double x1, s7_double x2);
s7_int add_i_ii(s7_int i1, s7_int i2);
s7_pointer subtract_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_int subtract_i_ii(s7_int i1, s7_int i2);
s7_int subtract_i_i(s7_int x);
s7_double subtract_d_dd(s7_double x1, s7_double x2);
s7_pointer multiply_p_pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_pp_wrapped(s7_scheme *sc, s7_pointer x, s7_pointer y);
s7_pointer multiply_p_ppp(s7_scheme *sc, s7_pointer x, s7_pointer y, s7_pointer z);
s7_int multiply_i_ii(s7_int i1, s7_int i2);
s7_double multiply_d_dd(s7_double x1, s7_double x2);
s7_double multiply_d_id(s7_int x1, s7_double x2);
s7_double multiply_d_ddd(s7_double x1, s7_double x2, s7_double x3);
s7_double divide_d_7d(s7_scheme *sc, s7_double x);
s7_double divide_d_7dd(s7_scheme *sc, s7_double x1, s7_double x2);
s7_pointer divide_p_ii(s7_scheme *sc, s7_int x, s7_int y);
s7_int quotient_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_int quotient_i_ii_unchecked(s7_int i1, s7_int i2);
s7_int remainder_i_7ii(s7_scheme *sc, s7_int x, s7_int y);
s7_int remainder_i_ii_unchecked(s7_int i1, s7_int i2);
s7_int modulo_i_ii_unchecked(s7_int i1, s7_int i2);
bool num_eq_b_ii(s7_int i1, s7_int i2);
bool num_eq_b_dd(s7_double i1, s7_double i2);
bool num_eq_b_pi(s7_scheme *sc, s7_pointer x, s7_int y);
bool lt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool lt_b_ii(s7_int i1, s7_int i2);
bool lt_b_dd(s7_double i1, s7_double i2);
bool leq_b_ii(s7_int i1, s7_int i2);
bool gt_b_7pp(s7_scheme *sc, s7_pointer x, s7_pointer y);
bool gt_b_ii(s7_int i1, s7_int i2);
bool gt_b_dd(s7_double i1, s7_double i2);
bool geq_b_ii(s7_int i1, s7_int i2);
bool geq_b_dd(s7_double i1, s7_double i2);
bool scheme_strings_are_equal(s7_pointer x, s7_pointer y);
s7_pointer set_input_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str);
s7_pointer set_output_port_string(s7_scheme *sc, s7_pointer port, s7_pointer str);
s7_pointer string_iterate(s7_scheme *sc, s7_pointer iter);
s7_pointer iterate_p_p(s7_scheme *sc, s7_pointer iter);
bool iterator_is_at_end_b_7p(s7_scheme *sc, s7_pointer obj);
s7_int proper_list_length(s7_pointer a);
bool is_proper_list_1(s7_scheme *sc, s7_pointer p);
bool is_proper_list_2(s7_scheme *sc, s7_pointer p);
bool is_proper_list_3(s7_scheme *sc, s7_pointer p);
s7_pointer inline_set_car(s7_scheme *sc, s7_pointer lst, s7_pointer value);
s7_pointer inline_set_cdr(s7_scheme *sc, s7_pointer lst, s7_pointer value);
s7_pointer assoc_1(s7_scheme *sc, s7_pointer obj, s7_pointer lst);
s7_pointer safe_list_if_possible(s7_scheme *sc, s7_int num_args);
s7_pointer typed_vector_typer_symbol(s7_scheme *sc, s7_pointer vec);
s7_pointer s7i_vector_ref_p_pp(s7_scheme *sc, s7_pointer vec, s7_pointer ind);
s7_pointer complex_vector_ref_p_pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer complex_vector_ref_p_pi_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer complex_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer complex_vector_set_p_pip_unchecked(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_pointer complex_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_double float_vector_ref_d_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
double float_vector_ref_d_7pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer float_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer float_vector_ref_p_pi_direct_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_double float_vector_ref_d_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2);
s7_double float_vector_ref_d_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3);
s7_double float_vector_set_d_7pid_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_double x);
s7_double float_vector_set_d_7pid(s7_scheme *sc, s7_pointer vec, s7_int index, s7_double x);
s7_double float_vector_set_d_7piid(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_double x);
s7_double float_vector_set_d_7piiid(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3, s7_double x);
s7_pointer float_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_int int_vector_ref_i_pi_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index);
s7_pointer int_vector_ref_p_pi_direct(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_pointer int_vector_ref_p_pi_direct_wrapped(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_int int_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_int int_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2);
s7_int int_vector_set_i_7pii_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_int x);
s7_pointer int_vector_set_p_pip_direct(s7_scheme *sc, s7_pointer vec, s7_int index, s7_pointer value);
s7_int int_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int x);
s7_int int_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int i1, s7_int i2, s7_int i3);
s7_int byte_vector_ref_i_7pi(s7_scheme *sc, s7_pointer vec, s7_int index);
s7_int byte_vector_ref_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2);
s7_int byte_vector_ref_i_7pi_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index);
s7_int byte_vector_set_i_7pii(s7_scheme *sc, s7_pointer vec, s7_int index, s7_int byte);
s7_int byte_vector_set_i_7pii_direct(s7_scheme *unused_sc, s7_pointer vec, s7_int index, s7_int byte);
s7_int byte_vector_set_i_7piii(s7_scheme *sc, s7_pointer vec, s7_int index1, s7_int index2, s7_int byte);
s7_pointer hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key);
s7_pointer hash_table_set_p_ppp(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value);
s7_pointer s7_macroexpand(s7_scheme *sc, s7_pointer mac, s7_pointer args);
s7_pointer b_is_float_setter(s7_scheme *sc, s7_pointer args);
s7_pointer b_is_integer_setter(s7_scheme *sc, s7_pointer args);
s7_pointer call_c_function_setter(s7_scheme *sc, s7_pointer func, s7_pointer symbol, s7_pointer new_value);
bool is_equivalent_1(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
s7_pointer copy_to_same_type(s7_scheme *sc, s7_pointer dest, s7_pointer source, s7_int dest_start, s7_int dest_end, s7_int source_start);
s7_pointer fx_hash_table_increment_1(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer arg);
bool is_fxable(s7_scheme *sc, s7_pointer expr);
bool is_code_constant(s7_scheme *sc, s7_pointer p);
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);
bool op_simple_do_1(s7_scheme *sc, s7_pointer code);
s7_pointer make_starlet(s7_scheme *sc);
extern s7_pointer real_zero, real_NaN, complex_NaN, real_pi, real_one, arity_not_set, max_arity, real_infinity, real_minus_infinity;
extern s7_pointer int_zero, int_one, int_two, int_three, minus_one, minus_two, mostfix, leastfix;

s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol);
s7_pointer opt2_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer check_null_sym(s7_scheme *sc, s7_pointer p, s7_pointer sym, int32_t line, const char *func);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
bool has_safe_steppers(s7_scheme *sc, s7_pointer let);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
bool s7i_do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set);

/* forward declarations within optimizer */
opt_info * alloc_opt_info(s7_scheme *sc);
bool p_to_b(opt_info *o);
s7_pointer opt_float_any_nv(s7_scheme *sc);
s7_pointer opt_int_any_nv(s7_scheme *sc);
s7_pointer opt_cell_any_nv(s7_scheme *sc);
s7_pointer opt_bool_any_nv(s7_scheme *sc);
s7_int opt_i_ii_sc_sub(opt_info *o);
s7_int opt_i_7pii_ssf(opt_info *o);
s7_int opt_i_7pii_ssf_vset(opt_info *o);
s7_int opt_i_7pii_ssc(opt_info *o);
s7_int opt_set_i_i_f(opt_info *o);
s7_int opt_set_i_i_fm(opt_info *o);
s7_int opt_set_i_i_fo(opt_info *o);
s7_int opt_set_i_i_fom(opt_info *o);
s7_int opt_i_pi_ss_ivref(opt_info *o);
s7_double opt_d_id_sf(opt_info *o);
s7_double opt_d_dd_sc_sub(opt_info *o);
s7_double opt_d_dd_ff_o2(opt_info *o);
s7_double opt_d_7pid_ssc(opt_info *o);
s7_double opt_d_7pid_ss_ss(opt_info *o);
s7_double opt_fmv(opt_info *o);
s7_double opt_set_d_d_f(opt_info *o);
s7_double opt_set_d_d_fm(opt_info *o);
bool opt_b_dd_sc_lt(opt_info *o);
bool opt_b_ii_sc_lt(opt_info *o);
bool opt_b_ii_sc_lt_0(opt_info *o);
s7_pointer opt_p_pip_sss_vset(opt_info *o);
s7_pointer opt_p_pip_ssc(opt_info *o);
s7_pointer opt_p_pip_sso(opt_info *o);
s7_pointer opt_p_ppp_sfs(opt_info *o);
s7_pointer opt_p_ppp_sss(opt_info *o);
s7_pointer opt_p_ppp_sss_mul(opt_info *o);
s7_pointer opt_p_ppp_sss_hset(opt_info *o);
void oo_idp_nr_fixup(opt_info *start);
s7_pointer opt_when_p_2(opt_info *o);
s7_pointer opt_unless_p_1(opt_info *o);
s7_pointer cond_value(opt_info *o);
s7_pointer opt_cond_1b(opt_info *o);
s7_pointer opt_if_bp(opt_info *o);
void let_set_has_pending_value(s7_pointer let);
void let_clear_has_pending_value(s7_scheme *sc, s7_pointer let);
bool tree_has_setters(s7_scheme *sc, s7_pointer tree);
bool do_passes_safety_check(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer step_vars, bool *has_set);
bool int_optimize(s7_scheme *sc, s7_pointer expr);
bool float_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize_nw(s7_scheme *sc, s7_pointer expr);
bool cell_optimize(s7_scheme *sc, s7_pointer expr);
s7_pointer opt_if_nbp_fs(opt_info *o);
s7_pointer g_optimize(s7_scheme *sc, s7_pointer args);
s7_pointer opt_integer_symbol(s7_scheme *sc, s7_pointer sym);
s7_pfunc s7_bool_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize_nv(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_cell_optimize(s7_scheme *sc, s7_pointer expr, bool nv);
s7_float_function s7_float_optimize(s7_scheme *sc, s7_pointer expr);

opt_info *alloc_opt_info(s7_scheme *sc)
{
  opt_info *o;
  if (sc->pc >= OPTS_SIZE)
    sc->pc = OPTS_SIZE - 1;
  o = sc->opts[sc->pc++];
  q_temp(o).fd = NULL; /* see bool_optimize -- this is a kludge */
#if S7_DEBUGGING
  for (int i = 0; i < num_vunions; i++) o->v[i].p = NULL;
#endif
  return(o);
}

#define backup_pc(sc) sc->pc--

#if OPT_PRINT
#define return_false(Sc, Expr) return(return_false_1(Sc, Expr, __func__, __LINE__))
static bool return_false_1(s7_scheme *sc, s7_pointer expr, const char *func, int32_t line)
{
  if (expr)
    fprintf(stderr, "   %s[%d]: %s\n", func, line, display_truncated(expr));
  else fprintf(stderr, "   %s[%d]: false\n", func, line);
  return(false);
}

#define return_true(Sc, Expr) return(return_true_1(Sc, Expr, __func__, __LINE__))
static bool return_true_1(s7_scheme *sc, s7_pointer expr, const char *func, int32_t line)
{
  if (expr)
    fprintf(stderr, "   %s%s[%d]%s: %s\n", bold_text blue_text, func, line, unbold_text uncolor_text, display_truncated(expr));
  else fprintf(stderr, "   %s%s[%d]%s: true\n", blue_text, func, line, uncolor_text);
  return(true);
}

#define return_success(Sc, P, Expr) return(return_success_1(Sc, P, Expr, __func__, __LINE__))
static s7_pfunc return_success_1(s7_scheme *sc, s7_pfunc p, s7_pointer expr, const char *func, int32_t line)
{
  fprintf(stderr, "   %s%s[%d]%s: %s\n", bold_text green_text, func, line, unbold_text uncolor_text, display(expr));
  return(p);
}

#define return_null(Sc, Expr) return(return_null_1(Sc, Expr, __func__, __LINE__))
static s7_pfunc return_null_1(s7_scheme *sc, s7_pointer expr, const char *func, int32_t line)
{
  fprintf(stderr, "   %s%s[%d]%s: %s\n   %sfailure%s\n", bold_text, func, line, unbold_text, display_truncated(expr), bold_text red_text, unbold_text uncolor_text);
  return(NULL);
}

#define return_bool(Sc, Bool, Expr) return(return_bool_1(Sc, Bool, Expr, __func__, __LINE__))
static bool return_bool_1(s7_scheme *sc, bool ok, s7_pointer expr, const char *func, int32_t line)
{
  if (expr)
    fprintf(stderr, "   %s%s[%d]%s: %s\n", (ok) ? bold_text blue_text : "", func, line, (ok)? unbold_text uncolor_text : "", display_truncated(expr));
  else fprintf(stderr, "   %s%s[%d]%s: %s\n", (ok) ? blue_text : "", func, line, (ok)? uncolor_text : "", (ok) ? "true" : "false");
  return(ok);
}
#else
#define return_false(Sc, Expr) return(false)
#define return_true(Sc, Expr) return(true)
#define return_success(Sc, P, Expr) return(P)
#define return_null(Sc, Expr) return(NULL)
#define return_bool(Sc, Bool, Expr) return(Bool)
#endif

/* moved to src/s7_optimizer_int.c */

s7_pointer opt_real_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (is_symbol(sym))
    {
      s7_pointer slot = s7_slot(sc, sym);
      if ((is_slot(slot)) &&
	  (is_small_real(slot_value(slot))))
	return(slot);
    }
  return(NULL);
}

/* opt_float_symbol moved to s7_optimizer_float.c */

s7_pointer opt_simple_symbol(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer slot = s7_slot(sc, sym);
  if ((is_slot(slot)) &&
      (!has_methods(slot_value(slot))))
    return(slot);
  return(NULL);
}

s7_pointer opt_types_match(s7_scheme *sc, s7_pointer check, s7_pointer sym)
{
  s7_pointer checker = s7_symbol_value(sc, check);
  s7_pointer slot = s7_slot(sc, sym);
  if (is_slot(slot))
    {
      s7_pointer obj = slot_value(slot);
      if (s7_apply_function(sc, checker, set_plist_1(sc, obj)) == sc->T)
	return(slot);
    }
  return(NULL);
}

/* opt_bool_any moved to s7_optimizer_bool.c */
/* opt_float_any_nv moved to s7_optimizer_float.c */
/* moved to src/s7_optimizer_int.c */

/* opt_bool_any_nv moved to s7_optimizer_bool.c */
/* opt_cell_any_nv moved to s7_optimizer_cell.c */

static s7_pointer opt_make_float(s7_scheme *sc) {opt_info *o = sc->opts[0]; return(make_real(sc, q_call(o).fd(o)));}
static s7_pointer opt_make_int(s7_scheme *sc)   {opt_info *o = sc->opts[0]; return(make_integer(sc, q_call(o).fi(o)));}
s7_pointer opt_wrap_cell(s7_scheme *sc)  {opt_info *o = sc->opts[0]; return(q_call(o).fp(o));}
static s7_pointer opt_wrap_bool(s7_scheme *sc)  {opt_info *o = sc->opts[0]; return((q_call(o).fb(o)) ? sc->T : sc->F);}

/* p_to_b moved to s7_optimizer_bool.c */
s7_pointer d_to_p(opt_info *o)    {return(make_real(o->sc, q_temp(o).fd(o)));}
s7_pointer d_to_p_nr(opt_info *o) {q_temp(o).fd(o); return(NULL);}
/* moved to src/s7_optimizer_int.c */

#define q_arg1(o)      o->v[1]
#define q_arg2(o)      o->v[2]
#define q_arg3(o)      o->v[12]
#define q_arg4(o)      o->v[13]
#define q_arg5(o)      o->v[14] /* 14 shared with q_temp, q_sort maybe others */
#define q_func(o)      o->v[3]
#define q_func1(o)     o->v[5]
#define q_func1_arg(o) o->v[4]
#define q_func2(o)     o->v[11]
#define q_func2_arg(o) o->v[10]
#define q_func3(o)     o->v[9]
#define q_func3_arg(o) o->v[8]
#define q_func4(o)     o->v[7]
#define q_func4_arg(o) o->v[6]

#define q_i_func1_call(o) q_func1(o).fi(q_func1_arg(o).o1)
#define q_d_func1_call(o) q_func1(o).fd(q_func1_arg(o).o1)
#define q_b_func1_call(o) q_func1(o).fb(q_func1_arg(o).o1)
#define q_p_func1_call(o) q_func1(o).fp(q_func1_arg(o).o1)

#define q_i_func2_call(o) q_func2(o).fi(q_func2_arg(o).o1)
#define q_d_func2_call(o) q_func2(o).fd(q_func2_arg(o).o1)
#define q_b_func2_call(o) q_func2(o).fb(q_func2_arg(o).o1)
#define q_p_func2_call(o) q_func2(o).fp(q_func2_arg(o).o1)

#define q_i_func3_call(o) q_func3(o).fi(q_func3_arg(o).o1)
#define q_d_func3_call(o) q_func3(o).fd(q_func3_arg(o).o1)
#define q_b_func3_call(o) q_func3(o).fb(q_func3_arg(o).o1) /* none?? */
#define q_p_func3_call(o) q_func3(o).fp(q_func3_arg(o).o1)

#define q_i_func4_call(o) q_func4(o).fi(q_func4_arg(o).o1)
#define q_d_func4_call(o) q_func4(o).fd(q_func4_arg(o).o1)
#define q_b_func4_call(o) q_func4(o).fb(q_func4_arg(o).o1) /* none?? */
#define q_p_func4_call(o) q_func4(o).fp(q_func4_arg(o).o1)

/* TODO: also q_func(o).call -> q_func_call(o) */


/* -------------------------------- int opts -------------------------------- */

/* moved to src/s7_optimizer_int.c */

/* -------- i_i|d|p -------- */

/* moved to src/s7_optimizer_int.c */

/* -------- i_pi -------- */

/* moved to src/s7_optimizer_int.c */

/* how can i_7pi_ss be hit? */

/* moved to src/s7_optimizer_int.c */

/* -------- i_ii -------- */

/* moved to src/s7_optimizer_int.c */

/* opt_p_ii_ss_add moved to s7_optimizer_cell.c */
/* moved to src/s7_optimizer_int.c */

/* returning s7_int so overflow->real is not doable here, so
 *   (define (func) (do ((x 0) (i 0 (+ i 1))) ((= i 1) x) (set! x (* (lognot 4294967297) 4294967297)))) (func) (func)
 *   will return -12884901890 rather than -18446744086594454000.0, 4294967297 > sqrt(fixmost)
 *   This affects all the opt arithmetical functions.  Unfortunately the gmp version also gets -12884901890!
 *   We need to make sure none of these are available in the gmp version.
 */

/* moved to src/s7_optimizer_int.c */

s7_int opt_add_i_random_i(opt_info *o)      {return(q_arg1(o).i + (s7_int)(q_arg2(o).i * s7_next_random(o->sc->default_random_state)));}
s7_int opt_subtract_random_i_i(opt_info *o) {return((s7_int)(q_arg1(o).i * s7_next_random(o->sc->default_random_state)) - q_arg2(o).i);}

/* moved to src/s7_optimizer_int.c */

/* -------- i_iii -------- */

/* moved to src/s7_optimizer_int.c */

/* -------- i_7pii -------- */

/* moved to src/s7_optimizer_int.c */

bool is_target_or_its_alias(const s7_pointer symbol, const s7_pointer symfunc, s7_pointer target)
{
  return((symbol == target) || (is_eq_initial_value(target, symfunc)));
}


/* moved to src/s7_optimizer_int.c */

/* -------- i_7piii -------- */

/* moved to src/s7_optimizer_int.c */

/* -------- i_add|multiply_any -------- */

#define q_i_am_args(o)      o->v[1]
#define q_i_am_arg(o, i)    o->v[i + 2]
#define q_i_am_func(o, i)   o->v[i + 6] /* the following are for the special cases (2-4 args), not i_add_any_f */
#define q_i_am_func1_arg(o) o->v[2]
#define q_i_am_func1(o)     o->v[6]
#define q_i_am_func2_arg(o) o->v[3]
#define q_i_am_func2(o)     o->v[7]
#define q_i_am_func3_arg(o) o->v[4]
#define q_i_am_func3(o)     o->v[8]
#define q_i_am_func4_arg(o) o->v[5]
#define q_i_am_func4(o)     o->v[9]

#define q_i_am_func1_call(o) q_i_am_func1(o).fi(q_i_am_func1_arg(o).o1)
#define q_i_am_func2_call(o) q_i_am_func2(o).fi(q_i_am_func2_arg(o).o1)
#define q_i_am_func3_call(o) q_i_am_func3(o).fi(q_i_am_func3_arg(o).o1)
#define q_i_am_func4_call(o) q_i_am_func4(o).fi(q_i_am_func4_arg(o).o1)

/* moved to src/s7_optimizer_int.c */

/* -------- set_i_i -------- */

/* moved to src/s7_optimizer_int.c */

#if S7_DEBUGGING
static void check_mutability(s7_scheme *sc, opt_info *o, const char *func, int line)
{
  if (!is_mutable_number(slot_value(q_arg1(o).p)))
    {
      fprintf(stderr, "%s[%d]: %s value is not mutable", func, line, display(q_arg1(o).p));
      if (sc->stop_at_error) abort();
    }
}
#else
#define check_mutability(Sc, O, Func, Line)
#endif

/* moved to src/s7_optimizer_int.c */

bool set_i_i_f_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fi == opt_i_ii_sc_add)
	{
	  q_arg3(opc).p = q_arg1(o1).p;   /* i_iii, arg1(o) set earlier */
	  q_arg2(opc).i = q_arg2(o1).i;   /* i_iii */
	  q_call(opc).fi = opt_set_i_i_fo;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

/* moved to src/s7_optimizer_int.c */

/* ------------------------------------- float opts ------------------------------------------- */
/* opt_d_c moved to s7_optimizer_float.c */
/* opt_d_s moved to s7_optimizer_float.c */

/* opt_D_s moved to s7_optimizer_float.c */

/* opt_float_not_pair moved to s7_optimizer_float.c */

/* -------- d -------- */
/* opt_d_f moved to s7_optimizer_float.c */

/* d_ok moved to s7_optimizer_float.c */

/* -------- d_d -------- */

/* opt_d_d_c moved to s7_optimizer_float.c */
/* opt_d_d_s moved to s7_optimizer_float.c */
/* opt_d_d_s_abs moved to s7_optimizer_float.c */
/* opt_d_7d_c moved to s7_optimizer_float.c */
/* opt_d_7d_s moved to s7_optimizer_float.c */

/* opt_d_d_f moved to s7_optimizer_float.c */
/* opt_d_d_f_abs moved to s7_optimizer_float.c */
/* opt_d_d_f_sin moved to s7_optimizer_float.c */
/* opt_d_d_f_cos moved to s7_optimizer_float.c */
/* opt_d_7d_f moved to s7_optimizer_float.c */
/* opt_d_7d_f_divide moved to s7_optimizer_float.c */


/* d_d_ok moved to s7_optimizer_float.c */

/* -------- d_v -------- */
/* opt_d_v moved to s7_optimizer_float.c */

/* d_v_ok moved to s7_optimizer_float.c */

/* -------- d_p -------- */
/* opt_d_p_s moved to s7_optimizer_float.c */
/* opt_d_p_f moved to s7_optimizer_float.c */
/* opt_d_7p_s moved to s7_optimizer_float.c */
/* opt_d_7p_f moved to s7_optimizer_float.c */

/* d_p_ok moved to s7_optimizer_float.c */

/* -------- d_7pi -------- */

/* opt_d_7pi_sc moved to s7_optimizer_float.c */
/* opt_d_7pi_ss moved to s7_optimizer_float.c */
/* opt_d_7pi_sf moved to s7_optimizer_float.c */
/* opt_d_7pi_ss_fvref moved to s7_optimizer_float.c */
/* opt_d_7pi_ss_fvref_direct moved to s7_optimizer_float.c */

/* opt_abs_d_ss_fvref moved to s7_optimizer_float.c */

/* opt_d_7pi_ff moved to s7_optimizer_float.c */

/* d_7pi_ok moved to s7_optimizer_float.c */

/* -------- d_ip -------- */
/* opt_d_ip_ss moved to s7_optimizer_float.c */

/* d_ip_ok moved to s7_optimizer_float.c */

/* -------- d_pd -------- */
/* opt_d_pd_sf moved to s7_optimizer_float.c */
/* opt_d_pd_ss moved to s7_optimizer_float.c */

/* d_pd_ok moved to s7_optimizer_float.c */

/* -------- d_vd -------- */

/* opt_d_vd_c moved to s7_optimizer_float.c */
/* opt_d_vd_s moved to s7_optimizer_float.c */
/* opt_d_vd_f moved to s7_optimizer_float.c */
/* opt_d_vd_o moved to s7_optimizer_float.c */
/* opt_d_vd_o1_mul moved to s7_optimizer_float.c */
/* opt_d_vd_o3 moved to s7_optimizer_float.c */
/* opt_d_vd_ff moved to s7_optimizer_float.c */

/* opt_d_vd_o1 moved to s7_optimizer_float.c */

/* opt_d_vd_o2 moved to s7_optimizer_float.c */


/* d_vd_f_combinable moved to s7_optimizer_float.c */

/* d_vd_ok moved to s7_optimizer_float.c */

/* -------- d_id -------- */
/* opt_d_id_ss moved to s7_optimizer_float.c */
/* opt_d_i2_mul moved to s7_optimizer_float.c */
/* opt_d_id_sf moved to s7_optimizer_float.c */
/* opt_d_id_sc moved to s7_optimizer_float.c */
/* opt_d_id_cf moved to s7_optimizer_float.c */
/* opt_d_id_sfo1 moved to s7_optimizer_float.c */

/* opt_d_id_sfo moved to s7_optimizer_float.c */

/* opt_d_id_ff moved to s7_optimizer_float.c */

bool d_id_sf_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fd == opt_d_vd_s)
	{
	  q_arg3(opc).gen = q_arg1(o1).gen;
	  q_func1(opc).d_vd_f = q_func(o1).d_vd_f;
	  q_arg2(opc).p = q_arg2(o1).p;
	  q_call(opc).fd = opt_d_id_sfo; /* not in s7test (see tgen) */
	  backup_pc(sc);
	  return_true(sc, NULL);
	}
      if (q_call(o1).fd == opt_d_v)
	{
	  q_arg2(opc).gen = q_arg1(o1).gen;
	  q_func1(opc).d_v_f = q_func(o1).d_v_f;
	  q_call(opc).fd = opt_d_id_sfo1; /* not in s7test (tgen) */
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

/* d_id_ok_1 moved to s7_optimizer_float.c */

/* d_id_ok moved to s7_optimizer_float.c */

/* -------- d_dd -------- */

/* opt_d_dd_cc moved to s7_optimizer_float.c */
/* opt_d_dd_cs moved to s7_optimizer_float.c */
/* opt_d_dd_sc moved to s7_optimizer_float.c */
/* opt_d_dd_sc_sub moved to s7_optimizer_float.c */
/* opt_d_dd_ss moved to s7_optimizer_float.c */
/* opt_d_dd_ss_add moved to s7_optimizer_float.c */
/* opt_d_dd_ss_mul moved to s7_optimizer_float.c */

/* opt_d_dd_cf moved to s7_optimizer_float.c */
/* opt_d_dd_1f_subtract moved to s7_optimizer_float.c */
/* opt_d_dd_fc moved to s7_optimizer_float.c */

s7_double opt_subtract_random_f_f(opt_info *o)
{
  return(q_arg1(o).x * s7_next_random(o->sc->default_random_state) - q_arg2(o).x);
}

/* opt_d_dd_fc_add moved to s7_optimizer_float.c */
/* opt_d_dd_fc_fvref_add moved to s7_optimizer_float.c */
/* opt_d_dd_fc_subtract moved to s7_optimizer_float.c */
/* opt_d_dd_sf moved to s7_optimizer_float.c */
/* opt_d_dd_sf_mul moved to s7_optimizer_float.c */
/* opt_d_dd_sf_add moved to s7_optimizer_float.c */
/* opt_d_dd_sf_sub moved to s7_optimizer_float.c */

/* opt_d_7dd_cc moved to s7_optimizer_float.c */
/* opt_d_7dd_cs moved to s7_optimizer_float.c */
/* opt_d_7dd_sc moved to s7_optimizer_float.c */
/* opt_d_7dd_ss moved to s7_optimizer_float.c */
/* opt_d_7dd_cf moved to s7_optimizer_float.c */
/* opt_d_7dd_fc moved to s7_optimizer_float.c */
/* opt_d_7dd_sf moved to s7_optimizer_float.c */

/* arg3 is index slot from opt_d_7pii_scs, also below */
/* opt_d_dd_sf_mul_fvref moved to s7_optimizer_float.c */

/* opt_d_dd_sfo moved to s7_optimizer_float.c */

/* opt_d_7dd_sfo moved to s7_optimizer_float.c */

/* d_dd_sf_combinable moved to s7_optimizer_float.c */

/* opt_d_dd_fs moved to s7_optimizer_float.c */
/* opt_d_dd_fs_mul moved to s7_optimizer_float.c */
/* opt_d_dd_fs_add moved to s7_optimizer_float.c */
/* opt_d_dd_fs_sub moved to s7_optimizer_float.c */
/* opt_d_7dd_fs moved to s7_optimizer_float.c */

/* opt_d_dd_fs_add_fvref moved to s7_optimizer_float.c */

/* opt_d_dd_fso moved to s7_optimizer_float.c */

/* opt_d_7dd_fso moved to s7_optimizer_float.c */

/* d_dd_fs_combinable moved to s7_optimizer_float.c */

/* opt_d_dd_ff moved to s7_optimizer_float.c */

/* opt_d_dd_ff_mul moved to s7_optimizer_float.c */

/* opt_d_dd_ff_square moved to s7_optimizer_float.c */

/* opt_d_dd_ff_add moved to s7_optimizer_float.c */

/* opt_d_dd_ff_add_mul moved to s7_optimizer_float.c */

/* opt_d_dd_ff_add_fv_ref moved to s7_optimizer_float.c */

/* opt_d_dd_ff_sub moved to s7_optimizer_float.c */

/* opt_d_7dd_ff moved to s7_optimizer_float.c */

/* opt_d_7dd_ff_add_div moved to s7_optimizer_float.c */

/* opt_d_dd_ff_mul1 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_mul2 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_mul4 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_o1 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_o2 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_o3 moved to s7_optimizer_float.c */

/* opt_d_dd_ff_o4 moved to s7_optimizer_float.c */

/* opt_d_dd_fff moved to s7_optimizer_float.c */

/* opt_d_mm_fff moved to s7_optimizer_float.c */

/* opt_d_dd_fff_rev moved to s7_optimizer_float.c */

/* opt_d_dd_ff_mul_sss_unchecked moved to s7_optimizer_float.c */

bool finish_dd_fso(opt_info *opc, opt_info *o1, opt_info *o2)
{
  opc->v[3+1].p = q_arg1(o1).p;
  opc->v[3+2].p = q_arg2(o1).p;
  opc->v[3+3].p = q_arg3(o1).p;
  opc->v[3+4].d_dd_f = q_func(o1).d_dd_f;
  opc->v[3+5].d_7pi_f = q_func1(o1).d_7pi_f;
  opc->v[8+1].p = q_arg1(o2).p;
  opc->v[8+2].p = q_arg2(o2).p;
  opc->v[8+3].p = q_arg3(o2).p;
  opc->v[8+4].d_dd_f = q_func(o2).d_dd_f;
  opc->v[8+5].d_7pi_f = q_func1(o2).d_7pi_f;
  return(true);
}

/* d_dd_ff_combinable moved to s7_optimizer_float.c */

/* opt_d_dd_cfo moved to s7_optimizer_float.c */
/* opt_d_7dd_cfo moved to s7_optimizer_float.c */

/* opt_d_dd_cfo1 moved to s7_optimizer_float.c */
/* opt_d_7dd_cfo1 moved to s7_optimizer_float.c */

/* d_dd_call_combinable moved to s7_optimizer_float.c */


/* d_dd_ok moved to s7_optimizer_float.c */

/* -------- d_ddd -------- */

/* opt_d_ddd_sss moved to s7_optimizer_float.c */
/* opt_d_ddd_ssf moved to s7_optimizer_float.c */

/* opt_d_ddd_sff moved to s7_optimizer_float.c */

/* opt_d_ddd_fff moved to s7_optimizer_float.c */

/* opt_d_ddd_fff1 moved to s7_optimizer_float.c */

/* opt_d_ddd_fff2 moved to s7_optimizer_float.c */

/* opt_d_ddd_fff_mul moved to s7_optimizer_float.c */

bool d_ddd_fff_combinable(s7_scheme *sc, opt_info *opc, int32_t start)
{
  opt_info *o1;
  if (q_call(sc->opts[start]).fd != opt_d_v)
    return_false(sc, NULL);
  o1 = sc->opts[start];
  q_func2(opc).d_v_f = q_func(o1).d_v_f;
  q_func2_arg(opc).gen = q_arg1(o1).gen;
  if ((q_call(sc->opts[start + 1]).fd == opt_d_v) &&
      (q_call(sc->opts[start + 2]).fd == opt_d_v))
    {
      opt_info *o2 = sc->opts[start + 2];
      o1 = sc->opts[start + 1];
      q_call(opc).fd = opt_d_ddd_fff1;
      q_func1(opc).d_v_f = q_func2(opc).d_v_f;
      q_func1_arg(opc).gen = q_func2_arg(opc).gen;
      q_func2(opc).d_v_f = q_func(o1).d_v_f;
      q_func2_arg(opc).gen = q_arg1(o1).gen;
      q_func3(opc).d_v_f = q_func(o2).d_v_f;
      q_func3_arg(opc).gen = q_arg1(o2).gen;
      sc->pc -= 3;
      return_true(sc, NULL);
    }
  q_call(opc).fd = opt_d_ddd_fff2; /* (* (d-v-func b) (d-v-func b) x) */
  q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
  q_func1(opc).fd = q_func1_arg(opc).q_call(o1).fd;
  return_true(sc, NULL);
}

/* d_ddd_ok moved to s7_optimizer_float.c */

/* -------- d_7pid -------- */

/* opt_d_7pid_ssf moved to s7_optimizer_float.c */

/* opt_d_7pid_ssf_nr moved to s7_optimizer_float.c */

/* opt_d_7pid_sss moved to s7_optimizer_float.c */

/* opt_d_7pid_ssc moved to s7_optimizer_float.c */

/* opt_d_7pid_sff moved to s7_optimizer_float.c */

/* opt_d_7pid_sff_fvset moved to s7_optimizer_float.c */

/* opt_d_7pid_sso moved to s7_optimizer_float.c */

/* opt_d_7pid_ss_ss moved to s7_optimizer_float.c */

/* opt_d_7pid_ssfo moved to s7_optimizer_float.c */

/* opt_d_7pid_ssfo_fv moved to s7_optimizer_float.c */

/* opt_d_7pid_ssfo_fv_nr moved to s7_optimizer_float.c */

/* opt_d_7pid_ssfo_fv_add_nr moved to s7_optimizer_float.c */

/* opt_d_7pid_ssfo_fv_sub_nr moved to s7_optimizer_float.c */

/* d_7pid_ssf_combinable moved to s7_optimizer_float.c */


/* d_7pid_ok moved to s7_optimizer_float.c */

/* -------- d_7pii -------- */
/* currently this can only be float_vector_ref_d_7pii (d_7pii is not exported at this time) */

/* opt_d_7pii_sss moved to s7_optimizer_float.c */

/* opt_d_7pii_sss_unchecked moved to s7_optimizer_float.c */

/* opt_d_7pii_scs moved to s7_optimizer_float.c */

/* opt_d_7pii_sff moved to s7_optimizer_float.c */

/* d_7pii_ok moved to s7_optimizer_float.c */

/* -------- d_7piid -------- */
/* currently only float_vector_set */

/* opt_d_7piid_sssf moved to s7_optimizer_float.c */

/* opt_d_7piid_sssc moved to s7_optimizer_float.c */

/* opt_d_7piid_scsf moved to s7_optimizer_float.c */

/* opt_d_7piid_sfff moved to s7_optimizer_float.c */

/* opt_d_7piid_sssf_unchecked moved to s7_optimizer_float.c */

/* d_7piid_ok moved to s7_optimizer_float.c */

/* -------- d_7piii -------- */
/* opt_d_7piii_ssss moved to s7_optimizer_float.c */

/* opt_d_7piii_ssss_unchecked moved to s7_optimizer_float.c */

/* d_7piii_ok moved to s7_optimizer_float.c */

/* -------- d_7piiid -------- */
/* opt_d_7piiid_ssssf moved to s7_optimizer_float.c */

/* opt_d_7piiid_ssssf_unchecked moved to s7_optimizer_float.c */

/* d_7piiid_ok moved to s7_optimizer_float.c */

/* opt_float_vector_set moved to s7_optimizer_float.c */


/* -------- d_vid -------- */
/* opt_d_vid_ssf moved to s7_optimizer_float.c */

/* opt_fmv moved to s7_optimizer_float.c */

/* d_vid_ok moved to s7_optimizer_float.c */

/* -------- d_vdd -------- */
/* opt_d_vdd_ff moved to s7_optimizer_float.c */

/* d_vdd_ok moved to s7_optimizer_float.c */

/* -------- d_dddd -------- */

/* opt_d_dddd_ffff moved to s7_optimizer_float.c */

/* d_dddd_ok moved to s7_optimizer_float.c */

/* -------- d_add|multiply|subtract_any ------- */
#define q_d_am_arg(o, i) o->v[i + 2]

/* opt_d_add_any_f moved to s7_optimizer_float.c */

/* opt_d_multiply_any_f moved to s7_optimizer_float.c */

/* d_add_any_ok moved to s7_optimizer_float.c */

/* -------- d_syntax -------- */
/* opt_set_d_d_f moved to s7_optimizer_float.c */

/* opt_set_d_d_fm moved to s7_optimizer_float.c */

/* d_syntax_ok moved to s7_optimizer_float.c */

/* d_implicit_ok moved to s7_optimizer_float.c */

/* -------------------------------- bool opts -------------------------------- */

/* opt_b_s moved to s7_optimizer_bool.c */

/* opt_bool_not_pair moved to s7_optimizer_bool.c */

/* -------- b_idp -------- */
/* opt_b_i_s moved to s7_optimizer_bool.c */
/* opt_b_i_f moved to s7_optimizer_bool.c */
/* opt_b_d_s moved to s7_optimizer_bool.c */
/* opt_b_d_f moved to s7_optimizer_bool.c */
/* opt_b_p_s moved to s7_optimizer_bool.c */
/* opt_b_p_f moved to s7_optimizer_bool.c */
/* opt_b_7p_s moved to s7_optimizer_bool.c */
/* opt_b_7p_s_not moved to s7_optimizer_bool.c */
/* opt_b_7p_f moved to s7_optimizer_bool.c */
/* opt_b_d_s_is_positive moved to s7_optimizer_bool.c */
/* opt_b_p_s_is_integer moved to s7_optimizer_bool.c */
/* opt_b_p_s_is_pair moved to s7_optimizer_bool.c */
/* opt_b_p_f_is_string moved to s7_optimizer_bool.c */
/* opt_b_7p_s_iter_at_end moved to s7_optimizer_bool.c */
/* opt_b_7p_f_not moved to s7_optimizer_bool.c */

/* opt_zero_mod moved to s7_optimizer_float.c */

bool just_ints(s7_scheme *sc, s7_pointer form)
{
  if (is_pair(form))
    return((just_ints(sc, car(form))) &&
	   (just_ints(sc, cdr(form))));
  return((!is_number(form)) || (is_t_integer(form)));
}

bool just_floats(s7_scheme *sc, s7_pointer form)
{
  if (is_pair(form))
    return((just_floats(sc, car(form))) &&
	   (just_floats(sc, cdr(form))));
  return((!is_number(form)) || (is_t_real(form)));
}

/* b_idp_ok moved to s7_optimizer_bool.c */

/* -------- b_pp -------- */
s7_pointer opt_arg_type(s7_scheme *sc, s7_pointer argp)
{
  const s7_pointer arg = car(argp);
  if (is_pair(arg))
    {
      if (is_symbol(car(arg)))
	{
	  if ((is_slot(global_slot(car(arg)))) &&
	      ((is_global(car(arg))) ||
	       (s7_t_slot(sc, car(arg)) == global_slot(car(arg)))))
	    {
	      const s7_pointer a_func = global_value(car(arg));
	      if (is_c_function(a_func))
		{
		  const s7_pointer sig = c_function_signature(a_func);
		  if (is_pair(sig))
		    {
		      if ((car(sig) == sc->is_integer_symbol) ||
			  ((is_pair(car(sig))) && (direct_memq(sc->is_integer_symbol, car(sig))))) /* multidim vector for example with too few indices */
			return(sc->is_integer_symbol);
		      if ((car(sig) == sc->is_float_symbol) ||
			  ((is_pair(car(sig))) && (direct_memq(sc->is_float_symbol, car(sig)))))
			return(sc->is_float_symbol);
		      if ((car(sig) == sc->is_complex_symbol) ||
			  ((is_pair(car(sig))) && (direct_memq(sc->is_complex_symbol, car(sig)))))
			return(sc->is_complex_symbol);
		      if ((car(sig) == sc->is_byte_symbol) ||
			  ((is_pair(car(sig))) && (direct_memq(sc->is_byte_symbol, car(sig)))))
			return(sc->is_integer_symbol);  /* or '(integer? byte)? */
		      if ((car(sig) == sc->is_real_symbol) ||
			  (car(sig) == sc->is_number_symbol))
			{
			  const int32_t start = sc->pc;
			  if (int_optimize(sc, argp))
			    {
			      sc->pc = start;
			      return(sc->is_integer_symbol);
			    }
			  if (float_optimize(sc, argp))
			    {
			      sc->pc = start;
			      return(sc->is_float_symbol);
			    }
			  sc->pc = start;
			}
 		      if (((car(arg) == sc->vector_ref_symbol) || (car(arg) == sc->hash_table_ref_symbol)) &&
			  (is_pair(cdr(arg))) && (is_normal_symbol(cadr(arg)))) /* (vector-ref) -> is_pair check */
			{
			  const s7_pointer v_slot = s7_slot(sc, cadr(arg)); /* (vector-ref not-a-var ...) -> is_slot check, not #<undefined> */
			  if (is_slot(v_slot))
			    {
			      const s7_pointer vec = slot_value(v_slot);
			      if (car(arg) == sc->vector_ref_symbol)
				{
				  if (is_int_vector(vec))     return(sc->is_integer_symbol);
				  if (is_float_vector(vec))   return(sc->is_float_symbol);
				  if (is_complex_vector(vec)) return(sc->is_complex_symbol);
				  if (is_byte_vector(vec))    return(sc->is_byte_symbol);
				  if (is_typed_t_vector(vec)) return(typed_vector_typer_symbol(sc, vec)); /* includes closure name ?? */
				}
			      else
				if ((is_hash_table(vec)) && (is_typed_hash_table(vec)) && (is_c_function(hash_table_value_typer(vec))))
				  return(c_function_symbol(hash_table_value_typer(vec)));
			    }}
		      return(car(sig)); /* we want the function's return type in this context */
		    }
		  return(sc->T);
		}
	      if ((is_quote(sc, car(arg))) && (is_pair(cdr(arg))))
		return(s7_type_of(sc, cadr(arg)));
	    }
	  {
	    s7_pointer arg_slot = s7_slot(sc, car(arg));
	    if ((is_slot(arg_slot)) &&
		(is_sequence(slot_value(arg_slot))))
	      {
		s7_pointer sig = s7_signature(sc, slot_value(arg_slot));
		if (is_pair(sig))
		  return(car(sig));
	      }}}
      else
	if ((car(arg) == sc->quote_function) && (is_pair(cdr(arg))))
	  return(s7_type_of(sc, cadr(arg)));
	else
	  if (is_c_function(car(arg)))
	    {
	      const s7_pointer sig = c_function_signature(car(arg));
	      if (is_pair(sig))
		return(car(sig));
	    }
      return(sc->T);
    }
  if (is_symbol(arg))
    {
      s7_pointer arg_slot = opt_simple_symbol(sc, arg);
      if (!arg_slot) return(sc->T);
      return(s7_type_of(sc, slot_value(arg_slot)));
    }
  return(s7_type_of(sc, arg));
}

/* opt_b_pp_sf moved to s7_optimizer_bool.c */
/* opt_b_pp_fs moved to s7_optimizer_bool.c */
/* opt_b_pp_ss moved to s7_optimizer_bool.c */
/* opt_b_pp_sc moved to s7_optimizer_bool.c */
/* opt_b_pp_sfo moved to s7_optimizer_bool.c */
/* opt_b_7pp_sf moved to s7_optimizer_bool.c */
/* opt_b_7pp_fs moved to s7_optimizer_bool.c */
/* opt_b_7pp_ss moved to s7_optimizer_bool.c */
/* opt_b_7pp_ss_lt moved to s7_optimizer_bool.c */
/* opt_b_7pp_ss_gt moved to s7_optimizer_bool.c */
/* opt_b_7pp_ss_char_lt moved to s7_optimizer_bool.c */
/* opt_b_7pp_sc moved to s7_optimizer_bool.c */
/* opt_b_7pp_sfo moved to s7_optimizer_bool.c */
bool opt_is_equal_sfo(opt_info *o) {return(s7_is_equal(o->sc, slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));}
bool opt_is_equivalent_sfo(opt_info *o) {return(is_equivalent_1(o->sc, slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p)), NULL));}
/* opt_b_pp_sf_char_eq moved to s7_optimizer_bool.c */
/* opt_b_7pp_ff moved to s7_optimizer_bool.c */
/* opt_b_pp_ff moved to s7_optimizer_bool.c */
/* opt_b_pp_ff_char_eq moved to s7_optimizer_bool.c */
/* opt_b_pp_fc_char_eq moved to s7_optimizer_bool.c */
/* opt_b_pp_fc moved to s7_optimizer_bool.c */
/* opt_b_7pp_fc moved to s7_optimizer_bool.c */

bool opt_car_equal_sf(opt_info *o)
{
  s7_pointer p = slot_value(q_arg2(o).p);
  return(s7_is_equal(o->sc, slot_value(q_arg1(o).p), (is_pair(p)) ? car(p) : g_car(o->sc, set_plist_1(o->sc, p))));
}

bool opt_car_equivalent_sf(opt_info *o)
{
  s7_pointer p = slot_value(q_arg2(o).p);
  return(is_equivalent_1(o->sc, slot_value(q_arg1(o).p), (is_pair(p)) ? car(p) : g_car(o->sc, set_plist_1(o->sc, p)), NULL));
}

/* opt_b_7pp_car_sf moved to s7_optimizer_bool.c */

/* opt_p_substring_uncopied_ssf moved to s7_optimizer_cell.c */

bool opt_substring_equal_sf(opt_info *o) {return(scheme_strings_are_equal(slot_value(q_arg1(o).p), opt_p_substring_uncopied_ssf(q_func2_arg(o).o1)));}

s7_pointer opt_p_p_s(opt_info *o);

/* b_pp_sf_combinable moved to s7_optimizer_bool.c */

/* opt_b_pp_ffo moved to s7_optimizer_bool.c */

/* opt_b_pp_ffo_is_eq moved to s7_optimizer_bool.c */

/* opt_b_7pp_ffo moved to s7_optimizer_bool.c */

/* opt_b_cadr_cadr moved to s7_optimizer_bool.c */

/* b_pp_ff_combinable moved to s7_optimizer_bool.c */

void check_b_types(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, bool (*fb)(opt_info *o))
{
  if (s7_b_pp_unchecked_function(s_func))
    {
      s7_pointer call_sig = c_function_signature(s_func);
      s7_pointer arg1_type = opt_arg_type(sc, cdr(expr));
      s7_pointer arg2_type = opt_arg_type(sc, cddr(expr));
      if ((cadr(call_sig) == arg1_type) &&                   /* not car(arg1_type) here: (string>? (string) (read-line)) */
	  (caddr(call_sig) == arg2_type))
	{
	  q_call(opc).fb = fb;
	  q_func(opc).b_pp_f = s7_b_pp_unchecked_function(s_func);
	}}
}

s7_pointer opt_p_c(opt_info *o);

/* b_pp_ok moved to s7_optimizer_bool.c */

/* -------- b_pi -------- */

/* opt_b_pi_fs moved to s7_optimizer_bool.c */
/* opt_b_pi_fs_num_eq moved to s7_optimizer_bool.c */
/* opt_b_pi_fc moved to s7_optimizer_bool.c */
/* opt_b_pi_ff moved to s7_optimizer_bool.c */

/* b_pi_ok moved to s7_optimizer_bool.c */

/* -------- b_dd -------- */
/* opt_b_dd_ss moved to s7_optimizer_bool.c */
/* opt_b_dd_ss_lt moved to s7_optimizer_bool.c */
/* opt_b_dd_ss_gt moved to s7_optimizer_bool.c */

/* opt_b_dd_sc moved to s7_optimizer_bool.c */
/* opt_b_dd_sc_lt moved to s7_optimizer_bool.c */
/* opt_b_dd_sc_geq moved to s7_optimizer_bool.c */
/* opt_b_dd_sc_eq moved to s7_optimizer_bool.c */

/* opt_b_dd_sf moved to s7_optimizer_bool.c */
/* opt_b_dd_fs moved to s7_optimizer_bool.c */
/* opt_b_dd_fs_gt moved to s7_optimizer_bool.c */
/* opt_b_dd_fc moved to s7_optimizer_bool.c */
/* opt_b_dd_fc_gt moved to s7_optimizer_bool.c */

/* opt_b_dd_ff moved to s7_optimizer_bool.c */

/* b_dd_ok moved to s7_optimizer_bool.c */

/* -------- b_ii -------- */
/* opt_b_ii_ss moved to s7_optimizer_bool.c */
/* opt_b_ii_ss_lt moved to s7_optimizer_bool.c */
/* opt_b_ii_ss_gt moved to s7_optimizer_bool.c */
/* opt_b_ii_ss_leq moved to s7_optimizer_bool.c */
/* opt_b_ii_ss_geq moved to s7_optimizer_bool.c */
/* opt_b_ii_ss_eq moved to s7_optimizer_bool.c */
/* opt_b_ii_sc moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_lt moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_leq moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_gt moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_geq moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_eq moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_lt_2 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_lt_1 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_lt_0 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_leq_0 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_gt_0 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_geq_0 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_eq_0 moved to s7_optimizer_bool.c */
/* opt_b_ii_sc_eq_1 moved to s7_optimizer_bool.c */

/* opt_b_7ii_ss moved to s7_optimizer_bool.c */
/* opt_b_7ii_sc moved to s7_optimizer_bool.c */
/* opt_b_7ii_sc_bit moved to s7_optimizer_bool.c */

/* opt_b_ii_ff moved to s7_optimizer_bool.c */

/* opt_b_ii_fs moved to s7_optimizer_bool.c */
/* opt_b_ii_sf moved to s7_optimizer_bool.c */
/* opt_b_ii_sf_eq moved to s7_optimizer_bool.c */
/* opt_b_ii_fc moved to s7_optimizer_bool.c */
/* opt_b_ii_fc_eq moved to s7_optimizer_bool.c */

/* b_ii_ok moved to s7_optimizer_bool.c */

/* -------- b_or|and -------- */
bool opt_and_bb(opt_info *o) {return((q_func(o).fb(q_arg1(o).o1)) && (q_b_func2_call(o)));}

#define q_bool_call(o, i) o->v[i + 3]

bool opt_and_any_b(opt_info *o)
{
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_bool_call(o, i).o1;
      if (!q_call(o1).fb(o1))
	return(false);
    }
  return(true);
}

bool opt_or_bb(opt_info *o) {return((q_func(o).fb(q_arg1(o).o1)) || (q_b_func2_call(o)));}

bool opt_or_any_b(opt_info *o)
{
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_bool_call(o, i).o1;
      if (q_call(o1).fb(o1))
	return(true);
    }
  return(false);
}

/* opt_b_or_and moved to s7_optimizer_bool.c */

/* opt_b_and moved to s7_optimizer_bool.c */
/* opt_b_or moved to s7_optimizer_bool.c */

/* ---------------------------------------- cell opts ---------------------------------------- */

/* opt_p_c moved to s7_optimizer_cell.c */
/* opt_p_s moved to s7_optimizer_cell.c */

/* opt_cell_not_pair moved to s7_optimizer_cell.c */

/* -------- p -------- */
#define is_opt_safe(P) ((optimize_op(P) >= OP_SAFE_C_S) && (!is_unknown_op(optimize_op(P))))

#define cf_call(Sc, expr, S_func, Num) \
   (((is_optimized(expr)) && (is_opt_safe(expr))) ? fn_proc(expr) : c_function_call(c_function_chooser(S_func)(Sc, S_func, Num, expr))) /* was ops=false 19-Mar-24 */

/* opt_p_f moved to s7_optimizer_cell.c */
/* opt_p_call moved to s7_optimizer_cell.c */

/* p_ok moved to s7_optimizer_cell.c */

/* -------- p_p -------- */
/* opt_p_p_c moved to s7_optimizer_cell.c */
/* opt_p_i_c moved to s7_optimizer_cell.c */
/* opt_p_7i_c moved to s7_optimizer_cell.c */
/* opt_p_d_c moved to s7_optimizer_cell.c */
/* opt_p_7d_c moved to s7_optimizer_cell.c */
/* opt_p_p_s moved to s7_optimizer_cell.c */
/* opt_p_p_s_abs moved to s7_optimizer_cell.c */
/* opt_p_p_s_random moved to s7_optimizer_cell.c */
/* opt_p_p_s_random_wrapped moved to s7_optimizer_cell.c */
/* opt_p_p_s_cdr moved to s7_optimizer_cell.c */
/* opt_p_p_f moved to s7_optimizer_cell.c */
/* opt_p_p_f1 moved to s7_optimizer_cell.c */
/* opt_p_p_f_exp moved to s7_optimizer_cell.c */
/* opt_p_7d_c_random moved to s7_optimizer_cell.c */
/* opt_p_p_s_iterate moved to s7_optimizer_cell.c */
/* opt_p_p_f_iterate moved to s7_optimizer_cell.c */
/* opt_p_z_f_magnitude moved to s7_optimizer_cell.c */
/* opt_p_p_f_string_to_number moved to s7_optimizer_cell.c */
/* opt_p_p_s_iterate_unchecked moved to s7_optimizer_cell.c */
/* string_iterate built-in here if iterator_sequence is a string is about 12% faster, but currently we can have an unchecked iterator
 *   that changes sequence type (via (set! L1 L2) where L1 and L2 are both iterators)
 */


/* opt_p_p_fvref moved to s7_optimizer_cell.c */
/* opt_p_p_ivref moved to s7_optimizer_cell.c */
/* opt_p_p_vref moved to s7_optimizer_cell.c */

bool p_p_f_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fp == opt_p_p_s)
	{
	  q_func(opc).p_p_f = q_func1(o1).p_p_f;
	  q_arg1(opc).p = q_arg1(o1).p;
	  q_call(opc).fp = opt_p_p_f1;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

/* opt_p_call_f moved to s7_optimizer_cell.c */
/* opt_p_call_s moved to s7_optimizer_cell.c */
/* opt_p_call_c moved to s7_optimizer_cell.c */

/* p_p_ok moved to s7_optimizer_cell.c */

/* -------- p_i -------- */
/* opt_p_i_s moved to s7_optimizer_cell.c */
/* opt_p_i_f moved to s7_optimizer_cell.c */
/* opt_p_i_f_intc moved to s7_optimizer_cell.c */

/* p_i_ok moved to s7_optimizer_cell.c */

/* -------- p_ii -------- */
/* opt_p_ii_ss moved to s7_optimizer_cell.c */
/* opt_p_ii_fs moved to s7_optimizer_cell.c */
/* opt_p_ii_ff_divide moved to s7_optimizer_cell.c */

/* opt_p_ii_ff moved to s7_optimizer_cell.c */

/* p_ii_ok moved to s7_optimizer_cell.c */

/* -------- p_d -------- */
/* opt_p_d_s moved to s7_optimizer_cell.c */
/* opt_p_d_f moved to s7_optimizer_cell.c */

/* p_d_ok moved to s7_optimizer_cell.c */

/* -------- p_dd -------- */
/* opt_p_dd_sc moved to s7_optimizer_cell.c */
/* opt_p_dd_cs moved to s7_optimizer_cell.c */
/* opt_p_dd_cc moved to s7_optimizer_cell.c */

/* p_dd_ok moved to s7_optimizer_cell.c */

/* -------- p_pi -------- */
/* opt_p_pi_ss moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_sref moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_sref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_vref moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_vref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_fvref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_cvref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_ivref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_fvref_direct_wrapped moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_ivref_direct_wrapped moved to s7_optimizer_cell.c */
/* opt_p_pi_ss_pref moved to s7_optimizer_cell.c */
/* opt_p_pi_sc moved to s7_optimizer_cell.c */
/* opt_p_pi_sc_pref moved to s7_optimizer_cell.c */
/* opt_p_pi_sf moved to s7_optimizer_cell.c */
/* opt_p_pi_sf_sref moved to s7_optimizer_cell.c */
/* opt_p_pi_sf_sref_direct moved to s7_optimizer_cell.c */
/* opt_p_pi_fc moved to s7_optimizer_cell.c */

/* use a unique name (in this code) for this use of denominator -- this is a kludge -- we don't have anywhere in the slot
 *   to store the loop end, but the slot_value can be a small_int (or any unheaped integer), so we're assuming there
 *   aren't collisions?  Each use is a single (uncomplicated) do loop, set up before each call?
 */
#if S7_DEBUGGING
static s7_pointer check_loop_end_ref(s7_scheme *sc, s7_pointer p, const char *func, int32_t line)
{
  uint8_t typ = type_unchecked(T_Slt(p));
  if (!has_loop_end(p)) complain(sc, "%s%s[%d]: loop_end not set, %s (%s)%s\n", p, func, line, typ);
  return(T_Int(slot_value(p)));
}
#define loop_end(A) denominator(check_loop_end_ref(sc, A, __func__, __LINE__))
#else
#define loop_end(A) denominator(T_Int(slot_value(A)))
#endif
#define set_loop_end(A, B) set_denominator(T_Int(slot_value(A)), B)

void check_unchecked(s7_scheme *sc, s7_pointer obj, s7_pointer slot, opt_info *opc, s7_pointer expr)
{
  switch (type(obj)) /* can't use funcs here (q_func(o).p_pi_f et al) because there are so many, and copy depends on this choice */
    {
    case T_STRING:
      if (((!expr) || (car(expr) == sc->string_ref_symbol)) && (loop_end(slot) <= string_length(obj)))
	q_func(opc).p_pi_f = string_ref_p_pi_direct;
      break;
    case T_BYTE_VECTOR:
      if (((!expr) || (car(expr) == sc->byte_vector_ref_symbol) || (car(expr) == sc->vector_ref_symbol)) &&
	  (loop_end(slot) <= byte_vector_length(obj)))
	q_func(opc).p_pi_f = byte_vector_ref_p_pi_direct;
      break;
    case T_VECTOR:
      if (((!expr) || (car(expr) == sc->vector_ref_symbol)) && (loop_end(slot) <= vector_length(obj)))
	q_func(opc).p_pi_f = t_vector_ref_p_pi_direct;
      break;
    case T_FLOAT_VECTOR:
      if (((!expr) || (car(expr) == sc->float_vector_ref_symbol) || (car(expr) == sc->vector_ref_symbol)) &&
	  (loop_end(slot) <= vector_length(obj)))
	q_func(opc).p_pi_f = float_vector_ref_p_pi_direct;
      break;
    case T_COMPLEX_VECTOR:
      if (((!expr) || (car(expr) == sc->complex_vector_ref_symbol) || (car(expr) == sc->vector_ref_symbol)) &&
	  (loop_end(slot) <= vector_length(obj)))
	q_func(opc).p_pi_f = complex_vector_ref_p_pi_direct;
      break;
    case T_INT_VECTOR:
      if (((!expr) || (car(expr) == sc->int_vector_ref_symbol) || (car(expr) == sc->vector_ref_symbol)) &&
	  (loop_end(slot) <= vector_length(obj)))
	q_func(opc).p_pi_f = int_vector_ref_p_pi_direct;
      break;
    }
}

void fixup_p_pi_ss(opt_info *opc)
{
  q_call(opc).fp = (q_func(opc).p_pi_f == string_ref_p_pi_unchecked) ? opt_p_pi_ss_sref :
    ((q_func(opc).p_pi_f == string_ref_p_pi_direct) ? opt_p_pi_ss_sref_direct :
     ((q_func(opc).p_pi_f == t_vector_ref_p_pi_unchecked) ? opt_p_pi_ss_vref :
      ((q_func(opc).p_pi_f == float_vector_ref_p_pi_direct) ? opt_p_pi_ss_fvref_direct :
       ((q_func(opc).p_pi_f == complex_vector_ref_p_pi_direct) ? opt_p_pi_ss_cvref_direct :
	((q_func(opc).p_pi_f == int_vector_ref_p_pi_direct) ? opt_p_pi_ss_ivref_direct :
	 ((q_func(opc).p_pi_f == t_vector_ref_p_pi_direct) ? opt_p_pi_ss_vref_direct :
	  ((q_func(opc).p_pi_f == list_ref_p_pi_unchecked) ? opt_p_pi_ss_pref : opt_p_pi_ss)))))));
}

/* p_pi_ok moved to s7_optimizer_cell.c */

/* opt_p_pi_fco moved to s7_optimizer_cell.c */

bool p_pi_fc_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fp == opt_p_p_s)
	{
	  q_func1(opc).p_p_f = q_func1(o1).p_p_f;
	  q_arg1(opc).p = q_arg1(o1).p;
	  q_call(opc).fp = opt_p_pi_fco;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

/* -------- p_pp -------- */
/* opt_p_pp_ss moved to s7_optimizer_cell.c */
/* opt_p_pp_sc moved to s7_optimizer_cell.c */
static s7_pointer opt_p_pp_slot_ref(opt_info *o) {return(slot_value(q_arg1(o).p));} /* not in s7test timp (set! sum (+ sum (* i (L2 'a)))) */
/* opt_p_pp_cs moved to s7_optimizer_cell.c */
/* opt_p_pp_sf moved to s7_optimizer_cell.c */
/* opt_p_pp_fs moved to s7_optimizer_cell.c */
/* opt_p_pp_fc moved to s7_optimizer_cell.c */
/* opt_p_pp_cc moved to s7_optimizer_cell.c */
/* opt_p_pp_cc_make_list moved to s7_optimizer_cell.c */
s7_pointer opt_set_car_pp_ss(opt_info *o) {return(inline_set_car(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
/* opt_p_pp_ss_href moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_add moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_sub moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_mul moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_set_car moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_set_cdr moved to s7_optimizer_cell.c */
/* opt_p_pp_sf_href moved to s7_optimizer_cell.c */
/* opt_p_pp_fs_vref moved to s7_optimizer_cell.c */
/* opt_p_pp_fs_cons moved to s7_optimizer_cell.c */
/* opt_p_pp_fs_add moved to s7_optimizer_cell.c */
/* opt_p_pp_fs_sub moved to s7_optimizer_cell.c */

/* opt_p_pp_ss_lref moved to s7_optimizer_cell.c */

/* opt_p_pp_sf_lref moved to s7_optimizer_cell.c */

/* opt_p_pp_ff moved to s7_optimizer_cell.c */

s7_pointer opt_p_pp_ff_add_mul_mul_1(opt_info *o, bool add_case) /* (+|- (* x1 x2) (* x3 x4)) */
{
  opt_info *o1 = q_func2_arg(o).o1, *o2 = q_func3_arg(o).o1;
  s7_pointer x4;
  s7_scheme *sc = o->sc;
  const s7_pointer x1 = slot_value(q_arg1(o1).p);
  s7_pointer x3 = slot_value(q_arg1(o2).p);
  const s7_pointer x2 = q_func1(o1).fp(q_func1_arg(o1).o1);
  if ((is_t_real(x2)) && (is_t_real(x1)) && (is_t_real(x3)))
    {
      s7_double r2 = real(x2);
      x4 = q_func1(o2).fp(q_func1_arg(o2).o1);
      if (is_t_real(x4))
	return(make_real(sc, (add_case) ? ((real(x1) * r2) + (real(x3) * real(x4))) : ((real(x1) * r2) - (real(x3) * real(x4)))));
      gc_protect_via_stack_no_let(sc, x2);
    }
  else
    {
      gc_protect_via_stack_no_let(sc, x2);
      x4 = q_func1(o2).fp(q_func1_arg(o2).o1);
    }
  set_gc_protected2(sc, x4);
  set_gc_protected2(sc, multiply_p_pp_wrapped(sc, x3, x4));
  set_gc_protected1(sc, multiply_p_pp_wrapped(sc, x1, x2));
  x3 = (add_case) ? add_p_pp(sc, gc_protected1(sc), gc_protected2(sc)) : subtract_p_pp(sc, gc_protected1(sc), gc_protected2(sc));
  unstack_gc_protect(sc);
  return(x3);
}

/* opt_p_pp_ff_add_mul_mul moved to s7_optimizer_cell.c */
/* opt_p_pp_ff_sub_mul_mul moved to s7_optimizer_cell.c */

void check_opc_vector_wraps(opt_info *opc)
{
  if (q_func3(opc).fp == opt_p_pi_ss_ivref_direct) q_func3(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func3(opc).fp == opt_p_pi_ss_fvref_direct) q_func3(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_ivref_direct) q_func2(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_fvref_direct) q_func2(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
}

void use_slot_ref(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol)
{
  s7_pointer slot = symbol_to_local_slot(sc, symbol, T_Let(let));
  if (is_slot(slot))
    {
      q_arg1(opc).p = slot;
      q_call(opc).fp = opt_p_pp_slot_ref;
    }
}

/* opt_p_unlet_ref moved to s7_optimizer_cell.c */
/* opt_p_rootlet_ref moved to s7_optimizer_cell.c */

bool opt_unlet_rootlet_ref(s7_scheme *sc, opt_info *opc, s7_pointer arg1, s7_pointer sym, s7_pointer expr)
{
  if (car(arg1) == sc->rootlet_symbol)
    {
      if (!is_slot(global_slot(sym)))
	{
	  q_call(opc).fp = opt_p_c;
	  q_arg1(opc).p = sc->undefined;
	  return_true(sc, expr);
	}}
  q_call(opc).fp = (car(arg1) == sc->rootlet_symbol) ? opt_p_rootlet_ref : opt_p_unlet_ref;
  q_arg1(opc).p = (car(arg1) == sc->unlet_symbol) ? initial_value(sym) : sym;
  return_true(sc, expr);
}

/* p_pp_ok moved to s7_optimizer_cell.c */

/* -------- p_call_pp -------- */
/* opt_p_call_ff moved to s7_optimizer_cell.c */

/* opt_p_call_fs moved to s7_optimizer_cell.c */

/* opt_p_call_sf moved to s7_optimizer_cell.c */

/* opt_p_call_fc moved to s7_optimizer_cell.c */

/* opt_p_call_cc moved to s7_optimizer_cell.c */
/* opt_p_call_sc moved to s7_optimizer_cell.c */
/* opt_p_call_ss moved to s7_optimizer_cell.c */

void check_opc_vector_wraps_1(opt_info *opc)
{
  if (q_func1(opc).fp == opt_p_pi_ss_ivref_direct) q_func1(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func1(opc).fp == opt_p_pi_ss_fvref_direct) q_func1(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_ivref_direct) q_func2(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_fvref_direct) q_func2(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
}

/* p_call_pp_ok moved to s7_optimizer_cell.c */

/* -------- p_pip --------*/

/* opt_p_pip_ssf moved to s7_optimizer_cell.c */

/* opt_p_pip_ssf_sset moved to s7_optimizer_cell.c */

/* opt_p_pip_ssf_vset moved to s7_optimizer_cell.c */

/* opt_p_pip_sss moved to s7_optimizer_cell.c */

/* opt_p_pip_sss_vset moved to s7_optimizer_cell.c */

/* opt_p_pip_ssc moved to s7_optimizer_cell.c */

/* opt_p_pip_sff moved to s7_optimizer_cell.c */

/* opt_p_pip_sff_lset moved to s7_optimizer_cell.c */

/* opt_p_pip_sso moved to s7_optimizer_cell.c */

/* opt_p_pip_ssf1 moved to s7_optimizer_cell.c */

bool p_pip_ssf_combinable(s7_scheme *sc, opt_info *opc, int32_t start)
{
  opt_info *o1;
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fp == opt_p_pi_ss)              || (q_call(o1).fp == opt_p_pi_ss_sref)        || (q_call(o1).fp == opt_p_pi_ss_vref) ||
	  (q_call(o1).fp == opt_p_pi_ss_sref_direct)  || (q_call(o1).fp == opt_p_pi_ss_vref_direct) || (q_call(o1).fp == opt_p_pi_ss_fvref_direct) ||
	  (q_call(o1).fp == opt_p_pi_ss_ivref_direct) || (q_call(o1).fp == opt_p_pi_ss_pref))
	{
	  q_func(opc).p_pip_f = q_func(opc).p_pip_f;
	  q_func3(opc).p_pi_f = q_func(o1).p_pi_f;
	  q_arg3(opc).p = q_arg1(o1).p;
	  q_arg4(opc).p = q_arg2(o1).p;
	  q_call(opc).fp = opt_p_pip_sso;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  o1 = sc->opts[start];
  if (q_call(o1).fp != opt_p_p_f)
    return_false(sc, NULL);
  q_func1(opc).p_p_f = q_func1(o1).p_p_f;
  q_func2_arg(opc).o1 = sc->opts[start + 1];
  q_func2(opc).fp = q_call(sc->opts[start + 1]).fp;
  q_call(opc).fp = opt_p_pip_ssf1;
  return_true(sc, NULL);
}

/* p_pip_ok moved to s7_optimizer_cell.c */

/* -------- p_piip -------- */

/* opt_p_piip_sssf moved to s7_optimizer_cell.c */

static s7_pointer vector_set_piip_sssf_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  s7_pointer val = q_p_func2_call(o);
  vector_element(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))) = val;
  return(val);
}

/* opt_p_piip_sssc moved to s7_optimizer_cell.c */

/* opt_p_piip_sfff moved to s7_optimizer_cell.c */

bool p_piip_to_sx(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp, s7_pointer obj)
{
  s7_pointer ind1_slot;
  s7_pointer ind2_slot = opt_integer_symbol(sc, car(indexp2));
  if (!ind2_slot) return_false(sc, indexp1); /* normally expr, indexp1 has more context than indexp2 */
  q_arg3(opc).p = ind2_slot;
  ind1_slot = opt_integer_symbol(sc, car(indexp1));
  if (ind1_slot)
    {
      q_arg2(opc).p = ind1_slot;
      if ((is_symbol(car(valp))) ||
	  (is_unquoted_pair(sc, car(valp))))
	{
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, valp))
	    return_false(sc, indexp1);
	  q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	  q_call(opc).fp = opt_p_piip_sssf;
	  if ((is_t_vector(obj)) &&
	      (loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
	      (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))))
	    q_call(opc).fp = vector_set_piip_sssf_unchecked;
	  return_true(sc, NULL);
	}
      q_call(opc).fp = opt_p_piip_sssc;
      q_arg4(opc).p = (is_pair(car(valp))) ? cadar(valp) : car(valp);
      return_true(sc, NULL);
    }
  q_func2_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, indexp1))
    {
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, indexp2))
	{
	  q_func1_arg(opc).o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, valp))
	    {
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
	      q_call(opc).fp = opt_p_piip_sfff;
	      return_true(sc, NULL);
	    }}}
  return_false(sc, indexp1);
}

/* p_piip_ok moved to s7_optimizer_cell.c */

/* -------- p_pii -------- */
/* opt_p_pii_sss moved to s7_optimizer_cell.c */

/* opt_p_pii_sff moved to s7_optimizer_cell.c */

s7_pointer vector_ref_pii_sss_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  return(vector_element(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))));
}

/* p_pii_ok moved to s7_optimizer_cell.c */

/* -------- p_ppi -------- */
/* opt_p_ppi_psf moved to s7_optimizer_cell.c */
/* opt_p_ppi_psf_cpos moved to s7_optimizer_cell.c */

/* p_ppi_ok moved to s7_optimizer_cell.c */

/* -------- p_ppp -------- */

/* opt_p_ppp_ssf moved to s7_optimizer_cell.c */
/* opt_p_ppp_hash_table_increment moved to s7_optimizer_cell.c */
/* opt_p_ppp_sfs moved to s7_optimizer_cell.c */
/* opt_p_ppp_scs moved to s7_optimizer_cell.c */
/* opt_p_ppp_sss moved to s7_optimizer_cell.c */
/* opt_p_ppp_sss_mul moved to s7_optimizer_cell.c */
/* opt_p_ppp_sss_hset moved to s7_optimizer_cell.c */
/* opt_p_ppp_ssc moved to s7_optimizer_cell.c */
s7_pointer opt_list_3c(opt_info *o) {s7_scheme *sc = o->sc; return(list_3(sc, q_arg1(o).p, q_arg2(o).p, q_arg3(o).p));}

/* opt_p_ppp_sff moved to s7_optimizer_cell.c */

/* opt_p_ppp_fff moved to s7_optimizer_cell.c */

/* opt_p_ppc_slot_set moved to s7_optimizer_cell.c */
/* opt_p_pps_slot_set moved to s7_optimizer_cell.c */
/* opt_p_ppf_slot_set moved to s7_optimizer_cell.c */

bool use_ppc_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer value) /* timp tmisc */
{
  s7_pointer slot = lookup_slot_with_let(sc, symbol, let);
  if ((is_slot(slot)) && (!is_immutable(slot)))
    {
      q_arg2(opc).p = slot;
      q_arg3(opc).p = value;
      q_call(opc).fp = opt_p_ppc_slot_set;
      return(true);
    }
  return(false);
}

bool use_pps_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer val_slot) /* timp tref */
{
  s7_pointer slot = lookup_slot_with_let(sc, symbol, let);
  if ((is_slot(slot)) && (!is_immutable(slot)))
    {
      q_arg2(opc).p = slot;
      q_arg3(opc).p = val_slot;
      q_call(opc).fp = opt_p_pps_slot_set;
      return(true);
    }
  return(false);
}

bool use_ppf_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol) /* timp */
{
  s7_pointer slot = lookup_slot_with_let(sc, symbol, let);
  if ((is_slot(slot)) && (!is_immutable(slot)))
    {
      q_arg2(opc).p = slot;
      q_call(opc).fp = opt_p_ppf_slot_set;
      return(true);
    }
  return(false);
}

/* p_ppp_ok moved to s7_optimizer_cell.c */

/* -------- p_call_ppp -------- */
/* opt_p_call_sss moved to s7_optimizer_cell.c */

/* opt_p_call_ccs moved to s7_optimizer_cell.c */

/* opt_p_call_scs moved to s7_optimizer_cell.c */

/* opt_p_call_css moved to s7_optimizer_cell.c */

/* opt_p_call_ssf moved to s7_optimizer_cell.c */

/* opt_p_call_ppp moved to s7_optimizer_cell.c */

/* p_call_ppp_ok moved to s7_optimizer_cell.c */

/* -------- p_call_any -------- */
#define p_call_o1 3
#define q_p_call_f(o)      o->v[2]
#define q_p_call_arg(o, i) o->v[i]

/* opt_p_call_any moved to s7_optimizer_cell.c */

/* opt_p_call_4g moved to s7_optimizer_cell.c */

/* p_call_any_ok moved to s7_optimizer_cell.c */

/* -------- p_fx_any -------- */

/* opt_p_fx_any moved to s7_optimizer_cell.c */
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);

/* p_fx_any_ok moved to s7_optimizer_cell.c */

/* -------- p_implicit -------- */

/* p_implicit_ok moved to s7_optimizer_cell.c */

/* -------- cell_quote -------- */
/* opt_cell_quote moved to s7_optimizer_cell.c */

/* -------- cell_set -------- */
/* opt_set_p_p_f moved to s7_optimizer_cell.c */

/* opt_set_p_p_f_with_setter moved to s7_optimizer_cell.c */

s7_pointer opt_set_input_port_string_p_p_f(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o); /* the string */
  s7_pointer port = slot_value(q_arg2(o).p);
  if (!is_input_port(port)) wrong_type_error_nr(o->sc, o->sc->port_string_symbol, 1, port, an_input_port_string);
  set_input_port_string(o->sc, port, val);
  return(val);
}

s7_pointer opt_set_output_port_string_p_p_f(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o); /* the string */
  s7_pointer port = slot_value(q_arg2(o).p);
  if (!is_output_port(port)) wrong_type_error_nr(o->sc, o->sc->port_string_symbol, 1, port, an_input_port_string);
  set_output_port_string(o->sc, port, val);
  return(val);
}

/* opt_set_p_i_s moved to s7_optimizer_cell.c */

/* opt_set_p_i_f moved to s7_optimizer_cell.c */
/* here and below (opt_set_p_d_f), the mutable versions are not safe, and are very tricky to make safe.  First if a variable is set twice,
 *  in the body, as in (do (...) (... (set! buffix (+ 1 buffix)) (if (>= buffix fftsize) (set! buffix 0)))) from pvoc.scm,
 *  if the first set! is opt_set_p_i_fm (see tmp) (buffix is assumed mutable), the second sets it to built-in immutable zero, so the next time around loop,
 *  the set_integer is direct so now built-in 0 == 128 (yet still prints itself as "0").  Also if a mutable variable is stored,
 * (define (f2) (let ((v (vector 0 0 0)) (y 1.0)) (do ((i 0 (+ i 1))) ((= i 3) v) (set! y (+ y 1.0)) (vector-set! v i y))))
 * (f2) -> #(4.0 4.0 4.0).  Maybe safe if body has just one statement?
 */

/* opt_set_p_d_s moved to s7_optimizer_cell.c */

/* opt_set_p_d_f moved to s7_optimizer_cell.c */

/* opt_set_p_d_f_sf_add moved to s7_optimizer_cell.c */

/* opt_set_p_d_fm_sf_add moved to s7_optimizer_cell.c */

/* opt_set_p_d_f_mm_add moved to s7_optimizer_cell.c */

/* opt_set_p_d_f_mm_subtract moved to s7_optimizer_cell.c */

/* opt_set_p_c moved to s7_optimizer_cell.c */

/* opt_set_p_i_fo moved to s7_optimizer_cell.c */

/* opt_set_p_i_fo_add moved to s7_optimizer_cell.c */

/* opt_set_p_i_fo1 moved to s7_optimizer_cell.c */

/* opt_set_p_i_fo1_add moved to s7_optimizer_cell.c */

bool set_p_i_f_combinable(s7_scheme *sc, opt_info *opc)
{
  /* arg1 is set already */
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fi == opt_i_ii_ss) ||
	  (q_call(o1).fi == opt_i_ii_ss_add))
	{
	  q_func(opc).i_ii_f = q_func(o1).i_ii_f;
	  q_arg2(opc).p = q_arg1(o1).p;
	  q_arg3(opc).p = q_arg2(o1).p;
	  q_call(opc).fp = (q_call(o1).fi == opt_i_ii_ss_add) ? opt_set_p_i_fo_add : opt_set_p_i_fo;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}
      if ((q_call(o1).fi == opt_i_ii_sc) || (q_call(o1).fi == opt_i_ii_sc_add) || (q_call(o1).fi == opt_i_ii_sc_sub))
	{
	  q_func(opc).i_ii_f = q_func(o1).i_ii_f;
	  q_arg2(opc).p = q_arg1(o1).p;
	  q_arg3(opc).i = q_arg2(o1).i;
	  q_call(opc).fp = (q_call(o1).fi == opt_i_ii_sc_add) ? opt_set_p_i_fo1_add : opt_set_p_i_fo1;
	  /* opt_if_nbp: opt_set_p_i_fo1_add b/shoot */
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

bool set_p_d_f_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 3) &&
      (opc == sc->opts[sc->pc - 4]))
    {
      opt_info *o1 = sc->opts[sc->pc - 3];
      if ((q_call(o1).fd == opt_d_mm_fff) &&
	  ((q_func(o1).d_dd_f == add_d_dd) || (q_func(o1).d_dd_f == subtract_d_dd)))
	{
	  opt_info *o2 = sc->opts[sc->pc - 2];
	  q_call(opc).fp = (q_func(o1).d_dd_f == add_d_dd) ? opt_set_p_d_f_mm_add : opt_set_p_d_f_mm_subtract;
	  q_arg1(opc).p = q_arg1(o2).p;
	  q_arg2(opc).p = q_arg2(o2).p;
	  q_arg3(opc).p = q_arg3(o2).p;
	  o1 = sc->opts[sc->pc - 1];
	  q_arg4(opc).p = q_arg1(o1).p;
	  q_func2_arg(opc).p = q_arg2(o1).p;
	  q_func3_arg(opc).p = q_arg3(o1).p;
	  sc->pc -= 3;
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

bool is_some_number(s7_scheme *sc, const s7_pointer tp)
{
  return((tp == sc->is_integer_symbol) ||
	 (tp == sc->is_float_symbol) ||
	 (tp == sc->is_real_symbol) ||
	 (tp == sc->is_complex_symbol) ||
	 (tp == sc->is_number_symbol) ||
	 (tp == sc->is_byte_symbol) ||
	 (tp == sc->is_rational_symbol));
}

bool check_type_uncertainty(s7_scheme *sc, s7_pointer target, s7_pointer expr, opt_info *opc, int32_t start_pc)
{
  const s7_pointer code = sc->code;
  /* if we're optimizing do, sc->code is (sometimes) ((vars...) (end...) expr) where expr is the do body, but it can also be for-each etc */

  /* maybe the type uncertainty is not a problem */
  if ((is_pair(code)) &&      /* t101-14: (vector-set! !v! 0 (do ((x (list 1 2 3) (cdr x)) (j -1)) ((null? x) j) (set! j (car x)))) */
      (is_pair(car(code))) &&
      (is_pair(cdr(code))) && /* weird that code sometimes has nothing to do with expr -- tree_memq below for reality check */
      (is_pair(cadr(code))))
    {
      s7_int counts;
      if ((!has_low_count(code)) && /* only set below */
	  (s7_tree_memq(sc, expr, code)))
	{
	  if (is_pair(caar(code)))
	    {
	      counts = tree_count(sc, target, car(code), 0) +
		       tree_count(sc, target, caadr(code), 0) +
	               tree_count(sc, target, cddr(code), 0);
	      for (s7_pointer vars = car(code); is_pair(vars); vars = cdr(vars))
		{
		  const s7_pointer binding = car(vars);
		  if ((is_proper_list_2(sc, binding)) &&
		      (car(binding) == target))
		    counts--;
		}}
	  else counts = tree_count(sc, target, code, 0);
	}
      else counts = 2;
      /* can be from lambda: (lambda (n)...): ((n) (set! sum (+ sum n))) etc */
      if (counts <= 2)
	{
	  set_has_low_count(code);
	  sc->pc = start_pc;
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      /* fprintf(stderr, "%d: %s %s\n", __LINE__, display(expr), display(target)); */
	      q_call(opc).fp = opt_set_p_p_f;
	      q_func1_arg(opc).o1 = sc->opts[start_pc];
	      q_func1(opc).fp = q_call(sc->opts[start_pc]).fp;
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

s7_pointer opt_starlet_set(opt_info *o)
{
  s7_pointer val = q_func(o).fp(q_arg2(o).o1);
  return(starlet_set_1(o->sc, q_arg1(o).p, val));
}

s7_pointer opt_starlet_set_i(opt_info *o)
{
  return(starlet_set_1(o->sc, q_arg1(o).p, q_arg2(o).p));
}

s7_pointer list_increment_p_pip_unchecked(opt_info *o)
{
  s7_scheme *sc = o->sc;
  s7_pointer num = slot_value(q_arg2(o).p), lst, p;
  s7_int index = integer(num);
  if ((index < 0) || (index > sc->max_list_length)) list_set_index_check_nr(sc, index);
  lst = slot_value(q_arg1(o).p);
  p = lst;
  for (s7_int i = 0; ((is_pair(p)) && (i < index)); i++, p = cdr(p));
  if (!is_pair(p))
    {
      if (is_null(p))
	out_of_range_error_nr(sc, sc->list_set_symbol, int_two, wrap_integer(sc, index), it_is_too_large_string);
      wrong_type_error_nr(sc, sc->list_set_symbol, 1, lst, a_proper_list_string);
    }
  {
    s7_pointer value = g_add_xi(sc, car(p), integer(q_arg3(o).p), index);
    set_car(p, value);
    return(value);
  }
}

/* opt_cell_set moved to s7_optimizer_cell.c */


/* -------- cell_begin -------- */
#define q_begin_arg(o, i) o->v[i + 2]

s7_pointer opt_begin_p(opt_info *o)
{
  opt_info *o1;
  s7_int i, len = q_arg1(o).i;            /* len = 1 if 2 exprs, etc */
  for (i = 0; i < len; i++)
    {
      o1 = q_begin_arg(o, i).o1;
      q_call(o1).fp(o1);
    }
  o1 = q_begin_arg(o, i).o1;
  return(q_call(o1).fp(o1));
}

s7_pointer opt_begin_p_1(opt_info *o)
{
  q_func(o).fp(q_arg2(o).o1);
  return(q_p_func1_call(o));
}

void oo_idp_nr_fixup(opt_info *start)
{
  if (q_call(start).fp == d_to_p)
    {
      q_call(start).fp = d_to_p_nr;
      if (q_temp(start).fd == opt_d_7pid_ssf)
	q_call(start).fp = opt_d_7pid_ssf_nr;
      else
	if (q_temp(start).fd == opt_d_7pid_ssfo_fv)
	  {
	    q_call(start).fp = opt_d_7pid_ssfo_fv_nr;
	    if (q_func2(start).d_dd_f == add_d_dd)
	      q_call(start).fp = opt_d_7pid_ssfo_fv_add_nr;
	    else
	      if (q_func2(start).d_dd_f == subtract_d_dd)
		q_call(start).fp = opt_d_7pid_ssfo_fv_sub_nr;
	  }}
  else
    if (q_call(start).fp == i_to_p)
      q_call(start).fp = i_to_p_nr;
}

/* opt_cell_begin moved to s7_optimizer_cell.c */

/* -------- cell_when|unless -------- */

#define q_when_body_len(o) o->v[1]
#define q_when_test_arg(o) o->v[3]
#define q_when_test_func(o) o->v[4]
#define q_when_test_call(o) o->v[4].fb(o->v[3].o1)
#define q_when_body(o, i) o->v[i + 5]
#define q_when_p1_call(o) o->v[6].fp(o->v[5].o1)
#define q_when_p1_func(o) o->v[6]
#define q_when_p1_arg(o) o->v[5]
#define q_when_p2_call(o) o->v[8].fp(o->v[7].o1)
#define q_when_p2_func(o) o->v[8]
#define q_when_p2_arg(o) o->v[7]

s7_pointer opt_when_p_2(opt_info *o)
{
  if (q_when_test_call(o))
    {
      q_when_p1_call(o);
      return(q_when_p2_call(o));
    }
  return(o->sc->unspecified);
}

s7_pointer opt_when_p(opt_info *o)
{
  if (q_when_test_call(o))
    {
      s7_int i, len = q_when_body_len(o).i - 1;
      opt_info *o1;
      for (i = 0; i < len; i++)
	{
	  o1 = q_when_body(o, i).o1;
	  q_call(o1).fp(o1);
	}
      o1 = q_when_body(o, i).o1;
      return(q_call(o1).fp(o1));
    }
  return(o->sc->unspecified);
}

s7_pointer opt_when_p_1(opt_info *o)
{
  opt_info *o1;
  if (!q_when_test_call(o))
    return(o->sc->unspecified);
  o1 = q_when_body(o, 0).o1;
  return(q_call(o1).fp(o1));
}

s7_pointer opt_unless_p(opt_info *o)
{
  opt_info *o1;
  s7_int i, len;
  if (q_when_test_call(o))
    return(o->sc->unspecified);
  len = q_when_body_len(o).i - 1;
  for (i = 0; i < len; i++)
    {
      o1 = q_when_body(o, i).o1;
      q_call(o1).fp(o1);
    }
  o1 = q_when_body(o, i).o1;
  return(q_call(o1).fp(o1));
}

s7_pointer opt_unless_p_1(opt_info *o)
{
  opt_info *o1;
  if (q_when_test_call(o))
    return(o->sc->unspecified);
  o1 = q_when_body(o, 0).o1;
  return(q_call(o1).fp(o1));
}

/* opt_cell_when moved to s7_optimizer_cell.c */


/* -------- cell_cond -------- */

#define q_cond_o1 3
#define q_cond_clause_o1 5
#define q_cond_val1(o) o->v[6]
#define q_cond_val2(o) o->v[7]
#define q_cond_clause(o, i) o->v[i + q_cond_clause_o1]
#define q_cond(o, i) o->v[i + q_cond_o1]

s7_pointer cond_value(opt_info *o)
{
  opt_info *o1;
  s7_int i, len = q_arg1(o).i - 1;
  for (i = 0; i < len; i++)
    {
      o1 = q_cond_clause(o, i).o1;
      q_call(o1).fp(o1);
    }
  o1 = q_cond_clause(o, i).o1;
  return(q_call(o1).fp(o1));
}

s7_pointer opt_cond(opt_info *top)
{
  s7_int len = q_arg2(top).i;
  for (s7_int clause = 0; clause < len; clause++)
    {
      opt_info *o1 = q_cond(top, clause).o1;
      opt_info *o2 = q_func1_arg(o1).o1;
      if (q_call(o2).fb(o2))
	return(cond_value(o1));
    }
  return(top->sc->unspecified);
}

s7_pointer opt_cond_1(opt_info *o) {return((q_b_func1_call(o)) ? cond_value(q_cond_val1(o).o1) : o->sc->unspecified);} /* cond as when */
s7_pointer opt_cond_1b(opt_info *o) {return((q_func1_arg(o).q_temp(o1).fp(q_func1_arg(o).o1) != o->sc->F) ? cond_value(q_cond_val1(o).o1) : o->sc->unspecified);}

s7_pointer opt_cond_2(opt_info *o)  /* 2 branches, results 1 expr, else */
{
  opt_info *o1 = (q_b_func1_call(o)) ? q_cond_val1(o).o1 : q_cond_val2(o).o1;
  return(q_call(o1).fp(o1));
}

/* opt_cell_cond moved to s7_optimizer_cell.c */

/* -------- cell_and|or -------- */
#define q_or_clause(o, i) o->v[i + 3]

s7_pointer opt_and_pp(opt_info *o) {return((q_p_func2_call(o) == o->sc->F) ? o->sc->F : q_p_func3_call(o));}

s7_pointer opt_and_any_p(opt_info *o)
{
  s7_pointer val = o->sc->T; /* (and) -> #t */
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_or_clause(o, i).o1;
      val = q_call(o1).fp(o1);
      if (val == o->sc->F)
	return(o->sc->F);
    }
  return(val);
}

s7_pointer opt_or_pp(opt_info *o)
{
  s7_pointer val = q_p_func2_call(o);
  return((val != o->sc->F) ? val : q_p_func3_call(o));
}

s7_pointer opt_or_any_p(opt_info *o)
{
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_or_clause(o, i).o1;
      s7_pointer val = q_call(o1).fp(o1);
      if (val != o->sc->F)
	return(val);
    }
  return(o->sc->F);
}

/* opt_cell_and moved to s7_optimizer_cell.c */

/* -------- cell_if -------- */
s7_pointer opt_if_bp(opt_info *o) {return((q_func(o).fb(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);}
s7_pointer opt_if_b7p(opt_info *o) {return((opt_b_7p_f(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);} /* expanded not faster */
s7_pointer opt_if_nbp(opt_info *o) {return((q_b_func1_call(o)) ? o->sc->unspecified : q_p_func2_call(o));}
s7_pointer opt_if_bp_and(opt_info *o) {return((opt_and_bb(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);}

s7_pointer opt_if_bp_pb(opt_info *o) /* moved to src/s7_optimizer_int.c */

{
  return((q_func(o).fp(q_arg2(o).o1) != o->sc->F) ? q_p_func1_call(o) : o->sc->unspecified);
}

s7_pointer opt_if_bp_ii_fc(opt_info *o)
{
  return((q_func(o).b_ii_f(q_i_func2_call(o), q_arg2(o).i)) ? q_p_func1_call(o) : o->sc->unspecified);
}

s7_pointer opt_if_nbp_s(opt_info *o)
{
  return((q_func(o).b_p_f(slot_value(q_arg2(o).p))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_sc(opt_info *o)    /* b_pp_sc */
{
  return((q_func(o).b_pp_f(slot_value(q_arg2(o).p), q_arg3(o).p)) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_7sc(opt_info *o)   /* b_7pp_sc */
{
  return((q_func(o).b_7pp_f(o->sc, slot_value(q_arg2(o).p), q_arg3(o).p)) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_ss(opt_info *o)    /* b_ii_ss */
{
  return((q_func(o).b_ii_f(integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_num_eq_ii_ss(opt_info *o)  /* b_ii_ss */
{
  return((integer(slot_value(q_arg2(o).p)) == integer(slot_value(q_arg3(o).p))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_fs(opt_info *o)    /* b_pi_fs */
{
  return((q_func4(o).b_pi_f(o->sc, q_p_func1_call(o), integer(slot_value(q_arg1(o).p)))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_sf(opt_info *o)    /* b_pp_sf */
{
  return((q_func(o).b_pp_f(slot_value(q_arg1(o).p), q_p_func1_call(o))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_7sf(opt_info *o)   /* b_7pp_sf */
{
  return((q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_bpp(opt_info *o) {return((q_b_func1_call(o)) ? q_p_func3_call(o) : q_p_func2_call(o));}
s7_pointer opt_if_bpp_bit(opt_info *o) {return((opt_b_7ii_sc_bit(q_func1_arg(o).o1)) ? q_p_func3_call(o) : q_p_func2_call(o));}

/* opt_cell_if moved to s7_optimizer_cell.c */

/* -------- cell_case -------- */
#define q_case_start 3
#define q_max_case_clauses (num_vunions - 4)
#define q_case_selector(o)    o->v[2]
#define q_case_clause(o, i)   o->v[i + 4]
#define q_case(o, i)          o->v[i]
#define q_case_clause_keys(o) o->v[2]

static s7_pointer case_value(opt_info *o)
{
  opt_info *o1;
  int32_t i, len = q_arg1(o).i - 1; /* int32_t here and below seems to be faster than s7_int (tleft.scm) */
  for (i = 0; i < len; i++)
    {
      o1 = q_case_clause(o, i).o1;
      q_call(o1).fp(o1);
    }
  o1 = q_case_clause(o, i).o1;
  return(q_call(o1).fp(o1));
}

s7_pointer opt_case(opt_info *o)
{
  opt_info *o1 = q_case_selector(o).o1;
  const int32_t lim = q_arg1(o).i;
  s7_scheme *sc = o->sc;
  const s7_pointer selector = q_call(o1).fp(o1);

  if (is_simple(selector))
    {
      for (int32_t ctr = q_case_start; ctr < lim; ctr++)
	{
	  s7_pointer p;
	  o1 = q_case(o, ctr).o1;
	  for (p = q_case_clause_keys(o1).p; is_pair(p); p = cdr(p))
	    if (selector == car(p))
	      return(case_value(o1));
	  if (p == sc->else_symbol)
	    return(case_value(o1));
	}}
  else
    for (int32_t ctr = q_case_start; ctr < lim; ctr++)
      {
	s7_pointer p;
	o1 = q_case(o, ctr).o1;
	for (p = q_case_clause_keys(o1).p; is_pair(p); p = cdr(p))
	  if (s7_is_eqv(sc, selector, car(p)))
	    return(case_value(o1));
	if (p == sc->else_symbol)
	  return(case_value(o1));
      }
  return(sc->unspecified);
}

/* opt_cell_case moved to s7_optimizer_cell.c */

/* -------- cell_let_temporarily -------- */

#define q_let_temp_o1 5
#define q_let_temp(o, i)        o->v[i + q_let_temp_o1]
#define q_let_temp_old_value(o) o->v[3]
#define q_let_temp_new_value(o) o->v[4]

s7_pointer opt_let_temporarily(opt_info *o)
{
  opt_info *new_o1 = q_let_temp_new_value(o).o1;
  s7_int i, len;
  s7_pointer result;
  s7_scheme *sc = o->sc;

  if (is_immutable_slot(q_arg1(o).p))
    immutable_object_error_nr(sc, set_elist_3(sc, immutable_error_string, sc->let_temporarily_symbol, slot_symbol(q_arg1(o).p)));

  q_let_temp_old_value(o).p = slot_value(q_arg1(o).p);    /* save and protect old value */
  gc_protect_via_stack(sc, q_let_temp_old_value(o).p);
  slot_set_value(q_arg1(o).p, q_call(new_o1).fp(new_o1)); /* set new value */
  len = q_arg2(o).i - 1;
  {
    opt_info *o1;
    for (i = 0; i < len; i++)
      {
	o1 = q_let_temp(o, i).o1;
	q_call(o1).fp(o1);
      }
    o1 = q_let_temp(o, i).o1;
    result = q_call(o1).fp(o1);
  }
  slot_set_value(q_arg1(o).p, q_let_temp_old_value(o).p);  /* restore old */
  unstack_gc_protect(sc);
  return(result);
}

/* opt_cell_let_temporarily moved to s7_optimizer_cell.c */

/* -------- cell_do -------- */

#define do_curlet(o)           T_Let(q_arg2(o).p)
#define do_curlet_unchecked(o) o->v[2].p
#define do_body_length(o)      o->v[3].i
#define do_result_length(o)    o->v[4].i
#define do_any_inits(o)        o->v[7].o1
#define do_any_body(o)         o->v[10].o1
#define do_any_results(o)      o->v[11].o1
#define do_any_test(o)         o->v[12].o1
#define do_any_steps(o)        o->v[13].o1
#define do_stepper_opt(o)      o->v[9].o1
#define do_expr(o, i)          o->v[i]

void let_set_has_pending_value(s7_pointer let)
{
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    slot_set_pending_value(slot, eof_object); /* gc needs a legit value here */
}

void let_clear_has_pending_value(s7_scheme *sc, s7_pointer let)
{
  for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
    slot_clear_has_pending_value(slot);
}

typedef s7_pointer (*opt_info_fp)(opt_info *o);

s7_pointer opt_do_any(opt_info *o)
{
  opt_info *o1;
  opt_info *ostart = do_any_test(o);
  const opt_info *body = do_any_body(o);
  const opt_info *inits = do_any_inits(o);
  const opt_info *steps = do_any_steps(o);
  const opt_info *results = do_any_results(o);
  const int32_t len = do_body_length(o);   /* len=6 tlist, 6|7 tbig, 0 tvect */
  s7_pointer slot, result;
  s7_scheme *sc = o->sc;
  opt_info *os[num_vunions];
  opt_info_fp fp[num_vunions];
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  /* init */
  slot = let_slots(sc->curlet);
  for (int32_t k = 0; is_not_slot_end(slot); k++, slot = next_slot(slot))
    {
      o1 = do_expr(inits, k).o1;
      slot_set_value(slot, q_call(o1).fp(o1));
    }
  let_set_has_pending_value(sc->curlet);
  for (int32_t i = 0; i < len; i++)
    {
      os[i] = do_expr(body, i).o1;
      fp[i] = q_call(os[i]).fp;
    }
  while (true)
    {
      /* end */
      if (q_call(ostart).fb(ostart))
	break;
      /* body */
      if (len == 6) /* here and in opt_do_n we need a better way to unroll these loops */
	{fp[0](os[0]); fp[1](os[1]); fp[2](os[2]); fp[3](os[3]); fp[4](os[4]); fp[5](os[5]);}
      else
	if (len == 7)
	  {fp[0](os[0]); fp[1](os[1]); fp[2](os[2]); fp[3](os[3]); fp[4](os[4]); fp[5](os[5]); fp[6](os[6]);}
	else for (int32_t i = 0; i < len; i++) fp[i](os[i]);
      /* step (let not let*) */
      slot = let_slots(sc->curlet);
      for (int32_t k = 0; is_not_slot_end(slot); k++, slot = next_slot(slot))
	if (has_stepper(slot))
	  {
	    o1 = do_expr(steps, k).o1;
	    slot_simply_set_pending_value(slot, q_call(o1).fp(o1));
	  }
      for (s7_pointer slot1 = let_slots(sc->curlet); is_not_slot_end(slot1); slot1 = next_slot(slot1))
	if (has_stepper(slot1))
	  slot_set_value(slot1, slot_pending_value(slot1));
    }
  /* result */
  result = sc->T;
  for (int32_t i = 0; i < do_result_length(o); i++)
    {
      o1 = do_expr(results, i).o1;
      result = q_call(o1).fp(o1);
    }
  let_clear_has_pending_value(sc, sc->curlet);
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(result);
}

s7_pointer opt_do_step_1(opt_info *o)
{
  /* 1 stepper (multi inits perhaps), 1 body, 1 return-expr */
  opt_info *o1;
  opt_info *ostart = do_any_test(o);
  opt_info *ostep = do_stepper_opt(o);
  const opt_info *inits = do_any_inits(o);
  opt_info *body = do_any_body(o);
  s7_pointer slot, result, stepper = NULL;
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  slot = let_slots(sc->curlet);
  for (int32_t k = 0; is_not_slot_end(slot); k++, slot = next_slot(slot))
    {
      o1 = do_expr(inits, k).o1;
      slot_set_value(slot, q_call(o1).fp(o1));
      if (has_stepper(slot)) stepper = slot;
    }
  while (!(q_call(ostart).fb(ostart)))
    {
      q_call(body).fp(body);
      slot_set_value(stepper, q_call(ostep).fp(ostep));
    }
  o1 = do_any_results(o);
  result = q_call(o1).fp(o1);
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(result);
}

/* moved to src/s7_optimizer_int.c */

#define do_no_vars_test(o) o->v[6].o1
#define do_no_vars_body(o) o->v[7].o1

s7_pointer opt_do_no_vars(opt_info *o)
{
  /* no vars, no return, o-v[2].p=let, o-v[3].i=body length, o-v[4].i=return length=0, o-v[6]=end test */
  opt_info *ostart = do_no_vars_test(o);
  const int32_t len = do_body_length(o);
  s7_scheme *sc = o->sc;
  bool (*fb)(opt_info *o) = q_call(ostart).fb;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  if (len == 0)       /* titer */
    while (!fb(ostart));
  else
    {
      const opt_info *body = do_no_vars_body(o);
      while (!fb(ostart))   /* tshoot, tfft */
	for (int32_t i = 0; i < len; i++)
	  {
	    opt_info *o1 = do_expr(body, i).o1;
	    q_call(o1).fp(o1);
	  }}
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

#define do_stepper_init(o) o->v[11].o1
#define do_stepper_safe(o) o->v[8].i

s7_pointer opt_do_1(opt_info *o)
{
  /* 1 var, 1 expr, no return */
  opt_info *o1 = do_stepper_init(o);
  opt_info *ostart = do_any_test(o);
  opt_info *ostep = do_stepper_opt(o);
  opt_info *body = do_any_body(o);
  s7_pointer slot = let_slots(do_curlet(o));
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  slot_set_value(slot, q_call(o1).fp(o1));
  if ((do_stepper_safe(o) == 1) &&
      (is_t_integer(slot_value(slot))))
    {
      if ((q_call(ostep).fp == opt_p_ii_ss_add) || /* tmap */
	  (q_call(ostep).fp == i_to_p))
	{
	  s7_pointer step_val = make_mutable_integer(sc, integer(slot_value(slot)));
	  slot_set_value(slot, step_val);
	  if (q_call(ostep).fp == opt_p_ii_ss_add)
	    while (!q_call(ostart).fb(ostart))
	      {
		q_call(body).fp(body);
		set_integer(step_val, opt_i_ii_ss_add(ostep));
	      }
	  else
	    while (!q_call(ostart).fb(ostart))
	      {
		q_call(body).fp(body);
		set_integer(step_val, q_temp(ostep).fi(ostep));
	      }
	  unstack_gc_protect(sc);
	  clear_mutable_integer(step_val);
	  set_curlet(sc, old_let);
	  return(sc->T);
	}
      do_stepper_safe(o) = 2;
    }
  while (!(q_call(ostart).fb(ostart)))   /* s7test tref */
    {
      q_call(body).fp(body);
      slot_set_value(slot, q_call(ostep).fp(ostep));
    }
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

#define do_n_body(o) o->v[7].o1

s7_pointer opt_do_n(opt_info *o)
{
  /* 1 var, no return */
  opt_info *o1 = do_stepper_init(o);
  opt_info *ostart = do_any_test(o);
  opt_info *ostep = do_stepper_opt(o);
  opt_info *body = do_n_body(o);
  const int32_t len = do_body_length(o);
  s7_pointer slot = let_slots(do_curlet(o));
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  slot_set_value(slot, q_call(o1).fp(o1));
  if (len == 2) /* tmac tshoot */
    {
      opt_info *e1 = q_call(body).o1, *e2 = q_arg1(body).o1;
      while (!(q_call(ostart).fb(ostart)))
	{
	  q_call(e1).fp(e1);
	  q_call(e2).fp(e2);
	  slot_set_value(slot, q_call(ostep).fp(ostep));
	}}
  else
    {
      opt_info *os[num_vunions];
      opt_info_fp fp[num_vunions];
      for (int32_t i = 0; i < len; i++)
	{
	  os[i] = do_expr(body, i).o1;
	  fp[i] = q_call(os[i]).fp;
	}
      if (len == 7)
	while (!q_call(ostart).fb(ostart)) /* tfft teq */ /* this is probably fft code */
	  {
	    fp[0](os[0]); fp[1](os[1]); fp[2](os[2]); fp[3](os[3]); fp[4](os[4]); fp[5](os[5]); fp[6](os[6]);
	    slot_set_value(slot, q_call(ostep).fp(ostep));
	  }
      else
	while (!q_call(ostart).fb(ostart)) /* tfft teq */
	  {
	    for (int32_t i = 0; i < len; i++) fp[i](os[i]);
	    slot_set_value(slot, q_call(ostep).fp(ostep));
	  }}
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

#define do_times_end(o) o->v[6]

s7_pointer opt_do_times(opt_info *o)
{
  /* 1 var, no return */
  opt_info *o1 = do_stepper_init(o);
  opt_info *body = do_n_body(o);
  const int32_t len = do_body_length(o);
  s7_int end = (is_slot(let_dox_slot2_unchecked(do_curlet(o)))) ? integer(slot_value(let_dox_slot2(do_curlet(o)))) : do_times_end(o).i;
  s7_pointer slot = let_dox1_value(do_curlet(o));
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  set_integer(slot, integer(q_call(o1).fp(o1)));
  if (len == 2)                 /* tmac tmisc */
    {
      opt_info *e1 = q_call(body).o1, *e2 = q_arg1(body).o1;
      while (integer(slot) < end)
	{
	  q_call(e1).fp(e1);
	  q_call(e2).fp(e2);
	  integer(slot)++;
	}}
  else
    while (integer(slot) < end)  /* tbig sg */
      {
	for (int32_t i = 0; i < len; i++)
	  {
	    o1 = do_expr(body, i).o1;
	    q_call(o1).fp(o1);
	  }
	integer(slot)++;
      }
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

#define do_end(o) o->v[3]

s7_pointer opt_do_list_simple(opt_info *o)
{
  opt_info *o1 = do_stepper_init(o);
  s7_pointer slot = let_slots(do_curlet(o));
  s7_scheme *sc = o->sc;
  s7_pointer (*fp)(opt_info *o);
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  slot_set_value(slot, q_call(o1).fp(o1));
  o1 = do_any_body(o);
  fp = q_call(o1).fp;
  if (fp == opt_if_bp)
    while (is_pair(slot_value(slot)))
      {
	if (do_end(o1).fb(q_arg2(o1).o1))
	  q_p_func1_call(o1);
	slot_set_value(slot, cdr(slot_value(slot)));
      }
  else
    while (!is_null(slot_value(slot)))
      {
	fp(o1);
	slot_set_value(slot, cdr(slot_value(slot)));
      }
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

s7_pointer opt_do_very_simple(opt_info *o)
{
  /* like simple but step can be direct, v[2].p is a let, v[3].i=end */
  opt_info *o1 = do_stepper_init(o);
  s7_int end = (is_slot(let_dox_slot2_unchecked(do_curlet_unchecked(o)))) ? integer(slot_value(let_dox_slot2(do_curlet(o)))) : do_end(o).i;
  s7_pointer vp = let_dox1_value(do_curlet(o));
  s7_pointer (*f)(opt_info *o);
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  set_integer(vp, integer(q_call(o1).fp(o1)));
  o1 = do_any_body(o);
  f = q_call(o1).fp;
  if (f == opt_p_pip_ssf)                            /* tref.scm */
    {
      opt_info *o2 = o1;
      o1 = q_func1_arg(o2).o1;
      if (q_func(o2).p_pip_f == t_vector_set_p_pip_direct)
	{
	  s7_pointer vec = slot_value(q_arg1(o2).p);
	  while (integer(vp) < end)
	    {
	      t_vector_set_p_pip_direct(o2->sc, vec, integer(slot_value(q_arg2(o2).p)), q_call(o1).fp(o1));
	      integer(vp)++;
	    }}
      else
	while (integer(vp) < end)
	  {
	    q_func(o2).p_pip_f(o2->sc, slot_value(q_arg1(o2).p), integer(slot_value(q_arg2(o2).p)), q_call(o1).fp(o1));
	    integer(vp)++;
	  }}
  else
    {
      if (f == opt_p_pip_sso) /* is this code dead? does it belong above? */
	{ /* vector-set from vector-ref (i.e. copy), but treating vector-* as generic */
	  if ((let_dox_slot1(do_curlet_unchecked(o)) == q_arg2(o1).p) && (q_arg2(o1).p == q_arg4(o1).p))
	    {
	      s7_pointer (*setter)(s7_scheme *sc, s7_pointer p1, s7_int i1, s7_pointer p2) = q_func(o1).p_pip_f;
	      s7_pointer (*getter)(s7_scheme *sc, s7_pointer p1, s7_int i1) = q_func3(o1).p_pi_f;
	      if (((setter == float_vector_set_p_pip_direct)   && (getter == float_vector_ref_p_pi_direct))   ||
		  ((setter == complex_vector_set_p_pip_direct) && (getter == complex_vector_ref_p_pi_direct)) ||
		  ((setter == int_vector_set_p_pip_direct)     && (getter == int_vector_ref_p_pi_direct))     ||
		  ((setter == string_set_p_pip_direct)         && (getter == string_ref_p_pi_direct))         ||
		  ((setter == byte_vector_set_p_pip_direct)    && (getter == byte_vector_ref_p_pi_direct)))
		{
		  copy_to_same_type(sc, slot_value(q_arg1(o1).p), slot_value(q_arg3(o1).p), integer(vp), end, integer(vp)); /* TODO: q_arg1 and q_arg3 */
		  unstack_gc_protect(sc);
		  set_curlet(sc, old_let);
		  return(sc->T);
		}}
	  while (integer(vp) < end)
	    {
	      q_func(o1).p_pip_f(o1->sc, slot_value(q_arg1(o1).p), integer(slot_value(q_arg2(o1).p)),
				      q_func3(o1).p_pi_f(o1->sc, slot_value(q_arg3(o1).p), integer(slot_value(q_arg4(o1).p))));
	      integer(vp)++;
	    }}
      else
	if ((f == opt_set_p_i_f) &&                      /* tvect.scm */
	    (is_t_integer(slot_value(q_arg1(o1).p))) &&
	    (q_arg1(o1).p != let_dox_slot1(do_curlet(o))))
	  {
	    opt_info *o2 = q_func1_arg(o1).o1;           /* set_p_i_f: x = make_integer(o->sc, o-v[6].fi(o-v[5].o1)); */
	    s7_int (*fi)(opt_info *o) = q_call(o2).fi;
	    s7_pointer ival = make_mutable_integer(sc, integer(slot_value(q_arg1(o1).p)));
	    slot_set_value(q_arg1(o1).p, ival);
	    while (integer(vp) < end)
	      {
		set_integer(ival, fi(o2));
		integer(vp)++;
	      }
	    slot_set_value(q_arg1(o1).p, make_integer(sc, integer(slot_value(q_arg1(o1).p))));
	    clear_mutable_integer(ival);
	  }
	else
	  if ((f == opt_d_7pid_ssf_nr) &&           /* tref.scm */
	      (q_func(o1).d_7pid_f == float_vector_set_d_7pid_direct))
	    {
	      s7_pointer ind = q_arg2(o1).p;
	      opt_info *o2 = do_any_body(o1);
	      s7_double (*fd)(opt_info *o) = q_call(o2).fd;
	      s7_pointer fv = slot_value(q_arg1(o1).p);
	      while (integer(vp) < end)
		{
		  float_vector_set_d_7pid_direct(sc, fv, integer(slot_value(ind)), fd(o2));
		  /* weird! els[integer(slot_value(ind))] = fd(o2) is much slower according to callgrind? */
		  integer(vp)++;
		}}
	  else
	    while (integer(vp) < end) {f(o1); integer(vp)++;}}
          /* splitting out opt_set_p_d_f_sf_add here (for tgsl.scm) is marginal (time is in opt_d_dd_ff_mul -> opt_d_id_sf -> bessel funcs) */
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

#define do_prepack_end(o)     o->v[1].i
#define do_prepack_stepper(o) o->v[6].p
#define do_dpnr_func(o)       o->v[7]

s7_pointer opt_do_prepackaged(opt_info *o)
{
  opt_info *o1 = do_stepper_init(o);
  s7_int end = (is_slot(let_dox_slot2_unchecked(do_curlet_unchecked(o)))) ? integer(slot_value(let_dox_slot2(do_curlet(o)))) : do_end(o).i;
  s7_pointer vp = let_dox1_value(do_curlet(o));
  s7_scheme *sc = o->sc;
  const s7_pointer old_let = sc->curlet;
  gc_protect_via_stack(sc, old_let);
  set_curlet(sc, do_curlet(o));
  set_integer(vp, integer(q_call(o1).fp(o1)));

  do_prepack_stepper(o) = vp;
  do_prepack_end(o) = end;
  do_dpnr_func(o).fp(o);  /* call opt_do_i|dpnr below */

  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(sc->T);
}

s7_pointer opt_do_dpnr(opt_info *o)
{
  opt_info *o1 = do_any_body(o);
  s7_pointer vp = do_prepack_stepper(o);
  s7_int end = do_prepack_end(o);
  s7_double (*f)(opt_info *o) = q_temp(o1).fd;
  while (integer(vp) < end) {f(o1); integer(vp)++;}
  return(NULL);
}

s7_pointer opt_do_ipnr(opt_info *o)
{
  opt_info *o1 = do_any_body(o);
  s7_pointer vp = do_prepack_stepper(o);
  s7_int end = do_prepack_end(o);
  s7_int (*f)(opt_info *o) = q_temp(o1).fi;
  while (integer(vp) < end) {f(o1); integer(vp)++;}
  return(NULL);
}

bool stop_is_safe(s7_scheme *sc, s7_pointer stop, s7_pointer body)
{
  /* this could be folded into the cell_optimize traversal */
  for (s7_pointer p = body; is_pair(p); p = cdr(p))
    if ((is_pair(car(p))) &&
	(caar(p) == sc->set_symbol) &&
	(is_pair(cdar(p))) &&
	(cadar(p) == stop))
      return(!s7_tree_memq(sc, stop, cdr(p)));
  return(true);
}

bool tree_has_setters(s7_scheme *sc, s7_pointer tree)
{
  while (true)
    {
      s7_pointer p = car(tree);
      if (is_setter(p)) return(true);
      if ((is_unquoted_pair(sc, p)) &&
	  (tree_has_setters(sc, p)))
	return(true);
      tree = cdr(tree);
      if (!is_pair(tree)) break;
    }
  return(is_setter(tree));
}

#if DO_PRINT

#else

#endif

bool do_passes_safety_check(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer step_vars, bool *has_set)
{
  if (!is_pair(body)) return(true);
  if (!is_safety_checked(body))
    {
      set_safety_checked(body);
      if (!s7i_do_is_safe(sc, body, stepper, sc->nil, step_vars, has_set))
	set_unsafe_do(body);
    }
  return(!is_unsafe_do(body));
}

bool all_integers(s7_scheme *sc, s7_pointer expr)
{
  if ((is_symbol(car(expr))) && (is_all_integer(car(expr))))
    {
      s7_pointer p;
      for (p = cdr(expr); is_pair(p); p = cdr(p))
	if (!((is_t_integer(car(p))) ||
	      ((is_symbol(car(p))) && (is_t_integer(slot_value(s7_t_slot(sc, car(p)))))) ||
	      ((is_pair(car(p))) && (all_integers(sc, car(p))))))
	  break;
      return(is_null(p));
    }
  return(false);
}

bool all_floats(s7_scheme *sc, s7_pointer expr)
{
  if ((is_symbol(car(expr))) && (is_all_float(car(expr))))
    {
      s7_pointer p;
      for (p = cdr(expr); is_pair(p); p = cdr(p))
	if (!((is_t_real(car(p))) ||
	      ((is_symbol(car(p))) && (is_t_real(slot_value(s7_t_slot(sc, car(p)))))) ||
	      ((is_pair(car(p))) && (all_floats(sc, car(p))))))
	  break;
      return(is_null(p));
    }
  return(false);
}

/* opt_cell_do moved to s7_optimizer_cell.c */

/* p_syntax_ok moved to s7_optimizer_cell.c */


/* -------------------------------------------------------------------------------- */
/* float_optimize_1 moved to s7_optimizer_float.c */

/* float_optimize moved to s7_optimizer_float.c */
/* combining the sc->pc check into float_optimize_1 (and similarly for the other 3 cases) does not given any speedup */

/* moved to src/s7_optimizer_int.c */

/* cell_optimize... */
/* p_2x_ok moved to s7_optimizer_cell.c */

/* p_3x_ok moved to s7_optimizer_cell.c */

/* p_4x_ok moved to s7_optimizer_cell.c */

/* p_5x_ok moved to s7_optimizer_cell.c */

/* cell_optimize_1 moved to s7_optimizer_cell.c */
/* cell_optimize_with_line moved to s7_optimizer_cell.c */
/* cell_optimize moved to s7_optimizer_cell.c */

/* bool_optimize_nw_1 moved to s7_optimizer_bool.c */

/* bool_optimize_nw moved to s7_optimizer_bool.c */

/* bool_optimize moved to s7_optimizer_bool.c */

/* s7_bool_optimize moved to s7_optimizer_bool.c */

/* opt_float_any moved to s7_optimizer_float.c */

s7_float_function s7_float_optimize(s7_scheme *sc, s7_pointer expr)
{
  sc->pc = 0;
  if ((float_optimize(sc, expr)) && (sc->pc < OPTS_SIZE))
    return(opt_float_any);
  return(NULL); /* can't return_null(sc, expr) here due to type mismatch (s7_pfunc vs s7_float_function) */
}

static s7_pfunc s7_optimize_1(s7_scheme *sc, s7_pointer expr, bool nv)
{
  if ((!is_pair(expr)) || (no_cell_opt(expr)) || (sc->debug != 0))
    return_null(sc, expr);
  sc->pc = 0;
  if (!no_int_opt(expr))
    {
      if (int_optimize(sc, expr))
	return_success(sc, (nv) ? opt_int_any_nv : opt_make_int, expr);
      sc->pc = 0;
      set_no_int_opt(expr);
    }
  if (!no_float_opt(expr))
    {
      if (float_optimize(sc, expr))
	return_success(sc, (nv) ? opt_float_any_nv : opt_make_float, expr);
      sc->pc = 0;
      set_no_float_opt(expr);
    }
  if (!no_bool_opt(expr))
    {
      if (bool_optimize_nw(sc, expr))
	return_success(sc, (nv) ? opt_bool_any_nv : opt_wrap_bool, expr);
      sc->pc = 0;
      set_no_bool_opt(expr);
    }
  if (cell_optimize(sc, expr))
    return_success(sc, (nv) ? opt_cell_any_nv : opt_wrap_cell, expr);
  set_no_cell_opt(expr); /* checked above */
  return_null(sc, expr);
}

s7_pfunc s7_optimize(s7_scheme *sc, s7_pointer expr)           {return(s7_optimize_1(sc, expr, false));}
s7_pfunc s7_optimize_nv(s7_scheme *sc, s7_pointer expr) {return(s7_optimize_1(sc, expr, true));}

s7_pointer g_optimize(s7_scheme *sc, s7_pointer args) /* s7-optimize in scheme */
{
  s7_pfunc func;
  s7_pointer code = car(args), result = sc->undefined;
  gc_protect_via_stack(sc, code);
  func = s7_optimize(sc, code);
  if (func) result = func(sc);
  if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
  return(result);
}

/* s7_cell_optimize moved to s7_optimizer_cell.c */


/* ---------------- bool funcs (an experiment) ---------------- */

/* ---- optimizer function registration ---- */
static opt_funcs_t *alloc_semipermanent_opt_func(s7_scheme *sc)
{
  if (sc->alloc_opt_func_k == ALLOC_FUNCTION_SIZE)
    {
      sc->alloc_opt_func_cells = (opt_funcs_t *)Malloc(ALLOC_FUNCTION_SIZE * sizeof(opt_funcs_t));
      add_saved_pointer(sc, sc->alloc_opt_func_cells);
      sc->alloc_opt_func_k = 0;
    }
  return(&(sc->alloc_opt_func_cells[sc->alloc_opt_func_k++]));
}

static void add_opt_func(s7_scheme *sc, s7_pointer base_func, opt_func_t typ, void *opt_func)
{
  opt_funcs_t *op;
#if S7_DEBUGGING
  static const char *o_names[] =
    {"o_d_v", "o_d_vd", "o_d_vdd", "o_d_vid", "o_d_id", "o_d_7pi", "o_d_7pii", "o_d_7piid",
     "o_d_ip", "o_d_pd", "o_d_7p", "o_d_7pid", "o_d", "o_d_d", "o_d_dd", "o_d_7dd", "o_d_ddd", "o_d_dddd",
     "o_i_i", "o_i_7i", "o_i_ii", "o_i_7ii", "o_i_iii", "o_i_7pi", "o_i_7pii", "o_i_7_piii", "o_d_p",
     "o_b_p", "o_b_7p", "o_b_pp", "o_b_7pp", "o_b_pp_unchecked", "o_b_pi", "o_b_ii", "o_b_7ii", "o_b_dd",
     "o_p", "o_p_p", "o_p_ii", "o_p_d", "o_p_dd", "o_i_7d", "o_i_7p", "o_d_7d", "o_p_pp", "o_p_ppp", "o_p_pi", "o_p_pi_unchecked",
     "o_p_ppi", "o_p_i", "o_p_pii", "o_p_pip", "o_p_pip_unchecked", "o_p_piip", "o_b_i", "o_b_d"};
  if (!is_c_function(base_func))
    {
      fprintf(stderr, "%s[%d]: %s is not a c_function\n", __func__, __LINE__, display(base_func));
      if (sc->stop_at_error) abort();
    }
  else
    if (c_function_opt_data(base_func))
      for (opt_funcs_t *p = c_function_opt_data(base_func); p; p = p->next)
	{
	  if (p->typ == typ)
	    fprintf(stderr, "%s[%d]: %s has a function of type %d (%s)\n",
		    __func__, __LINE__, display(base_func), typ, o_names[typ]);
	  if (p->func == opt_func)
	    fprintf(stderr, "%s[%d]: %s already has this function as type %d %s (current: %d %s)\n",
		    __func__, __LINE__, display(base_func), p->typ, o_names[p->typ], typ, o_names[typ]);
	}
#endif
  op = alloc_semipermanent_opt_func(sc);
  op->typ = typ;
  op->func = opt_func;
  op->next = c_function_opt_data(base_func);
  c_function_opt_data(base_func) = op;
}

static void *opt_func(s7_pointer base_func, opt_func_t typ)
{
  if (is_c_function(base_func))
    for (opt_funcs_t *p = c_function_opt_data(base_func); p; p = p->next)
      if (p->typ == typ)
	return(p->func);
  return(NULL);
}

/* clm2xen.c */
void s7_set_d_function(s7_scheme *sc, s7_pointer f, s7_d_t df) {add_opt_func(sc, f, o_d, (void *)df);} /* mus_srate, mus_float_equal_fudge_factor clm2xen.c */
s7_d_t s7_d_function(s7_pointer f) {return((s7_d_t)opt_func(f, o_d));}

void s7_set_d_d_function(s7_scheme *sc, s7_pointer f, s7_d_d_t df) {add_opt_func(sc, f, o_d_d, (void *)df);}
s7_d_d_t s7_d_d_function(s7_pointer f) {return((s7_d_d_t)opt_func(f, o_d_d));}

void s7_set_d_dd_function(s7_scheme *sc, s7_pointer f, s7_d_dd_t df) {add_opt_func(sc, f, o_d_dd, (void *)df);}
s7_d_dd_t s7_d_dd_function(s7_pointer f) {return((s7_d_dd_t)opt_func(f, o_d_dd));}

void s7_set_d_v_function(s7_scheme *sc, s7_pointer f, s7_d_v_t df) {add_opt_func(sc, f, o_d_v, (void *)df);}
s7_d_v_t s7_d_v_function(s7_pointer f) {return((s7_d_v_t)opt_func(f, o_d_v));}

void s7_set_d_vd_function(s7_scheme *sc, s7_pointer f, s7_d_vd_t df) {add_opt_func(sc, f, o_d_vd, (void *)df);}
s7_d_vd_t s7_d_vd_function(s7_pointer f) {return((s7_d_vd_t)opt_func(f, o_d_vd));}

void s7_set_d_vdd_function(s7_scheme *sc, s7_pointer f, s7_d_vdd_t df) {add_opt_func(sc, f, o_d_vdd, (void *)df);}
s7_d_vdd_t s7_d_vdd_function(s7_pointer f) {return((s7_d_vdd_t)opt_func(f, o_d_vdd));}

void s7_set_d_vid_function(s7_scheme *sc, s7_pointer f, s7_d_vid_t df) {add_opt_func(sc, f, o_d_vid, (void *)df);}
s7_d_vid_t s7_d_vid_function(s7_pointer f) {return((s7_d_vid_t)opt_func(f, o_d_vid));}

void s7_set_d_id_function(s7_scheme *sc, s7_pointer f, s7_d_id_t df) {add_opt_func(sc, f, o_d_id, (void *)df);}
s7_d_id_t s7_d_id_function(s7_pointer f) {return((s7_d_id_t)opt_func(f, o_d_id));}

void s7_set_d_7pid_function(s7_scheme *sc, s7_pointer f, s7_d_7pid_t df) {add_opt_func(sc, f, o_d_7pid, (void *)df);}
s7_d_7pid_t s7_d_7pid_function(s7_pointer f) {return((s7_d_7pid_t)opt_func(f, o_d_7pid));}

void s7_set_d_ip_function(s7_scheme *sc, s7_pointer f, s7_d_ip_t df) {add_opt_func(sc, f, o_d_ip, (void *)df);}
s7_d_ip_t s7_d_ip_function(s7_pointer f) {return((s7_d_ip_t)opt_func(f, o_d_ip));}

void s7_set_d_pd_function(s7_scheme *sc, s7_pointer f, s7_d_pd_t df) {add_opt_func(sc, f, o_d_pd, (void *)df);}
s7_d_pd_t s7_d_pd_function(s7_pointer f) {return((s7_d_pd_t)opt_func(f, o_d_pd));}

void s7_set_d_p_function(s7_scheme *sc, s7_pointer f, s7_d_p_t df) {add_opt_func(sc, f, o_d_p, (void *)df);}
s7_d_p_t s7_d_p_function(s7_pointer f) {return((s7_d_p_t)opt_func(f, o_d_p));}

void s7_set_d_7p_function(s7_scheme *sc, s7_pointer f, s7_d_7p_t df) {add_opt_func(sc, f, o_d_7p, (void *)df);}
s7_d_7p_t s7_d_7p_function(s7_pointer f) {return((s7_d_7p_t)opt_func(f, o_d_7p));}

void s7_set_b_p_function(s7_scheme *sc, s7_pointer f, s7_b_p_t df) {add_opt_func(sc, f, o_b_p, (void *)df);}
s7_b_p_t s7_b_p_function(s7_pointer f) {return((s7_b_p_t)opt_func(f, o_b_p));}

void s7_set_d_7pi_function(s7_scheme *sc, s7_pointer f, s7_d_7pi_t df) {add_opt_func(sc, f, o_d_7pi, (void *)df);}
s7_d_7pi_t s7_d_7pi_function(s7_pointer f) {return((s7_d_7pi_t)opt_func(f, o_d_7pi));}

void s7_set_d_7pii_function(s7_scheme *sc, s7_pointer f, s7_d_7pii_t df) {add_opt_func(sc, f, o_d_7pii, (void *)df);}
s7_d_7pii_t s7_d_7pii_function(s7_pointer f) {return((s7_d_7pii_t)opt_func(f, o_d_7pii));}

void s7_set_i_7p_function(s7_scheme *sc, s7_pointer f, s7_i_7p_t df) {add_opt_func(sc, f, o_i_7p, (void *)df);}
s7_i_7p_t s7_i_7p_function(s7_pointer f) {return((s7_i_7p_t)opt_func(f, o_i_7p));}

/* cload.scm */
void s7_set_d_ddd_function(s7_scheme *sc, s7_pointer f, s7_d_ddd_t df) {add_opt_func(sc, f, o_d_ddd, (void *)df);}
s7_d_ddd_t s7_d_ddd_function(s7_pointer f) {return((s7_d_ddd_t)opt_func(f, o_d_ddd));}

void s7_set_d_dddd_function(s7_scheme *sc, s7_pointer f, s7_d_dddd_t df) {add_opt_func(sc, f, o_d_dddd, (void *)df);}
s7_d_dddd_t s7_d_dddd_function(s7_pointer f) {return((s7_d_dddd_t)opt_func(f, o_d_dddd));}

void s7_set_i_i_function(s7_scheme *sc, s7_pointer f, s7_i_i_t df) {add_opt_func(sc, f, o_i_i, (void *)df);}
s7_i_i_t s7_i_i_function(s7_pointer f) {return((s7_i_i_t)opt_func(f, o_i_i));}

void s7_set_i_ii_function(s7_scheme *sc, s7_pointer f, s7_i_ii_t df) {add_opt_func(sc, f, o_i_ii, (void *)df);}
s7_i_ii_t s7_i_ii_function(s7_pointer f) {return((s7_i_ii_t)opt_func(f, o_i_ii));}

void s7_set_i_7d_function(s7_scheme *sc, s7_pointer f, s7_i_7d_t df) {add_opt_func(sc, f, o_i_7d, (void *)df);}
s7_i_7d_t s7_i_7d_function(s7_pointer f) {return((s7_i_7d_t)opt_func(f, o_i_7d));}

/* s7test.scm */
void s7_set_p_d_function(s7_scheme *sc, s7_pointer f, s7_p_d_t df) {add_opt_func(sc, f, o_p_d, (void *)df);}
s7_p_d_t s7_p_d_function(s7_pointer f) {return((s7_p_d_t)opt_func(f, o_p_d));}

void s7_set_d_7dd_function(s7_scheme *sc, s7_pointer f, s7_d_7dd_t df) {add_opt_func(sc, f, o_d_7dd, (void *)df);}
s7_d_7dd_t s7_d_7dd_function(s7_pointer f) {return((s7_d_7dd_t)opt_func(f, o_d_7dd));}

void s7_set_i_7i_function(s7_scheme *sc, s7_pointer f, s7_i_7i_t df) {add_opt_func(sc, f, o_i_7i, (void *)df);}
s7_i_7i_t s7_i_7i_function(s7_pointer f) {return((s7_i_7i_t)opt_func(f, o_i_7i));}

void s7_set_i_7ii_function(s7_scheme *sc, s7_pointer f, s7_i_7ii_t df) {add_opt_func(sc, f, o_i_7ii, (void *)df);}
s7_i_7ii_t s7_i_7ii_function(s7_pointer f) {return((s7_i_7ii_t)opt_func(f, o_i_7ii));}

void s7_set_i_iii_function(s7_scheme *sc, s7_pointer f, s7_i_iii_t df) {add_opt_func(sc, f, o_i_iii, (void *)df);}
s7_i_iii_t s7_i_iii_function(s7_pointer f) {return((s7_i_iii_t)opt_func(f, o_i_iii));}

void s7_set_p_pi_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df) {add_opt_func(sc, f, o_p_pi, (void *)df);}
s7_p_pi_t s7_p_pi_function(s7_pointer f) {return((s7_p_pi_t)opt_func(f, o_p_pi));}

void s7_set_p_ppi_function(s7_scheme *sc, s7_pointer f, s7_p_ppi_t df) {add_opt_func(sc, f, o_p_ppi, (void *)df);}
s7_p_ppi_t s7_p_ppi_function(s7_pointer f) {return((s7_p_ppi_t)opt_func(f, o_p_ppi));}

void s7_set_i_7pi_function(s7_scheme *sc, s7_pointer f, s7_i_7pi_t df) {add_opt_func(sc, f, o_i_7pi, (void *)df);}
s7_i_7pi_t s7_i_7pi_function(s7_pointer f) {return((s7_i_7pi_t)opt_func(f, o_i_7pi));}

void s7_set_i_7pii_function(s7_scheme *sc, s7_pointer f, s7_i_7pii_t df) {add_opt_func(sc, f, o_i_7pii, (void *)df);}
s7_i_7pii_t s7_i_7pii_function(s7_pointer f) {return((s7_i_7pii_t)opt_func(f, o_i_7pii));}

void s7_set_i_7piii_function(s7_scheme *sc, s7_pointer f, s7_i_7piii_t df) {add_opt_func(sc, f, o_i_7piii, (void *)df);}
s7_i_7piii_t s7_i_7piii_function(s7_pointer f) {return((s7_i_7piii_t)opt_func(f, o_i_7piii));}

void s7_set_b_d_function(s7_scheme *sc, s7_pointer f, s7_b_d_t df) {add_opt_func(sc, f, o_b_d, (void *)df);}
s7_b_d_t s7_b_d_function(s7_pointer f) {return((s7_b_d_t)opt_func(f, o_b_d));}

void s7_set_b_i_function(s7_scheme *sc, s7_pointer f, s7_b_i_t df) {add_opt_func(sc, f, o_b_i, (void *)df);}
s7_b_i_t s7_b_i_function(s7_pointer f) {return((s7_b_i_t)opt_func(f, o_b_i));}

void s7_set_b_7p_function(s7_scheme *sc, s7_pointer f, s7_b_7p_t df) {add_opt_func(sc, f, o_b_7p, (void *)df);}
s7_b_7p_t s7_b_7p_function(s7_pointer f) {return((s7_b_7p_t)opt_func(f, o_b_7p));}

void s7_set_b_pp_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df) {add_opt_func(sc, f, o_b_pp, (void *)df);}
s7_b_pp_t s7_b_pp_function(s7_pointer f) {return((s7_b_pp_t)opt_func(f, o_b_pp));}

void s7_set_b_7pp_function(s7_scheme *sc, s7_pointer f, s7_b_7pp_t df) {add_opt_func(sc, f, o_b_7pp, (void *)df);}
s7_b_7pp_t s7_b_7pp_function(s7_pointer f) {return((s7_b_7pp_t)opt_func(f, o_b_7pp));}

void s7_set_d_7d_function(s7_scheme *sc, s7_pointer f, s7_d_7d_t df) {add_opt_func(sc, f, o_d_7d, (void *)df);}
s7_d_7d_t s7_d_7d_function(s7_pointer f) {return((s7_d_7d_t)opt_func(f, o_d_7d));}

void s7_set_b_pi_function(s7_scheme *sc, s7_pointer f, s7_b_pi_t df) {add_opt_func(sc, f, o_b_pi, (void *)df);}
s7_b_pi_t s7_b_pi_function(s7_pointer f) {return((s7_b_pi_t)opt_func(f, o_b_pi));}

void s7_set_b_ii_function(s7_scheme *sc, s7_pointer f, s7_b_ii_t df) {add_opt_func(sc, f, o_b_ii, (void *)df);}
s7_b_ii_t s7_b_ii_function(s7_pointer f) {return((s7_b_ii_t)opt_func(f, o_b_ii));}

void s7_set_b_7ii_function(s7_scheme *sc, s7_pointer f, s7_b_7ii_t df) {add_opt_func(sc, f, o_b_7ii, (void *)df);}
s7_b_7ii_t s7_b_7ii_function(s7_pointer f) {return((s7_b_7ii_t)opt_func(f, o_b_7ii));}

void s7_set_b_dd_function(s7_scheme *sc, s7_pointer f, s7_b_dd_t df) {add_opt_func(sc, f, o_b_dd, (void *)df);}
s7_b_dd_t s7_b_dd_function(s7_pointer f) {return((s7_b_dd_t)opt_func(f, o_b_dd));}

void s7_set_p_p_function(s7_scheme *sc, s7_pointer f, s7_p_p_t df) {add_opt_func(sc, f, o_p_p, (void *)df);}
s7_p_p_t s7_p_p_function(s7_pointer f) {return((s7_p_p_t)opt_func(f, o_p_p));}

void s7_set_p_function(s7_scheme *sc, s7_pointer f, s7_p_t df) {add_opt_func(sc, f, o_p, (void *)df);}
s7_p_t s7_p_function(s7_pointer f) {return((s7_p_t)opt_func(f, o_p));}

void s7_set_p_pp_function(s7_scheme *sc, s7_pointer f, s7_p_pp_t df) {add_opt_func(sc, f, o_p_pp, (void *)df);}
s7_p_pp_t s7_p_pp_function(s7_pointer f) {return((s7_p_pp_t)opt_func(f, o_p_pp));}

void s7_set_p_ppp_function(s7_scheme *sc, s7_pointer f, s7_p_ppp_t df) {add_opt_func(sc, f, o_p_ppp, (void *)df);}
s7_p_ppp_t s7_p_ppp_function(s7_pointer f) {return((s7_p_ppp_t)opt_func(f, o_p_ppp));}

void s7_set_p_pip_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df) {add_opt_func(sc, f, o_p_pip, (void *)df);}
s7_p_pip_t s7_p_pip_function(s7_pointer f) {return((s7_p_pip_t)opt_func(f, o_p_pip));}

void s7_set_p_pii_function(s7_scheme *sc, s7_pointer f, s7_p_pii_t df) {add_opt_func(sc, f, o_p_pii, (void *)df);}
s7_p_pii_t s7_p_pii_function(s7_pointer f) {return((s7_p_pii_t)opt_func(f, o_p_pii));}

void s7_set_p_piip_function(s7_scheme *sc, s7_pointer f, s7_p_piip_t df) {add_opt_func(sc, f, o_p_piip, (void *)df);}
s7_p_piip_t s7_p_piip_function(s7_pointer f) {return((s7_p_piip_t)opt_func(f, o_p_piip));}

void s7_set_p_pi_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pi_t df) {add_opt_func(sc, f, o_p_pi_unchecked, (void *)df);}
s7_p_pi_t s7_p_pi_unchecked_function(s7_pointer f) {return((s7_p_pi_t)opt_func(f, o_p_pi_unchecked));}

void s7_set_p_pip_unchecked_function(s7_scheme *sc, s7_pointer f, s7_p_pip_t df) {add_opt_func(sc, f, o_p_pip_unchecked, (void *)df);}
s7_p_pip_t s7_p_pip_unchecked_function(s7_pointer f) {return((s7_p_pip_t)opt_func(f, o_p_pip_unchecked));}

void s7_set_b_pp_unchecked_function(s7_scheme *sc, s7_pointer f, s7_b_pp_t df) {add_opt_func(sc, f, o_b_pp_unchecked, (void *)df);}
s7_b_pp_t s7_b_pp_unchecked_function(s7_pointer f) {return((s7_b_pp_t)opt_func(f, o_b_pp_unchecked));}

void s7_set_p_i_function(s7_scheme *sc, s7_pointer f, s7_p_i_t df) {add_opt_func(sc, f, o_p_i, (void *)df);}
s7_p_i_t s7_p_i_function(s7_pointer f) {return((s7_p_i_t)opt_func(f, o_p_i));}

void s7_set_p_ii_function(s7_scheme *sc, s7_pointer f, s7_p_ii_t df) {add_opt_func(sc, f, o_p_ii, (void *)df);}
s7_p_ii_t s7_p_ii_function(s7_pointer f) {return((s7_p_ii_t)opt_func(f, o_p_ii));}

void s7_set_d_7piid_function(s7_scheme *sc, s7_pointer f, s7_d_7piid_t df) {add_opt_func(sc, f, o_d_7piid, (void *)df);}
s7_d_7piid_t s7_d_7piid_function(s7_pointer f) {return((s7_d_7piid_t)opt_func(f, o_d_7piid));}

void s7_set_p_dd_function(s7_scheme *sc, s7_pointer f, s7_p_dd_t df) {add_opt_func(sc, f, o_p_dd, (void *)df);}
s7_p_dd_t s7_p_dd_function(s7_pointer f) {return((s7_p_dd_t)opt_func(f, o_p_dd));}

