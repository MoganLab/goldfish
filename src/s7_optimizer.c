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

s7_pointer opt_integer_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (is_symbol(sym))
    {
      s7_pointer slot = s7_slot(sc, sym);
      if ((is_slot(slot)) &&              /* here and below, p can be #<undefined> (if in rootlet) */
	  (is_t_integer(slot_value(slot))))
	return(slot);
    }
  return(NULL);
}

static s7_pointer opt_real_symbol(s7_scheme *sc, s7_pointer sym)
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

static s7_pointer opt_float_symbol(s7_scheme *sc, s7_pointer sym)
{
  if (is_symbol(sym))
    {
      s7_pointer slot = s7_slot(sc, sym);
      if ((is_slot(slot)) &&
	  (is_t_real(slot_value(slot))))
	return(slot);
    }
  return(NULL);
}

static s7_pointer opt_simple_symbol(s7_scheme *sc, s7_pointer sym)
{
  s7_pointer slot = s7_slot(sc, sym);
  if ((is_slot(slot)) &&
      (!has_methods(slot_value(slot))))
    return(slot);
  return(NULL);
}

static s7_pointer opt_types_match(s7_scheme *sc, s7_pointer check, s7_pointer sym)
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

static s7_pointer opt_bool_any(s7_scheme *sc)     {opt_info *o = sc->opts[0]; return((q_call(o).fb(o)) ? sc->T : sc->F);}
s7_pointer opt_float_any_nv(s7_scheme *sc) {opt_info *o = sc->opts[0]; q_call(o).fd(o); return(NULL);}
s7_pointer opt_int_any_nv(s7_scheme *sc)   {opt_info *o = sc->opts[0]; q_call(o).fi(o); return(NULL);}
s7_pointer opt_bool_any_nv(s7_scheme *sc)  {opt_info *o = sc->opts[0]; q_call(o).fb(o); return(NULL);}
s7_pointer opt_cell_any_nv(s7_scheme *sc)  {opt_info *o = sc->opts[0]; return(q_call(o).fp(o));} /* this is faster than returning null */

static s7_pointer opt_make_float(s7_scheme *sc) {opt_info *o = sc->opts[0]; return(make_real(sc, q_call(o).fd(o)));}
static s7_pointer opt_make_int(s7_scheme *sc)   {opt_info *o = sc->opts[0]; return(make_integer(sc, q_call(o).fi(o)));}
static s7_pointer opt_wrap_cell(s7_scheme *sc)  {opt_info *o = sc->opts[0]; return(q_call(o).fp(o));}
static s7_pointer opt_wrap_bool(s7_scheme *sc)  {opt_info *o = sc->opts[0]; return((q_call(o).fb(o)) ? sc->T : sc->F);}

bool p_to_b(opt_info *o)          {return(q_temp(o).fp(o) != o->sc->F);}
static s7_pointer d_to_p(opt_info *o)    {return(make_real(o->sc, q_temp(o).fd(o)));}
static s7_pointer d_to_p_nr(opt_info *o) {q_temp(o).fd(o); return(NULL);}
static s7_pointer i_to_p(opt_info *o)    {return(make_integer(o->sc, q_temp(o).fi(o)));}
static s7_pointer i_to_p_nr(opt_info *o) {q_temp(o).fi(o); return(NULL);}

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

static s7_int opt_i_c(opt_info *o) {return(q_arg1(o).i);}
static s7_int opt_i_s(opt_info *o) {return(integer(slot_value(q_arg1(o).p)));}

static bool opt_int_not_pair(s7_scheme *sc, s7_pointer expr)
{
  opt_info *opc;
  if (is_t_integer(expr))
    {
      opc = alloc_opt_info(sc);
      q_arg1(opc).i = integer(expr);
      q_call(opc).fi = opt_i_c;
      return_true(sc, expr);
    }
  {
    s7_pointer slot = opt_integer_symbol(sc, expr);
    if (!slot) return_false(sc, expr);
    opc = alloc_opt_info(sc);
    q_arg1(opc).p = slot;
    q_call(opc).fi = opt_i_s;
  }
  return_true(sc, expr);
}

/* -------- i_i|d|p -------- */

static s7_int opt_i_i_c(opt_info *o)  {return(q_func(o).i_i_f(q_arg1(o).i));}
static s7_int opt_i_i_s(opt_info *o)  {return(q_func(o).i_i_f(integer(slot_value(q_arg1(o).p))));}
static s7_int opt_i_7i_c(opt_info *o) {return(q_func(o).i_7i_f(o->sc, q_arg1(o).i));}
static s7_int opt_i_7i_s(opt_info *o) {return(q_func(o).i_7i_f(o->sc, integer(slot_value(q_arg1(o).p))));}
static s7_int opt_i_7i_s_rand(opt_info *o) {return(random_i_7i(o->sc, integer(slot_value(q_arg1(o).p))));}
static s7_int opt_i_d_c(opt_info *o)  {return(q_func(o).i_7d_f(o->sc, q_arg1(o).x));}
static s7_int opt_i_d_s(opt_info *o)  {return(q_func(o).i_7d_f(o->sc, real(slot_value(q_arg1(o).p))));}

static s7_int opt_i_i_f(opt_info *o)  {return(q_func(o).i_i_f(q_i_func1_call(o)));}
static s7_int opt_i_7i_f(opt_info *o) {return(q_func(o).i_7i_f(o->sc, q_i_func1_call(o)));}
static s7_int opt_i_7d_f(opt_info *o) {return(q_func(o).i_7d_f(o->sc, q_d_func1_call(o)));}
static s7_int opt_i_7p_f(opt_info *o) {return(q_func(o).i_7p_f(o->sc, q_p_func1_call(o)));}
static s7_int opt_i_7p_f_cint(opt_info *o) {return(char_to_integer_i_7p(o->sc, q_p_func1_call(o)));} /* from opt_set_p_i_f */

static s7_int opt_i_i_s_abs(opt_info *o) {return(abs_i_i(integer(slot_value(q_arg1(o).p))));}
static s7_int opt_i_i_f_abs(opt_info *o) {return(abs_i_i(q_i_func1_call(o)));}


static bool i_idp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_i_t func = s7_i_i_function(s_func);
  s7_i_7i_t func7 = NULL;
  s7_pointer arg1_slot;
  const s7_pointer arg1 = cadr(expr);
  const int32_t start = sc->pc;
  q_func1_arg(opc).o1 = sc->opts[start];
  if (!func)
    func7 = s7_i_7i_function(s_func);
  if ((func) || (func7))
    {
      if (func)
	q_func(opc).i_i_f = func;
      else q_func(opc).i_7i_f = func7;
      if (is_t_integer(arg1))
	{
	  if (q_func(opc).i_i_f == subtract_i_i)
	    {
	      q_arg1(opc).i = -integer(arg1);
	      q_call(opc).fi = opt_i_c;
	    }
	  else
	    {
	      q_arg1(opc).i = integer(arg1);
	      q_call(opc).fi = (func) ? opt_i_i_c : opt_i_7i_c;
	    }
	  return_true(sc, expr);
	}
      arg1_slot = opt_integer_symbol(sc, arg1);
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  q_call(opc).fi = (func) ? ((func == abs_i_i) ? opt_i_i_s_abs : opt_i_i_s) : ((func7 == random_i_7i) ? opt_i_7i_s_rand : opt_i_7i_s);
	  return_true(sc, expr);
	}
      if (int_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fi = q_call(sc->opts[start]).fi;
	  q_call(opc).fi = (func) ? ((func == abs_i_i) ? opt_i_i_f_abs : opt_i_i_f) : opt_i_7i_f;
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  if (!is_t_ratio(arg1))
    {
      const s7_i_7d_t idf = s7_i_7d_function(s_func);
      if (idf)
	{
	  q_func(opc).i_7d_f = idf;
	  if (is_small_real(arg1))
	    {
	      q_arg1(opc).x = s7_number_to_real(sc, arg1);
	      q_call(opc).fi = opt_i_d_c;
	      return_true(sc, expr);
	    }
	  arg1_slot = opt_float_symbol(sc, arg1);
	  if (arg1_slot)
	    {
	      q_arg1(opc).p = arg1_slot;
	      q_call(opc).fi = opt_i_d_s;
	      return_true(sc, expr);
	    }
	  if (float_optimize(sc, cdr(expr)))
	    {
	      q_call(opc).fi = opt_i_7d_f;
	      q_func1(opc).fd = q_call(sc->opts[start]).fd;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  {
    s7_i_7p_t ipf = s7_i_7p_function(s_func);
    if (ipf)
      {
	q_func(opc).i_7p_f = ipf;
	if (cell_optimize(sc, cdr(expr)))
	  {
	    q_call(opc).fi = (ipf == char_to_integer_i_7p) ? opt_i_7p_f_cint : opt_i_7p_f;
	    q_func1(opc).fp = q_call(sc->opts[start]).fp;
	    return_true(sc, expr);
	  }
	sc->pc = start;
      }}
  return_false(sc, expr);
}

/* -------- i_pi -------- */

static s7_int opt_i_7pi_ss(opt_info *o)      {return(q_func(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
s7_int opt_i_pi_ss_ivref(opt_info *o) {return(int_vector(slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_pi_ss_bvref(opt_info *o) {return(byte_vector(slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_7pi_sf(opt_info *o)      {return(q_func(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), q_i_func2_call(o)));}

/* how can i_7pi_ss be hit? */

static bool i_7pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  s7_i_7pi_t pfunc = s7_i_7pi_function(s_func);
  if (!pfunc)
    {
      if ((is_eq_initial_c_function_data(sc->vector_ref_symbol, s_func)) &&
	  (is_normal_symbol(cadr(expr)))) /* (vector-ref <int-vector> <int>)? */
	{
	  const s7_pointer v_slot = s7_slot(sc, cadr(expr));
	  if (is_slot(v_slot))
	    {
	      const s7_pointer vec = slot_value(v_slot);
	      if (is_int_vector(vec))
		{
		  pfunc = int_vector_ref_i_7pi;
		  s_func = initial_value(sc->int_vector_ref_symbol);
		  /* a normal vector can have vector-typer integer? if it's set after vector creation, but that can't be optimized much */
		}
	      else
		if (is_byte_vector(vec))
		  {
		    pfunc = byte_vector_ref_i_7pi;
		    s_func = initial_value(sc->byte_vector_ref_symbol);
		  }}}
      if (!pfunc) return_false(sc, expr);
    }
  sig = c_function_signature(s_func);
  if (is_pair(sig))
    {
      s7_pointer slot;
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
      const int32_t start = sc->pc;
      if ((is_symbol(cadr(sig))) &&
	  (is_symbol(arg1)) &&
	  (slot = opt_types_match(sc, cadr(sig), arg1)))
	{
	  s7_pointer arg2_slot;
	  q_arg1(opc).p = slot;
	  if ((s_func == global_value(sc->int_vector_ref_symbol)) && /* ivref etc */
	      ((!is_int_vector(slot_value(slot))) ||
	       (vector_rank(slot_value(slot)) > 1)))
	    return_false(sc, expr);
	  if ((s_func == global_value(sc->byte_vector_ref_symbol)) && /* bvref etc */
	      ((!is_byte_vector(slot_value(slot))) ||
	       (vector_rank(slot_value(slot)) > 1)))
	    return_false(sc, expr);

	  q_func(opc).i_7pi_f = pfunc;
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      q_call(opc).fi = opt_i_7pi_ss;
	      if ((s_func == global_value(sc->int_vector_ref_symbol)) &&
		  (loop_end_fits(q_arg2(opc).p, vector_length(slot_value(q_arg1(opc).p)))))
		{
		  q_call(opc).fi = opt_i_pi_ss_ivref;
		  q_func(opc).i_7pi_f = int_vector_ref_i_pi_direct;
		}
	      else
		if ((s_func == global_value(sc->byte_vector_ref_symbol)) &&
		    (loop_end_fits(q_arg2(opc).p, vector_length(slot_value(q_arg1(opc).p)))))
		  {
		    q_call(opc).fi = opt_i_pi_ss_bvref;
		    q_func(opc).i_7pi_f = byte_vector_ref_i_7pi_direct;
		  }
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_call(opc).fi = opt_i_7pi_sf;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi; /* q_call(o1)? */
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- i_ii -------- */

static s7_int opt_i_ii_cc(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, q_arg2(o).i));}
static s7_int opt_i_ii_cs(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_ii_cs_mul(opt_info *o) {return(q_arg1(o).i * integer(slot_value(q_arg2(o).p)));}
static s7_int opt_i_ii_sc(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}
static s7_int opt_i_ii_sc_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + q_arg2(o).i);} /* +1 is not faster */
s7_int opt_i_ii_sc_sub(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) - q_arg2(o).i);} /* -1 is not faster */
static s7_int opt_i_ii_ss(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_ii_ss_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + integer(slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_ii_ss_add(opt_info *o) {return(make_integer(o->sc, integer(slot_value(q_arg1(o).p)) + integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_ii_cf(opt_info *o)     {return(q_func(o).i_ii_f(q_arg1(o).i, q_i_func2_call(o)));}
static s7_int opt_i_ii_cf_mul(opt_info *o) {return(q_arg1(o).i * q_i_func2_call(o));}
static s7_int opt_i_ii_sf(opt_info *o)     {return(q_func(o).i_ii_f(integer(slot_value(q_arg1(o).p)), q_i_func2_call(o)));}
static s7_int opt_i_ii_sf_add(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) + q_i_func2_call(o));}
static s7_int opt_i_ii_fc(opt_info *o)     {return(q_func(o).i_ii_f(q_i_func1_call(o), q_arg2(o).i));}
static s7_int opt_i_ii_fc_add(opt_info *o) {return(q_i_func1_call(o) + q_arg2(o).i);}
static s7_int opt_i_ii_fc_mul(opt_info *o) {return(q_i_func1_call(o) * q_arg2(o).i);}
/* returning s7_int so overflow->real is not doable here, so
 *   (define (func) (do ((x 0) (i 0 (+ i 1))) ((= i 1) x) (set! x (* (lognot 4294967297) 4294967297)))) (func) (func)
 *   will return -12884901890 rather than -18446744086594454000.0, 4294967297 > sqrt(fixmost)
 *   This affects all the opt arithmetical functions.  Unfortunately the gmp version also gets -12884901890!
 *   We need to make sure none of these are available in the gmp version.
 */

static s7_int opt_i_ii_ff(opt_info *o) {return(q_func(o).i_ii_f(q_i_func1_call(o), q_i_func2_call(o)));}
static s7_int opt_i_7ii_ff_quo(opt_info *o) {return(quotient_i_7ii(o->sc, q_i_func1_call(o), q_i_func2_call(o)));}
static s7_int opt_i_7ii_fc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_i_func1_call(o), q_arg2(o).i));}

static s7_int opt_i_ii_fco(opt_info *o)
{
  return(q_func(o).i_ii_f(q_func1(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))), q_arg3(o).i));
}

static s7_int opt_i_ii_fco_ivref_add(opt_info *o)
{
  return(int_vector_ref_i_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))) + q_arg3(o).i);
}  /* tref */

static s7_int opt_i_7ii_fco(opt_info *o)
{
  return(q_func(o).i_7ii_f(o->sc, q_func1(o).i_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))), q_arg3(o).i));
}

static bool i_ii_fc_combinable(s7_scheme *sc, opt_info *opc, s7_i_ii_t func)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fi == opt_i_7pi_ss) || (q_call(o1).fi == opt_i_pi_ss_ivref))
	{
	  q_arg3(opc).i = q_arg2(opc).i;
	  q_func1(opc).i_7pi_f = q_func(o1).i_7pi_f;
	  q_arg1(opc).p = q_arg1(o1).p;
	  q_arg2(opc).p = q_arg2(o1).p;
	  if (func)
	    q_call(opc).fi = ((q_func(opc).i_ii_f == add_i_ii) &&
				(q_func1(opc).i_7pi_f == int_vector_ref_i_pi_direct)) ? opt_i_ii_fco_ivref_add : opt_i_ii_fco;
	  else q_call(opc).fi = opt_i_7ii_fco;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static s7_int opt_i_7ii_cc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, q_arg2(o).i));}
static s7_int opt_i_7ii_cs(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_7ii_sc(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}
static s7_int opt_i_7ii_ss(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}
static s7_int opt_i_7ii_cf(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, q_arg1(o).i, q_i_func2_call(o)));}
static s7_int opt_i_7ii_sf(opt_info *o) {return(q_func(o).i_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), q_i_func2_call(o)));}

static s7_int opt_i_7ii_ff(opt_info *o)
{
  s7_int i1 = q_i_func1_call(o);
  s7_int i2 = q_i_func2_call(o);
  return(q_func(o).i_7ii_f(o->sc, i1, i2));
}

static s7_int opt_add_i_random_i(opt_info *o)      {return(q_arg1(o).i + (s7_int)(q_arg2(o).i * s7_next_random(o->sc->default_random_state)));}
static s7_int opt_subtract_random_i_i(opt_info *o) {return((s7_int)(q_arg1(o).i * s7_next_random(o->sc->default_random_state)) - q_arg2(o).i);}

static bool i_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_ii_t ifunc = s7_i_ii_function(s_func);
  s7_i_7ii_t ifunc7 = NULL;
  s7_pointer sig;

  if (!ifunc)
    {
      ifunc7 = s7_i_7ii_function(s_func);
      if (!ifunc7)
	return_false(sc, expr);
    }
  sig = c_function_signature(s_func);
  if (is_pair(sig))
    {
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
      const int32_t start = sc->pc;
      s7_pointer arg1_slot, arg2_slot;
      if (ifunc)
	q_func(opc).i_ii_f = ifunc;
      else q_func(opc).i_7ii_f = ifunc7;

      if (is_t_integer(arg1))
	{
	  q_arg1(opc).i = integer(arg1);
	  if (is_t_integer(arg2))
	    {
	      if (q_func(opc).i_ii_f == add_i_ii)
		{
		  q_arg1(opc).i = integer(arg1) + integer(arg2); /* no overflow check for sc_add case above */
		  q_call(opc).fi = opt_i_c;
		}
	      else
		{
		  q_arg2(opc).i = integer(arg2);
		  q_call(opc).fi = (ifunc) ? opt_i_ii_cc : opt_i_7ii_cc;
		}
	      return_true(sc, expr);
	    }
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == multiply_i_ii) ? opt_i_ii_cs_mul : opt_i_ii_cs;
	      else q_call(opc).fi = opt_i_7ii_cs;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      if (ifunc)
		{
		  q_call(opc).fi = opt_i_ii_cf;       /* caller(sc->opts[start]).fi -> opt_i_7i_c -> func(same_opt).i_7i_f = random_i_7i tmap */
		  if ((ifunc == add_i_ii) && (opc == sc->opts[sc->pc - 2]) &&
		      (q_call(sc->opts[start]).fi == opt_i_7i_c) &&
		      (q_func(sc->opts[start]).i_7i_f == random_i_7i))
		    {
		      q_call(opc).fi = opt_add_i_random_i;
		      q_arg2(opc).i = q_arg1(sc->opts[start]).i;
		      backup_pc(sc);
		    }
		  else if (ifunc == multiply_i_ii) q_call(opc).fi = opt_i_ii_cf_mul;
		}
	      else q_call(opc).fi = opt_i_7ii_cf;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not integer */
      arg1_slot = opt_integer_symbol(sc, arg1);
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  if (is_t_integer(arg2))
	    {
	      q_arg2(opc).i = integer(arg2);
	      if (ifunc)
		{
		  if (q_func(opc).i_ii_f == add_i_ii)
		    q_call(opc).fi = opt_i_ii_sc_add;
		  else q_call(opc).fi = (q_func(opc).i_ii_f == subtract_i_ii) ? opt_i_ii_sc_sub : opt_i_ii_sc; /* add1/sub1 are not faster */
		}
	      else q_call(opc).fi = opt_i_7ii_sc;
	      if ((car(expr) == sc->modulo_symbol) &&
		  (integer(arg2) > 1))
		q_func(opc).i_ii_f = modulo_i_ii_unchecked;
	      else
		{
		  if (car(expr) == sc->ash_symbol)
		    {
		      if (q_arg2(opc).i < 0)
			{
			  q_func(opc).i_ii_f = (q_arg2(opc).i == -1) ? rsh_i_i2_direct : rsh_i_ii_unchecked;
			  q_call(opc).fi = opt_i_ii_sc;
			}
		      else
			if (q_arg2(opc).i < S7_INT_BITS)
			  {
			    q_func(opc).i_ii_f = lsh_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_sc;
			  }}
		  else
		    if (q_arg2(opc).i > 0)
		      {
			/* these assume vunion is a union, not a struct; i_7ii_f otherwise might be leftover from a previous use */
			if (q_func(opc).i_7ii_f == quotient_i_7ii)
			  {
			    q_func(opc).i_ii_f = quotient_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_sc;
			  }
			else
			  if ((q_arg2(opc).i > 1) && (q_func(opc).i_7ii_f == remainder_i_7ii))
			    {
			      q_func(opc).i_ii_f = remainder_i_ii_unchecked;
			      q_call(opc).fi = opt_i_ii_sc;
			    }}}
	      return_true(sc, expr);
	    }

	  /* arg2 not integer, arg1 is int symbol */
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == add_i_ii) ? opt_i_ii_ss_add : opt_i_ii_ss;
	      else q_call(opc).fi = opt_i_7ii_ss;
	      return_true(sc, expr);
	    }
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func2_arg(opc).o1 = sc->opts[start];
	      q_func2(opc).fi = q_call(sc->opts[start]).fi;
	      if (ifunc)
		q_call(opc).fi = (q_func(opc).i_ii_f == add_i_ii) ? opt_i_ii_sf_add : opt_i_ii_sf;
	      else q_call(opc).fi = opt_i_7ii_sf;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not int symbol */
      if (is_t_integer(arg2))
	{
	  q_arg2(opc).i = integer(arg2);
	  q_func1_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	      if (!i_ii_fc_combinable(sc, opc, ifunc))
		{
		  if (ifunc)
		    {
		      if (q_func(opc).i_ii_f == add_i_ii) {q_call(opc).fi = opt_i_ii_fc_add; return_true(sc, expr);}
		      if (q_func(opc).i_ii_f == multiply_i_ii) {q_call(opc).fi = opt_i_ii_fc_mul; return_true(sc, expr);}
		      q_call(opc).fi = opt_i_ii_fc;

		      if ((q_func(opc).i_ii_f == subtract_i_ii) && (opc == sc->opts[sc->pc - 2]) &&
			  (q_call(sc->opts[start]).fi == opt_i_7i_c) &&
			  (q_func(sc->opts[start]).i_7i_f == random_i_7i))
			{
			  q_call(opc).fi = opt_subtract_random_i_i;
			  q_arg1(opc).i = q_arg1(sc->opts[start]).i;
			  backup_pc(sc);
			}}
		  else q_call(opc).fi = opt_i_7ii_fc;
		  if (q_arg2(opc).i > 0)
		    {
		      if (q_func(opc).i_7ii_f == quotient_i_7ii)
			{
			  q_func(opc).i_ii_f = quotient_i_ii_unchecked;
			  q_call(opc).fi = opt_i_ii_fc;
			}
		      else
			if ((q_arg2(opc).i > 1) && (q_func(opc).i_7ii_f == remainder_i_7ii))
			  {
			    q_func(opc).i_ii_f = remainder_i_ii_unchecked;
			    q_call(opc).fi = opt_i_ii_fc;
			  }}}
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	  return_false(sc, expr);
	}

      /* arg1 not integer or symbol, arg2 not integer */
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_call(opc).fi = (ifunc) ? opt_i_ii_ff : ((q_func(opc).i_7ii_f == quotient_i_7ii) ? opt_i_7ii_ff_quo : opt_i_7ii_ff);
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- i_iii -------- */

static s7_int opt_i_iii_fff(opt_info *o)
{
  s7_int i1 = q_i_func1_call(o);
  s7_int i2 = q_i_func2_call(o);
  s7_int i3 = q_i_func3_call(o);
  return(q_func(o).i_iii_f(i1, i2, i3));
}

static bool i_iii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  const s7_i_iii_t ifunc = s7_i_iii_function(s_func);
  if (!ifunc) return_false(sc, expr);
  q_func1_arg(opc).o1 = sc->opts[start];
  if (int_optimize(sc, cdr(expr)))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdddr(expr)))
	    {
	      q_func(opc).i_iii_f = ifunc;
	      q_call(opc).fi = opt_i_iii_fff;
	      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- i_7pii -------- */

s7_int opt_i_7pii_ssf(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_i_func1_call(o)));
}

s7_int opt_i_7pii_ssf_vset(opt_info *o)
{
  return(int_vector_set_i_7pii_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_i_func1_call(o)));
}

s7_int opt_i_7pii_ssc(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_arg3(o).i));
}

static s7_int opt_i_7pii_sss(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p))));
}

static s7_int opt_i_pii_sss_ivref_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  return(int_vector(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))));
}

static s7_int opt_i_7pii_sif(opt_info *o)
{
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i, q_i_func3_call(o)));
}

static s7_int opt_i_7pii_sff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  return(q_func(o).i_7pii_f(o->sc, slot_value(q_arg1(o).p), i1, i2));
}

static bool is_target_or_its_alias(const s7_pointer symbol, const s7_pointer symfunc, s7_pointer target)
{
  return((symbol == target) || (is_eq_initial_value(target, symfunc)));
}

static bool opt_int_vector_set(s7_scheme *sc, int32_t otype, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp);

static bool i_7pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  const s7_i_7pii_t pfunc = s7_i_7pii_function(s_func);
  if (!pfunc) return_false(sc, expr);
  sig = c_function_signature(s_func);
  if ((is_pair(sig)) &&
      (is_symbol(cadr(expr))))
    {
      s7_pointer slot, fname = car(expr);

      if ((is_target_or_its_alias(fname, s_func, sc->int_vector_set_symbol)) ||
	  (is_target_or_its_alias(fname, s_func, sc->byte_vector_set_symbol)))
	return(opt_int_vector_set(sc, (fname == sc->int_vector_set_symbol) ? 1 : 0, opc, cadr(expr), cddr(expr), NULL, cdddr(expr)));

      slot = opt_types_match(sc, cadr(sig), cadr(expr));
      if (slot)
	{
	  s7_pointer arg2, arg2_slot;
	  const int32_t start = sc->pc;
	  q_arg1(opc).p = slot;

	  if (((is_target_or_its_alias(fname, s_func, sc->int_vector_ref_symbol)) ||
	       (is_target_or_its_alias(fname, s_func, sc->byte_vector_ref_symbol))) &&
	      (vector_rank(slot_value(slot)) != 2))
	    return_false(sc, expr);

	  arg2 = caddr(expr);
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      s7_pointer arg3_slot;
	      q_arg2(opc).p = arg2_slot;
	      arg3_slot = opt_integer_symbol(sc, cadddr(expr));
	      if (arg3_slot)
		{
		  q_arg3(opc).p = arg3_slot;
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_sss;
		  if ((pfunc == int_vector_ref_i_7pii) &&
		      (loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		    q_call(opc).fi = opt_i_pii_sss_ivref_unchecked;
		  return_true(sc, expr);
		}
	      if (int_optimize(sc, cdddr(expr)))
		{
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_ssf;
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fi = q_call(sc->opts[start]).fi;
		  return_true(sc, expr);
		}
	      return_false(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cdddr(expr)))
		{
		  q_func(opc).i_7pii_f = pfunc;
		  q_call(opc).fi = opt_i_7pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- i_7piii -------- */

static s7_int opt_i_7piii_sssf(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
			     integer(slot_value(q_arg3(o).p)), q_i_func3_call(o)));
}

static s7_int opt_i_piii_sssf_ivset_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  s7_int val = q_i_func3_call(o);
  int_vector(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))) = val;
  return(val);
}

static s7_int opt_i_7piii_sssc(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				   integer(slot_value(q_arg3(o).p)), q_arg4(o).i));
}

static s7_int opt_i_7piii_ssss(opt_info *o)
{
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				   integer(slot_value(q_arg3(o).p)), integer(slot_value(q_arg4(o).p))));
}

static s7_int opt_i_7piii_sfff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  s7_int i3 = q_i_func4_call(o);
  return(q_func(o).i_7piii_f(o->sc, slot_value(q_arg1(o).p), i1, i2, i3));
}

static bool opt_i_7piii_args(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp)
{
  /* opc->[5] is the called function (int-vector-set! etc) */
  s7_pointer slot2 = opt_integer_symbol(sc, car(indexp2));
  if (slot2)
    {
      s7_pointer slot1;
      q_arg3(opc).p = slot2;
      slot1 = opt_integer_symbol(sc, car(indexp1));
      if (slot1)
	{
	  s7_pointer slot3;
	  q_arg2(opc).p = slot1;
	  if (is_t_integer(car(valp)))
	    {
	      q_call(opc).fi = opt_i_7piii_sssc;
	      q_arg4(opc).i = integer(car(valp));
	      return_true(sc, NULL);
	    }
	  slot3 = opt_integer_symbol(sc, car(valp));
	  if (slot3)
	    {
	      q_arg4(opc).p = slot3;
	      q_call(opc).fi = opt_i_7piii_ssss;
	      return_true(sc, NULL);
	    }
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, valp))
	    {
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      q_call(opc).fi = opt_i_7piii_sssf;
	      if ((q_func(opc).i_7piii_f == int_vector_set_i_7piii) &&
		  (loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) &&
		  (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		q_call(opc).fi = opt_i_piii_sssf_ivset_unchecked;
	      return_true(sc, NULL);
	    }}
      return_false(sc, valp);
    }
  q_func2_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, indexp1))
    {
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, indexp2))
	{
	  q_func4_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, valp))
	    {
	      q_call(opc).fi = opt_i_7piii_sfff;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      q_func4(opc).fi = q_func4_arg(opc).q_call(o1).fi;
	      return_true(sc, NULL);
	    }}}
  return_false(sc, indexp1);
}

static bool opt_int_vector_set(s7_scheme *sc, int32_t otype, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp)
{
  s7_pointer settee = s7_slot(sc, v);
  if ((is_slot(settee)) &&
      (!is_immutable(slot_value(settee))))
    {
      const s7_pointer vect = slot_value(settee);
      const bool int_case = (is_int_vector(vect));
      q_arg1(opc).p = settee; /* either ipii or ipiii arg1 */
      if ((int_case) || (is_byte_vector(vect)))
	{
	  if ((otype >= 0) && (otype != ((int_case) ? 1 : 0)))
	    return_false(sc, indexp1);
	  if ((!indexp2) &&
	      (vector_rank(vect) == 1)) /* q_ipii case */
	    {
	      s7_pointer slot;
	      q_func(opc).i_7pii_f = (int_case) ? int_vector_set_i_7pii : byte_vector_set_i_7pii;
	      slot = opt_integer_symbol(sc, car(indexp1));
	      if (slot)
		{
		  const int32_t start = sc->pc;
		  q_arg2(opc).p = slot;
		  if (loop_end_fits(q_arg2(opc).p, vector_length(vect)))
		    q_func(opc).i_7pii_f = (int_case) ? int_vector_set_i_7pii_direct : byte_vector_set_i_7pii_direct;
		  if ((is_pair(valp)) &&
		      (is_null(cdr(valp))) &&
		      (is_t_integer(car(valp))))
		    {
		      q_arg3(opc).i = integer(car(valp));
		      q_call(opc).fi = opt_i_7pii_ssc;
		      return_true(sc, NULL);
		    }
		  if (!int_optimize(sc, valp))
		    return_false(sc, valp);
		  q_call(opc).fi = (q_func(opc).i_7pii_f == int_vector_set_i_7pii_direct) ? opt_i_7pii_ssf_vset : opt_i_7pii_ssf;
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fi = q_call(sc->opts[start]).fi;
		  return_true(sc, NULL);
		}
	      q_func2_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, indexp1))
		{
		  q_func3_arg(opc).o1 = sc->opts[sc->pc];
		  if (int_optimize(sc, valp))
		    {
		      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		      if (q_func2(opc).fi == opt_i_c) /* (int-vector-set! v 0 (floor (sqrt i))) */
			{
			  q_call(opc).fi = opt_i_7pii_sif;
			  q_arg2(opc).i = q_func2_arg(opc).q_arg1(o1).i;
			}
		      else q_call(opc).fi = opt_i_7pii_sff;
		      return_true(sc, NULL);
		    }}
	      return_false(sc, valp);
	    }
	  if ((indexp2) &&
	      (vector_rank(vect) == 2)) /* q_ipiii case */
	    {
	      q_func(opc).i_7piii_f = (int_case) ? int_vector_set_i_7piii : byte_vector_set_i_7piii;
	      return(opt_i_7piii_args(sc, opc, indexp1, indexp2, valp));
	    }}}
  return_false(sc, v);
}

static bool i_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len)
{
  const s7_pointer obj = slot_value(s_slot);
  if ((is_int_vector(obj)) || (is_byte_vector(obj)))
    {
      const bool int_case = is_int_vector(obj);
      s7_pointer slot;

      if ((len == 2) && /* ipi case */
	  (vector_rank(obj) == 1))
	{
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  slot = opt_integer_symbol(sc, cadr(expr));
	  if (slot)
	    {
	      q_call(opc).fi = opt_i_7pi_ss;
	      q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_7pi : byte_vector_ref_i_7pi;
	      q_arg2(opc).p = slot;
	      if (loop_end_fits(q_arg2(opc).p, vector_length(obj)))
		q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_pi_direct : byte_vector_ref_i_7pi_direct;
		  /* not q_call(opc).fi = opt_i_pi_ss_ivref -- this causes a huge slowdown in dup.scm?? */
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (!int_optimize(sc, cdr(expr)))
	    return_false(sc, expr);
	  q_call(opc).fi = opt_i_7pi_sf;
	  q_func(opc).i_7pi_f = (int_case) ? int_vector_ref_i_7pi : byte_vector_ref_i_7pi;
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  return_true(sc, expr);
	}
      if ((len == 3) && /* ipii case */
	  (vector_rank(obj) == 2))
	{
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  slot = opt_integer_symbol(sc, cadr(expr));
	  if (slot)
	    {
	      q_arg2(opc).p = slot;
	      slot = opt_integer_symbol(sc, caddr(expr));
	      if (!slot)
		return_false(sc, expr);
	      q_func(opc).i_7pii_f = (int_case) ? int_vector_ref_i_7pii : byte_vector_ref_i_7pii;
	      q_arg3(opc).p = slot;
	      q_call(opc).fi = opt_i_7pii_sss;
	      if ((int_case) &&
		  (loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
		  (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))))
		q_call(opc).fi = opt_i_pii_sss_ivref_unchecked;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cddr(expr)))
		{
		  q_func(opc).i_7pii_f = (int_case) ? int_vector_ref_i_7pii : byte_vector_ref_i_7pii;
		  q_call(opc).fi = opt_i_7pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

static bool i_7piii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_i_7piii_t func = s7_i_7piii_function(s_func);
  if ((func) && (is_symbol(cadr(expr))))
    {
      s7_pointer settee;
      if ((is_target_or_its_alias(car(expr), s_func, sc->int_vector_set_symbol)) ||
	  (is_target_or_its_alias(car(expr), s_func, sc->byte_vector_set_symbol)))
	return(opt_int_vector_set(sc, (car(expr) == sc->int_vector_set_symbol) ? 1 : 0, opc, cadr(expr), cddr(expr), cdddr(expr), cddddr(expr)));

      settee = s7_slot(sc, cadr(expr));
      if (is_slot(settee))
	{
	  s7_pointer vect = slot_value(settee);
	  if ((is_int_vector(vect)) && (vector_rank(vect) == 3))
	    {
	      q_func(opc).i_7piii_f = func;
	      q_arg1(opc).p = settee;
	      return(opt_i_7piii_args(sc, opc, cddr(expr), cdddr(expr), cddddr(expr)));
	    }}}
  return_false(sc, expr);
}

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

static s7_int opt_i_add_any_f(opt_info *o)
{
  s7_int sum = 0;
  for (s7_int i = 0; i < q_i_am_args(o).i; i++)
    {
      opt_info *o1 = q_i_am_arg(o, i).o1;
#if WITH_WARNINGS && HAVE_OVERFLOW_CHECKS
      s7_int new_val, val = q_call(o1).fi(o1); /* this is not worth all this bother */
      if (add_overflow(sum, val, &new_val))
	{
	  s7_warn(o->sc, 128, "integer add overflow: (+ %" ld64 " %" ld64 ")\n", sum, val);
	  return(sum);
	}
      sum = new_val;
#else
      sum += q_call(o1).fi(o1);
#endif
    }
  return(sum);
}

static s7_int opt_i_add2(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  return(sum + q_i_am_func2_call(o));
}

static s7_int opt_i_mul2(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  return(sum * q_i_am_func2_call(o));
}

static s7_int opt_i_add3(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum +=       q_i_am_func2_call(o);
  return(sum + q_i_am_func3_call(o));
}

static s7_int opt_i_mul3(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum *=       q_i_am_func2_call(o);
  return(sum * q_i_am_func3_call(o));
}

static s7_int opt_i_add4(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum +=       q_i_am_func2_call(o);
  sum +=       q_i_am_func3_call(o);
  return(sum + q_i_am_func4_call(o));
}

static s7_int opt_i_mul4(opt_info *o)
{
  s7_int sum = q_i_am_func1_call(o);
  sum *=       q_i_am_func2_call(o);
  sum *=       q_i_am_func3_call(o);
  return(sum * q_i_am_func4_call(o));
}

static s7_int opt_i_mul_any_f(opt_info *o)
{
  s7_int sum = 1;
  for (s7_int i = 0; i < q_i_am_args(o).i; i++)
    {
      opt_info *o1 = q_i_am_arg(o, i).o1;
      sum *= q_call(o1).fi(o1);
    }
  return(sum);
}

static bool i_add_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr)
{
  s7_pointer p;
  const s7_pointer head = car(expr);
  int32_t cur_len;
  const int32_t start = sc->pc;
  for (cur_len = 0, p = cdr(expr); (is_pair(p)) && (cur_len < (num_vunions - 2)); p = cdr(p), cur_len++)
    {
      q_i_am_arg(opc, cur_len).o1 = sc->opts[sc->pc];
      if (!int_optimize(sc, p))
	break;
    }
  if (is_null(p))
    {
      q_i_am_args(opc).i = cur_len;
      if (cur_len <= 4)
	for (int32_t i = 0; i < cur_len; i++)
	  q_i_am_func(opc, i).fi = q_i_am_arg(opc, i).q_call(o1).fi;
      if (cur_len == 2)
	q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add2 : opt_i_mul2;
      else
	if (cur_len == 3)
	  q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add3 : opt_i_mul3;
	else
	  if (cur_len == 4)
	    q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add4 : opt_i_mul4;
	  else q_call(opc).fi = (head == sc->add_symbol) ? opt_i_add_any_f : opt_i_mul_any_f;
      return_true(sc, expr);
    }
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- set_i_i -------- */

s7_int opt_set_i_i_f(opt_info *o)
{
  s7_int x = q_func(o).fi(q_arg2(o).o1);
  slot_set_value(q_arg1(o).p, make_integer(o->sc, x));
  return(x);
}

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

s7_int opt_set_i_i_fm(opt_info *o) /* called in increment: (set! sum (+ sum (...))) where all are ints */
{
  s7_int x = q_func(o).fi(q_arg2(o).o1);
  check_mutability(o->sc, o, __func__, __LINE__);
  set_integer(slot_value(q_arg1(o).p), x);
  return(x);
}

s7_int opt_set_i_i_fo(opt_info *o)
{
  s7_int x = integer(slot_value(q_arg3(o).p)) + q_arg2(o).i;
  slot_set_value(q_arg1(o).p, make_integer(o->sc, x));
  return(x);
}

s7_int opt_set_i_i_fom(opt_info *o)
{
  s7_int x = integer(slot_value(q_arg3(o).p)) + q_arg2(o).i;
  check_mutability(o->sc, o, __func__, __LINE__);
  set_integer(slot_value(q_arg1(o).p), x);
  return(x);
}

static bool set_i_i_f_combinable(s7_scheme *sc, opt_info *opc)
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

static bool i_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  if ((car(expr) == sc->set_symbol) &&
      (len == 3))
    {
      const s7_pointer arg1 = cadr(expr);
      opt_info *opc = alloc_opt_info(sc);
      if (is_symbol(arg1))  /* (set! i 3) */
	{
	  s7_pointer settee;
	  if (is_immutable(arg1))
	    return_false(sc, expr);
	  settee = s7_slot(sc, arg1);
	  if ((is_slot(settee)) &&
	      (is_t_integer(slot_value(settee))) &&
	      (!is_immutable_slot(settee)) &&
	      ((!slot_has_setter(settee)) ||
	       ((is_c_function(slot_setter(settee))) &&
		((is_eq_initial_c_function_data(sc->is_integer_symbol, slot_setter(settee))) ||
		 (c_function_call(slot_setter(settee)) == b_is_integer_setter)))))
	    /* opt set! won't change type, and it is an integer now (and we might not hit opt_cell_set) */
	    {
	      opt_info *o1 = sc->opts[sc->pc];
	      q_arg1(opc).p = settee;
	      if (int_optimize(sc, cddr(expr)))
		{
		  if (set_i_i_f_combinable(sc, opc))
		    return_true(sc, expr);
		  q_call(opc).fi = (is_mutable_integer(slot_value(q_arg1(opc).p))) ? opt_set_i_i_fm : opt_set_i_i_f;
		  /* only a few opt_set_i_i_f|fo's remain in valcall suite */
		  q_arg2(opc).o1 = o1;
		  q_func(opc).fi = q_call(o1).fi;
		  return_true(sc, expr);
		}}}
      else
	if ((is_pair(arg1)) &&    /* if is_pair(settee) get setter */
	    (is_symbol(car(arg1))) &&
	    (is_pair(cdr(arg1))))
	  {
	    if (is_null(cddr(arg1)))
	      return(opt_int_vector_set(sc, -1, opc, car(arg1), cdr(arg1), NULL, cddr(expr)));
	    if (is_null(cdddr(arg1)))
	      return(opt_int_vector_set(sc, -1, opc, car(arg1), cdr(arg1), cddr(arg1), cddr(expr)));
	  }}
  return_false(sc, expr);
}


/* ------------------------------------- float opts ------------------------------------------- */
static s7_double opt_d_c(opt_info *o) {return(q_arg1(o).x);}
static s7_double opt_d_s(opt_info *o) {return(real(slot_value(q_arg1(o).p)));}

static s7_double opt_D_s(opt_info *o)
{
  s7_pointer x = slot_value(q_arg1(o).p);
  return((is_t_integer(x)) ? (s7_double)(integer(x)) : s7_number_to_real(o->sc, x));
}

static bool opt_float_not_pair(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer slot;
  if (is_small_real(expr))
    {
      opt_info *opc = alloc_opt_info(sc);
      q_arg1(opc).x = s7_number_to_real(sc, expr);
      q_call(opc).fd = opt_d_c;
      return_true(sc, expr);
    }
  slot = opt_real_symbol(sc, expr);
  if (slot)
    {
      opt_info *opc = alloc_opt_info(sc);
      q_arg1(opc).p = slot;
      q_call(opc).fd = (is_t_real(slot_value(slot))) ? opt_d_s : opt_D_s;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

/* -------- d -------- */
static s7_double opt_d_f(opt_info *o) {return(q_func(o).d_f());}

static bool d_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func)  /* (f): (mus-srate), ignore damned ccpcheck! */
{
  const s7_d_t func = s7_d_function(s_func);
  if (!func) return_false(sc, NULL);
  q_call(opc).fd = opt_d_f;
  q_func(opc).d_f = func;
  return_true(sc, NULL);
}

/* -------- d_d -------- */

static s7_double opt_d_d_c(opt_info *o)  {return(q_func(o).d_d_f(q_arg1(o).x));}
static s7_double opt_d_d_s(opt_info *o)  {return(q_func(o).d_d_f(real(slot_value(q_arg1(o).p))));}
static s7_double opt_d_d_s_abs(opt_info *o) {return(abs_d_d(real(slot_value(q_arg1(o).p))));}
static s7_double opt_d_7d_c(opt_info *o) {return(q_func(o).d_7d_f(o->sc, q_arg1(o).x));}
static s7_double opt_d_7d_s(opt_info *o) {return(q_func(o).d_7d_f(o->sc, real(slot_value(q_arg1(o).p))));}

static s7_double opt_d_d_f(opt_info *o)  {return(q_func(o).d_d_f(q_d_func1_call(o)));}
static s7_double opt_d_d_f_abs(opt_info *o) {return(abs_d_d(q_d_func1_call(o)));}
static s7_double opt_d_d_f_sin(opt_info *o) {return(sin_d_d(q_d_func1_call(o)));}
static s7_double opt_d_d_f_cos(opt_info *o) {return(cos_d_d(q_d_func1_call(o)));}
static s7_double opt_d_7d_f(opt_info *o) {return(q_func(o).d_7d_f(o->sc, q_d_func1_call(o)));}
static s7_double opt_d_7d_f_divide(opt_info *o) {return(divide_d_7d(o->sc, q_d_func1_call(o)));}

static s7_double opt_abs_d_ss_fvref(opt_info *o);
static s7_double opt_d_7pi_ss_fvref_direct(opt_info *o);

static bool d_d_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_d_7d_t func7 = NULL;
  const int32_t start = sc->pc;
  const s7_d_d_t func = s7_d_d_function(s_func);
  if (!func) func7 = s7_d_7d_function(s_func);
  if ((func) || (func7))
    {
      s7_pointer arg1_slot;
      const s7_pointer arg1 = cadr(expr);
      if (func)
	q_func(opc).d_d_f = func;
      else q_func(opc).d_7d_f = func7;
      if (is_small_real(arg1))
	{
	  if ((!is_t_real(arg1)) &&                          /* (random 1) != (random 1.0) */
	      ((car(expr) == sc->random_symbol) ||
	       (car(expr) == sc->sin_symbol) || (car(expr) == sc->cos_symbol)))
	    return_false(sc, expr);
	  q_arg1(opc).x = s7_number_to_real(sc, arg1);
	  q_call(opc).fd = (func) ? opt_d_d_c : opt_d_7d_c;
	  return_true(sc, expr);
	}
      arg1_slot = opt_float_symbol(sc, arg1);
      if ((arg1_slot) &&
	  (!has_methods(slot_value(arg1_slot))))
	{
	  q_arg1(opc).p = arg1_slot;
	  q_call(opc).fd = (func) ? ((func == abs_d_d) ? opt_d_d_s_abs : opt_d_d_s) : opt_d_7d_s;
	  return_true(sc, expr);
	}
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cdr(expr)))
	{
	  q_call(opc).fd = (func) ? ((func == abs_d_d) ? opt_d_d_f_abs : ((func == sin_d_d) ? opt_d_d_f_sin :
				        ((func == cos_d_d) ? opt_d_d_f_cos : opt_d_d_f))) :
	                                  ((func7 == divide_d_7d) ? opt_d_7d_f_divide : opt_d_7d_f);
	  /* if (q_call(opc).fd == opt_d_7d_f_divide) in tnum we know the arg is not 0.0, so it could be further optimized (but it's the loop stepper) */
	  q_func1(opc).fd = q_func1_arg(opc).q_call(o1).fd;
	  if ((func == abs_d_d) && (q_func1(opc).fd == opt_d_7pi_ss_fvref_direct))
	    q_call(opc).fd = opt_abs_d_ss_fvref;
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  return_false(sc, expr);
}

/* -------- d_v -------- */
static s7_double opt_d_v(opt_info *o) {return(q_func(o).d_v_f(q_arg1(o).gen));}

static bool d_v_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  const s7_d_v_t flt_func = s7_d_v_function(s_func);
  if (!flt_func) return_false(sc, expr);
  sig = c_function_signature(s_func);
  if ((is_pair(sig)) &&
      (is_symbol(cadr(sig))) &&
      (is_symbol(cadr(expr))))           /* look for (oscil g) or (next-sample reader) */
    {
      s7_pointer slot = opt_types_match(sc, cadr(sig), cadr(expr));
      if (slot)
	{
	  q_arg1(opc).gen = (void *)c_object_value(slot_value(slot));
	  q_func(opc).d_v_f = flt_func;
	  q_call(opc).fd = opt_d_v;
	  return_true(sc, expr);
	}}
  return_false(sc, expr);
}

/* -------- d_p -------- */
static s7_double opt_d_p_s(opt_info *o) {return(q_func(o).d_p_f(slot_value(q_arg1(o).p)));}
static s7_double opt_d_p_f(opt_info *o) {return(q_func(o).d_p_f(q_p_func1_call(o)));}
static s7_double opt_d_7p_s(opt_info *o) {return(q_func(o).d_7p_f(o->sc, slot_value(q_arg1(o).p)));}
static s7_double opt_d_7p_f(opt_info *o) {return(q_func(o).d_7p_f(o->sc, q_p_func1_call(o)));}

static bool d_p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  const s7_d_p_t dpf = s7_d_p_function(s_func); /* mostly clm gens like one_pole (none built-in in s7) */
  s7_d_7p_t d7pf;
  if (!dpf) d7pf = s7_d_7p_function(s_func);
  if ((!dpf) && (!d7pf))
    return_false(sc, expr);
  if (dpf) q_func(opc).d_p_f = dpf; else q_func(opc).d_7p_f = d7pf;
  if (is_symbol(cadr(expr)))
    {
      s7_pointer slot = opt_simple_symbol(sc, cadr(expr));
      if (!slot)
	return_false(sc, expr);
      q_arg1(opc).p = slot;
      q_call(opc).fd = (dpf) ? opt_d_p_s : opt_d_7p_s;
      return_true(sc, expr);
    }
  q_func1_arg(opc).o1 = sc->opts[sc->pc];
  if (cell_optimize(sc, cdr(expr)))
    {
      q_call(opc).fd = (dpf) ? opt_d_p_f : opt_d_7p_f;
      q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
      return_true(sc, expr);
    }
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- d_7pi -------- */

static s7_double opt_d_7pi_sc(opt_info *o) {return(q_func(o).d_7pi_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i));}
static s7_double opt_d_7pi_ss(opt_info *o) {return(q_func(o).d_7pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_double opt_d_7pi_sf(opt_info *o) {return(q_func(o).d_7pi_f(o->sc, slot_value(q_arg1(o).p), q_i_func2_call(o)));}
static s7_double opt_d_7pi_ss_fvref(opt_info *o) {return(float_vector_ref_d_7pi(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_double opt_d_7pi_ss_fvref_direct(opt_info *o) {return(float_vector(slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}

static s7_double opt_abs_d_ss_fvref(opt_info *o)
{
  opt_info *o1 = q_func1_arg(o).o1;
  return(abs_d_d(float_vector(slot_value(q_arg1(o1).p), integer(slot_value(q_arg2(o1).p)))));
}

static s7_double opt_d_7pi_ff(opt_info *o) /* hit only in tbig (not even s7test) */
{
  s7_pointer seq = q_p_func1_call(o);
  return(q_func(o).d_7pi_f(o->sc, seq, q_i_func2_call(o)));
}

static bool d_7pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, const s7_pointer expr)
{
  /* float-vector-ref is checked for a 1D float-vector arg, but other callers should do type checking */
  const int32_t start = sc->pc;
  s7_d_7pi_t ifunc = s7_d_7pi_function(s_func); /* ifunc: float_vector_ref_d_7pi, s_func: global_value(sc->float_vector_ref_symbol) */
  if (!ifunc)
    {
      if ((is_eq_initial_c_function_data(sc->vector_ref_symbol, s_func)) && (is_normal_symbol(cadr(expr))))  /* (vector-ref <float-vector> <int>)? */
	{
	  const s7_pointer v_slot = s7_slot(sc, cadr(expr));
	  if (is_slot(v_slot))
	    {
	      const s7_pointer vec = slot_value(v_slot);
	      if ((is_float_vector(vec)) ||
		  ((is_typed_t_vector(vec)) && (typed_vector_typer_symbol(sc, vec) == sc->is_float_symbol)))
		{
		  ifunc = float_vector_ref_d_7pi;
		  if (is_float_vector(vec)) s_func = initial_value(sc->float_vector_ref_symbol);
		}}}
      if (!ifunc) return_false(sc, expr);
    }
  q_func(opc).d_7pi_f = ifunc;
  if (is_symbol(cadr(expr)))  /* (float-vector-ref v i) */
    {
      s7_pointer arg2, arg2_slot, obj;
      q_arg1(opc).p = s7_slot(sc, cadr(expr));
      if (!is_slot(q_arg1(opc).p)) return_false(sc, expr);

      obj = slot_value(q_arg1(opc).p);
      if ((is_target_or_its_alias(car(expr), s_func, sc->float_vector_ref_symbol)) &&
	  ((!is_float_vector(obj)) ||   /* if it's float-vector-ref, make sure obj is a float-vector */
	   (vector_rank(obj) > 1)))
	return_false(sc, expr);        /*   but if it's e.g. (block-ref...), go on */

      arg2 = caddr(expr);
      if (!is_pair(arg2))
	{
	  if (is_t_integer(arg2))
	    {
	      q_arg2(opc).i = integer(arg2);
	      q_call(opc).fd = opt_d_7pi_sc;
	      return_true(sc, expr);
	    }
	  arg2_slot = opt_integer_symbol(sc, arg2);
	  if (!arg2_slot)
	    return_false(sc, expr);
	  q_arg2(opc).p = arg2_slot;
	  q_call(opc).fd = opt_d_7pi_ss;
	  if (is_target_or_its_alias(car(expr), s_func, sc->float_vector_ref_symbol))
	    {
	      q_call(opc).fd = (loop_end_fits(q_arg2(opc).p, vector_length(obj))) ? opt_d_7pi_ss_fvref_direct : opt_d_7pi_ss_fvref;
	      if (q_call(opc).fd == opt_d_7pi_ss_fvref_direct) q_func(opc).d_7pi_f = float_vector_ref_d_7pi_direct;
	    }
	  return_true(sc, expr);
	}
      if (int_optimize(sc, cddr(expr)))
	{
	  q_call(opc).fd = opt_d_7pi_sf;
	  q_func2_arg(opc).o1 = sc->opts[start];
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  return_true(sc, expr);
	}
      sc->pc = start;
      return_false(sc, expr);
    }

  if ((is_target_or_its_alias(car(expr), s_func, sc->float_vector_ref_symbol)) &&
      ((!is_float_vector(cadr(expr))) ||
       (vector_rank(cadr(expr)) > 1)))          /* (float-vector-ref #r2d((.1 .2) (.3 .4)) 3) */
    return_false(sc, expr);

  if (cell_optimize(sc, cdr(expr)))
    {
      opt_info *o2 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_call(opc).fd = opt_d_7pi_ff;
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fp = q_call(sc->opts[start]).fp;
	  q_func2_arg(opc).o1 = o2;
	  q_func2(opc).fi = q_call(o2).fi;
	  return_true(sc, expr);
	}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- d_ip -------- */
static s7_double opt_d_ip_ss(opt_info *o) {return(q_func(o).d_ip_f(integer(slot_value(q_arg1(o).p)), slot_value(q_arg2(o).p)));}

static bool d_ip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr) /* ina/inb clm2xen, ffitest, tgen etc */
{
  const s7_d_ip_t pfunc = s7_d_ip_function(s_func);
  if ((pfunc) && (is_symbol(caddr(expr))))
    {
      s7_pointer arg1_slot = opt_integer_symbol(sc, cadr(expr));
      if (arg1_slot)
	{
	  q_func(opc).d_ip_f = pfunc;
	  q_arg1(opc).p = arg1_slot;
	  q_arg2(opc).p = s7_t_slot(sc, caddr(expr));
	  if (is_slot(q_arg2(opc).p))    /* (with-sound (:reverb jc-reverb) (fm-violin 0 .1 440 .4 :reverb-amount .5)) */
	    {
	      q_call(opc).fd = opt_d_ip_ss;
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

/* -------- d_pd -------- */
static s7_double opt_d_pd_sf(opt_info *o) {return(q_func(o).d_pd_f(slot_value(q_arg1(o).p), q_d_func2_call(o)));}
static s7_double opt_d_pd_ss(opt_info *o) {return(q_func(o).d_pd_f(slot_value(q_arg1(o).p), real(slot_value(q_arg2(o).p))));}

static bool d_pd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr) /* none built-in, many in clm2xen but they're almost never called */
{
  if (is_symbol(cadr(expr)))
    {
      const s7_d_pd_t func = s7_d_pd_function(s_func);
      if (func)
	{
	  s7_pointer arg2_slot;
	  const s7_pointer arg2 = caddr(expr);
	  const int32_t start = sc->pc;
	  q_func(opc).d_pd_f = func;
	  q_arg1(opc).p = s7_t_slot(sc, cadr(expr));
	  if (!is_slot(q_arg1(opc).p)) return_false(sc, expr);
	  arg2_slot = opt_float_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      q_call(opc).fd = opt_d_pd_ss;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (float_optimize(sc, cddr(expr)))
	    {
	      q_call(opc).fd = opt_d_pd_sf;
	      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- d_vd -------- */

static s7_double opt_d_vd_c(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, q_arg2(o).x));}
static s7_double opt_d_vd_s(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_vd_f(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, q_d_func3_call(o)));}
static s7_double opt_d_vd_o(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, q_func3(o).d_v_f(q_func2_arg(o).gen)));}
static s7_double opt_d_vd_o1_mul(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, real(slot_value(q_arg2(o).p)) * q_d_func2_call(o)));}
static s7_double opt_d_vd_o3(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, q_func3(o).d_dd_f(q_func2_arg(o).x, real(slot_value(q_arg2(o).p)))));}
static s7_double opt_d_vd_ff(opt_info *o) {return(q_func(o).d_vd_f(q_arg1(o).gen, q_func3(o).d_vd_f(q_func3_arg(o).gen, q_d_func2_call(o))));}

static s7_double opt_d_vd_o1(opt_info *o)
{
  return(q_func(o).d_vd_f(q_arg1(o).gen, q_func3(o).d_dd_f(real(slot_value(q_arg2(o).p)), q_d_func2_call(o))));
}

static s7_double opt_d_vd_o2(opt_info *o)
{
  return(q_func3(o).d_vd_f(q_arg3(o).gen, q_func1(o).d_vd_f(q_arg2(o).gen, real(slot_value(q_arg4(o).p)))));
}

static s7_double opt_d_dd_cs(opt_info *o);
static s7_double opt_d_dd_sf_mul(opt_info *o);
static s7_double opt_d_dd_sf_add(opt_info *o);
static s7_double opt_d_dd_sf(opt_info *o);

static bool d_vd_f_combinable(s7_scheme *sc, int32_t start)
{
  opt_info *opc = sc->opts[start - 1], *o1 = sc->opts[start];
  if (q_call(o1).fd == opt_d_v)
    {
      q_func2_arg(opc).gen = q_arg1(o1).gen;
      q_func3(opc).d_v_f = q_func(o1).d_v_f;
      q_call(opc).fd = opt_d_vd_o;
      backup_pc(sc);
      return_true(sc, NULL);
    }
  if (q_call(o1).fd == opt_d_vd_s)
    {
      q_func3(opc).d_vd_f = q_func(opc).d_vd_f;       /* [4] <- opc[3] */
      q_arg3(opc).gen = q_arg1(opc).gen;                  /* [12] <- opc[5] */
      q_func1(opc).d_vd_f = q_func(o1).d_vd_f;                 /* [5] <- o1[3]  */
      q_arg2(opc).gen = q_arg1(o1).gen;             /* [2] <- o1[5]  */
      q_arg4(opc).p = q_arg2(o1).p;                        /* [13] <- o1[2]  */
      q_call(opc).fd = opt_d_vd_o2;
      backup_pc(sc);
      return_true(sc, NULL);
    }
  if (q_call(o1).fd == opt_d_dd_cs)
    {
      q_func3(opc).d_dd_f = q_func(o1).d_dd_f;
      q_func2_arg(opc).x = q_arg1(o1).x;
      /* fprintf(stderr, "arg1: %f, arg2: %s\n", q_arg1(o1).x, display(q_arg2(o1).p)); */
      q_arg2(opc).p = T_Slt(q_arg2(o1).p);
      q_call(opc).fd = opt_d_vd_o3;
      backup_pc(sc);
      return_true(sc, NULL);
    }
  if ((q_call(o1).fd == opt_d_dd_sf_mul) || (q_call(o1).fd == opt_d_dd_sf) || (q_call(o1).fd == opt_d_dd_sf_add))
    {
      q_arg2(opc).p = q_arg1(o1).p;
      q_func3(opc).d_dd_f = q_func(o1).d_dd_f; /* unused in opt_d_vd_o1_mul (=> mul) */
      q_call(opc).fd = (q_call(o1).fd == opt_d_dd_sf_mul) ? opt_d_vd_o1_mul : opt_d_vd_o1;
      q_func2(opc).fd = q_func1(o1).fd;
      q_func2_arg(opc).o1 = q_func1_arg(o1).o1;
      return_true(sc, NULL);
    }
  if (q_call(o1).fd == opt_d_vd_f)
    {
      q_func3(opc).d_vd_f = q_func(o1).d_vd_f;
      q_func3_arg(opc).gen = q_arg1(o1).gen;
      q_call(opc).fd = opt_d_vd_ff;
      q_func2(opc).fd = q_func3(o1).fd;
      q_func2_arg(opc).o1 = q_func3_arg(o1).o1;
      return_true(sc, NULL);
    }
  return_false(sc, NULL);
}

static bool d_vd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer sig;
  s7_d_vd_t vfunc;
  if (!is_symbol(cadr(expr))) return_false(sc, expr);
  vfunc = s7_d_vd_function(s_func);
  if (!vfunc)
    return_false(sc, expr);
  sig = c_function_signature(s_func);
  if ((is_pair(sig)) &&
      (is_symbol(cadr(sig))))
    {
      s7_pointer slot = opt_types_match(sc, cadr(sig), cadr(expr));
      if (slot)
	{
	  const s7_pointer arg2 = caddr(expr);
	  const int32_t start = sc->pc;
	  q_func(opc).d_vd_f = vfunc;
	  if (!is_pair(arg2))
	    {
	      q_arg1(opc).p = slot;
	      q_arg1(opc).gen = (void *)c_object_value(slot_value(slot));
	      if (is_small_real(arg2))
		{
		  q_arg2(opc).x = s7_number_to_real(sc, arg2);
		  q_call(opc).fd = opt_d_vd_c;
		  return_true(sc, expr);
		}
	     q_arg2( opc).p = s7_t_slot(sc, arg2);
	      if (is_slot(q_arg2(opc).p))
		{
		  if (is_t_real(slot_value(q_arg2(opc).p)))
		    {
		      q_call(opc).fd = opt_d_vd_s;
		      return_true(sc, expr);
		    }
		  if (!float_optimize(sc, cddr(expr)))
		    return_false(sc, expr);
		  if (d_vd_f_combinable(sc, start))
		    return_true(sc, expr);
		  q_call(opc).fd = opt_d_vd_f;
		  q_func3_arg(opc).o1 = sc->opts[start];
		  q_func3(opc).fd = q_call(sc->opts[start]).fd;
		  return_true(sc, expr);
		}}
	  else /* is pair arg2 */
	    {
	      if (float_optimize(sc, cddr(expr)))
		{
		  q_arg1(opc).gen = (void *)c_object_value(slot_value(slot));
		  if (d_vd_f_combinable(sc, start))
		    return_true(sc, expr);
		  q_call(opc).fd = opt_d_vd_f;
		  q_func3_arg(opc).o1 = sc->opts[start];
		  q_func3(opc).fd = q_call(sc->opts[start]).fd;
		  return_true(sc, expr);
		}
	      sc->pc = start;
	    }}}
  return_false(sc, expr);
}

/* -------- d_id -------- */
static s7_double opt_d_id_ss(opt_info *o)   {return(q_func(o).d_id_f(integer(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_i2_mul(opt_info *o)  {s7_int p = integer(slot_value(q_arg1(o).p)); return(p * p);}
s7_double opt_d_id_sf(opt_info *o)   {return(q_func(o).d_id_f(integer(slot_value(q_arg1(o).p)), q_d_func1_call(o)));}
static s7_double opt_d_id_sc(opt_info *o)   {return(q_func(o).d_id_f(integer(slot_value(q_arg1(o).p)), q_arg2(o).x));}
static s7_double opt_d_id_cf(opt_info *o)   {return(q_func(o).d_id_f(q_arg1(o).i, q_d_func1_call(o)));}
static s7_double opt_d_id_sfo1(opt_info *o) {return(q_func(o).d_id_f(integer(slot_value(q_arg1(o).p)), q_func1(o).d_v_f(q_arg2(o).gen)));}

static s7_double opt_d_id_sfo(opt_info *o)
{
  return(q_func(o).d_id_f(integer(slot_value(q_arg1(o).p)), q_func1(o).d_vd_f(q_arg3(o).gen, real(slot_value(q_arg2(o).p)))));
}

static s7_double opt_d_id_ff(opt_info *o)
{
  s7_int x1 = q_i_func1_call(o);
  return(q_func(o).d_id_f(x1, q_d_func2_call(o)));
}

static bool d_id_sf_combinable(s7_scheme *sc, opt_info *opc)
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

static bool d_id_ok_1(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, bool expr_case)
{
  s7_pointer arg1_slot;
  const int32_t start = sc->pc;
  const s7_d_id_t flt_func = s7_d_id_function(s_func);
  if (!flt_func) return_false(sc, expr);
  q_func(opc).d_id_f = flt_func;
  arg1_slot = opt_integer_symbol(sc, cadr(expr));
  if (arg1_slot)
    {
      const s7_pointer arg2 = caddr(expr);
      s7_pointer arg2_slot;
      q_arg1(opc).p = arg1_slot;
      if (is_t_real(arg2))
	{
	  q_call(opc).fd = opt_d_id_sc;
	  q_arg2(opc).x = real(arg2);
	  return_true(sc, expr);
	}
      if ((cadr(expr) == arg2) && (flt_func == multiply_d_id)) /* cadr(expr)==arg2 if both are symbols */
	{ /* (do... (set! sum 0.0) (do ((k 1 (+ k 1))) ((> k 10)) (set! sum (+ sum (/ (* k k)))))) tnum */
	  q_call(opc).fd = opt_d_i2_mul;
	  return_true(sc, expr);
	}
      arg2_slot = opt_float_symbol(sc, arg2);
      if (arg2_slot)
	{
	  q_call(opc).fd = opt_d_id_ss;
	  q_arg2(opc).p = arg2_slot;
	  return_true(sc, expr);
	}
      if (float_optimize(sc, cddr(expr)))
	{
	  if (d_id_sf_combinable(sc, opc))
	    return_true(sc, expr);
	  q_call(opc).fd = opt_d_id_sf;
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  if (is_t_integer(cadr(expr)))
    {
      if (float_optimize(sc, cddr(expr)))
	{
	  q_call(opc).fd = opt_d_id_cf;
	  q_arg1(opc).i = integer(cadr(expr));
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  if (!expr_case) return_false(sc, expr);
  q_func1_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, cdr(expr)))
    {
      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	  q_call(opc).fd = opt_d_id_ff; /* not in s7test? (once in tgsl! from opt_d_7pid_sff_fvset (float-vector-set! v 0 (jn (+ i 1) 1.0))) */
	  return_true(sc, expr);
	}
      sc->pc = start;
    }
  return_false(sc, expr);
}

static bool d_id_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  return(d_id_ok_1(sc, opc, s_func, expr, true));
}

/* -------- d_dd -------- */

static s7_double opt_d_dd_cc(opt_info *o)     {return(q_func(o).d_dd_f(q_arg1(o).x, q_arg2(o).x));}
static s7_double opt_d_dd_cs(opt_info *o)     {return(q_func(o).d_dd_f(q_arg1(o).x, real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_dd_sc(opt_info *o)     {return(q_func(o).d_dd_f(real(slot_value(q_arg1(o).p)), q_arg2(o).x));}
s7_double opt_d_dd_sc_sub(opt_info *o) {return(real(slot_value(q_arg1(o).p)) - q_arg2(o).x);}
static s7_double opt_d_dd_ss(opt_info *o)     {return(q_func(o).d_dd_f(real(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_dd_ss_add(opt_info *o) {return(real(slot_value(q_arg1(o).p)) + real(slot_value(q_arg2(o).p)));}
static s7_double opt_d_dd_ss_mul(opt_info *o) {return(real(slot_value(q_arg1(o).p)) * real(slot_value(q_arg2(o).p)));}

static s7_double opt_d_dd_cf(opt_info *o) {return(q_func(o).d_dd_f(q_arg1(o).x, q_d_func1_call(o)));}
static s7_double opt_d_dd_1f_subtract(opt_info *o) {return(1.0 - q_d_func1_call(o));}
static s7_double opt_d_dd_fc(opt_info *o) {return(q_func(o).d_dd_f(q_d_func1_call(o), q_arg2(o).x));}

static s7_double opt_subtract_random_f_f(opt_info *o)
{
  return(q_arg1(o).x * s7_next_random(o->sc->default_random_state) - q_arg2(o).x);
}

static s7_double opt_d_dd_fc_add(opt_info *o) {return(q_d_func1_call(o) + q_arg2(o).x);}
static s7_double opt_d_dd_fc_fvref_add(opt_info *o) {return(q_arg2(o).x + float_vector(slot_value(q_arg3(o).p), integer(slot_value(q_arg4(o).p))));}
static s7_double opt_d_dd_fc_subtract(opt_info *o) {return(q_d_func1_call(o) - q_arg2(o).x);}
static s7_double opt_d_dd_sf(opt_info *o) {return(q_func(o).d_dd_f(real(slot_value(q_arg1(o).p)), q_d_func1_call(o)));}
static s7_double opt_d_dd_sf_mul(opt_info *o) {return(real(slot_value(q_arg1(o).p)) * q_d_func1_call(o));}
static s7_double opt_d_dd_sf_add(opt_info *o) {return(real(slot_value(q_arg1(o).p)) + q_d_func1_call(o));}
static s7_double opt_d_dd_sf_sub(opt_info *o) {return(real(slot_value(q_arg1(o).p)) - q_d_func1_call(o));}

static s7_double opt_d_7dd_cc(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_arg1(o).x, q_arg2(o).x));}
static s7_double opt_d_7dd_cs(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_arg1(o).x, real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_7dd_sc(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, real(slot_value(q_arg1(o).p)), q_arg2(o).x));}
static s7_double opt_d_7dd_ss(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, real(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p))));}
static s7_double opt_d_7dd_cf(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_arg1(o).x, q_d_func1_call(o)));}
static s7_double opt_d_7dd_fc(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_d_func1_call(o), q_arg2(o).x));}
static s7_double opt_d_7dd_sf(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, real(slot_value(q_arg1(o).p)), q_d_func1_call(o)));}

/* arg3 is index slot from opt_d_7pii_scs, also below */
static s7_double opt_d_dd_sf_mul_fvref(opt_info *o)
{
  opt_info *o1 = q_func1_arg(o).o1;
  return(real(slot_value(q_arg1(o).p)) * float_vector_ref_d_7pii(o1->sc, slot_value(q_arg1(o1).p), q_arg2(o1).i, integer(slot_value(q_arg3(o1).p))));
}

static s7_double opt_d_dd_sfo(opt_info *o)
{
  return(q_func(o).d_dd_f(real(slot_value(q_arg1(o).p)), q_func1(o).d_7pi_f(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p)))));
}

static s7_double opt_d_7dd_sfo(opt_info *o)
{
  return(q_func(o).d_7dd_f(o->sc, real(slot_value(q_arg1(o).p)), q_func1(o).d_7pi_f(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p)))));
}

static bool d_dd_sf_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fd == opt_d_7pi_ss) || (q_call(o1).fd == opt_d_7pi_ss_fvref) || (q_call(o1).fd == opt_d_7pi_ss_fvref_direct))
	{
	  if (func)
	    {
	      q_func(opc).d_dd_f = q_func(opc).d_dd_f; /* need room for 3 symbols */
	      q_call(opc).fd = opt_d_dd_sfo;
	    }
	  else
	    {
	      q_func(opc).d_7dd_f = q_func(opc).d_7dd_f; /* need room for 3 symbols */
	      q_call(opc).fd = opt_d_7dd_sfo;
	    }
	  q_arg2(opc).p = q_arg1(o1).p;
	  q_arg3(opc).p = q_arg2(o1).p;
	  q_func1(opc).d_7pi_f = q_func(o1).d_7pi_f;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static s7_double opt_d_dd_fs(opt_info *o) {return(q_func(o).d_dd_f(q_d_func1_call(o), real(slot_value(q_arg1(o).p))));}
static s7_double opt_d_dd_fs_mul(opt_info *o) {return(q_d_func1_call(o) * real(slot_value(q_arg1(o).p)));}
static s7_double opt_d_dd_fs_add(opt_info *o) {return(q_d_func1_call(o) + real(slot_value(q_arg1(o).p)));}
static s7_double opt_d_dd_fs_sub(opt_info *o) {return(q_d_func1_call(o) - real(slot_value(q_arg1(o).p)));}
static s7_double opt_d_7dd_fs(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_d_func1_call(o), real(slot_value(q_arg1(o).p))));}

static s7_double opt_d_dd_fs_add_fvref(opt_info *o)
{
  opt_info *o1 = q_func1_arg(o).o1;
  return(real(slot_value(q_arg1(o).p)) + float_vector_ref_d_7pii(o1->sc, slot_value(q_arg1(o1).p), q_arg2(o1).i, integer(slot_value(q_arg3(o1).p))));
}

static s7_double opt_d_dd_fso(opt_info *o)
{
  return(q_func(o).d_dd_f(q_func1(o).d_7pi_f(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p))), real(slot_value(q_arg1(o).p))));
}

static s7_double opt_d_7dd_fso(opt_info *o)
{
  return(q_func(o).d_7dd_f(o->sc, q_func1(o).d_7pi_f(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p))), real(slot_value(q_arg1(o).p))));
}

static bool d_dd_fs_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fd == opt_d_7pi_ss) || (q_call(o1).fd == opt_d_7pi_ss_fvref) || (q_call(o1).fd == opt_d_7pi_ss_fvref_direct))
	{
	  if (func)
	    {
	      q_func(opc).d_dd_f = q_func(opc).d_dd_f; /* need room for 3 symbols */
	      q_call(opc).fd = opt_d_dd_fso;
	    }
	  else
	    {
	      q_func(opc).d_7dd_f = q_func(opc).d_7dd_f;
	      q_call(opc).fd = opt_d_7dd_fso;
	    }
	  q_arg2(opc).p = q_arg1(o1).p;
	  q_arg3(opc).p = q_arg2(o1).p;
	  q_func1(opc).d_7pi_f = q_func(o1).d_7pi_f;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static s7_double opt_d_dd_ff(opt_info *o)
{
  s7_double x1 = q_d_func3_call(o);
  return(q_func(o).d_dd_f(x1, q_d_func2_call(o)));
}

static s7_double opt_d_dd_ff_mul(opt_info *o)
{
  s7_double x1 = q_d_func3_call(o);
  return(x1 * q_d_func2_call(o));
}

static s7_double opt_d_dd_ff_square(opt_info *o)
{
  s7_double x1 = q_d_func3_call(o);
  return(x1 * x1);
}

static s7_double opt_d_dd_ff_add(opt_info *o)
{
  s7_double x1 = q_d_func1_call(o);
  return(x1 + q_d_func2_call(o));
}

static s7_double opt_d_dd_ff_add_mul(opt_info *o)
{
  s7_double x1 = q_d_func1_call(o);
  s7_double x2 = q_d_func3_call(o);
  return(x1 + (x2 * q_d_func2_call(o)));
}

static s7_double opt_d_dd_ff_add_fv_ref(opt_info *o)
{
  s7_double x1 = q_d_func1_call(o);
  return(x1 + float_vector_ref_d_7pi(o->sc, slot_value(q_arg1(o).p), q_i_func3_call(o)));
}

static s7_double opt_d_dd_ff_sub(opt_info *o)
{
  s7_double x1 = q_d_func1_call(o);
  return(x1 - q_d_func2_call(o));
}

static s7_double opt_d_7dd_ff(opt_info *o)
{
  s7_double x1 = q_d_func3_call(o);
  return(q_func(o).d_7dd_f(o->sc, x1, q_d_func2_call(o)));
}

static s7_double opt_d_7dd_ff_add_div(opt_info *o)
{
  s7_double x1 = opt_d_7pi_ss_fvref_direct(q_arg1(o).o1);
  s7_double x2 = opt_d_7pi_ss_fvref_direct(q_arg2(o).o1);
  return(x1 + divide_d_7dd(o->sc, x2, opt_d_id_sf(q_arg3(o).o1)));
}

static s7_double opt_d_dd_ff_mul1(opt_info *o) {return(q_func3(o).d_v_f(q_arg1(o).gen) * q_d_func2_call(o));}

static s7_double opt_d_dd_ff_mul2(opt_info *o) {return(q_func3(o).d_v_f(q_arg1(o).gen) * q_func1(o).d_v_f(q_arg2(o).gen));}

static s7_double opt_d_dd_ff_mul4(opt_info *o) {return(q_func3(o).d_v_f(q_arg1(o).gen) * q_func2(o).d_vd_f(q_arg2(o).gen, q_func1(o).d_v_f(q_arg3(o).gen)));}

static s7_double opt_d_dd_ff_o1(opt_info *o)
{
  s7_double x1 = q_func3(o).d_v_f(q_arg1(o).gen);
  return(q_func(o).d_dd_f(x1, q_d_func2_call(o)));
}

s7_double opt_d_dd_ff_o2(opt_info *o)
{
  s7_double x1 = q_func3(o).d_v_f(q_arg1(o).gen);
  return(q_func(o).d_dd_f(x1, q_func1(o).d_v_f(q_arg2(o).gen)));
}

static s7_double opt_d_dd_ff_o3(opt_info *o)
{
  s7_double x1 = q_func3(o).d_v_f(q_arg1(o).gen);
  return(q_func1(o).d_dd_f(x1, q_func2(o).d_vd_f(q_arg2(o).gen, real(slot_value(q_arg3(o).p)))));
}

static s7_double opt_d_dd_ff_o4(opt_info *o)
{
  s7_double x1 = q_func3(o).d_v_f(q_arg1(o).gen);
  return(q_func(o).d_dd_f(x1, q_func2(o).d_vd_f(q_arg2(o).gen, q_func1(o).d_v_f(q_arg3(o).gen))));
}

static s7_double opt_d_dd_fff(opt_info *o)
{
  s7_double x1 = o->v[3+4].d_dd_f(o->v[3+5].d_7pi_f(o->sc, slot_value(o->v[3+2].p), integer(slot_value(o->v[3+3].p))), real(slot_value(o->v[3+1].p))); /* dd_fso */
  s7_double x2 = o->v[8+4].d_dd_f(o->v[8+5].d_7pi_f(o->sc, slot_value(o->v[8+2].p), integer(slot_value(o->v[8+3].p))), real(slot_value(o->v[8+1].p))); /* dd_fso */
  return(q_func(o).d_dd_f(x1, x2));
}

static s7_double opt_d_mm_fff(opt_info *o)
{
  s7_double x1 = float_vector_ref_d_7pi(o->sc, slot_value(o->v[3+2].p), integer(slot_value(o->v[3+3].p))) * real(slot_value(o->v[3+1].p));
  s7_double x2 = float_vector_ref_d_7pi(o->sc, slot_value(o->v[8+2].p), integer(slot_value(o->v[8+3].p))) * real(slot_value(o->v[8+1].p));
  return(q_func(o).d_dd_f(x1, x2));
}

static s7_double opt_d_dd_fff_rev(opt_info *o) /* faster with o->sc? */
{
  s7_double x1 = o->v[3+4].d_dd_f(real(slot_value(o->v[3+1].p)), o->v[3+5].d_7pi_f(o->sc, slot_value(o->v[3+2].p), integer(slot_value(o->v[3+3].p))));
  s7_double x2 = o->v[8+4].d_dd_f(real(slot_value(o->v[8+1].p)), o->v[8+5].d_7pi_f(o->sc, slot_value(o->v[8+2].p), integer(slot_value(o->v[8+3].p))));
  return(q_func(o).d_dd_f(x1, x2));
}

static s7_double opt_d_dd_ff_mul_sss_unchecked(opt_info *o)
{
  opt_info *o1 = q_func3_arg(o).o1;
  s7_pointer vec = slot_value(q_arg1(o1).p);
  s7_int i1 = integer(slot_value(q_arg2(o1).p));
  s7_int i2 = integer(slot_value(q_arg3(o1).p));
  s7_double x1 = float_vector(vec, (i1 * vector_offset(vec, 0)) + i2);
  o1 = q_func2_arg(o).o1;
  vec = slot_value(q_arg1(o1).p);
  i1 = integer(slot_value(q_arg2(o1).p));  /* in (* (A i j) (B j k)) we could reuse i2->i1 (flipping args below) */
  i2 = integer(slot_value(q_arg3(o1).p));
  return(x1 * float_vector(vec, (i1 * vector_offset(vec, 0)) + i2));
}

static bool finish_dd_fso(opt_info *opc, opt_info *o1, opt_info *o2)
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

static bool d_dd_ff_combinable(s7_scheme *sc, opt_info *opc, int32_t start)
{
  opt_info *o1 = q_func3_arg(opc).o1, *o2 = q_func2_arg(opc).o1;
  if (q_call(o1).fd == opt_d_v)
    {
      /* q_func(opc) is in use */
      q_arg1(opc).gen = q_arg1(o1).gen;
      q_func3(opc).d_v_f = q_func(o1).d_v_f;
      if ((q_call(o2).fd == opt_d_v) &&
	  (sc->pc == start + 2))
	{
	  q_arg2(opc).gen = q_arg1(o2).gen;
	  q_func1(opc).d_v_f = q_func(o2).d_v_f;
	  q_call(opc).fd = (q_func(opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul2 : opt_d_dd_ff_o2;
	  sc->pc -= 2;
	  return_true(sc, NULL);
	}
      if ((q_call(o2).fd == opt_d_vd_s) &&
	  (sc->pc == start + 2))
	{
	  q_arg2(opc).gen = q_arg1(o2).gen;
	  q_func1(opc).d_dd_f = q_func(opc).d_dd_f;
	  q_func2(opc).d_vd_f = q_func(o2).d_vd_f;
	  q_arg3(opc).p = q_arg2(o2).p;
	  q_call(opc).fd = opt_d_dd_ff_o3;
	  sc->pc -= 2;
	  return_true(sc, NULL);
	}
      if ((q_call(o2).fd == opt_d_vd_o) &&
	  (sc->pc == start + 2))
	{
	  q_func3(opc).d_v_f = q_func(o1).d_v_f;
	  q_func2(opc).d_vd_f = q_func(o2).d_vd_f;
	  q_func1(opc).d_v_f = q_func3(o2).d_v_f;
	  q_arg2(opc).gen = q_arg1(o2).gen;
	  q_arg3(opc).gen = q_func2_arg(o2).gen;
	  q_call(opc).fd = (q_func(opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul4 : opt_d_dd_ff_o4;
	  sc->pc -= 2;
	  return_true(sc, NULL);
	}
      q_call(opc).fd = (q_func(opc).d_dd_f == multiply_d_dd) ? opt_d_dd_ff_mul1 : opt_d_dd_ff_o1;
      return_true(sc, NULL);
    }
  if (((q_call(o1).fd == opt_d_dd_fso) && (q_call(o2).fd == opt_d_dd_fso)) ||
      ((q_call(o1).fd == opt_d_dd_sfo) && (q_call(o2).fd == opt_d_dd_sfo)))
    {
      if ((q_func(o1).d_dd_f == multiply_d_dd) &&
	  (q_func(o2).d_dd_f == multiply_d_dd) &&
	  ((q_func1(o1).d_7pi_f == float_vector_ref_d_7pi) || (q_func1(o1).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
	  ((q_func1(o2).d_7pi_f == float_vector_ref_d_7pi) || (q_func1(o2).d_7pi_f == float_vector_ref_d_7pi_direct)))
	q_call(opc).fd = opt_d_mm_fff; /* a placeholder (never called), see p_d_f_combinable */
      else q_call(opc).fd = (q_call(o1).fd == opt_d_dd_fso) ? opt_d_dd_fff : opt_d_dd_fff_rev;
      return(finish_dd_fso(opc, o1, o2));
    }
  return_false(sc, NULL);
}

static s7_double opt_d_dd_cfo(opt_info *o)  {return(q_func(o).d_dd_f(q_arg1(o).x, q_func1(o).d_v_f(q_arg2(o).gen)));}
static s7_double opt_d_7dd_cfo(opt_info *o) {return(q_func(o).d_7dd_f(o->sc, q_arg1(o).x, q_func1(o).d_v_f(q_arg2(o).gen)));}

static s7_double opt_d_dd_cfo1(opt_info *o) {return(q_func(o).d_dd_f(q_arg1(o).x, q_func1(o).d_vd_f(q_arg3(o).gen, real(slot_value(q_arg2(o).p)))));}
static s7_double opt_d_7dd_cfo1(opt_info *o){return(q_func(o).d_7dd_f(o->sc, q_arg1(o).x, q_func1(o).d_vd_f(q_arg3(o).gen, real(slot_value(q_arg2(o).p)))));}

static bool d_dd_call_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fd == opt_d_v)
	{
	  q_arg2(opc).gen = q_arg1(o1).gen;
	  q_func1(opc).d_v_f = q_func(o1).d_v_f;
	  q_call(opc).fd = (func) ? opt_d_dd_cfo : opt_d_7dd_cfo;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}
      if (q_call(o1).fd == opt_d_vd_s)
	{
	  q_arg3(opc).gen = q_arg1(o1).gen;
	  q_arg2(opc).p = q_arg2(o1).p;
	  q_func1(opc).d_vd_f = q_func(o1).d_vd_f;
	  q_call(opc).fd = (func) ? opt_d_dd_cfo1 : opt_d_7dd_cfo1;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static s7_double opt_d_7pii_scs(opt_info *o);
static s7_double opt_d_7pii_sss(opt_info *o);
static s7_double opt_d_7pii_sss_unchecked(opt_info *o);

static bool d_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer slot;
  const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
  const int32_t start = sc->pc;
  opt_info *o1;
  s7_d_7dd_t func7 = NULL;
  s7_d_dd_t func = s7_d_dd_function(s_func);
  if (!func)
    {
      func7 = s7_d_7dd_function(s_func);
      if (!func7) return_false(sc, expr);
    }
  if (func)
    q_func(opc).d_dd_f = func;
  else q_func(opc).d_7dd_f = func7;

  /* arg1 = real constant */
  if (is_small_real(arg1))
    {
      if (is_small_real(arg2))
	{
	  if ((!is_t_real(arg1)) && (!is_t_real(arg2)))
	    return_false(sc, expr);
	  q_arg1(opc).x = s7_number_to_real(sc, arg1);
	  q_arg2(opc).x = s7_number_to_real(sc, arg2);
	  q_call(opc).fd = (func) ? opt_d_dd_cc : opt_d_7dd_cc;
	  return_true(sc, expr);
	}
      slot = opt_float_symbol(sc, arg2);
      if (slot)
	{
	  q_arg1(opc).x = s7_number_to_real(sc, arg1);
	  q_arg2(opc).p = slot;
	  q_call(opc).fd = (func) ? opt_d_dd_cs : opt_d_7dd_cs; /* see opt_d_vd_o3 above which uses this */
	  return_true(sc, expr);
	}
      if (float_optimize(sc, cddr(expr)))
	{
	  q_arg1(opc).x = s7_number_to_real(sc, arg1);
	  if (d_dd_call_combinable(sc, opc, func))
	    return_true(sc, expr);
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  q_call(opc).fd = (func) ? opt_d_dd_cf : opt_d_7dd_cf;
	  if ((q_arg1(opc).x == 1.0) && (func == subtract_d_dd)) q_call(opc).fd = opt_d_dd_1f_subtract;
	  return_true(sc, expr);
	}
      sc->pc = start;
      return_false(sc, expr);
    }

  /* arg1 = float symbol */
  slot = opt_float_symbol(sc, arg1);
  if (slot)
    {
      q_arg1(opc).p = slot;
      if (is_small_real(arg2))
	{
	  q_arg2(opc).x = s7_number_to_real(sc, arg2);
	  if (func)
	    q_call(opc).fd = (func == subtract_d_dd) ? opt_d_dd_sc_sub : opt_d_dd_sc;
	  else q_call(opc).fd = opt_d_7dd_sc;
	  return_true(sc, expr);
	}
      slot = opt_float_symbol(sc, arg2);
      if (slot)
	{
	  q_arg2(opc).p = slot;
	  if (func)
	    {
	      if (func == multiply_d_dd)
		q_call(opc).fd = opt_d_dd_ss_mul;
	      else q_call(opc).fd = (func == add_d_dd) ? opt_d_dd_ss_add : opt_d_dd_ss;
	    }
	  else q_call(opc).fd = opt_d_7dd_ss;
	  return_true(sc, expr);
	}
      if (float_optimize(sc, cddr(expr)))
	{
	  if (d_dd_sf_combinable(sc, opc, func))
	    return_true(sc, expr);
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  if (func)
	    {
	      q_call(opc).fd = (func == multiply_d_dd) ? opt_d_dd_sf_mul :
		((func == add_d_dd) ? opt_d_dd_sf_add :
		 ((func == subtract_d_dd) ? opt_d_dd_sf_sub : opt_d_dd_sf));
	      if ((func == multiply_d_dd) && (q_func1(opc).fd == opt_d_7pii_scs))
		q_call(opc).fd = opt_d_dd_sf_mul_fvref;
	    }
	  else q_call(opc).fd = opt_d_7dd_sf;
	  return_true(sc, expr);
	}
      sc->pc = start;
      return_false(sc, expr);
    }

  /* arg1 = float expr or non-float */
  /* first check for obvious d_id cases */
  if (((is_t_integer(arg1)) || (opt_integer_symbol(sc, arg1))) &&
      (s7_d_id_function(s_func)))
    return(d_id_ok_1(sc, opc, s_func, expr, false));

  o1 = sc->opts[sc->pc];
  if (float_optimize(sc, cdr(expr)))
    {
      int32_t start2 = sc->pc;
      if (is_small_real(arg2))
	{
	  q_arg2(opc).x = s7_number_to_real(sc, arg2);
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  if (func)
	    {
	      if (func == add_d_dd)
		{
		  if (q_func1(opc).fd == opt_d_7pi_ss_fvref_direct)
		    {
		      q_call(opc).fd = opt_d_dd_fc_fvref_add;
		      q_arg3(opc).p = q_func1_arg(opc).q_arg1(o1).p;
		      q_arg4(opc).p = q_func1_arg(opc).q_arg2(o1).p;
		    }
		  else q_call(opc).fd = opt_d_dd_fc_add;
		  return_true(sc, expr);
		}
	      if (func == subtract_d_dd)
		{
		  q_call(opc).fd = opt_d_dd_fc_subtract;
		  /* if q_call(o1).fd = opt_d_7d_c and its q_func(o).d_7d_f = random_d_7d it's (- (random f1) f2) */
		  if ((opc == sc->opts[sc->pc - 2]) &&
		      (q_call(sc->opts[start]).fd == opt_d_7d_c) &&
		      (q_func(sc->opts[start]).d_7d_f == random_d_7d))
		    {
		      q_call(opc).fd = opt_subtract_random_f_f;
		      q_arg1(opc).x = q_arg1(sc->opts[start]).x; /* random arg */
		      backup_pc(sc);
		    }}
	      else q_call(opc).fd = opt_d_dd_fc;
	    }
	  else q_call(opc).fd = opt_d_7dd_fc;
	  return_true(sc, expr);
	}
      slot = opt_float_symbol(sc, arg2);
      if (slot)
	{
	  q_arg1(opc).p = slot;
	  if (d_dd_fs_combinable(sc, opc, func))
	    return_true(sc, expr);
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fd = q_call(sc->opts[start]).fd;
	  if (func)
	    {
	      q_call(opc).fd = (func == multiply_d_dd) ? opt_d_dd_fs_mul :
		((func == add_d_dd) ? opt_d_dd_fs_add :
		 ((func == subtract_d_dd) ? opt_d_dd_fs_sub : opt_d_dd_fs));
	      if ((func == add_d_dd) && (q_func1(opc).fd == opt_d_7pii_scs))
		q_call(opc).fd = opt_d_dd_fs_add_fvref;
	    }
	  else q_call(opc).fd = opt_d_7dd_fs;
	  return_true(sc, expr);
	}
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  opt_info *o2;
	  q_func3_arg(opc).o1 = o1;
	  q_func3(opc).fd = q_call(o1).fd;
	  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	  if (func)
	    {
	      if (d_dd_ff_combinable(sc, opc, start))
		return_true(sc, expr);
	      q_call(opc).fd = opt_d_dd_ff;
	      if (func == multiply_d_dd)
		{
		  if (arg1 == arg2)
		    q_call(opc).fd = opt_d_dd_ff_square;
		  else
		    if ((q_func3(opc).fd == opt_d_7pii_sss_unchecked) && (q_func2(opc).fd == opt_d_7pii_sss_unchecked) &&
			(q_func1(o1).d_7pii_f == float_vector_ref_d_7pii))
		      q_call(opc).fd = opt_d_dd_ff_mul_sss_unchecked;
		    else q_call(opc).fd = opt_d_dd_ff_mul;
		  return_true(sc, expr);
		}
	      o2 = sc->opts[start2]; /* this is q_func2_arg(opc).o1, v[10] */
	      if (func == add_d_dd)
		{
		  if (q_call(o2).fd == opt_d_dd_ff_mul)
		    {
		      q_call(opc).fd = opt_d_dd_ff_add_mul;
		      q_func1_arg(opc).o1 = o1;                   /* add first arg */
		      q_func1(opc).fd = q_call(o1).fd;
		      q_func3_arg(opc).o1 = q_func3_arg(o2).o1; /* mul first arg */
		      q_func3(opc).fd = q_func3(o2).fd;
		      q_func2_arg(opc).o1 = q_func2_arg(o2).o1; /* mul second arg */
		      q_func2(opc).fd = q_func2(o2).fd;
		      return_true(sc, expr);
		    }
		  if ((q_call(o2).fd == opt_d_7pi_sf) &&
		      ((q_func(o2).d_7pi_f == float_vector_ref_d_7pi) || (q_func(o2).d_7pi_f == float_vector_ref_d_7pi_direct)))
		    {
		      q_call(opc).fd = opt_d_dd_ff_add_fv_ref;
		      q_arg1(opc).p = q_arg1(o2).p;
		      q_func3_arg(opc).o1 = q_func2_arg(o2).o1; /* sc->opts[start2 + 1]; */
		      q_func3(opc).fi = q_func2(o2).fi;         /* sc->opts[start2 + 1]-v[0].fi; */
		    }
		  else
		    {
		      q_call(opc).fd = opt_d_dd_ff_add;
		      q_func2_arg(opc).o1 = o2;
		      q_func2(opc).fd = q_call(o2).fd;
		      if ((q_call(o1).fd == opt_d_7pi_ss_fvref_direct) && (q_func2(opc).fd == opt_d_7dd_ff))
			{
			  opt_info *ov = q_func2_arg(opc).o1;
			  if ((q_func(ov).d_7dd_f == divide_d_7dd) && (q_func2(ov).fd == opt_d_id_sf) && (q_func3(ov).fd == opt_d_7pi_ss_fvref_direct))
			    {
			      q_arg1(opc).o1 = o1;
			      q_arg3(opc).o1 = q_func2_arg(ov).o1;
			      q_arg2(opc).o1 = q_func3_arg(ov).o1;
			      q_call(opc).fd = opt_d_7dd_ff_add_div;
			    }}}
		  q_func1_arg(opc).o1 = o1;            /* sc->opts[start]; */
		  q_func1(opc).fd = q_call(o1).fd;     /* q_call(sc->opts[start]).fd; */
		  return_true(sc, expr);
		}
	      if (func == subtract_d_dd)
		{
		  q_call(opc).fd = opt_d_dd_ff_sub;
		  q_func1_arg(opc).o1 = o1;        /* sc->opts[start]; */
		  q_func1(opc).fd = q_call(o1).fd; /* q_call(sc->opts[start]).fd; */
		  q_func2_arg(opc).o1 = o2;
		  q_func2(opc).fd = q_call(o2).fd;
		  return_true(sc, expr);
		}}
	  else q_call(opc).fd = opt_d_7dd_ff;
	  return_true(sc, expr);
	}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- d_ddd -------- */

static s7_double opt_d_ddd_sss(opt_info *o) {return(q_func(o).d_ddd_f(real(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p)), real(slot_value(q_arg3(o).p))));}
static s7_double opt_d_ddd_ssf(opt_info *o)
{
  return(q_func(o).d_ddd_f(real(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p)), q_d_func2_call(o)));
}

static s7_double opt_d_ddd_sff(opt_info *o)
{
  s7_double x1 = q_d_func2_call(o);
  s7_double x2 = q_d_func3_call(o);
  return(q_func(o).d_ddd_f(real(slot_value(q_arg1(o).p)), x1, x2));
}

static s7_double opt_d_ddd_fff(opt_info *o)
{
  s7_double x1 = q_d_func2_call(o);
  s7_double x2 = q_d_func3_call(o);
  s7_double x3 = q_d_func1_call(o);
  return(q_func(o).d_ddd_f(x1, x2, x3));
}

static s7_double opt_d_ddd_fff1(opt_info *o)
{
  s7_double x1 = q_func1(o).d_v_f(q_func1_arg(o).gen);
  s7_double x2 = q_func2(o).d_v_f(q_func2_arg(o).gen);
  s7_double x3 = q_func3(o).d_v_f(q_func3_arg(o).gen);
  return(q_func(o).d_ddd_f(x1, x2, x3));
}

static s7_double opt_d_ddd_fff2(opt_info *o)
{
  s7_double x1 = q_func2(o).d_v_f(q_func2_arg(o).gen);
  s7_double x2 = q_d_func3_call(o);
  s7_double x3 = q_d_func1_call(o);
  return(q_func(o).d_ddd_f(x1, x2, x3));
}

static s7_double opt_d_ddd_fff_mul(opt_info *o)
{
  s7_double x1 = opt_D_s(q_func2_arg(o).o1);
  s7_double x2 = opt_D_s(q_func3_arg(o).o1);
  s7_double x3 = opt_d_s(q_func1_arg(o).o1);
  return(multiply_d_ddd(x1, x2, x3));
}

static bool d_ddd_fff_combinable(s7_scheme *sc, opt_info *opc, int32_t start)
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

static bool d_ddd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  s7_pointer arg1_slot;
  const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
  const s7_d_ddd_t func = s7_d_ddd_function(s_func);
  if (!func) return_false(sc, expr);
  q_func(opc).d_ddd_f = func;
  arg1_slot = opt_float_symbol(sc, arg1);
  q_func2_arg(opc).o1 = sc->opts[start];
  if (arg1_slot)
    {
      s7_pointer arg2_slot;
      q_arg1(opc).p = arg1_slot;
      arg2_slot = opt_float_symbol(sc, arg2);
      if (arg2_slot)
	{
	  const s7_pointer arg3 = cadddr(expr);
	  s7_pointer arg3_slot;
	  q_arg2(opc).p = arg2_slot;
	  arg3_slot = opt_float_symbol(sc, arg3);
	  if (arg3_slot)
	    {
	      q_arg3(opc).p = arg3_slot;
	      q_call(opc).fd = opt_d_ddd_sss;
	      return_true(sc, expr);
	    }
	  if (float_optimize(sc, cdddr(expr)))
	    {
	      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	      q_call(opc).fd = opt_d_ddd_ssf;
	      return_true(sc, expr);
	    }
	  sc->pc = start;
	}
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (float_optimize(sc, cdddr(expr)))
	    {
	      q_call(opc).fd = opt_d_ddd_sff;
	      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	      q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
	      return_true(sc, expr);
	    }}
      sc->pc = start;
    }
  if (float_optimize(sc, cdr(expr)))
    {
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func1_arg(opc).o1 = sc->opts[sc->pc];
	  if (float_optimize(sc, cdddr(expr)))
	    {
	      if (d_ddd_fff_combinable(sc, opc, start))
		return_true(sc, expr);
	      q_call(opc).fd = opt_d_ddd_fff; /* tfft: (+ (* xout xin iw) (* yout yin ih) (* zout zin id)) */
	      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	      q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
	      q_func1(opc).fd = q_func1_arg(opc).q_call(o1).fd;
	      if ((func == multiply_d_ddd) && (q_func2(opc).fd == opt_D_s) && (q_func3(opc).fd == opt_D_s) && (q_func1(opc).fd == opt_d_s))
		q_call(opc).fd = opt_d_ddd_fff_mul;
	      return_true(sc, expr);
	    }}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- d_7pid -------- */

static s7_double opt_d_7pid_ssf(opt_info *o)
{
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_d_func2_call(o)));
}

static s7_pointer opt_d_7pid_ssf_nr(opt_info *o)
{
  q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_d_func2_call(o));
  return(NULL);
}

static s7_double opt_d_7pid_sss(opt_info *o)
{
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), real(slot_value(q_arg3(o).p))));
}

s7_double opt_d_7pid_ssc(opt_info *o)
{
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_arg3(o).x));
}

static s7_double opt_d_7pid_sff(opt_info *o)
{
  s7_int pos = q_i_func2_call(o);
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), pos, q_d_func3_call(o)));
}

static s7_double opt_d_7pid_sff_fvset(opt_info *o)
{
  s7_int pos = q_i_func2_call(o);
  return(float_vector_set_d_7pid(o->sc, slot_value(q_arg1(o).p), pos, q_d_func3_call(o)));
}

static s7_double opt_d_7pid_sso(opt_info *o)
{
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_func1(o).d_v_f(q_func1_arg(o).gen)));
}

s7_double opt_d_7pid_ss_ss(opt_info *o)
{
  return(q_func(o).d_7pid_f(o->sc, slot_value(q_arg1(o).p),
			    integer(slot_value(q_arg2(o).p)),
			    q_func1(o).d_7pi_f(o->sc, slot_value(q_arg3(o).p), integer(slot_value(q_arg4(o).p)))));
}

static s7_double opt_d_7pid_ssfo(opt_info *o)
{
  s7_pointer fv = slot_value(q_arg1(o).p);
  return(q_func(o).d_7pid_f(o->sc, fv, integer(slot_value(q_arg2(o).p)),
				 q_func2(o).d_dd_f(q_func1(o).d_7pi_f(o->sc, fv, integer(slot_value(q_arg3(o).p))), real(slot_value(q_arg4(o).p)))));
}

static s7_double opt_d_7pid_ssfo_fv(opt_info *o)
{
  s7_double *els = float_vector_floats(slot_value(q_arg1(o).p));
  s7_double val = q_func2(o).d_dd_f(els[integer(slot_value(q_arg3(o).p))], real(slot_value(q_arg4(o).p)));
  els[integer(slot_value(q_arg2(o).p))] = val;
  return(val);
}

static s7_pointer opt_d_7pid_ssfo_fv_nr(opt_info *o) /* these next are variations on (float-vector-set! s (float-vector-ref s...)) */
{
  s7_double *els = float_vector_floats(slot_value(q_arg1(o).p));
  els[integer(slot_value(q_arg2(o).p))] = q_func2(o).d_dd_f(els[integer(slot_value(q_arg3(o).p))], real(slot_value(q_arg4(o).p)));
  return(NULL);
}

static s7_pointer opt_d_7pid_ssfo_fv_add_nr(opt_info *o)
{
  s7_double *els = float_vector_floats(slot_value(q_arg1(o).p));
  els[integer(slot_value(q_arg2(o).p))] = els[integer(slot_value(q_arg3(o).p))] + real(slot_value(q_arg4(o).p));
  return(NULL);
}

static s7_pointer opt_d_7pid_ssfo_fv_sub_nr(opt_info *o)
{
  s7_double *els = float_vector_floats(slot_value(q_arg1(o).p));
  els[integer(slot_value(q_arg2(o).p))] = els[integer(slot_value(q_arg3(o).p))] - real(slot_value(q_arg4(o).p));
  return(NULL);
}

static bool d_7pid_ssf_combinable(s7_scheme *sc, opt_info *opc)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fd == opt_d_v)
	{
	  q_func1_arg(opc).gen = q_arg1(o1).gen;
	  q_func1(opc).d_v_f = q_func(o1).d_v_f;
	  q_call(opc).fd = opt_d_7pid_sso;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}
      if ((q_call(o1).fd == opt_d_7pi_ss) || (q_call(o1).fd == opt_d_7pi_ss_fvref) || (q_call(o1).fd == opt_d_7pi_ss_fvref_direct))
	{
	  q_func1(opc).d_7pi_f = q_func(o1).d_7pi_f;
	  q_arg3(opc).p = q_arg1(o1).p;
	  q_arg4(opc).p = q_arg2(o1).p;
	  q_call(opc).fd = opt_d_7pid_ss_ss;
	  backup_pc(sc);
	  return_true(sc, NULL);
	}
      if ((q_call(o1).fd == opt_d_dd_fso) &&
	  (q_arg1(opc).p == q_arg2(o1).p))
	{
	  q_func2(opc).d_dd_f = q_func(o1).d_dd_f;
	  q_func1(opc).d_7pi_f = q_func1(o1).d_7pi_f;
	  q_arg3(opc).p = q_arg3(o1).p;
	  q_arg4(opc).p = q_arg1(o1).p;
	  q_call(opc).fd = opt_d_7pid_ssfo;
	  if (((q_func1(opc).d_7pi_f == float_vector_ref_d_7pi) ||         (q_func1(opc).d_7pi_f == float_vector_ref_d_7pi_direct)) &&
	      ((q_func(opc).d_7pid_f == float_vector_set_d_7pid_direct) || (q_func(opc).d_7pid_f == float_vector_set_d_7pid)))
	    q_call(opc).fd = opt_d_7pid_ssfo_fv; /* actually if either is *_d, we need to check the indices */
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static bool opt_float_vector_set(s7_scheme *sc, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer indexp3, s7_pointer valp);

static bool d_7pid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_d_7pid_t func = s7_d_7pid_function(s_func);
  if ((func) && (is_symbol(cadr(expr))))
    {
      const s7_pointer head = car(expr);
      const int32_t start = sc->pc;
      q_func(opc).d_7pid_f = func;

      if (is_target_or_its_alias(head, s_func, sc->float_vector_set_symbol))
	return(opt_float_vector_set(sc, opc, cadr(expr), cddr(expr), NULL, NULL, cdddr(expr)));

      q_arg1(opc).p = s7_slot(sc, cadr(expr));
      if (!is_slot(q_arg1(opc).p)) return_false(sc, expr);
      q_func2_arg(opc).o1 = sc->opts[start];
      if (is_slot(q_arg1(opc).p))
	{
	  s7_pointer arg2_slot = opt_integer_symbol(sc, caddr(expr));
	  if (arg2_slot)
	    {
	      s7_pointer arg3_slot;
	      q_arg2(opc).p = arg2_slot;
	      arg3_slot = opt_float_symbol(sc, cadddr(expr));
	      if (arg3_slot)
		{
		  q_arg3(opc).p = arg3_slot;
		  q_call(opc).fd = opt_d_7pid_sss;
		  return_true(sc, expr);
		}
	      if (float_optimize(sc, cdddr(expr)))
		{
		  q_func2(opc).fd = q_call(sc->opts[start]).fd;
		  if (d_7pid_ssf_combinable(sc, opc))
		    return_true(sc, expr);
		  q_call(opc).fd = opt_d_7pid_ssf;
		  return_true(sc, expr);
		}
	      sc->pc = start;
	    }
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (float_optimize(sc, cdddr(expr)))
		{
		  q_call(opc).fd = opt_d_7pid_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
		  return_true(sc, expr);
		}}
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- d_7pii -------- */
/* currently this can only be float_vector_ref_d_7pii (d_7pii is not exported at this time) */

static s7_double opt_d_7pii_sss(opt_info *o)
{
  return(float_vector_ref_d_7pii(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p))));
}

static s7_double opt_d_7pii_sss_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  return(float_vector(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))));
}

static s7_double opt_d_7pii_scs(opt_info *o)
{
  return(float_vector_ref_d_7pii(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i, integer(slot_value(q_arg3(o).p))));
}

static s7_double opt_d_7pii_sff(opt_info *o)
{
  return(float_vector_ref_d_7pii(o->sc, slot_value(q_arg1(o).p), q_i_func2_call(o), q_i_func3_call(o)));
}

static bool d_7pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_d_7pii_t ifunc = s7_d_7pii_function(s_func);
  if ((ifunc == float_vector_ref_d_7pii) &&
      (is_symbol(cadr(expr))))
    {
      s7_pointer arg3_slot;
      const int32_t start = sc->pc;
      q_arg1(opc).p = s7_slot(sc, cadr(expr));
      if ((!is_slot(q_arg1(opc).p)) ||
	  (!is_float_vector(slot_value(q_arg1(opc).p))) ||
	  (vector_rank(slot_value(q_arg1(opc).p)) != 2))
	return_false(sc, expr);

      arg3_slot = opt_integer_symbol(sc, cadddr(expr));
      if (arg3_slot)
	{
	  s7_pointer arg2_slot;
	  q_arg3(opc).p = arg3_slot;
	  arg2_slot = opt_integer_symbol(sc, caddr(expr));
	  if (arg2_slot)
	    {
	      q_arg2(opc).p = arg2_slot;
	      q_call(opc).fd = opt_d_7pii_sss;
	      if ((loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) && /* see also d_implicit_ok */
		  (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		q_call(opc).fd = opt_d_7pii_sss_unchecked;
	      return_true(sc, expr);
	    }
	  if (is_t_integer(caddr(expr)))
	    {
	      q_arg2(opc).i = integer(caddr(expr));
	      q_call(opc).fd = opt_d_7pii_scs;
	      return_true(sc, expr);
	    }}
      q_func2_arg(opc).o1 = sc->opts[start];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdddr(expr)))
	    {
	      q_call(opc).fd = opt_d_7pii_sff;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }}
      sc->pc = start;
    }
  return_false(sc, expr);
}

/* -------- d_7piid -------- */
/* currently only float_vector_set */

static s7_double opt_d_7piid_sssf(opt_info *o)
{
  return(float_vector_set_d_7piid(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)), q_d_func3_call(o)));
}

static s7_double opt_d_7piid_sssc(opt_info *o)
{
  return(float_vector_set_d_7piid(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)), q_arg4(o).x));
}

static s7_double opt_d_7piid_scsf(opt_info *o)
{
  return(float_vector_set_d_7piid(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i, integer(slot_value(q_arg3(o).p)), q_d_func2_call(o)));
}

static s7_double opt_d_7piid_sfff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  s7_double val = q_d_func4_call(o);
  return(float_vector_set_d_7piid(o->sc, slot_value(q_arg1(o).p), i1, i2, val));
}

static s7_double opt_d_7piid_sssf_unchecked(opt_info *o) /* this could be subsumed by the call above if we were using o-v[5] or o-v[0].fd */
{
  s7_int i1 = integer(slot_value(q_arg2(o).p)), i2 = integer(slot_value(q_arg3(o).p));
  s7_pointer vect = slot_value(q_arg1(o).p);
  s7_double val = q_d_func3_call(o);
  float_vector(vect, (i1 * (vector_offset(vect, 0)) + i2)) = val;
  return(val);
}

static bool d_7piid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_d_7piid_t func = s7_d_7piid_function(s_func);
  if ((func) &&
      (is_symbol(cadr(expr))))
    {
      if (is_target_or_its_alias(car(expr), s_func, sc->float_vector_set_symbol))
	return(opt_float_vector_set(sc, opc, cadr(expr), cddr(expr), cdddr(expr), NULL, cddddr(expr)));
    }
  return_false(sc, expr);
}

/* -------- d_7piii -------- */
static s7_double opt_d_7piii_ssss(opt_info *o)
{
  return(float_vector_ref_d_7piii(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				  integer(slot_value(q_arg3(o).p)), integer(slot_value(q_arg4(o).p))));
}

static s7_double opt_d_7piii_ssss_unchecked(opt_info *o)
/* not in s7test (tvect: ((do ((i 0...))) ((= i ...)) (do ((n 0 ...)) ((= n ...)) (set! sum (+ sum (float-vector-ref v k i n)))))) */
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  s7_int i1 = integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0);
  s7_int i2 = integer(slot_value(q_arg3(o).p)) * vector_offset(vec, 1); /* offsets accumulate */
  return(float_vector(vec, (i1 + i2 + integer(slot_value(q_arg4(o).p)))));
}

static bool d_7piii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  if ((s_func == global_value(sc->float_vector_ref_symbol)) &&
      (is_symbol(cadr(expr))))
    {
      s7_pointer arg4_slot;
      q_arg1(opc).p = s7_slot(sc, cadr(expr));
      if ((!is_slot(q_arg1(opc).p)) ||
	  (!is_float_vector(slot_value(q_arg1(opc).p))) ||
	  (vector_rank(slot_value(q_arg1(opc).p)) != 3))
	return_false(sc, expr);
      arg4_slot = opt_integer_symbol(sc, car(cddddr(expr)));
      if (arg4_slot)
	{
	  s7_pointer arg3_slot;
	  q_arg4(opc).p = arg4_slot;
	  arg3_slot = opt_integer_symbol(sc, cadddr(expr));
	  if (arg3_slot)
	    {
	      s7_pointer arg2_slot;
	      q_arg3(opc).p = arg3_slot;
	      arg2_slot = opt_integer_symbol(sc, caddr(expr));
	      if (arg2_slot)
		{
		  const s7_pointer vect = slot_value(q_arg1(opc).p);
		  q_arg2(opc).p = arg2_slot;
		  q_call(opc).fd = opt_d_7piii_ssss;
		  if ((loop_end_fits(q_arg2(opc).p, vector_dimension(vect, 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(vect, 1))) &&
		      (loop_end_fits(q_arg4(opc).p, vector_dimension(vect, 2))))
		    q_call(opc).fd = opt_d_7piii_ssss_unchecked;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

/* -------- d_7piiid -------- */
static s7_double opt_d_7piiid_ssssf(opt_info *o)
{
  return(float_vector_set_d_7piiid(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
				   integer(slot_value(q_arg3(o).p)), integer(slot_value(q_arg4(o).p)), q_d_func2_call(o)));
}

static s7_double opt_d_7piiid_ssssf_unchecked(opt_info *o)
{
  s7_pointer vect = slot_value(q_arg1(o).p);
  s7_int i1 = integer(slot_value(q_arg2(o).p)) * vector_offset(vect, 0);
  s7_int i2 = integer(slot_value(q_arg3(o).p)) * vector_offset(vect, 1);
  s7_int i3 = integer(slot_value(q_arg4(o).p));
  s7_double val = q_d_func2_call(o);
  float_vector(vect, (i1 + i2 + i3)) = val;
  return(val);
}

static bool d_7piiid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  if ((s_func == global_value(sc->float_vector_set_symbol)) &&
      (is_symbol(cadr(expr))))
    {
      if (is_target_or_its_alias(car(expr), s_func, sc->float_vector_set_symbol))
	return(opt_float_vector_set(sc, opc, cadr(expr), cddr(expr), cdddr(expr), cddddr(expr), cdr(cddddr(expr))));
    }
  return_false(sc, expr);
}

static bool opt_float_vector_set(s7_scheme *sc, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer indexp3, s7_pointer valp)
{
  const s7_pointer settee = s7_slot(sc, v);
  if ((is_slot(settee)) &&
      (!is_immutable(slot_value(settee))))
    {
      const s7_pointer vect = slot_value(settee);
      const int32_t start = sc->pc;
      q_arg1(opc).p = settee;
      if (!is_float_vector(vect)) return_false(sc, vect);
      q_func2_arg(opc).o1 = sc->opts[start];
      if ((!indexp2) &&
	  (vector_rank(vect) == 1))
	{
	  s7_pointer ind1_slot;
	  q_func(opc).d_7pid_f = float_vector_set_d_7pid;
	  ind1_slot = opt_integer_symbol(sc, car(indexp1));
	  if (ind1_slot)
	    {
	      s7_pointer val_slot;
	      q_arg2(opc).p = ind1_slot;
	      if (loop_end_fits(q_arg2(opc).p, vector_length(vect)))
		q_func(opc).d_7pid_f = float_vector_set_d_7pid_direct;
	      val_slot = opt_float_symbol(sc, car(valp));
	      if (val_slot)
		{
		  q_arg3(opc).p = val_slot;
		  q_call(opc).fd = opt_d_7pid_sss;
		  return_true(sc, NULL);
		}
	      if (is_small_real(car(valp)))
		{
		  q_arg3(opc).x = s7_real(car(valp));
		  q_call(opc).fd = opt_d_7pid_ssc;
		  return_true(sc, NULL);
		}
	      if (float_optimize(sc, valp))
		{
		  q_func2(opc).fd = q_call(sc->opts[start]).fd;
		  if (d_7pid_ssf_combinable(sc, opc))
		    return_true(sc, NULL);
		  q_call(opc).fd = opt_d_7pid_ssf;
		  return_true(sc, NULL);
		}
	      sc->pc = start;
	    }
	  if (int_optimize(sc, indexp1))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (float_optimize(sc, valp))
		{
		  q_call(opc).fd = (q_func(opc).d_7pid_f == float_vector_set_d_7pid) ? opt_d_7pid_sff_fvset : opt_d_7pid_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
		  return_true(sc, NULL);
		}}
	  return_false(sc, indexp1);
	}
      if ((indexp2) && (!indexp3) &&
	  (vector_rank(vect) == 2))
	{
	  s7_pointer ind2_slot;
	  q_func1(opc).d_7piid_f = float_vector_set_d_7piid;
	  /* could check for loop_end/end-ok here for both indices, but the d_7pii* functions currently assume fv_d_7piid
	   *    perhaps set a different fd? so q_call(opc).fd = fvset_unchecked_d_7piid or whatever
	   */
	  ind2_slot = opt_integer_symbol(sc, car(indexp2));
	  if (ind2_slot)
	    {
	      s7_pointer ind1_slot;
	      q_arg3(opc).p = ind2_slot;
	      if (is_t_integer(car(indexp1)))
		{
		  if (!float_optimize(sc, valp))
		    return_false(sc, valp);
		  q_call(opc).fd = opt_d_7piid_scsf;
		  q_arg2(opc).i = integer(car(indexp1));
		  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
		  return_true(sc, NULL);
		}
	      ind1_slot = opt_integer_symbol(sc, car(indexp1));
	      if (ind1_slot)
		{
		  q_arg2(opc).p = ind1_slot;
		  if (is_small_real(car(valp)))
		    {
		      q_call(opc).fd = opt_d_7piid_sssc;
		      q_arg4(opc).x = s7_real(car(valp));
		      return_true(sc, NULL);
		    }
		  q_func3_arg(opc).o1 = sc->opts[sc->pc];
		  if (float_optimize(sc, valp))
		    {
		      q_call(opc).fd = opt_d_7piid_sssf;
		      q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
		      if ((loop_end_fits(q_arg2(opc).p, vector_dimension(vect, 0))) &&
			  (loop_end_fits(q_arg3(opc).p, vector_dimension(vect, 1))))
			q_call(opc).fd = opt_d_7piid_sssf_unchecked;
		      return_true(sc, NULL);
		    }
		  sc->pc = start;
		}}
	  if (int_optimize(sc, indexp1))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, indexp2))
		{
		  q_func4_arg(opc).o1 = sc->opts[sc->pc];
		  if (float_optimize(sc, valp))
		    {
		      q_call(opc).fd = opt_d_7piid_sfff;
		      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		      q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		      q_func4(opc).fd = q_func4_arg(opc).q_call(o1).fd;
		      return_true(sc, NULL);
		    }}}
	  return_false(sc, indexp1);
	}
      if ((indexp3) &&
	  (vector_rank(vect) == 3))
	{
	  s7_pointer ind3_slot;
	  ind3_slot = opt_integer_symbol(sc, car(indexp3));
	  if (ind3_slot)
	    {
	      s7_pointer ind2_slot;
	      q_arg4(opc).p = ind3_slot;
	      ind2_slot = opt_integer_symbol(sc, car(indexp2));
	      if (ind2_slot)
		{
		  s7_pointer ind1_slot;
		  q_arg3(opc).p = ind2_slot;
		  ind1_slot = opt_integer_symbol(sc, car(indexp1));
		  if (ind1_slot)
		    {
		      q_arg2(opc).p = ind1_slot;
		      if (float_optimize(sc, valp))
			{
			  q_call(opc).fd = opt_d_7piiid_ssssf;
			  q_func2(opc).fd = q_call(sc->opts[start]).fd;
			  if ((loop_end_fits(q_arg2(opc).p, vector_dimension(vect, 0))) &&
			      (loop_end_fits(q_arg3(opc).p, vector_dimension(vect, 1))) &&
			      (loop_end_fits(q_arg4(opc).p, vector_dimension(vect, 2))))
			    q_call(opc).fd = opt_d_7piiid_ssssf_unchecked;
			  return_true(sc, NULL);
			}}}}}}
  return_false(sc, NULL);
}


/* -------- d_vid -------- */
static s7_double opt_d_vid_ssf(opt_info *o) {return(q_func(o).d_vid_f(q_arg1(o).gen, integer(slot_value(q_arg2(o).p)), q_d_func2_call(o)));}

s7_double opt_fmv(opt_info *o)
{
  opt_info *o1 = q_arg3(o).o1; /* opt_d_dd_ff_mul1 */
  opt_info *o2 = q_arg4(o).o1; /* opt_d_vd_o1 */
  opt_info *o3 = q_arg5(o).o1; /* opt_d_dd_ff_o3 */
  s7_double amp_env = q_func3(o1).d_v_f(q_arg1(o1).gen);
  s7_double vib = real(slot_value(q_arg2(o2).p));
  s7_double index_env = q_func3(o3).d_v_f(q_arg1(o3).gen);
  return(q_func(o).d_vid_f(q_arg1(o).gen,
			   integer(slot_value(q_arg2(o).p)),
			   amp_env * q_func(o2).d_vd_f(q_arg1(o2).gen,
						     vib + (index_env * q_func2(o3).d_vd_f(q_arg2(o3).gen, vib)))));
}

static bool d_vid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  if ((is_symbol(cadr(expr))) &&
      (is_symbol(caddr(expr))))
    {
      s7_pointer sig;
      const s7_d_vid_t flt = s7_d_vid_function(s_func);
      if (!flt) return_false(sc, expr);
      q_func(opc).d_vid_f = flt;
      sig = c_function_signature(s_func);
      if (is_pair(sig))
	{
	  const int32_t start = sc->pc;
	  const s7_pointer vslot = opt_types_match(sc, cadr(sig), cadr(expr));
	  if (vslot)
	    {
	      s7_pointer arg2_slot;
	      q_call(opc).fd = opt_d_vid_ssf;
	      q_arg1(opc).p = vslot;
	      q_func2_arg(opc).o1 = sc->opts[start];
	      arg2_slot = opt_integer_symbol(sc, caddr(expr));
	      if ((arg2_slot) &&
		  (float_optimize(sc, cdddr(expr))))
		{
		  opt_info *o2;
		  q_arg2(opc).p = arg2_slot;
		  q_arg1(opc).gen = (void *)c_object_value(slot_value(vslot));
		  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
		  o2 = sc->opts[start];
		  if (q_call(o2).fd == opt_d_dd_ff_mul1)
		    {
		      opt_info *o3 = sc->opts[start + 2];
		      if (q_call(o3).fd == opt_d_vd_o1)
			{
			  opt_info *o1 = sc->opts[start + 4];
			  if ((q_call(o1).fd == opt_d_dd_ff_o3) &&
			      (q_func1(o1).d_dd_f == multiply_d_dd) &&
			      (q_func3(o3).d_dd_f == add_d_dd))
			    {
			      q_call(opc).fd = opt_fmv; /* expr: (locsig locs i (* (env ampf) (oscil carrier (+ vib (* (env indf1) (polywave fmosc1 vib)))))) */
			      q_arg3(opc).o1 = o2; /* opt_d_dd_ff_mul1 */
			      q_arg4(opc).o1 = o3; /* opt_d_vd_o1 */
			      q_arg5(opc).o1 = o1; /* opt_d_dd_ff_o3 */
			    }}}
		  return_true(sc, expr);
		}}
	  sc->pc = start;
	}}
  return_false(sc, expr);
}

/* -------- d_vdd -------- */
static s7_double opt_d_vdd_ff(opt_info *o)
{
  s7_double x1 = q_d_func2_call(o);
  s7_double x2 = q_d_func3_call(o);
  return(q_func(o).d_vdd_f(q_arg1(o).gen, x1, x2));
}

static bool d_vdd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_d_vdd_t flt = s7_d_vdd_function(s_func);
  if (flt)
    {
      const s7_pointer sig = c_function_signature(s_func);
      q_func(opc).d_vdd_f = flt;
      if (is_pair(sig))
	{
	  const s7_pointer slot = opt_types_match(sc, cadr(sig), cadr(expr));
	  if (slot)
	    {
	      const int32_t start = sc->pc;
	      q_func2_arg(opc).o1 = sc->opts[start];
	      if (float_optimize(sc, cddr(expr)))
		{
		  q_func3_arg(opc).o1 = sc->opts[sc->pc];
		  if (float_optimize(sc, cdddr(expr)))
		    {
		      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
		      q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
		      q_arg1(opc).gen = (void *)c_object_value(slot_value(slot));
		      q_call(opc).fd = opt_d_vdd_ff;
		      return_true(sc, expr);
		    }}
	      sc->pc = start;
	    }}}
  return_false(sc, expr);
}

/* -------- d_dddd -------- */

static s7_double opt_d_dddd_ffff(opt_info *o)
{
  s7_double x1 = q_d_func1_call(o);
  s7_double x2 = q_d_func2_call(o);
  s7_double x3 = q_d_func3_call(o);
  s7_double x4 = q_d_func4_call(o);
  return(q_func(o).d_dddd_f(x1, x2, x3, x4));
}

static bool d_dddd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_d_dddd_t func = s7_d_dddd_function(s_func);
  if (!func) return_false(sc, expr);
  q_func1_arg(opc).o1 = sc->opts[sc->pc];
  if (float_optimize(sc, cdr(expr)))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (float_optimize(sc, cdddr(expr)))
	    {
	      q_func4_arg(opc).o1 = sc->opts[sc->pc];
	      if (float_optimize(sc, cddddr(expr)))
		{
		  q_func(opc).d_dddd_f = func;
		  q_call(opc).fd = opt_d_dddd_ffff;
		  q_func1(opc).fd = q_func1_arg(opc).q_call(o1).fd;
		  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
		  q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
		  q_func4(opc).fd = q_func4_arg(opc).q_call(o1).fd;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

/* -------- d_add|multiply|subtract_any ------- */
#define q_d_am_arg(o, i) o->v[i + 2]

static s7_double opt_d_add_any_f(opt_info *o)
{
  s7_double sum = 0.0;
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_d_am_arg(o, i).o1;
      sum += q_call(o1).fd(o1);
    }
  return(sum);
}

static s7_double opt_d_multiply_any_f(opt_info *o)
{
  s7_double sum = 1.0;
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_d_am_arg(o, i).o1;
      sum *= q_call(o1).fd(o1);
    }
  return(sum);
}

static bool d_add_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr)
{
  const s7_pointer head = car(expr);
  const int32_t start = sc->pc;
  if ((head == sc->add_symbol) ||
      (head == sc->multiply_symbol))
    {
      s7_pointer p;
      int32_t cur_len;
      for (cur_len = 0, p = cdr(expr); (is_pair(p)) && (cur_len < 12); p = cdr(p), cur_len++)
	{
	  q_d_am_arg(opc, cur_len).o1 = sc->opts[sc->pc];
	  if (!float_optimize(sc, p))
	    break;
	}
      if (is_null(p))
	{
	  q_arg1(opc).i = cur_len;
	  q_call(opc).fd = (head == sc->add_symbol) ? opt_d_add_any_f : opt_d_multiply_any_f;
	  return_true(sc, expr);
	}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- d_syntax -------- */
s7_double opt_set_d_d_f(opt_info *o)
{
  s7_double x = q_func(o).fd(q_arg2(o).o1);
  slot_set_value(q_arg1(o).p, make_real(o->sc, x));
  return(x);
}

s7_double opt_set_d_d_fm(opt_info *o)
{
  s7_double x = q_func(o).fd(q_arg2(o).o1);
  check_mutability(o->sc, o, __func__, __LINE__);
  set_real(slot_value(q_arg1(o).p), x);
  return(x);
}

static bool d_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  if ((len == 3) &&
      (car(expr) == sc->set_symbol))
    {
      const s7_pointer arg1 = cadr(expr);
      opt_info *opc = alloc_opt_info(sc);
      if (is_symbol(arg1))
	{
	  s7_pointer settee;
	  if (is_immutable(arg1)) return_false(sc, expr);
	  settee = s7_slot(sc, arg1);
	  if ((is_slot(settee)) &&
	      (is_t_real(slot_value(settee))) &&
	      (!is_immutable_slot(settee)) &&
	      ((!slot_has_setter(settee)) ||
	       ((is_c_function(slot_setter(settee))) &&
		((is_eq_initial_c_function_data(sc->is_float_symbol, slot_setter(settee))) ||
		 (c_function_call(slot_setter(settee)) == b_is_float_setter)))))
	    {
	      opt_info *o1 = sc->opts[sc->pc];
	      q_arg1(opc).p = settee;
	      if ((!is_t_integer(caddr(expr))) &&
		  (float_optimize(sc, cddr(expr))))
		{ /* tari: (set! rlo (min rlo (real-part (v i)))) -- can't tell here that it is used only in this line in the do body */
		  /*  PERHAPS: if tree_count(body) - tree_count(line) == 0 and no setters within line it's safe as mutable? use the two_sets bit as before? */
		  /*   but we also need a list of such opt_info ptrs to cancel mutability at the end */
		  /* tall: (set! la ca)! (How?)
		   *       (set! temp1 (one-zero dryTap0 (one-pole dryTap1 (piano-noise pnoise amp))))
		   *   and many more, but none will be self-contained I think
		   */
		  q_call(opc).fd = (is_mutable_number(slot_value(q_arg1(opc).p))) ? opt_set_d_d_fm : opt_set_d_d_f;
		  q_arg2(opc).o1 = o1;
		  q_func(opc).fd = q_call(o1).fd;
		  return_true(sc, expr);
		}}}
      else /* if is_pair(settee) get setter */
	if ((is_pair(arg1)) &&
	    (is_symbol(car(arg1))) &&
	    (is_pair(cdr(arg1))))
	  {
	    if (is_null(cddr(arg1)))
	      return(opt_float_vector_set(sc, opc, car(arg1), cdr(arg1), NULL, NULL, cddr(expr)));
	    if (is_null(cdddr(arg1)))
	      return(opt_float_vector_set(sc, opc, car(arg1), cdr(arg1), cddr(arg1), NULL, cddr(expr)));
	  }}
  return_false(sc, expr);
}

static bool d_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len)
{
  const s7_pointer obj = slot_value(s_slot);
  if (is_float_vector(obj))
    {
      /* implicit float-vector-ref */
      if ((len == 2) &&
	  (vector_rank(obj) == 1))
	{
	  s7_pointer arg1_slot;
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  q_func(opc).d_7pi_f = float_vector_ref_d_7pi;
	  arg1_slot = opt_integer_symbol(sc, cadr(expr));
	  if (arg1_slot)
	    {
	      q_arg2(opc).p = arg1_slot;
	      if (loop_end_fits(q_arg2(opc).p, vector_length(obj)))
		q_call(opc).fd = opt_d_7pi_ss_fvref_direct;
	      else q_call(opc).fd = opt_d_7pi_ss_fvref;
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (!int_optimize(sc, cdr(expr)))
	    return_false(sc, expr);
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  q_call(opc).fd = opt_d_7pi_sf;
	  return_true(sc, expr);
	}
      if ((len == 3) &&
	  (vector_rank(obj) == 2))
	{
	  s7_pointer arg1_slot;
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  q_func1(opc).d_7pii_f = float_vector_ref_d_7pii; /* not used in opt_d_7pii_sss_unchecked or opt_d_7pii_sff, but d_dd_ok checks it */
	  arg1_slot = opt_integer_symbol(sc, cadr(expr));
	  if (arg1_slot)
	    {
	      s7_pointer arg2_slot;
	      q_arg2(opc).p = arg1_slot;
	      arg2_slot = opt_integer_symbol(sc, caddr(expr));
	      if (arg2_slot)
		{
		  q_arg3(opc).p = arg2_slot;
		  q_call(opc).fd = opt_d_7pii_sss;
		  if ((loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))))
		    q_call(opc).fd = opt_d_7pii_sss_unchecked;
		  return_true(sc, expr);
		}}
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cddr(expr)))
		{
		  q_call(opc).fd = opt_d_7pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}}
      if ((len == 4) &&
	  (vector_rank(obj) == 3))
	{
	  s7_pointer arg1_slot;
	  opt_info *opc = alloc_opt_info(sc);
	  q_arg1(opc).p = s_slot;
	  arg1_slot = opt_integer_symbol(sc, cadr(expr));
	  if (arg1_slot)
	    {
	      s7_pointer arg2_slot;
	      q_arg2(opc).p = arg1_slot;
	      arg2_slot = opt_integer_symbol(sc, caddr(expr));
	      if (arg2_slot)
		{
		  s7_pointer arg3_slot;
		  q_arg3(opc).p = arg2_slot;
		  arg3_slot = opt_integer_symbol(sc, cadddr(expr));
		  if (arg3_slot)
		    {
		      q_arg4(opc).p = arg3_slot;
		      q_call(opc).fd = opt_d_7piii_ssss;
		      if ((loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
			  (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))) &&
			  (loop_end_fits(q_arg4(opc).p, vector_dimension(obj, 2))))
			q_call(opc).fd = opt_d_7piii_ssss_unchecked;
		      return_true(sc, expr);
		    }}}}}
  if ((is_c_object(obj)) &&
      (len == 2))
    {
      const s7_pointer getf = c_object_getf(sc, obj);
      if (is_c_function(getf)) /* default is #f */
	{
	  const s7_d_7pi_t func = s7_d_7pi_function(getf);
	  if (func)
	    {
	      s7_pointer arg1_slot;
	      opt_info *opc = alloc_opt_info(sc);
	      q_arg1(opc).p = s_slot;
	      /* opc-v[4].gen = (void *)c_object_value(obj); */
	      q_func(opc).d_7pi_f = func;
	      arg1_slot = opt_integer_symbol(sc, cadr(expr));
	      if (arg1_slot)
		{
		  q_call(opc).fd = opt_d_7pi_ss;
		  q_arg2(opc).p = arg1_slot;
		  return_true(sc, expr);
		}
	      q_func2_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cdr(expr)))
		{
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_call(opc).fd = opt_d_7pi_sf;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

/* -------------------------------- bool opts -------------------------------- */

static bool opt_b_s(opt_info *o) {return(slot_value(q_arg1(o).p) != o->sc->F);}

static bool opt_bool_not_pair(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer slot;
  if (!is_symbol(expr)) return_false(sc, expr); /* i.e. use cell_optimize */
  slot = opt_simple_symbol(sc, expr);
  if ((slot) &&
      (is_boolean(slot_value(slot))))
    {
      opt_info *opc = alloc_opt_info(sc);
      q_arg1(opc).p = slot;
      q_call(opc).fb = opt_b_s;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

/* -------- b_idp -------- */
static bool opt_b_i_s(opt_info *o)  {return(q_func(o).b_i_f(integer(slot_value(q_arg1(o).p))));}
static bool opt_b_i_f(opt_info *o)  {return(q_func(o).b_i_f(q_i_func1_call(o)));}
static bool opt_b_d_s(opt_info *o)  {return(q_func(o).b_d_f(s7_real(slot_value(q_arg1(o).p))));} /* not s7test tmap */
static bool opt_b_d_f(opt_info *o)  {return(q_func(o).b_d_f(q_d_func1_call(o)));}
static bool opt_b_p_s(opt_info *o)  {return(q_func(o).b_p_f(slot_value(q_arg1(o).p)));}
static bool opt_b_p_f(opt_info *o)  {return(q_func(o).b_p_f(q_p_func1_call(o)));} /* used in opt_if_nbp_s */
static bool opt_b_7p_s(opt_info *o) {return(q_func(o).b_7p_f(o->sc, slot_value(q_arg1(o).p)));}
static bool opt_b_7p_s_not(opt_info *o) {return(slot_value(q_arg1(o).p) == o->sc->F);}            /* not s7test *shoot */
static bool opt_b_7p_f(opt_info *o) {return(q_func(o).b_7p_f(o->sc, q_p_func1_call(o)));}
static bool opt_b_d_s_is_positive(opt_info *o) {return(real(slot_value(q_arg1(o).p)) > 0.0);}
static bool opt_b_p_s_is_integer(opt_info *o) {return(s7_is_integer(slot_value(q_arg1(o).p)));} /* not s7test tmap */
static bool opt_b_p_s_is_pair(opt_info *o) {return(is_pair(slot_value(q_arg1(o).p)));}
static bool opt_b_p_f_is_string(opt_info *o) {return(s7_is_string(q_p_func1_call(o)));}
static bool opt_b_7p_s_iter_at_end(opt_info *o) {return(iterator_is_at_end(slot_value(q_arg1(o).p)));}
static bool opt_b_7p_f_not(opt_info *o) {return((q_p_func1_call(o)) == o->sc->F);}

static bool opt_zero_mod(opt_info *o)
{
  s7_int x = integer(slot_value(q_arg1(o).p));
  return((x % q_arg2(o).i) == 0);
}

static bool just_ints(s7_scheme *sc, s7_pointer form)
{
  if (is_pair(form))
    return((just_ints(sc, car(form))) &&
	   (just_ints(sc, cdr(form))));
  return((!is_number(form)) || (is_t_integer(form)));
}

static bool just_floats(s7_scheme *sc, s7_pointer form)
{
  if (is_pair(form))
    return((just_floats(sc, car(form))) &&
	   (just_floats(sc, cdr(form))));
  return((!is_number(form)) || (is_t_real(form)));
}

static bool b_idp_ok(s7_scheme *sc, const s7_pointer s_func, const s7_pointer form, const s7_pointer arg_type)
{
  opt_info *opc = alloc_opt_info(sc);
  const int32_t cur_index = sc->pc;
  s7_pointer expr = car(form);

  if (((arg_type == sc->is_integer_symbol) || (arg_type == sc->is_byte_symbol)) &&
      (just_ints(sc, form)))
    {
      const s7_b_i_t bif = s7_b_i_function(s_func);
      if (bif)
	{
	  q_func(opc).b_i_f = bif;
	  if (is_symbol(cadr(expr)))
	    {
	      q_arg1(opc).p = s7_t_slot(sc, cadr(expr));
	      q_call(opc).fb = opt_b_i_s;
	      return_true(sc, expr);
	    }
	  q_func1_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      opt_info *o1 = sc->opts[sc->pc - 1];
	      if ((car(expr) == sc->is_zero_symbol) &&
		  (q_call(o1).fi == opt_i_ii_sc) &&
		  (q_func(o1).i_ii_f == modulo_i_ii_unchecked))
		{
		  q_call(opc).fb = opt_zero_mod;
		  q_arg1(opc).p = q_arg1(o1).p;
		  q_arg2(opc).i = q_arg2(o1).i;
		  backup_pc(sc);
		  return_true(sc, expr);
		}
	      q_call(opc).fb = opt_b_i_f;
	      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	      return_true(sc, expr);
	    }}}
  else
    if ((arg_type == sc->is_float_symbol) &&
	(just_floats(sc, form)))
      {
	const s7_b_d_t bdf = s7_b_d_function(s_func);
	if (bdf)
	  {
	    q_func(opc).b_d_f = bdf;
	    if (is_symbol(cadr(expr)))
	      {
		q_arg1(opc).p = s7_t_slot(sc, cadr(expr));
		q_call(opc).fb = (bdf == positive_d) ? opt_b_d_s_is_positive : opt_b_d_s;
		return_true(sc, expr);
	      }
	    q_func1_arg(opc).o1 = sc->opts[sc->pc];
	    if (float_optimize(sc, cdr(expr)))
	      {
		q_call(opc).fb = opt_b_d_f;
		q_func1(opc).fd = q_func1_arg(opc).q_call(o1).fd;
		return_true(sc, expr);
	      }}}
  sc->pc = cur_index;
  {
    s7_b_p_t bpf = s7_b_p_function(s_func);
    s7_b_7p_t bpf7 = NULL;
    if (!bpf) bpf7 = s7_b_7p_function(s_func);
    if ((bpf) || (bpf7))
      {
	if (bpf)
	  q_func(opc).b_p_f = bpf;
	else q_func(opc).b_7p_f = bpf7;
	if (is_symbol(cadr(expr)))
	  {
	    const s7_pointer slot = opt_simple_symbol(sc, cadr(expr));
	    if (!slot) return_false(sc, expr);
	    q_arg1(opc).p = slot;
	    q_call(opc).fb = (bpf) ? ((bpf == s7_is_integer) ? opt_b_p_s_is_integer : ((bpf == s7_is_pair) ? opt_b_p_s_is_pair : opt_b_p_s)) :
	      (((bpf7 == iterator_is_at_end_b_7p) && (is_iterator(slot_value(slot)))) ? opt_b_7p_s_iter_at_end :
	       ((bpf7 == not_b_7p) ? opt_b_7p_s_not : opt_b_7p_s));
	    return_true(sc, expr);
	  }
	q_func1_arg(opc).o1 = sc->opts[sc->pc];
	if (cell_optimize(sc, cdr(expr)))
	  {
	    q_call(opc).fb = (bpf) ? ((bpf == s7_is_string) ? opt_b_p_f_is_string : opt_b_p_f) : (bpf7 == not_b_7p) ? opt_b_7p_f_not : opt_b_7p_f;
	    q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
	    return_true(sc, expr);
	  }}}
  return_false(sc, expr);
}

/* -------- b_pp -------- */
static s7_pointer opt_arg_type(s7_scheme *sc, s7_pointer argp)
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

static bool opt_b_pp_sf(opt_info *o)      {return(q_func(o).b_pp_f(slot_value(q_arg1(o).p), q_p_func2_call(o)));}
static bool opt_b_pp_fs(opt_info *o)      {return(q_func(o).b_pp_f(q_p_func2_call(o), slot_value(q_arg2(o).p)));}
static bool opt_b_pp_ss(opt_info *o)      {return(q_func(o).b_pp_f(slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static bool opt_b_pp_sc(opt_info *o)      {return(q_func(o).b_pp_f(slot_value(q_arg1(o).p), q_arg2(o).p));}
static bool opt_b_pp_sfo(opt_info *o)     {return(q_func(o).b_pp_f(slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));}
static bool opt_b_7pp_sf(opt_info *o)     {return(q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), q_p_func2_call(o)));}
static bool opt_b_7pp_fs(opt_info *o)     {return(q_func(o).b_7pp_f(o->sc, q_p_func2_call(o), slot_value(q_arg2(o).p)));}
static bool opt_b_7pp_ss(opt_info *o)     {return(q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static bool opt_b_7pp_ss_lt(opt_info *o)  {return(lt_b_7pp(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static bool opt_b_7pp_ss_gt(opt_info *o)  {return(gt_b_7pp(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static bool opt_b_7pp_ss_char_lt(opt_info *o) {return(char_lt_b_7pp(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static bool opt_b_7pp_sc(opt_info *o)     {return(q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).p));}
static bool opt_b_7pp_sfo(opt_info *o)    {return(q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));}
static bool opt_is_equal_sfo(opt_info *o) {return(s7_is_equal(o->sc, slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));}
static bool opt_is_equivalent_sfo(opt_info *o) {return(is_equivalent_1(o->sc, slot_value(q_arg1(o).p), q_func1(o).p_p_f(o->sc, slot_value(q_arg2(o).p)), NULL));}
static bool opt_b_pp_sf_char_eq(opt_info *o) {return(slot_value(q_arg1(o).p) == q_p_func2_call(o));} /* lt above checks for char args */
static bool opt_b_7pp_ff(opt_info *o)        {s7_pointer p = q_p_func3_call(o); return(q_func(o).b_7pp_f(o->sc, p, q_p_func2_call(o)));}
static bool opt_b_pp_ff(opt_info *o)         {s7_pointer p = q_p_func3_call(o); return(q_func(o).b_pp_f(p, q_p_func2_call(o)));}
static bool opt_b_pp_ff_char_eq(opt_info *o) {return(q_p_func3_call(o) == q_p_func2_call(o));}
static bool opt_b_pp_fc_char_eq(opt_info *o) {return(q_p_func3_call(o) == q_arg1(o).p);}
static bool opt_b_pp_fc(opt_info *o)      {return(q_func(o).b_pp_f(q_p_func3_call(o), q_arg1(o).p));}
static bool opt_b_7pp_fc(opt_info *o)     {return(q_func(o).b_7pp_f(o->sc, q_p_func3_call(o), q_arg1(o).p));}

static bool opt_car_equal_sf(opt_info *o)
{
  s7_pointer p = slot_value(q_arg2(o).p);
  return(s7_is_equal(o->sc, slot_value(q_arg1(o).p), (is_pair(p)) ? car(p) : g_car(o->sc, set_plist_1(o->sc, p))));
}

static bool opt_car_equivalent_sf(opt_info *o)
{
  s7_pointer p = slot_value(q_arg2(o).p);
  return(is_equivalent_1(o->sc, slot_value(q_arg1(o).p), (is_pair(p)) ? car(p) : g_car(o->sc, set_plist_1(o->sc, p)), NULL));
}

static bool opt_b_7pp_car_sf(opt_info *o)
{
  s7_pointer p = slot_value(q_arg2(o).p);
  return(q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), (is_pair(p)) ? car(p) : g_car(o->sc, set_plist_1(o->sc, p))));
}

static s7_pointer opt_p_substring_uncopied_ssf(opt_info *o) /* "inline" here rather than copying below is much slower? */
{
  return(substring_uncopied_p_pii(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_i_func1_call(o)));
}

static bool opt_substring_equal_sf(opt_info *o) {return(scheme_strings_are_equal(slot_value(q_arg1(o).p), opt_p_substring_uncopied_ssf(q_func2_arg(o).o1)));}

static s7_pointer opt_p_p_s(opt_info *o);

static bool b_pp_sf_combinable(s7_scheme *sc, opt_info *opc, bool bpf_case)
{
  if ((sc->pc > 1) &&
      (opc == sc->opts[sc->pc - 2]))
    {
      opt_info *o1 = sc->opts[sc->pc - 1];
      if (q_call(o1).fp == opt_p_p_s)
	{
	  q_arg2(opc).p = q_arg1(o1).p;
	  q_func1(opc).p_p_f = q_func1(o1).p_p_f;
	  if (bpf_case)
	    q_call(opc).fb = opt_b_pp_sfo;
	  else
	    if (q_func1(opc).p_p_f == car_p_p)
	      q_call(opc).fb = ((q_func(opc).b_7pp_f == s7_is_equal) ? opt_car_equal_sf :
			      ((q_func(opc).b_7pp_f == s7_is_equivalent) ? opt_car_equivalent_sf : opt_b_7pp_car_sf));
	    else q_call(opc).fb = ((q_func(opc).b_7pp_f == s7_is_equal) ? opt_is_equal_sfo :
				 ((q_func(opc).b_7pp_f == s7_is_equivalent) ? opt_is_equivalent_sfo : opt_b_7pp_sfo));
	  backup_pc(sc);
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static bool opt_b_pp_ffo(opt_info *o)
{
  s7_pointer b1 = q_func1(o).p_p_f(o->sc, slot_value(q_arg1(o).p));
  return(q_func(o).b_pp_f(b1, q_func2(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));
}

static bool opt_b_pp_ffo_is_eq(opt_info *o)
{
  s7_pointer b1 = q_func1(o).p_p_f(o->sc, slot_value(q_arg1(o).p));
  s7_pointer b2 = q_func2(o).p_p_f(o->sc, slot_value(q_arg2(o).p));
  return((b1 == b2) || ((is_unspecified(b1)) && (is_unspecified(b2))));
}

static bool opt_b_7pp_ffo(opt_info *o)
{
  s7_pointer b1 = q_func1(o).p_p_f(o->sc, slot_value(q_arg1(o).p));
  return(q_func(o).b_7pp_f(o->sc, b1, q_func2(o).p_p_f(o->sc, slot_value(q_arg2(o).p))));
}

static bool opt_b_cadr_cadr(opt_info *o)
{
  s7_pointer p1 = slot_value(q_arg1(o).p);
  s7_pointer p2 = slot_value(q_arg2(o).p);
  p1 = ((is_pair(p1)) && (is_pair(cdr(p1)))) ? cadr(p1) : g_cadr(o->sc, set_plist_1(o->sc, p1));
  p2 = ((is_pair(p2)) && (is_pair(cdr(p2)))) ? cadr(p2) : g_cadr(o->sc, set_plist_1(o->sc, p2));
  return(q_func(o).b_7pp_f(o->sc, p1, p2));
}

static bool b_pp_ff_combinable(s7_scheme *sc, opt_info *opc, bool bpf_case)
{
  if ((sc->pc > 2) &&
      (opc == sc->opts[sc->pc - 3]))
    {
      opt_info *o1 = sc->opts[sc->pc - 2], *o2 = sc->opts[sc->pc - 1];
      if ((q_call(o1).fp == opt_p_p_s) && (q_call(o2).fp == opt_p_p_s))
	{
	  q_arg1(opc).p = q_arg1(o1).p;
	  q_func1(opc).p_p_f = q_func1(o1).p_p_f;
	  q_arg2(opc).p = q_arg1(o2).p;
	  q_func2(opc).p_p_f = q_func1(o2).p_p_f;
	  q_call(opc).fb = (bpf_case) ? ((q_func(opc).b_pp_f == s7_is_eq) ? opt_b_pp_ffo_is_eq : opt_b_pp_ffo) :
	                              (((q_func2(opc).p_p_f == cadr_p_p) && (q_func1(opc).p_p_f == cadr_p_p)) ? opt_b_cadr_cadr : opt_b_7pp_ffo);
	  sc->pc -= 2;
	  return_true(sc, NULL);
	}}
  return_false(sc, NULL);
}

static void check_b_types(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, bool (*fb)(opt_info *o))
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

static s7_pointer opt_p_c(opt_info *o);

static bool b_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2, bool bpf_case)
{
  const int32_t cur_index = sc->pc;
  opt_info *o1;
  /* v[3] is set when we get here */
  if ((is_symbol(arg1)) &&
      (is_symbol(arg2)))
    {
      q_arg1(opc).p = opt_simple_symbol(sc, arg1);
      q_arg2(opc).p = opt_simple_symbol(sc, arg2);
      if ((q_arg1(opc).p) && (q_arg2(opc).p))
	{
	  const s7_b_7pp_t b7f = (bpf_case) ? NULL : q_func(opc).b_7pp_f;
	  q_call(opc).fb = (bpf_case) ? opt_b_pp_ss :
	                  ((b7f == lt_b_7pp) ? opt_b_7pp_ss_lt : ((b7f == gt_b_7pp) ? opt_b_7pp_ss_gt :
                           ((b7f == char_lt_b_7pp) ? opt_b_7pp_ss_char_lt : opt_b_7pp_ss)));
	  return_true(sc, expr);
	}}
  if (is_symbol(arg1))
    {
      q_arg1(opc).p = opt_simple_symbol(sc, arg1);
      if (!q_arg1(opc).p)
	return_false(sc, expr);
      if ((!is_symbol(arg2)) && (!is_pair(arg2)))
	{
	  q_arg2(opc).p = arg2;
	  q_call(opc).fb = (bpf_case) ? opt_b_pp_sc : opt_b_7pp_sc;
	  check_b_types(sc, opc, s_func, expr, opt_b_pp_sc);
	  return_true(sc, expr);
	}
      if (cell_optimize(sc, cddr(expr)))
	{
	  if (!b_pp_sf_combinable(sc, opc, bpf_case))
	    {
	      q_func2_arg(opc).o1 = sc->opts[cur_index];
	      q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	      q_call(opc).fb = (bpf_case) ? opt_b_pp_sf : opt_b_7pp_sf;
	      check_b_types(sc, opc, s_func, expr, opt_b_pp_sf); /* this finds b_pp_unchecked cases */
	      if ((q_func2(opc).fp == opt_p_substring_uncopied_ssf) && (q_func(opc).b_pp_f == string_eq_b_unchecked))
		q_call(opc).fb = opt_substring_equal_sf; /*concordance.scm */
	      else if (q_func(opc).b_pp_f == char_eq_b_unchecked) q_call(opc).fb = opt_b_pp_sf_char_eq;
	    }
	  return_true(sc, expr);
	}
      sc->pc = cur_index;
    }
  else
    if ((is_symbol(arg2)) &&
	(is_pair(arg1)))
      {
	q_func2_arg(opc).o1 = sc->opts[sc->pc];
	if (cell_optimize(sc, cdr(expr)))
	  {
	    q_arg2(opc).p = s7_slot(sc, arg2); /* can be #<undefined> */
	    if ((!is_slot(q_arg2(opc).p)) ||
		(has_methods(slot_value(q_arg2(opc).p))))
	      return_false(sc, expr);
	    q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	    q_call(opc).fb = (bpf_case) ? opt_b_pp_fs : opt_b_7pp_fs;
	    check_b_types(sc, opc, s_func, expr, opt_b_pp_fs);
	    return_true(sc, expr);
	  }
	sc->pc = cur_index;
      }
  o1 = sc->opts[sc->pc]; /* used below opc->[8].o1 etc */
  if (cell_optimize(sc, cdr(expr)))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (cell_optimize(sc, cddr(expr)))
	{
	  if (b_pp_ff_combinable(sc, opc, bpf_case))
	    return_true(sc, expr);
	  q_call(opc).fb = (bpf_case) ? opt_b_pp_ff : opt_b_7pp_ff;
	  q_func3_arg(opc).o1 = o1;
	  q_func3(opc).fp = q_call(o1).fp;
	  q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	  check_b_types(sc, opc, s_func, expr, opt_b_pp_ff);
	  if (q_func(opc).b_pp_f == char_eq_b_unchecked)
	    {
	      if (q_func2(opc).fp == opt_p_c) /* q_func2(opc).fp can be opt_p_c where q_func2_arg(opc).q_arg1(o1).p is the char */
		{
		  q_call(opc).fb = opt_b_pp_fc_char_eq;
		  q_arg1(opc).p = q_func2_arg(opc).q_arg1(o1).p;
		}
	      else q_call(opc).fb = opt_b_pp_ff_char_eq;
	    }
	  else
	    if (q_func2(opc).fp == opt_p_c)
	      {
		q_call(opc).fb = (q_call(opc).fb == opt_b_pp_ff) ? opt_b_pp_fc : opt_b_7pp_fc; /* can't use bpf_case here -- check_b_types can use the other form */
		q_arg1(opc).p = q_func2_arg(opc).q_arg1(o1).p;
	      }
	  return_true(sc, expr);
	}}
  return_false(sc, expr);
}

/* -------- b_pi -------- */

static bool opt_b_pi_fs(opt_info *o) {return(q_func4(o).b_pi_f(o->sc, q_p_func2_call(o), integer(slot_value(q_arg1(o).p))));}
static bool opt_b_pi_fs_num_eq(opt_info *o) {return(num_eq_b_pi(o->sc, q_p_func2_call(o), integer(slot_value(q_arg1(o).p))));}
static bool opt_b_pi_fc(opt_info *o) {return(q_func4(o).b_pi_f(o->sc, q_p_func2_call(o), q_arg1(o).i));}
static bool opt_b_pi_ff(opt_info *o) {s7_pointer p = q_p_func2_call(o); return(q_func4(o).b_pi_f(o->sc, p, q_i_func3_call(o)));}

static bool b_pi_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg2)
{
  const s7_b_pi_t bpif = s7_b_pi_function(s_func); /* perhaps add vector-ref/equal? */
  if (bpif)
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (cell_optimize(sc, cdr(expr)))
	{
	  opt_info *o1 = sc->opts[sc->pc];
	  q_func4(opc).b_pi_f = bpif;
	  q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	  if (is_symbol(arg2))
	    {
	      q_arg1(opc).p = s7_t_slot(sc, arg2); /* slot checked in opt_arg_type */
	      q_call(opc).fb = (bpif == num_eq_b_pi) ? opt_b_pi_fs_num_eq : opt_b_pi_fs;
	      return_true(sc, expr);
	    }
	  if (is_t_integer(arg2))
	    {
	      q_arg1(opc).i = integer(arg2);
	      q_call(opc).fb = opt_b_pi_fc;
	      return_true(sc, expr);
	    }
	  if (int_optimize(sc, cddr(expr)))
	    {
	      q_call(opc).fb = opt_b_pi_ff;
	      q_func3_arg(opc).o1 = o1;
	      q_func3(opc).fp = q_call(o1).fp;
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

/* -------- b_dd -------- */
static bool opt_b_dd_ss(opt_info *o) {return(q_func(o).b_dd_f(real(slot_value(q_arg1(o).p)), real(slot_value(q_arg2(o).p))));}
static bool opt_b_dd_ss_lt(opt_info *o) {return(real(slot_value(q_arg1(o).p)) < real(slot_value(q_arg2(o).p)));}
static bool opt_b_dd_ss_gt(opt_info *o) {return(real(slot_value(q_arg1(o).p)) > real(slot_value(q_arg2(o).p)));}

static bool opt_b_dd_sc(opt_info *o) {return(q_func(o).b_dd_f(real(slot_value(q_arg1(o).p)), q_arg2(o).x));}
bool opt_b_dd_sc_lt(opt_info *o) {return(real(slot_value(q_arg1(o).p)) < q_arg2(o).x);}
static bool opt_b_dd_sc_geq(opt_info *o) {return(real(slot_value(q_arg1(o).p)) >= q_arg2(o).x);}
static bool opt_b_dd_sc_eq(opt_info *o) {return(real(slot_value(q_arg1(o).p)) == q_arg2(o).x);}

static bool opt_b_dd_sf(opt_info *o) {return(q_func(o).b_dd_f(real(slot_value(q_arg1(o).p)), q_d_func2_call(o)));}
static bool opt_b_dd_fs(opt_info *o) {return(q_func(o).b_dd_f(q_d_func2_call(o), real(slot_value(q_arg2(o).p))));}
static bool opt_b_dd_fs_gt(opt_info *o) {return(q_d_func2_call(o) > real(slot_value(q_arg2(o).p)));}
static bool opt_b_dd_fc(opt_info *o) {return(q_func(o).b_dd_f(q_d_func2_call(o), q_arg2(o).x));}
static bool opt_b_dd_fc_gt(opt_info *o) {return(q_d_func2_call(o) > q_arg2(o).x);}

static bool opt_b_dd_ff(opt_info *o)
{
  s7_double x1 = q_d_func2_call(o);
  s7_double x2 = q_d_func3_call(o);
  return(q_func(o).b_dd_f(x1, x2));
}

static bool b_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2)
{
  const s7_b_dd_t bif = s7_b_dd_function(s_func);
  const int32_t cur_index = sc->pc;
  if (!bif) return_false(sc, expr);
  q_func(opc).b_dd_f = bif;
  if (is_symbol(arg1))
    {
      q_arg1(opc).p = s7_t_slot(sc, arg1);
      if (is_symbol(arg2))
	{
	  q_arg2(opc).p = s7_t_slot(sc, arg2);
	  q_call(opc).fb = (bif == lt_b_dd) ? opt_b_dd_ss_lt : ((bif == gt_b_dd) ? opt_b_dd_ss_gt : opt_b_dd_ss);
	  return_true(sc, expr);
	}
      if (is_t_real(arg2))
	{
	  q_arg2(opc).x = s7_number_to_real(sc, arg2);
	  q_call(opc).fb = (bif == lt_b_dd) ? opt_b_dd_sc_lt : ((bif == geq_b_dd) ? opt_b_dd_sc_geq : ((bif == num_eq_b_dd) ? opt_b_dd_sc_eq : opt_b_dd_sc));
	  return_true(sc, expr);
	}
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
	  q_call(opc).fb = opt_b_dd_sf;
	  return_true(sc, expr);
	}}
  sc->pc = cur_index;
  q_func2_arg(opc).o1 = sc->opts[sc->pc];
  if (float_optimize(sc, cdr(expr)))
    {
      q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
      if (is_symbol(arg2))
	{
	  q_arg2(opc).p = s7_t_slot(sc, arg2);
	  q_call(opc).fb = (bif == gt_b_dd) ? opt_b_dd_fs_gt : opt_b_dd_fs;
	  return_true(sc, expr);
	}
      if (is_small_real(arg2))
	{
	  q_arg2(opc).x = s7_number_to_real(sc, arg2);
	  q_call(opc).fb = (bif == gt_b_dd) ? opt_b_dd_fc_gt : opt_b_dd_fc;
	  return_true(sc, expr);
	}
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (float_optimize(sc, cddr(expr)))
	{
	  q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
	  q_call(opc).fb = opt_b_dd_ff;
	  return_true(sc, expr);
	}}
  sc->pc = cur_index;
  return_false(sc, expr);
}

/* -------- b_ii -------- */
static bool opt_b_ii_ss(opt_info *o)      {return(q_func(o).b_ii_f(integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}
static bool opt_b_ii_ss_lt(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) < integer(slot_value(q_arg2(o).p)));}
static bool opt_b_ii_ss_gt(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) > integer(slot_value(q_arg2(o).p)));}
static bool opt_b_ii_ss_leq(opt_info *o)  {return(integer(slot_value(q_arg1(o).p)) <= integer(slot_value(q_arg2(o).p)));}
static bool opt_b_ii_ss_geq(opt_info *o)  {return(integer(slot_value(q_arg1(o).p)) >= integer(slot_value(q_arg2(o).p)));}
static bool opt_b_ii_ss_eq(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) == integer(slot_value(q_arg2(o).p)));}
static bool opt_b_ii_sc(opt_info *o)      {return(q_func(o).b_ii_f(integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}
bool opt_b_ii_sc_lt(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) < q_arg2(o).i);}
static bool opt_b_ii_sc_leq(opt_info *o)  {return(integer(slot_value(q_arg1(o).p)) <= q_arg2(o).i);}
static bool opt_b_ii_sc_gt(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) > q_arg2(o).i);}
static bool opt_b_ii_sc_geq(opt_info *o)  {return(integer(slot_value(q_arg1(o).p)) >= q_arg2(o).i);}
static bool opt_b_ii_sc_eq(opt_info *o)   {return(integer(slot_value(q_arg1(o).p)) == q_arg2(o).i);}
static bool opt_b_ii_sc_lt_2(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) < 2);}
static bool opt_b_ii_sc_lt_1(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) < 1);}
bool opt_b_ii_sc_lt_0(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) < 0);}
static bool opt_b_ii_sc_leq_0(opt_info *o){return(integer(slot_value(q_arg1(o).p)) <= 0);}
static bool opt_b_ii_sc_gt_0(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) > 0);}
static bool opt_b_ii_sc_geq_0(opt_info *o){return(integer(slot_value(q_arg1(o).p)) >= 0);}
static bool opt_b_ii_sc_eq_0(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) == 0);}
static bool opt_b_ii_sc_eq_1(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) == 1);}

static bool opt_b_7ii_ss(opt_info *o)    {return(q_func(o).b_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}
static bool opt_b_7ii_sc(opt_info *o)    {return(q_func(o).b_7ii_f(o->sc, integer(slot_value(q_arg1(o).p)), q_arg2(o).i));}
static bool opt_b_7ii_sc_bit(opt_info *o) {return((integer(slot_value(q_arg1(o).p)) & ((s7_int)(1LL << q_arg2(o).i))) != 0);}

static bool opt_b_ii_ff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  return(q_func(o).b_ii_f(i1, i2));
}

static bool opt_b_ii_fs(opt_info *o) {return(q_func(o).b_ii_f(q_i_func2_call(o), integer(slot_value(q_arg2(o).p))));}
static bool opt_b_ii_sf(opt_info *o) {return(q_func(o).b_ii_f(integer(slot_value(q_arg1(o).p)), q_i_func2_call(o)));}
static bool opt_b_ii_sf_eq(opt_info *o) {return(integer(slot_value(q_arg1(o).p)) == q_i_func2_call(o));}
static bool opt_b_ii_fc(opt_info *o) {return(q_func(o).b_ii_f(q_i_func2_call(o), q_arg2(o).i));}
static bool opt_b_ii_fc_eq(opt_info *o) {return(q_i_func2_call(o) == q_arg2(o).i);}

static bool b_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2)
{
  const s7_b_ii_t bif = s7_b_ii_function(s_func);
  s7_b_7ii_t b7if = NULL;
  if (!bif)
    {
      b7if = s7_b_7ii_function(s_func);
      if (!b7if) return_false(sc, expr);
    }
  if (bif) q_func(opc).b_ii_f = bif; else q_func(opc).b_7ii_f = b7if;
  if (is_symbol(arg1))
    {
      q_arg1(opc).p = s7_t_slot(sc, arg1);
      if (is_symbol(arg2))
	{
	  q_arg2(opc).p = s7_t_slot(sc, arg2);
	  q_call(opc).fb = (bif == lt_b_ii) ? opt_b_ii_ss_lt :
	    ((bif == leq_b_ii) ? opt_b_ii_ss_leq :
	     ((bif == gt_b_ii) ? opt_b_ii_ss_gt :
	      ((bif == geq_b_ii) ? opt_b_ii_ss_geq :
	       ((bif == num_eq_b_ii) ? opt_b_ii_ss_eq :
		((bif) ? opt_b_ii_ss : opt_b_7ii_ss)))));
	  return_true(sc, expr);
	}
      if (is_t_integer(arg2))
	{
	  const s7_int i2 = integer(arg2);
	  q_arg2(opc).i = i2;
	  q_call(opc).fb = (bif == num_eq_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_eq_0 : ((i2 == 1) ? opt_b_ii_sc_eq_1 : opt_b_ii_sc_eq)) :
	    ((bif == lt_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_lt_0 : ((i2 == 1) ? opt_b_ii_sc_lt_1 : ((i2 == 2) ? opt_b_ii_sc_lt_2 : opt_b_ii_sc_lt))) :
	     ((bif == gt_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_gt_0 : opt_b_ii_sc_gt) :
	      ((bif == leq_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_leq_0 : opt_b_ii_sc_leq) :
	       ((bif == geq_b_ii) ? ((i2 == 0) ? opt_b_ii_sc_geq_0 : opt_b_ii_sc_geq) :
		(((b7if == logbit_b_7ii) && (i2 >= 0) && (i2 < S7_INT_BITS)) ? opt_b_7ii_sc_bit :
		 ((bif) ? opt_b_ii_sc : opt_b_7ii_sc))))));
	  return_true(sc, expr);
	}
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if ((bif) && (int_optimize(sc, cddr(expr))))
	{
	  q_call(opc).fb = (bif == num_eq_b_ii) ? opt_b_ii_sf_eq : opt_b_ii_sf;
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  return_true(sc, expr);
	}
      return_false(sc, expr);
    }
  if (!bif) return_false(sc, expr);

  if (is_symbol(arg2))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (!int_optimize(sc, cdr(expr)))
	return_false(sc, expr);
      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
      q_arg2(opc).p = s7_t_slot(sc, arg2);
      q_call(opc).fb = opt_b_ii_fs;
      return_true(sc, expr);
    }
  q_func2_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, cdr(expr)))
    {
      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
      if (is_t_integer(arg2))
	{
	  q_arg2(opc).i = integer(arg2);
	  q_call(opc).fb = (bif == num_eq_b_ii) ? opt_b_ii_fc_eq : opt_b_ii_fc;
	  return_true(sc, expr);
	}
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
	  q_call(opc).fb = opt_b_ii_ff;
	  return_true(sc, expr);
	}}
  return_false(sc, expr);
}

/* -------- b_or|and -------- */
static bool opt_and_bb(opt_info *o) {return((q_func(o).fb(q_arg1(o).o1)) && (q_b_func2_call(o)));}

#define q_bool_call(o, i) o->v[i + 3]

static bool opt_and_any_b(opt_info *o)
{
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_bool_call(o, i).o1;
      if (!q_call(o1).fb(o1))
	return(false);
    }
  return(true);
}

static bool opt_or_bb(opt_info *o) {return((q_func(o).fb(q_arg1(o).o1)) || (q_b_func2_call(o)));}

static bool opt_or_any_b(opt_info *o)
{
  for (s7_int i = 0; i < q_arg1(o).i; i++)
    {
      opt_info *o1 = q_bool_call(o, i).o1;
      if (q_call(o1).fb(o1))
	return(true);
    }
  return(false);
}

static bool opt_b_or_and(s7_scheme *sc, s7_pointer expr, int32_t len, int32_t is_and)
{
  opt_info *opc = alloc_opt_info(sc);
  s7_pointer p = cdr(expr);
  if (len == 3)
    {
      opt_info *o1 = sc->opts[sc->pc];
      if (bool_optimize_nw(sc, cdr(expr)))
	{
	  opt_info *o2 = sc->opts[sc->pc];
	  if (bool_optimize_nw(sc, cddr(expr)))
	    {
	      q_func2_arg(opc).o1 = o2;
	      q_func2(opc).fb = q_call(o2).fb;
	      q_call(opc).fb = (is_and) ? opt_and_bb : opt_or_bb;
	      q_arg1(opc).o1 = o1;
	      q_func(opc).fb = q_call(o1).fb;
	      return_true(sc, expr);
	    }}
      return_false(sc, expr);
    }
  q_arg1(opc).i = (len - 1);
  for (int32_t i = 0; (is_pair(p)) && (i < 12); i++, p = cdr(p))
    {
      q_bool_call(opc, i).o1 = sc->opts[sc->pc];
      if (!bool_optimize_nw(sc, p))
	break;
    }
  if (!is_null(p))
    return_false(sc, expr);
  q_call(opc).fb = (is_and) ? opt_and_any_b : opt_or_any_b;
  return_true(sc, expr);
}

static bool opt_b_and(s7_scheme *sc, s7_pointer expr, int32_t len) {return(opt_b_or_and(sc, expr, len, true));}
static bool opt_b_or(s7_scheme *sc, s7_pointer expr, int32_t len)  {return(opt_b_or_and(sc, expr, len, false));}

/* ---------------------------------------- cell opts ---------------------------------------- */

static s7_pointer opt_p_c(opt_info *o) {return(q_arg1(o).p);}
static s7_pointer opt_p_s(opt_info *o) {return(slot_value(q_arg1(o).p));}

static bool opt_cell_not_pair(s7_scheme *sc, s7_pointer expr)
{
  s7_pointer slot;
  opt_info *opc;
  if (!is_symbol(expr))
    {
      opc = alloc_opt_info(sc);
      q_arg1(opc).p = expr;
      q_call(opc).fp = opt_p_c;
      return_true(sc, expr);
    }
  slot = opt_simple_symbol(sc, expr);
  if (!slot)
    return_false(sc, expr);
  opc = alloc_opt_info(sc);
  q_arg1(opc).p = slot;
  q_call(opc).fp = opt_p_s;
  return_true(sc, expr);
}

/* -------- p -------- */
#define is_opt_safe(P) ((optimize_op(P) >= OP_SAFE_C_S) && (!is_unknown_op(optimize_op(P))))

#define cf_call(Sc, expr, S_func, Num) \
   (((is_optimized(expr)) && (is_opt_safe(expr))) ? fn_proc(expr) : c_function_call(c_function_chooser(S_func)(Sc, S_func, Num, expr))) /* was ops=false 19-Mar-24 */

static s7_pointer opt_p_f(opt_info *o)  {return(q_func(o).p_f(o->sc));}
static s7_pointer opt_p_call(opt_info *o) {return(q_func(o).call(o->sc, o->sc->nil));}

static bool p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_p_t func = s7_p_function(s_func);
  if (func)
    {
      q_func(opc).p_f = func;
      q_call(opc).fp = opt_p_f;
      return_true(sc, expr);
    }
  if ((is_safe_procedure(s_func)) &&
      (c_function_min_args(s_func) == 0))
    {
      q_func(opc).call = cf_call(sc, expr, s_func, 0);
      q_call(opc).fp = opt_p_call;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

/* -------- p_p -------- */
static s7_pointer opt_p_p_c(opt_info *o)     {return(q_func1(o).p_p_f(o->sc, q_arg1(o).p));}
static s7_pointer opt_p_i_c(opt_info *o)     {return(make_integer(o->sc, q_func(o).i_i_f(q_arg1(o).i)));}
static s7_pointer opt_p_7i_c(opt_info *o)    {return(make_integer(o->sc, q_func(o).i_7i_f(o->sc, q_arg1(o).i)));}
static s7_pointer opt_p_d_c(opt_info *o)     {return(make_real(o->sc, q_func(o).d_d_f(q_arg1(o).x)));}
static s7_pointer opt_p_7d_c(opt_info *o)    {return(make_real(o->sc, q_func(o).d_7d_f(o->sc, q_arg1(o).x)));}
static s7_pointer opt_p_p_s(opt_info *o)     {return(q_func1(o).p_p_f(o->sc, slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_p_s_abs(opt_info *o) {return(abs_p_p(o->sc, slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_p_s_random(opt_info *o) {return(random_p_p(o->sc, slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_p_s_random_wrapped(opt_info *o) {return(random_p_p_wrapped(o->sc, slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_p_s_cdr(opt_info *o) {s7_pointer p = slot_value(q_arg1(o).p); return((is_pair(p)) ? cdr(p) : cdr_p_p(o->sc, p));}
static s7_pointer opt_p_p_f(opt_info *o)     {return(q_func1(o).p_p_f(o->sc, q_p_func2_call(o)));}
static s7_pointer opt_p_p_f1(opt_info *o)    {return(q_func1(o).p_p_f(o->sc, q_func(o).p_p_f(o->sc, slot_value(q_arg1(o).p))));}
static s7_pointer opt_p_p_f_exp(opt_info *o) {return(exp_p_p(o->sc, q_p_func2_call(o)));}
static s7_pointer opt_p_7d_c_random(opt_info *o) {return(make_real(o->sc, random_d_7d(o->sc, q_arg1(o).x)));}
static s7_pointer opt_p_p_s_iterate(opt_info *o) {return(iterate_p_p(o->sc, slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_p_f_iterate(opt_info *o) {return(iterate_p_p(o->sc, q_p_func2_call(o)));}
static s7_pointer opt_p_z_f_magnitude(opt_info *o) {return(magnitude_p_z(o->sc, q_p_func2_call(o)));}
static s7_pointer opt_p_p_f_string_to_number(opt_info *o) {return(string_to_number_p_p(o->sc, q_p_func2_call(o)));}
static s7_pointer opt_p_p_s_iterate_unchecked(opt_info *o) {s7_pointer iter = slot_value(q_arg1(o).p); return(iterator_next(iter)(o->sc, iter));}
/* string_iterate built-in here if iterator_sequence is a string is about 12% faster, but currently we can have an unchecked iterator
 *   that changes sequence type (via (set! L1 L2) where L1 and L2 are both iterators)
 */

static s7_pointer opt_p_pi_ss(opt_info *o);
static s7_pointer opt_p_pi_sf(opt_info *o);
static s7_pointer opt_p_pi_ss_vref_direct(opt_info *o);
static s7_pointer opt_p_pi_ss_fvref_direct(opt_info *o);
static s7_pointer opt_p_pi_ss_ivref_direct(opt_info *o);
static s7_pointer opt_p_pi_ss_fvref_direct_wrapped(opt_info *o);
static s7_pointer opt_p_pi_ss_ivref_direct_wrapped(opt_info *o);

static s7_pointer opt_p_p_fvref(opt_info *o) {return(q_func1(o).p_p_f(o->sc, opt_p_pi_ss_fvref_direct_wrapped(q_func2_arg(o).o1)));} /* unwrap to fvref is not faster */
static s7_pointer opt_p_p_ivref(opt_info *o) {return(q_func1(o).p_p_f(o->sc, opt_p_pi_ss_ivref_direct_wrapped(q_func2_arg(o).o1)));} /* unwrap to ivref is not faster */
static s7_pointer opt_p_p_vref(opt_info *o) {return(q_func1(o).p_p_f(o->sc, opt_p_pi_ss_vref_direct(q_func2_arg(o).o1)));}

static bool p_p_f_combinable(s7_scheme *sc, opt_info *opc)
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

static s7_pointer opt_p_call_f(opt_info *o) {return(q_func(o).call(o->sc, set_plist_1(o->sc, q_p_func1_call(o))));}
static s7_pointer opt_p_call_s(opt_info *o) {return(q_func(o).call(o->sc, set_plist_1(o->sc, slot_value(q_arg1(o).p))));}
static s7_pointer opt_p_call_c(opt_info *o) {return(q_func(o).call(o->sc, set_plist_1(o->sc, q_arg1(o).p)));}

static bool p_p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_p_p_t ppf;
  const int32_t start = sc->pc;
  const s7_pointer arg1 = cadr(expr);
  if (is_t_integer(arg1))
    {
      const s7_i_i_t iif = s7_i_i_function(s_func);
      s7_i_7i_t i7if;
      q_arg1(opc).i = integer(arg1);
      if (iif)
	{
	  q_func(opc).i_i_f = iif;
	  q_call(opc).fp = opt_p_i_c;
	  return_true(sc, expr);
	}
      i7if = s7_i_7i_function(s_func);
      if (i7if)
	{
	  q_func(opc).i_7i_f = i7if;
	  q_call(opc).fp = opt_p_7i_c;
	  return_true(sc, expr);
	}}
  if (is_t_real(arg1))
    {
      const s7_d_d_t ddf = s7_d_d_function(s_func);
      s7_d_7d_t d7df;
      q_arg1(opc).x = real(arg1);
      if (ddf)
	{
	  q_func(opc).d_d_f = ddf;
	  q_call(opc).fp = opt_p_d_c;
	  return_true(sc, expr);
	}
      d7df = s7_d_7d_function(s_func);
      if (d7df)
	{
	  q_func(opc).d_7d_f = d7df;
	  q_call(opc).fp = (d7df == random_d_7d) ? opt_p_7d_c_random : opt_p_7d_c;
	  return_true(sc, expr);
	}}
  ppf = s7_p_p_function(s_func);
  if (ppf)
    {
      opt_info *o1;
      q_func1(opc).p_p_f = ppf; /* TODO: func! */
      if ((ppf == symbol_to_string_p_p) &&
	  (is_optimized(expr)) &&
	  (fn_proc(expr) == g_symbol_to_string_uncopied))
	q_func1(opc).p_p_f = symbol_to_string_uncopied_p;

      if (is_symbol(arg1))
	{
	  q_arg1(opc).p = opt_simple_symbol(sc, arg1);
	  if (!q_arg1(opc).p)
	    return_false(sc, expr);
	  q_call(opc).fp = (ppf == abs_p_p) ? opt_p_p_s_abs : ((ppf == cdr_p_p) ? opt_p_p_s_cdr :
			   ((ppf == iterate_p_p) ? ((is_iterator(slot_value(q_arg1(opc).p))) ? opt_p_p_s_iterate_unchecked : opt_p_p_s_iterate) :
			    ((ppf == random_p_p) ? opt_p_p_s_random : opt_p_p_s)));
	  return_true(sc, expr);
	}
      if (!is_pair(arg1))
	{
	  if (q_func1(opc).p_p_f == s7_length)
	    {
	      q_arg1(opc).p = s7_length(sc, arg1);
	      q_call(opc).fp = opt_p_c;
	    }
	  else
	    {
	      q_arg1(opc).p = arg1;
	      q_call(opc).fp = opt_p_p_c; /* see p_pip_ssf_combinable */
	    }
	  return_true(sc, expr);
	}
      o1 = sc->opts[sc->pc];
      if (cell_optimize(sc, cdr(expr)))
	{
	  if (!p_p_f_combinable(sc, opc))
	    {
	      s7_pointer (*fp)(opt_info *o);
	      if ((ppf == magnitude_p_p) &&
		  ((q_call(o1).fp == opt_p_pi_ss) || (q_call(o1).fp == opt_p_pi_sf)) &&
		  (q_func(o1).p_pi_f == complex_vector_ref_p_pi))
		{
		  q_func(o1).p_pi_f = complex_vector_ref_p_pi_wrapped;
		  q_call(opc).fp = opt_p_z_f_magnitude;
		}
	      else
		q_call(opc).fp = (ppf == exp_p_p) ? opt_p_p_f_exp : ((ppf == iterate_p_p) ? opt_p_p_f_iterate :
			        ((ppf == string_to_number_p_p) ? opt_p_p_f_string_to_number : opt_p_p_f));
	      q_func2_arg(opc).o1 = o1;
	      fp = q_call(o1).fp;
	      q_func2(opc).fp = fp;
	      if (fp == opt_p_pi_ss_fvref_direct) q_call(opc).fp = opt_p_p_fvref;
	      else if (fp == opt_p_pi_ss_vref_direct) q_call(opc).fp = opt_p_p_vref;
	      else if (fp == opt_p_pi_ss_ivref_direct) q_call(opc).fp = opt_p_p_ivref;
	    }
	  return_true(sc, expr);
	}}

  sc->pc = start;
  if ((is_safe_procedure(s_func)) && (c_function_is_aritable(s_func, 1)))
    {
      q_func(opc).call = cf_call(sc, expr, s_func, 1);
      if (is_symbol(arg1))
	{
	  const s7_pointer slot = opt_simple_symbol(sc, arg1);
	  if (slot)
	    {
	      q_arg1(opc).p = slot;
	      q_call(opc).fp = opt_p_call_s;
	      return_true(sc, expr);
	    }}
      else
	{
	  opt_info *o1;
	  if (!is_pair(arg1))
	    {
	      q_arg1(opc).p = arg1;
	      q_call(opc).fp = opt_p_call_c;
	      return_true(sc, expr);
	    }
	  o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cdr(expr)))
	    {
	      q_call(opc).fp = opt_p_call_f;
	      q_func1_arg(opc).o1 = o1;
	      q_func1(opc).fp = q_call(o1).fp;
	      if (q_func1(opc).fp == opt_p_pi_ss_fvref_direct) q_func1(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
	      else if (q_func1(opc).fp == opt_p_pi_ss_ivref_direct) q_func1(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

/* -------- p_i -------- */
static s7_pointer opt_p_i_s(opt_info *o) {return(q_func(o).p_i_f(o->sc, integer(slot_value(q_arg1(o).p))));} /* number_to_string_p_i expanded here doesn't gain much */
static s7_pointer opt_p_i_f(opt_info *o) {return(q_func(o).p_i_f(o->sc, q_i_func1_call(o)));}
static s7_pointer opt_p_i_f_intc(opt_info *o) {return(integer_to_char_p_i(o->sc, q_i_func1_call(o)));}

static bool p_i_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  s7_pointer slot;
  const s7_p_i_t ifunc = s7_p_i_function(s_func);
  if (!ifunc) return_false(sc, expr);
  q_func(opc).p_i_f = ifunc;
  slot = opt_integer_symbol(sc, cadr(expr));
  if (slot)
    {
      q_arg1(opc).p = slot;
      q_call(opc).fp = opt_p_i_s;
      return_true(sc, expr);
    }
  if (int_optimize(sc, cdr(expr)))
    {
      q_call(opc).fp = (ifunc == integer_to_char_p_i) ? opt_p_i_f_intc : opt_p_i_f;
      q_func1_arg(opc).o1 = sc->opts[pstart];
      q_func1(opc).fi = q_call(sc->opts[pstart]).fi;
      return_true(sc, expr);
    }
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_ii -------- */
static s7_pointer opt_p_ii_ss(opt_info *o) {return(q_func(o).p_ii_f(o->sc, integer(slot_value(q_arg1(o).p)), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_ii_fs(opt_info *o) {return(q_func(o).p_ii_f(o->sc, q_i_func1_call(o), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_ii_ff_divide(opt_info *o)
{
  return(make_ratio_with_div_check(o->sc, o->sc->divide_symbol, q_i_func1_call(o), q_i_func2_call(o)));
}

static s7_pointer opt_p_ii_ff(opt_info *o)
{
  s7_int i1 = q_i_func1_call(o);
  return(q_func(o).p_ii_f(o->sc, i1, q_i_func2_call(o)));
}

static bool p_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  s7_pointer arg2_slot;
  const s7_p_ii_t ifunc = s7_p_ii_function(s_func);
  if (!ifunc) return_false(sc, expr);
  arg2_slot = opt_integer_symbol(sc, caddr(expr));
  if (arg2_slot)
    {
      const s7_pointer arg1_slot = opt_integer_symbol(sc, cadr(expr));
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  q_arg2(opc).p = arg2_slot;
	  q_func(opc).p_ii_f = ifunc;
	  q_call(opc).fp = opt_p_ii_ss;
	  return_true(sc, expr);
	}
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	  q_arg2(opc).p = arg2_slot;
	  q_func(opc).p_ii_f = ifunc;
	  q_call(opc).fp = opt_p_ii_fs;
	  return_true(sc, expr);
	}
      sc->pc = pstart;
      return_false(sc, expr);
    }
  q_func1_arg(opc).o1 = sc->opts[sc->pc];
  if (int_optimize(sc, cdr(expr)))
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
	  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	  q_func(opc).p_ii_f = ifunc;
	  q_call(opc).fp = (ifunc == divide_p_ii) ? opt_p_ii_ff_divide : opt_p_ii_ff;
	  return_true(sc, expr);
	}}
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_d -------- */
static s7_pointer opt_p_d_s(opt_info *o) {return(q_func(o).p_d_f(o->sc, real_to_double(o->sc, slot_value(q_arg2(o).p), __func__)));}
static s7_pointer opt_p_d_f(opt_info *o) {return(q_func(o).p_d_f(o->sc, q_d_func1_call(o)));}

static bool p_d_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  s7_pointer arg1_slot;
  opt_info *o1;
  const s7_p_d_t ifunc = s7_p_d_function(s_func);
  if (!ifunc) return_false(sc, expr);
  arg1_slot = opt_float_symbol(sc, cadr(expr));
  if (arg1_slot)
    {
      q_arg2(opc).p = arg1_slot;
      q_func(opc).p_d_f = ifunc;
      q_call(opc).fp = opt_p_d_s;
      return_true(sc, expr);
    }
  if ((is_number(cadr(expr))) && (!is_t_real(cadr(expr))))
    return_false(sc, expr);
  o1 = sc->opts[sc->pc];
  if (float_optimize(sc, cdr(expr)))
    {
      q_func(opc).p_d_f = ifunc;
      q_call(opc).fp = opt_p_d_f;
      q_func1_arg(opc).o1 = o1;
      q_func1(opc).fd = q_call(o1).fd;
      return_true(sc, expr);
    }
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_dd -------- */
static s7_pointer opt_p_dd_sc(opt_info *o) {return(q_func(o).p_dd_f(o->sc, real_to_double(o->sc, slot_value(q_arg1(o).p), __func__), q_arg2(o).x));}
static s7_pointer opt_p_dd_cs(opt_info *o) {return(q_func(o).p_dd_f(o->sc, q_arg1(o).x, real_to_double(o->sc, slot_value(q_arg2(o).p), __func__)));}
static s7_pointer opt_p_dd_cc(opt_info *o) {return(q_func(o).p_dd_f(o->sc, q_arg1(o).x, q_arg2(o).x));}

static bool p_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
  const s7_p_dd_t ifunc = s7_p_dd_function(s_func);
  if (!ifunc) return_false(sc, expr);
  q_func(opc).p_dd_f = ifunc;
  if (is_t_real(arg2))
    {
      s7_pointer arg1_slot;
      q_arg2(opc).x = real(arg2);
      if (is_t_real(arg1))
	{
	  q_arg1(opc).x = real(arg1);
	  q_call(opc).fp = opt_p_dd_cc;
	  return_true(sc, expr);
	}
      arg1_slot = opt_real_symbol(sc, arg1);
      if (arg1_slot)
	{
	  q_arg1(opc).p = arg1_slot;
	  q_call(opc).fp = opt_p_dd_sc;
	  return_true(sc, expr);
	}}
  if (is_t_real(arg1))
    {
      s7_pointer arg2_slot;
      arg2_slot = opt_real_symbol(sc, arg2);
      if (arg2_slot)
	{
	  q_arg1(opc).x = real(arg1);
	  q_arg2(opc).p = arg2_slot;
	  q_call(opc).fp = opt_p_dd_cs;
	  return_true(sc, expr);
	}}
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_pi -------- */
static s7_pointer opt_p_pi_ss(opt_info *o) {return(q_func(o).p_pi_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_sref(opt_info *o) {return(string_ref_p_pi_unchecked(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_sref_direct(opt_info *o) {return(string_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_vref(opt_info *o) {return(t_vector_ref_p_pi_unchecked(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_vref_direct(opt_info *o) {return(t_vector_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_fvref_direct(opt_info *o) {return(float_vector_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_cvref_direct(opt_info *o) {return(complex_vector_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_ivref_direct(opt_info *o) {return(int_vector_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_fvref_direct_wrapped(opt_info *o) {return(float_vector_ref_p_pi_direct_wrapped(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_ivref_direct_wrapped(opt_info *o) {return(int_vector_ref_p_pi_direct_wrapped(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_ss_pref(opt_info *o) {return(list_ref_p_pi_unchecked(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p))));}
static s7_pointer opt_p_pi_sc(opt_info *o) {return(q_func(o).p_pi_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i));}
static s7_pointer opt_p_pi_sc_pref(opt_info *o) {return(list_ref_p_pi_unchecked(o->sc, slot_value(q_arg1(o).p), q_arg2(o).i));}
static s7_pointer opt_p_pi_sf(opt_info *o) {return(q_func(o).p_pi_f(o->sc, slot_value(q_arg1(o).p), q_i_func1_call(o)));}
static s7_pointer opt_p_pi_sf_sref(opt_info *o) {return(string_ref_p_pi_unchecked(o->sc, slot_value(q_arg1(o).p), q_i_func1_call(o)));}
static s7_pointer opt_p_pi_sf_sref_direct(opt_info *o) {return(string_ref_p_pi_direct(o->sc, slot_value(q_arg1(o).p), q_i_func1_call(o)));}
static s7_pointer opt_p_pi_fc(opt_info *o) {return(q_func(o).p_pi_f(o->sc, q_p_func1_call(o), q_arg2(o).i));}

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

static void check_unchecked(s7_scheme *sc, s7_pointer obj, s7_pointer slot, opt_info *opc, s7_pointer expr)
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

static void fixup_p_pi_ss(opt_info *opc)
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

static bool p_pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, s7_pointer sig, s7_pointer expr)
{
  s7_pointer obj = NULL, arg1_slot, arg2_slot, checker = NULL;
  opt_info *o1;
  const s7_p_pi_t func = s7_p_pi_function(s_func);
  if (!func) return_false(sc, expr);

  /* here we know cadr is a symbol */
  arg1_slot = opt_simple_symbol(sc, cadr(expr));
  if (!arg1_slot)
    return_false(sc, expr);
  if ((is_any_vector(slot_value(arg1_slot))) &&
      (vector_rank(slot_value(arg1_slot)) > 1))
    return_false(sc, expr);

  q_func(opc).p_pi_f = func;
  q_arg1(opc).p = arg1_slot;

  if (is_symbol(cadr(sig)))
    checker = cadr(sig);

  obj = slot_value(q_arg1(opc).p);
  if ((s7_p_pi_unchecked_function(s_func)) &&
      (checker))
    {
      if ((is_string(obj)) ||
	  (is_pair(obj)) ||
	  (is_any_vector(obj)))
	{
	  if (((is_string(obj)) && (checker == sc->is_string_symbol)) ||
	      ((is_any_vector(obj)) && (checker == sc->is_vector_symbol)) ||
	      ((is_pair(obj)) && (checker == sc->is_pair_symbol)) ||
	      ((is_byte_vector(obj)) && (checker == sc->is_byte_vector_symbol)))
	    q_func(opc).p_pi_f = (is_t_vector(obj)) ? t_vector_ref_p_pi_unchecked : s7_p_pi_unchecked_function(s_func);
	}}
  arg2_slot = opt_integer_symbol(sc, caddr(expr));
  if (arg2_slot)
    {
      q_arg2(opc).p = arg2_slot;
      if ((obj) && /* this depends above on s7_p_pi_unchecked_function, but none of the typed vectors have one?? */
	  (has_loop_end(arg2_slot)))
	check_unchecked(sc, obj, arg2_slot, opc, expr);
      fixup_p_pi_ss(opc);
      return_true(sc, expr);
    }
  if (is_t_integer(caddr(expr)))
    {
      q_arg2(opc).i = integer(caddr(expr));
      q_call(opc).fp = (q_func(opc).p_pi_f == list_ref_p_pi_unchecked) ? opt_p_pi_sc_pref : opt_p_pi_sc;
      return_true(sc, expr);
    }
  o1 = sc->opts[sc->pc];
  if (int_optimize(sc, cddr(expr)))
    {
      q_call(opc).fp = (q_func(opc).p_pi_f == string_ref_p_pi_unchecked) ? opt_p_pi_sf_sref :
	              ((q_func(opc).p_pi_f == string_ref_p_pi_direct) ? opt_p_pi_sf_sref_direct : opt_p_pi_sf);
      q_func1_arg(opc).o1 = o1;
      q_func1(opc).fi = q_call(o1).fi;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

static s7_pointer opt_p_pi_fco(opt_info *o) {return(q_func(o).p_pi_f(o->sc, q_func1(o).p_p_f(o->sc, slot_value(q_arg1(o).p)), q_arg2(o).i));}

static bool p_pi_fc_combinable(s7_scheme *sc, opt_info *opc)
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
static s7_pointer opt_p_pp_ss(opt_info *o) {return(q_func(o).p_pp_f(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_pp_sc(opt_info *o) {return(q_func(o).p_pp_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).p));}
static s7_pointer opt_p_pp_slot_ref(opt_info *o) {return(slot_value(q_arg1(o).p));} /* not in s7test timp (set! sum (+ sum (* i (L2 'a)))) */
static s7_pointer opt_p_pp_cs(opt_info *o) {return(q_func(o).p_pp_f(o->sc, q_arg1(o).p, slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_pp_sf(opt_info *o) {return(q_func(o).p_pp_f(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_fs(opt_info *o) {return(q_func(o).p_pp_f(o->sc, q_p_func1_call(o), slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_pp_fc(opt_info *o) {return(q_func(o).p_pp_f(o->sc, q_p_func1_call(o), q_arg2(o).p));}
static s7_pointer opt_p_pp_cc(opt_info *o) {return(q_func(o).p_pp_f(o->sc, q_arg1(o).p, q_arg2(o).p));}
static s7_pointer opt_p_pp_cc_make_list(opt_info *o) {return(make_list(o->sc, q_arg1(o).i, q_arg2(o).p));}
static s7_pointer opt_set_car_pp_ss(opt_info *o) {return(inline_set_car(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_pp_ss_href(opt_info *o) {return(s7_hash_table_ref(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_pp_sf_add(opt_info *o) {return(add_p_pp(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_sf_sub(opt_info *o) {return(subtract_p_pp(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_sf_mul(opt_info *o) {return(multiply_p_pp(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_sf_set_car(opt_info *o) {return(inline_set_car(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_sf_set_cdr(opt_info *o) {return(inline_set_cdr(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_sf_href(opt_info *o) {return(s7_hash_table_ref(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_pp_fs_vref(opt_info *o) {return(s7i_vector_ref_p_pp(o->sc, q_p_func1_call(o), slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_pp_fs_cons(opt_info *o) {return(cons(o->sc, q_p_func1_call(o), slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_pp_fs_add(opt_info *o) {return(add_p_pp(o->sc, q_p_func1_call(o), slot_value(q_arg1(o).p)));}
static s7_pointer opt_p_pp_fs_sub(opt_info *o) {return(subtract_p_pp(o->sc, q_p_func1_call(o), slot_value(q_arg1(o).p)));}

static s7_pointer opt_p_pp_ss_lref(opt_info *o)
{
  s7_pointer sym = slot_value(q_arg2(o).p);
  if (is_symbol(sym))
    return(let_ref_p_pp(o->sc, slot_value(q_arg1(o).p), (is_keyword(sym)) ? keyword_symbol(sym) : sym));
  return(let_ref(o->sc, slot_value(q_arg1(o).p), sym));
}

static s7_pointer opt_p_pp_sf_lref(opt_info *o)
{
  s7_pointer sym = q_p_func1_call(o);
  if (is_symbol(sym))
    return(let_ref_p_pp(o->sc, slot_value(q_arg1(o).p), (is_keyword(sym)) ? keyword_symbol(sym) : sym));
  return(let_ref(o->sc, slot_value(q_arg1(o).p), sym));
}

static s7_pointer opt_p_pp_ff(opt_info *o)
{
  s7_scheme *sc = o->sc;
  s7_pointer result;
  gc_protect_2_via_stack_no_let(sc, q_p_func2_call(o), q_p_func3_call(o)); /* we do need to protect both */
  result = q_func(o).p_pp_f(sc, gc_protected1(sc), gc_protected2(sc));
  unstack_gc_protect(sc);
  return(result);
}

static s7_pointer opt_p_pp_ff_add_mul_mul_1(opt_info *o, bool add_case) /* (+|- (* x1 x2) (* x3 x4)) */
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

static s7_pointer opt_p_pp_ff_add_mul_mul(opt_info *o) {return(opt_p_pp_ff_add_mul_mul_1(o, true));}
static s7_pointer opt_p_pp_ff_sub_mul_mul(opt_info *o) {return(opt_p_pp_ff_add_mul_mul_1(o, false));}

static void check_opc_vector_wraps(opt_info *opc)
{
  if (q_func3(opc).fp == opt_p_pi_ss_ivref_direct) q_func3(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func3(opc).fp == opt_p_pi_ss_fvref_direct) q_func3(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_ivref_direct) q_func2(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_fvref_direct) q_func2(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
}

static void use_slot_ref(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol)
{
  s7_pointer slot = symbol_to_local_slot(sc, symbol, T_Let(let));
  if (is_slot(slot))
    {
      q_arg1(opc).p = slot;
      q_call(opc).fp = opt_p_pp_slot_ref;
    }
}

static s7_pointer opt_p_unlet_ref(opt_info *o) {return(q_arg1(o).p);}
static s7_pointer opt_p_rootlet_ref(opt_info *o) {return(global_value(q_arg1(o).p));}

static bool opt_unlet_rootlet_ref(s7_scheme *sc, opt_info *opc, s7_pointer arg1, s7_pointer sym, s7_pointer expr)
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

static bool p_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
  const s7_p_pp_t func = s7_p_pp_function(s_func);
  if (!func) return_false(sc, expr);
  q_func(opc).p_pp_f = func;
  if (is_symbol(arg1))
    {
      s7_pointer obj;
      const s7_pointer arg1_slot = opt_simple_symbol(sc, arg1);
      if (!arg1_slot)
	{
	  sc->pc = pstart;
	  return_false(sc, expr);
	}
      obj = slot_value(arg1_slot);
      if ((is_any_vector(obj)) && (vector_rank(obj) > 1))
	{
	  sc->pc = pstart;
	  return_false(sc, expr);
	}
      q_arg1(opc).p = arg1_slot;

      if ((func == hash_table_ref_p_pp) && (is_hash_table(obj)))
	q_func(opc).p_pp_f = s7_hash_table_ref;

      if (is_symbol(arg2))
	{
	  q_arg2(opc).p = opt_simple_symbol(sc, arg2);
	  if (q_arg2(opc).p)
	    {
	      q_call(opc).fp = (func == set_car_p_pp) ? opt_set_car_pp_ss :
		(((is_hash_table(obj)) && (func == hash_table_ref_p_pp)) ? opt_p_pp_ss_href :
		 (((is_let(obj)) && (func == let_ref)) ? opt_p_pp_ss_lref : opt_p_pp_ss));

	      /* if ss = s+k use slot_ref */
	      if ((q_call(opc).fp == opt_p_pp_ss_lref) && (is_keyword(arg2)))
		use_slot_ref(sc, opc, obj, keyword_symbol(arg2));

	      return_true(sc, expr);
	    }
	  sc->pc = pstart;
	  return_false(sc, expr);
	}
      if ((!is_pair(arg2)) ||
	  (is_proper_quote(sc, arg2)))
	{
	  q_arg2(opc).p = (!is_pair(arg2)) ? arg2 : cadr(arg2);
	  q_call(opc).fp = opt_p_pp_sc;
	  if ((is_pair(arg2)) && (is_symbol(q_arg2(opc).p)) && (is_let(obj)) && (q_func(opc).p_pp_f == let_ref))
	    use_slot_ref(sc, opc, obj, cadr(arg2));          /* expr: (let-ref L 'a), can't be keyword here (handled above) */
	  return_true(sc, expr);
	}
      if (cell_optimize(sc, cddr(expr)))
	{
	  q_call(opc).fp = (func == add_p_pp) ? opt_p_pp_sf_add : ((func == subtract_p_pp) ? opt_p_pp_sf_sub : ((func == multiply_p_pp) ? opt_p_pp_sf_mul :
                           ((func == set_car_p_pp) ? opt_p_pp_sf_set_car : ((func == set_cdr_p_pp) ? opt_p_pp_sf_set_cdr :
                            (((is_hash_table(obj)) && (q_func(opc).p_pp_f == s7_hash_table_ref)) ? opt_p_pp_sf_href :
			     (((is_let(obj)) && (q_func(opc).p_pp_f == let_ref)) ? opt_p_pp_sf_lref : opt_p_pp_sf))))));
	  q_func1_arg(opc).o1 = sc->opts[pstart];
	  q_func1(opc).fp = q_call(sc->opts[pstart]).fp;
	  if (q_func1(opc).fp == opt_p_pi_ss_ivref_direct) q_func1(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
	  return_true(sc, expr);
	}}
  else /* cadr not a symbol */
    {
      opt_info *o1 = sc->opts[sc->pc];
      if ((!is_pair(arg1)) ||
	  (is_proper_quote(sc, arg1)))
	{
	  q_arg1(opc).p = (!is_pair(arg1)) ? arg1 : cadr(arg1);
	  if ((!is_symbol(arg2)) &&
	      ((!is_pair(arg2)) ||
	       (is_proper_quote(sc, arg2))))
	    {
	      q_arg2(opc).p = (!is_pair(arg2)) ? arg2 : cadr(arg2);
	      if ((q_func(opc).p_pp_f == make_list_p_pp) &&
		  (is_t_integer(q_arg1(opc).p)) && (integer(q_arg1(opc).p) >= 0) && (integer(q_arg1(opc).p) < sc->max_list_length))
		{
		  q_call(opc).fp = opt_p_pp_cc_make_list;
		  q_arg1(opc).i = integer(q_arg1(opc).p);
		}
	      else q_call(opc).fp = opt_p_pp_cc;
	      return_true(sc, expr);
	    }
	  if (is_symbol(arg2))
	    {
	      q_arg2(opc).p = opt_simple_symbol(sc, arg2);
	      if (q_arg2(opc).p)
		{
		  q_call(opc).fp = opt_p_pp_cs;
		  if (is_pair(slot_value(q_arg2(opc).p)))
		    {
		      if (func == assq_p_pp) q_func(opc).p_pp_f = s7_assq;
		      else
			if (func == memq_p_pp) q_func(opc).p_pp_f = s7_memq;
			else
			  if ((func == member_p_pp) && (is_simple(q_arg1(opc).p))) q_func(opc).p_pp_f = s7_memq;
			  else
			    if (func == assoc_p_pp)
			      {
				if (is_simple(q_arg1(opc).p)) q_func(opc).p_pp_f = s7_assq;
				else if (is_pair(car(slot_value(q_arg2(opc).p)))) q_func(opc).p_pp_f = assoc_1;
			      }}
		  return_true(sc, expr);
		}
	      sc->pc = pstart;
	      return_false(sc, expr);
	    }}

      if ((car(expr) == sc->let_ref_symbol) && (is_pair(arg1)) &&
	  ((is_symbol_and_keyword(arg2)) || ((is_quoted_symbol(sc, arg2)))) &&
	  ((car(arg1) == sc->unlet_symbol) || (car(arg1) == sc->rootlet_symbol) || (car(arg1) == sc->curlet_symbol)))
	return(opt_unlet_rootlet_ref(sc, opc, arg1, (is_pair(arg2)) ? cadr(arg2) : keyword_symbol(arg2), expr));

      if (cell_optimize(sc, cdr(expr)))
	{
	  if (is_symbol(arg2))
	    {
	      q_arg1(opc).p = opt_simple_symbol(sc, arg2);
	      if (q_arg1(opc).p)
		{
		  q_call(opc).fp = (func == add_p_pp) ? opt_p_pp_fs_add : ((func == subtract_p_pp) ? opt_p_pp_fs_sub :
                                   ((func == s7i_vector_ref_p_pp) ? opt_p_pp_fs_vref : ((func == cons_p_pp) ? opt_p_pp_fs_cons : opt_p_pp_fs)));
		  q_func1_arg(opc).o1 = o1;
		  q_func1(opc).fp = q_call(o1).fp;
		  if (q_func1(opc).fp == opt_p_p_s_random) q_func1(opc).fp = opt_p_p_s_random_wrapped;
		  return_true(sc, expr);
		}
	      sc->pc = pstart;
	      return_false(sc, expr);
	    }
	  if ((!is_pair(arg2)) ||
	      (is_proper_quote(sc, arg2)))
	    {
	      if (is_t_integer(arg2))
		{
		  const s7_p_pi_t ifunc = s7_p_pi_function(s_func);
		  if (ifunc)
		    {
		      q_arg2(opc).i = integer(arg2);
		      q_func(opc).p_pi_f = ifunc;
		      if (!p_pi_fc_combinable(sc, opc))
			{
			  q_call(opc).fp = opt_p_pi_fc;
			  q_func1_arg(opc).o1 = o1;
			  q_func1(opc).fp = q_call(o1).fp;
			}
		      return_true(sc, expr);
		    }}
	      q_arg2(opc).p = (!is_pair(arg2)) ? arg2 : cadr(arg2);
	      q_call(opc).fp = opt_p_pp_fc;
	      q_func1_arg(opc).o1 = o1;
	      q_func1(opc).fp = q_call(o1).fp;
	      return_true(sc, expr);
	    }
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      q_func2_arg(opc).o1 = o1;
	      q_func2(opc).fp = q_call(o1).fp;
	      q_func3(opc).fp = q_func3_arg(opc).q_call(o1).fp;
	      q_call(opc).fp = opt_p_pp_ff;
	      if ((q_func3(opc).fp == opt_p_pp_sf_mul) && (q_func2(opc).fp == opt_p_pp_sf_mul))
		{
		  if (func == add_p_pp) q_call(opc).fp = opt_p_pp_ff_add_mul_mul;
		  else if (func == subtract_p_pp) q_call(opc).fp = opt_p_pp_ff_sub_mul_mul;
		}
	      check_opc_vector_wraps(opc);
	      return_true(sc, expr);
	    }}}
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_call_pp -------- */
static s7_pointer opt_p_call_ff(opt_info *o)
{
  s7_pointer po2;
  s7_scheme *sc = o->sc;
  gc_protect_via_stack_no_let(sc, q_p_func1_call(o));
  po2 = q_p_func2_call(o);
  po2 = q_func(o).call(sc, set_plist_2(sc, gc_protected1(sc), po2));
  unstack_gc_protect(sc);
  return(po2);
}

static s7_pointer opt_p_call_fs(opt_info *o)
{
  s7_pointer po1 = q_p_func1_call(o);
  return(q_func(o).call(o->sc, set_plist_2(o->sc, po1, slot_value(q_arg1(o).p))));
}

static s7_pointer opt_p_call_sf(opt_info *o)
{
  s7_pointer po1 = q_p_func1_call(o);
  return(q_func(o).call(o->sc, set_plist_2(o->sc, slot_value(q_arg1(o).p), po1)));
}

static s7_pointer opt_p_call_fc(opt_info *o)
{
  s7_pointer po1 = q_p_func1_call(o);
  return(q_func(o).call(o->sc, set_plist_2(o->sc, po1, q_arg2(o).p)));
}

static s7_pointer opt_p_call_cc(opt_info *o) {return(q_func(o).call(o->sc, set_plist_2(o->sc, q_arg1(o).p, q_arg2(o).p)));}
static s7_pointer opt_p_call_sc(opt_info *o) {return(q_func(o).call(o->sc, set_plist_2(o->sc, slot_value(q_arg1(o).p), q_arg2(o).p)));}
static s7_pointer opt_p_call_ss(opt_info *o) {return(q_func(o).call(o->sc, set_plist_2(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p))));}

static void check_opc_vector_wraps_1(opt_info *opc)
{
  if (q_func1(opc).fp == opt_p_pi_ss_ivref_direct) q_func1(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func1(opc).fp == opt_p_pi_ss_fvref_direct) q_func1(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_ivref_direct) q_func2(opc).fp = opt_p_pi_ss_ivref_direct_wrapped;
  if (q_func2(opc).fp == opt_p_pi_ss_fvref_direct) q_func2(opc).fp = opt_p_pi_ss_fvref_direct_wrapped;
}

static bool p_call_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  if ((is_safe_procedure(s_func)) && (c_function_is_aritable(s_func, 2)))
    {
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
      q_func(opc).call = cf_call(sc, expr, s_func, 2);
      if ((is_code_constant(sc, arg1)) && (is_code_constant(sc, arg2)))
	{
	  q_call(opc).fp = opt_p_call_cc;
	  q_arg1(opc).p = (is_pair(arg1)) ? cadr(arg1) : arg1;
	  q_arg2(opc).p = (is_pair(arg2)) ? cadr(arg2) : arg2;
	  return_true(sc, expr);
	}
      if (is_symbol(arg1))
	{
	  q_arg1(opc).p = s7_slot(sc, arg1); /* can be #<undefined> */
	  if ((is_slot(q_arg1(opc).p)) &&
	      (!has_methods(slot_value(q_arg1(opc).p))))
	    {
	      if (is_symbol(arg2))
		{
		  q_arg2(opc).p = opt_simple_symbol(sc, arg2);
		  if (q_arg2(opc).p)
		    {
		      q_call(opc).fp = opt_p_call_ss;
		      return_true(sc, expr);
		    }
		  sc->pc = pstart;
		  return_false(sc, expr);
		}
	      if (!is_pair(arg2))
		{
		  q_arg2(opc).p = arg2;
		  q_call(opc).fp = opt_p_call_sc;
		  return_true(sc, expr);
		}
	      if (cell_optimize(sc, cddr(expr)))
		{
		  q_func1_arg(opc).o1 = sc->opts[pstart];
		  q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
		  q_call(opc).fp = opt_p_call_sf;
		  return_true(sc, expr);
		}}
	  else
	    {
	      sc->pc = pstart;
	      return_false(sc, expr);
	    }}
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (cell_optimize(sc, cdr(expr)))
	{
	  q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
	  if (is_symbol(arg2))
	    {
	      q_arg1(opc).p = opt_simple_symbol(sc, arg2);
	      if (q_arg1(opc).p)
		{
		  q_call(opc).fp = opt_p_call_fs;
		  return_true(sc, expr);
		}
	      sc->pc = pstart;
	      return_false(sc, expr);
	    }
	  if ((!is_pair(arg2)) || (is_proper_quote(sc, arg2))) /* (char-ci<? (null? i) (quote . let)) t101-43.scm */
	    {
	      q_call(opc).fp = opt_p_call_fc;
	      q_arg2(opc).p = (is_pair(arg2)) ? cadr(arg2) : arg2;
	      check_opc_vector_wraps_1(opc);
	      return_true(sc, expr);
	    }
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
	      q_call(opc).fp = opt_p_call_ff;
	      check_opc_vector_wraps_1(opc);
	      return_true(sc, expr);
	    }}}
  sc->pc = pstart;
  return_false(sc, expr);
}

/* -------- p_pip --------*/

static s7_pointer opt_p_pip_ssf(opt_info *o)
{
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_p_func1_call(o)));
}

static s7_pointer opt_p_pip_ssf_sset(opt_info *o)
{
  return(string_set_p_pip_direct(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_p_func1_call(o)));
}

static s7_pointer opt_p_pip_ssf_vset(opt_info *o)
{
  return(vector_set_p_pip_unchecked(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_p_func1_call(o)));
}

static s7_pointer opt_p_pip_sss(opt_info *o)
{
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), slot_value(q_arg3(o).p)));
}

s7_pointer opt_p_pip_sss_vset(opt_info *o)
{
  return(vector_set_p_pip_unchecked(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), slot_value(q_arg3(o).p)));
}

s7_pointer opt_p_pip_ssc(opt_info *o)
{
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_arg3(o).p));
}

static s7_pointer opt_p_pip_sff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), i1, q_p_func3_call(o)));
}

static s7_pointer opt_p_pip_sff_lset(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  return(list_set_p_pip_unchecked(o->sc, slot_value(q_arg1(o).p), i1, q_p_func3_call(o)));
}

s7_pointer opt_p_pip_sso(opt_info *o)
{
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)),
			   q_func3(o).p_pi_f(o->sc, slot_value(q_arg3(o).p), integer(slot_value(q_arg4(o).p)))));
}

static s7_pointer opt_p_pip_ssf1(opt_info *o)
{
  return(q_func(o).p_pip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), q_func1(o).p_p_f(o->sc, q_p_func2_call(o))));
}

static bool p_pip_ssf_combinable(s7_scheme *sc, opt_info *opc, int32_t start)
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

static bool p_pip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  s7_pointer obj, arg1_slot, obj1, sig, checker = NULL, val_type;
  const s7_p_pip_t func = s7_p_pip_function(s_func);
  if (!func) return_false(sc, expr);
  sig = c_function_signature(s_func);
  if ((is_pair(sig)) &&
      (is_pair(cdr(sig))) &&
      (is_symbol(cadr(sig))))
    checker = cadr(sig);

  /* here we know cadr is a symbol */
  arg1_slot = s7_slot(sc, cadr(expr));
  if (!is_slot(arg1_slot)) return_false(sc, expr);
  obj1 = slot_value(arg1_slot);
  if ((has_methods(obj1)) || (is_immutable(obj1))) return_false(sc, expr);
  if ((is_any_vector(obj1)) && (vector_rank(obj1) > 1)) return_false(sc, expr);
  val_type = opt_arg_type(sc, cdddr(expr));
  q_arg1(opc).p = arg1_slot;
  obj = slot_value(q_arg1(opc).p);
  q_func(opc).p_pip_f = func;
  if ((s7_p_pip_unchecked_function(s_func)) &&
      (checker))
    {
      if ((is_t_vector(obj)) && (checker == sc->is_vector_symbol))
	q_func(opc).p_pip_f = (is_typed_vector(obj)) ? typed_vector_set_p_pip_unchecked : vector_set_p_pip_unchecked;
      else
	if ((is_pair(obj)) && (checker == sc->is_pair_symbol)) /* avoid dumb mismatch in val_type and sig below, #t integer:any? and integer? integer:any? */
	  q_func(opc).p_pip_f = s7_p_pip_unchecked_function(s_func);
	else
	  if ((val_type == cadddr(sig)) &&
	      (((is_string(obj)) && (checker == sc->is_string_symbol)) ||
	       ((is_float_vector(obj)) && (checker == sc->is_float_vector_symbol)) ||
	       ((is_int_vector(obj)) && (checker == sc->is_int_vector_symbol)) ||
	       ((is_byte_vector(obj)) && (checker == sc->is_byte_vector_symbol))))
	    q_func(opc).p_pip_f = s7_p_pip_unchecked_function(s_func);
    }
  if (is_symbol(caddr(expr)))
    {
      const int32_t start = sc->pc;
      const s7_pointer arg3 = cadddr(expr); /* see val_type above */
      const s7_pointer arg2_slot = opt_integer_symbol(sc, caddr(expr));
      if (arg2_slot)
	{
	  q_arg2(opc).p = arg2_slot;
	  if (has_loop_end(arg2_slot))
	    switch (type(obj))
	      {
	      case T_VECTOR:
		if (loop_end(arg2_slot) <= vector_length(obj))
		  q_func(opc).p_pip_f = (is_typed_vector(obj)) ? typed_t_vector_set_p_pip_direct : t_vector_set_p_pip_direct;
		break;
	      case T_BYTE_VECTOR:
		if ((val_type != sc->is_integer_symbol) && (val_type != sc->is_byte_symbol)) return_false(sc, expr);
		if (loop_end(arg2_slot) <= vector_length(obj))
		  q_func(opc).p_pip_f = byte_vector_set_p_pip_direct;
		break;
	      case T_INT_VECTOR:
		if ((val_type != sc->is_integer_symbol) && (val_type != sc->is_byte_symbol)) return_false(sc, expr);
		if (loop_end(arg2_slot) <= vector_length(obj))
		  q_func(opc).p_pip_f = int_vector_set_p_pip_direct;
		break;
	      case T_FLOAT_VECTOR:
		if ((val_type != sc->is_float_symbol) && (val_type != sc->is_real_symbol)) return_false(sc, expr);
		if (loop_end(arg2_slot) <= vector_length(obj))
		  q_func(opc).p_pip_f = float_vector_set_p_pip_direct;
		break;
	      case T_COMPLEX_VECTOR:
		if ((val_type != sc->is_complex_symbol) && (val_type != sc->is_real_symbol)) return_false(sc, expr);
		if (loop_end(arg2_slot) <= vector_length(obj))
		  q_func(opc).p_pip_f = complex_vector_set_p_pip_direct;
		break;
	      case T_STRING:
		if (loop_end(arg2_slot) <= string_length(obj))
		  q_func(opc).p_pip_f = string_set_p_pip_direct;
		break;
	      } /* T_PAIR here would require list_length check which sort of defeats the purpose */

	  if (is_symbol(arg3))
	    {
	      s7_pointer val_slot = opt_simple_symbol(sc, arg3);
	      /* for int|byte|float-vector and string need opt_arg_type check?? see val_type above, if vector-set! but have int-vector sig is wrong */
	      if (val_slot)
		{
		  q_arg3(opc).p = val_slot;
		  q_call(opc).fp = (q_func(opc).p_pip_f == vector_set_p_pip_unchecked) ? opt_p_pip_sss_vset : opt_p_pip_sss;
		  return_true(sc, expr);
		}}
	  else
	    if ((!is_pair(arg3)) ||
		(is_proper_quote(sc, arg3)))
	      {
		q_arg3(opc).p = (is_pair(arg3)) ? cadr(arg3) : arg3;
		q_call(opc).fp = opt_p_pip_ssc;
		return_true(sc, expr);
	      }
	  if (cell_optimize(sc, cdddr(expr)))
	    {
	      if (p_pip_ssf_combinable(sc, opc, start))
		return_true(sc, expr);
	      q_call(opc).fp = (q_func(opc).p_pip_f == string_set_p_pip_direct) ? opt_p_pip_ssf_sset :
                               ((q_func(opc).p_pip_f == vector_set_p_pip_unchecked) ? opt_p_pip_ssf_vset : opt_p_pip_ssf);
	      q_func1_arg(opc).o1 = sc->opts[start];
	      q_func1(opc).fp = q_call(sc->opts[start]).fp;
	      return_true(sc, expr);
	    }}}
  else /* not symbol caddr */
    {
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (int_optimize(sc, cddr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cdddr(expr)))
	    {
	      q_call(opc).fp = (q_func(opc).p_pip_f == list_set_p_pip_unchecked) ? opt_p_pip_sff_lset : opt_p_pip_sff;
	      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
	      q_func3(opc).fp = q_func3_arg(opc).q_call(o1).fp;
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

/* -------- p_piip -------- */

static s7_pointer opt_p_piip_sssf(opt_info *o)
{
  return(q_func(o).p_piip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)), q_p_func2_call(o)));
}

static s7_pointer vector_set_piip_sssf_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  s7_pointer val = q_p_func2_call(o);
  vector_element(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))) = val;
  return(val);
}

static s7_pointer opt_p_piip_sssc(opt_info *o)
{
  return(q_func(o).p_piip_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)), q_arg4(o).p));
}

static s7_pointer opt_p_piip_sfff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  return(q_func(o).p_piip_f(o->sc, slot_value(q_arg1(o).p), i1, i2, q_p_func1_call(o)));
}

static bool p_piip_to_sx(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp, s7_pointer obj)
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

static bool p_piip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_p_piip_t func = s7_p_piip_function(s_func);
  if ((func) && (s_func == global_value(sc->vector_set_symbol)) && (is_symbol(cadr(expr))))
    {
      s7_pointer obj;
      const s7_pointer arg1_slot = s7_slot(sc, cadr(expr));
      if (!is_slot(arg1_slot))
	return_false(sc, expr);
      obj = slot_value(arg1_slot);
      if ((has_methods(obj)) || (is_immutable(obj)))
	return_false(sc, expr);
      if ((is_any_vector(obj)) && /* vector_set_p_piip calls vector_setter(obj) */
	  (vector_rank(obj) == 2))
	{
	  q_arg1(opc).p = arg1_slot;
	  q_func(opc).p_piip_f = vector_set_p_piip;
	  return(p_piip_to_sx(sc, opc, cddr(expr), cdddr(expr), cddddr(expr), obj));
	}}
  return_false(sc, expr);
}

/* -------- p_pii -------- */
static s7_pointer opt_p_pii_sss(opt_info *o)
{
  return(q_func(o).p_pii_f(o->sc, slot_value(q_arg1(o).p), integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p))));
}

static s7_pointer opt_p_pii_sff(opt_info *o)
{
  s7_int i1 = q_i_func2_call(o);
  s7_int i2 = q_i_func3_call(o);
  return(q_func(o).p_pii_f(o->sc, slot_value(q_arg1(o).p), i1, i2));
}

static s7_pointer vector_ref_pii_sss_unchecked(opt_info *o)
{
  s7_pointer vec = slot_value(q_arg1(o).p);
  return(vector_element(vec, ((integer(slot_value(q_arg2(o).p)) * vector_offset(vec, 0)) + integer(slot_value(q_arg3(o).p)))));
}

static bool p_pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_p_pii_t func = s7_p_pii_function(s_func);
  if ((func) &&
      (is_symbol(cadr(expr))))
    {
      s7_pointer obj;
      const s7_pointer arg1_slot = s7_slot(sc, cadr(expr));
      if (!is_slot(arg1_slot)) return_false(sc, expr);
      obj = slot_value(arg1_slot);
      if ((has_methods(obj)) || (is_immutable(obj))) return_false(sc, expr);
      if ((is_t_vector(obj)) &&
	  (vector_rank(obj) == 2))
	{
	  s7_pointer ind2_slot, indexp1 = cddr(expr), indexp2 = cdddr(expr);
	  q_arg1(opc).p = arg1_slot;
	  q_func(opc).p_pii_f = vector_ref_p_pii;
	  ind2_slot = opt_integer_symbol(sc, car(indexp2));
	  if (ind2_slot)
	    {
	      s7_pointer ind1_slot;
	      q_arg3(opc).p = ind2_slot;
	      ind1_slot = opt_integer_symbol(sc, car(indexp1));
	      if (ind1_slot)
		{
		  q_arg2(opc).p = ind1_slot;
		  q_call(opc).fp = opt_p_pii_sss;
		  /* normal vector rank 2 (see above) */
		  if ((loop_end_fits(q_arg2(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(slot_value(q_arg1(opc).p), 1))))
		    q_call(opc).fp = vector_ref_pii_sss_unchecked;
		  return_true(sc, expr);
		}}
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, indexp1))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, indexp2))
		{
		  q_call(opc).fp = opt_p_pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

/* -------- p_ppi -------- */
static s7_pointer opt_p_ppi_psf(opt_info *o) {return(q_func(o).p_ppi_f(o->sc, q_arg1(o).p, slot_value(q_arg2(o).p), q_i_func1_call(o)));}
static s7_pointer opt_p_ppi_psf_cpos(opt_info *o) {return(char_position_p_ppi(o->sc, q_arg1(o).p, slot_value(q_arg2(o).p), q_i_func1_call(o)));}

static bool p_ppi_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  const s7_p_ppi_t ifunc = s7_p_ppi_function(s_func);
  if (!ifunc) return_false(sc, expr);
  q_func(opc).p_ppi_f = ifunc;
  if ((is_character(cadr(expr))) &&
      (is_symbol(caddr(expr))) &&
      (int_optimize(sc, cdddr(expr))))
    {
      const s7_pointer arg2_slot = opt_simple_symbol(sc, caddr(expr));
      if (arg2_slot)
	{
	  q_arg1(opc).p = cadr(expr);
	  q_arg2(opc).p = arg2_slot;
	  q_call(opc).fp = (ifunc == char_position_p_ppi) ? opt_p_ppi_psf_cpos : opt_p_ppi_psf;
	  q_func1_arg(opc).o1 = sc->opts[start];
	  q_func1(opc).fi = q_call(sc->opts[start]).fi;
	  return_true(sc, expr);
	}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- p_ppp -------- */

static s7_pointer opt_p_ppp_ssf(opt_info *o) {return(q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), q_p_func1_call(o)));}
static s7_pointer opt_p_ppp_hash_table_increment(opt_info *o) {return(fx_hash_table_increment_1(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), q_arg3(o).p));}
s7_pointer opt_p_ppp_sfs(opt_info *o) {return(q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o), slot_value(q_arg2(o).p)));}
static s7_pointer opt_p_ppp_scs(opt_info *o) {return(q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), q_arg2(o).p, slot_value(q_arg3(o).p)));}
s7_pointer opt_p_ppp_sss(opt_info *o) {return(q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), slot_value(q_arg3(o).p)));}
s7_pointer opt_p_ppp_sss_mul(opt_info *o) {return(multiply_p_ppp(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), slot_value(q_arg3(o).p)));}
s7_pointer opt_p_ppp_sss_hset(opt_info *o) {return(s7_hash_table_set(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), slot_value(q_arg3(o).p)));}
static s7_pointer opt_p_ppp_ssc(opt_info *o) {return(q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), q_arg3(o).p));}
static s7_pointer opt_list_3c(opt_info *o) {s7_scheme *sc = o->sc; return(list_3(sc, q_arg1(o).p, q_arg2(o).p, q_arg3(o).p));}

static s7_pointer opt_p_ppp_sff(opt_info *o)
{
  s7_pointer result;
  s7_scheme *sc = o->sc;
  gc_protect_2_via_stack_no_let(sc, T_Ext(q_p_func2_call(o)), T_Ext(q_p_func3_call(o)));
  result = q_func(o).p_ppp_f(o->sc, slot_value(q_arg1(o).p), gc_protected1(sc), gc_protected2(sc));
  unstack_gc_protect(sc);
  return(result);
}

static s7_pointer opt_p_ppp_fff(opt_info *o)
{
  s7_pointer result;
  s7_scheme *sc = o->sc;
  gc_protect_2_via_stack_no_let(sc, T_Ext(q_p_func2_call(o)), T_Ext(q_p_func3_call(o)));
  result = q_func(o).p_ppp_f(sc, gc_protected1(sc), gc_protected2(sc), q_p_func1_call(o));
  unstack_gc_protect(sc);
  return(result);
}

static s7_pointer opt_p_ppc_slot_set(opt_info *o) {slot_set_value(q_arg2(o).p, q_arg3(o).p); return(q_arg3(o).p);}
static s7_pointer opt_p_pps_slot_set(opt_info *o) {slot_set_value(q_arg2(o).p, slot_value(q_arg3(o).p)); return(slot_value(q_arg3(o).p));}
static s7_pointer opt_p_ppf_slot_set(opt_info *o) {slot_set_value(q_arg2(o).p, q_p_func1_call(o)); return(slot_value(q_arg2(o).p));}

static bool use_ppc_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer value) /* timp tmisc */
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

static bool use_pps_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer val_slot) /* timp tref */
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

static bool use_ppf_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol) /* timp */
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

static bool p_ppp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const s7_pointer arg1 = cadr(expr);
  const s7_pointer arg2 = caddr(expr);
  const s7_pointer arg3 = cadddr(expr);
  const int32_t start = sc->pc;
  const s7_p_ppp_t func = s7_p_ppp_function(s_func);
  if (!func) return_false(sc, expr);
  q_func(opc).p_ppp_f = func;
  if (is_symbol(arg1))
    {
      s7_pointer obj;
      opt_info *o1;
      s7_pointer arg1_slot = s7_slot(sc, arg1);
      if ((!is_slot(arg1_slot)) ||
	  (has_methods(slot_value(arg1_slot))))
	return_false(sc, expr);

      obj = slot_value(arg1_slot);
      if ((is_any_vector(obj)) &&
	  (vector_rank(obj) > 1))
	return_false(sc, expr);

      if (is_target_or_its_alias(car(expr), s_func, sc->hash_table_set_symbol))
	{
	  if ((!is_hash_table(obj)) || (is_immutable_hash_table(obj)))
	    return_false(sc, expr);
	}
      else
	if ((is_target_or_its_alias(car(expr), s_func, sc->let_set_symbol)) &&
	    ((!is_let(obj)) || (is_immutable(obj))))
	  return_false(sc, expr);

      q_arg1(opc).p = arg1_slot;

      if ((func == hash_table_set_p_ppp) && (is_hash_table(obj)))
	q_func(opc).p_ppp_f = s7_hash_table_set;

      if (is_symbol(arg2))
	{
	  s7_pointer arg2_slot;
	  if ((is_keyword(arg2)) && (is_symbol(arg3)) && (is_let(obj)) && (q_func(opc).p_ppp_f == let_set_2))
	    {
	      s7_pointer val_slot = opt_simple_symbol(sc, arg3);
	      if ((val_slot) && (use_pps_slot_set(sc, opc, obj, keyword_symbol(arg2), val_slot)))
		return_true(sc, expr);
	    }
	  arg2_slot = opt_simple_symbol(sc, arg2);
	  if (arg2_slot)
	    {
	      const s7_pointer arg2_val = slot_value(arg2_slot);
	      q_arg2(opc).p = arg2_slot;
	      if (is_symbol(arg3))
		{
		  s7_pointer arg3_slot;
		  arg3_slot = opt_simple_symbol(sc, arg3);
		  if (arg3_slot)
		    {
		      s7_p_ppp_t func1 = q_func(opc).p_ppp_f;
		      q_arg3(opc).p = arg3_slot; /* some other caller depends on this? op_simple_do_1[86577]: not a slot */
		      q_call(opc).fp = (func1 == multiply_p_ppp) ? opt_p_ppp_sss_mul : ((func1 == s7_hash_table_set) ? opt_p_ppp_sss_hset : opt_p_ppp_sss);
		      return_true(sc, expr);
		    }}
	      else
		if ((!is_pair(arg3)) ||
		    (is_proper_quote(sc, arg3)))
		  {
		    q_arg3(opc).p = (is_pair(arg3)) ? cadr(arg3) : arg3;
		    q_call(opc).fp = opt_p_ppp_ssc;
		    if ((is_let(obj)) && (q_func(opc).p_ppp_f == let_set_2) && (is_symbol(arg2_val))) /* (let-set! L3 :x 0) */
		      use_ppc_slot_set(sc, opc, obj, (is_keyword(arg2_val)) ? keyword_symbol(arg2_val) : arg2_val, q_arg3(opc).p);
		    return_true(sc, expr);
		  }
	      if (optimize_op(expr) == HOP_HASH_TABLE_INCREMENT)
		{
		  q_call(opc).fp = opt_p_ppp_hash_table_increment;
		  q_arg3(opc).p = expr;
		  return_true(sc, expr);
		}
	      if (cell_optimize(sc, cdddr(expr)))
		{
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
		  q_call(opc).fp = opt_p_ppp_ssf;
		  if ((is_let(obj)) && (is_symbol_and_keyword(arg2_val)) && (q_func(opc).p_ppp_f == let_set_2)) /* (let-set! L3 :x (+ (L3 'x) 1)) */
		    use_ppf_slot_set(sc, opc, obj, keyword_symbol(arg2_val));

		  if ((sc->do_body_p == expr) && (is_complex_vector(obj)) && (is_pair(arg3)) &&
		      (car(arg3) == sc->complex_symbol) && (car(expr) == sc->complex_vector_set_symbol))
		    {
		      if (q_func1_arg(opc).q_func(o1).p_pp_f == complex_p_pp)     /* same as below but (complex d d)?? d float */
			q_func1_arg(opc).q_func(o1).p_pp_f = complex_p_pp_wrapped;
		      else
			if (q_func1_arg(opc).q_func(o1).p_dd_f == complex_p_dd)   /* same below but (complex d 1.0), d float stepper */
			  q_func1_arg(opc).q_func(o1).p_dd_f = complex_p_dd_wrapped;
			else
			  if (q_func1_arg(opc).q_func(o1).p_ii_f == complex_p_ii) /* (complex-vector-set! cv1 i (complex i i)) */
			    q_func1_arg(opc).q_func(o1).p_ii_f = complex_p_ii_wrapped;
		    }
		  return_true(sc, expr);
		}
	      sc->pc = start;
	    }}
      if ((is_proper_quote(sc, arg2)) &&
	  (is_symbol(arg3)))
	{
	  const s7_pointer val_slot = opt_simple_symbol(sc, arg3);
	  if (val_slot)
	    {
	      q_arg2(opc).p = cadr(arg2);
	      q_arg3(opc).p = val_slot;
	      q_call(opc).fp = opt_p_ppp_scs;
	      if ((is_let(obj)) && (q_func(opc).p_ppp_f == let_set_2) && (is_symbol(cadr(arg2))))
		use_pps_slot_set(sc, opc, obj, cadr(arg2), val_slot);
	      return_true(sc, expr);
	    }}
      o1 = sc->opts[sc->pc];
      if (cell_optimize(sc, cddr(expr)))
	{
	  opt_info *o2 = sc->opts[sc->pc];
	  if (is_symbol(arg3))
	    {
	      const s7_pointer val_slot = opt_simple_symbol(sc, arg3);
	      if (val_slot)
		{
		  q_arg2(opc).p = val_slot;
		  q_call(opc).fp = opt_p_ppp_sfs; /* hset case goes through the case below */
		  q_func1_arg(opc).o1 = o1;
		  q_func1(opc).fp = q_call(o1).fp;
		  return_true(sc, expr);
		}}
	  if ((!is_pair(arg3)) && (is_let(obj)) && (is_quoted_symbol(sc, arg2)) &&
	      (q_func(opc).p_ppp_f == let_set_2) &&                   /* (let-set! L3 'x 0) */
	      (use_ppc_slot_set(sc, opc, obj, cadr(arg2), arg3)))
	    return_true(sc, expr);

	  if (cell_optimize(sc, cdddr(expr)))
	    {
	      if ((is_let(obj)) && (is_quoted_symbol(sc, arg2)) && (q_func(opc).p_ppp_f == let_set_2) && /* (let-set! L3 'x (+ (L3 'x) 1)) */
		  (use_ppf_slot_set(sc, opc, obj, cadr(arg2))))
		{
		  q_func1_arg(opc).o1 = o2;
		  q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
		  return_true(sc, expr);
		}
	      q_call(opc).fp = opt_p_ppp_sff;
	      q_func2_arg(opc).o1 = o1;
	      q_func2(opc).fp = q_call(o1).fp;
	      q_func3_arg(opc).o1 = o2;
	      q_func3(opc).fp = q_call(o2).fp;
	      return_true(sc, expr);
	    }}}
  else /* arg1 not symbol */
    {
      q_func2_arg(opc).o1 = sc->opts[start];
      if (cell_optimize(sc, cdr(expr)))
	{
	  q_func3_arg(opc).o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      q_func1_arg(opc).o1 = sc->opts[sc->pc];
	      if (cell_optimize(sc, cdddr(expr)))
		{
		  q_call(opc).fp = opt_p_ppp_fff;
		  q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
		  q_func3(opc).fp = q_func3_arg(opc).q_call(o1).fp;
		  q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
		  if ((q_func(opc).p_ppp_f == list_p_ppp) &&
		      (q_func1(opc).fp == opt_p_c) && (q_func3(opc).fp == opt_p_c) && (q_func2(opc).fp == opt_p_c))
		    {
		      q_call(opc).fp = opt_list_3c;
		      q_arg1(opc).p = q_func2_arg(opc).q_arg1(o1).p;
		      q_arg2(opc).p = q_func3_arg(opc).q_arg1(o1).p;
		      q_arg3(opc).p = q_func1_arg(opc).q_arg1(o1).p;
		    }
		  return_true(sc, expr);
		}}}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- p_call_ppp -------- */
static s7_pointer opt_p_call_sss(opt_info *o)
{
  return(q_func(o).call(o->sc, set_plist_3(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), slot_value(q_arg3(o).p))));
}

static s7_pointer opt_p_call_ccs(opt_info *o)
{
  return(q_func(o).call(o->sc, set_plist_3(o->sc, q_arg1(o).p, q_arg2(o).p, slot_value(q_arg3(o).p))));
}

static s7_pointer opt_p_call_scs(opt_info *o)
{
  return(q_func(o).call(o->sc, set_plist_3(o->sc, slot_value(q_arg1(o).p), q_arg2(o).p, slot_value(q_arg3(o).p))));
}

static s7_pointer opt_p_call_css(opt_info *o)
{
  return(q_func(o).call(o->sc, set_plist_3(o->sc, q_arg1(o).p, slot_value(q_arg2(o).p), slot_value(q_arg3(o).p))));
}

static s7_pointer opt_p_call_ssf(opt_info *o)
{
  return(q_func(o).call(o->sc, set_plist_3(o->sc, slot_value(q_arg1(o).p), slot_value(q_arg2(o).p), q_p_func1_call(o))));
}

static s7_pointer opt_p_call_ppp(opt_info *o)
{
  s7_pointer result;
  s7_scheme *sc = o->sc;
  gc_protect_2_via_stack_no_let(sc, q_p_func1_call(o), q_p_func3_call(o));
  result = q_p_func2_call(o); /* not combinable into next */
  result = q_func(o).call(sc, set_plist_3(sc, gc_protected1(sc), gc_protected2(sc), result));
  if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc);
  return(result);
}

static bool p_call_ppp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr)
{
  const int32_t start = sc->pc;
  if ((is_safe_procedure(s_func)) && (c_function_is_aritable(s_func, 3)) &&
      (s_func != global_value(sc->hash_table_ref_symbol)) && (s_func != global_value(sc->list_ref_symbol)))
    {
      const s7_pointer arg1 = cadr(expr), arg2 = caddr(expr), arg3 = cadddr(expr);
      opt_info *o1 = sc->opts[sc->pc];

      if (!is_pair(arg1))
	{
	  if (is_normal_symbol(arg1))
	    {
	      const s7_pointer arg1_slot = opt_simple_symbol(sc, arg1);
	      if (arg1_slot)
		{
		  q_arg1(opc).p = arg1_slot;
		  if ((s_func == global_value(sc->vector_ref_symbol)) &&
		      (is_t_vector(slot_value(arg1_slot))) && (vector_rank(slot_value(arg1_slot)) != 2))
		    return_false(sc, expr);
		  /* arg1 ok as symbol */
		  if ((is_code_constant(sc, arg2)) && (is_normal_symbol(arg3)))
		    {
		      const s7_pointer val_slot = opt_simple_symbol(sc, arg3);
		      if (val_slot)
			{
			  q_arg2(opc).p = arg2;
			  q_arg3(opc).p = val_slot;
			  q_func(opc).call = cf_call(sc, expr, s_func, 3);
			  if ((sc->do_body_p == expr) && (arg1 == sc->F) && (car(expr) == sc->format_symbol))
			    q_func(opc).call = g_format_nr;
			  q_call(opc).fp = opt_p_call_scs;
			  return_true(sc, expr);
			}}}
	      else return_false(sc, expr); /* no need for sc->pc = start here, I think */
	    }
	  else
	    {
	      if ((is_code_constant(sc, arg1)) && (is_code_constant(sc, arg2)) && (is_normal_symbol(arg3)))
		{
		  const s7_pointer val_slot = opt_simple_symbol(sc, arg3);
		  if (val_slot)
		    {
		      q_arg1(opc).p = arg1;
		      q_arg2(opc).p = (is_pair(arg2)) ? cadr(arg2) : arg2;
		      q_arg3(opc).p = val_slot;
		      q_func(opc).call = cf_call(sc, expr, s_func, 3);
		      if ((sc->do_body_p == expr) && (arg1 == sc->F) && (car(expr) == sc->format_symbol))
			q_func(opc).call = g_format_nr;
		      q_call(opc).fp = opt_p_call_ccs;
		      return_true(sc, expr);
		    }}
	      q_arg1(opc).p = arg1;
	      if (s_func == global_value(sc->vector_ref_symbol))
		return_false(sc, expr);
	    }
	  if (is_normal_symbol(arg2))
	    {
	      const s7_pointer arg2_slot = opt_simple_symbol(sc, arg2);
	      if (arg2_slot)
		{
		  q_arg2(opc).p = arg2_slot;
		  if (is_normal_symbol(arg3))
		    {
		      const s7_pointer arg3_slot = opt_simple_symbol(sc, arg3);
		      if (arg3_slot)
			{
			  q_arg3(opc).p = arg3_slot;
			  q_func(opc).call = cf_call(sc, expr, s_func, 3);
			  q_call(opc).fp = (is_slot(q_arg1(opc).p)) ? opt_p_call_sss : opt_p_call_css;
			  return_true(sc, expr);
			}}
		  else
		    if (is_slot(q_arg1(opc).p))
		      {
			const int32_t start1 = sc->pc;
			if ((cf_call(sc, expr, s_func, 3) == g_substring_uncopied) &&
			    (is_t_integer(slot_value(q_arg2(opc).p))) &&
			    (is_string(slot_value(q_arg1(opc).p))) &&
			    (int_optimize(sc, cdddr(expr))))
			  {
			    q_call(opc).fp = opt_p_substring_uncopied_ssf;
			    q_func1_arg(opc).o1 = o1;
			    q_func1(opc).fi = q_call(o1).fi;
			    return_true(sc, expr);
			  }
			sc->pc = start1;
			if (cell_optimize(sc, cdddr(expr)))
			  {
			    q_func(opc).call = cf_call(sc, expr, s_func, 3);
			    q_call(opc).fp = opt_p_call_ssf;
			    q_func1_arg(opc).o1 = o1;
			    q_func1(opc).fp = q_call(o1).fp;
			    return_true(sc, expr);
			  }}}}}
      if (s_func == global_value(sc->vector_ref_symbol)) return_false(sc, expr);
      if (cell_optimize(sc, cdr(expr)))
	{
	  opt_info *o2 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      opt_info *o3 = sc->opts[sc->pc];
	      if (cell_optimize(sc, cdddr(expr)))
		{
		  q_func(opc).call = cf_call(sc, expr, s_func, 3);
		  q_call(opc).fp = opt_p_call_ppp;
		  q_func1_arg(opc).o1 = o1;
		  q_func1(opc).fp = q_call(o1).fp;
		  q_func3_arg(opc).o1 = o2;
		  q_func3(opc).fp = q_call(o2).fp;
		  q_func2_arg(opc).o1 = o3;
		  q_func2(opc).fp = q_call(o3).fp;
		  return_true(sc, expr);
		}}}}
  sc->pc = start;
  return_false(sc, expr);
}

/* -------- p_call_any -------- */
#define p_call_o1 3
#define q_p_call_f(o)      o->v[2]
#define q_p_call_arg(o, i) o->v[i]

static s7_pointer opt_p_call_any(opt_info *o)
{
  s7_scheme *sc = o->sc;
  s7_pointer val = safe_list_if_possible(sc, q_arg1(o).i);
  s7_pointer arg = val;
  if (in_heap(val)) gc_protect_via_stack_no_let(sc, val);
  for (s7_int i = 0; i < q_arg1(o).i; i++, arg = cdr(arg))
    {
      opt_info *o1 = q_p_call_arg(o, i + p_call_o1).o1;
      set_car(arg, q_call(o1).fp(o1));
    }
  arg = q_p_call_f(o).call(sc, val);
  if (in_heap(val)) unstack_gc_protect(sc);
  else clear_safe_list_in_use(sc, val);
  return(arg);
}

static s7_pointer opt_p_call_4g(opt_info *o)
{
  s7_scheme *sc = o->sc;
  opt_info *o1 = q_p_call_arg(o, 0 + p_call_o1).o1;
  opt_info *o2 = q_p_call_arg(o, 1 + p_call_o1).o1;
  opt_info *o3 = q_p_call_arg(o, 2 + p_call_o1).o1;
  opt_info *o4 = q_p_call_arg(o, 3 + p_call_o1).o1;
  return(q_p_call_f(o).call(o->sc, set_plist_4(sc, q_call(o1).fp(o1), q_call(o2).fp(o2), q_call(o3).fp(o3), q_call(o4).fp(o4))));
}

static bool p_call_any_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t len)
{
  if ((len < (num_vunions - p_call_o1)) &&
      (is_safe_procedure(s_func)) &&
      (c_function_is_aritable(s_func, len - 1)))
    {
      bool safe = true;
      s7_pointer p = cdr(expr);      /* (vector-set! v k i 2) gets here, as does (float-vector-set! v k i n (+ 0.0 i3 k3 n)) from tvect */
      q_arg1(opc).i = (len - 1);     /*   also ccff in cb.scm I think */
      for (int32_t pctr = p_call_o1; is_pair(p); pctr++, p = cdr(p))
	{
	  q_p_call_arg(opc, pctr).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, p)) break;
	  if (is_pair(car(p))) safe = false;
	}
      if (is_null(p))
	{
	  q_call(opc).fp = ((len == 5) && (safe)) ? opt_p_call_4g : opt_p_call_any;
	  q_p_call_f(opc).call = cf_call(sc, expr, s_func, len - 1);
	  return_true(sc, expr);
	}}
  return_false(sc, expr);
}

/* -------- p_fx_any -------- */

static s7_pointer opt_p_fx_any(opt_info *o) {return(q_func(o).call(o->sc, q_arg1(o).p));}
void fx_annotate_arg(s7_scheme *sc, s7_pointer arg, s7_pointer let_or_list);

static bool p_fx_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr)
{
  s7_function func = ((is_pair(car(expr))) && (has_fx(car(expr)))) ? fx_proc(car(expr)) : NULL;
#if 0
  /* this is slower! -- fx choices are pessimal here */
  if ((!func) && (is_fxable(sc, car(expr)))) {fx_annotate_arg(sc, expr, sc->curlet); if (has_fx(expr)) func = fx_proc(expr);}
#endif
  if (!func) return_false(sc, expr);
  q_call(opc).fp = opt_p_fx_any;
  q_func(opc).call = func;
  q_arg1(opc).p = car(expr);
  return_true(sc, expr);
}

/* -------- p_implicit -------- */

static bool p_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len)
{
  const s7_pointer obj = slot_value(s_slot);
  const s7_pointer arg1 = (len > 1) ? cadr(expr) : sc->F;
  opt_info *opc;
  int32_t start;

  if ((!is_simple_sequence(obj)) || (len < 2)) /* was is_sequence? */
    return_false(sc, expr);

  opc = alloc_opt_info(sc);
  q_arg1(opc).p = s_slot;
  start = sc->pc;
  if (len == 2)
    {
      switch (type(obj))
	{
	case T_PAIR:       q_func(opc).p_pi_f = list_ref_p_pi_unchecked;   break;
	case T_HASH_TABLE: q_func(opc).p_pp_f = s7_hash_table_ref;         break;
	case T_LET:        q_func(opc).p_pp_f = let_ref;                   break;
	case T_STRING:     q_func(opc).p_pi_f = string_ref_p_pi_unchecked; break;
	case T_C_OBJECT:   return_false(sc, expr); /* no pi_ref because ref assumes pp */

	case T_VECTOR:
	  if (vector_rank(obj) != 1)
	    return_false(sc, expr);
	  q_func(opc).p_pi_f = t_vector_ref_p_pi_unchecked;
	  break;

	case T_BYTE_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_COMPLEX_VECTOR:
	  if (vector_rank(obj) != 1)
	    return_false(sc, expr);
	  q_func(opc).p_pi_f = vector_ref_p_pi_unchecked;
	  break;

	default:
	  return_false(sc, expr);
	}
      /* now v3.p_pi|pp.f is set */
      if (is_symbol(arg1))
	{
	  const s7_pointer arg1_slot = s7_slot(sc, arg1); /* not the desired slot if let+keyword, see below */
	  if (is_slot(arg1_slot))
	    {
	      q_arg2(opc).p = arg1_slot;
	      if ((!is_hash_table(obj)) && /* these because opt_int below */
		  (!is_let(obj)))
		{
		  if (!is_t_integer(slot_value(arg1_slot)))
		    return_false(sc, expr); /* I think this reflects that a non-int index is an error for list-ref et al */
		  q_call(opc).fp = opt_p_pi_ss; /* TODO: this now uses 1/2 not 2/1 */
		  if (has_loop_end(q_arg2(opc).p))
		    check_unchecked(sc, obj, q_arg2(opc).p, opc, NULL);
		  fixup_p_pi_ss(opc);
		  return_true(sc, expr);
		}
	      q_call(opc).fp = ((is_hash_table(obj)) && (q_func(opc).p_pp_f == s7_hash_table_ref)) ? opt_p_pp_ss_href :
		              (((is_let(obj)) && (q_func(opc).p_pp_f == let_ref)) ? opt_p_pp_ss_lref :  opt_p_pp_ss);
	      if ((q_call(opc).fp == opt_p_pp_ss_lref) && (is_keyword(arg1)))
		use_slot_ref(sc, opc, obj, keyword_symbol(arg1));  /* if keyword, slot is: (L3 :x) -> #<slot: :x :x> */
	      return_true(sc, expr);
	    }}
      else /* arg1 not a symbol */
	{
	  if ((!is_hash_table(obj)) && (!is_let(obj)))
	    {
	      opt_info *o1;
	      if (is_t_integer(arg1))
		{
		  q_arg2(opc).i = integer(arg1);
		  q_call(opc).fp = opt_p_pi_sc;
		  return_true(sc, expr);
		}
	      o1 = sc->opts[sc->pc];
	      if (!int_optimize(sc, cdr(expr)))
		return_false(sc, expr);
	      q_call(opc).fp = opt_p_pi_sf;
	      q_func1_arg(opc).o1 = o1;
	      q_func1(opc).fi = q_call(o1).fi;
	      return_true(sc, expr);
	    }
	  if ((!is_pair(arg1)) ||
	      (is_proper_quote(sc, arg1)))
	    {
	      q_arg2(opc).p = (!is_pair(arg1)) ? arg1 : cadr(arg1);
	      q_call(opc).fp = opt_p_pp_sc;
	      if ((is_pair(arg1)) && (is_symbol(q_arg2(opc).p)) && (is_let(obj)) && (q_func(opc).p_pp_f == let_ref))
		use_slot_ref(sc, opc, obj, cadr(arg1));
	      return_true(sc, expr);
	    }
	  if (cell_optimize(sc, cdr(expr)))
	    { /* need both type check and func check! (hash-table-ref or 123) */
	      q_call(opc).fp = ((is_hash_table(obj)) && (q_func(opc).p_pp_f == s7_hash_table_ref)) ? opt_p_pp_sf_href :
		              (((is_let(obj)) && (q_func(opc).p_pp_f == let_ref)) ? opt_p_pp_sf_lref :  opt_p_pp_sf);
	      q_func1_arg(opc).o1 = sc->opts[start];
	      q_func1(opc).fp = q_call(sc->opts[start]).fp;
	      return_true(sc, expr);
	    }}} /* len==2 */
  else
    { /* len > 2 */
      if ((is_t_vector(obj)) && (len == 3) && (vector_rank(obj) == 2))
	{
	  const s7_pointer arg2_slot = opt_integer_symbol(sc, caddr(expr));
	  if (arg2_slot)
	    {
	      s7_pointer arg1_slot;
	      q_arg3(opc).p = arg2_slot;
	      arg1_slot = opt_integer_symbol(sc, arg1);
	      if (arg1_slot)
		{
		  q_arg2(opc).p = arg1_slot;
		  q_func(opc).p_pii_f = vector_ref_p_pii;
		  q_call(opc).fp = opt_p_pii_sss;
		  if ((loop_end_fits(q_arg2(opc).p, vector_dimension(obj, 0))) &&
		      (loop_end_fits(q_arg3(opc).p, vector_dimension(obj, 1))))
		    q_call(opc).fp = vector_ref_pii_sss_unchecked;
		  return_true(sc, expr);
		}}
	  q_func2_arg(opc).o1 = sc->opts[sc->pc];
	  if (int_optimize(sc, cdr(expr)))
	    {
	      q_func3_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cddr(expr)))
		{
		  q_call(opc).fp = opt_p_pii_sff;
		  q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		  q_func3(opc).fi = q_func3_arg(opc).q_call(o1).fi;
		  q_func(opc).p_pii_f = vector_ref_p_pii_direct;
		  return_true(sc, expr);
		}}
	  sc->pc = start;
	}

      #define P_IMPLICIT_CALL_O1 4
      if (len < (num_vunions - P_IMPLICIT_CALL_O1))  /* mimic p_call_any_ok */
	{
	  s7_pointer p = expr;
	  q_arg1(opc).i = len;
	  for (int32_t pctr = (P_IMPLICIT_CALL_O1 - 1); is_pair(p); pctr++, p = cdr(p))
	    {
	      q_p_call_arg(opc, pctr).o1 = sc->opts[sc->pc];
	      if (!cell_optimize(sc, p))
		break;
	    }
	  if (is_null(p))
	    {
	      /* here we know the vector rank/type, probably can handle the new value type, and maybe indices/dimensions,
	       *   so at least forgo the vec type/rank + immutable checks, the *_set cases are from p_call_any_ok called in cell_optimize,
	       *   but this is called very rarely mainly because hi-rank implicit refs are rare, and check_type_uncertainty is unhappy
	       *   if there are multiple sets of a var.
	       * hash-tables, lets, lists, and vectors with extra (implicit) args can't be handled because we have no way to tell
	       *   what the implicit call will do, and in the opt_* context, everything must be "safe" (i.e. no defines or
	       *   hidden multiple-values, etc).
	       */
	      if ((!is_any_vector(obj)) || (vector_rank(obj) != (len - 1))) return_false(sc, expr); /* (* i (P2 1 1)) in timp.scm where P2 is a list */
	      q_call(opc).fp = opt_p_call_any;
	      switch (type(obj))     /* string can't happen here (no multidimensional strings), for pair/hash/let see above */
		{
		case T_INT_VECTOR:     q_p_call_f(opc).call = g_int_vector_ref;     break;
		case T_BYTE_VECTOR:    q_p_call_f(opc).call = g_byte_vector_ref;    break;
		case T_FLOAT_VECTOR:   q_p_call_f(opc).call = g_float_vector_ref;   break;
		case T_COMPLEX_VECTOR: q_p_call_f(opc).call = g_complex_vector_ref; break;
		case T_VECTOR:         q_p_call_f(opc).call = g_vector_ref;  	    break;
		default:	       return_false(sc, expr);
		}
	      return_true(sc, expr);
	    }}}
  return_false(sc, expr);
}

/* -------- cell_quote -------- */
static bool opt_cell_quote(s7_scheme *sc, s7_pointer expr)
{
  opt_info *opc;
  if (!is_null(cddr(expr))) return_false(sc, expr);
  opc = alloc_opt_info(sc);
  q_arg1(opc).p = cadr(expr);
  q_call(opc).fp = opt_p_c;
  return_true(sc, expr);
}

/* -------- cell_set -------- */
static s7_pointer opt_set_p_p_f(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_p_f_with_setter(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o);
  call_c_function_setter(o->sc, slot_setter(q_arg1(o).p), slot_symbol(q_arg1(o).p), val);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_input_port_string_p_p_f(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o); /* the string */
  s7_pointer port = slot_value(q_arg2(o).p);
  if (!is_input_port(port)) wrong_type_error_nr(o->sc, o->sc->port_string_symbol, 1, port, an_input_port_string);
  set_input_port_string(o->sc, port, val);
  return(val);
}

static s7_pointer opt_set_output_port_string_p_p_f(opt_info *o)
{
  s7_pointer val = q_p_func1_call(o); /* the string */
  s7_pointer port = slot_value(q_arg2(o).p);
  if (!is_output_port(port)) wrong_type_error_nr(o->sc, o->sc->port_string_symbol, 1, port, an_input_port_string);
  set_output_port_string(o->sc, port, val);
  return(val);
}

static s7_pointer opt_set_p_i_s(opt_info *o)
{
  s7_pointer val = slot_value(q_arg2(o).p);
  if (is_mutable_integer(val))
    val = make_integer(o->sc, integer(val));
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_i_f(opt_info *o)
{
  s7_pointer val = make_integer(o->sc, q_i_func1_call(o));
  slot_set_value(q_arg1(o).p, val);
  return(val);
}
/* here and below (opt_set_p_d_f), the mutable versions are not safe, and are very tricky to make safe.  First if a variable is set twice,
 *  in the body, as in (do (...) (... (set! buffix (+ 1 buffix)) (if (>= buffix fftsize) (set! buffix 0)))) from pvoc.scm,
 *  if the first set! is opt_set_p_i_fm (see tmp) (buffix is assumed mutable), the second sets it to built-in immutable zero, so the next time around loop,
 *  the set_integer is direct so now built-in 0 == 128 (yet still prints itself as "0").  Also if a mutable variable is stored,
 * (define (f2) (let ((v (vector 0 0 0)) (y 1.0)) (do ((i 0 (+ i 1))) ((= i 3) v) (set! y (+ y 1.0)) (vector-set! v i y))))
 * (f2) -> #(4.0 4.0 4.0).  Maybe safe if body has just one statement?
 */

static s7_pointer opt_set_p_d_s(opt_info *o)
{
  s7_pointer val = slot_value(q_arg2(o).p);
  if (is_mutable_number(val))
    val = make_real(o->sc, real(val));
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_d_f(opt_info *o)
{
  s7_pointer val = make_real(o->sc, q_d_func1_call(o));
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_d_f_sf_add(opt_info *o)
{
  s7_pointer val = make_real(o->sc, opt_d_dd_sf_add(q_func1_arg(o).o1));
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_d_fm_sf_add(opt_info *o)
{
  s7_double x1 = opt_d_dd_sf_add(q_func1_arg(o).o1);
  check_mutability(o->sc, o, __func__, __LINE__);
  set_real(slot_value(q_arg1(o).p), x1);
  return(slot_value(q_arg1(o).p));
}

static s7_pointer opt_set_p_d_f_mm_add(opt_info *o) /* see set_p_d_f_combinable below, tfft for both */
{
  s7_double x1 = float_vector_ref_d_7pi(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p))) * real(slot_value(q_arg1(o).p));
  s7_double x2 = float_vector_ref_d_7pi(o->sc, slot_value(q_func2_arg(o).p), integer(slot_value(q_func3_arg(o).p))) * real(slot_value(q_arg4(o).p));
  slot_set_value(q_arg1(o).p, make_real(o->sc, x1 + x2));
  return(slot_value(q_arg1(o).p));
}

static s7_pointer opt_set_p_d_f_mm_subtract(opt_info *o)
{
  s7_double x1 = float_vector_ref_d_7pi(o->sc, slot_value(q_arg2(o).p), integer(slot_value(q_arg3(o).p))) * real(slot_value(q_arg1(o).p));
  s7_double x2 = float_vector_ref_d_7pi(o->sc, slot_value(q_func2_arg(o).p), integer(slot_value(q_func3_arg(o).p))) * real(slot_value(q_arg4(o).p));
  slot_set_value(q_arg1(o).p, make_real(o->sc, x1 - x2));
  return(slot_value(q_arg1(o).p));
}

static s7_pointer opt_set_p_c(opt_info *o)
{
  slot_set_value(q_arg1(o).p, q_arg2(o).p);
  return(q_arg2(o).p);
}

static s7_pointer opt_set_p_i_fo(opt_info *o)
{
  s7_int i = q_func(o).i_ii_f(integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)));
  s7_pointer val = make_integer(o->sc, i);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_i_fo_add(opt_info *o)
{
  s7_int i = integer(slot_value(q_arg2(o).p)) + integer(slot_value(q_arg3(o).p));
  s7_pointer val = make_integer(o->sc, i);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_i_fo1(opt_info *o)
{
  s7_int i = q_func(o).i_ii_f(integer(slot_value(q_arg2(o).p)), q_arg3(o).i);
  s7_pointer val = make_integer(o->sc, i);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static s7_pointer opt_set_p_i_fo1_add(opt_info *o)
{
  s7_int i = integer(slot_value(q_arg2(o).p)) + q_arg3(o).i;
  s7_pointer val = make_integer(o->sc, i);
  slot_set_value(q_arg1(o).p, val);
  return(val);
}

static bool set_p_i_f_combinable(s7_scheme *sc, opt_info *opc)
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

static bool set_p_d_f_combinable(s7_scheme *sc, opt_info *opc)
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

static bool is_some_number(s7_scheme *sc, const s7_pointer tp)
{
  return((tp == sc->is_integer_symbol) ||
	 (tp == sc->is_float_symbol) ||
	 (tp == sc->is_real_symbol) ||
	 (tp == sc->is_complex_symbol) ||
	 (tp == sc->is_number_symbol) ||
	 (tp == sc->is_byte_symbol) ||
	 (tp == sc->is_rational_symbol));
}

static bool check_type_uncertainty(s7_scheme *sc, s7_pointer target, s7_pointer expr, opt_info *opc, int32_t start_pc)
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

static s7_pointer opt_starlet_set(opt_info *o)
{
  s7_pointer val = q_func(o).fp(q_arg2(o).o1);
  return(starlet_set_1(o->sc, q_arg1(o).p, val));
}

static s7_pointer opt_starlet_set_i(opt_info *o)
{
  return(starlet_set_1(o->sc, q_arg1(o).p, q_arg2(o).p));
}

static s7_pointer list_increment_p_pip_unchecked(opt_info *o)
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

static bool opt_cell_set(s7_scheme *sc, s7_pointer expr) /* len == 3 here (p_syntax_ok) */
{
  opt_info *opc = alloc_opt_info(sc);
  const s7_pointer target = cadr(expr);
  const s7_pointer value = caddr(expr);
  if (OPT_PRINT) fprintf(stderr, "     opt_cell_set[%d]: %s, target: %s\n", __LINE__, display(expr), display(target));
  if (is_symbol(target))
    {
      s7_pointer settee;
      if ((is_constant_symbol(sc, target)) ||
	  ((is_slot(global_slot(target))) && (slot_has_setter(global_slot(target)))))
	return_false(sc, expr);

      settee = s7_slot(sc, target);
      if ((is_slot(settee)) &&
	  (!is_immutable_slot(settee)) &&
	  (!is_syntax(slot_value(settee))))
	{
 	  const int32_t start_pc = sc->pc;
	  const s7_pointer stype = s7_type_of(sc, slot_value(settee));
	  s7_pointer atype;
	  q_arg1(opc).p = settee;
	  if (slot_has_setter(settee))
	    {
	      if ((is_c_function(slot_setter(settee))) &&
		  (is_bool_function(slot_setter(settee))) &&
		  (stype == opt_arg_type(sc, cddr(expr))) &&
		  (cell_optimize(sc, cddr(expr))))
		{
		  q_call(opc).fp = opt_set_p_p_f_with_setter;
		  q_func1_arg(opc).o1 = sc->opts[start_pc];
		  q_func1(opc).fp = q_call(sc->opts[start_pc]).fp;
		  return_true(sc, expr);
		}
	      return_false(sc, expr);
	    }
	  if (stype == sc->is_integer_symbol)
	    {
	      if (is_symbol(value))
		{
		  const s7_pointer val_slot = opt_integer_symbol(sc, value);
		  if (val_slot)
		    {
		      q_arg2(opc).p = val_slot;
		      q_call(opc).fp = opt_set_p_i_s;
		      return_true(sc, expr);
		    }}
	      else
		{
		  q_func1_arg(opc).o1 = sc->opts[sc->pc];
		  if (!int_optimize(sc, cddr(expr)))
		    return(check_type_uncertainty(sc, target, expr, opc, start_pc));
		  if (!set_p_i_f_combinable(sc, opc))
		    {
		      q_call(opc).fp = opt_set_p_i_f;
		      q_func1(opc).fi = q_func1_arg(opc).q_call(o1).fi;
		    }
		  return_true(sc, expr);
		}
	      return_false(sc, expr);
	    }
	  if (stype == sc->is_float_symbol)
	    {
	      if (is_t_real(value))
		{
		  q_arg2(opc).p = value;
		  q_call(opc).fp = opt_set_p_c;
		  return_true(sc, expr);
		}
	      if (is_symbol(caddr(expr)))
		{
		  const s7_pointer val_slot = opt_float_symbol(sc, value);
		  if (val_slot)
		    {
		      q_arg2(opc).p = val_slot;
		      q_call(opc).fp = opt_set_p_d_s;
		      return_true(sc, expr);
		    }}
	      else
		{
		  if ((is_pair(value)) &&
		      (float_optimize(sc, cddr(expr))))
		    {
		      if (!set_p_d_f_combinable(sc, opc))
			{
			  q_func1_arg(opc).o1 = sc->opts[start_pc];
			  q_func1(opc).fd = q_call(sc->opts[start_pc]).fd;
			  q_call(opc).fp = (q_func1(opc).fd == opt_d_dd_sf_add) ? opt_set_p_d_f_sf_add : opt_set_p_d_f;
			}
		      return_true(sc, expr);
		    }
		  return(check_type_uncertainty(sc, target, expr, opc, start_pc));
		}
	      return_false(sc, expr);
	    }
	  atype = opt_arg_type(sc, cddr(expr));
	  if ((is_some_number(sc, atype)) && (!is_some_number(sc, stype)))
	    return_false(sc, expr);
	  if ((stype != atype) &&
	      (is_symbol(stype)) &&
	      (((t_sequence_p[symbol_type(stype)]) &&
		(stype != sc->is_null_symbol) && (stype != sc->is_pair_symbol) &&
		(stype != sc->is_list_symbol) && (stype != sc->is_proper_list_symbol)) ||
	       (stype == sc->is_iterator_symbol)))
	    return_false(sc, expr);
	  /* TODO: here if atype is float? or integer? or boolean? we should call the appropriate optimizer! */
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      /* fprintf(stderr, "%d: %s %s %s %s\n", __LINE__, display(expr), display(target), display(atype), display(stype)); */
	      q_call(opc).fp = opt_set_p_p_f;
	      q_func1_arg(opc).o1 = sc->opts[start_pc];
	      q_func1(opc).fp = q_call(sc->opts[start_pc]).fp;
	      return_true(sc, expr);
	    }}
      return_false(sc, expr);
    }
  if ((is_pair(target)) &&
      (is_symbol(car(target))) &&
      (is_pair(cdr(target))) &&
      ((is_null(cddr(target))) || (is_null(cdddr(target))) || (is_null(cddddr(target)))))
    {
      s7_pointer obj, index_type;
      const s7_pointer index = cadr(target);
      const s7_pointer obj_slot = s7_slot(sc, car(target));
      if (!is_slot(obj_slot)) return_false(sc, expr);
      obj = slot_value(obj_slot);
      q_arg1(opc).p = obj_slot;

      if (!is_mutable_sequence(obj)) /* includes *s7* because *s7* itself is immutable? */
	{
	  /* a ridiculous experiment... */
	  if ((car(target) == sc->port_string_symbol) &&
	      (is_eq_initial_c_function_data(car(target), obj)) &&
	      (is_normal_symbol(index)) &&
	      (opt_arg_type(sc, cddr(expr)) == sc->is_string_symbol))
	    {
	      const s7_pointer port_type = opt_arg_type(sc, cdr(target));
	      if ((port_type == sc->is_input_port_symbol) || (port_type == sc->is_output_port_symbol))
		{
		  const int32_t start_pc = sc->pc;
		  q_arg2(opc).p = s7_t_slot(sc, index);
		  if ((is_slot(q_arg2(opc).p)) && (is_string_port(slot_value(q_arg2(opc).p))) && (cell_optimize(sc, cddr(expr))))
		    {
		      q_func1_arg(opc).o1 = sc->opts[start_pc];
		      q_func1(opc).fp = q_call(sc->opts[start_pc]).fp;
		      q_call(opc).fp = (port_type == sc->is_input_port_symbol) ? opt_set_input_port_string_p_p_f : opt_set_output_port_string_p_p_f;
		      return_true(sc, expr);
		    }}}
	  if (obj == sc->starlet) /* *s7* is open (for let_set_fallback?) */
	    {
	      if ((is_symbol_and_keyword(index)) || (is_quoted_symbol(sc, index)))
		{
		  s7_pointer sym = (is_quoted_symbol(sc, index)) ? cadr(index) : keyword_symbol(index);
		  if (starlet_symbol_id(sym) != sl_no_field)
		    {
		      q_arg1(opc).p = sym;
		      if (is_t_integer(caddr(expr)))
			{
			  q_call(opc).fp = opt_starlet_set_i;
			  q_arg2(opc).p = caddr(expr);
			  return_true(sc, expr);
			}
		      q_arg2(opc).o1 = sc->opts[sc->pc];
		      if (cell_optimize(sc, cddr(expr)))
			{
			  q_call(opc).fp = opt_starlet_set;
			  q_func(opc).fp = q_arg2(opc).q_call(o1).fp; /* TODO: fix this! */
			  return_true(sc, expr);
			}}}}
	  return_false(sc, expr);
	}
      index_type = opt_arg_type(sc, cdr(target));
      switch (type(obj))
	{
	case T_STRING:
	  {
	    s7_pointer val_type;
	    if ((index_type != sc->is_integer_symbol) || (is_pair(cddr(target)))) return_false(sc, expr);
	    val_type = opt_arg_type(sc, cddr(expr));
	    if (val_type != sc->is_char_symbol)
	      return_false(sc, expr);
	    q_func(opc).p_pip_f = string_set_p_pip_unchecked;
	  }
	  break;

	case T_VECTOR:
	  if (index_type != sc->is_integer_symbol) return_false(sc, expr);
	  if (is_null(cddr(target)))
	    {
	      if (vector_rank(obj) != 1) return_false(sc, expr);
	      q_func(opc).p_pip_f = (is_typed_vector(obj)) ? typed_vector_set_p_pip_unchecked : vector_set_p_pip_unchecked;
	    }
	  else
	    {
	      if (vector_rank(obj) != 2) return_false(sc, expr);
	      q_func(opc).p_piip_f = (is_typed_vector(obj)) ? typed_vector_set_p_piip_direct : vector_set_p_piip_direct;
	      return(p_piip_to_sx(sc, opc, cdr(target), cddr(target), cddr(expr), obj));
	    }
	  break;

	case T_FLOAT_VECTOR:
	  if (opt_float_vector_set(sc, opc, car(target), cdr(target),
				   (is_null(cddr(target))) ? NULL : cddr(target),
				   ((!is_pair(cddr(target))) || (is_null(cdddr(target)))) ? NULL : cdddr(target),
				   cddr(expr)))
	    {
	      q_temp(opc).fd = q_call(opc).fd;
	      q_call(opc).fp = d_to_p;
	      return_true(sc, expr);
	    }
	  return_false(sc, expr);

	case T_COMPLEX_VECTOR:
	  if (index_type != sc->is_integer_symbol) return_false(sc, expr);
	  if (is_null(cddr(target)))
	    {
	      if (vector_rank(obj) != 1) return_false(sc, expr);
	      q_func(opc).p_pip_f = complex_vector_set_p_pip_unchecked;
	    }
	  else return_false(sc, expr);
	  break;

	case T_BYTE_VECTOR:
	case T_INT_VECTOR:
	  if (opt_int_vector_set(sc, -1, opc, car(target), cdr(target), (is_null(cddr(target))) ? NULL : cddr(target), cddr(expr)))
	    {
	      q_temp(opc).fi = q_call(opc).fi;
	      q_call(opc).fp = i_to_p;
	      return_true(sc, expr);
	    }
	  return_false(sc, expr);

	case T_C_OBJECT:
	  if ((is_null(cddr(target))) &&
	      (is_c_function(c_object_setf(sc, obj))))
	    {
	      /* d_7pid_ok assumes cadr is the target, not car etc */
	      const s7_d_7pid_t func = s7_d_7pid_function(c_object_setf(sc, obj));
	      if (func)
		{
		  const s7_pointer slot = opt_integer_symbol(sc, index);
		  q_func(opc).d_7pid_f = func;
		  q_func2_arg(opc).o1 = sc->opts[sc->pc];
		  if (slot)
		    {
		      if (float_optimize(sc, cddr(expr)))
			{
			  q_temp(opc).fd = opt_d_7pid_ssf;
			  q_call(opc).fp = d_to_p; /* cell_optimize, so need to return s7_pointer */
			  q_arg2(opc).p = slot;
			  q_func2(opc).fd = q_func2_arg(opc).q_call(o1).fd;
			  return_true(sc, expr);
			}}
		  else
		    if (int_optimize(sc, cdr(target)))
		      {
			q_func3_arg(opc).o1 = sc->opts[sc->pc];
			if (float_optimize(sc, cddr(expr)))
			  {
			    q_temp(opc).fd = opt_d_7pid_sff;
			    q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
			    q_func3(opc).fd = q_func3_arg(opc).q_call(o1).fd;
			    q_call(opc).fp = d_to_p;
			    return_true(sc, expr);
			  }}}}
	  return_false(sc, expr);

	case T_PAIR:
	  if (index_type != sc->is_integer_symbol) return_false(sc, expr); /* (let ((tf13 '(()))) (define (f) (do ((i 0 (+ i 1))) ((= i 1)) (set! (tf13 letrec*) 0))) (f)) */
	  if (is_pair(cddr(target))) return_false(sc, expr);
	  q_func(opc).p_pip_f = list_set_p_pip_unchecked;

	  { /* an experiment -- is this ever hit in normal code? (for tref.scm) */
	    if ((is_pair(value)) && (car(value) == sc->add_symbol) && (is_pair(cdr(value))) && (is_pair(cadr(value))) && (is_pair(cddr(value))) &&
		(is_t_integer(caddr(value))) && (is_null(cdddr(value))) && (is_symbol(index)) &&
		(car(target) == (caadr(value))) && (is_pair(cdadr(value))) && (is_null(cddadr(value))) && (index == cadadr(value)))
	      {
		const s7_pointer slot = opt_simple_symbol(sc, index);
		if ((slot) && (is_t_integer(slot_value(slot))))
		  {
		    q_arg2(opc).p = slot;
		    q_arg3(opc).p = caddr(value);
		    q_call(opc).fp = list_increment_p_pip_unchecked;
		    return_true(sc, expr);
		  }}}
	  break;

	case T_HASH_TABLE:
	  if (is_pair(cddr(target))) return_false(sc, expr);
	  q_func(opc).p_ppp_f = s7_hash_table_set;
	  break;

	case T_LET:
	  /* here we know the let is a covered mutable let -- ?? not true if s7-optimize called explicitly */
	  if ((is_pair(cddr(target))) || (is_openlet(obj)))
	    return_false(sc, expr);
	  if ((is_symbol_and_keyword(index)) ||
	      ((is_quoted_symbol(sc, index))))
	    q_func(opc).p_ppp_f = let_set_1;
	  else q_func(opc).p_ppp_f = let_set_p_ppp_2;  /* (set! (L3 'x) (+ (L3 'x) 1)) */
	  break;

	default:
	  return_false(sc, expr);
	}
      if (is_symbol(index))
	{
	  int32_t start = sc->pc;
	  const s7_pointer index_slot = opt_simple_symbol(sc, index);
	  if (index_slot)
	    {
	      q_arg2(opc).p = index_slot;
	      if ((is_t_integer(slot_value(index_slot))) &&
		  (has_loop_end(q_arg2(opc).p)))
		{
		  if (is_string(obj))
		    {
		      if (loop_end(q_arg2(opc).p) <= string_length(obj))
			q_func(opc).p_pip_f = string_set_p_pip_direct;
		    }
		  else
		    if (is_byte_vector(obj))
		      {
			if (loop_end(q_arg2(opc).p) <= byte_vector_length(obj))
			  q_func(opc).p_pip_f = byte_vector_set_p_pip_direct;
		      }
		    else
		      if ((is_complex_vector(obj)) &&
			  (loop_end(q_arg2(opc).p) <= vector_length(obj)))
			{
			  q_func(opc).p_pip_f = complex_vector_set_p_pip_direct;
			}
		      else
			if (is_any_vector(obj)) /* true for all 3 vectors */
			  {
			    if ((is_any_vector(obj)) &&
				(loop_end(q_arg2(opc).p) <= vector_length(obj)))
			      {
				if (is_typed_t_vector(obj))
				  q_func(opc).p_pip_f = typed_t_vector_set_p_pip_direct;
				else q_func(opc).p_pip_f = t_vector_set_p_pip_direct;
			      }}}
	      if (is_symbol(value))
		{
		  const s7_pointer val_slot = opt_simple_symbol(sc, value);
		  if (val_slot)
		    {
		      s7_p_ppp_t func1;
		      if ((is_string(obj)) ||
			  (is_any_vector(obj)) ||
			  (is_pair(obj)))
			{
			  q_arg3(opc).p = val_slot;
			  q_call(opc).fp = opt_p_pip_sss;
			  return_true(sc, expr);
			}
		      if ((is_let(obj)) && (is_keyword(index)) && (q_func(opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) i) */
			  (use_pps_slot_set(sc, opc, obj, keyword_symbol(index), val_slot)))
			return_true(sc, expr);
		      func1 = q_func(opc).p_ppp_f;
		      q_arg3(opc).p = val_slot;
		      q_call(opc).fp = (func1 == multiply_p_ppp) ? opt_p_ppp_sss_mul :
			               (((is_hash_table(obj)) && (func1 == s7_hash_table_set)) ? opt_p_ppp_sss_hset : opt_p_ppp_sss);
		      return_true(sc, expr);
		    }}
	      else
		if ((!is_pair(value)) ||
		    (is_proper_quote(sc, value)))
		  {
		    q_arg3(opc).p = (!is_pair(value)) ? value : cadr(value);
		    if ((is_string(obj)) ||
			(is_any_vector(obj)) ||
			(is_pair(obj)))
		      {
			q_call(opc).fp = opt_p_pip_ssc;
			return_true(sc, expr);
		      }
		    if ((is_let(obj)) && (is_keyword(index)) && (q_func(opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) 0) */
			(use_ppc_slot_set(sc, opc, obj, keyword_symbol(index), q_arg3(opc).p)))
		      return_true(sc, expr);
		    q_call(opc).fp = opt_p_ppp_ssc;
		    return_true(sc, expr);
		  }
	      if (cell_optimize(sc, cddr(expr)))
		{
		  q_func1_arg(opc).o1 = sc->opts[start];
		  q_func1(opc).fp = q_call(sc->opts[start]).fp;
		  if ((is_string(obj)) ||
		      (is_any_vector(obj)) ||
		      (is_pair(obj)))
		    {
		      if (p_pip_ssf_combinable(sc, opc, start))
			return_true(sc, expr);
		      q_call(opc).fp = opt_p_pip_ssf;
		      return_true(sc, expr);
		    }
		  if ((is_let(obj)) && (is_keyword(index)) && (q_func(opc).p_ppp_f == let_set_1) && /* (set! (L3 :x) (+ (L3 'x) 1)) */
		      (use_ppf_slot_set(sc, opc, obj, keyword_symbol(index))))
		    return_true(sc, expr);
		  q_call(opc).fp = opt_p_ppp_ssf;
		  return_true(sc, expr);
		}}}
      else /* index not a symbol */
	{
	  opt_info *o1;
	  if ((is_string(obj)) ||
	      (is_pair(obj)) ||
	      (is_any_vector(obj)))
	    {
	      q_func2_arg(opc).o1 = sc->opts[sc->pc];
	      if (int_optimize(sc, cdr(target)))
		{
		  q_func3_arg(opc).o1 = sc->opts[sc->pc];
		  if (cell_optimize(sc, cddr(expr)))
		    {
		      q_call(opc).fp = opt_p_pip_sff;
		      q_func2(opc).fi = q_func2_arg(opc).q_call(o1).fi;
		      q_func3(opc).fp = q_func3_arg(opc).q_call(o1).fp;
		      return_true(sc, expr);
		    }}
	      return_false(sc, expr);
	    }
	  if (is_quoted_symbol(sc, index))
	    {
	      if (is_symbol(value))
		{
		  const s7_pointer val_slot = opt_simple_symbol(sc, value);
		  if (val_slot)
		    {
		      q_arg2(opc).p = cadr(index);
		      q_arg3(opc).p = val_slot;
		      q_call(opc).fp = opt_p_ppp_scs;
		      if ((is_let(obj)) && (q_func(opc).p_ppp_f == let_set_1))
			use_pps_slot_set(sc, opc, obj, cadr(index), val_slot);
		      return_true(sc, expr);
		    }}
	      if ((!is_pair(value)) && (is_let(obj)) && (q_func(opc).p_ppp_f == let_set_1) &&
		  (use_ppc_slot_set(sc, opc, obj, cadr(index), value)))
		return_true(sc, expr);
	    }
	  o1 = sc->opts[sc->pc];
	  if (cell_optimize(sc, cdr(target)))
	    {
	      opt_info *o2;
	      if (is_symbol(value))
		{
		  const s7_pointer val_slot = opt_simple_symbol(sc, value);
		  if (val_slot)
		    {
		      q_arg2(opc).p = val_slot;
		      q_call(opc).fp = opt_p_ppp_sfs;
		      q_func1_arg(opc).o1 = o1;
		      q_func1(opc).fp = q_call(o1).fp;
		      return_true(sc, expr);
		    }}
	      o2 = sc->opts[sc->pc];
	      if (cell_optimize(sc, cddr(expr)))
		{
		  q_call(opc).fp = opt_p_ppp_sff;
		  if ((is_let(obj)) && (is_quoted_symbol(sc, index)) && (q_func(opc).p_ppp_f == let_set_1) && /* (set! (L3 'x) (+ (L3 'x) 1)) */
		      (use_ppf_slot_set(sc, opc, obj, cadr(index))))
		    {
		      q_func1_arg(opc).o1 = o2;
		      q_func1(opc).fp = q_func1_arg(opc).q_call(o1).fp;
		      return_true(sc, expr);
		    }
		  q_func2_arg(opc).o1 = o1;
		  q_func2(opc).fp = q_call(o1).fp;
		  q_func3_arg(opc).o1 = o2;
		  q_func3(opc).fp = q_call(o2).fp;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}


/* -------- cell_begin -------- */
#define q_begin_arg(o, i) o->v[i + 2]

static s7_pointer opt_begin_p(opt_info *o)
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

static s7_pointer opt_begin_p_1(opt_info *o)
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

static bool opt_cell_begin(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  opt_info *opc;
  s7_pointer p = cdr(expr);
  if (len > (num_vunions - 3)) return_false(sc, expr);
  opc = alloc_opt_info(sc);
  for (int32_t i = 0; is_pair(p); i++, p = cdr(p))
    {
      opt_info *start = sc->opts[sc->pc];
      if (!cell_optimize(sc, p))
	return_false(sc, expr);
      if (is_pair(cdr(p)))
	oo_idp_nr_fixup(start);
      q_begin_arg(opc, i).o1 = start;
    }
  q_arg1(opc).i = len - 2;
  if (len == 3)
    {
      q_call(opc).fp = opt_begin_p_1;
      q_func1_arg(opc).o1 = q_begin_arg(opc, 1).o1;
      q_func1(opc).fp = q_begin_arg(opc, 2).q_call(o1).fp;
      q_func(opc).fp = q_begin_arg(opc, 0).q_call(o1).fp;
    }
  else q_call(opc).fp = opt_begin_p;
  return_true(sc, expr);
}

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

static s7_pointer opt_when_p(opt_info *o)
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

static s7_pointer opt_when_p_1(opt_info *o)
{
  opt_info *o1;
  if (!q_when_test_call(o))
    return(o->sc->unspecified);
  o1 = q_when_body(o, 0).o1;
  return(q_call(o1).fp(o1));
}

static s7_pointer opt_unless_p(opt_info *o)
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

static bool opt_cell_when(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  s7_pointer p;
  int32_t k;
  opt_info *opc;
  if (len > (num_vunions - 6))
    return_false(sc, expr);
  opc = alloc_opt_info(sc);
  q_when_test_arg(opc).o1 = sc->opts[sc->pc];
  if (!bool_optimize(sc, cdr(expr)))
    return_false(sc, expr);
  for (k = 0, p = cddr(expr); is_pair(p); k++, p = cdr(p))
    {
      opt_info *start = sc->opts[sc->pc];
      if (!cell_optimize(sc, p))
	return_false(sc, expr);
      if (is_pair(cdr(p)))
	oo_idp_nr_fixup(start);
      q_when_body(opc, k).o1 = start;
    }
  q_when_test_func(opc).fb = q_when_test_arg(opc).q_call(o1).fb;
  q_when_body_len(opc).i = len - 2;
  if (car(expr) == sc->when_symbol)
    {
      if (len == 3) /* 1 expr */
	q_call(opc).fp = opt_when_p_1;
      else
	if (len == 4) /* 2 exprs */
	  {
	    q_call(opc).fp = opt_when_p_2;
	    q_when_p2_arg(opc).o1 = q_when_body(opc, 1).o1;            /* make room... */
	    q_when_p2_func(opc).fp = q_when_p2_arg(opc).q_call(o1).fp; /* order matters */
	    q_when_p1_func(opc).fp = q_when_p1_arg(opc).q_call(o1).fp; /* also q_when_body(opc, 0) */
	  }
	else q_call(opc).fp = opt_when_p;
    }
  else q_call(opc).fp = (len == 3) ? opt_unless_p_1 : opt_unless_p;
  return_true(sc, expr);
}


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

static s7_pointer opt_cond(opt_info *top)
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

static s7_pointer opt_cond_1(opt_info *o) {return((q_b_func1_call(o)) ? cond_value(q_cond_val1(o).o1) : o->sc->unspecified);} /* cond as when */
s7_pointer opt_cond_1b(opt_info *o) {return((q_func1_arg(o).q_temp(o1).fp(q_func1_arg(o).o1) != o->sc->F) ? cond_value(q_cond_val1(o).o1) : o->sc->unspecified);}

static s7_pointer opt_cond_2(opt_info *o)  /* 2 branches, results 1 expr, else */
{
  opt_info *o1 = (q_b_func1_call(o)) ? q_cond_val1(o).o1 : q_cond_val2(o).o1;
  return(q_call(o1).fp(o1));
}

static bool opt_cell_cond(s7_scheme *sc, s7_pointer expr)
{
  /* top-v[1].i is end index, clause-v[3].i is end of current clause, clause-v[1].i = clause result len */
  s7_pointer last_clause = NULL;
  int32_t branches = 0, max_blen = 0;
  opt_info *top = alloc_opt_info(sc);
  const int32_t start_pc = sc->pc;
  for (s7_pointer clauses = cdr(expr); is_pair(clauses); clauses = cdr(clauses), branches++)
    {
      opt_info *opc;
      s7_pointer clause = car(clauses), cp;
      int32_t blen;
      if ((branches >= (num_vunions - q_cond_o1)) ||
	  (!is_pair(clause)) ||
	  (!is_pair(cdr(clause))) || /* leave the test->result case for later */
	  (cadr(clause) == sc->feed_to_symbol))
	return_false(sc, clause);

      last_clause = clause;
      q_cond(top, branches).o1 = sc->opts[sc->pc];
      opc = alloc_opt_info(sc);
      q_func1_arg(opc).o1 = sc->opts[sc->pc];
      if (!bool_optimize(sc, clause))
	return_false(sc, clause);

      for (blen = 0, cp = cdr(clause); is_pair(cp); blen++, cp = cdr(cp))
	{
	  if (blen >= num_vunions - q_cond_clause_o1)
	    return_false(sc, cp);
	  q_cond_clause(opc, blen).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, cp))
	    return_false(sc, cp);
	}
      if (!is_null(cp))
	return_false(sc, cp);
      q_arg1(opc).i = blen;
      if (max_blen < blen) max_blen = blen;
      q_call(opc).fp = opt_cond; /* a placeholder */
    }
  if (branches == 1)
    {
      opt_info *o1 = sc->opts[start_pc + 1];
      q_call(top).fp = (q_call(o1).fb == p_to_b) ? opt_cond_1b : opt_cond_1;
      q_func1_arg(top).o1 = o1;
      q_func1(top).fb = q_call(o1).fb;
      q_cond_val1(top).o1 = sc->opts[start_pc];
      return_true(sc, expr);
    }
  if (branches == 2)
    {
      if ((max_blen == 1) &&
	  ((car(last_clause) == sc->T) ||
	   ((car(last_clause) == sc->else_symbol) && (is_global(sc->else_symbol)))))
	{
	  opt_info *o1;
	  q_cond_val1(top).o1 = q_cond(top, 0).q_cond_clause(o1, 0).o1;
	  q_cond_val2(top).o1 = q_cond(top, 1).q_cond_clause(o1, 0).o1;
	  o1 = sc->opts[start_pc + 1];
	  q_func1_arg(top).o1 = o1;
	  q_func1(top).fb = q_call(o1).fb;
	  q_call(top).fp = opt_cond_2;
	  return_true(sc, expr);
	}}
  q_arg2(top).i = branches;
  q_call(top).fp = opt_cond;
  return_true(sc, expr);
}

/* -------- cell_and|or -------- */
#define q_or_clause(o, i) o->v[i + 3]

static s7_pointer opt_and_pp(opt_info *o) {return((q_p_func2_call(o) == o->sc->F) ? o->sc->F : q_p_func3_call(o));}

static s7_pointer opt_and_any_p(opt_info *o)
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

static s7_pointer opt_or_pp(opt_info *o)
{
  s7_pointer val = q_p_func2_call(o);
  return((val != o->sc->F) ? val : q_p_func3_call(o));
}

static s7_pointer opt_or_any_p(opt_info *o)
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

static bool opt_cell_and(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  opt_info *opc = alloc_opt_info(sc);
  if (len == 3)
    {
      q_call(opc).fp = ((car(expr) == sc->or_symbol) ? opt_or_pp : opt_and_pp);
      q_func2_arg(opc).o1 = sc->opts[sc->pc];
      if (!cell_optimize(sc, cdr(expr)))
	return_false(sc, expr);
      q_func2(opc).fp = q_func2_arg(opc).q_call(o1).fp;
      q_func3_arg(opc).o1 = sc->opts[sc->pc];
      if (!cell_optimize(sc, cddr(expr)))
	return_false(sc, expr);
      q_func3(opc).fp = q_func3_arg(opc).q_call(o1).fp;
      return_true(sc, expr);
    }
  if ((len > 1) && (len < (num_vunions - 4)))
    {
      s7_pointer p = cdr(expr);
      q_arg1(opc).i = (len - 1);
      q_call(opc).fp = ((car(expr) == sc->or_symbol) ? opt_or_any_p : opt_and_any_p);
      for (int32_t i = 0; is_pair(p); i++, p = cdr(p))
	{
	  q_or_clause(opc, i).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, p))
	    return_false(sc, expr);
	}
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

/* -------- cell_if -------- */
s7_pointer opt_if_bp(opt_info *o) {return((q_func(o).fb(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);}
static s7_pointer opt_if_b7p(opt_info *o) {return((opt_b_7p_f(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);} /* expanded not faster */
static s7_pointer opt_if_nbp(opt_info *o) {return((q_b_func1_call(o)) ? o->sc->unspecified : q_p_func2_call(o));}
static s7_pointer opt_if_bp_and(opt_info *o) {return((opt_and_bb(q_arg2(o).o1)) ? q_p_func1_call(o) : o->sc->unspecified);}

static s7_pointer opt_if_bp_pb(opt_info *o) /* p_to_b at outer, p_to_b expanded and moved to o[3] */
{
  return((q_func(o).fp(q_arg2(o).o1) != o->sc->F) ? q_p_func1_call(o) : o->sc->unspecified);
}

static s7_pointer opt_if_bp_ii_fc(opt_info *o)
{
  return((q_func(o).b_ii_f(q_i_func2_call(o), q_arg2(o).i)) ? q_p_func1_call(o) : o->sc->unspecified);
}

static s7_pointer opt_if_nbp_s(opt_info *o)
{
  return((q_func(o).b_p_f(slot_value(q_arg2(o).p))) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_nbp_sc(opt_info *o)    /* b_pp_sc */
{
  return((q_func(o).b_pp_f(slot_value(q_arg2(o).p), q_arg3(o).p)) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_nbp_7sc(opt_info *o)   /* b_7pp_sc */
{
  return((q_func(o).b_7pp_f(o->sc, slot_value(q_arg2(o).p), q_arg3(o).p)) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_nbp_ss(opt_info *o)    /* b_ii_ss */
{
  return((q_func(o).b_ii_f(integer(slot_value(q_arg2(o).p)), integer(slot_value(q_arg3(o).p)))) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_num_eq_ii_ss(opt_info *o)  /* b_ii_ss */
{
  return((integer(slot_value(q_arg2(o).p)) == integer(slot_value(q_arg3(o).p))) ? o->sc->unspecified : q_p_func2_call(o));
}

s7_pointer opt_if_nbp_fs(opt_info *o)    /* b_pi_fs */
{
  return((q_func4(o).b_pi_f(o->sc, q_p_func1_call(o), integer(slot_value(q_arg1(o).p)))) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_nbp_sf(opt_info *o)    /* b_pp_sf */
{
  return((q_func(o).b_pp_f(slot_value(q_arg1(o).p), q_p_func1_call(o))) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_nbp_7sf(opt_info *o)   /* b_7pp_sf */
{
  return((q_func(o).b_7pp_f(o->sc, slot_value(q_arg1(o).p), q_p_func1_call(o))) ? o->sc->unspecified : q_p_func2_call(o));
}

static s7_pointer opt_if_bpp(opt_info *o) {return((q_b_func1_call(o)) ? q_p_func3_call(o) : q_p_func2_call(o));}
static s7_pointer opt_if_bpp_bit(opt_info *o) {return((opt_b_7ii_sc_bit(q_func1_arg(o).o1)) ? q_p_func3_call(o) : q_p_func2_call(o));}

static bool opt_cell_if(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  opt_info *opc = alloc_opt_info(sc);
  opt_info *bop = sc->opts[sc->pc];
  if (len == 3)
    {
      if ((is_proper_list_2(sc, cadr(expr))) && /* (not arg) */
	  (caadr(expr) == sc->not_symbol))
	{
	  if (bool_optimize(sc, cdadr(expr)))
	    {
	      opt_info *top = sc->opts[sc->pc];
	      if (cell_optimize(sc, cddr(expr)))
		{
		  q_func2_arg(opc).o1 = top;
		  q_func2(opc).fp = q_call(top).fp;
		  if (q_call(bop).fb == opt_b_p_s)
		    {
		      q_func(opc).b_p_f = q_func(bop).b_p_f;
		      q_arg2(opc).p = q_arg1(bop).p;
		      q_call(opc).fp = opt_if_nbp_s;
		      return_true(sc, expr);
		    }
		  if ((q_call(bop).fb == opt_b_pi_fs) || (q_call(bop).fb == opt_b_pi_fs_num_eq))
		    {
		      q_func4(opc).b_pi_f = q_func4(bop).b_pi_f;
		      q_arg1(opc).p = q_arg1(bop).p;
		      q_func1_arg(opc).o1 = q_func2_arg(bop).o1;
		      q_func1(opc).fp = q_func2(bop).fp;
		      q_call(opc).fp = opt_if_nbp_fs;
		      return_true(sc, expr);
		    }
		  if ((q_call(bop).fb == opt_b_pp_sf) ||
		      (q_call(bop).fb == opt_b_7pp_sf))
		    {
		      q_func1_arg(opc).o1 = q_func2_arg(bop).o1;
		      q_func1(opc).fp = q_func2(bop).fp;
		      if (q_call(bop).fb == opt_b_pp_sf)
			{
			  q_func(opc).b_pp_f = q_func(bop).b_pp_f;
			  q_call(opc).fp = opt_if_nbp_sf;
			}
		      else
			{
			  q_func(opc).b_7pp_f = q_func(bop).b_7pp_f;
			  q_call(opc).fp = opt_if_nbp_7sf;
			}
		      q_arg1(opc).p = q_arg1(bop).p;
		      return_true(sc, expr);
		    }
		  if ((q_call(bop).fb == opt_b_pp_sc) ||
		      (q_call(bop).fb == opt_b_7pp_sc))
		    {
		      if (q_call(bop).fb == opt_b_pp_sc)
			{
			  q_func(opc).b_pp_f = q_func(bop).b_pp_f;
			  q_call(opc).fp = opt_if_nbp_sc;
			}
		      else
			{
			  q_func(opc).b_7pp_f = q_func(bop).b_7pp_f;
			  q_call(opc).fp = opt_if_nbp_7sc;
			}
		      q_arg2(opc).p = q_arg1(bop).p;
		      q_arg3(opc).p = q_arg2(bop).p;
		      return_true(sc, expr);
		    }
		  if ((q_call(bop).fb == opt_b_ii_ss) ||     (q_call(bop).fb == opt_b_ii_ss_eq) ||
		      (q_call(bop).fb == opt_b_ii_ss_lt) ||  (q_call(bop).fb == opt_b_ii_ss_gt) ||
		      (q_call(bop).fb == opt_b_ii_ss_leq) || (q_call(bop).fb == opt_b_ii_ss_geq))
		    {
		      q_func(opc).b_ii_f = q_func(bop).b_ii_f;
		      q_arg2(opc).p = q_arg1(bop).p;
		      q_arg3(opc).p = q_arg2(bop).p;
		      q_call(opc).fp = (q_func(opc).b_ii_f == num_eq_b_ii) ? opt_if_num_eq_ii_ss : opt_if_nbp_ss;
		      return_true(sc, expr);
		    }
		  q_func1_arg(opc).o1 = bop;
		  q_func1(opc).fb = q_call(bop).fb;
		  q_call(opc).fp = opt_if_nbp;
		  return_true(sc, expr);
		}}}
      else
	if (bool_optimize(sc, cdr(expr)))
	  {
	    opt_info *top = sc->opts[sc->pc];
	    if (cell_optimize(sc, cddr(expr)))
	      {
		q_arg2(opc).o1 = bop;
		q_func1_arg(opc).o1 = top;
		q_func1(opc).fp = q_call(top).fp;
		if (q_call(bop).fb == p_to_b)
		  {
		    q_call(opc).fp = opt_if_bp_pb;
		    q_func(opc).fp = q_temp(bop).fp;
		    return_true(sc, expr);
		  }
		if (q_call(bop).fb == opt_b_ii_fc)
		  {
		    q_arg2(opc).i = q_arg2(bop).i;
		    q_func(opc).b_ii_f = q_func(bop).b_ii_f;
		    q_func2(opc).fi = q_func2(bop).fi;
		    q_func2_arg(opc).o1 = q_func2_arg(bop).o1;
		    q_call(opc).fp = opt_if_bp_ii_fc;
		    return_true(sc, expr);
		  }
		q_call(opc).fp = (q_call(bop).fb == opt_b_7p_f) ? opt_if_b7p : ((q_call(bop).fb == opt_and_bb) ? opt_if_bp_and : opt_if_bp);
		q_func(opc).fb = q_call(bop).fb;
		return_true(sc, expr);
	      }}
      return_false(sc, expr);
    }
  if (len == 4)
    {
      if (bool_optimize(sc, cdr(expr)))
	{
	  opt_info *top = sc->opts[sc->pc];
	  if (cell_optimize(sc, cddr(expr)))
	    {
	      opt_info *o3 = sc->opts[sc->pc];
	      q_call(opc).fp = (q_call(bop).fb == opt_b_7ii_sc_bit) ? opt_if_bpp_bit : opt_if_bpp;
	      if (cell_optimize(sc, cdddr(expr)))
		{
		  q_func1_arg(opc).o1 = bop;
		  q_func1(opc).fb = q_call(bop).fb;
		  q_func3_arg(opc).o1 = top;
		  q_func3(opc).fp = q_call(top).fp;
		  q_func2_arg(opc).o1 = o3;
		  q_func2(opc).fp = q_call(o3).fp;
		  return_true(sc, expr);
		}}}}
  return_false(sc, expr);
}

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

static s7_pointer opt_case(opt_info *o)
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

static bool opt_cell_case(s7_scheme *sc, s7_pointer expr)
{
  /* top-v[1].i is end index, clause-v[3].i is end of current clause, clause-v[1].i = clause result len */
  s7_pointer p;
  int32_t ctr;
  opt_info *top = alloc_opt_info(sc);
  q_case_selector(top).o1 = sc->opts[sc->pc];
  if (!cell_optimize(sc, cdr(expr))) /* selector */
    return_false(sc, expr);
  for (ctr = q_case_start, p = cddr(expr); (is_pair(p)) && (ctr < num_vunions); ctr++, p = cdr(p))
    {
      opt_info *opc;
      s7_pointer clause = car(p), cp;
      int32_t blen;
      if ((!is_pair(clause)) ||
	  ((!is_pair(car(clause))) && (car(clause) != sc->else_symbol)) ||
	  (!is_pair(cdr(clause))) ||
	  (cadr(clause) == sc->feed_to_symbol))
	return_false(sc, clause);

      opc = alloc_opt_info(sc);
      q_case(top, ctr).o1 = opc;
      if (car(clause) == sc->else_symbol)
	{
	  if (!is_null(cdr(p)))
	    return_false(sc, clause);
	  q_case_clause_keys(opc).p = sc->else_symbol;
	}
      else
	{
	  if (!s7_is_proper_list(sc, car(clause)))
	    return_false(sc, clause);
	  q_case_clause_keys(opc).p = car(clause);
	}

      for (blen = 0, cp = cdr(clause); (is_pair(cp)) && (blen < q_max_case_clauses); blen++, cp = cdr(cp))
	{
	  q_case_clause(opc, blen).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, cp))
	    return_false(sc, cp);
	}
      if (!is_null(cp))
	return_false(sc, cp);
      q_arg1(opc).i = blen;
      q_call(opc).fp = opt_case; /* just a placeholder I hope */
    }
  if (!is_null(p))
    return_false(sc, p);
  q_arg1(top).i = ctr;
  q_call(top).fp = opt_case;
  return_true(sc, expr);
}

/* -------- cell_let_temporarily -------- */

#define q_let_temp_o1 5
#define q_let_temp(o, i)        o->v[i + q_let_temp_o1]
#define q_let_temp_old_value(o) o->v[3]
#define q_let_temp_new_value(o) o->v[4]

static s7_pointer opt_let_temporarily(opt_info *o)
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

static bool opt_cell_let_temporarily(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  s7_pointer vars;
  if (len <= 2) return_false(sc, expr);
  vars = cadr(expr);
  if ((len < (num_vunions - q_let_temp_o1)) &&
      (is_proper_list_1(sc, vars)) &&       /* just one var for now */
      (is_proper_list_2(sc, car(vars))) &&  /*   and var is (sym val) */
      (is_symbol(caar(vars))) &&
      (!is_immutable_symbol(caar(vars))) &&
      (!is_syntactic_symbol(caar(vars))))
    {
      s7_pointer p;
      opt_info *opc = alloc_opt_info(sc);
      q_arg1(opc).p = s7_t_slot(sc, caaadr(expr));
      if (!is_slot(q_arg1(opc).p)) return_false(sc, expr);
      q_let_temp_new_value(opc).o1 = sc->opts[sc->pc];
      if (!cell_optimize(sc, cdaadr(expr)))
	return_false(sc, expr);

      p = cddr(expr);
      for (int32_t i = 0; is_pair(p); i++, p = cdr(p))
	{
	  q_let_temp(opc, i).o1 = sc->opts[sc->pc];
	  if (!cell_optimize(sc, p))
	    return_false(sc, expr);
	}
      q_arg2(opc).i = len - 2;
      q_call(opc).fp = opt_let_temporarily;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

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

static s7_pointer opt_do_any(opt_info *o)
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

static s7_pointer opt_do_step_1(opt_info *o)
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

static s7_pointer opt_do_step_i(opt_info *o)
{
  /* 1 stepper (multi inits perhaps), 1 body expr, 1 return-expr */
  /*   (do ((sum 0.0) (k 0 (+ k 1))) ((= k size) (set! (C i j) sum)) (set! sum (+ sum (* (A i k) (B k j))))) */
  opt_info *o1;
  opt_info *ostart = do_any_test(o);
  opt_info *ostep = do_stepper_opt(o);
  const opt_info *inits = do_any_inits(o);
  opt_info *body = do_any_body(o);
  s7_pointer (*fp)(opt_info *o) = q_call(body).fp;
  s7_pointer slot, result, stepper = NULL, si;
  s7_scheme *sc = o->sc;
  s7_int end, incr;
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
  end = integer(slot_value(q_arg2(ostart).p));
  incr = q_arg2(ostep).i;
  si = make_mutable_integer(sc, integer(slot_value(q_arg1(ostart).p)));
  if (stepper) slot_set_value(stepper, si);
  if (fp == opt_set_p_d_f_sf_add) /* ok since used only if body has one expr */
    {
      fp = opt_set_p_d_fm_sf_add;
      slot_set_value(q_arg1(body).p, make_mutable_real(sc, real(slot_value(q_arg1(body).p))));
    }
  while (integer(si) != end)
    {
      fp(body);
      integer(si) += incr;
    }
  clear_mutable_integer(si);
  if (fp == opt_set_p_d_fm_sf_add)
    clear_mutable_number(slot_value(q_arg1(body).p));
  o1 = do_any_results(o);
  result = q_call(o1).fp(o1);
  unstack_gc_protect(sc);
  set_curlet(sc, old_let);
  return(result);
}

#define do_no_vars_test(o) o->v[6].o1
#define do_no_vars_body(o) o->v[7].o1

static s7_pointer opt_do_no_vars(opt_info *o)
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

static s7_pointer opt_do_1(opt_info *o)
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

static s7_pointer opt_do_n(opt_info *o)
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

static s7_pointer opt_do_times(opt_info *o)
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

static s7_pointer opt_do_list_simple(opt_info *o)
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

static s7_pointer opt_do_very_simple(opt_info *o)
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

static s7_pointer opt_do_prepackaged(opt_info *o)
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

static s7_pointer opt_do_dpnr(opt_info *o)
{
  opt_info *o1 = do_any_body(o);
  s7_pointer vp = do_prepack_stepper(o);
  s7_int end = do_prepack_end(o);
  s7_double (*f)(opt_info *o) = q_temp(o1).fd;
  while (integer(vp) < end) {f(o1); integer(vp)++;}
  return(NULL);
}

static s7_pointer opt_do_ipnr(opt_info *o)
{
  opt_info *o1 = do_any_body(o);
  s7_pointer vp = do_prepack_stepper(o);
  s7_int end = do_prepack_end(o);
  s7_int (*f)(opt_info *o) = q_temp(o1).fi;
  while (integer(vp) < end) {f(o1); integer(vp)++;}
  return(NULL);
}

static bool stop_is_safe(s7_scheme *sc, s7_pointer stop, s7_pointer body)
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

static bool all_integers(s7_scheme *sc, s7_pointer expr)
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

static bool all_floats(s7_scheme *sc, s7_pointer expr)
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

static bool opt_cell_do(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  opt_info *opc;
  s7_pointer endp, let = NULL;
  const s7_pointer old_let = sc->curlet;
  const s7_pointer vars = (is_pair(cdr(expr))) ? cadr(expr) : sc->nil;
  const int32_t body_len = len - 3;
  int32_t var_len, body_index, step_len, return_exprs, step_pc, init_pc, end_test_pc;
  bool has_set = false;
  opt_info *init_o[num_vunions], *step_o[num_vunions], *body_o[num_vunions], *return_o[num_vunions];
#if S7_DEBUGGING
  for (int32_t i = 0; i < num_vunions; i++)
    {
      body_o[i] = NULL;
      init_o[i] = NULL;
      step_o[i] = NULL;
      return_o[i] = NULL;
    }
#endif

  if (len < 3) return_false(sc, expr);
  if (body_len > num_vunions) return_false(sc, expr);
  if (!s7_is_proper_list(sc, vars)) return_false(sc, expr);
  var_len = proper_list_length(vars);
  step_len = var_len;
  endp = caddr(expr);
  if (!is_pair(endp)) return_false(sc, expr);
  if ((is_pair(vars)) && (is_pair(car(vars))) && (is_pair(cdar(vars))) && (is_pair(cddar(vars)))) /* expr is the do form */
    {
      const s7_pointer old_code = sc->code;
      sc->code = expr; /* the do form here could be totally messed up: e.g. (do () '2) in s7test */
      if (!do_passes_safety_check(sc, cdddr(expr), caar(vars), vars, &has_set))
	{
	  sc->code = old_code;
	  if (DO_PRINT) fprintf(stderr, "%s[%d]: return(false) because do_passes_safety_check is unhappy: %s\n", __func__, __LINE__, display(expr));
	  return_false(sc, expr);
	}
      sc->code = old_code;
    }

  opc = alloc_opt_info(sc);
  let = inline_make_let(sc, sc->curlet);
  push_stack(sc, OP_GC_PROTECT, old_let, let);

  /* the vars have to be added to the let before evaluating the inits
   *    else symbol_id can be > let_id (see "(test (do ((i (do ((i (do ((i 0 (+ i 1)))...")
   */
  begin_small_symbol_set(sc);
  for (s7_pointer p = vars; is_pair(p); p = cdr(p))
    {
      const s7_pointer var = car(p);
      if ((is_pair(var)) &&
	  (is_symbol(car(var))) &&
	  (is_pair(cdr(var))))
	{
	  const s7_pointer sym = car(var);
	  if (is_constant_symbol(sc, sym))
	    {end_small_symbol_set(sc); return_false(sc, expr);}
	  if (symbol_is_in_small_symbol_set(sc, sym))
	    syntax_error_nr(sc, "duplicate identifier in do: ~A", 30, var);
	  add_symbol_to_small_symbol_set(sc, sym);
	  add_slot(sc, let, sym, sc->undefined);
	}
      else {end_small_symbol_set(sc); return_false(sc, expr);}
    }
  end_small_symbol_set(sc);
  if (is_not_slot_end(let_slots(let)))
    let_set_slots(let, reverse_slots(let_slots(let)));

  /* inits */
  {
    s7_pointer slot = let_slots(let);
    init_pc = sc->pc;
    {
      s7_pointer p = vars;
      for (int32_t k = 0; (is_pair(p)) && (k < num_vunions); k++, p = cdr(p), slot = next_slot(slot))
	{
	  const s7_pointer var = car(p);
	  init_o[k] = sc->opts[sc->pc];
	  if (!cell_optimize(sc, cdr(var))) /* opt init in outer let */
	    return_false(sc, expr);
	  if (is_pair(cddr(var)))
	    {
	      set_has_stepper(slot);
	      if (!is_null(cdddr(var)))
		return_false(sc, expr);
	    }
	  else
	    {
	      step_len--;
	      if (!is_null(cddr(var)))
		return_false(sc, expr);
	    }
	  /* we can't use slot_set_value(slot, q_call(init_o[k]).fp(init_o[k])) to get the init value here: it might involve side-effects,
	   *   and in some contexts might access variables that aren't set up yet.  So, we kludge around...
	   */
	  if (is_symbol(cadr(var)))
	    slot_set_value(slot, slot_value(s7_t_slot(sc, cadr(var))));
	  else
	    if (!is_pair(cadr(var)))
	      slot_set_value(slot, cadr(var));
	    else
	      if (is_proper_quote(sc, cadr(var)))
		slot_set_value(slot, cadadr(var));
	      else
		{
		  s7_pointer sf = lookup_checked(sc, caadr(var));
		  if (is_c_function(sf))
		    {
		      s7_pointer sig = c_function_signature(sf);
		      if (is_pair(sig))
			{
			  if ((car(sig) == sc->is_integer_symbol) ||
			      ((is_pair(car(sig))) &&
			       (direct_memq(sc->is_integer_symbol, car(sig)))) ||
			      (all_integers(sc, cadr(var))))
			    slot_set_value(slot, int_zero);
			  else
			    if ((car(sig) == sc->is_float_symbol) ||
				((is_pair(car(sig))) &&
				 (direct_memq(sc->is_float_symbol, car(sig)))) ||
				(all_floats(sc, cadr(var))))
			      slot_set_value(slot, real_zero);
			  /* need for stepper too -- how does it know (+ x 0.1) is float? try (i 0 (floor (+ i 1))) etc */
			}}}}}
    set_curlet(sc, let);
    for (s7_pointer p = vars; is_pair(p); p = cdr(p))
      {
	const s7_pointer var = car(p);
	if (is_pair(cddr(var)))
	  {
	    s7_pointer init_type = opt_arg_type(sc, cdr(var));
	    if (((init_type == sc->is_integer_symbol) ||
		 (init_type == sc->is_float_symbol)) &&
		(opt_arg_type(sc, cddr(var)) != init_type))
	      {
		unstack_gc_protect(sc); /* not pop_stack! */
		set_curlet(sc, old_let);
		return_false(sc, expr);
	      }}}}

  /* end test */
  end_test_pc = sc->pc;
  if (!bool_optimize_nw(sc, endp))
    {
      unstack_gc_protect(sc); /* not pop_stack! */
      set_curlet(sc, old_let);
      return_false(sc, expr);
    }
  {
    const s7_pointer stop = car(endp);
    if ((is_proper_list_3(sc, stop)) &&
	((car(stop) == sc->num_eq_symbol) || (car(stop) == sc->geq_symbol) || (car(stop) == sc->gt_symbol)) &&
	(is_symbol(cadr(stop))) &&
	((is_t_integer(caddr(stop))) || (is_symbol(caddr(stop)))))
      {
	const s7_pointer stop_slot = (is_symbol(caddr(stop))) ? opt_integer_symbol(sc, caddr(stop)) : sc->nil;
	if (stop_slot)
	  {
	    s7_int lim = (is_slot(stop_slot)) ? integer(slot_value(stop_slot)) : integer(caddr(stop));
	    bool set_stop = false;
	    if (car(stop) == sc->gt_symbol) lim++;
	    for (s7_pointer p = vars, slot = let_slots(let); is_pair(p); p = cdr(p), slot = next_slot(slot))
	      {
		/* this could be put off until it is needed (ref/set), but this code is not called much
		 *    another choice: go from init downto 0: init is lim
		 */
		if (slot_symbol(slot) == cadr(stop))
		  set_stop = true; /* don't overrule this decision below */
		if (has_stepper(slot))
		  {
		    const s7_pointer var = car(p), step = caddr(var);
		    if ((is_t_integer(slot_value(slot))) &&
			(is_pair(step)) &&
			(is_pair(cdr(step))) &&
			(car(var) == cadr(stop)) &&
			(car(var) == cadr(step)) &&
			((car(stop) != sc->num_eq_symbol) || /* else > protects at least the top */
			 ((caddr(step) == int_one) && (car(step) == sc->add_symbol))))
		      {
			set_has_loop_end(slot);
			slot_set_value(slot, make_mutable_integer(sc, integer(slot_value(slot))));
			set_loop_end(slot, lim);
		      }}}

	    if (!set_stop)
	      {
		const s7_pointer slot2 = opt_integer_symbol(sc, cadr(stop));
		if ((slot2) &&
		    (stop_is_safe(sc, cadr(stop), cddr(expr)))) /* b_fft in tfft.scm */
		  {
		    set_has_loop_end(slot2);
		    set_loop_end(slot2, lim);
		  }}}}}

  /* body */
  body_index = sc->pc;
  {
    s7_pointer p = cdddr(expr);
    for (int32_t k = 0; k < len - 3; k++, p = cdr(p)) /* len (from p_syntax_ok)=form length (do <vars> <end> body...) */
      {
	opt_info *start = sc->opts[sc->pc];
	body_o[k] = start;
	sc->do_body_p = car(p); /* a horrible kludge, but I have run out of type bits for pairs */
	/* if (i < 5) opc-v[i + 7].o1 = start; *//* why this? */
	if (!cell_optimize(sc, p))
	  break;
	oo_idp_nr_fixup(start);
      }
    sc->do_body_p = NULL;
    if (!is_null(p))
      {
	unstack_gc_protect(sc);
	set_curlet(sc, old_let);
	return_false(sc, expr);
      }}

  /* we faked up sc->curlet above, so s7_optimize_1 (float_optimize) isn't safe here
   *    this means if clm nested loops get here, they aren't fully optimized -- fallback into dox would be better
   */
  /* steps */
  step_pc = sc->pc;
  {
    s7_pointer p = vars;
    for (int32_t k = 0; is_pair(p); k++, p = cdr(p))
      {
	const s7_pointer var = car(p);
	step_o[k] = sc->opts[sc->pc];
	if ((is_pair(cddr(var))) &&
	    (!cell_optimize(sc, cddr(var))))
	  break;
      }
    if (!is_null(p))
      {
	unstack_gc_protect(sc);
	set_curlet(sc, old_let);
	return_false(sc, expr);
      }}

  /* result */
  if (!is_list(cdr(endp)))
    {
      unstack_gc_protect(sc);
      set_curlet(sc, old_let);
      return_false(sc, expr);
    }
  {
    s7_pointer p = cdr(endp);
    for (return_exprs = 0; (is_pair(p)) && (return_exprs < num_vunions); p = cdr(p), return_exprs++)
      {
	return_o[return_exprs] = sc->opts[sc->pc];
	if (!cell_optimize(sc, p))
	  break;
      }
    if (!is_null(p))
      {
	unstack_gc_protect(sc);
	set_curlet(sc, old_let);
	return_false(sc, expr);
      }}

  do_curlet_unchecked(opc) = T_Let(let);
  do_body_length(opc) = len - 3;
  do_result_length(opc) = return_exprs;
  do_stepper_opt(opc) = sc->opts[step_pc];
  set_curlet(sc, old_let);

  if ((var_len == 0) && (return_exprs == 0))
    {
      opt_info *body;
      do_no_vars_test(opc) = sc->opts[end_test_pc];
      q_call(opc).fp = opt_do_no_vars;
      if (body_len > 0)
	{
	  body = alloc_opt_info(sc);
	  for (int32_t k = 0; k < body_len; k++)
	    do_expr(body, k).o1 = body_o[k];
	  do_no_vars_body(opc) = body;
	}
      return_true(sc, expr);
    }
  do_stepper_safe(opc) = 0;
  if (body_len == 1)
    {
      const s7_pointer expr3 = cadddr(expr); /* 1 expr in body */
      if ((is_pair(expr3)) &&
	  ((is_c_function(car(expr3))) ||     /* (#_sqrt 2.0)?? */
	   (is_safe_setter(car(expr3))) ||    /* (byte-vector-set! iv 1 0) */
	   ((car(expr3) == sc->set_symbol) && /* (set! sum (+ sum 1)) */
	    (cadr(expr3) != caar(vars))) ||   /* caadr: (stepper init ...) */
	   ((car(expr3) == sc->vector_set_symbol) &&
	    (is_null(cddddr(expr3))) &&
	    (is_code_constant(sc, cadddr(expr3))))))
	do_stepper_safe(opc) = 1; /* checked in opt_do_1 */
    }
  if ((var_len != 1) || (step_len != 1) || (return_exprs != 0))
    {
      opt_info *inits;
      q_call(opc).fp = ((step_len == 1) && (body_len == 1) && (return_exprs == 1)) ? opt_do_step_1 : opt_do_any;
      /* (do ((sum 0.0) (k 0 (+ k 1))) ((= k size) (set! (C i j) sum)) (set! sum (+ sum (* (A i k) (B k j))))) tmat */

      do_any_test(opc) = sc->opts[end_test_pc];
      if ((q_call(opc).fp == opt_do_step_1) &&
	  (q_call(do_stepper_opt(opc)).fp == i_to_p) &&
	  (q_temp(do_stepper_opt(opc)).fi == opt_i_ii_sc_add) &&
	  (q_call(do_any_test(opc)).fb == opt_b_ii_ss_eq))
	q_call(opc).fp = opt_do_step_i;

      inits = alloc_opt_info(sc);
      for (int32_t k = 0; k < var_len; k++)
	do_expr(inits, k).o1 = init_o[k];
      do_any_inits(opc) = inits;

      if (q_call(opc).fp == opt_do_any)
	{
	  opt_info *result, *step;
	  opt_info *body = alloc_opt_info(sc);

	  for (int32_t k = 0; k < body_len; k++)
	    do_expr(body, k).o1 = body_o[k];
	  do_any_body(opc) = body;

	  result = alloc_opt_info(sc);
	  for (int32_t k = 0; k < return_exprs; k++)
	    do_expr(result, k).o1 = return_o[k];
	  do_any_results(opc) = result;

	  step = alloc_opt_info(sc);
	  for (int32_t k = 0; k < var_len; k++)
	    do_expr(step, k).o1 = step_o[k];
	  do_any_steps(opc) = step;
	}
      else
	{
	  do_any_body(opc) = sc->opts[body_index];
	  do_any_results(opc) = return_o[0];
	}
      return_true(sc, expr);
    }

  q_call(opc).fp = (body_len == 1) ? opt_do_1 : opt_do_n;
  {
    const s7_pointer ind = caar(vars);
    const s7_pointer ind_step = caddar(vars);
    const s7_pointer end = caaddr(expr);
    if (body_len == 1) /* opt_do_1 */
      do_any_body(opc) = sc->opts[body_index];
    else
      {
	opt_info *body = alloc_opt_info(sc);
	for (int32_t k = 0; k < body_len; k++)
	  do_expr(body, k).o1 = body_o[k];
	do_n_body(opc) = body;
      }
    do_stepper_init(opc) = sc->opts[init_pc];
    do_any_test(opc) = sc->opts[end_test_pc];
    do_any_steps(opc) = sc->opts[step_pc];

    if ((is_pair(end)) &&                      /* (= i len|100) */
	(cadr(end) == ind) &&
	(is_pair(ind_step)))                   /* (+ i 1) */
      {
	/* we can't use loop_end_possible here yet (not set except for op_dox?) */

	if (((car(end) == sc->num_eq_symbol) || (car(end) == sc->geq_symbol)) &&
	    ((is_symbol(caddr(end))) || (is_t_integer(caddr(end)))) &&
	    (is_null(cdddr(end))) &&
	    (car(ind_step) == sc->add_symbol) &&
	    (cadr(ind_step) == ind) &&
	    (caddr(ind_step) == int_one) &&
	    (is_null(cdddr(ind_step))) &&
	    (do_passes_safety_check(sc, cdddr(expr), ind, vars, &has_set)))
	  {
	    const s7_pointer slot = let_slots(let);
	    let_set_dox_slot1(let, slot);
	    let_set_dox_slot2_unchecked(let, (is_symbol(caddr(end))) ? s7_t_slot(sc, caddr(end)) : sc->undefined); /* undefined_slot? */
	    slot_set_value(slot, make_mutable_integer(sc, integer(slot_value(slot))));
	    /* do_body_start(opc).i = body_index; */ /* start point (sc->pc) for body, apparently never used */
	    if (body_len == 1) /* opt_do_1 */
	      {
		const opt_info *o1 = sc->opts[body_index];
		q_call(opc).fp = opt_do_very_simple;
		if (is_t_integer(caddr(end)))
		  do_end(opc).i = integer(caddr(end));
		if (q_call(o1).fp == d_to_p_nr) /* snd-test: (do ((k 0 (+ k 1))) ((= k N)) (float-vector-set! rl k (read-sample rd))) */
		  {
		    q_call(opc).fp = opt_do_prepackaged;
		    do_dpnr_func(opc).fp = opt_do_dpnr;
		  }
		else
		  if (q_call(o1).fp == i_to_p_nr)
		    {
		      q_call(opc).fp = opt_do_prepackaged;
		      do_dpnr_func(opc).fp = opt_do_ipnr;
		    }}
	    else
	      {
		q_call(opc).fp = opt_do_times;
		if (is_t_integer(caddr(end)))
		  do_times_end(opc).i = integer(caddr(end));
	      }}
	else
	  if ((car(end) == sc->is_null_symbol) &&
	      (is_null(cddr(end))) &&
	      (car(ind_step) == sc->cdr_symbol) &&
	      (cadr(ind_step) == ind) &&
	      (is_null(cddr(ind_step))) &&
	      (body_len == 1) &&
	      (do_passes_safety_check(sc, cdddr(expr), ind, vars, &has_set)))
	    q_call(opc).fp = opt_do_list_simple;
    }}
  return_true(sc, expr);
}

static bool p_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len)
{
  const s7_pointer func = lookup_global(sc, car(expr));
  opcode_t op;
  if (OPT_PRINT) fprintf(stderr, "     p_syntax_ok[%d]: %s\n", __LINE__, display(expr));
  if (!is_syntax(func)) {clear_syntactic(expr); return_false(sc, expr);}
  /* I think this is the only case where we don't precede syntax_opcode with syntactic_symbol checks */
  op = syntax_opcode(func);
  switch (op)
    {
    case OP_QUOTE:  if ((is_pair(cdr(expr))) && (is_null(cddr(expr)))) return(opt_cell_quote(sc, expr)); break;
    case OP_SET:    if (len == 3) return(opt_cell_set(sc, expr));       break;
    case OP_BEGIN:  if (len > 1) return(opt_cell_begin(sc, expr, len)); break;
    case OP_WHEN:
    case OP_UNLESS: if (len > 2) return(opt_cell_when(sc, expr, len));  break;
    case OP_COND:   if (len > 1) return(opt_cell_cond(sc, expr));       break;
    case OP_CASE:   if (len > 2) return(opt_cell_case(sc, expr));       break;
    case OP_AND:
    case OP_OR:     return(opt_cell_and(sc, expr, len));
    case OP_IF:     return(opt_cell_if(sc, expr, len));
    case OP_DO:     return(opt_cell_do(sc, expr, len));
    case OP_LET_TEMPORARILY: return(opt_cell_let_temporarily(sc, expr, len));
    default:
      /* for lambda et al we'd return the new closure, but if unsafe?
       *     let(*) -> make the let -> body (let=99% of cases), could we use do (i.e. do+no steppers+no end!) or let-temp?
       *     with-let -> establish car(args)=let, then body
       *     macroexpand -> return the expansion
       *     define et al -> define + return value
       * map and for-each are not syntax, also call-with*(=exit)
       * also let-temp for vars>1
       */
      break;
    }
  return_false(sc, expr);
}


/* -------------------------------------------------------------------------------- */
static bool float_optimize_1(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer expr = car(form);
  s7_pointer head, s_func, s_slot = NULL;
  s7_int len;
  if (OPT_PRINT) fprintf(stderr, "     float_optimize[%d] %s\n", __LINE__, display(form));

  if (!is_pair(expr)) /* wrap constants/symbols */
    return_bool(sc, opt_float_not_pair(sc, expr), expr);
  head = car(expr);
  len = s7_list_length(sc, expr);
  if (is_symbol(head))
    {
      if ((is_syntactic_symbol(head)) ||
	  (is_syntactic_pair(expr)))
	return_bool(sc, d_syntax_ok(sc, expr, len), expr);

      s_slot = s7_slot(sc, head);
      if (!is_slot(s_slot)) return_false(sc, expr);
      s_func = slot_value(s_slot);
    }
  else
    if (is_c_function(head))
      s_func = head;
    else return_false(sc, expr);

  if (is_c_function(s_func))
    {
      opt_info *opc = alloc_opt_info(sc);
      switch (len)
	{
	case 1:
	  return_bool(sc, d_ok(sc, opc, s_func), expr);
	case 2:                            /* (f v) or (f d): (env e) or (abs x) */
	  return_bool(sc, ((d_d_ok(sc, opc, s_func, expr)) ||
			   (d_v_ok(sc, opc, s_func, expr)) ||
			   (d_p_ok(sc, opc, s_func, expr))), expr);
	case 3:
	  return_bool(sc, ((d_dd_ok(sc, opc, s_func, expr)) ||
			   (d_id_ok(sc, opc, s_func, expr)) ||
			   (d_vd_ok(sc, opc, s_func, expr)) ||
			   (d_pd_ok(sc, opc, s_func, expr)) ||
			   (d_ip_ok(sc, opc, s_func, expr)) ||
			   (d_7pi_ok(sc, opc, s_func, expr))), expr);
	case 4:
	  return_bool(sc, ((d_ddd_ok(sc, opc, s_func, expr)) ||
			   (d_7pid_ok(sc, opc, s_func, expr)) ||
			   (d_vid_ok(sc, opc, s_func, expr)) ||
			   (d_vdd_ok(sc, opc, s_func, expr)) ||
			   (d_7pii_ok(sc, opc, s_func, expr))), expr);
	case 5:
	  return_bool(sc, ((d_dddd_ok(sc, opc, s_func, expr)) ||
			   (d_7piid_ok(sc, opc, s_func, expr)) ||
			   (d_7piii_ok(sc, opc, s_func, expr))), expr);
	case 6:
	  if (d_7piiid_ok(sc, opc, s_func, expr))
	    return_true(sc, expr);
	  /* fall through */

	default:
	  return_bool(sc, d_add_any_ok(sc, opc, expr), expr);
	}}
  else
    {
      if ((is_macro(s_func)) && (!no_cell_opt(form)))
	{
	  const s7_pointer body = closure_body(s_func);
	  if ((is_null(cdr(body))) && (is_pair(car(body))) &&
	      ((caar(body) == sc->list_symbol) || (caar(body) == sc->list_values_symbol) || (is_eq_initial_c_function_data(sc->list_values_symbol, caar(body)))))
	    {
	      const s7_pointer result = s7_macroexpand(sc, s_func, cdar(form));
	      if (result == sc->F) return_false(sc, expr);
	      return(float_optimize(sc, set_plist_1(sc, result)));
	    }}
      if (!s_slot) return_false(sc, expr);
      return_bool(sc, d_implicit_ok(sc, s_slot, expr, len), expr);
    }
  return_false(sc, expr);
}

bool float_optimize(s7_scheme *sc, s7_pointer expr) {return((float_optimize_1(sc, expr)) && (sc->pc < OPTS_SIZE));}
/* combining the sc->pc check into float_optimize_1 (and similarly for the other 3 cases) does not given any speedup */

static bool int_optimize_1(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer expr = car(form);
  s7_pointer head, s_func, s_slot = NULL;
  s7_int len;

  if (OPT_PRINT) fprintf(stderr, "     int_optimize %s\n", display(form));

  if (!is_pair(expr)) /* wrap constants/symbols */
    return_bool(sc, opt_int_not_pair(sc, expr), expr);
  head = car(expr);
  len = s7_list_length(sc, expr);
  if (is_symbol(head))
    {
      if ((is_syntactic_symbol(head)) ||
	  (is_syntactic_pair(expr)))
	return_bool(sc, i_syntax_ok(sc, expr, len), expr);
      s_slot = s7_slot(sc, head);
      if (!is_slot(s_slot)) return_false(sc, expr);
      s_func = slot_value(s_slot);
    }
  else
    if (is_c_function(head))
      s_func = head;
    else return_false(sc, expr);

  if (is_c_function(s_func))
    {
      opt_info *opc = alloc_opt_info(sc);
      switch (len)
	{
	case 2:
	  return_bool(sc, i_idp_ok(sc, opc, s_func, expr), expr);
	case 3:
	  return_bool(sc, ((i_ii_ok(sc, opc, s_func, expr)) ||
			   (i_7pi_ok(sc, opc, s_func, expr))), expr);
	case 4:
	  return_bool(sc, ((i_iii_ok(sc, opc, s_func, expr)) ||
			   (i_7pii_ok(sc, opc, s_func, expr))), expr);
	case 5:
	  {
	    int32_t pstart = sc->pc;
	    if (i_7piii_ok(sc, opc, s_func, expr))
	      return_true(sc, expr);
	    sc->pc = pstart;
	  }
	  /* fall through */
	default:
	  return_bool(sc, (((head == sc->add_symbol) ||
			    (head == sc->multiply_symbol)) &&
			   (i_add_any_ok(sc, opc, expr))), expr);
	}}
  else
    {
#if 0
      /* if (is_closure(s_func)) and body is one expr and safe, we could pull out the body, substitute pars for args, int_optimize that */
      /*    check for simple args and no definers/binders first (can't int-optimize them anyway) */
      if ((is_closure(s_func)) && (is_safe_closure(s_func)) && (!no_cell_opt(form)))
	{
	  const s7_pointer body = closure_body(s_func);
	  if ((is_null(cdr(body))) && (is_pair(car(body))))   /* this hits every test in s7test! */
	    {
	      if (caar(body) != sc->let_symbol)
		fprintf(stderr, "%s[%d]: %s %s\n", __func__, __LINE__, display(body), display(form));
	      /* see s7test (f3 123) -- expansion can lead to funclet confusion -- same in macros? but this would not be int_optimizable */
	      /* timing tests don't get many useful hits */
	    }}
#endif
      if ((is_macro(s_func)) && (!no_cell_opt(form)))
	{
	  const s7_pointer body = closure_body(s_func);
	  if ((is_null(cdr(body))) && (is_pair(car(body))) &&
	      ((caar(body) == sc->list_symbol) || (caar(body) == sc->list_values_symbol) || (is_eq_initial_c_function_data(sc->list_values_symbol, caar(body)))))
	    {
	      s7_pointer result = s7_macroexpand(sc, s_func, cdar(form)); /* cdar(form) = arglist */
	      if (result == sc->F) return_false(sc, expr);
	      return(int_optimize(sc, set_plist_1(sc, result)));
	    }}
      if (!s_slot) return_false(sc, expr);
      return_bool(sc, i_implicit_ok(sc, s_slot, expr, len), expr);
    }
  return_false(sc, expr);
}

bool int_optimize(s7_scheme *sc, s7_pointer expr) {return((int_optimize_1(sc, expr)) && (sc->pc < OPTS_SIZE));}

/* cell_optimize... */
static bool p_2x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart, s7_pointer form)
{
  const s7_pointer sig = c_function_signature(s_func);
  if (is_symbol(cadr(expr)))
    {
      if ((is_pair(sig)) && (is_pair(cdr(sig))) && (is_pair(cddr(sig))) && (caddr(sig) == sc->is_integer_symbol))
	{
	  if (p_pi_ok(sc, opc, s_func, sig, expr))
	    return_true(sc, expr);

	  if ((car(sig) == sc->is_float_symbol) ||
	      (car(sig) == sc->is_real_symbol))
	    {
	      const s7_d_7pi_t func = s7_d_7pi_function(s_func);
	      if (func)
		{
		  sc->pc = pstart - 1;
		  if (float_optimize(sc, form))
		    {
		      q_temp(opc).fd = q_call(opc).fd;
		      q_call(opc).fp = d_to_p;
		      return_true(sc, expr);
		    }}}
	  sc->pc = pstart;
	}}
  {
    const s7_i_ii_t ifunc = s7_i_ii_function(s_func);
    sc->pc = pstart - 1;
    if ((ifunc) &&
	(int_optimize(sc, form)))
      {
	q_temp(opc).fi = q_call(opc).fi;
	q_call(opc).fp = i_to_p;
	if (q_temp(opc).fi == opt_i_ii_ss_add)
	  q_call(opc).fp = opt_p_ii_ss_add;
	return_true(sc, expr);
      }}
  sc->pc = pstart;
  return_bool(sc, ((p_ii_ok(sc, opc, s_func, expr, pstart)) ||
		   (p_dd_ok(sc, opc, s_func, expr, pstart)) ||
		   (p_pp_ok(sc, opc, s_func, expr, pstart)) ||
		   (p_call_pp_ok(sc, opc, s_func, expr, pstart))), expr);
}

static bool p_3x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  const s7_pointer sig = c_function_signature(s_func);
  if (is_symbol(cadr(expr)))
    {
      if ((is_pair(sig)) && (is_pair(cdr(sig))) && (is_pair(cddr(sig))) &&
	  (caddr(sig) == sc->is_integer_symbol))
	{
	  if (((car(sig) == sc->is_float_symbol) || (car(sig) == sc->is_real_symbol)) &&
	      (s7_d_7pid_function(s_func)) &&
	      (d_7pid_ok(sc, opc, s_func, expr)))
	    {
	      /* if d_7pid is ok, we need d_to_p for cell_optimize */
	      q_temp(opc).fd = q_call(opc).fd;
	      q_call(opc).fp = d_to_p;
	      return_true(sc, expr);
	    }

	  sc->pc = pstart - 1;
	  if ((car(sig) == sc->is_integer_symbol) &&
	      (s7_i_7pii_function(s_func)) &&
	      (i_7pii_ok(sc, alloc_opt_info(sc), s_func, expr)))
	    {
	      q_temp(opc).fi = q_call(opc).fi;
	      q_call(opc).fp = i_to_p;
	      return_true(sc, expr);
	    }
	  sc->pc = pstart;

	  if (p_pii_ok(sc, opc, s_func, expr))
	    return_true(sc, expr);
	  if (p_pip_ok(sc, opc, s_func, expr))
	    return_true(sc, expr);
	}}
  return_bool(sc, ((p_ppi_ok(sc, opc, s_func, expr)) ||
		   (p_ppp_ok(sc, opc, s_func, expr)) ||
		   (p_call_ppp_ok(sc, opc, s_func, expr))), expr);
}

static bool p_4x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  const s7_pointer head = car(expr);
  const s7_int len = s7_list_length(sc, expr);

  if ((is_target_or_its_alias(head, s_func, sc->float_vector_set_symbol)) &&
      (d_7piid_ok(sc, opc, s_func, expr)))
    {
      q_temp(opc).fd = q_call(opc).fd;
      q_call(opc).fp = d_to_p;         /* as above, if d_7piid is ok, we need d_to_p for cell_optimize */
      return_true(sc, expr);
    }
  if ((is_target_or_its_alias(head, s_func, sc->float_vector_ref_symbol)) &&
      (d_7piii_ok(sc, opc, s_func, expr)))
    {
      q_temp(opc).fd = q_call(opc).fd;
      q_call(opc).fp = d_to_p;
      return_true(sc, expr);
    }
  if (i_7piii_ok(sc, opc, s_func, expr))
    {
      q_temp(opc).fi = q_call(opc).fi;
      q_call(opc).fp = i_to_p;
      return_true(sc, expr);
    }
  if (is_target_or_its_alias(head, s_func, sc->int_vector_set_symbol))
    return_false(sc, expr);
  if (p_piip_ok(sc, opc, s_func, expr))
    return_true(sc, expr);
  sc->pc = pstart;
  if (s_func == global_value(sc->vector_ref_symbol))
    {
      s7_pointer obj;
      if (!is_symbol(cadr(expr))) return_false(sc, expr);
      obj = lookup_unexamined(sc, cadr(expr)); /* was lookup_from (to avoid the unbound variable check) */
      if ((!obj) || (!is_any_vector(obj)) || (vector_rank(obj) != 3))
	return_false(sc, expr);
    }
  return_bool(sc, p_call_any_ok(sc, opc, s_func, expr, len), expr);
}

static bool p_5x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart)
{
  const s7_pointer head = car(expr);
  if ((is_target_or_its_alias(head, s_func, sc->float_vector_set_symbol)) &&
      (d_7piiid_ok(sc, opc, s_func, expr)))
    {
      q_temp(opc).fd = q_call(opc).fd;
      q_call(opc).fp = d_to_p;
      return_true(sc, expr);
    }
  return_false(sc, expr);
}

#if OPT_PRINT
static bool cell_optimize_1(s7_scheme *sc, s7_pointer form, int line)
#else
static bool cell_optimize_1(s7_scheme *sc, s7_pointer form)
#endif
{
  const s7_pointer expr = car(form);
  s7_pointer head, s_func, s_slot = NULL;
  s7_int len;
#if OPT_PRINT /* needed due to line arg */
  fprintf(stderr, "     cell_optimize[%d] %s\n", line, display(form));
#endif
  if (!is_pair(expr)) /* wrap constants/symbols */
    return(opt_cell_not_pair(sc, expr));

  head = car(expr);
  len = s7_list_length(sc, expr);
  if (is_symbol(head))
    {
      if ((is_syntactic_symbol(head)) ||
	  (is_syntactic_pair(expr))) /* this can be wrong! */
	return_bool(sc, p_syntax_ok(sc, expr, len), expr);

      s_slot = s7_slot(sc, head);
      if (!is_slot(s_slot)) return_false(sc, expr);
      s_func = slot_value(s_slot);
    }
  else
    if (is_c_function(head)) /* (#_abs -1) I think */
      s_func = head;
    else
      { /* ((let-ref L 'mult) 1 2) or 'a etc */
	if ((head == sc->quote_function) &&
	    ((is_pair(cdr(expr))) && (is_null(cddr(expr)))))
	  return_bool(sc, opt_cell_quote(sc, expr), expr);

	/* if head is ([let-ref] L 'multiply), it should be accessible now, so we could do the lookup, set up s_func and go on */
	/* but this is not safe if there's a let-set! or (set! (let...)...) in the body and this let-ref is the car */
	if (is_pair(head))
	  {
	    s7_pointer let, sym;
	    if ((car(head) == sc->let_ref_symbol) && (s7_list_length(sc, head) == 3))
	      {
		let = cadr(head);
		sym = caddr(head);
	      }
	    else
	      if (s7_list_length(sc, head) == 2)
		{
		  let = car(head);
		  sym = cadr(head);
		}
	      else
		if (((car(head) == sc->unlet_symbol) || (car(head) == sc->rootlet_symbol)) && (is_pair(cdr(expr)))) /* ((unlet) :abs) */
		  {
		    sym = cadr(expr);
		    if ((is_symbol_and_keyword(sym)) || (is_quoted_symbol(sc, sym)))
		      return_bool(sc, opt_unlet_rootlet_ref(sc, alloc_opt_info(sc), head, (is_pair(sym)) ? cadr(sym) : keyword_symbol(sym), expr), expr);
		    return_false(sc, expr);
		  }
		else return_false(sc, expr);
	    if ((is_symbol(let)) && ((is_symbol_and_keyword(sym)) || (is_quoted_symbol(sc, sym))))
	      {
		const s7_pointer slot = s7_t_slot(sc, let);
		if (!is_slot(slot)) return_false(sc, expr);
		let = slot_value(slot);
		if ((!is_let(let)) || (has_let_ref_fallback(let))) return_false(sc, expr);
		sym = (is_pair(sym)) ? cadr(sym) : keyword_symbol(sym);
		s_func = let_ref_p_pp(sc, let, sym);
	      }
	    else return_false(sc, expr);
	  }
	else return_false(sc, expr);
      }
  if (is_c_function(s_func))
    {
      opt_info *opc = alloc_opt_info(sc);
      switch (len)
	{
	case 1: return_bool(sc, p_ok(sc, opc, s_func, expr), expr);
	case 2: return_bool(sc, ((p_i_ok(sc, opc, s_func, expr, sc->pc)) ||
				 (p_d_ok(sc, opc, s_func, expr, sc->pc)) ||
				 (p_p_ok(sc, opc, s_func, expr))), expr);
	case 3: return_bool(sc, p_2x_ok(sc, opc, s_func, expr, sc->pc, form), expr);
	case 4: return_bool(sc, p_3x_ok(sc, opc, s_func, expr, sc->pc), expr);
	case 5: return_bool(sc, p_4x_ok(sc, opc, s_func, expr, sc->pc), expr);
	case 6: if (p_5x_ok(sc, opc, s_func, expr, sc->pc)) return_true(sc, expr);
	  /* fall through */
	default: return_bool(sc, p_call_any_ok(sc, opc, s_func, expr, len), expr); /* >3D vector-set etc */
	}}
  else
    {
      if (is_closure(s_func))
	{
	  opt_info *opc = alloc_opt_info(sc);
	  if (p_fx_any_ok(sc, opc, form))
	    return_true(sc, expr);
	}
      if (is_macro(s_func))
	return_false(sc, expr); /* macroexpand+cell_optimize here restarts the optimize process (this refers to int|float_optimize macro expansion) */
      if (!s_slot) return_false(sc, expr);
      return_bool(sc, p_implicit_ok(sc, s_slot, expr, len), expr);
    }
  return_false(sc, expr);
}

#if OPT_PRINT
static bool cell_optimize_with_line(s7_scheme *sc, s7_pointer expr, int line) {return((cell_optimize_1(sc, expr, line)) && (sc->pc < OPTS_SIZE));}
#else
bool cell_optimize(s7_scheme *sc, s7_pointer expr) {return((cell_optimize_1(sc, expr)) && (sc->pc < OPTS_SIZE));}
#endif

static bool bool_optimize_nw_1(s7_scheme *sc, s7_pointer form)
{
  const s7_pointer expr = car(form);
  s7_pointer head, s_func = NULL;
  s7_int len;
  if (!is_pair(expr)) /* wrap constants/symbols */
    return_bool(sc, opt_bool_not_pair(sc, expr), expr);

  head = car(expr);
  len = s7_list_length(sc, expr);
  if (is_symbol(head))
    {
      if ((is_syntactic_symbol(head)) ||
	  (is_syntactic_pair(expr)))
	{
	  if (head == sc->and_symbol)
	    return_bool(sc, opt_b_and(sc, expr, len), expr);
	  if (head == sc->or_symbol)
	    return_bool(sc, opt_b_or(sc, expr, len), expr);
	  return_false(sc, expr);
	}
      s_func = lookup_unexamined(sc, head);
    }
  else
    if (is_c_function(head))
      s_func = head;
    else return_false(sc, expr);

  if (!s_func) return_false(sc, expr);
  if (is_c_function(s_func))
    {
      if ((is_symbol(head)) && (!is_global(head)))  /* (float-vector? (block)) -- both safe c_funcs, but this is a method invocation */
	return_false(sc, expr);
      switch (len)
	{
	case 2:
	  return_bool(sc, b_idp_ok(sc, s_func, form, opt_arg_type(sc, cdr(expr))), form);
	case 3:
	  {
	    s7_pointer arg1 = cadr(expr), arg2 = caddr(expr);
	    s7_pointer sig1 = opt_arg_type(sc, cdr(expr));
	    s7_pointer sig2 = opt_arg_type(sc, cddr(expr));
	    opt_info *opc = alloc_opt_info(sc);
	    int32_t cur_index = sc->pc;
	    s7_b_7pp_t bpf7 = NULL;
	    s7_b_pp_t bpf;

	    if ((sig2 == sc->is_integer_symbol) || (sig2 == sc->is_byte_symbol))
	      {
		if (((sig1 == sc->is_integer_symbol) || (sig1 == sc->is_byte_symbol)) &&
		    (b_ii_ok(sc, opc, s_func, expr, arg1, arg2)))
		  return_true(sc, expr);
		sc->pc = cur_index;
		if (b_pi_ok(sc, opc, s_func, expr, arg2))
		  return_true(sc, expr);
		sc->pc = cur_index;
	      }

	    if ((sig1 == sc->is_float_symbol) &&
		(sig2 == sc->is_float_symbol) &&
		(b_dd_ok(sc, opc, s_func, expr, arg1, arg2)))
	      return_true(sc, expr);
	    sc->pc = cur_index;

	    bpf = s7_b_pp_function(s_func);
	    if (!bpf) bpf7 = s7_b_7pp_function(s_func);
	    if ((bpf) || (bpf7))
	      {
		if (bpf)
		  q_func(opc).b_pp_f = bpf;
		else q_func(opc).b_7pp_f = bpf7;
		return(b_pp_ok(sc, opc, s_func, expr, arg1, arg2, bpf));
	      }}
	  break;
	default: break;
	}}
  return_false(sc, expr);
}

bool bool_optimize_nw(s7_scheme *sc, s7_pointer expr) {return((bool_optimize_nw_1(sc, expr)) && (sc->pc < OPTS_SIZE));}

bool bool_optimize(s7_scheme *sc, s7_pointer expr)
{
  const int32_t start = sc->pc;
  opt_info *wrapper;
  if (OPT_PRINT) fprintf(stderr, "     bool_optimize %s\n", display(expr));
  if (bool_optimize_nw(sc, expr))
    return_true(sc, expr);
  sc->pc = start;
  wrapper = sc->opts[start];
  if (!cell_optimize(sc, expr))
    return_false(sc, expr);
  if (q_temp(wrapper).fp) /* (when (+ i 1) ...) */
    return_false(sc, expr);
  q_temp(wrapper).fp = q_call(wrapper).fp;
  q_call(wrapper).fb = p_to_b;
  return_true(sc, expr);
}

s7_pfunc s7_bool_optimize(s7_scheme *sc, s7_pointer expr)
{
  sc->pc = 0;
  if ((bool_optimize(sc, expr)) && (sc->pc < OPTS_SIZE))
    return_success(sc, opt_bool_any, expr);
  return_null(sc, expr);
}

static s7_double opt_float_any(s7_scheme *sc) {return(q_call(sc->opts[0]).fd(sc->opts[0]));} /* for snd-sig.c */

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

s7_pfunc s7_cell_optimize(s7_scheme *sc, s7_pointer expr, bool nv)
{
  if (OPT_PRINT) fprintf(stderr, "   s7_cell_optimize %s\n", display(expr));
  sc->pc = 0;
  if ((cell_optimize(sc, expr)) && (sc->pc < OPTS_SIZE))
    return((nv) ? opt_cell_any_nv : opt_wrap_cell);
  return_null(sc, expr);
}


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

