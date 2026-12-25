/* s7_optimizer_internal.h - shared internal declarations for optimizer units
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_OPTIMIZER_INTERNAL_H
#define S7_OPTIMIZER_INTERNAL_H

#include "s7_internal.h"
#include "s7_optimizer.h"
#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>

#ifndef OPT_PRINT
#define OPT_PRINT 0
#endif
#ifndef ALLOC_FUNCTION_SIZE
#define ALLOC_FUNCTION_SIZE 256
#endif
#ifndef c_function_opt_data
#define c_function_opt_data(f) (c_function_data(f)->opt_data)
#endif

#undef ALLOC_FUNCTION_SIZE
#define ALLOC_FUNCTION_SIZE 256
#undef c_function_opt_data
#define c_function_opt_data(f) (c_function_data(f)->opt_data)
#undef OPT_PRINT
#define OPT_PRINT 0
#undef q_call
#define q_call(o) o->v[0]
#undef q_arg1
#define q_arg1(o)      o->v[1]
#undef q_arg2
#define q_arg2(o)      o->v[2]
#undef q_arg3
#define q_arg3(o)      o->v[12]
#undef q_arg4
#define q_arg4(o)      o->v[13]
#undef q_arg5
#define q_arg5(o)      o->v[14] /* 14 shared with q_temp, q_sort maybe others */
#undef q_func
#define q_func(o)      o->v[3]
#undef q_func1
#define q_func1(o)     o->v[5]
#undef q_func1_arg
#define q_func1_arg(o) o->v[4]
#undef q_func2
#define q_func2(o)     o->v[11]
#undef q_func2_arg
#define q_func2_arg(o) o->v[10]
#undef q_func3
#define q_func3(o)     o->v[9]
#undef q_func3_arg
#define q_func3_arg(o) o->v[8]
#undef q_func4
#define q_func4(o)     o->v[7]
#undef q_func4_arg
#define q_func4_arg(o) o->v[6]
#undef S7_INT_BITS
#define S7_INT_BITS 63
#undef add_slot
#define add_slot(Sc, Let, Symbol, Value) add_slot_unchecked(Sc, Let, Symbol, Value, let_id(Let))
#undef let_id
#define let_id(p)                      (T_Let(p))->object.let.id
#undef T_Let
  #define T_Let(P)  P
#undef begin_small_symbol_set
#define begin_small_symbol_set(Sc) clear_small_symbol_set(Sc)
#undef clear_small_symbol_set
#define clear_small_symbol_set(Sc)
#undef byte_vector_length
#define byte_vector_length(p)          (T_BVc(p))->object.vector.length
#undef T_BVc
  #define T_BVc(P)  P
#undef c_function_chooser
#define c_function_chooser(f)          c_function_data(f)->chooser
#undef c_function_data
#define c_function_data(f)             (T_Fnc(f))->object.fnc.c_proc               /* not T_CFn -- this also applies to T_C_MACROs */
#undef T_Fnc
  #define T_Fnc(P)  P
#undef T_CFn
  #define T_CFn(P)  P
#undef c_function_signature
#define c_function_signature(f)        T_Prf(c_function_data(f)->signature)        /* pair or #f */
#undef T_Prf
  #define T_Prf(P)  P
#undef c_function_symbol
#define c_function_symbol(f)           T_Sym(c_function_data(f)->sam.c_sym)        /* f is c_function or c_macro, but not c_function* -- doesn't fit current checks */
#undef T_Sym
  #define T_Sym(P)  P
#undef c_object_getf
#define c_object_getf(Sc, p)           c_object_info(Sc, p)->getter
#undef c_object_info
#define c_object_info(Sc, p)           Sc->c_object_types[c_object_type(T_Obj(p))]
#undef c_object_type
#define c_object_type(p)               (T_Obj(p))->object.c_obj.type
#undef T_Obj
  #define T_Obj(P)  P
#undef type
  #define type(p)                      ((p)->tf.type_field)
#undef c_object_setf
#define c_object_setf(Sc, p)           c_object_info(Sc, p)->setter
#undef caaadr
#define caaadr(p)                      car(car(car(cdr(p))))
#undef car
#define car(p)                         (T_Pair(p))->object.cons.car
#undef T_Pair
  #define T_Pair(P) P
#undef cons
  #define cons(Sc, A, B)               s7_cons(Sc, A, B)
#undef cdr
#define cdr(p)                         (T_Pair(p))->object.cons.cdr
#undef caaddr
#define caaddr(p)                      car(car(cdr(cdr(p))))
#undef caddar
#define caddar(p)                      car(cdr(cdr(car(p))))
#undef cdaadr
#define cdaadr(p)                      cdr(car(car(cdr(p))))
#undef cdadr
#define cdadr(p)                       cdr(car(cdr(p)))
#undef cddadr
#define cddadr(p)                      cdr(cdr(car(cdr(p))))
#undef cddar
#define cddar(p)                       cdr(cdr(car(p)))
#undef cddddr
#define cddddr(p)                      cdr(cdr(cdr(cdr(p))))
#undef clear_mutable_integer
#define clear_mutable_integer(p)       clear_mid_type_bit(T_Int(p), T_MID_MUTABLE)
#undef clear_mid_type_bit
#define clear_mid_type_bit(p, b)       (p)->tf.bits.mid_bits &= (~(b))
#undef T_Int
  #define T_Int(P)  P
#undef T_MID_MUTABLE
#define T_MID_MUTABLE                  (1 << 10)
#undef clear_mutable_number
#define clear_mutable_number(p)        clear_mid_type_bit(T_Num(p), T_MID_MUTABLE)
#undef T_Num
  #define T_Num(P)  P
#undef clear_safe_list_in_use
#define clear_safe_list_in_use(Sc, p)  do {clear_low_type_bit(T_Pair(p), T_SAFE_LIST_IN_USE); Sc->current_safe_list = 0;} while (0)
#undef clear_low_type_bit
#define clear_low_type_bit(p, b)       low_type_bits(p) &= (~(b))
#undef low_type_bits
#define low_type_bits(p) ((p)->tf.bits.low_bits)
#undef T_SAFE_LIST_IN_USE
#define T_SAFE_LIST_IN_USE             T_SIMPLE_ARG_DEFAULTS  /* only on sc->safe_lists */
#undef T_SIMPLE_ARG_DEFAULTS
#define T_SIMPLE_ARG_DEFAULTS          (1 << (8 + 2))
#undef clear_syntactic
#define clear_syntactic(p)             clear_low_type_bit(T_Pair(p), T_SYNTACTIC)
#undef T_SYNTACTIC
#define T_SYNTACTIC                    (1 << (8 + 1))
#undef denominator
#define denominator(p)                 (T_Frc(p))->object.number.fraction_value.denominator
#undef T_Frc
  #define T_Frc(P)  P
#undef end_small_symbol_set
#define end_small_symbol_set(Sc)
#undef float_vector
#define float_vector(p, i)             ((T_Fvc(p))->object.vector.elements.floats[i])
#undef T_Fvc
  #define T_Fvc(P)  P
#undef fn_proc
#define fn_proc(f)                     ((s7_function)(opt2(f, OPT2_FN)))
#undef opt2
#define opt2(p, r) ((p)->object.cons.o2.opt2)
#undef OPT2_FN
#define OPT2_FN (1 << 19)
#undef gc_protect_2_via_stack_no_let
#define gc_protect_2_via_stack_no_let(Sc, X, Y) do {push_stack_no_let_no_code(Sc, OP_GC_PROTECT, X); set_gc_protected2(Sc, Y);} while (0)
#undef push_stack_no_let_no_code
#define push_stack_no_let_no_code(Sc, Op, Args) \
  do { \
      stack_end_args(Sc) = Args; \
      stack_end_op(Sc) = (s7_pointer)(opcode_t)(Op); \
      Sc->stack_end += 4; \
  } while (0)
#undef stack_end_args
#define stack_end_args(Sc) Sc->stack_end[2]
#undef stack_end_op
#define stack_end_op(Sc)   Sc->stack_end[3]
#undef gc_protect_via_stack_no_let
#define gc_protect_via_stack_no_let(Sc, Obj) push_stack_no_let_no_code(Sc, OP_GC_PROTECT, Obj)
#undef has_fx
#define has_fx(p)                      has_high_type_bit(T_Pair(p), T_HAS_FX)
#undef has_high_type_bit
#define has_high_type_bit(p, b)        (((p)->tf.bits.high_bits & (b)) != 0)
#undef T_HAS_FX
#define T_HAS_FX                       T_DEFINER
#undef T_DEFINER
#define T_DEFINER                      (1 << 2)
#undef has_loop_end
#define has_loop_end(p)                has_mid_type_bit(T_Slt(p), T_HAS_LOOP_END)
#undef has_mid_type_bit
#define has_mid_type_bit(p, b)         (((p)->tf.bits.mid_bits & (b)) != 0)
#undef T_Slt
  #define T_Slt(P)  P
#undef T_HAS_LOOP_END
#define T_HAS_LOOP_END                 T_MID_MUTABLE
#undef has_low_count
#define has_low_count(p)               has_mid_type_bit(T_Pair(p), T_LOW_COUNT)
#undef T_LOW_COUNT
#define T_LOW_COUNT                    (1 << (16 + 4))
#undef has_stepper
#define has_stepper(p)                 has_mid_type_bit(T_Slt(p), T_HAS_STEPPER)
#undef T_HAS_STEPPER
#define T_HAS_STEPPER                  T_MID_UNSAFE
#undef T_MID_UNSAFE
#define T_MID_UNSAFE                   (1 << 7)
#undef in_heap
#define in_heap(p)                     (((T_Pos(p))->tf.bits.high_bits & T_SHORT_UNHEAP) == 0) /* can be slot, make_starlet let_set_slot */
#undef T_Pos
  #define T_Pos(P)  P
#undef T_SHORT_UNHEAP
#define T_SHORT_UNHEAP                 (1 << 14)
#undef is_all_float
#define is_all_float(p)                has_mid_type_bit(T_Sym(p), T_ALL_FLOAT)
#undef T_ALL_FLOAT
#define T_ALL_FLOAT                    T_MID_SAFE_STEPPER
#undef T_MID_SAFE_STEPPER
#define T_MID_SAFE_STEPPER             (1 << 11)
#undef is_all_integer
#define is_all_integer(p)              has_mid_type_bit(T_Sym(p), T_ALL_INTEGER)
#undef T_ALL_INTEGER
#define T_ALL_INTEGER                  T_MID_CHECKED
#undef T_MID_CHECKED
#define T_MID_CHECKED                  (1 << 6)
#undef is_bool_function
#define is_bool_function(p)            has_mid_type_bit(T_Prc(p), T_BOOL_FUNCTION)
#undef T_Prc
  #define T_Prc(P)  P
#undef T_BOOL_FUNCTION
#define T_BOOL_FUNCTION                T_MID_ITER_OK
#undef T_MID_ITER_OK
#define T_MID_ITER_OK                  (1 << 15)
#undef is_character
#define is_character(p)                (type(p) == T_CHARACTER)
#undef is_immutable_symbol
#define is_immutable_symbol(p)         has_mid_type_bit(T_Sym(p), T_MID_IMMUTABLE)
#undef T_MID_IMMUTABLE
#define T_MID_IMMUTABLE                (1 << 8)
#undef is_mutable_integer
#define is_mutable_integer(p)          has_mid_type_bit(T_Int(p), T_MID_MUTABLE)
#undef is_mutable_number
#define is_mutable_number(p)           has_mid_type_bit(T_Num(p), T_MID_MUTABLE)
#undef is_mutable_sequence
#define is_mutable_sequence(P)         (((t_sequence_p[type(P)]) || (has_methods(P))) && (!is_immutable(P)))
#undef has_methods
#define has_methods(p)                 has_mid_type_bit(T_Exs(p), T_MID_HAS_METHODS) /* display slot hits T_Ext here */
#undef T_Exs
  #define T_Exs(P)  P
#undef T_MID_HAS_METHODS
#define T_MID_HAS_METHODS              (1 << 14)
#undef display
#define display(Obj) string_value(s7_object_to_string(sc, Obj, false))
#undef string_value
#define string_value(p)                (T_Str(p))->object.string.svalue
#undef T_Str
  #define T_Str(P)  P
#undef T_Ext
  #define T_Ext(P)  P
#undef is_immutable
#define is_immutable(p)                has_mid_type_bit(T_Exs(p), T_MID_IMMUTABLE)
#undef is_optimized
#define is_optimized(p)                (low_type_bits(T_Ext(p)) == (uint16_t)(T_PAIR | T_OPTIMIZED))
#undef T_OPTIMIZED
#define T_OPTIMIZED                    (1 << (8 + 3))
#undef is_safe_procedure
#define is_safe_procedure(p)           has_mid_type_bit(T_App(p), T_MID_SAFE_PROCEDURE)
#undef T_App
  #define T_App(P)  P
#undef T_MID_SAFE_PROCEDURE
#define T_MID_SAFE_PROCEDURE           (1 << 5)
#undef is_safe_setter
#define is_safe_setter(p)              has_high_type_bit(T_Sym(p), T_SAFE_SETTER)
#undef T_SAFE_SETTER
#define T_SAFE_SETTER                  T_SIMPLE_ELEMENTS
#undef T_SIMPLE_ELEMENTS
#define T_SIMPLE_ELEMENTS              (1 << 8)
#undef is_safety_checked
#define is_safety_checked(p)           has_high_type_bit(T_Pair(p), T_SAFETY_CHECKED)
#undef T_SAFETY_CHECKED
#define T_SAFETY_CHECKED               (1 << 12)
#undef is_setter
#define is_setter(p)                   ((has_high_type_bit(p, T_SETTER)) && (!is_pair(p)))
#undef T_SETTER
#define T_SETTER                       T_SAFETY_CHECKED
#undef is_pair
#define is_pair(p)                     (type(p) == T_PAIR)
#undef is_simple
#define is_simple(P)                   t_simple_p[type(P)]      /* eq? */
#undef is_simple_sequence
#define is_simple_sequence(P)          (t_sequence_p[type(P)])
#undef is_small_real
#define is_small_real(P)               t_small_real_p[type(P)]
#undef is_syntactic_pair
#define is_syntactic_pair(p)           has_low_type_bit(T_Pair(p), T_SYNTACTIC)
#undef has_low_type_bit
#define has_low_type_bit(p, b)         ((low_type_bits(p) & (b)) != 0)
#undef is_t_ratio
#define is_t_ratio(p)                  (type(p) == T_RATIO)
#undef is_typed_t_vector
#define is_typed_t_vector(p)           ((is_t_vector(p)) && (is_typed_vector(p)))
#undef is_t_vector
#define is_t_vector(p)                 (type(p) == T_VECTOR)
#undef is_typed_vector
#define is_typed_vector(p)             has_high_type_bit(T_Nvc(p), T_TYPED_VECTOR)
#undef T_Nvc
  #define T_Nvc(P)  P
#undef T_TYPED_VECTOR
#define T_TYPED_VECTOR                 T_HAS_LET_FILE
#undef T_HAS_LET_FILE
#define T_HAS_LET_FILE                 (1 << 1)
#undef is_unsafe_do
#define is_unsafe_do(p)                has_mid_type_bit(T_Pair(p), T_MID_UNSAFE_DO)
#undef T_MID_UNSAFE_DO
#define T_MID_UNSAFE_DO                (1 << 0)
#undef is_unspecified
#define is_unspecified(p)              (type(p) == T_UNSPECIFIED)
#undef iterator_next
#define iterator_next(p)               (T_Itr(p))->object.iter.next
#undef T_Itr
  #define T_Itr(P)  P
#undef let_dox1_value
#define let_dox1_value(p)              slot_value(let_dox_slot1(p))
#undef slot_value
#define slot_value(p)                  T_Nmv((T_Slt(p))->object.slt.val)
#undef T_Nmv
  #define T_Nmv(P)  P
#undef let_dox_slot1
#define let_dox_slot1(p)               T_Slt((C_Let(p, L_DOX))->object.let.edat.dox.dox1)
#undef C_Let
  #define C_Let(p, role)               p
#undef L_DOX
#define L_DOX                          (1LL << 42)
#undef let_dox_slot2
#define let_dox_slot2(p)               T_Sld((C_Let(p, L_DOX))->object.let.edat.dox.dox2) /* #<undefined> from opt_cell_do */
#undef T_Sld
  #define T_Sld(P)  P
#undef let_dox_slot2_unchecked
#define let_dox_slot2_unchecked(p)     T_Sld(C_Let(p, L_DOX)->object.let.edat.dox.dox2)
#undef let_set_dox_slot1
#define let_set_dox_slot1(p, S)        do {(S_Let(p, L_DOX))->object.let.edat.dox.dox1 = T_Slt(S); set_has_dox_slot1(p);} while (0)
#undef S_Let
  #define S_Let(p, role)               p
#undef set_has_dox_slot1
#define set_has_dox_slot1(p)           set_mid_type_bit(T_Let(p), T_MID_DOX_SLOT1)
#undef set_mid_type_bit
#define set_mid_type_bit(p, b)         (p)->tf.bits.mid_bits |= (b)
#undef T_MID_DOX_SLOT1
#define T_MID_DOX_SLOT1                T_MID_UNSAFE_DO
#undef let_set_dox_slot2_unchecked
#define let_set_dox_slot2_unchecked(p, S) do {S_Let(p, L_DOX)->object.let.edat.dox.dox2 = T_Sld(S); set_has_dox_slot2(p);} while (0)
#undef set_has_dox_slot2
#define set_has_dox_slot2(p)           set_mid_type_bit(T_Let(p), T_DOX_SLOT2)
#undef T_DOX_SLOT2
#define T_DOX_SLOT2                    T_MID_UNSAFE
#undef list_3
#define list_3(Sc, A, B, C)            cons_unchecked(Sc, A, cons_unchecked(Sc, B, cons(Sc, C, Sc->nil)))
#undef lookup_global
#define lookup_global(Sc, Sym) ((is_defined_global(Sym)) ? global_value(Sym) : lookup_checked(Sc, Sym))
#undef is_defined_global
#define is_defined_global(p)           ((is_slot(global_slot(p))) && (symbol_id(p) == 0))
#undef is_slot
#define is_slot(p)                     (type(p) == T_SLOT)
#undef global_slot
#define global_slot(p)                 T_Sld((T_Sym(p))->object.sym.global_slot)
#undef symbol_id
#define symbol_id(p)                   (T_Sym(p))->object.sym.id
#undef global_value
#define global_value(p)                slot_value(global_slot(T_Sym(p)))
#undef lookup_checked
#define lookup_checked(Sc, Sym) lookup(Sc, Sym)
#undef lookup
#define lookup(Sc, Sym) lookup(Sc, Sym)
#undef lookup_unexamined
#define lookup_unexamined(Sc, Sym) s7_symbol_value(Sc, Sym)
#undef loop_end_fits
#define loop_end_fits(Slot, Len)       ((has_loop_end(Slot)) && (denominator(slot_value(Slot)) <= Len))
#undef no_bool_opt
#define no_bool_opt(p)                 has_mid_type_bit(T_Pair(p), T_NO_BOOL_OPT)
#undef T_NO_BOOL_OPT
#define T_NO_BOOL_OPT                  T_MID_SAFE_STEPPER
#undef no_cell_opt
#define no_cell_opt(p)                 has_mid_type_bit(T_Pair(p), T_NO_CELL_OPT)
#undef T_NO_CELL_OPT
#define T_NO_CELL_OPT                  T_MID_MUTABLE
#undef no_float_opt
#define no_float_opt(p)                has_mid_type_bit(T_Pair(p), T_NO_FLOAT_OPT)
#undef T_NO_FLOAT_OPT
#define T_NO_FLOAT_OPT                 T_MID_UNSAFE
#undef no_int_opt
#define no_int_opt(p)                  has_mid_type_bit(T_Pair(p), T_NO_INT_OPT)
#undef T_NO_INT_OPT
#define T_NO_INT_OPT                   T_ALLOW_OTHER_KEYS
#undef T_ALLOW_OTHER_KEYS
#define T_ALLOW_OTHER_KEYS             (1 << 9)
#undef real_to_double
#define real_to_double(Sc, X, Caller)    s7_number_to_real_with_caller(Sc, X, Caller)
#undef s7_t_slot
#define s7_t_slot(Sc, P) s7_slot(Sc, P)
#undef set_denominator
#define set_denominator(p, x)          denominator(p) = x
#undef set_has_loop_end
#define set_has_loop_end(p)            set_mid_type_bit(T_Slt(p), T_HAS_LOOP_END)
#undef set_has_low_count
#define set_has_low_count(p)           set_mid_type_bit(T_Pair(p), T_LOW_COUNT)
#undef set_has_stepper
#define set_has_stepper(p)             set_mid_type_bit(T_Slt(p), T_HAS_STEPPER)
#undef set_no_bool_opt
#define set_no_bool_opt(p)             set_mid_type_bit(T_Pair(p), T_NO_BOOL_OPT)
#undef set_no_cell_opt
#define set_no_cell_opt(p)             set_mid_type_bit(T_Pair(p), T_NO_CELL_OPT)
#undef set_no_float_opt
#define set_no_float_opt(p)            set_mid_type_bit(T_Pair(p), T_NO_FLOAT_OPT)
#undef set_no_int_opt
#define set_no_int_opt(p)              set_mid_type_bit(T_Pair(p), T_NO_INT_OPT)
#undef set_safety_checked
#define set_safety_checked(p)          do {if (in_heap(p)) set_high_type_bit(T_Pair(p), T_SAFETY_CHECKED);} while (0)
#undef set_high_type_bit
#define set_high_type_bit(p, b)        (p)->tf.bits.high_bits |= (b)
#undef set_unsafe_do
#define set_unsafe_do(p)               set_mid_type_bit(T_Pair(p), T_MID_UNSAFE_DO)
#undef slot_clear_has_pending_value
#define slot_clear_has_pending_value(p) do {clear_mid_type_bit(T_Slt(p), T_HAS_PENDING_VALUE); slot_set_pending_value(p, sc->F);} while (0)
#undef T_HAS_PENDING_VALUE
#define T_HAS_PENDING_VALUE            T_MID_GENSYM
#undef T_MID_GENSYM
#define T_MID_GENSYM                   (1 << 13)
#undef slot_set_pending_value
#define slot_set_pending_value(p, Val) do {(T_Slt(p))->object.slt.pending_value = T_Nmv(Val); slot_set_has_pending_value(p);} while (0)
#undef slot_set_has_pending_value
#define slot_set_has_pending_value(p)  set_mid_type_bit(T_Slt(p), T_HAS_PENDING_VALUE)
#undef slot_pending_value
#define slot_pending_value(p)          (T_Slt(p))->object.slt.pending_value
#undef slot_simply_set_pending_value
#define slot_simply_set_pending_value(p, Val) (T_Slt(p))->object.slt.pending_value = T_Nmv(Val)
#undef stack_top_op
#define stack_top_op(Sc)             ((opcode_t)T_Op(Sc->stack_end[-1]))
#undef T_Op
  #define T_Op(P)   P
#undef symbol_is_in_small_symbol_set
#define symbol_is_in_small_symbol_set(Sc, Sym) (small_symbol_tag(Sym) == Sc->small_symbol_tag)
#undef small_symbol_tag
#define small_symbol_tag(p)            (T_Sym(p))->object.sym.small_symbol_tag
#undef symbol_type
#define symbol_type(p)                 (block_size(symbol_info(p)) & 0xff)                    /* boolean function bool type */
#undef block_size
#define block_size(p)                    p->sz.size
#undef symbol_info
#define symbol_info(p)                 (symbol_name_cell(p))->object.string.block
#undef symbol_name_cell
#define symbol_name_cell(p)            T_Str((T_Sym(p))->object.sym.name)
#undef syntax_opcode
#define syntax_opcode(p)               (T_Syn(p))->object.syn.op
#undef T_Syn
  #define T_Syn(P)  P
#undef vector_offset
#define vector_offset(p, i)            vdims_offsets(vector_dimension_info(p))[i]
#undef vdims_offsets
#define vdims_offsets(p)                 p->nx.ix_ptr
#undef vector_dimension_info
#define vector_dimension_info(p)       ((vdims_t *)(T_Vec(p))->object.vector.block->ex.ex_info)
#undef T_Vec
  #define T_Vec(P)  P
#undef make_integer_unchecked
#define make_integer_unchecked(Sc, N)    s7_make_integer(Sc, N)
#undef make_mutable_real
#define make_mutable_real(Sc, N) s7_make_mutable_real(Sc, N)
#undef make_integer
#define make_integer(Sc, N)              s7_make_integer(Sc, N)
#undef make_real
#define make_real(Sc, X)                 s7_make_real(Sc, X)
#undef OPT2_KEY
#define OPT2_KEY (1 << 13)
#undef OPT2_SLOW
#define OPT2_SLOW (1 << 14)
#undef OPT2_SYM
#define OPT2_SYM (1 << 15)
#undef OPT2_PAIR
#define OPT2_PAIR (1 << 16)
#undef OPT2_CON
#define OPT2_CON (1 << 17)
#undef OPT2_FX
#define OPT2_FX (1 << 18)
#undef OPT2_LAMBDA
#define OPT2_LAMBDA (1 << 20)
#undef OPT2_NAME
#define OPT2_NAME (1 << 21)
#undef OPT2_DIRECT
#define OPT2_DIRECT (1LL << 32)
#undef OPT2_INT
#define OPT2_INT (1LL << 33)
#undef add_symbol_to_small_symbol_set
#define add_symbol_to_small_symbol_set(Sc, Sym) ((void)(Sc), (void)(Sym))
#undef stack_top_args
#define stack_top_args(Sc) (Sc->stack_end[-2])
#undef stack_top_code
#define stack_top_code(Sc) (Sc->stack_end[-4])
#undef set_opt2
#define set_opt2(p, x, r) (p)->object.cons.o2.opt2 = (s7_pointer)(x)
#undef return_false
#define return_false(Sc, Expr) return(false)
#undef return_true
#define return_true(Sc, Expr) return(true)
#undef return_success
#define return_success(Sc, P, Expr) return(P)
#undef return_null
#define return_null(Sc, Expr) return(NULL)
#undef return_bool
#define return_bool(Sc, Bool, Expr) return(Bool)
#undef stack_protected1
#define stack_protected1(Sc, Op) stack_top_args(Sc)
#undef stack_protected2
#define stack_protected2(Sc, Op) stack_top_code(Sc)
#undef set_stack_protected1
#define set_stack_protected1(Sc, Val, Op) stack_top_args(Sc) = (Val)
#undef set_stack_protected2
#define set_stack_protected2(Sc, Val, Op) stack_top_code(Sc) = (Val)
#undef gc_protected1
#define gc_protected1(Sc) stack_top_args(Sc)
#undef gc_protected2
#define gc_protected2(Sc) stack_top_code(Sc)
#undef set_gc_protected1
#define set_gc_protected1(Sc, Val) stack_top_args(Sc) = (Val)
#undef set_gc_protected2
#define set_gc_protected2(Sc, Val) stack_top_code(Sc) = (Val)
#undef Inline
#define Inline inline
#undef backup_pc
#define backup_pc(sc) sc->pc--
#undef q_i_func1_call
#define q_i_func1_call(o) q_func1(o).fi(q_func1_arg(o).o1)
#undef q_d_func1_call
#define q_d_func1_call(o) q_func1(o).fd(q_func1_arg(o).o1)
#undef q_b_func1_call
#define q_b_func1_call(o) q_func1(o).fb(q_func1_arg(o).o1)
#undef q_p_func1_call
#define q_p_func1_call(o) q_func1(o).fp(q_func1_arg(o).o1)
#undef q_i_func2_call
#define q_i_func2_call(o) q_func2(o).fi(q_func2_arg(o).o1)
#undef q_d_func2_call
#define q_d_func2_call(o) q_func2(o).fd(q_func2_arg(o).o1)
#undef q_b_func2_call
#define q_b_func2_call(o) q_func2(o).fb(q_func2_arg(o).o1)
#undef q_p_func2_call
#define q_p_func2_call(o) q_func2(o).fp(q_func2_arg(o).o1)
#undef q_i_func3_call
#define q_i_func3_call(o) q_func3(o).fi(q_func3_arg(o).o1)
#undef q_d_func3_call
#define q_d_func3_call(o) q_func3(o).fd(q_func3_arg(o).o1)
#undef q_b_func3_call
#define q_b_func3_call(o) q_func3(o).fb(q_func3_arg(o).o1) /* none?? */
#undef q_p_func3_call
#define q_p_func3_call(o) q_func3(o).fp(q_func3_arg(o).o1)
#undef q_i_func4_call
#define q_i_func4_call(o) q_func4(o).fi(q_func4_arg(o).o1)
#undef q_d_func4_call
#define q_d_func4_call(o) q_func4(o).fd(q_func4_arg(o).o1)
#undef q_b_func4_call
#define q_b_func4_call(o) q_func4(o).fb(q_func4_arg(o).o1) /* none?? */
#undef q_p_func4_call
#define q_p_func4_call(o) q_func4(o).fp(q_func4_arg(o).o1)
#undef q_i_am_args
#define q_i_am_args(o)      o->v[1]
#undef q_i_am_arg
#define q_i_am_arg(o, i)    o->v[i + 2]
#undef q_i_am_func
#define q_i_am_func(o, i)   o->v[i + 6] /* the following are for the special cases (2-4 args), not i_add_any_f */
#undef q_i_am_func1_arg
#define q_i_am_func1_arg(o) o->v[2]
#undef q_i_am_func1
#define q_i_am_func1(o)     o->v[6]
#undef q_i_am_func2_arg
#define q_i_am_func2_arg(o) o->v[3]
#undef q_i_am_func2
#define q_i_am_func2(o)     o->v[7]
#undef q_i_am_func3_arg
#define q_i_am_func3_arg(o) o->v[4]
#undef q_i_am_func3
#define q_i_am_func3(o)     o->v[8]
#undef q_i_am_func4_arg
#define q_i_am_func4_arg(o) o->v[5]
#undef q_i_am_func4
#define q_i_am_func4(o)     o->v[9]
#undef q_i_am_func1_call
#define q_i_am_func1_call(o) q_i_am_func1(o).fi(q_i_am_func1_arg(o).o1)
#undef q_i_am_func2_call
#define q_i_am_func2_call(o) q_i_am_func2(o).fi(q_i_am_func2_arg(o).o1)
#undef q_i_am_func3_call
#define q_i_am_func3_call(o) q_i_am_func3(o).fi(q_i_am_func3_arg(o).o1)
#undef q_i_am_func4_call
#define q_i_am_func4_call(o) q_i_am_func4(o).fi(q_i_am_func4_arg(o).o1)
#undef check_mutability
#define check_mutability(Sc, O, Func, Line)
#undef q_d_am_arg
#define q_d_am_arg(o, i) o->v[i + 2]
#undef q_bool_call
#define q_bool_call(o, i) o->v[i + 3]
#undef is_opt_safe
#define is_opt_safe(P) ((optimize_op(P) >= OP_SAFE_C_S) && (!is_unknown_op(optimize_op(P))))
#undef cf_call
#define cf_call(Sc, expr, S_func, Num) \
   (((is_optimized(expr)) && (is_opt_safe(expr))) ? fn_proc(expr) : c_function_call(c_function_chooser(S_func)(Sc, S_func, Num, expr))) /* was ops=false 19-Mar-24 */
#undef loop_end
#define loop_end(A) denominator(T_Int(slot_value(A)))
#undef set_loop_end
#define set_loop_end(A, B) set_denominator(T_Int(slot_value(A)), B)
#undef p_call_o1
#define p_call_o1 3
#undef q_p_call_f
#define q_p_call_f(o)      o->v[2]
#undef q_p_call_arg
#define q_p_call_arg(o, i) o->v[i]
#undef P_IMPLICIT_CALL_O1
      #define P_IMPLICIT_CALL_O1 4
#undef q_begin_arg
#define q_begin_arg(o, i) o->v[i + 2]
#undef q_when_body_len
#define q_when_body_len(o) o->v[1]
#undef q_when_test_arg
#define q_when_test_arg(o) o->v[3]
#undef q_when_test_func
#define q_when_test_func(o) o->v[4]
#undef q_when_test_call
#define q_when_test_call(o) o->v[4].fb(o->v[3].o1)
#undef q_when_body
#define q_when_body(o, i) o->v[i + 5]
#undef q_when_p1_call
#define q_when_p1_call(o) o->v[6].fp(o->v[5].o1)
#undef q_when_p1_func
#define q_when_p1_func(o) o->v[6]
#undef q_when_p1_arg
#define q_when_p1_arg(o) o->v[5]
#undef q_when_p2_call
#define q_when_p2_call(o) o->v[8].fp(o->v[7].o1)
#undef q_when_p2_func
#define q_when_p2_func(o) o->v[8]
#undef q_when_p2_arg
#define q_when_p2_arg(o) o->v[7]
#undef q_cond_o1
#define q_cond_o1 3
#undef q_cond_clause_o1
#define q_cond_clause_o1 5
#undef q_cond_val1
#define q_cond_val1(o) o->v[6]
#undef q_cond_val2
#define q_cond_val2(o) o->v[7]
#undef q_cond_clause
#define q_cond_clause(o, i) o->v[i + q_cond_clause_o1]
#undef q_cond
#define q_cond(o, i) o->v[i + q_cond_o1]
#undef q_or_clause
#define q_or_clause(o, i) o->v[i + 3]
#undef q_case_start
#define q_case_start 3
#undef q_max_case_clauses
#define q_max_case_clauses (num_vunions - 4)
#undef q_case_selector
#define q_case_selector(o)    o->v[2]
#undef q_case_clause
#define q_case_clause(o, i)   o->v[i + 4]
#undef q_case
#define q_case(o, i)          o->v[i]
#undef q_case_clause_keys
#define q_case_clause_keys(o) o->v[2]
#undef q_let_temp_o1
#define q_let_temp_o1 5
#undef q_let_temp
#define q_let_temp(o, i)        o->v[i + q_let_temp_o1]
#undef q_let_temp_old_value
#define q_let_temp_old_value(o) o->v[3]
#undef q_let_temp_new_value
#define q_let_temp_new_value(o) o->v[4]
#undef do_curlet
#define do_curlet(o)           T_Let(q_arg2(o).p)
#undef do_curlet_unchecked
#define do_curlet_unchecked(o) o->v[2].p
#undef do_body_length
#define do_body_length(o)      o->v[3].i
#undef do_result_length
#define do_result_length(o)    o->v[4].i
#undef do_any_inits
#define do_any_inits(o)        o->v[7].o1
#undef do_any_body
#define do_any_body(o)         o->v[10].o1
#undef do_any_results
#define do_any_results(o)      o->v[11].o1
#undef do_any_test
#define do_any_test(o)         o->v[12].o1
#undef do_any_steps
#define do_any_steps(o)        o->v[13].o1
#undef do_stepper_opt
#define do_stepper_opt(o)      o->v[9].o1
#undef do_expr
#define do_expr(o, i)          o->v[i]
#undef do_no_vars_test
#define do_no_vars_test(o) o->v[6].o1
#undef do_no_vars_body
#define do_no_vars_body(o) o->v[7].o1
#undef do_stepper_init
#define do_stepper_init(o) o->v[11].o1
#undef do_stepper_safe
#define do_stepper_safe(o) o->v[8].i
#undef do_n_body
#define do_n_body(o) o->v[7].o1
#undef do_times_end
#define do_times_end(o) o->v[6]
#undef do_end
#define do_end(o) o->v[3]
#undef do_prepack_end
#define do_prepack_end(o)     o->v[1].i
#undef do_prepack_stepper
#define do_prepack_stepper(o) o->v[6].p
#undef do_dpnr_func
#define do_dpnr_func(o)       o->v[7]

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
#define return_false(Sc, Expr) return(false)
#define return_true(Sc, Expr) return(true)
#define return_success(Sc, P, Expr) return(P)
#define return_null(Sc, Expr) return(NULL)
#define return_bool(Sc, Bool, Expr) return(Bool)

s7_pointer lookup(s7_scheme *sc, const s7_pointer symbol);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
s7_pointer s7_symbol_value(s7_scheme *sc, s7_pointer sym);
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
s7_pointer lookup_1(s7_scheme *sc, const s7_pointer symbol);
s7_pointer opt2_1(s7_scheme *sc, s7_pointer p, s7_uint role, const char *func, int32_t line);
s7_pointer check_null_sym(s7_scheme *sc, s7_pointer p, s7_pointer sym, int32_t line, const char *func);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer make_mutable_integer(s7_scheme *sc, s7_int n);
bool has_safe_steppers(s7_scheme *sc, s7_pointer let);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
bool s7i_do_is_safe(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer var_list, s7_pointer step_vars, bool *has_set);
opt_info * alloc_opt_info(s7_scheme *sc);
s7_pointer opt_float_any_nv(s7_scheme *sc);
s7_pointer opt_bool_any_nv(s7_scheme *sc);
s7_pointer opt_cell_any_nv(s7_scheme *sc);
bool p_to_b(opt_info *o);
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
s7_pointer opt_if_nbp_fs(opt_info *o);
void let_set_has_pending_value(s7_pointer let);
void let_clear_has_pending_value(s7_scheme *sc, s7_pointer let);
bool tree_has_setters(s7_scheme *sc, s7_pointer tree);
bool do_passes_safety_check(s7_scheme *sc, s7_pointer body, s7_pointer stepper, s7_pointer step_vars, bool *has_set);
bool float_optimize(s7_scheme *sc, s7_pointer expr);
bool cell_optimize(s7_scheme *sc, s7_pointer expr);
bool bool_optimize_nw(s7_scheme *sc, s7_pointer expr);
bool bool_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_bool_optimize(s7_scheme *sc, s7_pointer expr);
s7_float_function s7_float_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize(s7_scheme *sc, s7_pointer expr);
s7_pfunc s7_optimize_nv(s7_scheme *sc, s7_pointer expr);
s7_pointer g_optimize(s7_scheme *sc, s7_pointer args);
s7_pfunc s7_cell_optimize(s7_scheme *sc, s7_pointer expr, bool nv);
void s7_set_d_function(s7_scheme *sc, s7_pointer f, s7_d_t df);
s7_d_t s7_d_function(s7_pointer f);
void s7_set_d_d_function(s7_scheme *sc, s7_pointer f, s7_d_d_t df);
s7_d_d_t s7_d_d_function(s7_pointer f);
void s7_set_d_dd_function(s7_scheme *sc, s7_pointer f, s7_d_dd_t df);
s7_d_dd_t s7_d_dd_function(s7_pointer f);
void s7_set_d_v_function(s7_scheme *sc, s7_pointer f, s7_d_v_t df);
s7_d_v_t s7_d_v_function(s7_pointer f);
void s7_set_d_vd_function(s7_scheme *sc, s7_pointer f, s7_d_vd_t df);
s7_d_vd_t s7_d_vd_function(s7_pointer f);
void s7_set_d_vdd_function(s7_scheme *sc, s7_pointer f, s7_d_vdd_t df);
s7_d_vdd_t s7_d_vdd_function(s7_pointer f);
void s7_set_d_vid_function(s7_scheme *sc, s7_pointer f, s7_d_vid_t df);
s7_d_vid_t s7_d_vid_function(s7_pointer f);
void s7_set_d_id_function(s7_scheme *sc, s7_pointer f, s7_d_id_t df);
s7_d_id_t s7_d_id_function(s7_pointer f);
void s7_set_d_7pid_function(s7_scheme *sc, s7_pointer f, s7_d_7pid_t df);
s7_d_7pid_t s7_d_7pid_function(s7_pointer f);
void s7_set_d_ip_function(s7_scheme *sc, s7_pointer f, s7_d_ip_t df);
s7_d_ip_t s7_d_ip_function(s7_pointer f);
void s7_set_d_pd_function(s7_scheme *sc, s7_pointer f, s7_d_pd_t df);
s7_d_pd_t s7_d_pd_function(s7_pointer f);
void s7_set_d_p_function(s7_scheme *sc, s7_pointer f, s7_d_p_t df);
s7_d_p_t s7_d_p_function(s7_pointer f);
void s7_set_d_7p_function(s7_scheme *sc, s7_pointer f, s7_d_7p_t df);
s7_d_7p_t s7_d_7p_function(s7_pointer f);
void s7_set_b_p_function(s7_scheme *sc, s7_pointer f, s7_b_p_t df);
s7_b_p_t s7_b_p_function(s7_pointer f);
void s7_set_d_7pi_function(s7_scheme *sc, s7_pointer f, s7_d_7pi_t df);
s7_d_7pi_t s7_d_7pi_function(s7_pointer f);
void s7_set_d_7pii_function(s7_scheme *sc, s7_pointer f, s7_d_7pii_t df);
s7_d_7pii_t s7_d_7pii_function(s7_pointer f);
void s7_set_i_7p_function(s7_scheme *sc, s7_pointer f, s7_i_7p_t df);
s7_i_7p_t s7_i_7p_function(s7_pointer f);
void s7_set_d_ddd_function(s7_scheme *sc, s7_pointer f, s7_d_ddd_t df);
s7_d_ddd_t s7_d_ddd_function(s7_pointer f);
void s7_set_d_dddd_function(s7_scheme *sc, s7_pointer f, s7_d_dddd_t df);
s7_d_dddd_t s7_d_dddd_function(s7_pointer f);
void s7_set_i_i_function(s7_scheme *sc, s7_pointer f, s7_i_i_t df);
s7_i_i_t s7_i_i_function(s7_pointer f);
void s7_set_i_ii_function(s7_scheme *sc, s7_pointer f, s7_i_ii_t df);
s7_i_ii_t s7_i_ii_function(s7_pointer f);
void s7_set_i_7d_function(s7_scheme *sc, s7_pointer f, s7_i_7d_t df);
s7_i_7d_t s7_i_7d_function(s7_pointer f);
void s7_set_p_d_function(s7_scheme *sc, s7_pointer f, s7_p_d_t df);
s7_p_d_t s7_p_d_function(s7_pointer f);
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
void s7_set_p_p_function(s7_scheme *sc, s7_pointer f, s7_p_p_t df);
s7_p_p_t s7_p_p_function(s7_pointer f);
void s7_set_p_function(s7_scheme *sc, s7_pointer f, s7_p_t df);
s7_p_t s7_p_function(s7_pointer f);
void s7_set_p_pp_function(s7_scheme *sc, s7_pointer f, s7_p_pp_t df);
s7_p_pp_t s7_p_pp_function(s7_pointer f);
void s7_set_p_ppp_function(s7_scheme *sc, s7_pointer f, s7_p_ppp_t df);
s7_p_ppp_t s7_p_ppp_function(s7_pointer f);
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
s7_pointer opt_integer_symbol(s7_scheme *sc, s7_pointer sym);
s7_pointer opt_int_any_nv(s7_scheme *sc);
s7_pointer i_to_p(opt_info *o);
s7_pointer i_to_p_nr(opt_info *o);
s7_int opt_i_c(opt_info *o);
s7_int opt_i_s(opt_info *o);
bool opt_int_not_pair(s7_scheme *sc, s7_pointer expr);
s7_int opt_i_i_c(opt_info *o);
s7_int opt_i_i_s(opt_info *o);
s7_int opt_i_7i_c(opt_info *o);
s7_int opt_i_7i_s(opt_info *o);
s7_int opt_i_7i_s_rand(opt_info *o);
s7_int opt_i_d_c(opt_info *o);
s7_int opt_i_d_s(opt_info *o);
s7_int opt_i_i_f(opt_info *o);
s7_int opt_i_7i_f(opt_info *o);
s7_int opt_i_7d_f(opt_info *o);
s7_int opt_i_7p_f(opt_info *o);
s7_int opt_i_7p_f_cint(opt_info *o);
s7_int opt_i_i_s_abs(opt_info *o);
s7_int opt_i_i_f_abs(opt_info *o);
bool i_idp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_7pi_ss(opt_info *o);
s7_int opt_i_pi_ss_ivref(opt_info *o);
s7_int opt_i_pi_ss_bvref(opt_info *o);
s7_int opt_i_7pi_sf(opt_info *o);
bool i_7pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_ii_cc(opt_info *o);
s7_int opt_i_ii_cs(opt_info *o);
s7_int opt_i_ii_cs_mul(opt_info *o);
s7_int opt_i_ii_sc(opt_info *o);
s7_int opt_i_ii_sc_add(opt_info *o);
s7_int opt_i_ii_sc_sub(opt_info *o);
s7_int opt_i_ii_ss(opt_info *o);
s7_int opt_i_ii_ss_add(opt_info *o);
s7_int opt_i_ii_cf(opt_info *o);
s7_int opt_i_ii_cf_mul(opt_info *o);
s7_int opt_i_ii_sf(opt_info *o);
s7_int opt_i_ii_sf_add(opt_info *o);
s7_int opt_i_ii_fc(opt_info *o);
s7_int opt_i_ii_fc_add(opt_info *o);
s7_int opt_i_ii_fc_mul(opt_info *o);
s7_int opt_i_ii_ff(opt_info *o);
s7_int opt_i_7ii_ff_quo(opt_info *o);
s7_int opt_i_7ii_fc(opt_info *o);
s7_int opt_i_ii_fco(opt_info *o);
s7_int opt_i_ii_fco_ivref_add(opt_info *o);
s7_int opt_i_7ii_fco(opt_info *o);
bool i_ii_fc_combinable(s7_scheme *sc, opt_info *opc, s7_i_ii_t func);
s7_int opt_i_7ii_cc(opt_info *o);
s7_int opt_i_7ii_cs(opt_info *o);
s7_int opt_i_7ii_sc(opt_info *o);
s7_int opt_i_7ii_ss(opt_info *o);
s7_int opt_i_7ii_cf(opt_info *o);
s7_int opt_i_7ii_sf(opt_info *o);
s7_int opt_i_7ii_ff(opt_info *o);
bool i_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_iii_fff(opt_info *o);
bool i_iii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_7pii_ssf(opt_info *o);
s7_int opt_i_7pii_ssf_vset(opt_info *o);
s7_int opt_i_7pii_ssc(opt_info *o);
s7_int opt_i_7pii_sss(opt_info *o);
s7_int opt_i_pii_sss_ivref_unchecked(opt_info *o);
s7_int opt_i_7pii_sif(opt_info *o);
s7_int opt_i_7pii_sff(opt_info *o);
bool i_7pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_7piii_sssf(opt_info *o);
s7_int opt_i_piii_sssf_ivset_unchecked(opt_info *o);
s7_int opt_i_7piii_sssc(opt_info *o);
s7_int opt_i_7piii_ssss(opt_info *o);
s7_int opt_i_7piii_sfff(opt_info *o);
bool opt_i_7piii_args(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp);
bool opt_int_vector_set(s7_scheme *sc, int32_t otype, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp);
bool i_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len);
bool i_7piii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_int opt_i_add_any_f(opt_info *o);
s7_int opt_i_add2(opt_info *o);
s7_int opt_i_mul2(opt_info *o);
s7_int opt_i_add3(opt_info *o);
s7_int opt_i_mul3(opt_info *o);
s7_int opt_i_add4(opt_info *o);
s7_int opt_i_mul4(opt_info *o);
s7_int opt_i_mul_any_f(opt_info *o);
bool i_add_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr);
s7_int opt_set_i_i_f(opt_info *o);
s7_int opt_set_i_i_fm(opt_info *o);
s7_int opt_set_i_i_fo(opt_info *o);
s7_int opt_set_i_i_fom(opt_info *o);
bool i_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len);
s7_pointer opt_do_step_i(opt_info *o);
bool int_optimize_1(s7_scheme *sc, s7_pointer form);
bool int_optimize(s7_scheme *sc, s7_pointer expr);


opt_info *alloc_opt_info(s7_scheme *sc);
s7_int opt_add_i_random_i(opt_info *o);
s7_int opt_subtract_random_i_i(opt_info *o);
s7_pointer opt_set_p_d_f_sf_add(opt_info *o);
s7_pointer opt_set_p_d_fm_sf_add(opt_info *o);


extern bool t_small_real_p[NUM_TYPES];

s7_pointer opt_float_symbol(s7_scheme *sc, s7_pointer sym);
s7_pointer opt_types_match(s7_scheme *sc, s7_pointer check, s7_pointer sym);
bool is_target_or_its_alias(const s7_pointer symbol, const s7_pointer symfunc, s7_pointer target);
bool set_i_i_f_combinable(s7_scheme *sc, opt_info *opc);
s7_double opt_d_c(opt_info *o);
s7_double opt_d_s(opt_info *o);
s7_double opt_D_s(opt_info *o);
bool opt_float_not_pair(s7_scheme *sc, s7_pointer expr);
s7_double opt_d_f(opt_info *o);
bool d_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func);
s7_double opt_d_d_c(opt_info *o);
s7_double opt_d_d_s(opt_info *o);
s7_double opt_d_d_s_abs(opt_info *o);
s7_double opt_d_7d_c(opt_info *o);
s7_double opt_d_7d_s(opt_info *o);
s7_double opt_d_d_f(opt_info *o);
s7_double opt_d_d_f_abs(opt_info *o);
s7_double opt_d_d_f_sin(opt_info *o);
s7_double opt_d_d_f_cos(opt_info *o);
s7_double opt_d_7d_f(opt_info *o);
s7_double opt_d_7d_f_divide(opt_info *o);
bool d_d_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_v(opt_info *o);
bool d_v_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_p_s(opt_info *o);
s7_double opt_d_p_f(opt_info *o);
s7_double opt_d_7p_s(opt_info *o);
s7_double opt_d_7p_f(opt_info *o);
bool d_p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7pi_sc(opt_info *o);
s7_double opt_d_7pi_ss(opt_info *o);
s7_double opt_d_7pi_sf(opt_info *o);
s7_double opt_d_7pi_ss_fvref(opt_info *o);
s7_double opt_d_7pi_ss_fvref_direct(opt_info *o);
s7_double opt_abs_d_ss_fvref(opt_info *o);
s7_double opt_d_7pi_ff(opt_info *o);
bool d_7pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_ip_ss(opt_info *o);
bool d_ip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_pd_sf(opt_info *o);
s7_double opt_d_pd_ss(opt_info *o);
bool d_pd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_vd_c(opt_info *o);
s7_double opt_d_vd_s(opt_info *o);
s7_double opt_d_vd_f(opt_info *o);
s7_double opt_d_vd_o(opt_info *o);
s7_double opt_d_vd_o1_mul(opt_info *o);
s7_double opt_d_vd_o3(opt_info *o);
s7_double opt_d_vd_ff(opt_info *o);
s7_double opt_d_vd_o1(opt_info *o);
s7_double opt_d_vd_o2(opt_info *o);
bool d_vd_f_combinable(s7_scheme *sc, int32_t start);
bool d_vd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_id_ss(opt_info *o);
s7_double opt_d_i2_mul(opt_info *o);
s7_double opt_d_id_sc(opt_info *o);
s7_double opt_d_id_cf(opt_info *o);
s7_double opt_d_id_sfo1(opt_info *o);
s7_double opt_d_id_sfo(opt_info *o);
s7_double opt_d_id_ff(opt_info *o);
bool d_id_ok_1(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, bool expr_case);
bool d_id_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_dd_cc(opt_info *o);
s7_double opt_d_dd_cs(opt_info *o);
s7_double opt_d_dd_sc(opt_info *o);
s7_double opt_d_dd_ss(opt_info *o);
s7_double opt_d_dd_ss_add(opt_info *o);
s7_double opt_d_dd_ss_mul(opt_info *o);
s7_double opt_d_dd_cf(opt_info *o);
s7_double opt_d_dd_1f_subtract(opt_info *o);
s7_double opt_d_dd_fc(opt_info *o);
s7_double opt_d_dd_fc_add(opt_info *o);
s7_double opt_d_dd_fc_fvref_add(opt_info *o);
s7_double opt_d_dd_fc_subtract(opt_info *o);
s7_double opt_d_dd_sf(opt_info *o);
s7_double opt_d_dd_sf_mul(opt_info *o);
s7_double opt_d_dd_sf_add(opt_info *o);
s7_double opt_d_dd_sf_sub(opt_info *o);
s7_double opt_d_7dd_cc(opt_info *o);
s7_double opt_d_7dd_cs(opt_info *o);
s7_double opt_d_7dd_sc(opt_info *o);
s7_double opt_d_7dd_ss(opt_info *o);
s7_double opt_d_7dd_cf(opt_info *o);
s7_double opt_d_7dd_fc(opt_info *o);
s7_double opt_d_7dd_sf(opt_info *o);
s7_double opt_d_dd_sf_mul_fvref(opt_info *o);
s7_double opt_d_dd_sfo(opt_info *o);
s7_double opt_d_7dd_sfo(opt_info *o);
bool d_dd_sf_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func);
s7_double opt_d_dd_fs(opt_info *o);
s7_double opt_d_dd_fs_mul(opt_info *o);
s7_double opt_d_dd_fs_add(opt_info *o);
s7_double opt_d_dd_fs_sub(opt_info *o);
s7_double opt_d_7dd_fs(opt_info *o);
s7_double opt_d_dd_fs_add_fvref(opt_info *o);
s7_double opt_d_dd_fso(opt_info *o);
s7_double opt_d_7dd_fso(opt_info *o);
bool d_dd_fs_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func);
s7_double opt_d_dd_ff(opt_info *o);
s7_double opt_d_dd_ff_mul(opt_info *o);
s7_double opt_d_dd_ff_square(opt_info *o);
s7_double opt_d_dd_ff_add(opt_info *o);
s7_double opt_d_dd_ff_add_mul(opt_info *o);
s7_double opt_d_dd_ff_add_fv_ref(opt_info *o);
s7_double opt_d_dd_ff_sub(opt_info *o);
s7_double opt_d_7dd_ff(opt_info *o);
s7_double opt_d_7dd_ff_add_div(opt_info *o);
s7_double opt_d_dd_ff_mul1(opt_info *o);
s7_double opt_d_dd_ff_mul2(opt_info *o);
s7_double opt_d_dd_ff_mul4(opt_info *o);
s7_double opt_d_dd_ff_o1(opt_info *o);
s7_double opt_d_dd_ff_o3(opt_info *o);
s7_double opt_d_dd_ff_o4(opt_info *o);
s7_double opt_d_dd_fff(opt_info *o);
s7_double opt_d_mm_fff(opt_info *o);
s7_double opt_d_dd_fff_rev(opt_info *o);
s7_double opt_d_dd_ff_mul_sss_unchecked(opt_info *o);
bool d_dd_ff_combinable(s7_scheme *sc, opt_info *opc, int32_t start);
s7_double opt_d_dd_cfo(opt_info *o);
s7_double opt_d_7dd_cfo(opt_info *o);
s7_double opt_d_dd_cfo1(opt_info *o);
s7_double opt_d_7dd_cfo1(opt_info *o);
bool d_dd_call_combinable(s7_scheme *sc, opt_info *opc, s7_d_dd_t func);
bool d_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_ddd_sss(opt_info *o);
s7_double opt_d_ddd_ssf(opt_info *o);
s7_double opt_d_ddd_sff(opt_info *o);
s7_double opt_d_ddd_fff(opt_info *o);
s7_double opt_d_ddd_fff1(opt_info *o);
s7_double opt_d_ddd_fff2(opt_info *o);
s7_double opt_d_ddd_fff_mul(opt_info *o);
bool d_ddd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7pid_ssf(opt_info *o);
s7_pointer opt_d_7pid_ssf_nr(opt_info *o);
s7_double opt_d_7pid_sss(opt_info *o);
s7_double opt_d_7pid_sff(opt_info *o);
s7_double opt_d_7pid_sff_fvset(opt_info *o);
s7_double opt_d_7pid_sso(opt_info *o);
s7_double opt_d_7pid_ssfo(opt_info *o);
s7_double opt_d_7pid_ssfo_fv(opt_info *o);
s7_pointer opt_d_7pid_ssfo_fv_nr(opt_info *o);
s7_pointer opt_d_7pid_ssfo_fv_add_nr(opt_info *o);
s7_pointer opt_d_7pid_ssfo_fv_sub_nr(opt_info *o);
bool d_7pid_ssf_combinable(s7_scheme *sc, opt_info *opc);
bool d_7pid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7pii_sss(opt_info *o);
s7_double opt_d_7pii_sss_unchecked(opt_info *o);
s7_double opt_d_7pii_scs(opt_info *o);
s7_double opt_d_7pii_sff(opt_info *o);
bool d_7pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7piid_sssf(opt_info *o);
s7_double opt_d_7piid_sssc(opt_info *o);
s7_double opt_d_7piid_scsf(opt_info *o);
s7_double opt_d_7piid_sfff(opt_info *o);
s7_double opt_d_7piid_sssf_unchecked(opt_info *o);
bool d_7piid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7piii_ssss(opt_info *o);
s7_double opt_d_7piii_ssss_unchecked(opt_info *o);
bool d_7piii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_7piiid_ssssf(opt_info *o);
s7_double opt_d_7piiid_ssssf_unchecked(opt_info *o);
bool d_7piiid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
bool opt_float_vector_set(s7_scheme *sc, opt_info *opc, s7_pointer v, s7_pointer indexp1, s7_pointer indexp2, s7_pointer indexp3, s7_pointer valp);
s7_double opt_d_vid_ssf(opt_info *o);
bool d_vid_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_vdd_ff(opt_info *o);
bool d_vdd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_dddd_ffff(opt_info *o);
bool d_dddd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_double opt_d_add_any_f(opt_info *o);
s7_double opt_d_multiply_any_f(opt_info *o);
bool d_add_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr);
bool d_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len);
bool d_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len);
bool opt_zero_mod(opt_info *o);
bool float_optimize_1(s7_scheme *sc, s7_pointer form);
s7_double opt_float_any(s7_scheme *sc);
s7_pointer opt_real_symbol(s7_scheme *sc, s7_pointer sym);
s7_pointer opt_simple_symbol(s7_scheme *sc, s7_pointer sym);
bool d_id_sf_combinable(s7_scheme *sc, opt_info *opc);
bool finish_dd_fso(opt_info *opc, opt_info *o1, opt_info *o2);
bool d_ddd_fff_combinable(s7_scheme *sc, opt_info *opc, int32_t start);

s7_double opt_subtract_random_f_f(opt_info *o);
s7_pointer opt_bool_any(s7_scheme *sc);
bool opt_b_s(opt_info *o);
bool opt_bool_not_pair(s7_scheme *sc, s7_pointer expr);
bool opt_b_i_s(opt_info *o);
bool opt_b_i_f(opt_info *o);
bool opt_b_d_s(opt_info *o);
bool opt_b_d_f(opt_info *o);
bool opt_b_p_s(opt_info *o);
bool opt_b_p_f(opt_info *o);
bool opt_b_7p_s(opt_info *o);
bool opt_b_7p_s_not(opt_info *o);
bool opt_b_7p_f(opt_info *o);
bool opt_b_d_s_is_positive(opt_info *o);
bool opt_b_p_s_is_integer(opt_info *o);
bool opt_b_p_s_is_pair(opt_info *o);
bool opt_b_p_f_is_string(opt_info *o);
bool opt_b_7p_s_iter_at_end(opt_info *o);
bool opt_b_7p_f_not(opt_info *o);
bool b_idp_ok(s7_scheme *sc, const s7_pointer s_func, const s7_pointer form, const s7_pointer arg_type);
bool opt_b_pp_sf(opt_info *o);
bool opt_b_pp_fs(opt_info *o);
bool opt_b_pp_ss(opt_info *o);
bool opt_b_pp_sc(opt_info *o);
bool opt_b_pp_sfo(opt_info *o);
bool opt_b_7pp_sf(opt_info *o);
bool opt_b_7pp_fs(opt_info *o);
bool opt_b_7pp_ss(opt_info *o);
bool opt_b_7pp_ss_lt(opt_info *o);
bool opt_b_7pp_ss_gt(opt_info *o);
bool opt_b_7pp_ss_char_lt(opt_info *o);
bool opt_b_7pp_sc(opt_info *o);
bool opt_b_7pp_sfo(opt_info *o);
bool opt_b_pp_sf_char_eq(opt_info *o);
bool opt_b_7pp_ff(opt_info *o);
bool opt_b_pp_ff(opt_info *o);
bool opt_b_pp_ff_char_eq(opt_info *o);
bool opt_b_pp_fc_char_eq(opt_info *o);
bool opt_b_pp_fc(opt_info *o);
bool opt_b_7pp_fc(opt_info *o);
bool opt_b_7pp_car_sf(opt_info *o);
bool b_pp_sf_combinable(s7_scheme *sc, opt_info *opc, bool bpf_case);
bool opt_b_pp_ffo(opt_info *o);
bool opt_b_pp_ffo_is_eq(opt_info *o);
bool opt_b_7pp_ffo(opt_info *o);
bool opt_b_cadr_cadr(opt_info *o);
bool b_pp_ff_combinable(s7_scheme *sc, opt_info *opc, bool bpf_case);
bool b_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2, bool bpf_case);
bool opt_b_pi_fs(opt_info *o);
bool opt_b_pi_fs_num_eq(opt_info *o);
bool opt_b_pi_fc(opt_info *o);
bool opt_b_pi_ff(opt_info *o);
bool b_pi_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg2);
bool opt_b_dd_ss(opt_info *o);
bool opt_b_dd_ss_lt(opt_info *o);
bool opt_b_dd_ss_gt(opt_info *o);
bool opt_b_dd_sc(opt_info *o);
bool opt_b_dd_sc_geq(opt_info *o);
bool opt_b_dd_sc_eq(opt_info *o);
bool opt_b_dd_sf(opt_info *o);
bool opt_b_dd_fs(opt_info *o);
bool opt_b_dd_fs_gt(opt_info *o);
bool opt_b_dd_fc(opt_info *o);
bool opt_b_dd_fc_gt(opt_info *o);
bool opt_b_dd_ff(opt_info *o);
bool b_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2);
bool opt_b_ii_ss(opt_info *o);
bool opt_b_ii_ss_lt(opt_info *o);
bool opt_b_ii_ss_gt(opt_info *o);
bool opt_b_ii_ss_leq(opt_info *o);
bool opt_b_ii_ss_geq(opt_info *o);
bool opt_b_ii_ss_eq(opt_info *o);
bool opt_b_ii_sc(opt_info *o);
bool opt_b_ii_sc_leq(opt_info *o);
bool opt_b_ii_sc_gt(opt_info *o);
bool opt_b_ii_sc_geq(opt_info *o);
bool opt_b_ii_sc_eq(opt_info *o);
bool opt_b_ii_sc_lt_2(opt_info *o);
bool opt_b_ii_sc_lt_1(opt_info *o);
bool opt_b_ii_sc_leq_0(opt_info *o);
bool opt_b_ii_sc_gt_0(opt_info *o);
bool opt_b_ii_sc_geq_0(opt_info *o);
bool opt_b_ii_sc_eq_0(opt_info *o);
bool opt_b_ii_sc_eq_1(opt_info *o);
bool opt_b_7ii_ss(opt_info *o);
bool opt_b_7ii_sc(opt_info *o);
bool opt_b_7ii_sc_bit(opt_info *o);
bool opt_b_ii_ff(opt_info *o);
bool opt_b_ii_fs(opt_info *o);
bool opt_b_ii_sf(opt_info *o);
bool opt_b_ii_sf_eq(opt_info *o);
bool opt_b_ii_fc(opt_info *o);
bool opt_b_ii_fc_eq(opt_info *o);
bool b_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, s7_pointer arg1, s7_pointer arg2);
bool opt_b_or_and(s7_scheme *sc, s7_pointer expr, int32_t len, int32_t is_and);
bool opt_b_and(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_b_or(s7_scheme *sc, s7_pointer expr, int32_t len);
bool bool_optimize_nw_1(s7_scheme *sc, s7_pointer form);
bool just_ints(s7_scheme *sc, s7_pointer form);
bool just_floats(s7_scheme *sc, s7_pointer form);
s7_pointer opt_arg_type(s7_scheme *sc, s7_pointer argp);
void check_b_types(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, bool (*fb)(opt_info *o));
s7_pointer opt_p_p_s(opt_info *o);
bool opt_car_equivalent_sf(opt_info *o);
bool opt_car_equal_sf(opt_info *o);
bool opt_is_equivalent_sfo(opt_info *o);
bool opt_is_equal_sfo(opt_info *o);
s7_pointer opt_p_substring_uncopied_ssf(opt_info *o);
bool opt_substring_equal_sf(opt_info *o);
s7_pointer opt_p_c(opt_info *o);
bool opt_and_bb(opt_info *o);
bool opt_or_bb(opt_info *o);
bool opt_and_any_b(opt_info *o);
bool opt_or_any_b(opt_info *o);
s7_pointer opt_if_bp_and(opt_info *o);
s7_pointer opt_p_ii_ss_add(opt_info *o);
s7_pointer opt_p_s(opt_info *o);
bool opt_cell_not_pair(s7_scheme *sc, s7_pointer expr);
s7_pointer opt_p_f(opt_info *o);
s7_pointer opt_p_call(opt_info *o);
bool p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_p_c(opt_info *o);
s7_pointer opt_p_i_c(opt_info *o);
s7_pointer opt_p_7i_c(opt_info *o);
s7_pointer opt_p_d_c(opt_info *o);
s7_pointer opt_p_7d_c(opt_info *o);
s7_pointer opt_p_p_s_abs(opt_info *o);
s7_pointer opt_p_p_s_random(opt_info *o);
s7_pointer opt_p_p_s_random_wrapped(opt_info *o);
s7_pointer opt_p_p_s_cdr(opt_info *o);
s7_pointer opt_p_p_f(opt_info *o);
s7_pointer opt_p_p_f1(opt_info *o);
s7_pointer opt_p_p_f_exp(opt_info *o);
s7_pointer opt_p_7d_c_random(opt_info *o);
s7_pointer opt_p_p_s_iterate(opt_info *o);
s7_pointer opt_p_p_f_iterate(opt_info *o);
s7_pointer opt_p_z_f_magnitude(opt_info *o);
s7_pointer opt_p_p_f_string_to_number(opt_info *o);
s7_pointer opt_p_p_s_iterate_unchecked(opt_info *o);
s7_pointer opt_p_p_fvref(opt_info *o);
s7_pointer opt_p_p_ivref(opt_info *o);
s7_pointer opt_p_p_vref(opt_info *o);
s7_pointer opt_p_call_f(opt_info *o);
s7_pointer opt_p_call_s(opt_info *o);
s7_pointer opt_p_call_c(opt_info *o);
bool p_p_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_i_s(opt_info *o);
s7_pointer opt_p_i_f(opt_info *o);
s7_pointer opt_p_i_f_intc(opt_info *o);
bool p_i_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_ii_ss(opt_info *o);
s7_pointer opt_p_ii_fs(opt_info *o);
s7_pointer opt_p_ii_ff_divide(opt_info *o);
s7_pointer opt_p_ii_ff(opt_info *o);
bool p_ii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_d_s(opt_info *o);
s7_pointer opt_p_d_f(opt_info *o);
bool p_d_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_dd_sc(opt_info *o);
s7_pointer opt_p_dd_cs(opt_info *o);
s7_pointer opt_p_dd_cc(opt_info *o);
bool p_dd_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_pi_ss(opt_info *o);
s7_pointer opt_p_pi_ss_sref(opt_info *o);
s7_pointer opt_p_pi_ss_sref_direct(opt_info *o);
s7_pointer opt_p_pi_ss_vref(opt_info *o);
s7_pointer opt_p_pi_ss_vref_direct(opt_info *o);
s7_pointer opt_p_pi_ss_fvref_direct(opt_info *o);
s7_pointer opt_p_pi_ss_cvref_direct(opt_info *o);
s7_pointer opt_p_pi_ss_ivref_direct(opt_info *o);
s7_pointer opt_p_pi_ss_fvref_direct_wrapped(opt_info *o);
s7_pointer opt_p_pi_ss_ivref_direct_wrapped(opt_info *o);
s7_pointer opt_p_pi_ss_pref(opt_info *o);
s7_pointer opt_p_pi_sc(opt_info *o);
s7_pointer opt_p_pi_sc_pref(opt_info *o);
s7_pointer opt_p_pi_sf(opt_info *o);
s7_pointer opt_p_pi_sf_sref(opt_info *o);
s7_pointer opt_p_pi_sf_sref_direct(opt_info *o);
s7_pointer opt_p_pi_fc(opt_info *o);
bool p_pi_ok(s7_scheme *sc, opt_info *opc, s7_pointer s_func, s7_pointer sig, s7_pointer expr);
s7_pointer opt_p_pi_fco(opt_info *o);
s7_pointer opt_p_pp_ss(opt_info *o);
s7_pointer opt_p_pp_sc(opt_info *o);
s7_pointer opt_p_pp_cs(opt_info *o);
s7_pointer opt_p_pp_sf(opt_info *o);
s7_pointer opt_p_pp_fs(opt_info *o);
s7_pointer opt_p_pp_fc(opt_info *o);
s7_pointer opt_p_pp_cc(opt_info *o);
s7_pointer opt_p_pp_cc_make_list(opt_info *o);
s7_pointer opt_p_pp_ss_href(opt_info *o);
s7_pointer opt_p_pp_sf_add(opt_info *o);
s7_pointer opt_p_pp_sf_sub(opt_info *o);
s7_pointer opt_p_pp_sf_mul(opt_info *o);
s7_pointer opt_p_pp_sf_set_car(opt_info *o);
s7_pointer opt_p_pp_sf_set_cdr(opt_info *o);
s7_pointer opt_p_pp_sf_href(opt_info *o);
s7_pointer opt_p_pp_fs_vref(opt_info *o);
s7_pointer opt_p_pp_fs_cons(opt_info *o);
s7_pointer opt_p_pp_fs_add(opt_info *o);
s7_pointer opt_p_pp_fs_sub(opt_info *o);
s7_pointer opt_p_pp_ss_lref(opt_info *o);
s7_pointer opt_p_pp_sf_lref(opt_info *o);
s7_pointer opt_p_pp_ff(opt_info *o);
s7_pointer opt_p_pp_ff_add_mul_mul(opt_info *o);
s7_pointer opt_p_pp_ff_sub_mul_mul(opt_info *o);
s7_pointer opt_p_unlet_ref(opt_info *o);
s7_pointer opt_p_rootlet_ref(opt_info *o);
bool p_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_call_ff(opt_info *o);
s7_pointer opt_p_call_fs(opt_info *o);
s7_pointer opt_p_call_sf(opt_info *o);
s7_pointer opt_p_call_fc(opt_info *o);
s7_pointer opt_p_call_cc(opt_info *o);
s7_pointer opt_p_call_sc(opt_info *o);
s7_pointer opt_p_call_ss(opt_info *o);
bool p_call_pp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
s7_pointer opt_p_pip_ssf(opt_info *o);
s7_pointer opt_p_pip_ssf_sset(opt_info *o);
s7_pointer opt_p_pip_ssf_vset(opt_info *o);
s7_pointer opt_p_pip_sss(opt_info *o);
s7_pointer opt_p_pip_sff(opt_info *o);
s7_pointer opt_p_pip_sff_lset(opt_info *o);
s7_pointer opt_p_pip_ssf1(opt_info *o);
bool p_pip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_piip_sssf(opt_info *o);
s7_pointer opt_p_piip_sssc(opt_info *o);
s7_pointer opt_p_piip_sfff(opt_info *o);
bool p_piip_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_pii_sss(opt_info *o);
s7_pointer opt_p_pii_sff(opt_info *o);
bool p_pii_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_ppi_psf(opt_info *o);
s7_pointer opt_p_ppi_psf_cpos(opt_info *o);
bool p_ppi_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_ppp_ssf(opt_info *o);
s7_pointer opt_p_ppp_hash_table_increment(opt_info *o);
s7_pointer opt_p_ppp_scs(opt_info *o);
s7_pointer opt_p_ppp_ssc(opt_info *o);
s7_pointer opt_p_ppp_sff(opt_info *o);
s7_pointer opt_p_ppp_fff(opt_info *o);
s7_pointer opt_p_ppc_slot_set(opt_info *o);
s7_pointer opt_p_pps_slot_set(opt_info *o);
s7_pointer opt_p_ppf_slot_set(opt_info *o);
bool p_ppp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_call_sss(opt_info *o);
s7_pointer opt_p_call_ccs(opt_info *o);
s7_pointer opt_p_call_scs(opt_info *o);
s7_pointer opt_p_call_css(opt_info *o);
s7_pointer opt_p_call_ssf(opt_info *o);
s7_pointer opt_p_call_ppp(opt_info *o);
bool p_call_ppp_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr);
s7_pointer opt_p_call_any(opt_info *o);
s7_pointer opt_p_call_4g(opt_info *o);
bool p_call_any_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t len);
s7_pointer opt_p_fx_any(opt_info *o);
bool p_fx_any_ok(s7_scheme *sc, opt_info *opc, s7_pointer expr);
bool p_implicit_ok(s7_scheme *sc, s7_pointer s_slot, s7_pointer expr, int32_t len);
bool opt_cell_quote(s7_scheme *sc, s7_pointer expr);
s7_pointer opt_set_p_p_f(opt_info *o);
s7_pointer opt_set_p_p_f_with_setter(opt_info *o);
s7_pointer opt_set_p_i_s(opt_info *o);
s7_pointer opt_set_p_i_f(opt_info *o);
s7_pointer opt_set_p_d_s(opt_info *o);
s7_pointer opt_set_p_d_f(opt_info *o);
s7_pointer opt_set_p_d_f_mm_add(opt_info *o);
s7_pointer opt_set_p_d_f_mm_subtract(opt_info *o);
s7_pointer opt_set_p_c(opt_info *o);
s7_pointer opt_set_p_i_fo(opt_info *o);
s7_pointer opt_set_p_i_fo_add(opt_info *o);
s7_pointer opt_set_p_i_fo1(opt_info *o);
s7_pointer opt_set_p_i_fo1_add(opt_info *o);
bool opt_cell_set(s7_scheme *sc, s7_pointer expr);
bool opt_cell_begin(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_cell_when(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_cell_cond(s7_scheme *sc, s7_pointer expr);
bool opt_cell_and(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_cell_if(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_cell_case(s7_scheme *sc, s7_pointer expr);
bool opt_cell_let_temporarily(s7_scheme *sc, s7_pointer expr, int32_t len);
bool opt_cell_do(s7_scheme *sc, s7_pointer expr, int32_t len);
bool p_syntax_ok(s7_scheme *sc, s7_pointer expr, int32_t len);
bool p_2x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart, s7_pointer form);
bool p_3x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
bool p_4x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
bool p_5x_ok(s7_scheme *sc, opt_info *opc, const s7_pointer s_func, const s7_pointer expr, int32_t pstart);
#if OPT_PRINT
bool cell_optimize_1(s7_scheme *sc, s7_pointer form, int line);
bool cell_optimize_with_line(s7_scheme *sc, s7_pointer expr, int line);
#else
bool cell_optimize_1(s7_scheme *sc, s7_pointer form);
#endif
bool p_p_f_combinable(s7_scheme *sc, opt_info *opc);
void check_unchecked(s7_scheme *sc, s7_pointer obj, s7_pointer slot, opt_info *opc, s7_pointer expr);
void fixup_p_pi_ss(opt_info *opc);
void use_slot_ref(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol);
bool opt_unlet_rootlet_ref(s7_scheme *sc, opt_info *opc, s7_pointer arg1, s7_pointer sym, s7_pointer expr);
bool p_pi_fc_combinable(s7_scheme *sc, opt_info *opc);
void check_opc_vector_wraps(opt_info *opc);
void check_opc_vector_wraps_1(opt_info *opc);
bool p_pip_ssf_combinable(s7_scheme *sc, opt_info *opc, int32_t start);
bool p_piip_to_sx(s7_scheme *sc, opt_info *opc, s7_pointer indexp1, s7_pointer indexp2, s7_pointer valp, s7_pointer obj);
bool use_pps_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer val_slot);
bool use_ppc_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol, s7_pointer value);
bool use_ppf_slot_set(s7_scheme *sc, opt_info *opc, s7_pointer let, s7_pointer symbol);
bool check_type_uncertainty(s7_scheme *sc, s7_pointer target, s7_pointer expr, opt_info *opc, int32_t start_pc);
bool set_p_i_f_combinable(s7_scheme *sc, opt_info *opc);
bool set_p_d_f_combinable(s7_scheme *sc, opt_info *opc);
bool is_some_number(s7_scheme *sc, const s7_pointer tp);
bool all_integers(s7_scheme *sc, s7_pointer expr);
bool all_floats(s7_scheme *sc, s7_pointer expr);
bool stop_is_safe(s7_scheme *sc, s7_pointer stop, s7_pointer body);
s7_pointer opt_set_car_pp_ss(opt_info *o);
s7_pointer opt_list_3c(opt_info *o);
s7_pointer opt_set_input_port_string_p_p_f(opt_info *o);
s7_pointer opt_set_output_port_string_p_p_f(opt_info *o);
s7_pointer opt_starlet_set_i(opt_info *o);
s7_pointer opt_starlet_set(opt_info *o);
s7_pointer d_to_p(opt_info *o);
s7_pointer list_increment_p_pip_unchecked(opt_info *o);
s7_pointer d_to_p_nr(opt_info *o);
s7_pointer opt_wrap_cell(s7_scheme *sc);
s7_pointer opt_begin_p_1(opt_info *o);
s7_pointer opt_begin_p(opt_info *o);
s7_pointer opt_when_p_1(opt_info *o);
s7_pointer opt_when_p(opt_info *o);
s7_pointer opt_unless_p(opt_info *o);
s7_pointer opt_cond(opt_info *top);
s7_pointer opt_cond_1(opt_info *o);
s7_pointer opt_cond_2(opt_info *o);
s7_pointer opt_or_pp(opt_info *o);
s7_pointer opt_and_pp(opt_info *o);
s7_pointer opt_or_any_p(opt_info *o);
s7_pointer opt_and_any_p(opt_info *o);
s7_pointer opt_if_nbp_s(opt_info *o);
s7_pointer opt_if_nbp_sf(opt_info *o);
s7_pointer opt_if_nbp_7sf(opt_info *o);
s7_pointer opt_if_nbp_sc(opt_info *o);
s7_pointer opt_if_nbp_7sc(opt_info *o);
s7_pointer opt_if_num_eq_ii_ss(opt_info *o);
s7_pointer opt_if_nbp_ss(opt_info *o);
s7_pointer opt_if_nbp(opt_info *o);
s7_pointer opt_if_bp_pb(opt_info *o);
s7_pointer opt_if_bp_ii_fc(opt_info *o);
s7_pointer opt_if_b7p(opt_info *o);
s7_pointer opt_if_bpp_bit(opt_info *o);
s7_pointer opt_if_bpp(opt_info *o);
s7_pointer opt_case(opt_info *o);
s7_pointer opt_let_temporarily(opt_info *o);
s7_pointer opt_do_no_vars(opt_info *o);
s7_pointer opt_do_any(opt_info *o);
s7_pointer opt_do_step_1(opt_info *o);
s7_pointer opt_do_1(opt_info *o);
s7_pointer opt_do_n(opt_info *o);
s7_pointer opt_do_very_simple(opt_info *o);
s7_pointer opt_do_prepackaged(opt_info *o);
s7_pointer opt_do_dpnr(opt_info *o);
s7_pointer opt_do_ipnr(opt_info *o);
s7_pointer opt_do_times(opt_info *o);
s7_pointer opt_do_list_simple(opt_info *o);
s7_pointer opt_p_pp_ff_add_mul_mul_1(opt_info *o, bool add_case);
s7_pointer vector_ref_pii_sss_unchecked(opt_info *o);
extern bool t_simple_p[NUM_TYPES];
extern bool t_sequence_p[NUM_TYPES];
extern s7_pointer int_zero, int_one, int_two, int_three, minus_one, minus_two, mostfix, leastfix;
extern s7_pointer real_zero, real_NaN, complex_NaN, real_pi, real_one, arity_not_set, max_arity, real_infinity, real_minus_infinity;
#ifndef DO_PRINT
#define DO_PRINT 0
#endif
s7_pointer opt_make_float(s7_scheme *sc);
s7_pointer opt_make_int(s7_scheme *sc);
s7_pointer opt_wrap_bool(s7_scheme *sc);
s7_pfunc s7_optimize_1(s7_scheme *sc, s7_pointer expr, bool nv);
s7_pointer case_value(opt_info *o);
#endif
