/* s7_hash.h - internal declarations for s7_hash.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_HASH_H
#define S7_HASH_H

#include "s7_defs.h"
#include <stdbool.h>



#ifdef __cplusplus
extern "C" {
#endif

void free_hash_table(s7_scheme *sc, s7_pointer table);
void s7i_set_weak_hash_table(s7_pointer p);
void s7i_set_weak_hash_table_iters(s7_pointer p, s7_int val);
s7_pointer make_hash_table_procedures(s7_scheme *sc);
s7_pointer copy_hash_table_procedures(s7_scheme *sc, s7_pointer table);
s7_pointer g_set_hash_table_key_typer(s7_scheme *sc, s7_pointer args);
s7_pointer g_set_hash_table_value_typer(s7_scheme *sc, s7_pointer args);
s7_pointer make_dummy_hash_table(s7_scheme *sc);
hash_entry_t *hash_equal_syntax(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_symbol(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_int(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_float(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_number_num_eq(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_char(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_string(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_eq(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_eqv(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_equal_eq(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_c_function(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_closure(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_equal(s7_scheme *sc, s7_pointer table, s7_pointer key);
hash_entry_t *hash_equivalent(s7_scheme *sc, s7_pointer table, s7_pointer key);
bool hash_keys_not_cyclic(s7_scheme *sc, s7_pointer hash);
s7_pointer s7i_make_hash_table_1(s7_scheme *sc, s7_pointer args, s7_pointer caller);
const char *hash_table_checker_name(s7_scheme *sc, s7_pointer table);
void init_hash_maps(void);
s7_pointer hash_table_ref_p_pp(s7_scheme *sc, s7_pointer table, s7_pointer key);
bool op_implicit_hash_table_ref_a(s7_scheme *sc);
s7_pointer fx_implicit_hash_table_ref_a(s7_scheme *sc, s7_pointer arg);
bool op_implicit_hash_table_ref_aa(s7_scheme *sc);
s7_pointer hash_table_ref_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
void cull_weak_hash_table(s7_scheme *sc, s7_pointer table);
s7_pointer hash_table_typer_symbol(s7_scheme *sc, s7_pointer typer);
s7_pointer hash_table_set_p_ppp(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value);
s7_pointer hash_table_set_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer s7i_hash_table_add(s7_scheme *sc, s7_pointer table, s7_pointer key, s7_pointer value);
s7_pointer s7i_hash_table_1(s7_scheme *sc, s7_pointer args, s7_pointer caller);
s7_pointer hash_table_copy(s7_scheme *sc, s7_pointer old_table, s7_pointer new_table, s7_int start, s7_int end);
s7_pointer hash_table_fill(s7_scheme *sc, s7_pointer args);
s7_pointer hash_table_reverse(s7_scheme *sc, s7_pointer old_table);

extern hash_map_t default_hash_map[NUM_TYPES];
bool floats_are_equivalent(s7_scheme *sc, s7_double x, s7_double y);

#ifdef __cplusplus
}
#endif

#define H_hash_table_size "(hash-table-size obj) returns the number of entries in the hash-table obj"
#define Q_hash_table_size s7_make_signature(sc, 2, sc->is_integer_symbol, sc->is_hash_table_symbol)
#define H_hash_table_key_typer "(hash-table-key-typer hash) returns the hash-table's key type checking function"
#define Q_hash_table_key_typer s7_make_signature(sc, 2, s7_make_signature(sc, 2, sc->not_symbol, sc->is_procedure_symbol), sc->is_hash_table_symbol)
#define H_hash_table_value_typer "(hash-table-value-typer hash) returns the hash-table's value type checking function"
#define Q_hash_table_value_typer s7_make_signature(sc, 2, s7_make_signature(sc, 2, sc->not_symbol, sc->is_procedure_symbol), sc->is_hash_table_symbol)
#define H_hash_code "(hash-code obj (eqfunc)) returns an integer suitable for use as a hash code for obj."
#define Q_hash_code s7_make_signature(sc, 3, sc->is_integer_symbol, sc->T, sc->T)
#define H_is_eq "(eq? obj1 obj2) returns #t if obj1 is eq to (the same object as) obj2"
#define Q_is_eq sc->pcl_bt
#define H_is_eqv "(eqv? obj1 obj2) returns #t if obj1 is equivalent to obj2"
#define Q_is_eqv sc->pcl_bt
#define H_is_equal "(equal? obj1 obj2) returns #t if obj1 is equal to obj2"
#define Q_is_equal sc->pcl_bt
#define H_is_equivalent "(equivalent? obj1 obj2) returns #t if obj1 is close enough to obj2."
#define Q_is_equivalent sc->pcl_bt
#define H_make_hash_table "(s7-make-hash-table (size 8) eq-func typer) returns a new hash table. eq-func is the function \
used to check equality of keys; it usually defaults to equal?. typer sets the types of the keys and values that are allowed \
in the table; it is a cons, defaulting to (cons #t #t) which means any types are allowed.\n"
#define Q_make_hash_table s7_make_signature(sc, 4, sc->is_hash_table_symbol, sc->is_integer_symbol, \
s7_make_signature(sc, 3, sc->is_procedure_symbol, sc->is_pair_symbol, sc->not_symbol), \
s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol))
#define H_make_weak_hash_table "(make-weak-hash-table (size 8) eq-func typers) returns a new weak hash table"
#define Q_make_weak_hash_table s7_make_signature(sc, 4, sc->is_weak_hash_table_symbol, sc->is_integer_symbol, \
s7_make_signature(sc, 3, sc->is_procedure_symbol, sc->is_pair_symbol, sc->not_symbol), \
s7_make_signature(sc, 2, sc->is_pair_symbol, sc->not_symbol))
#define H_is_weak_hash_table "(weak-hash-table? obj) returns #t if obj is a weak hash-table"
#define Q_is_weak_hash_table sc->pl_bt
#define H_hash_table_ref "(hash-table-ref table key) returns the value associated with key in the hash table"
#define Q_hash_table_ref s7_make_circular_signature(sc, 2, 3, sc->T, sc->is_hash_table_symbol, sc->T)
#define H_hash_table_set "(s7-hash-table-set! table key value) sets the value associated with key in the hash table to value"
#define Q_hash_table_set s7_make_signature(sc, 4, sc->T, sc->is_hash_table_symbol, sc->T, sc->T)
#define H_hash_table "(hash-table ...) returns a hash-table containing the symbol/value pairs passed as its arguments. \
That is, (hash-table 'a 1 'b 2) returns a new hash-table with the two key/value pairs preinstalled."
#define Q_hash_table s7_make_circular_signature(sc, 1, 2, sc->is_hash_table_symbol, sc->T)
#define H_weak_hash_table "(weak-hash-table ...) returns a weak-hash-table containing the symbol/value pairs passed as its arguments. \
That is, (weak-hash-table 'a 1 'b 2) returns a new weak-hash-table with the two key/value pairs preinstalled."
#define Q_weak_hash_table Q_hash_table

s7_pointer hash_table_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer unused_expr);
s7_pointer is_eq_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_eqv_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equal_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
s7_pointer is_equivalent_p_pp(s7_scheme *sc, s7_pointer a, s7_pointer b);
hash_entry_t *hash_empty(s7_scheme *sc, s7_pointer table, s7_pointer key);

#ifndef hash_loc
#define hash_loc(Sc, Table, Key) (*(hash_table_mapper(Table)[type(Key)]))(Sc, Table, Key)
#endif


s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
#endif
