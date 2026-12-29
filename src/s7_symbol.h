/* s7_symbol.h - internal declarations for s7_symbol.c (extracted from s7.c)
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_SYMBOL_H
#define S7_SYMBOL_H

#include "s7_defs.h"
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

uint8_t *alloc_symbol(s7_scheme *sc);
s7_pointer make_semipermanent_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value);
s7_pointer new_symbol(s7_scheme *sc, const char *name, s7_int len, s7_uint hash, uint32_t location);
s7_pointer symbol_table_find_by_name(s7_scheme *sc, const char *name, s7_uint hash, uint32_t location, s7_int len);
s7_pointer g_symbol_table(s7_scheme *sc, s7_pointer unused_args);
void remove_gensym_from_symbol_table(s7_scheme *sc, s7_pointer sym);
s7_pointer g_gensym(s7_scheme *sc, s7_pointer args);
void s7i_string_append_length_error(s7_scheme *sc, s7_pointer caller, s7_int len);
bool s7i_is_string_append_or_symbol_caller(s7_scheme *sc, s7_pointer caller);
s7_pointer mark_as_symbol_from_symbol(s7_pointer sym);
s7_pointer g_symbol(s7_scheme *sc, s7_pointer args);
s7_pointer symbol_p_pp(s7_scheme *sc, s7_pointer str1, s7_pointer str2);
s7_pointer g_symbol_set_initial_value(s7_scheme *sc, s7_pointer args);
bool is_eq_initial_value(s7_pointer symbol, s7_pointer other);
bool is_eq_initial_c_function_data(s7_pointer symbol, s7_pointer s_func);
void copy_initial_value(s7_scheme *sc, s7_pointer sym);

#ifdef __cplusplus
}
#endif

#define H_symbol_table "(symbol-table) returns a vector containing the current contents (symbols) of s7's symbol-table"
#define Q_symbol_table s7_make_signature(sc, 1, sc->is_vector_symbol)
#define H_gensym "(gensym (prefix \"gensym\")) returns a new, unused symbol"
#define Q_gensym s7_make_signature(sc, 2, sc->is_gensym_symbol, sc->is_string_symbol)
#define H_symbol "(symbol str ...) returns its string arguments concatenated and converted to a symbol"
#define Q_symbol s7_make_circular_signature(sc, 1, 2, sc->is_symbol_symbol, sc->is_string_symbol)


/* Functions migrated from src/s7.c */
s7_pointer copy_body(s7_scheme *sc, s7_pointer p);
s7_pointer copy_closure(s7_scheme *sc, s7_pointer fnc);
s7_pointer is_defined_chooser(s7_scheme *sc, s7_pointer func, int32_t args, s7_pointer expr);
bool s7_is_defined(s7_scheme *sc, const char *name);
bool is_defined_b_7p(s7_scheme *sc, s7_pointer sym);
bool is_defined_b_7pp(s7_scheme *sc, s7_pointer sym, s7_pointer let);
void s7_define(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value) /* assumes let is a let */;
s7_pointer s7_define_variable(s7_scheme *sc, const char *name, s7_pointer value);
s7_pointer s7_define_variable_with_documentation(s7_scheme *sc, const char *name, s7_pointer value, const char *help);
s7_pointer s7_define_constant_with_environment(s7_scheme *sc, s7_pointer let, const char *name, s7_pointer value);
s7_pointer s7_define_constant(s7_scheme *sc, const char *name, s7_pointer value);
s7_pointer s7_define_constant_with_documentation(s7_scheme *sc, const char *name, s7_pointer value, const char *help);

/* Functions migrated from src/s7.c */
s7_uint raw_string_hash(const uint8_t *key, s7_int len) /* used in symbols, hash-tables */;
s7_pointer inline_make_symbol(s7_scheme *sc, const char *name, s7_int len) /* inline out: ca 40=2% in tload */;
s7_pointer make_symbol(s7_scheme *sc, const char *name, s7_int len);
s7_pointer s7_make_symbol(s7_scheme *sc, const char *name);
bool is_gensym_b_p(s7_pointer g);
s7_pointer s7i_make_symbol_with_length(s7_scheme *sc, const char *name, s7_int len);
s7_pointer s7i_initial_value(s7_pointer symbol);
void s7i_set_initial_value(s7_pointer symbol, s7_pointer value);
bool s7i_initial_value_is_defined(s7_scheme *sc, s7_pointer symbol);
s7_pointer s7_name_to_value(s7_scheme *sc, const char *name);
s7_pointer s7i_nil_string(void);
s7_pointer s7i_set_plist_2(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
s7_pointer s7i_set_ulist_1(s7_scheme *sc, s7_pointer x1, s7_pointer x2);
void s7i_set_string_value(s7_pointer str, const char *val);
char *s7i_string_value_ptr(s7_pointer str);
s7_pointer make_string_with_length(s7_scheme *sc, const char *str, s7_int len);
s7_pointer g_string_to_symbol_1(s7_scheme *sc, s7_pointer str, s7_pointer caller);
s7_pointer s7_symbol_initial_value(s7_pointer symbol);
/* inline */ void clear_small_symbol_set(s7_scheme *sc);
#endif /* S7_SYMBOL_H */
