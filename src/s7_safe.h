/* s7_safe.h - symbol safety analysis helpers (extracted from s7.c) */
#ifndef S7_SAFE_H
#define S7_SAFE_H
#ifdef __cplusplus
extern "C" {
#endif
bool do_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool let_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool let_symbol_is_safe_or_listed(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool let_star_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool pair_symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool symbol_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool unsafe_is_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
bool symbols_are_safe(s7_scheme *sc, s7_pointer sym, s7_pointer var_list);
#ifdef __cplusplus
}
#endif
#endif
