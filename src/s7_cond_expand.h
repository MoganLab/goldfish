#ifndef S7_COND_EXPAND_H
#define S7_COND_EXPAND_H

s7_pointer g_cond_expand(s7_scheme *sc, s7_pointer args);
s7_pointer cond_expand_clause_to_tree(s7_scheme *sc, s7_pointer clause);
s7_pointer g_reader_cond(s7_scheme *sc, s7_pointer args);
#endif /* S7_COND_EXPAND_H */
