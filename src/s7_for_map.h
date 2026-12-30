#ifndef S7_FOR_MAP_H
#define S7_FOR_MAP_H

void inline_op_map_gather(s7_scheme *sc);
s7_pointer revappend(s7_scheme *sc, s7_pointer a, s7_pointer b);
bool op_map_2(s7_scheme *sc);
bool op_map_1(s7_scheme *sc);
bool op_map(s7_scheme *sc);
s7_pointer g_map(s7_scheme *sc, s7_pointer args);
s7_pointer g_map_closure_2(s7_scheme *sc, s7_pointer clo, s7_pointer seq1, s7_pointer seq2);
s7_pointer g_map_closure(s7_scheme *sc, s7_pointer clo, s7_pointer seq);
bool inline_op_for_each_2(s7_scheme *sc);
bool inline_op_for_each_1(s7_scheme *sc);
bool op_for_each(s7_scheme *sc);
s7_pointer g_for_each(s7_scheme *sc, s7_pointer args);
s7_pointer g_for_each_closure_2(s7_scheme *sc, s7_pointer clo, s7_pointer seq1, s7_pointer seq2);
s7_pointer g_for_each_closure(s7_scheme *sc, s7_pointer clo, s7_pointer seq);
#endif /* S7_FOR_MAP_H */
