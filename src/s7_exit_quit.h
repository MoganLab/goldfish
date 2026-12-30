#ifndef S7_EXIT_QUIT_H
#define S7_EXIT_QUIT_H

s7_pointer g_exit(s7_scheme *sc, s7_pointer args);
s7_pointer g_emergency_exit(s7_scheme *sc, s7_pointer args);
void s7_quit(s7_scheme *sc);
s7_pointer s7_type_of(s7_scheme *sc, s7_pointer arg);
#endif /* S7_EXIT_QUIT_H */
