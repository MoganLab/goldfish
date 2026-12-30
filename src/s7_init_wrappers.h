#ifndef S7_INIT_WRAPPERS_H
#define S7_INIT_WRAPPERS_H

s7_pointer syntax(s7_scheme *sc, const char *name, opcode_t op, s7_pointer min_args, s7_pointer max_args, const char *doc);
void init_syntax(s7_scheme *sc);
void init_wrappers(s7_scheme *sc);
void init_setters(s7_scheme *sc);
#endif /* S7_INIT_WRAPPERS_H */
