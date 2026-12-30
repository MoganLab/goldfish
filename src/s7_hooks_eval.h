#ifndef S7_HOOKS_EVAL_H
#define S7_HOOKS_EVAL_H

bool call_begin_hook(s7_scheme *sc);
void s7_set_begin_hook(s7_scheme *sc, void (*hook)(s7_scheme *sc, bool *val));
s7_pointer g_hook_set_functions(s7_scheme *sc, s7_pointer args);
s7_pointer g_hook_functions(s7_scheme *sc, s7_pointer args);
s7_pointer s7_hook_set_functions(s7_scheme *sc, s7_pointer hook, s7_pointer functions);
s7_pointer s7_hook_functions(s7_scheme *sc, s7_pointer hook);
#endif /* S7_HOOKS_EVAL_H */
