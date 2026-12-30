#ifndef S7_PUBLIC_API_H
#define S7_PUBLIC_API_H

s7_pointer s7_make_safe_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc);
s7_pointer s7_make_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc);
s7_pointer g_exit(s7_scheme *sc, s7_pointer args);
s7_pointer g_emergency_exit(s7_scheme *sc, s7_pointer args);
void s7_quit(s7_scheme *sc);
s7_pointer s7_type_of(s7_scheme *sc, s7_pointer arg);
s7_pointer s7_call_with_location(s7_scheme *sc, s7_pointer func, s7_pointer args, const char *caller, const char *file, s7_int line);
s7_pointer s7_call(s7_scheme *sc, s7_pointer func, s7_pointer args);
s7_pointer g_eval(s7_scheme *sc, s7_pointer args);
s7_pointer s7_eval_with_location(s7_scheme *sc, s7_pointer code, s7_pointer let, const char *caller, const char *file, s7_int line);
s7_pointer s7_eval(s7_scheme *sc, s7_pointer code, s7_pointer let);
#endif /* S7_PUBLIC_API_H */
