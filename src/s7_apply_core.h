#ifndef S7_APPLY_CORE_H
#define S7_APPLY_CORE_H

s7_pointer apply_list_star(s7_scheme *sc, s7_pointer d);
void apply_list_error_nr(s7_scheme *sc, s7_pointer lst);
s7_pointer g_apply(s7_scheme *sc, s7_pointer args);
s7_pointer s7_apply_function(s7_scheme *sc, s7_pointer fnc, s7_pointer args);
s7_pointer apply_method_closure(s7_scheme *sc, s7_pointer func, s7_pointer args);
s7_pointer implicit_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices);
s7_pointer implicit_index(s7_scheme *sc, s7_pointer obj, s7_pointer indices);
inline void fill_star_defaults(s7_scheme *sc, s7_pointer func, int32_t start_arg, int32_t n_args, s7_pointer par);
s7_pointer set_c_function_star_args(s7_scheme *sc);
s7_pointer set_c_function_star_defaults(s7_scheme *sc, int32_t num);
s7_pointer s7_apply_function_star(s7_scheme *sc, s7_pointer fnc, s7_pointer args);

#endif
