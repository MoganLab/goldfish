#ifndef S7_DILAMBDA_H
#define S7_DILAMBDA_H

s7_pointer sanitize_history(s7_scheme *sc, s7_pointer code);
bool s7_set_history_enabled(s7_scheme *sc, bool enabled);
bool s7_history_enabled(s7_scheme *sc);
s7_pointer s7_history(s7_scheme *sc);
s7_pointer s7_add_to_history(s7_scheme *sc, s7_pointer entry);
s7_pointer s7_typed_dilambda(s7_scheme *sc, const char *name, s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args, s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args, const char *documentation, s7_pointer get_sig, s7_pointer set_sig);
s7_pointer s7_dilambda(s7_scheme *sc, const char *name, s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args, s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args, const char *documentation);
s7_pointer s7_dilambda_with_environment(s7_scheme *sc, s7_pointer let, const char *name, s7_pointer (*getter)(s7_scheme *sc, s7_pointer args), s7_int get_req_args, s7_int get_opt_args, s7_pointer (*setter)(s7_scheme *sc, s7_pointer args), s7_int set_req_args, s7_int set_opt_args, const char *documentation);
#endif /* S7_DILAMBDA_H */
