#ifndef S7_EVAL_ARGS_H
#define S7_EVAL_ARGS_H

bool eval_car_pair(s7_scheme *sc);
void eval_args_pair_car(s7_scheme *sc);
bool eval_args_last_arg(s7_scheme *sc);
s7_pointer unbound_args_last_arg(s7_scheme *sc, s7_pointer head);
void eval_last_arg(s7_scheme *sc, s7_pointer head);
s7_pointer unbound_last_arg(s7_scheme *sc, s7_pointer head);
bool eval_args_no_eval_args(s7_scheme *sc);
void check_for_cyclic_code(s7_scheme *sc, s7_pointer code);
opcode_t fixup_macro_d(s7_scheme *sc, opcode_t op, s7_pointer mac);
s7_pointer check_autoload_and_error_hook(s7_scheme *sc, s7_pointer sym);
s7_pointer loaded_library(s7_scheme *sc, const char *file);
#endif /* S7_EVAL_ARGS_H */
