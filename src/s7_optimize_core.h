#ifndef S7_OPTIMIZE_CORE_H
#define S7_OPTIMIZE_CORE_H

void optimize_lambda(s7_scheme *sc, bool unstarred_lambda, s7_pointer func, s7_pointer pars, s7_pointer body);
body_t wrapped_body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end);
body_t body_is_safe(s7_scheme *sc, s7_pointer func, s7_pointer body, bool at_end);
opt_t optimize(s7_scheme *sc, s7_pointer code, int32_t hop, s7_pointer let_or_list);
opt_t optimize_expression(s7_scheme *sc, s7_pointer expr, int32_t hop, s7_pointer let_or_list, bool export_ok);
s7_pointer find_uncomplicated_symbol(s7_scheme *sc, s7_pointer symbol, s7_pointer symbols);
#endif /* S7_OPTIMIZE_CORE_H */
