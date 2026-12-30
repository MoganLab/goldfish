#ifndef S7_CHECK_LAMBDA_H
#define S7_CHECK_LAMBDA_H

void check_lambda_args(s7_scheme *sc, s7_pointer args, int32_t *arity, s7_pointer form);
s7_pointer check_lambda_star_args(s7_scheme *sc, s7_pointer args, s7_pointer body, s7_pointer form);
int32_t check_lambda(s7_scheme *sc, s7_pointer form, bool opt);
void check_lambda_star(s7_scheme *sc);
void check_let_one_var(s7_scheme *sc, s7_pointer form, s7_pointer start);
s7_pointer check_named_let(s7_scheme *sc, int32_t vars);
#endif /* S7_CHECK_LAMBDA_H */
