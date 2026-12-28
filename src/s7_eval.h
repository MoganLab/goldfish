/* s7_eval.h - AST predicates for eval syntax analysis (extracted from s7.c) */
#ifndef S7_EVAL_H
#define S7_EVAL_H
#ifdef __cplusplus
extern "C" {
#endif
bool is_undefined_feed_to(s7_scheme *sc, const s7_pointer sym);
bool is_all_fxable(s7_scheme *sc, s7_pointer exprs);
bool tree_has_definer_or_binder(s7_scheme *sc, s7_pointer tree);
#ifdef __cplusplus
}
#endif
#endif
