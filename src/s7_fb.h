#ifndef S7_FB_H
#define S7_FB_H

void fb_if_annotate(s7_scheme *sc, s7_pointer code, s7_pointer form);
void fb_annotate(s7_scheme *sc, s7_pointer form, s7_pointer fx_expr, opcode_t op);
s7_pointer fx_to_fb(s7_scheme *sc, s7_function fx);
bool fb_leq_ui(s7_scheme *sc, s7_pointer expr);
bool fb_leq_ti(s7_scheme *sc, s7_pointer expr);
bool fb_leq_ss(s7_scheme *sc, s7_pointer expr);
bool fb_geq_ss(s7_scheme *sc, s7_pointer expr);
bool fb_gt_ss(s7_scheme *sc, s7_pointer expr);
bool fb_gt_tu(s7_scheme *sc, s7_pointer expr);
bool fb_num_eq_s0f(s7_scheme *sc, s7_pointer expr);
bool fb_num_eq_s0(s7_scheme *sc, s7_pointer expr);
bool fb_num_eq_ss(s7_scheme *sc, s7_pointer expr);
bool fb_lt_ts(s7_scheme *sc, s7_pointer expr);
bool fb_lt_ss(s7_scheme *sc, s7_pointer expr);
#endif /* S7_FB_H */
