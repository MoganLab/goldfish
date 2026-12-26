/* s7_do.h - internal declarations for s7_do (extracted from s7.c)

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef S7_DO_H
#define S7_DO_H


#ifdef __cplusplus
extern "C" {
#endif

bool opt_do_copy(s7_scheme *sc, opt_info *o, s7_int start, s7_int stop);
bool opt_dotimes(s7_scheme *sc, s7_pointer code, s7_pointer scc, bool loop_end_ok);
bool do_let(s7_scheme *sc, s7_pointer step_slot, s7_pointer scc);
bool do_let_or_dotimes(s7_scheme *sc, s7_pointer code, bool loop_end_ok);

#ifdef __cplusplus
}
#endif

#endif /* S7_DO_H */
