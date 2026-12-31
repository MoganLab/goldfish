/* s7_liii_random.h - random and random-state declarations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef S7_LIII_RANDOM_H
#define S7_LIII_RANDOM_H

#include "s7.h"

#ifdef __cplusplus
extern "C" {
#endif

#define g_random_state s7_random_state
#define g_random_state_to_list s7_random_state_to_list

double s7_next_random (s7_pointer r);

s7_pointer random_state_copy (s7_scheme* sc, s7_pointer args);
s7_pointer random_state_getter (s7_scheme* sc, s7_pointer r, s7_int loc);
s7_pointer random_state_setter (s7_scheme* sc, s7_pointer r, s7_int loc, s7_pointer val);
s7_pointer random_state_to_let (s7_scheme* sc, s7_pointer rs);

struct shared_info;
bool random_state_equal (s7_scheme* sc, s7_pointer x, s7_pointer y, struct shared_info* ci);

s7_double random_d_7d (s7_scheme* sc, s7_double x);
s7_int    random_i_7i (s7_scheme* sc, s7_int i);

s7_pointer g_random (s7_scheme* sc, s7_pointer args);
s7_pointer g_random_i (s7_scheme* sc, s7_pointer args);
s7_pointer g_random_f (s7_scheme* sc, s7_pointer args);
s7_pointer g_random_1 (s7_scheme* sc, s7_pointer args);

s7_pointer random_p_p (s7_scheme* sc, s7_pointer num);
s7_pointer random_p_p_wrapped (s7_scheme* sc, s7_pointer num);
s7_pointer random_chooser (s7_scheme* sc, s7_pointer func, int32_t args, s7_pointer expr);
s7_pointer g_add_i_random (s7_scheme* sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#endif /* S7_LIII_RANDOM_H */
