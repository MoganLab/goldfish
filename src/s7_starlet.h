#ifndef S7_STARLET_H
#define S7_STARLET_H

#include "s7.h"

s7_int starlet_length(void);
#ifdef __cplusplus
extern "C" {
#endif

s7_pointer make_starlet(s7_scheme *sc);
s7_pointer starlet(s7_scheme *sc, s7_int choice);
s7_pointer starlet_set_1(s7_scheme *sc, s7_pointer sym, s7_pointer val);
s7_pointer starlet_make_iterator(s7_scheme *sc, s7_pointer iter);
void init_starlet_immutable_field(void);
bool is_starlet_field_immutable(s7_int field);
void r7rs_init(s7_scheme *sc);
no_return void starlet_wrong_type_error_nr(s7_scheme *sc, s7_pointer caller, s7_pointer arg, s7_pointer typ);

/* bridge helpers implemented in s7.c */
bool s7i_star_number_sep_char(char c);
s7_pointer s7i_star_profile_out_fn(s7_scheme *sc, s7_pointer args);

#ifdef __cplusplus
}
#endif

#endif /* S7_STARLET_H */
