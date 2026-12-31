#ifndef S7_EQUIV_AUX_H
#define S7_EQUIV_AUX_H

bool complex_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool real_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool fraction_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
bool integer_equivalent(s7_scheme *sc, s7_pointer x, s7_pointer y, shared_info_t *ci);
#endif /* S7_EQUIV_AUX_H */
