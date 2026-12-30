#ifndef S7_SLOT_LOOKUP_H
#define S7_SLOT_LOOKUP_H

bool direct_assq(const s7_pointer symbol, s7_pointer symbols);
bool direct_translucent_member(const s7_pointer symbol, s7_pointer symbols);
bool direct_memq(const s7_pointer symbol, s7_pointer symbols);
s7_pointer s7_symbol_set_value(s7_scheme *sc, s7_pointer sym, s7_pointer val);
s7_pointer s7_symbol_local_value(s7_scheme *sc, s7_pointer sym, s7_pointer let);
s7_pointer s7_symbol_value(s7_scheme *sc, s7_pointer sym);
s7_pointer symbol_to_local_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer let);
void s7_slot_set_real_value(s7_scheme *sc, s7_pointer slot, s7_double value);
s7_pointer s7_slot_set_value(s7_scheme *sc, s7_pointer slot, s7_pointer value);
s7_pointer s7_slot_value(s7_pointer slot);
s7_pointer lookup_slot_with_let(s7_scheme *sc, s7_pointer symbol, s7_pointer let);
s7_pointer s7_slot(s7_scheme *sc, s7_pointer symbol);
s7_pointer lookup_slot_from(s7_pointer symbol, s7_pointer let);
s7_pointer s7i_lookup_p_p(s7_scheme *sc, s7_pointer symbol);
s7_pointer inline_lookup_from(s7_scheme *sc, const s7_pointer symbol, s7_pointer let);
bool is_proper_quote(s7_scheme *sc, s7_pointer p);
#endif /* S7_SLOT_LOOKUP_H */
