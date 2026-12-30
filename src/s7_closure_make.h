#ifndef S7_CLOSURE_MAKE_H
#define S7_CLOSURE_MAKE_H

s7_pointer cons_unchecked_with_type(s7_scheme *sc, s7_pointer p, s7_pointer a, s7_pointer b);
s7_pointer make_closure(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity);
s7_pointer make_closure_gc_checked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity);
s7_pointer make_macro(s7_scheme *sc, opcode_t op, bool named);
s7_pointer cur_op_to_caller(s7_scheme *sc, opcode_t op);
bool tree_has_definer(s7_scheme *sc, s7_pointer tree);
s7_pointer add_profile(s7_scheme *sc, s7_pointer code);
s7_pointer add_trace(s7_scheme *sc, s7_pointer code);
#endif /* S7_CLOSURE_MAKE_H */
