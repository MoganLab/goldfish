#ifndef S7_CL_META_H
#define S7_CL_META_H

int32_t closure_length(s7_scheme *sc, s7_pointer clo);
s7_pointer make_closure_unchecked(s7_scheme *sc, s7_pointer args, s7_pointer code, s7_uint type, int32_t arity);
bool is_h_optimized(s7_pointer p);
#endif /* S7_CL_META_H */