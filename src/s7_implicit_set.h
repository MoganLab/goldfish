#ifndef S7_IMPLICIT_SET_H
#define S7_IMPLICIT_SET_H
#include "s7_reader.h"

goto_t set_implicit(s7_scheme *sc);
goto_t call_set_implicit(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val, s7_pointer form);
goto_t set_implicit_syntax(s7_scheme *sc, s7_pointer wlet);
goto_t set_implicit_iterator(s7_scheme *sc, s7_pointer iter);
goto_t set_implicit_closure(s7_scheme *sc, s7_pointer fnc);
goto_t set_implicit_c_function(s7_scheme *sc, s7_pointer fnc);
goto_t set_implicit_let(s7_scheme *sc, s7_pointer let, s7_pointer inds, s7_pointer val, s7_pointer form);
goto_t set_implicit_hash_table(s7_scheme *sc, s7_pointer table, s7_pointer inds, s7_pointer val, s7_pointer form);
goto_t set_implicit_pair(s7_scheme *sc, s7_pointer lst, s7_pointer inds, s7_pointer val, s7_pointer form);
goto_t set_implicit_string(s7_scheme *sc, s7_pointer str, s7_pointer inds, s7_pointer val, s7_pointer form);
bool op_implicit_string_ref_a(s7_scheme *sc);
goto_t set_implicit_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer inds, s7_pointer val, s7_pointer form);
goto_t set_implicit_vector(s7_scheme *sc, s7_pointer vect, s7_pointer inds, s7_pointer val, s7_pointer form);
void setup_eval_args_pair(s7_scheme *sc, s7_pointer obj, s7_pointer inds, s7_pointer val);
bool op_implicit_vector_ref_aa(s7_scheme *sc);
bool set_pair4(s7_scheme *sc, s7_pointer obj, s7_pointer index1, s7_pointer index2, s7_pointer value);
bool pair4_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer index1, s7_pointer index2, s7_pointer value);
bool set_pair3(s7_scheme *sc, s7_pointer obj, s7_pointer arg, s7_pointer value);
bool pair3_cfunc(s7_scheme *sc, s7_pointer obj, s7_pointer setf, s7_pointer arg, s7_pointer value);
#endif /* S7_IMPLICIT_SET_H */
