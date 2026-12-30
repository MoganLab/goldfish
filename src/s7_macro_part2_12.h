/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */



/* -------------------------------- substring -------------------------------- */





/* -------------------------------- string-copy -------------------------------- */



/* -------------------------------- string comparisons -------------------------------- */



/* string comparison bridge functions */


/* s7i_is_keyword_symbol migrated to s7_scheme_symbol.c (g_is_keyword uses sc->is_keyword_symbol directly) */
/* s7i_is_symbol_symbol migrated to s7_scheme_symbol.c (g_is_symbol uses sc->is_symbol_symbol directly) */
/* s7i_is_input_port_symbol migrated to s7_port.c (g_is_input_port uses sc->is_input_port_symbol directly) */
/* s7i_is_iterator_symbol migrated to s7_iterator.c (g_is_iterator uses sc->is_iterator_symbol directly) */
/* s7i_is_gensym_symbol migrated to s7_scheme_symbol.c (g_is_gensym uses sc->is_gensym_symbol directly) */
/* s7i_is_syntax_symbol migrated to s7_scheme_symbol.c (g_is_syntax uses sc->is_syntax_symbol directly) */
/* s7i_is_let_symbol migrated to s7_scheme_let.c (g_is_let uses sc->is_let_symbol directly) */
/* s7i_is_c_object_symbol migrated to s7_c_object.c (g_is_c_object uses sc->is_c_object_symbol directly) */

/* bridge functions for s7_scheme_predicate.c migration */
/* s7i_has_methods migrated to s7_scheme_let.c (g_is_openlet uses has_methods macro directly) */
/* s7i_is_funclet migrated to s7_scheme_let.c (g_is_funclet uses is_funclet macro directly) */
/* s7i_is_maclet migrated to s7_scheme_let.c (g_is_funclet uses is_maclet macro directly) */
/* s7i_is_openlet_symbol migrated to s7_scheme_let.c (g_is_openlet uses sc->is_openlet_symbol directly) */
/* s7i_is_funclet_symbol migrated to s7_scheme_let.c (g_is_funclet uses sc->is_funclet_symbol directly) */

/* bridge functions for g_c_pointer_info and g_c_pointer_type migration */

/* bridge functions for g_tree_is_cyclic and g_type_of migration */





