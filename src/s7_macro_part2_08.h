/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */


/* -------------------------------- tree-cyclic? -------------------------------- */




/* -------------------------------- defined? -------------------------------- */











/* (define (func a) (let ((cvar (+ a 1))) cvar)) (define-constant cvar 23) (func 1) -> ;can't bind an immutable object: cvar
 * (let ((aaa 1)) (define-constant aaa 32) (set! aaa 3)) -> set!: can't alter immutable object: aaa
 */



/* -------------------------------- keyword? -------------------------------- */

/* -------------------------------- string->keyword -------------------------------- */

/* -------------------------------- keyword->symbol -------------------------------- */

/* -------------------------------- symbol->keyword -------------------------------- */
#define symbol_to_keyword(Sc, Sym) s7_make_keyword(Sc, symbol_name(Sym))

/* -------------------------------- c-pointer? -------------------------------- */

/* -------------------------------- c-pointer -------------------------------- */




#define NUM_C_POINTER_WRAPPERS 16 /* need at least 9 for gsl */




/* -------------------------------- c-pointer-info -------------------------------- */

/* -------------------------------- c-pointer-type -------------------------------- */

/* -------------------------------- c-pointer-weak1/2 -------------------------------- */

/* -------------------------------- c-pointer->list -------------------------------- */

