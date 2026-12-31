/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */















/* -------------------------------- values -------------------------------- */






/* -------------------------------- list-values -------------------------------- */





/* -------------------------------- apply-values -------------------------------- */

/* (apply values ...) replaces (unquote_splicing ...)
 *   (define-macro (hi a) `(+ 1 ,a) == (list '+ 1 a)
 *   (define-macro (hi a) `(+ 1 ,@a) == (list '+ 1 (apply values a))
 * this is not the same as CL's quasiquote; for example:
 *   [1]> (let ((a 1) (b 2)) `(,a ,@b)) -> '(1 . 2) but in s7 this is an error.
 * also in CL the target of ,@ can apparently be a circular list
 */


/* -------------------------------- quasiquote -------------------------------- */







/* -------------------------------- choosers -------------------------------- */









/* ---------------- *unbound-variable-hook* ---------------- */
