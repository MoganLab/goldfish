/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */








/* -------------------------------- let-temporarily -------------------------------- */








































/* -------------------------------- quote -------------------------------- */



/* -------------------------------- and -------------------------------- */



/* -------------------------------- or -------------------------------- */



/* -------------------------------- if -------------------------------- */

#define choose_if_optc(Opc, One, Reversed, Not) \
          ((One) ? ((Reversed) ? OP_ ## Opc ## _R : \
            ((Not) ? OP_ ## Opc ## _N : OP_ ## Opc ## _P)) : \
            ((Not) ? OP_ ## Opc ## _N_N : OP_ ## Opc ## _P_P))

