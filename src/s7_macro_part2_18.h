/* Verbatim preprocessor macro block moved from src/s7.c (included at original position). */


/* -------------------------------- setter ------------------------------------------------ */


/* these are for the simplified setter designation: (let ((x 1)) (set! (setter 'x) integer?) (set! x 3.14)) -> error */

























#define b_setter(sc, typer, args, str, len)	\
  do {						\
    if (!typer(cadr(args)))			\
      error_nr(sc, sc->wrong_type_arg_symbol,			\
	       set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34), \
			   car(args), cadr(args), sc->type_names[type(cadr(args))], wrap_string(sc, str, len))); \
    return(cadr(args));							\
  } while (0)































