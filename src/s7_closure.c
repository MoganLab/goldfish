/* s7_closure.c - closure optimization helpers (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_closure.h"
#define s7_integer_clamped_if_gmp(Sc, P) s7i_integer_clamped_if_gmp(Sc, P)
#define it_is_negative_string s7i_it_is_negative_string()
#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args) \
  { \
    s7_pointer _Func_; \
    if ((has_active_methods(Sc, T_Obj(C_Obj))) && ((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }
s7_pointer find_method_with_c_object(s7_scheme *sc, s7_pointer c_obj, s7_pointer symbol);

bool tree_has_escaper(s7_scheme *sc, s7_pointer tree, s7_pointer cc)
{
  if (is_pair(tree))
    {
      if (is_escaper(car(tree))) return(true);
      if ((is_pair(car(tree))) && (tree_has_escaper(sc, car(tree), cc))) return(true);
      for (s7_pointer p = cdr(tree); is_pair(p); p = cdr(p))
	{
	  if (car(p) == cc) return(true);
	  if ((is_pair(car(p))) && (tree_has_escaper(sc, car(p), cc))) return(true);
	}}
  else
    if (tree == cc) return(true);
  return(false);
}

bool is_ok_lambda(s7_scheme *sc, s7_pointer arg2)
{
  return((is_pair(arg2)) &&
	 (is_lambda(sc, car(arg2))) && /* must start (lambda ...) */
	 (is_pair(cdr(arg2))) &&       /* must have arg(s) */
	 (is_pair(cddr(arg2))) &&      /* must have body */
	 (s7_is_proper_list(sc, cdddr(arg2))));
}

/* Functions migrated from src/s7.c */
bool s7_is_dilambda(s7_pointer func)
{
  if (has_closure_let(func))
    return(is_any_procedure(closure_setter_or_map_list(func))); /* type >= T_CLOSURE (excludes goto/continuation) */
  if (is_any_c_function(func))
    return(is_any_procedure(c_function_setter(func)));          /* type >= T_C_FUNCTION_STAR */
  if (is_c_macro(func))
    return(is_any_procedure(c_macro_setter(func)));
  return(false);
}

s7_pointer g_dilambda(s7_scheme *sc, s7_pointer args)
{

  const s7_pointer getter = car(args), setter = cadr(args);
  if (!is_any_procedure(getter))
    wrong_type_error_nr(sc, sc->dilambda_symbol, 1, getter, a_procedure_or_a_macro_string);
  if (!is_any_procedure(setter))
    wrong_type_error_nr(sc, sc->dilambda_symbol, 2, setter, a_procedure_or_a_macro_string);
  s7_set_setter(sc, getter, setter);
  return(getter);
}

static s7_pointer closure_arity_to_cons(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args)
{
  /* clo_args is unprocessed -- it is exactly the list as used in the closure[*] definition */
  int32_t len;
  if (is_symbol(clo_args))                  /* any number of args is ok */
    return(cons(sc, int_zero, max_arity));
  if (closure_arity_unknown(clo))
    closure_set_arity(clo, s7_list_length(sc, clo_args));
  len = closure_arity(clo);
  if (len < 0)                              /* dotted list => rest arg, (length '(a b . c)) is -2 */
    return(cons(sc, make_integer(sc, -len), max_arity));
  return(cons(sc, make_integer(sc, len), make_integer_unchecked(sc, len)));
}

static void closure_star_arity_1(s7_scheme *sc, s7_pointer clo, s7_pointer args)
{
  if (closure_arity_unknown(clo))
    {
      if (is_null(args))
	closure_set_arity(clo, 0);
      else
	if ((is_symbol(args)) || (allows_other_keys(args)))
	  closure_set_arity(clo, -1);
	else
	  {
	    s7_pointer pars;
	    int32_t i;
	    for (i = 0, pars = args; is_pair(pars); i++, pars = cdr(pars)) /* is_pair(pars) so (f1 a . b) will end with b not null */
	      if (car(pars) == sc->rest_keyword)
		break;
	    closure_set_arity(clo, ((is_null(pars)) ? i : -1));  /* see below */
	  }}
}

static s7_pointer closure_star_arity_to_cons(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args)
{
  closure_star_arity_1(sc, clo, clo_args);
  return((closure_arity(clo) == -1) ? cons(sc, int_zero, max_arity) : cons(sc, int_zero, make_integer(sc, closure_arity(clo))));
}

int32_t closure_arity_to_int(s7_scheme *sc, s7_pointer clo)
{
  /* not lambda* here */
  if (closure_arity_unknown(clo))
    {
      int32_t i;
      s7_pointer pars = closure_pars(clo);
      for (i = 0; is_pair(pars); i++, pars = cdr(pars)) {};
      if (is_null(pars))
	closure_set_arity(clo, i);
      else
	{
	  if (i == 0)
	    return(-1);
	  closure_set_arity(clo, -i);
	}}
  return(closure_arity(clo));
}

int32_t closure_star_arity_to_int(s7_scheme *sc, s7_pointer clo)
{
  /* not lambda here */
  closure_star_arity_1(sc, clo, closure_pars(clo));
  return(closure_arity(clo));
}

static s7_pointer c_object_arity_to_int(s7_scheme *sc, s7_pointer obj)
{
  if_c_object_method_exists_return_value(sc, obj, sc->arity_symbol, set_plist_1(sc, obj));
  return((is_safe_procedure(obj)) ? cons(sc, int_zero, max_arity) : sc->F);
}

static s7_pointer vector_arity_to_int(s7_scheme *sc, s7_pointer obj)
{
  if (vector_length(obj) == 0) return(sc->F);
  if (has_simple_elements(obj)) return(cons(sc, int_one, make_integer(sc, vector_rank(obj))));
  return(cons(sc, int_one, max_arity));
}

static s7_pointer syntax_arity_to_int(s7_scheme *sc, s7_pointer obj)
{
  return(cons(sc, small_int(syntax_min_args(obj)),
	      (syntax_max_args(obj) == MAX_ARITY) ? max_arity : small_int(syntax_max_args(obj))));
}

s7_pointer s7_arity(s7_scheme *sc, s7_pointer obj)
{
  switch (type(obj))
    {
    case T_C_FUNCTION:                    return(cons(sc, make_integer(sc, c_function_min_args(obj)), make_integer_unchecked(sc, c_function_max_args(obj))));
    case T_C_RST_NO_REQ_FUNCTION:         return(cons(sc, int_zero, max_arity));
    case T_C_FUNCTION_STAR:               return(cons(sc, int_zero, make_integer(sc, c_function_max_args(obj))));
    case T_CLOSURE:
    case T_MACRO: case T_BACRO:           return(closure_arity_to_cons(sc, obj, closure_pars(obj)));
    case T_CLOSURE_STAR:
    case T_MACRO_STAR: case T_BACRO_STAR: return(closure_star_arity_to_cons(sc, obj, closure_pars(obj)));
    case T_C_MACRO:                       return(cons(sc, make_integer(sc, c_macro_min_args(obj)), make_integer_unchecked(sc, c_macro_max_args(obj))));
    case T_C_OBJECT:                      return(c_object_arity_to_int(sc, obj));
    case T_PAIR: case T_HASH_TABLE:       return(cons(sc, int_one, max_arity));
    case T_ITERATOR:                      return(cons(sc, int_zero, int_zero));
    case T_GOTO: case T_CONTINUATION:     return(cons(sc, int_zero, max_arity));
    case T_STRING:                        return((string_length(obj) == 0) ? sc->F : cons(sc, int_one, int_one));
    case T_LET:                           return(cons(sc, int_one, int_one));
    case T_SYNTAX:                        return(syntax_arity_to_int(sc, obj));
    case T_VECTOR:                        return(vector_arity_to_int(sc, obj));
    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return((vector_length(obj) == 0) ? sc->F : cons(sc, int_one, make_integer(sc, vector_rank(obj))));
    }
  return(sc->F);
}

bool closure_is_aritable(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args, int32_t args)
{
  /* clo_args is unprocessed -- it is exactly the list as used in the closure definition */
  s7_int len;
  if (args == 0) return(!is_pair(clo_args));
  if (is_symbol(clo_args)) return(true); /* any number of args is ok */
  len = closure_arity(clo);
  if (len == CLOSURE_ARITY_NOT_SET)
    {
      len = s7_list_length(sc, clo_args);
      closure_set_arity(clo, len);
    }
  if (len < 0)                          /* dotted list => rest arg, (length '(a b . c)) is -2 */
    return((-len) <= args);             /*   so we have enough to take care of the required args */
  return(args == len);                  /* in a normal lambda list, there are no other possibilities */
}

bool closure_star_is_aritable(s7_scheme *sc, s7_pointer clo, s7_pointer clo_args, int32_t args)
{
  if (is_symbol(clo_args))
    return(true);
  closure_star_arity_1(sc, clo, clo_args);
  return((closure_arity(clo) == -1) || (args <= closure_arity(clo)));
}

static bool c_object_is_aritable(s7_scheme *sc, s7_pointer clo, int32_t args)
{
  s7_pointer func;
  if ((has_active_methods(sc, clo)) &&
      ((func = find_method_with_c_object(sc, clo, sc->is_aritable_symbol)) != sc->undefined))
    return(s7_apply_function(sc, func, set_plist_2(sc, clo, make_integer(sc, args))) != sc->F);
  return((is_safe_procedure(clo)) && (args == 1)); /* can we get the arity from clo? */
}

bool s7_is_aritable(s7_scheme *sc, s7_pointer clo, s7_int args)
{
  switch (type(clo))
    {
    case T_C_FUNCTION:                    return(c_function_is_aritable(clo, args));
    case T_C_RST_NO_REQ_FUNCTION:         if (has_even_args(clo)) return((args & 1) == 0); return(true);
    case T_C_FUNCTION_STAR:               return(c_function_max_args(clo) >= args);
    case T_CLOSURE:
    case T_MACRO: case T_BACRO:           return(closure_is_aritable(sc, clo, closure_pars(clo), args));
    case T_CLOSURE_STAR:
    case T_MACRO_STAR: case T_BACRO_STAR: return(closure_star_is_aritable(sc, clo, closure_pars(clo), args));
    case T_C_MACRO:                       return((c_macro_min_args(clo) <= args) && (c_macro_max_args(clo) >= args));
    case T_GOTO: case T_CONTINUATION:     return(true);
    case T_STRING:                        return((args == 1) && (string_length(clo) > 0)); /* ("" 0) -> error */
    case T_ITERATOR:                      return(args == 0);
    case T_SYNTAX:                        return((args >= syntax_min_args(clo)) && (args <= syntax_max_args(clo)));
    case T_HASH_TABLE:                    return(args == 1); /* refers to implicit ref (table key) */
    case T_LET: case T_PAIR:              return(args == 1);
    case T_C_OBJECT:                      return(c_object_is_aritable(sc, clo, args));
    case T_VECTOR: case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_BYTE_VECTOR: case T_COMPLEX_VECTOR:
      return((args > 0) && (vector_length(clo) > 0) && (args <= vector_rank(clo))); /* (#() 0) -> error */
    }
  return(false);
}

s7_pointer g_is_aritable(s7_scheme *sc, s7_pointer args)
{

  s7_pointer num_args = cadr(args);
  s7_int num;
  if (!s7_is_integer(num_args)) /* remember gmp case! */
    return(method_or_bust(sc, num_args, sc->is_aritable_symbol, args, sc->type_names[T_INTEGER], 2));
  num = s7_integer_clamped_if_gmp(sc, num_args);
  if (num < 0)
    out_of_range_error_nr(sc, sc->is_aritable_symbol, int_two, num_args, it_is_negative_string);
  if (num > MAX_ARITY) num = MAX_ARITY;
  return(make_boolean(sc, s7_is_aritable(sc, car(args), num)));
}

bool is_aritable_b_7pp(s7_scheme *sc, s7_pointer func, s7_pointer num_args) {return(g_is_aritable(sc, set_plist_2(sc, func, num_args)) != sc->F);}

int32_t arity_to_int(s7_scheme *sc, s7_pointer clo)
{
  int32_t args;
  switch (type(clo))
    {
    case T_C_FUNCTION: case T_C_FUNCTION_STAR:  return(c_function_max_args(clo));
    case T_C_RST_NO_REQ_FUNCTION:               return(MAX_ARITY);
    case T_CLOSURE:
    case T_MACRO: case T_BACRO:                 args = closure_arity_to_int(sc, clo); return((args < 0) ? MAX_ARITY : args);
    case T_CLOSURE_STAR:
    case T_MACRO_STAR: case T_BACRO_STAR:       args = closure_star_arity_to_int(sc, clo);  return((args < 0) ? MAX_ARITY : args);
    case T_C_MACRO:                             return(c_macro_max_args(clo));
    /* case T_C_OBJECT: return(MAX_ARITY); */ /* this currently can't be called */
    /* vectors et al don't make sense here -- this is called only in g_set_setter below where it is restricted to is_any_procedure (type>=T_CLOSURE) */
    }
  if (S7_DEBUGGING) fprintf(stderr, "%s -1\n", __func__);
  return(-1); /* unreachable I think */
}
