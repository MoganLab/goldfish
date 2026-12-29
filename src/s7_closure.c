/* s7_closure.c - closure optimization helpers (extracted from s7.c) */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "s7_internal.h"
#include "s7_closure.h"
#define make_symbol_with_strlen(Sc, Name) make_symbol(Sc, Name, safe_strlen(Name))
#include "s7_list_core.h"
s7_int proper_list_length(s7_pointer a);
void add_saved_pointer(s7_scheme *sc, void *p);
s7_pointer eval(s7_scheme *sc, opcode_t first_op);
void remove_from_heap(s7_scheme *sc, s7_pointer x);
#include "s7_hash.h"
void check_c_macro_args(s7_scheme *sc, s7_pointer mac, s7_pointer args);
s7_pointer make_let_with_two_slots(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol1, s7_pointer value1, s7_pointer symbol2, s7_pointer value2);
s7_pointer add_slot_unchecked_no_local_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_at_end_no_local(s7_scheme *sc, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
s7_pointer implicit_index_checked(s7_scheme *sc, s7_pointer obj, s7_pointer in_obj, s7_pointer indices);
void inline_apply_lambda(s7_scheme *sc);
#define is_constant(Sc, P) ((type(P) != T_SYMBOL) || (is_constant_symbol(Sc, P)))
#define stack_top_args(Sc) (Sc->stack_end[-2])
#define stack_protected1(Sc, Op) stack_top_args(Sc)
#define gc_protected1(Sc) stack_protected1(Sc, OP_GC_PROTECT)
void check_c_macro_args(s7_scheme *sc, s7_pointer mac, s7_pointer args);
s7_pointer make_let_with_two_slots(s7_scheme *sc, s7_pointer old_let, s7_pointer symbol1, s7_pointer value1, s7_pointer symbol2, s7_pointer value2);
s7_pointer add_slot_unchecked_no_local_slot(s7_scheme *sc, s7_pointer let, s7_pointer symbol, s7_pointer value);
s7_pointer add_slot_at_end_no_local(s7_scheme *sc, s7_pointer last_slot, s7_pointer symbol, s7_pointer value);
s7_pointer make_slot(s7_scheme *sc, s7_pointer variable, s7_pointer value);
s7_pointer let_ref(s7_scheme *sc, s7_pointer let, s7_pointer symbol);
void wrong_number_of_arguments_error_nr(s7_scheme *sc, const char *errmsg, s7_int len, s7_pointer args);
s7_pointer typed_vector_typer_symbol(s7_scheme *sc, s7_pointer vec);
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

/* Functions migrated from src/s7.c */
s7_pointer s7_define_macro(s7_scheme *sc, const char *name, s7_function fnc,
			   s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  s7_pointer func = s7_make_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  set_full_type(func, T_C_MACRO | T_DONT_EVAL_ARGS | T_UNHEAP); /* s7_make_function includes T_UNHEAP */
  s7_define(sc, sc->rootlet, sym, func);
  return(sym);
}

s7_pointer s7_define_expansion(s7_scheme *sc, const char *name, s7_function fnc,
			       s7_int required_args, s7_int optional_args, bool rest_arg, const char *doc)
{
  s7_pointer func = s7_make_function(sc, name, fnc, required_args, optional_args, rest_arg, doc);
  s7_pointer sym = T_Sym(c_function_symbol(func));
  set_full_type(func, T_C_MACRO | T_EXPANSION | T_DONT_EVAL_ARGS | T_UNHEAP); /* s7_make_function includes T_UNHEAP */
  s7_define(sc, sc->rootlet, sym, func);
  set_full_type(sym, full_type(sym) | T_EXPANSION);
  return(sym);
}

bool s7_is_macro(s7_scheme *sc, s7_pointer mac) {return(is_any_macro(mac));}

bool is_macro_b(s7_pointer mac) {return(is_any_macro(mac));}

s7_pointer s7_macroexpand(s7_scheme *sc, s7_pointer mac, s7_pointer args)
{
  int32_t arg_len;
  if (!s7_is_proper_list(sc, args))
    return(sc->F);
  arg_len = proper_list_length(args);
  if (!closure_is_aritable(sc, mac, closure_pars(mac), arg_len))
    return(sc->F);
  push_stack_direct(sc, OP_EVAL_DONE);
  sc->code = mac;
  sc->args = args;
  set_curlet(sc, make_let(sc, closure_let(sc->code)));
  eval(sc, OP_APPLY_LAMBDA);
  return(sc->value);
}

const char *s7_documentation(s7_scheme *sc, s7_pointer obj)
{
  if (is_symbol(obj))
    {
      if (is_keyword(obj)) return(NULL);
      if (symbol_has_help(obj))
	return(symbol_help(obj));
      obj = s7_symbol_value(sc, obj); /* this is needed by Snd */
    }
  if ((is_any_c_function(obj)) || (is_c_macro(obj)))
    return((const char *)c_function_documentation(obj));
  if (is_syntax(obj))
    return(syntax_documentation(obj));
  {
    s7_pointer val = funclet_entry(sc, obj, sc->local_documentation_symbol);
    if ((val) && (is_string(val)))
      return(string_value(val));
    if (has_closure_let(obj))
      {
	val = closure_body(obj);
	if ((is_pair(val)) && (is_string(car(val))))
	  return((char *)string_value(car(val)));
      }}
  return(NULL);
}

s7_pointer g_documentation(s7_scheme *sc, s7_pointer args)
{

  s7_pointer obj = car(args);
  if (is_symbol(obj))
    {
      if ((symbol_has_help(obj)) &&
	  (is_defined_global(obj)))
	return(s7_make_string(sc, symbol_help(obj)));
      obj = s7_symbol_value(sc, obj);
    }
  /* (documentation func) should act like (documentation abs) -- available without (openlet (funclet func)) or (openlet func)
   *   so we check that case ahead of time here, rather than going through check_method which does not
   *   call find_let unless has_active_methods(sc, func).  Adding T_HAS_METHODS to all closures causes other troubles.
   */
  if (has_closure_let(obj))
    {
      s7_pointer func = funclet_entry(sc, obj, sc->documentation_symbol);
      if (func)
	return(s7_apply_function(sc, func, args));
      func = closure_body(obj);
      if ((is_pair(func)) && (is_string(car(func))))
	return(car(func));
    }
  /* it would be neat if this would work (define x (let ((+documentation+ "hio")) (vector 1 2 3))) (documentation x) */
  if_method_exists_return_value(sc, obj, sc->documentation_symbol, args);
  return(s7_make_string(sc, s7_documentation(sc, obj)));
}

const char *s7_set_documentation(s7_scheme *sc, s7_pointer sym, const char *new_doc)
{
  if (is_keyword(sym)) return(NULL);
  if (is_symbol(sym))
    {
      symbol_set_has_help(sym);
      symbol_set_help(sym, copy_string(new_doc));
      add_saved_pointer(sc, symbol_help(sym));
    }
  return(new_doc);
}

const char *s7_help(s7_scheme *sc, s7_pointer obj)
{
  if (is_syntax(obj))
    return(syntax_documentation(obj));
  if (is_symbol(obj))
    {
      /* here look for name */
      if (s7_documentation(sc, obj))
	return(s7_documentation(sc, obj));
      obj = s7_symbol_value(sc, obj);
    }
  if (is_any_procedure(obj))
    return(s7_documentation(sc, obj));
  if (obj == sc->starlet)
    return("*s7* is a let that gives access to s7's internal state: e.g. (*s7* 'print-length)");
  /* if is string, apropos? (can scan symbol table) */
  return(NULL);
}

s7_pointer g_signature(s7_scheme *sc, s7_pointer args)
{

  s7_pointer obj = car(args);
  switch (type(obj))
    {
    case T_C_FUNCTION: case T_C_RST_NO_REQ_FUNCTION:
    case T_C_FUNCTION_STAR: case T_C_MACRO:
      return((s7_pointer)c_function_signature(obj));

    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      {
	s7_pointer func = funclet_entry(sc, obj, sc->local_signature_symbol);
	if (func) return(func);
	func = funclet_entry(sc, obj, sc->signature_symbol);
	return((func) ? s7_apply_function(sc, func, args) : sc->F);
      }

    case T_VECTOR:
      if (vector_length(obj) == 0) return(sc->F); /* sig () is #f so sig #() should be #f */
      if (!is_typed_vector(obj))
	return(sc->vector_signature);
      {
	s7_pointer lst = list_3(sc, typed_vector_typer_symbol(sc, obj), sc->is_vector_symbol, sc->is_integer_symbol);
	set_cdddr(lst, cddr(lst));
	return(lst);
      }

    case T_FLOAT_VECTOR: return((vector_length(obj) == 0) ? sc->F : sc->float_vector_signature);
    case T_COMPLEX_VECTOR: return((vector_length(obj) == 0) ? sc->F : sc->complex_vector_signature);
    case T_INT_VECTOR:   return((vector_length(obj) == 0) ? sc->F : sc->int_vector_signature);
    case T_BYTE_VECTOR:  return((vector_length(obj) == 0) ? sc->F : sc->byte_vector_signature);
    case T_PAIR:         return(sc->pair_signature);
    case T_STRING:       return(sc->string_signature);

    case T_HASH_TABLE:
      if (is_typed_hash_table(obj))
	return(list_3(sc,
		      hash_table_typer_symbol(sc, hash_table_value_typer(obj)),
		      sc->is_hash_table_symbol,
		      hash_table_typer_symbol(sc, hash_table_key_typer(obj))));
      return(sc->hash_table_signature);

    case T_ITERATOR:
      obj = iterator_sequence(obj);
      if ((is_hash_table(obj)) || (is_let(obj)))   /* cons returned -- would be nice to include the car/cdr types if known */
	return(list_1(sc, sc->is_pair_symbol));
      obj = g_signature(sc, set_plist_1(sc, obj));
      return(list_1(sc, (is_pair(obj)) ? car(obj) : sc->T));

    case T_C_OBJECT:
      if_c_object_method_exists_return_value(sc, obj, sc->signature_symbol, args);
      return(sc->c_object_signature);

    case T_LET:
      if_let_method_exists_return_value(sc, obj, sc->signature_symbol, args);
      return(sc->let_signature);

    case T_SYMBOL:
      /* this used to get the symbol's value and call g_signature on that */
      {
	const s7_pointer slot = s7_slot(sc, obj);
	if ((is_slot(slot)) && (slot_has_setter(slot)))
	  {
	    s7_pointer setter = slot_setter(slot);
	    obj = g_signature(sc, set_plist_1(sc, setter));
	    if (is_pair(obj))
	      return(list_1(sc, car(obj)));
	  }}
      break;

    default: break;
    }
  return(sc->F);
}

s7_pointer s7_signature(s7_scheme *sc, s7_pointer func) {return(g_signature(sc, set_plist_1(sc, func)));}

void op_unwind_output(s7_scheme *sc)
{
  const bool is_file = is_file_port(sc->code);
  if ((is_output_port(sc->code)) &&
      (!port_is_closed(sc->code)))
    s7_close_output_port(sc, sc->code); /* may call fflush */
  if (((is_output_port(sc->args)) &&
       (!port_is_closed(sc->args))) ||
      (sc->args == sc->F))
    set_current_output_port(sc, sc->args);
  if ((is_file) &&
      (is_multiple_value(sc->value)))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}

void op_unwind_input(s7_scheme *sc)
{
  /* sc->code is an input port */
  if (!port_is_closed(sc->code))
    s7_close_input_port(sc, sc->code);
  if ((is_input_port(sc->args)) &&
      (!port_is_closed(sc->args)))
    set_current_input_port(sc, sc->args);
  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
}

/* Functions migrated from src/s7.c */
s7_pointer s7_define_typed_function(s7_scheme *sc, const char *name, s7_function fnc, /* same as above, but include sig */
				    s7_int required_args, s7_int optional_args, bool rest_arg,
				    const char *doc, s7_pointer signature)
{
  /* returns (string->symbol name), not the c_proc_t func */
  s7_pointer func = s7_make_typed_function(sc, name, fnc, required_args, optional_args, rest_arg, doc, signature); /* includes "safe" bit */
  s7_pointer sym = T_Sym(c_function_symbol(func));
  s7_define(sc, sc->rootlet, sym, func);
  c_function_set_marker(func, NULL);
  return(sym);
}





static void define_function_star_1(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc, bool safe, s7_pointer signature)
{
  s7_pointer func;
  if (safe)
    func = s7_make_safe_function_star(sc, name, fnc, arglist, doc);
  else func = s7_make_function_star(sc, name, fnc, arglist, doc);
  s7_define(sc, sc->rootlet, make_symbol_with_strlen(sc, name), func); /* can't use c_function_symbol here (clobbered by c_function* args) */
  if (signature) c_function_set_signature(func, signature);
}

void s7_define_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  define_function_star_1(sc, name, fnc, arglist, doc, false, NULL);
}

void s7_define_safe_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc)
{
  define_function_star_1(sc, name, fnc, arglist, doc, true, NULL);
}

void s7_define_typed_function_star(s7_scheme *sc, const char *name, s7_function fnc, const char *arglist, const char *doc, s7_pointer signature)
{
  define_function_star_1(sc, name, fnc, arglist, doc, true, signature);
}

/* Functions migrated from src/s7.c */
s7_pointer apply_c_function(s7_scheme *sc, s7_pointer func, s7_pointer args) /* -------- C-based function -------- */
{
  const s7_int len = proper_list_length(args);
  if (len < c_function_min_args(func))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: not enough arguments: (~A~{~^ ~S~})", 39), func, func, args));
  if (c_function_max_args(func) < len)
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: too many arguments: (~A~{~^ ~S~})", 37), func, func, args));
  return(c_function_call(func)(sc, args));
  /* just by chance, this code is identical to macroexpand_c_macro's code (after macro expansion)! So,
   *   gcc -O2 uses the macroexpand code, but then valgrind shows us calling macros all the time, and
   *   gdb with break apply_c_function breaks at macroexpand -- confusing!
   */
}

s7_pointer apply_c_function_unopt(s7_scheme *sc, s7_pointer func, s7_pointer args) /* an experiment -- callgrind says this saves time */
{
  const s7_int len = proper_list_length(args);
  if (len < c_function_min_args(func))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: not enough arguments: (~A~{~^ ~S~})", 39), func, func, args));
  if (c_function_max_args(func) < len)
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: too many arguments: (~A~{~^ ~S~})", 37), func, func, args));
  return(c_function_call(func)(sc, args));
}

void apply_c_rst_no_req_function(s7_scheme *sc)      /* -------- C-based function that can take any number of arguments -------- */
{
  sc->value = c_function_call(sc->code)(sc, sc->args);
}

void apply_c_macro(s7_scheme *sc)  	            /* -------- C-based macro -------- */
{
  check_c_macro_args(sc, sc->code, sc->args);
  sc->code = c_macro_call(sc->code)(sc, sc->args);
}

void apply_syntax(s7_scheme *sc)                    /* -------- syntactic keyword as applicable object -------- */
{                                                          /* current reader-cond macro uses this via (map quote ...) */
  s7_int len;                                              /*    ((apply lambda '((x) (+ x 1))) 4) */
  if (is_pair(sc->args))                                   /* this is ((pars) . body) */
    {
      len = s7_list_length(sc, sc->args);
      if (len == 0)
	syntax_error_nr(sc, "attempt to evaluate a circular list: ~S", 39, sc->args);
      if ((sc->safety > no_safety) && (tree_is_cyclic(sc, sc->args)))
	error_nr(sc, sc->syntax_error_symbol,
		 set_elist_3(sc, wrap_string(sc, "apply ~S: body is circular: ~S", 30), sc->code, sc->args));
    }
  else len = 0;
  if (len < syntax_min_args(sc->code))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_4(sc, wrap_string(sc, "~A: not enough arguments: (~A~{~^ ~S~})", 39), sc->code, sc->code, sc->args));
  if (syntax_max_args(sc->code) < len)
    error_nr(sc, sc->wrong_number_of_args_symbol,
		set_elist_4(sc, wrap_string(sc, "~A: too many arguments: (~A~{~^ ~S~})", 37), sc->code, sc->code, sc->args));
  sc->cur_op = syntax_opcode(sc->code);          /* (apply begin '((define x 3) (+ x 2))) */
  /* I had elaborate checks here for embedded circular lists, but now I think that is the caller's problem */
  sc->code = cons(sc, sc->code, sc->args);
  set_current_code(sc, sc->code);
  pair_set_syntax_op(sc->code, sc->cur_op);
}

void apply_vector(s7_scheme *sc)                    /* -------- vector as applicable object -------- */
{
  /* sc->code is the vector, sc->args is the list of indices */
  if (is_null(sc->args))                  /* (#2d((1 2) (3 4))) */
    {
      if (vector_length(sc->code) == 0)                    /* (#()) */
	error_nr(sc, make_symbol(sc, "inapplicable-vector", 19),
		 set_elist_2(sc, wrap_string(sc, "(~S) can't be treated as an implicit vector application", 55), sc->code));
      wrong_number_of_arguments_error_nr(sc, "implicit vector-ref needs an index argument: (~A)", 49, sc->code);
    }
  if ((is_null(cdr(sc->args))) &&
      (s7_is_integer(car(sc->args))) &&
      (vector_rank(sc->code) == 1))
    {
      const s7_int index = s7_integer_clamped_if_gmp(sc, car(sc->args));
      if ((index >= 0) &&
	  (index < vector_length(sc->code)))
	sc->value = vector_getter(sc->code)(sc, sc->code, index);
      else out_of_range_error_nr(sc, sc->vector_ref_symbol, int_two, car(sc->args), (index < 0) ? it_is_negative_string : it_is_too_large_string);
    }
  else sc->value = s7i_vector_ref_1(sc, sc->code, sc->args);
}

void apply_string(s7_scheme *sc)                    /* -------- string as applicable object -------- */
{
  if (!is_pair(sc->args))
    {
      if (string_length(sc->code) == 0)                    /* ("") */
	error_nr(sc, make_symbol(sc, "inapplicable-string", 19),
		 set_elist_2(sc, wrap_string(sc, "(~S) can't be treated as an implicit string application", 55), sc->code));
      error_nr(sc, sc->wrong_number_of_args_symbol,        /* (a string") */
	       set_elist_3(sc, wrap_string(sc, "impicit string-ref needs an index argument: (~S~{~^ ~S~})", 57), sc->code, sc->args));
    }
  if (!is_null(cdr(sc->args)))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, wrap_string(sc, "string ref: too many indices: (~S~{~^ ~S~})", 43), sc->code, sc->args));

  if (s7_is_integer(car(sc->args)))
    {
      const s7_int index = s7_integer_clamped_if_gmp(sc, car(sc->args));
      if ((index >= 0) &&
	  (index < string_length(sc->code)))
	{
	  sc->value = chars[((uint8_t *)string_value(sc->code))[index]];
	  return;
	}}
  sc->value = string_ref_1(sc, sc->code, car(sc->args));
}

bool apply_pair(s7_scheme *sc)                       /* -------- list as applicable object -------- */
{
  if (is_multiple_value(sc->code))                          /* ((values + 2 3) 4) */
    {
      /* car of values can be anything, so conjure up a new expression, and apply again */
      sc->args = pair_append(sc, cdr(sc->code), T_Lst(sc->args));  /* can't use pair_append_in_place here */
      sc->code = car(sc->code);
      return(false);
    }
  if (is_null(sc->args))
    wrong_number_of_arguments_error_nr(sc, "implicit list-ref needs an index argument: (~S)", 47, sc->code);
  sc->value = list_ref_1(sc, sc->code, car(sc->args));    /* (L 1) */
  if (!is_null(cdr(sc->args)))
    sc->value = implicit_index_checked(sc, sc->code, sc->value, sc->args);
  return(true);
}

void apply_hash_table(s7_scheme *sc)                /* -------- hash-table as applicable object -------- */
{
  if (is_null(sc->args))
    wrong_number_of_arguments_error_nr(sc, "implicit hash-table-ref needs a key to lookup: (~S)", 51, sc->code);
  sc->value = s7_hash_table_ref(sc, sc->code, car(sc->args));
  if (!is_null(cdr(sc->args)))
    sc->value = implicit_index_checked(sc, sc->code, sc->value, sc->args);
}

void apply_let(s7_scheme *sc)                       /* -------- environment as applicable object -------- */
{
  if (is_null(sc->args))
    wrong_number_of_arguments_error_nr(sc, "implicit let-ref needs a symbol to lookup: (~S)", 47, sc->code);
  sc->value = let_ref(sc, sc->code, car(sc->args));
  if (is_pair(cdr(sc->args)))
    sc->value = implicit_index_checked(sc, sc->code, sc->value, sc->args);
  /*    (let ((v #(1 2 3))) (let ((e (curlet))) ((e 'v) 1))) -> 2
   * so (let ((v #(1 2 3))) (let ((e (curlet))) (e 'v 1))) -> 2
   */
}

void apply_iterator(s7_scheme *sc)                  /* -------- iterator as applicable object -------- */
{
  if (!is_null(sc->args))
    error_nr(sc, sc->wrong_number_of_args_symbol,
	     set_elist_3(sc, wrap_string(sc, "iterator takes no arguments: (~A~{~^ ~S~})", 42), sc->code, sc->args));
  sc->value = s7_iterate(sc, sc->code);
}

void inline_apply_lambda(s7_scheme *sc)      /* -------- normal function (lambda), or macro --------, called once in eval */
{             /* load up the current args into the ((args) (lambda)) layout [via the current environment] */
  s7_pointer pars, args, last_slot = slot_end;
  const s7_pointer let = sc->curlet;
  const s7_uint id = let_id(sc->curlet);

  for (pars = closure_pars(sc->code), args = T_Lst(sc->args); is_pair(pars); pars = cdr(pars), args = cdr(args)) /* closure_pars can be a symbol, for example */
    {
      const s7_pointer sym = car(pars);
      s7_pointer slot;
      if (is_null(args))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_5(sc, wrap_string(sc, "~S: not enough arguments: ((~S ~S ...)~{~^ ~S~})", 48),
			     closure_name(sc, sc->code),
			     (is_closure(sc->code)) ? sc->lambda_symbol : ((is_bacro(sc->code)) ? sc->bacro_symbol : sc->macro_symbol),
			     closure_pars(sc->code), sc->args));
      slot = make_slot(sc, sym, T_Ext(car_unchecked(args)));
      symbol_set_local_slot(sym, id, slot);
      if (is_not_slot_end(last_slot))
	slot_set_next(last_slot, slot);
      else let_set_slots(let, slot);
      last_slot = slot;
      slot_set_next(slot, slot_end);
    }
  if (is_null(pars))
    {
      if (is_not_null(args))
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_5(sc, wrap_string(sc, "~S: too many arguments: ((~S ~S ...)~{~^ ~S~})", 46),
			     closure_name(sc, sc->code),
			     (is_closure(sc->code)) ? sc->lambda_symbol : ((is_bacro(sc->code)) ? sc->bacro_symbol : sc->macro_symbol),
			     closure_pars(sc->code), sc->args));
    }
  else
    {
      const s7_pointer slot = make_slot(sc, T_Sym(pars), args);
      symbol_set_local_slot(pars, id, slot);
      if (is_not_slot_end(last_slot))
	slot_set_next(last_slot, slot);
      else let_set_slots(let, slot);
      slot_set_next(slot, slot_end);
    }
  sc->code = closure_body(sc->code);
}

void op_f(s7_scheme *sc)     /* sc->code: ((lambda () 32)) -> (let () 32) */
{
  set_curlet(sc, make_let(sc, sc->curlet));
  sc->code = opt3_pair(sc->code); /* cddar */
}

void op_f_a(s7_scheme *sc)   /* sc->code: ((lambda (x) (+ x 1)) i) -> (let ((x i)) (+ x 1)) */
{
  /* if caddar(sc->code) is fxable [(+ x 1) above], this could call fx and return to the top */
  set_curlet(sc, inline_make_let_with_slot(sc, sc->curlet, opt3_sym(cdr(sc->code)), fx_call(sc, cdr(sc->code))));
  sc->code = opt3_pair(sc->code);
}

void op_f_aa(s7_scheme *sc)  /* sc->code: ((lambda (x y) (+ x y)) i j) -> (let ((x i) (y j)) (+ x y)) */
{
  gc_protect_via_stack(sc, fx_call(sc, cdr(sc->code)));
  set_curlet(sc, make_let_with_two_slots(sc, sc->curlet, opt3_sym(cdr(sc->code)), gc_protected1(sc), cadadr(car(sc->code)), fx_call(sc, cddr(sc->code))));
  unstack_gc_protect(sc);
  sc->code = opt3_pair(sc->code);
}

void op_f_np(s7_scheme *sc)   /* sc->code: ((lambda (x y) (+ x y)) (values i j)) -> (let ((x i) (y j)) (+ x y)) after splice */
{
  s7_pointer pars = cadar(sc->code);
  const s7_pointer let = make_let(sc, sc->curlet);
  if (is_pair(pars))
    {
      s7_pointer last_slot;
      if (is_null(cdr(sc->code))) /* ((lambda (x) 21)) */
	error_nr(sc, sc->wrong_number_of_args_symbol,
		 set_elist_3(sc, wrap_string(sc, "not enough arguments: ((lambda ~S ...)~{~^ ~S~})", 48),
			     cadar(sc->code), cdr(sc->code)));
      if (is_constant(sc, car(pars)))
	error_nr(sc, sc->syntax_error_symbol,        /* (lambda (a) 1) where 'a is immutable (locally perhaps) */
		 set_elist_4(sc, wrap_string(sc, "lambda parameter ~S is a constant: ((lambda ~S ...)~{~^ ~S~})", 61),
			     car(pars), cadar(sc->code), cdr(sc->code)));

      last_slot = add_slot_unchecked_no_local_slot(sc, let, car(pars), sc->undefined);
      for (pars = cdr(pars); is_pair(pars); pars = cdr(pars))
	last_slot = add_slot_at_end_no_local(sc, last_slot, car(pars), sc->undefined);
      /* last par might be rest par (dotted) */
      if (!is_null(pars))
	{
	  last_slot = add_slot_at_end_no_local(sc, last_slot, pars, sc->undefined);
	  set_is_rest_slot(last_slot);
	}}
  /* check_stack_size(sc); */
  if ((sc->stack_end + 4) >= sc->stack_resize_trigger) resize_stack(sc);
  push_stack(sc, OP_GC_PROTECT, let_slots(let), cddr(sc->code)); /* not for gc-protection, but as implicit loop vars */
  push_stack(sc, OP_F_NP_1, let, sc->code);
  sc->code = cadr(sc->code);
}
