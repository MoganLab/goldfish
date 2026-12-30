#include "s7_internal.h"
#include "s7_setters.h"
#include "s7_optimizer_internal.h"
#include "s7_closure.h"
#include "s7_gc.h"
#include "s7_arith.h"
#include "s7_c_object_type.h"
#include "s7_error.h"

#undef if_c_object_method_exists_return_value
#define if_c_object_method_exists_return_value(Sc, C_Obj, Method, Args)	\
  {							\
    s7_pointer _Func_;					\
    if ((has_active_methods(Sc, T_Obj(C_Obj))) &&				\
	((_Func_ = find_method_with_c_object(Sc, C_Obj, Method)) != Sc->undefined)) \
      return(s7_apply_function(Sc, _Func_, Args)); \
  }
#undef is_t_real
#define is_t_real(p)                   (type(p) == T_REAL)
#undef is_gensym
#define is_gensym(p)                   has_mid_type_bit(T_Sym(p), T_MID_GENSYM)
#undef is_symbol_and_keyword
#define is_symbol_and_keyword(p)       ((is_symbol(p)) && (is_keyword(p)))
#undef is_list
#define is_list(p)                     ((is_pair(p)) || (type(p) == T_NIL))
#undef is_any_macro
#define is_any_macro(P)                t_any_macro_p[type(P)]
#undef has_methods
#define has_methods(p)                 has_mid_type_bit(T_Exs(p), T_MID_HAS_METHODS) /* display slot hits T_Ext here */
#undef is_any_procedure
#define is_any_procedure(P)            (type(P) >= T_CLOSURE)
#undef is_rational
#define is_rational(P)                 t_rational_p[type(P)]
#undef is_real
#define is_real(P)                     t_real_p[type(P)]
#undef is_sequence
#define is_sequence(P)                 ((t_sequence_p[type(P)]) || (has_methods(P)))
#undef is_subvector
#define is_subvector(p)                has_mid_type_bit(T_Vec(p), T_MID_SUBVECTOR)
#undef is_any_vector
#define is_any_vector(p)               t_vector_p[type(p)]
#undef is_weak_hash_table
#define is_weak_hash_table(p)          has_mid_type_bit(T_Hsh(p), T_WEAK_HASH)
#undef b_setter
#define b_setter(sc, typer, args, str, len) do { if (!typer(cadr(args))) error_nr(sc, sc->wrong_type_arg_symbol, set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34), car(args), cadr(args), sc->type_names[type(cadr(args))], wrap_string(sc, str, len))); return(cadr(args)); } while (0)










/* Functions migrated from src/s7.c */
s7_pointer b_simple_setter(s7_scheme *sc, int32_t typer, s7_pointer args) /* see bool_defun -> define_bool_function */
{
  if (type(cadr(args)) != typer)
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34),
			 car(args), cadr(args), sc->type_names[type(cadr(args))], sc->type_names[typer]));
  return(cadr(args));
}

s7_pointer b_is_boolean_setter(s7_scheme *sc, s7_pointer args)      {return(b_simple_setter(sc, T_BOOLEAN, args));}

s7_pointer b_is_byte_vector_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_BYTE_VECTOR, args));}

s7_pointer b_is_c_object_setter(s7_scheme *sc, s7_pointer args)     {return(b_simple_setter(sc, T_C_OBJECT, args));}

s7_pointer b_is_c_pointer_setter(s7_scheme *sc, s7_pointer args)    {return(b_simple_setter(sc, T_C_POINTER, args));}

s7_pointer b_is_char_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_CHARACTER, args));}

s7_pointer b_is_eof_object_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_EOF, args));}

s7_pointer b_is_float_vector_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_FLOAT_VECTOR, args));}

s7_pointer b_is_complex_vector_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_COMPLEX_VECTOR, args));}

s7_pointer b_is_goto_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_GOTO, args));}

s7_pointer b_is_hash_table_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_HASH_TABLE, args));}

s7_pointer b_is_input_port_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_INPUT_PORT, args));}

s7_pointer b_is_int_vector_setter(s7_scheme *sc, s7_pointer args)   {return(b_simple_setter(sc, T_INT_VECTOR, args));}

s7_pointer b_is_iterator_setter(s7_scheme *sc, s7_pointer args)     {return(b_simple_setter(sc, T_ITERATOR, args));}

s7_pointer b_is_let_setter(s7_scheme *sc, s7_pointer args)          {return(b_simple_setter(sc, T_LET, args));}

s7_pointer b_is_null_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_NIL, args));}

s7_pointer b_is_output_port_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_OUTPUT_PORT, args));}

s7_pointer b_is_pair_setter(s7_scheme *sc, s7_pointer args)         {return(b_simple_setter(sc, T_PAIR, args));}

s7_pointer b_is_random_state_setter(s7_scheme *sc, s7_pointer args) {return(b_simple_setter(sc, T_RANDOM_STATE, args));}

s7_pointer b_is_string_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_STRING, args));}

s7_pointer b_is_symbol_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_SYMBOL, args));}

s7_pointer b_is_syntax_setter(s7_scheme *sc, s7_pointer args)       {return(b_simple_setter(sc, T_SYNTAX, args));}

s7_pointer b_is_undefined_setter(s7_scheme *sc, s7_pointer args)    {return(b_simple_setter(sc, T_UNDEFINED, args));}

s7_pointer b_is_unspecified_setter(s7_scheme *sc, s7_pointer args)  {return(b_simple_setter(sc, T_UNSPECIFIED, args));}

s7_pointer b_is_byte_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_byte, args, "an unsigned byte", 16);}

s7_pointer b_is_complex_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, s7_is_complex, args, "a number", 8);}

s7_pointer b_is_dilambda_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, s7_is_dilambda, args, "a dilambda", 10);}

s7_pointer b_is_float_setter(s7_scheme *sc, s7_pointer args)       {b_setter(sc, is_t_real, args, "a float", 7);}

s7_pointer b_is_gensym_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, is_gensym, args, "a gensym", 8);}

s7_pointer b_is_integer_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, s7_is_integer, args, "an integer", 10);}

s7_pointer b_is_keyword_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, is_symbol_and_keyword, args, "a keyword", 9);}

s7_pointer b_is_list_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_list, args, "a list", 6);}

s7_pointer b_is_macro_setter(s7_scheme *sc, s7_pointer args)       {b_setter(sc, is_any_macro, args, "a macro", 7);}

s7_pointer b_is_number_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, s7_is_complex, args, "a number", 8);}

s7_pointer b_is_openlet_setter(s7_scheme *sc, s7_pointer args)     {b_setter(sc, has_methods, args, "an open let", 11);}

s7_pointer b_is_procedure_setter(s7_scheme *sc, s7_pointer args)   {b_setter(sc, is_any_procedure, args, "a procedure", 11);}

s7_pointer b_is_rational_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, is_rational, args, "a rational", 10);}

s7_pointer b_is_real_setter(s7_scheme *sc, s7_pointer args)        {b_setter(sc, is_real, args, "a real", 6);}

s7_pointer b_is_sequence_setter(s7_scheme *sc, s7_pointer args)    {b_setter(sc, is_sequence, args, "a sequence", 10);}

s7_pointer b_is_subvector_setter(s7_scheme *sc, s7_pointer args)   {b_setter(sc, is_subvector, args, "a subvector", 11);}

s7_pointer b_is_vector_setter(s7_scheme *sc, s7_pointer args)      {b_setter(sc, is_any_vector, args, "a vector", 8);}

s7_pointer b_is_weak_hash_table_setter(s7_scheme *sc, s7_pointer args) {b_setter(sc, is_weak_hash_table, args, "a weak hash-table", 17);}

s7_pointer b_is_proper_list_setter(s7_scheme *sc, s7_pointer args)
{
  if (!s7_is_proper_list(sc, car(args)))
    error_nr(sc, sc->wrong_type_arg_symbol,
	     set_elist_5(sc, wrap_string(sc, "set! ~S, ~S is ~A but should be ~A", 34),
			 car(args), cadr(args), sc->type_names[type(cadr(args))], wrap_string(sc, "a proper list", 13)));
  return(cadr(args));
}

s7_pointer lambda_setter(s7_scheme *sc, s7_pointer clo)
{
  if (is_any_procedure(closure_setter_or_map_list(clo)))        /* setter already known */
    return(closure_setter(clo));
  if (is_pair(closure_setter_or_map_list(clo)))  /* it's a map_list masquerading as a setter */
    return(sc->F);
  if (!closure_no_setter(clo))
    {
      const s7_pointer setter = funclet_entry(sc, clo, sc->local_setter_symbol); /* look for +setter+, save value as closure_setter(clo) */
      if (setter)
	{
	  if (setter == sc->F)
	    {
	      closure_set_no_setter(clo);
	      return(sc->F);
	    }
	  if (!is_any_procedure(setter))
	    sole_arg_wrong_type_error_nr(sc, sc->setter_symbol, clo, wrap_string(sc, "a procedure or a reasonable facsimile thereof", 45));
	  closure_set_setter(clo, setter);
	  return(setter);
	}
      /* we used to search for setter here, but that can find the built-in setter causing an infinite loop (maybe check for that??) */
      closure_set_no_setter(clo);
    }
  return(sc->F);
}

s7_pointer symbol_setter(s7_scheme *sc, s7_pointer sym, s7_pointer let)
{
  s7_pointer slot;
  if (is_keyword(sym)) return(sc->F);
  if (let == sc->rootlet)
    slot = global_slot(sym);
  else
    {
      s7_pointer old_let = sc->curlet;
      set_curlet(sc, let);
      slot = s7_slot(sc, sym);
      set_curlet(sc, old_let);
    }
  if ((!is_slot(slot)) || (!slot_has_setter(slot))) return(sc->F);
  {
    s7_pointer setter = slot_setter(slot);
    if ((is_any_procedure(setter)) && (is_bool_function(setter))) return(c_function_setter(setter));
    return(setter);
  }
}

s7_pointer setter_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer let)
{
  if (!is_let(let))
    {
      s7_pointer new_let = find_let(sc, let);
      if ((!is_let(new_let)) || (new_let == sc->rootlet))
	find_let_error_nr(sc, sc->setter_symbol, let, new_let, 2, set_mlist_2(sc, obj, let));
      let = new_let;
    }
  switch (type(obj))
    {
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      return(lambda_setter(sc, obj));

    case T_C_FUNCTION: case T_C_FUNCTION_STAR: case T_C_RST_NO_REQ_FUNCTION:
      return(c_function_setter(obj));

    case T_C_MACRO:
      return(c_macro_setter(obj));

    case T_C_OBJECT:
      if_c_object_method_exists_return_value(sc, obj, sc->setter_symbol, set_plist_2(sc, obj, let));
      return((c_object_set(sc, obj) == fallback_set) ? sc->F : sc->c_object_set_function); /* for example ((setter obj) obj 0 1.0) if s7test block */
      /* this could wrap the setter as an s7_function giving p's class-name etc */

    case T_LET:
      if_let_method_exists_return_value(sc, obj, sc->setter_symbol, set_plist_2(sc, obj, let));
      return(global_value(sc->let_set_symbol));

    case T_ITERATOR:                           /* (set! (iter) val) doesn't fit the other setters */
      return((is_any_closure(iterator_sequence(obj))) ? closure_setter(iterator_sequence(obj)) : sc->F);

    case T_PAIR:         return(global_value(sc->list_set_symbol)); /* or maybe initial-value? */
    case T_HASH_TABLE:   return(global_value(sc->hash_table_set_symbol));
    case T_STRING:       return(global_value(sc->string_set_symbol));
    case T_BYTE_VECTOR:  return(global_value(sc->byte_vector_set_symbol));
    case T_VECTOR:       return(global_value(sc->vector_set_symbol));
    case T_INT_VECTOR:   return(global_value(sc->int_vector_set_symbol));
    case T_FLOAT_VECTOR: return(global_value(sc->float_vector_set_symbol));
    case T_COMPLEX_VECTOR: return(global_value(sc->complex_vector_set_symbol));
    case T_SLOT:         return((slot_has_setter(obj)) ? slot_setter(obj) : sc->F);
    case T_SYMBOL:       return(symbol_setter(sc, obj, let)); /* (setter symbol let) */
    }
  /* wrong_type_error_nr(sc, sc->setter_symbol, 1, obj, wrap_string(sc, "something that might have a setter", 34)); */ /* this seems unfriendly */
  return(sc->F);
}

s7_pointer g_setter(s7_scheme *sc, s7_pointer args)
{
  return(setter_p_pp(sc, car(args), (is_pair(cdr(args))) ? cadr(args) : sc->curlet));
}

s7_pointer symbol_set_setter(s7_scheme *sc, s7_pointer sym, s7_pointer args)
{
  s7_pointer func, slot;
  if (is_keyword(sym))
    wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, sym, wrap_string(sc, "a normal symbol (a keyword can't be set)", 40));

  if (is_pair(cddr(args)))
    {
      s7_pointer let = cadr(args); /* (let ((x 1)) (set! (setter 'x (curlet)) (lambda (s v e) ...))): args is (x (inlet 'x 1) #<lambda (s v ...)>) */
      func = caddr(args);
      if (let == sc->rootlet)
	slot = global_slot(sym);
      else
	{
	  if (!is_let(let))
	    {
	      s7_pointer new_let = find_let(sc, let);
	      if ((!is_let(new_let)) || (new_let == sc->rootlet))
		find_let_error_nr(sc, wrap_string(sc, "set! setter", 11), let, new_let, 2, args);
	      let = new_let;
	    }
	  slot = lookup_slot_with_let(sc, sym, let);
	}}
  else
    {
      slot = s7_slot(sc, sym); /* (set! (setter 'x) (lambda (s v) ...)): args is: (x #<lambda (s v)>) */
      func = cadr(args);
    }
  if (!is_slot(slot))
    return(sc->F);

  if (func != sc->F)
    {
      if (sym == sc->setter_symbol)
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter 'setter) to ~S", 32), func));
      if (is_syntax_or_qq(slot_value(slot)))         /* (set! (setter 'begin) ...), qq is syntax sez r7rs */
	immutable_object_error_nr(sc, set_elist_3(sc, wrap_string(sc, "can't set (setter '~S) to ~S", 28), sym, func));
      if (!is_any_procedure(func))                   /* this will disallow continuation/goto here */
	wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 3, func, wrap_string(sc, "a function or #f", 16));
      if (func == global_value(sc->values_symbol))
	error_nr(sc, make_symbol(sc, "invalid-setter", 14),
		 set_elist_2(sc, wrap_string(sc, "~S's setter can't be values", 27), sym));
      if ((!is_c_function(func)) || (!c_function_has_bool_setter(func)))
	{
	  if (s7_is_aritable(sc, func, 3))
	    set_has_let_arg(func);
	  else
	    if (!s7_is_aritable(sc, func, 2))
	      error_nr(sc, sc->wrong_type_arg_symbol,
		       set_elist_2(sc, wrap_string(sc, "symbol setter function, ~A, should take 2 or 3 arguments", 56), func));
	}}
  if (slot == global_slot(sym))
    s7_set_setter(sc, sym, func);   /* special GC protection for global vars */
  else slot_set_setter(slot, func); /* func might be #f */
  if (func != sc->F)
    slot_set_has_setter(slot);
  return(func);
}

s7_pointer g_set_setter(s7_scheme *sc, s7_pointer args)
{
  const s7_pointer obj = car(args), setter = cadr(args);
  if (is_symbol(obj)) /* has to precede cadr(args) checks, (set! (setter 'x let) ...) where setter is caddr(args) */
    return(symbol_set_setter(sc, obj, args));
  if (obj == sc->starlet)
    wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, obj, wrap_string(sc, "something other than *s7*", 25));

  if (setter != sc->F)
    {
      if (!is_any_procedure(setter))
	wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 2, setter, wrap_string(sc, "a procedure or #f", 17));
      if (arity_to_int(sc, setter) < 1)          /* we need at least an arg for the set! value */
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_2(sc, wrap_string(sc, "setter function, ~A, should take at least one argument", 54), setter));
      if (setter == global_value(sc->values_symbol))
	error_nr(sc, make_symbol(sc, "invalid-setter", 14),
		 set_elist_2(sc, wrap_string(sc, "~S's setter can't be values", 27), obj));
    }
  switch (type(obj))
    {
    case T_MACRO:   case T_MACRO_STAR:
    case T_BACRO:   case T_BACRO_STAR:
    case T_CLOSURE: case T_CLOSURE_STAR:
      closure_set_setter(obj, setter);
      if (setter == sc->F)
	closure_set_no_setter(obj);
      break;

    case T_C_FUNCTION: case T_C_FUNCTION_STAR: case T_C_RST_NO_REQ_FUNCTION:
      if (obj == global_value(sc->setter_symbol))      /* (immutable? (setter setter)) is #t, but we aren't checking immutable? here -- maybe we should? */
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter setter) to ~S", 31), setter));
      if (obj == global_value(sc->values_symbol))      /* 6-Oct-23 (set! (setter values) ...) is problematic, see splice_in_values */
	immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't set (setter values) to ~S", 31), setter));
      c_function_set_setter(obj, setter);
      /* below: not any_closure or any_macro because that include c-macros:
       *   twice: (catch #t (lambda () (let () (define (func) (set! (setter map) quasiquote)) (func))) (lambda (t i) 'error)) -> c-macro case!
       */
      if (has_closure_let(setter))
	add_setter(sc, obj, setter);
      break;

    case T_C_MACRO:
      c_macro_set_setter(obj, setter);
      if (has_closure_let(setter))
	add_setter(sc, obj, setter);
      break;

    default:  /* (set! (setter 4) ...) or p==continuation etc */
      wrong_type_error_nr(sc, wrap_string(sc, "set! setter", 11), 1, obj, wrap_string(sc, "a symbol, a procedure, or a macro", 33));
    }
  return(setter);
}

s7_pointer call_c_function_setter(s7_scheme *sc, s7_pointer func, s7_pointer symbol, s7_pointer new_value)
{
  if (has_let_arg(func)) /* setter has optional third arg, the let */
    return(c_function_call(func)(sc, with_list_t3(sc, symbol, new_value, sc->curlet)));
  return(c_function_call(func)(sc, with_list_t2(sc, symbol, new_value)));
}

s7_pointer call_setter(s7_scheme *sc, s7_pointer slot, s7_pointer new_value) /* see also op_set1 */
{
  const s7_pointer func = slot_setter(slot);
  if (is_c_function(func))
    return(call_c_function_setter(sc, func, slot_symbol(slot), new_value));
  if (!is_any_procedure(func))
    return(new_value);
  sc->temp9 = (has_let_arg(func)) ? list_3(sc, slot_symbol(slot), new_value, sc->curlet) : list_2(sc, slot_symbol(slot), new_value);
  /* safe lists here are much slower -- the setters are called more often for some reason (see tset.scm) */
  /*  the following s7_call can clobber the temp var (perhaps setter is calling implicit set!?) */
  {
    s7_pointer result = s7_call(sc, func, sc->temp9);
    sc->temp9 = sc->unused;
    return(result);
  }
}

s7_pointer bind_symbol_with_setter(s7_scheme *sc, opcode_t op, s7_pointer symbol, s7_pointer new_value)
{
  const s7_pointer func = setter_p_pp(sc, symbol, sc->curlet);
  if (is_c_function(func))
    return(call_c_function_setter(sc, func, symbol, new_value));
  if (!is_any_procedure(func))
    return(new_value);
  sc->args = (has_let_arg(func)) ? list_3(sc, symbol, new_value, sc->curlet) : list_2(sc, symbol, new_value);
  push_stack_direct(sc, op);
  sc->code = func;
  return(sc->no_value); /* this means the setter in set! needs to goto APPLY to get the new value */
}
