/* s7_object_let.c - object->let and object->list implementations for s7 Scheme interpreter
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 *
 * Bill Schottstaedt, bil@ccrma.stanford.edu
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <stdbool.h>
#include <time.h>
#include <sys/stat.h>
#include "s7.h"
#include "s7_internal.h"
#include "s7_internal_helpers.h"
#include "s7_liii_list.h"
#include "s7_liii_vector.h"
#include "s7_liii_string.h"
#include "s7_liii_hash_table.h"
#include "s7_scheme_let.h"
#include "s7_scheme_base.h"
#include "s7_scheme_complex.h"
#include "s7_port.h"
#include "s7_continuation.h"
#include "library_liii_random.h"

#include "s7_object_let.h"

#define byte_vector_length(p)          (T_BVc(p))->object.vector.length
#define c_function_setter(f)           T_Prc(c_function_data(f)->setter)
#define c_function_signature(f)        T_Prf(c_function_data(f)->signature)
#define c_object_ref(Sc, p)            c_object_info(Sc, p)->ref
#define c_object_to_list(Sc, p)        c_object_info(Sc, p)->to_list
#define check_free_heap_size(Sc, Size) check_free_heap_size(Sc, Size)
#define clear_multiple_value(p)        clear_low_type_bit(T_Pair(p), T_MULTIPLE_VALUE)
#define closure_setter_or_map_list(p)  (T_Clo(p)->object.func.setter)
#define hash_table_checker(p)          (T_Hsh(p))->object.hasher.hash_func
#define is_immutable_port(p)           has_mid_type_bit(T_Prt(p), T_MID_IMMUTABLE)
#define is_immutable_symbol(p)         has_mid_type_bit(T_Sym(p), T_MID_IMMUTABLE)
#define T_MID_SUBVECTOR                T_MID_GENSYM
#define is_subvector(p)                has_mid_type_bit(T_Vec(p), T_MID_SUBVECTOR)
#define is_typed_t_vector(p)           ((is_t_vector(p)) && (is_typed_vector(p)))
#define is_undefined(p)                (type(p) == T_UNDEFINED)
#define list_2(Sc, A, B)               cons_unchecked(Sc, A, cons(Sc, B, Sc->nil))
#define list_3(Sc, A, B, C)            cons_unchecked(Sc, A, cons_unchecked(Sc, B, cons(Sc, C, Sc->nil)))
#define make_integer(Sc, N)             s7_make_integer(Sc, N)
#define port_string_or_function(p)     port_port(p)->orig_str
#define port_port(p)                   (T_Prt(p))->object.prt.port
#define port_file(p)                   port_port(p)->file
#define s7_integer_clamped_if_gmp(Sc, P) integer(P)
#define small_int(Val)                 &small_ints[Val]
#define subvector_vector(p)            T_Vec(((vector_dimension_info(T_SVec(p))) ? vdims_original(vector_dimension_info(T_SVec(p))) : (T_SVec(p))))
#define syntax_documentation(p)        (T_Syn(p))->object.syn.documentation


/* extern declarations for s7.c private functions (exposed non-static for this translation unit) */
void check_free_heap_size(s7_scheme *sc, s7_int size);
s7_pointer c_object_length(s7_scheme *sc, s7_pointer obj);
s7_pointer c_object_type_to_let(s7_scheme *sc, s7_pointer cobj);
s7_pointer procedure_type_to_symbol(s7_scheme *sc, int32_t type);
s7_pointer make_list(s7_scheme *sc, s7_int len, s7_pointer init);
s7_pointer pair_length(s7_scheme *sc, s7_pointer a);
s7_pointer s7_length(s7_scheme *sc, s7_pointer obj);
s7_pointer str_length(s7_scheme *sc, s7_pointer str);
s7_pointer wrap_mutable_integer(s7_scheme *sc, s7_int x);
s7_pointer string_to_list(s7_scheme *sc, const char *str, s7_int len);
s7_pointer g_signature(s7_scheme *sc, s7_pointer args);
s7_pointer hash_table_to_let(s7_scheme *sc, s7_pointer table);
s7_pointer setter_p_pp(s7_scheme *sc, s7_pointer obj, s7_pointer let);
void s7_warn(s7_scheme *sc, s7_int len, const char *ctrl, ...);
extern s7_cell *small_ints;


#ifndef S7_DEBUGGING
  #define S7_DEBUGGING 0
#endif

#ifndef MS_WINDOWS
  #if defined(_WIN32) || defined(_WIN64)
    #define MS_WINDOWS 1
  #else
    #define MS_WINDOWS 0
  #endif
#endif

s7_pointer byte_vector_to_list(s7_scheme *sc, const uint8_t *str, s7_int len)
{
  if (len == 0) return(sc->nil);
  check_free_heap_size(sc, len);
  begin_temp(sc->y, sc->nil);
  for (s7_int i = len - 1; i >= 0; i--)
    sc->y = cons_unchecked(sc, small_int((uint32_t)(str[i])), sc->y);
  return_with_end_temp(sc->y);
}
s7_pointer hash_table_to_list(s7_scheme *sc, s7_pointer obj)
{
  s7_pointer iterator;
  if (hash_table_entries(obj) == 0) return(sc->nil);
  iterator = s7_make_iterator(sc, obj);
  gc_protect_via_stack(sc, iterator);
  begin_temp(sc->y, sc->nil);
  while (true)
    {
      s7_pointer entry = s7_iterate(sc, iterator);
      if (iterator_is_at_end(iterator)) break;
      sc->y = cons(sc, entry, sc->y);
    }
  unstack_gc_protect(sc);
  return_with_end_temp(sc->y);
}
s7_pointer iterator_to_list(s7_scheme *sc, s7_pointer obj)
{
  s7_pointer result = sc->nil, p = NULL;
  s7_int results = 0;
  while (true)
    {
      const s7_pointer val = s7_iterate(sc, obj);
      if ((val == sc->iterator_at_end_value) &&
	  (iterator_is_at_end(obj)))
	{
	  if (is_pair(result)) unstack_gc_protect(sc);
	  return(result);
	}
      if (sc->safety > no_safety)
	{
	  results++;
	  if (results > 10000)
	    {
	      s7_warn(sc, 256, "iterator is creating a very long list!\n");
	      results = S7_INT32_MIN;
	    }}
      if (val != sc->no_value)
	{
	  if (is_null(result))
	    {
	      if (is_multiple_value(val))
		{
		  result = multiple_value(val);
		  clear_multiple_value(val);
		  for (p = result; is_pair(cdr(p)); p = cdr(p));
		}
	      else
		{
		  result = list_1(sc, val);
		  p = result;
		}
	      gc_protect_via_stack(sc, result); /* unstacked above */
	    }
	  else
	    if (is_multiple_value(val))
	      {
		set_cdr(p, multiple_value(val));
		clear_multiple_value(val);
		for (; is_pair(cdr(p)); p = cdr(p));
	      }
	    else
	      {
		set_cdr(p, list_1(sc, val));
		p = cdr(p);
	      }}}
}
s7_pointer c_obj_to_list(s7_scheme *sc, s7_pointer obj) /* "c_object_to_list" is the ->list method mentioned below */
{
  s7_int len;
  s7_pointer obj_len, lst, lst2, ref_index, result;
  s7_int gc_lst2;

  if (c_object_to_list(sc, obj))
    return((*(c_object_to_list(sc, obj)))(sc, set_plist_1(sc, obj)));

  obj_len = c_object_length(sc, obj);
  if (!s7_is_integer(obj_len)) return(sc->F);
  len = s7_integer_clamped_if_gmp(sc, obj_len);
  if (len < 0) return(sc->F);
  if (len == 0) return(sc->nil);

  result = make_list(sc, len, sc->nil);
  sc->temp7 = result;
  ref_index = wrap_mutable_integer(sc, 0); /* was make_mutable_integer 17-Nov-23 */
  lst2 = list_2_unchecked(sc, obj, ref_index);
  gc_lst2 = gc_protect_1(sc, lst2);
  lst = result;
  for (s7_int i = 0; i < len; i++, lst = cdr(lst))
    {
      set_integer(ref_index, i);
      set_car(lst, (*(c_object_ref(sc, obj)))(sc, lst2));
    }
  s7_gc_unprotect_at(sc, gc_lst2);
  sc->temp7 = sc->unused;
  return(result);
}
s7_pointer object_to_list(s7_scheme *sc, s7_pointer obj) /* used only in format_to_port_1 and (map values ...) */
{
  switch (type(obj))
    {
    case T_STRING:      return(string_to_list(sc, string_value(obj), string_length(obj)));
    case T_BYTE_VECTOR: return(byte_vector_to_list(sc, byte_vector_bytes(obj), byte_vector_length(obj)));
    case T_HASH_TABLE:  return(hash_table_to_list(sc, obj));
    case T_ITERATOR:    return(iterator_to_list(sc, obj));
    case T_C_OBJECT:    return(c_obj_to_list(sc, obj));
    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_VECTOR: case T_COMPLEX_VECTOR:
      return(s7_vector_to_list(sc, obj));
    case T_LET:
#if !WITH_PURE_S7
      if_let_method_exists_return_value(sc, obj, sc->let_to_list_symbol, set_plist_1(sc, obj));
#endif
      return(s7_let_to_list(sc, obj));
    }
  return(obj);
}
s7_pointer symbol_to_let(s7_scheme *sc, s7_pointer sym)
{
  const s7_pointer let = internal_inlet(sc, 4, sc->value_symbol, sym,
					sc->type_symbol, (is_keyword(sym)) ? sc->is_keyword_symbol :
					((is_gensym(sym)) ? sc->is_gensym_symbol : sc->is_symbol_symbol));
  if (!is_keyword(sym))
    {
      const s7_int gc_loc = gc_protect_1(sc, let);
      const s7_pointer val = s7_symbol_value(sc, sym);
      if (!sc->current_value_symbol)
	sc->current_value_symbol = make_symbol(sc, "current-value", 13);
      s7_varlet(sc, let, sc->current_value_symbol, val);
      s7_varlet(sc, let, sc->setter_symbol, setter_p_pp(sc, sym, sc->curlet));
      s7_varlet(sc, let, sc->is_mutable_symbol, make_boolean(sc, !is_immutable_symbol(sym)));
      if (!is_undefined(val))
	{
	  const char *doc = s7_documentation(sc, sym);
	  if (doc)
	    s7_varlet(sc, let, sc->local_documentation_symbol, s7_make_string(sc, doc));
	}
      s7_gc_unprotect_at(sc, gc_loc);
    }
  return(let);
}
s7_pointer vector_to_let(s7_scheme *sc, s7_pointer vec)
{
  s7_pointer let;
  if (!sc->dimensions_symbol) sc->dimensions_symbol = make_symbol(sc, "dimensions", 10);
  if (!sc->original_vector_symbol) sc->original_vector_symbol = make_symbol(sc, "original-vector", 15);
  let = internal_inlet(sc, 10, sc->value_symbol, vec,
		       sc->type_symbol, (is_subvector(vec)) ? cons(sc, sc->is_subvector_symbol, s7_type_of(sc, subvector_vector(vec))) : s7_type_of(sc, vec),
		       sc->size_symbol, s7_length(sc, vec),
		       sc->dimensions_symbol, g_vector_dimensions(sc, set_plist_1(sc, vec)),
		       sc->is_mutable_symbol, make_boolean(sc, !is_immutable_vector(vec)));
  gc_protect_via_stack(sc, let);
  if (is_subvector(vec))
    {
      s7_int pos = 0;
      switch (type(vec)) /* correct type matters here: gcc 10.2 with -O2 segfaults otherwise, cast to intptr_t has a similar role in earlier gcc's */
	{
	  case T_VECTOR:         pos = (s7_int)((intptr_t)(vector_elements(vec) - vector_elements(subvector_vector(vec))));         break;
	  case T_INT_VECTOR:     pos = (s7_int)((intptr_t)(int_vector_ints(vec) - int_vector_ints(subvector_vector(vec))));         break;
	  case T_FLOAT_VECTOR:   pos = (s7_int)((intptr_t)(float_vector_floats(vec) - float_vector_floats(subvector_vector(vec)))); break;
	  case T_COMPLEX_VECTOR: pos = (s7_int)((intptr_t)(complex_vector_complexes(vec) - complex_vector_complexes(subvector_vector(vec)))); break;
	  case T_BYTE_VECTOR:    pos = (s7_int)((intptr_t)(byte_vector_bytes(vec) - byte_vector_bytes(subvector_vector(vec))));     break;
	}
      s7_varlet(sc, let, sc->position_symbol, make_integer(sc, pos));
      s7_varlet(sc, let, sc->original_vector_symbol, subvector_vector(vec));
    }
  if (is_typed_t_vector(vec))
    s7_varlet(sc, let, sc->signature_symbol, g_signature(sc, set_plist_1(sc, vec)));

#if S7_DEBUGGING
  if ((is_t_vector(vec)) && (is_symbol_table(vec))) /* (object->let (symbol-table)) */
    {
      s7_int max_len = 0, zeros = 0, ones = 0, twos = 0, biggies = 0;
      for (s7_int i = 0; i < SYMBOL_TABLE_SIZE; i++)
	{
	  s7_int entries;
	  s7_pointer syms = vector_element(sc->symbol_table, i);
	  for (entries = 0; is_pair(syms); syms = cdr(syms), entries++);
	  if (entries == 0) zeros++; else
	    if (entries == 1) ones++;  else
	      if (entries == 2) twos++; else
		biggies++;
	  if (entries > max_len) max_len = entries;
	}
      s7_varlet(sc, let, make_symbol(sc, "symtab-stats:empty|1|2|n|most", 29), /* "symtab-stats" to distinguish from hash-stats below */
		cons(sc, make_integer(sc, zeros),
		     cons(sc, make_integer(sc, ones),
			  cons(sc, make_integer(sc, twos),
			       cons(sc, make_integer(sc, biggies),
				    cons(sc, make_integer(sc, max_len), sc->nil))))));
    }
#endif

  unstack_gc_protect(sc);
  return(let);
}
s7_pointer iterator_to_let(s7_scheme *sc, s7_pointer iter)
{
  s7_pointer let;
  const s7_pointer seq = iterator_sequence(iter);
  if (!sc->at_end_symbol)
    {
      sc->at_end_symbol = make_symbol(sc, "at-end", 6);
      sc->sequence_symbol = make_symbol(sc, "sequence", 8);
    }
  let = internal_inlet(sc, 8, sc->value_symbol, iter,
		       sc->type_symbol, sc->is_iterator_symbol,
		       sc->at_end_symbol, make_boolean(sc, iterator_is_at_end(iter)),
		       sc->sequence_symbol, iterator_sequence(iter));
  gc_protect_via_stack(sc, let);
  if (is_pair(seq))
    s7_varlet(sc, let, sc->size_symbol, s7_length(sc, seq));
  else
    if (is_hash_table(seq))
      s7_varlet(sc, let, sc->size_symbol, make_integer(sc, hash_table_entries(seq)));
    else s7_varlet(sc, let, sc->size_symbol, s7_length(sc, iter));
  if ((is_string(seq)) ||
      (is_any_vector(seq)) ||
      (seq == sc->rootlet) ||
      (is_c_object(seq)) ||
      (is_hash_table(seq)))
    s7_varlet(sc, let, sc->position_symbol, make_integer(sc, iterator_position(iter)));
  else
    if (is_pair(seq))
      s7_varlet(sc, let, sc->position_symbol, iterator_current(iter));
  unstack_gc_protect(sc);
  return(let);
}
s7_pointer let_to_let(s7_scheme *sc, s7_pointer let)
{
  /* how to handle setters?
   *   (display (let ((e (let ((i 0)) (set! (setter 'i) integer?) (curlet)))) (object->let e))):
   *   "(inlet 'value (inlet 'i 0) 'type let? 'length 1 'open #f 'outlet () 'immutable? #f)"
   */
  s7_pointer new_let;
  s7_int gc_loc;
  if (!sc->open_symbol)
    {
      sc->open_symbol = make_symbol(sc, "open", 4);
      sc->alias_symbol = make_symbol(sc, "alias", 5);
    }
  new_let = internal_inlet(sc, 12, sc->value_symbol, let,
			   sc->type_symbol, sc->is_let_symbol,
			   sc->size_symbol, s7_length(sc, let),
			   sc->open_symbol, make_boolean(sc, is_openlet(let)),
			   sc->outlet_symbol, (let == sc->rootlet) ? sc->nil : let_outlet(let),
			   sc->is_mutable_symbol, make_boolean(sc, !is_immutable_let(let)));
  gc_loc = gc_protect_1(sc, new_let);
  if (let == sc->rootlet)
    s7_varlet(sc, new_let, sc->alias_symbol, sc->rootlet_symbol);
  else                   /* owlet can't happen, I think -- it is always copied first */
    if (is_funclet(let))
      {
	s7_varlet(sc, new_let, sc->function_symbol, funclet_function(let));
	if ((has_let_file(let)) &&
	    (let_file(let) <= (s7_int)sc->file_names_top) &&
	    (let_line(let) > 0) &&
	    (let_line(let) < 1000000))
	  {
	    s7_varlet(sc, new_let, sc->file_symbol, sc->file_names[let_file(let)]);
	    s7_varlet(sc, new_let, sc->line_symbol, make_integer(sc, let_line(let)));
	  }}
    else
      if (let == sc->starlet)
	{
	  const s7_pointer iter = s7_make_iterator(sc, let);
	  const s7_int gc_loc1 = gc_protect_1(sc, iter);
	  while (true)
	    {
	      s7_pointer starlet_field = s7_iterate(sc, iter);
	      if (iterator_is_at_end(iter)) break;
	      s7_varlet(sc, new_let, car(starlet_field), cdr(starlet_field));
	    }
	  s7_gc_unprotect_at(sc, gc_loc1);
	}
  if (has_active_methods(sc, let))
    {
      s7_pointer func = find_method(sc, let, sc->object_to_let_symbol);
      if (func != sc->undefined)
	s7_apply_function(sc, func, set_plist_2(sc, let, new_let));
    }
  s7_gc_unprotect_at(sc, gc_loc);
  return(new_let);
}
s7_pointer c_object_to_let(s7_scheme *sc, s7_pointer cobj)
{
  s7_pointer let;
  const s7_pointer clet = c_object_let(cobj);
  if (!sc->class_symbol)
    sc->class_symbol = make_symbol(sc, "class", 5);
  let = internal_inlet(sc, 8, sc->value_symbol, cobj,
		       sc->type_symbol, sc->is_c_object_symbol,
		       sc->c_object_type_symbol, make_integer(sc, c_object_type(cobj)),
		       sc->c_object_let_symbol, clet);
  gc_protect_via_stack(sc, let);
  g_varlet(sc, set_plist_3(sc, let, sc->class_symbol, c_object_type_to_let(sc, cobj)));
  if ((is_let(clet)) &&
      ((has_active_methods(sc, clet)) || (has_active_methods(sc, cobj))))
    {
      s7_pointer func = find_method(sc, clet, sc->object_to_let_symbol);
      if (func != sc->undefined)
	s7_apply_function(sc, func, set_plist_2(sc, cobj, let));
    }
  unstack_gc_protect(sc);
  return(let);
}
s7_pointer port_to_let(s7_scheme *sc, s7_pointer port) /* note the underbars! */
{
  s7_pointer let;
  s7_int gc_loc;
  if (!sc->data_symbol)
    {
      sc->data_symbol = make_symbol(sc, "data", 4);
      sc->port_type_symbol = make_symbol(sc, "port-type", 9);
      sc->closed_symbol = make_symbol(sc, "closed", 6);
      sc->file_info_symbol = make_symbol(sc, "file-info", 9);
    }
  let = internal_inlet(sc, 10, sc->value_symbol, port,
		       /* port as 'value means it will say "(closed)" when subsequently the let is displayed */
		       sc->type_symbol, (is_input_port(port)) ? sc->is_input_port_symbol : sc->is_output_port_symbol,
		       sc->port_type_symbol, (is_string_port(port)) ? sc->string_symbol : ((is_file_port(port)) ? sc->file_symbol : sc->function_symbol),
		       sc->closed_symbol, make_boolean(sc, port_is_closed(port)),
		       sc->is_mutable_symbol, make_boolean(sc, !is_immutable_port(port)));
  gc_loc = gc_protect_1(sc, let);
  if (is_file_port(port))
    {
      s7_varlet(sc, let, sc->file_symbol, g_port_filename(sc, set_plist_1(sc, port)));
      if (is_input_port(port))
	s7_varlet(sc, let, sc->line_symbol, g_port_line_number(sc, set_plist_1(sc, port)));
#if !MS_WINDOWS
      if ((!port_is_closed(port)) && (port != sc->standard_error) && (port != sc->standard_input) && (port != sc->standard_output))
	{
	  struct stat sb;
	  s7_varlet(sc, let, sc->file_symbol, make_integer(sc, fileno(port_file(port))));
	  if (fstat(fileno(port_file(port)), &sb) != -1)
	    {
	      char c1[64], c2[64], str[512];
	      int32_t bytes;
	      strftime(c1, 64, "%a %d-%b-%Y %H:%M", localtime(&sb.st_atime));
	      strftime(c2, 64, "%a %d-%b-%Y %H:%M", localtime(&sb.st_mtime));
	      bytes = snprintf(str, 512, "mode: #o%u, links: %ld, owner uid: %d gid: %d, size: %ld bytes, last file access: %s, last file modification: %s",
			       sb.st_mode,
			       (long)sb.st_nlink,
			       (int)sb.st_uid, (int)sb.st_gid,
			       (long)sb.st_size,
			       c1, c2);
	      s7_varlet(sc, let, sc->file_info_symbol, make_string_with_length(sc, (const char *)str, bytes));
	    }}
#endif
    }
  if ((is_string_port(port)) && /* file port might not have a data buffer */
      (port_data(port)) &&
      (port_data_size(port) > 0))
    {
      s7_int pos = port_position(port), size = port_data_size(port);
      s7_varlet(sc, let, sc->size_symbol, make_integer(sc, size));
      s7_varlet(sc, let, sc->position_symbol, make_integer(sc, pos));
      /* I think port_data need not be null-terminated, but s7_make_string assumes it is:
       *   both valgrind and lib*san complain about the uninitialized data during strlen.
       *   This field is confusing; perhaps show a window around the current data position?
       */
      {
	const char *data = (const char *)port_data(port);
	char data_str[24], str[24];
	int32_t i, bytes, lim = (size > 16) ? 16 : size;
	for (i = 0; i < lim; i++) data_str[i] = data[i];
	data_str[i] = '\0';
	bytes = snprintf(str, 24, "%s%s", data_str, (size > 16) ? "..." : "");
	s7_varlet(sc, let, sc->data_symbol, make_string_with_length(sc, str, bytes));
      }}
  if (is_function_port(port))
    s7_varlet(sc, let, sc->function_symbol, port_string_or_function(port));
  s7_gc_unprotect_at(sc, gc_loc);
  return(let);
}
s7_pointer closure_to_let(s7_scheme *sc, s7_pointer func)
{
  const char *doc = s7_documentation(sc, func);
  const s7_pointer sig = s7_signature(sc, func);
  const s7_pointer let = internal_inlet(sc, 8, sc->value_symbol, func,
					sc->type_symbol, (is_t_procedure(func)) ? sc->is_procedure_symbol : sc->is_macro_symbol,
					sc->arity_symbol, s7_arity(sc, func),
					sc->is_mutable_symbol, make_boolean(sc, !is_immutable(func)));
  gc_protect_via_stack(sc, let);
  if (is_pair(sig))
    s7_varlet(sc, let, sc->local_signature_symbol, sig);
  if (doc)
    s7_varlet(sc, let, sc->local_documentation_symbol, s7_make_string(sc, doc));
  if (is_let(closure_let(func)))
    {
      s7_pointer flet = closure_let(func);
      if ((has_let_file(flet)) &&
	  (let_file(flet) <= (s7_int)sc->file_names_top) &&
	  (let_line(flet) > 0))
	{
	  s7_varlet(sc, let, sc->file_symbol, sc->file_names[let_file(flet)]);
	  s7_varlet(sc, let, sc->line_symbol, make_integer(sc, let_line(flet)));
	}}
  if (closure_setter_or_map_list(func) != sc->F)
    s7_varlet(sc, let, sc->local_setter_symbol, closure_setter_or_map_list(func));

  if (!sc->source_symbol)
    sc->source_symbol = make_symbol(sc, "source", 6);
  s7_varlet(sc, let, sc->source_symbol,
	    append_in_place(sc, list_2(sc, procedure_type_to_symbol(sc, type(func)), closure_pars(func)),
			    closure_body(func)));
  unstack_gc_protect(sc);
  return(let);
}
s7_pointer c_pointer_to_let(s7_scheme *sc, s7_pointer cptr)
{
  /* c_pointer_info can be a let and might have an object->let method (see c_object below) */
  if (!sc->c_type_symbol)
    {
      sc->c_type_symbol = make_symbol(sc, "c-type", 6);
      sc->info_symbol = make_symbol(sc, "info", 4);
    }
  if (!sc->pointer_symbol) sc->pointer_symbol = make_symbol(sc, "pointer", 7);
  return(internal_inlet(sc, 10, sc->value_symbol, cptr,
			sc->type_symbol, sc->is_c_pointer_symbol,
			sc->pointer_symbol, make_integer(sc, (s7_int)((intptr_t)c_pointer(cptr))),
			sc->c_type_symbol, c_pointer_type(cptr),
			sc->info_symbol, c_pointer_info(cptr)));
}
s7_pointer c_function_to_let(s7_scheme *sc, s7_pointer cfunc)
{
  const char *doc = s7_documentation(sc, cfunc);
  const s7_pointer sig = c_function_signature(cfunc);
  const s7_pointer let = internal_inlet(sc, 8, sc->value_symbol, cfunc,
					sc->type_symbol, (is_t_procedure(cfunc)) ? sc->is_procedure_symbol : sc->is_macro_symbol,
					sc->arity_symbol, s7_arity(sc, cfunc),
					sc->is_mutable_symbol, make_boolean(sc, !is_immutable(cfunc)));
  gc_protect_via_stack(sc, let);
  if (is_pair(sig))
    s7_varlet(sc, let, sc->local_signature_symbol, sig);
  if (doc)
    s7_varlet(sc, let, sc->local_documentation_symbol, s7_make_string(sc, doc));
  if (c_function_setter(cfunc) != sc->F) /* c_macro_setter is the same underlying field */
    s7_varlet(sc, let, sc->local_setter_symbol, c_function_setter(cfunc));
  unstack_gc_protect(sc);
  return(let);
}
s7_pointer goto_to_let(s7_scheme *sc, s7_pointer go)
{
  /* there's room in s7_cell to store the procedure, but we would have to mark it (goto escapes, context GC'd) */
  if (!sc->active_symbol)
    sc->active_symbol = make_symbol(sc, "active", 6);
  if (is_symbol(call_exit_name(go)))
    return(internal_inlet(sc, 8, sc->value_symbol, go, sc->type_symbol, sc->is_goto_symbol,
			  sc->active_symbol, make_boolean(sc, call_exit_active(go)),
			  sc->name_symbol, call_exit_name(go)));
  return(internal_inlet(sc, 6, sc->value_symbol, go, sc->type_symbol, sc->is_goto_symbol,
			sc->active_symbol, make_boolean(sc, call_exit_active(go))));
}
s7_pointer object_to_let_p_p(s7_scheme *sc, s7_pointer obj)
{
  switch (type(obj))
    {
    case T_NIL:          return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_null_symbol));
    case T_UNSPECIFIED:  return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_unspecified_symbol));
    case T_UNDEFINED:    return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_undefined_symbol));
    case T_EOF:          return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_eof_object_symbol));
    case T_BOOLEAN:      return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_boolean_symbol));
    case T_CHARACTER:    return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_char_symbol));
    case T_SYMBOL:       return(symbol_to_let(sc, obj));
    case T_RANDOM_STATE: return(random_state_to_let(sc, obj));
    case T_GOTO:         return(goto_to_let(sc, obj));
    case T_C_POINTER:    return(c_pointer_to_let(sc, obj));
    case T_ITERATOR:     return(iterator_to_let(sc, obj));
    case T_HASH_TABLE:   return(hash_table_to_let(sc, obj));
    case T_LET:          return(let_to_let(sc, obj));
    case T_C_OBJECT:     return(c_object_to_let(sc, obj));
    case T_INPUT_PORT:
    case T_OUTPUT_PORT:  return(port_to_let(sc, obj));

    case T_INTEGER: return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_integer_symbol));
    case T_RATIO:   return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_rational_symbol));
    case T_REAL:    return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_real_symbol));
    case T_COMPLEX:
    case T_EXACT_COMPLEX: return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_complex_symbol));

    case T_STRING:
      return(internal_inlet(sc, 8, sc->value_symbol, obj,
			    sc->type_symbol, sc->is_string_symbol,
			    sc->size_symbol, str_length(sc, obj),
			    sc->is_mutable_symbol, make_boolean(sc, !is_immutable_string(obj))));
    case T_PAIR:
      return(internal_inlet(sc, 6, sc->value_symbol, obj,
			    sc->type_symbol, sc->is_pair_symbol,
			    sc->size_symbol, pair_length(sc, obj)));
    case T_SYNTAX:
      return(internal_inlet(sc, 6, sc->value_symbol, obj,
			    sc->type_symbol, sc->is_syntax_symbol,
			    sc->documentation_symbol, s7_make_string(sc, syntax_documentation(obj))));

    case T_INT_VECTOR: case T_FLOAT_VECTOR: case T_BYTE_VECTOR: case T_VECTOR: case T_COMPLEX_VECTOR:
      return(vector_to_let(sc, obj));

    case T_CONTINUATION:  /* perhaps include the continuation-key */
      if (is_symbol(continuation_name(obj)))
	return(internal_inlet(sc, 6, sc->value_symbol, obj, sc->type_symbol, sc->is_continuation_symbol, sc->name_symbol, continuation_name(obj)));
      return(internal_inlet(sc, 4, sc->value_symbol, obj, sc->type_symbol, sc->is_continuation_symbol));

    case T_CLOSURE: case T_CLOSURE_STAR: case T_MACRO: case T_MACRO_STAR: case T_BACRO: case T_BACRO_STAR:
      return(closure_to_let(sc, obj));

    case T_C_MACRO: case T_C_FUNCTION_STAR: case T_C_FUNCTION: case T_C_RST_NO_REQ_FUNCTION:
      return(c_function_to_let(sc, obj));

    default:
      return(sc->F);
    }
  return(sc->F);
}
