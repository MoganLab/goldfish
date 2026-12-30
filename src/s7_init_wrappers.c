#include "s7_internal.h"
#include "s7_init_wrappers.h"
#include "s7_builtin_metadata.h"
s7_pointer g_symbol_set(s7_scheme *sc, s7_pointer args);
#include "s7_hash.h"
#include "s7_port.h"
#include "s7_scheme_let.h"
#include "s7_let_core.h"
#include "s7_symbol.h"
#include "s7_list_core.h"









s7_pointer make_semipermanent_slot(s7_scheme *sc, s7_pointer symbol, s7_pointer value);
void copy_initial_value(s7_scheme *sc, s7_pointer sym);
#define NUM_INTEGER_WRAPPERS 4
#define NUM_REAL_WRAPPERS 4
#define NUM_COMPLEX_WRAPPERS 4
#define NUM_STRING_WRAPPERS 8
#define NUM_C_POINTER_WRAPPERS 16 /* need at least 9 for gsl */
#define NUM_LET_WRAPPERS 4
#define NUM_SLOT_WRAPPERS 4
s7_pointer g_set_port_string(s7_scheme *sc, s7_pointer args);
s7_pointer g_set_port_position(s7_scheme *sc, s7_pointer args);
s7_pointer g_set_hash_table_value_typer(s7_scheme *sc, s7_pointer args);
s7_pointer g_symbol_set_initial_value(s7_scheme *sc, s7_pointer args);
s7_pointer g_hook_set_functions(s7_scheme *sc, s7_pointer args);

void init_wrappers(s7_scheme *sc)
{
  s7_pointer cp, qp;
#if S7_DEBUGGING
  sc->string_wrapper_allocs = 0;
  sc->integer_wrapper_allocs = 0;
  sc->real_wrapper_allocs = 0;
  sc->complex_wrapper_allocs = 0;
  sc->c_pointer_wrapper_allocs = 0;
  sc->let_wrapper_allocs = 0;
  sc->slot_wrapper_allocs = 0;
#endif
  sc->integer_wrappers = semipermanent_list(sc, NUM_INTEGER_WRAPPERS);
  for (cp = sc->integer_wrappers, qp = sc->integer_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_INTEGER | T_UNHEAP;
#if S7_DEBUGGING
      p->carrier_line = __LINE__;
#endif
      set_integer(p, 0);
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->integer_wrappers);

  sc->real_wrappers = semipermanent_list(sc, NUM_REAL_WRAPPERS);
  for (cp = sc->real_wrappers, qp = sc->real_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_REAL | T_UNHEAP;
#if S7_DEBUGGING
      p->carrier_line = __LINE__;
#endif
      set_real(p, 0.0);
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->real_wrappers);

  sc->complex_wrappers = semipermanent_list(sc, NUM_COMPLEX_WRAPPERS);
  for (cp = sc->complex_wrappers, qp = sc->complex_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_COMPLEX | T_UNHEAP;
#if S7_DEBUGGING
      p->carrier_line = __LINE__;
#endif
      set_real_part(p, 0.0);
      set_imag_part(p, 0.0);
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->complex_wrappers);

  sc->string_wrappers = semipermanent_list(sc, NUM_STRING_WRAPPERS);
  for (cp = sc->string_wrappers, qp = sc->string_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_STRING | T_SAFE_PROCEDURE | T_UNHEAP;
      string_block(p) = NULL;
      string_value(p) = NULL;
      string_length(p) = 0;
      string_hash(p) = 0;
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->string_wrappers);

  sc->c_pointer_wrappers = semipermanent_list(sc, NUM_C_POINTER_WRAPPERS);
  for (cp = sc->c_pointer_wrappers, qp = sc->c_pointer_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_C_POINTER | T_UNHEAP;
      c_pointer(p) = NULL;
      c_pointer_type(p) = sc->F;
      c_pointer_info(p) = sc->F;
      c_pointer_weak1(p) = sc->F;
      c_pointer_weak2(p) = sc->F;
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->c_pointer_wrappers);

  sc->let_wrappers = semipermanent_list(sc, NUM_LET_WRAPPERS);
  for (cp = sc->let_wrappers, qp = sc->let_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_LET | T_SAFE_PROCEDURE | T_UNHEAP;
      let_set_slots(p, slot_end);
      let_set_outlet(p, sc->rootlet);
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->let_wrappers);

  sc->slot_wrappers = semipermanent_list(sc, NUM_SLOT_WRAPPERS);
  for (cp = sc->slot_wrappers, qp = sc->slot_wrappers; is_pair(cp); qp = cp, cp = cdr(cp))
    {
      s7_pointer p = alloc_pointer(sc);
      full_type(p) = T_SLOT | T_UNHEAP;
      set_car(cp, p);
    }
  set_cdr_unchecked(qp, sc->slot_wrappers);
}

s7_pointer syntax(s7_scheme *sc, const char *name, opcode_t op, s7_pointer min_args, s7_pointer max_args, const char *doc)
{
  const s7_int len = safe_strlen(name);
  const s7_uint hash = raw_string_hash((const uint8_t *)name, len);
  const uint32_t loc = hash % SYMBOL_TABLE_SIZE;
  const s7_pointer symbol = new_symbol(sc, name, len, hash, loc);
  const s7_pointer syn = alloc_pointer(sc);

  set_full_type(syn, T_SYNTAX | T_SYNTACTIC | T_DONT_EVAL_ARGS | T_UNHEAP);
  syntax_opcode(syn) = op;
  syntax_set_symbol(syn, symbol);
  syntax_min_args(syn) = integer(min_args);
  syntax_max_args(syn) = integer(max_args);
  syntax_documentation(syn) = doc;
  set_global_slot(symbol, make_semipermanent_slot(sc, symbol, syn));
  set_initial_value(symbol, syn);  /* set_local_slot(x, global_slot(x)); */
  add_to_unlet(sc, symbol);
  set_type_bit(symbol, T_SYMBOL | T_SYNTACTIC | T_UNHEAP);
  symbol_set_local_slot_unchecked(symbol, 0LL, sc->undefined);
  symbol_clear_ctr(symbol);
  return(symbol);
}

s7_pointer definer_syntax(s7_scheme *sc, const char *name, opcode_t op, s7_pointer min_args, s7_pointer max_args, const char *doc)
{
  s7_pointer symbol = syntax(sc, name, op, min_args, max_args, doc);
  set_syntax_is_definer(symbol);
  return(symbol);
}

s7_pointer binder_syntax(s7_scheme *sc, const char *name, opcode_t op, s7_pointer min_args, s7_pointer max_args, const char *doc)
{
  s7_pointer symbol = syntax(sc, name, op, min_args, max_args, doc);
  set_syntax_is_binder(symbol);
  return(symbol);
}

s7_pointer copy_args_syntax(s7_scheme *sc, const char *name, opcode_t op, s7_pointer min_args, s7_pointer max_args, const char *doc)
{
  s7_pointer symbol = syntax(sc, name, op, min_args, max_args, doc);
  s7_pointer syn = global_value(symbol);
  full_type(syn) |= T_COPY_ARGS;
  return(symbol);
}

void init_setters(s7_scheme *sc)
{
  sc->vector_set_function = global_value(sc->vector_set_symbol);
  set_is_setter(sc->vector_set_symbol);
  /* not float-vector-set! here */

  sc->list_set_function = global_value(sc->list_set_symbol);
  set_is_setter(sc->list_set_symbol);

  sc->hash_table_set_function = global_value(sc->hash_table_set_symbol);
  set_is_setter(sc->hash_table_set_symbol);

  sc->let_set_function = global_value(sc->let_set_symbol);
  set_is_setter(sc->let_set_symbol);

  sc->string_set_function = global_value(sc->string_set_symbol);
  set_is_setter(sc->string_set_symbol);

  set_is_setter(sc->byte_vector_set_symbol);
  set_is_setter(sc->set_car_symbol);
  set_is_setter(sc->set_cdr_symbol);
  set_is_safe_setter(sc->byte_vector_set_symbol);
  set_is_safe_setter(sc->int_vector_set_symbol);
  set_is_safe_setter(sc->float_vector_set_symbol);
  set_is_safe_setter(sc->complex_vector_set_symbol);
  set_is_safe_setter(sc->string_set_symbol);

#if WITH_PURE_S7
  /* we need to be able at least to set (current-output-port) to #f */
  c_function_set_setter(global_value(sc->current_input_port_symbol),
			s7_make_safe_function(sc, "#<set-*stdin*>", g_set_current_input_port, 1, 0, false, "*stdin* setter"));
  c_function_set_setter(global_value(sc->current_output_port_symbol),
			s7_make_safe_function(sc, "#<set-*stdout*>", g_set_current_output_port, 1, 0, false, "*stdout* setter"));
#else
  set_is_setter(sc->set_current_input_port_symbol);
  set_is_setter(sc->set_current_output_port_symbol);
  c_function_set_setter(global_value(sc->current_input_port_symbol),  global_value(sc->set_current_input_port_symbol));
  c_function_set_setter(global_value(sc->current_output_port_symbol), global_value(sc->set_current_output_port_symbol));
#endif

  set_is_setter(sc->set_current_error_port_symbol);
  c_function_set_setter(global_value(sc->current_error_port_symbol), global_value(sc->set_current_error_port_symbol));
  /* despite the similar names, current-error-port is different from the other two, and a setter is needed
   *    in scheme because error and warn send output to it by default.  It is not a "dynamic variable".
   */

  c_function_set_setter(global_value(sc->car_symbol),                global_value(sc->set_car_symbol));
  c_function_set_setter(global_value(sc->cdr_symbol),                global_value(sc->set_cdr_symbol));
  c_function_set_setter(global_value(sc->hash_table_ref_symbol),     global_value(sc->hash_table_set_symbol));
  c_function_set_setter(global_value(sc->vector_ref_symbol),         global_value(sc->vector_set_symbol));
  c_function_set_setter(global_value(sc->float_vector_ref_symbol),   global_value(sc->float_vector_set_symbol));
  c_function_set_setter(global_value(sc->complex_vector_ref_symbol), global_value(sc->complex_vector_set_symbol));
  c_function_set_setter(global_value(sc->int_vector_ref_symbol),     global_value(sc->int_vector_set_symbol));
  c_function_set_setter(global_value(sc->byte_vector_ref_symbol),    global_value(sc->byte_vector_set_symbol));
  c_function_set_setter(global_value(sc->list_ref_symbol),           global_value(sc->list_set_symbol));
  c_function_set_setter(global_value(sc->let_ref_symbol),            global_value(sc->let_set_symbol));
  c_function_set_setter(global_value(sc->string_ref_symbol),         global_value(sc->string_set_symbol));
  c_function_set_setter(global_value(sc->outlet_symbol),
			s7_make_safe_function(sc, "#<set-outlet>", g_set_outlet, 2, 0, false, "outlet setter"));
  c_function_set_setter(global_value(sc->port_line_number_symbol),
			s7_make_safe_function(sc, "#<set-port-line-number>", g_set_port_line_number, 1, 1, false, "port-line setter"));
  c_function_set_setter(global_value(sc->port_string_symbol),
			s7_make_safe_function(sc, "#<set-port-string>", g_set_port_string, 2, 0, false, "port-string setter"));
  c_function_set_setter(global_value(sc->port_position_symbol),
			s7_make_safe_function(sc, "#<set-port-position>", g_set_port_position, 2, 0, false, "port-position setter"));
  c_function_set_setter(global_value(sc->vector_typer_symbol),
			s7_make_safe_function(sc, "#<set-vector-typer>", g_set_vector_typer, 2, 0, false, "vector-typer setter"));
  c_function_set_setter(global_value(sc->hash_table_key_typer_symbol),
			s7_make_safe_function(sc, "#<set-hash-table-key-typer>", g_set_hash_table_key_typer, 2, 0, false, "hash-table-key-typer setter"));
  c_function_set_setter(global_value(sc->hash_table_value_typer_symbol),
			s7_make_safe_function(sc, "#<set-hash-table-value-typer>", g_set_hash_table_value_typer, 2, 0, false, "hash-table-value-typer setter"));
  c_function_set_setter(global_value(sc->symbol_symbol),
			s7_make_safe_function(sc, "#<symbol-set>", g_symbol_set, 2, 0, true, "symbol setter"));
  c_function_set_setter(global_value(sc->symbol_initial_value_symbol),
			s7_make_safe_function(sc, "#<symbol-set-initial-value>", g_symbol_set_initial_value, 2, 0, false, "symbol-initial-value setter"));
  c_function_set_setter(global_value(sc->hook_functions_symbol),
			s7_make_safe_function(sc, "#<set-hook-functions>", g_hook_set_functions, 2, 0, false, "hook-functions setter"));
}

void init_syntax(s7_scheme *sc)
{

  sc->quote_symbol =             syntax(sc, "quote",                   OP_QUOTE,             int_one,  int_one,    H_quote);
  copy_initial_value(sc, sc->quote_symbol);
  sc->quote_function = initial_value(sc->quote_symbol);
  sc->if_symbol =                syntax(sc, "if",                      OP_IF,                int_two,  int_three,  H_if);
  sc->when_symbol =              syntax(sc, "when",                    OP_WHEN,              int_two,  max_arity,  H_when);
  sc->unless_symbol =            syntax(sc, "unless",                  OP_UNLESS,            int_two,  max_arity,  H_unless);
  sc->begin_symbol =             syntax(sc, "begin",                   OP_BEGIN,             int_zero, max_arity,  H_begin);      /* (begin) is () */
  sc->set_symbol =               syntax(sc, "set!",                    OP_SET,               int_two,  int_two,    H_set);
  set_is_setter(sc->set_symbol);   /* ? 26-Jan-24 */
  sc->cond_symbol =              copy_args_syntax(sc, "cond",          OP_COND,              int_one,  max_arity,  H_cond);
  sc->and_symbol =               copy_args_syntax(sc, "and",           OP_AND,               int_zero, max_arity,  H_and);
  sc->or_symbol =                copy_args_syntax(sc, "or",            OP_OR,                int_zero, max_arity,  H_or);
  sc->case_symbol =              syntax(sc, "case",                    OP_CASE,              int_two,  max_arity,  H_case);
  sc->macroexpand_symbol =       syntax(sc, "macroexpand",             OP_MACROEXPAND,       int_one,  int_one,    H_macroexpand);
  sc->let_temporarily_symbol =   syntax(sc, "let-temporarily",         OP_LET_TEMPORARILY,   int_two,  max_arity,  H_let_temporarily);
  sc->define_symbol =            definer_syntax(sc, "define",          OP_DEFINE,            int_two,  max_arity,  H_define);
  sc->define_star_symbol =       definer_syntax(sc, "define*",         OP_DEFINE_STAR,       int_two,  max_arity,  H_define_star);
  sc->define_constant_symbol =   definer_syntax(sc, "define-constant", OP_DEFINE_CONSTANT,   int_two,  max_arity,  H_define_constant);
  sc->define_macro_symbol =      definer_syntax(sc, "define-macro",    OP_DEFINE_MACRO,      int_two,  max_arity,  H_define_macro);
  sc->define_macro_star_symbol = definer_syntax(sc, "define-macro*",   OP_DEFINE_MACRO_STAR, int_two,  max_arity,  H_define_macro_star);
  sc->define_expansion_symbol =  definer_syntax(sc, "define-expansion",OP_DEFINE_EXPANSION,  int_two,  max_arity,  H_define_expansion);
  sc->define_expansion_star_symbol = definer_syntax(sc, "define-expansion*",OP_DEFINE_EXPANSION_STAR, int_two, max_arity, H_define_expansion_star);
  sc->define_bacro_symbol =      definer_syntax(sc, "define-bacro",    OP_DEFINE_BACRO,      int_two,  max_arity,  H_define_bacro);
  sc->define_bacro_star_symbol = definer_syntax(sc, "define-bacro*",   OP_DEFINE_BACRO_STAR, int_two,  max_arity,  H_define_bacro_star);
  sc->let_symbol =               binder_syntax(sc, "let",              OP_LET,               int_two,  max_arity,  H_let);
  sc->let_star_symbol =          binder_syntax(sc, "let*",             OP_LET_STAR,          int_two,  max_arity,  H_let_star);
  sc->letrec_symbol =            binder_syntax(sc, "letrec",           OP_LETREC,            int_two,  max_arity,  H_letrec);
  sc->letrec_star_symbol =       binder_syntax(sc, "letrec*",          OP_LETREC_STAR,       int_two,  max_arity,  H_letrec_star);
  sc->do_symbol =                binder_syntax(sc, "do",               OP_DO,                int_two,  max_arity,  H_do); /* 2 because body can be null */
  sc->lambda_symbol =            binder_syntax(sc, "lambda",           OP_LAMBDA,            int_two,  max_arity,  H_lambda);
  sc->lambda_star_symbol =       binder_syntax(sc, "lambda*",          OP_LAMBDA_STAR,       int_two,  max_arity,  H_lambda_star);
  sc->macro_symbol =             binder_syntax(sc, "macro",            OP_MACRO,             int_two,  max_arity,  H_macro);
  sc->macro_star_symbol =        binder_syntax(sc, "macro*",           OP_MACRO_STAR,        int_two,  max_arity,  H_macro_star);
  sc->bacro_symbol =             binder_syntax(sc, "bacro",            OP_BACRO,             int_two,  max_arity,  H_bacro);
  sc->bacro_star_symbol =        binder_syntax(sc, "bacro*",           OP_BACRO_STAR,        int_two,  max_arity,  H_bacro_star);
  sc->with_baffle_symbol =       binder_syntax(sc, "with-baffle",      OP_WITH_BAFFLE,       int_zero, max_arity,  H_with_baffle); /* (with-baffle) is () */
  sc->with_let_symbol =          binder_syntax(sc, "with-let",         OP_WITH_LET,          int_one,  max_arity,  H_with_let);
  set_local_slot(sc->with_let_symbol, global_slot(sc->with_let_symbol)); /* for set_locals */
  set_immutable(sc->with_let_symbol);
  set_immutable_slot(global_slot(sc->with_let_symbol));
  sc->setter_symbol = make_symbol(sc, "setter", 6);

  set_is_escaper_syntax(sc->lambda_symbol);
  set_is_escaper_syntax(sc->lambda_star_symbol);
  set_is_escaper_syntax(sc->macro_symbol);
  set_is_escaper_syntax(sc->macro_star_symbol);
  set_is_escaper_syntax(sc->bacro_symbol);
  set_is_escaper_syntax(sc->bacro_star_symbol);

  sc->feed_to_symbol =              make_symbol(sc, "=>", 2);
  sc->body_symbol =                 make_symbol(sc, "body", 4);
  sc->read_error_symbol =           make_symbol(sc, "read-error", 10);
  sc->string_read_error_symbol =    make_symbol(sc, "string-read-error", 17);
  sc->syntax_error_symbol =         make_symbol(sc, "syntax-error", 12);
  sc->unbound_variable_symbol =     make_symbol(sc, "unbound-variable", 16);
  sc->type_error_symbol =            make_symbol(sc, "type-error", 10);
  sc->wrong_type_arg_symbol =       sc->type_error_symbol;
  sc->value_error_symbol =           make_symbol(sc, "value-error", 11);
  sc->wrong_number_of_args_symbol = make_symbol(sc, "wrong-number-of-args", 20);
  sc->format_error_symbol =         make_symbol(sc, "format-error", 12);
  sc->autoload_error_symbol =       make_symbol(sc, "autoload-error", 14);
  sc->out_of_range_symbol =         make_symbol(sc, "out-of-range", 12);
  sc->out_of_memory_symbol =        make_symbol(sc, "out-of-memory", 13);
  sc->io_error_symbol =             make_symbol(sc, "io-error", 8);
  sc->missing_method_symbol =       make_symbol(sc, "missing-method", 14);
  sc->number_to_real_symbol =       make_symbol(sc, "number_to_real", 14);
  sc->invalid_exit_function_symbol = make_symbol(sc, "invalid-exit-function", 21);
  sc->immutable_error_symbol =      make_symbol(sc, "immutable-error", 15);
  sc->division_by_zero_symbol =     make_symbol(sc, "division-by-zero", 16);
  sc->bad_result_symbol =           make_symbol(sc, "bad-result", 10);
  sc->no_setter_symbol =            make_symbol(sc, "no-setter", 9);
  sc->baffled_symbol =              make_symbol(sc, "baffled!", 8);
  sc->value_symbol =                make_symbol(sc, "value", 5);
  sc->type_symbol =                 make_symbol(sc, "type", 4);
  sc->position_symbol =             make_symbol(sc, "position", 8);
  sc->file_symbol =                 make_symbol(sc, "file", 4);
  sc->line_symbol =                 make_symbol(sc, "line", 4);
  sc->function_symbol =             make_symbol(sc, "function", 8);

  sc->else_symbol =                 make_symbol(sc, "else", 4);
  s7_make_slot(sc, sc->rootlet, sc->else_symbol, sc->else_symbol);
  set_initial_value(sc->else_symbol, s7_make_keyword(sc, "else")); /* 3-Oct-23 was #t */
  /* if we set #_else to 'else, it can pick up a local else value: (let ((else #f)) (cond (#_else 2)...)) -- #_* is read-time */

  sc->allow_other_keys_keyword =    s7_make_keyword(sc, "allow-other-keys");
  sc->rest_keyword =                s7_make_keyword(sc, "rest");
  sc->if_keyword =                  s7_make_keyword(sc, "if");       /* internal optimizer local-let marker */
  sc->readable_keyword =            s7_make_keyword(sc, "readable");
  sc->display_keyword =             s7_make_keyword(sc, "display");
  sc->write_keyword =               s7_make_keyword(sc, "write");
}
