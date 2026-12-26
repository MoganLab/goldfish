/* s7_load.c - load, autoload, require, provide and eval-string for s7
 *
 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
#include "s7_load.h"
#include "s7_scheme_file.h"
s7_pointer s7i_ld_eval(s7_scheme *sc, int32_t first_op);
s7_pointer s7i_ld_open_input_string(s7_scheme *sc, const char *s, s7_int len);
s7_pointer s7i_ld_lookup_slot_from(s7_pointer symbol, s7_pointer let);
s7_pointer s7i_ld_make_symbol_with_strlen(s7_scheme *sc, const char *name);
s7_pointer s7i_ld_open_and_protect_input_string(s7_scheme *sc, s7_pointer str);
#include "s7_internal_helpers.h"
#include "s7_optimizer_internal.h"
#include "s7_scheme_base.h"
#include "s7_scheme_inexact.h"
#include "s7_scheme_complex.h"
#include "s7_scheme_char.h"
#include "s7_scheme_cxr.h"
#include "s7_scheme_format.h"
#include "s7_scheme_let.h"
#include "s7_scheme_read.h"
#include "s7_scheme_write.h"
#include "s7_scheme_symbol.h"
#include "s7_scheme_predicate.h"
#include "s7_liii_bitwise.h"
#include "s7_liii_list.h"
#include "s7_liii_string.h"
#include "s7_liii_vector.h"
#include "s7_liii_hash_table.h"
#include "s7_liii_tree.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if WITH_C_LOADER
#include <dlfcn.h>
#endif

/* -------------------------------- load -------------------------------- */
/* lock_scope_t and TRACK moved to s7_load.h */

/* various changes in this section courtesy of Woody Douglass 12-Jul-19 */

block_t *search_load_path(s7_scheme *sc, const char *name)
{
  const s7_pointer lst = s7_load_path(sc);
  if (is_pair(lst))
    {
#if MS_WINDOWS || defined(__linux__)
      #define S7_FILENAME_MAX 4096 /* so we can handle 4095 chars (need trailing null) -- this limit could be added to *s7* */
#else
      #define S7_FILENAME_MAX 1024
#endif
      /* linux: PATH_MAX: 4096, windows: MAX_PATH: unlimited?, Mac: 1016?, BSD: MAX_PATH_LENGTH: 1024 */
      block_t *b = s7i_mallocate(sc, S7_FILENAME_MAX);
      char *filename = (char *)block_data(b);
      const s7_int name_len = safe_strlen(name);
      for (s7_pointer dir_names = lst; is_pair(dir_names); dir_names = cdr(dir_names))
	{
	  const char *new_dir = string_value(car(dir_names));
	  if (new_dir)
	    {
	      if ((WITH_WARNINGS) && (string_length(car(dir_names)) + name_len >= S7_FILENAME_MAX))
		s7_warn(sc, 256, "load: file + directory name too long: %" ld64 " + %" ld64 " > %d\n",
			name_len, string_length(car(dir_names)), S7_FILENAME_MAX);
	      filename[0] = '\0';
	      if (new_dir[strlen(new_dir) - 1] == '/')
		catstrs(filename, S7_FILENAME_MAX, new_dir, name, (char *)NULL);
	      else catstrs(filename, S7_FILENAME_MAX, new_dir, "/", name, (char *)NULL);
#ifdef _MSC_VER
	      if (_access(filename, 0) != -1)
		return(b);
#else
	      if (access(filename, F_OK) == 0)
		return(b);
#endif
	    }}
      liberate(sc, b);
    }
  return(NULL);
}

#if WITH_C_LOADER


block_t *full_filename(s7_scheme *sc, const char *filename)
{
  char *new_name;
  block_t *block;
  if ((S7_DEBUGGING) && ((!filename) || (!*filename))) fprintf(stderr, "%s[%d]: filename is %s\n", __func__, __LINE__, filename);
  if (filename[0] == '/')
    {
      const s7_int len = safe_strlen(filename);
      block = s7i_mallocate(sc, len + 1);
      new_name = (char *)block_data(block);
      memcpy((void *)new_name, (const void *)filename, len);
      new_name[len] = '\0';
    }
  else
    {
      char *pwd = getcwd(NULL, 0);                   /* docs say this means it will return a new string of the right size */
      const size_t pwd_len = safe_strlen(pwd);
      const size_t filename_len = safe_strlen(filename);
      const s7_int len = pwd_len + filename_len + 2; /* not 1! we need room for the '/' and the terminating 0 */
      block = s7i_mallocate(sc, len);
      new_name = (char *)block_data(block);
      if (pwd)
	{
	  memcpy((void *)new_name, (void *)pwd, pwd_len);
	  new_name[pwd_len] = '/';
	  memcpy((void *)(new_name + pwd_len + 1), (const void *)filename, filename_len);
	  new_name[pwd_len + filename_len + 1] = '\0';
          free(pwd);
	}
      else /* can this happen in glibc? */
	{
	  if (sc->safety > no_safety)
	    s7_warn(sc, 256, "getcwd: %s\n", strerror(errno));
          memcpy((void *)new_name, (const void *)filename, filename_len);
          new_name[filename_len] = '\0';
	}}
  return(block);
}

s7_pointer load_shared_object(s7_scheme *sc, const char *fname, s7_pointer let)
{
  /* if fname ends in .so|.dylib, try loading it as a C shared object: (load "/home/bil/cl/m_j0.so" (inlet 'init_func 'init_m_j0)) */
  const s7_int fname_len = safe_strlen(fname);
  if (((fname_len > 3) &&
       (local_strcmp((const char *)(fname + (fname_len - 3)), ".so"))) ||   /* linux */
      ((fname_len > 6) &&
       (local_strcmp((const char *)(fname + (fname_len - 3)), ".dylib"))))  /* mac */
    {
      void *library;
      char *pwd_name = NULL;
      block_t *pname = NULL;

      if ((access(fname, F_OK) == 0) || (fname[0] == '/'))
	{
	  pname = full_filename(sc, fname);
	  pwd_name = (char *)block_data(pname);
	}
      else
	{
	  block_t *searched = search_load_path(sc, fname); /* returns NULL if *load-path* is nil, or if nothing matches */
	  if (searched)
	    {
	      if (((const char *)block_data(searched))[0] == '/')
		pname = searched;
	      else
		{ /* this is necessary, at least in Linux -- we can't blithely dlopen whatever is passed to us */
		  pname = full_filename(sc, (const char *)block_data(searched));
		  liberate(sc, searched);
		}
	      pwd_name = (char *)block_data(pname);
	    }
	  else /* perhaps no *load-path* entries */
	    {
	      pname = full_filename(sc, fname);
	      pwd_name = (char *)block_data(pname);
	    }}
      if ((S7_DEBUGGING) && (!pname)) fprintf(stderr, "%s[%d]: pname is null\n", __func__, __LINE__);
      library = dlopen((pname) ? pwd_name : fname, RTLD_NOW);
      if (!library)
	s7_warn(sc, 512, "load %s failed: %s\n", (pname) ? pwd_name : fname, dlerror());
      else
	if (let) /* look for 'init_func in let -- let has been checked by caller that it actually is a let */
	  {
	    const s7_pointer init = let_ref_p_pp(sc, let, make_symbol(sc, "init_func", 9));
	    /* init is a symbol (surely not a gensym?), so it should not need to be protected */
	    if (!is_symbol(init))
	      s7_warn(sc, 512, "can't load %s: no init function\n", fname);
	    else
	      {
		const char *init_name;
		void *init_func;

		if (hook_has_functions(sc->load_hook))
		  s7_apply_function(sc, sc->load_hook, set_plist_1(sc, s7_make_string(sc, (pname) ? (const char *)pwd_name : fname)));

		init_name = symbol_name(init);
		init_func = dlsym(library, init_name);
		if (init_func)
		  {
		    typedef void (*dl_func)(s7_scheme *sc);
		    typedef s7_pointer (*dl_func_with_args)(s7_scheme *sc, s7_pointer args);
		    const s7_pointer init_args = let_ref_p_pp(sc, let, make_symbol(sc, "init_args", 9));
		    s7_pointer result;
		    gc_protect_via_stack(sc, init_args);
		    if (is_pair(init_args))
		      {
			result = ((dl_func_with_args)init_func)(sc, init_args);
			set_gc_protected2(sc, result);
		      }
		    /* if caller includes init_args, but init_func is actually a dl_func, it seems to be ok,
		     *   but the returned value is whatever was last computed in the init_func.
		     */
		    else
		      {
			/* if the init_func is expecting args, but caller forgets init_args, this gives a segfault when
			 *   init_func accesses the forgotten args. s7_is_valid can't catch this currently --
			 *   we need a better way to tell that a random value can't be an s7_cell pointer (scan permallocs and use heap_location?)
			 */
			((dl_func)init_func)(sc);
			result = sc->F;
		      }
		    unstack_gc_protect(sc);
		    if (pname) liberate(sc, pname);
		    return(result);
		  }
		s7_warn(sc, 512, "loaded %s, but can't find init_func %s, dlerror: %s, let: %s\n",
			fname, init_name, dlerror(), display(let));
		dlclose(library);
	      }
	    if (S7_DEBUGGING) fprintf(stderr, "init_func trouble in %s, %s\n", fname, display(init));
	    if (pname) liberate(sc, pname);
	    return(sc->undefined);
	  }
      if (pname) liberate(sc, pname);
    }
  return(NULL);
}
#endif

s7_pointer load_file_1(s7_scheme *sc, const char *filename)
{
  char *local_file_name = NULL;
  FILE* fp = fopen(filename, "r");
#if WITH_GCC
  if (!fp) /* catch one special case, "~/..." since it causes 99.9% of the "can't load ..." errors */
    {
      block_t *b = expand_filename(sc, filename);
      if (b)
	{
	  fp = fopen((char *)block_data(b), "r");
	  if (fp) local_file_name = copy_string((char *)block_data(b));
	  liberate(sc, b);
	}}
#endif
  if (!fp)
    {
      const char *fname;
      block_t *b = search_load_path(sc, filename);
      if (!b) return(NULL);
      fname = (const char *)block_data(b);
      fp = fopen(fname, "r");
      if (fp) local_file_name = copy_string_with_length(fname, safe_strlen(fname));
      liberate(sc, b);
    }
  if (fp)
    {
      s7_pointer port;
      if (hook_has_functions(sc->load_hook))
	s7_apply_function(sc, sc->load_hook, set_plist_1(sc, s7_make_string(sc, (local_file_name) ? local_file_name : filename)));
      port = s7i_read_file(sc, fp, (local_file_name) ? local_file_name : filename, -1, "load", false); /* -1 = read entire file into string, this is currently not tweakable */
      if (local_file_name) free(local_file_name);
      set_loader_port(port);
      if ((is_string_port(port)) &&
          (port_data_size(port) >= 2) &&
          (port_data(port)[0] == '#') &&
          (port_data(port)[1] == '!'))
        {
          uint8_t *data = port_data(port);
          s7_int pos = 0;
          while (pos < port_data_size(port) && data[pos] != '\n')
            pos++;
          if (pos < port_data_size(port))
            port_position(port) = pos + 1;
          else port_position(port) = port_data_size(port);
        }
      else
        if (is_file_port(port))
          {
            int32_t c0 = fgetc(port_file(port));
            if (c0 != EOF)
              {
                int32_t c1 = fgetc(port_file(port));
                if ((c0 == '#') &&
                    (c1 == '!'))
                  {
                    int32_t c;
                    while (((c = fgetc(port_file(port))) != EOF) &&
                           (c != '\n'))
                      {}
                  }
                else
                  {
                    if (c1 != EOF)
                      ungetc(c1, port_file(port));
                    ungetc(c0, port_file(port));
                  }
              }
          }
      push_input_port(sc, port);
      return(port);
    }
  return(NULL);
}

s7_pointer s7_load_with_environment(s7_scheme *sc, const char *filename, s7_pointer let)
{
  /* returns either the value of the load or NULL if filename not found or if the optional let is *s7* */
  s7_pointer port;
  declare_jump_info();
  TRACK(sc);
  if (let == sc->starlet) return(NULL);
  if (!is_let(let))
    {
      s7_pointer obj_let = find_let(sc, let);
      if (!is_let(obj_let))
	s7_warn(sc, 128, "third argument to s7_load_with_environment is not a let or an object that has a let");
      else let = obj_let;
    }
#if WITH_C_LOADER
  port = load_shared_object(sc, filename, let);
  if (port) return(port);
#endif

  if (is_directory(filename)) return(NULL);
  port = load_file_1(sc, filename);
  if (!port) return(NULL);

  set_curlet(sc, let);
  push_stack(sc, OP_LOAD_RETURN_IF_EOF, port, sc->code);

  store_jump_info(sc);
  set_jump_info(sc, load_set_jump);
  if (jump_loc == no_jump)
    {
    s7i_ld_eval(sc, OP_READ_INTERNAL);
    }
  else
    if (jump_loc != error_jump)
      s7i_ld_eval(sc, sc->cur_op);
  pop_input_port(sc);
  if (is_input_port(port))
    s7_close_input_port(sc, port);
  restore_jump_info(sc);

  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(sc->value);
}

s7_pointer s7_load(s7_scheme *sc, const char *filename) {return(s7_load_with_environment(sc, filename, sc->rootlet));}

s7_pointer s7_load_c_string_with_environment(s7_scheme *sc, const char *content, s7_int bytes, s7_pointer let)
{
  s7_pointer port;
  s7_int port_loc;
  declare_jump_info();
  TRACK(sc);

  if (bytes == 0)
    bytes = strlen(content);
  else
    if (content[bytes] != 0)
      error_nr(sc, make_symbol(sc, "bad-data", 8), set_elist_1(sc, wrap_string(sc, "s7_load_c_string content is not null terminated", 47)));
  port = s7i_ld_open_input_string(sc, content, bytes);
  port_loc = gc_protect_1(sc, port);
  set_loader_port(port);
  push_input_port(sc, port);
  set_curlet(sc, let);
  push_stack(sc, OP_LOAD_RETURN_IF_EOF, port, sc->code);
  s7_gc_unprotect_at(sc, port_loc);

  store_jump_info(sc);
  set_jump_info(sc, load_set_jump);
  if (jump_loc == no_jump)
    s7i_ld_eval(sc, OP_READ_INTERNAL);
  else
    if (jump_loc != error_jump)
      s7i_ld_eval(sc, sc->cur_op);
  pop_input_port(sc);
  if (is_input_port(port))
    s7_close_input_port(sc, port);
  restore_jump_info(sc);

  if (is_multiple_value(sc->value))
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(sc->value);
}

s7_pointer s7_load_c_string(s7_scheme *sc, const char *content, s7_int bytes)
{
  return(s7_load_c_string_with_environment(sc, content, bytes, sc->rootlet));
}

s7_pointer g_load(s7_scheme *sc, s7_pointer args)
{
  #define H_load "(load file (let (rootlet))) loads the scheme file 'file'. The 'let' argument \
defaults to the rootlet.  To load into the current environment instead, pass (curlet)."
  #define Q_load s7_make_signature(sc, 3, sc->values_symbol, sc->is_string_symbol, has_let_signature(sc))

  const s7_pointer name = car(args);
  const char *fname;

  if (!is_string(name))
    return(method_or_bust(sc, name, sc->load_symbol, args, sc->type_names[T_STRING], 1));

  if (is_pair(cdr(args)))
    {
      s7_pointer let = cadr(args);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if (!is_let(new_let))
	    find_let_error_nr(sc, sc->load_symbol, let, new_let, 2, args);
	  let = new_let;
	}
      if (let == sc->starlet)
	error_nr(sc, sc->wrong_type_arg_symbol,
		 set_elist_2(sc, wrap_string(sc, "can't load ~S into *s7*", 23), name));
      set_curlet(sc, let);
    }
  else set_curlet(sc, sc->rootlet);

  fname = string_value(name);
  if ((!fname) || (!*fname))   /* fopen("", "r") returns a file pointer?? */
    error_nr(sc, sc->out_of_range_symbol,
	     set_elist_2(sc, wrap_string(sc, "load's first argument, ~S, should be a filename", 47), name));

  if (is_directory(fname))
    error_nr(sc, sc->io_error_symbol,
	     set_elist_2(sc, wrap_string(sc, "load: ~S is a directory", 23), wrap_string(sc, fname, safe_strlen(fname))));
#if WITH_C_LOADER
  {
    s7_pointer p = load_shared_object(sc, fname, sc->curlet);
    if (p) return(p);
  }
#endif
  errno = 0;
  if (!load_file_1(sc, fname))
    s7i_file_error_nr(sc, "load", strerror(errno), fname);

  push_stack_op_let(sc, OP_LOAD_CLOSE_AND_POP_IF_EOF);  /* was pushing args and code, but I don't think they're used later */
  push_stack_op_let(sc, OP_READ_INTERNAL);
  return(sc->unspecified);
}


/* -------- *load-path* -------- */
s7_pointer s7_load_path(s7_scheme *sc) {return(s7_symbol_local_value(sc, sc->load_path_symbol, sc->curlet));}

s7_pointer s7_add_to_load_path(s7_scheme *sc, const char *dir)
{
  s7_pointer slot = s7i_ld_lookup_slot_from(sc->load_path_symbol, sc->curlet); /* rootlet possible here */
  s7_pointer path = cons(sc, s7_make_string(sc, dir), slot_value(slot));
  slot_set_value(slot, path);
  return(path);
}

/* ---------------- autoload ---------------- */
#define INITIAL_AUTOLOAD_NAMES_SIZE 4

void s7_autoload_set_names(s7_scheme *sc, const char **names, s7_int size)
{
  /* names should be sorted alphabetically by the symbol name (the even indexes in the names array)
   *   size is the number of symbol names (half the size of the names array(
   * the idea here is that by sticking to string constants we can handle 90% of the work at compile-time,
   *   with less start-up memory.  Then eventually we'll add C libraries and every name in those libraries
   *   will come as an import once dlopen has picked up the library.
   */
  if (sc->safety > immutable_vector_safety)
    for (int32_t i = 0, k = 2; k < (size * 2); i += 2, k += 2)
      if ((names[i]) && (names[k]) && (strcmp(names[i], names[k]) > 0))
	{
	  s7_warn(sc, 256, "%s: names[%d]: %s is out of order\n", __func__, k, names[k]);
	  break;
	}
  if (!sc->autoload_names)
    {
      sc->autoload_names = (const char ***)Calloc(INITIAL_AUTOLOAD_NAMES_SIZE, sizeof(const char **));
      sc->autoload_names_sizes = (s7_int *)Calloc(INITIAL_AUTOLOAD_NAMES_SIZE, sizeof(s7_int));
      sc->autoloaded_already = (bool **)Calloc(INITIAL_AUTOLOAD_NAMES_SIZE, sizeof(bool *));
      sc->autoload_names_top = INITIAL_AUTOLOAD_NAMES_SIZE;
      sc->autoload_names_loc = 0;
    }
  else
    if (sc->autoload_names_loc >= sc->autoload_names_top)
      {
	sc->autoload_names_top *= 2;
	sc->autoload_names = (const char ***)Realloc(sc->autoload_names, sc->autoload_names_top * sizeof(const char **));
	sc->autoload_names_sizes = (s7_int *)Realloc(sc->autoload_names_sizes, sc->autoload_names_top * sizeof(s7_int));
	sc->autoloaded_already = (bool **)Realloc(sc->autoloaded_already, sc->autoload_names_top * sizeof(bool *));
	for (s7_int i = sc->autoload_names_loc; i < sc->autoload_names_top; i++)
	  {
	    sc->autoload_names[i] = NULL;
	    sc->autoload_names_sizes[i] = 0;
	    sc->autoloaded_already[i] = NULL;
	  }}
  sc->autoload_names[sc->autoload_names_loc] = names;
  sc->autoload_names_sizes[sc->autoload_names_loc] = size;
  sc->autoloaded_already[sc->autoload_names_loc] = (bool *)Calloc(size, sizeof(bool));
  sc->autoload_names_loc++;
}

const char *find_autoload_name(s7_scheme *sc, s7_pointer symbol, bool *already_loaded, bool loading)
{
  s7_int libs = sc->autoload_names_loc;
  const char *name = symbol_name(symbol);
  for (s7_int lib = 0, l = 0; lib < libs; lib++)
    {
      s7_int u = sc->autoload_names_sizes[lib] - 1;
      const char **names = sc->autoload_names[lib];
      while (true)
	{
	  s7_int comp, pos;
	  const char *this_name;
	  if (u < l) break;
	  pos = (l + u) / 2;
	  this_name = names[pos * 2];
	  comp = strcmp(this_name, name);
	  if (comp == 0)
	    {
	      *already_loaded = sc->autoloaded_already[lib][pos];
	      if (loading) sc->autoloaded_already[lib][pos] = true;
	      return(names[pos * 2 + 1]);   /* file name given func name */
	    }
	  if (comp < 0)
	    l = pos + 1;
	  else u = pos - 1;
	}}
  return(NULL);
}

s7_pointer s7_autoload(s7_scheme *sc, s7_pointer symbol, s7_pointer file_or_function)
{
  /* add '(symbol . file) to s7's autoload table */
  if (is_null(sc->autoload_table))
    sc->autoload_table = s7_make_hash_table(sc, 32); /* add_hash_table here, perhaps sc->hash_tables->loc-- */
  if (sc->safety >= more_safety_warnings)
    {
      s7_pointer p = s7_hash_table_ref(sc, sc->autoload_table, symbol);
      if ((p != missing_key_value(sc)) && (p != file_or_function))
	s7_warn(sc, 256, "'%s autoload value changed\n", symbol_name(symbol));
    }
  s7_hash_table_set(sc, sc->autoload_table, symbol, file_or_function);
  return(file_or_function);
}

bool s7i_is_closure(s7_pointer p) { return is_closure(p); }
bool s7i_is_closure_star(s7_pointer p) { return is_closure_star(p); }
s7_pointer s7i_missing_key_value(s7_scheme *sc) { return missing_key_value(sc); }
const char *s7i_find_autoload_name(s7_scheme *sc, s7_pointer symbol, bool *already_loaded, bool loading)
{
  return find_autoload_name(sc, symbol, already_loaded, loading);
}

/* -------- *cload-directory* -------- */
s7_pointer g_cload_directory_set(s7_scheme *sc, s7_pointer args)
{
  /* this sets the directory for cload.scm's output */
  const s7_pointer cl_dir = cadr(args);
  if (!is_string(cl_dir))
    error_nr(sc, sc->wrong_type_arg_symbol, set_elist_2(sc, wrap_string(sc, "can't set *cload-directory* to ~S", 33), cadr(args)));
  s7_symbol_set_value(sc, sc->cload_directory_symbol, cl_dir);
  if (string_length(cl_dir) > 0) /* was strlen(string_value)? */
    s7_add_to_load_path(sc, (const char *)(string_value(cl_dir)));
  /* should this remove the previous *cload-directory* name first? or not affect *load-path* at all? */
  return(cl_dir);
}

s7_pointer g_autoload(s7_scheme *sc, s7_pointer args)
{
  s7_pointer sym = car(args), value;
  if (is_string(sym))
    {
      if (string_length(sym) == 0)                   /* (autoload "" ...) */
	wrong_type_error_nr(sc, sc->autoload_symbol, 1, sym, wrap_string(sc, "a symbol-name or a symbol", 25));
      sym = make_symbol(sc, string_value(sym), string_length(sym));
    }
  if (!is_symbol(sym))
    {
      if_method_exists_return_value(sc, sym, sc->autoload_symbol, args);
      wrong_type_error_nr(sc, sc->autoload_symbol, 1, sym, wrap_string(sc, "a string (symbol-name) or a symbol", 34));
    }
  if (is_keyword(sym))
    wrong_type_error_nr(sc, sc->autoload_symbol, 1, sym, wrap_string(sc, "a normal symbol (a keyword is never unbound)", 44));

  value = cadr(args);
  if (is_string(value))
    return(s7_autoload(sc, sym, s7_set_immutable(sc, make_string_with_length(sc, string_value(value), string_length(value))))); /* s7_set_immutable to pass arg through */
  if (((is_closure(value)) || (is_closure_star(value))) &&
      (s7_is_aritable(sc, value, 1)))
    return(s7_autoload(sc, sym, value));

  if_method_exists_return_value(sc, value, sc->autoload_symbol, args);
  wrong_type_error_nr(sc, sc->autoload_symbol, 2, value, wrap_string(sc, "a string (file-name) or a thunk", 31));
#ifdef __TINYC__
  return(NULL); /* make tcc happy */
#endif
}

/* -------------------------------- *autoload* -------------------------------- */
s7_pointer g_autoloader(s7_scheme *sc, s7_pointer args) /* the *autoload* function */
{
  const s7_pointer sym = car(args);
  if (!is_symbol(sym))
    {
      if_method_exists_return_value(sc, sym, sc->autoloader_symbol, set_plist_1(sc, sym));
      wrong_type_error_nr(sc, wrap_string(sc, "*autoload*", 10), 1, sym, sc->type_names[T_SYMBOL]);
    }
  if (sc->autoload_names)
    {
      bool loaded = false;
      const char *file = find_autoload_name(sc, sym, &loaded, false);
      if (file)
	return(s7_make_string(sc, file));
    }
  if (is_hash_table(sc->autoload_table))
    {
      s7_pointer val = s7_hash_table_ref(sc, sc->autoload_table, sym);
      if (val != missing_key_value(sc)) return(val);
    }
  return(sc->F);
}

/* ---------------- require ---------------- */
bool is_a_feature(const s7_pointer sym, s7_pointer lst) /* used only with *features* which (sigh) can be circular: (set-cdr! *features* *features*) */
{
  s7_pointer p = lst, slow = lst;
  while (true)
    {
      if (!is_pair(p)) return(false);
      if (sym == car(p)) return(true);
      p = cdr(p);
      if (!is_pair(p)) return(false);
      if (sym == car(p)) return(true);
      p = cdr(p);
      slow = cdr(slow);
      if (p == slow) return(false);
    }
  return(false);
}

s7_pointer g_require(s7_scheme *sc, s7_pointer args)
{
  #define H_require "(require symbol . symbols) loads each file associated with each symbol if it has not been loaded already.\
The symbols refer to the argument to \"provide\".  (require lint.scm)"
  /* #define Q_require s7_make_circular_signature(sc, 1, 2, sc->T, sc->is_symbol_symbol) */

  gc_protect_via_stack(sc, args);
  for (s7_pointer syms = args; is_pair(syms); syms = cdr(syms))
    {
      s7_pointer sym;
      if (is_symbol(car(syms)))
	sym = car(syms);
      else
	if ((is_proper_quote(sc, car(syms))) &&
	    (is_symbol(cadar(syms))))
	  sym = cadar(syms);
	else
	  {
	    unstack_gc_protect(sc);
	    error_nr(sc, sc->wrong_type_arg_symbol,
		     set_elist_2(sc, wrap_string(sc, "require: ~S is not a symbol", 27), car(syms)));
	  }
      if (!is_a_feature(sym, s7_symbol_value(sc, sc->features_symbol)))  /* if on *features* it's already loaded */
	{
	 if (sc->is_autoloading)
	   {
	     const s7_pointer func = g_autoloader(sc, set_plist_1(sc, sym));
	     if (is_false(sc, func))
	       {
		 unstack_gc_protect(sc);
		 error_nr(sc, sc->autoload_error_symbol,
			  set_elist_2(sc, wrap_string(sc, "require: no autoload info for ~S", 32), sym));
	       }
	     if (hook_has_functions(sc->autoload_hook))
	       s7_apply_function(sc, sc->autoload_hook, set_plist_2(sc, sym, func));
	     if (is_string(func))
	       s7_load_with_environment(sc, string_value(func), sc->curlet);
	     else
	       if (is_closure(func))   /* func should be a function of one argument, the current (calling) environment */
		 s7_call(sc, func, set_ulist_1(sc, sc->curlet, sc->nil));
	   }
	 else s7_warn(sc, 256, "require: can't load %s because (*s7* 'autoloading?) is #f\n", symbol_name(sym));
	}}
  if (stack_top_op(sc) == OP_GC_PROTECT) unstack_gc_protect(sc); /* op_error_quit if load failed in scheme in Snd */
  return(sc->T);
}


/* ---------------- provided? ---------------- */
s7_pointer g_is_provided(s7_scheme *sc, s7_pointer args)
{
  #define H_is_provided "(provided? symbol) returns #t if symbol is a member of the *features* list"
  #define Q_is_provided s7_make_signature(sc, 2, sc->is_boolean_symbol, sc->is_symbol_symbol)

  const s7_pointer sym = car(args);
  s7_pointer topf, let;
  if (!is_symbol(sym))
    return(method_or_bust_p(sc, sym, sc->is_provided_symbol, sc->type_names[T_SYMBOL]));

  /* here the *features* list is spread out (or can be anyway) along the curlet chain,
   *   so we need to travel back all the way to the top level checking each *features* list in turn.
   *   Since *features* grows via cons (newest first), we can stop the scan if we hit the shared
   *   top-level at least.
   */
  topf = global_value(sc->features_symbol);
  if (is_a_feature(sym, topf))
    return(sc->T);

  if (is_global(sc->features_symbol))
    return(sc->F);
  for (let = sc->curlet; let_id(let) > symbol_id(sc->features_symbol); let = let_outlet(let));
  for (; let; let = let_outlet(let))
    for (s7_pointer slot = let_slots(let); is_not_slot_end(slot); slot = next_slot(slot))
      if ((slot_symbol(slot) == sc->features_symbol) &&
	  (slot_value(slot) != topf) &&
	  (is_a_feature(sym, slot_value(slot))))
	return(sc->T);
  return(sc->F);
}

bool s7_is_provided(s7_scheme *sc, const char *feature)
{
  return(is_a_feature(s7i_ld_make_symbol_with_strlen(sc, feature), s7_symbol_value(sc, sc->features_symbol))); /* this goes from local outward */
}

bool is_provided_b_7p(s7_scheme *sc, s7_pointer sym)
{
  if (!is_symbol(sym))
    return(method_or_bust_p(sc, sym, sc->is_provided_symbol, sc->type_names[T_SYMBOL]) != sc->F);
  return(is_a_feature(sym, s7_symbol_value(sc, sc->features_symbol)));
}


/* ---------------- provide ---------------- */
s7_pointer c_provide(s7_scheme *sc, s7_pointer sym)
{
  /* this has to be relative to the curlet: (load file let)
   *   the things loaded are only present in let, and go away with it, so should not be in the global *features* list
   */
  s7_pointer features;
  if (!is_symbol(sym))
    return(method_or_bust_p(sc, sym, sc->provide_symbol, sc->type_names[T_SYMBOL]));
  if ((sc->curlet == sc->rootlet) || (sc->curlet == sc->shadow_rootlet)) /* sc->curlet can also be (for example) the repl top-level */
    features = global_slot(sc->features_symbol);
  else features = symbol_to_local_slot(sc, sc->features_symbol, sc->curlet); /* if sc->curlet is nil, this returns the global slot, else local slot */
  if ((is_slot(features)) && (is_immutable_slot(features)))
    s7_warn(sc, 256, "provide: *features* is immutable!\n");
  else
    {
      const s7_pointer lst = slot_value(s7_t_slot(sc, sc->features_symbol)); /* in either case, we want the current *features* list */
      if (features == sc->undefined)
	{
	  /* (setter symbol) follows local lets, so we need to make sure this one is set */
	  s7_pointer slot = add_slot_checked_with_id(sc, sc->curlet, sc->features_symbol, cons(sc, sym, lst));
	  slot_set_setter(slot, sc->features_setter);
	  slot_set_has_setter(slot);
	}
      else
	if ((!is_a_feature(sym, lst)) && (!is_a_feature(sym, slot_value(features))))
	  slot_set_value(features, cons(sc, sym, slot_value(features)));
    }
  return(sym);
}

s7_pointer g_provide(s7_scheme *sc, s7_pointer args)
{
  #define H_provide "(provide symbol) adds symbol to the *features* list"
  #define Q_provide s7_make_signature(sc, 2, sc->is_symbol_symbol, sc->is_symbol_symbol)

  if ((is_immutable(sc->curlet)) &&
      (sc->curlet != sc->nil))
    immutable_object_error_nr(sc, set_elist_2(sc, wrap_string(sc, "can't provide '~S (current environment is immutable)", 52), car(args)));
  return(c_provide(sc, car(args)));
}

void s7_provide(s7_scheme *sc, const char *feature) {c_provide(sc, s7i_ld_make_symbol_with_strlen(sc, feature));}


/* -------------------------------- eval-string -------------------------------- */
s7_pointer s7_eval_c_string_with_environment(s7_scheme *sc, const char *str, s7_pointer let)
{
  s7_pointer code, port, result;
  TRACK(sc);
  push_stack_direct(sc, OP_GC_PROTECT); /* not gc protection here, but restoration of original context */
  port = s7_open_input_string(sc, str);
  code = s7_read(sc, port);
  s7_close_input_port(sc, port);
  result = s7_eval(sc, T_Ext(code), let);
  if (((opcode_t)(sc->stack_end[-1])) == OP_GC_PROTECT) unstack_gc_protect(sc); /* pop_stack(sc); */
  return(result);
}

s7_pointer s7_eval_c_string(s7_scheme *sc, const char *str) {return(s7_eval_c_string_with_environment(sc, str, sc->nil));}

s7_pointer g_eval_string(s7_scheme *sc, s7_pointer args)
{
  #define H_eval_string "(eval-string str (let (curlet))) returns the result of evaluating the string str as Scheme code"
  #define Q_eval_string s7_make_signature(sc, 3, sc->values_symbol, sc->is_string_symbol, has_let_signature(sc))

  const s7_pointer str = car(args);
  if (!is_string(str))
    return(method_or_bust(sc, str, sc->eval_string_symbol, args, sc->type_names[T_STRING], 1));
  if (string_length(str) == 0)
    return(sc->F);  /* (eval-string "") -> #f */
  if (is_pair(cdr(args)))
    {
      s7_pointer let = cadr(args);
      if (!is_let(let))
	{
	  s7_pointer new_let = find_let(sc, let);
	  if (!is_let(new_let))
	    find_let_error_nr(sc, sc->eval_string_symbol, let, new_let, 2, args);
	  let = new_let;
	}
      set_curlet(sc, let);
    }
  begin_temp(sc->temp6, sc->args); /* see t101-17.scm */
  push_stack(sc, OP_EVAL_STRING, args, sc->code);
  {
    s7_pointer port = s7i_ld_open_and_protect_input_string(sc, str);
    push_input_port(sc, port);
  }
  push_stack_op_let(sc, OP_READ_INTERNAL);
  end_temp(sc->temp6);
  return(sc->F);  /* I think this means that sc->value defaults to #f in op_eval_string below, so (eval-string "") mimics (eval) -> #f */
}

s7_pointer op_eval_string(s7_scheme *sc)
{
  while (s7_peek_char(sc, current_input_port(sc)) != eof_object) /* (eval-string "(+ 1 2) this is a mistake") */
    {
      int32_t tk = s7i_token(sc);      /* (eval-string "(+ 1 2) ; a comment (not a mistake)") */
      if (tk != token_eof)
	{
	  s7_pointer trail_data;
	  s7_int trail_len = port_data_size(current_input_port(sc)) - port_position(current_input_port(sc)) + 1;
	  if (trail_len > 32) trail_len = 32;
	  trail_data = wrap_string(sc, (const char *)(port_data(current_input_port(sc)) + port_position(current_input_port(sc)) - 1), trail_len);
	  s7_close_input_port(sc, current_input_port(sc));
	  pop_input_port(sc);
	  error_nr(sc, sc->read_error_symbol, set_elist_2(sc, wrap_string(sc, "eval-string trailing junk: ~S", 29), trail_data));
	}}
  s7_close_input_port(sc, current_input_port(sc));
  pop_input_port(sc);
  sc->code = sc->value;
  set_current_code(sc, sc->code);
  return(NULL);
}


