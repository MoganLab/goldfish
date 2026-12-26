/* s7_reader.c - reader functions and op_read_* state machine

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "s7_internal.h"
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
#include "s7_reader.h"
#define display_truncated(Obj) string_value(object_to_string_truncated(sc, Obj))
void s7i_rd_push_stack(s7_scheme *sc, opcode_t op);
s7_pointer object_to_string_truncated(s7_scheme *sc, s7_pointer obj);
s7_pointer g_quasiquote_1(s7_scheme *sc, s7_pointer form, bool check_cycles);
void pair_set_current_input_location(s7_scheme *sc, s7_pointer p);
no_return void missing_close_paren_error_nr(s7_scheme *sc);
s7_pointer make_empty_string(s7_scheme *sc, s7_int len, char fill);
no_return void string_read_error_nr(s7_scheme *sc, const char *errmsg);
void resize_strbuf(s7_scheme *sc, s7_int needed_size);
no_return void read_error_nr(s7_scheme *sc, const char *errmsg);
void backchar(char c, s7_pointer port);
int32_t inchar(s7_pointer port);
#include "s7_optimizer_internal.h"

void back_up_stack(s7_scheme *sc)
{
  opcode_t top_op = stack_top_op(sc);
  if (top_op == OP_READ_DOT)
    {
      pop_stack(sc);
      top_op = stack_top_op(sc);
    }
  if ((top_op == OP_READ_VECTOR) || (top_op == OP_READ_BYTE_VECTOR) || (top_op == OP_READ_INT_VECTOR) ||
      (top_op == OP_READ_FLOAT_VECTOR) || (top_op == OP_READ_COMPLEX_VECTOR))
   {
      pop_stack(sc);
      top_op = stack_top_op(sc);
    }
  if (top_op == OP_READ_QUOTE)
    pop_stack(sc);
}

token_t read_block_comment(s7_scheme *sc, s7_pointer port)
{
  /* block comments in #| ... |#
   *   since we ignore everything until the |#, internal semicolon comments are ignored, meaning that ;|# is as effective as |#
   */
  if (is_file_port(port))
    {
      char last_char = ' ';
      while (true)
	{
	  int32_t c = fgetc(port_file(port));
	  if (c == EOF)
	    error_nr(sc, sc->read_error_symbol, set_elist_1(sc, wrap_string(sc, "unexpected end of input while reading #|", 40)));
	  if ((c == '#') &&
	      (last_char == '|'))
	    break;
	  last_char = c;
	  if (c == '\n')
	    port_line_number(port)++;
	}
      return(token(sc));
    }
  {
    const char *orig_str = (const char *)(port_data(port) + port_position(port));
    const char *pend = (const char *)(port_data(port) + port_data_size(port));
    const char *str = orig_str;
    const char *p;
    while (true)
      {
	p = strchr(str, (int)'|');
	if ((!p) || (p >= pend))
	  {
	    port_position(port) = port_data_size(port);
	    error_nr(sc, sc->read_error_symbol, set_elist_1(sc, wrap_string(sc, "unexpected end of input while reading #|", 40)));
	  }
	if (p[1] == '#')
	  break;
	str = (const char *)(p + 1);
      }
    port_position(port) += (p - orig_str + 2);
    /* now count newlines inside the comment */
    str = (const char *)orig_str;
    pend = p;
    while (true)
      {
	p = strchr(str, (int)'\n');
	if ((p) && (p < pend))
	  {
	    port_line_number(port)++;
	    str = (const char *)(p + 1);
	  }
	else break;
      }}
  return(token(sc));
}

token_t read_excl_comment(s7_scheme *sc, s7_pointer port)
{
  /* block comments in #! ... !#
   * this is needed when an input file is treated as a script:
       #!/home/bil/cl/snd
       !#
       (format #t "a test~%")
       (exit)
  */
  /* make it possible to override #! handling */
  for (s7_pointer reader = slot_value(sc->sharp_readers); is_pair(reader); reader = cdr(reader))
    if (s7_character(caar(reader)) == '!')
      {
	sc->strbuf[0] = (unsigned char)'!';
	return(token_sharp_const); /* next stage notices any errors */
      }
  /* not #! as block comment (for Guile I guess) */
  {
    int32_t c;
    char last_char = ' ';
    while ((c = inchar(port)) != EOF)
      {
	if ((c == '#') && (last_char == '!')) break;
	last_char = c;
      }
    if (c == EOF)
      error_nr(sc, sc->read_error_symbol,
	       set_elist_1(sc, wrap_string(sc, "unexpected end of input while reading #!", 40)));
  }
  return(token(sc));
}

token_t read_sharp(s7_scheme *sc, s7_pointer port)
{
  const int32_t c = inchar(port); /* inchar can return EOF, so it can't be used directly as an index into the digits array */
  switch (c)
    {
    case EOF:
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, wrap_string(sc, "unexpected '#' at end of input", 30)));
      break;

    case '(':                      /* #(...) */
      sc->read_dims = int_one;             /* for read_expression! */
      return(token_vector);

    case 'i':                      /* #i(...) or #i<number> */
      if (sc->bignum_enabled)
	{
	  if (s7_peek_char(sc, port) == chars[(int32_t)('(')])
	    {
	      inchar(port);
	      sc->read_dims = int_one;
	      return(token_int_vector);
	    }
	  break;
	}
      /* 非 bignum 模式：#i<number> 走 token_sharp_const 路径交由
       * make_sharp_constant 解析。此处不 backchar，使后续 string_read_sharp/
       * file_read_sharp 读取的名称去掉前导 '#'（即 "i1"），与 #x/#o/#b/#d 等路径一致。
       * 旧版 backchar('i') 会让名称变成 "#i1"，make_sharp_constant 因 name[0]='#'
       * 无法匹配 case 'i' 而读成 undefined（写出为 "##i1"）。 */
      sc->strbuf[0] = (unsigned char)c;
      return(token_sharp_const);

    case 'r':                      /* #r(...) */
      if (read_sharp(sc, port) == token_vector)
	return(token_float_vector);
      backchar('r', port);
      break;

    case 'c':                      /* #c(...) */
      if (read_sharp(sc, port) == token_vector)
	return(token_complex_vector);
      backchar('c', port);
      break;

    case 'u':                      /* #u(...) or #u8(...) */
      if (s7_peek_char(sc, port) == chars[(int32_t)('8')]) /* backwards compatibility: #u8(...) == #u(...) */
	{
	  const int32_t bc = inchar(port);
	  if (s7_peek_char(sc, port) == chars[(int32_t)('(')])
	    {
	      inchar(port);
	      sc->read_dims = int_one;    /* for read_expression! */
	      return(token_byte_vector);
	    }
	  backchar(bc, port);
	}
      if (read_sharp(sc, port) == token_vector)
	return(token_byte_vector);
      backchar('u', port);
      break;

    case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
      {
	/* here we can get an overflow: #1231231231231232131D() */
	s7_int dims = digits[c];
	int32_t d = 0, loc = 0;
	sc->strbuf[loc++] = (unsigned char)c;
	while (true)
	  {
	    s7_int dig;
	    d = inchar(port);
	    if (d == EOF)
	      error_nr(sc, sc->read_error_symbol,
		       set_elist_1(sc, wrap_string(sc, "unexpected end of input while reading #n...", 43)));
	    dig = digits[d];
	    if (dig >= 10) break;
	    dims = dig + (dims * 10);
	    if (dims <= 0)
	      {
		sc->strbuf[loc++] = (unsigned char)d;
		error_nr(sc, sc->read_error_symbol,
			 set_elist_3(sc, wrap_string(sc, "reading #~A...: ~D must be a positive integer", 45),
				     wrap_string(sc, sc->strbuf, loc),
				     wrap_integer(sc, dims)));
	      }
	    if (dims > sc->max_vector_dimensions)
	      {
		sc->strbuf[loc++] = (unsigned char)d;
		sc->strbuf[loc + 1] = '\0';
		error_nr(sc, sc->read_error_symbol,
			 set_elist_4(sc, wrap_string(sc, "reading #~A...: ~D is too large, (*s7* 'max-vector-dimensions): ~D", 66),
				     wrap_string(sc, sc->strbuf, loc),
				     wrap_integer(sc, dims), wrap_integer(sc, sc->max_vector_dimensions)));
	      }
	    sc->strbuf[loc++] = (unsigned char)d;
	  }
	sc->strbuf[loc++] = d;
	if ((d == 'd') || (d == 'i') || (d == 'r') || (d == 'u') || (d == 'c'))
	  {
	    const int32_t chr = inchar(port);
	    if (chr == EOF)
	      error_nr(sc, sc->read_error_symbol,
		       set_elist_1(sc, wrap_string(sc, "unexpected end of input while reading #n()", 42)));
	    sc->strbuf[loc++] = (unsigned char)chr;
	    if (chr == '(')
	      {
		sc->read_dims = make_integer(sc, dims);                /* for read_expression! */
		if (d == 'd') return(token_vector);
		if (d == 'r') return(token_float_vector);
		if (d == 'c') return(token_complex_vector);
		return((d == 'u') ? token_byte_vector : token_int_vector);
	      }}
	/* try to back out */
	for (d = loc - 1; d > 0; d--)
	  backchar(sc->strbuf[d], port);
      }
      break;

#if !DISABLE_DEPRECATED
    case ':':  /* turn #: into : -- this is for compatibility with Guile, sigh. I just noticed that Rick is using this --
		* I'll just leave it alone, but that means : readers need to handle this case specially.
		*/
      sc->strbuf[0] = ':';
      return(token_atom);
#endif

    case '!':  /*  I don't think #! is special anymore -- maybe remove this code? */
      return(read_excl_comment(sc, port));

    case '|':
      return(read_block_comment(sc, port));
    }
  sc->strbuf[0] = (unsigned char)c;
  return(token_sharp_const); /* next stage notices any errors */
}

token_t read_comma(s7_scheme *sc, s7_pointer port)
{
  /* here we probably should check for symbol names that start with "@":
         (define-macro (hi @foo) `(+ ,@foo 1)): (hi 2) -> ;foo: unbound variable
     but (define-macro (hi .foo) `(+ ,.foo 1)): (hi 2) -> 3
     and ambiguous: (define-macro (hi @foo . foo) `(list ,@foo))
     what about , @foo -- is the space significant?  We accept ,@ foo. (Currently , @ says unbound variable @foo).
  */
  const int32_t c = inchar(port);
  if (c == '@')
    return(token_at_mark);
  if (c == EOF)
    {
      sc->strbuf[0] = ',';  /* was '@' which doesn't make any sense */
      return(token_comma);  /* was token_atom, which also doesn't seem sensible */
    }
  backchar(c, port);
  return(token_comma);
}

token_t read_dot(s7_scheme *sc, s7_pointer port)
{
  const int32_t c = inchar(port);
  if (c != EOF)
    {
      backchar(c, port);
      if ((!char_ok_in_a_name[c]) && (c != 0))
	return(token_dot);
    }
  else
    {
      sc->strbuf[0] = '.';
      return(token_dot);
    }
  sc->strbuf[0] = '.';
  return(token_atom);  /* i.e. something that can start with a dot like a number */
}

token_t token(s7_scheme *sc) /* inline here is slower */
{
  const int32_t c = port_read_white_space(current_input_port(sc))(sc, current_input_port(sc));
  switch (c)
    {
    case '(':  return(token_left_paren);
    case ')':  return(token_right_paren);
    case '.':  return(read_dot(sc, current_input_port(sc)));
    case '\'': return(token_quote);
    case ';':  return(port_read_semicolon(current_input_port(sc))(sc, current_input_port(sc)));
    case '"':  return(token_double_quote);
    case '`':  return(token_back_quote);
    case ',':  return(read_comma(sc, current_input_port(sc)));
    case '#':  return(read_sharp(sc, current_input_port(sc)));
    case '\0':
    case EOF:  return(token_eof);
    default:
      sc->strbuf[0] = (unsigned char)c; /* every token_atom return goes to port_read_name, so we save a backchar/inchar shuffle by starting the read here */
      return(token_atom);
    }
}

int32_t read_x_char(s7_scheme *sc, int32_t i, s7_pointer port)
{
  /* R7RS 6.7 / 7.1.1: "\x<hex scalar value>;" names the character whose Unicode
   *   scalar value is the given hex number (variable length, 0..#x10FFFF, no
   *   surrogates #xD800..#xDFFF).  The semicolon is the terminator.
   * Goldfish strings are byte sequences: we encode the scalar value as UTF-8
   *   (see AGENTS.md 2.5), consistent with the char literal "#\x<hex>" path.
   * As a lenient extension we also accept the run of hex digits without the
   *   trailing semicolon when it is bounded by the closing quote ("\xNN"),
   *   matching prior behavior; a non-hex char before ';' is a read error.
   */
  int32_t c_ctr = 0;
  uint32_t cp = 0;
  while (true)
    {
      int32_t c = inchar(port);
      if (c == '"')                  /* end of string before ';' (lenient) */
	{
	  if (c_ctr == 0)            /* "\x" */
	    read_error_nr(sc, "unknown backslash usage -- perhaps you meant two backslashes?");
	  backchar(c, port);          /* let the caller see the closing quote */
	  break;
	}
      if (c == ';')                 /* R7RS terminator */
	{
	  if (c_ctr == 0)            /* "\x;" */
	    read_error_nr(sc, "unknown backslash usage -- perhaps you meant two backslashes?");
	  break;
	}
      if (c == EOF)                 /* "\x<eof> */
	{
	  read_error_nr(sc, "#<eof> in midst of hex-char");
	  return(i);
	}
      int32_t d = digits[c];
      if (d >= 16)                   /* non-hex before ';': syntax error */
	read_error_nr(sc, "bad hex digit in \\x escape");
      if (c_ctr >= 8)                /* at most 8 hex digits per R7RS */
	read_error_nr(sc, "hex scalar value too long in \\x escape");
      cp = (cp << 4) | (uint32_t)d;
      c_ctr++;
    }

  if (cp > 0x10FFFF)
    read_error_nr(sc, "hex scalar value out of range in \\x escape");
  if (cp >= 0xD800 && cp <= 0xDFFF)
    read_error_nr(sc, "surrogate code point in \\x escape");

  /* encode cp as UTF-8 into strbuf */
  if (cp < 0x80)
    {
      if (i >= sc->strbuf_size) resize_strbuf(sc, i);
      sc->strbuf[i++] = (unsigned char)cp;
    }
  else if (cp < 0x800)
    {
      if (i + 2 >= sc->strbuf_size) resize_strbuf(sc, i + 2);
      sc->strbuf[i++] = (unsigned char)(0xC0 | (cp >> 6));
      sc->strbuf[i++] = (unsigned char)(0x80 | (cp & 0x3F));
    }
  else if (cp < 0x10000)
    {
      if (i + 3 >= sc->strbuf_size) resize_strbuf(sc, i + 3);
      sc->strbuf[i++] = (unsigned char)(0xE0 | (cp >> 12));
      sc->strbuf[i++] = (unsigned char)(0x80 | ((cp >> 6) & 0x3F));
      sc->strbuf[i++] = (unsigned char)(0x80 | (cp & 0x3F));
    }
  else
    {
      if (i + 4 >= sc->strbuf_size) resize_strbuf(sc, i + 4);
      sc->strbuf[i++] = (unsigned char)(0xF0 | (cp >> 18));
      sc->strbuf[i++] = (unsigned char)(0x80 | ((cp >> 12) & 0x3F));
      sc->strbuf[i++] = (unsigned char)(0x80 | ((cp >> 6) & 0x3F));
      sc->strbuf[i++] = (unsigned char)(0x80 | (cp & 0x3F));
    }
  return(i);
}

s7_pointer unknown_string_constant(s7_scheme *sc, int32_t c)
{
  /* check *read-error-hook* */
  if (hook_has_functions(sc->read_error_hook))
    {
      s7_pointer result = s7_call(sc, sc->read_error_hook, set_plist_2(sc, sc->F, chars[(uint8_t)c]));
      if (is_character(result))
	return(result);
    }
  return(sc->T);
}

s7_pointer read_string_constant(s7_scheme *sc, s7_pointer port)
{
  /* sc->F => error, no check needed here for bad input port and so on */
  s7_int i = 0; /* sc->strbuf index */
  if (is_string_port(port))
    {
      /* try the most common case first */
      char *s, *end, *start = (char *)(port_data(port) + port_position(port)); /* not const: C++: strpbrk(start, "\"\n\\") first arg is char* */
      if (*start == '"')
	{
	  port_position(port)++;
	  return(s7i_nil_string());
	}
      end = (char *)(port_data(port) + port_data_size(port));
      s = strpbrk(start, "\"\n\\");
      if ((!s) || (s >= end))                     /* can this read a huge string constant from a file? */
	{
	  if (start == end)
	    sc->strbuf[0] = '\0';
	  else memcpy((void *)(sc->strbuf), (void *)start, (end - start > 8) ? 8 : (end - start));
	  sc->strbuf[8] = '\0';
	  return(sc->F);
	}
      if (*s == '"')
	{
	  s7_int len = s - start;
	  port_position(port) += (len + 1);
	  return(make_string_with_length(sc, start, len));
	}
      for (; s < end; s++)
	{
	  if (*s == '"')                         /* switch here no faster */
	    {
	      s7_int len = s - start;
	      port_position(port) += (len + 1);
	      return(make_string_with_length(sc, start, len));
	    }
	  if (*s == '\\')
	    {
	      /* all kinds of special cases here (resultant string is not the current string), so drop to loop below (setting "i") */
	      const s7_int len = (s7_int)(s - start);
	      if (len > 0)
		{
		  if (len >= sc->strbuf_size)
		    resize_strbuf(sc, len);
		  memcpy((void *)(sc->strbuf), (void *)(port_data(port) + port_position(port)), len);
		  port_position(port) += len;
		}
	      i = len;
	      break;
	    }
	  else
	    if (*s == '\n')
	      port_line_number(port)++;
	}}
  while (true)
    {
      /* splitting this check out and duplicating the loop was slower?!? */
      int32_t c = port_read_character(port)(sc, port);
      switch (c)
	{
	case '\n':
	  port_line_number(port)++;
	  sc->strbuf[i++] = (unsigned char)c;
	  break;

	case EOF:
	  sc->strbuf[(i > 8) ? 8 : i] = '\0';
	  return(sc->F);

	case '"':
	  return(make_string_with_length(sc, sc->strbuf, i));

	case '\\':
	  c = inchar(port);
	  switch (c)
	    {
	    case EOF:
	      sc->strbuf[(i > 8) ? 8 : i] = '\0';
	      return(sc->F);

	    case '\\': case '"': case '|':
	      sc->strbuf[i++] = (unsigned char)c;
              break;

	    case 'n': sc->strbuf[i++] = '\n'; break;
	    case 't': sc->strbuf[i++] = '\t'; break;
	    case 'r': sc->strbuf[i++] = '\r'; break;
	    case '/': sc->strbuf[i++] = '/';  break;
	    case 'a': sc->strbuf[i++] = (unsigned char)7;    break;  /* R7RS 7.1.1: \a -> alarm (U+0007) */
	    case 'b': sc->strbuf[i++] = (unsigned char)8;    break;
	    case 'f': sc->strbuf[i++] = (unsigned char)12;   break;

	    case 'x':
	      i = read_x_char(sc, i, port);
              break;

            default:	      /* if (!is_white_space(c)) */ /* changed 8-Apr-12 */
	      if ((c != '\n') && (c != '\r')) /* i.e. line continuation via #\\ at end of line */
		{
		  s7_pointer result = unknown_string_constant(sc, c);
		  if (!is_character(result)) return(result);
		  sc->strbuf[i++] = character(result);
		}
	      /* #f here would give confusing error message "end of input", so return #t=bad backslash.
	       *     this is not optimal. It's easy to forget that backslash needs to be backslashed.
	       * the white_space business half-implements Scheme's \<newline>...<eol>... or \<space>...<eol>...
	       *   feature -- the characters after \ are flushed if they're all white space and include a newline.
	       *   (string->number "1\   2") is 12??  Too bizarre.
	       */
	    }
	  break;

	default:
	  sc->strbuf[i++] = (unsigned char)c;
	  break;
	}
      if (i >= sc->strbuf_size)
	resize_strbuf(sc, i);
    }
}

void read_double_quote(s7_scheme *sc)
{
  sc->value = read_string_constant(sc, current_input_port(sc));
  if (sc->value == sc->F)                                /* can happen if input code ends in the middle of a string */
    string_read_error_nr(sc, "end of input encountered while in a string");
  if (sc->value == sc->T)
    read_error_nr(sc, "unknown backslash usage -- perhaps you meant two backslashes?");
  if (sc->safety > immutable_vector_safety) set_immutable_string(sc->value);
}

/* inline */ bool read_sharp_const(s7_scheme *sc) /* tread but inline makes no difference? (it's currently inlined anyway) */
{
  sc->value = port_read_sharp(current_input_port(sc))(sc, current_input_port(sc));
  if (sc->value == sc->no_value)
    {
      /* (set! *#readers* (cons (cons #\; (lambda (s) (read) (values))) *#readers*))
       * (+ 1 #;(* 2 3) 4)
       * so we need to get the next token, act on it without any assumptions about read list
       */
      sc->tok = token(sc);
      return(true);
    }
  return(false);
}

no_return void read_expression_read_error_nr(s7_scheme *sc)
{
  const s7_pointer port = current_input_port(sc);
  pop_stack(sc);
  if ((is_input_port(port)) &&
      (!port_is_closed(port)) &&
      (port_data(port)) &&
      (port_position(port) > 0))
    {
      const s7_pointer str = make_empty_string(sc, 128, '\0');
      const char *msg = string_value(str);
      const s7_int pos = port_position(port);
      s7_int start = pos - 40;
      if (start < 0) start = 0;
      memcpy((void *)msg, (const void *)"at \"...", 7);
      memcpy((void *)(msg + 7), (void *)(port_data(port) + start), pos - start);
      memcpy((void *)(msg + 7 + pos - start), (const void *)"...", 3);
      string_length(str) = 7 + pos - start + 3;
      error_nr(sc, sc->read_error_symbol, set_elist_1(sc, str));
    }
  read_error_nr(sc, "stray comma before ')'?");         /* '("a" "b",) */
}

s7_pointer read_expression(s7_scheme *sc)
{
  while (true)
    {
      switch (sc->tok)
	{
	case token_eof:
	  return(eof_object);

	case token_byte_vector:
	  push_stack_no_let_no_code(sc, OP_READ_BYTE_VECTOR, sc->read_dims); /* sc->read_dims here and below = vector dimensions (from read_sharp) -> sc->args */
	  sc->tok = token_left_paren;
	  break;

	case token_int_vector:
	  push_stack_no_let_no_code(sc, OP_READ_INT_VECTOR, sc->read_dims);
	  sc->tok = token_left_paren;
	  break;

	case token_float_vector:
	  push_stack_no_let_no_code(sc, OP_READ_FLOAT_VECTOR, sc->read_dims);
	  sc->tok = token_left_paren;
	  break;

	case token_complex_vector:
	  push_stack_no_let_no_code(sc, OP_READ_COMPLEX_VECTOR, sc->read_dims);
	  sc->tok = token_left_paren;
	  break;

	case token_vector:         /* already read #( -- token_vector is triggered by #( */
	  push_stack_no_let_no_code(sc, OP_READ_VECTOR, sc->read_dims);  /* sc->read_dims is the dimensions */
	  /* fall through */

	case token_left_paren:
	  sc->tok = token(sc);
	  if (sc->tok == token_right_paren)
	    return(sc->nil);
	  if (sc->tok == token_dot)
	    {
	      int32_t c;
	      back_up_stack(sc);
	      do {c = inchar(current_input_port(sc));} while ((c != ')') && (c != EOF));
	      read_error_nr(sc, "stray dot after '('?");         /* (car '( . )) */
	    }
	  if (sc->tok == token_eof)
	    missing_close_paren_error_nr(sc);
	  check_stack_size(sc);                                  /* s7test, tlimit */
	  push_stack_no_let_no_code(sc, OP_READ_LIST, sc->nil);  /* here we need to clear args, but code is ignored */
	  break;

	case token_quote:
	  check_stack_size(sc); /* no speed diff in tload.scm which looks like the worst case */
	  push_stack_no_let_no_code(sc, OP_READ_QUOTE, sc->nil);
	  sc->tok = token(sc);
	  break;

	case token_back_quote:
	  sc->tok = token(sc);
	  push_stack_no_let_no_code(sc, OP_READ_QUASIQUOTE, sc->nil);
	  break;

	case token_comma:
	  push_stack_no_let_no_code(sc, OP_READ_UNQUOTE, sc->nil);
	  sc->tok = token(sc);
	  if (sc->tok == token_right_paren)
	    read_expression_read_error_nr(sc);
	  if (sc->tok == token_eof)
	    {
	      pop_stack(sc);
	      read_error_nr(sc, "stray comma at the end of the input?");
	    }
	  break;

	case token_at_mark:
	  push_stack_no_let_no_code(sc, OP_READ_APPLY_VALUES, sc->nil);
	  sc->tok = token(sc);
	  break;

	case token_atom:
	  return(port_read_name(current_input_port(sc))(sc, current_input_port(sc)));
	  /* If reading list (from lparen), this will finally get us to op_read_list */

	case token_double_quote:
	  read_double_quote(sc);
	  return(sc->value);

	case token_sharp_const:
	  {
	    s7_pointer sharp_value = port_read_sharp(current_input_port(sc))(sc, current_input_port(sc));
	    if (sharp_value == sc->no_value)
	      {
		/* datum comment #;<datum>: the skipped datum was consumed by the
		 *   sharp reader; read the next expression in its place. */
		sc->tok = token(sc);
		continue;
	      }
	    return(sharp_value);
	  }

	case token_dot:                                        /* (catch #t (lambda () (+ 1 . . )) (lambda args 'hiho)) */
	  back_up_stack(sc);
	  {int32_t c; do {c = inchar(current_input_port(sc));} while ((c != ')') && (c != EOF));}
	  read_error_nr(sc, "stray dot in list?");             /* (+ 1 . . ) */

	case token_right_paren:                                /* (catch #t (lambda () '(1 2 . )) (lambda args 'hiho)) */
	  back_up_stack(sc);
	  read_error_nr(sc, "unexpected close paren");         /* (+ 1 2)) or (+ 1 . ) */
	}}
  /* we never get here */
  if (S7_DEBUGGING) fprintf(stderr, "%s[%d]: we should not be here\n", __func__, __LINE__);
  return(sc->nil);
}

void read_dot_and_expression(s7_scheme *sc)
{
  push_stack_no_let_no_code(sc, OP_READ_DOT, sc->args);
  sc->tok = token(sc);
  sc->value = read_expression(sc);
}

void read_tok_default(s7_scheme *sc)
{
  /* by far the main case here is token_left_paren, but it doesn't save anything to move it to this level */
  push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
  sc->value = read_expression(sc);
  /* check for op_read_list here and explicit pop_stack are slower */
}

int32_t read_atom(s7_scheme *sc, s7_pointer port)
{
  push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
  /* check_stack_size(sc); */
  sc->value = port_read_name(port)(sc, port);
  sc->args = list_1(sc, sc->value);
  pair_set_current_input_location(sc, sc->args);
  return(port_read_white_space(port)(sc, port));
}

/* inline */ int32_t read_start_list(s7_scheme *sc, s7_pointer port, int32_t c)
{
  sc->strbuf[0] = (unsigned char)c;
  push_stack_no_let_no_code(sc, OP_READ_LIST, sc->args);
  check_stack_size(sc); /* s7test */
  sc->value = port_read_name(port)(sc, port);
  sc->args = list_1(sc, sc->value);
  pair_set_current_input_location(sc, sc->args);
  return(port_read_white_space(port)(sc, port));
}

void op_read_internal(s7_scheme *sc)
{
  /* if we're loading a file, and in the file we evaluate (at top-level) something like:
   *      (set-current-input-port (open-input-file "tmp2.r5rs"))
   *      (close-input-port (current-input-port))
   *      ... (with no reset of input port to its original value)
   * the load process tries to read the loaded string, but the current-input-port is now closed,
   * and the original is inaccessible!  So we get a segfault in token.  We don't want to put
   * a port_is_closed check there because token only rarely is in this danger.  I think this
   * is the only place where we can be about to call token, and someone has screwed up our port.
   */
  if (port_is_closed(current_input_port(sc)))
    error_nr(sc, sc->read_error_symbol, /* not read_error here because it paws through the port string which doesn't exist here */
	     set_elist_1(sc, wrap_string(sc, (is_loader_port(current_input_port(sc))) ? "load input port is closed!" : "read input port is closed!", 26)));

  sc->tok = token(sc);
  switch (sc->tok)
    {
    case token_eof:         break;
    case token_right_paren: read_error_nr(sc, "unexpected close paren");
    case token_comma:       read_error_nr(sc, "unexpected comma");
    default:
      sc->value = read_expression(sc);
      sc->current_line = port_line_number(current_input_port(sc));  /* this info is used to track down missing close parens */
      sc->current_file = port_filename(current_input_port(sc));
      break;
    }
}

void op_read_done(s7_scheme *sc)
{
  pop_input_port(sc);
  if (sc->tok == token_eof)
    sc->value = eof_object;
  sc->current_file = NULL; /* this is for error handling */
}

void op_read_s(s7_scheme *sc)
{
  const s7_pointer port = lookup(sc, cadr(sc->code));
  if (!is_input_port(port)) /* was also not stdin */
    {
      sc->value = g_read(sc, set_plist_1(sc, port));
      return;
    }
  if (port_is_closed(port))  /* I guess the port_is_closed check is needed because we're going down a level below */
    sole_arg_wrong_type_error_nr(sc, sc->read_symbol, port, s7i_an_open_input_port_string_obj());

  if (is_function_port(port))
    {
      sc->value = (*(port_input_function(port)))(sc, S7_READ, port);
      if (is_multiple_value(sc->value))
	{
	  clear_multiple_value(sc->value);
	  error_nr(sc, sc->bad_result_symbol, set_elist_2(sc, wrap_string(sc, "input-function-port read returned: ~S", 37), sc->value));
	}}
  else /* we used to check for string port at end here, but that is rarely true so checking takes up more time than it saves */
    {
      push_input_port(sc, port);
      s7i_rd_push_stack(sc, OP_READ_DONE); /* this stops the internal read process so we only get one form */
      sc->tok = token(sc);
      switch (sc->tok)
	{
	case token_eof:	        return;
	case token_right_paren: read_error_nr(sc, "unexpected close paren");
	case token_comma:	read_error_nr(sc, "unexpected comma");
	default:
	  sc->value = read_expression(sc);
	  sc->current_line = port_line_number(current_input_port(sc));  /* this info is used to track down missing close parens */
	  sc->current_file = port_filename(current_input_port(sc));
	}}
}

bool op_read_quasiquote(s7_scheme *sc)
{
  /* this was pushed when the backquote was seen, then eventually we popped back to it */
  sc->value = g_quasiquote_1(sc, sc->value, false);
  /* doing quasiquote at read time means there are minor inconsistencies in various combinations or quote/' and quasiquote/`.
   *   A quoted ` will expand but quoted quasiquote will not (` can't be redefined, but quasiquote can).  see s7test.scm for examples.
   */
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool pop_read_list(s7_scheme *sc)
{
  /* push-stack OP_READ_LIST is always no_code and op is always OP_READ_LIST (and not used), sc->curlet is apparently not needed here */
  unstack_with(sc, OP_READ_LIST);
  sc->args = stack_end_args(sc);
  if (!is_null(sc->args)) return(false); /* fall into read_list where sc->args is placed at end of on-going list, sc->value */
  sc->args = list_1(sc, sc->value);
  pair_set_current_input_location(sc, sc->args); /* uses port_location */
  return(true);
}

bool op_load_return_if_eof(s7_scheme *sc)
{
  if (SHOW_EVAL_OPS) fprintf(stderr, "  op_load_return_if_eof: value: %s\n", display_truncated(sc->value));
  if (sc->tok != token_eof)
    {
      push_stack_op_let(sc, OP_LOAD_RETURN_IF_EOF);
      push_stack_op_let(sc, OP_READ_INTERNAL);
      sc->code = sc->value;
      return(true);             /* we read an expression, now evaluate it, and return to read the next */
    }
  sc->current_file = NULL;
  return(false);
}

bool op_load_close_and_pop_if_eof(s7_scheme *sc)
{
  /* (load "file") in scheme: read and evaluate all exprs, then upon EOF, close current and pop input port stack */
  if (sc->tok != token_eof)
    {
      push_stack_op_let(sc, OP_LOAD_CLOSE_AND_POP_IF_EOF); /* was push args, code */
      if ((!is_string_port(current_input_port(sc))) ||
	  (port_position(current_input_port(sc)) < port_data_size(current_input_port(sc))))
	push_stack_op_let(sc, OP_READ_INTERNAL);
      else sc->tok = token_eof;
      sc->code = sc->value;
      return(true);             /* we read an expression, now evaluate it, and return to read the next */
    }
  if ((S7_DEBUGGING) && (!is_loader_port(current_input_port(sc)))) fprintf(stderr, "%s[%d]: %s not loading?\n", __func__, __LINE__, display(current_input_port(sc)));
  /* if *#readers* func hits error, clear_loader_port might not be undone? */
  if (SHOW_EVAL_OPS) fprintf(stderr, "%s closing %s\n", __func__, display(current_input_port(sc)));

  s7_close_input_port(sc, current_input_port(sc));
  pop_input_port(sc);
  sc->current_file = NULL;
  if (is_multiple_value(sc->value))                    /* (load (file)) where file returns (values "a-file" an-environment)? */
    sc->value = splice_in_values(sc, multiple_value(sc->value));
  return(false);
}

bool op_read_apply_values(s7_scheme *sc)
{
  sc->value = list_2_unchecked(sc, sc->unquote_symbol, list_2(sc, initial_value(sc->apply_values_symbol), sc->value));
  return(stack_top_op(sc) != OP_READ_LIST);
}

goto_t op_read_dot(s7_scheme *sc)
{
  const token_t c = token(sc);
  if (c != token_right_paren) /* '(1 . (2) 3) -> '(1 2 3), Guile says "missing close paren" */
    {
      if (is_pair(sc->value))
	{
	  for (s7_pointer p = sc->value; is_pair(p); p = cdr(p))
	    sc->args = cons(sc, car(p), sc->args);
	  sc->tok = c;
	  return(goto_read_tok);
	}
      back_up_stack(sc);
      read_error_nr(sc, "stray dot?");            /* (+ 1 . 2 3) or (list . ) */
    }
  /* args = previously read stuff, value = thing just after the dot and before the ')':
   *   (list 1 2 . 3) -> value: 3, args: (2 1 list), '(1 . 2) -> value: 2, args: (1)
   * but we also get here in a lambda arg list: (lambda (a b . c) #f) -> value: c, args: (b a)
   */
  sc->value = any_list_reverse_in_place(sc, sc->value, sc->args);
  return((stack_top_op(sc) == OP_READ_LIST) ? goto_pop_read_list : goto_start);
}

bool op_read_quote(s7_scheme *sc) /* '<datum> -> (#_quote <datum) in s7, not (quote <datum>) because quote is not immutable */
{
  /* can't check for sc->value = sc->nil here because we want ''() to be different from '() */
  if ((sc->safety > immutable_vector_safety) &&
      ((is_pair(sc->value)) || (is_any_vector(sc->value)) || (is_string(sc->value))))
    set_immutable(sc->value);
  sc->value = list_2(sc, reader_quote_head(sc), sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool op_read_unquote(s7_scheme *sc)
{
  /* here if sc->value is a constant, the unquote is pointless (should we complain?)
   *   also currently stray "," can be ignored: (abs , 1) -- scanning the stack for quasiquote or quote seems to be unreliable
   */
  if ((is_pair(sc->value)) ||
      (is_symbol(sc->value)))
    sc->value = list_2(sc, sc->unquote_symbol, sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool op_read_vector(s7_scheme *sc)
{
  sc->value = (sc->args == int_one) ? g_vector(sc, sc->value) : g_multivector(sc, integer(sc->args), sc->value); /* sc->args was sc->read_dims earlier from read_sharp */
  /* here and below all of the sc->value list can be freed, but my tests showed no speed up even in large cases */
  if (sc->safety > immutable_vector_safety) set_immutable(sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool op_read_int_vector(s7_scheme *sc)
{
  sc->value = (sc->args == int_one) ? g_int_vector(sc, sc->value) : g_int_multivector(sc, integer(sc->args), sc->value);
  if (sc->safety > immutable_vector_safety) set_immutable(sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool op_read_float_vector(s7_scheme *sc)
{
  /* sc->value is the list of values, #r(...sc->value...), sc->args = dimensions */
  sc->value = (sc->args == int_one) ? g_float_vector(sc, sc->value) : g_float_multivector(sc, integer(sc->args), sc->value);
  if (sc->safety > immutable_vector_safety) set_immutable(sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
  /* should this be an error: #r(9223372036854775807): #r(9.223372036854776e+18)?
   *   also #r(pi)->error that pi is a symbol but #r(+nan.0 -inf.0): #r(+nan.0 -inf.0) -- should pi be a number in the same way?
   */
  /* to avoid making the list: sc->floats array (growable and maybe pruned),
   *   token_float_vector in read_expression: sc->value = unused, push op_read_float_vector
   *   sc->args = dims, (read_sharp sc->read_dims = dims, read_expression push_op moves it to sc->args
   *   <read each entry...>: push op_read_float_vector (no op_read_list), read, eval,
   *   fill sc->floats, when right-paren make new vector [for multidims, get list->frame]
   */
}

bool op_read_complex_vector(s7_scheme *sc)
{
  /* sc->value is the list of values, #c(...sc->value...), sc->args = dimensions */
  sc->value = (sc->args == int_one) ? g_complex_vector(sc, sc->value) : g_complex_multivector(sc, integer(sc->args), sc->value);
  if (sc->safety > immutable_vector_safety) set_immutable(sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}

bool op_read_byte_vector(s7_scheme *sc)
{
  sc->value = (sc->args == int_one) ? g_byte_vector(sc, sc->value) : g_byte_multivector(sc, integer(sc->args), sc->value);
  if (sc->safety > immutable_vector_safety) set_immutable(sc->value);
  return(stack_top_op(sc) != OP_READ_LIST);
}
