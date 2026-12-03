#include <Rinternals.h>

/* Forward gotos: the statements before the label become a block that the
 * goto leaves, including from inside a loop. A backward goto is a no-op. */
int f(int x);
int plain(int x) { int err = 0; if (x < 0) { err = 1; goto exit; } err = f(x); exit: return err; }
int from_loop(int n) { int i; for (i = 0; i < n; i++) { if (f(i)) goto done; } return -1; done: return i; }
int two(int x) { int r = 0; if (x == 1) goto one; if (x == 2) goto second; r = 3; goto end; one: r = 1; goto end; second: r = 2; end: return r; }
int backward(int n) { int i = 0; again: i++; if (i < n) goto again; return i; }
SEXP cleanup(int n) { SEXP out = PROTECT(Rf_allocVector(INTSXP, n)); if (n < 0) goto fail; UNPROTECT(1); return out; fail: UNPROTECT(1); return R_NilValue; }

/* A macro with a goto is expanded (utf8's TRY). */
#define TRY(x) do { if ((err = (x))) { goto exit; } } while (0)
int use_try(int x) { int err = 0; TRY(f(x)); TRY(f(x + 1)); return 0; exit: return err; }

/* A goto to a label on a case of the switch (rlang's r_which_operator,
 * r_arg_as_ssize, ffi_format_error_arg). The cases end with a return or a
 * break at their top level. */
int g(int);
/* The labeled case returns: the goto is replaced by a copy of its body,
 * also from a nested switch. */
int to_default(int c, int len) {
  switch (c) {
  case 1:
    if (len != 1) goto none;
    return 10;
  case 2:
    switch (len) { case 1: return 20; default: goto none; }
    return 30;
  none:
  default:
    return 0;
  }
}
/* A braced case before the labeled case (rlang's r_arg_as_ssize). */
int braced(int c, int len) {
  switch (c) {
  case 1: {
    if (len != 1) { goto invalid; }
    return 10;
  }
  invalid:
  default:
    return 0;
  }
}
/* The label after default (rlang's ffi_format_error_arg). */
int after_default(int c) {
  switch (c) {
  case 1:
    if (g(c)) goto error;
    return 1;
  default:
  error:
    return -1;
  }
}
/* The labeled case does not end with a return: the goto is a no-op, with a
 * warning. The type misses what the jump does (arg = g(2) when g(c) holds). */
int no_return(int c) {
  int arg = 0;
  switch (c) {
  case 1:
    if (g(c)) goto error;
    arg = 1;
    break;
  error:
  default:
    arg = g(2);
  }
  return arg;
}
