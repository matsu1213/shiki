#include <string.h>
#include <math.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/callback.h>
#include "shiki_capi.h"

static int initialized = 0;

int shiki_init(void) {
  static char *argv[] = { "shiki", NULL };
  if (initialized) return 0;
  caml_startup(argv);
  initialized = 1;
  return 0;
}

int shiki_compile(const char *src) {
  CAMLparam0();
  CAMLlocal2(s, r);
  static const value *f = NULL;
  if (f == NULL) f = caml_named_value("shiki_compile");

  s = caml_copy_string(src);
  r = caml_callback(*f, s);
  CAMLreturnT(int, Int_val(r));
}

double shiki_eval(int handle, int n, const char **names,
                 const double *values, int *err) {
  CAMLparam0();
  CAMLlocal3(ns, vs, r);
  static const value *f = NULL;
  if (f == NULL) f = caml_named_value("shiki_eval");

  /* 名前の配列: OCaml の string array を作る */
  ns = caml_alloc(n, 0);
  for (int i = 0; i < n; i++) {
    Store_field(ns, i, caml_copy_string(names[i]));
  }

  /* 値の配列: OCaml の float array を作る */
  vs = caml_alloc_float_array(n);
  for (int i = 0; i < n; i++) {
    Store_double_field(vs, i, values[i]);
  }

  r = caml_callback3(*f, Val_int(handle), ns, vs);
  double d = Double_val(r);
  if (err != NULL) *err = isnan(d) ? 1 : 0;
  CAMLreturnT(double, d);
}

static char error_buf[1024];

const char *shiki_last_error(void) {
  CAMLparam0();
  CAMLlocal1(r);
  static const value *f = NULL;
  if (f == NULL) f = caml_named_value("shiki_last_error");

  r = caml_callback(*f, Val_unit);
  strncpy(error_buf, String_val(r), sizeof(error_buf) - 1);
  error_buf[sizeof(error_buf) - 1] = '\0';
  CAMLreturnT(const char *, error_buf);
}

void shiki_free(int handle) {
  static const value *f = NULL;
  if (f == NULL) f = caml_named_value("shiki_free");
  caml_callback(*f, Val_int(handle));
}