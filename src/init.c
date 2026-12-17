#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>
#include "extensions/cmark-gfm-core-extensions.h"
#include "extensions/litedown-extensions.h"

extern SEXP R_list_extensions(void);
extern SEXP R_render_markdown(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP R_parse_markdown(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP R_code_tokens(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP R_prose_lines(SEXP, SEXP);
extern SEXP R_convert_attrs(SEXP, SEXP);

static const R_CallMethodDef CallEntries[] = {
  {"R_list_extensions", (DL_FUNC) &R_list_extensions, 0},
  {"R_render_markdown", (DL_FUNC) &R_render_markdown, 9},
  {"R_parse_markdown",  (DL_FUNC) &R_parse_markdown,  7},
  {"R_code_tokens",     (DL_FUNC) &R_code_tokens,     6},
  {"R_prose_lines",     (DL_FUNC) &R_prose_lines,     2},
  {"R_convert_attrs",   (DL_FUNC) &R_convert_attrs,   2},
  {NULL, NULL, 0}
};

attribute_visible void R_init_litedown(DllInfo *dll){
  cmark_gfm_core_extensions_ensure_registered();
  litedown_extensions_ensure_registered();
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
