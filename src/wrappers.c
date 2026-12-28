#include "data.table.h"
#include <Rdefines.h>

// Wrappers for R internal functions. We can't rely on calling
// Rf_setAttrib and Rf_duplicate directly from .Call in R on
// all platforms, as we found out when v1.6.5 went to CRAN on
// 25 Aug 2011, see Professor Ripley's response that day.

SEXP setattrib(SEXP x, SEXP name, SEXP value)
{
  if (!isString(name) || LENGTH(name)!=1) error(_("Attribute name must be a character vector of length 1"));
  if (!isNewList(x) &&
      strcmp(CHAR(STRING_ELT(name,0)),"class")==0 &&
      isString(value) && LENGTH(value)>0 &&
      (strcmp(CHAR(STRING_ELT(value, 0)),"data.table")==0 || strcmp(CHAR(STRING_ELT(value,0)),"data.frame")==0) ) {
    error(_("Internal structure doesn't seem to be a list. Can't set class to be 'data.table' or 'data.frame'. Use 'as.data.table()' or 'as.data.frame()' methods instead."));
  }
  if (isLogical(x) && LENGTH(x)==1 &&
      (x==ScalarLogical(TRUE) || x==ScalarLogical(FALSE) || x==ScalarLogical(NA_LOGICAL))) {  // R's internal globals, #1281
    x = PROTECT(duplicate(x));
    setAttrib(x, name, MAYBE_REFERENCED(value) ? duplicate(value) : value);
    UNPROTECT(1);
    return(x);
  }
  if (isNull(value) && isPairList(x) && strcmp(CHAR(STRING_ELT(name,0)),"names")==0) {
    // backport fix in R 3.2.0 to support R 3.1.0; #4048 #3802
    // apply this backport always (i.e. in R >=3.2.0 too) to avoid a switch on version number or feature test (to avoid more code, tests and nocov)
    for (SEXP t=x; t!=R_NilValue; t=CDR(t)) {
      SET_TAG(t, R_NilValue);
    }
  } else {
    setAttrib(x, name, MAYBE_REFERENCED(value) ? duplicate(value) : value);
    // duplicate is temp fix to restore R behaviour prior to R-devel change on 10 Jan 2014 (r64724).
    // TO DO: revisit. Enough to reproduce is: DT=data.table(a=1:3); DT[2]; DT[,b:=2]
    // ... Error: selfrefnames is ok but tl names [1] != tl [100]
  }
  return(R_NilValue);
}

// fix for #1142 - duplicated levels for factors
SEXP setlevels(SEXP x, SEXP levels, SEXP ulevels) {

  R_len_t nx = length(x);
  SEXP xchar, newx;
  xchar = PROTECT(allocVector(STRSXP, nx));
  int *ix = INTEGER(x);
  const int nlevels = length(levels);
  for (int i=0; i<nx; ++i) {
    const int ixi = ix[i];
    SET_STRING_ELT(xchar, i, (ixi >= 1 && ixi <= nlevels) ? STRING_ELT(levels, ix[i]-1) : NA_STRING);
  }
  newx = PROTECT(chmatch(xchar, ulevels, NA_INTEGER));
  const int *inewx = INTEGER_RO(newx);
  for (int i=0; i<nx; ++i) ix[i] = inewx[i];
  setAttrib(x, R_LevelsSymbol, ulevels);
  UNPROTECT(2);
  return(x);
}

struct realloc_nested_dt_attr_ctx {
  SEXP x;
  int overAlloc;
};
static SEXP realloc_nested_dt_list(SEXP x, int overAlloc, bool replacePairlists);
static SEXP realloc_nested_dt_list_attr(SEXP tag, SEXP att, void *ctx_) {
  struct realloc_nested_dt_attr_ctx *ctx = ctx_;
  SEXP newatt = realloc_nested_dt_list(att, ctx->overAlloc, false);
  if (newatt != att) {
    PROTECT(newatt);
    setAttrib(ctx->x, tag, newatt);
    UNPROTECT(1);
  }
  return NULL;
}
static SEXP realloc_nested_dt_list(SEXP x, int overAlloc, bool replacePairlists) {
  int nprot = 0;
  if (inherits(x, "data.table")) {
    x = PROTECT(alloccol(x, LENGTH(x) + overAlloc, FALSE)); ++nprot;
    unlock(x);
  }
  if (replacePairlists && TYPEOF(x) == LISTSXP) {
    x = PROTECT(coerceVector(x, VECSXP)); ++nprot;
  }
  if (TYPEOF(x) == VECSXP) for (R_xlen_t i = 0; i < XLENGTH(x); ++i) {
    SEXP xi = VECTOR_ELT(x, i);
    SEXP xinew = realloc_nested_dt_list(xi, overAlloc, false);
    if (xinew != xi)
      SET_VECTOR_ELT(x, i, xinew);
  }
  struct realloc_nested_dt_attr_ctx ctx = { .x = x, .overAlloc = overAlloc };
  R_mapAttrib(x, realloc_nested_dt_list_attr, &ctx);
  UNPROTECT(nprot);
  return x;
}

SEXP copy(SEXP x, SEXP overAllocArg) {
  int overAlloc = checkOverAlloc(overAllocArg);
  PROTECT(x = duplicate(x));
  x = realloc_nested_dt_list(x, overAlloc, true);
  UNPROTECT(1);
  return x;
}

// Internal use only. So that := can update elements of a list of data.table, #2204. Just needed to overallocate/grow the VECSXP.
SEXP setlistelt(SEXP l, SEXP i, SEXP value)
{
  if (!isNewList(l)) internal_error(__func__, "First argument to setlistelt must be a list()");
  if (!isInteger(i) || LENGTH(i)!=1) internal_error(__func__, "Second argument to setlistelt must a length 1 integer vector");
  R_len_t i2 = INTEGER(i)[0];
  if (LENGTH(l) < i2 || i2<1) error(_("i (%d) is outside the range of items [1,%d]"),i2,LENGTH(l));
  SET_VECTOR_ELT(l, i2-1, value);
  return(R_NilValue);
}

// Internal use only. So that := can update elements of a slot of data.table, #6701.
SEXP setS4elt(SEXP obj, SEXP name, SEXP value)
{
  if (!isS4(obj)) internal_error(__func__, "First argument to setS4elt must be an S4 object");
  if (!isString(name) || LENGTH(name)!=1) internal_error(__func__, "Second argument to setS4elt must be a character string");
  R_do_slot_assign(obj, name, value);
  return(R_NilValue);
}

SEXP address(SEXP x)
{
  // A better way than : http://stackoverflow.com/a/10913296/403310
  char buffer[32];
  snprintf(buffer, sizeof(buffer), "%p", (void*)x); // # notranslate
  return(mkString(buffer));
}

SEXP expandAltRep(SEXP x)
{
  // used by setDT to ensure altrep vectors in columns are expanded. Such altrep objects typically come from tests or demos, since
  // the sequence 1:n does not occur in real-world data as a column, very often.
  // Note that data.table() calls as.data.table.list() which expands altrep vectors.
  // We need regular expanded columns in data.table because `:=` relies on that, for example.
  // At R level (for example [.data.table) we use and benefit from altrep vectors very much. It's just as columns that we expand them.
  // See extensive discussion in issue #2866

  if (TYPEOF(x) != VECSXP) error(_("x isn't a VECSXP"));
  for (int i=0; i<LENGTH(x); i++) {
    SEXP col = VECTOR_ELT(x,i);
    if (ALTREP(col)) {
      SET_VECTOR_ELT(x, i, copyAsPlain(col, -1));
    }
  }
  return R_NilValue;
}

SEXP allocrowwrapper(SEXP dt, SEXP n) {
  if (!isInteger(n) || length(n)!=1 || INTEGER(n)[0]<-1 || INTEGER(n)[0]==NA_INTEGER)
    error(_("n must be a single integer >= -1 and non-NA")); // #nocov
  return allocrow(dt, (R_xlen_t)INTEGER(n)[0]);
}

SEXP dim(SEXP x)
{
  // fast implementation of dim.data.table

  if (TYPEOF(x) != VECSXP) {
    error(_("dim.data.table expects a data.table as input (which is a list), but seems to be of type %s"),
        type2char(TYPEOF(x)));
  }

  SEXP ans = PROTECT(allocVector(INTSXP, 2));
  if(length(x) == 0) {
    INTEGER(ans)[0] = 0;
    INTEGER(ans)[1] = 0;
  }
  else {
    INTEGER(ans)[0] = length(VECTOR_ELT(x, 0));
    INTEGER(ans)[1] = length(x);
  }
  UNPROTECT(1);
  return ans;
}

SEXP warn_matrix_column_r(SEXP i) {
  warn_matrix_column(INTEGER(i)[0]);
  return R_NilValue;
}

static bool isInternalAttr(SEXP tag) {
  return tag == R_NamesSymbol || tag == R_RowNamesSymbol || tag == R_ClassSymbol ||
         tag == R_DimSymbol || tag == R_DimNamesSymbol ||
         tag == sym_sorted || tag == sym_index ||
         tag == SelfRefSymbol || tag == sym_datatable_locked;
}

static SEXP clearUserAttrib_cb(SEXP tag, SEXP val, void *ctx) {
  (void)val;
  if (!isInternalAttr(tag))
    setAttrib((SEXP)ctx, tag, R_NilValue);
  return NULL;
}

static SEXP copyUserAttrib_cb(SEXP tag, SEXP val, void *ctx) {
  SEXP to = (SEXP)ctx;
  if (isInternalAttr(tag) || !isNull(getAttrib(to, tag)))
    return NULL;
  SEXP dup = PROTECT(MAYBE_REFERENCED(val) ? duplicate(val) : val);
  setAttrib(to, tag, dup);
  UNPROTECT(1);
  return NULL;
}

// copy user-defined attributes from 'from' to 'to', skipping internal/structural ones
SEXP copyUserAttrib(SEXP from, SEXP to, SEXP replaceArg) {
  if (from == to || isNull(from) || isNull(to))
    return R_NilValue;
  if (isLogical(replaceArg) && LENGTH(replaceArg) == 1 && LOGICAL(replaceArg)[0] == TRUE)
    R_mapAttrib(to, clearUserAttrib_cb, to);
  R_mapAttrib(from, copyUserAttrib_cb, to);
  return R_NilValue;
}
