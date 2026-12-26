#include "data.table.h"

static inline void memcpy_sexp(SEXP dest, size_t offset, SEXP src, int count) {
  switch (TYPEOF(dest)) {
  case LGLSXP: case INTSXP: {
    memcpy(INTEGER(dest), INTEGER_RO(src) + offset, count * sizeof(int));
  } break;
  case REALSXP: {
    memcpy(REAL(dest), REAL_RO(src) + offset, count * sizeof(double));
  } break;
  case STRSXP: {
    for (int i = 0; i < count; i++)
      SET_STRING_ELT(dest, i, STRING_ELT(src, offset + i));
  } break;
  case VECSXP: {
    for (int i = 0; i < count; i++)
      SET_VECTOR_ELT(dest, i, VECTOR_ELT(src, offset + i));
  } break;
  case CPLXSXP: {
    memcpy(COMPLEX(dest), COMPLEX_RO(src) + offset, count * sizeof(Rcomplex));
  } break;
  case RAWSXP: {
    memcpy(RAW(dest), RAW_RO(src) + offset, count * sizeof(Rbyte));
  } break;
  default: internal_error(__func__, "column type not supported in memcpyVector or memcpyDT function. All known types are supported so please report as bug."); // # nocov
  }
}

/*
 * memcpy src data into preallocated window
 * we don't call memcpyVector from memcpyDT because they are called in tight loop and we don't want to have extra branches inside
 */
SEXP memcpyVector(SEXP dest, SEXP src, SEXP offset, SEXP size) {
  memcpy_sexp(dest, INTEGER_RO(offset)[0] - INTEGER_RO(size)[0], src, LENGTH(dest));
  return dest;
}
// # nocov start ## does not seem to be reported to codecov most likely due to running in a fork, I manually debugged that it is being called when running froll.Rraw
SEXP memcpyDT(SEXP dest, SEXP src, SEXP offset, SEXP size) {
  //Rprintf("%d",1); // manual code coverage to confirm it is reached when marking nocov
  const int ncol = LENGTH(dest);
  const int nrow = LENGTH(VECTOR_ELT(dest, 0));
  for (int i = 0; i < ncol; i++) {
    memcpy_sexp(VECTOR_ELT(dest, i), INTEGER_RO(offset)[0] - INTEGER_RO(size)[0], VECTOR_ELT(src, i), nrow);
  }
  return dest;
}
// # nocov end

SEXP memcpyVectoradaptive(SEXP dest, SEXP src, SEXP offset, SEXP size) {
  const size_t oi = INTEGER_RO(offset)[0];
  const int nrow = INTEGER_RO(size)[oi - 1];
  const size_t o = oi - nrow; // oi should always be bigger than nrow because we filter out incomplete window using ansMask
  R_resizeVector(dest, nrow); // must be before memcpy_sexp because attempt to set index 1/1 in SET_STRING_ELT test 6010.150
  if (nrow) { // support k[i]==0
    memcpy_sexp(dest, o, src, nrow);
  }
  return dest;
}
// # nocov start ## does not seem to be reported to codecov most likely due to running in a fork, I manually debugged that it is being called when running froll.Rraw
SEXP memcpyDTadaptive(SEXP dest, SEXP src, SEXP offset, SEXP size) {
  //Rprintf("%d",2); // manual code coverage to confirm it is reached when marking nocov
  size_t oi = INTEGER_RO(offset)[0];
  const int nrow = INTEGER_RO(size)[oi - 1];
  const size_t o = oi - nrow;
  const int ncol = LENGTH(dest);
  for (int i = 0; i < ncol; i++) {
    SEXP d = VECTOR_ELT(dest, i);
    R_resizeVector(d, nrow);
    if (nrow) { // support k[i]==0
      memcpy_sexp(d, o, VECTOR_ELT(src, i), nrow);
    }
  }
  return dest;
}
// # nocov end

// needed in adaptive=TRUE
SEXP copyAsGrowable(SEXP x) {
  if (!isNewList(x))
    return R_duplicateAsResizable(x);

  SEXP ret = PROTECT(shallow_duplicate(x));
  R_xlen_t n = xlength(ret);
  for (R_xlen_t i = 0; i < n; ++i)
    SET_VECTOR_ELT(ret, i, R_duplicateAsResizable(VECTOR_ELT(ret, i)));

  UNPROTECT(1);
  return ret;
}

SEXP resizeVector(SEXP x, SEXP size) {
  if (!(
    isInteger(size) && LENGTH(size) == 1 && INTEGER_RO(size)[0] >= 0
  )) error(_("'size' must be length 1 non-NA non-negative integer value."));
  if (!isVector(x))
    error(_("'x' must be a vector."));
  R_xlen_t newlen = INTEGER_RO(size)[0];
  R_resizeVector(x, newlen);
  return x;
}

// vapply writing directly into pre-allocated memory by index, this usually run once per worker
SEXP vapply2(
  SEXP X, // X is integer index
  SEXP OUT, // pre-allocated double OUT
  SEXP I, // for align left|center: I = off + sgn*ii_th
  SEXP rho // carry FUN and ...
) {
  const int *x = INTEGER_RO(X), *ii = INTEGER_RO(I);
  const R_xlen_t n = XLENGTH(X);
  double *out = REAL(OUT);
  SEXP call = PROTECT(lang3(install("FUN"), R_NilValue, R_DotsSymbol)); // evaluated in frame of R's vapply2
  if (n > 0) {
    // compute first iteration only, validate, and run dedicated loop
    SETCADR(call, ScalarInteger(x[0]));
    SEXP val = PROTECT(eval(call, rho));
    if (!(isReal(val) || isInteger(val) || isLogical(val)) || XLENGTH(val) != 1) // type first, XLENGTH raises own error on NULL
      error(_("FUN must return a length 1 double, got type '%s' of length %lld"), type2char(TYPEOF(val)), (long long) xlength(val));
    const bool dbl = isReal(val);
    if (dbl) { // fast path, no checks
      out[ii[0] - 1] = ((const double *) DATAPTR_RO(val))[0];
      for (R_xlen_t k = 1; k < n; k++) {
        SETCADR(call, ScalarInteger(x[k])); // current iteration index that FUN
        out[ii[k] - 1] = ((const double *) DATAPTR_RO(eval(call, rho)))[0];
      }
    } else { // coerce from integer or logical
      out[ii[0] - 1] = asReal(val);
      for (R_xlen_t k = 1; k < n; k++) {
        SETCADR(call, ScalarInteger(x[k]));
        out[ii[k] - 1] = asReal(eval(call, rho));
      }
    }
    UNPROTECT(1); // val
  }
  UNPROTECT(1); // call
  return R_NilValue;
}
