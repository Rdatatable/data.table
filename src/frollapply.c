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
  SEXP idx = PROTECT(allocVector(INTSXP, 1)); // iteration index passed to FUN, allocated once and overwritten in every iteration
  int *pidx = INTEGER(idx);
  SEXP call = PROTECT(lang3(install("FUN"), idx, R_DotsSymbol)); // evaluated in frame of R's vapply2
  for (R_xlen_t k = 0; k < n; k++) {
    pidx[0] = x[k]; // inject current index
    SEXP val = PROTECT(eval(call, rho)); // reading val can allocate when FUN returns ALTREP
    const SEXPTYPE t = TYPEOF(val);
    const bool len1 = xlength(val) == 1; // val does not need to be vector, so xlength, not XLENGTH
    if (t == REALSXP && len1) {
      out[ii[k] - 1] = REAL_RO(val)[0];
    } else if ((t == INTSXP || t == LGLSXP) && len1) { // promote as vapply does, both are int underneath
      const int v = ((const int *) DATAPTR_RO(val))[0];
      out[ii[k] - 1] = v == NA_INTEGER ? NA_REAL : (double) v;
    } else {
      error(_("FUN must return a length 1 double, got type '%s' of length %lld"), type2char(t), (long long) xlength(val));
    }
    UNPROTECT(1); // val
  }
  UNPROTECT(2); // idx, call
  return R_NilValue;
}
