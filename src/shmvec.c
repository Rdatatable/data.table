#include "data.table.h"
#include <R_ext/Altrep.h>   // altrep
#ifdef _WIN32
// shared vector is POSIX only for now, frollapply does not use it on windows
SEXP shm_map(SEXP name, SEXP n_, SEXP create) { error(_("shared vector is not supported on windows")); }
SEXP shm_set(SEXP x, SEXP i, SEXP v) { error(_("shared vector is not supported on windows")); }
SEXP shm_drop_name(SEXP x) { error(_("shared vector is not supported on windows")); }
void shmvec_init(DllInfo *dll) {}
#else
#include <sys/mman.h>       // shm_open, mmap
#include <fcntl.h>          // O_* flags passed to shm_open
#include <unistd.h>         // ftruncate, close, getpid
#include <errno.h>          // errno, EEXIST
#include <string.h>         // strerror

static R_altrep_class_t shmvec;
#define PTR(x) ((double *) R_ExternalPtrAddr(R_altrep_data1(x)))
#define LEN(x) ((R_xlen_t) REAL(R_altrep_data2(x))[0])
static size_t bytes(double n) {
  return (n > 0 ? (size_t) n : 1) * sizeof(double);
  // workaround: length 0 returns same bytes as length 1
  // mmap can't map zero bytes. POSIX says mmap() with length 0 fails with EINVAL
}

static void *seg_map(const char *nm, size_t sz, bool own) {
  int fd = shm_open(nm, own ? O_CREAT | O_EXCL | O_RDWR : O_RDWR, 0600);
  if (fd < 0 && own && errno == EEXIST) {
    shm_unlink(nm);
    fd = shm_open(nm, O_CREAT | O_EXCL | O_RDWR, 0600);
  }
  if (fd < 0) return NULL; // errno from shm_open
  int err = 0;
  if (own && ftruncate(fd, sz)) err = errno; // # nocov
#ifdef __linux__
  if (!err && own) err = posix_fallocate(fd, 0, sz); // ftruncate only sets the size, allocate now to reserve all pages so lack of space is an error code here rather later
#endif
  void *p = MAP_FAILED;
  if (!err) {
    p = mmap(NULL, sz, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (p == MAP_FAILED) err = errno; // # nocov
  }
  close(fd);
  if (err) { // # nocov start
    if (own) shm_unlink(nm);
    errno = err; // close and shm_unlink may have changed it
    return NULL;
  } // # nocov end
  return p;
}
static void seg_unmap(void *p, size_t sz, const char *nm, bool own) {
  munmap(p, sz);
  if (own) shm_unlink(nm);
}

static void finalizer(SEXP xp) {
  double *m = REAL(R_ExternalPtrProtected(xp));
  seg_unmap(R_ExternalPtrAddr(xp), bytes(m[0]), CHAR(STRING_ELT(R_ExternalPtrTag(xp), 0)), (int) m[1] == (int) getpid());
}

SEXP shm_map(SEXP name, SEXP n_, SEXP create) {
  const char *nm = CHAR(STRING_ELT(name, 0));
  double n = asReal(n_);
  int own = asLogical(create);
  void *p = seg_map(nm, bytes(n), own);
  if (!p) {
    if (own) return R_NilValue; // # nocov # could not create, e.g. not enough space in /dev/shm, caller falls back to regular vector
    error(_("shared vector '%s' could not be opened: %s"), nm, strerror(errno));
  }
  // meta: length and pid for cleanup
  SEXP meta = PROTECT(allocVector(REALSXP, 2));
  REAL(meta)[0] = n; REAL(meta)[1] = own ? getpid() : 0;
  // altrep building
  SEXP xp = PROTECT(R_MakeExternalPtr(p, name, meta));
  R_RegisterCFinalizerEx(xp, finalizer, TRUE);
  SEXP ans = R_new_altrep(shmvec, xp, meta);
  UNPROTECT(2);
  return ans;
}

SEXP shm_set(SEXP x, SEXP i, SEXP v) {
  if (!R_altrep_inherits(x, shmvec)) error(_("x is not a shared vector"));
  if (!isReal(v)) error(_("v must be double"));
  const R_xlen_t n = XLENGTH(i), m = XLENGTH(v); //, nx = XLENGTH(x);
  if (n && m != 1 && m != n) error(_("length(v) must be 1 or length(i)"));
  double *d = PTR(x);
  const double *vv = REAL_RO(v); // double(1) support only for now
  if (isInteger(i)) {
    const int *ii = INTEGER_RO(i);
    // check disabled for speed, its caller is internal and documented about safety rules
    //if (ii[k] < 1 || ii[k] > nx) error("i out of range"); // catches NA_INTEGER INT_MIN
    if (m == 1) {
      for (R_xlen_t k = 0; k < n; k++) {
        d[ii[k] - 1] = vv[0];
      }
    } else {
      for (R_xlen_t k = 0; k < n; k++) {
        d[ii[k] - 1] = vv[k];
      }
    }
  } else if (isReal(i)) { // long-vector indices
    const double *ii = REAL_RO(i);
    // check disabled for speed, its caller is internal and documented about safety rules
    //if (!(ii[k] >= 1 && ii[k] <= nx)) error("i out of range"); // catches NA/NaN
    if (m == 1) {
      for (R_xlen_t k = 0; k < n; k++) {
        d[(R_xlen_t) ii[k] - 1] = vv[0];
      }
    } else {
      for (R_xlen_t k = 0; k < n; k++) {
        d[(R_xlen_t) ii[k] - 1] = vv[k];
      }
    }
  } else {
    error(_("i must be integer or double"));
  }
  return R_NilValue;
}

// removes the name from the system, memory stays mapped until every process unmaps it
SEXP shm_drop_name(SEXP x) {
  if (!R_altrep_inherits(x, shmvec)) error(_("x is not a shared vector"));
  SEXP xp = R_altrep_data1(x);
  double *m = REAL(R_ExternalPtrProtected(xp));
  if ((int) m[1] == (int) getpid()) { // owner only
    shm_unlink(CHAR(STRING_ELT(R_ExternalPtrTag(xp), 0)));
    m[1] = 0; // finalizer will munmap only, never unlink a name that may have been re-used
  }
  return R_NilValue;
}

static R_xlen_t shmvec_length(SEXP x) { return LEN(x); }
static void *shmvec_dataptr(SEXP x, Rboolean w) { return PTR(x); }
static const void *shmvec_dataptr_or_null(SEXP x) { return PTR(x); }

void shmvec_init(DllInfo *dll) { // called from R_init_data_table
  shmvec = R_make_altreal_class("shmvec", "data.table", dll);
  R_set_altrep_Length_method(shmvec, shmvec_length);
  R_set_altvec_Dataptr_method(shmvec, shmvec_dataptr);
  R_set_altvec_Dataptr_or_null_method(shmvec, shmvec_dataptr_or_null);
}

#endif
