#include "data.table.h"
#include <R_ext/Altrep.h>   // altrep
#include <sys/mman.h>       // shm_open, mmap
#include <fcntl.h>          // O_* flags passed to shm_open
#include <unistd.h>         // ftruncate, close, getpid

static R_altrep_class_t shmvec;
#define PTR(x) ((double *) R_ExternalPtrAddr(R_altrep_data1(x)))
#define LEN(x) ((R_xlen_t) REAL(R_altrep_data2(x))[0])
static size_t bytes(double n) {
  return (n > 0 ? (size_t) n : 1) * sizeof(double);
  // workaround: length 0 returns same bytes as length 1
  // mmap can't map zero bytes. POSIX says mmap() with length 0 fails with EINVAL
}

static void finalizer(SEXP xp) {
  double *m = REAL(R_ExternalPtrProtected(xp));
  munmap(R_ExternalPtrAddr(xp), bytes(m[0]));
  if ((pid_t) m[1] == getpid()) shm_unlink(CHAR(STRING_ELT(R_ExternalPtrTag(xp), 0)));
}

SEXP shm_map(SEXP name, SEXP n_, SEXP create) {
  const char *nm = CHAR(STRING_ELT(name, 0));
  double n = asReal(n_);
  int own = asLogical(create);
  // owner creates a new segment read-write (fails if the name exists)
  // workers open the existing one read-write; 0600 = owner read+write only
  int fd = shm_open(nm, own ? O_CREAT | O_EXCL | O_RDWR : O_RDWR, 0600);
  if (fd < 0) internal_error(__func__, "shm_open('%s') failed", nm); // nocov
  if (own && ftruncate(fd, bytes(n))) { // set size of shmvec
    close(fd); // nocov
    shm_unlink(nm); // nocov
    internal_error(__func__, "ftruncate failed"); // nocov
  }
  // map the whole segment read-write, MAP_SHARED so writes are visible to every process mapping the same name
  void *p = mmap(NULL, bytes(n), PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  close(fd);
  if (p == MAP_FAILED) {
    if (own) shm_unlink(nm);
    internal_error(__func__, "mmap failed"); // nocov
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
  if (!R_altrep_inherits(x, shmvec)) error("x is not a shared vector");
  if (!isReal(v)) error("v must be double");
  const R_xlen_t n = XLENGTH(i), m = XLENGTH(v); //, nx = XLENGTH(x);
  if (n && m != 1 && m != n) error("length(v) must be 1 or length(i)");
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
    error("i must be integer or double");
  }
  return R_NilValue;
}

static R_xlen_t shmvec_length(SEXP x) { return LEN(x); }
static void *shmvec_dataptr(SEXP x, Rboolean w) { return PTR(x); }
static const void *shmvec_dataptr_or_null(SEXP x) { return PTR(x); }
static SEXP shmvec_state(SEXP x) { return CONS(R_ExternalPtrTag(R_altrep_data1(x)), ScalarReal(LEN(x))); }
static SEXP shmvec_unserialize(SEXP c, SEXP s) { return shm_map(CAR(s), CDR(s), ScalarLogical(0)); }

void shmvec_init(DllInfo *dll) { // called from R_init_data_table
  shmvec = R_make_altreal_class("shmvec", "data.table", dll);
  R_set_altrep_Length_method(shmvec, shmvec_length);
  R_set_altvec_Dataptr_method(shmvec, shmvec_dataptr);
  R_set_altvec_Dataptr_or_null_method(shmvec, shmvec_dataptr_or_null);
  R_set_altrep_Serialized_state_method(shmvec, shmvec_state);
  R_set_altrep_Unserialize_method(shmvec, shmvec_unserialize);
}
