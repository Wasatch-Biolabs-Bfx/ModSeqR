#include <Rcpp.h>
#if defined(__APPLE__) && !defined(MODSEQR_R_BLAS)
#include <AvailabilityMacros.h>
// Include only BLAS: the umbrella header also defines a DSP COMPLEX type
// that conflicts with R's accessor. Older deployment targets use the legacy ABI.
#if MAC_OS_X_VERSION_MIN_REQUIRED >= 130300 && __has_include(<vecLib/cblas_new.h>)
#define ACCELERATE_NEW_LAPACK
#include <vecLib/cblas_new.h>
#else
#include <vecLib/cblas.h>
// The newer ABI requires macOS 13.3. Keep source builds targeting older Macs
// compatible instead of increasing the package's minimum deployment version.
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
#else
#include <R_ext/BLAS.h>
#endif

// The QC scheduler supplies finite, bounded matrices. Use the platform's dense
// matrix kernel without changing the user's R installation or BLAS selection.
// [[Rcpp::export]]
Rcpp::NumericMatrix qc_crossprod_cpp(Rcpp::NumericMatrix x, SEXP y = R_NilValue) {
  const int n = x.nrow(), p = x.ncol();
  Rcpp::checkUserInterrupt();
  if (Rf_isNull(y)) {
    Rcpp::NumericMatrix out(p, p);
    if (!n || !p) return out;
#if defined(__APPLE__) && !defined(MODSEQR_R_BLAS)
    cblas_dsyrk(CblasColMajor, CblasUpper, CblasTrans, p, n, 1.0,
                x.begin(), n, 0.0, out.begin(), p);
#else
    const double one = 1.0, zero = 0.0;
    F77_CALL(dsyrk)("U", "T", &p, &n, &one, x.begin(), &n,
                    &zero, out.begin(), &p FCONE FCONE);
#endif
    for (int j = 0; j < p; ++j)
      for (int i = j + 1; i < p; ++i) out(i, j) = out(j, i);
    Rcpp::checkUserInterrupt();
    return out;
  }
  Rcpp::NumericMatrix rhs(y);
  if (rhs.nrow() != n) Rcpp::stop("Cross-product matrices must have equal row counts.");
  const int q = rhs.ncol();
  Rcpp::NumericMatrix out(p, q);
  if (!n || !p || !q) return out;
#if defined(__APPLE__) && !defined(MODSEQR_R_BLAS)
  cblas_dgemm(CblasColMajor, CblasTrans, CblasNoTrans, p, q, n, 1.0,
              x.begin(), n, rhs.begin(), n, 0.0, out.begin(), p);
#else
  const double one = 1.0, zero = 0.0;
  F77_CALL(dgemm)("T", "N", &p, &q, &n, &one, x.begin(), &n,
                  rhs.begin(), &n, &zero, out.begin(), &p FCONE FCONE);
#endif
  Rcpp::checkUserInterrupt();
  return out;
}

// [[Rcpp::export]]
std::string qc_matrix_backend_cpp() {
#if defined(__APPLE__) && !defined(MODSEQR_R_BLAS)
  return "Apple Accelerate";
#else
  return "R BLAS";
#endif
}
