test_that('native QC products match reference matrix algebra', {
  set.seed(42)
  for (shape in list(c(1, 3), c(17, 5), c(400, 200))) {
    x <- matrix(rnorm(prod(shape)), shape[1], shape[2])
    y <- matrix(runif(shape[1] * 7), shape[1], 7)
    # Include zeros, signs and duplicate columns, as encountered in QC masks
    # and methylation matrices. Compare against R's independent matrix path.
    x[, 1] <- 0
    if (ncol(x) > 2) x[, 3] <- x[, 2]
    expect_equal(qc_crossprod_cpp(x), unname(crossprod(x)), tolerance = 1e-10)
    expect_equal(qc_crossprod_cpp(x, y), unname(crossprod(x, y)), tolerance = 1e-10)
    expect_equal(qc_crossprod_cpp(x), t(qc_crossprod_cpp(x)), tolerance = 0)
  }
  expect_equal(qc_crossprod_cpp(matrix(numeric(), 0, 3)), matrix(0, 3, 3))
  expect_equal(dim(qc_crossprod_cpp(matrix(numeric(), 3, 0))), c(0L, 0L))
  expect_error(qc_crossprod_cpp(matrix(1, 2, 3), matrix(1, 3, 2)), 'equal row counts')
})
