test_that("detrend_linear() matches lm() residuals and keeps NAs and means", {
  set.seed(1)
  t <- rep(seq(0, 46, 2), each = 3)
  x <- matrix(rnorm(10 * length(t)), 10) + outer(runif(10, -0.05, 0.05), t) + 5
  x[3, c(2, 10, 40)] <- NA
  x[5, ] <- NA
  x[5, 1:2] <- c(1, 2) # Only one time point observed: unchanged
  d <- detrend_linear(x, t)
  ref <- t(apply(x, 1, function(y) {
    o <- !is.na(y)
    if (length(unique(t[o])) < 2) return(y)
    y[o] <- stats::resid(stats::lm(y[o] ~ t[o])) + mean(y[o])
    y
  }))
  expect_equal(d, ref)
  expect_identical(is.na(d), is.na(x))
})

test_that("detrend = TRUE removes trends before the analysis but keeps the data", {
  set.seed(2)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(20 * length(times), sd = 0.3), 20) +
    outer(seq(-0.05, 0.05, length.out = 20), times) + 8
  cd <- make_synth_cd(mat, times)

  cd_det <- run_quiet(cd, "diffCircadian", detrend = TRUE)
  expect_identical(get_dataset(cd_det), get_dataset(cd))

  # Same as running on data detrended by hand
  cd_manual <- cd
  dataset(cd_manual) <- detrend_linear(get_dataset(cd), times)
  expect_equal(
    get_results(cd_det, "diffCircadian")$pval,
    get_results(run_quiet(cd_manual, "diffCircadian"), "diffCircadian")$pval
  )
})

test_that("LimoRhyde with detrend = TRUE adds a time term to the model", {
  set.seed(3)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(20 * length(times), sd = 0.3), 20) +
    outer(seq(-0.05, 0.05, length.out = 20), times) + 8
  cd <- make_synth_cd(mat, times)

  res <- get_results(run_quiet(cd, "LimoRhyde", detrend = TRUE), "LimoRhyde")
  w <- 2 * pi / 24
  design <- cbind(1, sin(w * times), cos(w * times), times)
  colnames(design) <- c("(Intercept)", "time_sin", "time_cos", "time")
  fit <- limma::eBayes(limma::lmFit(mat, design), trend = TRUE, robust = TRUE)
  ref <- limma::topTable(
    fit,
    coef = c("time_sin", "time_cos"),
    number = Inf,
    sort.by = "none"
  )
  expect_equal(res$pval, ref$P.Value)
})

test_that("detrend = TRUE works with groups", {
  cd <- make_cd(subject = FALSE)
  res_limo <- get_results(run_quiet(cd, "LimoRhyde", detrend = TRUE))
  expect_equal(nrow(res_limo), 20)
  expect_false(anyNA(res_limo$pval))

  # Pre-detrending is done per group
  cd_det <- detrend_dataset(cd)
  meta <- get_metadata(cd)
  for (grp in unique(meta$group)) {
    idx <- meta$group == grp
    expect_equal(
      get_dataset(cd_det)[, idx],
      detrend_linear(get_dataset(cd)[, idx], meta$time[idx])
    )
  }
})

test_that("detrend must be logical and is not available for count data", {
  cd <- make_cd(subject = FALSE)
  expect_error(clockworks(cd, "JTK_CYCLE", detrend = "linear"), "TRUE or FALSE")

  counts <- matrix(rpois(10 * 24, 50), 10)
  cd_count <- make_synth_cd(counts, rep(seq(0, 22, 2), each = 2), data_type = "count")
  expect_error(
    clockworks(cd_count, "JTK_CYCLE", detrend = TRUE),
    "only implemented for normalised data"
  )
})

test_that("the settings of the analysis are stored with the results", {
  set.seed(4)
  times <- rep(seq(0, 46, 2), each = 2)
  mat <- matrix(rnorm(10 * length(times)), 10) + 8
  cd <- make_synth_cd(mat, times)

  cd <- run_quiet(cd, "LimoRhyde", detrend = TRUE)
  cd <- run_quiet(cd, "JTK_CYCLE", detrend = TRUE)
  cd <- run_quiet(cd, "diffCircadian", method_args = list(method = "LR"))

  s_limo <- get_results(cd, "LimoRhyde", type = "settings")
  expect_identical(s_limo$detrend, TRUE)
  expect_identical(s_limo$detrend_type, "model")
  expect_identical(s_limo$batch_correction, NA) # LimoRhyde models subjects

  s_jtk <- get_results(cd, "JTK_CYCLE", type = "settings")
  expect_identical(s_jtk$detrend_type, "data")
  expect_identical(s_jtk$batch_correction, TRUE)

  s_diff <- get_results(cd, "diffCircadian", type = "settings")
  expect_identical(s_diff$detrend, FALSE)
  expect_identical(s_diff$detrend_type, NA_character_)
  expect_identical(s_diff$method_args, list(method = "LR"))

  # Settings of all methods, and the settings are not in the formatted results
  expect_named(
    get_results(cd, type = "settings"),
    c("LimoRhyde", "JTK_CYCLE", "diffCircadian")
  )
  expect_false("detrend" %in% colnames(get_results(cd, "JTK_CYCLE")))
})
